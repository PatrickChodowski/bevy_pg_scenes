use bevy::prelude::*;
use bevy::platform::collections::HashSet;
use bevy_pg_core::prelude::{EditorAsset, WaterChunk};
use bevy::light::NotShadowCaster;
use std::{
    collections::{HashMap},
    time::Duration,
};
use bevy::mesh::{MeshDeserializer, SerializedMesh};
use crate::types::{MapsData, MapChunk, MapMeta};
use bevy::{asset::LoadState, time::common_conditions::on_timer};
use bevy::asset::{io::Reader, AssetLoader, LoadContext};
use crate::prelude::SceneData;
use crate::types::{PreloadFocus, StreamingFocus};
use bevy_pg_nav::prelude::{PGNavmesh, PGNavmeshType};
use crate::terrain::{TerrainLayers, TerrainMaterial, ground_loader_settings, new_splat_image, splat_loader_settings, terrain_material_with_ground};
use crate::terrain::heightmap::{chunk_mesh_lod, decode_colors, decode_heights};
use bevy::asset::RenderAssetUsages;
use bevy::image::ImageLoaderSettings;


pub struct PGSceneFollowerPlugin;

impl Plugin for PGSceneFollowerPlugin {
    fn build(&self, app: &mut App) {
        app
        .init_asset_loader::<SerializedMeshLoader>()
        .init_resource::<LoadedNavmeshes>()
        .init_resource::<bevy_pg_nav::prelude::TerrainHeights>()
        .init_resource::<DesiredChunks>()
        .init_resource::<LoadedChunks>()
        .insert_resource(ChunkStreaming::default())
        .init_resource::<ChunkMaterials>()
        .add_systems(
            Update,
            (
                (
                    locate_chunks.run_if(on_timer(Duration::from_millis(250))),
                    sync_navmeshes,
                    redraw_chunks,
                )
                    .chain(),
                spawn_chunk_objects,
                build_heightmap_chunks,
                attach_navmeshes,
            )
                .run_if(resource_exists::<MapsData>),
        );
    }
}



// Follows player entity and manages spawning and despawning chunks
#[derive(Component, Clone, Default)]
pub struct MapNavmesh(pub String);


#[derive(Component)]
struct NavmeshPending {
    handle: Handle<PGNavmesh>,
    kind: PGNavmeshType,
}

/// The navmesh entities of the maps near the focus: terrain (people) and water (boats) per map.
#[derive(Resource, Default)]
pub struct LoadedNavmeshes(HashMap<(String, PGNavmeshType), Entity>);

/// Navmesh kinds loaded for every map. A map without water simply has no water file.
const NAVMESH_KINDS: [PGNavmeshType; 2] = [PGNavmeshType::Terrain, PGNavmeshType::Water];

/// The name of a navmesh kind in file names and `MapMeta::navmeshes`.
pub fn navmesh_kind_name(kind: PGNavmeshType) -> &'static str {
    match kind {
        PGNavmeshType::Terrain => "terrain",
        PGNavmeshType::Water => "water",
    }
}

/// Where PGNavmesh::filename saves them, as asset paths: the `.nav.bin` (bevy_pg_nav's file.rs),
/// or the old `.nav.json` where a world's are still that.
fn navmesh_path(map: &str, kind: PGNavmeshType) -> String {
    crate::scene_file::existing_asset(bevy_pg_nav::prelude::nav_path("game_map", map, navmesh_kind_name(kind)))
}

/// Water navmeshes (boats) are loaded this much further out (world units from the focus to a
/// map's edge) than the streamed chunks: they're small (a few hundred polygons a map, ~40 KB),
/// and boats far off need them to sail on to where they're going (out of sight) rather than
/// stopping at the edge of the land's navmeshes. Terrain navmeshes (big) stay with the chunks.
pub const WATER_NAVMESH_REACH: f32 = 1300.0;
/// A map's water navmesh stays until it's this much further off than the reach (a map on the
/// edge doesn't load and unload as the focus wavers about it).
const WATER_NAVMESH_KEEP: f32 = 400.0;

fn sync_navmeshes(
    mut commands: Commands,
    desired: Res<DesiredChunks>,
    mut loaded: ResMut<LoadedNavmeshes>,
    ass: Res<AssetServer>,
    maps: Res<MapsData>,
    settings: Res<ChunkStreaming>,
    focus: Query<(&GlobalTransform, Option<&Transform>, Has<ChildOf>), With<StreamingFocus>>,
) {
    let with_chunks: HashSet<String> = desired.0.keys().map(|id| id.map.clone()).collect();
    // Terrain navmeshes only near the focus (ChunkStreaming::navmesh_radius; the water ones are
    // as ever, below).
    let mut active = with_chunks.clone();
    if let (Some(radius), Ok((global, ..))) = (settings.navmesh_radius, focus.single()) {
        let at = global.translation().xz();
        active.retain(|map| {
            maps.data.get(map).is_some_and(|meta| {
                let centre = Vec2::new(meta.origin[0], meta.origin[2]);
                let half = Vec2::new(meta.chunks_count_x as f32 * meta.chunk_width, meta.chunks_count_y as f32 * meta.chunk_height) / 2.0;
                ((at - centre).abs() - half).max(Vec2::ZERO).length() <= radius
            })
        });
    }
    // The maps whose water is wanted too: within WATER_NAVMESH_REACH of the focus (to load), or
    // WATER_NAVMESH_KEEP more (to keep). Where the focus is: its own Transform when it has no
    // parent (a focus just spawned, e.g. a scenario's held one, has no GlobalTransform yet: it
    // would read as the world's origin, and every water navmesh round it would go).
    let mut wet: HashSet<String> = with_chunks.clone();
    let mut keep: HashSet<String> = with_chunks;
    if let Ok((global, local, parented)) = focus.single() {
        let at = match (local, parented) {
            (Some(t), false) => t.translation.xz(),
            _ => global.translation().xz(),
        };
        for (name, meta) in maps.data.iter() {
            let centre = Vec2::new(meta.origin[0], meta.origin[2]);
            let half = Vec2::new(meta.chunks_count_x as f32 * meta.chunk_width, meta.chunks_count_y as f32 * meta.chunk_height) / 2.0;
            let outside = ((at - centre).abs() - half).max(Vec2::ZERO).length();
            if outside <= WATER_NAVMESH_REACH {
                wet.insert(name.clone());
            }
            if outside <= WATER_NAVMESH_REACH + WATER_NAVMESH_KEEP {
                keep.insert(name.clone());
            }
        }
    } else {
        // (No one focus: keep what's loaded.)
        keep.extend(loaded.0.keys().map(|(m, _)| m.clone()));
    }
    let wanted = |map: &str, kind: PGNavmeshType| match kind {
        PGNavmeshType::Terrain => active.contains(map),
        PGNavmeshType::Water => wet.contains(map),
    };
    let kept = |map: &str, kind: PGNavmeshType| match kind {
        PGNavmeshType::Terrain => active.contains(map),
        PGNavmeshType::Water => keep.contains(map),
    };

    loaded.0.retain(|(map, kind), entity| {
        if kept(map, *kind) {
            true
        } else {
            commands.entity(*entity).despawn();
            false
        }
    });

    for map in wet.iter() {
        let map = map.clone();
        // Only the navmeshes the map lists (requesting a missing file logs an asset error);
        // older metas don't list them, so try every kind.
        let listed = maps.data.get(&map).and_then(|m| m.navmeshes.clone());
        for kind in NAVMESH_KINDS {
            if listed.as_ref().is_some_and(|l| !l.iter().any(|k| k == navmesh_kind_name(kind))) {
                continue;
            }
            if !wanted(&map, kind) {
                continue;
            }
            let key = (map.clone(), kind);
            if loaded.0.contains_key(&key) {
                continue;
            }
            let handle: Handle<PGNavmesh> = ass.load(navmesh_path(&map, kind));
            let entity = commands
                .spawn((
                    Name::new(format!("Navmesh {map} ({kind:?})")),
                    MapNavmesh(map.clone()),
                    NavmeshPending { handle, kind },
                ))
                .id();
            loaded.0.insert(key, entity);
        }
    }
}

/// Every frame: moves a finished navmesh from the asset into the entity.
fn attach_navmeshes(
    mut commands: Commands,
    ass: Res<AssetServer>,
    mut navmeshes: ResMut<Assets<PGNavmesh>>,
    offsets: Res<crate::types::MapOffsets>,
    pending: Query<(Entity, &MapNavmesh, &NavmeshPending)>,
) {
    for (entity, map, pending) in &pending {
        // Taken out of the assets rather than cloned (~20,000 polygons: ms on the main thread);
        // each map's navmesh has one entity.
        if let Some(mut navmesh) = navmeshes.remove(&pending.handle) {
            info!("{:?} navmesh for '{}' loaded", pending.kind, map.0);
            // Moved with its map (MapOffsets).
            if let Some(offset) = offsets.0.get(&map.0).filter(|o| **o != Vec3::ZERO) {
                navmesh.translate(*offset);
            }
            // Inserting PGNavmesh makes bevy_pg_nav tag it NavmeshTerrain / NavmeshWater.
            commands
                .entity(entity)
                .insert(navmesh)
                .remove::<NavmeshPending>();
        } else if matches!(ass.load_state(&pending.handle), LoadState::Failed(_)) {
            match pending.kind {
                PGNavmeshType::Terrain => warn!("Terrain navmesh for '{}' failed to load", map.0),
                // Maps without water have no water navmesh: not a problem.
                PGNavmeshType::Water => info!("No water navmesh for '{}'", map.0),
            }
            commands.entity(entity).remove::<NavmeshPending>();
        }
    }
}


#[derive(Resource)]
pub struct ChunkStreaming {
    /// A chunk is loaded when the focus is within this distance of its rectangle (world units).
    pub load_radius: f32,
    /// A loaded chunk is only dropped beyond this. Keep it larger than load_radius so
    /// walking along a border doesn't spawn and despawn the same chunk repeatedly.
    pub unload_radius: f32,
    /// Chunks farther than this from every focus are far chunks (ChunkLod::Far): coarse terrain,
    /// a plain water surface over their sea, and no scene file (no objects): much cheaper, for
    /// seeing far (e.g. a camera high up). None: every chunk in full.
    pub detail_radius: Option<f32>,
    /// Terrain navmeshes only for maps within this distance of the StreamingFocus (their edge).
    /// None: every map with chunks loaded. Water navmeshes don't change: every map with chunks
    /// loaded and every map within WATER_NAVMESH_REACH (boats' long routes).
    pub navmesh_radius: Option<f32>,
    /// At most this many chunks spawned a frame, the nearest first (the rest the next frames),
    /// so a big change of view doesn't stall one frame.
    pub spawn_budget: usize,
}

impl Default for ChunkStreaming {
    fn default() -> Self {
        Self { load_radius: 60.0, unload_radius: 80.0, detail_radius: None, navmesh_radius: None, spawn_budget: usize::MAX }
    }
}

/// How much of a chunk is loaded (ChunkStreaming::detail_radius).
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, Default)]
pub enum ChunkLod {
    /// Terrain, objects and water as exported.
    #[default]
    Full,
    /// Coarse terrain (a quarter of the quads a side) and a plain water surface; no objects.
    Far,
}

/// Terrain quads a side of a far chunk, for this many of a full one.
fn far_quads(quads: u32) -> u32 {
    (quads / 4).max(1)
}

#[derive(Clone, PartialEq, Eq, Hash, Debug)]
pub struct ChunkId {
    pub map: String,
    pub chunk: String,
}

/// The chunks wanted: their detail and their distance to the nearest focus.
#[derive(Resource, Default)]
pub struct DesiredChunks(HashMap<ChunkId, (ChunkLod, f32)>);

/// Chunks that exist right now: id -> root entity and detail.
#[derive(Resource, Default)]
pub struct LoadedChunks(HashMap<ChunkId, (Entity, ChunkLod)>);

#[derive(Component)]
pub struct Chunk(pub ChunkId);

#[derive(Component)]
pub struct ChunkTerrain;

#[derive(Component)]
pub struct ChunkObject;

/// On a chunk root until its scene JSON has loaded and its objects are spawned.
#[derive(Component)]
struct ChunkPending(Handle<SceneData>);

/// One terrain material per map (they differ by splat texture).
#[derive(Resource, Default)]
struct ChunkMaterials(HashMap<String, Handle<TerrainMaterial>>);

#[derive(Default, TypePath)]
pub struct SerializedMeshLoader;

impl AssetLoader for SerializedMeshLoader {
    type Asset = Mesh;
    type Settings = ();
    type Error = Box<dyn std::error::Error + Send + Sync>;

    async fn load(
        &self,
        reader: &mut dyn Reader,
        _settings: &(),
        _load_context: &mut LoadContext<'_>,
    ) -> Result<Mesh, Self::Error> {
        let mut bytes = Vec::new();
        reader.read_to_end(&mut bytes).await?;
        let serialized: SerializedMesh = serde_json::from_slice(&bytes)?;
        let mesh = MeshDeserializer::new().deserialize(serialized);
        Ok(mesh)
    }

    fn extensions(&self) -> &[&str] {
        &["mesh.json"]
    }
}


/// The map's terrain material: its splat texture if it has one, else unpainted (which looks like
/// the old plain white material tinted by vertex colours).
fn map_material(
    meta: &MapMeta,
    cache: &mut ChunkMaterials,
    ass: &AssetServer,
    layers: &TerrainLayers,
    images: &mut Assets<Image>,
    materials: &mut Assets<TerrainMaterial>,
) -> Handle<TerrainMaterial> {
    cache
        .0
        .entry(meta.name.clone())
        .or_insert_with(|| {
            let mut load = |file: &Option<String>| match file {
                Some(file) => ass
                    .load_builder()
                    .with_settings(splat_loader_settings)
                    .load(format!("game_map/{}/terrain/{file}", meta.name)),
                None => images.add(new_splat_image(1, 1)),
            };
            let splats = [load(&meta.splat_file), load(&meta.splat_file_2)];
            let ground = match &meta.ground_file {
                Some(file) => ass.load_builder().with_settings(ground_loader_settings).load(format!("game_map/{}/terrain/{file}", meta.name)),
                None => layers.no_ground.clone(),
            };
            materials.add(terrain_material_with_ground(layers, splats, ground))
        })
        .clone()
}

// ───────────────────────── locate ─────────────────────────

/// Minimum XZ corner of a chunk in world space.
/// ASSUMPTION: `location` is the min corner. It matches saved_loc and the first vertex (-12.5, -12.5)
/// of your example chunk. If it is the center, return `loc - size / 2.0` instead.
fn chunk_min_xz(chunk: &MapChunk, size: Vec2) -> Vec2 {
    Vec2::new(chunk.location[0], chunk.location[2]) - size / 2.0
}

fn distance_to_rect(point: Vec2, min: Vec2, size: Vec2) -> f32 {
    point.distance(point.clamp(min, min + size))
}

fn locate_chunks(
    focus: Single<&GlobalTransform, With<StreamingFocus>>,
    preload: Query<&GlobalTransform, (With<PreloadFocus>, Without<StreamingFocus>)>,
    maps: Res<MapsData>,
    settings: Res<ChunkStreaming>,
    loaded: Res<LoadedChunks>,
    mut desired: ResMut<DesiredChunks>,
) {
    let points: Vec<Vec2> = std::iter::once(focus.translation().xz())
        .chain(preload.iter().map(|t| t.translation().xz()))
        .collect();
    let mut next: HashMap<ChunkId, (ChunkLod, f32)> = HashMap::new();

    let reach = settings.load_radius.max(settings.unload_radius);
    for (map_name, meta) in &maps.data {
        let size = Vec2::new(meta.chunk_width, meta.chunk_height);
        let origin = Vec2::new(meta.origin[0], meta.origin[2]);
        // A map far from every focus: none of its chunks (quick, for worlds of many maps).
        let half = Vec2::new(meta.chunks_count_x as f32 * meta.chunk_width, meta.chunks_count_y as f32 * meta.chunk_height) / 2.0;
        if points.iter().all(|&p| distance_to_rect(p, origin - half, half * 2.0) > reach) {
            continue;
        }

        for chunk in &meta.chunks {
            let id = ChunkId { map: map_name.clone(), chunk: chunk.name.clone() };
            let min = origin + chunk_min_xz(chunk, size);
            let distance = points.iter().map(|&p| distance_to_rect(p, min, size)).fold(f32::INFINITY, f32::min);

            // Hysteresis: loaded chunks use the larger radius.
            let now = loaded.0.get(&id).map(|(_, lod)| *lod);
            let limit = if now.is_some() {
                settings.unload_radius
            } else {
                settings.load_radius
            };

            if distance <= limit {
                // Full within the detail radius (a full one stays full a little farther).
                let lod = match settings.detail_radius {
                    Some(r) if distance > r * if now == Some(ChunkLod::Full) { 1.15 } else { 1.0 } => ChunkLod::Far,
                    _ => ChunkLod::Full,
                };
                next.insert(id, (lod, distance));
            }
        }
    }

    // Only write on change (the distances move with the focus; what's wanted doesn't).
    let same = desired.0.len() == next.len()
        && next.iter().all(|(id, (lod, _))| desired.0.get(id).is_some_and(|(l, _)| l == lod));
    if !same {
        desired.0 = next;
    }
}

// ───────────────────────── redraw ─────────────────────────

fn redraw_chunks(
    mut commands: Commands,
    desired: Res<DesiredChunks>,
    mut loaded: ResMut<LoadedChunks>,
    maps: Res<MapsData>,
    settings: Res<ChunkStreaming>,
    ass: Res<AssetServer>,
    layers: Res<TerrainLayers>,
    mut cache: ResMut<ChunkMaterials>,
    mut images: ResMut<Assets<Image>>,
    mut materials: ResMut<Assets<TerrainMaterial>>,
    // Chunks wanted but not spawned yet (over the spawn budget): run again next frame.
    mut behind: Local<bool>,
) {
    if !desired.is_changed() && !*behind {
        return;
    }
    // Despawn chunks that are no longer wanted, or wanted in another detail. Despawn is
    // recursive and drops the handles, so the mesh and scene assets unload with them.
    loaded.0.retain(|id, (entity, lod)| {
        if desired.0.get(id).is_some_and(|(l, _)| l == lod) {
            true
        } else {
            commands.entity(*entity).despawn();
            false
        }
    });

    // Spawn chunks that are wanted but missing, the nearest first, up to the budget.
    let mut missing: Vec<(&ChunkId, ChunkLod, f32)> =
        desired.0.iter().filter(|(id, _)| !loaded.0.contains_key(*id)).map(|(id, (lod, d))| (id, *lod, *d)).collect();
    if missing.len() > settings.spawn_budget {
        missing.sort_by(|a, b| a.2.total_cmp(&b.2));
    }
    *behind = missing.len() > settings.spawn_budget;
    for (id, lod, _) in missing.into_iter().take(settings.spawn_budget) {
        let Some(meta) = maps.data.get(&id.map) else { continue };
        let Some(chunk) = meta.chunks.iter().find(|c| c.name == id.chunk) else { continue };

        let material = map_material(meta, &mut cache, &ass, &layers, &mut images, &mut materials);
        let root = spawn_chunk(&mut commands, &ass, material, meta, chunk, id, lod);
        loaded.0.insert(id.clone(), (root, lod));
    }
}

fn spawn_chunk(
    commands: &mut Commands,
    ass: &AssetServer,
    material: Handle<TerrainMaterial>,
    meta: &MapMeta,
    chunk: &MapChunk,
    id: &ChunkId,
    lod: ChunkLod,
) -> Entity {
    // ASSUMPTION: chunk files live next to the meta file: game_map/{map}/{file}.
    let base = format!("game_map/{}", meta.name);

    // The root sits at the map's origin; the terrain and objects are placed relative to it
    // (chunk.location and the scene's saved_loc are plane-local).
    let mut root = commands.spawn((
        Name::new(format!("Chunk {}", chunk.name)),
        Chunk(id.clone()),
        Transform::from_translation(Vec3::from(meta.origin)),
        // Hidden until its objects (the water) are in: the terrain is usually ready first, and
        // for a few frames the sea floor would show as dry sand. (A far chunk: until its terrain
        // and plain water are, build_heightmap_chunks.)
        Visibility::Hidden,
    ));
    if lod == ChunkLod::Full {
        let scene: Handle<SceneData> = ass.load(format!("{base}/scenes/{}", chunk.scene_file));
        root.insert(ChunkPending(scene));
    }
    let terrain = (ChunkTerrain, MeshMaterial3d(material), Transform::from_translation(Vec3::from(chunk.location)));
    match &meta.heightmap {
        // The mesh is built from the map's heightmap once it's loaded (build_heightmap_chunks).
        Some(hm) => {
            // CPU-side only: the heights become a mesh, the image itself is never drawn.
            let cpu_only = |s: &mut ImageLoaderSettings| {
                s.is_srgb = false;
                s.asset_usage = RenderAssetUsages::MAIN_WORLD;
            };
            let heights = ass.load_builder().with_settings(cpu_only).load(format!("{base}/terrain/{}", hm.file));
            let colors = hm.colors_file.as_ref().map(|f| ass.load_builder().with_settings(cpu_only).load(format!("{base}/terrain/{f}")));
            let root_id = root.id();
            root.with_child((
                terrain,
                ChunkHeightmapPending {
                    map: meta.name.clone(),
                    heights,
                    colors,
                    x: chunk.local_x_index,
                    z: chunk.local_y_index,
                    far: (lod == ChunkLod::Far).then_some(root_id),
                },
            ));
        }
        None => {
            // DEPRECATED older export: one mesh file per chunk (SerializedMeshLoader). Kept so
            // those maps still load until they're re-exported.
            let mesh: Handle<Mesh> = ass.load(format!("{base}/terrain/{}", chunk.terrain_file));
            root.with_child((terrain, Mesh3d(mesh)));
        }
    }
    root.id()
}

/// On a chunk's terrain until its mesh is built from the map's heightmap.
#[derive(Component)]
struct ChunkHeightmapPending {
    map: String,
    heights: Handle<Image>,
    colors: Option<Handle<Image>>,
    x: u32,
    z: u32,
    /// A far chunk (ChunkLod::Far): its root, shown once the coarse terrain (and a plain water
    /// surface over its sea) is built.
    far: Option<Entity>,
}

/// A map's heightmap (and colours) decoded once for all its chunks (decoding is the costly part).
#[derive(Default)]
struct DecodedMaps(HashMap<String, (AssetId<Image>, std::sync::Arc<Vec<f32>>, Option<std::sync::Arc<Vec<[f32; 4]>>>)>);

fn build_heightmap_chunks(
    mut commands: Commands,
    ass: Res<AssetServer>,
    maps: Res<MapsData>,
    images: Res<Assets<Image>>,
    mut meshes: ResMut<Assets<Mesh>>,
    water_data: Option<Res<crate::water::WaterData>>,
    pending: Query<(Entity, &ChunkHeightmapPending, &Transform)>,
    mut decoded: Local<DecodedMaps>,
    mut far_water: Local<Option<Handle<Mesh>>>,
    mut terrain: ResMut<bevy_pg_nav::prelude::TerrainHeights>,
) {
    if pending.is_empty() {
        // Nothing to build: let the decoded copies go.
        if !decoded.0.is_empty() {
            decoded.0.clear();
        }
        return;
    }
    for (entity, pending, transform) in &pending {
        let Some(hm) = maps.data.get(&pending.map).and_then(|m| m.heightmap.as_ref()) else {
            commands.entity(entity).remove::<ChunkHeightmapPending>();
            continue;
        };
        let failed = |h: &Handle<Image>| matches!(ass.load_state(h), LoadState::Failed(_));
        if failed(&pending.heights) {
            warn!("Heightmap of map '{}' failed to load", pending.map);
            commands.entity(entity).remove::<ChunkHeightmapPending>();
            continue;
        }
        let Some(image) = images.get(&pending.heights) else { continue }; // still loading
        let fresh = decoded.0.get(&pending.map).is_none_or(|(id, ..)| *id != pending.heights.id());
        if fresh {
            let colors = match &pending.colors {
                Some(handle) if failed(handle) => None, // fall back to white
                Some(handle) => match images.get(handle) {
                    Some(image) => decode_colors(image, hm).map(std::sync::Arc::new),
                    None => continue, // still loading
                },
                None => None,
            };
            let Some(heights) = decode_heights(image, hm) else {
                warn!("Heightmap of map '{}' has an unexpected format or size", pending.map);
                commands.entity(entity).remove::<ChunkHeightmapPending>();
                continue;
            };
            // Its ground kept for feet on the terrain (bevy_pg_nav TerrainHeights).
            if let Some(meta) = maps.data.get(&pending.map) {
                terrain.insert(&pending.map, map_ground(hm, &heights, Vec3::from(meta.origin)));
            }
            decoded.0.insert(pending.map.clone(), (pending.heights.id(), std::sync::Arc::new(heights), colors));
        }
        let (_, heights, colors) = &decoded.0[&pending.map];
        // Vertices relative to the chunk terrain's own position (its `location`).
        let step = if pending.far.is_some() { (hm.chunk_quads.max(1) / far_quads(hm.chunk_quads)).max(1) } else { 1 };
        let mesh = chunk_mesh_lod(hm, heights, colors.as_deref().map(|c| c.as_slice()), pending.x, pending.z, transform.translation, step);
        if let Some(root) = pending.far {
            // A plain water surface over the far chunk's sea (the full chunk's comes from its scene).
            let (lo, hi, below) = mesh_extent(&mesh);
            if below < crate::water::open_sea::WATER_LEVEL - transform.translation.y {
                let quad = far_water.get_or_insert_with(|| meshes.add(Plane3d::default().mesh().size(1.0, 1.0).build())).clone();
                let size = hi - lo;
                let mut water = commands.spawn((
                    ChunkObject,
                    Name::new("water (far)"),
                    WaterChunk { dims: size, ..default() },
                    Mesh3d(quad),
                    NotShadowCaster,
                    Transform::from_translation(Vec3::new(
                        transform.translation.x + (lo.x + hi.x) / 2.0,
                        crate::water::open_sea::WATER_LEVEL,
                        transform.translation.z + (lo.y + hi.y) / 2.0,
                    ))
                    .with_scale(Vec3::new(size.x, 1.0, size.y)),
                    ChildOf(root),
                ));
                if let Some(data) = &water_data {
                    water.insert(MeshMaterial3d(data.material.clone()));
                }
            }
            commands.entity(root).insert(Visibility::Inherited);
        }
        commands.entity(entity).insert(Mesh3d(meshes.add(mesh))).remove::<ChunkHeightmapPending>();
    }
}

/// A map's ground in world space from its decoded heights (the padded grid), the samples the
/// chunk meshes stand on, at the map's `origin`.
pub fn map_ground(hm: &crate::terrain::heightmap::MapHeightmap, heights: &[f32], origin: Vec3) -> bevy_pg_nav::prelude::Ground {
    let (n, stride, apron) = (hm.samples as usize, hm.stride(), hm.apron as usize);
    let y = (0..n * n).map(|k| heights[(k / n + apron) * stride + k % n + apron] + origin.y).collect();
    let lo = origin.xz() + hm.local_xz(0, 0);
    bevy_pg_nav::prelude::Ground { lo, step: hm.spacing(), nx: n, nz: n, y }
}

/// A mesh's XZ extent (min, max) and its lowest Y.
fn mesh_extent(mesh: &Mesh) -> (Vec2, Vec2, f32) {
    let (mut lo, mut hi, mut below) = (Vec2::splat(f32::MAX), Vec2::splat(f32::MIN), f32::MAX);
    if let Some(bevy::mesh::VertexAttributeValues::Float32x3(positions)) = mesh.attribute(Mesh::ATTRIBUTE_POSITION) {
        for p in positions {
            lo = lo.min(Vec2::new(p[0], p[2]));
            hi = hi.max(Vec2::new(p[0], p[2]));
            below = below.min(p[1]);
        }
    }
    (lo, hi, below)
}

// ───────────────────────── objects ─────────────────────────

/// Mesh and fallback material shared by all water planes (a subdivided 1 x 1 plane scaled to its size).
#[derive(Default)]
struct WaterAssets(Option<(Handle<Mesh>, Handle<StandardMaterial>)>);

fn spawn_chunk_objects(
    mut commands: Commands,
    ass: Res<AssetServer>,
    scenes: Res<Assets<SceneData>>,
    pending: Query<(Entity, &ChunkPending)>,
    water_data: Option<Res<crate::water::WaterData>>,
    mut meshes: ResMut<Assets<Mesh>>,
    mut materials: ResMut<Assets<StandardMaterial>>,
    mut water: Local<WaterAssets>,
) {
    let (water_mesh, water_material) = water
        .0
        .get_or_insert_with(|| {
            (
                // Subdivided for the waves: 32 quads a side, ~1.5 units apart on a 50 x 50 chunk.
                meshes.add(Plane3d::default().mesh().size(1.0, 1.0).subdivisions(crate::water::WATER_CHUNK_QUADS - 1).build()),
                materials.add(StandardMaterial {
                    base_color: Color::srgba(0.1, 0.35, 0.55, 0.8),
                    alpha_mode: AlphaMode::Blend,
                    perceptual_roughness: 0.1,
                    ..default()
                }),
            )
        })
        .clone();
    for (root, pending) in &pending {
        let Some(scene) = scenes.get(&pending.0) else {
            if matches!(ass.load_state(&pending.0), LoadState::Failed(_)) {
                warn!("Chunk scene failed to load for {root}");
                commands.entity(root).remove::<ChunkPending>().insert(Visibility::Inherited);
            }
            continue; // still loading
        };

        commands
            .entity(root)
            .with_children(|parent| {
                let origin = Vec3::from(scene.saved_loc);
                for objects in scene.objects.values() {
                    for obj in objects {
                        let transform = Transform {
                            translation: origin + Vec3::from(obj.location),
                            // ASSUMPTION: Euler XYZ radians. Match whatever your editor saves.
                            rotation: Quat::from_euler(
                                EulerRot::XYZ,
                                obj.rotation[0],
                                obj.rotation[1],
                                obj.rotation[2],
                            ),
                            scale: Vec3::from(obj.scale),
                        };

                        let mut entity = parent.spawn((
                            ChunkObject,
                            transform,
                            Visibility::default(),
                            obj.editor_asset.clone(),
                        ));

                        match &obj.editor_asset {
                            EditorAsset::Scene(name) => {
                                // PLACEHOLDER: use your existing model-spawning code.
                                // The path and the component name (SceneRoot in older Bevy,
                                // WorldAssetRoot in newer ones) depend on your setup.
                                entity.insert(WorldAssetRoot(ass.load(
                                    GltfAssetLabel::Scene(0).from_asset(format!("objects/{name}.glb")),
                                )));
                            }
                            EditorAsset::Water => {
                                // Exported with scale = its size (x, 1, z), so a unit plane fits.
                                let dims = Vec2::new(obj.scale[0], obj.scale[2]);
                                entity.insert((
                                    WaterChunk { dims, ..default() },
                                    Name::new("water"),
                                    Mesh3d(water_mesh.clone()),
                                    NotShadowCaster,
                                    // The waves lift and push the surface out of the flat plane's
                                    // bounds: culled by those, a chunk just off the screen's edge
                                    // left a gap where its waves should have been (the sea floor
                                    // showing at the bottom of the screen in a gale).
                                    bevy::camera::visibility::NoFrustumCulling,
                                ));
                                match &water_data {
                                    Some(data) => { entity.insert(MeshMaterial3d(data.material.clone())); }
                                    None => { entity.insert(MeshMaterial3d(water_material.clone())); }
                                }
                            }
                            EditorAsset::Marker(name) => match crate::types::marker_id(name) {
                                // Turned into locations and ports by the game (it watches for
                                // new `Marker`s); its world position is its GlobalTransform.
                                Some(id) => {
                                    let mut marker = crate::types::Marker::new(id);
                                    if let Some(data) = &obj.data {
                                        marker.data.extend(data.iter().map(|(k, v)| (k.clone(), v.clone())));
                                    }
                                    entity.insert((marker, Name::new(name.clone())));
                                }
                                None => warn!("Unknown marker '{name}' in a chunk scene, skipped"),
                            },
                            _ => {
                                // TODO: Spawner. Hand off to the code that builds them from
                                // obj.data in your current scene loader.
                            }
                        }
                    }
                }
            })
            .remove::<ChunkPending>()
            .insert(Visibility::Inherited);
    }
}

#[cfg(test)]
mod ground_tests {
    use super::*;
    use crate::terrain::heightmap::{chunk_mesh, MapHeightmap};
    use bevy::mesh::{Indices, VertexAttributeValues};

    /// The ground kept for feet is the terrain drawn: at every chunk vertex, and inside every
    /// triangle (the same diagonal).
    #[test]
    fn map_ground_is_the_chunk_meshes() {
        let hm = MapHeightmap {
            file: String::new(), colors_file: None, samples: 9, apron: 1, width: 16.0, depth: 16.0,
            height_min: 0.0, height_max: 1.0, chunk_quads: 4, water_look_file: None, water_flow_file: None,
        };
        let stride = hm.stride();
        let heights: Vec<f32> = (0..stride * stride).map(|k| (((k % stride) * 7 + (k / stride) * 13) % 5) as f32 * 0.3).collect();
        let origin = Vec3::new(100.0, 2.0, -40.0);
        let ground = map_ground(&hm, &heights, origin);
        let center = Vec3::new(-4.0, 0.0, 4.0);
        let mesh = chunk_mesh(&hm, &heights, None, 0, 1, center);
        let Some(VertexAttributeValues::Float32x3(pos)) = mesh.attribute(Mesh::ATTRIBUTE_POSITION) else { panic!() };
        let world: Vec<Vec3> = pos.iter().map(|p| Vec3::from(*p) + center + origin).collect();
        for p in &world {
            let (h, _) = ground.on_mesh(p.xz()).unwrap();
            assert!((h - p.y).abs() < 1e-4, "at {p}: {h}");
        }
        let Some(Indices::U32(idx)) = mesh.indices() else { panic!() };
        for t in idx.chunks(3) {
            let [a, b, c] = [world[t[0] as usize], world[t[1] as usize], world[t[2] as usize]];
            let m = (a + b + c) / 3.0;
            let (h, _) = ground.on_mesh(m.xz()).unwrap();
            assert!((h - m.y).abs() < 1e-4, "inside {m}: {h}");
        }
    }
}
