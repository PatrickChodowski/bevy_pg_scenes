use bevy::prelude::*;
use bevy::platform::collections::HashMap;
use serde::{Serialize, Deserialize};
use bevy::mesh::SerializedMesh;
use bevy_pg_core::prelude::{EditorAsset, AABB};



#[derive(Resource)]
pub struct LoadSaveResources {
    pub loaded_entities:        bool,
    pub loaded_resources:       bool,
    pub handle_save_entities:   Handle<DynamicWorld>
}

impl LoadSaveResources {
    pub fn ready(&self) -> bool {
        self.loaded_entities & self.loaded_resources
    }
}

#[derive(Component, Default, Clone)]
pub struct StreamingFocus;

/// Extra points the terrain chunks also stream around (with the same radius as the
/// StreamingFocus), e.g. to load ground ahead of a teleport. Only chunks and their terrain
/// navmeshes: the water and the sea follow the StreamingFocus alone. Any number of them.
#[derive(Component, Default, Clone)]
pub struct PreloadFocus;


#[derive(Serialize, Deserialize, Clone, Debug, bevy::asset::Asset, bevy::reflect::TypePath)]
pub struct MapChunk {
    pub name: String,
    pub terrain_file: String,
    pub scene_file: String,
    pub location: [f32; 3],
    pub local_x_index: u32,
    pub local_y_index: u32,
}

#[derive(Serialize, Deserialize, Clone, Debug, bevy::asset::Asset, bevy::reflect::TypePath)]
pub struct MapMeta {
    pub name: String,
    pub chunks_count_x: u32,
    pub chunks_count_y: u32,
    pub chunk_width: f32,
    pub chunk_height: f32,
    pub chunks: Vec<MapChunk>,
    /// Terrain texture weights for the whole map (next to the chunk meshes in terrain/).
    /// None = unpainted. Chunk meshes keep the full plane's UVs, so they all sample this one image.
    #[serde(default)]
    pub splat_file: Option<String>,
    /// Weights of layers 4..7 (second splat texture). None = none of those layers is painted.
    #[serde(default)]
    pub splat_file_2: Option<String>,
    /// The ground's real colour (from satellite pictures, in terrain/), which recolours the
    /// layers. None = the layers' own colours.
    #[serde(default)]
    pub ground_file: Option<String>,
    /// World position of the plane the map was exported from. Chunk `location`s and scene objects
    /// are relative to it, so several maps (e.g. heightmap tiles) can sit side by side.
    /// Navmeshes are already in world space. Missing in older exports = the origin.
    #[serde(default)]
    pub origin: [f32; 3],
    /// Terrain as one heightmap; chunk meshes are built from it at load time. None = older
    /// export with one mesh file per chunk (`MapChunk::terrain_file`).
    #[serde(default)]
    pub heightmap: Option<crate::terrain::heightmap::MapHeightmap>,
    /// Navmesh kinds this map has files for ("terrain", "water"), kept up to date by the editor.
    /// None = older export: the game tries every kind.
    #[serde(default)]
    pub navmeshes: Option<Vec<String>>,
}

#[derive(Resource, Default)]
pub struct MapsData {
    pub data: HashMap<String, MapMeta>
}

/// Moves maps as they load: a map's offset (world units) is added to its MapMeta::origin
/// (so its terrain, water and objects) and to its navmeshes' points. Set it before the map
/// goes in the GameMap. E.g. to keep a far-off part of the world near the origin, where 32-bit
/// floats are precise. Maps without an entry stay where they are.
#[derive(Resource, Default)]
pub struct MapOffsets(pub HashMap<String, Vec3>);

// Contains Scene names with positions
// GameMap holds information in what position what map/scene should load
//
#[derive(Debug, Clone, Serialize, Deserialize, bevy::asset::Asset, bevy::reflect::TypePath, Resource)]
pub struct GameMap {
    pub data: Vec<GameMapEntry>,
}


#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct GameMapEntry {
    pub loc: Vec3,
    pub tiles_count: u8, // Number of tiles in one axis (total_tiles_count = tiles_count^2). Its Square
    pub tiles_size: f32, // Single tile size (width=height)
    // pub tile: Tile,
    pub name: String,
    #[serde(skip)]
    pub aabb:       AABB
}


/// DEPRECATED: the old whole-plane `{name}.mesh.json` export. Maps are exported as heightmaps
/// now (`MapMeta::heightmap`); this only remains so the editor can open old exports to
/// re-export them.
#[derive(Debug, Clone, Serialize, Deserialize, bevy::asset::Asset, bevy::reflect::TypePath)]
pub struct PGSerializedMesh {
    pub saved_loc:  Vec3,
    pub name: String,
    pub width: f32,
    pub height: f32,
    pub subdivisions: u32,
    pub data: SerializedMesh
}

impl PGSerializedMesh {
    pub fn load(path: &str) -> std::io::Result<(Mesh, f32, f32, u32, String)> {
        let json = std::fs::read_to_string(path)?;
        let serialized: PGSerializedMesh = serde_json::from_str(&json)
            .map_err(|e| std::io::Error::new(std::io::ErrorKind::InvalidData, e))?;
        return Ok((
            serialized.data.into_mesh(), 
            serialized.width, 
            serialized.height, 
            serialized.subdivisions, 
            serialized.name
        ));
    }
}


#[derive(Debug, Clone, Serialize, Deserialize, bevy::asset::Asset, bevy::reflect::TypePath)]
pub struct SceneData {
    pub saved_loc:   Vec3,  // Origin point of scene
    /// Written sorted by name ([`sorted_objects`]): the same scene gives the same file, so a tool
    /// that rewrites a scene changes only what it changed (a HashMap's order is new each run:
    /// regenerating a few towns' people rewrote ~1700 files as pure reordering).
    #[serde(serialize_with = "sorted_objects")]
    pub objects:  HashMap<Name, Vec<SceneObjectData>>
}

fn sorted_objects<S: serde::Serializer>(objects: &HashMap<Name, Vec<SceneObjectData>>, s: S) -> Result<S::Ok, S::Error> {
    use serde::ser::SerializeMap;
    let mut keys: Vec<&Name> = objects.keys().collect();
    keys.sort_by(|a, b| a.as_str().cmp(b.as_str()));
    let mut map = s.serialize_map(Some(keys.len()))?;
    for k in keys {
        map.serialize_entry(k, &objects[k])?;
    }
    map.end()
}

#[derive(Deserialize, Serialize, Debug, Clone, Copy, Component, Default)]
pub struct AssignComponents;

#[derive(Reflect, Debug)]
pub enum AssetSourceType{
    MeshMaterial,
    Scene
}

#[derive(Component, Reflect, Debug)]
#[reflect(Component)]
pub struct AssetSource {
    pub path: String,
    pub typ:  AssetSourceType
}

impl AssetSource {
    pub fn new_mm(path: String) -> Self {
        AssetSource{path, typ: AssetSourceType::MeshMaterial}
    }
    pub fn new_scene(path: String) -> Self {
        AssetSource{path, typ: AssetSourceType::Scene}
    }
}

// All non moving/non spawnees entities: Buildings, Props, Markers, Water
#[derive(Component, Reflect, Default, Clone)]
pub struct Static;


#[derive(Debug, Clone, Serialize, Deserialize, bevy::asset::Asset, bevy::reflect::TypePath)]
pub struct SceneObjectData {
    pub editor_asset: EditorAsset,
    pub location:     Vec3,
    pub rotation:     Vec3,
    pub scale:        Vec3,
    /// Holds NPC Type etc. Written sorted by key, as [`SceneData::objects`].
    #[serde(serialize_with = "sorted_data")]
    pub data:         Option<HashMap<String,String>>
} 

fn sorted_data<S: serde::Serializer>(data: &Option<HashMap<String, String>>, s: S) -> Result<S::Ok, S::Error> {
    data.as_ref().map(|d| d.iter().collect::<std::collections::BTreeMap<_, _>>()).serialize(s)
}
impl SceneObjectData {
    pub fn transform(&self, origin: &Vec3) -> Transform {
        Transform::from_translation(self.location + origin)
                  .with_rotation(Quat::from_euler(EulerRot::XYZ, self.rotation.x, self.rotation.y, self.rotation.z))
                  .with_scale(self.scale)
    }
}


#[derive(Component, Reflect)]
pub struct Spawnee;


#[derive(Component, Reflect, Clone)]
pub struct Spawner {
    pub id:     usize,
    pub data:   HashMap<String, String>, // contain any key value data that might be useful to pass from editor to game
    pub active: bool
}

impl Spawner {
    pub fn new(id: usize) -> Self {
        Spawner{id, active: true, data: HashMap::new()}
    }
    pub fn add(&mut self, k: String, v: String) -> Self {
        self.data.insert(k, v);
        self.clone()
    }
}

impl Default for Spawner {
    fn default() -> Self {
        Spawner { id: 0, data: HashMap::new(), active: true}
    }
}



#[derive(Component, Reflect, Clone)]
pub struct Marker {
    pub id: usize,
    pub data:   HashMap<String, String>, // contain any key value data that might be useful to pass from editor to game
    pub processed: bool
}
#[derive(Component, Reflect)]
pub struct Markee; // Result of Markers processing

// Marker kinds, shared by the editor and the game. An `EditorAsset::Marker(name)` becomes a
// `Marker` with the id for its name.
pub const MARKER_LOCATION: usize = 0;
pub const MARKER_ENTRYPORT: usize = 1;
pub const MARKER_EXITPORT: usize = 2;
/// A townsperson the game spawns there (the editor's settlement generator places them).
pub const MARKER_NPC: usize = 3;
/// A fire (a town's plaza fire): the game builds and lights it there (lit from dusk to dawn).
pub const MARKER_FIRE: usize = 4;
/// A berth: where a ship lies alongside a pier (the marker at the pier's side; `MARKER_BOW`,
/// `MARKER_OUT` and its scale, the biggest ship it takes, say how she lies).
pub const MARKER_BERTH: usize = 5;

/// `Marker::id` for an `EditorAsset::Marker` name; None for an unknown name.
pub fn marker_id(name: &str) -> Option<usize> {
    match name {
        "Marker_Locations" => Some(MARKER_LOCATION),
        "Marker_EntryPort" => Some(MARKER_ENTRYPORT),
        "Marker_ExitPort" => Some(MARKER_EXITPORT),
        "Marker_NPC" => Some(MARKER_NPC),
        "Marker_Fire" => Some(MARKER_FIRE),
        "Marker_Berth" => Some(MARKER_BERTH),
        _ => None,
    }
}

/// A marker's radius in world units: its X scale. The editor draws it as a cylinder of
/// radius 1 scaled by its transform, so what it shows is what the game uses.
pub fn marker_radius(scale: Vec3) -> f32 {
    scale.x
}

// Keys of `Marker::data` (and of the marker's `SceneObjectData::data`).
/// The location's name.
pub const MARKER_NAME: &str = "Name";
/// On a port marker: the name of the city it belongs to (else: the city whose circle it's in).
pub const MARKER_CITY: &str = "city";
/// On a berth marker: the way a ship's bow points lying there, and the way out from the pier to
/// where she lies ("x,z", unit vectors).
pub const MARKER_BOW: &str = "bow";
pub const MARKER_OUT: &str = "out";
/// Settlement tier (1 = major centre).
pub const MARKER_TIER: &str = "tier";
/// On an NPC marker (`MARKER_CITY` names its town; its radius is how far it wanders):
/// a key unique in the world (the same every time its chunk streams in),
pub const MARKER_NPC_ID: &str = "npc";
/// what they do there (the game's NPC type: Chieftain, Warrior, Merchant, Generic, ...),
pub const MARKER_ROLE: &str = "role";
/// how they're addressed (Jarl, King, Bishop, ...; leaders mostly),
pub const MARKER_TITLE: &str = "title";
/// "stand" (stays put, facing `MARKER_YAW`) or "wander" (strolls about within the radius),
pub const MARKER_BEHAVIOUR: &str = "behaviour";
/// their idle animation (by name, e.g. "LookingAround"; the game's default if missing),
pub const MARKER_IDLE: &str = "idle";
/// and which way they face: radians about Y, 0 = towards +Z.
pub const MARKER_YAW: &str = "yaw";
/// Who placed it: "settlements" for markers placed from the settlement list (the editor's bulk
/// import replaces those), absent for hand-placed ones.
pub const MARKER_SOURCE: &str = "source";

impl Marker {
    pub fn new(id: usize) -> Self {
        Marker{id, processed: false, data: HashMap::new()}
    }
    pub fn add(&mut self, k: String, v: String) -> Self {
        self.data.insert(k, v);
        self.clone()
    }

}

impl Default for Marker {
    fn default() -> Self {
        Marker { id: 0, processed: false, data: HashMap::new()}
    }
}
