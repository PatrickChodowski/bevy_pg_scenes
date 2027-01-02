
use bevy::color::palettes::css::BLUE;
use bevy::prelude::*;
use bevy::pbr::{ExtendedMaterial, MaterialExtension};
use bevy::reflect::Reflect;
use bevy::light::NotShadowCaster;
use bevy::render::render_resource::*;
use bevy::shader::ShaderRef;
use bevy::asset::embedded_asset;
use libm::sinf;
use bevy_pg_core::prelude::{EditorAsset, WaterChunk};

pub mod depth;
pub mod lid;
pub mod open_sea;
pub mod posts;
pub mod rivers;
pub mod waves;
use crate::water::depth::WaterdepthPlugin;
use crate::water::open_sea::OpenSeaPlugin;

pub struct WaterPlugin;

impl Plugin for WaterPlugin {
    fn build(&self, app: &mut App) {
        embedded_asset!(app, "water.wesl");
        app
        .insert_resource(WaveUpdate::new())
        .init_resource::<WaterSplashes>()
        .init_resource::<HullFoam>()
        // The sea follows the wind (`follow_wind`). WeatherPlugin drives it; without that plugin
        // (e.g. the editor) the wind stays at its default, a steady moderate breeze.
        .init_resource::<crate::weather::Wind>()
        .add_plugins(MaterialPlugin::<WaterMaterial> {
            ..default()
        })
        // .add_systems(Update, animate_water.run_if(in_state(GameState::Play)))
        .add_plugins(WaterdepthPlugin)
        .add_plugins(lid::LidPlugin)
        .add_plugins(OpenSeaPlugin)
        .add_plugins(rivers::RiverWaterPlugin)
        .add_plugins(posts::plugin)
        .add_systems(PostUpdate, update_water_chunk_data)
        .init_resource::<SeaIce>()
        .init_resource::<SeaDrift>()
        .add_systems(Update, (follow_wind, apply_ice, track_streaming_focus, apply_drift, run_thrown))
        .init_resource::<ThrownWaves>()
        .add_systems(Startup, setup_water_material)
        // After transforms are final, and before the asset events are flushed: a material change made
        // after that flush only reaches the renderer next frame, so the hull foam lagged the boat.
        .add_systems(PostUpdate, update_wakes
            .after(bevy::transform::TransformSystems::Propagate)
            .before(bevy::asset::AssetEventSystems))
        ;


    }
}

const WATER_SHADER: &str = "embedded://bevy_pg_scenes/water/water.wesl";

/// The shared water material ([`WaterData`], used by [`nice_water`] and by the chunk streamer
/// for exported water), unless the app made its own. Shoreline foam is off
/// (`water_height` outside 0..1): it needs the depth camera of `setup_water_depth`, which only
/// works for a single big water plane.
fn setup_water_material(
    mut commands: Commands,
    existing: Option<Res<WaterData>>,
    depth: Option<Res<crate::water::depth::WakeDepthTextures>>,
    mut materials: ResMut<Assets<WaterMaterial>>,
) {
    if existing.is_some() {
        return;
    }
    let material = materials.add(WaterMaterial {
        base: StandardMaterial {
            perceptual_roughness: 0.1,
            alpha_mode: AlphaMode::Blend,
            ..default()
        },
        extension: WaterMaterialExtension {
            scale: Vec2::ONE,
            water_height: 2.0,
            depth_texture: depth.map(|d| d.main_depth.clone()),
            wakes: WakeUniform::default(),
            open_sea: None,
            sea: SeaUniform::default(),
            river_look: None,
            river_flow: None,
        },
    });
    commands.insert_resource(WaterData { material, animate_height: false });
}

fn update_water_chunk_data(
    mut query: Query<(&mut WaterChunk, &Transform), Changed<Transform>>
){
    for (mut chunk, transform) in query.iter_mut(){

        if chunk.just_spawned {
            chunk.just_spawned = false;
        } else {
            if transform.scale.x != chunk.dims.x {
                chunk.dims.x = transform.scale.x;
            }
            if transform.scale.z != chunk.dims.y {
                chunk.dims.y = transform.scale.z;
            }
        }
    }
}


#[derive(Clone, Resource)]
pub struct WaterData{
    pub material: Handle<WaterMaterial>,
    pub animate_height: bool
}


pub fn base_water_scene(
    loc:               &Vec3,
    dims:              &Vec2,
) -> impl Scene {
    
    let transform = Transform::from_translation(*loc);
    let asset = EditorAsset::Water;

    return bsn! {
        WaterChunk{dims: {*dims}}
        transform
        Name::from("water")
        NotShadowCaster
        asset
    }
}

pub fn nice_water(
    loc:              &Vec3,
    dims:             &Vec2,
    water_material:   Handle<WaterMaterial>,
) -> impl Scene {
    bsn! {
        @base_water_scene(loc, dims)
        MeshMaterial3d<WaterMaterial>(water_material)
        Mesh3d(asset_value(water_plane(*dims)))
        // (The waves move the surface out of the plane's bounds: see follower's water chunks.)
        bevy::camera::visibility::NoFrustumCulling
    }
}

/// World units between the water mesh's vertices: the waves bend the surface, so it needs them
/// (the shortest wave is about 9 units long).
pub const WATER_VERTEX_SPACING: f32 = 1.5;

/// Quads per side of the (unit, scaled) water plane the chunk streamer uses.
pub const WATER_CHUNK_QUADS: u32 = 32;

/// A water plane of `size`, subdivided for the waves.
pub fn water_plane(size: Vec2) -> Mesh {
    let quads = (size.max_element() / WATER_VERTEX_SPACING).ceil().clamp(1.0, 256.0) as u32;
    Plane3d::default().mesh().size(size.x, size.y).subdivisions(quads - 1).build()
}

pub fn simple_water(
    loc:               &Vec3,
    dims:              &Vec2
) -> impl Scene {

    bsn! {
        @base_water_scene(loc, dims)
        MeshMaterial3d::<StandardMaterial>(asset_value(Color::from(BLUE).with_alpha(1.0)))
        Mesh3d(asset_value(Plane3d::default().mesh().size(dims.x, dims.y)))
    }
}

#[derive(Resource)]
pub struct WaveUpdate {
    pub timer: Timer,
    pub last_factor: f32
} 
impl WaveUpdate {
    fn new() ->  Self {
        WaveUpdate { timer: Timer::from_seconds(0.016, TimerMode::Repeating), last_factor: 0.0}
    }
}


// (Off: its system's commented out in the plugin above.)
#[allow(dead_code)]
fn animate_water(
    time:      Res<Time>,
    mut water: Query<&mut Transform, With<WaterChunk>>,
    mut wave:  ResMut<WaveUpdate>,
    water_data: Res<WaterData>
){
    if !water_data.animate_height {
        return
    }
    wave.timer.tick(time.delta());
    if wave.timer.just_finished(){
        let factor_y = sinf(time.elapsed_secs())*0.018;
        wave.last_factor = factor_y;
        for mut transform in water.iter_mut(){
            transform.translation.y += factor_y;
        }
    }
}


pub type WaterMaterial = ExtendedMaterial<StandardMaterial, WaterMaterialExtension>;



#[derive(Asset, AsBindGroup, Reflect, Debug, Clone)]
pub struct WaterMaterialExtension {

    #[uniform(100)]
    pub scale: Vec2,

    #[uniform(101)]
    pub water_height: f32,

    #[texture(102, sample_type = "depth")]
    #[sampler(103, sampler_type = "comparison")]
    pub depth_texture: Option<Handle<Image>>,

    /// Boats (anything with `Wakes`) near the camera: foam around their hulls and behind them
    /// (updated every frame by `update_wakes`).
    #[uniform(104)]
    pub wakes: WakeUniform,

    /// Distance to land over the world (R8: world units / `open_sea::DIST_UNIT`), baked by
    /// `open_sea`: the waves grow with it.
    #[texture(105)]
    #[sampler(106)]
    pub open_sea: Option<Handle<Image>>,

    #[uniform(107)]
    pub sea: SeaUniform,

    /// River and lake water over the world (water::rivers): colour and weight, flow and
    /// turbidity. Where `SeaUniform::rivers` says.
    #[texture(108)]
    #[sampler(109)]
    pub river_look: Option<Handle<Image>>,
    #[texture(110)]
    #[sampler(111)]
    pub river_flow: Option<Handle<Image>>,
}

/// Open sea waves.
#[derive(ShaderType, Reflect, Debug, Clone)]
pub struct SeaUniform {
    /// The `open_sea` texture's world rect: min x, min z, 1 / width, 1 / depth.
    pub rect: Vec4,
    /// Distance from land (world units) where the waves start, and where they're full size.
    pub calm_distance: f32,
    pub open_distance: f32,
    /// Wave size at full open sea (1 = the shader's wave set as designed; much more and the
    /// crests fold over). Set from the wind's strength by `follow_wind`.
    pub wave_scale: f32,
    /// 1 once the `open_sea` texture is baked; 0 = all water is coastal (flat).
    pub enabled: f32,
    /// The swell: direction it rolls towards (radians, like `Wind::direction`), weight, -, -.
    /// When the wind turns, `follow_wind` cross-fades to `swell_b` and then makes it `swell_a`.
    pub swell_a: Vec4,
    pub swell_b: Vec4,
    /// The chunk streaming focus: x, z, load radius, -. Towards the edge of the loaded area the
    /// waves stop moving the surface sideways: there's no next water plane there, and the edge
    /// pulling in would show a strip of sea floor. Radius 0 = no fade.
    pub focus: Vec4,
    /// The river textures' world rect: min x, min z, 1 / width, 1 / depth; z = 0: no rivers.
    pub rivers: Vec4,
    /// Rain (`weather::Rain`): intensity 0..1, and the wind that stretches the rings (x, z: where
    /// it blows to, times its strength), -. Set by `follow_wind`.
    pub rain: Vec4,
    /// Sea ice (`SeaIce`, set by `apply_ice`): the cold gradient: direction (x, z) it gets colder
    /// towards, where along it the cold starts and over how far it's full.
    pub ice: Vec4,
    /// How frozen it is now (`SeaIce::amount`), -, -, -.
    pub ice_state: Vec4,
    /// A cold place of its own (`SeaIce::patch`): x, z, radius, cold (0: none).
    pub ice_patch: Vec4,
    /// How far the sea has flowed by ([`SeaDrift`]): x, z (world units). The waves and
    /// their look are drawn as at `xz + drift` (the land, depth and ice where they are). -, -.
    pub drift: Vec4,
    /// Waves thrown up ([`ThrownWaves`]), two each: where from (x, z), how far out the crest is, how
    /// high; then the way they go (x, z), the cosine of how far either side of it (-1: all round),
    /// how wide the crest is. Height 0: none (and none after it).
    pub thrown: [Vec4; MAX_THROWN * 2],
}

/// How many thrown waves there are at once.
pub const MAX_THROWN: usize = 12;

/// Waves thrown up by something in the water: a ship turning hard, or coming down on it. The surface
/// really rises, and boats ride it ([`waves::Sea::height`]).
#[derive(Resource, Default)]
pub struct ThrownWaves {
    waves: Vec<(u32, ThrownWave, f32)>,
    next:  u32,
}

/// A thrown wave's crest now.
#[derive(Clone, Copy, Debug)]
pub struct Crest {
    /// Which wave.
    pub id:     u32,
    pub wave:   ThrownWave,
    /// So far out, so high (world units; towards the middle of its way).
    pub out:    f32,
    pub height: f32,
}

impl Crest {
    /// How much of its height it has going `dir` (a unit).
    pub fn towards(&self, dir: Vec2) -> f32 {
        let b = self.wave.uniform(0.0)[1];
        thrown_side(b.z, dir.dot(b.xy()))
    }
}

/// water.wesl's `side`: a wave's share of its height, `along` the cosine off the middle of its way.
fn thrown_side(cos: f32, along: f32) -> f32 {
    if cos <= -1.0 {
        return 1.0;
    }
    let t = ((along - cos) / ((1.0 - cos) * 0.6)).clamp(0.0, 1.0);
    t * t * (3.0 - 2.0 * t)
}

#[derive(Clone, Copy, Debug)]
pub struct ThrownWave {
    pub at:     Vec2,
    /// The way it goes (a unit), and how far either side of it (radians); None: all round.
    pub way:    Option<(Vec2, f32)>,
    /// How high at first (world units), and how wide its crest.
    pub height: f32,
    pub width:  f32,
    /// From so far out to so far (world units), in so long (s).
    pub from:   f32,
    pub reach:  f32,
    pub life:   f32,
}

impl ThrownWaves {
    pub fn throw(&mut self, wave: ThrownWave) {
        // (Full: the oldest goes.)
        if self.waves.len() >= MAX_THROWN {
            self.waves.remove(0);
        }
        self.next = self.next.wrapping_add(1);
        self.waves.push((self.next, wave, 0.0));
    }

    /// Their crests now.
    pub fn crests(&self) -> impl Iterator<Item = Crest> + '_ {
        self.waves.iter().map(|&(id, wave, age)| {
            let a = wave.uniform(age)[0];
            Crest { id, wave, out: a.z, height: a.w }
        })
    }
}

impl ThrownWave {
    /// As the shader has it, `age` s old: quick at first, rising up out of the water, dying down.
    fn uniform(&self, age: f32) -> [Vec4; 2] {
        let u = (age / self.life).clamp(0.0, 1.0);
        let out = self.from + (self.reach - self.from) * (1.0 - (1.0 - u) * (1.0 - u));
        let rises = (age / THROWN_RISES).min(1.0);
        let high = self.height * rises * (1.0 - u).powf(1.4);
        let (way, cos) = self.way.map_or((Vec2::X, -1.0), |(w, side)| (w, side.cos().max(-0.99)));
        [Vec4::new(self.at.x, self.at.y, out, high.max(1e-4)), Vec4::new(way.x, way.y, cos, self.width * (1.0 + 0.6 * u))]
    }
}

/// A thrown wave's up in so long (s).
const THROWN_RISES: f32 = 0.25;

/// The thrown waves run out.
fn run_thrown(time: Res<Time>, mut thrown: ResMut<ThrownWaves>, water: Option<Res<WaterData>>, mut materials: ResMut<Assets<WaterMaterial>>) {
    let Some(water) = water else { return };
    let Some(shown) = materials.get(&water.material).map(|m| m.extension.sea.thrown[0].w > 0.0) else { return };
    if thrown.waves.is_empty() && !shown {
        return;
    }
    let dt = time.delta_secs();
    thrown.waves.retain_mut(|(_, wave, age)| {
        *age += dt;
        *age < wave.life
    });
    let mut all = [Vec4::ZERO; MAX_THROWN * 2];
    for (k, (_, wave, age)) in thrown.waves.iter().enumerate() {
        [all[k * 2], all[k * 2 + 1]] = wave.uniform(*age);
    }
    if let Some(mut material) = materials.get_mut(&water.material) {
        material.extension.sea.thrown = all;
    }
}

/// The sea flowing past: drawn as seen from a ship sailing at `velocity` (world units/s, x and z)
/// that stays where it is (a fight on a deck that mustn't move under it: the game's boarding
/// deck). The waves, their highlights and foam go by astern, and wakes are as through the water
/// (a hull standing still leaves one). Zero: the sea as it is. (What it's flowed by stays: the
/// sea doesn't jump back.)
#[derive(Resource, Default, Clone, Copy, Debug, PartialEq, Reflect)]
pub struct SeaDrift {
    pub velocity: Vec2,
}

/// The sea flows on by SeaDrift's velocity (the material only touched while it does).
fn apply_drift(drift: Res<SeaDrift>, time: Res<Time>, water: Option<Res<WaterData>>, mut materials: ResMut<Assets<WaterMaterial>>) {
    if drift.velocity == Vec2::ZERO {
        return;
    }
    let Some(water) = water else { return };
    let Some(mut material) = materials.get_mut(&water.material) else { return };
    let d = &mut material.extension.sea.drift;
    // (Kept within a big wave's length many times over: the waves repeat no sooner, but f32
    // loses the small steps far from zero.)
    d.x = (d.x + drift.velocity.x * time.delta_secs()) % DRIFT_WRAP;
    d.y = (d.y + drift.velocity.y * time.delta_secs()) % DRIFT_WRAP;
}

/// SeaUniform::drift wraps round at this (world units). (The waves don't repeat at it: a jump in
/// them once in a long while, at the speeds it's for every half hour or so.)
const DRIFT_WRAP: f32 = 8192.0;

/// Sea ice: the game sets how far into a winter it is (`amount`: 0 none .. ~1 its height, more
/// in a harsh one) and where it's cold. Water freezes where it's cold enough for the amount,
/// sheltered water first (rivers, lakes, lagoons, sounds, coasts), open deep sea last
/// (waves::Sea::ice, the shader's ice_at). Under ice there are no waves, and the ice is drawn.
#[derive(Resource, Clone, Copy, Debug, PartialEq, Reflect)]
pub struct SeaIce {
    pub amount: f32,
    /// Unit (x, z) direction it gets colder towards.
    pub cold_dir: Vec2,
    /// Along `cold_dir` (world units): where the cold starts (0) and how far on it's full (1).
    pub cold_start: f32,
    pub cold_span: f32,
    /// A place colder than the gradient says (x, z, radius, cold 0..1; cold 0: none): full cold
    /// out to `PATCH_FULL` of the radius, fading to the radius. Its cold holds by the land only
    /// (fading over `PATCH_SHORE` units from it), so its ice follows the coasts and closes the
    /// sounds, and the open water out past them stays open. Where both, the colder counts.
    pub patch: Vec4,
    /// Unit (x, z) direction it gets warmer towards: along it from `warm_start` the gradient's cold
    /// fades away over `warm_span` (world units; 0: no fading), so a map running south past the
    /// cold has open water there (the Black Sea, the Mediterranean). The patch is left as it is.
    pub warm_dir: Vec2,
    pub warm_start: f32,
    pub warm_span: f32,
}

impl SeaIce {
    /// The gradient's cold at `xz` (0 .. 1), the warmth to the south taken off (not the patch,
    /// the shelter or the amount: the shader's ice_at has those).
    pub fn cold_at(&self, xz: Vec2) -> f32 {
        if self.cold_span <= 0.0 {
            return 0.0;
        }
        let cold = ((xz.dot(self.cold_dir) - self.cold_start) / self.cold_span).clamp(0.0, 1.0);
        let warm = if self.warm_span > 0.0 { ((xz.dot(self.warm_dir) - self.warm_start) / self.warm_span).clamp(0.0, 1.0) } else { 0.0 };
        cold * (1.0 - warm)
    }
}

/// A `SeaIce::patch` is at its full cold out to this share of its radius,
pub const PATCH_FULL: f32 = 0.7;
/// and between these distances from land (world units) its cold fades away.
pub const PATCH_SHORE: (f32, f32) = (18.0, 40.0);

impl Default for SeaIce {
    fn default() -> Self {
        Self { amount: 0.0, cold_dir: Vec2::X, cold_start: 0.0, cold_span: 1.0, patch: Vec4::ZERO, warm_dir: Vec2::Y, warm_start: 0.0, warm_span: 0.0 }
    }
}

/// `SeaIce` into the water material.
fn apply_ice(ice: Res<SeaIce>, water: Option<Res<WaterData>>, mut materials: ResMut<Assets<WaterMaterial>>, mut applied: Local<Option<SeaIce>>) {
    let Some(water) = water else { return };
    if *applied == Some(*ice) && !water.is_changed() {
        return;
    }
    let Some(mut material) = materials.get_mut(&water.material) else { return };
    material.extension.sea.ice = Vec4::new(ice.cold_dir.x, ice.cold_dir.y, ice.cold_start, ice.cold_span.max(1e-3));
    // (y: the warm direction's angle, z its start, w its span.)
    material.extension.sea.ice_state = Vec4::new(ice.amount.max(0.0), ice.warm_dir.y.atan2(ice.warm_dir.x), ice.warm_start, ice.warm_span.max(0.0));
    material.extension.sea.ice_patch = Vec4::new(ice.patch.x, ice.patch.y, ice.patch.z.max(1e-3), ice.patch.w.max(0.0));
    *applied = Some(*ice);
}

impl Default for SeaUniform {
    fn default() -> Self {
        Self {
            rect: Vec4::ZERO,
            calm_distance: CALM_DISTANCE,
            open_distance: OPEN_DISTANCE,
            wave_scale: 0.8,
            enabled: 0.0,
            swell_a: Vec4::new(0.35, 1.0, 0.0, 0.0),
            swell_b: Vec4::ZERO,
            focus: Vec4::ZERO,
            rivers: Vec4::ZERO,
            rain: Vec4::ZERO,
            ice: Vec4::new(1.0, 0.0, 0.0, 1.0),
            ice_state: Vec4::ZERO,
            ice_patch: Vec4::new(0.0, 0.0, 1.0, 0.0),
            drift: Vec4::ZERO,
            thrown: [Vec4::ZERO; MAX_THROWN * 2],
        }
    }
}

/// Keeps `SeaUniform::focus` on the chunk streaming focus (updated when it has moved a little).
fn track_streaming_focus(
    streaming: Option<Res<crate::follower::ChunkStreaming>>,
    focus: Query<&GlobalTransform, With<crate::types::StreamingFocus>>,
    water: Option<Res<WaterData>>,
    mut materials: ResMut<Assets<WaterMaterial>>,
) {
    let (Some(streaming), Some(water)) = (streaming, water) else { return };
    let Ok(focus) = focus.single() else { return };
    let p = focus.translation().xz();
    let want = Vec4::new(p.x, p.y, streaming.load_radius, 0.0);
    let Some(material) = materials.get(&water.material) else { return };
    let old = material.extension.sea.focus;
    if old.xy().distance(want.xy()) > 2.0 || old.z != want.z {
        if let Some(mut material) = materials.get_mut(&water.material) {
            material.extension.sea.focus = want;
        }
    }
}

/// Wave scale in a calm and in a gale (`Wind::strength` 0 and 1); storms above 1 go a little
/// further, up to MAX_WAVE_SCALE (past it the crests fold over).
const CALM_WAVE_SCALE: f32 = 0.15;
const GALE_WAVE_SCALE: f32 = 1.35;
const MAX_WAVE_SCALE: f32 = 1.5;
/// The swell turns (cross-fades to the wind's direction) once the wind is this far off it
/// (radians), over this many seconds.
const SWELL_TURN: f32 = 0.35;
/// Distance from land (world units) where the waves start, and where they're full size
/// (`SeaUniform`): in ordinary weather ...
const CALM_DISTANCE: f32 = 30.0;
const OPEN_DISTANCE: f32 = 350.0;
/// ... and in a storm (the wave scale from STORM_WAVE_SCALE up to MAX_WAVE_SCALE): the rough sea
/// comes in close to the coast, into bays and sounds (the shallows still stay flat).
const STORM_CALM_DISTANCE: f32 = 6.0;
const STORM_OPEN_DISTANCE: f32 = 70.0;
const STORM_WAVE_SCALE: f32 = 1.1;
const SWELL_FADE_SECS: f32 = 25.0;

/// The sea follows the wind: wave height from its strength, and the swell turning to its
/// direction (a cross-fade from the old swell to a new one; waves can't be rotated in place).
fn follow_wind(
    time: Res<Time>,
    wind: Res<crate::weather::Wind>,
    rain: Option<Res<crate::weather::Rain>>,
    water: Option<Res<WaterData>>,
    mut materials: ResMut<Assets<WaterMaterial>>,
    mut fade: Local<Option<f32>>,
) {
    let Some(water) = water else { return };
    let Some(material) = materials.get(&water.material) else { return };
    let mut sea = material.extension.sea.clone();

    let target = (CALM_WAVE_SCALE + (GALE_WAVE_SCALE - CALM_WAVE_SCALE) * wind.strength).clamp(0.0, MAX_WAVE_SCALE);
    // The sea builds up and calms down slower than the wind changes.
    sea.wave_scale += (target - sea.wave_scale) * (time.delta_secs() * 0.1).min(1.0);
    // In a storm the waves come in near the land too (and calm down there as it passes, with
    // the wave scale). The shader and waves.rs both read these.
    let storm = storminess(sea.wave_scale);
    sea.calm_distance = CALM_DISTANCE + (STORM_CALM_DISTANCE - CALM_DISTANCE) * storm;
    sea.open_distance = OPEN_DISTANCE + (STORM_OPEN_DISTANCE - OPEN_DISTANCE) * storm;

    match *fade {
        Some(progress) => {
            let p = (progress + time.delta_secs() / SWELL_FADE_SECS).min(1.0);
            // Constant energy: cos / sin weights.
            let angle = p * std::f32::consts::FRAC_PI_2;
            sea.swell_a.y = angle.cos();
            sea.swell_b.y = angle.sin();
            *fade = Some(p);
            if p >= 1.0 {
                sea.swell_a = Vec4::new(sea.swell_b.x, 1.0, 0.0, 0.0);
                sea.swell_b = Vec4::ZERO;
                *fade = None;
            }
        }
        None if crate::weather::angle_between(sea.swell_a.x, wind.direction).abs() > SWELL_TURN => {
            sea.swell_b = Vec4::new(wind.direction, 0.0, 0.0, 0.0);
            *fade = Some(0.0);
        }
        None => {}
    }

    // Rain rings, stretched along the wind.
    let intensity = rain.map_or(0.0, |r| r.intensity.clamp(0.0, 1.0));
    let push = wind.towards() * wind.strength.min(1.5);
    sea.rain = Vec4::new(intensity, push.x, push.y, 0.0);

    let old = &material.extension.sea;
    let changed = (old.wave_scale - sea.wave_scale).abs() > 1e-4 || old.swell_a != sea.swell_a || old.swell_b != sea.swell_b
        || (old.open_distance - sea.open_distance).abs() > 0.05
        || (old.rain - sea.rain).abs().max_element() > 1e-3;
    if changed {
        if let Some(mut material) = materials.get_mut(&water.material) {
            material.extension.sea = sea;
        }
    }
}

/// 0 in ordinary weather .. 1 in a full storm, from the sea's wave scale.
fn storminess(wave_scale: f32) -> f32 {
    let t = ((wave_scale - STORM_WAVE_SCALE) / (MAX_WAVE_SCALE - STORM_WAVE_SCALE)).clamp(0.0, 1.0);
    t * t * (3.0 - 2.0 * t)
}

#[cfg(test)]
mod storm_tests {
    use super::*;

    #[test]
    fn storms_bring_the_waves_in_to_the_coast() {
        assert_eq!(storminess(CALM_WAVE_SCALE), 0.0);
        assert_eq!(storminess(0.8), 0.0, "an ordinary day");
        assert!(storminess(GALE_WAVE_SCALE) > 0.3 && storminess(GALE_WAVE_SCALE) < 1.0);
        assert_eq!(storminess(MAX_WAVE_SCALE), 1.0);
        // 40 units off the coast: flat on a calm day, rough in a storm.
        let open = |calm: f32, full: f32, d: f32| { let t = ((d - calm) / (full - calm)).clamp(0.0, 1.0); t * t * (3.0 - 2.0 * t) };
        assert!(open(CALM_DISTANCE, OPEN_DISTANCE, 40.0) < 0.01);
        assert!(open(STORM_CALM_DISTANCE, STORM_OPEN_DISTANCE, 40.0) > 0.4);
    }
}

/// How many boats get foam at once (the nearest to the camera).
pub const MAX_WAKES: usize = 16;
/// Wake trail points shared by all boats (each boat's trail is a run of consecutive points).
pub const MAX_TRAIL: usize = 256;
/// A boat drops a trail point every this many world units.
const TRAIL_SPACING: f32 = 3.0;
/// Seconds a trail point lasts: the wake's length is this times the boat's speed.
/// (3.5 was too short: "water effects don't stay that much behind", doomhalla 2027-01-01.)
const TRAIL_LIFE: f32 = 8.0;
/// A bow wave runs out this far to the side for each unit the boat goes, at the most (it slows with
/// its age); keep equal to the shader's.
const BOW_SPREAD: f32 = 0.3;
/// A boat moved further than this (units) from its last point was put there.
const TRAIL_JUMP: f32 = 25.0;
/// Slower, a point this often (s), so it lies as the boat went.
const TRAIL_EVERY: f32 = 0.35;
/// A new wake, not joined to the old: nothing laid for so long (s: it had stopped), shoved aside
/// faster than it sails (units/s), or turned so far between two points (cosine).
const TRAIL_STOPPED: f32 = 0.8;
const TRAIL_SHOVED: f32 = 60.0;
const TRAIL_TURNED: f32 = 0.2;
/// The bow at the water, of the waterline's half length.
const BOW_AT: f32 = 0.92;
/// Nothing in it yet.
const NO_BOX_YET: (Vec2, Vec2) = (Vec2::INFINITY, Vec2::NEG_INFINITY);
/// Speed (units/s) at which the wake is at full strength; keep equal to the shader's.
const WAKE_FULL_SPEED: f32 = 12.0;
/// The hull at the waterline, as shares of its mesh's half width and half length; keep equal to
/// the shader's (water.wesl).
const HULL_WIDTH: f32 = 0.38;
const HULL_LENGTH: f32 = 0.85;

#[derive(ShaderType, Reflect, Debug, Clone)]
pub struct WakeUniform {
    pub count: u32,
    /// Per boat: world x, z, and its forward direction (x, z).
    pub items: [Vec4; MAX_WAKES],
    /// Per boat: hull half length, half width, speed (units/s), 1 for no foam ([`HullFoam`]).
    pub sizes: [Vec4; MAX_WAKES],
    /// Per boat: where its trail's seen (least x, z, most x, z), and which points are its (from, to
    /// before, -, -).
    pub trail_boxes: [Vec4; MAX_WAKES],
    pub trail_runs: [UVec4; MAX_WAKES],
    /// Trail points, oldest first per boat, the last at its bow now: world x, z, age (0 new .. 1
    /// gone), how far its bow wave's run since the bow was there (units the boat went).
    pub trail: [Vec4; MAX_TRAIL],
    /// Per trail point: the way the boat went there (x, z), strength (0..1, its speed then), 1 if
    /// it's not joined to the one before.
    pub trail_info: [Vec4; MAX_TRAIL],
    pub splash_count: u32,
    /// Splashes (from [`WaterSplashes`]): world x, z, radius, age (0 new .. 1 gone).
    pub splashes: [Vec4; MAX_SPLASHES],
    pub post_count: u32,
    /// Things standing in the water ([`posts::WaterPosts`]): world x, z, radius, -.
    pub posts: [Vec4; MAX_POSTS],
    /// Where there are splashes: least x, z, most x, z (only the water in it looks at them).
    pub splash_box: Vec4,
}

/// How many things standing in the water show foam about them at once (the nearest to the camera),
/// and how far from it they may be (world units).
pub const MAX_POSTS: usize = 96;
const POSTS_SEEN: f32 = 140.0;

/// Whether the water has foam along the boats' hulls and their wakes (it does by default). Off, it's
/// still kept off their decks (lid.rs).
#[derive(Resource)]
pub struct HullFoam(pub bool);

impl Default for HullFoam {
    fn default() -> Self {
        HullFoam(true)
    }
}

/// How many splashes the water shows at once (the nearest to the camera).
pub const MAX_SPLASHES: usize = 64;

/// Short-lived foam on the water: oar blades entering it, things falling in. Add them with
/// [`WaterSplashes::add`], and the waves running out from a great one with
/// [`WaterSplashes::ring`]; they age and go by themselves.
#[derive(Resource, Default)]
pub struct WaterSplashes(Vec<Splash>);

#[derive(Clone, Copy)]
struct Splash {
    pos: Vec2,
    radius: f32,
    age: f32,
    life: f32,
}

impl WaterSplashes {
    /// A splash at world `pos` (x, z), `radius` units across at first, lasting `life` seconds.
    pub fn add(&mut self, pos: Vec2, radius: f32, life: f32) {
        self.0.push(Splash { pos, radius, age: 0.0, life: life.max(0.05) });
    }

    /// A ring of waves from world `pos` (x, z), running `reach` units out in `life` seconds.
    pub fn ring(&mut self, pos: Vec2, reach: f32, life: f32) {
        self.0.push(Splash { pos, radius: -reach, age: 0.0, life: life.max(0.05) });
    }
}

/// No splashes anywhere: least above most.
const NO_BOX: Vec4 = Vec4::new(1.0, 1.0, -1.0, -1.0);

impl Splash {
    /// All it touches: least x, z, most x, z. (A patch is drawn to twice its radius, 1.2 as wide
    /// at the end; a ring's waves to 0.4 past it: water.wesl.)
    fn bounds(&self) -> Vec4 {
        let r = if self.radius < 0.0 { -self.radius * 1.4 } else { self.radius * 2.4 };
        let (least, most) = (self.pos - r, self.pos + r);
        Vec4::new(least.x, least.y, most.x, most.y)
    }
}

impl Default for WakeUniform {
    fn default() -> Self {
        Self {
            count: 0,
            items: [Vec4::ZERO; MAX_WAKES],
            sizes: [Vec4::ZERO; MAX_WAKES],
            trail_boxes: [NO_BOX; MAX_WAKES],
            trail_runs: [UVec4::ZERO; MAX_WAKES],
            trail: [Vec4::ZERO; MAX_TRAIL],
            trail_info: [Vec4::ZERO; MAX_TRAIL],
            splash_count: 0,
            splashes: [Vec4::ZERO; MAX_SPLASHES],
            post_count: 0,
            posts: [Vec4::ZERO; MAX_POSTS],
            splash_box: NO_BOX,
        }
    }
}

/// One point of a boat's wake: where its middle was, when, how fast it was going
/// (units/s), and whether it was in the water (else there's no wake there).
#[derive(Clone, Copy)]
struct TrailPoint {
    pos: Vec2,
    time: f32,
    speed: f32,
    wet: bool,
    /// Where a new wake starts.
    cut: bool,
}

impl TrailPoint {
    /// How far the bow wave's run out by `now`, that the bow made `bow` units before the middle came
    /// by (the units the boat went meanwhile).
    fn gone(&self, now: f32, bow: f32) -> f32 {
        bow + self.speed.max(1.0) * (now - self.time)
    }

    fn strength(&self) -> f32 {
        if self.wet { (self.speed / WAKE_FULL_SPEED).clamp(0.0, 1.0) } else { 0.0 }
    }
}

/// Per wake source: last hull centre, heading, smoothed speed, and its trail.
#[derive(Default)]
struct WakeState {
    pos: Vec3,
    dir: Vec2,
    speed: f32,
    velocity: Vec2,
    clear: bool,
    /// Shoved aside since the last point.
    shoved: bool,
    trail: std::collections::VecDeque<TrailPoint>,
}

/// A trail's point as it's drawn: where, its age (0 .. 1), how far the bow wave's run out, its
/// strength, the way the boat went there, and whether a new wake starts at it.
#[derive(Clone, Copy, Debug)]
struct Laid {
    pos: Vec2,
    age: f32,
    gone: f32,
    strength: f32,
    way: Vec2,
    cut: bool,
}

impl WakeState {
    /// The middle's at `here` now, its hull lying along `axis` (a unit, either way), `dt` on.
    fn step(&mut self, pos: Vec3, axis: Vec2, flow: Vec2, clear: bool, now: f32, dt: f32) {
        let moved = (pos - self.pos).xz();
        self.pos = pos;
        // (Shoved aside or put elsewhere: that's no sailing.)
        if moved.length() > TRAIL_SHOVED * dt && moved.length() > 0.5 {
            self.shoved = true;
        } else {
            // Smoothed (~0.5 s), so frame jitter doesn't make the wake flicker.
            let velocity = moved / dt + flow;
            self.speed += (velocity.length() - self.speed) * (dt * 2.0).min(1.0);
            self.velocity += (velocity - self.velocity) * (dt * 4.0).min(1.0);
        }
        // Heading: along the hull, the end nearest the last heading; the other once it's going
        // that way for good. (By each frame's move, one nudged back while stuck had its bow wave
        // at its stern for that frame.)
        self.dir = if axis.dot(self.dir) >= 0.0 { axis } else { -axis };
        if self.velocity.dot(self.dir) < -0.7 * self.velocity.length() && self.velocity.length() > 1.0 {
            self.dir = -self.dir;
        }
        // The trail: a point where its middle is every TRAIL_SPACING while moving (and as it leaves
        // the water or comes down on it); old points expire.
        let here = pos.xz();
        if moved.length() > TRAIL_JUMP {
            self.trail.clear();
        }
        let turned = std::mem::replace(&mut self.clear, clear) != clear;
        let due = self.trail.back().is_none_or(|p| {
            let off = p.pos.distance(here);
            off >= TRAIL_SPACING || (off > 0.1 && turned) || (off > 0.3 && now - p.time > TRAIL_EVERY)
        });
        // (Going now, not only its smoothed speed: stopped dead, it lays no more.)
        let going = (moved / dt + flow).length().min(self.speed) > 0.05 * WAKE_FULL_SPEED;
        if going && due {
            let cut = self.shoved || self.trail.back().is_none_or(|p| now - p.time > TRAIL_STOPPED);
            self.shoved = false;
            self.trail.push_back(TrailPoint { pos: here, time: now, speed: self.speed, wet: !clear && !turned, cut });
        }
        while self.trail.front().is_some_and(|p| now - p.time > TRAIL_LIFE) {
            self.trail.pop_front();
        }
    }

    /// Its points to draw, oldest first, the last two at its middle and its bow (`bow` units ahead)
    /// now, so the wake reaches it.
    fn laid(&self, now: f32, bow: f32) -> Vec<Laid> {
        let Some(last) = self.trail.back() else { return Vec::new() };
        let middle = self.pos.xz();
        let strength = if self.clear { 0.0 } else { (self.speed / WAKE_FULL_SPEED).clamp(0.0, 1.0) };
        let mut points: Vec<Laid> = self
            .trail
            .iter()
            .filter(|p| p.pos.distance(middle) > 0.3)
            .map(|p| Laid { pos: p.pos, age: ((now - p.time) / TRAIL_LIFE).clamp(0.0, 1.0), gone: p.gone(now, bow), strength: p.strength(), way: self.dir, cut: p.cut })
            .collect();
        // (The bow's there `bow / speed` s before the middle: its wave's not run out at all.)
        let cut = self.shoved || now - last.time > TRAIL_STOPPED;
        // (Sliding, between where it points and where it goes.)
        let way = if self.velocity.length() > 2.0 { (self.dir + self.velocity.normalize()).normalize_or(self.dir) } else { self.dir };
        points.push(Laid { pos: middle, age: 0.0, gone: bow, strength, way, cut });
        points.push(Laid { pos: middle + self.dir * bow, age: 0.0, gone: 0.0, strength, way: self.dir, cut: false });
        // The way it went at each: from the point before to the one after, of the same wake.
        let live = points.len() - 2;
        for j in 0..live {
            let from = if points[j].cut || j == 0 { j } else { j - 1 };
            let to = if points[j + 1].cut { j } else { j + 1 };
            points[j].way = (points[to].pos - points[from].pos).normalize_or(self.dir);
        }
        // (Swung round between two: the stretch would sweep round with it.)
        for j in 1..=live {
            if points[j].way.dot(points[j - 1].way) < TRAIL_TURNED {
                points[j].cut = true;
            }
        }
        points
    }
}

#[derive(Default)]
struct WakeHistory(bevy::platform::collections::HashMap<Entity, WakeState>);

/// Fills the water material's wake list from the boats nearest the camera.
fn update_wakes(
    sources: Query<(Entity, &GlobalTransform, Option<&bevy::camera::primitives::Aabb>, Option<&InheritedVisibility>, &crate::water::depth::Wakes)>,
    cameras: Query<(&GlobalTransform, &Camera, Option<&bevy::camera::RenderTarget>), With<Camera3d>>,
    water: Option<Res<WaterData>>,
    mut materials: ResMut<Assets<WaterMaterial>>,
    time: Res<Time>,
    mut history: Local<WakeHistory>,
    mut splashes: ResMut<WaterSplashes>,
    foam: Res<HullFoam>,
    drift: Option<Res<SeaDrift>>,
    posts: Query<(&posts::WaterPosts, &InheritedVisibility)>,
) {
    let Some(water) = water else { return };
    let dt = time.delta_secs().max(1e-4);
    // (The sea flowing past, SeaDrift: the trails go with it, and a hull's speed is through it.)
    let flow = drift.map_or(Vec2::ZERO, |d| d.velocity);
    if flow != Vec2::ZERO {
        for state in history.0.values_mut() {
            for p in state.trail.iter_mut() {
                p.pos -= flow * time.delta_secs();
            }
        }
    }
    let now = time.elapsed_secs();
    // The eye one sees through: not the water depth's own camera (depth.rs, drawn to no window),
    // which came first and stood far off, so no post was ever near enough to show.
    let view = cameras
        .iter()
        .filter(|(_, c, target)| c.is_active && !matches!(target, Some(bevy::camera::RenderTarget::None { .. })))
        .max_by_key(|(_, c, _)| c.order)
        .map(|(t, ..)| *t);
    let eye = view.map_or(Vec3::ZERO, |t| t.translation());
    // Where it looks on the water (the middle of the view; the eye itself, looking up).
    let looked_at = view.map_or(Vec2::ZERO, |t| {
        let (at, ahead) = (t.translation(), t.forward());
        if ahead.y < -0.05 && at.y > 0.0 { (at + ahead * (at.y / -ahead.y)).xz() } else { at.xz() }
    });

    // (distance to the camera, entity, item, size)
    let mut boats: Vec<(f32, Entity, Vec4, Vec4)> = Vec::new();
    let mut seen = Vec::new();
    for (entity, transform, aabb, shown, wakes) in &sources {
        // (A boat hidden leaves no foam: one not yet seen had a wake on the empty sea.)
        if shown.is_some_and(|v| !v.get()) {
            continue;
        }
        let (scale, rotation, _) = transform.to_scale_rotation_translation();
        // The hull's centre (the model's origin may be anywhere, e.g. at the stern).
        let pos = aabb.map_or(transform.translation(), |a| transform.transform_point(Vec3::from(a.center)));
        // Hull size from the mesh bounds: the longest horizontal axis is its length.
        let (mut half_len, mut half_wid, mut long_axis) = (6.0, 2.0, Vec2::Y);
        if let Some(aabb) = aabb {
            let half = Vec3::from(aabb.half_extents) * scale;
            // (Half its size, the way it points, its scale.)
            let mut axes: Vec<(f32, Vec2, f32)> = [(half.x, Vec3::X, scale.x), (half.y, Vec3::Y, scale.y), (half.z, Vec3::Z, scale.z)]
                .into_iter()
                .map(|(h, axis, k)| (h, rotation * axis, k))
                .filter(|(_, dir, _)| dir.xz().length() > 0.7) // horizontal in the world
                .map(|(h, dir, k)| (h, dir.xz().normalize(), k))
                .collect();
            axes.sort_by(|a, b| b.0.total_cmp(&a.0));
            // Its own waterline, if it's told (undoing the shares the shader takes of the bounds).
            if let Some(&(h, dir, k)) = axes.first() {
                (half_len, long_axis) = (wakes.hull.map_or(h, |w| w.x * k / HULL_LENGTH), dir);
            }
            if let Some(&(h, _, k)) = axes.get(1) {
                half_wid = wakes.hull.map_or(h, |w| w.y * k / HULL_WIDTH);
            }
        }
        let state = history.0.entry(entity).or_insert_with(|| WakeState { pos, dir: long_axis, ..default() });
        state.step(pos, long_axis, flow, wakes.clear, now, dt);

        seen.push(entity);
        boats.push((
            pos.distance_squared(eye),
            entity,
            Vec4::new(pos.x, pos.z, state.dir.x, state.dir.y),
            Vec4::new(half_len, half_wid, state.speed, if foam.0 { 0.0 } else { 1.0 }),
        ));
    }
    history.0.retain(|e, _| seen.contains(e));
    boats.sort_by(|a, b| a.0.total_cmp(&b.0));

    let mut uniform = WakeUniform::default();
    let mut n = 0;
    for (k, (_, entity, item, size)) in boats.iter().take(MAX_WAKES).enumerate() {
        uniform.items[k] = *item;
        uniform.sizes[k] = *size;
        uniform.count = k as u32 + 1;

        // The boat's trail.
        let state = &history.0[entity];
        let points = state.laid(now, size.x * HULL_LENGTH * BOW_AT);
        if points.is_empty() {
            continue;
        }
        // If the list is nearly full, keep this boat's newest points.
        let room = MAX_TRAIL - n;
        if room < 2 {
            break;
        }
        if !foam.0 {
            continue;
        }
        let points = &points[points.len().saturating_sub(room)..];
        let (first, mut seen) = (n, NO_BOX_YET);
        for p in points {
            uniform.trail[n] = Vec4::new(p.pos.x, p.pos.y, p.age, p.gone);
            uniform.trail_info[n] = Vec4::new(p.way.x, p.way.y, p.strength, if p.cut { 1.0 } else { 0.0 });
            let reach = Vec2::splat(p.gone * BOW_SPREAD * 1.1 + 4.0);
            seen = (seen.0.min(p.pos - reach), seen.1.max(p.pos + reach));
            n += 1;
        }
        uniform.trail_runs[k] = UVec4::new(first as u32, n as u32, 0, 0);
        uniform.trail_boxes[k] = Vec4::new(seen.0.x, seen.0.y, seen.1.x, seen.1.y);
    }

    // Splashes: age them, drop the finished ones, and show the nearest.
    splashes.0.retain_mut(|s| {
        s.age += dt;
        s.age < s.life
    });
    let eye2 = eye.xz();
    let mut shown: Vec<&Splash> = splashes.0.iter().collect();
    shown.sort_by(|a, b| a.pos.distance_squared(eye2).total_cmp(&b.pos.distance_squared(eye2)));
    for (k, s) in shown.iter().take(MAX_SPLASHES).enumerate() {
        uniform.splashes[k] = Vec4::new(s.pos.x, s.pos.y, s.radius, s.age / s.life);
        uniform.splash_count = k as u32 + 1;
        let b = s.bounds();
        uniform.splash_box = if k == 0 {
            b
        } else {
            let (least, most) = (uniform.splash_box.min(b), uniform.splash_box.max(b));
            Vec4::new(least.x, least.y, most.z, most.w)
        };
    }
    // Things standing in the water: the nearest the middle of the view.
    if foam.0 {
        let mut near: Vec<(f32, Vec3)> = posts
            .iter()
            .filter(|(_, shown)| shown.get())
            .flat_map(|(p, _)| p.0.iter().copied())
            // (Nearest the middle of the view: by the eye's, seen from above and far south of it,
            // a shore's rocks took every place, and the boathouse in view had none: bug report
            // 20261223-113934.)
            .map(|p| (p.xy().distance_squared(looked_at), p))
            .filter(|(d, _)| *d < POSTS_SEEN * POSTS_SEEN)
            .collect();
        near.sort_by(|a, b| a.0.total_cmp(&b.0));
        for (k, (_, p)) in near.iter().take(MAX_POSTS).enumerate() {
            uniform.posts[k] = p.extend(0.0);
            uniform.post_count = k as u32 + 1;
        }
    }
    let Some(material) = materials.get(&water.material) else { return };
    if uniform.count == 0 && material.extension.wakes.count == 0 && uniform.splash_count == 0 && material.extension.wakes.splash_count == 0 && uniform.post_count == 0 && material.extension.wakes.post_count == 0 {
        return; // nothing to update (keeps the material from re-uploading every frame)
    }
    if let Some(mut material) = materials.get_mut(&water.material) {
        material.extension.wakes = uniform;
    }
}


impl MaterialExtension for WaterMaterialExtension {
    fn enable_prepass() -> bool { false }
    fn enable_shadows() -> bool { true }

    fn vertex_shader() -> ShaderRef {
        WATER_SHADER.into()
    }
    fn fragment_shader() -> ShaderRef {
        WATER_SHADER.into()
    }
    fn deferred_fragment_shader() -> ShaderRef {
        WATER_SHADER.into()
    }
}

#[cfg(test)]
mod wake_tests {
    use super::*;

    const DT: f32 = 1.0 / 60.0;

    /// Sails through `legs` (for so long, so fast (units/s), its hull this way): no joined stretch to be seen of
    /// its wake, on any frame, has its bow wave leap sideways or its way swing round.
    fn joined_up(legs: &[(f32, f32, f32)]) -> WakeState {
        let (mut state, mut pos, mut now) = (WakeState { dir: Vec2::X, ..default() }, Vec3::ZERO, 0.0);
        for &(secs, speed, yaw) in legs {
            let way = Vec2::from_angle(yaw);
            for _ in 0..(secs / DT) as usize {
                now += DT;
                pos += (way * speed * DT).extend(0.0).xzy();
                state.step(pos, way, Vec2::ZERO, false, now, DT);
                for pair in state.laid(now, 6.0).windows(2).filter(|p| !p[1].cut && p.iter().all(|l| l.strength * (1.0 - l.age) > 0.3)) {
                    assert!(pair[0].way.dot(pair[1].way) >= TRAIL_TURNED - 1e-3, "swings round at {now:.2}: {pair:?}");
                    assert!((pair[0].gone - pair[1].gone).abs() < 22.0, "leaps at {now:.2}: {pair:?}");
                }
            }
        }
        state
    }

    /// Stopped a while, swung about and off again (a fleet's ship finding its way): a new wake, the
    /// old one left as it was. (They were joined, and the V swept round: bug report 20270101-213214.)
    #[test]
    fn a_wake_after_a_stop_is_a_new_one() {
        let state = joined_up(&[(4.0, 15.0, 0.0), (2.5, 0.0, 0.0), (1.0, 0.0, 2.8), (2.0, 12.0, 2.8)]);
        assert_eq!(state.trail.iter().skip(1).filter(|p| p.cut).count(), 1);
        // Sailing on, all of a piece.
        let state = joined_up(&[(6.0, 15.0, 0.0), (3.0, 15.0, 0.4)]);
        assert!(state.trail.iter().skip(1).all(|p| !p.cut));
    }

    /// Nudged back for a frame now and then while stuck, its bow's still its bow.
    #[test]
    fn a_nudge_back_doesnt_turn_the_bow() {
        let mut state = WakeState { dir: Vec2::X, ..default() };
        for i in 0..240 {
            let x = if i % 7 == 0 { -0.06 } else { 0.01 };
            let pos = state.pos + Vec3::X * x;
            state.step(pos, Vec2::X, Vec2::ZERO, false, i as f32 * DT, DT);
            assert_eq!(state.dir, Vec2::X);
        }
    }
}
