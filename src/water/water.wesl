// Water: wind ripples that take the light and the sky, depth-based colour and opacity, and shoreline foam.
//
// Depth comes from the camera's depth prepass (add `DepthPrepass` to the camera): the distance
// along the view ray between the water surface and the ground behind it ("thickness"). Shallow
// water is clear and teal, deep water dark and nearly opaque, and foam forms where the
// thickness falls to zero: along every shore and around anything standing in the water, for any
// number of water planes and with no extra camera. Without a depth prepass the water is drawn
// as deep (opaque, no foam).
//
// The waves are in world space, so neighbouring water planes (one per terrain chunk) continue
// each other's pattern.
//
// Open sea: the vertex shader adds real (Gerstner) waves that grow with the distance to land
// (the `open_sea` texture, baked in open_sea.rs): flat along the coasts, rolling swell far out,
// with whitecaps on the crests. The water planes are subdivided for it.
//
// Rivers and lakes (the river_look / river_flow textures, water/rivers.rs) have their own water:
// each river's colour (tea-dark peat rivers, grey-brown silty ones, green lake-fed ones), light
// streaks drifting downstream at its speed, no swell, and murkier water more opaque. Blended per
// pixel, so a river fades into the sea at its mouth.
//
// WESL (not plain WGSL): Bevy 0.20 only resolves imports and @if conditionals in .wesl files.

import bevy_pbr::render::{
    pbr_fragment::pbr_input_from_standard_material,
    mesh_view_bindings::{globals, lights, view},
    mesh_functions,
    view_transformations::{depth_ndc_to_view_z, position_world_to_clip},
};
@if(DEPTH_PREPASS)
import bevy_pbr::prepass::utils::prepass_depth;

@if(PREPASS_PIPELINE)
import bevy_pbr::{
    prepass::io::{VertexOutput, FragmentOutput},
    deferred::functions::deferred_output,
};
@else
import bevy_pbr::render::{
    forward_io::{Vertex, VertexOutput, FragmentOutput, decompress_vertex},
    pbr_functions::{apply_pbr_lighting, main_pass_post_lighting_processing},
};

// Kept for WaterMaterialExtension's layout; the old depth-camera foam no longer uses them.
@group(constants::MATERIAL_BIND_GROUP) @binding(100) var<uniform> scale: vec2<f32>;
@group(constants::MATERIAL_BIND_GROUP) @binding(101) var<uniform> water_height: f32;
@group(constants::MATERIAL_BIND_GROUP) @binding(102) var depth_texture: texture_depth_2d;
@group(constants::MATERIAL_BIND_GROUP) @binding(103) var depth_sampler: sampler_comparison;

// Boats near the camera (water/mod.rs, update_wakes): foam along each hull and a wake behind.
struct Wakes {
    count: u32,
    items: array<vec4<f32>, 16>, // world x, z, forward x, z
    sizes: array<vec4<f32>, 16>, // hull half length, half width, speed, 1 for no foam
    levels: array<vec4<f32>, 16>, // waterline height at the centre, its rise forward, to the side, -
    trail_count: u32,
    // Wake trails, oldest point first per boat: world x, z, age (0 new .. 1 gone), hull half width.
    trail: array<vec4<f32>, 128>,
    // Per trail point: strength (the boat's speed then, 0..1), 1 if it starts a boat's trail.
    trail_info: array<vec4<f32>, 128>,
    splash_count: u32,
    // Splashes (oar blades entering the water, ...): world x, z, radius (less than 0: a ring of
    // waves running out so far), age (0 new .. 1 gone).
    splashes: array<vec4<f32>, 64>,
    post_count: u32,
    // Things standing in the water (water/posts.rs): world x, z, radius, -.
    posts: array<vec4<f32>, 96>,
    // Where there are splashes: least x, z, most x, z.
    splash_box: vec4<f32>,
}
@group(constants::MATERIAL_BIND_GROUP) @binding(104) var<uniform> wakes: Wakes;

// Open sea (water/mod.rs, SeaUniform).
struct Sea {
    rect: vec4<f32>,      // the texture's world rect: min x, min z, 1 / width, 1 / depth
    calm_distance: f32,   // distance from land where the waves start ...
    open_distance: f32,   // ... and where they're full size
    wave_scale: f32,      // from the wind's strength (water/mod.rs follow_wind)
    enabled: f32,         // 0 until the texture is baked
    // The two swells: direction (radians, where they roll to), weight. Normally only swell_a;
    // when the wind turns, the swell turns by cross-fading to swell_b (rotating the waves
    // themselves would slide distant waves across the sea).
    swell_a: vec4<f32>,
    swell_b: vec4<f32>,
    // The chunk streaming focus: x, z, load radius (0 = none), -. See edge_fade.
    focus: vec4<f32>,
    // The river textures' world rect: min x, min z, 1 / width, 1 / depth (z = 0: no rivers).
    rivers: vec4<f32>,
    // Rain: intensity 0..1, the wind (x, z: where it blows to, times its strength), -.
    rain: vec4<f32>,
    // Sea ice (SeaIce): the cold gradient: direction x, z it gets colder towards, start, span.
    ice: vec4<f32>,
    // How frozen it is now (0 none .. ~1 a winter's height), -, -, -.
    ice_state: vec4<f32>,
    // A cold place of its own (SeaIce::patch): x, z, radius, cold (0: none).
    ice_patch: vec4<f32>,
    // How far the sea has flowed by (SeaDrift): x, z, -, -. The waves are as at xz + drift.
    drift: vec4<f32>,
}
@group(constants::MATERIAL_BIND_GROUP) @binding(105) var open_sea: texture_2d<f32>;
@group(constants::MATERIAL_BIND_GROUP) @binding(106) var open_sea_sampler: sampler;
@group(constants::MATERIAL_BIND_GROUP) @binding(107) var<uniform> sea: Sea;
@group(constants::MATERIAL_BIND_GROUP) @binding(108) var river_look: texture_2d<f32>;
@group(constants::MATERIAL_BIND_GROUP) @binding(109) var river_look_sampler: sampler;
@group(constants::MATERIAL_BIND_GROUP) @binding(110) var river_flow: texture_2d<f32>;
@group(constants::MATERIAL_BIND_GROUP) @binding(111) var river_flow_sampler: sampler;

/// Flow speed (world units / s) the river_flow texture's blue channel stores as 1
/// (terrains::rivers::MAX_FLOW in the editor).
const RIVER_MAX_FLOW: f32 = 4.0;
/// How much of a river's own colour shows over the game's (blue) water: true-to-life river
/// colours (peaty brown, silty grey) on their own read as mud, not water.
const RIVER_TINT: f32 = 0.45;

/// River or lake water at a point: how much it is (0 = sea), its colour (linear), the direction
/// it flows (0 for lakes), speed (world units / s) and turbidity (0 clear .. 1 opaque).
struct River {
    weight: f32,
    color: vec3<f32>,
    dir: vec2<f32>,
    speed: f32,
    turbidity: f32,
}

fn river_at(xz: vec2<f32>) -> River {
    var r: River;
    r.weight = 0.0;
    r.color = vec3(0.0);
    r.dir = vec2(0.0);
    r.speed = 0.0;
    r.turbidity = 0.0;
    if sea.rivers.z <= 0.0 {
        return r;
    }
    let uv = (xz - sea.rivers.xy) * sea.rivers.zw;
    if any(uv < vec2(0.0)) || any(uv > vec2(1.0)) {
        return r;
    }
    let look = textureSampleLevel(river_look, river_look_sampler, uv, 0.0);
    if look.a < 0.004 {
        return r;
    }
    // Stored premultiplied by the weight (so it filters right at the banks): divide it out.
    let flow = textureSampleLevel(river_flow, river_flow_sampler, uv, 0.0);
    let w = look.a;
    r.weight = w;
    r.color = pow(clamp(look.rgb / w, vec3(0.0), vec3(1.0)), vec3(2.2)); // sRGB -> linear
    let d = (flow.rg - 0.5) * 2.0 / w;
    r.dir = select(vec2(0.0), normalize(d), length(d) > 0.05);
    r.speed = flow.b / w * RIVER_MAX_FLOW;
    r.turbidity = clamp(flow.a / w, 0.0, 1.0);
    return r;
}

/// The light pattern on a river, drifting downstream: two copies of the pattern carried along
/// the flow, each starting over while the other one shows (a flow map), so it can flow forever
/// without stretching.
fn river_ripples(xz: vec2<f32>, dir: vec2<f32>, speed: f32, t: f32) -> f32 {
    let period = 3.0;
    let phase_a = fract(t / period);
    let phase_b = fract(t / period + 0.5);
    let freq = WAVE_FREQUENCY * 1.7;
    let carried = dir * speed * period * freq;
    let p = xz * freq;
    let a = ripple_cells(p - carried * phase_a);
    let b = ripple_cells(p - carried * phase_b + vec2(0.37, 0.71));
    return mix(a, b, abs(phase_a * 2.0 - 1.0));
}

fn ripple_cells(p: vec2<f32>) -> f32 {
    let ridge = 1.0 - abs(2.0 * value_noise(p * 1.7) - 1.0);
    let fine = 1.0 - abs(2.0 * value_noise(p * 3.9 + vec2(3.1, 1.7)) - 1.0);
    return pow(ridge * 0.6 + fine * 0.4, 6.0) * 0.12;
}

/// Rain on the water (Sea::rain): rings spreading from the drops. The water is cut into world
/// cells; now and then a drop lands at a random spot in a cell (more often the harder it rains)
/// and a ring spreads from it and fades. Two offset layers so the grid doesn't show. The rings
/// are stretched a little along the wind; they stay where they fell. (They drifted by wind * time:
/// with time since the start large, the wind turning a little slid them all across the sea, and
/// they stopped as it settled.) Returns the tilt of the
/// surface's slope (x, z) and how bright the ring crests are.
const RAIN_CELL: f32 = 1.05;       // world units
const RAIN_RATE: f32 = 0.9;        // drop cycles per cell per second
const RAIN_RING_MAX: f32 = 0.42;   // ring radius when it's gone (cells)
const RAIN_RING_WIDTH: f32 = 0.11; // (cells)
const RAIN_STRETCH: f32 = 0.25;    // along the wind, in a full wind
const RAIN_TILT: f32 = 0.09;
const RAIN_DENSITY: f32 = 0.5;     // share of the cells with a drop each cycle in a downpour

fn rain_ripples(xz: vec2<f32>, t: f32) -> vec3<f32> {
    let wind = sea.rain.yz;
    var tilt = vec2(0.0);
    var glint = 0.0;
    for (var layer = 0u; layer < 2u; layer++) {
        let lf = f32(layer);
        let p = xz / RAIN_CELL + vec2(lf * 0.37, lf * 0.71);
        let base = floor(p);
        let key = base + vec2(lf * 31.0, lf * 17.0);
        let cycles = t * RAIN_RATE + random2(key).x;
        let cycle = floor(cycles);
        let phase = fract(cycles);
        // Whether this cycle has a drop, and where it lands.
        let drop = random2(key + vec2(cycle * 0.137, cycle * 0.291));
        if drop.x > sea.rain.x * RAIN_DENSITY {
            continue;
        }
        let centre = base + 0.3 + 0.4 * random2(key + drop * 11.0);
        var dv = p - centre;
        dv -= wind * dot(dv, wind) * RAIN_STRETCH;
        let d = length(dv);
        // The ring: a crest with a trough inside, sin(3x) * gaussian across it, and its slope.
        let x = (d - phase * RAIN_RING_MAX) / RAIN_RING_WIDTH;
        let g = exp(-x * x);
        let fade = (1.0 - phase) * (1.0 - phase);
        let slope = (3.0 * cos(3.0 * x) - 2.0 * x * sin(3.0 * x)) * g;
        tilt += dv / max(d, 1e-4) * slope * fade * RAIN_TILT;
        glint += max(sin(3.0 * x), 0.0) * g * fade;
    }
    return vec3(tilt, glint);
}

/// World units per texture step (open_sea.rs DIST_UNIT, DEPTH_UNIT).
const DIST_UNIT: f32 = 4.0;
const DEPTH_UNIT: f32 = 0.02;
/// Water depth over which the waves grow from nothing to full size (they die down over shallow
/// banks and around low islands instead of washing over them).
const WAVE_MIN_DEPTH: f32 = 0.4;
const WAVE_FULL_DEPTH: f32 = 2.5;
/// Seabed depth (world units; the texel's mean depth) where the water stops showing the bottom.
/// The sea is at least 0.64 deep from ~2 samples off the land (the import's minimum sea depth),
/// so that counts as fully deep: only the real shallows right along the coast show the bed, not
/// offshore banks raised to the minimum.
const BED_CLEAR_DEPTH: f32 = 0.15;
const BED_DEEP_DEPTH: f32 = 0.6;
const TAU: f32 = 6.28318530718;
const GRAVITY: f32 = 9.81;
/// Slows the waves down from real deep-water speed (it reads better from above).
const WAVE_TIME: f32 = 0.7;
/// Gerstner waves: direction (radians, relative to the swell's), wavelength (world units), steepness (0..1, their sum
/// must stay under 1 or the crests fold over), patchiness (0 = the same everywhere; else the
/// frequency of the noise that varies its strength, see wave_patch). A wave's height is
/// steepness / (2 pi / length).
/// All within ~35 degrees of one wind direction: waves from opposite sides would add up to a
/// pattern that bobs in place instead of a swell rolling across the sea. The long swell is the
/// same everywhere; the shorter waves come in patches ("short-crested", as at sea), or their long
/// straight crests line up into stripes in the distance.
const WAVES: array<vec4<f32>, 4> = array<vec4<f32>, 4>(
    vec4<f32>(0.0, 60.0, 0.16, 0.0),
    vec4<f32>(0.4, 31.0, 0.16, 0.0),
    vec4<f32>(-0.6, 17.0, 0.13, 0.025),
    vec4<f32>(0.6, 9.5, 0.10, 0.04),
);
/// Where the wind's ripples run: fixed, as turning it would swim the pattern.
const HIGHLIGHT_DIR: f32 = 0.35;

/// Swell `s` (0 = a, 1 = b): its direction and weight.
fn swell(s: u32) -> vec2<f32> {
    return select(sea.swell_b.xy, sea.swell_a.xy, s == 0u);
}

/// How strong wave `w` (number `i`) of the swell rolling towards `dir` is at `xz`: 1, or for the
/// patchy ones 0.2..1.4 from noise drifting slowly with the swell.
/// Mirrored on the CPU (water/waves.rs, for boats riding the waves): keep the two the same.
fn wave_patch(w: vec4<f32>, i: u32, xz: vec2<f32>, dir: f32) -> f32 {
    if w.w <= 0.0 {
        return 1.0;
    }
    let wind = vec2(cos(dir), sin(dir));
    let p = (xz - wind * globals.time * 1.5) * w.w + vec2(f32(i) * 5.1, f32(i) * 1.7);
    return 0.2 + 1.2 * hash_noise(p);
}

/// 0..1 from integer cell coordinates (an integer hash: identical on the CPU, unlike the sin()
/// hash, whose large arguments the GPU computes imprecisely).
fn hash_cell(c: vec2<i32>) -> f32 {
    var h = (bitcast<u32>(c.x) * 0x8da6b343u) ^ (bitcast<u32>(c.y) * 0xd8163841u);
    h = (h ^ (h >> 16u)) * 0x7feb352du;
    h = (h ^ (h >> 15u)) * 0x846ca68bu;
    h = h ^ (h >> 16u);
    return f32(h >> 8u) / 16777215.0;
}

/// Smooth value noise in 0..1 on hash_cell.
fn hash_noise(p: vec2<f32>) -> f32 {
    let i = floor(p);
    let f = p - i;
    let u = f * f * (3.0 - 2.0 * f);
    let c = vec2<i32>(i);
    let a = hash_cell(c);
    let b = hash_cell(c + vec2(1, 0));
    let cc = hash_cell(c + vec2(0, 1));
    let d = hash_cell(c + vec2(1, 1));
    return mix(mix(a, b, u.x), mix(cc, d, u.x), u.y);
}
/// The sea's colours ("Fjord moss", 2026-11-29): a dark green-grey, blue-grey far out.
/// Open sea water is darker; crests let more light through (lighter, greener), troughs are darker.
/// Kept close to DEEP_COLOR, so open sea is the same water, just rougher.
const OPEN_SEA_COLOR: vec3<f32> = vec3<f32>(0.0052, 0.0116, 0.0185);
const CREST_COLOR: vec3<f32> = vec3<f32>(0.0273, 0.0545, 0.0802);
/// Sky reflected by the wave faces tilted away from the camera (a stylised fresnel: there's no
/// environment map for the PBR reflections to show).
const SKY_COLOR: vec3<f32> = vec3<f32>(0.40, 0.45, 0.50);
const SKY_REFLECTION: f32 = 0.4;
/// The same on the wind's ripples, and how much their faces lighten and darken by the sun.
const RIPPLE_SKY: f32 = 0.16;
const RIPPLE_SHADE: f32 = 2.6;
/// Direction the wave faces are shaded from (towards the sun, roughly).
const SEA_LIGHT: vec3<f32> = vec3<f32>(-0.45, 0.8, -0.4);

/// Distance to land and water depth (world units) at `xz` (only valid when sea.enabled).
fn sea_field(xz: vec2<f32>) -> vec2<f32> {
    let uv = (xz - sea.rect.xy) * sea.rect.zw;
    return textureSampleLevel(open_sea, open_sea_sampler, uv, 0.0).rg * 255.0 * vec2(DIST_UNIT, DEPTH_UNIT);
}

/// Mean water depth (world units) at `xz`: smooth, for the look (only valid when sea.enabled).
fn sea_mean_depth(xz: vec2<f32>) -> f32 {
    let uv = (xz - sea.rect.xy) * sea.rect.zw;
    return textureSampleLevel(open_sea, open_sea_sampler, uv, 0.0).b * 255.0 * DEPTH_UNIT;
}

/// Sea ice: sheltered water (near land, shallow) freezes first; exposed water needs the cold to
/// beat ICE_EXPOSURE more. Mirrored in waves.rs (Sea::ice): boats are stopped where it's drawn.
const ICE_SHELTER: vec2<f32> = vec2<f32>(3.0, 60.0);
const ICE_SHALLOW: vec2<f32> = vec2<f32>(0.4, 4.0); // (the depth channel holds 0..5.1)
const ICE_EXPOSURE: f32 = 0.6;
const ICE_FROM: f32 = 0.18;
const ICE_EDGE: f32 = 0.05;
const ICE_RAGGED: f32 = 0.08;
const ICE_RAGGED_SCALE: f32 = 0.05;
// (SeaIce::patch: full cold out to this share of its radius, fading away so far from land:
// mod.rs PATCH_FULL, PATCH_SHORE.)
const ICE_PATCH_FULL: f32 = 0.7;
const ICE_PATCH_SHORE: vec2<f32> = vec2<f32>(18.0, 40.0);
const ICE_BLUE: vec3<f32> = vec3<f32>(0.55, 0.68, 0.78);
const ICE_WHITE: vec3<f32> = vec3<f32>(0.86, 0.9, 0.94);

/// 0 open water .. 1 ice.
fn ice_at(xz: vec2<f32>) -> f32 {
    let amount = sea.ice_state.x;
    if amount <= 0.001 || sea.enabled < 0.5 {
        return 0.0;
    }
    let field = sea_field(xz);
    var gradient = clamp((dot(xz, sea.ice.xy) - sea.ice.z) / sea.ice.w, 0.0, 1.0);
    // Warmer to the south (waves.rs Sea::ice the same).
    if sea.ice_state.w > 0.0 {
        let warm_dir = vec2<f32>(cos(sea.ice_state.y), sin(sea.ice_state.y));
        gradient = gradient * (1.0 - clamp((dot(xz, warm_dir) - sea.ice_state.z) / sea.ice_state.w, 0.0, 1.0));
    }
    let patch_cold = sea.ice_patch.w * (1.0 - smoothstep(sea.ice_patch.z * ICE_PATCH_FULL, sea.ice_patch.z, distance(xz, sea.ice_patch.xy))) * (1.0 - smoothstep(ICE_PATCH_SHORE.x, ICE_PATCH_SHORE.y, field.x));
    let cold = max(gradient, patch_cold);
    let exposure = smoothstep(ICE_SHELTER.x, ICE_SHELTER.y, field.x) * smoothstep(ICE_SHALLOW.x, ICE_SHALLOW.y, field.y);
    let ragged = (hash_noise(xz * ICE_RAGGED_SCALE) - 0.5) * ICE_RAGGED;
    let freeze = cold * amount - ICE_EXPOSURE * exposure + ragged;
    return smoothstep(ICE_FROM, ICE_FROM + ICE_EDGE, freeze);
}

/// 0 at the coast and over shallows .. 1 out at open sea (0 under ice).
fn openness(xz: vec2<f32>) -> f32 {
    if sea.enabled < 0.5 {
        return 0.0;
    }
    let field = sea_field(xz);
    let sea_water = 1.0 - river_at(xz).weight; // rivers and lakes have no swell
    return smoothstep(sea.calm_distance, sea.open_distance, field.x) * smoothstep(WAVE_MIN_DEPTH, WAVE_FULL_DEPTH, field.y) * sea_water * (1.0 - ice_at(xz));
}

/// 1 .. 0 towards the edge of the loaded water (the streaming focus' load radius): how much the
/// waves may move the surface sideways. There's no next water plane past the edge, and the edge
/// pulling in would show a strip of sea floor. Mirrored in waves.rs.
fn edge_fade(xz: vec2<f32>) -> f32 {
    if sea.focus.z <= 0.0 {
        return 1.0;
    }
    let d = distance(xz, sea.focus.xy);
    return 1.0 - smoothstep(sea.focus.z - 45.0, sea.focus.z - 8.0, d);
}

/// Troughs flatten out above the seabed instead of cutting into it (and showing the sand): a
/// smooth limit at TROUGH_CLEARANCE above the bottom. Mirrored in waves.rs.
const TROUGH_CLEARANCE: f32 = 0.35;
fn limit_trough(y: f32, depth: f32) -> f32 {
    if y >= 0.0 {
        return y;
    }
    let room = max(depth - TROUGH_CLEARANCE, 0.05);
    return -room * tanh(-y / room);
}

struct SeaWave {
    offset: vec3<f32>,
    normal: vec3<f32>,
}

/// The waves at world point `xz` at `strength` (openness * wave scale): how far the surface
/// moves and its normal.
fn sea_wave(at: vec2<f32>, strength: f32) -> SeaWave {
    let xz = at + sea.drift.xy;
    var waves = WAVES;
    var offset = vec3(0.0);
    var tangent = vec3(1.0, 0.0, 0.0);
    var binormal = vec3(0.0, 0.0, 1.0);
    let t = globals.time * WAVE_TIME;
    for (var sw = 0u; sw < 2u; sw++) {
        let sv = swell(sw);
        if sv.y <= 0.0 {
            continue;
        }
        for (var i = 0u; i < 4u; i++) {
            let w = waves[i];
            let dir = sv.x + w.x;
            let d = vec2(cos(dir), sin(dir));
            let k = TAU / w.y;
            let f = k * (dot(d, xz) - sqrt(GRAVITY / k) * t);
            let s = w.z * strength * sv.y * wave_patch(w, i, xz, sv.x);
            let a = s / k;
            let sf = sin(f);
            let cf = cos(f);
            offset += vec3(d.x * a * cf, a * sf, d.y * a * cf);
            tangent += vec3(-d.x * d.x * s * sf, d.x * s * cf, -d.x * d.y * s * sf);
            binormal += vec3(-d.x * d.y * s * sf, d.y * s * cf, -d.y * d.y * s * sf);
        }
    }
    return SeaWave(offset, normalize(cross(binormal, tangent)));
}

/// The waves at a pixel, all in one pass over them (each wave's sin / cos and patch noise once):
/// the normal, and how high the waves are (-1 trough .. 1 the highest crest, whatever their
/// strength): both swells by weight, and each swell's own (x = a, y = b).
struct SeaSurface {
    normal: vec3<f32>,
    crest: f32,
    swell_crests: vec2<f32>,
}

/// `strength` as for sea_wave. `footprint`: world units a pixel covers here; waves much shorter
/// than that fade out of the normal instead of shimmering into stripes in the distance.
fn sea_surface(at: vec2<f32>, strength: f32, footprint: f32) -> SeaSurface {
    let xz = at + sea.drift.xy;
    var waves = WAVES;
    var tangent = vec3(1.0, 0.0, 0.0);
    var binormal = vec3(0.0, 0.0, 1.0);
    var crests = vec2(0.0);
    var crest = 0.0;
    var weights = 0.0;
    let t = globals.time * WAVE_TIME;
    for (var sw = 0u; sw < 2u; sw++) {
        let sv = swell(sw);
        if sv.y <= 0.0 {
            continue;
        }
        var h = 0.0;
        var total = 0.0;
        for (var i = 0u; i < 4u; i++) {
            let w = waves[i];
            let dir = sv.x + w.x;
            let d = vec2(cos(dir), sin(dir));
            let k = TAU / w.y;
            let f = k * (dot(d, xz) - sqrt(GRAVITY / k) * t);
            let amount = wave_patch(w, i, xz, sv.x);
            let sf = sin(f);
            let cf = cos(f);
            let fade = 1.0 - smoothstep(w.y * 0.12, w.y * 0.35, footprint);
            let s = w.z * strength * sv.y * amount * fade;
            tangent += vec3(-d.x * d.x * s * sf, d.x * s * cf, -d.x * d.y * s * sf);
            binormal += vec3(-d.x * d.y * s * sf, d.y * s * cf, -d.y * d.y * s * sf);
            let a = w.z / k;
            h += a * amount * sf;
            total += a;
        }
        let c = h / total;
        if sw == 0u { crests.x = c; } else { crests.y = c; }
        crest += c * sv.y;
        weights += sv.y;
    }
    return SeaSurface(normalize(cross(binormal, tangent)), crest / max(weights, 1e-4), crests);
}

@if(!PREPASS_PIPELINE)
@vertex
fn vertex(vertex_in: Vertex) -> VertexOutput {
    var out: VertexOutput;
    let vertex = decompress_vertex(vertex_in, vertex_in.instance_index);
    let world_from_local = mesh_functions::get_world_from_local(vertex_in.instance_index);
    var world = mesh_functions::mesh_position_local_to_world(world_from_local, vec4<f32>(vertex.position, 1.0));
    var normal = mesh_functions::mesh_normal_local_to_world(vertex.normal, vertex_in.instance_index);
    let strength = openness(world.xz) * sea.wave_scale;
    if strength > 0.0 {
        let wave = sea_wave(world.xz, strength);
        var offset = wave.offset;
        offset.y = limit_trough(offset.y, sea_field(world.xz).y);
        let sideways = edge_fade(world.xz);
        offset.x *= sideways;
        offset.z *= sideways;
        world = vec4(world.xyz + offset, 1.0);
        normal = wave.normal;
    }
    out.world_position = world;
    out.world_normal = normal;
    out.position = position_world_to_clip(world.xyz);
@if(VERTEX_UVS_A)
    out.uv = vertex.uv;
@if(VERTEX_UVS_B)
    out.uv_b = vertex.uv_b;
@if(VERTEX_TANGENTS)
    out.world_tangent = mesh_functions::mesh_tangent_local_to_world(world_from_local, vertex.tangent, vertex_in.instance_index);
@if(VERTEX_COLORS)
    out.color = vertex.color;
@if(VERTEX_OUTPUT_INSTANCE_INDEX)
    out.instance_index = vertex_in.instance_index;
@if(VISIBILITY_RANGE_DITHER)
    out.visibility_range_dither = mesh_functions::get_visibility_range_dither_level(vertex_in.instance_index, world_from_local[3]);
    return out;
}

/// The hull at the waterline, as a fraction of the boat's bounds (half width, half length).
const HULL_WIDTH: f32 = 0.38;
const HULL_LENGTH: f32 = 0.85;
/// How far (along, across) (both from her middle, over 0) is outside the line touching a hull's
/// outline (hull_wid * (1 - u^2)^0.6) at `u` of her half length; under 0 inside it.
fn tangent_dist(along: f32, across: f32, hull_len: f32, hull_wid: f32, u: f32) -> f32 {
    let k = 1.0 - u * u;
    let slope = hull_wid * 1.2 * u * pow(k, -0.4) / hull_len;
    return (across - hull_wid * pow(k, 0.6) + slope * (along - u * hull_len)) / sqrt(1.0 + slope * slope);
}

/// Water within this distance (view ray) in front of something, inside a hull's outline, is
/// water on its deck (see on_deck).
const DECK_THICKNESS: f32 = 1.0;
/// A small boat's floor is this far under her waterline at most.
const FLOOR_LOWEST: f32 = 0.6;
/// Over a deep bed, what's this far under the surface is still seen as well as at the bed, and
/// this far under not at all.
const SUNK_SEEN: f32 = 0.2;
const SUNK_GONE: f32 = 1.5;
/// The waves running out from a great splash: so steep, so many about the ring.
const RING_STEEP: f32 = 0.5;
/// Wake speed (units/s) at which the trail is at full strength.
const WAKE_FULL_SPEED: f32 = 12.0;

const NEG_HALF_PI: f32 = -1.57079632679;
const Y_SPEED: f32 = 0.4;
const X_SPEED: f32 = 0.3;
/// Wave cells per world unit.
const WAVE_FREQUENCY: f32 = 0.15;

const DEEP_COLOR: vec3<f32> = vec3<f32>(0.0070, 0.0168, 0.0252);
const SHALLOW_COLOR: vec3<f32> = vec3<f32>(0.0300, 0.0850, 0.0800);
const HIGHLIGHT_COLOR: vec3<f32> = vec3<f32>(0.58, 0.63, 0.66);
const FOAM_COLOR: vec3<f32> = vec3<f32>(0.72, 0.76, 0.77);
/// Thickness (world units along the view ray) at which water is fully deep-coloured / opaque.
const DEEP_THICKNESS: f32 = 3.0;
const SHALLOW_ALPHA: f32 = 0.45;
/// Over this last bit of thickness the water fades out completely, so the line where the flat
/// water cuts the terrain's triangles becomes a soft edge instead of a jagged one.
const SHORE_FADE: f32 = 0.3;
/// How strong the foam gets (0..1).
const FOAM_STRENGTH: f32 = 0.45;
const DEEP_ALPHA: f32 = 0.97;
/// Width of the foam band at the shore (world units of thickness).
const FOAM_WIDTH: f32 = 0.45;
/// The line rolling in just offshore is gone this far from the land (from, to; world units).
const LINE_OFF: vec2<f32> = vec2<f32>(4.0, 9.0);

fn rotate2d(theta: f32) -> mat2x2<f32> {
    let c = cos(theta);
    let s = sin(theta);
    return mat2x2<f32>(c, s, -s, c);
}

/// Two random numbers in 0..1 for `p`: an integer hash (pcg2d) of its bits. (The sin hash lost
/// its precision at world coordinates in the thousands, the GPU's sin of a million: neighbouring
/// cells alike, the whitecaps blocky squares in a gale, doomhalla bug report 20261217-121020.)
fn random2(p: vec2<f32>) -> vec2<f32> {
    var v = bitcast<vec2<u32>>(p) * 1664525u + 1013904223u;
    v.x += v.y * 1664525u;
    v.y += v.x * 1664525u;
    v = v ^ (v >> vec2(16u));
    v.x += v.y * 1664525u;
    v.y += v.x * 1664525u;
    v = v ^ (v >> vec2(16u));
    return vec2<f32>(v >> vec2(8u)) * (1.0 / 16777216.0);
}

/// Smooth value noise in 0..1.
fn value_noise(p: vec2<f32>) -> f32 {
    let i = floor(p);
    let f = fract(p);
    let u = f * f * (3.0 - 2.0 * f);
    let a = random2(i).x;
    let b = random2(i + vec2(1.0, 0.0)).x;
    let c = random2(i + vec2(0.0, 1.0)).x;
    let d = random2(i + vec2(1.0, 1.0)).x;
    return mix(mix(a, b, u.x), mix(c, d, u.x), u.y);
}

/// Foam patches: 0..1 coverage of noise `n` (0..1) at `density` 0..1 (0 = none, 1 = nearly all),
/// with soft edges.
fn patches(n: f32, density: f32) -> f32 {
    let threshold = 1.0 - density;
    return smoothstep(threshold, threshold + 0.25, n) * step(0.001, density);
}

/// The slope (d/dx, d/dy) of smooth gradient noise at `p`: about -1..1.
fn noise_slope(p: vec2<f32>) -> vec2<f32> {
    let i = floor(p);
    let f = p - i;
    let u = f * f * f * (f * (f * 6.0 - 15.0) + 10.0);
    let du = 30.0 * f * f * (f * (f - 2.0) + 1.0);
    let ga = random2(i) * 2.0 - 1.0;
    let gb = random2(i + vec2(1.0, 0.0)) * 2.0 - 1.0;
    let gc = random2(i + vec2(0.0, 1.0)) * 2.0 - 1.0;
    let gd = random2(i + vec2(1.0, 1.0)) * 2.0 - 1.0;
    let a = dot(ga, f);
    let b = dot(gb, f - vec2(1.0, 0.0));
    let c = dot(gc, f - vec2(0.0, 1.0));
    let d = dot(gd, f - vec2(1.0, 1.0));
    return ga + u.x * (gb - ga) + u.y * (gc - ga) + u.x * u.y * (ga - gb - gc + gd) + du * (u.yx * (a - b - c + d) + vec2(b, c) - a);
}

/// Wind ripples: turn from the wind (radians), waves a world unit, slope, speed (units / s).
const RIPPLES: array<vec4<f32>, 4> = array<vec4<f32>, 4>(
    vec4<f32>(0.0, 0.16, 0.085, 1.1),
    vec4<f32>(0.75, 0.37, 0.07, 0.8),
    vec4<f32>(-0.65, 0.85, 0.05, 0.6),
    vec4<f32>(0.3, 1.9, 0.035, 0.45),
);

/// The slope of the wind's ripples at `xz`: crests across the wind, longer than they're wide. Those
/// finer than a pixel (`footprint`, world units) can show are left out, not to shimmer.
fn ripples(xz: vec2<f32>, t: f32, footprint: f32) -> vec2<f32> {
    var slope = vec2(0.0);
    for (var i = 0u; i < 4u; i++) {
        var waves = RIPPLES;
        let r = waves[i];
        let seen = 1.0 - smoothstep(0.12, 0.4, footprint * r.y);
        if seen <= 0.0 {
            continue;
        }
        let d = vec2(cos(HIGHLIGHT_DIR + r.x), sin(HIGHLIGHT_DIR + r.x));
        let along = vec2(-d.y, d.x);
        let g = noise_slope(vec2((dot(xz, d) - t * r.w) * r.y, dot(xz, along) * r.y * 0.62) + f32(i) * 17.3);
        slope += (d * g.x + along * g.y * 0.62) * r.z * seen;
    }
    return slope;
}

/// How far out a ring of waves (of `reach` in the end) has run.
fn ring_at(reach: f32, age: f32) -> f32 {
    return reach * (0.12 + 0.88 * (1.0 - (1.0 - age) * (1.0 - age)));
}

/// A ring's never quite round: its way out from the `middle` this much shorter or longer, by the way.
fn ragged(q: vec2<f32>, middle: vec2<f32>) -> f32 {
    let way = normalize(q - middle + vec2(1e-3, 0.0));
    return 0.9 + 0.2 * value_noise(way * 1.7 + middle * 0.37);
}

/// The surface's tilt from the rings of waves of great splashes (a whale falling back).
fn ring_waves(q: vec2<f32>) -> vec2<f32> {
    var tilt = vec2(0.0);
    if any(q < wakes.splash_box.xy) || any(q > wakes.splash_box.zw) {
        return tilt;
    }
    for (var j = 0u; j < min(wakes.splash_count, 64u); j++) {
        let sp = wakes.splashes[j];
        if sp.z >= 0.0 {
            continue;
        }
        let d = distance(q, sp.xy) * ragged(q, sp.xy);
        let wide = -sp.z * 0.16;
        let x = (d - ring_at(-sp.z, sp.w)) / wide;
        if abs(x) > 2.5 || d < 0.01 {
            continue;
        }
        // (Two or three waves together, the steepest in the middle, dying down as they go.)
        tilt += (q - sp.xy) / d * sin(x * 4.5) * exp(-x * x) * (1.0 - sp.w) * RING_STEEP;
    }
    return tilt;
}

@fragment
fn fragment(
    in: VertexOutput,
    @builtin(front_facing) is_front: bool,
) -> FragmentOutput {
    var pbr_input = pbr_input_from_standard_material(in, is_front);

    let t = globals.time;
    let offset = vec2<f32>(cos(t * 0.4) * X_SPEED, -t * Y_SPEED);

    // Water thickness behind this pixel (large without a depth prepass: deep water).
    var thickness = 1000.0;
@if(DEPTH_PREPASS)
    let ground_z = depth_ndc_to_view_z(prepass_depth(in.position, 0u));
@if(DEPTH_PREPASS)
    thickness = max(depth_ndc_to_view_z(in.position.z) - ground_z, 0.0);

    // How deep the water looks: from the thickness, but at least as deep as the seabed really is
    // (the baked depth, which doesn't move with the waves): every passing trough would otherwise
    // change the thickness enough to fade patches of sand in and out. Water over ~2 deep is
    // simply deep; only real shallows show the bottom.
    var bed_deep = 0.0;
    if sea.enabled > 0.5 {
        bed_deep = smoothstep(BED_CLEAR_DEPTH, BED_DEEP_DEPTH, sea_mean_depth(in.world_position.xz));
    }
    let deep = max(smoothstep(0.0, DEEP_THICKNESS, thickness), bed_deep);
    // Out at sea the waves carry the look: a per-pixel wave normal (lighting and the faces
    // shaded towards / away from the light), lighter crests and darker troughs.
    let xz = in.world_position.xz;
    let open = openness(xz);
    let strength = open * sea.wave_scale;
    let footprint = length(fwidth(xz)); // (derivatives need uniform control flow: out here)
    var crest = 0.0;
    var swell_crests = vec2(0.0);
    var face = 0.0;
    var n = vec3(0.0, 1.0, 0.0);
    var water_color = mix(SHALLOW_COLOR, DEEP_COLOR, deep);
    if open > 0.01 {
        let surface = sea_surface(xz, strength, footprint);
        n = surface.normal;
        pbr_input.N = n;
        pbr_input.world_normal = n;
        crest = surface.crest;
        swell_crests = surface.swell_crests;
        face = dot(n, normalize(SEA_LIGHT)) - dot(vec3(0.0, 1.0, 0.0), normalize(SEA_LIGHT));
        water_color = mix(water_color, OPEN_SEA_COLOR, open * 0.35);
        water_color = mix(water_color, CREST_COLOR, smoothstep(0.45, 1.0, crest) * open * 0.5);
        water_color *= 1.0 - 0.15 * open * smoothstep(0.0, -0.9, crest);
        water_color *= clamp(1.0 + face * 2.5 * open, 0.8, 1.5);
        let v = normalize(pbr_input.V);
        let grazing = 1.0 - max(dot(n, v), 0.0);
        let flat_grazing = 1.0 - max(v.y, 0.0);
        // Only what the waves add over a flat surface, and only brightening: faces turned towards
        // the camera would otherwise darken the (already dark) water to pure navy in the distance.
        // Fades with distance too, where it only adds glare.
        let far_fade = 1.0 - 0.6 * smoothstep(0.4, 1.5, footprint);
        let fresnel = max(pow(grazing, 3.0) - pow(flat_grazing, 3.0), 0.0) * far_fade;
        water_color += SKY_COLOR * fresnel * SKY_REFLECTION * open;
    }

    // Rain rings: tilt the surface with the wind's ripples (a light side and a dark one: a ring of one
    // brightness is a drawn circle, doomhalla bug report 20261229-224856), and a faint glint (added to the
    // colour after the rivers, so they show on rivers and lakes too). Faded out where a pixel
    // covers too much water for them to show without shimmering.
    var rain_glint = 0.0;
    var rain_tilt = vec2(0.0);
    if sea.rain.x > 0.001 {
        let rings = rain_ripples(xz, t) * (1.0 - smoothstep(0.05, 0.15, footprint));
        rain_tilt = rings.xy;
        rain_glint = rings.z;
    }

    // The wind's ripples tilt the surface: their faces take the light, show more or less of the sky,
    // and glitter towards the sun. Gusts roughen it in broad patches with smoother, darker water between.
    let flowing = xz + sea.drift.xy;
    let gust = value_noise(flowing * 0.022 - vec2(t * 0.035, t * 0.012)) * 0.7 + value_noise(flowing * 0.07 - vec2(t * 0.06, 0.0)) * 0.3;
    let tilt = ripples(flowing, t, footprint) * mix(0.55, 1.35, smoothstep(0.3, 0.7, gust)) * clamp(0.7 + 0.4 * sea.wave_scale, 0.6, 1.4) + rain_tilt + ring_waves(xz);
    let rippled = normalize(n - vec3(tilt.x, 0.0, tilt.y));
    let to_eye = normalize(pbr_input.V);
    var to_sun = normalize(SEA_LIGHT);
    if lights.n_directional_lights > 0u {
        to_sun = lights.directional_lights[0].direction_to_light;
    }
    // (The sun's own reflection too: broken up by them, and by those too fine to draw here spread
    // wide. Off the bare swell it was hard white streaks.)
    pbr_input.N = rippled;
    pbr_input.world_normal = rippled;
    pbr_input.material.perceptual_roughness = mix(max(pbr_input.material.perceptual_roughness, 0.22), 0.5, smoothstep(0.03, 0.8, footprint));
    pbr_input.material.reflectance *= mix(0.8, 0.3, smoothstep(0.03, 0.8, footprint));
    let lit = dot(rippled - n, to_sun);
    let sky_seen = pow(1.0 - clamp(dot(rippled, to_eye), 0.0, 1.0), 3.0);
    let toward_sun = max(dot(rippled, normalize(to_sun + to_eye)), 0.0);
    let glitter = pow(toward_sun, 32.0) * 0.012 + pow(toward_sun, 300.0) * 0.16;
    // (How much of all that: `shine`, for rivers less.)
    let shine = SKY_COLOR * sky_seen * RIPPLE_SKY + vec3(1.0, 0.95, 0.85) * glitter;
    let shade = clamp(1.0 + lit * RIPPLE_SHADE, 0.45, 1.9) * mix(0.9, 1.12, gust);
    var color = water_color * shade + shine;
    // The height (world y) of what's behind this pixel (thickness is along the view's depth).
    let ray = normalize(in.world_position.xyz - view.world_position);
    let behind_y = in.world_position.y + ray.y * thickness / max(dot(ray, -view.world_from_view[2].xyz), 0.1);
    // (Where the bed's deep, what's under the surface goes out of sight little by little as it goes
    // down: at one share at any depth, a whale diving was seen till it went into the bed, and gone at
    // once, doomhalla bug report 20261231-102845.)
    let sunk = bed_deep * smoothstep(SUNK_SEEN, SUNK_GONE, in.world_position.y - behind_y);
    var alpha = mix(mix(SHALLOW_ALPHA, DEEP_ALPHA, deep), 1.0, sunk);

    // Rivers and lakes: their own colour, darker where deep; the light pattern drifting
    // downstream (still on lakes), fainter on murky water; murkier water shows less of its bed.
    let river = river_at(xz);
    if river.weight > 0.004 {
        let murk = river.turbidity;
        let tint = mix(water_color, river.color * mix(1.0, 0.6, deep), RIVER_TINT);
        let ripples = river_ripples(xz + offset * 0.3, river.dir, river.speed, t) * mix(0.75, 0.35, murk);
        let glint = mix(HIGHLIGHT_COLOR, river.color * 1.6 + vec3(0.15), 0.5);
        let river_color = tint * shade + shine * 0.6 + vec3(ripples) * glint;
        color = mix(color, river_color, river.weight);
        let river_alpha = mix(mix(0.45, 0.75, murk), mix(0.85, 0.96, murk), deep);
        alpha = mix(alpha, river_alpha, river.weight);
    }

    color += vec3(rain_glint * 0.05) * HIGHLIGHT_COLOR;

    // Ice: flat, matte, white where it's thick (snow on it), bluish towards its edge and where
    // it's bare; no foam, no rain rings on it.
    let ice = ice_at(xz);
    if ice > 0.001 {
        // Smooth noise at three scales: drifts of snow, bare patches, a fine frost (cell noise
        // shows its squares here: the ice is flat and close).
        let grain = hash_noise(xz * 0.045) * 0.55 + hash_noise(xz * 0.21 + vec2(3.1, 7.7)) * 0.3 + hash_noise(xz * 1.1 + vec2(9.3, 1.9)) * 0.15;
        let thick = smoothstep(0.35, 1.0, ice) * smoothstep(0.3, 0.7, grain);
        let ice_color = mix(ICE_BLUE, ICE_WHITE, thick) * (0.95 + 0.08 * grain);
        color = mix(color, ice_color, ice);
        alpha = mix(alpha, 0.98, ice);
        let flat_n = normalize(mix(n, vec3(0.0, 1.0, 0.0), ice));
        pbr_input.N = flat_n;
        pbr_input.world_normal = flat_n;
        pbr_input.material.perceptual_roughness = mix(pbr_input.material.perceptual_roughness, 0.55, ice);
    }

    // Foam: a band at the shore with a ragged, moving edge, plus a fainter second line offshore.
    // Smooth noise (not cells) for a ragged, drifting edge: streaks rather than honeycomb.
    // (The shore's foam where the shore is; the sea's, flowing with it: SeaDrift.)
    let q = in.world_position.xz;
    let qs = q + sea.drift.xy;
    let foam_noise = value_noise(q * 0.8 + offset * 1.5) * 0.6 + value_noise(q * 2.3 - offset) * 0.4;
    let edge = thickness + (foam_noise - 0.5) * FOAM_WIDTH * 1.6;
    // Foam starts just off the waterline, so it doesn't trace the jagged cut either.
    var foam = (1.0 - smoothstep(0.0, FOAM_WIDTH, edge)) * smoothstep(0.02, 0.15, thickness) * FOAM_STRENGTH;
    // Lace, not a drawn line: holes in it, and stretches of shore with hardly any for a while.
    let lace = smoothstep(0.42, 0.7, value_noise(q * 2.3 - offset * 0.6) * 0.55 + value_noise(q * 6.1 + offset * 0.4) * 0.45);
    foam *= mix(0.12, 1.0, lace) * mix(0.35, 1.1, smoothstep(0.3, 0.7, value_noise(q * 0.13 + vec2(t * 0.05, -t * 0.03))));
    // One fainter line rolling in just offshore, broken up by noise so it doesn't read as a contour.
    // (By the land only, and each stretch of shore in its own time: over a flat shallow bed all the
    // water's as thin, and a whole sheet of sea foamed at once every five seconds, doomhalla bug
    // report 20261231-195942.)
    var by_land = 1.0;
    if sea.enabled > 0.5 {
        by_land = 1.0 - smoothstep(LINE_OFF.x, LINE_OFF.y, sea_field(q).x);
    }
    let wave_line = 0.5 + 0.5 * sin(thickness * 4.0 - t * 1.2 + value_noise(q * 0.06) * 12.0);
    let wave_mask = smoothstep(0.45, 0.75, value_noise(in.world_position.xz * 0.6 - offset));
    let near_shore = 1.0 - smoothstep(FOAM_WIDTH, FOAM_WIDTH * 2.0, edge);
    // (Not on rivers and lakes: there's no surf rolling in.)
    foam = max(foam, smoothstep(0.85, 1.0, wave_line) * by_land * near_shore * wave_mask * 0.4 * lace * (1.0 - river.weight));
    // Boats. All boat foam is patchy: noise thresholded by a "density" that is highest at the
    // hull and falls off sideways and with age, so the foam thins out into flecks instead of
    // ending at a hard edge. The noise is fixed in the world (only drifting with the waves).
    let fleck = value_noise(qs * 1.4 + offset * 0.5) * 0.6 + value_noise(qs * 3.3 - offset) * 0.4;

    // Whitecaps, only out at sea and more the stronger the wind: streaks along the crests of
    // each swell's main wave (noise stretched along the crest line), breaking only in some areas
    // at a time (big slow-drifting noise).
    if open > 0.01 {
        let gusts = smoothstep(0.4, 0.75, value_noise(qs * 0.018 + vec2(t * 0.02, -t * 0.013)));
        let rough = open * smoothstep(0.3, 1.2, sea.wave_scale) * 1.5;
        for (var sw = 0u; sw < 2u; sw++) {
            let sv = swell(sw);
            if sv.y <= 0.0 {
                continue;
            }
            let d0 = vec2(cos(sv.x), sin(sv.x));
            let along = dot(qs, vec2(-d0.y, d0.x));
            let across = dot(qs, d0);
            let streak = value_noise(vec2(along * 0.16, across * 0.9) + offset) * 0.55 + value_noise(qs * 2.0 - offset) * 0.45;
            let caps = rough * gusts * smoothstep(0.5, 0.95, select(swell_crests.y, swell_crests.x, sw == 0u)) * 0.45 * min(sv.y, 1.0);
            foam = max(foam, patches(streak, caps) * 0.45);
        }
    }

    // Shore foam is turned off right around boats: their bow and stern rise through the surface,
    // which would otherwise make solid shore foam at the tips.
    var boat_total = 0.0;
    var near_boat = 0.0;
    // 0 where water inside a hull's waterline outline lies on the deck: when a crest runs up
    // higher than the boat (heading into the waves). Only there: what's right behind it is the
    // deck (thin water). Where the seabed is behind it instead, it's water seen under a hull
    // that's riding up on a wave, and must stay, or the sand shows through.
    var inside_hulls = 0.0;
    // 1 where what's behind the water, inside a hull's outline, is that hull below its waterline
    // (the bow dipped into a crest): the water stays as it is there, not faded as thin water at a
    // shore or cut as water on the deck, or the hull showed through it as a pale patch (doomhalla
    // bug report 20261220-152650).
    var under_hulls = 0.0;
    for (var i = 0u; i < min(wakes.count, 16u); i++) {
        let item = wakes.items[i];
        let size = wakes.sizes[i];
        let fwd = normalize(item.zw);
        let side = vec2(-fwd.y, fwd.x);
        let d = q - item.xy;
        let along = dot(d, fwd);
        let across = dot(d, side);
        let half_len = max(size.x, 0.5);
        // The hull at the waterline, from the mesh bounds: narrower (the bounds include the oars)
        // and shorter (the curled stem and stern posts overhang the water).
        let hull_wid = max(size.y * HULL_WIDTH, 0.3);
        let hull_len = half_len * HULL_LENGTH;
        let moving = clamp(size.z / WAKE_FULL_SPEED, 0.0, 1.0);

        // Along the hull: the distance (world units) from the hull's outline seen from above, a
        // pointed lens: half width hull_wid * (1 - u^2)^0.6 at u = along / hull_len. At rest a
        // little lapping foam; under way a little more along the front half (the bow wave).
        let u = clamp(along / hull_len, -1.0, 1.0);
        let k = max(1.0 - u * u, 1e-3);
        let w = hull_wid * pow(k, 0.6);
        // The outline's slope turns the sideways gap into a distance across the outline.
        let slope = min(hull_wid * 1.2 * abs(u) * pow(k, -0.4) / hull_len, 10.0);
        // (The gap to the outline's tangent there, and to those further in: the hull's within all of
        // them, so the greatest is nearest the truth. By the steep one at her tips alone, all the
        // water abreast of them was "at" her: a thin line of foam straight out from each end,
        // doomhalla bug report 20261231-153416.)
        var side_dist = max((abs(across) - w) / sqrt(1.0 + slope * slope), abs(across) - hull_wid);
        side_dist = max(side_dist, tangent_dist(abs(along), abs(across), hull_len, hull_wid, 0.6));
        side_dist = max(side_dist, tangent_dist(abs(along), abs(across), hull_len, hull_wid, 0.9));
        let tip_dist = length(vec2(abs(along) - hull_len, across));
        let hull_dist = select(tip_dist, min(side_dist, tip_dist), abs(along) < hull_len);
        let bow = smoothstep(-0.3, 0.6, along / hull_len) * (1.0 - smoothstep(0.85, 1.05, along / hull_len));
        // Lying still, the waves lap at her: the foam comes and goes, and runs along her sides.
        let lap = (0.5 + 0.5 * sin(t * 1.4 + along * 0.5 + f32(i) * 1.7)) * (1.0 - moving);
        let band = 0.3 + 0.4 * moving * bow + 0.35 * lap;
        let off_hull = max(hull_dist, 0.0) / band;
        let foamy = 1.0 - size.w;
        let level = wakes.levels[i];
        let waterline = level.x + along * level.y + across * level.z;
        // (Where she's thrown clear of the water, off a crest, nothing foams: her outline was left
        // drawn on the sea under her, doomhalla bug report 20261229-225042.)
        let afloat = 1.0 - smoothstep(0.12, 0.45, waterline - in.world_position.y);
        let hull_density = afloat * foamy * (0.45 + 0.25 * moving * bow + 0.15 * lap) * smoothstep(-0.3, 0.0, hull_dist) * exp(-off_hull * off_hull);
        boat_total = max(boat_total, patches(fleck, hull_density) * 0.75);
        near_boat = max(near_boat, foamy * (1.0 - smoothstep(0.3, 2.0, hull_dist)));
        // (Her deck, no lower under her waterline than a small boat's floor: a sandy sea floor
        // showed beside her where she rode up off a trough, doomhalla bug report 20261231-102805.)
        let decked = smoothstep(-FLOOR_LOWEST - 0.3, -FLOOR_LOWEST, behind_y - waterline);
        inside_hulls = max(inside_hulls, decked * (1.0 - smoothstep(-0.3, -0.1, hull_dist)));
        // The whole hull's outline here (to its tips, which the waterline's leaves out).
        let uf = clamp(along / half_len, -1.0, 1.0);
        let wf = hull_wid * pow(max(1.0 - uf * uf, 1e-3), 0.6);
        let footprint = (1.0 - smoothstep(0.92, 1.0, abs(along) / half_len)) * (1.0 - smoothstep(wf, wf + 0.2, abs(across)));
        // (Only where the water stands over her waterline. A small boat's floor is below hers, and
        // she had water in her: doomhalla bug report 20261229-225203.)
        let dipped = smoothstep(0.08, 0.25, in.world_position.y - waterline);
        under_hulls = max(under_hulls, dipped * footprint * (1.0 - smoothstep(-0.25, -0.05, behind_y - waterline)));
    }

    // Wakes: foam along the path each boat actually took (its trail points), so it stays where
    // the boat was when it turns. Churned water in the middle that widens and thins with age,
    // and a faint line at each edge spreading outward (the bow waves).
    for (var j = 1u; j < min(wakes.trail_count, 128u); j++) {
        if wakes.trail_info[j].y > 0.5 {
            continue; // first point of another boat's trail: no segment to the previous one
        }
        let a = wakes.trail[j - 1u];
        let b = wakes.trail[j];
        let ab = b.xy - a.xy;
        let t = clamp(dot(q - a.xy, ab) / max(dot(ab, ab), 1e-4), 0.0, 1.0);
        let dist = length(q - (a.xy + ab * t));
        let age = mix(a.z, b.z, t);
        let width = b.w * (0.8 + 2.5 * age);
        if dist > width * 1.6 + 2.0 {
            continue;
        }
        let strength = mix(wakes.trail_info[j - 1u].x, wakes.trail_info[j].x, t);
        let life = 1.0 - age;
        let x = dist / width;
        let core = 0.45 * strength * exp(-x * x * 2.0) * life * life;
        let edge = (dist - width * 1.3) / (0.3 + age * 1.2);
        let arm = 0.3 * strength * exp(-edge * edge) * life;
        boat_total = max(boat_total, max(patches(fleck, core), patches(fleck, arm) * 0.7) * 0.6);
    }
    // Splashes: a patch of foam that spreads a little and dissolves (patchy, like the wakes).
    // (Only pixels where there are some look at them: splash_box.)
    if all(q >= wakes.splash_box.xy) && all(q <= wakes.splash_box.zw) {
        for (var j = 0u; j < min(wakes.splash_count, 64u); j++) {
            let sp = wakes.splashes[j];
            let d = distance(q, sp.xy);
            if sp.z < 0.0 {
                // (Froth on a ring's first wave.)
                let out = (d * ragged(q, sp.xy) - ring_at(-sp.z, sp.w)) / (-sp.z * 0.1);
                let froth = 0.65 * (1.0 - sp.w) * (1.0 - sp.w) * exp(-out * out);
                boat_total = max(boat_total, patches(fleck, froth) * 0.75);
                continue;
            }
            let r = sp.z * (0.7 + 0.5 * sp.w);
            if d > r * 2.0 {
                continue;
            }
            let life = 1.0 - sp.w;
            let x = d / r;
            // (A great one's churned white, an oar's a fleck.)
            let density = mix(0.55, 1.1, smoothstep(0.8, 2.5, sp.z)) * life * sqrt(life) * exp(-x * x * 1.5);
            boat_total = max(boat_total, patches(fleck, density) * 0.7);
        }
    }
    // Things standing in the water (dock poles, rocks): the waves lap at them, a ring of foam
    // coming and going (doomhalla bug report 20261222-121455).
    for (var j = 0u; j < min(wakes.post_count, 96u); j++) {
        let po = wakes.posts[j];
        let d = distance(q, po.xy) - po.z;
        if d > 1.6 {
            continue;
        }
        let lap = 0.5 + 0.5 * sin(t * 1.6 + po.x * 0.7 + po.y * 0.4);
        let band = 0.2 + 0.25 * lap + 0.15 * po.z;
        let x = max(d, 0.0) / band;
        let density = (0.4 + 0.2 * lap) * smoothstep(-0.2, 0.0, d) * exp(-x * x);
        boat_total = max(boat_total, patches(fleck, density) * 0.7);
    }
    foam = max(foam * (1.0 - near_boat), boat_total) * (1.0 - ice);

    color = mix(color, FOAM_COLOR, foam);
    alpha = max(alpha, foam);
    let on_deck = inside_hulls * (1.0 - smoothstep(DECK_THICKNESS, DECK_THICKNESS * 1.8, thickness)) * (1.0 - under_hulls);
    alpha *= mix(smoothstep(0.0, SHORE_FADE, thickness), 1.0, under_hulls) * (1.0 - on_deck);

    pbr_input.material.base_color = vec4<f32>(color, alpha);

@if(PREPASS_PIPELINE)
    let out = deferred_output(in, pbr_input);
@if(!PREPASS_PIPELINE)
    var out: FragmentOutput;
@if(!PREPASS_PIPELINE)
    out.color = apply_pbr_lighting(pbr_input);
@if(!PREPASS_PIPELINE)
    out.color = main_pass_post_lighting_processing(pbr_input, out.color);

    return out;
}
