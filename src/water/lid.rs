//! A lid over each hull: it keeps the sea out of her.
//!
//! The water's a sheet that runs on through a boat's hull, and a crest stands over her deck. So each
//! has a lid, never seen, inside her gunwale: drawn before the water, it writes only its depth, and
//! the water under it isn't drawn. It's cut from her own mesh, and lies on her however she rolls.
//!
//! (The water's shader did it before, leaving itself out within a hull's outline guessed from her
//! size. Wherever that wasn't quite her shape, the sandy sea floor showed beside her, pale, in the
//! shape of a hull: doomhalla bug reports 20261220-152650, 20261231-102805, 20270101-192511,
//! 20270101-221220, -221811.)

use bevy::asset::{load_internal_asset, uuid_handle, RenderAssetUsages};
use bevy::camera::visibility::RenderLayers;
use bevy::light::{NotShadowCaster, NotShadowReceiver};
use bevy::mesh::{Indices, MeshVertexBufferLayoutRef, PrimitiveTopology, VertexAttributeValues};
use bevy::pbr::{MaterialPipeline, MaterialPipelineKey};
use bevy::platform::collections::HashMap;
use bevy::prelude::*;
use bevy::render::render_resource::{AsBindGroup, ColorWrites, RenderPipelineDescriptor, SpecializedMeshPipelineError};
use bevy::shader::ShaderRef;

use super::depth::Wakes;

const LID_SHADER: Handle<Shader> = uuid_handle!("5a7d1c1e-0f6b-4b0e-9a55-3c8f2d6e7b11");
/// Cut across so many times from end to end.
const CUTS: usize = 40;
/// Her planks are looked for this high over her waterline (her model's units): not her rigging.
const PLANKS: (f32, f32) = (-0.2, 1.5);
/// The lid's edge lies this far in from her planks' outside and under the top of them, within the rail.
const WITHIN: f32 = 0.06;

pub struct LidPlugin;

impl Plugin for LidPlugin {
    fn build(&self, app: &mut App) {
        load_internal_asset!(app, LID_SHADER, "lid.wgsl", Shader::from_wgsl);
        app.add_plugins(MaterialPlugin::<LidMaterial>::default()).add_systems(Update, put_on_lids);
    }
}

#[derive(Asset, TypePath, AsBindGroup, Clone, Debug, Default)]
pub struct LidMaterial {}

impl Material for LidMaterial {
    fn fragment_shader() -> ShaderRef {
        LID_SHADER.into()
    }
    fn alpha_mode(&self) -> AlphaMode {
        AlphaMode::Blend
    }
    /// Before all else that's seen through, the water first of it.
    fn depth_bias(&self) -> f32 {
        -1.0e5
    }
    fn enable_prepass() -> bool {
        false
    }
    fn enable_shadows() -> bool {
        false
    }
    fn specialize(_: &MaterialPipeline, descriptor: &mut RenderPipelineDescriptor, _: &MeshVertexBufferLayoutRef, _: MaterialPipelineKey<Self>) -> Result<(), SpecializedMeshPipelineError> {
        descriptor.primitive.cull_mode = None;
        if let Some(depth) = &mut descriptor.depth_stencil {
            depth.depth_write_enabled = Some(true);
        }
        for target in descriptor.fragment.iter_mut().flat_map(|f| f.targets.iter_mut()).flatten() {
            target.write_mask = ColorWrites::empty();
        }
        Ok(())
    }
}

/// The lid a hull has on, and the mesh it was cut from.
#[derive(Component)]
struct Lid {
    from: AssetId<Mesh>,
    lid:  Option<Entity>,
}

/// Lids cut already: by the hull's points, size and how low the lid lies.
type Cut = HashMap<(usize, [u32; 3]), Option<Handle<Mesh>>>;

/// Each hull in the water has its lid, a new one if its mesh is changed.
fn put_on_lids(
    mut commands:  Commands,
    hulls:         Query<(Entity, &Mesh3d, &Wakes, Option<&Lid>, Option<&RenderLayers>)>,
    mut meshes:    ResMut<Assets<Mesh>>,
    mut materials: ResMut<Assets<LidMaterial>>,
    mut material:  Local<Option<Handle<LidMaterial>>>,
    mut cut:       Local<Cut>,
) {
    for (hull, mesh, wakes, has, layers) in &hulls {
        if has.is_some_and(|l| l.from == mesh.id()) {
            continue;
        }
        let Some(shape) = meshes.get(&mesh.0) else { continue }; // still loading
        let size = wakes.hull.unwrap_or_default();
        let key = (shape.count_vertices(), [size.x, size.y, wakes.lid.unwrap_or(-1.0)].map(f32::to_bits));
        let lid = match cut.get(&key) {
            Some(lid) => lid.clone(),
            None => {
                let lid = lid_of(shape, wakes.lid).map(|m| meshes.add(m));
                cut.insert(key, lid.clone());
                lid
            }
        };
        if let Some(old) = has.and_then(|l| l.lid) {
            commands.entity(old).try_despawn();
        }
        let material = material.get_or_insert_with(|| materials.add(LidMaterial {})).clone();
        let lid = lid.map(|lid| {
            let lid = commands.spawn((Name::new("Hull lid"), Mesh3d(lid), MeshMaterial3d(material), Transform::default(), NotShadowCaster, NotShadowReceiver, Pickable::IGNORE, ChildOf(hull))).id();
            if let Some(layers) = layers {
                commands.entity(lid).insert(layers.clone());
            }
            lid
        });
        commands.entity(hull).try_insert(Lid { from: mesh.id(), lid });
    }
}

/// The lid for a hull (across her X, along her Y, up Z, the waterline at 0), at the top of her
/// planks, or no higher than `low`.
fn lid_of(hull: &Mesh, low: Option<f32>) -> Option<Mesh> {
    let Some(VertexAttributeValues::Float32x3(points)) = hull.attribute(Mesh::ATTRIBUTE_POSITION) else { return None };
    let indices: Vec<usize> = hull.indices()?.iter().collect();
    let (stern, bow) = points.iter().fold((f32::MAX, f32::MIN), |(a, b), p| (a.min(p[1]), b.max(p[1])));
    let step = (bow - stern) / CUTS as f32;
    if step <= 0.0 {
        return None;
    }
    // Each edge, where the cuts cross it: the points there, by cut.
    let mut across: Vec<Vec<Vec2>> = vec![Vec::new(); CUTS];
    for t in indices.chunks_exact(3) {
        for k in 0..3 {
            let (a, b) = (Vec3::from(points[t[k]]), Vec3::from(points[t[(k + 1) % 3]]));
            let (a, b) = if a.y <= b.y { (a, b) } else { (b, a) };
            // (Cut `c` is at stern + (c + 0.5) * step.)
            let first = ((a.y - stern) / step - 0.5).ceil().max(0.0) as usize;
            for c in first..CUTS {
                let y = stern + (c as f32 + 0.5) * step;
                if y >= b.y {
                    break;
                }
                let p = a.lerp(b, (y - a.y) / (b.y - a.y));
                if (PLANKS.0..PLANKS.1).contains(&p.z) {
                    across[c].push(Vec2::new(p.x, p.z));
                }
            }
        }
    }
    // Her rail each side, there.
    let mut rails: Vec<[Vec3; 2]> = Vec::new();
    for (c, points) in across.iter().enumerate() {
        let y = stern + (c as f32 + 0.5) * step;
        let side = |s: f32| {
            let out = points.iter().map(|p| p.x * s).fold(0.0, f32::max);
            let top = points.iter().filter(|p| p.x * s > out - 0.1).map(|p| p.y).fold(f32::MIN, f32::max);
            (out > 0.0).then(|| Vec3::new(s * (out - WITHIN).max(0.0), y, (top - WITHIN).min(low.unwrap_or(f32::MAX))))
        };
        if let (Some(port), Some(starboard)) = (side(-1.0), side(1.0)) {
            rails.push([port, starboard]);
        }
    }
    if rails.len() < 2 {
        return None;
    }
    let corners: Vec<[f32; 3]> = rails.iter().flatten().map(|p| p.to_array()).collect();
    let sides = (0..rails.len() as u32 - 1).flat_map(|k| [0, 1, 2, 2, 1, 3].map(|c| k * 2 + c)).collect();
    Some(
        Mesh::new(PrimitiveTopology::TriangleList, RenderAssetUsages::default())
            .with_inserted_attribute(Mesh::ATTRIBUTE_POSITION, corners)
            .with_inserted_indices(Indices::U32(sides)),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A trough with its rails 1 up and 2 out, a yard high over it: the lid lies within the rails.
    #[test]
    fn a_lid_lies_within_the_rails() {
        let mut hull = vec![];
        for s in [-1.0f32, 1.0] {
            hull.extend([[0.0, -5.0, -0.5], [0.0, 5.0, -0.5], [2.0 * s, 5.0, 1.0], [0.0, -5.0, -0.5], [2.0 * s, 5.0, 1.0], [2.0 * s, -5.0, 1.0]]);
        }
        hull.extend([[-4.0, -0.1, 6.0], [4.0, -0.1, 6.0], [4.0, 0.3, 6.0]]);
        let n = hull.len() as u32;
        let mesh = Mesh::new(PrimitiveTopology::TriangleList, RenderAssetUsages::default()).with_inserted_attribute(Mesh::ATTRIBUTE_POSITION, hull).with_inserted_indices(Indices::U32((0..n).collect()));
        let corners = |low| match lid_of(&mesh, low).unwrap().attribute(Mesh::ATTRIBUTE_POSITION).unwrap() {
            VertexAttributeValues::Float32x3(p) => p.clone(),
            _ => unreachable!(),
        };
        let lid = corners(None);
        assert_eq!(lid.len(), CUTS * 2);
        assert!(lid.iter().all(|p| (p[0].abs() - 1.94).abs() < 1e-3 && (p[2] - 0.94).abs() < 1e-3), "{lid:?}");
        assert!(corners(Some(0.4)).iter().all(|p| (p[2] - 0.4).abs() < 1e-3));
    }
}
