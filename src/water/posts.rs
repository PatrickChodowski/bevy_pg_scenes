//! Things standing in the water (dock poles, boathouse posts, rocks off the shore): where a map
//! object's mesh goes through the water's surface, the waves lap at it ([`WaterPosts`], drawn by
//! the water shader as a ring of foam about each, `update_wakes`).
//!
//! Found once per mesh, when it's first there: its triangles cut by the water's level, the cut
//! points gathered in cells of [`CELL`] units, a circle per cell (a pole is one, a rock's outline a
//! row of them).

use bevy::camera::primitives::Aabb;
use bevy::camera::visibility::VisibilitySystems;
use bevy::mesh::{Indices, VertexAttributeValues};
use bevy::platform::collections::HashMap;
use bevy::prelude::*;

use crate::follower::ChunkObject;

/// The water's level (world y): the sea's, every water chunk's.
const LEVEL: f32 = 0.0;
/// Cut points are gathered in cells this big (world units).
const CELL: f32 = 1.2;
/// A circle's radius, at least / at most (world units).
const RADIUS: (f32, f32) = (0.12, 0.9);
/// How many parents up a mesh may be from its map object (the glTF scene's own nodes between).
const DEPTH: usize = 6;

/// Where a mesh stands in the water: circles (world x, z, radius).
#[derive(Component)]
pub struct WaterPosts(pub Vec<Vec3>);

/// Looked at already.
#[derive(Component)]
struct PostsChecked;

pub(super) fn plugin(app: &mut App) {
    app.add_systems(PostUpdate, find_posts.after(VisibilitySystems::CalculateBounds).after(TransformSystems::Propagate));
}

fn find_posts(
    mut commands: Commands,
    meshes: Res<Assets<Mesh>>,
    new: Query<(Entity, &Mesh3d, &GlobalTransform, &Aabb), Without<PostsChecked>>,
    parents: Query<&ChildOf>,
    objects: Query<(), With<ChunkObject>>,
) {
    for (entity, mesh, global, aabb) in &new {
        // A map object's (not a boat, a person, the water itself).
        let mut at = entity;
        let mut of_map = false;
        for _ in 0..DEPTH {
            let Ok(parent) = parents.get(at) else { break };
            at = parent.parent();
            if objects.contains(at) {
                of_map = true;
                break;
            }
        }
        if !of_map {
            commands.entity(entity).try_insert(PostsChecked);
            continue;
        }
        // Not through the surface: nothing (most of them).
        let (centre, half) = (Vec3::from(aabb.center), Vec3::from(aabb.half_extents));
        let mut low = f32::MAX;
        let mut high = f32::MIN;
        for corner in 0..8 {
            let sign = Vec3::new(
                if corner & 1 == 0 { -1.0 } else { 1.0 },
                if corner & 2 == 0 { -1.0 } else { 1.0 },
                if corner & 4 == 0 { -1.0 } else { 1.0 },
            );
            let y = global.transform_point(centre + half * sign).y;
            (low, high) = (low.min(y), high.max(y));
        }
        if !(low < LEVEL && high > LEVEL) {
            commands.entity(entity).try_insert(PostsChecked);
            continue;
        }
        let Some(mesh) = meshes.get(&mesh.0) else { continue }; // still loading: next frame
        let posts = cut(mesh, global);
        let mut e = commands.entity(entity);
        e.try_insert(PostsChecked);
        if !posts.is_empty() {
            e.try_insert(WaterPosts(posts));
        }
    }
}

/// The circles where `mesh`, placed by `global`, goes through the water.
fn cut(mesh: &Mesh, global: &GlobalTransform) -> Vec<Vec3> {
    let Some(VertexAttributeValues::Float32x3(positions)) = mesh.attribute(Mesh::ATTRIBUTE_POSITION) else {
        return Vec::new();
    };
    let world: Vec<Vec3> = positions.iter().map(|&p| global.transform_point(Vec3::from(p))).collect();
    let indices: Vec<usize> = match mesh.indices() {
        Some(Indices::U16(i)) => i.iter().map(|&i| i as usize).collect(),
        Some(Indices::U32(i)) => i.iter().map(|&i| i as usize).collect(),
        None => (0..world.len()).collect(),
    };
    // Where each edge crossing the surface crosses it, by cell.
    let mut cells: HashMap<(i32, i32), Vec<Vec2>> = HashMap::default();
    for tri in indices.chunks_exact(3) {
        for (a, b) in [(tri[0], tri[1]), (tri[1], tri[2]), (tri[2], tri[0])] {
            let (Some(&a), Some(&b)) = (world.get(a), world.get(b)) else { continue };
            if (a.y < LEVEL) == (b.y < LEVEL) {
                continue;
            }
            let p = a.lerp(b, (LEVEL - a.y) / (b.y - a.y)).xz();
            let key = ((p.x / CELL).floor() as i32, (p.y / CELL).floor() as i32);
            cells.entry(key).or_default().push(p);
        }
    }
    let mut posts: Vec<Vec3> = cells
        .values()
        .map(|points| {
            let mid = points.iter().copied().sum::<Vec2>() / points.len() as f32;
            let reach = points.iter().map(|p| p.distance(mid)).fold(0.0, f32::max);
            mid.extend(reach.clamp(RADIUS.0, RADIUS.1))
        })
        .collect();
    // (The same order every time: the HashMap's isn't.)
    posts.sort_by(|a, b| a.x.total_cmp(&b.x).then(a.y.total_cmp(&b.y)));
    posts
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_pole_through_the_water_is_one_post() {
        // A pole of radius 0.2 from y -2 to 3, at (5, 7).
        let mesh = Cylinder::new(0.2, 5.0).mesh().resolution(8).build();
        let global = GlobalTransform::from(Transform::from_xyz(5.0, 0.5, 7.0));
        let posts = cut(&mesh, &global);
        assert_eq!(posts.len(), 1, "{posts:?}");
        assert!(posts[0].xy().distance(Vec2::new(5.0, 7.0)) < 0.05, "{posts:?}");
        assert!((posts[0].z - 0.2).abs() < 0.05, "{posts:?}");
    }

    #[test]
    fn nothing_above_the_water() {
        let mesh = Mesh::from(Cuboid::new(1.0, 1.0, 1.0));
        let global = GlobalTransform::from(Transform::from_xyz(0.0, 2.0, 0.0));
        assert!(cut(&mesh, &global).is_empty());
    }
}
