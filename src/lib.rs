pub mod follower;
mod water;
pub mod weather;
pub mod terrain;

pub mod spawning;
pub mod plugin;
pub mod events;
pub mod types;
pub mod load_assets;
pub mod scene_file;


pub mod prelude {
    pub use crate::types::{SceneData, SceneObjectData, Static, AssetSource, AssetSourceType, AssignComponents, PGSerializedMesh, 
        Markee, Marker, Spawnee, Spawner, MapMeta, MapsData, MapChunk, GameMap, GameMapEntry, StreamingFocus, PreloadFocus, MapOffsets,
        MARKER_LOCATION, MARKER_ENTRYPORT, MARKER_EXITPORT, MARKER_NAME, MARKER_CITY, MARKER_TIER, MARKER_SOURCE,
        MARKER_NPC, MARKER_FIRE, MARKER_BERTH, MARKER_BOW, MARKER_OUT, MARKER_NPC_ID, MARKER_ROLE, MARKER_TITLE, MARKER_BEHAVIOUR, MARKER_IDLE, MARKER_YAW,
        marker_id, marker_radius,
    };
    pub use crate::events::{LoadMap, LoadScene};
    pub use crate::scene_file::{SCENE_EXT, SCENE_JSON_EXT, scene_ext, map_scene_file, chunk_scene_file, find_scene, map_scene_path, is_scene_file, existing_asset, SceneLoader};
    pub use crate::plugin::{PGScenesPlugin, ScenesSet, LoadPlayerScene, SceneTransition, SetScene, MapSettings};
    pub use crate::water::depth::{Wakes, WakeHitter, render_to_depth};
    pub use crate::terrain::{
        TerrainMaterialPlugin, TerrainMaterial, TerrainLayersExtension, TerrainLayers, TerrainLayersConfig, TerrainSnow,
        TerrainLayerConfig, TerrainRegionConfig, TerrainParams, TERRAIN_LAYERS, MAX_REGIONS, MAX_REGION_POINTS, SPLAT_TEXTURES, terrain_material, terrain_material_with_ground, ground_loader_settings, terrain_base_material,
        new_splat_image, splat_sampler, splat_loader_settings, rgba8_pixels, NoisePattern,
    };
    pub use crate::terrain::heightmap::{
        MapHeightmap, grid_normal, encode_heights, decode_heights, decode_colors, chunk_mesh, chunk_mesh_lod,
    };
    pub use crate::water::{WaterPlugin, WaveUpdate, WaterData, WaterMaterial, WaterMaterialExtension, nice_water, simple_water, water_plane, SeaUniform, SeaIce, SeaDrift, Crest, ThrownWave, ThrownWaves, WaterSplashes, HullFoam};
    pub use crate::water::open_sea::{OpenSeaField, WATER_LEVEL};
    pub use crate::water::waves::{Sea, SeaParams};
    pub use crate::weather::{WeatherPlugin, Wind, WindDriver, Rain};
}
