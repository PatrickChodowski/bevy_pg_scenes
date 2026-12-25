//! Scene files (a map's `{name}.scene.*`, its chunks' `scenes/chunk_{i}.scene.*`): binary
//! `.scene.bin`, the SceneData in bincode (serde, standard config) packed with zstd (pure Rust:
//! ruzstd), after a short header ([`MAGIC`]); or the old JSON `.scene.json`, still read (and
//! written for a world that wants it: the editor's world presets). A forest map tile's scene:
//! 6.2 MB of JSON, ~0.4 MB binary.
//!
//! Which a map uses is in its meta (MapMeta chunks' `scene_file`); the map's own scene and its
//! navmeshes are found by what's on disk ([`existing_asset`]).

use std::io;
use std::path::{Path, PathBuf};

use crate::types::SceneData;

/// A binary scene file's extension (without the dot).
pub const SCENE_EXT: &str = "scene.bin";
/// The old one: JSON.
pub const SCENE_JSON_EXT: &str = "scene.json";
/// The first bytes of a `.scene.bin`, then the format's version.
pub const MAGIC: &[u8; 5] = b"PGSCN";
const VERSION: u8 = 1;

fn invalid(e: impl std::fmt::Display) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, e.to_string())
}

/// A scene file's extension: binary or JSON.
pub fn scene_ext(binary: bool) -> &'static str {
    if binary { SCENE_EXT } else { SCENE_JSON_EXT }
}

/// Map `name`'s own scene file name: `{name}.scene.bin` (or `.scene.json`).
pub fn map_scene_file(name: &str, binary: bool) -> String {
    format!("{name}.{}", scene_ext(binary))
}

/// Chunk `index`'s scene file name: `chunk_{index}.scene.bin` (or `.scene.json`).
pub fn chunk_scene_file(index: impl std::fmt::Display, binary: bool) -> String {
    format!("chunk_{index}.{}", scene_ext(binary))
}

/// `path` with its `.scene.json` / `.scene.bin` (or `.nav.json` / `.nav.bin`) swapped for the other.
pub fn other_format(path: &str) -> Option<String> {
    for (a, b) in [(SCENE_EXT, SCENE_JSON_EXT), (SCENE_JSON_EXT, SCENE_EXT), ("nav.bin", "nav.json"), ("nav.json", "nav.bin")] {
        if let Some(stem) = path.strip_suffix(a) {
            return Some(format!("{stem}{b}"));
        }
    }
    None
}

/// The asset path to load for `path` (binary, as `.scene.bin` / `.nav.bin`): it, unless only the
/// old JSON file is there (by what's in the asset folder, so a world not converted still loads).
pub fn existing_asset(path: String) -> String {
    let root = bevy::asset::io::file::FileAssetReader::get_base_path().join("assets");
    if root.join(&path).exists() {
        return path;
    }
    match other_format(&path) {
        Some(other) if root.join(&other).exists() => other,
        _ => path,
    }
}

impl SceneData {
    /// The scene as a `.scene.bin` file's bytes.
    pub fn to_bytes(&self) -> io::Result<Vec<u8>> {
        let raw = bincode::serde::encode_to_vec(self, bincode::config::standard()).map_err(invalid)?;
        let mut out = Vec::with_capacity(raw.len() / 3 + 8);
        out.extend_from_slice(MAGIC);
        out.push(VERSION);
        out.extend_from_slice(&ruzstd::encoding::compress_to_vec(raw.as_slice(), ruzstd::encoding::CompressionLevel::Fastest));
        Ok(out)
    }

    /// A scene from a `.scene.bin` file's bytes, or a `.scene.json`'s.
    pub fn from_bytes(bytes: &[u8]) -> io::Result<SceneData> {
        let Some(rest) = bytes.strip_prefix(MAGIC.as_slice()) else {
            return serde_json::from_slice(bytes).map_err(invalid);
        };
        let Some((&version, packed)) = rest.split_first() else { return Err(invalid("scene file cut short")) };
        if version != VERSION {
            return Err(invalid(format!("scene file version {version}, this reads {VERSION}")));
        }
        let mut raw = Vec::with_capacity(packed.len() * 6);
        let mut decoder = ruzstd::decoding::StreamingDecoder::new(packed).map_err(invalid)?;
        io::Read::read_to_end(&mut decoder, &mut raw)?;
        let (scene, _) = bincode::serde::decode_from_slice(&raw, bincode::config::standard()).map_err(invalid)?;
        Ok(scene)
    }

    /// Writes the scene to `path`: binary for a `.scene.bin`, pretty JSON for a `.scene.json`. To
    /// a `.tmp` beside it first, then renamed over it, so a reader never finds half a file.
    pub fn write_file(&self, path: impl AsRef<Path>) -> io::Result<()> {
        let path = path.as_ref();
        if let Some(dir) = path.parent() {
            std::fs::create_dir_all(dir)?;
        }
        let bytes = if path.to_string_lossy().ends_with(SCENE_JSON_EXT) {
            serde_json::to_vec_pretty(self).map_err(invalid)?
        } else {
            self.to_bytes()?
        };
        let mut temp = path.as_os_str().to_owned();
        temp.push(".tmp");
        let temp = PathBuf::from(temp);
        std::fs::write(&temp, bytes)?;
        std::fs::rename(&temp, path).inspect_err(|_| {
            let _ = std::fs::remove_file(&temp);
        })
    }

    /// Reads the scene file at `path` (either format). Given one that isn't there, the other
    /// format's file beside it.
    pub fn read_file(path: impl AsRef<Path>) -> io::Result<SceneData> {
        let path = path.as_ref();
        match std::fs::read(path) {
            Ok(bytes) => Self::from_bytes(&bytes),
            Err(e) if e.kind() == io::ErrorKind::NotFound => {
                let Some(other) = other_format(&path.to_string_lossy()) else { return Err(e) };
                Self::from_bytes(&std::fs::read(other).map_err(|_| e)?)
            }
            Err(e) => Err(e),
        }
    }
}

/// The scene file in `dir` named `stem` + either extension (`{dir}/{stem}.scene.bin`, else
/// `.scene.json`): its path, if there's one.
pub fn find_scene(dir: &Path, stem: &str) -> Option<PathBuf> {
    [SCENE_EXT, SCENE_JSON_EXT].iter().map(|ext| dir.join(format!("{stem}.{ext}"))).find(|p| p.exists())
}

/// Map `name`'s own scene file in its folder `dir`: whichever is there, `.scene.bin` first (and
/// that if neither is).
pub fn map_scene_path(dir: &Path, name: &str) -> PathBuf {
    find_scene(dir, name).unwrap_or_else(|| dir.join(map_scene_file(name, true)))
}

/// Whether `file_name` is a scene file (either format).
pub fn is_scene_file(file_name: &str) -> bool {
    file_name.ends_with(SCENE_EXT) || file_name.ends_with(SCENE_JSON_EXT)
}

/// Loads `.scene.bin` and `.scene.json` (SceneData::from_bytes), on the loading thread.
#[derive(bevy::reflect::TypePath)]
pub struct SceneLoader;

impl bevy::asset::AssetLoader for SceneLoader {
    type Asset = SceneData;
    type Settings = ();
    type Error = io::Error;

    async fn load(
        &self,
        reader: &mut dyn bevy::asset::io::Reader,
        _settings: &(),
        _load_context: &mut bevy::asset::LoadContext<'_>,
    ) -> Result<SceneData, Self::Error> {
        let mut bytes = Vec::new();
        reader.read_to_end(&mut bytes).await?;
        SceneData::from_bytes(&bytes)
    }

    fn extensions(&self) -> &[&str] {
        &[SCENE_EXT, SCENE_JSON_EXT]
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A saved map tile's scenes, both ways: JSON, then binary and back, the same.
    #[test]
    #[ignore = "reads ../doomhalla's map files"]
    fn binary_round_trip_of_a_map_tile() {
        let dir = Path::new("../doomhalla/assets/game_map/north_europe_14_9");
        let path = find_scene(dir, "north_europe_14_9").unwrap();
        let t = std::time::Instant::now();
        let scene = SceneData::read_file(&path).unwrap();
        let read = t.elapsed();
        let bytes = scene.to_bytes().unwrap();
        let t = std::time::Instant::now();
        let back = SceneData::from_bytes(&bytes).unwrap();
        println!("{}: read {read:?}, binary {} KB, read back {:?}", path.display(), bytes.len() / 1024, t.elapsed());
        assert!(same(&scene, &back));
    }

    /// The same objects, held in maps that iterate differently (another capacity, another
    /// order put in): the same bytes (written sorted by name).
    #[test]
    fn same_scene_same_bytes() {
        use crate::types::SceneObjectData;
        use bevy::prelude::{Name, Vec3};
        let object = |x: f32| SceneObjectData { editor_asset: bevy_pg_core::prelude::EditorAsset::Scene("tree".into()), location: Vec3::new(x, 0.0, 0.0), rotation: Vec3::ZERO, scale: Vec3::ONE, data: None };
        let names: Vec<String> = (0..60).map(|i| format!("SM_Env_Tree_{i:02}")).collect();
        let scene = |capacity: usize, reverse: bool| {
            let mut objects = bevy::platform::collections::HashMap::with_capacity(capacity);
            let order: Vec<usize> = if reverse { (0..names.len()).rev().collect() } else { (0..names.len()).collect() };
            for i in order {
                objects.insert(Name::new(names[i].clone()), vec![object(i as f32)]);
            }
            SceneData { saved_loc: Vec3::ZERO, objects }
        };
        let (a, b) = (scene(0, false), scene(4096, true));
        assert_ne!(a.objects.keys().next(), b.objects.keys().next(), "the two maps should iterate differently");
        assert_eq!(a.to_bytes().unwrap(), b.to_bytes().unwrap());
        assert!(same(&SceneData::from_bytes(&a.to_bytes().unwrap()).unwrap(), &b));
    }

    /// Whether two scenes hold the same objects (the map's order is free).
    pub(crate) fn same(a: &SceneData, b: &SceneData) -> bool {
        a.saved_loc == b.saved_loc
            && a.objects.len() == b.objects.len()
            && a.objects.iter().all(|(k, v)| {
                b.objects.get(k).is_some_and(|w| {
                    serde_json::to_value(v).ok() == serde_json::to_value(w).ok()
                })
            })
    }

    /// Every map under `SCENE_CONVERT_DIR` (a map folder) written binary: its scene and its
    /// chunks' as `.scene.bin` beside the JSON, read back and checked, its meta's chunks pointed
    /// at them, then the JSON deleted. (Once, when the format changed.)
    /// `SCENE_CONVERT_DIR=../doomhalla/assets/game_map cargo test --release --lib convert -- --ignored`
    #[test]
    #[ignore = "rewrites a map folder's scenes"]
    fn convert_map_folder() {
        use rayon::prelude::*;
        use crate::types::MapMeta;
        let Ok(root) = std::env::var("SCENE_CONVERT_DIR") else { return };
        let maps: Vec<PathBuf> = std::fs::read_dir(&root).unwrap().flatten().map(|e| e.path()).filter(|p| p.is_dir()).collect();
        let convert = |json: &Path| -> (u64, u64) {
            let bin = PathBuf::from(other_format(&json.to_string_lossy()).unwrap());
            let bytes = std::fs::read(json).unwrap();
            let scene = SceneData::from_bytes(&bytes).unwrap_or_else(|e| panic!("{}: {e}", json.display()));
            scene.write_file(&bin).unwrap();
            let back = SceneData::read_file(&bin).unwrap();
            assert!(same(&scene, &back), "{}", json.display());
            (bytes.len() as u64, std::fs::metadata(&bin).unwrap().len())
        };
        let sizes: Vec<(u64, u64, usize)> = maps
            .par_iter()
            .filter_map(|dir| {
                let name = dir.file_name()?.to_string_lossy().to_string();
                let meta_path = dir.join(format!("{name}.meta.json"));
                let mut meta: MapMeta = serde_json::from_str(&std::fs::read_to_string(&meta_path).ok()?).unwrap();
                let mut jsons = vec![dir.join(map_scene_file(&name, false))];
                for chunk in &mut meta.chunks {
                    if chunk.scene_file.ends_with(SCENE_JSON_EXT) {
                        jsons.push(dir.join("scenes").join(&chunk.scene_file));
                        chunk.scene_file = other_format(&chunk.scene_file).unwrap();
                    }
                }
                let jsons: Vec<PathBuf> = jsons.into_iter().filter(|p| p.exists()).collect();
                let (mut from, mut to) = (0, 0);
                for json in &jsons {
                    let (a, b) = convert(json);
                    from += a;
                    to += b;
                }
                // The meta pointed at the binary files (as the editor writes it: pretty), then
                // the JSON scenes deleted.
                let temp = meta_path.with_extension("json.tmp");
                std::fs::write(&temp, serde_json::to_string_pretty(&meta).unwrap()).unwrap();
                std::fs::rename(&temp, &meta_path).unwrap();
                for json in &jsons {
                    std::fs::remove_file(json).unwrap();
                }
                Some((from, to, jsons.len()))
            })
            .collect();
        let (from, to, files) = sizes.iter().fold((0, 0, 0), |(a, b, n), (x, y, k)| (a + x, b + y, n + k));
        println!("{} maps, {files} scenes converted: {} MB of JSON to {} MB", sizes.len(), from / 1_000_000, to / 1_000_000);
    }

    #[test]
    fn small_scene_round_trip() {
        let mut scene = SceneData { saved_loc: bevy::math::Vec3::new(1.0, 2.0, 3.0), objects: Default::default() };
        scene.objects.insert(bevy::prelude::Name::new("tree"), vec![crate::types::SceneObjectData {
            editor_asset: serde_json::from_str(r#"{"Scene": "SM_Tree"}"#).unwrap(),
            location: bevy::math::Vec3::ONE,
            rotation: bevy::math::Vec3::ZERO,
            scale: bevy::math::Vec3::ONE,
            data: Some([("scatter".to_string(), "1".to_string())].into_iter().collect()),
        }]);
        let back = SceneData::from_bytes(&scene.to_bytes().unwrap()).unwrap();
        assert!(same(&scene, &back));
        let json = serde_json::to_vec(&scene).unwrap();
        assert!(same(&scene, &SceneData::from_bytes(&json).unwrap()));
    }
}
