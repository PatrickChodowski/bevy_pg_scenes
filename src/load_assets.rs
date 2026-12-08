use bevy::prelude::*;
use bevy::asset::LoadState;
use bevy::platform::collections::{HashMap, HashSet};

use crate::types::{GameMap, MapMeta, MapOffsets, MapsData};


/// Map metas being loaded (name -> handle), for the maps of the GameMap; and the first
/// GameMap's maps, gathered until all of them are in.
#[derive(Default)]
pub(crate) struct LoadMapTracker {
    pending: HashMap<String, Handle<MapMeta>>,
    first: Option<MapsData>,
}

/// Keeps MapsData to the maps of the GameMap: loads the metas of maps added to it, drops the
/// maps taken out. MapsData appears once the first GameMap's metas have all loaded (so a game
/// that sets its GameMap once sees all of it at once); after that, maps come and go as the
/// GameMap changes (a game streaming its map list, e.g. a big world), and MapsData only changes
/// when they do. A map's meta is moved by its MapOffsets entry as it comes in (MapMeta::origin).
pub(crate) fn collect_map_data(
    game_map:      Res<GameMap>,
    ass:           Res<AssetServer>,
    metas:         Res<Assets<MapMeta>>,
    offsets:       Res<MapOffsets>,
    mut maps_data: Option<ResMut<MapsData>>,
    mut commands:  Commands,
    mut tracker:   Local<LoadMapTracker>,
){
    let tracker = &mut *tracker;
    let mut gone: Vec<String> = Vec::new();
    if game_map.is_changed() {
        let wanted: HashSet<&str> = game_map.data.iter().map(|e| e.name.as_str()).collect();
        tracker.pending.retain(|name, _| wanted.contains(name.as_str()));
        if let Some(first) = &mut tracker.first {
            first.data.retain(|name, _| wanted.contains(name.as_str()));
        }
        if let Some(maps) = &maps_data {
            gone = maps.data.keys().filter(|n| !wanted.contains(n.as_str())).cloned().collect();
        }
        for entry in game_map.data.iter() {
            let known = maps_data.as_ref().is_some_and(|m| m.data.contains_key(&entry.name))
                || tracker.first.as_ref().is_some_and(|m| m.data.contains_key(&entry.name));
            if !known && !tracker.pending.contains_key(&entry.name) {
                let path = format!("game_map/{0}/{0}.meta.json", entry.name);
                tracker.pending.insert(entry.name.clone(), ass.load(path));
            }
        }
    }

    // Metas that have loaded (or failed).
    let mut arrived: Vec<MapMeta> = Vec::new();
    tracker.pending.retain(|name, handle| {
        if matches!(ass.load_state(&*handle), LoadState::NotLoaded | LoadState::Loading) {
            return true;
        }
        match metas.get(&*handle) {
            Some(meta) => {
                if meta.heightmap.is_none() {
                    warn!(
                        "Map '{name}' uses the deprecated per-chunk mesh files; open it in the editor \
                         and export it again to convert it to a heightmap"
                    );
                }
                let mut meta = meta.clone();
                if let Some(offset) = offsets.0.get(name) {
                    meta.origin = (Vec3::from(meta.origin) + *offset).into();
                }
                arrived.push(meta);
            }
            None => warn!("Map meta for '{name}' failed to load"),
        }
        false
    });

    match &mut maps_data {
        // Not there yet: the first GameMap's maps all at once.
        None => {
            let first = tracker.first.get_or_insert_with(MapsData::default);
            for meta in arrived {
                first.data.insert(meta.name.clone(), meta);
            }
            if tracker.pending.is_empty() {
                let data = tracker.first.take().unwrap_or_default();
                info!("Loaded {} map metas", data.data.len());
                commands.insert_resource(data);
            }
        }
        // Then maps in and out (MapsData only marked changed when they do).
        Some(maps) => {
            if !gone.is_empty() || !arrived.is_empty() {
                for name in &gone {
                    maps.data.remove(name);
                }
                for meta in arrived {
                    maps.data.insert(meta.name.clone(), meta);
                }
            }
        }
    }
}
