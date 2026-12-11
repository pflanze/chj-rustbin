use std::{collections::HashMap, hash::Hash, ops::Deref, sync::Arc};

/// Return a map that contains the keys of either argument, and the
/// values of `a` for cases where both have an entry for the same key.
pub fn hashmap_union<K: Hash + Eq + Clone, V: Clone>(
    a: Arc<HashMap<K, V>>,
    b: Arc<HashMap<K, V>>,
) -> Arc<HashMap<K, V>> {
    if a.is_empty() {
        b
    } else if b.is_empty() {
        a
    } else {
        let mut h = a.deref().clone();
        for (k, v) in &*b {
            match h.entry(k.clone()) {
                std::collections::hash_map::Entry::Occupied(_) => (),
                std::collections::hash_map::Entry::Vacant(vacant_entry) => {
                    vacant_entry.insert(v.clone());
                }
            }
        }
        Arc::new(h)
    }
}
