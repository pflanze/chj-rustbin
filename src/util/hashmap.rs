use std::{collections::HashMap, hash::Hash, sync::Arc};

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
        let mut a = a;
        let h = Arc::make_mut(&mut a);
        for (k, v) in &*b {
            match h.entry(k.clone()) {
                std::collections::hash_map::Entry::Occupied(_) => (),
                std::collections::hash_map::Entry::Vacant(vacant_entry) => {
                    vacant_entry.insert(v.clone());
                }
            }
        }
        a
    }
}

/// Add entries from `b` to `a`. Where `a` didn't have the key, it is
/// entered, where it had it, the value is pushed onto the value
/// vector.
pub fn hashmap_union_add1<K: Hash + Eq + Clone, V: Clone>(
    a: &mut HashMap<K, Vec<V>>,
    b: Arc<HashMap<K, V>>,
) {
    match Arc::try_unwrap(b) {
        Ok(b) => {
            for (k, v) in b {
                match a.entry(k) {
                    std::collections::hash_map::Entry::Occupied(vec) => {
                        vec.into_mut().push(v);
                    }
                    std::collections::hash_map::Entry::Vacant(vacant_entry) => {
                        vacant_entry.insert(vec![v]);
                    }
                }
            }
        }
        Err(b) => {
            for (k, v) in &*b {
                match a.entry(k.clone()) {
                    std::collections::hash_map::Entry::Occupied(vec) => {
                        vec.into_mut().push(v.clone());
                    }
                    std::collections::hash_map::Entry::Vacant(vacant_entry) => {
                        vacant_entry.insert(vec![v.clone()]);
                    }
                }
            }
        }
    }
}

/// Add entries from `b` to `a`. Where `a` didn't have the key, it is
/// entered, where it had it, the value is pushed onto the value
/// vector.
pub fn hashmap_union_add_mut<K: Hash + Eq + Clone, V: Clone>(
    a: &mut HashMap<K, Vec<V>>,
    b: Arc<HashMap<K, Vec<V>>>,
) {
    match Arc::try_unwrap(b) {
        Ok(b) => {
            for (k, vs) in b {
                match a.entry(k) {
                    std::collections::hash_map::Entry::Occupied(vec) => {
                        vec.into_mut().extend(vs);
                    }
                    std::collections::hash_map::Entry::Vacant(vacant_entry) => {
                        vacant_entry.insert(vs);
                    }
                }
            }
        }
        Err(b) => {
            for (k, vs) in &*b {
                match a.entry(k.clone()) {
                    std::collections::hash_map::Entry::Occupied(vec) => {
                        vec.into_mut().extend_from_slice(vs);
                    }
                    std::collections::hash_map::Entry::Vacant(vacant_entry) => {
                        vacant_entry.insert(vs.clone());
                    }
                }
            }
        }
    }
}

/// Same as `hashmap_union_add_mut`, but functional (optimizes the
/// case where a has ref-count 1)
pub fn hashmap_union_add<K: Hash + Eq + Clone, V: Clone>(
    mut a: Arc<HashMap<K, Vec<V>>>,
    b: Arc<HashMap<K, Vec<V>>>,
) -> Arc<HashMap<K, Vec<V>>> {
    hashmap_union_add_mut(Arc::make_mut(&mut a), b);
    a
}
