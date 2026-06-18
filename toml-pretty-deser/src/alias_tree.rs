//! Compile-time alias introspection.
//!
//! `#[tpd]` already exposes a type's own `#[tpd(alias = ...)]` declarations via
//! the generated `tpd_aliases()` method. [`TpdAliasTree`] builds on that to walk
//! a whole type tree (a struct's field types, an enum's variant types, through
//! `Option`/`Vec`/`Box`/maps) and collect every alias reachable from a root —
//! so a JSON-schema generator or test can stay in sync with the parser without a
//! hand-maintained list of types.

use std::collections::HashSet;

/// One type's aliases: `(canonical_name, &[aliases])` per aliased field/variant.
pub type AliasEntries = &'static [(&'static str, &'static [&'static str])];

/// A collected group: the type's name (matching its schemars `$def`) and its entries.
pub type AliasGroup = (&'static str, AliasEntries);

/// Recursively collect the `#[tpd(alias = ...)]` declarations reachable from a
/// type. Implemented by `#[tpd]` for structs and enums, and provided here for
/// the standard wrapper/leaf types.
pub trait TpdAliasTree {
    /// Append this type's alias group (if any) and recurse into contained types.
    /// `visited` is keyed by type name to dedupe shared types and break cycles.
    fn tpd_collect_aliases(out: &mut Vec<AliasGroup>, visited: &mut HashSet<&'static str>);
}

/// Collect all alias groups reachable from `T`, deduped by type name.
#[must_use]
pub fn collect_alias_tree<T: TpdAliasTree>() -> Vec<AliasGroup> {
    let mut out = Vec::new();
    let mut visited = HashSet::new();
    T::tpd_collect_aliases(&mut out, &mut visited);
    out
}



impl<T: TpdAliasTree> TpdAliasTree for Option<T> {
    fn tpd_collect_aliases(out: &mut Vec<AliasGroup>, visited: &mut HashSet<&'static str>) {
        T::tpd_collect_aliases(out, visited);
    }
}

impl<T: TpdAliasTree> TpdAliasTree for Box<T> {
    fn tpd_collect_aliases(out: &mut Vec<AliasGroup>, visited: &mut HashSet<&'static str>) {
        T::tpd_collect_aliases(out, visited);
    }
}

impl<T: TpdAliasTree> TpdAliasTree for Vec<T> {
    fn tpd_collect_aliases(out: &mut Vec<AliasGroup>, visited: &mut HashSet<&'static str>) {
        T::tpd_collect_aliases(out, visited);
    }
}

// Map keys are TOML keys (schema property names), not aliasable values — only
// values are traversed.
impl<K, V: TpdAliasTree> TpdAliasTree for std::collections::BTreeMap<K, V> {
    fn tpd_collect_aliases(out: &mut Vec<AliasGroup>, visited: &mut HashSet<&'static str>) {
        V::tpd_collect_aliases(out, visited);
    }
}

impl<K, V: TpdAliasTree, S> TpdAliasTree for std::collections::HashMap<K, V, S> {
    fn tpd_collect_aliases(out: &mut Vec<AliasGroup>, visited: &mut HashSet<&'static str>) {
        V::tpd_collect_aliases(out, visited);
    }
}

impl<K, V: TpdAliasTree, S> TpdAliasTree for indexmap::IndexMap<K, V, S> {
    fn tpd_collect_aliases(out: &mut Vec<AliasGroup>, visited: &mut HashSet<&'static str>) {
        V::tpd_collect_aliases(out, visited);
    }
}

impl<T: TpdAliasTree> TpdAliasTree for std::cell::RefCell<T> {
    fn tpd_collect_aliases(out: &mut Vec<AliasGroup>, visited: &mut HashSet<&'static str>) {
        T::tpd_collect_aliases(out, visited);
    }
}


impl<T: TpdAliasTree> TpdAliasTree for std::rc::Rc<T> {
    fn tpd_collect_aliases(out: &mut Vec<AliasGroup>, visited: &mut HashSet<&'static str>) {
        T::tpd_collect_aliases(out, visited);
    }
}


impl<T: TpdAliasTree> TpdAliasTree for std::sync::Arc<T> {
    fn tpd_collect_aliases(out: &mut Vec<AliasGroup>, visited: &mut HashSet<&'static str>) {
        T::tpd_collect_aliases(out, visited);
    }
}
