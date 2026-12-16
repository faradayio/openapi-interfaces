//! Find components that only excluded parts used.

use std::collections::{BTreeMap, BTreeSet};

use serde_json::Value;

use super::{
    path::Path,
    references::{collect_references, resolve_interface_schema},
};

/// The components that each part of a document refers to, directly.
///
/// Each user is a component, or a root: anything outside `components`, such as an
/// operation or a webhook.
struct Uses(BTreeMap<Path, BTreeSet<Path>>);

impl Uses {
    /// Find what every root and component in `doc` uses.
    fn of(doc: &Value) -> Uses {
        let mut uses = BTreeMap::<Path, BTreeSet<Path>>::new();
        for (from, target) in collect_references(doc) {
            // An operation is three steps deep, as in `paths["/widgets"].get`.
            let user = from
                .component()
                .unwrap_or_else(|| Path(from.0.iter().take(3).cloned().collect()));
            if let Some(target) = resolve_interface_schema(doc, target).component() {
                uses.entry(user).or_default().insert(target);
            }
        }
        Uses(uses)
    }

    /// Each root, and the components it uses directly.
    fn roots(&self) -> impl Iterator<Item = (&Path, &BTreeSet<Path>)> {
        self.0.iter().filter(|(user, _)| user.component().is_none())
    }

    /// Every component reachable from `start`.
    fn reachable<'a>(
        &'a self,
        start: impl IntoIterator<Item = &'a Path>,
    ) -> BTreeSet<&'a Path> {
        let mut seen = BTreeSet::new();
        let mut pending = start.into_iter().collect::<Vec<_>>();
        while let Some(component) = pending.pop() {
            if seen.insert(component) {
                pending.extend(self.0.get(component).into_iter().flatten());
            }
        }
        seen
    }

    /// Every component reachable from any root.
    fn used(&self) -> BTreeSet<&Path> {
        self.reachable(self.roots().flat_map(|(_, uses)| uses))
    }
}

/// Describe each component that is kept, that something used before
/// filtering, and that nothing kept uses now.
pub(super) fn unused_components(original: &Value, filtered: &Value) -> Vec<String> {
    let before = Uses::of(original);
    let after = Uses::of(filtered);
    let used_after = after.used();
    let unused = before
        .used()
        .into_iter()
        .filter(|c| c.lookup(filtered).is_some() && !used_after.contains(c))
        .collect::<Vec<_>>();
    if unused.is_empty() {
        return vec![];
    }

    let excluded_roots = before
        .roots()
        .filter(|(root, _)| root.lookup(filtered).is_none())
        .map(|(root, uses)| (root, before.reachable(uses)))
        .collect::<Vec<_>>();
    unused
        .into_iter()
        .map(|component| {
            let users = excluded_roots
                .iter()
                .filter(|(_, reachable)| reachable.contains(component))
                .map(|(root, _)| format!("`{}`", root))
                .collect::<Vec<_>>();
            let by = if users.is_empty() {
                String::new()
            } else {
                format!(" ({})", users.join(", "))
            };
            format!(
                "`{}` is kept, but only excluded parts used it{}. Exclude it too, or delete it.",
                component, by
            )
        })
        .collect()
}
