//! Remove marked parts and marker keys from a document.

use serde_json::{Map, Value};

use super::{
    flags::Filter,
    path::Path,
    structure::{child, Child, IfEmptied, Kind, OnMarker, Shape},
};

/// A part that was excluded, and the marker that excluded it.
pub(super) struct Excluded {
    /// Where the part was.
    pub(super) path: Path,
    /// The marker, such as `x-internal: true`.
    pub(super) marker: String,
}

/// State while filtering a document.
pub(super) struct Walk<'a> {
    /// The markers we act on.
    pub(super) filter: &'a Filter,
    /// Every part we excluded.
    pub(super) excluded: Vec<Excluded>,
    /// Problems to report, all at once.
    pub(super) problems: Vec<String>,
}

impl Walk<'_> {
    /// Remove marked parts and marker keys from the whole document.
    pub(super) fn document(&mut self, doc: &mut Value) {
        self.visit(
            Child::new(Shape::One, Kind::Document, OnMarker::Unsupported),
            &Path::default(),
            doc,
        );
    }

    /// Filter `node`, which `child` describes and which is at `path`. Returns
    /// false if the caller must remove it.
    fn visit(&mut self, child: Child, path: &Path, node: &mut Value) -> bool {
        let keep = self.keep(child.on_marker, path, node);
        if keep {
            self.part(child.kind, path, node);
        }
        keep
    }

    /// Should we keep `node`? If not, remember why. Reports each marker that has a
    /// bad value, or that is on a part that cannot be removed.
    fn keep(&mut self, on_marker: OnMarker, path: &Path, node: &Value) -> bool {
        let part = match node {
            Value::Object(part) => part,
            _ => return true,
        };
        for bad in self.filter.bad_markers(part) {
            let advice = match on_marker {
                OnMarker::Remove(_) | OnMarker::SetNull => format!(
                    "Write `{key}: true` to remove this part, or `{key}: false` to keep it.",
                    key = bad.key
                ),
                OnMarker::MarkInstead(instead) => format!(
                    "This part cannot be removed on its own. Put the marker on {} instead.",
                    instead
                ),
                OnMarker::Unsupported => {
                    "`--exclude` cannot remove this part. Remove the marker.".to_owned()
                }
            };
            self.problems.push(format!("`{}` {} {}", path, bad, advice));
        }
        for exclusion in self.filter.exclude.iter().filter(|e| e.matches(part)) {
            match on_marker {
                OnMarker::Remove(_) | OnMarker::SetNull => {
                    self.excluded.push(Excluded {
                        path: path.clone(),
                        marker: exclusion.to_string(),
                    });
                    return false;
                }
                OnMarker::MarkInstead(instead) => self.problems.push(format!(
                    "`{}` has `{}`, but it cannot be removed on its own. Put the marker on {} instead.",
                    path, exclusion, instead
                )),
                OnMarker::Unsupported => self.problems.push(format!(
                    "`{}` has `{}`, but `--exclude` cannot remove this part. Remove the marker.",
                    path, exclusion
                )),
            }
        }
        true
    }

    /// Filter everything below `node`, which is a `kind` that we keep.
    fn part(&mut self, kind: Kind, path: &Path, node: &mut Value) {
        let part = match node {
            Value::Object(part) => part,
            Value::Array(items) => {
                self.items(Child::OTHER, path, items);
                return;
            }
            _ => return,
        };
        self.strip(kind, part);
        let mut removed_properties = vec![];
        for key in part.keys().cloned().collect::<Vec<_>>() {
            let child = match child(kind, part, &key) {
                Some(child) => child,
                None => continue,
            };
            let path = path.key(&key);
            let value = part.get_mut(&key).expect("key is in part");
            let is_emptied = match (child.shape, value) {
                (Shape::Map, Value::Object(entries)) => {
                    let removed = self.entries(child, &path, entries);
                    let is_emptied = !removed.is_empty() && entries.is_empty();
                    if kind == Kind::Schema && key == "properties" {
                        removed_properties = removed;
                    }
                    is_emptied
                }
                (Shape::List, Value::Array(items)) => {
                    self.items(child, &path, items) && items.is_empty()
                }
                (Shape::One, value) => !self.visit(child, &path, value),
                // Not the shape we expect, so we know nothing about it.
                (_, value) => !self.visit(Child::OTHER, &path, value),
            };
            let keep_holder =
                child.on_marker == OnMarker::Remove(IfEmptied::KeepHolder);
            if is_emptied && !keep_holder {
                part.remove(&key);
            }
        }
        if !removed_properties.is_empty() {
            remove_property_names(part, &removed_properties);
        }
    }

    /// Filter each entry of a mapping. Returns the names that were removed.
    fn entries(
        &mut self,
        child: Child,
        path: &Path,
        entries: &mut Map<String, Value>,
    ) -> Vec<String> {
        let mut removed = vec![];
        for (name, mut entry) in std::mem::take(entries) {
            if self.visit(child, &path.key(&name), &mut entry) {
                entries.insert(name, entry);
            } else if child.on_marker == OnMarker::SetNull {
                entries.insert(name, Value::Null);
            } else {
                removed.push(name);
            }
        }
        removed
    }

    /// Filter each item of a list. Returns true if any were removed.
    fn items(&mut self, child: Child, path: &Path, items: &mut Vec<Value>) -> bool {
        let before = items.len();
        let mut index = 0;
        items.retain_mut(|item| {
            let item_path = path.index(index);
            index += 1;
            self.visit(child, &item_path, item)
        });
        items.len() < before
    }

    /// Remove marker keys from `part`: each key that `--strip` names, and every
    /// key that a flag names where no `x-` key may reach the output.
    fn strip(&self, kind: Kind, part: &mut Map<String, Value>) {
        let allows_extensions = !matches!(kind, Kind::Interface | Kind::Member)
            && !part.contains_key("$ref")
            && !part.contains_key("$interface");
        part.retain(|key, _| {
            if allows_extensions {
                !self.filter.strips(key)
            } else {
                !self.filter.names(key)
            }
        });
    }
}

/// Remove the properties `names` from the keywords of `schema` that refer to
/// properties by name, and drop each keyword that is then empty.
fn remove_property_names(schema: &mut Map<String, Value>, names: &[String]) {
    let is_removed = |name: &str| names.iter().any(|n| n == name);
    let remove_from_list = |list: &mut Value| {
        if let Value::Array(list) = list {
            list.retain(|name| !name.as_str().is_some_and(is_removed));
        }
    };

    if let Some(required) = schema.get_mut("required") {
        remove_from_list(required);
    }
    if let Some(Value::Object(dependents)) = schema.get_mut("dependentRequired") {
        dependents.retain(|name, required| {
            remove_from_list(required);
            !is_removed(name) && !is_empty(required)
        });
    }
    if let Some(Value::Object(dependents)) = schema.get_mut("dependentSchemas") {
        dependents.retain(|name, _| !is_removed(name));
    }
    for keyword in ["required", "dependentRequired", "dependentSchemas"] {
        if schema.get(keyword).is_some_and(is_empty) {
            schema.remove(keyword);
        }
    }
}

/// Is `node` a list or mapping with nothing in it?
fn is_empty(node: &Value) -> bool {
    match node {
        Value::Array(list) => list.is_empty(),
        Value::Object(map) => map.is_empty(),
        _ => false,
    }
}
