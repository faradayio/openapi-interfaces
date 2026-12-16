//! Compile one source into several specs by filtering on markers such as
//! `x-internal: true`.
//!
//! The caller names each marker and what it does:
//!
//! - `--exclude KEY[=VALUE]` removes every part that has `KEY: VALUE`.
//! - `--strip KEY` keeps every part and removes only `KEY`.
//!
//! We filter after `$includeFiles` is resolved and before interfaces are
//! expanded. We work on an untyped copy of the merged document, but we only
//! look for markers where the OpenAPI document structure allows a part to be
//! removed, so text inside examples and properties with marker-like names are
//! never treated as markers.

use std::{
    collections::{BTreeMap, BTreeSet},
    fmt,
    str::FromStr,
};

use anyhow::{format_err, Error, Result};
use serde_json::{Map, Value};

use super::OpenApi;

#[cfg(test)]
mod tests;

/// Keys whose values are data, not spec. We never look inside them for
/// markers, and only look inside `examples` for `$ref`.
const DATA_KEYS: &[&str] = &["example", "examples", "default", "enum", "const"];

/// Schema keywords whose value is a single schema that cannot be removed on its
/// own.
const SUBSCHEMA_KEYS: &[&str] = &[
    "items",
    "additionalItems",
    "additionalProperties",
    "contains",
    "else",
    "if",
    "not",
    "propertyNames",
    "then",
    "unevaluatedItems",
    "unevaluatedProperties",
];

/// Schema keywords whose value is a list of schemas, any of which may be
/// removed.
const SCHEMA_LIST_KEYS: &[&str] = &["allOf", "anyOf", "oneOf"];

/// Schema keywords whose value maps names to schemas, any of which may be
/// removed.
const SCHEMA_MAP_KEYS: &[&str] = &[
    "$defs",
    "dependentSchemas",
    "patternProperties",
    "properties",
];

/// Suffixes of the schemas that an interface compiles to.
const INTERFACE_SCHEMA_SUFFIXES: &[&str] = &["", "Post", "Put", "MergePatch"];

/// The key of a marker, such as `x-internal`. Always starts with `x-`, so it
/// can never be confused with a key that OpenAPI or this tool defines.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct MarkerKey(String);

impl FromStr for MarkerKey {
    type Err = Error;

    fn from_str(s: &str) -> Result<Self> {
        if s.starts_with("x-") && s.len() > 2 {
            Ok(MarkerKey(s.to_owned()))
        } else {
            Err(format_err!(
                "marker key {:?} must start with `x-`, like `x-internal`",
                s
            ))
        }
    }
}

impl fmt::Display for MarkerKey {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

/// An `--exclude KEY[=VALUE]` flag.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Exclusion {
    /// The marker key.
    key: MarkerKey,
    /// The value that excludes a part. Parsed as YAML, so `true` is a boolean
    /// and `beta` is a string.
    value: Value,
}

impl Exclusion {
    /// Does `node` carry this marker?
    fn matches(&self, node: &Value) -> bool {
        node.get(&self.key.0) == Some(&self.value)
    }
}

impl FromStr for Exclusion {
    type Err = Error;

    fn from_str(s: &str) -> Result<Self> {
        let (key, value) = match s.split_once('=') {
            Some((key, value)) => {
                let value = serde_yaml::from_str::<Value>(value)
                    .ok()
                    .filter(|value| !value.is_null() && !value.is_object())
                    .ok_or_else(|| {
                        format_err!(
                            "marker value {:?} in {:?} must be a single YAML value, like `true` or `beta`",
                            value,
                            s
                        )
                    })?;
                (key, value)
            }
            None => (s, Value::Bool(true)),
        };
        Ok(Exclusion {
            key: key.parse()?,
            value,
        })
    }
}

impl fmt::Display for Exclusion {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.value {
            Value::String(s) => write!(f, "{}: {}", self.key, s),
            other => write!(f, "{}: {}", self.key, other),
        }
    }
}

/// Which markers to act on, and how.
#[derive(Clone, Debug, Default)]
pub struct Filter {
    /// Remove every part that has one of these markers.
    pub exclude: Vec<Exclusion>,
    /// Remove these keys from every part that is kept.
    pub strip: Vec<MarkerKey>,
    /// Fail, instead of warning, when a kept component was used only by parts
    /// that were excluded.
    pub fail_on_unused: bool,
}

impl Filter {
    /// Does this filter do anything?
    pub fn is_empty(&self) -> bool {
        self.exclude.is_empty() && self.strip.is_empty()
    }

    /// Is `key` named by any flag?
    fn names(&self, key: &str) -> bool {
        self.exclude.iter().any(|e| e.key.0 == key)
            || self.strip.iter().any(|s| s.0 == key)
    }

    /// The first exclusion marker on `node`, if any.
    fn exclusion(&self, node: &Value) -> Option<&Exclusion> {
        self.exclude.iter().find(|e| e.matches(node))
    }
}

impl OpenApi {
    /// Apply `filter` to this document. Call this after resolving
    /// `$includeFiles` and before transpiling.
    ///
    /// Returns a warning for each kept component that only excluded parts
    /// used. Fails if a kept part refers to an excluded part.
    pub fn apply_filter(&mut self, filter: &Filter) -> Result<Vec<String>> {
        if filter.is_empty() {
            return Ok(vec![]);
        }
        let original = serde_json::to_value(&*self)?;
        let mut filtered = original.clone();
        let mut walk = Walk {
            filter,
            excluded: vec![],
            excluded_members: BTreeMap::new(),
            problems: vec![],
        };
        walk.document(&mut filtered);
        walk.check_references(&original, &filtered);
        walk.check_interfaces(&filtered);
        if !walk.problems.is_empty() {
            return Err(format_err!(
                "filtering left {} problem(s):\n{}",
                walk.problems.len(),
                bulleted(&walk.problems)
            ));
        }

        let unused = unused_components(&original, &filtered);
        if filter.fail_on_unused && !unused.is_empty() {
            return Err(format_err!(
                "{} kept component(s) are used only by excluded parts (--fail-on-unused):\n{}",
                unused.len(),
                bulleted(&unused)
            ));
        }

        *self = serde_json::from_value(filtered)
            .map_err(|err| format_err!("cannot parse the filtered spec: {}", err))?;
        Ok(unused)
    }
}

/// Format `items` as an indented list.
fn bulleted(items: &[String]) -> String {
    items
        .iter()
        .map(|item| format!("  - {}", item))
        .collect::<Vec<_>>()
        .join("\n")
}

/// One step in a path through the document.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
enum Segment {
    /// A key in a mapping.
    Key(String),
    /// An index in a list.
    Index(usize),
}

/// Where a part is in the document, such as `components.schemas.Widget`.
#[derive(Clone, Debug, Default, Eq, Ord, PartialEq, PartialOrd)]
struct Path(Vec<Segment>);

impl Path {
    /// Build a path from keys.
    fn of(keys: &[&str]) -> Path {
        Path(keys.iter().map(|k| Segment::Key((*k).to_owned())).collect())
    }

    /// The path of the value at `key` in the mapping at this path.
    fn key(&self, key: &str) -> Path {
        let mut segments = self.0.clone();
        segments.push(Segment::Key(key.to_owned()));
        Path(segments)
    }

    /// The path of the value at `index` in the list at this path.
    fn index(&self, index: usize) -> Path {
        let mut segments = self.0.clone();
        segments.push(Segment::Index(index));
        Path(segments)
    }

    /// Parse a local JSON pointer, such as `/components/schemas/Widget`.
    fn from_pointer(pointer: &str) -> Path {
        Path(
            pointer
                .split('/')
                .skip(1)
                .map(|s| Segment::Key(s.replace("~1", "/").replace("~0", "~")))
                .collect(),
        )
    }

    /// Look up the value at this path. List indices may be given as keys, as
    /// they are in a JSON pointer.
    fn lookup<'a>(&self, mut value: &'a Value) -> Option<&'a Value> {
        for segment in &self.0 {
            value = match (segment, value) {
                (Segment::Key(k), Value::Object(map)) => map.get(k)?,
                (Segment::Key(k), Value::Array(list)) => {
                    list.get(k.parse::<usize>().ok()?)?
                }
                (Segment::Index(i), Value::Array(list)) => list.get(*i)?,
                _ => return None,
            };
        }
        Some(value)
    }

    /// Does this path start with `prefix`? Indices and keys that spell the same
    /// number match.
    fn starts_with(&self, prefix: &Path) -> bool {
        let text = |s: &Segment| match s {
            Segment::Key(k) => k.clone(),
            Segment::Index(i) => i.to_string(),
        };
        prefix.0.len() <= self.0.len()
            && prefix
                .0
                .iter()
                .zip(&self.0)
                .all(|(a, b)| text(a) == text(b))
    }

    /// The component this path is in, such as `components.schemas.Widget`.
    fn component(&self) -> Option<Path> {
        match self.0.as_slice() {
            [Segment::Key(c), section @ Segment::Key(_), name @ Segment::Key(_), ..]
                if c == "components" =>
            {
                Some(Path(vec![
                    Segment::Key(c.clone()),
                    section.clone(),
                    name.clone(),
                ]))
            }
            _ => None,
        }
    }
}

impl fmt::Display for Path {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let plain = |k: &str| {
            !k.is_empty()
                && k.chars()
                    .all(|c| c.is_ascii_alphanumeric() || "_-$".contains(c))
        };
        for (i, segment) in self.0.iter().enumerate() {
            match segment {
                Segment::Key(k) if plain(k) && i == 0 => write!(f, "{}", k)?,
                Segment::Key(k) if plain(k) => write!(f, ".{}", k)?,
                Segment::Key(k) => write!(f, "[{:?}]", k)?,
                Segment::Index(i) => write!(f, "[{}]", i)?,
            }
        }
        Ok(())
    }
}

/// A part that was excluded, and the marker that excluded it.
struct Excluded {
    /// Where the part was.
    path: Path,
    /// The marker, such as `x-internal: true`.
    marker: String,
}

/// State while filtering a document.
struct Walk<'a> {
    /// The markers we act on.
    filter: &'a Filter,
    /// Every part we excluded.
    excluded: Vec<Excluded>,
    /// Members excluded from each interface's own definition, by interface
    /// name and member name. Values index `excluded`.
    excluded_members: BTreeMap<String, BTreeMap<String, usize>>,
    /// Problems to report, all at once.
    problems: Vec<String>,
}

impl Walk<'_> {
    /// Remove the stripped keys from `node`. On an interface or a member,
    /// which never appear in the output, remove every key a flag names.
    fn strip(&self, node: &mut Value, every_named_key: bool) {
        if let Value::Object(map) = node {
            let filter = self.filter;
            map.retain_keys(|key| {
                !(filter.strip.iter().any(|s| s.0 == key)
                    || (every_named_key && filter.names(key)))
            });
        }
    }

    /// Should we keep `node`, found at `path`? If not, remember why.
    fn keep(&mut self, path: &Path, node: &Value) -> bool {
        match self.filter.exclusion(node) {
            Some(exclusion) => {
                self.excluded.push(Excluded {
                    path: path.clone(),
                    marker: exclusion.to_string(),
                });
                false
            }
            None => true,
        }
    }

    /// `node` cannot be removed on its own, so report a marker on it.
    fn fixed(&mut self, path: &Path, node: &Value, instead: &str) {
        if let Some(exclusion) = self.filter.exclusion(node) {
            self.problems.push(format!(
                "`{}` has `{}`, but it cannot be removed on its own. Put the marker on {} instead.",
                path, exclusion, instead
            ));
        }
    }

    /// Filter the entries of `map`, which is at `path`, visiting each entry
    /// that is kept. Returns the keys of the entries that were removed.
    fn filter_entries(
        &mut self,
        map: &mut Map<String, Value>,
        path: &Path,
        mut visit: impl FnMut(&mut Self, &Path, &str, &mut Value),
    ) -> Vec<String> {
        let mut removed = vec![];
        for (name, mut node) in std::mem::take(map) {
            let node_path = path.key(&name);
            if self.keep(&node_path, &node) {
                visit(self, &node_path, &name, &mut node);
                map.insert(name, node);
            } else {
                removed.push(name);
            }
        }
        removed
    }

    /// Filter the entries of the mapping at `key` in `parent`, visiting each
    /// entry that is kept. Removes the mapping if filtering empties it, unless
    /// `keep_empty`, and returns the keys of the entries that were removed.
    fn retain_map(
        &mut self,
        parent: &mut Value,
        parent_path: &Path,
        key: &str,
        keep_empty: bool,
        visit: impl FnMut(&mut Self, &Path, &str, &mut Value),
    ) -> Vec<String> {
        let map = match parent.get_mut(key) {
            Some(Value::Object(map)) => map,
            _ => return vec![],
        };
        let removed = self.filter_entries(map, &parent_path.key(key), visit);
        if !keep_empty && !removed.is_empty() && map.is_empty() {
            parent
                .as_object_mut()
                .expect("parent is a mapping")
                .remove(key);
        }
        removed
    }

    /// Filter the items of the list at `key` in `parent`, visiting each item
    /// that is kept. Removes the list if filtering empties it, unless
    /// `keep_empty`.
    fn retain_list(
        &mut self,
        parent: &mut Value,
        parent_path: &Path,
        key: &str,
        keep_empty: bool,
        mut visit: impl FnMut(&mut Self, &Path, &mut Value),
    ) {
        let path = parent_path.key(key);
        let list = match parent.get_mut(key) {
            Some(Value::Array(list)) => list,
            _ => return,
        };
        let before = list.len();
        for (index, mut node) in std::mem::take(list).into_iter().enumerate() {
            let node_path = path.index(index);
            if self.keep(&node_path, &node) {
                visit(self, &node_path, &mut node);
                list.push(node);
            }
        }
        if !keep_empty && before > 0 && list.is_empty() {
            parent
                .as_object_mut()
                .expect("parent is a mapping")
                .remove(key);
        }
    }

    /// Visit the value at `key` in `parent`, which cannot be removed on its
    /// own.
    fn visit_fixed(
        &mut self,
        parent: &mut Value,
        parent_path: &Path,
        key: &str,
        instead: &str,
        visit: impl FnOnce(&mut Self, &Path, &mut Value),
    ) {
        if let Some(node) = parent.get_mut(key) {
            let path = parent_path.key(key);
            self.fixed(&path, node, instead);
            visit(self, &path, node);
        }
    }

    /// Filter the whole document.
    fn document(&mut self, doc: &mut Value) {
        let root = Path::default();
        if let Some(Value::Object(paths)) = doc.get_mut("paths") {
            let paths_path = root.key("paths");
            for (name, mut item) in std::mem::take(paths) {
                // Paths hold only operations, by method.
                let mut emptied = false;
                if let Value::Object(operations) = &mut item {
                    let removed = self.filter_entries(
                        operations,
                        &paths_path.key(&name),
                        |w, path, _, op| w.operation(path, op),
                    );
                    emptied = !removed.is_empty() && operations.is_empty();
                }
                if !emptied {
                    paths.insert(name, item);
                }
            }
        }
        if let Some(components) = doc.get_mut("components") {
            self.components(&root.key("components"), components);
        }
    }

    /// Filter `components`. Any component in any section may be excluded.
    fn components(&mut self, path: &Path, components: &mut Value) {
        let sections = match components.as_object() {
            Some(map) => map.keys().cloned().collect::<Vec<_>>(),
            None => return,
        };
        for section in sections {
            self.retain_map(
                components,
                path,
                &section,
                false,
                |w, path, name, node| match section.as_str() {
                    "schemas" => w.schema(path, node),
                    "interfaces" => w.interface(path, name, node),
                    "responses" => w.response(path, node),
                    "parameters" => w.parameter(path, node),
                    "requestBodies" => w.request_body(path, node),
                    "headers" => w.header(path, node),
                    _ => w.strip(node, false),
                },
            );
        }
    }

    /// Filter an operation.
    fn operation(&mut self, path: &Path, op: &mut Value) {
        self.strip(op, false);
        self.retain_list(op, path, "parameters", false, |w, path, param| {
            w.parameter(path, param)
        });
        self.visit_fixed(op, path, "requestBody", "the operation", |w, path, body| {
            w.request_body(path, body)
        });
        self.retain_map(op, path, "responses", true, |w, path, _, response| {
            w.response(path, response)
        });
    }

    /// Filter a parameter.
    fn parameter(&mut self, path: &Path, param: &mut Value) {
        self.strip(param, false);
        self.visit_fixed(param, path, "schema", "the parameter", |w, path, schema| {
            w.schema(path, schema)
        });
        self.content(path, param);
    }

    /// Filter a request body.
    fn request_body(&mut self, path: &Path, body: &mut Value) {
        self.strip(body, false);
        self.content(path, body);
    }

    /// Filter a response.
    fn response(&mut self, path: &Path, response: &mut Value) {
        self.strip(response, false);
        self.content(path, response);
        self.retain_map(response, path, "headers", false, |w, path, _, header| {
            w.header(path, header)
        });
    }

    /// Filter a header.
    fn header(&mut self, path: &Path, header: &mut Value) {
        self.strip(header, false);
        self.visit_fixed(header, path, "schema", "the header", |w, path, schema| {
            w.schema(path, schema)
        });
        self.content(path, header);
    }

    /// Filter the media types in the `content` of `parent`.
    fn content(&mut self, path: &Path, parent: &mut Value) {
        let path = path.key("content");
        if let Some(Value::Object(content)) = parent.get_mut("content") {
            for (name, media) in content.iter_mut() {
                let media_path = path.key(name);
                self.fixed(&media_path, media, "the operation, parameter or response");
                self.strip(media, false);
                self.visit_fixed(
                    media,
                    &media_path,
                    "schema",
                    "the operation, parameter or response",
                    |w, path, schema| w.schema(path, schema),
                );
            }
        }
    }

    /// Filter a schema, which may be a `$ref` or an `$interface`.
    fn schema(&mut self, path: &Path, schema: &mut Value) {
        if !schema.is_object() {
            return;
        }
        self.strip(schema, false);
        for key in SUBSCHEMA_KEYS {
            if schema.get(key).is_some_and(Value::is_object) {
                self.visit_fixed(
                    schema,
                    path,
                    key,
                    "the enclosing property or schema",
                    |w, path, sub| w.schema(path, sub),
                );
            }
        }
        if let Some(Value::Array(items)) = schema.get_mut("prefixItems") {
            let items_path = path.key("prefixItems");
            for (index, item) in items.iter_mut().enumerate() {
                let item_path = items_path.index(index);
                self.fixed(&item_path, item, "the enclosing property or schema");
                self.schema(&item_path, item);
            }
        }
        for key in SCHEMA_LIST_KEYS {
            self.retain_list(schema, path, key, true, |w, path, sub| {
                w.schema(path, sub)
            });
        }
        for key in SCHEMA_MAP_KEYS {
            let removed =
                self.retain_map(schema, path, key, false, |w, path, _, sub| {
                    w.schema(path, sub)
                });
            if *key == "properties" && !removed.is_empty() {
                remove_required(schema, &removed);
            }
        }
    }

    /// Filter an interface.
    fn interface(&mut self, path: &Path, name: &str, interface: &mut Value) {
        self.strip(interface, true);
        if interface.get("$includes").is_some() {
            // This is a JSON Merge Patch over another interface, so we exclude
            // a member by setting it to `null`.
            let members_path = path.key("members");
            if let Some(Value::Object(members)) = interface.get_mut("members") {
                for (member_name, member) in members.iter_mut() {
                    let member_path = members_path.key(member_name);
                    if member.is_null() {
                        continue;
                    }
                    if self.keep(&member_path, member) {
                        self.member(&member_path, member);
                    } else {
                        self.record_member(name, member_name);
                        *member = Value::Null;
                    }
                }
            }
        } else {
            let removed = self.retain_map(
                interface,
                path,
                "members",
                false,
                |w, path, _, member| w.member(path, member),
            );
            for member_name in removed {
                self.record_member(name, &member_name);
            }
        }
        if let Some(additional) = interface.get_mut("additionalMembers") {
            let additional_path = path.key("additionalMembers");
            if self.keep(&additional_path, additional) {
                self.member(&additional_path, additional);
            } else {
                interface
                    .as_object_mut()
                    .expect("interface is a mapping")
                    .remove("additionalMembers");
            }
        }
        self.retain_list(interface, path, "oneOf", true, |w, _, item| {
            w.strip(item, true)
        });
    }

    /// Remember that the last part we excluded was `member` of `interface`.
    fn record_member(&mut self, interface: &str, member: &str) {
        self.excluded_members
            .entry(interface.to_owned())
            .or_default()
            .insert(member.to_owned(), self.excluded.len() - 1);
    }

    /// Filter an interface member.
    fn member(&mut self, path: &Path, member: &mut Value) {
        self.strip(member, true);
        self.visit_fixed(member, path, "schema", "the member", |w, path, schema| {
            w.schema(path, schema)
        });
    }

    /// The excluded part at or above `path`, if any.
    fn excluded_at(&self, path: &Path) -> Option<&Excluded> {
        self.excluded.iter().find(|e| path.starts_with(&e.path))
    }

    /// Report every kept reference to an excluded part.
    fn check_references(&mut self, original: &Value, filtered: &Value) {
        let mut references = vec![];
        collect_references(filtered, &Path::default(), &mut references);
        for (from, target) in references {
            let target = resolve_interface_schema(original, target);
            if target.lookup(original).is_none() || target.lookup(filtered).is_some() {
                continue;
            }
            let problem = match self.excluded_at(&target) {
                Some(excluded) => format!(
                    "`{}` refers to `{}`, which `{}` excludes. Exclude the referring part too, or remove the marker from `{}`.",
                    from, target, excluded.marker, excluded.path
                ),
                None => format!("`{}` refers to `{}`, which was removed.", from, target),
            };
            self.problems.push(problem);
        }
    }

    /// Report kept interfaces that need a member we excluded.
    fn check_interfaces(&mut self, filtered: &Value) {
        let interfaces = match filtered.pointer("/components/interfaces") {
            Some(Value::Object(interfaces)) => interfaces,
            _ => return,
        };
        // The base of each interface that uses `$includes`.
        let base_of = |name: &str| -> Option<&str> {
            interfaces.get(name)?.get("$includes")?.as_str()
        };
        // Members excluded from `name` or anything it includes, nearest first.
        let excluded_in_chain = |name: &str, member: &str| -> Option<usize> {
            let mut seen = BTreeSet::new();
            let mut current = Some(name);
            while let Some(name) = current {
                if !seen.insert(name) {
                    break;
                }
                if let Some(&index) =
                    self.excluded_members.get(name).and_then(|m| m.get(member))
                {
                    return Some(index);
                }
                current = base_of(name);
            }
            None
        };

        let mut problems = vec![];
        for (name, interface) in interfaces {
            let path = Path::of(&["components", "interfaces", name]);

            // A member that an `$includes` patch changes must not be excluded
            // from the base.
            if let (Some(base), Some(Value::Object(members))) =
                (base_of(name), interface.get("members"))
            {
                for (member, patch) in members {
                    if patch.is_null() {
                        continue;
                    }
                    if let Some(index) = excluded_in_chain(base, member) {
                        let excluded = &self.excluded[index];
                        problems.push(format!(
                            "`{}` changes member `{}` of `{}`, which `{}` excludes at `{}`. Exclude it here too, or remove the marker.",
                            path.key("members").key(member), member, base, excluded.marker, excluded.path
                        ));
                    }
                }
            }

            // The discriminator member must not be excluded.
            let mut current = Some(name.as_str());
            let mut seen = BTreeSet::new();
            let discriminator = loop {
                match current {
                    Some(n) if seen.insert(n) => {
                        if let Some(d) = interfaces
                            .get(n)
                            .and_then(|i| i.get("discriminatorMemberName"))
                            .and_then(Value::as_str)
                        {
                            break Some(d);
                        }
                        current = base_of(n);
                    }
                    _ => break None,
                }
            };
            if let Some(discriminator) = discriminator {
                if let Some(index) = excluded_in_chain(name, discriminator) {
                    let excluded = &self.excluded[index];
                    problems.push(format!(
                        "`{}` is `{}`, which `{}` excludes at `{}`. Exclude the interface too, or remove the marker.",
                        path.key("discriminatorMemberName"), discriminator, excluded.marker, excluded.path
                    ));
                }
            }
        }
        self.problems.extend(problems);
    }
}

/// Remove `names` from the `required` list of `schema`, and drop the list if
/// it is then empty.
fn remove_required(schema: &mut Value, names: &[String]) {
    let map = schema.as_object_mut().expect("schema is a mapping");
    if let Some(Value::Array(required)) = map.get_mut("required") {
        required.retain(|r| !names.iter().any(|n| Some(n.as_str()) == r.as_str()));
        if required.is_empty() {
            map.remove("required");
        }
    }
}

/// A local reference to a component, as a path.
fn component_path(section: &str, name: &str) -> Path {
    Path::of(&["components", section, name])
}

/// A local `$ref` value, as a path. Returns `None` for a reference to another
/// file.
fn ref_path(reference: &str) -> Option<Path> {
    reference.strip_prefix('#').map(Path::from_pointer)
}

/// A discriminator mapping value, which may be a `$ref` value or a bare schema
/// name, as a path.
fn mapping_path(target: &str) -> Option<Path> {
    if target.contains('#') || target.contains('/') || target.contains('.') {
        ref_path(target)
    } else {
        Some(component_path("schemas", target))
    }
}

/// If `target` is a schema generated from an interface, refer to the
/// interface instead.
fn resolve_interface_schema(original: &Value, target: Path) -> Path {
    if target.lookup(original).is_some() {
        return target;
    }
    if let [Segment::Key(c), Segment::Key(s), Segment::Key(name)] = target.0.as_slice()
    {
        if c == "components" && s == "schemas" {
            for suffix in INTERFACE_SCHEMA_SUFFIXES {
                if let Some(base) = name.strip_suffix(suffix) {
                    let interface = component_path("interfaces", base);
                    if interface.lookup(original).is_some() {
                        return interface;
                    }
                }
            }
        }
    }
    target
}

/// Find every reference in `node`: `$ref`, `$interface`, `$includes`,
/// discriminator mappings and security requirements. Each comes with the path
/// of the part that holds it.
fn collect_references(node: &Value, path: &Path, out: &mut Vec<(Path, Path)>) {
    match node {
        Value::Object(map) => {
            for (key, value) in map {
                let value_path = path.key(key);
                match (key.as_str(), value) {
                    // Extensions and data hold no references, except an
                    // `examples` mapping of Example Objects.
                    (k, _) if k.starts_with("x-") => {}
                    ("examples", Value::Object(examples)) => {
                        for (name, example) in examples {
                            if let Some(target) = example
                                .get("$ref")
                                .and_then(Value::as_str)
                                .and_then(ref_path)
                            {
                                out.push((value_path.key(name), target));
                            }
                        }
                    }
                    (k, _) if DATA_KEYS.contains(&k) => {}
                    ("$ref", Value::String(target)) => {
                        if let Some(target) = ref_path(target) {
                            out.push((path.clone(), target));
                        }
                    }
                    ("$interface" | "$includes", Value::String(target)) => {
                        let base = target.split('#').next().unwrap_or_default();
                        out.push((path.clone(), component_path("interfaces", base)));
                    }
                    ("discriminator", Value::Object(discriminator)) => {
                        if let Some(Value::Object(mapping)) =
                            discriminator.get("mapping")
                        {
                            let mapping_at = value_path.key("mapping");
                            for (name, target) in mapping {
                                if let Some(target) =
                                    target.as_str().and_then(mapping_path)
                                {
                                    out.push((mapping_at.key(name), target));
                                }
                            }
                        }
                    }
                    ("security", Value::Array(requirements)) => {
                        for (index, requirement) in requirements.iter().enumerate() {
                            if let Value::Object(requirement) = requirement {
                                for scheme in requirement.keys() {
                                    out.push((
                                        value_path.index(index),
                                        component_path("securitySchemes", scheme),
                                    ));
                                }
                            }
                        }
                    }
                    _ => collect_references(value, &value_path, out),
                }
            }
        }
        Value::Array(list) => {
            for (index, item) in list.iter().enumerate() {
                collect_references(item, &path.index(index), out);
            }
        }
        _ => {}
    }
}

/// The components that each part of `doc` refers to, directly.
struct Uses {
    /// Components used by each operation, and by the root `security`.
    roots: BTreeMap<Path, BTreeSet<Path>>,
    /// Components used by each component.
    components: BTreeMap<Path, BTreeSet<Path>>,
}

impl Uses {
    /// Find what every operation and component in `doc` uses.
    fn of(doc: &Value) -> Uses {
        let mut roots = BTreeMap::new();
        let mut components = BTreeMap::<Path, BTreeSet<Path>>::new();
        let mut references = vec![];
        collect_references(doc, &Path::default(), &mut references);
        for (from, target) in references {
            let target = match resolve_interface_schema(doc, target).component() {
                Some(target) => target,
                None => continue,
            };
            let user = match from.0.as_slice() {
                [Segment::Key(p), item, method, ..] if p == "paths" => {
                    Path(vec![Segment::Key(p.clone()), item.clone(), method.clone()])
                }
                [Segment::Key(s), ..] if s == "security" => Path::of(&["security"]),
                _ => match from.component() {
                    Some(component) => {
                        components.entry(component).or_default().insert(target);
                        continue;
                    }
                    None => continue,
                },
            };
            roots
                .entry(user)
                .or_insert_with(BTreeSet::new)
                .insert(target);
        }
        Uses { roots, components }
    }

    /// Every component reachable from `start`.
    fn reachable<'a>(
        &self,
        start: impl IntoIterator<Item = &'a Path>,
    ) -> BTreeSet<Path> {
        let mut seen = BTreeSet::new();
        let mut pending = start.into_iter().cloned().collect::<Vec<_>>();
        while let Some(component) = pending.pop() {
            if seen.insert(component.clone()) {
                if let Some(next) = self.components.get(&component) {
                    pending.extend(next.iter().cloned());
                }
            }
        }
        seen
    }

    /// Every component reachable from any root.
    fn used(&self) -> BTreeSet<Path> {
        self.reachable(self.roots.values().flatten())
    }
}

/// Describe each component that is kept, that something used before
/// filtering, and that nothing kept uses now.
fn unused_components(original: &Value, filtered: &Value) -> Vec<String> {
    let before = Uses::of(original);
    let after = Uses::of(filtered);
    let used_after = after.used();
    let unused = before
        .used()
        .into_iter()
        .filter(|c| c.lookup(filtered).is_some() && !used_after.contains(c))
        .collect::<Vec<_>>();
    unused
        .iter()
        .map(|component| {
            let users = before
                .roots
                .iter()
                .filter(|(root, _)| root.lookup(filtered).is_none())
                .filter(|(_, uses)| before.reachable(uses.iter()).contains(component))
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

/// `Map::retain` is not in our version of `serde_json`.
trait RetainKeys {
    /// Keep only the entries whose key passes `keep`.
    fn retain_keys(&mut self, keep: impl FnMut(&str) -> bool);
}

impl RetainKeys for Map<String, Value> {
    fn retain_keys(&mut self, mut keep: impl FnMut(&str) -> bool) {
        let removed = self
            .keys()
            .filter(|k| !keep(k))
            .cloned()
            .collect::<Vec<_>>();
        for key in removed {
            self.remove(&key);
        }
    }
}
