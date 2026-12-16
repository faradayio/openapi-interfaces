//! Compile one source into several specs by filtering on markers such as
//! `x-internal: true`.
//!
//! The caller names each marker and what it does:
//!
//! - `--exclude KEY[=VALUE]` removes every part that has `KEY: VALUE`.
//! - `--strip KEY` keeps every part and removes only `KEY`.
//!
//! We filter after `$includeFiles` is resolved and before interfaces are
//! expanded. We work on an untyped copy of the merged document.
//!
//! `child` describes the structure of an OpenAPI document: where parts are, and
//! which of them a marker can remove. `Walk` uses it to remove marked parts and
//! marker keys, and to report a marker that it cannot act on. `visit_parts` uses
//! it to collect references. Text inside examples and properties with
//! marker-like names are never treated as markers.

use std::{
    collections::{BTreeMap, BTreeSet},
    fmt,
    str::FromStr,
};

use anyhow::{format_err, Error, Result};
use serde_json::{Map, Value};

use super::{interface::INTERFACE_VARIANTS, ref_or::split_interface_ref, OpenApi};

#[cfg(test)]
mod tests;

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
    /// Does `part` carry this marker?
    fn matches(&self, part: &Map<String, Value>) -> bool {
        part.get(&self.key.0) == Some(&self.value)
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
        self.exclude.iter().any(|e| e.key.0 == key) || self.strips(key)
    }

    /// Is `key` named by `--strip`?
    fn strips(&self, key: &str) -> bool {
        self.strip.iter().any(|s| s.0 == key)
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
    /// Problems to report, all at once.
    problems: Vec<String>,
}

impl Walk<'_> {
    /// Remove marked parts and marker keys from the whole document.
    fn document(&mut self, doc: &mut Value) {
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

    /// Should we keep `node`? If not, remember why. Reports each marker on a part
    /// that cannot be removed.
    fn keep(&mut self, on_marker: OnMarker, path: &Path, node: &Value) -> bool {
        let part = match node {
            Value::Object(part) => part,
            _ => return true,
        };
        for exclusion in self.filter.exclude.iter().filter(|e| e.matches(part)) {
            match on_marker {
                OnMarker::Remove { .. } | OnMarker::SetNull => {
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
            let keep_empty = child.on_marker == OnMarker::Remove { keep_empty: true };
            if is_emptied && !keep_empty {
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

    /// The excluded part at or above `path`, if any.
    fn excluded_at(&self, path: &Path) -> Option<&Excluded> {
        self.excluded.iter().find(|e| path.starts_with(&e.path))
    }

    /// Report every kept reference to an excluded part.
    fn check_references(&mut self, original: &Value, filtered: &Value) {
        for (from, target) in collect_references(filtered) {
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
        // What excluded `member` from `name` or anything it includes, nearest
        // first.
        let excluded_in_chain = |name: &str, member: &str| -> Option<&Excluded> {
            include_chain(interfaces, name)
                .into_iter()
                .find_map(|name| {
                    let path = component_path("interfaces", name)
                        .key("members")
                        .key(member);
                    self.excluded.iter().find(|e| e.path == path)
                })
        };

        let mut problems = vec![];
        for (name, interface) in interfaces {
            let path = component_path("interfaces", name);

            // A member that an `$includes` patch changes must not be excluded
            // from the base.
            if let (Some(base), Some(Value::Object(members))) =
                (base_of(interfaces, name), interface.get("members"))
            {
                for (member, patch) in members {
                    if patch.is_null() {
                        continue;
                    }
                    if let Some(excluded) = excluded_in_chain(base, member) {
                        problems.push(format!(
                            "`{}` changes member `{}` of `{}`, which `{}` excludes at `{}`. Exclude it here too, or remove the marker.",
                            path.key("members").key(member), member, base, excluded.marker, excluded.path
                        ));
                    }
                }
            }

            // The discriminator member must not be excluded.
            let discriminator =
                include_chain(interfaces, name).into_iter().find_map(|n| {
                    interfaces.get(n)?.get("discriminatorMemberName")?.as_str()
                });
            if let Some(discriminator) = discriminator {
                if let Some(excluded) = excluded_in_chain(name, discriminator) {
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

/// The interface that `name` names in `$includes`, if any.
fn base_of<'a>(interfaces: &'a Map<String, Value>, name: &str) -> Option<&'a str> {
    interfaces.get(name)?.get("$includes")?.as_str()
}

/// `name` and every interface it includes, nearest first. Stops at a cycle.
fn include_chain<'a>(
    interfaces: &'a Map<String, Value>,
    name: &'a str,
) -> Vec<&'a str> {
    let mut chain = vec![];
    let mut current = Some(name);
    while let Some(name) = current.filter(|name| !chain.contains(name)) {
        chain.push(name);
        current = base_of(interfaces, name);
    }
    chain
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

/// A local reference to a component, as a path.
fn component_path(section: &str, name: &str) -> Path {
    Path::of(&["components", section, name])
}

/// A local `$ref` value, as a path. Returns `None` for a reference to another
/// file.
fn ref_path(reference: &str) -> Option<Path> {
    let fragment = reference.strip_prefix('#')?;
    Some(Path::from_pointer(&percent_decode(fragment)))
}

/// Decode `%20` and the like, as they appear in a URI fragment. Leaves anything
/// that is not a valid escape as it is.
fn percent_decode(text: &str) -> String {
    let mut decoded = vec![];
    let mut rest = text.as_bytes();
    while let Some((&byte, after)) = rest.split_first() {
        let escaped = match (byte, after) {
            (b'%', [high, low, ..]) => hex_digit(*high).zip(hex_digit(*low)),
            _ => None,
        };
        match escaped {
            Some((high, low)) => {
                decoded.push(high * 16 + low);
                rest = &after[2..];
            }
            None => {
                decoded.push(byte);
                rest = after;
            }
        }
    }
    String::from_utf8_lossy(&decoded).into_owned()
}

/// The value of an ASCII hexadecimal digit.
fn hex_digit(byte: u8) -> Option<u8> {
    char::from(byte).to_digit(16).map(|digit| digit as u8)
}

/// A discriminator mapping value, which may be a `$ref` value or a bare schema
/// name, as a path. A file name such as `dog.json` looks like a schema name, so
/// the path may not exist.
fn mapping_path(target: &str) -> Option<Path> {
    if target.contains('#') {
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
            for variant in INTERFACE_VARIANTS {
                if let Some(base) = name.strip_suffix(variant.to_schema_suffix_str()) {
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

/// A kind of part. `child` says what each kind can hold.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
#[allow(clippy::missing_docs_in_private_items)]
enum Kind {
    Document,
    Paths,
    Components,
    Operation,
    Parameter,
    RequestBody,
    Response,
    Header,
    MediaType,
    /// A schema, which may be a `$ref` or an `$interface`.
    Schema,
    Interface,
    Member,
    Link,
    /// Any other part, such as a tag, a server or a callback. We can remove
    /// nothing inside it.
    Other,
}

/// How the value at a key holds parts.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Shape {
    /// The value is a part.
    One,
    /// The value is a list of parts.
    List,
    /// The value maps names that the author chose to parts. Such a name is never
    /// a keyword or a marker, whatever it is.
    Map,
}

/// What to do with a part that has an exclusion marker.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum OnMarker {
    /// Remove the part.
    Remove {
        /// Keep the list or mapping that held the part, even if it is now empty.
        keep_empty: bool,
    },
    /// Replace the part with `null`, which removes it in a JSON Merge Patch.
    SetNull,
    /// Report that the part cannot be removed on its own, and say which part to
    /// mark instead.
    MarkInstead(&'static str),
    /// Report that the part cannot be removed.
    Unsupported,
}

/// What is at one key of a part.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
struct Child {
    /// How the value holds parts.
    shape: Shape,
    /// What kind of parts they are.
    kind: Kind,
    /// What to do with one that has an exclusion marker.
    on_marker: OnMarker,
}

impl Child {
    /// A part that we know nothing about.
    const OTHER: Child = Child::new(Shape::One, Kind::Other, OnMarker::Unsupported);

    /// Describe what is at a key.
    const fn new(shape: Shape, kind: Kind, on_marker: OnMarker) -> Child {
        Child {
            shape,
            kind,
            on_marker,
        }
    }
}

/// The structure of a document: what is at `key` in `part`, which is a `kind`.
/// Returns `None` for data, which we never look inside.
///
/// This is the only place that says where markers can be, and which parts they
/// can remove.
fn child(kind: Kind, part: &Map<String, Value>, key: &str) -> Option<Child> {
    use Kind::*;
    use OnMarker::*;
    use Shape::*;

    const REMOVE: OnMarker = Remove { keep_empty: false };
    const REMOVE_KEEP_EMPTY: OnMarker = Remove { keep_empty: true };
    const MARK_CONTENT_OWNER: OnMarker =
        MarkInstead("the operation, parameter or response");
    const MARK_ENCLOSING_SCHEMA: OnMarker =
        MarkInstead("the enclosing property or schema");

    let (shape, kind, on_marker) = match (kind, key) {
        // Each path maps methods to operations.
        (Paths, _) => (Map, Operation, REMOVE),

        // The values of `x-` keys are data.
        (_, key) if key.starts_with("x-") => return None,

        (Document, "paths") => (One, Paths, Unsupported),
        (Document, "components") => (One, Components, Unsupported),

        (Components, "schemas") => (Map, Schema, REMOVE),
        (Components, "interfaces") => (Map, Interface, REMOVE),
        (Components, "responses") => (Map, Response, REMOVE),
        (Components, "parameters") => (Map, Parameter, REMOVE),
        (Components, "requestBodies") => (Map, RequestBody, REMOVE),
        (Components, "headers") => (Map, Header, REMOVE),
        (Components, "links") => (Map, Link, REMOVE),
        (Components, _) => (Map, Other, REMOVE),

        (Operation, "parameters") => (List, Parameter, REMOVE),
        (Operation, "requestBody") => (One, RequestBody, MarkInstead("the operation")),
        (Operation, "responses") => (Map, Response, REMOVE_KEEP_EMPTY),

        (Parameter, "schema") => (One, Schema, MarkInstead("the parameter")),
        (Header, "schema") => (One, Schema, MarkInstead("the header")),
        (Response, "headers") => (Map, Header, REMOVE),
        (Parameter | RequestBody | Response | Header, "content") => {
            (Map, MediaType, MARK_CONTENT_OWNER)
        }
        (MediaType, "schema") => (One, Schema, MARK_CONTENT_OWNER),

        (
            Schema,
            "$defs" | "dependentSchemas" | "patternProperties" | "properties",
        ) => (Map, Schema, REMOVE),
        (Schema, "allOf" | "anyOf" | "oneOf") => (List, Schema, REMOVE_KEEP_EMPTY),
        (Schema, "prefixItems") => (List, Schema, MARK_ENCLOSING_SCHEMA),
        (
            Schema,
            "items"
            | "additionalItems"
            | "additionalProperties"
            | "contains"
            | "else"
            | "if"
            | "not"
            | "propertyNames"
            | "then"
            | "unevaluatedItems"
            | "unevaluatedProperties",
        ) => (One, Schema, MARK_ENCLOSING_SCHEMA),

        // An interface with `$includes` is a JSON Merge Patch over another.
        (Interface, "members") if part.contains_key("$includes") => {
            (Map, Member, SetNull)
        }
        (Interface, "members") => (Map, Member, REMOVE),
        (Interface, "additionalMembers") => (One, Member, REMOVE),
        (Interface, "oneOf") => (List, Other, REMOVE_KEEP_EMPTY),
        (Member, "schema") => (One, Schema, MarkInstead("the member")),

        // The `parameters` and `requestBody` of a link are data.
        (Link, "server") => (One, Other, Unsupported),
        (Link, _) => return None,

        // The rest are the same in every kind of part. `value` is the data of an
        // Example Object. The keys of a security requirement are names, and it
        // has no parts.
        (
            _,
            "const" | "default" | "enum" | "example" | "examples" | "security"
            | "value",
        ) => return None,
        (_, "links") => (Map, Link, Unsupported),
        (
            _,
            "$defs" | "callbacks" | "content" | "dependentRequired"
            | "dependentSchemas" | "encoding" | "headers" | "mapping" | "members"
            | "parameters" | "paths" | "patternProperties" | "properties"
            | "responses" | "scopes" | "variables" | "webhooks",
        ) => (Map, Other, Unsupported),
        _ => return Some(Child::OTHER),
    };
    Some(Child::new(shape, kind, on_marker))
}

/// Call `visit` on every part of `doc`. A part is a mapping whose keys are
/// keywords or `x-` keys, not names that the author chose.
fn visit_parts(doc: &Value, visit: &mut dyn FnMut(&Path, &Map<String, Value>)) {
    visit_part(Kind::Document, &Path::default(), doc, visit);
}

/// Call `visit` on `node`, which is at `path`, and on every part below it.
fn visit_part(
    kind: Kind,
    path: &Path,
    node: &Value,
    visit: &mut dyn FnMut(&Path, &Map<String, Value>),
) {
    let part = match node {
        Value::Object(part) => part,
        Value::Array(items) => {
            for (index, item) in items.iter().enumerate() {
                visit_part(Kind::Other, &path.index(index), item, visit);
            }
            return;
        }
        _ => return,
    };
    visit(path, part);
    for (key, value) in part {
        let Child { shape, kind, .. } = match child(kind, part, key) {
            Some(child) => child,
            None => continue,
        };
        let path = path.key(key);
        match (shape, value) {
            (Shape::Map, Value::Object(entries)) => {
                for (name, entry) in entries {
                    visit_part(kind, &path.key(name), entry, visit);
                }
            }
            (Shape::List, Value::Array(items)) => {
                for (index, item) in items.iter().enumerate() {
                    visit_part(kind, &path.index(index), item, visit);
                }
            }
            (Shape::One, value) => visit_part(kind, &path, value, visit),
            // Not the shape we expect, so we know nothing about it.
            (_, value) => visit_part(Kind::Other, &path, value, visit),
        }
    }
}

/// Find every reference in `doc`. Each comes with the path of the part that
/// holds it.
fn collect_references(doc: &Value) -> Vec<(Path, Path)> {
    let mut references = vec![];
    visit_parts(doc, &mut |path, part| {
        part_references(path, part, &mut references)
    });
    references
}

/// Find the references that `part`, which is at `path`, holds itself: `$ref`,
/// `$interface`, `$includes`, a discriminator mapping, security requirements and
/// the `$ref`s of its `examples`.
fn part_references(
    path: &Path,
    part: &Map<String, Value>,
    out: &mut Vec<(Path, Path)>,
) {
    let text = |key: &str| part.get(key).and_then(Value::as_str);
    if let Some(target) = text("$ref").and_then(ref_path) {
        out.push((path.clone(), target));
    }
    for key in ["$interface", "$includes"] {
        if let Some(target) = text(key) {
            let (base, _) = split_interface_ref(target);
            out.push((path.clone(), component_path("interfaces", base)));
        }
    }
    if let Some(Value::Object(mapping)) =
        part.get("discriminator").and_then(|d| d.get("mapping"))
    {
        let mapping_at = path.key("discriminator").key("mapping");
        for (name, target) in mapping {
            if let Some(target) = target.as_str().and_then(mapping_path) {
                out.push((mapping_at.key(name), target));
            }
        }
    }
    if let Some(Value::Array(requirements)) = part.get("security") {
        let security_at = path.key("security");
        for (index, requirement) in requirements.iter().enumerate() {
            for scheme in requirement.as_object().into_iter().flat_map(Map::keys) {
                out.push((
                    security_at.index(index),
                    component_path("securitySchemes", scheme),
                ));
            }
        }
    }
    if let Some(Value::Object(examples)) = part.get("examples") {
        let examples_at = path.key("examples");
        for (name, example) in examples {
            let target = example.get("$ref").and_then(Value::as_str);
            if let Some(target) = target.and_then(ref_path) {
                out.push((examples_at.key(name), target));
            }
        }
    }
}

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
fn unused_components(original: &Value, filtered: &Value) -> Vec<String> {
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
