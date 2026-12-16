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
//! `Walk` removes marked parts where the OpenAPI document structure allows it.
//! `visit_parts` finds every part, so that we can report a marker that `Walk`
//! cannot act on, strip keys and collect references. Both follow the document
//! structure, so text inside examples and properties with marker-like names are
//! never treated as markers.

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

/// Keys whose values are data, not spec. We never look inside them for markers,
/// and only look inside `examples` for `$ref`. `value` is the data of an Example
/// Object.
const DATA_KEYS: &[&str] =
    &["const", "default", "enum", "example", "examples", "value"];

/// Keys, other than `SCHEMA_MAP_KEYS`, whose value maps names that the author
/// chose to parts. Such a name is never a keyword or a marker, whatever it is.
const NAME_MAP_KEYS: &[&str] = &[
    "callbacks",
    "content",
    "dependentRequired",
    "encoding",
    "headers",
    "mapping",
    "members",
    "parameters",
    "paths",
    "responses",
    "scopes",
    "variables",
    "webhooks",
];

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

    /// The first exclusion marker on `node`, if any.
    fn exclusion(&self, node: &Value) -> Option<&Exclusion> {
        let part = node.as_object()?;
        self.exclude.iter().find(|e| e.matches(part))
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
        walk.check_unsupported(&filtered);
        strip_keys(&mut filtered, filter);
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

    /// Look up the value at this path, to change it.
    fn lookup_mut<'a>(&self, mut value: &'a mut Value) -> Option<&'a mut Value> {
        for segment in &self.0 {
            value = match segment {
                Segment::Key(k) => value.get_mut(k)?,
                Segment::Index(i) => value.get_mut(i)?,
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
    /// Remove every key a flag names from `node`, which is an interface or a
    /// member. Those never appear in the output.
    fn strip_named(&self, node: &mut Value) {
        if let Value::Object(map) = node {
            map.retain(|key, _| !self.filter.names(key));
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

    /// `node` cannot be removed on its own, so report each marker on it. Takes
    /// the marker off, so that `check_unsupported` does not report it again.
    fn fixed(&mut self, path: &Path, node: &mut Value, instead: &str) {
        while let Some(exclusion) = self.filter.exclusion(node) {
            self.problems.push(format!(
                "`{}` has `{}`, but it cannot be removed on its own. Put the marker on {} instead.",
                path, exclusion, instead
            ));
            if let Value::Object(map) = node {
                map.remove(&exclusion.key.0);
            }
        }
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
        mut visit: impl FnMut(&mut Self, &Path, &mut Value),
    ) -> Vec<String> {
        let map = match parent.get_mut(key) {
            Some(Value::Object(map)) => map,
            _ => return vec![],
        };
        let path = parent_path.key(key);
        let mut removed = vec![];
        for (name, mut node) in std::mem::take(map) {
            let node_path = path.key(&name);
            if self.keep(&node_path, &node) {
                visit(self, &node_path, &mut node);
                map.insert(name, node);
            } else {
                removed.push(name);
            }
        }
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
        let list = match parent.get_mut(key) {
            Some(Value::Array(list)) => list,
            _ => return,
        };
        let path = parent_path.key(key);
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
        if let Some(paths) = doc.get_mut("paths") {
            // Paths hold only operations, by method.
            for name in keys_of(paths) {
                self.retain_map(
                    paths,
                    &root.key("paths"),
                    &name,
                    false,
                    |w, path, op| w.operation(path, op),
                );
            }
        }
        if let Some(components) = doc.get_mut("components") {
            self.components(&root.key("components"), components);
        }
    }

    /// Filter `components`. Any component in any section may be excluded.
    fn components(&mut self, path: &Path, components: &mut Value) {
        let sections = keys_of(components);
        for section in sections.iter().filter(|s| !s.starts_with("x-")) {
            self.retain_map(components, path, section, false, |w, path, node| {
                match section.as_str() {
                    "schemas" => w.schema(path, node),
                    "interfaces" => w.interface(path, node),
                    "responses" => w.response(path, node),
                    "parameters" => w.parameter(path, node),
                    "requestBodies" => w.request_body(path, node),
                    "headers" => w.header(path, node),
                    _ => {}
                }
            });
        }
    }

    /// Filter an operation.
    fn operation(&mut self, path: &Path, op: &mut Value) {
        self.retain_list(op, path, "parameters", false, |w, path, param| {
            w.parameter(path, param)
        });
        self.visit_fixed(op, path, "requestBody", "the operation", |w, path, body| {
            w.request_body(path, body)
        });
        self.retain_map(op, path, "responses", true, |w, path, response| {
            w.response(path, response)
        });
    }

    /// Filter a parameter.
    fn parameter(&mut self, path: &Path, param: &mut Value) {
        self.visit_fixed(param, path, "schema", "the parameter", |w, path, schema| {
            w.schema(path, schema)
        });
        self.content(path, param);
    }

    /// Filter a request body.
    fn request_body(&mut self, path: &Path, body: &mut Value) {
        self.content(path, body);
    }

    /// Filter a response.
    fn response(&mut self, path: &Path, response: &mut Value) {
        self.content(path, response);
        self.retain_map(response, path, "headers", false, |w, path, header| {
            w.header(path, header)
        });
    }

    /// Filter a header.
    fn header(&mut self, path: &Path, header: &mut Value) {
        self.visit_fixed(header, path, "schema", "the header", |w, path, schema| {
            w.schema(path, schema)
        });
        self.content(path, header);
    }

    /// Filter the media types in the `content` of `parent`.
    fn content(&mut self, path: &Path, parent: &mut Value) {
        if let Some(Value::Object(content)) = parent.get_mut("content") {
            let path = path.key("content");
            for (name, media) in content.iter_mut() {
                let media_path = path.key(name);
                self.fixed(&media_path, media, "the operation, parameter or response");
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
            let removed = self.retain_map(schema, path, key, false, |w, path, sub| {
                w.schema(path, sub)
            });
            if *key == "properties" && !removed.is_empty() {
                remove_property_names(schema, &removed);
            }
        }
    }

    /// Filter an interface.
    fn interface(&mut self, path: &Path, interface: &mut Value) {
        self.strip_named(interface);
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
                        *member = Value::Null;
                    }
                }
            }
        } else {
            self.retain_map(interface, path, "members", false, |w, path, member| {
                w.member(path, member)
            });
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
            w.strip_named(item)
        });
    }

    /// Filter an interface member.
    fn member(&mut self, path: &Path, member: &mut Value) {
        self.strip_named(member);
        self.visit_fixed(member, path, "schema", "the member", |w, path, schema| {
            w.schema(path, schema)
        });
    }

    /// Report every marker that is left, which must be on a part that we do not
    /// know how to remove.
    fn check_unsupported(&mut self, filtered: &Value) {
        let Walk {
            filter, problems, ..
        } = self;
        visit_parts(filtered, &Path::default(), &mut |path, part| {
            for exclusion in filter.exclude.iter().filter(|e| e.matches(part)) {
                problems.push(format!(
                    "`{}` has `{}`, but `--exclude` cannot remove this part. Remove the marker.",
                    path, exclusion
                ));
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

/// The keys of `node`, if it is a mapping. Copied, so that the caller can change
/// `node` while visiting them.
fn keys_of(node: &Value) -> Vec<String> {
    node.as_object()
        .map(|map| map.keys().cloned().collect())
        .unwrap_or_default()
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
fn remove_property_names(schema: &mut Value, names: &[String]) {
    let is_removed = |name: &str| names.iter().any(|n| n == name);
    let remove_from_list = |list: &mut Value| {
        if let Value::Array(list) = list {
            list.retain(|name| !name.as_str().is_some_and(is_removed));
        }
    };

    let map = schema.as_object_mut().expect("schema is a mapping");
    if let Some(required) = map.get_mut("required") {
        remove_from_list(required);
    }
    if let Some(Value::Object(dependents)) = map.get_mut("dependentRequired") {
        dependents.retain(|name, required| {
            remove_from_list(required);
            !is_removed(name) && !is_empty(required)
        });
    }
    if let Some(Value::Object(dependents)) = map.get_mut("dependentSchemas") {
        dependents.retain(|name, _| !is_removed(name));
    }
    for keyword in ["required", "dependentRequired", "dependentSchemas"] {
        if map.get(keyword).is_some_and(is_empty) {
            map.remove(keyword);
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

/// Call `visit` on `node`, which is at `path`, and on every part below it. A part
/// is a mapping whose keys are keywords or `x-` keys, not names that the author
/// chose. Skips data and the values of `x-` keys.
fn visit_parts(
    node: &Value,
    path: &Path,
    visit: &mut dyn FnMut(&Path, &Map<String, Value>),
) {
    let part = match node {
        Value::Object(part) => part,
        Value::Array(items) => {
            for (index, item) in items.iter().enumerate() {
                visit_parts(item, &path.index(index), visit);
            }
            return;
        }
        _ => return,
    };
    visit(path, part);
    for (key, value) in part {
        let key = key.as_str();
        // The keys of a security requirement are names, and it has no parts.
        if key.starts_with("x-") || key == "security" || DATA_KEYS.contains(&key) {
            continue;
        }
        let value_path = path.key(key);
        match value {
            Value::Object(sections) if key == "components" => {
                visit(&value_path, sections);
                for (section, entries) in sections {
                    let section_path = value_path.key(section);
                    match section.as_str() {
                        s if s.starts_with("x-") => {}
                        "links" => visit_links(entries, &section_path, visit),
                        _ => visit_entries(entries, &section_path, visit),
                    }
                }
            }
            _ if key == "links" => visit_links(value, &value_path, visit),
            Value::Object(_)
                if NAME_MAP_KEYS.contains(&key) || SCHEMA_MAP_KEYS.contains(&key) =>
            {
                visit_entries(value, &value_path, visit)
            }
            _ => visit_parts(value, &value_path, visit),
        }
    }
}

/// Call `visit_parts` on each value of `entries`, which maps names to parts.
fn visit_entries(
    entries: &Value,
    path: &Path,
    visit: &mut dyn FnMut(&Path, &Map<String, Value>),
) {
    for (name, entry) in entries.as_object().into_iter().flatten() {
        visit_parts(entry, &path.key(name), visit);
    }
}

/// Call `visit` on each link in `links`, which maps names to links, and on its
/// `server`. The `parameters` and `requestBody` of a link are data.
fn visit_links(
    links: &Value,
    path: &Path,
    visit: &mut dyn FnMut(&Path, &Map<String, Value>),
) {
    for (name, link) in links.as_object().into_iter().flatten() {
        let link_path = path.key(name);
        if let Value::Object(link) = link {
            visit(&link_path, link);
            if let Some(server) = link.get("server") {
                visit_parts(server, &link_path.key("server"), visit);
            }
        }
    }
}

/// Remove the keys that `--strip` names from every part of `doc`. Beside `$ref`
/// and `$interface`, which allow no `x-` keys, remove every key a flag names.
fn strip_keys(doc: &mut Value, filter: &Filter) {
    let mut marked = vec![];
    visit_parts(doc, &Path::default(), &mut |path, part| {
        let is_reference =
            part.contains_key("$ref") || part.contains_key("$interface");
        for key in part.keys() {
            if filter.strips(key) || (is_reference && filter.names(key)) {
                marked.push((path.clone(), key.clone()));
            }
        }
    });
    for (path, key) in marked {
        if let Some(Value::Object(part)) = path.lookup_mut(doc) {
            part.remove(&key);
        }
    }
}

/// Find every reference in `doc`. Each comes with the path of the part that
/// holds it.
fn collect_references(doc: &Value) -> Vec<(Path, Path)> {
    let mut references = vec![];
    visit_parts(doc, &Path::default(), &mut |path, part| {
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
