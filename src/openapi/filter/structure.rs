//! The structure of an OpenAPI document: where parts are, and which of them a
//! marker can remove.

use serde_json::{Map, Value};

use super::path::Path;

/// A kind of part. `child` says what each kind can hold.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
#[allow(clippy::missing_docs_in_private_items)]
pub(super) enum Kind {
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
pub(super) enum Shape {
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
pub(super) enum OnMarker {
    /// Remove the part, and then do this if the list or mapping that held it is
    /// empty.
    Remove(IfEmptied),
    /// Replace the part with `null`, which removes it in a JSON Merge Patch.
    SetNull,
    /// Report that the part cannot be removed on its own, and say which part to
    /// mark instead.
    MarkInstead(&'static str),
    /// Report that the part cannot be removed.
    Unsupported,
}

/// What to do with a list or mapping when we remove the last part in it.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum IfEmptied {
    /// Remove the list or mapping too.
    RemoveHolder,
    /// Keep it, with nothing in it.
    KeepHolder,
}

/// What is at one key of a part.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) struct Child {
    /// How the value holds parts.
    pub(super) shape: Shape,
    /// What kind of parts they are.
    pub(super) kind: Kind,
    /// What to do with one that has an exclusion marker.
    pub(super) on_marker: OnMarker,
}

impl Child {
    /// A part that we know nothing about.
    pub(super) const OTHER: Child =
        Child::new(Shape::One, Kind::Other, OnMarker::Unsupported);

    /// Describe what is at a key.
    pub(super) const fn new(shape: Shape, kind: Kind, on_marker: OnMarker) -> Child {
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
pub(super) fn child(
    kind: Kind,
    part: &Map<String, Value>,
    key: &str,
) -> Option<Child> {
    use Kind::*;
    use OnMarker::*;
    use Shape::*;

    const REMOVE: OnMarker = Remove(IfEmptied::RemoveHolder);
    const REMOVE_KEEP_HOLDER: OnMarker = Remove(IfEmptied::KeepHolder);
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
        (Operation, "responses") => (Map, Response, REMOVE_KEEP_HOLDER),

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
        (Schema, "allOf" | "anyOf" | "oneOf") => (List, Schema, REMOVE_KEEP_HOLDER),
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
        (Interface, "oneOf") => (List, Other, REMOVE_KEEP_HOLDER),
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
pub(super) fn visit_parts(
    doc: &Value,
    visit: &mut dyn FnMut(&Path, &Map<String, Value>),
) {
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
