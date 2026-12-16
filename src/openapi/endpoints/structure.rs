//! The structure of an OpenAPI document: which values are parts, which are names
//! that the author chose, and which are data.

use serde_json::{Map, Value};

use super::path::Path;

/// A kind of part that has its own rules for what is inside it.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(super) enum Kind {
    /// `components`, where every key holds named parts.
    Components,
    /// A Link Object, where `parameters` and `requestBody` are data.
    Link,
    /// Any other part, such as an operation, a schema or an interface.
    Other,
}

/// What a key of a part holds.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Holds {
    /// A part, or a list of parts.
    Part(Kind),
    /// A mapping from names that the author chose to parts. Such a name is never a
    /// keyword or a marker, whatever it is.
    NamedParts(Kind),
    /// Like `NamedParts`, but OpenAPI defines the names, such as status codes. So
    /// `x-` keys are also allowed, and they are not names.
    KeyedParts,
    /// A mapping from names to Example Objects, or a list of data.
    Examples,
    /// Data, which we never look inside.
    Data,
}

/// What `key` holds in a part of this `kind`.
fn holds(kind: Kind, key: &str) -> Holds {
    use Holds::*;

    match (kind, key) {
        // This is true in every part, so it must be first.
        (_, key) if key.starts_with("x-") => Data,

        (Kind::Components, "links") => NamedParts(Kind::Link),
        (Kind::Components, _) => NamedParts(Kind::Other),

        (Kind::Link, "parameters" | "requestBody") => Data,

        // `value` is the data of an Example Object. The keys of a security
        // requirement are names, and it has no parts.
        (_, "const" | "default" | "enum" | "example" | "security" | "value") => Data,
        (_, "examples") => Examples,
        (_, "paths" | "responses") => KeyedParts,
        (_, "components") => Part(Kind::Components),
        (_, "links") => NamedParts(Kind::Link),
        (
            _,
            "$defs" | "callbacks" | "content" | "dependentRequired"
            | "dependentSchemas" | "encoding" | "headers" | "mapping" | "members"
            | "patternProperties" | "properties" | "scopes" | "variables" | "webhooks",
        ) => NamedParts(Kind::Other),
        _ => Part(Kind::Other),
    }
}

/// A function to call on the kind and path of a part, and the part.
type Visitor<'v, 'a> = dyn FnMut(Kind, &Path, &'a Map<String, Value>) + 'v;

/// Call `visit` on the kind and path of every part of `doc`. A part is a
/// mapping whose keys are keywords or `x-` keys, not names that the author chose.
pub(super) fn visit_parts<'a>(doc: &'a Value, visit: &mut Visitor<'_, 'a>) {
    visit_part(Kind::Other, &Path::default(), doc, visit);
}

/// Call `visit` on `node`, which is at `path`, and on every part below it.
fn visit_part<'a>(
    kind: Kind,
    path: &Path,
    node: &'a Value,
    visit: &mut Visitor<'_, 'a>,
) {
    let part = match node {
        Value::Object(part) => part,
        Value::Array(items) => {
            for (index, item) in items.iter().enumerate() {
                visit_part(kind, &path.index(index), item, visit);
            }
            return;
        }
        _ => return,
    };
    visit(kind, path, part);
    for (key, value) in part {
        let path = path.key(key);
        match (holds(kind, key), value) {
            (Holds::Data, _) => {}
            (Holds::Examples, Value::Object(examples)) => {
                for (name, example) in examples {
                    visit_part(Kind::Other, &path.key(name), example, visit);
                }
            }
            (Holds::Examples, _) => {}
            (Holds::KeyedParts, Value::Object(parts)) => {
                visit(Kind::Other, &path, parts);
                for (key, part) in parts.iter().filter(|(k, _)| !k.starts_with("x-")) {
                    visit_part(Kind::Other, &path.key(key), part, visit);
                }
            }
            (Holds::KeyedParts, value) => {
                visit_part(Kind::Other, &path, value, visit);
            }
            (Holds::NamedParts(kind), Value::Object(parts)) => {
                for (name, part) in parts {
                    visit_part(kind, &path.key(name), part, visit);
                }
            }
            (Holds::Part(kind) | Holds::NamedParts(kind), value) => {
                visit_part(kind, &path, value, visit);
            }
        }
    }
}
