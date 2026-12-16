//! Find references between the parts of a transpiled document.

use serde_json::{Map, Value};

use super::{path::Path, structure::visit_parts};

/// Find every reference in `doc`. Each comes with the path of the part that
/// holds it.
pub(super) fn collect_references(doc: &Value) -> Vec<(Path, Path)> {
    let mut references = vec![];
    visit_parts(doc, &mut |_, path, part| {
        part_references(path, part, &mut references)
    });
    references
}

/// Find the references that `part`, which is at `path`, holds itself: `$ref`,
/// `operationRef`, a discriminator mapping and security requirements.
fn part_references(
    path: &Path,
    part: &Map<String, Value>,
    out: &mut Vec<(Path, Path)>,
) {
    for key in ["$ref", "operationRef"] {
        let target = part.get(key).and_then(Value::as_str);
        if let Some(target) = target.and_then(ref_path) {
            out.push((path.clone(), target));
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
                    Path::component_of("securitySchemes", scheme),
                ));
            }
        }
    }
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
        Some(Path::component_of("schemas", target))
    }
}
