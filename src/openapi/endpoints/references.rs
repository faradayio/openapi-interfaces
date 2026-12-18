//! Find references between the parts of a transpiled document.

use serde_json::{Map, Value};

use super::{path::Path, structure::visit_parts};

/// A reference from one part of a document to another.
#[derive(Clone, Debug)]
pub(super) struct Reference {
    /// The path of the part that holds the reference.
    pub(super) from: Path,
    /// The path of what it refers to, which may not exist.
    pub(super) target: Path,
}

/// Find every reference in `doc`.
pub(super) fn collect_references(doc: &Value) -> Vec<Reference> {
    let mut references = vec![];
    visit_parts(doc, &mut |_, path, part| {
        for (from, text) in reference_keywords(path, part) {
            let target = ref_path(text);
            references.extend(target.map(|target| Reference { from, target }));
        }
        for (from, text) in mapping_values(path, part) {
            let target = mapping_path(text);
            references.extend(target.map(|target| Reference { from, target }));
        }
        references.extend(security_references(path, part));
    });
    references
}

/// Find the text of every reference that `part`, which is at `path`, holds itself.
/// Each comes with the path of the part that holds it. Security requirements have
/// names and not references, so this does not include them.
pub(super) fn reference_texts<'a>(
    path: &Path,
    part: &'a Map<String, Value>,
) -> Vec<(Path, &'a str)> {
    let mut texts = reference_keywords(path, part);
    texts.extend(mapping_values(path, part));
    texts
}

/// The value of each keyword in `part` whose value is a reference.
fn reference_keywords<'a>(
    path: &Path,
    part: &'a Map<String, Value>,
) -> Vec<(Path, &'a str)> {
    ["$ref", "$dynamicRef", "operationRef"]
        .iter()
        .filter_map(|&key| part.get(key)?.as_str())
        .map(|text| (path.clone(), text))
        .collect()
}

/// The values of the discriminator mapping in `part`.
fn mapping_values<'a>(
    path: &Path,
    part: &'a Map<String, Value>,
) -> Vec<(Path, &'a str)> {
    let mapping_at = path.key("discriminator").key("mapping");
    part.get("discriminator")
        .and_then(|discriminator| discriminator.get("mapping"))
        .and_then(Value::as_object)
        .into_iter()
        .flatten()
        .filter_map(|(name, text)| Some((mapping_at.key(name), text.as_str()?)))
        .collect()
}

/// The security schemes that the security requirements of `part` name.
fn security_references(path: &Path, part: &Map<String, Value>) -> Vec<Reference> {
    let mut references = vec![];
    let requirements = part.get("security").and_then(Value::as_array);
    let security_at = path.key("security");
    for (index, requirement) in requirements.into_iter().flatten().enumerate() {
        for scheme in requirement.as_object().into_iter().flat_map(Map::keys) {
            references.push(Reference {
                from: security_at.index(index),
                target: Path::component_of("securitySchemes", scheme),
            });
        }
    }
    references
}

/// A local `$ref` value, as a path. Returns `None` for a reference to another
/// file.
pub(super) fn ref_path(reference: &str) -> Option<Path> {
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
