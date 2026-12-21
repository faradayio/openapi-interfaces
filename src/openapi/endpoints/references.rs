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
            let target = name_or_ref_path("schemas", text);
            references.extend(target.map(|target| Reference { from, target }));
        }
        for (from, text) in security_schemes(path, part) {
            let target = name_or_ref_path("securitySchemes", text);
            references.extend(target.map(|target| Reference { from, target }));
        }
    });
    references
}

/// Find the text of every reference that `part`, which is at `path`, holds itself.
/// Each comes with the path of the part that holds it. In a discriminator or a
/// security requirement, the text can be the name of a component.
pub(super) fn reference_texts<'a>(
    path: &Path,
    part: &'a Map<String, Value>,
) -> Vec<(Path, &'a str)> {
    let mut texts = reference_keywords(path, part);
    texts.extend(mapping_values(path, part));
    texts.extend(security_schemes(path, part));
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

/// The values of `mapping` and `defaultMapping` in the discriminator of `part`.
fn mapping_values<'a>(
    path: &Path,
    part: &'a Map<String, Value>,
) -> Vec<(Path, &'a str)> {
    let discriminator = match part.get("discriminator") {
        Some(Value::Object(discriminator)) => discriminator,
        _ => return vec![],
    };
    let discriminator_at = path.key("discriminator");
    let mapping_at = discriminator_at.key("mapping");
    let mapping = discriminator.get("mapping").and_then(Value::as_object);
    let mut values = mapping
        .into_iter()
        .flatten()
        .filter_map(|(name, text)| Some((mapping_at.key(name), text.as_str()?)))
        .collect::<Vec<_>>();
    let default = discriminator.get("defaultMapping").and_then(Value::as_str);
    values.extend(default.map(|text| (discriminator_at.key("defaultMapping"), text)));
    values
}

/// The security schemes that the security requirements of `part` use.
fn security_schemes<'a>(
    path: &Path,
    part: &'a Map<String, Value>,
) -> Vec<(Path, &'a str)> {
    let mut schemes = vec![];
    let requirements = part.get("security").and_then(Value::as_array);
    let security_at = path.key("security");
    for (index, requirement) in requirements.into_iter().flatten().enumerate() {
        for scheme in requirement.as_object().into_iter().flat_map(Map::keys) {
            schemes.push((security_at.index(index), scheme.as_str()));
        }
    }
    schemes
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

/// The path of a component in `components.<section>`. `text` can be a `$ref` value or
/// the name of the component. A file name such as `dog.json` looks like a name, so
/// the path may not exist.
fn name_or_ref_path(section: &str, text: &str) -> Option<Path> {
    if text.contains('#') {
        ref_path(text)
    } else {
        Some(Path::component_of(section, text))
    }
}
