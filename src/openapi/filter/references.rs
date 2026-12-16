//! Find references between parts, and report each kept part that needs an
//! excluded part.

use serde_json::{Map, Value};

use super::{
    path::{Path, Segment},
    structure::visit_parts,
    walk::Excluded,
};
use crate::openapi::{interface::INTERFACE_VARIANTS, ref_or::split_interface_ref};

/// The excluded part at or above `path`, if any.
fn excluded_at<'a>(excluded: &'a [Excluded], path: &Path) -> Option<&'a Excluded> {
    excluded.iter().find(|e| path.starts_with(&e.path))
}

/// Report every kept reference to an excluded part.
pub(super) fn check_references(
    excluded: &[Excluded],
    original: &Value,
    filtered: &Value,
) -> Vec<String> {
    let mut problems = vec![];
    for (from, target) in collect_references(filtered) {
        let target = resolve_interface_schema(original, target);
        if target.lookup(original).is_none() || target.lookup(filtered).is_some() {
            continue;
        }
        let problem = match excluded_at(excluded, &target) {
            Some(excluded) => format!(
                "`{}` refers to `{}`, which `{}` excludes. Exclude the referring part too, or remove the marker from `{}`.",
                from, target, excluded.marker, excluded.path
            ),
            None => format!("`{}` refers to `{}`, which was removed.", from, target),
        };
        problems.push(problem);
    }
    problems
}

/// Report kept interfaces that need a member we excluded.
pub(super) fn check_interfaces(
    excluded: &[Excluded],
    filtered: &Value,
) -> Vec<String> {
    let interfaces = match filtered.pointer("/components/interfaces") {
        Some(Value::Object(interfaces)) => interfaces,
        _ => return vec![],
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
                excluded.iter().find(|e| e.path == path)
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
        let discriminator = include_chain(interfaces, name)
            .into_iter()
            .find_map(|n| interfaces.get(n)?.get("discriminatorMemberName")?.as_str());
        if let Some(discriminator) = discriminator {
            if let Some(excluded) = excluded_in_chain(name, discriminator) {
                problems.push(format!(
                    "`{}` is `{}`, which `{}` excludes at `{}`. Exclude the interface too, or remove the marker.",
                    path.key("discriminatorMemberName"), discriminator, excluded.marker, excluded.path
                ));
            }
        }
    }
    problems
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

/// Find every reference in `doc`. Each comes with the path of the part that
/// holds it.
pub(super) fn collect_references(doc: &Value) -> Vec<(Path, Path)> {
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
pub(super) fn resolve_interface_schema(original: &Value, target: Path) -> Path {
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
