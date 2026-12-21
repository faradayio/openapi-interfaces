//! Remove the components and tags that no endpoint uses.

use std::collections::{BTreeMap, BTreeSet};

use anyhow::Result;
use serde_json::Value;

use super::{
    fail_if_any,
    path::Path,
    references::{collect_references, ref_path, reference_texts, Reference},
    structure::{visit_parts, Kind},
};
use crate::openapi::OpenApi;

/// Remove each component and tag in `api` that no endpoint uses, directly or
/// through another component. `api` must be transpiled.
///
/// Fails if what we keep refers to an endpoint that is not in `api`, or has a
/// reference that we cannot follow.
pub(super) fn remove_unused(api: &mut OpenApi) -> Result<()> {
    let doc = serde_json::to_value(&*api)?;
    let references = collect_references(&doc);
    let used = used_components(&references);
    let is_kept = |path: &Path| match path.component() {
        Some(component) => used.contains(&component),
        None => true,
    };
    check_can_follow(&doc, &is_kept)?;
    check_endpoint_references(&doc, &references, &is_kept)?;

    let is_used =
        |section: &str, name: &str| used.contains(&Path::component_of(section, name));
    let components = &mut api.components;
    components
        .responses
        .retain(|name, _| is_used("responses", name));
    components
        .schemas
        .retain(|name, _| is_used("schemas", name));
    components.unknown_fields.retain(|section, components| {
        match components {
            // The value of an `x-` key is data.
            Value::Object(components) if !section.starts_with("x-") => {
                components.retain(|name, _| is_used(section, name));
                !components.is_empty()
            }
            _ => true,
        }
    });
    remove_unused_tags(api, used_tags(&doc, &is_kept));
    Ok(())
}

/// Every component that something outside `components` refers to, directly or
/// through another component.
fn used_components(references: &[Reference]) -> BTreeSet<Path> {
    let mut pending = vec![];
    let mut used_by = BTreeMap::<Path, Vec<Path>>::new();
    for Reference { from, target } in references {
        let target = match target.component() {
            Some(target) => target,
            None => continue,
        };
        match from.component() {
            Some(user) => used_by.entry(user).or_default().push(target),
            None => pending.push(target),
        }
    }
    let mut used = BTreeSet::new();
    while let Some(component) = pending.pop() {
        if used.insert(component.clone()) {
            pending.extend(used_by.remove(&component).into_iter().flatten());
        }
    }
    used
}

/// Fail if a part that we keep refers to an endpoint that is not in `doc`.
fn check_endpoint_references(
    doc: &Value,
    references: &[Reference],
    is_kept: &dyn Fn(&Path) -> bool,
) -> Result<()> {
    let mut operation_ids = BTreeSet::new();
    let mut linked_ids = vec![];
    visit_parts(doc, &mut |kind, path, part| {
        let id = match part.get("operationId").and_then(Value::as_str) {
            Some(id) if is_kept(path) => id,
            _ => return,
        };
        if kind == Kind::Link {
            linked_ids.push((path.clone(), id));
        } else {
            operation_ids.insert(id);
        }
    });

    let missing_ids = linked_ids
        .into_iter()
        .filter(|(_, id)| !operation_ids.contains(id))
        .map(|(from, id)| (from, format!("operation `{}`", id)));
    let missing_endpoints = references
        .iter()
        .filter(|Reference { from, target }| {
            is_kept(from) && target.is_in_endpoints() && target.lookup(doc).is_none()
        })
        .map(|Reference { from, target }| (from.clone(), format!("`{}`", target)));
    let problems = missing_ids
        .chain(missing_endpoints)
        .map(|(from, target)| {
            format!(
                "`{}` refers to {}, which is not in the output. Check the spelling, publish that endpoint too, or remove the reference.",
                from, target
            )
        })
        .collect::<Vec<_>>();
    fail_if_any(
        &format!("found {} broken reference(s)", problems.len()),
        &problems,
    )
}

/// Fail if a part that we keep has a reference that we cannot follow, because we
/// would remove a component that it needs.
fn check_can_follow(doc: &Value, is_kept: &dyn Fn(&Path) -> bool) -> Result<()> {
    let mut problems = vec![];
    visit_parts(doc, &mut |_, path, part| {
        if !is_kept(path) {
            return;
        }
        for (from, text) in reference_texts(path, part) {
            if is_anchor(text) {
                problems.push(format!(
                    "`{from}` refers to `{text}`, but `--filter-by-extension` cannot follow an anchor. Write the full path, such as `#/components/schemas/Widget`."
                ));
            } else if ref_path(text).is_some_and(|target| target.holds_components()) {
                problems.push(format!(
                    "`{from}` refers to `{text}`, which is not one component. Add the name of the component, such as `#/components/schemas/Widget`."
                ));
            }
        }
        if part.contains_key("$interface") {
            problems.push(format!(
                "`{path}` has `$interface`, but it has no effect here. Use a `$ref` to the schema instead, such as `#/components/schemas/Widget`."
            ));
        }
    });
    fail_if_any(
        &format!(
            "found {} reference(s) that cannot be followed",
            problems.len()
        ),
        &problems,
    )
}

/// Does `target` refer to an `$anchor` or a `$dynamicAnchor` in this document?
fn is_anchor(target: &str) -> bool {
    target
        .strip_prefix('#')
        .is_some_and(|fragment| !fragment.is_empty() && !fragment.starts_with('/'))
}

/// The name of every tag on an operation that we keep.
fn used_tags(doc: &Value, is_kept: &dyn Fn(&Path) -> bool) -> BTreeSet<String> {
    let mut used = BTreeSet::new();
    visit_parts(doc, &mut |_, path, part| {
        // At the top level, `tags` declares tags and does not use them.
        if path.is_root() || !is_kept(path) {
            return;
        }
        let names = part.get("tags").and_then(Value::as_array);
        used.extend(
            names
                .into_iter()
                .flatten()
                .filter_map(Value::as_str)
                .map(str::to_owned),
        );
    });
    used
}

/// Remove each declaration of a tag that is not in `used`, and is not a parent of a
/// tag in `used`.
fn remove_unused_tags(api: &mut OpenApi, mut used: BTreeSet<String>) {
    let tags = match api.unknown_fields.get_mut("tags") {
        Some(Value::Array(tags)) => tags,
        _ => return,
    };
    let parents = tags
        .iter()
        .filter_map(|tag| Some((tag.get("name")?.as_str()?, tag.get("parent")?)))
        .collect::<BTreeMap<_, _>>();
    let mut pending = used.iter().cloned().collect::<Vec<_>>();
    while let Some(tag) = pending.pop() {
        if let Some(Value::String(parent)) = parents.get(tag.as_str()) {
            if used.insert(parent.clone()) {
                pending.push(parent.clone());
            }
        }
    }
    let name = |tag: &Value| tag.get("name")?.as_str().map(str::to_owned);
    tags.retain(|tag| name(tag).is_some_and(|name| used.contains(&name)));
    if tags.is_empty() {
        api.unknown_fields.remove("tags");
    }
}
