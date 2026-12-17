//! Check the markers, and remove the endpoints that are not chosen.

use anyhow::Result;
use serde_json::{Map, Value};

use super::{
    fail_if_any,
    path::{Path, Segment},
    structure::visit_parts,
    MarkerFlags, MarkerKey,
};
use crate::openapi::OpenApi;

/// Keep only the endpoints that `flags` choose, and remove the markers that
/// `flags` name. Returns a warning for each webhook `$ref` that we removed.
pub(super) fn select_endpoints(
    api: &mut OpenApi,
    flags: &MarkerFlags,
) -> Result<Vec<String>> {
    if flags.only_marked.is_none() && flags.remove_markers.is_empty() {
        return Ok(vec![]);
    }
    let source = serde_json::to_value(&*api)?;
    check_markers(&source, flags)?;

    let mut warnings = vec![];
    if let Some(marker) = &flags.only_marked {
        check_every_endpoint_is_marked(&source, marker)?;
        warnings = ref_warnings(&source);
        keep_only_marked(api, marker);
        remove_marker(api, marker);
    }
    for marker in &flags.remove_markers {
        remove_marker(api, marker);
    }
    Ok(warnings)
}

/// Is `key` an HTTP method, in an OpenAPI Path Item? Anything that is not a known
/// field is a method, so that we never keep a method that we do not know, such as
/// `query`, without a marker.
fn is_method(key: &str) -> bool {
    !matches!(
        key,
        "$ref" | "summary" | "description" | "servers" | "parameters"
    ) && !key.starts_with("x-")
}

/// Is the part at `path` an endpoint, such as `paths["/widgets"].get`?
fn is_endpoint(path: &Path) -> bool {
    match path.0.as_slice() {
        [Segment::Key(section), Segment::Key(_), Segment::Key(method)] => {
            (section == "paths" || section == "webhooks") && is_method(method)
        }
        _ => false,
    }
}

/// Fail if a marker is in the wrong place, has a value that is not a boolean, or
/// has no effect anywhere.
fn check_markers(source: &Value, flags: &MarkerFlags) -> Result<()> {
    let mut problems = vec![];
    let mut markers = flags.only_marked.iter().collect::<Vec<_>>();
    for marker in &flags.remove_markers {
        if !markers.contains(&marker) {
            markers.push(marker);
        }
    }
    for marker in markers {
        let mut values = vec![];
        visit_parts(source, &mut |_, path, part| {
            let value = match part.get(&marker.0) {
                Some(value) => value,
                None => return,
            };
            if !is_endpoint(path) {
                let location = if path.0.is_empty() {
                    "The top level of the spec".to_owned()
                } else {
                    format!("`{}`", path)
                };
                problems.push(format!(
                    "{location} has `{marker}`, but a marker works only on an endpoint, beside `responses`. Remove it."
                ));
            } else if !value.is_boolean() {
                problems.push(format!(
                    "`{path}` sets `{marker}` to {}. It must be `true` or `false`.",
                    describe(value)
                ));
            }
            values.push(value);
        });
        let is_only_marked = flags.only_marked.as_ref() == Some(marker);
        if values.is_empty() && !is_only_marked {
            problems.push(format!(
                "no endpoint has `{marker}`, so `--remove-marker {marker}` has nothing to remove. Check the spelling."
            ));
        }
        // If any value is wrong, we already reported a more useful problem.
        let is_true = |value: &&Value| **value == Value::Bool(true);
        if is_only_marked && problems.is_empty() && !values.iter().any(is_true) {
            problems.push(format!(
                "no endpoint has `{marker}: true`, so `--only-marked {marker}` would keep nothing. Check the spelling, or mark an endpoint."
            ));
        }
    }
    fail_if_any(
        &format!("found {} problem(s) with markers", problems.len()),
        &problems,
    )
}

/// Describe `value` and its type, because `yes` and `"true"` are strings, which
/// is not obvious to someone who wrote them.
fn describe(value: &Value) -> String {
    match value {
        Value::Null => "null".to_owned(),
        Value::Bool(_) => format!("the boolean {}", value),
        Value::Number(_) => format!("the number {}", value),
        Value::String(_) => format!("the string {}", value),
        Value::Array(_) => format!("the list {}", value),
        Value::Object(_) => format!("the mapping {}", value),
    }
}

/// The path of each endpoint in `paths` and `webhooks`, and the endpoint.
fn endpoints(source: &Value) -> impl Iterator<Item = (Path, &Value)> {
    ["paths", "webhooks"].iter().flat_map(move |&section| {
        let items = source[section].as_object().into_iter().flatten();
        items.flat_map(move |(name, item)| {
            let path = Path::of(&[section, name]);
            let methods = item.as_object().into_iter().flatten();
            methods
                .filter(|(method, _)| is_method(method))
                .map(move |(method, operation)| (path.key(method), operation))
        })
    })
}

/// Fail if an endpoint has no `marker`, so that every endpoint says whether it is
/// published.
fn check_every_endpoint_is_marked(source: &Value, marker: &MarkerKey) -> Result<()> {
    let problems = endpoints(source)
        .filter(|(_, operation)| operation.get(&marker.0).is_none())
        .map(|(path, _)| {
            format!(
                "`{path}` has no `{marker}`. Add `{marker}: true` to publish it, or `{marker}: false` to keep it private."
            )
        })
        .collect::<Vec<_>>();
    fail_if_any(
        &format!(
            "found {} endpoint(s) with no `{}` marker",
            problems.len(),
            marker
        ),
        &problems,
    )
}

/// Describe each webhook with a `$ref`, which cannot have a marker.
fn ref_warnings(source: &Value) -> Vec<String> {
    let webhooks = source["webhooks"].as_object().into_iter().flatten();
    webhooks
        .filter(|(_, item)| item.get("$ref").is_some())
        .map(|(name, _)| {
            format!(
                "`{}` has a `$ref`, which cannot have a marker, so what it refers to is not in the output. To keep it, write its methods here.",
                Path::of(&["webhooks", name])
            )
        })
        .collect()
}

/// Remove every endpoint that does not have `marker: true`, and each path and
/// webhook that then has no endpoints.
fn keep_only_marked(api: &mut OpenApi, marker: &MarkerKey) {
    let is_true = |value: Option<&Value>| value == Some(&Value::Bool(true));
    api.paths.retain(|_, operations| {
        operations
            .retain(|_, operation| is_true(operation.unknown_fields.get(&marker.0)));
        !operations.is_empty()
    });

    let webhooks = match api.unknown_fields.get_mut("webhooks") {
        Some(Value::Object(webhooks)) => webhooks,
        _ => {
            // Not the shape we expect, so nothing in it is marked.
            api.unknown_fields.remove("webhooks");
            return;
        }
    };
    webhooks.retain(|_, item| {
        let item = match item {
            Value::Object(item) => item,
            _ => return false,
        };
        // It could refer to methods that have no marker.
        item.remove("$ref");
        item.retain(|key, value| !is_method(key) || is_true(value.get(&marker.0)));
        item.keys().any(|key| is_method(key))
    });
    if webhooks.is_empty() {
        api.unknown_fields.remove("webhooks");
    }
}

/// Remove `marker` from every endpoint.
fn remove_marker(api: &mut OpenApi, marker: &MarkerKey) {
    for operation in api.paths.values_mut().flat_map(|item| item.values_mut()) {
        operation.unknown_fields.remove(&marker.0);
    }
    let webhooks = api
        .unknown_fields
        .get_mut("webhooks")
        .and_then(Value::as_object_mut)
        .into_iter()
        .flat_map(Map::values_mut);
    for item in webhooks.filter_map(Value::as_object_mut) {
        for (_, operation) in item.iter_mut().filter(|(key, _)| is_method(key)) {
            if let Value::Object(operation) = operation {
                operation.remove(&marker.0);
            }
        }
    }
}
