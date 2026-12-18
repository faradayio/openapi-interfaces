//! Check the markers, and remove the endpoints that are not chosen.

use std::collections::BTreeMap;

use anyhow::Result;
use serde_json::{Map, Value};

use super::{
    fail_if_any,
    path::{Path, ENDPOINT_SECTIONS},
    structure::visit_key,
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
        warnings = ref_warnings(&source);
        keep_only_marked(api, marker);
        remove_marker(api, marker);
    }
    for marker in &flags.remove_markers {
        remove_marker(api, marker);
    }
    Ok(warnings)
}

/// Every endpoint in a document, by its path.
type Endpoints<'a> = BTreeMap<Path, &'a Value>;

/// Is `key` an HTTP method, in an OpenAPI Path Item? Anything that is not a known
/// field is a method, so that we never keep a method that we do not know, such as
/// `query`, without a marker.
fn is_method(key: &str) -> bool {
    !matches!(
        key,
        "$ref"
            | "summary"
            | "description"
            | "servers"
            | "parameters"
            | "additionalOperations"
    ) && !key.starts_with("x-")
}

/// Find every endpoint in `source`.
fn endpoints(source: &Value) -> Endpoints<'_> {
    let mut endpoints = Endpoints::new();
    for section in ENDPOINT_SECTIONS.iter() {
        for (name, item) in entries(&source[section]) {
            let item_at = Path::of(&[section, name]);
            for (method, operation) in entries(item).filter(|(key, _)| is_method(key))
            {
                endpoints.insert(item_at.key(method), operation);
            }
            let additional_at = item_at.key("additionalOperations");
            for (method, operation) in entries(&item["additionalOperations"]) {
                // Otherwise it is a misplaced marker or `x-` data, not an operation.
                if operation.is_object() || !method.starts_with("x-") {
                    endpoints.insert(additional_at.key(method), operation);
                }
            }
        }
    }
    endpoints
}

/// The entries of `value`, or nothing if it is not a mapping.
fn entries(value: &Value) -> impl Iterator<Item = (&String, &Value)> {
    value.as_object().into_iter().flatten()
}

/// Fail if a marker is in the wrong place, has a value that is not a boolean, or
/// has no effect anywhere. With `--only-marked`, also fail if an endpoint does not
/// say whether it is published.
fn check_markers(source: &Value, flags: &MarkerFlags) -> Result<()> {
    let endpoints = endpoints(source);
    let mut problems = vec![];
    for marker in named_markers(flags) {
        let wrong = wrong_markers(source, &endpoints, marker);
        // If a marker is wrong, that explains why no endpoint has it.
        if wrong.is_empty() {
            problems.extend(no_effect(&endpoints, marker, flags));
        }
        problems.extend(wrong);
    }
    if let Some(marker) = &flags.only_marked {
        problems.extend(unmarked_endpoints(&endpoints, marker));
        problems.extend(unreadable_webhooks(source, marker));
    }
    fail_if_any(
        &format!("found {} problem(s) with markers", problems.len()),
        &problems,
    )
}

/// Every marker that `flags` name, without duplicates.
fn named_markers(flags: &MarkerFlags) -> Vec<&MarkerKey> {
    let mut markers = vec![];
    for marker in flags.only_marked.iter().chain(&flags.remove_markers) {
        if !markers.contains(&marker) {
            markers.push(marker);
        }
    }
    markers
}

/// Describe each `marker` that is not on an endpoint, or is not a boolean.
fn wrong_markers(
    source: &Value,
    endpoints: &Endpoints<'_>,
    marker: &MarkerKey,
) -> Vec<String> {
    let mut problems = vec![];
    visit_key(source, &marker.0, &mut |path, value| {
        if !endpoints.contains_key(path) {
            let location = if path.is_root() {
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
    });
    problems
}

/// Describe why `marker` has no effect, if no endpoint has it.
fn no_effect(
    endpoints: &Endpoints<'_>,
    marker: &MarkerKey,
    flags: &MarkerFlags,
) -> Option<String> {
    let mut values = endpoints.values().filter_map(|e| e.get(&marker.0));
    if flags.only_marked.as_ref() == Some(marker) {
        let is_published = values.any(|value| value == &Value::Bool(true));
        (!is_published).then(|| format!(
            "no endpoint has `{marker}: true`, so `--only-marked {marker}` would keep nothing. Check the spelling, or mark an endpoint."
        ))
    } else {
        values.next().is_none().then(|| format!(
            "no endpoint has `{marker}`, so `--remove-marker {marker}` has nothing to remove. Check the spelling."
        ))
    }
}

/// Describe each endpoint that has no `marker`.
fn unmarked_endpoints(endpoints: &Endpoints<'_>, marker: &MarkerKey) -> Vec<String> {
    endpoints
        .iter()
        .filter(|(_, endpoint)| endpoint.get(&marker.0).is_none())
        .map(|(path, _)| {
            format!(
                "`{path}` has no `{marker}`. Add `{marker}: true` to publish it, or `{marker}: false` to keep it private."
            )
        })
        .collect()
}

/// Describe each part of `webhooks` that should hold endpoints, but is not a
/// mapping. Otherwise we would remove it without saying so.
fn unreadable_webhooks(source: &Value, marker: &MarkerKey) -> Vec<String> {
    let webhooks_at = Path::of(&["webhooks"]);
    let mut holders = vec![(webhooks_at.clone(), &source["webhooks"])];
    for (name, item) in entries(&source["webhooks"]) {
        // We already reported a marker that is here.
        if *name != marker.0 {
            let item_at = webhooks_at.key(name);
            let additional = &item["additionalOperations"];
            holders.push((item_at.key("additionalOperations"), additional));
            holders.push((item_at, item));
        }
    }
    holders
        .into_iter()
        .filter(|(_, value)| !value.is_object() && !value.is_null())
        .map(|(path, value)| {
            format!("`{path}` must be a mapping, but it is {}.", describe(value))
        })
        .collect()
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
            // `check_markers` allows only an empty key here.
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
        let has_additional = match item.get_mut("additionalOperations") {
            Some(Value::Object(additional)) => {
                additional.retain(|_, operation| is_true(operation.get(&marker.0)));
                !additional.is_empty()
            }
            _ => false,
        };
        if !has_additional {
            item.remove("additionalOperations");
        }
        has_additional || item.keys().any(|key| is_method(key))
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
        for (key, value) in item.iter_mut() {
            if is_method(key) {
                remove_key(value, marker);
            } else if key == "additionalOperations" {
                let operations = value.as_object_mut().into_iter();
                operations
                    .flat_map(Map::values_mut)
                    .for_each(|operation| remove_key(operation, marker));
            }
        }
    }
}

/// Remove `marker` from `operation`.
fn remove_key(operation: &mut Value, marker: &MarkerKey) {
    if let Value::Object(operation) = operation {
        operation.remove(&marker.0);
    }
}
