//! Check the extensions, and remove the endpoints that are not chosen.

use std::collections::BTreeMap;

use anyhow::Result;
use serde_json::{Map, Value};

use super::{
    fail_if_any,
    path::{Path, ENDPOINT_SECTIONS},
    structure::visit_key,
    ExtensionFlags, ExtensionKey,
};
use crate::openapi::OpenApi;

/// Keep only the endpoints that `flags` choose, and remove the extensions that
/// `flags` name. Returns a warning for each webhook `$ref` that we removed.
pub(super) fn select_endpoints(
    api: &mut OpenApi,
    flags: &ExtensionFlags,
) -> Result<Vec<String>> {
    if flags.filter_by_extension.is_none() && flags.remove_extensions.is_empty() {
        return Ok(vec![]);
    }
    let source = serde_json::to_value(&*api)?;
    check_extensions(&source, flags)?;

    let mut warnings = vec![];
    if let Some(extension) = &flags.filter_by_extension {
        warnings = ref_warnings(&source);
        filter_endpoints(api, extension);
        remove_extension(api, extension);
    }
    for extension in &flags.remove_extensions {
        remove_extension(api, extension);
    }
    Ok(warnings)
}

/// Every endpoint in a document, by its path.
type Endpoints<'a> = BTreeMap<Path, &'a Value>;

/// Is `key` an HTTP method, in an OpenAPI Path Item? Anything that is not a known
/// field is a method, so that we never keep a method that we do not know, such as
/// `query`, without an extension.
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
                // Otherwise it is a misplaced extension or `x-` data, not an operation.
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

/// Fail if an extension that `flags` name is in the wrong place, has a value that is
/// not a boolean, or has no effect anywhere. With `--filter-by-extension`, also fail
/// if an endpoint does not say whether it is published.
fn check_extensions(source: &Value, flags: &ExtensionFlags) -> Result<()> {
    let endpoints = endpoints(source);
    let mut problems = vec![];
    for extension in named_extensions(flags) {
        let wrong = wrong_extensions(source, &endpoints, extension);
        // If an extension is wrong, that explains why no endpoint has it.
        if wrong.is_empty() {
            problems.extend(no_effect(&endpoints, extension, flags));
        }
        problems.extend(wrong);
    }
    if let Some(extension) = &flags.filter_by_extension {
        problems.extend(endpoints_without(&endpoints, extension));
        problems.extend(unreadable_webhooks(source, extension));
    }
    fail_if_any(
        &format!("found {} problem(s) with extensions", problems.len()),
        &problems,
    )
}

/// Every extension that `flags` name, without duplicates.
fn named_extensions(flags: &ExtensionFlags) -> Vec<&ExtensionKey> {
    let mut extensions = vec![];
    for extension in flags
        .filter_by_extension
        .iter()
        .chain(&flags.remove_extensions)
    {
        if !extensions.contains(&extension) {
            extensions.push(extension);
        }
    }
    extensions
}

/// Describe each `extension` that is not on an endpoint, or is not a boolean.
fn wrong_extensions(
    source: &Value,
    endpoints: &Endpoints<'_>,
    extension: &ExtensionKey,
) -> Vec<String> {
    let mut problems = vec![];
    visit_key(source, &extension.0, &mut |path, value| {
        if !endpoints.contains_key(path) {
            let location = if path.is_root() {
                "The top level of the spec".to_owned()
            } else {
                format!("`{}`", path)
            };
            problems.push(format!(
                "{location} has `{extension}`, but this extension works only on an endpoint, beside `responses`. Remove it."
            ));
        } else if !value.is_boolean() {
            problems.push(format!(
                "`{path}` sets `{extension}` to {}. It must be `true` or `false`.",
                describe(value)
            ));
        }
    });
    problems
}

/// Describe why `extension` has no effect, if no endpoint has it.
fn no_effect(
    endpoints: &Endpoints<'_>,
    extension: &ExtensionKey,
    flags: &ExtensionFlags,
) -> Option<String> {
    let mut values = endpoints.values().filter_map(|e| e.get(&extension.0));
    if flags.filter_by_extension.as_ref() == Some(extension) {
        let is_published = values.any(|value| value == &Value::Bool(true));
        (!is_published).then(|| format!(
            "no endpoint has `{extension}: true`, so `--filter-by-extension {extension}` would keep nothing. Check the spelling, or add `{extension}: true` to an endpoint."
        ))
    } else {
        values.next().is_none().then(|| format!(
            "no endpoint has `{extension}`, so `--remove-extension {extension}` has nothing to remove. Check the spelling."
        ))
    }
}

/// Describe each endpoint that has no `extension`.
fn endpoints_without(
    endpoints: &Endpoints<'_>,
    extension: &ExtensionKey,
) -> Vec<String> {
    endpoints
        .iter()
        .filter(|(_, endpoint)| endpoint.get(&extension.0).is_none())
        .map(|(path, _)| {
            format!(
                "`{path}` has no `{extension}`. Add `{extension}: true` to publish it, or `{extension}: false` to keep it private."
            )
        })
        .collect()
}

/// Describe each part of `webhooks` that should hold endpoints, but is not a
/// mapping. Otherwise we would remove it without saying so.
fn unreadable_webhooks(source: &Value, extension: &ExtensionKey) -> Vec<String> {
    let webhooks_at = Path::of(&["webhooks"]);
    let mut holders = vec![(webhooks_at.clone(), &source["webhooks"])];
    for (name, item) in entries(&source["webhooks"]) {
        // We already reported an extension that is here.
        if *name != extension.0 {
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

/// Describe each webhook with a `$ref`, which cannot have an extension.
fn ref_warnings(source: &Value) -> Vec<String> {
    let webhooks = source["webhooks"].as_object().into_iter().flatten();
    webhooks
        .filter(|(_, item)| item.get("$ref").is_some())
        .map(|(name, _)| {
            format!(
                "`{}` has a `$ref`, which cannot have an extension, so what it refers to is not in the output. To keep it, write its methods here.",
                Path::of(&["webhooks", name])
            )
        })
        .collect()
}

/// Remove every endpoint that does not have `extension: true`, and each path and
/// webhook that then has no endpoints.
fn filter_endpoints(api: &mut OpenApi, extension: &ExtensionKey) {
    let is_true = |value: Option<&Value>| value == Some(&Value::Bool(true));
    api.paths.retain(|_, operations| {
        operations.retain(|_, operation| {
            is_true(operation.unknown_fields.get(&extension.0))
        });
        !operations.is_empty()
    });

    let webhooks = match api.unknown_fields.get_mut("webhooks") {
        Some(Value::Object(webhooks)) => webhooks,
        _ => {
            // `check_extensions` allows only an empty key here.
            api.unknown_fields.remove("webhooks");
            return;
        }
    };
    webhooks.retain(|_, item| {
        let item = match item {
            Value::Object(item) => item,
            _ => return false,
        };
        // It could refer to methods that have no extension.
        item.remove("$ref");
        item.retain(|key, value| !is_method(key) || is_true(value.get(&extension.0)));
        let has_additional = match item.get_mut("additionalOperations") {
            Some(Value::Object(additional)) => {
                additional.retain(|_, operation| is_true(operation.get(&extension.0)));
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

/// Remove `extension` from every endpoint.
fn remove_extension(api: &mut OpenApi, extension: &ExtensionKey) {
    for operation in api.paths.values_mut().flat_map(|item| item.values_mut()) {
        operation.unknown_fields.remove(&extension.0);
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
                remove_key(value, extension);
            } else if key == "additionalOperations" {
                let operations = value.as_object_mut().into_iter();
                operations
                    .flat_map(Map::values_mut)
                    .for_each(|operation| remove_key(operation, extension));
            }
        }
    }
}

/// Remove `extension` from `operation`.
fn remove_key(operation: &mut Value, extension: &ExtensionKey) {
    if let Value::Object(operation) = operation {
        operation.remove(&extension.0);
    }
}
