//! Choose which endpoints to compile, using specification extensions such as
//! `x-published: true`.
//!
//! OpenAPI calls a key that starts with `x-` a specification extension. The caller
//! names each extension:
//!
//! - `--filter-by-extension KEY` keeps only the endpoints that have `KEY: true`, and
//!   the components and tags that they use.
//! - `--remove-extension KEY` keeps every endpoint and removes only `KEY`.
//!
//! An endpoint is an operation in `paths` or `webhooks`. This includes each of the
//! `additionalOperations` of a webhook.
//!
//! - `select` checks the extensions and removes endpoints, before we transpile.
//! - `prune` removes what the remaining endpoints do not use, after we transpile.
//!   At that point every interface is an ordinary schema, so `$ref` and a few
//!   keywords are the only kinds of reference.
//! - `structure` says where parts are, so that data and names that look like
//!   extensions or references are never mistaken for them.

use std::{fmt, str::FromStr};

use anyhow::{format_err, Error, Result};

use super::{OpenApi, Scope, Transpile};

mod path;
mod prune;
mod references;
mod select;
mod structure;
#[cfg(test)]
mod tests;

/// The key of an extension, such as `x-published`. Always starts with `x-`, so it
/// can never be confused with a key that OpenAPI or this tool defines.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ExtensionKey(String);

impl FromStr for ExtensionKey {
    type Err = Error;

    fn from_str(key: &str) -> Result<Self> {
        let is_name = |name: &str| {
            !name.is_empty() && !name.contains(|c: char| c == '=' || c.is_whitespace())
        };
        if key.strip_prefix("x-").is_some_and(is_name) {
            Ok(ExtensionKey(key.to_owned()))
        } else {
            Err(format_err!(
                "an extension must be `x-` and then a name with no spaces or `=`, like `x-published`"
            ))
        }
    }
}

impl fmt::Display for ExtensionKey {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

/// The command-line flags that name extensions.
#[derive(Clone, Debug, Default)]
pub struct ExtensionFlags {
    /// Keep only the endpoints that this extension is `true` on.
    pub filter_by_extension: Option<ExtensionKey>,
    /// Remove these extensions from every endpoint.
    pub remove_extensions: Vec<ExtensionKey>,
}

/// A compiled spec.
#[derive(Debug)]
pub struct Compiled {
    /// The spec, with no interfaces and no named extensions.
    pub api: OpenApi,
    /// Things the author probably wants to know.
    pub warnings: Vec<String>,
}

impl OpenApi {
    /// Transpile the endpoints that `flags` choose, and what they use. Call this
    /// after resolving `$includeFiles`.
    pub fn transpile_endpoints(
        mut self,
        flags: &ExtensionFlags,
        scope: &Scope,
    ) -> Result<Compiled> {
        let warnings = select::select_endpoints(&mut self, flags)?;
        let mut api = self.transpile(scope)?;
        if flags.filter_by_extension.is_some() {
            prune::remove_unused(&mut api)?;
        }
        Ok(Compiled { api, warnings })
    }
}

/// Fail if there are any `problems`, and report them all.
fn fail_if_any(summary: &str, problems: &[String]) -> Result<()> {
    if problems.is_empty() {
        return Ok(());
    }
    let list = problems
        .iter()
        .map(|problem| format!("  - {}", problem))
        .collect::<Vec<_>>();
    Err(format_err!("{}:\n{}", summary, list.join("\n")))
}
