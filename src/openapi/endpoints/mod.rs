//! Choose which endpoints to compile, using markers such as `x-published: true`.
//!
//! The caller names each marker:
//!
//! - `--only-marked KEY` keeps only the endpoints that have `KEY: true`, and the
//!   components and tags that they use.
//! - `--remove-marker KEY` keeps every endpoint and removes only `KEY`.
//!
//! An endpoint is an operation in `paths` or `webhooks`. This includes each of the
//! `additionalOperations` of a webhook.
//!
//! - `select` checks the markers and removes endpoints, before we transpile.
//! - `prune` removes what the remaining endpoints do not use, after we transpile.
//!   At that point every interface is an ordinary schema, so `$ref` and a few
//!   keywords are the only kinds of reference.
//! - `structure` says where parts are, so that data and names that look like
//!   markers or references are never mistaken for them.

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

/// The key of a marker, such as `x-published`. Always starts with `x-`, so it
/// can never be confused with a key that OpenAPI or this tool defines.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct MarkerKey(String);

impl FromStr for MarkerKey {
    type Err = Error;

    fn from_str(key: &str) -> Result<Self> {
        let is_name = |name: &str| {
            !name.is_empty() && !name.contains(|c: char| c == '=' || c.is_whitespace())
        };
        if key.strip_prefix("x-").is_some_and(is_name) {
            Ok(MarkerKey(key.to_owned()))
        } else {
            Err(format_err!(
                "a marker must be `x-` and then a name with no spaces or `=`, like `x-published`"
            ))
        }
    }
}

impl fmt::Display for MarkerKey {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

/// The command-line flags that name markers.
#[derive(Clone, Debug, Default)]
pub struct MarkerFlags {
    /// Keep only the endpoints that this marker is `true` on.
    pub only_marked: Option<MarkerKey>,
    /// Remove these markers from every endpoint.
    pub remove_markers: Vec<MarkerKey>,
}

/// A compiled spec.
#[derive(Debug)]
pub struct Compiled {
    /// The spec, with no interfaces and no named markers.
    pub api: OpenApi,
    /// Things the author probably wants to know.
    pub warnings: Vec<String>,
}

impl OpenApi {
    /// Transpile the endpoints that `flags` choose, and what they use. Call this
    /// after resolving `$includeFiles`.
    pub fn transpile_endpoints(
        mut self,
        flags: &MarkerFlags,
        scope: &Scope,
    ) -> Result<Compiled> {
        let warnings = select::select_endpoints(&mut self, flags)?;
        let mut api = self.transpile(scope)?;
        if flags.only_marked.is_some() {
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
