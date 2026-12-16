//! Compile one source into several specs by filtering on markers such as
//! `x-internal: true`.
//!
//! The caller names each marker and what it does:
//!
//! - `--exclude KEY[=VALUE]` removes every part that has `KEY: VALUE`.
//! - `--strip KEY` keeps every part and removes only `KEY`.
//!
//! We filter after `$includeFiles` is resolved and before interfaces are
//! expanded. We work on an untyped copy of the merged document.
//!
//! - `structure` says where parts are, and which of them a marker can remove.
//!   Text inside examples and properties with marker-like names are never
//!   treated as markers.
//! - `walk` removes marked parts and marker keys, and reports each marker that it
//!   cannot act on.
//! - `references` reports each kept part that refers to an excluded part.
//! - `unused` finds each kept component that only excluded parts used.

use anyhow::{format_err, Result};

use super::OpenApi;

mod flags;
mod path;
mod references;
mod structure;
#[cfg(test)]
mod tests;
mod unused;
mod walk;

pub use self::flags::{Exclusion, Filter, MarkerKey};
use self::{
    references::{check_interfaces, check_references},
    unused::unused_components,
    walk::Walk,
};

impl OpenApi {
    /// Apply `filter` to this document. Call this after resolving
    /// `$includeFiles` and before transpiling.
    ///
    /// Returns a warning for each kept component that only excluded parts
    /// used. Fails if a kept part refers to an excluded part.
    pub fn apply_filter(&mut self, filter: &Filter) -> Result<Vec<String>> {
        if filter.is_empty() {
            return Ok(vec![]);
        }
        let original = serde_json::to_value(&*self)?;
        let mut filtered = original.clone();
        let mut walk = Walk {
            filter,
            excluded: vec![],
            problems: vec![],
        };
        walk.document(&mut filtered);
        let Walk {
            excluded,
            mut problems,
            ..
        } = walk;
        problems.extend(check_references(&excluded, &original, &filtered));
        problems.extend(check_interfaces(&excluded, &filtered));
        if !problems.is_empty() {
            return Err(format_err!(
                "filtering left {} problem(s):\n{}",
                problems.len(),
                bulleted(&problems)
            ));
        }

        let unused = unused_components(&original, &filtered);
        if filter.fail_on_unused && !unused.is_empty() {
            return Err(format_err!(
                "{} kept component(s) are used only by excluded parts (--fail-on-unused):\n{}",
                unused.len(),
                bulleted(&unused)
            ));
        }

        *self = serde_json::from_value(filtered)
            .map_err(|err| format_err!("cannot parse the filtered spec: {}", err))?;
        Ok(unused)
    }
}

/// Format `items` as an indented list.
fn bulleted(items: &[String]) -> String {
    items
        .iter()
        .map(|item| format!("  - {}", item))
        .collect::<Vec<_>>()
        .join("\n")
}
