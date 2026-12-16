//! The command-line flags that say which markers to act on.

use std::{fmt, str::FromStr};

use anyhow::{format_err, Error, Result};
use serde_json::{Map, Value};

/// The key of a marker, such as `x-internal`. Always starts with `x-`, so it
/// can never be confused with a key that OpenAPI or this tool defines.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct MarkerKey(String);

impl FromStr for MarkerKey {
    type Err = Error;

    fn from_str(s: &str) -> Result<Self> {
        if s.starts_with("x-") && s.len() > 2 {
            Ok(MarkerKey(s.to_owned()))
        } else {
            Err(format_err!(
                "marker key {:?} must start with `x-`, like `x-internal`",
                s
            ))
        }
    }
}

impl fmt::Display for MarkerKey {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

/// An `--exclude KEY[=VALUE]` flag.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Exclusion {
    /// The marker key.
    key: MarkerKey,
    /// The value that excludes a part. Parsed as YAML, so `true` is a boolean
    /// and `beta` is a string.
    value: Value,
}

impl Exclusion {
    /// Does `part` carry this marker?
    pub(super) fn matches(&self, part: &Map<String, Value>) -> bool {
        part.get(&self.key.0) == Some(&self.value)
    }
}

impl FromStr for Exclusion {
    type Err = Error;

    fn from_str(s: &str) -> Result<Self> {
        let (key, value) = match s.split_once('=') {
            Some((key, value)) => {
                let value = serde_yaml::from_str::<Value>(value)
                    .ok()
                    .filter(|value| !value.is_null() && !value.is_object())
                    .ok_or_else(|| {
                        format_err!(
                            "marker value {:?} in {:?} must be a single YAML value, like `true` or `beta`",
                            value,
                            s
                        )
                    })?;
                (key, value)
            }
            None => (s, Value::Bool(true)),
        };
        Ok(Exclusion {
            key: key.parse()?,
            value,
        })
    }
}

impl fmt::Display for Exclusion {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.value {
            Value::String(s) => write!(f, "{}: {}", self.key, s),
            other => write!(f, "{}: {}", self.key, other),
        }
    }
}

/// Which markers to act on, and how.
#[derive(Clone, Debug, Default)]
pub struct Filter {
    /// Remove every part that has one of these markers.
    pub exclude: Vec<Exclusion>,
    /// Remove these keys from every part that is kept.
    pub strip: Vec<MarkerKey>,
    /// Fail, instead of warning, when a kept component was used only by parts
    /// that were excluded.
    pub fail_on_unused: bool,
}

impl Filter {
    /// Does this filter do anything?
    pub fn is_empty(&self) -> bool {
        self.exclude.is_empty() && self.strip.is_empty()
    }

    /// Is `key` named by any flag?
    pub(super) fn names(&self, key: &str) -> bool {
        self.exclude.iter().any(|e| e.key.0 == key) || self.strips(key)
    }

    /// Is `key` named by `--strip`?
    pub(super) fn strips(&self, key: &str) -> bool {
        self.strip.iter().any(|s| s.0 == key)
    }
}
