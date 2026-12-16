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

    /// Is this `--exclude KEY`, or `--exclude KEY=true`, which means the same?
    fn is_bare(&self) -> bool {
        self.value == Value::Bool(true)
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

/// A marker whose value no flag accepts, so we cannot tell whether the author
/// wants to exclude the part.
pub(super) struct BadMarker<'a> {
    /// The marker key.
    pub(super) key: &'a MarkerKey,
    /// The value we found.
    value: &'a Value,
    /// The values that other `--exclude` flags name for this key.
    named: Vec<&'a Value>,
}

impl fmt::Display for BadMarker<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "sets `{}` to ", self.key)?;
        // Name the type, because `yes` and `"true"` are strings, which is not
        // obvious to someone who wrote them.
        match self.value {
            Value::Null => write!(f, "null")?,
            Value::Bool(value) => write!(f, "the boolean {}", value)?,
            Value::Number(value) => write!(f, "the number {}", value)?,
            Value::String(_) => write!(f, "the string {}", self.value)?,
            Value::Array(_) => write!(f, "the list {}", self.value)?,
            Value::Object(_) => write!(f, "the mapping {}", self.value)?,
        }
        write!(
            f,
            ", but `--exclude {}` accepts only `true` or `false`",
            self.key
        )?;
        if !self.named.is_empty() {
            let named = self
                .named
                .iter()
                .map(|value| format!("`{}`", value))
                .collect::<Vec<_>>();
            write!(f, ", and other flags accept only {}", named.join(", "))?;
        }
        write!(f, ".")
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

    /// Find each marker on `part` that a bare `--exclude KEY` names, and whose
    /// value is neither a boolean nor a value that another flag names.
    pub(super) fn bad_markers<'a>(
        &'a self,
        part: &'a Map<String, Value>,
    ) -> Vec<BadMarker<'a>> {
        let mut bad = Vec::<BadMarker<'a>>::new();
        for Exclusion { key, .. } in self.exclude.iter().filter(|e| e.is_bare()) {
            let value = match part.get(&key.0) {
                Some(value) if !value.is_boolean() => value,
                _ => continue,
            };
            let named = self
                .exclude
                .iter()
                .filter(|e| e.key == *key && !e.value.is_boolean())
                .map(|e| &e.value)
                .collect::<Vec<_>>();
            let is_repeated = bad.iter().any(|b| b.key == key);
            if !named.contains(&value) && !is_repeated {
                bad.push(BadMarker { key, value, named });
            }
        }
        bad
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
