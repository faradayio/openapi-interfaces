//! Tools to help make `serde` and `serde_yaml` a bit better suited for our
//! purposes.

use std::{collections::BTreeMap, fmt, marker::PhantomData, ops::Deref};

use serde::{de::DeserializeOwned, Deserialize, Deserializer, Serialize, Serializer};
use serde_json::Value;

/// Helper function for `serde` defaults. Always returns `true`.
pub fn default_as_true() -> bool {
    true
}

/// Label that we use to identify errors while parsing `enum` types.
static ERROR_LOCATION_DESCRIPTION_LABEL: &str = "error occurred when expecting";

/// Deserialize `yaml` as type `T`.
///
/// This is used to deserialize tagged enums while providing semi-tolerable
/// error messages. For more background, see:
///
/// - https://github.com/faradayio/openapi-interfaces/issues/28 (tracking issue)
/// - https://users.rust-lang.org/t/serde-untagged-enum-ruins-precise-errors/54128
/// - https://github.com/serde-rs/serde/issues/773
/// - https://github.com/serde-rs/serde/pull/1544
/// - https://github.com/dtolnay/serde-yaml/pull/201 (why we can't get line numbers)
pub fn deserialize_enum_helper<'de, D, T>(
    expected: &str,
    yaml: serde_yaml::Value,
) -> Result<T, D::Error>
where
    D: Deserializer<'de>,
    T: DeserializeOwned,
{
    use serde::de::Error;

    match serde_yaml::from_value::<T>(yaml.clone()) {
        Ok(val) => Ok(val),

        Err(err) => {
            // Dump our YAML back to a string and indent it nicely.
            let mut indented_source = "  ".to_string();
            indented_source.push_str(
                &serde_yaml::to_string(&yaml)
                    .expect("error serializing YAML for error")
                    .replace('\n', "\n  "),
            );
            indented_source = indented_source.trim_end().to_owned();
            indented_source.push_str("\n  ---");

            let old_msg = format!("{err}");
            let new_msg = if old_msg.contains(ERROR_LOCATION_DESCRIPTION_LABEL) {
                // We've already annotated this error once.
                if old_msg.contains(&indented_source) {
                    // In fact, we annotated with `indented_source`, vebatim, so
                    // just leave it alone.
                    old_msg
                } else {
                    // We annotated with a different (smaller) source code, so
                    // let's see if adding more context helps.
                    format!("{old_msg}\n...which appeared when expecting {expected} in:\n{indented_source}")
                }
            } else {
                // We haven't annotated this error yet, so let's try to provide some
                // context.
                format!(
                    "{old_msg}\n{ERROR_LOCATION_DESCRIPTION_LABEL} {expected} in:\n{indented_source}"
                )
            };
            Err(D::Error::custom(new_msg))
        }
    }
}

/// The fields a type defines, for error messages about unknown fields.
pub trait KnownFields {
    /// Field names, as they appear in YAML.
    const FIELDS: &'static [&'static str];
}

/// The `x-` keys on one of our own types, collected with `#[serde(flatten)]`.
///
/// Deserializing fails on any other key, with the same message as
/// `#[serde(deny_unknown_fields)]`, so typos are still caught. `T` supplies the
/// list of known fields for that message.
pub struct Extensions<T>(BTreeMap<String, Value>, PhantomData<fn() -> T>);

impl<T> Deref for Extensions<T> {
    type Target = BTreeMap<String, Value>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl<T> Default for Extensions<T> {
    fn default() -> Self {
        Extensions(BTreeMap::new(), PhantomData)
    }
}

impl<T> Clone for Extensions<T> {
    fn clone(&self) -> Self {
        Extensions(self.0.clone(), PhantomData)
    }
}

impl<T> fmt::Debug for Extensions<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

impl<T> PartialEq for Extensions<T> {
    fn eq(&self, other: &Self) -> bool {
        self.0 == other.0
    }
}

impl<T> Eq for Extensions<T> {}

impl<T> Serialize for Extensions<T> {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        self.0.serialize(serializer)
    }
}

impl<'de, T: KnownFields> Deserialize<'de> for Extensions<T> {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        use serde::de::Error;

        let map = BTreeMap::<String, Value>::deserialize(deserializer)?;
        if let Some(key) = map.keys().find(|k| !k.starts_with("x-")) {
            return Err(D::Error::unknown_field(key, T::FIELDS));
        }
        Ok(Extensions(map, PhantomData))
    }
}
