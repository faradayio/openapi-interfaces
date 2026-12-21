//! Where a part is in a document.

use std::fmt;

use serde_json::Value;

/// One step in a path through the document.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
enum Segment {
    /// A key in a mapping.
    Key(String),
    /// An index in a list.
    Index(usize),
}

/// Where a part is in the document, such as `components.schemas.Widget`.
#[derive(Clone, Debug, Default, Eq, Ord, PartialEq, PartialOrd)]
pub(super) struct Path(Vec<Segment>);

/// The top-level keys that hold endpoints.
pub(super) const ENDPOINT_SECTIONS: [&str; 2] = ["paths", "webhooks"];

impl Path {
    /// Is this the path of the whole document?
    pub(super) fn is_root(&self) -> bool {
        self.0.is_empty()
    }

    /// Is this path in `paths` or `webhooks`?
    pub(super) fn is_in_endpoints(&self) -> bool {
        matches!(
            self.0.first(),
            Some(Segment::Key(section)) if ENDPOINT_SECTIONS.contains(&section.as_str())
        )
    }

    /// Is this the path of `components` or of a whole section of it, such as
    /// `components.schemas`?
    pub(super) fn holds_components(&self) -> bool {
        matches!(
            self.0.as_slice(),
            [Segment::Key(c)] | [Segment::Key(c), _] if c == "components"
        )
    }

    /// Build a path from keys.
    pub(super) fn of(keys: &[&str]) -> Path {
        Path(keys.iter().map(|k| Segment::Key((*k).to_owned())).collect())
    }

    /// The path of the component `name` in `components.<section>`.
    pub(super) fn component_of(section: &str, name: &str) -> Path {
        Path::of(&["components", section, name])
    }

    /// The path of the value at `key` in the mapping at this path.
    pub(super) fn key(&self, key: &str) -> Path {
        let mut segments = self.0.clone();
        segments.push(Segment::Key(key.to_owned()));
        Path(segments)
    }

    /// The path of the value at `index` in the list at this path.
    pub(super) fn index(&self, index: usize) -> Path {
        let mut segments = self.0.clone();
        segments.push(Segment::Index(index));
        Path(segments)
    }

    /// Parse a local JSON pointer, such as `/components/schemas/Widget`.
    pub(super) fn from_pointer(pointer: &str) -> Path {
        Path(
            pointer
                .split('/')
                .skip(1)
                .map(|s| Segment::Key(s.replace("~1", "/").replace("~0", "~")))
                .collect(),
        )
    }

    /// Look up the value at this path. List indices may be given as keys, as
    /// they are in a JSON pointer.
    pub(super) fn lookup<'a>(&self, mut value: &'a Value) -> Option<&'a Value> {
        for segment in &self.0 {
            value = match (segment, value) {
                (Segment::Key(k), Value::Object(map)) => map.get(k)?,
                (Segment::Key(k), Value::Array(list)) => {
                    list.get(k.parse::<usize>().ok()?)?
                }
                (Segment::Index(i), Value::Array(list)) => list.get(*i)?,
                _ => return None,
            };
        }
        Some(value)
    }

    /// The component this path is in, such as `components.schemas.Widget`.
    pub(super) fn component(&self) -> Option<Path> {
        match self.0.as_slice() {
            [Segment::Key(c), section @ Segment::Key(_), name @ Segment::Key(_), ..]
                if c == "components" =>
            {
                Some(Path(vec![
                    Segment::Key(c.clone()),
                    section.clone(),
                    name.clone(),
                ]))
            }
            _ => None,
        }
    }
}

impl fmt::Display for Path {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let plain = |k: &str| {
            !k.is_empty()
                && k.chars()
                    .all(|c| c.is_ascii_alphanumeric() || "_-$".contains(c))
        };
        for (i, segment) in self.0.iter().enumerate() {
            match segment {
                Segment::Key(k) if plain(k) && i == 0 => write!(f, "{}", k)?,
                Segment::Key(k) if plain(k) => write!(f, ".{}", k)?,
                Segment::Key(k) => write!(f, "[{:?}]", k)?,
                Segment::Index(i) => write!(f, "[{}]", i)?,
            }
        }
        Ok(())
    }
}
