//! Where a part is in a document.

use std::fmt;

use serde_json::Value;

/// One step in a path through the document.
#[derive(Clone, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(super) enum Segment {
    /// A key in a mapping.
    Key(String),
    /// An index in a list.
    Index(usize),
}

/// Where a part is in the document, such as `components.schemas.Widget`.
#[derive(Clone, Debug, Default, Eq, Ord, PartialEq, PartialOrd)]
pub(super) struct Path(pub(super) Vec<Segment>);

impl Path {
    /// Build a path from keys.
    pub(super) fn of(keys: &[&str]) -> Path {
        Path(keys.iter().map(|k| Segment::Key((*k).to_owned())).collect())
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

    /// Does this path start with `prefix`? Indices and keys that spell the same
    /// number match.
    pub(super) fn starts_with(&self, prefix: &Path) -> bool {
        let text = |s: &Segment| match s {
            Segment::Key(k) => k.clone(),
            Segment::Index(i) => i.to_string(),
        };
        prefix.0.len() <= self.0.len()
            && prefix
                .0
                .iter()
                .zip(&self.0)
                .all(|(a, b)| text(a) == text(b))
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
