use crate::censor::{CharInfo, CharProps, CharSummary};
use crate::feature_cell::FeatureCell;
use crate::Map;
use arrayvec::ArrayString;
use lazy_static::lazy_static;
use std::collections::hash_map::Entry;
use std::ops::Deref;

lazy_static! {
    pub(crate) static ref REPLACEMENTS: FeatureCell<Replacements> =
        FeatureCell::new(Replacements::from_map(
            include_str!("replacements.csv")
                .lines()
                .filter(|line| !line.is_empty())
                .map(|line| {
                    let comma = line.find(',').unwrap();
                    (
                        line[..comma].chars().next().unwrap(),
                        ArrayString::from(&line[comma + 1..]).unwrap(),
                    )
                })
                .collect()
        ));
}

/// Set of possible interpretations for an input character.
///
/// For example, `A` can be replaced with `a` so the word `apple` matches `Apple`.
#[derive(Clone, Debug)]
pub struct Replacements {
    map: Map<char, ArrayString<12>>,
    /// Precomputed [`CharInfo`] for each ASCII character (derived from `map`).
    ascii: Box<[CharInfo; 128]>,
    /// Precomputed [`CharSummary`] for each ASCII character (derived from `map`).
    ascii_summaries: Box<[CharSummary; 128]>,
}

#[cfg(feature = "serde")]
impl serde::Serialize for Replacements {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        // Same format as the former `struct Replacements(Map<char, ArrayString<12>>)`.
        serializer.serialize_newtype_struct("Replacements", &self.map)
    }
}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for Replacements {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        #[derive(serde::Deserialize)]
        #[serde(rename = "Replacements")]
        struct Format(Map<char, ArrayString<12>>);
        Format::deserialize(deserializer).map(|Format(map)| Self::from_map(map))
    }
}

impl Default for Replacements {
    fn default() -> Self {
        REPLACEMENTS.deref().deref().clone()
    }
}

impl Replacements {
    /// Empty.
    pub fn new() -> Self {
        Self::from_map(Default::default())
    }

    fn from_map(map: Map<char, ArrayString<12>>) -> Self {
        let ascii = Box::new(std::array::from_fn(|i| {
            let c = char::from(i as u8);
            CharInfo::new(c, CharProps::of(c), map.get(&c))
        }));
        let ascii_summaries = Box::new(std::array::from_fn(|i| {
            let c = char::from(i as u8);
            CharSummary::new(c, CharProps::of(c), map.get(&c))
        }));
        Self {
            map,
            ascii,
            ascii_summaries,
        }
    }

    /// Updates derived data after `c`'s replacements change.
    fn update(&mut self, c: char) {
        if c.is_ascii() {
            let (props, replacement) = (CharProps::of(c), self.map.get(&c));
            self.ascii[c as usize] = CharInfo::new(c, props, replacement);
            self.ascii_summaries[c as usize] = CharSummary::new(c, props, replacement);
        }
    }

    /// Returns precomputed information for `c` if it is ASCII.
    #[inline]
    pub(crate) fn ascii_info(&self, c: char) -> Option<&CharInfo> {
        self.ascii.get(c as usize)
    }

    /// Returns the summary of `c`. `props` must be `CharProps::of(c)`.
    #[inline(always)]
    pub(crate) fn summary(&self, c: char, props: CharProps) -> CharSummary {
        self.ascii_summaries
            .get(c as usize)
            .copied()
            .unwrap_or_else(|| CharSummary::new(c, props, self.map.get(&c)))
    }

    /// Allows direct mutable access to the global default set of replacements.
    ///
    /// Prefer the safe API `Censor::with_replacements`.
    ///
    /// # Safety
    ///
    /// You must manually avoid concurrent access/censoring.
    #[cfg(feature = "customize")]
    #[cfg_attr(doc, doc(cfg(feature = "customize")))]
    pub unsafe fn customize_default() -> &'static mut Self {
        REPLACEMENTS.get_mut()
    }

    pub(crate) fn get(&self, src: char) -> Option<&ArrayString<12>> {
        self.map.get(&src)
    }

    /// Adds a new replacement character.
    ///
    /// # Panics
    ///
    /// Panics if the total replacement characters exceed 12 bytes.
    pub fn insert(&mut self, src: char, dst: char) {
        let replacements = self.map.entry(src).or_default();
        if !replacements.contains(dst) {
            replacements.push(dst);
        }
        self.update(src);
    }

    /// Removes a replacement character.
    pub fn remove(&mut self, src: char, dst: char) {
        if let Entry::Occupied(mut occupied) = self.map.entry(src) {
            let mut filtered = ArrayString::default();
            for c in occupied.get().chars() {
                if c != dst {
                    filtered.push(c);
                }
            }
            if filtered.is_empty() {
                occupied.remove();
            } else {
                occupied.insert(filtered);
            }
            self.update(src);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::Replacements;

    #[test]
    fn ascii_info_updated() {
        let mut replacements = Replacements::default();
        replacements.insert('q', 'g');
        replacements.insert('!', 'i');
        replacements.remove('!', 'i');
        replacements.remove('@', 'a');
        replacements.insert('ж', 'x');
        let rebuilt = Replacements::from_map(replacements.map.clone());
        assert_eq!(
            format!("{:?}", (&replacements.ascii, &replacements.ascii_summaries)),
            format!("{:?}", (&rebuilt.ascii, &rebuilt.ascii_summaries))
        );

        #[cfg(feature = "serde")]
        {
            let json = serde_json::to_string(&replacements).unwrap();
            let deserialized: Replacements = serde_json::from_str(&json).unwrap();
            assert_eq!(
                format!("{:?}", deserialized.ascii),
                format!("{:?}", rebuilt.ascii)
            );
            assert_eq!(deserialized.map, replacements.map);
        }
    }
}
