use crate::feature_cell::FeatureCell;
use crate::Set;
use lazy_static::lazy_static;
use std::ops::Deref;

lazy_static! {
    pub(crate) static ref BANNED: FeatureCell<Banned> = FeatureCell::new(Banned::from_set(
        include_str!("banned_chars.txt")
            .lines()
            .filter(|s| s.starts_with("U+"))
            .map(|s| {
                u32::from_str_radix(&s[2..], 16)
                    .ok()
                    .and_then(char::from_u32)
                    .unwrap()
            })
            // If you care about width, you probably also care about height.
            .chain(if cfg!(feature = "width") {
                    // Glyphs that render overlapping adjacent text: '꧁', '꧂', and '𒐩' (CUNEIFORM
                    // NUMERIC SIGN SEVEN).
                    ['\u{A9C1}', '\u{A9C2}', '\u{12429}'].as_slice().into_iter().copied()
                } else {
                    [].as_slice().into_iter().copied()
                })
            .collect()
    ));
}

/// Set of character to strip from input without replacement.
#[derive(Clone, Debug)]
pub struct Banned {
    set: Set<char>,
    /// Bit `i` is set iff ASCII character `i` is in `set`.
    ascii: u128,
}

#[cfg(feature = "serde")]
impl serde::Serialize for Banned {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        // Same format as the former `struct Banned(Set<char>)`.
        serializer.serialize_newtype_struct("Banned", &self.set)
    }
}

#[cfg(feature = "serde")]
impl<'de> serde::Deserialize<'de> for Banned {
    fn deserialize<D: serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        #[derive(serde::Deserialize)]
        #[serde(rename = "Banned")]
        struct Format(Set<char>);
        Format::deserialize(deserializer).map(|Format(set)| Self::from_set(set))
    }
}

impl Default for Banned {
    fn default() -> Self {
        BANNED.deref().deref().clone()
    }
}

impl Banned {
    /// Empty.
    pub fn new() -> Self {
        Self::from_set(Default::default())
    }

    fn from_set(set: Set<char>) -> Self {
        let mut ascii = 0;
        for &c in &set {
            if c.is_ascii() {
                ascii |= 1 << c as u32;
            }
        }
        Self { set, ascii }
    }

    /// Allows direct mutable access to the global default set of banned characters.
    ///
    /// # Safety
    ///
    /// You must manually avoid concurrent access/censoring.
    #[cfg(feature = "customize")]
    #[cfg_attr(doc, doc(cfg(feature = "customize")))]
    pub unsafe fn customize_default() -> &'static mut Self {
        BANNED.get_mut()
    }

    #[inline]
    pub(crate) fn contains(&self, c: char) -> bool {
        if c.is_ascii() {
            self.ascii & (1 << c as u32) != 0
        } else {
            self.set.contains(&c)
        }
    }

    /// Adds a banned character.
    pub fn insert(&mut self, c: char) {
        self.set.insert(c);
        if c.is_ascii() {
            self.ascii |= 1 << c as u32;
        }
    }

    /// Removes a banned character.
    pub fn remove(&mut self, c: char) {
        self.set.remove(&c);
        if c.is_ascii() {
            self.ascii &= !(1 << c as u32);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::Banned;

    #[test]
    fn ascii() {
        let mut banned = Banned::default();
        for c in (0..128u8).map(char::from) {
            assert_eq!(banned.contains(c), banned.set.contains(&c));
        }
        banned.insert('x');
        assert!(banned.contains('x'));
        banned.remove('x');
        assert!(!banned.contains('x'));
        banned.insert('ж');
        assert!(banned.contains('ж'));
    }
}
