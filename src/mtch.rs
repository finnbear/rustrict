use crate::buffer_proxy_iterator::BufferProxyIterator;
use crate::trie::{HotNode, Node, MAX_NODE_INDEX};
use crate::Type;
#[cfg(all(target_arch = "x86", target_feature = "sse2"))]
use std::arch::x86 as arch;
#[cfg(all(target_arch = "x86_64", target_feature = "sse2"))]
use std::arch::x86_64 as arch;

/// An in-flight match. Kept small (32 bytes), since many are copied for every input character.
#[derive(Copy, Clone)]
pub(crate) struct Match {
    /// Identifies the node of the [`Trie`](crate::Trie) being matched, and whether the match was
    /// preceded by a separator (see [`Match::key`]).
    pub key: u32,
    /// Stores the last matched character.
    pub last: char,
    /// Stores the index in the string when this match was created.
    pub start: usize,
    /// See the accessors, e.g. [`Match::spaces`].
    pub counters: Counters,
}

const _: () = assert!(std::mem::size_of::<Match>() <= 32);

/// A complete match, which may still be cancelled due to false positives.
pub(crate) struct PendingCommit<'a> {
    pub m: Match,
    /// The node of `m`.
    pub node: &'a Node,
    /// Stores the index in the string when this match was completed.
    pub end: usize,
    /// Whether the match was followed by a separator.
    pub end_separate: bool,
    /// Whether the match was followed by its last character, in lowercase (e.g. "kkk" followed by
    /// "k"). Lowercase [uniform](Node::uniform) words aren't matched within a longer run of their
    /// character.
    pub end_repeated: bool,
    /// Whether the last character of the match was read as a different letter (e.g. 'l' as 'i')
    /// within a run of that character, which either continues after the match or included a
    /// repetition. For example, "lolll" (elongated laughter) isn't "loli", although "dlldo" is
    /// still "dildo" and "dicc" is still "dick".
    pub end_misread: bool,
    /// Whether the last character of the match continued a run of that (raw) character (e.g. the
    /// second 'z' in "plzz"), unlike a substitution elongated after the match (e.g. "fuxxx").
    pub end_in_run: bool,
}

/// The counters of a [`Match`], packed into lanes so that they can be updated (see
/// [`Counters::apply`]), combined (see [`Match::combine`]), and checked against limits (see
/// [`Match::is_viable`]) with a few (auto-vectorized) operations on all lanes at once.
///
/// Each lane is a saturating `u8` counter (unused lanes are always zero), except that the last two
/// lanes store [`Match::repetitions`], a `u16`, which the lane-wise operations must leave alone
/// (see [`Counters::REPETITIONS`]). Counters that [`Match::combine`] maximizes (or ORs) are stored
/// inverted, so that combining is a lane-wise minimum.
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
#[repr(C, align(16))]
pub(crate) struct Counters([u8; 16]);

impl Counters {
    /// [`Match::gap`].
    pub const GAP: usize = 0;
    /// [`Match::spaces`].
    pub const SPACES: usize = 1;
    /// [`Match::skipped`].
    pub const SKIPPED: usize = 2;
    /// [`Match::replacements`].
    pub const REPLACEMENTS: usize = 3;
    /// [`Match::low_confidence_replacements`].
    pub const LOW_CONFIDENCE_REPLACEMENTS: usize = 4;
    /// [`Match::ambiguous_replacements`].
    pub const AMBIGUOUS_REPLACEMENTS: usize = 5;
    /// [`Match::numeric`].
    pub const NUMERIC: usize = 6;
    /// [`Match::space_runs`].
    pub const SPACE_RUNS: usize = 7;
    /// [`Match::word_separators`].
    pub const WORD_SEPARATORS: usize = 8;
    /// `u8::MAX - `[`Match::letters`], so that incrementing it saturates in the same way.
    pub const NOT_LETTERS: usize = 9;
    /// `!`[`Match::mixed_case`] (0 or 1).
    pub const NOT_MIXED_CASE: usize = 10;
    /// [`Match::deletions`].
    pub const DELETIONS: usize = 11;
    /// [`Match::repetitions`], as a little-endian `u16` in this lane and the next. These lanes
    /// must be zero in [`Counters`] that are added or subtracted lane-wise, and `u8::MAX` in
    /// limits (see [`Counters::exceeds`]), so the lane-wise operations leave them alone.
    pub const REPETITIONS: usize = 14;

    /// All lanes zero.
    pub const ZERO: Self = Self([0; 16]);

    /// The counters of a new match (all counts zero).
    pub const INITIAL: Self = Self::ZERO
        .with(Self::NOT_LETTERS, u8::MAX)
        .with(Self::NOT_MIXED_CASE, 1);

    /// Returns a copy with `lane` set to `value`.
    #[inline(always)]
    pub const fn with(mut self, lane: usize, value: u8) -> Self {
        self.0[lane] = value;
        self
    }

    /// The counter in `lane`.
    #[inline(always)]
    pub fn get(self, lane: usize) -> u8 {
        self.0[lane]
    }

    /// See [`Counters::REPETITIONS`].
    #[inline(always)]
    pub fn repetitions(self) -> u16 {
        u16::from_le_bytes([self.0[Self::REPETITIONS], self.0[Self::REPETITIONS + 1]])
    }

    /// See [`Counters::REPETITIONS`].
    #[cfg(any(test, not(target_feature = "sse2")))]
    #[inline(always)]
    pub fn set_repetitions(&mut self, repetitions: u16) {
        [self.0[Self::REPETITIONS], self.0[Self::REPETITIONS + 1]] = repetitions.to_le_bytes();
    }

    /// Lane-wise saturating addition.
    #[inline(always)]
    pub fn saturating_add(self, other: Self) -> Self {
        #[cfg(target_feature = "sse2")]
        // SAFETY: SSE2 is available (statically), and both types are 16 bytes without padding.
        unsafe {
            use arch::*;
            std::mem::transmute::<__m128i, Self>(_mm_adds_epu8(
                std::mem::transmute::<Self, __m128i>(self),
                std::mem::transmute::<Self, __m128i>(other),
            ))
        }
        #[cfg(not(target_feature = "sse2"))]
        {
            Self(std::array::from_fn(|i| {
                self.0[i].saturating_add(other.0[i])
            }))
        }
    }

    /// The bit corresponding to `lane` (see [`Counters::increment`]) if `value`, otherwise zero.
    #[inline(always)]
    pub const fn bit(lane: usize, value: bool) -> u16 {
        (value as u16) << lane
    }

    /// Counters that are one in each lane corresponding to a set bit of `bits` (see
    /// [`Counters::bit`]), except for [`Counters::REPETITIONS`], which can't be added lane-wise.
    #[inline(always)]
    pub fn ones(bits: u16) -> Self {
        /// Spreads the bits of a byte across the bytes of an integer.
        #[inline(always)]
        fn spread(byte: u8) -> u64 {
            // Copy the byte to each lane, isolate a different bit in each, and then move it to the
            // most significant bit (by adding, if set, a value that doesn't carry into the next
            // lane) and finally to the least significant bit.
            let isolated = (byte as u64 * 0x0101010101010101) & 0x8040201008040201;
            ((isolated + 0x007F7F7F7F7F7F7F) >> 7 | isolated >> 63 << 56) & 0x0101010101010101
        }
        const _: () = assert!(Counters::REPETITIONS == 14);
        let lo = spread(bits as u8);
        let hi = spread((bits >> 8) as u8 & 0b0011_1111);
        Self((lo as u128 | (hi as u128) << 64).to_le_bytes())
    }

    /// Increments (saturating) each counter whose lane corresponds to a set bit of `bits` (see
    /// [`Counters::bit`]), including [`Counters::REPETITIONS`].
    #[inline(always)]
    pub fn increment(self, bits: u16) -> Self {
        #[cfg(target_feature = "sse2")]
        // SAFETY: SSE2 is available (statically), and both types are 16 bytes without padding.
        unsafe {
            use arch::*;
            // Copy the first byte to the first 8 lanes, and the second byte to the rest.
            let v = _mm_cvtsi32_si128(bits as i32);
            let v = _mm_unpacklo_epi8(v, v);
            let v = _mm_shufflelo_epi16::<0b01_01_00_00>(v);
            let v = _mm_shuffle_epi32::<0b01_01_00_00>(v);
            // Isolate a different bit in each lane.
            let bit = _mm_set1_epi64x(0x8040201008040201u64 as i64);
            let ones = _mm_and_si128(
                _mm_cmpeq_epi8(_mm_and_si128(v, bit), bit),
                // `REPETITIONS + 1` isn't a counter.
                _mm_set_epi64x(0x0001010101010101, 0x0101010101010101),
            );
            let repetitions = _mm_set_epi64x(0xFFFF << 48, 0);
            let ret = std::mem::transmute::<Self, __m128i>(self);
            let ret = _mm_adds_epu8(ret, _mm_andnot_si128(repetitions, ones));
            let ret = _mm_adds_epu16(ret, _mm_and_si128(repetitions, ones));
            std::mem::transmute::<__m128i, Self>(ret)
        }
        #[cfg(not(target_feature = "sse2"))]
        {
            let mut ret = self.saturating_add(Self::ones(bits));
            ret.set_repetitions(
                self.repetitions()
                    .saturating_add((bits >> Self::REPETITIONS) & 1),
            );
            ret
        }
    }

    /// Lane-wise saturating subtraction.
    #[inline(always)]
    pub fn saturating_sub(self, other: Self) -> Self {
        #[cfg(target_feature = "sse2")]
        // SAFETY: SSE2 is available (statically), and both types are 16 bytes without padding.
        unsafe {
            use arch::*;
            std::mem::transmute::<__m128i, Self>(_mm_subs_epu8(
                std::mem::transmute::<Self, __m128i>(self),
                std::mem::transmute::<Self, __m128i>(other),
            ))
        }
        #[cfg(not(target_feature = "sse2"))]
        {
            Self(std::array::from_fn(|i| {
                self.0[i].saturating_sub(other.0[i])
            }))
        }
    }

    /// Lane-wise minimum, including [`Counters::REPETITIONS`].
    #[inline(always)]
    pub fn min(self, other: Self) -> Self {
        #[cfg(target_feature = "sse2")]
        // SAFETY: SSE2 is available (statically), and both types are 16 bytes without padding.
        unsafe {
            use arch::*;
            let a = std::mem::transmute::<Self, __m128i>(self);
            let b = std::mem::transmute::<Self, __m128i>(other);
            let min_u8 = _mm_min_epu8(a, b);
            let min_u16 = _mm_sub_epi16(a, _mm_subs_epu16(a, b));
            let repetitions = _mm_set_epi64x(0xFFFF << 48, 0);
            std::mem::transmute::<__m128i, Self>(_mm_or_si128(
                _mm_andnot_si128(repetitions, min_u8),
                _mm_and_si128(repetitions, min_u16),
            ))
        }
        #[cfg(not(target_feature = "sse2"))]
        {
            let mut ret = Self(std::array::from_fn(|i| self.0[i].min(other.0[i])));
            ret.set_repetitions(self.repetitions().min(other.repetitions()));
            ret
        }
    }

    /// Adds `add` to and then subtracts `sub` from each lane, saturating (see [`Transition`]).
    #[inline(always)]
    pub fn apply(self, transition: &Transition) -> Self {
        self.saturating_add(transition.add)
            .saturating_sub(transition.sub)
    }
}

/// A change to [`Counters`]: saturating addition of `add` followed by saturating subtraction of
/// `sub` (e.g. [`u8::MAX`] in a lane of `sub` resets it to zero). The
/// [`Counters::REPETITIONS`] lanes of both must be zero.
#[derive(Copy, Clone, Debug)]
pub(crate) struct Transition {
    pub add: Counters,
    pub sub: Counters,
}

impl Match {
    /// Stores how many spaces appeared within the match, excluding spaces that directly
    /// correspond to the pattern.
    #[inline(always)]
    pub fn spaces(&self) -> u8 {
        self.counters.get(Counters::SPACES)
    }

    /// Stores how many characters were skipped.
    #[inline(always)]
    pub fn skipped(&self) -> u8 {
        self.counters.get(Counters::SKIPPED)
    }

    /// Stores how many replacements took place while matching.
    #[inline(always)]
    pub fn replacements(&self) -> u8 {
        self.counters.get(Counters::REPLACEMENTS)
    }

    /// Stores how many extra repetitions took place while matching.
    #[inline(always)]
    pub fn repetitions(&self) -> u16 {
        self.counters.repetitions()
    }

    /// Stores how many low-confidence replacements took place while matching.
    #[inline(always)]
    pub fn low_confidence_replacements(&self) -> u8 {
        self.counters.get(Counters::LOW_CONFIDENCE_REPLACEMENTS)
    }

    /// Stores how many consecutive characters were consumed without advancing in the trie
    /// (excluding repetitions).
    #[inline(always)]
    pub fn gap(&self) -> u8 {
        self.counters.get(Counters::GAP)
    }

    /// Stores how many replacements of highly ambiguous characters (e.g. '*' or 'X', which can be
    /// interpreted as many different letters) took place while matching.
    #[inline(always)]
    pub fn ambiguous_replacements(&self) -> u8 {
        self.counters.get(Counters::AMBIGUOUS_REPLACEMENTS)
    }

    /// Stores how many alphabetic (or literally-matched, non-digit, non-space) characters in the
    /// raw input were consumed while matching.
    #[inline(always)]
    pub fn letters(&self) -> u8 {
        u8::MAX - self.counters.get(Counters::NOT_LETTERS)
    }

    /// Stores how many digits in the raw input were consumed while matching, other than those
    /// that literally matched the pattern (i.e. digits that were replaced, skipped, or repeated).
    #[inline(always)]
    pub fn numeric(&self) -> u8 {
        self.counters.get(Counters::NUMERIC)
    }

    /// Stores how many runs of consecutive spaces (see [`Match::spaces`]) appeared within the
    /// match (e.g. ". " is one run, but two spaces).
    #[inline(always)]
    pub fn space_runs(&self) -> u8 {
        self.counters.get(Counters::SPACE_RUNS)
    }

    /// Stores how many word-separating characters (e.g. whitespace or '-') in the raw input were
    /// consumed while matching (unlike [`Match::spaces`], which also counts punctuation that may
    /// be used within a word, e.g. the '.' in "du.mb").
    #[inline(always)]
    pub fn word_separators(&self) -> u8 {
        self.counters.get(Counters::WORD_SEPARATORS)
    }

    /// Whether an uppercase character of the pattern was matched by an uppercase character that
    /// directly followed a lowercase one (e.g. the "L" in "fLIck"). Such deliberately mixed-case
    /// patterns are not cancelled by (case-insensitive) false positives, like "flick".
    #[inline(always)]
    pub fn mixed_case(&self) -> bool {
        self.counters.get(Counters::NOT_MIXED_CASE) == 0
    }

    /// How many characters of the pattern were missing from the input (e.g. the 'i' in
    /// "masturbaton"). At most [`MAX_DELETIONS`], and only in long words (see
    /// [`MIN_DELETION_WORD_DEPTH`]).
    #[inline(always)]
    pub fn deletions(&self) -> u8 {
        self.counters.get(Counters::DELETIONS)
    }

    /// Whether the match so far is verbatim (no replacements, skips, spaces, or deletions).
    #[inline(always)]
    pub fn is_verbatim(&self) -> bool {
        self.replacements() == 0
            && self.skipped() == 0
            && self.spaces() == 0
            && self.deletions() == 0
    }
}

/// Maximum number of pattern characters that may be missing from the input (see
/// [`Match::deletions`]). Deletions are never added to a match that already has one, so this
/// needn't be checked by [`Match::is_viable`].
pub(crate) const MAX_DELETIONS: u8 = 1;
/// Minimum depth of a word that may be matched despite a missing character, which keeps
/// misspellings of short words (e.g. "as" for "ass") from matching, as they are far more likely to
/// be other words. Real words that happen to be one character away from a long profanity (e.g.
/// "facing" from "facking") are handled by false positives.
pub(crate) const MIN_DELETION_WORD_DEPTH: u8 = 7;
/// Minimum number of characters matched before a missing (deleted) character.
pub(crate) const MIN_DELETION_DEPTH: u8 = 4;

// The following limits bound the lifetime of every match (in terms of input characters), as well
// as the number of matches that can be alive at once, which keeps the amount of work per input
// character bounded by a constant (in other words, guarantees `O(N)` running time even for
// adversarial input). They are generous enough to keep realistic evasions (e.g. "f u c k",
// "f.u.c.k", "fuuuuuck", "sh1t", "a$$") intact. When they do apply to realistic input, they mostly
// prune spurious matches (e.g. profanity "found" in long numbers or IP addresses).

/// Maximum number of consecutive characters a match may consume without advancing in the trie
/// (not counting verbatim repetitions, e.g. "fuuuuck", or non-letters taken verbatim, e.g.
/// "f,.,.u"). In other words, bounds how long characters with letter interpretations (e.g. '*')
/// can keep a match alive.
pub(crate) const MAX_GAP: u8 = 8;
/// Maximum number of skipped (non-space, non-repetition) characters within a match. Matches are
/// already bounded by [`MAX_SPAN`] and (by default) [`MAX_MATCHES`], so this is effectively unlimited, so as not
/// to permit evasions like "f!?!?!?!?!?u!?!?!?!?!?c!?!?!?!?!?k".
pub(crate) const MAX_SKIPPED: u8 = u8::MAX;
/// Maximum number of repetitions within a match. Repetitions extend [`MAX_SPAN`] (so that
/// "fuuu...uuuck" is detected), so this must remain a (small) constant to bound match lifetimes.
pub(crate) const MAX_REPETITIONS: u16 = 1000;
/// Maximum number of low-confidence replacements within a match.
pub(crate) const MAX_LOW_CONFIDENCE_REPLACEMENTS: u8 = 5;
/// Maximum number of ambiguous replacements (see [`Match::ambiguous_replacements`]) in excess of
/// half of the depth of the match. Characters like '*' (which can stand for any vowel) can
/// otherwise make a huge number of trie nodes match simultaneously.
pub(crate) const MAX_EXCESS_AMBIGUOUS_REPLACEMENTS: u8 = 1;
/// A replacement is ambiguous if the input character has at least this many interpretations as
/// different letters.
pub(crate) const AMBIGUOUS_INTERPRETATIONS: usize = 2;
/// Default maximum number of matches tracked at once (see
/// [`Censor::with_max_matches`](crate::Censor::with_max_matches)). When exceeded, the least promising matches (see
/// [`Match::eviction_priority`]) are evicted. Realistic input rarely reaches this limit, except
/// in long runs of digits and punctuation (which can be interpreted as many different letters).
pub(crate) const MAX_MATCHES: usize = 32;
/// Maximum number of characters a match may span. See also [`Match::combine`].
pub(crate) const MAX_SPAN: usize = 128;

impl Match {
    /// Whether the match (of a node with the given depth) is still worth tracking, as of position
    /// `pos`.
    #[inline(always)]
    pub(crate) fn is_viable(&self, depth: u8, pos: usize) -> bool {
        self.is_viable_with(self.counters, depth, pos)
    }

    /// Whether the match would be viable (see [`Match::is_viable`]) with the given counters.
    #[inline(always)]
    pub(crate) fn is_viable_with(&self, counters: Counters, depth: u8, pos: usize) -> bool {
        // `MAX_SKIPPED` is `u8::MAX`, so it needn't be checked.
        const _: () = assert!(MAX_SKIPPED == u8::MAX);
        let repetitions = counters.repetitions();
        counters.get(Counters::GAP) <= MAX_GAP
            && counters.get(Counters::LOW_CONFIDENCE_REPLACEMENTS)
                <= MAX_LOW_CONFIDENCE_REPLACEMENTS
            && counters.get(Counters::AMBIGUOUS_REPLACEMENTS)
                <= depth / 2 + MAX_EXCESS_AMBIGUOUS_REPLACEMENTS
            && repetitions <= MAX_REPETITIONS
            && pos.saturating_sub(self.start) <= MAX_SPAN + repetitions as usize
    }

    /// Whether the match hasn't spanned too many characters, as of position `pos`. One of the
    /// conditions of [`Match::is_viable`].
    #[inline(always)]
    pub(crate) fn is_span_viable(&self, pos: usize) -> bool {
        pos.saturating_sub(self.start) <= MAX_SPAN + self.repetitions() as usize
    }

    /// Equivalent to `self.is_viable_with(self.counters.increment(bits), depth, pos)` (see
    /// [`Counters::increment`]), but cheaper, since only a few lanes are limited.
    #[inline(always)]
    pub(crate) fn is_viable_incremented(&self, bits: u16, depth: u8, pos: usize) -> bool {
        let incremented = |lane: usize| {
            self.counters
                .get(lane)
                .saturating_add((bits >> lane) as u8 & 1)
        };
        let repetitions = self
            .repetitions()
            .saturating_add((bits >> Counters::REPETITIONS) & 1);
        let ret = incremented(Counters::GAP) <= MAX_GAP
            && incremented(Counters::LOW_CONFIDENCE_REPLACEMENTS)
                <= MAX_LOW_CONFIDENCE_REPLACEMENTS
            && incremented(Counters::AMBIGUOUS_REPLACEMENTS)
                <= depth / 2 + MAX_EXCESS_AMBIGUOUS_REPLACEMENTS
            && repetitions <= MAX_REPETITIONS
            && pos.saturating_sub(self.start) <= MAX_SPAN + repetitions as usize;
        debug_assert_eq!(
            ret,
            self.is_viable_with(self.counters.increment(bits), depth, pos)
        );
        ret
    }

    /// Lower is more promising: fewer replacements/skips than the depth can afford, then verbatim
    /// letters, then possibly profane, then deeper, then more recent, etc.
    /// Packed into an integer for speed. Ties must be broken by [`Node::path`] and then by
    /// [`Match::key`], so that the order of different matches (of the same trie) is always
    /// determined, regardless of their order in memory. `node` is that of the match.
    #[inline]
    pub(crate) fn eviction_priority(&self, node: &HotNode, pos: usize) -> u64 {
        let depth = node.depth;
        // Deeper matches can afford more penalties (e.g. "f!@#u!@#c" shouldn't be evicted in favor
        // of fresh, shallow matches seeded by the punctuation).
        let penalty = (self.ambiguous_replacements() as u64
            + self.replacements() as u64
            // Logarithmic, so that a match spanning long runs of symbols (e.g. "f!@#$%^&*u") isn't
            // evicted in favor of fresh matches seeded by those symbols.
            + (self.skipped() as u64 + 1).ilog2() as u64
            + self.gap() as u64)
            .saturating_sub(depth as u64)
            .min(255)
            // Matches consisting entirely of non-letters (e.g. seeded by a run of punctuation or
            // digits) are less promising than those with literal letters (e.g. "s!@#h!@#i").
            | (((self.letters() == 0) as u64) << 8);
        // Depth isn't everything, since doubled letters don't add any (e.g. "kill" as "kil"), so
        // such matches shouldn't be evicted in favor of deeper misreadings (e.g. 'l' as 'i')...
        let misread = self.ambiguous_replacements() | self.replacements() | self.gap() != 0;
        // ...or of those that could only cancel profanity.
        let harmless = node.flags & HotNode::PROFANE == 0;
        let age = pos.saturating_sub(self.start).min(255) as u64;
        (penalty << 55)
            | ((misread as u64) << 54)
            | ((harmless as u64) << 53)
            | ((255 - depth as u64) << 45)
            | (age << 37)
            | ((self.spaces() as u64) << 29)
            | ((self.repetitions().min(255) as u64) << 21)
            | ((self.low_confidence_replacements().min(15) as u64) << 17)
            | ((self.begin_separate() as u64) << 16)
            | ((self.last as u64 & 0xFF) << 8)
            | node.last_byte as u64
    }

    /// Combines in a way that the order of matches doesn't matter.
    ///
    /// `pos` is the current position. If the earlier start is more than [`MAX_SPAN`] characters
    /// old, the later match is used instead (including its counters, which may be worse, since
    /// they describe its own characters), so that a frequently re-reached node can't keep a match
    /// (and therefore the buffer and pending commits) alive indefinitely, and so that the later
    /// match isn't discarded as non-viable.
    #[inline(always)]
    pub(crate) fn combine(&self, other: &Self, pos: usize) -> Self {
        let (older, newer) = if self.start <= other.start {
            (self, other)
        } else {
            (other, self)
        };
        if pos.saturating_sub(older.start) > MAX_SPAN {
            return *newer;
        }
        Self {
            start: older.start,
            // Minimizes each counter, except maximizes `letters` and ORs `mixed_case`, since
            // they are stored inverted.
            counters: self.counters.min(other.counters),
            last: self.last.min(other.last),
            ..*self
        }
    }
}

/// Maximum number of pending commits scanned (from most recently completed) when deciding whether a
/// newly completed match supersedes, or is superseded by, another (see
/// [`PendingCommit::supersedes`]). Keeps the work per completed match bounded by a constant.
pub(crate) const MAX_SUPERSEDE_SCAN: usize = 16;

impl<'a> PendingCommit<'a> {
    /// Whether `self` is a verbatim match (no replacements, skips, or spaces) of a word that
    /// [supersedes](Type::supersedes) the word of `other`, spanning (at least) the same characters.
    /// In that case, `other` is redundant, aside from falsely implying evasion. For example, "Nazi"
    /// verbatim matches "nazi", so its match of the evasion "Nasi" (with 'z' as 's') is redundant,
    /// and so is "bitch"'s match of "bitc".
    ///
    /// Also, a verbatim match supersedes a match (of any word) with a [deletion](Match::deletions)
    /// spanning exactly the same characters, since the input isn't misspelled (e.g. "erotic" isn't
    /// "erotica" missing its last letter).
    pub(crate) fn supersedes(&self, other: &Self) -> bool {
        self.m.start <= other.m.start
            && self.end >= other.end
            && self.m.is_verbatim()
            && (self.node.typ.supersedes(other.node.typ)
                || (other.m.deletions() > 0
                    && self.m.start == other.m.start
                    && self.end == other.end))
    }

    /// A match of `node` completed at position `end`, as of which what follows is unknown.
    pub(crate) fn new(m: Match, node: &'a Node, end: usize) -> Self {
        Self {
            m,
            node,
            end,
            end_separate: false,
            end_repeated: false,
            end_misread: false,
            end_in_run: false,
        }
    }

    /// How confident is the match in not being a coincidence? The match is rejected unless
    /// positive.
    pub(crate) fn confidence(&self) -> i64 {
        // A lowercase uniform word within a longer run of its character (e.g. "kkk" within
        // "kkkkk", which is laughter, or "xxx" within "xxxx", which is kisses), or within a word
        // (e.g. "okkk", which is an elongated "ok").
        if self.node.uniform
            && self.node.depth >= 2
            && self.node.last.is_some_and(char::is_lowercase)
            && (!self.m.begin_separate() || self.end_repeated || self.m.repetitions() > 0)
        {
            return 0;
        }
        if self.end_misread {
            return 0;
        }
        // A misspelled (missing a character) word must be deletable, standalone, and otherwise
        // verbatim (e.g. "masturbaton"), as opposed to part of another word.
        if self.m.deletions() > 0
            && !(self.node.is_deletable_word()
                && self.m.begin_separate()
                && self.end_separate
                && self.m.replacements() == 0
                && self.m.skipped() == 0
                && self.m.spaces() == 0)
        {
            return 0;
        }
        // A two-letter word spelled out across a space (e.g. "m f") must consist of standalone
        // letters, as opposed to "40mm F-14" or "mmm f16".
        if self.node.depth == 2
            && self.m.spaces() > 0
            && !(self.m.begin_separate()
                && self.end_separate
                && self.m.repetitions() == 0
                && self.m.skipped() == 0)
        {
            return 0;
        }
        // Spelled out letter by letter (e.g. "s h i tty"), which is a deliberate evasion rather than
        // a coincidence spanning multiple words.
        let spelled_out = self.node.depth >= 3
            && self.m.space_runs() as u16 + 1 >= self.node.depth as u16
            && self.m.letters() as u16 + self.m.numeric() as u16 <= self.m.space_runs() as u16 + 1;
        if self.m.numeric() > self.m.letters()
            && !(self.m.letters() > 0
                && self.m.numeric() as u16 <= self.m.letters() as u16 * 3
                && self.m.begin_separate()
                && self.end_separate
                && (self.m.spaces() == 0 || spelled_out))
        {
            // Mostly numeric (e.g. "45, 5" or "1990s"), so unlikely to be leetspeak (unless it is a
            // standalone word containing letters, like "a55").
            return 0;
        }
        // Punctuation within a single whitespace-delimited token (e.g. "du.mb") is more likely
        // deliberate than a coincidence spanning multiple words.
        if self.m.spaces() > 0
            && self.m.word_separators() > 0
            && self.node.depth >= 2
            && !spelled_out
        {
            // Starts in the middle of one word and continues into another (e.g. "about. It").
            let begins_mid_word = !self.m.begin_separate() && self.node.depth <= 6;
            // Ends in the middle of a word after spanning multiple words (e.g. "but, the" or
            // "is a rather"). Longer patterns are exempt, as they are more likely to be followed
            // by a suffix, like "s".
            let ends_mid_word = !self.end_separate
                && (self.node.depth <= 4
                    || (!self.node.contains_space
                        && (self.node.depth <= 5
                            || (self.m.spaces() >= 2 && self.node.depth <= 8))));
            if begins_mid_word || ends_mid_word {
                // Likely a coincidence.
                return 0;
            }
        }
        let mut confidence: i64 = 0;
        confidence += self.node.depth.max(1).ilog2() as i64;
        confidence += (self.end - self.m.start).max(1).ilog2() as i64;
        if self.node.depth == 1 {
            confidence += 1;
        } else {
            if !self.m.begin_separate() {
                confidence -= 2;
                if self.node.contains_space {
                    confidence -= 3;
                }
            }
            if !self.end_separate {
                confidence -= 1;
            }
            if !self.m.begin_separate() && !self.end_separate {
                confidence -= 1;
            }
        }
        if self.node.typ.is(Type::SEVERE) {
            confidence += 3;
        } else if self.node.typ.is(Type::MODERATE_OR_HIGHER)
            && (self.node.depth == 1 || self.node.typ.isnt(Type::EVASIVE & Type::SEVERE))
        {
            confidence += 2
        } else if self.node.typ.is(Type::MILD_OR_HIGHER)
            && (self.node.depth == 1
                || self.node.typ.isnt(Type::EVASIVE & Type::MODERATE_OR_HIGHER))
        {
            confidence += 1;
        };
        confidence -=
            (self.m.skipped() as u16 + self.m.spaces() as u16 + self.m.replacements() as u16 + 1)
                .ilog2() as i64;
        confidence -= (self.m.low_confidence_replacements() + 1).ilog2() as i64;
        if self.node.depth == 2 && self.m.low_confidence_replacements() > 0 {
            // h8
            confidence -= 2;
        }
        if self.node.typ.is(Type::EVASIVE & Type::SEVERE) {
            confidence -= 3;
        } else if self.node.typ.is(Type::EVASIVE & Type::MODERATE_OR_HIGHER) {
            confidence -= 2;
        } else if self.node.typ.is(Type::EVASIVE & Type::MILD) {
            confidence -= 1;
        }
        confidence
    }

    /// Returns whether committed.
    pub(crate) fn commit<I: Iterator<Item = char>>(
        &self,
        typ: &mut Type,
        spy: &mut BufferProxyIterator<I>,
        censor_threshold: Type,
        censor_first_character_threshold: Type,
        censor_replacement: char,
    ) -> bool {
        #[cfg(feature = "trace")]
        print!(
            "Committing {} with begin_separate={}, spaces={}, skipped={}, end_separate={}, depth={}, replacements={}, lcr={}, letters={}, numeric={}, contains_space={}: ",
            self.node.trace,
            self.m.begin_separate(),
            self.m.spaces(),
            self.m.skipped(),
            self.end_separate,
            self.node.depth,
            self.m.replacements(),
            self.m.low_confidence_replacements(),
            self.m.letters(),
            self.m.numeric(),
            self.node.contains_space
        );

        let confidence = self.confidence();

        if confidence <= 0 {
            #[cfg(feature = "trace")]
            println!("rejected with confidence {confidence}");
            return false;
        }
        #[cfg(feature = "trace")]
        println!("accepted with confidence {confidence}");

        /*
        let too_many_replacements = !(self.m.begin_separate()
            && (self.end_separate
                || (self.m.spaces() == 0
                    && self.node.depth > 2
                    && self.node.typ.is(Type::MODERATE_OR_HIGHER))))
            && self.node.depth > 1
            // In theory, prevents blahsex, but allows blahsexblah.
            && (!(self.end_separate || self.m.begin_separate()) || self.node.depth < 3 || self.m.spaces().max(self.m.skipped()).max(self.m.replacements()) > 0 || self.node.typ.isnt(Type::MODERATE_OR_HIGHER))
            && self.m.spaces().max(self.m.skipped()).max(self.m.replacements()) as usize + 4 > self.node.depth as usize;

        let low_confidence_replacements = self.m.low_confidence_replacements() > 0
            && (self.m.low_confidence_replacements() as usize
                > (self.end - self.m.start).saturating_sub(1) || self.m.low_confidence_replacements() as usize > (self.end - self.m.start).max(10) / 5 || self.node.depth < 3)
            && self.node.depth > 1;

        let low_confidence_short = self.m.replacements() >= self.node.depth
            && self.node.depth <= 3
            && !self.node.typ.is(Type::SEVERE);

        // Make it so "squirrels word" doesn't contain "s word"
        let low_confidence_special = self.node.contains_space && !self.m.begin_separate();

        if too_many_replacements
            || low_confidence_replacements
            || low_confidence_short
            || low_confidence_special
        {
            // Match isn't strong enough.
            #[cfg(feature = "trace")]
            println!(
                "(rejected: {} {} {} {})",
                too_many_replacements,
                low_confidence_replacements,
                low_confidence_short,
                low_confidence_special
            );
            return false;
        }
        */

        // Apply detection.
        *typ |= self.node.typ
            | if self.m.replacements() >= 2 || self.m.deletions() > 0 {
                Type::EVASIVE & Type::MILD
            } else {
                Type::NONE
            };

        // Decide whether to censor.
        if self.node.typ.is(censor_threshold) {
            // Decide whether to censor the first character.
            let offset =
                if self.node.typ.is(censor_first_character_threshold) || self.node.depth == 1 {
                    0
                } else {
                    1
                };
            spy.censor(self.m.start + offset..=self.end, censor_replacement);
        }

        true
    }
}

impl Match {
    /// The match with the given [`Match::key`], beginning at the first character, that has the
    /// highest [`PendingCommit::confidence`].
    pub(crate) fn most_confident(key: u32) -> Self {
        Self {
            key,
            last: '\0',
            start: 0,
            counters: Counters::INITIAL.with(Counters::NOT_LETTERS, 0),
        }
    }

    /// Matches with the same key are combined (see [`Match::combine`]). `node` is the index of
    /// the node in the trie, at most [`MAX_NODE_INDEX`], so the node fits.
    #[inline(always)]
    pub(crate) fn key(node: u32, begin_separate: bool) -> u32 {
        const _: () = assert!(MAX_NODE_INDEX <= u32::MAX >> 1);
        debug_assert!(node <= MAX_NODE_INDEX);
        (node << 1) | begin_separate as u32
    }

    /// The index of the node in the trie.
    #[inline(always)]
    pub(crate) fn node(&self) -> u32 {
        self.key >> 1
    }

    /// Whether the match was preceded by a separator.
    #[inline(always)]
    pub(crate) fn begin_separate(&self) -> bool {
        self.key & 1 != 0
    }
}

/// A set of in-flight matches, in which matches with the same [`Match::key`] are combined (see
/// [`Match::combine`]). The result doesn't depend on the order of insertion.
///
/// The matches are stored contiguously, alongside a small (therefore, fast to clear) hash table that
/// usually locates an existing match, or its absence, without searching.
///
/// Doesn't allocate until the first insertion.
pub(crate) struct MatchSet {
    matches: Vec<Match>,
    /// For each hash (see [`MatchSet::slot`]), [`EMPTY`] if no match has it, otherwise the index of
    /// the first match with it, or at most [`SEARCH`]. Later matches may have the same hash.
    slots: [u8; 128],
}

/// See [`MatchSet::slots`].
const EMPTY: u8 = u8::MAX;
/// See [`MatchSet::slots`].
const SEARCH: u8 = EMPTY - 1;

/// Capacity reserved upon allocation, enough for most inputs (the number of matches is
/// usually small, and bounded by [`MAX_MATCHES`] between characters, by default).
const INITIAL_CAPACITY: usize = 32;

impl Default for MatchSet {
    fn default() -> Self {
        Self {
            matches: Vec::new(),
            slots: [EMPTY; 128],
        }
    }
}

impl MatchSet {
    #[inline]
    pub(crate) fn len(&self) -> usize {
        self.matches.len()
    }

    #[inline(always)]
    pub(crate) fn clear(&mut self) {
        self.matches.clear();
        self.slots = [EMPTY; 128];
    }

    /// Clears the set, moving its previous contents to `matches`.
    #[inline(always)]
    pub(crate) fn take_into(&mut self, matches: &mut Vec<Match>) {
        std::mem::swap(&mut self.matches, matches);
        self.clear();
    }

    #[inline(always)]
    pub(crate) fn iter(&self) -> std::slice::Iter<'_, Match> {
        self.matches.iter()
    }

    /// The index of the element of [`MatchSet::slots`] for `key`.
    #[inline(always)]
    fn slot(key: u32) -> usize {
        ((key ^ (key >> 7)) % 128) as usize
    }

    /// Inserts the match, combining it with any existing one with the same key.
    #[inline(always)]
    pub(crate) fn insert(&mut self, m: Match, pos: usize) {
        let slot = &mut self.slots[Self::slot(m.key)];
        if *slot == EMPTY {
            *slot = self.matches.len().min(SEARCH as usize) as u8;
        } else {
            let first = *slot as usize;
            if let Some(existing) = self.matches[first..].iter_mut().find(|e| e.key == m.key) {
                *existing = existing.combine(&m, pos);
                return;
            }
        }
        if self.matches.capacity() == 0 {
            self.reserve();
        }
        self.matches.push(m);
    }

    /// Allocation is deferred so that inputs without any matches (e.g. empty strings) don't
    /// allocate.
    #[cold]
    fn reserve(&mut self) {
        self.matches.reserve_exact(INITIAL_CAPACITY);
    }

    /// Retains only the matches at the indices for which `keep` returns true. This tends to be
    /// unpredictable, so avoids branching on it.
    #[inline(always)]
    pub(crate) fn retain_indices(&mut self, keep: impl Fn(usize) -> bool) {
        let mut len = 0;
        for i in 0..self.matches.len() {
            self.matches[len] = self.matches[i];
            len += keep(i) as usize;
        }
        self.matches.truncate(len);
        // The indices changed, so search from the beginning.
        self.slots = [0; 128];
    }
}

impl std::ops::Index<usize> for MatchSet {
    type Output = Match;

    #[inline]
    fn index(&self, index: usize) -> &Match {
        &self.matches[index]
    }
}

#[cfg(test)]
mod tests {
    use super::Counters;

    #[test]
    fn increment() {
        for bits in 0..=u16::MAX {
            // A single bit corresponds to repetitions, which are 16 bits.
            let bits = bits & !Counters::bit(Counters::REPETITIONS + 1, true);
            let ones: [u8; 16] = std::array::from_fn(|lane| {
                (lane < Counters::REPETITIONS && bits & (1 << lane) != 0) as u8
            });
            assert_eq!(Counters::ones(bits), Counters(ones), "{bits:b}");
            assert_eq!(
                Counters::ZERO.increment(bits).repetitions(),
                (bits >> Counters::REPETITIONS) & 1
            );
        }
        let mut max = Counters([u8::MAX; 16]);
        assert_eq!(max.increment(!(1 << 15)), max);
        max.set_repetitions(255);
        assert_eq!(max.increment(1 << Counters::REPETITIONS).repetitions(), 256);
        for (a, b) in [(255, 256), (0x1FF, 0x200), (0xFF00, 0x00FF), (3, 3)] {
            let (mut x, mut y) = (max, max);
            x.set_repetitions(a);
            y.set_repetitions(b);
            assert_eq!(x.min(y).repetitions(), a.min(b));
            assert_eq!(y.min(x).repetitions(), a.min(b));
        }
    }

    /// Lane-wise operations match their scalar equivalents.
    #[test]
    fn lanes() {
        for a in 0..=u8::MAX {
            for b in 0..=u8::MAX {
                let (x, y) = (Counters([a; 16]), Counters([b; 16]));
                assert_eq!(x.saturating_add(y).0, [a.saturating_add(b); 16]);
                assert_eq!(x.saturating_sub(y).0, [a.saturating_sub(b); 16]);
                assert_eq!(x.min(y).0, [a.min(b); 16]);
            }
        }
    }
}
