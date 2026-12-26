//! A fast, conservative pre-pass that decides whether text can contain any profanity at all.
//!
//! Most text doesn't, and the full matching algorithm (see [`Censor`](crate::Censor)) spends most of
//! its time on details that turn out not to matter: how a potential match came about, and which
//! false positives would cancel it. The screen only tracks which words could be in progress.

use crate::mtch::{Match, PendingCommit, MIN_DELETION_DEPTH};
use crate::trie::{char_code, Trie, OTHER_CODE, ROOT};
use crate::{Map, Type};
use std::collections::VecDeque;

/// Longer text isn't screened, since it is more likely to contain something that resembles
/// profanity, and must be buffered.
pub(crate) const MAX_SCREENED: usize = 256;

/// Maximum number of words in progress, beyond which the screen gives up. It isn't worthwhile
/// for text that can be interpreted in so many ways (e.g. long runs of digits or punctuation).
const MAX_ENTRIES: usize = 32;

/// Maximum average number of words in progress (after some leeway), beyond which the screen gives up,
/// to bound the time that is wasted if it doesn't succeed.
const MAX_AVERAGE_ENTRIES: usize = 6;
const ENTRIES_LEEWAY: usize = 64;

/// The conditions under which a match may be confident enough (see [`PendingCommit::confidence`]) to
/// matter. Confidence depends on the logarithm of the span (the number of characters from the first
/// to the last, exclusive), so for each combination of whether the match was preceded and followed by
/// a separator, there are 4 bits that store the logarithm of the least sufficient span.
#[derive(Copy, Clone, Debug)]
struct MinSpans(u16);

impl MinSpans {
    /// Exceeds the logarithm of any span.
    const NEVER_LOG: u16 = 0b1111;
    const NEVER: Self = Self(u16::MAX);

    const fn shift(begin_separate: bool, end_separate: bool) -> u32 {
        4 * (begin_separate as u32 + 2 * end_separate as u32)
    }

    /// `f(begin_separate, end_separate, span)` returns whether the span is sufficient.
    fn new(f: impl Fn(bool, bool, usize) -> bool) -> Self {
        let mut ret = 0;
        for begin_separate in [false, true] {
            for end_separate in [false, true] {
                let log = (0..=MAX_SCREENED.ilog2() as u16)
                    .find(|&log| f(begin_separate, end_separate, 1 << log))
                    .unwrap_or(Self::NEVER_LOG);
                ret |= log << Self::shift(begin_separate, end_separate);
            }
        }
        Self(ret)
    }

    /// Whether `span` is sufficient.
    #[inline(always)]
    fn contains(self, begin_separate: bool, end_separate: bool, span: u32) -> bool {
        const _: () = assert!(MAX_SCREENED.ilog2() < MinSpans::NEVER_LOG as u32);
        let log = self.0 >> Self::shift(begin_separate, end_separate) & 0b1111;
        // A span of zero is equivalent to one.
        (span | 1) >> log != 0
    }

    /// Whether either is sufficient.
    fn or(self, other: Self) -> Self {
        let mut ret = 0;
        for shift in [0, 4, 8, 12] {
            let log = |spans: Self| spans.0 >> shift & 0b1111;
            ret |= log(self).min(log(other)) << shift;
        }
        Self(ret)
    }
}

/// An alternate representation of the profanity and safe words (not false positives) of a [`Trie`],
/// and of each way a character may be missing from them (see
/// [`Match::deletions`](crate::mtch::Match::deletions)).
#[derive(Clone, Debug)]
pub(crate) struct Screen {
    /// The root is the first. The index of any other is [`Node::base`] of its parent plus the
    /// [`char_code`] of the character leading to it, unless that is [`OTHER_CODE`]. In between are
    /// nodes that belong to other parents, or are unused.
    nodes: Vec<Node>,
    /// Index of each child whose character has [`OTHER_CODE`], by the index of its parent and the
    /// character.
    other_children: Map<(u32, char), u32>,
}

#[derive(Copy, Clone, Debug)]
#[repr(align(16))]
struct Node {
    /// Union of the [`char_mask`](crate::trie::char_mask) of each child.
    child_mask: u64,
    /// See [`Screen::nodes`].
    base: u32,
    /// The [`char_code`] of the character leading to the node.
    last_code: u8,
    /// When a match ending at the node may matter.
    min_spans: MinSpans,
    /// Whether the node is a safe word.
    safe: bool,
}

const _: () = assert!(std::mem::size_of::<Node>() == 16);

impl Node {
    const UNUSED: Self = Self {
        child_mask: 0,
        base: 0,
        last_code: OTHER_CODE,
        min_spans: MinSpans::NEVER,
        safe: false,
    };
}

/// A set of indices of nodes.
#[derive(Default)]
struct Used(Vec<u64>);

impl Used {
    fn insert(&mut self, index: usize) {
        let i = index / 64;
        if i >= self.0.len() {
            self.0.resize(i + 1, 0);
        }
        self.0[i] |= 1 << (index % 64);
    }

    /// Bit `i` is whether the set contains `start + i`.
    fn window(&self, start: usize) -> u64 {
        let get = |i: usize| self.0.get(i).copied().unwrap_or(0) as u128;
        ((get(start / 64) | get(start / 64 + 1) << 64) >> (start % 64)) as u64
    }
}

/// A word in progress.
#[derive(Copy, Clone)]
struct Entry {
    /// Index of the node, and whether the word was preceded by a separator (see [`Match::key`]).
    key: u32,
    /// Index of the first character.
    start: u32,
    /// Union of the [`char_mask`](crate::trie::char_mask) of the last character of the node, and
    /// each possible value of [`Match::last`].
    last_mask: u64,
}

/// How the next character affects words in progress.
#[derive(Copy, Clone, Debug)]
pub(crate) struct Step {
    /// Union of the [`char_mask`](crate::trie::char_mask) of each interpretation of the character.
    pub mask: u64,
    /// Whether words may continue after the character, regardless of its interpretations.
    pub skippable: bool,
    /// Whether words are separated by the character.
    pub separates: bool,
}

/// State of screening text.
pub(crate) struct Screening {
    /// Words in progress, and scratch space, which alternate (which is faster than swapping them).
    entries: [[Entry; MAX_ENTRIES + 1]; 2],
    /// How many of the current entries are in use.
    len: usize,
    /// Which of `entries` is current.
    current: bool,
    /// Sum of `len` over all characters.
    total_entries: usize,
}

impl Default for Screening {
    fn default() -> Self {
        const UNUSED: Entry = Entry {
            key: 0,
            start: 0,
            last_mask: 0,
        };
        Self {
            entries: [[UNUSED; MAX_ENTRIES + 1]; 2],
            len: 0,
            current: false,
            total_entries: 0,
        }
    }
}

/// The text may contain profanity.
pub(crate) struct Suspicious;

impl Screen {
    /// `trie` must not be modified afterwards.
    pub(crate) fn new(trie: &Trie) -> Self {
        /// Characters such that comparing words groups them by their first character, then their
        /// second, etc.
        type Word = [(u8, char)];

        struct Entry {
            /// Range of `chars`.
            start: usize,
            end: usize,
            min_spans: MinSpans,
            safe: bool,
        }

        let mut chars = Vec::<(u8, char)>::new();
        let mut entries = Vec::new();
        trie.for_each_word(|word, index| {
            let node = trie.node(index);
            let safe = node.typ.is(Type::SAFE);
            if !(safe || node.typ.is(Type::ANY)) {
                return;
            }
            let mut insert = |word: &mut dyn Iterator<Item = char>, min_spans, safe| {
                let start = chars.len();
                chars.extend(word.map(|c| (char_code(c), c)));
                entries.push(Entry {
                    start,
                    end: chars.len(),
                    min_spans,
                    safe,
                });
            };
            let min_spans = MinSpans::new(|begin_separate, end_separate, span| {
                let m = Match::most_confident(Match::key(index, begin_separate));
                let mut pending = PendingCommit::new(m, node, span);
                pending.end_separate = end_separate;
                node.typ.is(Type::ANY) && pending.confidence() > 0
            });
            insert(&mut word.iter().copied(), min_spans, safe);
            if node.is_deletable_word() {
                // Matches missing a character must be surrounded by separators.
                let deletion_min_spans = MinSpans::new(|begin_separate, end_separate, span| {
                    begin_separate
                        && end_separate
                        && min_spans.contains(begin_separate, end_separate, span as u32)
                });
                for missing in MIN_DELETION_DEPTH as usize..word.len() {
                    insert(
                        &mut word[..missing].iter().chain(&word[missing + 1..]).copied(),
                        deletion_min_spans,
                        false,
                    );
                }
            }
        });
        let word = |entry: &Entry| -> &Word { &chars[entry.start..entry.end] };
        entries.sort_unstable_by(|a, b| word(a).cmp(word(b)));

        // Lay out the nodes, in breadth-first order, such that children don't overlap. The root can't
        // be a child, so its index is reserved.
        let mut nodes = vec![Node::UNUSED];
        let mut used = Used::default();
        used.insert(ROOT as usize);
        let mut other_children = Map::default();
        // Where to begin looking for unused nodes.
        let mut unused = 1;
        // The index of each node, the words that begin with the characters leading to it, how many
        // characters that is, and the code of the last.
        let mut queue = VecDeque::from([(ROOT as usize, entries.as_slice(), 0, OTHER_CODE)]);
        while let Some((index, entries, depth, last_code)) = queue.pop_front() {
            // Words that end at the node are shorter than, thus sorted before, the rest.
            let (ended, entries) =
                entries.split_at(entries.partition_point(|entry| word(entry).len() == depth));
            let children = || entries.chunk_by(|a, b| word(a)[depth] == word(b)[depth]);

            while used.window(unused) & 1 != 0 {
                unused += 1;
            }
            let child_mask =
                children().fold(0u64, |mask, entries| mask | 1 << word(&entries[0])[depth].0);
            let codes = child_mask & !(1 << OTHER_CODE);
            let base = if codes == 0 {
                0
            } else {
                (unused.saturating_sub(codes.trailing_zeros() as usize)..)
                    .find(|&base| used.window(base) & codes == 0)
                    .unwrap()
            };
            nodes[index] = Node {
                child_mask,
                base: u32::try_from(base).expect("too many nodes"),
                last_code,
                min_spans: ended
                    .iter()
                    .fold(MinSpans::NEVER, |ret, entry| ret.or(entry.min_spans)),
                safe: ended.iter().any(|entry| entry.safe),
            };
            for entries in children() {
                let (code, c) = word(&entries[0])[depth];
                let child_index = if code == OTHER_CODE {
                    let child_index = nodes.len();
                    other_children.insert((index as u32, c), child_index as u32);
                    child_index
                } else {
                    base + code as usize
                };
                if child_index >= nodes.len() {
                    nodes.resize(child_index + 1, Node::UNUSED);
                }
                used.insert(child_index);
                queue.push_back((child_index, entries, depth + 1, code));
            }
        }
        // Must fit in `Match::key`.
        assert!(nodes.len() <= u32::MAX as usize >> 1);
        Self {
            nodes,
            other_children,
        }
    }
}

impl Screen {
    /// Continues `entry` at the node at `index`, which is a child of its node, as of position `pos`,
    /// if it will survive the `next` character. `entries` are the `len` entries so far (among which
    /// it may have to be combined with another, if `may_collide`). Sets `safe` if the word is safe.
    ///
    /// Returns the new number of entries.
    #[inline(always)]
    #[allow(clippy::too_many_arguments)]
    fn advance(
        &self,
        entry: &Entry,
        index: u32,
        next: Step,
        pos: u32,
        entries: &mut [Entry; MAX_ENTRIES + 1],
        len: usize,
        may_collide: bool,
        safe: &mut bool,
        is_harmless: &mut impl FnMut(u32) -> bool,
    ) -> Result<usize, Suspicious> {
        let node = &self.nodes[index as usize];
        let begin_separate = entry.key & 1;
        let span = pos - entry.start;
        if node
            .min_spans
            .contains(begin_separate != 0, next.separates, span)
            && !is_harmless(entry.start)
        {
            return Err(Suspicious);
        }
        *safe |= node.safe & (entry.start == 0);
        let last_mask = 1 << node.last_code;
        let survives = next.skippable | (next.mask & (node.child_mask | last_mask) != 0);
        let new = Entry {
            key: index << 1 | begin_separate,
            start: entry.start,
            last_mask,
        };
        // Otherwise, words are never at the same node, since each node has one parent.
        if may_collide && survives {
            if let Some(existing) = entries[..len].iter_mut().find(|e| e.key == new.key) {
                existing.start = existing.start.min(new.start);
                existing.last_mask |= new.last_mask;
                return Ok(len);
            }
        }
        entries[len] = new;
        let len = len + survives as usize;
        if len > MAX_ENTRIES {
            return Err(Suspicious);
        }
        Ok(len)
    }
}

impl Screening {
    /// Processes the character at position `pos`. `seed` is whether a word may begin at the
    /// character and, if so, whether it is preceded by a separator. `next` is what follows.
    ///
    /// `interpretations` returns the interpretations of the character that have [`OTHER_CODE`]
    /// (possibly among others).
    ///
    /// `is_harmless` returns whether profanity that begins at the given position (or later) and ends
    /// at the character would certainly be a false positive.
    ///
    /// Returns whether everything until now may be a safe word.
    #[inline(always)]
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn step<C: Iterator<Item = char>>(
        &mut self,
        screen: &Screen,
        step: Step,
        next: Step,
        seed: Option<bool>,
        pos: u32,
        interpretations: impl Fn() -> C,
        mut is_harmless: impl FnMut(u32) -> bool,
    ) -> Result<bool, Suspicious> {
        let [a, b] = &mut self.entries;
        let (entries, next_entries) = if self.current { (b, a) } else { (a, b) };
        self.current = !self.current;
        let mut entries_len = self.len;

        // Only words that will survive the next character need to be tracked. It is hard to predict
        // which will, so avoid branching on it: always write the entry, but only sometimes keep it.
        // The last element is never kept.
        let mut len = 0;

        // Stay at the same node.
        //
        // Whether a word stayed at a node that another may advance to.
        let mut may_collide = false;
        for entry in &entries[..entries_len] {
            let collides = step.mask & entry.last_mask != 0;
            if !(step.skippable || collides) {
                continue;
            }
            let node = &screen.nodes[(entry.key >> 1) as usize];
            let last_mask = step.mask | 1 << node.last_code;
            let survives = next.skippable | (next.mask & (node.child_mask | last_mask) != 0);
            may_collide |= collides & survives;
            next_entries[len] = Entry {
                last_mask,
                ..*entry
            };
            len += survives as usize;
        }

        // Continue words, including the one that may begin here, with each interpretation of the
        // character.
        if let Some(begin_separate) = seed {
            entries[entries_len] = Entry {
                key: Match::key(ROOT, begin_separate),
                start: pos,
                last_mask: 0,
            };
            entries_len += 1;
        }
        let mut safe = false;
        for entry in &entries[..entries_len] {
            let node = &screen.nodes[(entry.key >> 1) as usize];
            let mut children = node.child_mask & step.mask;
            while children != 0 {
                let code = children.trailing_zeros();
                children &= children - 1;
                if code == OTHER_CODE as u32 {
                    // Rare, so avoid complicating the below.
                    for c in interpretations().filter(|&c| char_code(c) == OTHER_CODE) {
                        if let Some(&index) = screen.other_children.get(&(entry.key >> 1, c)) {
                            len = screen.advance(
                                entry,
                                index,
                                next,
                                pos,
                                next_entries,
                                len,
                                may_collide,
                                &mut safe,
                                &mut is_harmless,
                            )?;
                        }
                    }
                } else {
                    len = screen.advance(
                        entry,
                        node.base + code,
                        next,
                        pos,
                        next_entries,
                        len,
                        may_collide,
                        &mut safe,
                        &mut is_harmless,
                    )?;
                }
            }
        }
        self.len = len;
        self.total_entries += len;
        if self.total_entries > ENTRIES_LEEWAY + MAX_AVERAGE_ENTRIES * pos as usize {
            return Err(Suspicious);
        }
        Ok(safe)
    }
}

#[cfg(test)]
mod tests {
    use super::{MinSpans, Used, MAX_SCREENED};

    #[test]
    fn min_spans() {
        let all = |f: &dyn Fn(bool, bool, u32)| {
            for (begin, end) in [(false, false), (false, true), (true, false), (true, true)] {
                for span in 0..MAX_SCREENED as u32 {
                    f(begin, end, span);
                }
            }
        };
        // Must depend only on the logarithm of the span.
        let a = |begin: bool, end: bool, span: usize| span >= 16 || (begin && !end);
        let b = |_: bool, end: bool, span: usize| end && span >= 4;
        let (min_a, min_b) = (MinSpans::new(a), MinSpans::new(b));
        all(&|begin, end, span| {
            let (a, b) = (a(begin, end, span as usize), b(begin, end, span as usize));
            assert_eq!(min_a.contains(begin, end, span), a);
            assert_eq!(min_b.contains(begin, end, span), b);
            assert_eq!(min_a.or(min_b).contains(begin, end, span), a || b);
            assert!(!MinSpans::NEVER.contains(begin, end, span));
        });
    }

    #[test]
    fn used() {
        let mut used = Used::default();
        assert_eq!(used.window(1000), 0);
        used.insert(3);
        used.insert(64);
        used.insert(130);
        assert_eq!(used.window(0), 1 << 3);
        assert_eq!(used.window(3), 1 | 1 << 61);
        assert_eq!(used.window(100), 1 << 30);
    }
}
