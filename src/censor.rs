use crate::banned::{Banned, BANNED};
use crate::buffer_proxy_iterator::BufferProxyIterator;
use crate::mtch::*;
use crate::replacements::REPLACEMENTS;
use crate::trie::*;
use crate::{is_whitespace, Replacements, Type};
use arrayvec::{ArrayString, ArrayVec};
use std::collections::VecDeque;
use std::iter::Peekable;
use std::mem;
use std::ops::Deref;
use std::ops::RangeInclusive;
use std::str::Chars;
use unicode_normalization::UnicodeNormalization;

/// Censor is a flexible profanity filter that can analyze and/or censor arbitrary text.
///
/// You can also make use of `Censor` via traits `CensorStr` and `CensorIter`, which allow inline
/// checking and censoring of `&str` and `Iterator<Item = char>` respectively.
pub struct Censor<I: Iterator<Item = char>> {
    /// A buffer of the input that stores unconfirmed characters (may need to censor before flushing).
    /// This is so the censored output is unaffected by the subsequent iterator machinery.
    buffer: BufferProxyIterator<Normalizer<I>>,
    options: Options,
    inline: InlineState,
    allocated: AllocatedState,
    /// Initial capacity, in bytes, of the output of [`Censor::censor`]. Only set when the length
    /// of the input is known (see [`Censor::from_str`]), never from [`Iterator::size_hint`],
    /// which an untrusted iterator could exaggerate to cause a huge allocation.
    output_capacity: usize,
}

struct Options {
    trie: &'static Trie,
    replacements: &'static Replacements,
    //banned: &'static Banned,
    ignore_false_positives: bool,
    ignore_self_censoring: bool,
    censor_first_character_threshold: Type,
    //preserve_accents: bool,
    censor_replacement: char,
    censor_threshold: Type,
}

impl Default for Options {
    fn default() -> Self {
        Self {
            trie: &*TRIE,
            replacements: &*REPLACEMENTS,
            //banned: &*BANNED,
            ignore_false_positives: false,
            ignore_self_censoring: false,
            censor_first_character_threshold: Type::OFFENSIVE & Type::SEVERE,
            //preserve_accents: false,
            censor_replacement: '*',
            censor_threshold: Default::default(),
        }
    }
}

struct InlineState {
    /// Whether the last character can be considered a separator.
    separate: bool,
    /// The last position matched against.
    last_pos: usize,
    /// An accumulation of the different types of inappropriateness.
    typ: Type,
    /// Counters (mainly for spam detection).
    uppercase: u8,
    repetitions: u8,
    last: Option<char>,
    /// Properties of `last`.
    last_props: Option<CharProps>,
    /// Recently computed properties of non-ASCII characters (see [`CharPropsCache`]).
    props_cache: CharPropsCache,
    gibberish: u8,
    replacements: u8,
    /// How many instances of censor replacement in the raw text?
    self_censoring: u8,
    /// Whether a word was partially replaced by censor characters (e.g. "fu**" or "****ing").
    self_censored_word: bool,
    /// Length of the current run of censor characters (e.g. "**").
    censor_run: u8,
    /// Whether the current run of censor characters directly follows a letter (e.g. "fu**").
    censor_run_after_letter: bool,
    /// The character before the current censor run.
    censor_run_after: char,
    /// Whether the current run of censor characters contains a '#' (e.g. "C##").
    censor_run_hash: bool,
    /// Whether the current word (delimited by whitespace) contains any letters yet.
    word_letters: bool,
    /// Number of letters in the current word (delimited by whitespace), saturating.
    word_letter_count: u8,
    /// Whether the current word (delimited by whitespace or ideographs) contains a digit or a
    /// math or code symbol (e.g. the '2' in "x**2").
    word_other: bool,
    /// Whether the current word (delimited by whitespace) is a single uppercase letter, so far
    /// (e.g. the 'C' in "C##", which is a name, like "C#").
    word_single_uppercase: bool,
    /// After this many more letters in the current word, it is self-censored (e.g. "f**ing", as
    /// opposed to "x**y"), if nonzero.
    self_censored_after_letters: u8,
    /// Length of the last run of (non-'#') censor characters that began a word, followed by a
    /// letter (e.g. 2 for "**bold" or 3 for "***bold"), if not yet closed by a run of the same
    /// length (e.g. "text**"), as in markdown. Otherwise, zero.
    markdown_open: u8,
    /// Whether the run counted by [`InlineState::markdown_open`] partially replaces a word (e.g.
    /// "****ing") unless it is closed (e.g. "***bold***").
    markdown_open_censors: bool,
    /// Whether the current word (delimited by whitespace) begins with a censor character.
    word_begins_censored: bool,
    /// Whether the current word (delimited by whitespace) is a mention (e.g. "@name"), which may
    /// contain a name that was already censored (e.g. "@b****").
    word_is_mention: bool,
    /// Number of '(' not yet closed by a ')'.
    open_parentheses: u8,
    /// Positions of the outermost (up to [`MAX_OPEN_PARENTHESIS_POSITIONS`]) '(' not yet closed
    /// by a ')'. Deeper nesting is counted by `open_parentheses` but its positions are unknown.
    open_parenthesis_pos: ArrayVec<usize, MAX_OPEN_PARENTHESIS_POSITIONS>,
    /// Is the input completely safe.
    safe: bool,
    #[cfg(any(feature = "find_false_positives", feature = "trace"))]
    match_ptrs: usize,
    #[cfg(any(feature = "find_false_positives", feature = "trace"))]
    total_matches: usize,
    #[cfg(any(feature = "find_false_positives", feature = "trace"))]
    total_match_characters: usize,
    /// Whether the last character was an apostrophe directly following a letter (e.g. "it's").
    apostrophe_in_word: bool,
    /// Whether the last character was a digit, or punctuation directly following a digit (e.g.
    /// "555-" or "1,"), such that a subsequent digit would continue the same number.
    in_number: bool,
    /// Whether already appended a space at the end.
    space_appended: bool,
    /// Whether all processing of characters has completed.
    done: bool,
}

impl Default for InlineState {
    fn default() -> Self {
        Self {
            // The beginning of the sequence is a separator.
            separate: true,
            // Nothing was detected yet.
            typ: Type::NONE,
            uppercase: 0,
            repetitions: 0,
            last: None,
            last_props: None,
            props_cache: Default::default(),
            gibberish: 0,
            replacements: 0,
            self_censoring: 0,
            self_censored_word: false,
            censor_run: 0,
            censor_run_after_letter: false,
            censor_run_after: ' ',
            censor_run_hash: false,
            word_letters: false,
            word_letter_count: 0,
            word_other: false,
            word_single_uppercase: false,
            self_censored_after_letters: 0,
            markdown_open: 0,
            markdown_open_censors: false,
            word_begins_censored: false,
            word_is_mention: false,
            open_parentheses: 0,
            open_parenthesis_pos: ArrayVec::new(),
            safe: false,
            apostrophe_in_word: false,
            in_number: false,
            space_appended: false,
            done: false,
            last_pos: usize::MAX,
            #[cfg(any(feature = "find_false_positives", feature = "trace"))]
            match_ptrs: 0,
            #[cfg(any(feature = "find_false_positives", feature = "trace"))]
            total_matches: 0,
            #[cfg(any(feature = "find_false_positives", feature = "trace"))]
            total_match_characters: 0,
        }
    }
}

struct AllocatedState {
    /// Where potential matches are kept between calls to Self::next.
    matches: MatchSet,
    /// Where potential matches are temporarily shuffled. Only allocate this once.
    matches_tmp: MatchSet,
    /// Where matches are kept after they are complete but may be cancelled due to false positives.
    pending_commit: Vec<PendingCommit>,
    /// Scratch space for evicting matches.
    evict_tmp: Vec<(u64, u64, u32)>,
    /// Matches that may advance as though a character of the pattern were missing from the input
    /// (see [`Match::deletions`]), which is done after (and outside of) the main loop over matches,
    /// to keep it fast.
    deletion_tmp: Vec<Match>,
    /// Like [`AllocatedState::deletion_tmp`], but for matches that may complete as though the last
    /// character of the pattern were missing from the input (e.g. "dumbas").
    end_deletion_tmp: Vec<Match>,
    #[cfg(feature = "trace_full")]
    detections: crate::Map<String, usize>,
}

impl Default for AllocatedState {
    fn default() -> Self {
        Self {
            matches: MatchSet::default(),
            matches_tmp: MatchSet::default(),
            pending_commit: Vec::new(),
            evict_tmp: Vec::new(),
            deletion_tmp: Vec::new(),
            end_deletion_tmp: Vec::new(),
            #[cfg(feature = "trace_full")]
            detections: Default::default(),
        }
    }
}

impl AllocatedState {
    fn clear(&mut self) {
        let Self {
            matches,
            matches_tmp,
            pending_commit,
            evict_tmp,
            deletion_tmp,
            end_deletion_tmp,
            #[cfg(feature = "trace_full")]
            detections,
        } = self;
        matches.clear();
        matches_tmp.clear();
        pending_commit.clear();
        evict_tmp.clear();
        deletion_tmp.clear();
        end_deletion_tmp.clear();
        #[cfg(feature = "trace_full")]
        detections.clear();
    }
}

impl<'a> Censor<Chars<'a>> {
    /// Creates a `Censor` from a `&str`, ready to censor or analyze it.
    pub fn from_str(s: &'a str) -> Self {
        let mut censor = Self::new(s.chars());
        // The output is usually the same length as the input.
        censor.output_capacity = s.len();
        censor
    }
}

impl<I: Iterator<Item = char>> Censor<I> {
    /// Allocates a new `Censor` for analyzing and/or censoring text.
    pub fn new(text: I) -> Self {
        Self {
            buffer: Self::buffer_from(text),
            options: Default::default(),
            inline: Default::default(),
            allocated: Default::default(),
            output_capacity: 0,
        }
    }

    fn buffer_from(text: I) -> BufferProxyIterator<Normalizer<I>> {
        BufferProxyIterator::new(Normalizer::new(text))
    }

    /// Resets the `Censor` with new text. Does not change any configured options.
    /// This avoids reallocation of internal buffers on the heap.
    pub fn reset(&mut self, text: I) {
        self.inline = Default::default();
        self.allocated.clear();
        self.buffer = Self::buffer_from(text);
        self.output_capacity = 0;
    }

    /// Replaces the trie containing profanity, false positives, and safe words.
    ///
    /// # Panics
    ///
    /// If called after any processing (except if reset is called in between), since in-progress
    /// matches refer to nodes of the previous trie.
    pub fn with_trie(&mut self, trie: &'static Trie) -> &mut Self {
        assert!(
            self.buffer.index().is_none(),
            "with_trie must be called before any processing"
        );
        self.options.trie = trie;
        self
    }

    /// Replaces the set of character replacements.
    pub fn with_replacements(&mut self, replacements: &'static Replacements) -> &mut Self {
        self.options.replacements = replacements;
        self
    }

    /// Selects a threshold to apply while censoring. Only words that meet or exceed the threshold
    /// are censored.
    ///
    /// At present, [`Type::SPAM`] cannot be censored.
    ///
    /// The default is [`Type::INAPPROPRIATE`].
    pub fn with_censor_threshold(&mut self, censor_threshold: Type) -> &mut Self {
        self.options.censor_threshold = censor_threshold;
        self
    }

    /// Censor words like "sh*t" in "push it," which heavily increases false positives, but
    /// slightly decreases false negatives.
    ///
    /// The default is `false`.
    pub fn with_ignore_false_positives(&mut self, ignore_false_positives: bool) -> &mut Self {
        self.options.ignore_false_positives = ignore_false_positives;
        self
    }

    /// Do not count instances of censor replacement in the input text as possible profanity.
    ///
    /// If `false`, the input `"****"` will be assumed to be profane since if censor replacement is
    /// set to `'*'`. This can help in cases like `"mother******"` where, if the user hadn't self
    /// censored, the censored version would have been `"m***********"`.
    ///
    /// At present, only affects analysis and not censoring.
    ///
    /// The default is `false`.
    pub fn with_ignore_self_censoring(&mut self, ignore_self_censoring: bool) -> &mut Self {
        self.options.ignore_self_censoring = ignore_self_censoring;
        self
    }

    /// Censor all characters e.g. "xxxx," instead of all but the first e.g. "fxxx," if the word
    /// meets this threshold.
    ///
    /// The default is `false`.
    pub fn with_censor_first_character_threshold(
        &mut self,
        censor_first_character_threshold: Type,
    ) -> &mut Self {
        self.options.censor_first_character_threshold = censor_first_character_threshold;
        self
    }

    /*
    /// Preserve diacritics/accents, at the cost of detecting accented words such as f̸̪͇͘ų̷̖̽c̸͙̎̚k̶͚̗͛.
    ///
    /// The default is false.
    pub fn with_preserve_accents(&mut self, preserve_accents: bool) {
        self.options.preserve_accents = preserve_accents;
    }
     */

    /// Sets the character used to censor detected words.
    ///
    /// The default is `'*'`.
    pub fn with_censor_replacement(&mut self, censor_replacement: char) -> &mut Self {
        self.options.censor_replacement = censor_replacement;
        self
    }

    /// Useful for processing sub-slices of profanity.
    #[cfg(feature = "find_false_positives")]
    pub fn with_separate(&mut self, separate: bool) -> &mut Self {
        self.inline.separate = separate;
        self
    }

    /// Produces a censored string. If called, it must be the first form of processing. It
    /// entirely consumes and censors the input characters.
    ///
    /// # Unfortunate Side Effects
    ///
    /// All diacritical marks (accents) are removed by the current implementation. This is subject
    /// to change, as a better implementation would make this optional.
    ///
    /// # Panics
    ///
    /// If called after analyze or a previous call to censor (except if reset is called in between).
    pub fn censor(&mut self) -> String {
        assert!(
            !self.buffer.index().is_some(),
            "censor must be called before any other form of processing"
        );
        let mut output = String::with_capacity(self.output_capacity);
        output.extend(self);
        output
    }

    /// Fully analyzes a the input characters, to determine the type of inappropriateness present, if any.
    ///
    /// The return value can be introspected with `Type::is`.
    pub fn analyze(&mut self) -> Type {
        self.ensure_done();
        self.analysis()
    }

    /// Equivalent to `censor` and `analyze`, but in one pass through the input.
    pub fn censor_and_analyze(&mut self) -> (String, Type) {
        // It is important that censor is called first, so that the input is processed.
        let censored = self.censor();
        // After that, analysis is ready to call.
        (censored, self.analysis())
    }

    /// Converts internal weights to a `Type`.
    fn analysis(&self) -> Type {
        self.inline.typ | self.safe_self_censoring_and_spam_detection()
    }

    #[cfg(any(feature = "find_false_positives", feature = "trace"))]
    pub fn match_ptrs(&self) -> usize {
        self.inline.match_ptrs
    }

    #[cfg(any(feature = "find_false_positives", feature = "trace"))]
    pub fn total_matches(&self) -> usize {
        self.inline.total_matches
    }

    #[cfg(any(feature = "find_false_positives", feature = "trace"))]
    pub fn total_match_characters(&self) -> usize {
        self.inline.total_match_characters
    }

    #[cfg(feature = "trace_full")]
    pub fn detections(&self) -> &crate::Map<String, usize> {
        &self.allocated.detections
    }

    /// Queues a completed match for committing, unless a verbatim match of a superseding word (see
    /// [`PendingCommit::supersedes`]) already covers it. Likewise, drops queued matches that the new
    /// match supersedes.
    ///
    /// A superseded match ends no later than the match superseding it, but starts no earlier, so
    /// it cannot have been committed yet (an in-flight prefix of the superseding match keeps it
    /// pending). Only the last [`MAX_SUPERSEDE_SCAN`] pending commits (sorted by end) are scanned.
    fn push_pending_commit(pending_commit: &mut Vec<PendingCommit>, pending: PendingCommit) {
        let scan_start = pending_commit.len().saturating_sub(MAX_SUPERSEDE_SCAN);
        if pending_commit[scan_start..]
            .iter()
            .any(|existing| existing.supersedes(&pending))
        {
            #[cfg(feature = "trace")]
            println!("Superseded {}", pending.node.trace);
            return;
        }
        let mut i = scan_start;
        while i < pending_commit.len() {
            if pending.supersedes(&pending_commit[i]) {
                #[cfg(feature = "trace")]
                println!("Superseded {}", pending_commit[i].node.trace);
                pending_commit.remove(i);
            } else {
                i += 1;
            }
        }
        pending_commit.push(pending);
    }

    /// Handles [`AllocatedState::deletion_tmp`] and [`AllocatedState::end_deletion_tmp`], as of
    /// position `pos`. Matches with deletions are never false positives or safe words.
    #[cold]
    #[inline(never)]
    fn advance_deletions(
        allocated: &mut AllocatedState,
        trie: &'static Trie,
        candidates: &[Candidate],
        advances: &[Transition],
        pos: usize,
    ) {
        let eligible =
            |m: &Match| m.deletions() < MAX_DELETIONS && m.begin_separate() && m.is_verbatim();
        let with_deletion = |m: Match, key: u32| Match {
            key,
            counters: m
                .counters
                .increment(Counters::bit(Counters::DELETIONS, true)),
            ..m
        };

        // Advance to each grandchild for each (verbatim) candidate, as though the child's
        // character were missing from the input.
        // Taken, so that the rest of `allocated` may be modified (and restored to reuse its
        // allocation).
        let mut deletion_tmp = mem::take(&mut allocated.deletion_tmp);
        for m in deletion_tmp.drain(..) {
            if !eligible(&m) {
                continue;
            }
            let node = trie.node(m.node());
            for (candidate, advance) in candidates.iter().zip(advances) {
                if candidate.next_replacement {
                    continue;
                }
                for (_, child) in trie.children(node) {
                    let Some((next_index, next)) = trie.child(child, candidate.c) else {
                        continue;
                    };
                    if !next.deletable {
                        continue;
                    }
                    let next_m = with_deletion(
                        Match {
                            counters: m.counters.apply(advance),
                            last: candidate.c,
                            ..m
                        },
                        Match::key(next_index, true),
                    );
                    if next.is_deletable_word() {
                        Self::push_pending_commit(
                            &mut allocated.pending_commit,
                            PendingCommit::new(next_m, next, pos),
                        );
                    }
                    if next_m.is_viable(next, pos) {
                        allocated.matches.insert(next_m, pos);
                    }
                }
            }
        }
        allocated.deletion_tmp = deletion_tmp;

        // Complete each deletable child word, as though its character were missing from the
        // input (which must end here, see `PendingCommit::confidence`).
        let mut end_deletion_tmp = mem::take(&mut allocated.end_deletion_tmp);
        for m in end_deletion_tmp.drain(..) {
            if !eligible(&m) {
                continue;
            }
            for (word_index, word) in trie.children(trie.node(m.node())) {
                if word.is_deletable_word() {
                    Self::push_pending_commit(
                        &mut allocated.pending_commit,
                        PendingCommit::new(
                            with_deletion(m, Match::key(word_index, true)),
                            word,
                            pos,
                        ),
                    );
                }
            }
        }
        allocated.end_deletion_tmp = end_deletion_tmp;
    }

    /// Decides whether the run of (at least two) censor characters that `next` ends partially
    /// replaces a word (e.g. "fu**", "f**k", or "N****r"), as opposed to markdown (e.g.
    /// "**bold**"), math (e.g. "x**2"), or names (e.g. "C##").
    fn end_censor_run(&mut self, next: char, next_props: CharProps) {
        let inline = &mut self.inline;
        if next_props.alphabetic {
            if inline.word_begins_censored && !inline.word_letters && !inline.censor_run_hash {
                // e.g. "**bold", "***bold", or "****ing", the last of which censors unless closed.
                // ('#' isn't markdown bold, but begins headings or hashtags, e.g. "###Heading".)
                inline.self_censored_word |= inline.markdown_open_censors;
                inline.markdown_open = inline.censor_run;
                inline.markdown_open_censors = inline.censor_run >= 3;
            } else if inline.word_begins_censored
                && !inline.word_letters
                && inline.censor_run >= 3
                && next.is_lowercase()
            {
                // e.g. "###king" (unlike the heading "###Heading").
                inline.self_censored_word = true;
            }
            if inline.censor_run_after_letter && !inline.word_begins_censored && !inline.word_other
            {
                if inline.censor_run == 2
                    && inline.word_letter_count == 1
                    && (is_variable(inline.censor_run_after) || is_variable(next))
                {
                    // Within a word, e.g. "e**xing", but not exponentiation, e.g. "x**y" or
                    // "e**x".
                    inline.self_censored_after_letters = 2;
                } else {
                    // Within a word, e.g. "fu**ing"
                    inline.self_censored_word = true;
                }
            }
        } else if next_props.whitespace || !(next.is_numeric() || is_math_or_code(next)) {
            if inline.markdown_open == inline.censor_run && !inline.censor_run_hash {
                // Closes markdown, e.g. "**very bold**", "***Important***", or "***Warning!***"
                inline.markdown_open = 0;
                inline.markdown_open_censors = false;
            } else if inline.censor_run_after_letter
                && !inline.word_other
                && !inline.word_begins_censored
                && !(inline.censor_run_hash
                    && inline.censor_run < 3
                    && inline.word_single_uppercase)
            {
                // Ends a word, e.g. "fu**", "f**", "F**", or "a##", but not "C##"
                inline.self_censored_word = true;
            }
        }
    }

    /// Keeps only the [`MAX_MATCHES`] most promising matches, which guarantees a constant upper
    /// bound on the work done per input character.
    #[cold]
    #[inline(never)]
    fn evict_matches(
        matches: &mut MatchSet,
        tmp: &mut Vec<(u64, u64, u32)>,
        trie: &Trie,
        pos: usize,
    ) {
        let priority = |m: &Match| m.eviction_priority(trie.node(m.node()), pos);
        tmp.clear();
        tmp.extend(matches.iter().map(priority));
        let (_, &mut threshold, _) = tmp.select_nth_unstable(MAX_MATCHES - 1);
        // Priorities are unique (they include the key), so exactly `MAX_MATCHES` matches have at
        // most the threshold priority, regardless of the order of the matches.
        matches.retain(|m| priority(m) <= threshold);
        debug_assert_eq!(matches.len(), MAX_MATCHES);
    }

    fn ensure_done(&mut self) {
        if !self.inline.done {
            for _ in self {}
        }
    }

    fn safe_self_censoring_and_spam_detection(&self) -> Type {
        let safe = if self.inline.safe && self.inline.repetitions < 4 {
            Type::SAFE
        } else {
            Type::NONE
        };

        // A word partially replaced by censor characters (e.g. "fu**", "N****r", or "****ing"),
        // excluding fully wrapped words (e.g. markdown, like "**bold**").
        let self_censored_word = if !self.options.ignore_self_censoring
            && (self.inline.self_censored_word || self.inline.markdown_open_censors)
        {
            Type::PROFANE & Type::MILD
        } else {
            Type::NONE
        };

        if self.inline.last_pos < 6 {
            // Short strings consisting of a single acronym are problematic percentage-wise.
            return safe | self_censored_word;
        }

        // Total opportunities for spam and self censoring. A bias is added so that a few words in a
        // relatively short string won't create massive percentages.
        let total = self
            .inline
            .last_pos
            .saturating_add(6)
            .min(u16::MAX as usize) as u16;

        // Total spam.
        let spam = self
            .inline
            .uppercase
            .max(self.inline.repetitions)
            .max(self.inline.gibberish / 2)
            .max(self.inline.replacements) as u16;

        // Calculate percents.
        let percent_spam = 100 * spam / total;
        let percent_self_censoring = 100 * self.inline.self_censoring as u16 / total;

        // Assess amount of spam.
        let spam = if percent_spam >= 70 && self.inline.last_pos >= 20 {
            Type::SPAM & Type::SEVERE
        } else if percent_spam >= 50 && self.inline.last_pos >= 10 {
            Type::SPAM & Type::MODERATE
        } else if percent_spam >= 30 {
            Type::SPAM & Type::MILD
        } else {
            Type::NONE
        };

        // Assess amount of self-censoring.
        let self_censoring = if !self.options.ignore_self_censoring && percent_self_censoring > 20 {
            Type::PROFANE & Type::MILD
        } else {
            Type::NONE
        };

        safe | spam | self_censoring | self_censored_word
    }
}

/// Whether the character is a Chinese character (including Japanese kanji), which is written
/// without spaces between words. Unlike Japanese kana (e.g. the "しね" in "海は広いしね"), an
/// ideograph is often a word by itself.
fn is_ideograph(c: char) -> bool {
    matches!(c,
        '\u{3400}'..='\u{4DBF}' // CJK Unified Ideographs Extension A
        | '\u{4E00}'..='\u{9FFF}' // CJK Unified Ideographs
        | '\u{F900}'..='\u{FAFF}' // CJK Compatibility Ideographs
        | '\u{20000}'..='\u{2FA1F}' // CJK Unified Ideographs Extension B and beyond
    )
}

/// Information about an input character that depends only on the character (and the
/// replacements), not on its context.
#[derive(Clone, Debug)]
pub(crate) struct CharInfo {
    /// Whether the character has replacements.
    has_replacement: bool,
    /// Interpretations of the character (itself, or each of its replacements).
    candidates: ArrayVec<Candidate, 12>,
    /// Whether the character can be interpreted as many different letters.
    ambiguous: bool,
    /// Whether any candidate is not a benign replacement.
    non_benign: bool,
}

impl CharInfo {
    /// `props` must be `CharProps::of(raw_c)`.
    pub(crate) fn new(
        raw_c: char,
        props: CharProps,
        replacement: Option<&ArrayString<12>>,
    ) -> Self {
        debug_assert_eq!(props, CharProps::of(raw_c));
        let skippable = !props.alphabetic || props.whitespace;
        let raw_c_lower = props.lower;
        let raw_c_alphabetic = props.alphabetic;
        let raw_c_digit = raw_c.is_ascii_digit();

        let mut candidates = ArrayVec::<Candidate, 12>::new();
        for c in replacement
            .map(|a| a.as_str())
            .unwrap_or(&&*raw_c.encode_utf8(&mut [0; 4]))
            .chars()
        {
            // This replacement (uppercase to lower case) raises absolutely zero suspicion.
            // Neither does canonicalizing a glyph to another non-ASCII glyph (e.g. '𐓏' to 'ϟ',
            // or case folding unknown to `char::to_lowercase`), as opposed to leetspeak, which
            // replaces with ASCII letters.
            let benign_replacement = c == raw_c || c == raw_c_lower || !c.is_ascii();

            // These separators don't invalidate a false-positive match.
            //
            // -
            // half-right =/= frig
            //
            // '
            // invalidating false positives in cases like didn't (it where ( is a space.
            // also, so "i'm fine" matches "im fine" for safety purposes.
            let ignore_sep = matches!(c, '-' | '\'' | '\n' | '\r');

            // Effects of advancing a match in the trie with this candidate, which depend only
            // on the current character (not on the match).
            let next_replacement = !benign_replacement && (c != raw_c) && c != ' ';
            let candidate = Candidate {
                c,
                benign_replacement,
                ignore_sep,
                space: matches!(c, ' ' | '.' | ',' | ':' | ';' | '…' | '(' | ')' | '_' | '-'),
                next_replacement,
                next_low_confidence_replacement: next_replacement && raw_c_digit,
                next_space: !next_replacement && (raw_c != c && skippable && c != '\''),
                literal_uppercase: raw_c == c && props.uppercase,
                next_letter: raw_c_alphabetic || (c == raw_c && !raw_c_digit && c != ' '),
                next_numeric: raw_c_digit && c != raw_c,
            };
            // Replacements are at most 12 bytes, so this never fails.
            candidates.push(candidate);
        }

        // Whether the current character can be interpreted as many different letters.
        let ambiguous = {
            let mut distinct = ArrayVec::<char, 12>::new();
            for &Candidate {
                c,
                benign_replacement: benign,
                ..
            } in &candidates
            {
                if !benign {
                    // Non-benign replacements are ASCII, so this is cheap.
                    let c_props = CharProps::of(c);
                    if c_props.alphabetic {
                        let c = c_props.lower;
                        if !distinct.contains(&c) {
                            distinct.push(c);
                        }
                    }
                }
            }
            distinct.len() >= AMBIGUOUS_INTERPRETATIONS
        };

        let non_benign = candidates.iter().any(|c| !c.benign_replacement);

        Self {
            has_replacement: replacement.is_some(),
            candidates,
            ambiguous,
            non_benign,
        }
    }
}

/// Frequently used properties of a character.
#[derive(Copy, Clone, Debug, PartialEq)]
pub(crate) struct CharProps {
    /// [`is_whitespace`].
    whitespace: bool,
    /// [`char::is_alphabetic`].
    alphabetic: bool,
    /// [`char::is_uppercase`].
    uppercase: bool,
    /// [`char::is_lowercase`].
    lowercase: bool,
    /// The first character of [`char::to_lowercase`].
    lower: char,
}

impl CharProps {
    /// Properties of ASCII characters, which are computed without lookup tables.
    const fn ascii(c: u8) -> Self {
        Self {
            // Control characters (category Cc) are whitespace.
            whitespace: c <= b' ' || c == 0x7F,
            alphabetic: c.is_ascii_alphabetic(),
            uppercase: c.is_ascii_uppercase(),
            lowercase: c.is_ascii_lowercase(),
            lower: c.to_ascii_lowercase() as char,
        }
    }

    const ASCII: [Self; 128] = {
        let mut table = [Self::ascii(0); 128];
        let mut i = 0;
        while i < 128 {
            table[i] = Self::ascii(i as u8);
            i += 1;
        }
        table
    };

    #[inline]
    pub(crate) fn of(c: char) -> Self {
        if c.is_ascii() {
            Self::ASCII[c as usize]
        } else {
            Self::non_ascii(c)
        }
    }

    fn non_ascii(c: char) -> Self {
        Self {
            whitespace: is_whitespace(c),
            alphabetic: c.is_alphabetic(),
            uppercase: c.is_uppercase(),
            lowercase: c.is_lowercase(),
            lower: c.to_lowercase().next().unwrap(),
        }
    }
}

/// A small direct-mapped cache of the properties of non-ASCII characters, which are slower to
/// compute than those of ASCII characters.
struct CharPropsCache {
    /// Characters (as `u32`, with `u32::MAX` meaning empty) and their properties.
    entries: [(u32, CharProps); Self::LEN],
}

impl Default for CharPropsCache {
    fn default() -> Self {
        Self {
            entries: [(u32::MAX, CharProps::ASCII[0]); Self::LEN],
        }
    }
}

impl CharPropsCache {
    const LEN: usize = 8;

    #[inline]
    fn get(&mut self, c: char) -> CharProps {
        if c.is_ascii() {
            return CharProps::ASCII[c as usize];
        }
        let slot = &mut self.entries[(c as u32 as usize) % Self::LEN];
        if slot.0 != c as u32 {
            *slot = (c as u32, CharProps::non_ascii(c));
        }
        slot.1
    }
}

/// An interpretation of an input character (itself, or one of its replacements).
#[derive(Copy, Clone, Debug)]
struct Candidate {
    c: char,
    /// The replacement raises no suspicion (e.g. uppercase to lowercase).
    benign_replacement: bool,
    /// The separator doesn't invalidate a false-positive match.
    ignore_sep: bool,
    /// Whether staying at the same node with this candidate may count as a space.
    space: bool,
    /// Whether advancing in the trie with this candidate counts as a replacement.
    next_replacement: bool,
    /// Whether advancing in the trie with this candidate counts as a low-confidence replacement.
    next_low_confidence_replacement: bool,
    /// Whether advancing in the trie with this candidate counts as a space.
    next_space: bool,
    /// Whether the candidate is the (unreplaced) input character, and uppercase. Advancing in
    /// the trie with such a candidate, directly after a lowercase character, makes the match
    /// mixed-case.
    literal_uppercase: bool,
    /// Whether advancing in the trie with this candidate counts as a letter.
    next_letter: bool,
    /// Whether advancing in the trie with this candidate counts as numeric.
    next_numeric: bool,
}

/// Whether the character (preceded by `last`) separates words, as opposed to being punctuation
/// that may be used within a single word (e.g. the '.' in "du.mb").
fn separates_words(c: char, props: CharProps, last: Option<char>) -> bool {
    debug_assert_eq!(props.whitespace, is_whitespace(c));
    props.whitespace
        || matches!(c, '-' | '/' | '–' | '—' | ',' | ':' | ';' | '…')
        || (c == '.' && last == Some('.'))
}

/// Detects if a char isn't a diacritical mark (accent) or banned, such that such characters may be
/// filtered on that basis.
fn filter_char(c: &char) -> bool {
    use finl_unicode::categories::{CharacterCategories, MinorCategory};
    let category = c.get_minor_category();
    // Preserve Japanese dakuten/handakuten so kana aren't turned into their unvoiced forms.
    let preserve_japanese = matches!(*c, '\u{3099}' | '\u{309A}');
    let nok = matches!(
        category,
        MinorCategory::Cn | MinorCategory::Co | MinorCategory::Mn
    ) && !preserve_japanese;

    !(nok || BANNED.deref().deref().contains(*c))
}

/// Removes diacritical marks (accents) and banned characters, by decomposing (NFD), filtering, and
/// recomposing (NFC).
///
/// Equivalent to `text.nfd().filter(filter_char).nfc()`, but ASCII characters (which are
/// unaffected by normalization and never compose with surrounding non-ASCII characters once
/// diacritical marks are removed) bypass the comparatively slow normalization machinery.
pub(crate) struct Normalizer<I: Iterator<Item = char>> {
    iter: Peekable<I>,
    banned: &'static Banned,
    /// Normalized output of a run of non-ASCII characters.
    pending: VecDeque<char>,
    /// Scratch space for a run of non-ASCII characters.
    run: String,
}

impl<I: Iterator<Item = char>> Normalizer<I> {
    fn new(iter: I) -> Self {
        Self {
            iter: iter.peekable(),
            banned: &BANNED,
            pending: VecDeque::new(),
            run: String::new(),
        }
    }
}

/// Whether `c` is a symbol mostly used in math or code (e.g. the '^' in "x**2^y"), as opposed to
/// prose.
fn is_math_or_code(c: char) -> bool {
    matches!(
        c,
        '+' | '/'
            | '^'
            | '='
            | '<'
            | '>'
            | '\\'
            | '|'
            | '{'
            | '}'
            | '['
            | ']'
            | '$'
            | '%'
            | '&'
            | '`'
    )
}

/// Maximum number of characters normalized together, which bounds the memory used (and the delay
/// before output) for pathological input (e.g. an endless run of combining marks). Realistic runs
/// are a single base character and its combining marks, which is far shorter.
const MAX_OPEN_PARENTHESIS_POSITIONS: usize = 8;

/// Whether `c` is commonly a variable in exponentiation (e.g. "x**y"), and not part of a
/// commonly self-censored word with a single letter on each side of the censor run (e.g. "s**t").
fn is_variable(c: char) -> bool {
    matches!(c, 'x' | 'y' | 'z')
}

const MAX_NORMALIZATION_RUN: usize = 64;

/// Whether `c` begins a new segment for normalization (NFD, then NFC), i.e. neither reordering
/// nor composition can involve it and any preceding character. This is the case if its canonical
/// decomposition begins with a starter (canonical combining class 0) that never composes with a
/// preceding character (NFC quick check is "Yes", as opposed to "Maybe", e.g. a Hangul vowel
/// jamo).
fn begins_segment(c: char) -> bool {
    use unicode_normalization::char::{canonical_combining_class, decompose_canonical};
    use unicode_normalization::{is_nfc_quick, IsNormalized};
    let mut first = None;
    decompose_canonical(c, |d| {
        first.get_or_insert(d);
    });
    let first = first.unwrap_or(c);
    canonical_combining_class(first) == 0
        && is_nfc_quick(std::iter::once(first)) == IsNormalized::Yes
}

impl<I: Iterator<Item = char>> Iterator for Normalizer<I> {
    type Item = char;

    #[inline]
    fn next(&mut self) -> Option<char> {
        loop {
            if let Some(c) = self.pending.pop_front() {
                return Some(c);
            }
            let c = self.iter.next()?;
            if c.is_ascii() {
                // ASCII characters are never Cn, Co, or Mn.
                if !self.banned.contains(c) {
                    return Some(c);
                }
                continue;
            }
            // Normalizes a run of non-ASCII characters up to (excluding) the next character that
            // begins a new normalization segment, so that streaming input is processed
            // incrementally (and in bounded memory).
            self.run.clear();
            self.run.push(c);
            let mut len = 1;
            while let Some(&c) = self.iter.peek() {
                // Filtered characters (e.g. banned ones, which may be ASCII) are removed after
                // decomposition, so the characters on either side of them may compose (e.g. Hangul
                // jamo around U+202E).
                if len >= MAX_NORMALIZATION_RUN
                    || (filter_char(&c) && (c.is_ascii() || begins_segment(c)))
                {
                    break;
                }
                self.run.push(c);
                self.iter.next();
                len += 1;
            }
            self.pending
                .extend(self.run.chars().nfd().filter(filter_char).nfc());
        }
    }
}

impl<I: Iterator<Item = char>> Iterator for Censor<I> {
    type Item = char;

    /// Retrieves the next (potentially censored) character.
    fn next(&mut self) -> Option<Self::Item> {
        while let Some(raw_c) = self.buffer.next().or_else(|| {
            if self.inline.space_appended {
                None
            } else {
                self.inline.space_appended = true;
                Some(' ')
            }
        }) {
            if !self.inline.space_appended && raw_c != '!' && raw_c != '.' && raw_c != '?' {
                // The input is not over yet, so any previous notion of safety is irrelevant.
                self.inline.safe = false;
            }

            let pos = self.buffer.index();
            let props = self.inline.props_cache.get(raw_c);
            let last_props = self.inline.last_props;

            self.inline.uppercase = self
                .inline
                .uppercase
                // Only count uppercase characters following another uppercase character, so that
                // capitalized words (e.g. Title Case) don't count as spam.
                .saturating_add(
                    (props.uppercase && last_props.map(|p| p.uppercase).unwrap_or(false)) as u8,
                );

            // Position of the '(' that this ')' closes, if known.
            let mut closed_parenthesis = None;
            match raw_c {
                '(' => {
                    if self.inline.open_parentheses < u8::MAX {
                        self.inline.open_parentheses += 1;
                        if self.inline.open_parentheses as usize <= MAX_OPEN_PARENTHESIS_POSITIONS {
                            self.inline
                                .open_parenthesis_pos
                                .push(pos.unwrap_or(usize::MAX));
                        }
                    }
                }
                ')' if self.inline.open_parentheses > 0 => {
                    // Every ')' (including that of an empty pair) closes the innermost '('.
                    if self.inline.open_parentheses as usize
                        == self.inline.open_parenthesis_pos.len()
                    {
                        closed_parenthesis = self.inline.open_parenthesis_pos.pop();
                    }
                    self.inline.open_parentheses -= 1;
                }
                _ => {}
            }
            // A ')' closing an earlier '(' is punctuation (e.g. "(Montana)" or "(^_^)"), not a letter
            // (e.g. the 'l' in "ana)"), and matches don't continue past it. However, an empty pair
            // is a letter (e.g. the 'o' in "f()()k"), and a ')' after a single (cased) letter is
            // treated as any other symbol (e.g. "f(u)ck" or "(f)(u)(c)(k)", but not "(泣)").
            let closing_parenthesis = closed_parenthesis.is_some_and(|open| {
                pos.is_some_and(|pos| {
                    pos > open.saturating_add(1)
                        && !(pos == open.saturating_add(2)
                            && last_props
                                .is_some_and(|p| p.alphabetic && (p.lowercase || p.uppercase)))
                })
            });
            let closed_parenthesis_pos = closed_parenthesis;

            let skippable = (!props.alphabetic || props.whitespace) && !closing_parenthesis;
            let char_info_storage;
            let char_info = if closing_parenthesis {
                char_info_storage = CharInfo::new(raw_c, props, None);
                &char_info_storage
            } else if let Some(char_info) = self.options.replacements.ascii_info(raw_c) {
                char_info
            } else {
                char_info_storage =
                    CharInfo::new(raw_c, props, self.options.replacements.get(raw_c));
                &char_info_storage
            };
            let raw_c_digit = raw_c.is_ascii_digit();

            #[cfg(feature = "trace")]
            println!(
                "Read '{}', skippable={}, replacing with={:?}",
                raw_c,
                skippable,
                self.options.replacements.get(raw_c)
            );

            const BLOCK_ELEMENTS: RangeInclusive<char> = '\u{2580}'..='\u{259F}';

            if (!self.inline.separate || self.inline.last == Some(self.options.censor_replacement))
                && (raw_c == self.options.censor_replacement || BLOCK_ELEMENTS.contains(&raw_c))
            {
                // Censor replacement found but not beginning of word.
                self.inline.self_censoring = self.inline.self_censoring.saturating_add(1);
            }

            if raw_c == '@' && last_props.map(|p| p.whitespace).unwrap_or(true) {
                self.inline.word_is_mention = true;
            }

            if self.inline.word_is_mention {
                // Mentions are exempt.
            } else if raw_c == self.options.censor_replacement || raw_c == '*' || raw_c == '#' {
                if self.inline.censor_run == 0 {
                    self.inline.censor_run_hash = false;
                    self.inline.censor_run_after_letter =
                        last_props.map(|p| p.alphabetic).unwrap_or(false);
                    self.inline.censor_run_after = self.inline.last.unwrap_or(' ');
                    if !self.inline.word_letters && self.inline.separate {
                        self.inline.word_begins_censored = true;
                    }
                }
                self.inline.censor_run = self.inline.censor_run.saturating_add(1);
                self.inline.censor_run_hash |= raw_c == '#';
            } else {
                if self.inline.censor_run >= 2 {
                    self.end_censor_run(raw_c, props);
                }
                if props.alphabetic {
                    self.inline.word_single_uppercase =
                        self.inline.word_letter_count == 0 && props.uppercase;
                    self.inline.word_letters = true;
                    self.inline.word_letter_count = self.inline.word_letter_count.saturating_add(1);
                    if self.inline.self_censored_after_letters > 0 {
                        self.inline.self_censored_after_letters -= 1;
                        if self.inline.self_censored_after_letters == 0 {
                            self.inline.self_censored_word = true;
                        }
                    }
                } else if raw_c.is_numeric() || is_math_or_code(raw_c) {
                    self.inline.word_other = true;
                }
                if !raw_c.is_ascii() && is_ideograph(raw_c) {
                    // Ideographic text isn't delimited by whitespace.
                    self.inline.word_other = false;
                }
                self.inline.censor_run = 0;
            }
            if props.whitespace {
                self.inline.censor_run = 0;
                self.inline.word_letters = false;
                self.inline.word_letter_count = 0;
                self.inline.word_other = false;
                self.inline.word_single_uppercase = false;
                self.inline.self_censored_after_letters = 0;
                self.inline.word_begins_censored = false;
                self.inline.word_is_mention = false;
            }

            if let Some(last) = self.inline.last {
                if raw_c == last {
                    self.inline.repetitions = self.inline.repetitions.saturating_add(1);
                }

                // Characters on the home-row of a QWERTY keyboard.
                fn is_gibberish(c: char) -> bool {
                    matches!(c, 'a' | 's' | 'd' | 'f' | 'j' | 'k' | 'l' | ';')
                }

                // Single gibberish characters don't count. Must have been preceded by another gibberish character.
                if is_gibberish(raw_c) && is_gibberish(last) {
                    self.inline.gibberish = self.inline.gibberish.saturating_add(1);
                }
            }

            if let Some(pos) = pos {
                // Must special-case all skippable, non-replaced characters that may start
                // a profanity, so that these profanities are detected.
                //
                // Not adding a match is mainly an optimization.
                if !(skippable
                    && !char_info.has_replacement
                    && !self.options.trie.root_has_child(raw_c))
                {
                    let begin_camel_case_word = raw_c.is_ascii_uppercase()
                        && self
                            .inline
                            .last
                            .map(|c| !c.is_ascii_uppercase())
                            .unwrap_or(false);

                    // A digit continuing a number (e.g. "1990" or "555-1234") is not the beginning
                    // of a (leetspeak) word.
                    let continues_number = raw_c.is_ascii_digit() && self.inline.in_number;

                    // Chinese (and Japanese kanji) is written without spaces, so word boundaries
                    // can be next to any ideograph (e.g. the "傻逼" in "都是傻逼").
                    let begin_cjk_word =
                        is_ideograph(raw_c) || self.inline.last.map(is_ideograph).unwrap_or(false);

                    // Seed a new match for every character read.
                    let begin_separate = (self.inline.separate
                        && !continues_number
                        && !self.inline.apostrophe_in_word)
                        || begin_camel_case_word
                        || begin_cjk_word;
                    if !self.allocated.matches.is_allocated() {
                        // Matches are only ever inserted after seeding, and the two sets are
                        // swapped, so allocate both now.
                        self.allocated.matches.allocate();
                        self.allocated.matches_tmp.allocate();
                    }
                    self.allocated.matches.insert_if_absent(Match {
                        key: Match::key(ROOT, begin_separate),
                        start: pos, // will immediately be incremented if match is kept.
                        last: 0 as char, // sentinel.
                        counters: Counters::INITIAL,
                    });
                }
            }

            self.inline.separate = skippable;

            // A digit continuing a number (that ended a match) is not a separator.
            // A closing parenthesis isn't skippable (matches don't continue past it), but still
            // ends words (e.g. "(dumbas)").
            if (self.inline.separate && !(raw_c.is_ascii_digit() && self.inline.in_number))
                || is_ideograph(raw_c)
                || closing_parenthesis
            {
                // A closing parenthesis only ends words within the parentheses (e.g. "(dumbas)"),
                // not those spanning the opening parenthesis (e.g. "all(2)").
                let min_start = if closing_parenthesis {
                    closed_parenthesis_pos.map_or(usize::MAX, |open| open.saturating_add(1))
                } else {
                    0
                };
                // Pending commits are sorted by `end`, so those that ended at the last position
                // are at the back.
                for pending in self.allocated.pending_commit.iter_mut().rev() {
                    if pending.end != self.inline.last_pos {
                        debug_assert!(pending.end < self.inline.last_pos);
                        break;
                    }
                    pending.end_separate |= pending.m.start >= min_start;
                }
            } else if props.alphabetic {
                // A run of the same letter continues past the end of matches.
                let continues_run = self.inline.last == Some(raw_c);
                let lowercase = raw_c.to_lowercase().next().unwrap_or(raw_c);
                for pending in self.allocated.pending_commit.iter_mut().rev() {
                    if pending.end != self.inline.last_pos {
                        break;
                    }
                    pending.end_repeated |= raw_c.is_lowercase() && pending.m.last == raw_c;
                    pending.end_misread |= continues_run
                            && pending.m.last != lowercase
                            // An 'x' often stands for multiple letters (e.g. "fux"), so elongating it
                            // (e.g. "fuxxx") isn't a misreading unless the run began within the match
                            // (e.g. "thxxx").
                            && (pending.end_in_run || lowercase != 'x');
                }
            }

            let mut drain_start: Option<usize> = None;
            let mut safety_end = usize::MAX;
            // Per-character values used for every match and candidate below.
            let raw_c_separates_words = separates_words(raw_c, props, self.inline.last) as u8;
            let last_is_lowercase = last_props.map(|p| p.lowercase).unwrap_or(false);

            // Interpretations of the current character.
            let candidates = &char_info.candidates;
            let ambiguous = char_info.ambiguous;

            // This counts as a replacement, mainly for spam detection purposes.
            let countable_replacement = char_info.non_benign
                && !raw_c.is_ascii_alphabetic()
                && !(raw_c.is_ascii_digit()
                    && self
                        .inline
                        .last
                        .map(|l| l.is_ascii_digit())
                        .unwrap_or(false));
            if countable_replacement {
                self.inline.replacements = self.inline.replacements.saturating_add(1);
            }

            #[cfg(feature = "trace")]
            for candidate in candidates {
                println!(
                    " - Replacement '{}', benign={}, countable={}",
                    candidate.c, candidate.benign_replacement, countable_replacement
                );
            }

            // Changes to the counters of a match upon staying at the same node (other than those
            // that depend on the match), and upon advancing in the trie with each candidate.
            let stay_base = Transition {
                add: Counters::ZERO
                    .with(Counters::WORD_SEPARATORS, raw_c_separates_words)
                    .with(Counters::NUMERIC, raw_c_digit as u8),
                sub: Counters::ZERO.with(Counters::NOT_LETTERS, props.alphabetic as u8),
            };
            let advances: ArrayVec<Transition, 12> = candidates
                .iter()
                .map(|candidate| Transition {
                    add: Counters::ZERO
                        .with(Counters::SPACES, candidate.next_space as u8)
                        .with(Counters::SPACE_RUNS, candidate.next_space as u8)
                        .with(Counters::WORD_SEPARATORS, raw_c_separates_words)
                        .with(Counters::REPLACEMENTS, candidate.next_replacement as u8)
                        .with(
                            Counters::LOW_CONFIDENCE_REPLACEMENTS,
                            candidate.next_low_confidence_replacement as u8,
                        )
                        .with(
                            Counters::AMBIGUOUS_REPLACEMENTS,
                            (candidate.next_replacement && ambiguous) as u8,
                        )
                        .with(Counters::NUMERIC, candidate.next_numeric as u8),
                    sub: Counters::ZERO
                        // Advancing resets the gap.
                        .with(Counters::GAP, u8::MAX)
                        .with(Counters::NOT_LETTERS, candidate.next_letter as u8)
                        .with(
                            Counters::NOT_MIXED_CASE,
                            (last_is_lowercase && candidate.literal_uppercase) as u8,
                        ),
                })
                .collect();

            let pos_or_zero = pos.unwrap_or(0);
            let trie = self.options.trie;
            mem::swap(&mut self.allocated.matches, &mut self.allocated.matches_tmp);
            for m in self.allocated.matches_tmp.iter() {
                let node = trie.node(m.node());
                safety_end = safety_end.min(m.start);

                #[cfg(feature = "trace")]
                println!(
                    "  - Consider match \"{}\" with spaces={}, replacements={}",
                    node.trace,
                    m.spaces(),
                    m.replacements()
                );

                // All ways of keeping this match at the same node, combined (equivalent to
                // `Match::combine`-ing each of them, but cheaper). Each bit (see
                // `Counters::increment`) is set iff all viable ways of staying increment the
                // corresponding counter.
                let mut stay_viable = false;
                let mut stay_bits = u16::MAX;
                let mut stay_last = char::MAX;
                let can_stay = m.start != pos_or_zero;
                let m_last_space = matches!(
                    m.last,
                    ' ' | '.' | ',' | ':' | ';' | '…' | '(' | ')' | '_' | '-'
                );
                let has_children = node.has_children();

                for (candidate, advance) in candidates.iter().zip(&advances) {
                    let Candidate {
                        c,
                        benign_replacement,
                        ignore_sep,
                        ..
                    } = *candidate;
                    if can_stay && (skippable || c == m.last || Some(c) == node.last) {
                        // Here, '.' is primarily for allowing ellipsis ("...") as a form of
                        // space.
                        // ( and ) are for ignoring appositive phrases.
                        // Checking node.last is to collapse multiple spaces into one
                        let new_space = candidate.space && node.last != Some(' ');
                        let new_repetition: bool = !new_space && c == m.last;
                        let new_skip = !new_space && skippable && !ignore_sep && !new_repetition;
                        // dil -> dii
                        let new_replacement = c == m.last && raw_c != c && !new_repetition;
                        let new_low_confidence_replacement = new_replacement && raw_c_digit;
                        let new_ambiguous_replacement = new_replacement && ambiguous;
                        // Only verbatim repetitions (e.g. "fuuuck") are free. Otherwise, a
                        // character with many replacements (e.g. '*') could keep matches alive
                        // indefinitely. Non-letters taken verbatim (e.g. "f,.,.,.u" or "f!?!?!?u")
                        // are also free; the match is still bounded by `MAX_SPAN`.
                        let new_gap =
                            !((new_repetition || (skippable && c == raw_c)) && benign_replacement);

                        #[cfg(feature = "trace")]
                        println!("    (keep with last={}, node last={:?}, space={}, skip={}, repl={}, repet={})", c, node.last, new_space, new_skip, new_replacement, new_repetition);

                        let bits = Counters::bit(Counters::GAP, new_gap)
                            | Counters::bit(Counters::SPACES, new_space)
                            // Only the first of consecutive separators (e.g. ". ") begins a run.
                            | Counters::bit(Counters::SPACE_RUNS, new_space && !m_last_space)
                            | Counters::bit(Counters::SKIPPED, new_skip)
                            | Counters::bit(Counters::REPLACEMENTS, new_replacement)
                            | Counters::bit(
                                Counters::LOW_CONFIDENCE_REPLACEMENTS,
                                new_low_confidence_replacement,
                            )
                            | Counters::bit(
                                Counters::AMBIGUOUS_REPLACEMENTS,
                                new_ambiguous_replacement,
                            )
                            | Counters::bit(Counters::REPETITIONS, new_repetition);

                        if m.is_viable_incremented(bits, node, pos_or_zero) {
                            stay_viable = true;
                            stay_bits &= bits;
                            stay_last = stay_last.min(c);
                        }
                    }

                    if let Some((next_index, next)) =
                        has_children.then(|| trie.child(node, c)).flatten()
                    {
                        let next_m = Match {
                            key: Match::key(next_index, m.begin_separate()),
                            counters: m.counters.apply(advance),
                            last: c,
                            ..*m
                        };

                        // The input may be missing the last character of a long word (e.g.
                        // "dumbas"), which is handled later.
                        if next.deletable && next.depth.saturating_add(1) >= MIN_DELETION_WORD_DEPTH
                        {
                            self.allocated.end_deletion_tmp.push(next_m);
                        }

                        #[cfg(feature = "trace")]
                        println!(
                            "     - Next is \"{}\", with spaces={}, replacements={}",
                            next.trace,
                            next_m.spaces(),
                            next_m.replacements()
                        );

                        if next.word {
                            if next.typ.is(Type::SAFE)
                                && next_m.start == 0
                                && next_m.is_verbatim()
                                && !self.options.ignore_false_positives
                            {
                                // Everything in the input until now is safe.
                                #[cfg(feature = "trace")]
                                println!("found safe word: {}", next.trace);
                                self.inline.safe = true;
                            }

                            if next.typ.is(Type::ANY) {
                                let mut pending = PendingCommit::new(next_m, next, pos.unwrap());
                                // The last character, within a run of it, is read as a different
                                // letter, after another of the run was a repetition (e.g. "lolll"
                                // as "loli").
                                pending.end_in_run = self.inline.last == Some(raw_c);
                                pending.end_misread = props.alphabetic
                                    && pending.end_in_run
                                    && raw_c.to_lowercase().next() != Some(c)
                                    && next_m.repetitions() > 0;
                                Self::push_pending_commit(
                                    &mut self.allocated.pending_commit,
                                    pending,
                                );
                            } else if next_m.is_verbatim()
                                && next_m.repetitions() == 0 // as se
                                && !self.options.ignore_false_positives
                            {
                                // Is false positive, so invalidate internal matches.
                                #[cfg(feature = "trace")]
                                println!("Found false positive {}", next.trace);
                                drain_start = Some(
                                    drain_start
                                        .map(|start| start.min(next_m.start))
                                        .unwrap_or(next_m.start),
                                );
                            }
                        }

                        if next_m.is_viable(next, pos_or_zero) {
                            self.allocated.matches.insert(next_m, pos_or_zero);
                        }
                    }
                }

                // The input may be missing a character of a long word (e.g. "masturbaton"), which
                // is handled later.
                if node.deletable && node.depth >= MIN_DELETION_DEPTH {
                    self.allocated.deletion_tmp.push(*m);
                }

                if stay_viable {
                    let counters = m.counters.increment(stay_bits).apply(&stay_base);
                    let stay = Match {
                        counters,
                        last: stay_last,
                        ..*m
                    };
                    self.allocated.matches.insert(stay, pos_or_zero);
                }
            }
            self.allocated.matches_tmp.clear();
            if !self.allocated.deletion_tmp.is_empty()
                || !self.allocated.end_deletion_tmp.is_empty()
            {
                Self::advance_deletions(
                    &mut self.allocated,
                    trie,
                    candidates,
                    &advances,
                    pos_or_zero,
                );
            }
            if self.allocated.matches.len() > MAX_MATCHES {
                Self::evict_matches(
                    &mut self.allocated.matches,
                    &mut self.allocated.evict_tmp,
                    trie,
                    pos_or_zero,
                );
            }
            self.inline.apostrophe_in_word =
                matches!(raw_c, '\'' | '’') && last_props.map(|p| p.alphabetic).unwrap_or(false);
            self.inline.in_number = raw_c.is_ascii_digit()
                || (matches!(raw_c, '.' | ',' | ':' | '-' | '/')
                    && self
                        .inline
                        .last
                        .map(|l| l.is_ascii_digit())
                        .unwrap_or(false));
            self.inline.last = Some(raw_c);
            self.inline.last_props = Some(props);
            if let Some(pos) = pos {
                self.inline.last_pos = pos;
            }

            let spy = &mut self.buffer;
            let options = &self.options;
            let inline = &mut self.inline;
            let pending_commit = &mut self.allocated.pending_commit;
            #[cfg(feature = "trace_full")]
            let detections = &mut self.allocated.detections;

            // Commits the match, returning whether it should be retained (never).
            let mut commit = |pending: &PendingCommit| {
                if pending.commit(
                    &mut inline.typ,
                    spy,
                    options.censor_threshold,
                    options.censor_first_character_threshold,
                    options.censor_replacement,
                ) {
                    #[cfg(any(feature = "find_false_positives", feature = "trace"))]
                    {
                        inline.match_ptrs ^= pending.node as *const _ as usize;
                        inline.total_matches += 1;
                        inline.total_match_characters += pending.end - pending.m.start;
                        #[cfg(feature = "trace_full")]
                        {
                            *detections.entry(pending.node.trace.clone()).or_default() += 1;
                        }
                    }
                }
            };

            if let Some(start) = drain_start {
                pending_commit.retain(|pending| {
                    #[cfg(feature = "trace")]
                    println!("Consider whether to cancel pending commit {} with start={} against drain_start={:?}", pending.node.trace, pending.m.start, drain_start);

                    // Cancel due to false positive.
                    if pending.m.start >= start && !pending.m.mixed_case() {
                        #[cfg(feature = "trace")]
                        println!("Cancelled {}", pending.node.trace);
                        return false;
                    }

                    // Can pre-commit due to lack of false positive matches.
                    if pending.end < safety_end {
                        commit(pending);
                        return false;
                    }

                    // At this point, don't know whether this match will be committed or cancelled,
                    // so retain.
                    true
                });
            } else {
                // Pending commits are sorted by `end`, so those that can be pre-committed due to
                // lack of false positive matches are at the front.
                let committable =
                    pending_commit.partition_point(|pending| pending.end < safety_end);
                if committable > 0 {
                    for pending in &pending_commit[..committable] {
                        commit(pending);
                    }
                    pending_commit.drain(..committable);
                }
            }

            // Yield one character if possible.
            if let Some(spy_next_index) = self.buffer.spy_next_index() {
                // This covers all in-flight matches.
                let mut safe_until = spy_next_index < safety_end;

                // This covers all pending commit matches.
                for pending in &self.allocated.pending_commit {
                    if pending.m.start <= spy_next_index {
                        safe_until = false;
                        break;
                    }
                }
                if safe_until {
                    return self.buffer.spy_next();
                }
            }
        }

        let residual = mem::take(&mut self.allocated.pending_commit);
        #[cfg(feature = "trace")]
        if !residual.is_empty() {
            println!("{} residuals", residual.len());
        }
        for pending in residual {
            if pending.commit(
                &mut self.inline.typ,
                &mut self.buffer,
                self.options.censor_threshold,
                self.options.censor_first_character_threshold,
                self.options.censor_replacement,
            ) {
                #[cfg(any(feature = "find_false_positives", feature = "trace"))]
                {
                    self.inline.match_ptrs ^= pending.node as *const _ as usize;
                    self.inline.total_matches += 1;
                    self.inline.total_match_characters += pending.end - pending.m.start;
                    #[cfg(feature = "trace_full")]
                    {
                        *self
                            .allocated
                            .detections
                            .entry(pending.node.trace.clone())
                            .or_default() += 1;
                    }
                }
            }
        }

        if let Some(c) = self.buffer.spy_next() {
            return Some(c);
        }

        self.inline.done = true;

        None
    }
}

/// CensorStr makes it easy to sanitize a `String` or `&str` by calling `.censor()`.
pub trait CensorStr: Sized {
    /// The output is a newly allocated, censored string.
    fn censor(self) -> String;

    /// Returns `true` if the text is inappropriate.
    fn is_inappropriate(self) -> bool {
        self.is(Type::INAPPROPRIATE)
    }

    /// Returns `true` if text meets the provided threshold.
    fn is(self, threshold: Type) -> bool;

    /// Returns `true` if text **does not** meet the provided threshold.
    fn isnt(self, threshold: Type) -> bool {
        !self.is(threshold)
    }
}

impl CensorStr for &str {
    fn censor(self) -> String {
        if should_skip_censor(self) {
            self.to_owned()
        } else {
            Censor::from_str(self).censor()
        }
    }

    fn is(self, threshold: Type) -> bool {
        Censor::from_str(self).analyze().is(threshold)
    }
}

/// CensorIter makes it easy to sanitize an arbitrary `Iterator<Item=char>` by calling `.censor()`.
pub trait CensorIter {
    type Iterator: Iterator<Item = char>;

    /// Iteratively censor characters, yielding (except accents) those that are not inappropriate, and replacing
    /// those that are with `'*'`.
    fn censor(self) -> Self::Iterator;
}

impl<I: Iterator<Item = char> + Clone> CensorIter for I {
    type Iterator = Censor<I>;

    /// Censors text, keeping (except accents) those that are not inappropriate, and replacing
    /// those that are with `'*'`.
    fn censor(self) -> Self::Iterator {
        Censor::new(self)
    }
}

/// Returns true if censoring won't work but will likely damage the input (e.g. by removing
/// diacritics). Will consider the entire input.
pub(crate) fn should_skip_censor(string: &str) -> bool {
    let mut some_special = false;
    for c in string.chars() {
        use finl_unicode::categories::CharacterCategories;
        // Devanagari is compromised by normalization and diacritic removal.
        if ('\u{0900}'..='\u{097F}').contains(&c) {
            some_special = true;
        } else if !(c.is_whitespace() || c.is_separator()) {
            return false;
        }
    }
    some_special
}

/// Adds a word, with the given type. The type can be `Type::SAFE`, or a combination of `Type::PROFANE`,
/// `Type::Sexual`, `Type::Offensive`, `Type::Mean`, `Type::Mild`, `Type::Moderate`, and `Type::Severe`,
/// but NOT both (can't be safe and unsafe).
///
/// It is recommended to use all lower-case, which will match both cases. Upper-case characters will
/// only match upper-case.
///
/// Prefer the safe API `Censor::with_trie`, using a modified `Trie::default()`.
///
/// # Warning
///
/// Any profanity words added this way will not support false positives. For example, if you add the word
/// "field," you can expect "cornfield" to be detected as well, unless you call `add_word("cornfield", Type::None)`.
///
/// # Safety
///
/// This must not be called when the crate is being used in any other way. It is best to call this
/// from the main thread, near the beginning of the program.
#[cfg(feature = "customize")]
#[deprecated = "Use the equivalent Trie::customize_default().set(word, typ) or the safe API Censor::with_trie"]
pub unsafe fn add_word(word: &str, typ: Type) {
    Trie::customize_default().set(word, typ)
}

#[cfg(test)]
mod tests {
    #![allow(unused_imports)]

    extern crate test;
    use crate::censor::should_skip_censor;
    use crate::{Censor, CensorIter, CensorStr, Trie, Type};
    use bitflags::_core::ops::Not;
    use rand::prelude::ThreadRng;
    use rand::{thread_rng, Rng};
    use serial_test::serial;
    use std::fs::File;
    use std::io::BufReader;
    use std::time::{Duration, Instant};
    use test::Bencher;

    #[test]
    fn char_props_ascii() {
        for c in (0..128u8).map(char::from) {
            assert_eq!(
                super::CharProps::of(c),
                super::CharProps::non_ascii(c),
                "{c:?}"
            );
        }
    }

    #[test]
    #[serial]
    fn short_replacement() {
        "99".isnt(Type::PROFANE);
        "900".isnt(Type::PROFANE);
        "kkk".is(Type::OFFENSIVE);
    }

    #[test]
    #[serial]
    fn unicode_whitespace() {
        assert!("fu\u{1160}ck".is(Type::PROFANE));
        assert!(!"fu\u{1161}ck".is(Type::PROFANE));
    }

    #[test]
    #[serial]
    fn unicode_abuse() {
        let mut rng = thread_rng();

        fn random_string(rng: &mut ThreadRng, len: usize) -> String {
            rng.sample_iter::<char, _>(rand::distributions::Standard)
                .take(len)
                .collect()
        }

        for _ in 0..10 {
            let input = random_string(&mut rng, 100);
            let censored = input.censor();

            // Most of the characters should be removed for being invalid.
            assert!(censored.len() < input.len() / 2);

            println!("{} -> {}", input, censored);
        }
    }

    #[allow(dead_code)]
    fn find_detection(text: &str) {
        let holistic = Censor::from_str(text).analyze();

        if holistic & Type::SPAM.not() != Type::NONE {
            println!("{}", text);

            // There was some non-spam detection.
            let mut start = 0;
            let mut end = text.chars().count();

            while start < end
                && Censor::new(text.chars().skip(start).take(end - start))
                    .analyze()
                    .is(Type::ANY)
            {
                start += 1;
            }
            start = start.saturating_sub(1);
            while start < end
                && Censor::new(text.chars().skip(start).take(end - start))
                    .analyze()
                    .is(Type::ANY)
            {
                end -= 1;
            }
            end += 1;
            for _ in 0..start {
                print!("-");
            }
            for _ in start..end {
                print!("^");
            }
            print!(" ");
            println!(
                "(\"{}\" is {:?})",
                text.chars()
                    .skip(start)
                    .take(end - start)
                    .collect::<String>(),
                holistic
            );
        } else {
            println!("{} ({:?})", text, holistic);
        }
    }

    #[test]
    #[serial]
    fn curated() {
        let mut cases: Vec<(&str, bool, Option<bool>)> = vec![("", false, Some(false))];
        cases.extend(
            include_str!("test_positive.txt")
                .split('\n')
                .filter(|l| !l.is_empty())
                .map(|l| (l, true, Some(false))),
        );
        cases.extend(
            include_str!("test_evasion.txt")
                .split('\n')
                .filter(|l| !l.is_empty() && !l.starts_with('#'))
                .map(|l| (l, true, Some(false))),
        );
        cases.extend(
            include_str!("test_negative.txt")
                .split('\n')
                .filter(|l| !l.is_empty())
                .map(|l| (l, false, None)),
        );
        cases.extend(
            include_str!("safe.txt")
                .split('\n')
                .filter(|l| !l.is_empty() && !l.starts_with('#'))
                .map(|l| (l, false, Some(true))),
        );
        cases.extend(
            include_str!("test_safe.txt")
                .split('\n')
                .filter(|l| !l.is_empty())
                .map(|l| (l, false, Some(true))),
        );

        let mut failures = Vec::new();

        for (case, any_truth, safe_truth) in cases {
            /*
            #[cfg(debug_assertions)]
            println!("Case: \"{}\"", case);
             */

            let typ = Censor::from_str(case).analyze();
            let any = typ.is(Type::ANY);
            let safe = typ.is(Type::SAFE);

            //let (censored, analysis) = Censor::from_str(case).with_censor_threshold(Type::ANY).censor_and_analyze();
            //println!("\"{}\" -> \"{}\" ({}, {})", case, censored, prediction, analysis.is(Type::ANY));

            if any != any_truth {
                find_detection(case);
                failures.push(format!("FAIL: Predicted {:?} for: \"{}\"", typ, case));
            } else if !any_truth {
                // None of the current test cases contain any abusive Unicode characters.
                let censored = case.censor();
                if case != censored {
                    failures.push(format!("Censored: : \"{case}\" -> {censored}"))
                }
            }
            if let Some(safe_truth) = safe_truth {
                if safe != safe_truth {
                    failures.push(format!("FAIL: Predicted safe={} for: \"{}\"", safe, case));
                }
            }
        }

        if !failures.is_empty() {
            for failure in failures {
                println!("{failure}");
            }
            panic!();
        }
    }

    #[test]
    #[serial]
    fn censor() {
        let censored = Censor::from_str("HELLO fučk Shit nudes WORLD!")
            .with_censor_replacement('#')
            .with_censor_first_character_threshold(Type::SEXUAL & Type::SEVERE)
            .censor();

        assert_eq!(censored, "HELLO f### S### ##### WORLD!");

        // Minor mean-ness is not considered inappropriate
        assert_eq!("fcking coward".censor(), "f***** coward");

        let censored = Censor::from_str("卍")
            .with_censor_first_character_threshold(Type::NONE)
            .censor();

        assert_eq!(censored, "*");
    }

    #[test]
    #[serial]
    fn bidirectional() {
        // Censoring removes direction overrides, so that the text output is the text that was analyzed.
        assert_eq!("an toidi", "an \u{202e}toidi".censor());
    }

    #[test]
    #[serial]
    fn analyze() {
        let analysis = Censor::from_str("HELLO fuck shit WORLD!").analyze();

        assert_ne!(analysis, Type::NONE);
        assert!(analysis.is(Type::INAPPROPRIATE));
        assert!(analysis.is(Type::PROFANE));
        assert!(analysis.isnt(Type::SEXUAL & Type::SEVERE));
        assert!(analysis.isnt(Type::OFFENSIVE));
        assert!(analysis.isnt(Type::MEAN));
    }

    /// This exists purely to ensure all the APIs keep compiling.
    #[test]
    #[serial]
    fn apis() {
        "abcd".censor();
        String::from("abcd").censor();
        let _ = "abcd".chars().censor().collect::<String>();
        let (_, _) = Censor::new("abcd".chars())
            .with_censor_replacement('?')
            .censor_and_analyze();
        let mut censor = Censor::from_str("abcd");
        let _ = censor.censor();
        let _ = censor.analyze();
        let (_, _) = Censor::from_str("HELLO crap WORLD!").censor_and_analyze();
    }

    /// The incremental normalization matches normalizing the whole input at once.
    #[test]
    fn normalizer() {
        use super::{filter_char, Normalizer};
        use rand::rngs::StdRng;
        use rand::SeedableRng;
        use unicode_normalization::UnicodeNormalization;

        // ASCII, precomposed letters, combining marks (some reordered), Hangul syllables and jamo
        // (which compose with preceding starters), CJK, kana with (preserved) dakuten, Tibetan
        // vowels (which decompose to non-starters), and banned characters.
        let alphabet: Vec<char> = "aZ !é\u{301}\u{323}\u{338}Å가\u{1100}\u{1161}\u{11A8}中か\u{3099}\u{0F73}\u{0F71}\u{0F72}\u{200B}Ω\u{2126}ё\u{308}\u{202E}"
            .chars()
            .collect();
        let mut rng = StdRng::seed_from_u64(0);
        for _ in 0..100_000 {
            let len = rng.gen_range(0..12);
            let s: String = (0..len)
                .map(|_| alphabet[rng.gen_range(0..alphabet.len())])
                .collect();
            let expected: String = s.chars().nfd().filter(filter_char).nfc().collect();
            let actual: String = Normalizer::new(s.chars()).collect();
            assert_eq!(actual, expected, "{s:?}");
        }
    }

    /// Normalization doesn't read ahead indefinitely (e.g. an endless stream of non-ASCII).
    #[test]
    fn normalizer_streams() {
        use super::Normalizer;
        for c in ['ё', '中', 'é'] {
            let expected = Normalizer::new(std::iter::once(c)).next();
            assert_eq!(Normalizer::new(std::iter::repeat(c)).next(), expected);
        }
        // Also via the public API.
        let mut censor = Censor::new(std::iter::repeat('中'));
        assert_eq!(censor.next(), Some('中'));
    }

    /// Swapping the trie mid-stream would leave matches referring to nodes of the old trie.
    #[test]
    #[should_panic(expected = "with_trie must be called before any processing")]
    fn with_trie_after_processing() {
        let trie: &'static Trie = Box::leak(Box::new(Trie::default()));
        let mut censor = Censor::from_str("hello fu");
        censor.with_trie(trie);
        let _ = censor.next();
        let _ = censor.next();
        censor.with_trie(trie);
    }

    #[test]
    #[serial]
    fn regressions() {
        // Many digits and letters (e.g. "fuuu...111...ck") don't overflow.
        let s = format!("f{}{}ck", "u".repeat(90), "1".repeat(100));
        let _ = s.as_str().is(Type::ANY);

        // Markdown, math, and names aren't self-censored words.
        for clean in [
            "this is **very bold** text",
            "compute x**2 now",
            "I'm in C## class",
            "***Important*** read this",
            "###Heading",
            "***very important*** text",
            "## Heading ##",
            "***Warning!*** read this",
            "***Note:*** read this",
            "compute x**y now",
            "(Montana)",
            "lolll",
            "stop plzzz",
            "BYE(^_^)/~",
            "A(F)K",
            "good(≧∇≦)b",
            "balzz",
        ] {
            assert!(clean.isnt(Type::INAPPROPRIATE), "{clean}");
        }
        for censored in [
            "what the fu** man",
            "f**k",
            "N****r",
            "**Note** what the fu** man",
            "kick ur a**",
            "they ###king insulted me",
            "***ing in C###",
            "s**t",
            "SHUT THE F**",
            "f(u)ck you",
            "sh(i)t",
            "(f)(u)(c)(k)",
            "fuxxx",
            "fuxxxx",
            "(b)(i)(t)(c)(h)",
        ] {
            assert!(censored.is(Type::PROFANE), "{censored}");
        }

        // A closing parenthesis still ends words.
        for (bare, parenthesized) in [("dumbas", "(dumbas)"), ("mastrbation", "(mastrbation)")] {
            assert!(bare.is(Type::INAPPROPRIATE), "{bare}");
            assert!(parenthesized.is(Type::INAPPROPRIATE), "{parenthesized}");
        }
        // Including nested or after an empty pair.
        for nested in ["(see (x) dumbas)", "()dumbas)", "(a (b) (c) dumbas)"] {
            assert!(nested.is(Type::INAPPROPRIATE), "{nested}");
        }

        // A correctly spelled word isn't read as a longer word missing its last letter.
        for text in ["erotic", "erotic novel"] {
            let analysis = Censor::from_str(text).analyze();
            assert!(analysis.is(Type::SEXUAL & Type::MODERATE), "{text}");
            assert!(analysis.isnt(Type::SEXUAL & Type::SEVERE), "{text}");
            assert!(analysis.isnt(Type::EVASIVE), "{text}");
        }
        assert!("dumbas".is(Type::INAPPROPRIATE));

        // A banned character doesn't prevent Hangul jamo from composing.
        let normalized: String =
            super::Normalizer::new("\u{1100}\u{202E}\u{1161}".chars()).collect();
        assert_eq!(normalized, "가");
    }

    #[test]
    #[serial]
    fn levels() {
        assert!("poo".is(Type::PROFANE & Type::MILD));
        assert!("poo".is(Type::PROFANE & Type::MILD_OR_HIGHER));
        assert!("poo".isnt(Type::PROFANE & Type::MODERATE));
        assert!("poo".isnt(Type::PROFANE & Type::MODERATE_OR_HIGHER));
        assert!("poo".isnt(Type::PROFANE & Type::SEVERE));
        assert!("shit".is(Type::PROFANE & Type::MODERATE));
        assert!("shit".is(Type::PROFANE & Type::MILD_OR_HIGHER));
        assert!("shit".is(Type::PROFANE & Type::MODERATE_OR_HIGHER));
        assert!("shit".isnt(Type::PROFANE & Type::MILD));
        assert!("shit".isnt(Type::PROFANE & Type::SEVERE));
        assert!("i hope you die".is(Type::MEAN & Type::SEVERE));
        assert!("i hope you die".is(Type::MEAN & Type::MILD_OR_HIGHER));
        assert!("i hope you die".is(Type::MEAN & Type::MODERATE_OR_HIGHER));
        assert!("i hope you die".isnt(Type::MEAN & Type::MILD));
        assert!("i hope you die".isnt(Type::MEAN & Type::MODERATE));
        assert!("You said your mother only smiled on her TV show".isnt(
            Type::PROFANE
                | Type::OFFENSIVE
                | Type::SEXUAL & Type::MODERATE_OR_HIGHER
                | Type::MEAN & Type::SEVERE
        ));
    }

    #[test]
    #[serial]
    fn repetitions_non_safe() {
        assert!("hello".is(Type::SAFE));
        assert!("helllo".is(Type::SAFE));
        assert!("hellllllllo".isnt(Type::SAFE));
    }

    #[test]
    #[serial]
    #[cfg(not(debug_assertions))]
    fn accuracy() {
        fn rustrict(s: &str) -> bool {
            s.is(Type::ANY)
        }

        #[allow(dead_code)]
        fn rustrict_old(s: &str) -> bool {
            rustrict_old::CensorStr::is(s, rustrict_old::Type::ANY)
        }

        fn censor(s: &str) -> bool {
            use censor_crate::*;
            let filter = Standard + Sex + Zealous;
            filter.check(s)
        }

        let mut stfu_filter = stfu_crate::types::OwnedFilter::default();
        use stfu_crate::word_lists::severity::{MILD, SEVERE, STRONG};
        stfu_filter.add_slice(&MILD);
        stfu_filter.add_slice(&STRONG);
        stfu_filter.add_slice(&SEVERE);

        let stfu = |s: &str| -> bool { stfu_filter.filter_string(s).is_some() };

        println!("| Crate | Positive Accuracy | Negative Accuracy | Time |");
        println!("|-------|-------------------|-------------------|------|");
        print_accuracy(
            "https://crates.io/crates/rustrict",
            rustrict,
            false, // true,
            Some(rustrict_old as fn(&str) -> bool).filter(|_| std::env::var("COMPARE").is_ok()),
        );
        print_accuracy("https://crates.io/crates/censor", censor, false, None);
        print_accuracy("https://crates.io/crates/stfu", stfu, false, None);

        let better_profanity = better_profanity_crate::Profanity::new();
        print_accuracy(
            "https://crates.io/crates/better-profanity",
            |s: &str| better_profanity.contains_profanity(s),
            false,
            None,
        );

        let badwords = badwords_core_crate::ProfanityFilter::builder()
            .embedded()
            .languages(["en"])
            .build()
            .unwrap();
        let badwords_options = badwords_core_crate::Options::new();
        print_accuracy(
            "https://crates.io/crates/badwords-core",
            |s: &str| badwords.is_profane(s, badwords_options),
            false,
            None,
        );

        let profanite = profanite_core_crate::Profanite::builder().build().unwrap();
        print_accuracy(
            "https://crates.io/crates/profanite-core",
            |s: &str| profanite.contains_profanity(s),
            false,
            None,
        );
    }

    #[allow(dead_code)]
    fn print_accuracy(
        link: &str,
        checker: impl Fn(&str) -> bool,
        find_detections: bool,
        compare_to: Option<fn(&str) -> bool>,
    ) {
        let start = Instant::now();
        let (_total, positive, negative) = accuracy_of(checker, find_detections, compare_to);
        println!(
            "| [{}]({}) | {:.2}% | {:.2}% | {:.2}s |",
            link.split('/').last().unwrap(),
            link,
            positive * 100.0,
            negative * 100.0,
            start.elapsed().as_secs()
        );
    }

    #[allow(dead_code)]
    fn accuracy_of(
        checker: impl Fn(&str) -> bool,
        find_detections: bool,
        compare_to: Option<fn(&str) -> bool>,
    ) -> (f32, f32, f32) {
        let file = File::open("test.csv").unwrap();
        let reader = BufReader::new(file);
        let mut csv = csv::Reader::from_reader(reader);

        let mut correct_positive = 0;
        let mut correct_negative = 0;
        let mut total_positive = 0;
        let mut total_negative = 0;

        for line in csv.records().take(100000) {
            let record = line.unwrap();
            let truth = record[0].parse::<i8>().unwrap() == 1;
            let text = &record[1];
            let prediction = checker(text);
            //assert_eq!(is(text), is(text), "With ({})", text);
            if prediction == truth {
                if truth {
                    correct_positive += 1;
                } else {
                    correct_negative += 1;
                }
            } else if find_detections && text.len() < 100 {
                println!("{}: {}", truth, text);
                if prediction {
                    find_detection(text);
                }
            }
            if let Some(checker) = compare_to {
                let compare_prediction = checker(text);
                if prediction != compare_prediction && text.len() < 100 {
                    println!("COMPARISON: On \"{}\", output {} instead", text, prediction);
                }
            }
            if truth {
                total_positive += 1;
            } else {
                total_negative += 1;
            }
        }

        (
            (correct_positive + correct_negative) as f32 / (total_positive + total_negative) as f32,
            correct_positive as f32 / total_positive as f32,
            correct_negative as f32 / total_negative as f32,
        )
    }

    #[test]
    #[serial]
    fn devanagari() {
        println!("f\u{0900}u\u{0900}c\u{0900}k");
        const TEST: &'static str = "हत्यारा मकसहूद भाई तुम बड़ा मस्त काम करती।";
        assert!(should_skip_censor(TEST));
        assert_eq!(TEST, TEST.censor());
    }

    #[test]
    #[serial]
    fn pancakes() {
        assert_eq!(
            "🥞",
            std::str::from_utf8(&[240, 159, 165, 158]).unwrap().censor()
        );
    }

    #[test]
    #[serial]
    fn japanese_diacritics_preserved() {
        assert_eq!("パピプペポ", "パピプペポ".censor());
        assert_eq!("バビブベボ", "バビブベボ".censor());
        assert_eq!("ぱぴぷぺぽ", "ぱぴぷぺぽ".censor());
        assert_eq!("ばびぶべぼ", "ばびぶべぼ".censor());
    }

    /// Inputs that were found (by `examples/adversarial.rs`) to maximize latency, one JSON string
    /// per line. Before matches were bounded, some of these took >150ms (for 512 bytes).
    fn adversarial_inputs() -> Vec<String> {
        include_str!("test_adversarial.txt")
            .lines()
            .filter(|l| !l.is_empty())
            .map(|l| serde_json::from_str(l).unwrap())
            .collect()
    }

    /// Minimum time (to reduce noise) to censor and analyze the input.
    #[allow(dead_code)]
    fn time_censor(s: &str) -> Duration {
        (0..5)
            .map(|_| {
                let now = Instant::now();
                test::black_box(Censor::from_str(test::black_box(s)).censor_and_analyze());
                now.elapsed()
            })
            .min()
            .unwrap()
    }

    #[allow(dead_code)]
    fn repeat_to_len(pattern: &str, len: usize) -> String {
        let mut ret = String::with_capacity(len + 8);
        for c in pattern.chars().cycle() {
            if ret.len() >= len {
                break;
            }
            ret.push(c);
        }
        ret
    }

    #[test]
    #[serial]
    fn adversarial_regression() {
        // Run in debug mode too, for the sake of `debug_assert`s.
        for input in adversarial_inputs() {
            let (censored, _) = Censor::from_str(&input).censor_and_analyze();
            assert_eq!(censored.chars().count(), input.chars().count());
        }
    }

    #[test]
    #[serial]
    #[cfg(not(debug_assertions))]
    fn adversarial_latency() {
        let _ = time_censor("warm up the lazy statics");
        let mut worst = Duration::ZERO;
        for input in adversarial_inputs() {
            assert!(input.len() <= 512);
            let elapsed = time_censor(&input);
            println!("{:?} for {:?}", elapsed, input);
            worst = worst.max(elapsed);
        }
        println!("worst adversarial latency: {worst:?}");
        assert!(worst < Duration::from_millis(5), "{worst:?}");
    }

    /// Validates that the time complexity is `O(N)` in the length of the input, even for
    /// adversarial inputs.
    #[test]
    #[serial]
    #[cfg(not(debug_assertions))]
    fn linear_time_complexity() {
        let _ = time_censor("warm up the lazy statics");
        let mut patterns = adversarial_inputs();
        patterns.extend(
            [
                "1959 1960 1961 1962 ",
                "1@1@",
                "f u c k ",
                "fuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuck ",
                "ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff",
                "* * * * * ",
                "*",
                "a",
                ".",
                "hello world, this is a normal sentence. ",
            ]
            .map(String::from),
        );
        let lens = [1_000usize, 10_000, 100_000];
        for pattern in patterns {
            let ns_per_byte: Vec<f64> = lens
                .iter()
                .map(|&len| {
                    let input = repeat_to_len(&pattern, len);
                    time_censor(&input).as_nanos() as f64 / input.len() as f64
                })
                .collect();
            println!("{ns_per_byte:?} ns/byte for {pattern:?}");
            // Linear means per-byte time shouldn't grow with length. Allow for noise, cache
            // effects, and fixed costs.
            let small = ns_per_byte[0].max(ns_per_byte[1]);
            let large = ns_per_byte[2];
            assert!(
                large < small * 3.0 + 100.0,
                "{pattern:?} isn't linear: {ns_per_byte:?} ns/byte at {lens:?} bytes"
            );
            // Absolute bound on per-byte time (well above what's actually needed).
            assert!(
                large < 20_000.0,
                "{pattern:?} too slow: {ns_per_byte:?} ns/byte at {lens:?} bytes"
            );
        }
    }

    #[test]
    #[serial]
    fn bandwidth() {
        let file = File::open("test.csv").unwrap();
        let total_len = file.metadata().unwrap().len() as usize;
        let reader = BufReader::new(file);
        let mut csv = csv::Reader::from_reader(reader);

        let mut text = String::with_capacity(total_len);

        for line in csv.records().take(100000) {
            let record = line.unwrap();
            text.push_str(&record[1]);
        }

        for power in 1..16 {
            let len = 2usize.pow(power);

            if len > text.len() {
                break;
            }

            let now = Instant::now();

            let (_, _) = Censor::from_str(&text[0..len]).censor_and_analyze();

            let elapsed = now.elapsed();

            println!(
                "{}, {}, {}",
                len,
                elapsed.as_secs_f32(),
                len as f32 / elapsed.as_secs_f32() / 1000.0 / 1000.0
            );
        }
    }

    #[cfg(feature = "customize")]
    #[test]
    #[serial]
    #[allow(deprecated)]
    fn customize() {
        use crate::add_word;

        let test_profanity = "thisisafakeprofanityfortesting";
        let test_profanity_issue_7 = "плохоеслово";
        let test_safe = "thisisafakesafewordfortesting";

        // SAFETY: Tests are run serially, so concurrent mutation is avoided.
        unsafe {
            add_word(test_profanity, Type::PROFANE & Type::SEVERE);
            add_word(test_profanity_issue_7, Type::PROFANE & Type::SEVERE);
            add_word(test_safe, Type::SAFE);
        }

        assert!(test_profanity.is(Type::PROFANE & Type::SEVERE));
        assert!(test_profanity_issue_7.is(Type::PROFANE & Type::SEVERE));
        assert!(test_safe.is(Type::SAFE));

        unsafe {
            add_word(test_profanity, Type::NONE);
        }

        assert!(test_profanity.isnt(Type::PROFANE));
    }

    #[cfg(feature = "serde")]
    #[test]
    #[serial]
    fn serde() {
        let large = Trie::default();
        let bc = bincode::serialize(&large).unwrap();
        let json = serde_json::to_string(&large).unwrap();
        println!("large bincode {}, large json {}", bc.len(), json.len());

        let mut trie = Trie::new();
        trie.set("squeak", Type::SPAM & Type::MILD);
        trie.set("squirrel", Type::SAFE);

        let bc = bincode::serialize(&trie).unwrap();
        println!("smol bincode (len {}): {bc:?}", bc.len());
        let json = serde_json::to_string(&trie).unwrap();
        println!("smol json (len {}): {json}", json.len());
    }

    #[allow(soft_unstable)]
    #[bench]
    fn bench_is_inappropriate(b: &mut Bencher) {
        b.iter(|| test::black_box("hello fuck world shit").is_inappropriate());
    }

    #[allow(soft_unstable)]
    #[bench]
    fn bench_is_inappropriate_long(b: &mut Bencher) {
        b.iter(|| test::black_box("hello fuck world shit hello fuck world shit hello fuck world shit hello fuck world shit hello fuck world shit hello fuck world shit hello fuck world shit").is_inappropriate());
    }

    #[allow(soft_unstable)]
    #[bench]
    fn bench_censor(b: &mut Bencher) {
        b.iter(|| test::black_box("hello fuck world shit").censor());
    }
}
