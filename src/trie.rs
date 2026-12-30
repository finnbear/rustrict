use crate::feature_cell::FeatureCell;
use crate::mtch::{MIN_DELETION_DEPTH, MIN_DELETION_WORD_DEPTH};
use crate::screen::Screen;
use crate::Type;
use lazy_static::lazy_static;
use std::ops::Deref;
use std::sync::OnceLock;

lazy_static! {
    pub(crate) static ref TRIE: FeatureCell<Trie> = FeatureCell::new(
        include_str!("profanity.csv")
            .lines()
            .skip(1)
            .map(|line| {
                let mut split = line.split(',');
                (
                    split.next().unwrap(),
                    Type::from_weights(
                        &[0; Type::WEIGHT_COUNT]
                            .map(|_| split.next().expect(line).parse().unwrap()),
                    ),
                )
            })
            .chain(
                include_str!("safe.txt")
                    .lines()
                    .filter(|line| !line.is_empty() && !line.starts_with('#'))
                    .map(|line| { (line, Type::SAFE) })
            )
            .chain(
                include_str!("false_positives.txt")
                    .lines()
                    .filter(|line| !line.is_empty())
                    .map(|line| { (line, Type::NONE) })
            )
            .collect()
    );
}

/// Efficiently stores profanity, false positives, and safe words.
///
/// Nodes are stored in an arena (the root is at index 0). The children of each node are stored
/// contiguously, sorted by `child_order`, so that the position of a child follows from the bit mask
/// of the codes (see `char_code`) of all children.
#[derive(Clone, Debug)]
pub struct Trie {
    nodes: Vec<Node>,
    /// The part of each node that is needed most often (see [`HotNode`]), in a parallel array.
    hot: Vec<HotNode>,
    /// Lazily created, and discarded upon modification.
    screen: OnceLock<Screen>,
}

/// Index of the root node.
pub(crate) const ROOT: u32 = 0;

/// Sentinel for the absence of a child (the root can never be a child).
pub(crate) const NONE: u32 = ROOT;

/// Maximum index of a node, such that indices fit in 31 bits (see [`Match::key`](crate::mtch::Match::key)).
pub(crate) const MAX_NODE_INDEX: u32 = (u32::MAX >> 1) - 1;

/// The [`char_code`] shared by all characters without their own, which are rare in the trie.
pub(crate) const OTHER_CODE: u8 = 63;

/// The [`char_code`] of a space.
pub(crate) const SPACE_CODE: u8 = 0;

const CHAR_CODES: [u8; 128] = {
    let mut table = [OTHER_CODE; 128];
    let mut code = 0;
    let mut c = 0u8;
    while c < 128 {
        // Printable, except for uppercase letters and a few symbols.
        if matches!(c, b' '..=b'@' | b'\\' | b'_' | b'a'..=b'z' | b'|') {
            table[c as usize] = code;
            code += 1;
        }
        c += 1;
    }
    assert!(code <= OTHER_CODE);
    assert!(table[b' ' as usize] == SPACE_CODE);
    table
};

/// Maps a character to one of 64 codes, such that a set of characters can be approximated by a
/// 64-bit mask. Common characters have their own code, and the rest share [`OTHER_CODE`].
#[inline(always)]
pub(crate) fn char_code(c: char) -> u8 {
    if c.is_ascii() {
        CHAR_CODES[c as usize]
    } else {
        OTHER_CODE
    }
}

/// The bit mask of the [`char_code`] of `c`.
#[inline(always)]
pub(crate) fn char_mask(c: char) -> u64 {
    1 << char_code(c)
}

/// Children are sorted by this key: those with their own [`char_code`], then the rest.
fn child_order(c: char) -> (u8, char) {
    (char_code(c), c)
}

/// The part of a [`Node`] needed to consider a match at the node, which is small enough that
/// several fit in a cache line.
#[derive(Copy, Clone, Debug, PartialEq)]
#[repr(align(16))]
pub(crate) struct HotNode {
    /// Union of the [`char_mask`] of each child.
    pub child_mask: u64,
    /// See [`Node::first_child`].
    first_child: u32,
    /// The [`char_code`] of [`Node::last`] (unspecified for the root).
    pub last_code: u8,
    /// The least significant byte of [`Node::last`] (zero for the root).
    pub last_byte: u8,
    /// See [`Node::depth`].
    pub depth: u8,
    /// Bitwise OR of [`HotNode::WORD`], [`HotNode::DELETABLE`], [`HotNode::END_DELETABLE`], and
    /// [`HotNode::PROFANE`].
    pub flags: u8,
}

impl HotNode {
    /// See [`Node::word`].
    pub const WORD: u8 = 1 << 0;
    /// Whether matches at the node may skip a missing character (see [`Node::deletable`]).
    pub const DELETABLE: u8 = 1 << 1;
    /// Whether matches at the node may skip the last character of a word (see [`Node::deletable`]).
    pub const END_DELETABLE: u8 = 1 << 2;
    /// See [`Node::profane`].
    pub const PROFANE: u8 = 1 << 3;

    /// Corresponds to a node that isn't used.
    const UNUSED: Self = Self {
        child_mask: 0,
        first_child: NONE,
        last_code: OTHER_CODE,
        last_byte: 0,
        depth: 0,
        flags: 0,
    };
}

const _: () = assert!(std::mem::size_of::<HotNode>() == 16);

impl Default for Trie {
    fn default() -> Self {
        TRIE.deref().deref().clone()
    }
}

#[derive(Clone, Debug)]
pub(crate) struct Node {
    /// Index of the first child. Children are contiguous.
    first_child: u32,
    /// Number of children.
    num_children: u32,
    pub word: bool,
    /// word contains space.
    pub contains_space: bool,
    pub typ: Type,
    pub depth: u8,
    /// Character from parent to self.
    pub last: Option<char>,
    /// Whether the characters from the root to self are all the same (e.g. "kkk"). Such words
    /// shouldn't match within a longer run of their character (see [`PendingCommit::end_repeated`](crate::mtch::PendingCommit::end_repeated)).
    pub uniform: bool,
    /// Whether self or a descendant is a [deletable word](Node::is_deletable_word). Only matches
    /// at such nodes may skip a missing character (see
    /// [`Match::deletions`](crate::mtch::Match::deletions)).
    pub deletable: bool,
    /// Whether self or a descendant is an inappropriate word, as opposed to only safe words and
    /// false positives.
    pub profane: bool,
    /// Whether the number of (contiguous) nodes reserved for children is `num_children` rounded up to
    /// a power of two, as opposed to exactly `num_children`.
    spare: bool,
    /// Hash of the characters from the root to self (see [`Node::extend_path`]), which (unlike
    /// the address of the node) deterministically identifies the node.
    pub path: u64,
    #[cfg(feature = "trace")]
    pub trace: String,
}

#[cfg(not(feature = "trace"))]
const _: () = assert!(std::mem::size_of::<Node>() == 32);

impl Node {
    fn new(
        depth: u8,
        last: Option<char>,
        uniform: bool,
        path: u64,
        #[allow(unused)] trace: &str,
    ) -> Self {
        Self {
            first_child: NONE,
            num_children: 0,
            word: false,
            contains_space: false,
            typ: Type::NONE,
            depth,
            last,
            uniform,
            deletable: false,
            profane: false,
            spare: false,
            path,
            #[cfg(feature = "trace")]
            trace: trace.to_owned(),
        }
    }

    /// Whether self is a word that may be matched despite a missing character (e.g.
    /// "masturbaton"): a long, single, non-evasive word that is at least moderately inappropriate.
    /// Phrases (and words that must begin a word), evasive words (themselves misspellings), and
    /// mild words are excluded, as they are more likely to coincide with innocuous input.
    pub(crate) fn is_deletable_word(&self) -> bool {
        self.word
            && self.depth >= MIN_DELETION_WORD_DEPTH
            && !self.contains_space
            && self.typ.isnt(Type::EVASIVE)
            && self.typ.is(Type::MODERATE_OR_HIGHER)
    }

    /// Whether the child for `c` would be [`Node::uniform`].
    fn child_is_uniform(&self, c: char) -> bool {
        self.depth == 0 || (self.uniform && self.last == Some(c))
    }

    fn extend_path(path: u64, c: char) -> u64 {
        (path ^ c as u64).wrapping_mul(0x100000001b3).rotate_left(5)
    }

    #[inline(always)]
    fn children(&self) -> std::ops::Range<usize> {
        let start = self.first_child as usize;
        start..start + self.num_children as usize
    }
}

impl Trie {
    /// Empty.
    pub fn new() -> Self {
        let mut ret = Self {
            nodes: Vec::new(),
            hot: Vec::new(),
            screen: OnceLock::new(),
        };
        ret.push(Node::new(0, None, false, 0, ""));
        ret.update_all_hot();
        ret
    }

    /// Returns the node at `index` (e.g. returned by [`Trie::child`]).
    #[inline(always)]
    pub(crate) fn node(&self, index: u32) -> &Node {
        &self.nodes[index as usize]
    }

    /// Returns the frequently needed part of the node at `index`.
    #[inline(always)]
    pub(crate) fn hot(&self, index: u32) -> &HotNode {
        &self.hot[index as usize]
    }

    /// Returns the index of the child of the node at `index` for `c`, or [`NONE`].
    #[inline(always)]
    pub(crate) fn child_index(&self, index: u32, c: char) -> u32 {
        let node = self.hot(index);
        let mask = char_mask(c);
        if node.child_mask & mask == 0 {
            return NONE;
        }
        // Children are sorted by code, so those with lesser codes come first.
        let lesser = node.child_mask & (mask - 1);
        // Usually there are none, in which case avoid counting (slow without special instructions).
        let child = node.first_child + if lesser == 0 { 0 } else { lesser.count_ones() };
        if mask != 1 << OTHER_CODE {
            child
        } else {
            self.other_child_index(index, child, c)
        }
    }

    /// Like [`Trie::child_index`], for a character with [`OTHER_CODE`], given the index of the first
    /// child of the node with that code.
    #[inline(never)]
    fn other_child_index(&self, index: u32, first: u32, c: char) -> u32 {
        let range = first as usize..self.node(index).children().end;
        match self.nodes[range].binary_search_by_key(&Some(c), |node| node.last) {
            Ok(i) => first + i as u32,
            Err(_) => NONE,
        }
    }

    /// Whether the root has a child for `c`.
    #[inline(always)]
    pub(crate) fn root_has_child(&self, c: char) -> bool {
        self.child_index(ROOT, c) != NONE
    }

    /// Returns the index of the child of the node at `index` for `c`, and the child itself, if
    /// any.
    #[inline(always)]
    pub(crate) fn child(&self, index: u32, c: char) -> Option<(u32, &Node)> {
        let index = self.child_index(index, c);
        if index == NONE {
            None
        } else {
            Some((index, &self.nodes[index as usize]))
        }
    }

    /// Returns the indices of the children of `node` (which must belong to this trie), and the
    /// children themselves.
    #[inline]
    pub(crate) fn children<'a>(
        &'a self,
        node: &Node,
    ) -> impl Iterator<Item = (u32, &'a Node)> + 'a {
        node.children()
            .map(move |index| (index as u32, &self.nodes[index]))
    }

    /// Returns the [`Screen`] of the words in the trie.
    #[inline]
    pub(crate) fn screen(&self) -> &Screen {
        self.screen.get_or_init(|| Screen::new(self))
    }

    /// Calls `f` with each word, without any leading space, and the index of its node.
    pub(crate) fn for_each_word(&self, mut f: impl FnMut(&[char], u32)) {
        let mut word = Vec::new();
        // Nodes to visit, and the length of the word leading to the parent of each.
        let mut stack = vec![(ROOT, 0)];
        while let Some((index, parent_len)) = stack.pop() {
            let node = self.node(index);
            word.truncate(parent_len);
            word.extend(node.last);
            if node.word {
                f(&word, index);
            }
            stack.extend(node.children().map(|child| (child as u32, word.len())));
        }
    }

    /// Allows direct mutable access to the global default trie of words.
    ///
    /// Prefer the safe API `Censor::with_trie`.
    ///
    /// # Safety
    ///
    /// You must manually avoid concurrent access/censoring.
    #[cfg(feature = "customize")]
    #[cfg_attr(doc, doc(cfg(feature = "customize")))]
    pub unsafe fn customize_default() -> &'static mut Self {
        TRIE.get_mut()
    }

    /// Adds a word, with the given type. The type can be `Type::SAFE`, or a combination of `Type::PROFANE`,
    /// `Type::Sexual`, `Type::Offensive`, `Type::Mean`, `Type::Mild`, `Type::Moderate`, and `Type::Severe`,
    /// but NOT both (can't be safe and unsafe).
    ///
    /// It is recommended to use all lower-case, which will match both cases. Upper-case characters will
    /// only match upper-case.
    ///
    /// # Warning
    ///
    /// Any profanity words added this way will not support false positives. For example, if you add the word
    /// "field," you can expect "cornfield" to be detected as well, unless you call `add_word("cornfield", Type::None)`.
    pub fn set(&mut self, word: &str, typ: Type) {
        let path = self.add(word, typ, true);
        // Any others are unused.
        self.hot.resize(self.nodes.len(), HotNode::UNUSED);
        for index in path {
            self.hot[index as usize] = self.new_hot(index as usize);
            for child in self.nodes[index as usize].children() {
                self.hot[child] = self.new_hot(child);
            }
        }
    }

    fn push(&mut self, node: Node) -> u32 {
        let index = u32::try_from(self.nodes.len())
            .ok()
            .filter(|&index| index <= MAX_NODE_INDEX)
            .expect("too many trie nodes");
        self.nodes.push(node);
        index
    }

    /// The [`HotNode`] corresponding to the node at `index`.
    fn new_hot(&self, index: usize) -> HotNode {
        let node = &self.nodes[index];
        HotNode {
            child_mask: self
                .nodes
                .get(node.children())
                // Out of bounds if there are no children.
                .unwrap_or_default()
                .iter()
                .filter_map(|child| child.last)
                .fold(0, |mask, c| mask | char_mask(c)),
            first_child: node.first_child,
            last_code: node.last.map_or(OTHER_CODE, char_code),
            last_byte: node.last.map_or(0, |c| c as u32 as u8),
            depth: node.depth,
            flags: [
                (node.word, HotNode::WORD),
                (
                    node.deletable && node.depth >= MIN_DELETION_DEPTH,
                    HotNode::DELETABLE,
                ),
                (
                    node.deletable && node.depth.saturating_add(1) >= MIN_DELETION_WORD_DEPTH,
                    HotNode::END_DELETABLE,
                ),
                (node.profane, HotNode::PROFANE),
            ]
            .into_iter()
            .filter(|&(condition, _)| condition)
            .fold(0, |flags, (_, flag)| flags | flag),
        }
    }

    /// Must be called after modifying many nodes.
    fn update_all_hot(&mut self) {
        self.hot = (0..self.nodes.len()).map(|i| self.new_hot(i)).collect();
    }

    /// Returns the index of the child of node `parent` for `c`, creating it if necessary.
    ///
    /// May move the existing children of `parent` (but no other nodes).
    fn child_or_insert(&mut self, parent: u32, c: char, trace: &str) -> u32 {
        let node = &self.nodes[parent as usize];
        let range = node.children();
        let i = match self.nodes[range.clone()]
            .binary_search_by_key(&Some(child_order(c)), |node| node.last.map(child_order))
        {
            Ok(i) => return (range.start + i) as u32,
            Err(i) => i,
        };
        let depth = node.depth.saturating_add(1);
        let uniform = node.child_is_uniform(c);
        let path = Node::extend_path(node.path, c);
        let len = node.num_children;
        if !node.spare || len.is_power_of_two() {
            // Move the children to the end, with room to grow. The old space is wasted, which
            // is fine for the (rare) case of modification after construction (the trie is
            // compacted after construction).
            let new_capacity = (len + 1).next_power_of_two();
            let new_start = u32::try_from(self.nodes.len()).expect("too many trie nodes");
            for j in range.clone() {
                self.push(self.nodes[j].clone());
            }
            for _ in len..new_capacity {
                self.push(Node::new(0, None, false, 0, ""));
            }
            let node = &mut self.nodes[parent as usize];
            node.first_child = new_start;
            node.spare = true;
        }
        let node = &mut self.nodes[parent as usize];
        node.num_children += 1;
        let start = node.first_child as usize;
        let end = start + node.num_children as usize;
        self.nodes[start + i..end].rotate_right(1);
        self.nodes[start + i] = Node::new(depth, Some(c), uniform, path, trace);
        (start + i) as u32
    }

    /// Returns the index of each node on the path to the word, starting from the root. Afterwards, the
    /// [`HotNode`]s of these, and of their children (which may have moved), must be updated.
    fn add(&mut self, mut word: &str, typ: Type, overwrite: bool) -> Vec<u32> {
        self.screen = OnceLock::new();
        let mut current = 0u32;
        // Inserting a child only moves the children of its parent, never the nodes on the path.
        let mut path = vec![current];
        let mut contains_space = false;
        if word.starts_with(' ') {
            // Chomp the first space, since what we actually want is to only match separate
            // strings, not only strings that start with a space character.
            contains_space = true;
            word = word.trim_start_matches(' ');
        }
        for (byte_index, c) in word.char_indices() {
            contains_space |= c == ' ';
            current = self.child_or_insert(current, c, &word[..byte_index + c.len_utf8()]);
            path.push(current);
        }
        let current = &mut self.nodes[current as usize];
        current.word = true;
        if overwrite {
            current.typ = typ;
            current.contains_space = contains_space;
        } else {
            current.typ |= typ;
            current.contains_space |= contains_space;
        }
        debug_assert!(
            !(current.typ.is(Type::ANY) && current.typ.is(Type::SAFE)),
            "if word is Type::SAFE, it cannot be anything else"
        );
        // Not unset if the word is later overwritten, which only costs a little performance (and
        // affects which matches are evicted).
        let deletable = current.is_deletable_word();
        let profane = current.typ.is(Type::ANY);
        for &index in &path {
            let node = &mut self.nodes[index as usize];
            node.deletable |= deletable;
            node.profane |= profane;
        }
        path
    }

    /// Lays out the nodes in breadth-first order, without wasted space, which improves locality.
    fn compact(&mut self) {
        let mut nodes = Vec::with_capacity(self.nodes.len());
        nodes.push(self.nodes[0].clone());
        // `old[i]` is the old index of the node at new index `i`.
        let mut old = vec![0usize];
        let mut i = 0;
        while i < nodes.len() {
            let range = self.nodes[old[i]].children();
            let first_child = if range.is_empty() {
                NONE
            } else {
                nodes.len() as u32
            };
            let node: &mut Node = &mut nodes[i];
            node.first_child = first_child;
            node.spare = false;
            for j in range {
                nodes.push(self.nodes[j].clone());
                old.push(j);
            }
            i += 1;
        }
        // The capacity included the wasted space.
        nodes.shrink_to_fit();
        self.nodes = nodes;
        self.update_all_hot();
    }
}

impl FromIterator<(&'static str, Type)> for Trie {
    fn from_iter<T: IntoIterator<Item = (&'static str, Type)>>(iter: T) -> Self {
        let mut ret = Self::new();
        for (word, typ) in iter.into_iter() {
            ret.add(word, typ, false);
        }
        ret.compact();
        ret
    }
}

/// Serializes and deserializes in the same format as the former nested (non-arena) representation:
/// `{ root: { children: { char: Node, .. }, word, contains_space, typ, depth, last } }`.
#[cfg(feature = "serde")]
mod serde_impl {
    use super::{child_order, Node, Trie};
    use crate::{Map, Type};
    use serde::ser::{SerializeMap, SerializeStruct};
    use serde::{Deserialize, Deserializer, Serialize, Serializer};

    #[derive(Copy, Clone)]
    struct NodeRef<'a> {
        trie: &'a Trie,
        index: usize,
    }

    struct ChildrenRef<'a>(NodeRef<'a>);

    impl Serialize for ChildrenRef<'_> {
        fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
            let NodeRef { trie, index } = self.0;
            let range = trie.nodes[index].children();
            let mut map = serializer.serialize_map(Some(range.len()))?;
            for index in range {
                let c = trie.nodes[index].last.expect("child has a character");
                map.serialize_entry(&c, &NodeRef { trie, index })?;
            }
            map.end()
        }
    }

    impl Serialize for NodeRef<'_> {
        fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
            let node = &self.trie.nodes[self.index];
            let fields = 6 + cfg!(feature = "trace") as usize;
            let mut s = serializer.serialize_struct("Node", fields)?;
            s.serialize_field("children", &ChildrenRef(*self))?;
            s.serialize_field("word", &node.word)?;
            s.serialize_field("contains_space", &node.contains_space)?;
            s.serialize_field("typ", &node.typ)?;
            s.serialize_field("depth", &node.depth)?;
            s.serialize_field("last", &node.last)?;
            #[cfg(feature = "trace")]
            s.serialize_field("trace", &node.trace)?;
            s.end()
        }
    }

    impl Serialize for Trie {
        fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
            let mut s = serializer.serialize_struct("Trie", 1)?;
            s.serialize_field(
                "root",
                &NodeRef {
                    trie: self,
                    index: 0,
                },
            )?;
            s.end()
        }
    }

    #[derive(Deserialize)]
    #[serde(rename = "Node")]
    struct OwnedNode {
        children: Map<char, OwnedNode>,
        word: bool,
        contains_space: bool,
        typ: Type,
        depth: u8,
        last: Option<char>,
        #[cfg(feature = "trace")]
        trace: String,
    }

    impl OwnedNode {
        /// Converts to [`Node`], without children.
        fn to_node(&self, uniform: bool, path: u64) -> Node {
            Node {
                first_child: super::NONE,
                num_children: 0,
                word: self.word,
                contains_space: self.contains_space,
                typ: self.typ,
                depth: self.depth,
                last: self.last,
                uniform,
                deletable: false, // see below.
                profane: false,   // see below.
                spare: false,
                path,
                #[cfg(feature = "trace")]
                trace: self.trace.clone(),
            }
        }
    }

    #[derive(Deserialize)]
    #[serde(rename = "Trie")]
    struct OwnedTrie {
        root: OwnedNode,
    }

    impl<'de> Deserialize<'de> for Trie {
        fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
            let owned = OwnedTrie::deserialize(deserializer)?;
            let mut trie = Trie::new();
            trie.nodes[0] = owned.root.to_node(false, 0);
            // Breadth-first, so that the children of each node are contiguous.
            let mut queue = std::collections::VecDeque::from([(owned.root, 0usize)]);
            while let Some((owned, index)) = queue.pop_front() {
                let mut children: Vec<(char, OwnedNode)> = owned.children.into_iter().collect();
                children.sort_unstable_by_key(|&(c, _)| child_order(c));
                let n = u32::try_from(children.len()).expect("too many trie nodes");
                let first_child = if n == 0 {
                    super::NONE
                } else {
                    trie.nodes.len() as u32
                };
                let node = &mut trie.nodes[index];
                let path = node.path;
                let parent = node.clone();
                node.first_child = first_child;
                node.num_children = n;
                for (c, child) in children {
                    let mut node =
                        child.to_node(parent.child_is_uniform(c), Node::extend_path(path, c));
                    // Redundant with the key, which lookups must agree with.
                    node.last = Some(c);
                    let child_index = trie.push(node);
                    queue.push_back((child, child_index as usize));
                }
            }
            // Children follow their parents (breadth-first), so a reverse pass sees every child
            // before its parent.
            for i in (0..trie.nodes.len()).rev() {
                let node = &trie.nodes[i];
                let deletable = node.is_deletable_word()
                    || node.children().any(|child| trie.nodes[child].deletable);
                let profane = node.typ.is(Type::ANY)
                    || node.children().any(|child| trie.nodes[child].profane);
                trie.nodes[i].deletable = deletable;
                trie.nodes[i].profane = profane;
            }
            trie.update_all_hot();
            Ok(trie)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{HotNode, Trie, ROOT};
    use crate::Type;
    use rand::rngs::StdRng;
    use rand::seq::SliceRandom;
    use rand::{Rng, SeedableRng};

    /// Recursively checks that two tries have the same structure and contents, and that all
    /// children are found by lookup.
    fn assert_equivalent(a: &Trie, a_index: u32, b: &Trie, b_index: u32) {
        let (a_node, b_node) = (a.node(a_index), b.node(b_index));
        assert_eq!(a_node.word, b_node.word);
        assert_eq!(a_node.contains_space, b_node.contains_space);
        assert_eq!(a_node.typ, b_node.typ);
        assert_eq!(a_node.depth, b_node.depth);
        assert_eq!(a_node.last, b_node.last);
        assert_eq!(a_node.num_children, b_node.num_children);
        assert_eq!(a_node.profane, b_node.profane);
        assert_eq!(a_node.deletable, b_node.deletable);
        assert_eq!(*a.hot(a_index), a.new_hot(a_index as usize));
        for i in a_node.children() {
            let c = a.nodes[i].last.unwrap();
            let (a_child, _) = a.child(a_index, c).unwrap();
            assert_eq!(a_child as usize, i);
            let (b_child, _) = b.child(b_index, c).unwrap();
            assert_equivalent(a, a_child, b, b_child);
        }
    }

    #[test]
    fn incremental_matches_compacted() {
        let alphabet: Vec<char> = "abcdefghijklmnopqrstuvwxyz0123456789 'éжф😀XYZ"
            .chars()
            .collect();
        let mut rng = StdRng::seed_from_u64(0);
        let mut words: Vec<(&'static str, Type)> = (0..3000)
            .map(|_| {
                let len = rng.gen_range(1..8);
                let word: String = (0..len)
                    .map(|_| alphabet[rng.gen_range(0..alphabet.len())])
                    .collect();
                let typ = if rng.gen_bool(0.5) {
                    Type::PROFANE & Type::SEVERE
                } else {
                    Type::NONE
                };
                (&*Box::leak(word.into_boxed_str()), typ)
            })
            .collect();
        words.sort_by_key(|&(word, _)| word.trim_start_matches(' '));
        words.dedup_by_key(|&mut (word, _)| word.trim_start_matches(' '));
        words.shuffle(&mut rng);
        let compacted: Trie = words.iter().copied().collect();
        let mut incremental = Trie::new();
        for &(word, typ) in &words {
            incremental.set(word, typ);
        }
        assert!(incremental.nodes.len() > compacted.nodes.len());
        assert_equivalent(&compacted, ROOT, &incremental, ROOT);
        assert_equivalent(&incremental, ROOT, &compacted, ROOT);
        for &(word, _) in &words {
            let mut index = ROOT;
            for c in word.trim_start_matches(' ').chars() {
                index = incremental.child(index, c).unwrap().0;
            }
            assert!(incremental.node(index).word);
            assert!(incremental.hot(index).flags & HotNode::WORD != 0);
            assert!(incremental.child(index, '\0').is_none());
        }

        #[cfg(feature = "serde")]
        {
            let json = serde_json::to_string(&incremental).unwrap();
            let deserialized: Trie = serde_json::from_str(&json).unwrap();
            assert_eq!(json, serde_json::to_string(&compacted).unwrap());
            assert_equivalent(&deserialized, ROOT, &compacted, ROOT);
        }
    }
}
