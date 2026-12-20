use crate::feature_cell::FeatureCell;
use crate::mtch::MIN_DELETION_WORD_DEPTH;
use crate::Type;
use lazy_static::lazy_static;
use std::ops::Deref;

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
/// contiguously, sorted by character, and the characters leading to them are stored in a parallel
/// array, so finding a child is a short scan of a few adjacent characters. The root additionally
/// has a direct lookup table for ASCII characters.
#[derive(Clone, Debug)]
pub struct Trie {
    nodes: Vec<Node>,
    /// The character from the parent of each node to the node (unspecified for the root and for
    /// unused capacity), followed by [`CHUNK`] padding characters, so that any [`CHUNK`]
    /// consecutive characters starting at a node can be read at once.
    chars: Vec<char>,
    /// Lookup tables for the ASCII children of nodes with many children (see [`Node::table`]).
    /// Each entry is the offset of the child from [`Node::first_child`], or [`NO_CHILD`].
    tables: Vec<[u8; 128]>,
}

/// Index of the root node.
pub(crate) const ROOT: u32 = 0;

/// Sentinel for the absence of a child (the root can never be a child).
const NONE: u32 = ROOT;

/// Maximum index of a node, such that indices fit in 31 bits (see [`Match::key`](crate::mtch::Match::key)).
pub(crate) const MAX_NODE_INDEX: u32 = (u32::MAX >> 1) - 1;

/// Number of children compared at once.
const CHUNK: usize = 8;
const CHUNK_PAD: char = '\0';

/// Sentinel for the absence of a lookup table.
const NO_TABLE: u32 = u32::MAX;

/// Sentinel for the absence of a child in a lookup table.
const NO_CHILD: u8 = u8::MAX;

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
    /// Number of (contiguous) nodes reserved for children, at least `num_children`.
    capacity: u32,
    /// Index of the lookup table for ASCII children (see [`Trie::tables`]), or [`NO_TABLE`] if
    /// there are at most [`CHUNK`] children.
    table: u32,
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
    /// Hash of the characters from the root to self (see [`Node::extend_path`]), which (unlike
    /// the address of the node) deterministically identifies the node.
    pub path: u64,
    #[cfg(feature = "trace")]
    pub trace: String,
}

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
            capacity: 0,
            table: NO_TABLE,
            word: false,
            contains_space: false,
            typ: Type::NONE,
            depth,
            last,
            uniform,
            deletable: false,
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
    pub(crate) fn has_children(&self) -> bool {
        self.num_children != 0
    }

    #[inline(always)]
    fn children(&self) -> std::ops::Range<usize> {
        let start = self.first_child as usize;
        start..start + self.num_children as usize
    }
}

/// Returns a bit mask of which characters of `chunk` equal `c`.
#[inline(always)]
fn chunk_mask(chunk: &[char; CHUNK], c: char) -> u32 {
    #[cfg(target_arch = "x86_64")]
    // SAFETY: SSE2 is always available on x86_64, and `chunk` is 32 bytes long.
    unsafe {
        use std::arch::x86_64::*;
        let needle = _mm_set1_epi32(c as i32);
        let p = chunk.as_ptr() as *const __m128i;
        let lo = _mm_cmpeq_epi32(_mm_loadu_si128(p), needle);
        let hi = _mm_cmpeq_epi32(_mm_loadu_si128(p.add(1)), needle);
        (_mm_movemask_ps(_mm_castsi128_ps(lo)) | (_mm_movemask_ps(_mm_castsi128_ps(hi)) << 4))
            as u32
    }
    #[cfg(not(target_arch = "x86_64"))]
    {
        let mut mask = 0u32;
        for (i, &k) in chunk.iter().enumerate() {
            mask |= ((k == c) as u32) << i;
        }
        mask
    }
}

impl Trie {
    /// Empty.
    pub fn new() -> Self {
        Self {
            nodes: vec![Node::new(0, None, false, 0, "")],
            chars: vec!['\0'; 1 + CHUNK],
            tables: Vec::new(),
        }
    }

    #[inline(always)]
    pub(crate) fn root(&self) -> &Node {
        &self.nodes[ROOT as usize]
    }

    /// Returns the node at `index` (e.g. returned by [`Trie::child`]).
    #[inline(always)]
    pub(crate) fn node(&self, index: u32) -> &Node {
        &self.nodes[index as usize]
    }

    /// Returns the index of the child of `node` (which must belong to this trie) for `c`, or
    /// [`NONE`].
    #[inline(always)]
    fn child_index(&self, node: &Node, c: char) -> u32 {
        if node.table != NO_TABLE {
            return if c.is_ascii() {
                let offset = self.tables[node.table as usize][c as usize];
                if offset == NO_CHILD {
                    NONE
                } else {
                    node.first_child + offset as u32
                }
            } else {
                let range = node.children();
                match self.chars[range.clone()].binary_search(&c) {
                    Ok(i) => (range.start + i) as u32,
                    Err(_) => NONE,
                }
            };
        }
        // Nodes without a table have at most `CHUNK` children, so compare them all at once
        // (vectorized), since the position of the child (if any) is unpredictable.
        debug_assert!(node.num_children as usize <= CHUNK);
        let start = node.first_child as usize;
        let chunk: &[char; CHUNK] = self.chars[start..start + CHUNK].try_into().unwrap();
        let mask = chunk_mask(chunk, c) & ((1u32 << node.num_children) - 1);
        if mask != 0 {
            (start + mask.trailing_zeros() as usize) as u32
        } else {
            NONE
        }
    }

    /// Whether the root has a child for `c`.
    #[inline(always)]
    pub(crate) fn root_has_child(&self, c: char) -> bool {
        self.child_index(self.root(), c) != NONE
    }

    /// Returns the index of the child of `node` (which must belong to this trie) for `c`, and
    /// the child itself, if any.
    #[inline(always)]
    pub(crate) fn child(&self, node: &Node, c: char) -> Option<(u32, &Node)> {
        let index = self.child_index(node, c);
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
        self.add(word, typ, true);
    }

    fn push(&mut self, node: Node, c: char) -> u32 {
        let index = u32::try_from(self.nodes.len())
            .ok()
            .filter(|&index| index <= MAX_NODE_INDEX)
            .expect("too many trie nodes");
        self.nodes.push(node);
        self.chars.insert(self.nodes.len() - 1, c);
        index
    }

    /// Updates the lookup table of the node at `index`, creating it if necessary.
    fn update_table(&mut self, index: usize) {
        let node = &self.nodes[index];
        if node.num_children as usize <= CHUNK {
            return;
        }
        let range = node.children();
        let first_child = range.start;
        let table = if node.table == NO_TABLE {
            let table = u32::try_from(self.tables.len()).expect("too many tables");
            self.tables.push([NO_CHILD; 128]);
            self.nodes[index].table = table;
            table
        } else {
            node.table
        };
        let table = &mut self.tables[table as usize];
        *table = [NO_CHILD; 128];
        for i in range {
            let c = self.chars[i];
            if c.is_ascii() {
                // Children are sorted, so ASCII children come first.
                table[c as usize] = (i - first_child) as u8;
            }
        }
    }

    /// Rebuilds all lookup tables.
    fn rebuild_tables(&mut self) {
        self.tables.clear();
        for i in 0..self.nodes.len() {
            self.nodes[i].table = NO_TABLE;
            self.update_table(i);
        }
    }

    /// Returns the index of the child of node `parent` for `c`, creating it if necessary.
    ///
    /// May move the existing children of `parent` (but no other nodes).
    fn child_or_insert(&mut self, parent: u32, c: char, trace: &str) -> u32 {
        let node = &self.nodes[parent as usize];
        let range = node.children();
        let i = match self.chars[range.clone()].binary_search(&c) {
            Ok(i) => return (range.start + i) as u32,
            Err(i) => i,
        };
        let depth = node.depth.saturating_add(1);
        let uniform = node.child_is_uniform(c);
        let path = Node::extend_path(node.path, c);
        let (len, capacity) = (node.num_children, node.capacity);
        if len == capacity {
            // Move the children to the end, with room to grow. The old space is wasted, which
            // is fine for the (rare) case of modification after construction (the trie is
            // compacted after construction).
            let new_capacity = (capacity * 2).max(1);
            let new_start = u32::try_from(self.nodes.len()).expect("too many trie nodes");
            for j in range.clone() {
                let moved = self.nodes[j].clone();
                let moved_c = self.chars[j];
                self.push(moved, moved_c);
            }
            for _ in len..new_capacity {
                self.push(Node::new(0, None, false, 0, ""), '\0');
            }
            let node = &mut self.nodes[parent as usize];
            node.first_child = new_start;
            node.capacity = new_capacity;
        }
        let node = &mut self.nodes[parent as usize];
        node.num_children += 1;
        let start = node.first_child as usize;
        let end = start + node.num_children as usize;
        self.nodes[start + i..end].rotate_right(1);
        self.chars[start + i..end].rotate_right(1);
        self.nodes[start + i] = Node::new(depth, Some(c), uniform, path, trace);
        self.chars[start + i] = c;
        self.update_table(parent as usize);
        (start + i) as u32
    }

    fn add(&mut self, mut word: &str, typ: Type, overwrite: bool) {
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
        // Not unset if the word is later overwritten, which only costs a little performance.
        if current.is_deletable_word() {
            for index in path {
                self.nodes[index as usize].deletable = true;
            }
        }
    }

    /// Lays out the nodes in breadth-first order, without wasted space, which improves locality.
    fn compact(&mut self) {
        let mut nodes = Vec::with_capacity(self.nodes.len());
        let mut chars = Vec::with_capacity(self.nodes.len() + CHUNK);
        nodes.push(self.nodes[0].clone());
        chars.push('\0');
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
            node.capacity = node.num_children;
            for j in range {
                nodes.push(self.nodes[j].clone());
                chars.push(self.chars[j]);
                old.push(j);
            }
            i += 1;
        }
        chars.extend([CHUNK_PAD; CHUNK]);
        self.nodes = nodes;
        self.chars = chars;
        self.rebuild_tables();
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
    use super::{Node, Trie};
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
                map.serialize_entry(&trie.chars[index], &NodeRef { trie, index })?;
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
                capacity: 0,
                table: super::NO_TABLE,
                word: self.word,
                contains_space: self.contains_space,
                typ: self.typ,
                depth: self.depth,
                last: self.last,
                uniform,
                deletable: false, // see below.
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
                children.sort_unstable_by_key(|&(c, _)| c);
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
                node.capacity = n;
                for (c, child) in children {
                    let child_index = trie.push(
                        child.to_node(parent.child_is_uniform(c), Node::extend_path(path, c)),
                        c,
                    );
                    queue.push_back((child, child_index as usize));
                }
            }
            // Children follow their parents (breadth-first), so a reverse pass sees every child
            // before its parent.
            for i in (0..trie.nodes.len()).rev() {
                let node = &trie.nodes[i];
                let deletable = node.is_deletable_word()
                    || node.children().any(|child| trie.nodes[child].deletable);
                trie.nodes[i].deletable = deletable;
            }
            trie.rebuild_tables();
            Ok(trie)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{Node, Trie};
    use crate::Type;
    use rand::rngs::StdRng;
    use rand::{Rng, SeedableRng};

    /// Recursively checks that two tries have the same structure and contents, and that all
    /// children are found by lookup.
    fn assert_equivalent(a: &Trie, a_node: &Node, b: &Trie, b_node: &Node) {
        assert_eq!(a_node.word, b_node.word);
        assert_eq!(a_node.contains_space, b_node.contains_space);
        assert_eq!(a_node.typ, b_node.typ);
        assert_eq!(a_node.depth, b_node.depth);
        assert_eq!(a_node.last, b_node.last);
        assert_eq!(a_node.num_children, b_node.num_children);
        for i in a_node.children() {
            let c = a.chars[i];
            let (_, a_child) = a.child(a_node, c).unwrap();
            assert!(std::ptr::eq(a_child, &a.nodes[i]));
            assert_eq!(a_child.last, Some(c));
            let (_, b_child) = b.child(b_node, c).unwrap();
            assert_equivalent(a, a_child, b, b_child);
        }
    }

    #[test]
    fn incremental_matches_compacted() {
        let alphabet: Vec<char> = "abcdefghijklmnopqrstuvwxyz0123456789 'éжф😀XYZ"
            .chars()
            .collect();
        let mut rng = StdRng::seed_from_u64(0);
        let words: Vec<(&'static str, Type)> = (0..3000)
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
        let compacted: Trie = words.iter().copied().collect();
        let mut incremental = Trie::new();
        for &(word, typ) in &words {
            incremental.add(word, typ, false);
        }
        assert!(incremental.nodes.len() > compacted.nodes.len());
        assert_equivalent(
            &compacted,
            compacted.root(),
            &incremental,
            incremental.root(),
        );
        assert_equivalent(
            &incremental,
            incremental.root(),
            &compacted,
            compacted.root(),
        );
        for &(word, _) in &words {
            let mut node = incremental.root();
            for c in word.trim_start_matches(' ').chars() {
                node = incremental.child(node, c).unwrap().1;
            }
            assert!(node.word);
            assert!(incremental.child(node, '\0').is_none());
        }

        #[cfg(feature = "serde")]
        {
            let json = serde_json::to_string(&incremental).unwrap();
            let deserialized: Trie = serde_json::from_str(&json).unwrap();
            assert_eq!(json, serde_json::to_string(&compacted).unwrap());
            assert_equivalent(
                &deserialized,
                deserialized.root(),
                &compacted,
                compacted.root(),
            );
        }
    }
}
