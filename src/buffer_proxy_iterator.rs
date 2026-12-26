use std::collections::VecDeque;
use std::ops::RangeInclusive;

/// Initial capacity of [`BufferProxyIterator::buffer`], in characters.
const INITIAL_CAPACITY: usize = 32;

/// This iterator buffers characters until they can be determined to be clean of profanity.
pub(crate) struct BufferProxyIterator<I: Iterator<Item = char>> {
    iter: I,
    /// The index into iter of the start of buffer.
    buffer_start_position: usize,
    /// Staging area (to possibly censor).
    buffer: VecDeque<I::Item>,
}

impl<I: Iterator<Item = char>> BufferProxyIterator<I> {
    pub fn new(iter: I) -> Self {
        BufferProxyIterator {
            iter,
            buffer_start_position: 0,
            buffer: VecDeque::new(),
        }
    }

    /// Allocates the buffer upon reading the first character (so that empty input doesn't
    /// allocate), with enough capacity that it rarely needs to grow (it only holds characters that
    /// may still need to be censored).
    #[cold]
    fn reserve_initial(&mut self) {
        self.buffer.reserve_exact(INITIAL_CAPACITY);
    }

    /// Returns index of the last character read, or None if nothing has been read yet.
    pub fn index(&self) -> Option<usize> {
        if self.buffer_start_position + self.buffer.len() == 0 {
            // Didn't read anything yet.
            return None;
        }
        Some(self.buffer_start_position + self.buffer.len() - 1)
    }

    /// Returns index of the next character that can be spied, or empty if no characters can be spied.
    pub fn spy_next_index(&self) -> Option<usize> {
        if self.buffer.is_empty() {
            None
        } else {
            Some(self.buffer_start_position)
        }
    }

    /// Spies one one more character.
    pub fn spy_next(&mut self) -> Option<char> {
        let ret = self.buffer.pop_front();
        if ret.is_some() {
            self.buffer_start_position += 1;
        }
        ret
    }

    /// The underlying iterator, which must only be advanced if nothing was read yet, in which case
    /// [`BufferProxyIterator::skip_read`] must be called.
    pub fn iter_mut(&mut self) -> &mut I {
        debug_assert!(self.index().is_none());
        &mut self.iter
    }

    /// Accounts for `len` characters having been read, and spied, elsewhere.
    pub fn skip_read(&mut self, len: usize) {
        debug_assert!(self.buffer.is_empty());
        self.buffer_start_position += len;
    }

    /// Censors a given range (must be fully resident in the buffer).
    pub fn censor(&mut self, range: RangeInclusive<usize>, replacement: char) {
        let start = self.buffer_start_position;
        for i in range {
            self.buffer[i - start] = replacement;
        }
    }
}

impl<I: Iterator<Item = char>> Iterator for BufferProxyIterator<I> {
    type Item = I::Item;

    fn next(&mut self) -> Option<Self::Item> {
        let ret = self.iter.next();
        if let Some(val) = ret.as_ref() {
            if self.buffer.capacity() == 0 {
                self.reserve_initial();
            }
            self.buffer.push_back(*val);
        }
        ret
    }
}
