//! `PrefixMaps` are string keyed maps that support finding values with a longest prefix
//!
//! They are used by tokenizers to find valid tokens by seeing if the prefix of the current string
//! maps to a known token. Since this is a large part of asciimath parsing, the efficient of these
//! maps is heavily linked to overall parsing time.
//!
//! # Example
//!
//! ```
//! use asciimath_parser::prefix_map::HashPrefixMap;
//! use asciimath_parser::{Tokenizer, asciimath_spellings, parse_tokens};
//!
//! let token_map = HashPrefixMap::from_iter(asciimath_spellings());
//! let tokens = Tokenizer::with_tokens("sum_i x_i", &token_map, true);
//! let parsed = parse_tokens(tokens);
//! ```

mod hash;

pub use hash::HashPrefixMap;
use unicode_segmentation::UnicodeSegmentation;

/// A `PrefixMap` is a map that supports operations on the prefix of an input
pub trait PrefixMap<V> {
    /// Get the corresponding length and value of the key that is part of the lonest prefix of inp
    ///
    /// An implementation may skip keys that end partway through a grapheme.
    ///
    /// # Example
    /// ```
    /// use asciimath_parser::prefix_map::{HashPrefixMap, PrefixMap};
    ///
    /// let map = HashPrefixMap::from_iter([("a", 1), ("abc", 3)]);
    /// assert_eq!(map.get_longest_prefix("ab"), Some((1, &1)));
    /// ```
    fn get_longest_prefix(&self, inp: &str) -> Option<(usize, &V)>;
}

/// Whether the first `len` bytes of `inp` end between two graphemes
pub(crate) fn ends_on_grapheme(inp: &str, len: usize) -> bool {
    let bytes = inp.as_bytes();
    match (len.checked_sub(1).map(|last| bytes[last]), bytes.get(len)) {
        (None, _) | (_, None) => true,
        // two ascii characters are two graphemes, except a carriage return and line feed
        (Some(last), Some(&next)) if last.is_ascii() && next.is_ascii() => {
            !(last == b'\r' && next == b'\n')
        }
        _ => inp
            .grapheme_indices(true)
            .map(|(index, _)| index)
            .take_while(|&index| index <= len)
            .any(|index| index == len),
    }
}
