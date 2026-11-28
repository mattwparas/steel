//! The Unicode data steel's string and character primitives need: simple case
//! mapping, simple and full case folding, and general category Nd.
//!
//! The tables come from ICU's data through `generate/`, which also checks every
//! code point against ICU. Bump the Unicode version by bumping ICU there.

#![no_std]

extern crate alloc;

use alloc::borrow::Cow;
use alloc::string::String;

mod tables;

// (first character, characters in the run, distance between them, delta to the mapping)
type Run = (u32, u16, u8, i32);

// The mapping of `c` in `runs`, if it has one there
fn find(runs: &[Run], c: char) -> Option<char> {
    let u = c as u32;
    let index = runs.partition_point(|run| run.0 <= u);
    let (start, count, step, delta) = runs[index.checked_sub(1)?];
    let offset = u - start;
    if offset % step as u32 == 0 && offset / (step as u32) < count as u32 {
        // The generator only writes mappings to characters
        char::from_u32((u as i64 + delta as i64) as u32)
    } else {
        None
    }
}

fn lookup(runs: &[Run], c: char) -> char {
    find(runs, c).unwrap_or(c)
}

// The simple fold of a character that isn't ASCII: its lowercase, apart from the exceptions
fn fold_char(c: char) -> char {
    find(tables::FOLD_NOT_LOWER, c).unwrap_or_else(|| lookup(tables::SIMPLE_LOWER, c))
}

/// The simple (one character) uppercase mapping, or `c`.
pub fn simple_uppercase(c: char) -> char {
    if c.is_ascii() {
        c.to_ascii_uppercase()
    } else {
        lookup(tables::SIMPLE_UPPER, c)
    }
}

/// The simple (one character) lowercase mapping, or `c`.
pub fn simple_lowercase(c: char) -> char {
    if c.is_ascii() {
        c.to_ascii_lowercase()
    } else {
        lookup(tables::SIMPLE_LOWER, c)
    }
}

/// Simple case folding (CaseFolding.txt statuses C and S), or `c`.
pub fn simple_fold(c: char) -> char {
    if c.is_ascii() {
        c.to_ascii_lowercase()
    } else {
        fold_char(c)
    }
}

fn full_fold(c: char) -> Option<&'static str> {
    let u = c as u32;
    tables::FULL_FOLD
        .binary_search_by_key(&u, |entry| entry.0)
        .ok()
        .map(|i| tables::FULL_FOLD[i].1)
}

/// Full case folding (statuses C and F, without the Turkic mappings), as
/// `string-foldcase` and the `-ci` comparisons use. Folding has no context, so
/// a string folds character by character.
pub fn fold_string(s: &str) -> Cow<'_, str> {
    if s.is_ascii() {
        if s.bytes().any(|b| b.is_ascii_uppercase()) {
            return Cow::Owned(s.to_ascii_lowercase());
        }
        return Cow::Borrowed(s);
    }
    let mut out = String::with_capacity(s.len());
    for c in s.chars() {
        if c.is_ascii() {
            out.push(c.to_ascii_lowercase());
        } else if let Some(folded) = full_fold(c) {
            out.push_str(folded);
        } else {
            out.push(fold_char(c));
        }
    }
    Cow::Owned(out)
}

/// Whether `c` is in general category Nd (a decimal digit in any script).
pub fn is_decimal_digit(c: char) -> bool {
    if c.is_ascii() {
        return c.is_ascii_digit();
    }
    // Each script's digits are ten in a row from its zero
    let u = c as u32;
    let index = tables::DIGIT_ZEROS.partition_point(|&zero| zero <= u);
    index > 0 && u - tables::DIGIT_ZEROS[index - 1] < 10
}
