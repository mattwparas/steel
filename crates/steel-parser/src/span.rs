use core::fmt;
use core::ops::Range;
use serde::{Deserialize, Serialize};

use super::parser::SourceId;

#[derive(Copy, Clone, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize, Deserialize, Default)]
#[repr(C)]
pub struct Span {
    pub start: u32,
    pub end: u32,
    pub source_id: Option<SourceId>,
}

impl Span {
    #[inline]
    pub const fn new(start: u32, end: u32, source_id: Option<SourceId>) -> Self {
        Self {
            start,
            end,
            source_id,
        }
    }

    #[inline]
    pub const fn double(span: u32, source_id: Option<SourceId>) -> Self {
        Self {
            start: span,
            end: span,
            source_id,
        }
    }

    #[inline]
    pub const fn start(&self) -> u32 {
        self.start
    }

    #[inline]
    pub const fn end(&self) -> u32 {
        self.end
    }

    #[inline]
    pub const fn range(&self) -> Range<u32> {
        self.start..self.end
    }

    #[inline]
    pub const fn usize_range(&self) -> Range<usize> {
        self.start as _..self.end as _
    }

    #[inline]
    pub const fn source_id(&self) -> Option<SourceId> {
        self.source_id
    }

    #[inline]
    pub const fn merge(start: Self, end: Self) -> Span {
        // TODO: If this doesn't seem to make sense with macros, we can revisit
        Self::new(start.start, end.end, start.source_id)
    }

    #[inline]
    pub const fn width(&self) -> u32 {
        self.end - self.start
    }

    pub fn coalesce_span(spans: &[Span]) -> Span {
        // A default span says nothing about where the others are, so it doesn't pull the start
        // back to 0, unless there's nothing else
        let known = |s: &&Span| **s != Span::default();
        let mut iter = spans.iter().filter(known).peekable();
        if iter.peek().is_none() {
            return spans.first().copied().unwrap_or_default();
        }
        let mut span = **iter.peek().unwrap();
        for s in iter {
            if s.start() < span.start() {
                span = Span::new(s.start(), span.end(), span.source_id);
            }
            if s.end() > span.end() {
                span = Span::new(span.start(), s.end(), span.source_id);
            }
        }
        // Spans the reader made have no source id, so take the first one that has one
        span.source_id = spans.iter().find_map(|s| s.source_id);
        span
    }
}

impl fmt::Debug for Span {
    #[inline]
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}..{}", self.start, self.end)
    }
}

impl From<Span> for Range<u32> {
    fn from(span: Span) -> Self {
        span.start..span.end
    }
}

impl From<Span> for Range<usize> {
    fn from(span: Span) -> Self {
        span.start as usize..span.end as usize
    }
}

impl From<Span> for (u32, u32) {
    fn from(span: Span) -> Self {
        (span.start, span.end)
    }
}

impl From<Span> for [u32; 2] {
    fn from(span: Span) -> Self {
        [span.start, span.end]
    }
}
