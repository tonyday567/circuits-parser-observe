//! Zero-copy Logos JSONL token/span probe behind an explicit C ABI.
//!
//! `Span` records a native token's byte range and class in caller-owned
//! storage: no token payload is copied and no string is decoded.  The common
//! projection digests only what the accepted jsmn/Haskell arms project:
//! container open/close events, raw escaped string spans, raw number spans,
//! and true/false/null classes.  Commas and colons are native tokens but are
//! absent from the common projection, and container extents are not stored.
//!
//! The lexer is lexical only: number grammar is enforced by the token regex,
//! escape legality and nesting are not.

use std::hint::black_box;

use logos::Logos;

#[derive(Logos, Debug, Clone, Copy, PartialEq, Eq)]
#[logos(utf8 = false)]
enum Tok {
    #[token(b"{")]
    BraceOpen,
    #[token(b"}")]
    BraceClose,
    #[token(b"[")]
    BrackOpen,
    #[token(b"]")]
    BrackClose,
    #[token(b",")]
    Comma,
    #[token(b":")]
    Colon,
    #[token(b"true")]
    True,
    #[token(b"false")]
    False,
    #[token(b"null")]
    Null,
    #[regex(br#""([^"\\]|\\.)*""#)]
    Str,
    #[regex(br"-?(0|[1-9][0-9]*)(\.[0-9]+)?([eE][+-]?[0-9]+)?")]
    Num,
    #[regex(br"[ \t\r\n]+", logos::skip)]
    Ws,
}

impl Tok {
    #[inline]
    fn class(self) -> u8 {
        match self {
            Tok::BraceOpen => 1,
            Tok::BraceClose => 2,
            Tok::BrackOpen => 3,
            Tok::BrackClose => 4,
            Tok::Str => 5,
            Tok::Num => 6,
            Tok::True => 7,
            Tok::False => 8,
            Tok::Null => 9,
            Tok::Comma => 10,
            Tok::Colon => 11,
            Tok::Ws => 0,
        }
    }
}

#[repr(C)]
#[derive(Clone, Copy)]
pub struct Span {
    start: u32,
    end: u32,
    class: u8,
}

pub struct Ctx {
    spans: Vec<Span>,
}

const FNV_OFFSET: u64 = 14695981039346656037;
const FNV_PRIME: u64 = 1099511628211;

#[inline]
fn hash_byte(h: u64, b: u8) -> u64 {
    (h ^ b as u64).wrapping_mul(FNV_PRIME)
}

#[inline]
fn hash_bytes(h: u64, bytes: &[u8]) -> u64 {
    bytes.iter().fold(h, |acc, &b| hash_byte(acc, b))
}

#[inline]
fn hash_len(h: u64, n: u64) -> u64 {
    (0..8).fold(h, |acc, i| hash_byte(acc, (n >> (8 * i)) as u8))
}

#[inline]
fn hash_scalar(h: u64, tag: u8, bytes: &[u8]) -> u64 {
    hash_bytes(hash_len(hash_byte(h, tag), bytes.len() as u64), bytes)
}

/// Native token count with no span storage and no digest.
/// Returns `-(error offset) - 1` for a lexical error and `i64::MIN` for a bad
/// argument. Empty input returns zero.
///
/// # Safety
/// `ptr` must address `len` readable bytes for the duration of the call. A null
/// pointer is accepted only when `len == 0`; inputs longer than `u32::MAX` are
/// rejected because the native span representation uses 32-bit offsets.
#[no_mangle]
pub unsafe extern "C" fn jsonl_logos_scan(ptr: *const u8, len: usize) -> i64 {
    if len > u32::MAX as usize || (ptr.is_null() && len != 0) {
        return i64::MIN;
    }
    let input = if len == 0 {
        &[]
    } else {
        std::slice::from_raw_parts(ptr, len)
    };
    let mut lex = Tok::lexer(input);
    let mut count: i64 = 0;
    while let Some(tok) = lex.next() {
        match tok {
            Ok(_) => count += 1,
            Err(_) => return -(lex.span().start as i64) - 1,
        }
    }
    black_box(count)
}

/// Allocate reusable caller-owned span storage.
#[no_mangle]
pub extern "C" fn jsonl_logos_create(capacity: usize) -> *mut Ctx {
    let mut spans = Vec::new();
    if spans.try_reserve_exact(capacity).is_err() {
        return std::ptr::null_mut();
    }
    Box::into_raw(Box::new(Ctx { spans }))
}

/// Release a context allocated by `jsonl_logos_create`.
///
/// # Safety
/// `ctx` must be null or a live pointer returned by `jsonl_logos_create` that
/// has not already been destroyed. No other operation may use it concurrently.
#[no_mangle]
pub unsafe extern "C" fn jsonl_logos_destroy(ctx: *mut Ctx) {
    if !ctx.is_null() {
        drop(Box::from_raw(ctx));
    }
}

/// Read one native span back for correctness assertions. Outside timing.
/// Returns 1 on success, 0 when the index is out of range or an argument is
/// null.
///
/// # Safety
/// `ctx` must be a live context pointer and the three output pointers must be
/// writable when non-null. The context must not be mutated concurrently.
#[no_mangle]
pub unsafe extern "C" fn jsonl_logos_span(
    ctx: *const Ctx,
    index: usize,
    start: *mut u32,
    end: *mut u32,
    class: *mut u8,
) -> i32 {
    if ctx.is_null() || start.is_null() || end.is_null() || class.is_null() {
        return 0;
    }
    let ctx = &*ctx;
    match ctx.spans.get(index) {
        Some(s) => {
            *start = s.start;
            *end = s.end;
            *class = s.class;
            1
        }
        None => 0,
    }
}

/// Lex into the reusable span array, then project the common raw output.
///
/// Status: 0 accepted, 1 lexical error (offset in `err_off`), 2 bad argument.
/// `native_digest` covers class/start/end of every native token and is
/// deliberately outside the equal-output timing boundary (include_native = 0).
///
/// # Safety
/// `ctx` must be a live, exclusively borrowed context; `ptr` must address
/// `len` readable bytes; and every output pointer must be writable. Input
/// longer than `u32::MAX` is rejected. The context retains only offsets, never
/// the input pointer, so the input may be released after the call.
#[no_mangle]
pub unsafe extern "C" fn jsonl_logos_run(
    ctx: *mut Ctx,
    ptr: *const u8,
    len: usize,
    include_native: i32,
    native_count: *mut u32,
    event_count: *mut u32,
    common_digest: *mut u64,
    native_digest: *mut u64,
    err_off: *mut u32,
) -> i32 {
    if ctx.is_null()
        || native_count.is_null()
        || event_count.is_null()
        || common_digest.is_null()
        || native_digest.is_null()
        || err_off.is_null()
        || len > u32::MAX as usize
        || (ptr.is_null() && len != 0)
    {
        return 2;
    }
    *native_count = 0;
    *event_count = 0;
    *common_digest = 0;
    *native_digest = 0;
    *err_off = 0;
    let input = if len == 0 {
        &[]
    } else {
        std::slice::from_raw_parts(ptr, len)
    };
    let ctx = &mut *ctx;
    ctx.spans.clear();
    let mut status = 0i32;

    {
        let mut lex = Tok::lexer(input);
        loop {
            match lex.next() {
                Some(Ok(tok)) => {
                    let span = lex.span();
                    ctx.spans.push(Span {
                        start: span.start as u32,
                        end: span.end as u32,
                        class: tok.class(),
                    });
                }
                Some(Err(())) => {
                    *err_off = lex.span().start as u32;
                    status = 1;
                    break;
                }
                None => break,
            }
        }
    }

    *native_count = ctx.spans.len() as u32;
    *native_digest = 0;
    if status != 0 {
        *event_count = 0;
        *common_digest = 0;
        return status;
    }

    if include_native != 0 {
        let mut h = FNV_OFFSET;
        for s in &ctx.spans {
            h = hash_byte(h, s.class);
            h = hash_len(h, s.start as u64); // u32 values, 8-byte length block
            h = hash_len(h, s.end as u64);
        }
        *native_digest = h;
    }

    let mut events: u32 = 0;
    let mut h = FNV_OFFSET;
    for s in &ctx.spans {
        let start = s.start as usize;
        let end = s.end as usize;
        match s.class {
            1..=4 => {
                h = hash_byte(h, s.class);
                events += 1;
            }
            5 => {
                // Raw escaped slice without the surrounding quotes.
                let inner = &input[start + 1..end - 1];
                h = hash_scalar(h, 5, inner);
                events += 1;
            }
            6 => {
                h = hash_scalar(h, 6, &input[start..end]);
                events += 1;
            }
            7 => {
                h = hash_scalar(h, 7, b"true");
                events += 1;
            }
            8 => {
                h = hash_scalar(h, 8, b"false");
                events += 1;
            }
            9 => {
                h = hash_scalar(h, 9, b"null");
                events += 1;
            }
            _ => {}
        }
    }

    *event_count = events;
    *common_digest = h;
    0
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn errors_are_recoverable_at_the_logos_iterator_boundary() {
        let mut lex = Tok::lexer(&b"@true,false"[..]);
        assert_eq!(lex.next(), Some(Err(())));
        assert_eq!(lex.span(), 0..1);
        assert_eq!(lex.next(), Some(Ok(Tok::True)));
        assert_eq!(lex.span(), 1..5);
        assert_eq!(lex.slice(), b"true");
        assert_eq!(lex.next(), Some(Ok(Tok::Comma)));
        assert_eq!(lex.next(), Some(Ok(Tok::False)));
        assert_eq!(lex.next(), None);
    }

    #[test]
    fn slices_borrow_the_original_bytes() {
        let input = &b"{\"s\":\"a\\q\",\"n\":-1.5e+2}"[..];
        let spans: Vec<_> = Tok::lexer(input).spanned().collect();
        assert_eq!(spans[0], (Ok(Tok::BraceOpen), 0..1));
        assert_eq!(spans[1], (Ok(Tok::Str), 1..4));
        assert_eq!(spans[3], (Ok(Tok::Str), 5..10));
        assert_eq!(spans[7], (Ok(Tok::Num), 15..22));
        assert_eq!(&input[5..10], b"\"a\\q\"");
        assert_eq!(&input[15..22], b"-1.5e+2");
    }

    #[test]
    fn primitive_boundaries_are_explicit() {
        let tokens = |input: &'static [u8]| Tok::lexer(input).collect::<Vec<_>>();
        assert_eq!(tokens(b"true"), vec![Ok(Tok::True)]);
        assert_eq!(tokens(b"01"), vec![Ok(Tok::Num), Ok(Tok::Num)]);
        assert_eq!(tokens(b"truefalse"), vec![Ok(Tok::True), Ok(Tok::False)]);
        assert_eq!(tokens(b"1."), vec![Ok(Tok::Num), Err(())]);
        assert_eq!(tokens(b"-"), vec![Err(())]);
    }
}
