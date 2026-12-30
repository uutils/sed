// A unified interface to byte and fancy Regex
//
// This allows using byte Regex when possible, resorting to the
// slower fancy_regex crate when needed.
//
// SPDX-License-Identifier: MIT
// Copyright (c) 2025 Diomidis Spinellis
//
// This file is part of the uutils sed package.
// It is licensed under the MIT License.
// For the full copyright and license information, please view the LICENSE
// file that was distributed with this source code.

use fancy_regex::{
    BytesMode, CaptureMatches as FancyCaptureMatches, Captures as FancyCaptures,
    Regex as FancyRegex, RegexBuilder as FancyRegexBuilder,
};
use memchr::memmem;
use regex::bytes::{
    CaptureMatches as ByteCaptureMatches, Captures as ByteCaptures, Regex as ByteRegex,
};
use std::borrow::Cow;
use std::fmt::Write as _;
use std::sync::{Arc, LazyLock, OnceLock};
use uucore::error::{UResult, USimpleError};

use crate::sed::command::CharacterMode;
use crate::sed::fast_io::IOChunk;
use crate::sed::script_char_provider::utf8_multibyte_str;

/// Convert raw pattern bytes into a valid String pattern for regex::bytes.
fn byte_regex_pattern(pattern: &[u8]) -> String {
    let mut out = String::with_capacity(pattern.len());
    for &byte in pattern {
        if byte > 0x7F {
            // This might result in an invalid Unicode character
            // so encode it as a hex escape.
            let _ = write!(out, r"\x{byte:02X}");
        } else {
            out.push(byte as char);
        }
    }
    out
}

/// Matches one valid UTF-8 scalar value encoded byte-for-byte as Latin-1 chars,
/// including `\n` (sed's default dotall semantics).
const UTF8_SCALAR_LATIN1_DOTALL: &str = "(?-i:(?:[\\x00-\\x7F]\
|[\\u{00C2}-\\u{00DF}][\\u{0080}-\\u{00BF}]\
|\\u{00E0}[\\u{00A0}-\\u{00BF}][\\u{0080}-\\u{00BF}]\
|[\\u{00E1}-\\u{00EC}\\u{00EE}-\\u{00EF}][\\u{0080}-\\u{00BF}]{2}\
|\\u{00ED}[\\u{0080}-\\u{009F}][\\u{0080}-\\u{00BF}]\
|\\u{00F0}[\\u{0090}-\\u{00BF}][\\u{0080}-\\u{00BF}]{2}\
|[\\u{00F1}-\\u{00F3}][\\u{0080}-\\u{00BF}]{3}\
|\\u{00F4}[\\u{0080}-\\u{008F}][\\u{0080}-\\u{00BF}]{2}))";

/// Matches one valid UTF-8 scalar value other than `\n` in Latin-1 encoding.
const UTF8_SCALAR_LATIN1_NO_NL: &str = "(?-i:(?:[\\x00-\\x09\\x0B-\\x7F]\
|[\\u{00C2}-\\u{00DF}][\\u{0080}-\\u{00BF}]\
|\\u{00E0}[\\u{00A0}-\\u{00BF}][\\u{0080}-\\u{00BF}]\
|[\\u{00E1}-\\u{00EC}\\u{00EE}-\\u{00EF}][\\u{0080}-\\u{00BF}]{2}\
|\\u{00ED}[\\u{0080}-\\u{009F}][\\u{0080}-\\u{00BF}]\
|\\u{00F0}[\\u{0090}-\\u{00BF}][\\u{0080}-\\u{00BF}]{2}\
|[\\u{00F1}-\\u{00F3}][\\u{0080}-\\u{00BF}]{3}\
|\\u{00F4}[\\u{0080}-\\u{008F}][\\u{0080}-\\u{00BF}]{2}))";

/// Convert a UTF-8-mode regex pattern that may contain isolated invalid UTF-8
/// bytes into a valid regex pattern string, matching invalid bytes outside
/// bracket expressions via `(?-u:\xNN)` while keeping Unicode mode for valid
/// characters. Also returns whether any raw invalid byte appeared outside
/// bracket expressions (requiring byte-level handling for `fancy_regex`).
fn utf8_byte_regex_pattern(pattern: &[u8]) -> (Cow<'_, str>, bool) {
    if let Ok(text) = std::str::from_utf8(pattern) {
        return (Cow::Borrowed(text), false);
    }
    let mut out = String::with_capacity(pattern.len());
    let mut has_raw_bytes = false;
    let mut pos = 0;
    while pos < pattern.len() {
        match pattern[pos] {
            b'\\' => {
                pos += 1;
                if let Some(&next) = pattern.get(pos) {
                    if next.is_ascii() {
                        out.push('\\');
                        out.push(char::from(next));
                        pos += 1;
                    } else if let Some(ch) = utf8_multibyte_str(&pattern[pos..]) {
                        out.push_str(ch);
                        pos += ch.len();
                    } else {
                        let _ = write!(out, r"(?-u:\x{next:02X})");
                        has_raw_bytes = true;
                        pos += 1;
                    }
                } else {
                    out.push('\\');
                }
            }
            b'[' => {
                pos = append_utf8_bracket_class(pattern, pos, &mut out);
            }
            b if b.is_ascii() => {
                out.push(char::from(b));
                pos += 1;
            }
            b => {
                if let Some(ch) = utf8_multibyte_str(&pattern[pos..]) {
                    out.push_str(ch);
                    pos += ch.len();
                } else {
                    let _ = write!(out, r"(?-u:\x{b:02X})");
                    has_raw_bytes = true;
                    pos += 1;
                }
            }
        }
    }
    (Cow::Owned(out), has_raw_bytes)
}

/// Append raw bytes as a case-sensitive Latin-1 group so `fancy_regex` matches
/// exact byte values even under `(?i)`.
fn push_latin1_raw_bytes(bytes: &[u8], out: &mut String) {
    out.push_str("(?-i:");
    for &b in bytes {
        let _ = write!(out, r"\u{{{:04X}}}", b);
    }
    out.push(')');
}

/// Return whether `pattern` begins with an inline flag group containing `m`.
fn has_leading_multiline_flag(pattern: &[u8]) -> bool {
    let Some(rest) = pattern.strip_prefix(b"(?") else {
        return false;
    };
    let Some(close) = rest.iter().position(|&b| b == b')') else {
        return false;
    };
    let flags = &rest[..close];
    flags.iter().all(u8::is_ascii_alphabetic) && flags.contains(&b'm')
}

/// Translate a UTF-8-mode pattern containing back-references for matching
/// against a Latin-1 (`u8 -> char`) encoded haystack in `fancy_regex`.
fn utf8_latin1_fancy_pattern(pattern: &[u8]) -> String {
    let dot_pattern = if has_leading_multiline_flag(pattern) {
        UTF8_SCALAR_LATIN1_NO_NL
    } else {
        UTF8_SCALAR_LATIN1_DOTALL
    };
    let mut out = String::with_capacity(pattern.len());
    let mut pos = 0;
    while pos < pattern.len() {
        match pattern[pos] {
            b'\\' => {
                pos += 1;
                if let Some(&next) = pattern.get(pos) {
                    if next.is_ascii() {
                        out.push('\\');
                        out.push(char::from(next));
                        pos += 1;
                    } else if let Some(ch) = utf8_multibyte_str(&pattern[pos..]) {
                        push_latin1_raw_bytes(ch.as_bytes(), &mut out);
                        pos += ch.len();
                    } else {
                        push_latin1_raw_bytes(&[next], &mut out);
                        pos += 1;
                    }
                } else {
                    out.push('\\');
                }
            }
            b'[' => {
                let mut class = String::new();
                pos = append_utf8_bracket_class(pattern, pos, &mut class);
                if class == r"[\s\S]" {
                    out.push_str(UTF8_SCALAR_LATIN1_DOTALL);
                } else if let Some(inner) = class
                    .strip_prefix("[^")
                    .and_then(|rest| rest.strip_suffix(']'))
                    && inner.is_ascii()
                {
                    let _ = write!(out, "(?:(?![{inner}]){UTF8_SCALAR_LATIN1_DOTALL})");
                } else {
                    out.push_str(&class);
                }
            }
            b'.' => {
                out.push_str(dot_pattern);
                pos += 1;
            }
            b if b.is_ascii() => {
                out.push(char::from(b));
                pos += 1;
            }
            b => {
                if let Some(ch) = utf8_multibyte_str(&pattern[pos..]) {
                    push_latin1_raw_bytes(ch.as_bytes(), &mut out);
                    pos += ch.len();
                } else {
                    push_latin1_raw_bytes(&[b], &mut out);
                    pos += 1;
                }
            }
        }
    }
    out
}

/// Encode raw haystack bytes 1:1 as Latin-1 scalar values (`U+0000..=U+00FF`).
fn encode_bytes_as_latin1(bytes: &[u8]) -> String {
    bytes.iter().map(|&b| char::from(b)).collect()
}

/// Map a byte span inside a Latin-1-encoded `&str` back to original byte offsets.
fn latin1_span(encoded: &str, start: usize, end: usize) -> (usize, usize) {
    let byte_start = encoded[..start].chars().count();
    let byte_end = byte_start + encoded[start..end].chars().count();
    (byte_start, byte_end)
}

/// Extract capture spans from a Latin-1-encoded match into original haystack offsets.
fn latin1_captures<'t>(
    encoded: &str,
    haystack: &'t [u8],
    caps: &FancyCaptures<'_, str>,
) -> Captures<'t> {
    let groups = (0..caps.len())
        .map(|i| {
            caps.get(i)
                .map(|m| latin1_span(encoded, m.start(), m.end()))
        })
        .collect();
    Captures::RawBytes { haystack, groups }
}

/// Run a Latin-1-encoded `FancyRegex` across all non-overlapping matches.
fn latin1_captures_iter<'t>(re: &FancyRegex, haystack: &'t [u8]) -> CaptureMatches<'t> {
    let encoded = encode_bytes_as_latin1(haystack);
    let mut results = Vec::new();
    for item in re.captures_iter(encoded.as_str()) {
        match item {
            Ok(caps) => results.push(Ok(latin1_captures(&encoded, haystack, &caps))),
            Err(e) => {
                results.push(Err(USimpleError::new(
                    2,
                    format!("error retrieving RE captures: {e}"),
                )));
                break;
            }
        }
    }
    CaptureMatches::Boxed(Box::new(results.into_iter()))
}

/// Handle a single invalid UTF-8 byte inside a UTF-8 bracket expression.
/// Preserves the byte's Latin-1 scalar value when it acts as a range endpoint,
/// and drops it otherwise while clearing `can_start_range` so a following `-`
/// cannot form a range with the preceding atom.
fn push_invalid_class_byte(
    byte: u8,
    pattern: &[u8],
    pos: usize,
    body: &mut String,
    has_member: &mut bool,
    can_start_range: &mut bool,
    pending_range: &mut bool,
) {
    let starts_range = !*pending_range
        && pattern.get(pos + 1) == Some(&b'-')
        && !matches!(pattern.get(pos + 2), None | Some(b']'));
    if *pending_range || starts_range {
        body.push(char::from(byte));
        *has_member = true;
        *can_start_range = !*pending_range;
        *pending_range = false;
    } else {
        *can_start_range = false;
    }
}

/// Translate one bracket expression `[...]` starting at `start` into `out`.
/// Standalone invalid UTF-8 bytes are dropped (they cannot match any valid
/// UTF-8 character), while invalid bytes serving as range endpoints preserve
/// their byte value (`U+0080..=U+00FF`) so `[a\xce-z]` fails as an invalid
/// range and `[a-\xce]` matches `a..=\u{00CE}` without turning into `[a-]`.
fn append_utf8_bracket_class(pattern: &[u8], start: usize, out: &mut String) -> usize {
    let mut pos = start + 1;
    let negated = pattern.get(pos) == Some(&b'^');
    if negated {
        pos += 1;
    }

    let mut body = String::new();
    let mut has_member = false;
    let mut can_start_range = false;
    let mut pending_range = false;
    if pattern.get(pos) == Some(&b']') {
        body.push(']');
        has_member = true;
        can_start_range = true;
        pos += 1;
    }

    while pos < pattern.len() {
        match pattern[pos] {
            b']' => {
                if has_member {
                    out.push('[');
                    if negated {
                        out.push('^');
                    }
                    out.push_str(&body);
                    out.push(']');
                } else if negated {
                    // Negated class of only invalid bytes matches any valid UTF-8 char.
                    out.push_str(r"[\s\S]");
                } else {
                    // Positive class of only invalid bytes matches nothing.
                    out.push_str("[a&&b]");
                }
                return pos + 1;
            }
            b'\\' => {
                pos += 1;
                if let Some(&next) = pattern.get(pos) {
                    if next.is_ascii() {
                        body.push('\\');
                        body.push(char::from(next));
                        has_member = true;
                        can_start_range = !pending_range;
                        pending_range = false;
                        pos += 1;
                    } else if let Some(ch) = utf8_multibyte_str(&pattern[pos..]) {
                        body.push('\\');
                        body.push_str(ch);
                        has_member = true;
                        can_start_range = !pending_range;
                        pending_range = false;
                        pos += ch.len();
                    } else {
                        push_invalid_class_byte(
                            next,
                            pattern,
                            pos,
                            &mut body,
                            &mut has_member,
                            &mut can_start_range,
                            &mut pending_range,
                        );
                        pos += 1;
                    }
                } else {
                    body.push('\\');
                }
            }
            b'[' if matches!(pattern.get(pos + 1), Some(b':' | b'.' | b'=')) => {
                let marker = pattern[pos + 1];
                let nested_start = pos;
                pos += 2;
                let mut closed = false;
                while pos + 1 < pattern.len() {
                    if pattern[pos] == marker && pattern[pos + 1] == b']' {
                        pos += 2;
                        closed = true;
                        break;
                    }
                    pos += 1;
                }
                if closed && let Ok(s) = std::str::from_utf8(&pattern[nested_start..pos]) {
                    body.push_str(s);
                    has_member = true;
                }
                can_start_range = false;
                pending_range = false;
            }
            b'-' => {
                if can_start_range && !matches!(pattern.get(pos + 1), None | Some(b']')) {
                    body.push('-');
                    pending_range = true;
                    can_start_range = false;
                } else {
                    body.push_str(r"\-");
                    has_member = true;
                    can_start_range = !pending_range;
                    pending_range = false;
                }
                pos += 1;
            }
            b if b.is_ascii() => {
                body.push(char::from(b));
                has_member = true;
                can_start_range = !pending_range;
                pending_range = false;
                pos += 1;
            }
            b => {
                if let Some(ch) = utf8_multibyte_str(&pattern[pos..]) {
                    body.push_str(ch);
                    has_member = true;
                    can_start_range = !pending_range;
                    pending_range = false;
                    pos += ch.len();
                } else {
                    push_invalid_class_byte(
                        b,
                        pattern,
                        pos,
                        &mut body,
                        &mut has_member,
                        &mut can_start_range,
                        &mut pending_range,
                    );
                    pos += 1;
                }
            }
        }
    }

    // Unterminated bracket expression: pass through so the regex engine reports it.
    out.push('[');
    if negated {
        out.push('^');
    }
    out.push_str(&body);
    pos
}

/// REs requiring the fancy_regex capabilities rather than the
/// faster regex::bytes engine.
// False positives only result in a small performance pessimization,
// so this is just a maximally sensitive, good-enough approximation.
// For example, r"\\1" and r"[\1]" will match, whereas only a number
// after an odd number of backslashes and outside a character class
// should match.
static NEEDS_FANCY_RE: LazyLock<ByteRegex> = LazyLock::new(|| ByteRegex::new(r"\\[1-9]").unwrap());

/// All characters signifying that the match must be handled by an RE
/// rather than by plain string pattern matching.
// These do not include the ^$ metacharacters, which we can easily handle.
// Plain string fixed-string matching is currently faster than Regex
// matching, because Regex always constructs an automaton and needs
// to handle state transitions, whereas plain string matching can
// use tailored CPU string or vectored instructions.
pub(crate) static NEEDS_RE: LazyLock<ByteRegex> = LazyLock::new(|| {
    regex::bytes::RegexBuilder::new(
        r"(?x) # Turn on verbose mode
          ( ^                   # Non-escaped: i.e. at BOL
             | ^[^\\]            # or after a BOL non \
             | [^\\] {2}         # or after two non \ characters
             | \\.               # or after a consumed or escaped \
           )
           (                     # A potentially incompatible match
              [.?|+()\[{*]       # Any magic RE character
                                 # Some are operators so illegal at
                                 # BOL but they should error there,
                                 # not use them as literals.
             | \\[WwDdSsPp]      # Unicode classes
             | \\[AzBb<>]        # Empty matches
             | \\[0-9]           # Back-references
           )
        ",
    )
    .unicode(false)
    .dot_matches_new_line(true)
    .build()
    .unwrap()
});

#[derive(Clone, Debug)]
/// Types of literal string anchored matches
enum AnchoredMatch {
    Begin, // ^...
    End,   // ...$
    Both,  // ^...$
    Free,  // ...
}

#[derive(Clone, Debug)]
/// A fast Regex-like matcher for literal strings using memchr:memmem
pub struct LiteralMatcher {
    needle: Arc<[u8]>,         // Bytes without any anchors; cheap to clone
    match_type: AnchoredMatch, // Type of anchoring specified
}

impl LiteralMatcher {
    /// Construct a new matcher based on a needle possible with anchors.
    pub fn new(needle: impl AsRef<[u8]>) -> Self {
        let needle_bytes = needle.as_ref();
        if needle_bytes[0] == b'^' && needle_bytes[needle_bytes.len() - 1] == b'$' {
            LiteralMatcher {
                match_type: AnchoredMatch::Both,
                needle: needle_bytes[1..needle_bytes.len() - 1].into(),
            }
        } else if needle_bytes[0] == b'^' {
            LiteralMatcher {
                match_type: AnchoredMatch::Begin,
                needle: needle_bytes[1..needle_bytes.len()].into(),
            }
        } else if needle_bytes[needle_bytes.len() - 1] == b'$' {
            LiteralMatcher {
                match_type: AnchoredMatch::End,
                needle: needle_bytes[0..needle_bytes.len() - 1].into(),
            }
        } else {
            LiteralMatcher {
                match_type: AnchoredMatch::Free,
                needle: needle_bytes.into(),
            }
        }
    }

    /// Returns the start index of a match, if any
    fn anchored_find(&self, haystack: &[u8]) -> Option<usize> {
        let nlen = self.needle.len();
        let hlen = haystack.len();

        match self.match_type {
            AnchoredMatch::Both => {
                if hlen == nlen && haystack == &*self.needle {
                    Some(0)
                } else {
                    None
                }
            }
            AnchoredMatch::Begin => {
                if hlen >= nlen && haystack[..nlen] == *self.needle {
                    Some(0)
                } else {
                    None
                }
            }
            AnchoredMatch::End => {
                if hlen >= nlen && haystack[hlen - nlen..] == *self.needle {
                    Some(hlen - nlen)
                } else {
                    None
                }
            }
            AnchoredMatch::Free => memmem::find(haystack, &self.needle),
        }
    }

    /// Return true if the needle occurs in the haystack.
    pub fn is_match(&self, haystack: &[u8]) -> bool {
        self.anchored_find(haystack).is_some()
    }

    /// Return the position and contents of the matched needle.
    pub fn find<'t>(&self, haystack: &'t [u8]) -> Option<(usize, usize, &'t [u8])> {
        self.anchored_find(haystack).map(|start| {
            let end = start + self.needle.len();
            (start, end, &haystack[start..end])
        })
    }

    /// Return all positions and contents of the matched needle.
    pub fn iter<'t>(
        &'t self,
        haystack: &'t [u8],
    ) -> Box<dyn Iterator<Item = (usize, usize, &'t [u8])> + 't> {
        let needle = &self.needle;
        let nlen = needle.len();

        match self.match_type {
            AnchoredMatch::Both | AnchoredMatch::Begin | AnchoredMatch::End => {
                // At most one match; yield it if present
                Box::new(self.find(haystack).into_iter())
            }
            AnchoredMatch::Free => {
                // Multiple potential matches
                Box::new(memmem::find_iter(haystack, needle).map(move |start| {
                    let end = start + nlen;
                    (start, end, &haystack[start..end])
                }))
            }
        }
    }
}

/// Return the passed pattern without any backslash escapes.
pub fn remove_escapes(pattern: &[u8]) -> Vec<u8> {
    let mut result = Vec::with_capacity(pattern.len());
    let mut pos = 0;

    while pos < pattern.len() {
        let byte = pattern[pos];
        pos += 1;
        if byte == b'\\' {
            if let Some(&next) = pattern.get(pos) {
                result.push(next);
                pos += 1;
            }
        } else {
            result.push(byte);
        }
    }

    result
}

#[derive(Clone, Debug)]
/// A UTF-8 `fancy_regex` with a lazily compiled Latin-1 fallback for inputs
/// containing invalid UTF-8 bytes.
pub struct FancyUtf8Regex {
    utf8: FancyRegex,
    pattern: Arc<[u8]>,
    raw: Arc<OnceLock<Option<FancyRegex>>>,
}

impl FancyUtf8Regex {
    fn new(utf8: FancyRegex, pattern: &[u8]) -> Self {
        Self {
            utf8,
            pattern: pattern.into(),
            raw: Arc::new(OnceLock::new()),
        }
    }

    fn raw_fallback(&self) -> Option<&FancyRegex> {
        self.raw
            .get_or_init(|| {
                let latin1 = ensure_dotall(&utf8_latin1_fancy_pattern(&self.pattern));
                FancyRegexBuilder::new(&latin1).build().ok()
            })
            .as_ref()
    }
}

#[derive(Clone, Debug)]
/// A regular expression that can be implemented in diverse efficient ways
pub enum Regex {
    Literal(LiteralMatcher),   // Fastest: literal bytes
    Byte(ByteRegex),           // Slower: byte-based RE
    Fancy(FancyUtf8Regex),     // Slowest: RE supporting UTF-8 and back-references
    FancyRawBytes(FancyRegex), // Slowest: UTF-8 RE with raw invalid pattern bytes + back-references
    FancyBytes(FancyRegex),    // Slowest: byte-mode RE supporting bytes and back-references
}

/// Ensure that a regex matches GNU sed's default semantics for `.`
/// through the appropriate use of the s flag.
pub fn ensure_dotall(pattern: &str) -> String {
    // Add (?s) if no flags present.
    if !pattern.starts_with("(?") {
        return format!("(?s){pattern}");
    }

    let Some(close) = pattern.find(')') else {
        // Malformed inline flag group.
        return pattern.to_owned();
    };

    // Add s flag to ?(...) unless 's' or its complement 'm' is there.
    let flags = &pattern[2..close];

    // A group such as `(?:...)` holds no flags of its own.
    if !flags.bytes().all(|b| b.is_ascii_alphabetic()) {
        return format!("(?s){pattern}");
    }

    if flags.contains('m') || flags.contains('s') {
        pattern.to_owned()
    } else {
        format!("(?{flags}s){}", &pattern[close + 1..])
    }
}

impl Regex {
    /// Construct the most efficient RE-like matching engine possible.
    pub fn new(pattern: impl AsRef<[u8]>, character_mode: CharacterMode) -> UResult<Self> {
        let pattern = pattern.as_ref();
        if NEEDS_FANCY_RE.is_match(pattern) {
            if character_mode == CharacterMode::Byte {
                // fancy_regex has no syntax for a raw non-ASCII byte:
                // even in BytesMode::Ascii, \xNN denotes the code point
                // U+00NN, which is matched as its UTF-8 encoding.
                let pattern = std::str::from_utf8(pattern)
                    .ok()
                    .filter(|pattern| pattern.is_ascii())
                    .ok_or_else(|| {
                        USimpleError::new(
                            2,
                            "back-references combined with non-ASCII bytes are not supported in byte mode",
                        )
                    })?;
                let pattern = ensure_dotall(pattern);
                return Ok(Self::FancyBytes(
                    FancyRegexBuilder::new(&pattern)
                        .bytes_mode(BytesMode::Ascii)
                        .build()
                        .map_err(|e| USimpleError::new(2, e.to_string()))?,
                ));
            }
            let (utf8_pat, has_raw_bytes) = utf8_byte_regex_pattern(pattern);
            if has_raw_bytes {
                let latin1_pat = ensure_dotall(&utf8_latin1_fancy_pattern(pattern));
                return Ok(Self::FancyRawBytes(
                    FancyRegexBuilder::new(&latin1_pat)
                        .build()
                        .map_err(|e| USimpleError::new(2, e.to_string()))?,
                ));
            }
            let utf8_pat = ensure_dotall(&utf8_pat);
            Ok(Self::Fancy(FancyUtf8Regex::new(
                FancyRegexBuilder::new(&utf8_pat)
                    .build()
                    .map_err(|e| USimpleError::new(2, e.to_string()))?,
                pattern,
            )))
        } else if NEEDS_RE.is_match(pattern) {
            if character_mode == CharacterMode::Byte {
                let pattern = byte_regex_pattern(pattern);
                let pattern = &ensure_dotall(&pattern);
                Ok(Self::Byte(
                    regex::bytes::RegexBuilder::new(pattern)
                        .unicode(false)
                        .build()
                        .map_err(|e| USimpleError::new(2, e.to_string()))?,
                ))
            } else {
                let (pattern, _) = utf8_byte_regex_pattern(pattern);
                let pattern = &ensure_dotall(&pattern);
                Ok(Self::Byte(
                    ByteRegex::new(pattern).map_err(|e| USimpleError::new(2, e.to_string()))?,
                ))
            }
        } else {
            let pattern = remove_escapes(pattern);
            Ok(Self::Literal(LiteralMatcher::new(pattern)))
        }
    }

    /// Check if the regex matches the content of the IOChunk.
    pub fn is_match(&self, chunk: &mut IOChunk) -> UResult<bool> {
        match self {
            Regex::Literal(m) => Ok(m.is_match(chunk.as_bytes())),
            Regex::Byte(re) => Ok(re.is_match(chunk.as_bytes())),
            Regex::Fancy(re) => match chunk.as_str() {
                Ok(text) => re
                    .utf8
                    .is_match(text)
                    .map_err(|e| USimpleError::new(2, e.to_string())),
                Err(utf8_err) => {
                    let Some(raw) = re.raw_fallback() else {
                        return Err(utf8_err);
                    };
                    let encoded = encode_bytes_as_latin1(chunk.as_bytes());
                    raw.is_match(&encoded)
                        .map_err(|e| USimpleError::new(2, e.to_string()))
                }
            },
            Regex::FancyRawBytes(re) => {
                let encoded = encode_bytes_as_latin1(chunk.as_bytes());
                re.is_match(&encoded)
                    .map_err(|e| USimpleError::new(2, e.to_string()))
            }
            Regex::FancyBytes(re) => re
                .is_match(chunk.as_bytes())
                .map_err(|e| USimpleError::new(2, e.to_string())),
        }
    }

    /// Return an iterator over capture groups.
    pub fn captures_iter<'t>(&'t self, chunk: &'t IOChunk) -> UResult<CaptureMatches<'t>> {
        match self {
            Regex::Literal(m) => {
                let haystack = chunk.as_bytes();
                Ok(CaptureMatches::Boxed(Box::new(m.iter(haystack).map(
                    |(start, end, bytes)| {
                        Ok(Captures::Literal(Match::from_bytes(start, end, bytes)))
                    },
                ))))
            }

            Regex::Byte(re) => Ok(CaptureMatches::Byte(re.captures_iter(chunk.as_bytes()))),

            Regex::Fancy(re) => match chunk.as_str() {
                Ok(text) => Ok(CaptureMatches::Fancy(re.utf8.captures_iter(text))),
                Err(utf8_err) => {
                    let Some(raw) = re.raw_fallback() else {
                        return Err(utf8_err);
                    };
                    Ok(latin1_captures_iter(raw, chunk.as_bytes()))
                }
            },

            Regex::FancyRawBytes(re) => Ok(latin1_captures_iter(re, chunk.as_bytes())),

            Regex::FancyBytes(re) => Ok(CaptureMatches::FancyBytes(
                re.captures_iter(chunk.as_bytes()),
            )),
        }
    }

    /// Return the number of capture groups, including group 0.
    pub fn captures_len(&self) -> usize {
        match self {
            Regex::Literal(_) => 1, // Only group 0
            Regex::Byte(re) => re.captures_len(),
            Regex::Fancy(re) => re.utf8.captures_len(),
            Regex::FancyRawBytes(re) | Regex::FancyBytes(re) => re.captures_len(),
        }
    }

    /// Return the elements of the first capture.
    pub fn captures<'t>(&self, chunk: &'t IOChunk) -> UResult<Option<Captures<'t>>> {
        match self {
            Regex::Literal(m) => {
                let haystack = chunk.as_bytes();
                match m.find(haystack) {
                    Some((start, end, text)) => {
                        Ok(Some(Captures::Literal(Match::from_bytes(start, end, text))))
                    }
                    None => Ok(None),
                }
            }

            Regex::Byte(re) => {
                let bytes = chunk.as_bytes();
                Ok(re.captures(bytes).map(Captures::Byte))
            }

            Regex::Fancy(re) => match chunk.as_str() {
                Ok(text) => match re.utf8.captures(text) {
                    Ok(Some(caps)) => Ok(Some(Captures::Fancy(caps))),
                    Ok(None) => Ok(None),
                    Err(e) => Err(USimpleError::new(2, e.to_string())),
                },
                Err(utf8_err) => {
                    let Some(raw) = re.raw_fallback() else {
                        return Err(utf8_err);
                    };
                    let haystack = chunk.as_bytes();
                    let encoded = encode_bytes_as_latin1(haystack);
                    match raw.captures(encoded.as_str()) {
                        Ok(Some(caps)) => Ok(Some(latin1_captures(&encoded, haystack, &caps))),
                        Ok(None) => Ok(None),
                        Err(e) => Err(USimpleError::new(2, e.to_string())),
                    }
                }
            },

            Regex::FancyRawBytes(re) => {
                let haystack = chunk.as_bytes();
                let encoded = encode_bytes_as_latin1(haystack);
                match re.captures(encoded.as_str()) {
                    Ok(Some(caps)) => Ok(Some(latin1_captures(&encoded, haystack, &caps))),
                    Ok(None) => Ok(None),
                    Err(e) => Err(USimpleError::new(2, e.to_string())),
                }
            }

            Regex::FancyBytes(re) => match re.captures(chunk.as_bytes()) {
                Ok(Some(caps)) => Ok(Some(Captures::FancyBytes(caps))),
                Ok(None) => Ok(None),
                Err(e) => Err(USimpleError::new(2, e.to_string())),
            },
        }
    }

    /// Return a non-capturing result for a single match.
    pub fn find<'t>(&self, chunk: &'t IOChunk) -> UResult<Option<Match<'t>>> {
        match self {
            Regex::Literal(m) => {
                let haystack = chunk.as_bytes();
                match m.find(haystack) {
                    Some((start, end, bytes)) => Ok(Some(Match::from_bytes(start, end, bytes))),
                    None => Ok(None),
                }
            }

            Regex::Byte(re) => {
                let haystack = chunk.as_bytes();
                if let Some(m) = re.find(haystack) {
                    Ok(Some(Match::from_bytes(
                        m.start(),
                        m.end(),
                        &haystack[m.start()..m.end()],
                    )))
                } else {
                    Ok(None)
                }
            }

            Regex::Fancy(re) => match chunk.as_str() {
                Ok(text) => match re.utf8.find(text) {
                    Ok(Some(m)) => Ok(Some(Match::from_str(m.start(), m.end(), m.as_str()))),
                    Ok(None) => Ok(None),
                    Err(e) => Err(USimpleError::new(2, e.to_string())),
                },
                Err(utf8_err) => {
                    let Some(raw) = re.raw_fallback() else {
                        return Err(utf8_err);
                    };
                    let haystack = chunk.as_bytes();
                    let encoded = encode_bytes_as_latin1(haystack);
                    match raw.find(&encoded) {
                        Ok(Some(m)) => {
                            let (start, end) = latin1_span(&encoded, m.start(), m.end());
                            Ok(Some(Match::from_bytes(start, end, &haystack[start..end])))
                        }
                        Ok(None) => Ok(None),
                        Err(e) => Err(USimpleError::new(2, e.to_string())),
                    }
                }
            },

            Regex::FancyRawBytes(re) => {
                let haystack = chunk.as_bytes();
                let encoded = encode_bytes_as_latin1(haystack);
                match re.find(&encoded) {
                    Ok(Some(m)) => {
                        let (start, end) = latin1_span(&encoded, m.start(), m.end());
                        Ok(Some(Match::from_bytes(start, end, &haystack[start..end])))
                    }
                    Ok(None) => Ok(None),
                    Err(e) => Err(USimpleError::new(2, e.to_string())),
                }
            }

            Regex::FancyBytes(re) => match re.find(chunk.as_bytes()) {
                Ok(Some(m)) => Ok(Some(Match::from_bytes(m.start(), m.end(), m.as_bytes()))),
                Ok(None) => Ok(None),
                Err(e) => Err(USimpleError::new(2, e.to_string())),
            },
        }
    }
}

/// Unified enum for holding either byte or fancy capture iterators.
pub enum CaptureMatches<'t> {
    Boxed(Box<dyn Iterator<Item = UResult<Captures<'t>>> + 't>),
    Byte(ByteCaptureMatches<'t, 't>),
    Fancy(FancyCaptureMatches<'t, 't, str>),
    FancyBytes(FancyCaptureMatches<'t, 't, [u8]>),
}

impl<'t> Iterator for CaptureMatches<'t> {
    type Item = UResult<Captures<'t>>;

    fn next(&mut self) -> Option<Self::Item> {
        match self {
            CaptureMatches::Boxed(iter) => iter.next(),
            CaptureMatches::Byte(iter) => iter.next().map(|caps| Ok(Captures::Byte(caps))),
            CaptureMatches::Fancy(iter) => match iter.next() {
                Some(Ok(caps)) => Some(Ok(Captures::Fancy(caps))),
                Some(Err(e)) => Some(Err(USimpleError::new(
                    2,
                    format!("error retrieving RE captures: {e}"),
                ))),
                None => None,
            },
            CaptureMatches::FancyBytes(iter) => match iter.next() {
                Some(Ok(caps)) => Some(Ok(Captures::FancyBytes(caps))),
                Some(Err(e)) => Some(Err(USimpleError::new(
                    2,
                    format!("error retrieving RE captures: {e}"),
                ))),
                None => None,
            },
        }
    }
}

#[derive(Clone, Debug)]
/// Result type for RE capture get(n)
pub struct Match<'t> {
    start: usize,          // Match start
    end: usize,            // Match end
    bytes: &'t [u8],       // Actual match bytes
    text: Option<&'t str>, // UTF-8 match text when available
}

/// Provide interface compatible with Regex::Match.
impl<'t> Match<'t> {
    /// Construct a match from raw bytes.
    pub fn from_bytes(start: usize, end: usize, bytes: &'t [u8]) -> Self {
        Self {
            start,
            end,
            bytes,
            text: None,
        }
    }

    /// Construct a match from UTF-8 text.
    pub fn from_str(start: usize, end: usize, text: &'t str) -> Self {
        Self {
            start,
            end,
            bytes: text.as_bytes(),
            text: Some(text),
        }
    }

    /// Return the byte offset where the match begins.
    pub fn start(&self) -> usize {
        self.start
    }

    /// Return the byte offset just after the match.
    pub fn end(&self) -> usize {
        self.end
    }

    /// Return the match text, or an empty string when the bytes are not UTF-8.
    pub fn as_str(&self) -> &'t str {
        self.text.unwrap_or_default()
    }

    /// Return the matched bytes.
    pub fn as_bytes(&self) -> &'t [u8] {
        self.bytes
    }
}

/// Provide interface compatible with Regex::Captures.
pub enum Captures<'t> {
    Literal(Match<'t>), // only group 0
    Byte(ByteCaptures<'t>),
    Fancy(FancyCaptures<'t, str>),
    FancyBytes(FancyCaptures<'t, [u8]>),
    RawBytes {
        haystack: &'t [u8],
        groups: Vec<Option<(usize, usize)>>,
    },
}

impl<'t> Captures<'t> {
    /// Get capture group at index `i`
    /// Returns Ok(None) if the group didn't match.
    /// Returns Err if UTF-8 conversion fails (in Byte variant).
    pub fn get(&self, i: usize) -> UResult<Option<Match<'t>>> {
        match self {
            Captures::Literal(m) => Ok(if i == 0 { Some(m.clone()) } else { None }),
            Captures::Byte(caps) => match caps.get(i) {
                Some(m) => Ok(Some(Match::from_bytes(m.start(), m.end(), m.as_bytes()))),
                None => Ok(None),
            },
            Captures::Fancy(caps) => match caps.get(i) {
                Some(m) => Ok(Some(Match::from_str(m.start(), m.end(), m.as_str()))),
                None => Ok(None),
            },
            Captures::FancyBytes(caps) => match caps.get(i) {
                Some(m) => Ok(Some(Match::from_bytes(m.start(), m.end(), m.as_bytes()))),
                None => Ok(None),
            },
            Captures::RawBytes { haystack, groups } => Ok(groups
                .get(i)
                .and_then(|&span| span)
                .map(|(start, end)| Match::from_bytes(start, end, &haystack[start..end]))),
        }
    }

    /// Return the number of capture groups (including group 0).
    pub fn len(&self) -> usize {
        match self {
            Captures::Literal(_) => 1,
            Captures::Byte(caps) => caps.len(),
            Captures::Fancy(caps) => caps.len(),
            Captures::FancyBytes(caps) => caps.len(),
            Captures::RawBytes { groups, .. } => groups.len(),
        }
    }

    /// Return true if there are no captures.
    // Unused, but provided for completeness.
    pub fn is_empty(&self) -> bool {
        match self {
            Captures::Literal(_) => false, // A literal match always has group 0
            Captures::Byte(caps) => caps.len() == 0,
            Captures::Fancy(caps) => caps.len() == 0,
            Captures::FancyBytes(caps) => caps.len() == 0,
            Captures::RawBytes { groups, .. } => groups.is_empty(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rstest::rstest;

    /// Name of the `Regex` variant selected by `Regex::new`.
    fn variant_name(re: &Regex) -> &'static str {
        match re {
            Regex::Literal(_) => "Literal",
            Regex::Byte(_) => "Byte",
            Regex::Fancy(_) => "Fancy",
            Regex::FancyRawBytes(_) => "FancyRawBytes",
            Regex::FancyBytes(_) => "FancyBytes",
        }
    }

    // FANCY_RE
    #[rstest]
    #[case::back_reference(r"(\w+):\1", true)]
    #[case::non_adjacent(r"\ 1", false)]
    #[case::only_one_to_nine(r"\0", false)]
    #[case::simple_ascii(r"foo", false)]
    #[case::simple_alternation(r"foo|bar", false)]
    #[case::simple_anchored(r"^foo[0-9]+bar$", false)]
    fn test_needs_fancy_re(#[case] pat: &str, #[case] expected: bool) {
        assert_eq!(
            NEEDS_FANCY_RE.is_match(pat.as_bytes()),
            expected,
            "NEEDS_FANCY_RE on {pat:?}"
        );
    }

    // NEEDS_RE
    #[rstest]
    #[case::wildcard(br".", true)]
    #[case::plus(br"a+b", true)]
    #[case::alternation(br"foo|bar", true)]
    #[case::optional(br"abc?", true)]
    #[case::star(br"a*b", true)]
    #[case::character_class(br"[abc]", true)]
    #[case::group(br"(abc)", true)]
    // An unmatched ) must reach the RE engine, which rejects it.
    #[case::unmatched_close(br"a)", true)]
    #[case::escaped_close(br"a\)", false)]
    #[case::repetition(br"{1,2}", true)]
    #[case::digit_shorthand(br"\d", true)]
    #[case::non_space_shorthand(br"\S", true)]
    #[case::backreference(br"\1", true)]
    #[case::unicode_property(br"a\Pb", true)]
    #[case::word_start(br"\<foo", true)]
    #[case::word_end(br"foo\>", true)]
    #[case::plain(br"abc", false)]
    #[case::escaped_dot(br"a\.b", false)]
    #[case::with_space(br"hello world", false)]
    #[case::anchors_alone(br"^abc$", false)]
    #[case::trailing_escaped_dot(br"file\.", false)]
    #[case::alphanumeric(br"literal123", false)]
    #[case::escaped_backslash(br"\\", false)]
    #[case::invalid_utf8(b"\xC2\xE7\xCF\xC2", false)]
    fn test_needs_re(#[case] pat: &[u8], #[case] expected: bool) {
        assert_eq!(NEEDS_RE.is_match(pat), expected, "NEEDS_RE on {pat:?}");
    }

    // Regex::new
    #[rstest]
    #[case::assert_byte_selection(br"x*", CharacterMode::Utf8, "Byte")]
    #[case::assert_fancy(br"(.)\1", CharacterMode::Utf8, "Fancy")]
    #[case::assert_fancy_raw_bytes(b"(a)\xCE\\1", CharacterMode::Utf8, "FancyRawBytes")]
    #[case::byte_mode_backref_uses_fancy_bytes(br"(.)\1", CharacterMode::Byte, "FancyBytes")]
    #[case::assert_literal(br"x\.", CharacterMode::Utf8, "Literal")]
    fn test_regex_variant_selection(
        #[case] pattern: &[u8],
        #[case] mode: CharacterMode,
        #[case] expected: &str,
    ) {
        let re = Regex::new(pattern, mode).unwrap();
        assert_eq!(variant_name(&re), expected);
    }

    #[test]
    fn assert_byte_regex_builder_path_matches_non_utf8_bytes() {
        let re = Regex::new(b"ab.", CharacterMode::Byte).unwrap();
        assert!(matches!(re, Regex::Byte(_)));

        let mut chunk = IOChunk::new_from_str("");
        chunk.set_to_bytes(b"ab\xE9".to_vec(), true);
        assert!(re.is_match(&mut chunk).unwrap());
    }

    #[rstest]
    #[case::rejects_fancy_bytes_with_non_ascii_pattern(
        b"(\xE9)\\1",
        "back-references combined with non-ASCII bytes"
    )]
    #[case::handles_invalid_fancy_bytes_regex_gracefully(
        br"(a)\1(",
        "Opening parenthesis without closing parenthesis"
    )]
    fn test_byte_mode_regex_new_error(#[case] pattern: &[u8], #[case] expected: &str) {
        let err = Regex::new(pattern, CharacterMode::Byte)
            .unwrap_err()
            .to_string();
        assert!(err.contains(expected), "Unexpected error: {err:?}");
    }

    #[test]
    fn test_fancy_bytes_is_match_invalid_utf8() {
        let re = Regex::new(r"(.)\1", CharacterMode::Byte).unwrap();
        let mut chunk = IOChunk::new_from_str("");
        chunk.set_to_bytes(b"a\xE9\xE9b".to_vec(), true);
        assert!(re.is_match(&mut chunk).unwrap());

        chunk.set_to_bytes(b"a\xE9b".to_vec(), true);
        assert!(!re.is_match(&mut chunk).unwrap());
    }

    #[test]
    fn test_fancy_bytes_find_returns_byte_offsets() {
        let re = Regex::new(r"(.)\1", CharacterMode::Byte).unwrap();
        let mut chunk = IOChunk::new_from_str("");
        chunk.set_to_bytes(b"\xFFab\xE9\xE9".to_vec(), true);
        let m = re.find(&chunk).unwrap().expect("match");

        assert_eq!((m.start(), m.end()), (3, 5));
        assert_eq!(m.as_bytes(), b"\xE9\xE9");
        assert_eq!(m.as_str(), "");
    }

    #[test]
    fn test_fancy_bytes_captures() {
        let re = Regex::new(r"(a)(x)?b\1", CharacterMode::Byte).unwrap();
        let mut chunk = IOChunk::new_from_str("");
        chunk.set_to_bytes(b"\xE9aba".to_vec(), true);
        let caps = re.captures(&chunk).unwrap().expect("captures");

        assert_eq!(caps.len(), 3);
        assert_eq!(re.captures_len(), 3);
        let group1 = caps.get(1).unwrap().expect("group 1");
        assert_eq!((group1.start(), group1.end()), (1, 2));
        assert!(caps.get(2).unwrap().is_none());

        chunk.set_to_bytes(b"abc".to_vec(), true);
        assert!(re.captures(&chunk).unwrap().is_none());
    }

    #[test]
    fn test_fancy_bytes_find_no_match() {
        let re = Regex::new(r"(a)\1", CharacterMode::Byte).unwrap();
        let mut chunk = IOChunk::new_from_str("");
        chunk.set_to_bytes(b"ab\xE9".to_vec(), true);
        assert!(re.find(&chunk).unwrap().is_none());
    }

    #[test]
    fn test_fancy_bytes_captures_is_not_empty() {
        let re = Regex::new(r"(a)\1", CharacterMode::Byte).unwrap();
        let chunk = IOChunk::new_from_str("aa");
        let caps = re.captures(&chunk).unwrap().expect("captures");
        assert!(!caps.is_empty());
    }

    #[test]
    fn test_fancy_bytes_runtime_errors() {
        // Exceed fancy_regex's backtracking limit, which it reports as a
        // runtime error rather than a failed match.
        let re = Regex::new(r"(a|a)*\1b", CharacterMode::Byte).unwrap();
        let mut chunk = IOChunk::new_from_str("");
        chunk.set_to_bytes(vec![b'a'; 40], true);
        let limit = "Max limit for backtracking count exceeded";

        let err = re.is_match(&mut chunk).unwrap_err().to_string();
        assert!(err.contains(limit), "Unexpected error: {err:?}");

        let err = re.find(&chunk).unwrap_err().to_string();
        assert!(err.contains(limit), "Unexpected error: {err:?}");

        let err = re.captures(&chunk).err().expect("error").to_string();
        assert!(err.contains(limit), "Unexpected error: {err:?}");

        let err = re
            .captures_iter(&chunk)
            .unwrap()
            .next()
            .expect("an item")
            .err()
            .expect("error")
            .to_string();
        assert!(
            err.contains("error retrieving RE captures") && err.contains(limit),
            "Unexpected error: {err:?}"
        );
    }

    #[test]
    fn test_fancy_bytes_captures_iter() {
        let re = Regex::new(r"(.)\1", CharacterMode::Byte).unwrap();
        let mut chunk = IOChunk::new_from_str("");
        chunk.set_to_bytes(b"aa\xE9\xE9bc\xFF\xFF".to_vec(), true);
        let groups: Vec<Vec<u8>> = re
            .captures_iter(&chunk)
            .unwrap()
            .map(|caps| {
                caps.unwrap()
                    .get(1)
                    .unwrap()
                    .expect("group 1")
                    .as_bytes()
                    .to_vec()
            })
            .collect();

        assert_eq!(groups, [b"a".to_vec(), b"\xE9".to_vec(), b"\xFF".to_vec()]);
    }

    #[test]
    fn handles_invalid_regex_gracefully() {
        let err = Regex::new("(", CharacterMode::Utf8)
            .unwrap_err()
            .to_string();
        assert!(
            err.contains("unclosed group") || err.contains("error parsing"),
            "Unexpected error: {err:?}"
        );
    }

    #[rstest]
    #[case::leaves_ascii(br"a.\d", r"a.\d")]
    #[case::escapes_non_ascii_bytes(b"a\x80\xFF", r"a\x80\xFF")]
    fn test_byte_regex_pattern(#[case] input: &[u8], #[case] expected: &str) {
        assert_eq!(byte_regex_pattern(input), expected);
    }

    #[test]
    fn test_match_from_bytes_does_not_construct_text() {
        let m = Match::from_bytes(0, 3, b"abc");
        assert_eq!(m.as_bytes(), b"abc");
        assert_eq!(m.as_str(), "");
    }

    #[test]
    fn test_regex_captures_iter_returns_byte_captures() {
        let re = Regex::new(r"([ab])", CharacterMode::Utf8).unwrap();
        let chunk = IOChunk::new_from_str("aba");
        let groups: Vec<Vec<u8>> = re
            .captures_iter(&chunk)
            .unwrap()
            .map(|caps| {
                caps.unwrap()
                    .get(1)
                    .unwrap()
                    .expect("group 1")
                    .as_bytes()
                    .to_vec()
            })
            .collect();

        assert_eq!(groups, [b"a".to_vec(), b"b".to_vec(), b"a".to_vec()]);
    }

    #[test]
    fn test_regex_find_returns_byte_match() {
        let re = Regex::new(b"ab.", CharacterMode::Byte).unwrap();
        let mut chunk = IOChunk::new_from_str("");
        chunk.set_to_bytes(b"0ab\xE91".to_vec(), true);
        let m = re.find(&chunk).unwrap().expect("match");

        assert_eq!(m.start(), 1);
        assert_eq!(m.end(), 4);
        assert_eq!(m.as_bytes(), b"ab\xE9");
        assert_eq!(m.as_str(), "");
    }

    // remove_escapes
    #[rstest]
    #[case::no_escape(b"abc", b"abc")]
    #[case::escaped_dot(br"a\.c", b"a.c")]
    #[case::escaped_backslash_before_letter(br"\\d", br"\d")]
    #[case::escaped_metacharacters(br"\.\*\+\?", b".*+?")]
    #[case::escaped_backslash(br"escaped\\backslash", br"escaped\backslash")]
    #[case::trailing_escaped_backslash(br"trailing\\", br"trailing\")]
    fn test_remove_escapes(#[case] input: &[u8], #[case] expected: &[u8]) {
        assert_eq!(remove_escapes(input), expected);
    }

    // LiteralMatcher
    #[rstest]
    #[case::basic_match("needle", b"this is a needle in a haystack", true)]
    #[case::basic_no_match("needle", b"no match here", false)]
    #[case::anchor_start_match("^needle", b"needle in a haystack", true)]
    #[case::anchor_start_not_at_start("^needle", b"no needle match here", false)]
    #[case::anchor_start_short_haystack("^needle", b"no", false)]
    #[case::anchor_end_match("needle$", b"In a haystack there's a needle", true)]
    #[case::anchor_end_not_at_end("needle$", b"no needle match here", false)]
    #[case::anchor_end_short_haystack("needle$", b"no", false)]
    #[case::anchor_begin_end_match("^needle$", b"needle", true)]
    #[case::anchor_begin_end_in_middle("^needle$", b"no needle match", false)]
    #[case::anchor_begin_end_at_start("^needle$", b"needle no match", false)]
    #[case::anchor_begin_end_at_end("^needle$", b"no match needle", false)]
    #[case::anchor_begin_end_absent("^needle$", b"nada", false)]
    fn test_literal_matcher_is_match(
        #[case] pattern: &str,
        #[case] haystack: &[u8],
        #[case] expected: bool,
    ) {
        let matcher = LiteralMatcher::new(pattern);
        assert_eq!(matcher.is_match(haystack), expected);
    }

    #[test]
    fn test_literal_matcher_utf8_match() {
        let matcher = LiteralMatcher::new("✓"); // U+2713 CHECK MARK (3 bytes)
        let haystack = "contains ✓ unicode".as_bytes();
        assert!(matcher.is_match(haystack));
        let found = matcher.find(haystack).unwrap();
        assert_eq!(found.2, "✓".as_bytes());
    }

    #[rstest]
    #[case::find_location("abc", b"___abc___")]
    #[case::find_location_end("abc$", b"012abc")]
    fn test_literal_matcher_find(#[case] pattern: &str, #[case] haystack: &[u8]) {
        let matcher = LiteralMatcher::new(pattern);
        let result = matcher.find(haystack);
        assert!(result.is_some());
        let (start, end, text) = result.unwrap();
        assert_eq!((start, end), (3, 6));
        assert_eq!(text, b"abc");
    }

    #[rstest]
    #[case::iter_multiple("test", b"this test is a test of test matching", 3)]
    #[case::iter_begin("^test", b"test is a test of test matching", 1)]
    #[case::iter_end("test$", b"this test is a test of test", 1)]
    fn test_literal_matcher_iter(
        #[case] pattern: &str,
        #[case] haystack: &[u8],
        #[case] expected_count: usize,
    ) {
        let matcher = LiteralMatcher::new(pattern);
        let matches: Vec<_> = matcher.iter(haystack).collect();
        assert_eq!(matches.len(), expected_count);

        let strings: Vec<_> = matches.iter().map(|(_, _, s)| *s).collect();
        assert_eq!(strings, vec![b"test".as_slice(); expected_count]);
    }

    #[rstest]
    #[case::no_match("missing")]
    #[case::anchored_no_match("^see$")]
    fn test_literal_matcher_absent(#[case] pattern: &str) {
        let matcher = LiteralMatcher::new(pattern);
        let haystack = b"nothing to see here";
        assert!(!matcher.is_match(haystack));
        assert!(matcher.find(haystack).is_none());
        assert_eq!(matcher.iter(haystack).count(), 0);
    }

    // ensure_dotall
    #[rstest]
    #[case::prepends_s_when_no_flag_group("abc", "(?s)abc")]
    #[case::adds_s_when_no_m_or_s("(?i)abc", "(?is)abc")]
    #[case::adds_s_to_empty_flag_group("(?)abc", "(?s)abc")]
    #[case::prepends_s_before_a_non_capturing_group("(?:a)b", "(?s)(?:a)b")]
    #[case::prepends_s_before_an_optional_non_capturing_group("(?:a.)?", "(?s)(?:a.)?")]
    #[case::leaves_m_unchanged("(?m)abc", "(?m)abc")]
    #[case::leaves_m_after_i_unchanged("(?im)abc", "(?im)abc")]
    #[case::leaves_m_before_i_unchanged("(?mi)abc", "(?mi)abc")]
    #[case::leaves_existing_s_unchanged("(?s)abc", "(?s)abc")]
    #[case::leaves_existing_s_after_i_unchanged("(?is)abc", "(?is)abc")]
    #[case::leaves_malformed_flag_group_unchanged("(?iabc", "(?iabc")]
    fn test_ensure_dotall(#[case] input: &str, #[case] expected: &str) {
        assert_eq!(ensure_dotall(input), expected);
    }

    #[test]
    fn test_utf8_regex_with_invalid_utf8_bytes() {
        let re = Regex::new(b"\xCE.+", CharacterMode::Utf8).unwrap();
        let mut chunk = IOChunk::new_from_str("");
        chunk.set_to_bytes(b"\xCEabc".to_vec(), true);
        assert!(re.is_match(&mut chunk).unwrap());

        let re_class = Regex::new(b"[\xCE]", CharacterMode::Utf8).unwrap();
        chunk.set_to_bytes(b"\xCE".to_vec(), true);
        assert!(!re_class.is_match(&mut chunk).unwrap());

        let re_neg = Regex::new(b"[^\xCE]", CharacterMode::Utf8).unwrap();
        chunk.set_to_bytes(b"a".to_vec(), true);
        assert!(re_neg.is_match(&mut chunk).unwrap());
        chunk.set_to_bytes(b"\xCE".to_vec(), true);
        assert!(!re_neg.is_match(&mut chunk).unwrap());

        let re_mixed = Regex::new(b"[a\xCE]", CharacterMode::Utf8).unwrap();
        chunk.set_to_bytes(b"a".to_vec(), true);
        assert!(re_mixed.is_match(&mut chunk).unwrap());
        chunk.set_to_bytes(b"\xCE".to_vec(), true);
        assert!(!re_mixed.is_match(&mut chunk).unwrap());

        // Dropping \xCE must not synthesize [a-z] from [a\xCE-z].
        assert!(Regex::new(b"[a\xCE-z]", CharacterMode::Utf8).is_err());

        // [a-\xCE] keeps \xCE as range end U+00CE instead of collapsing to [a-].
        let re_range_end = Regex::new(b"[a-\xCE]", CharacterMode::Utf8).unwrap();
        chunk.set_to_bytes(b"b".to_vec(), true);
        assert!(re_range_end.is_match(&mut chunk).unwrap());
        chunk.set_to_bytes(b"-".to_vec(), true);
        assert!(!re_range_end.is_match(&mut chunk).unwrap());
        chunk.set_to_bytes(b"\xCE".to_vec(), true);
        assert!(!re_range_end.is_match(&mut chunk).unwrap());

        // Back-references with raw invalid UTF-8 bytes in UTF-8 mode.
        let re_backref = Regex::new(b"(a)\xCE(?:\\1)", CharacterMode::Utf8).unwrap();
        assert_eq!(re_backref.captures_len(), 2);
        chunk.set_to_bytes(b"a\xCEa".to_vec(), true);
        assert!(re_backref.is_match(&mut chunk).unwrap());
        let found = re_backref.find(&chunk).unwrap().expect("match");
        assert_eq!((found.start(), found.end()), (0, 3));
        assert_eq!(found.as_bytes(), b"a\xCEa");
        let caps = re_backref.captures(&chunk).unwrap().expect("captures");
        assert_eq!(caps.len(), 2);
        assert!(!caps.is_empty());
        assert_eq!(caps.get(1).unwrap().unwrap().as_bytes(), b"a");
        let iter_matches: Vec<Vec<u8>> = re_backref
            .captures_iter(&chunk)
            .unwrap()
            .map(|c| c.unwrap().get(0).unwrap().unwrap().as_bytes().to_vec())
            .collect();
        assert_eq!(iter_matches, vec![b"a\xCEa".to_vec()]);

        // Back-references with valid UTF-8 pattern on invalid UTF-8 input.
        let re_dot_backref = Regex::new(br"(.)(?:\1)", CharacterMode::Utf8).unwrap();
        chunk.set_to_bytes(b"\xCE".to_vec(), true);
        assert!(!re_dot_backref.is_match(&mut chunk).unwrap());
        assert!(re_dot_backref.find(&chunk).unwrap().is_none());
        assert!(re_dot_backref.captures(&chunk).unwrap().is_none());
        chunk.set_to_bytes(b"a\xCEbb".to_vec(), true);
        assert!(re_dot_backref.is_match(&mut chunk).unwrap());
        let found = re_dot_backref.find(&chunk).unwrap().expect("match");
        assert_eq!((found.start(), found.end()), (2, 4));
        assert_eq!(found.as_bytes(), b"bb");
        let caps = re_dot_backref.captures(&chunk).unwrap().expect("captures");
        assert_eq!(caps.get(1).unwrap().unwrap().as_bytes(), b"b");
        let iter_matches: Vec<Vec<u8>> = re_dot_backref
            .captures_iter(&chunk)
            .unwrap()
            .map(|c| c.unwrap().get(0).unwrap().unwrap().as_bytes().to_vec())
            .collect();
        assert_eq!(iter_matches, vec![b"bb".to_vec()]);

        // Back-reference with raw invalid byte + dot/multiline/case-insensitive.
        let re_raw_dot = Regex::new(b"(?m)(a)\xCE.*(?:\\1)", CharacterMode::Utf8).unwrap();
        chunk.set_to_bytes(b"a\xCEba".to_vec(), true);
        assert!(re_raw_dot.is_match(&mut chunk).unwrap());
        chunk.set_to_bytes(b"a\xCE\xB1a".to_vec(), true);
        assert!(!re_raw_dot.is_match(&mut chunk).unwrap());
        let re_raw_neg = Regex::new(b"[^a]\xCE(b)(?:\\1)", CharacterMode::Utf8).unwrap();
        chunk.set_to_bytes(b"x\xCEbb".to_vec(), true);
        assert!(re_raw_neg.is_match(&mut chunk).unwrap());
        chunk.set_to_bytes(b"\xCE\xCEbb".to_vec(), true);
        assert!(!re_raw_neg.is_match(&mut chunk).unwrap());
        let re_raw_any = Regex::new(b"[^\xCE](a)(?:\\1)\xCE", CharacterMode::Utf8).unwrap();
        chunk.set_to_bytes(b"xaa\xCE".to_vec(), true);
        assert!(re_raw_any.is_match(&mut chunk).unwrap());
        let re_raw_mb = Regex::new(b"\xCE\xB1\xCE(a)(?:\\1)", CharacterMode::Utf8).unwrap();
        chunk.set_to_bytes(b"\xCE\xB1\xCEaa".to_vec(), true);
        assert!(re_raw_mb.is_match(&mut chunk).unwrap());
        let re_raw_esc = Regex::new(b"\\\xCE(a)(?:\\1)", CharacterMode::Utf8).unwrap();
        chunk.set_to_bytes(b"\xCEaa".to_vec(), true);
        assert!(re_raw_esc.is_match(&mut chunk).unwrap());
    }
}
