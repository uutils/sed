// Definitions for the compiled code data structures
//
// SPDX-License-Identifier: MIT
// Copyright (c) 2025 Diomidis Spinellis
//
// This file is part of the uutils sed package.
// It is licensed under the MIT License.
// For the full copyright and license information, please view the LICENSE
// file that was distributed with this source code.

use crate::sed::error_handling::{ScriptLocation, runtime_error};
use crate::sed::fast_regex::{Captures, Match, Regex};
use crate::sed::named_reader::NamedReader;
use crate::sed::named_writer::NamedWriter;
use crate::sed::script_char_provider::ScriptCharProvider;
use crate::sed::script_line_provider::ScriptLineProvider;

use std::cell::RefCell;
use std::collections::HashMap;
use std::convert::Infallible;
use std::path::PathBuf; // For file descriptors and equivalent
use std::rc::Rc;
use uucore::error::UResult;

#[derive(Debug, Default, Clone)]
/// Compilation and processing options provided mostly through the
/// command-line interface
pub struct ProcessingContext {
    // Command-line flags with corresponding names
    pub all_output_files: bool,
    pub debug: bool,
    pub regex_extended: bool,
    pub follow_symlinks: bool,
    pub in_place: bool,
    pub in_place_suffix: Option<String>,
    pub length: usize,
    pub quiet: bool,
    pub posix: bool,
    pub separate: bool,
    pub sandbox: bool,
    pub unbuffered: bool,
    pub null_data: bool,
    pub uutil_extensions: bool,

    // Other context
    /// Currently processed input file name (not script)
    pub input_name: PathBuf,
    /// Current input line number
    pub line_number: usize,
    /// True if this is the last address of a range
    pub last_address: bool,
    /// True if the line read is the last line
    pub last_line: bool,
    /// True if the file is the last file of the ones specified
    pub last_file: bool,
    /// Stop processing further input.
    pub stop_processing: bool,
    /// Stop without writing a missing final newline (`Q`).
    pub quit_silently: bool,
    /// Whether sed operates on bytes or UTF-8 characters
    pub character_mode: CharacterMode,
    /// Previously compiled RE, saved for reuse when specifying an empty RE
    pub saved_regex: Option<Rc<Regex>>,
    /// Modification of input processing action
    // This is required to avoid doubly borrowing the reader in the 'N'
    // command.
    pub input_action: Option<InputAction>,
    /// Hold space
    pub hold: ByteSpace,
    /// Location of each `{` still open at compile time, innermost last
    pub open_blocks: Vec<ScriptLocation>,
    /// Command associated with each label
    pub label_to_command_map: HashMap<String, Rc<RefCell<Command>>>,
    /// Shared `R` readers keyed by file path, so that all `R` commands naming
    /// the same file advance a single cursor, matching GNU sed.
    pub named_readers: HashMap<PathBuf, Rc<RefCell<NamedReader>>>,
    /// Shared `w` writers keyed by file path, so that all `w` commands and
    /// `s///w` flags naming the same file append to one stream, as GNU sed does.
    pub named_writers: HashMap<PathBuf, Rc<RefCell<NamedWriter>>>,
    /// Commands with a (latchable and resetable) address range
    pub range_commands: Vec<Rc<RefCell<Command>>>,
    /// True if a substitution was made as specified in the t command
    pub substitution_made: bool,
    /// Elements to append at the end of each command processing cycle
    pub append_elements: Vec<AppendElement>,
}

#[derive(Clone, Debug)]
/// Elements that shall be appended at the end of each command processing cycle
pub enum AppendElement {
    Text(Rc<[u8]>), // The specified text bytes
    Path(PathBuf),  // The contents of the specified file path
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
/// Whether sed operates on bytes or UTF-8 characters
pub enum CharacterMode {
    Byte, // Interpret data as arbitrary bytes (C/POSIX locale).
    #[default]
    Utf8, // Interpret data as UTF-8 characters (UTF-8 locale).
}

#[derive(Clone, Debug, Default, PartialEq)]
/// A space mirroring IOChunk without mmap-backed storage.
pub struct ByteSpace {
    pub content: Vec<u8>,  // Line content without newline
    pub has_newline: bool, // True if \n-terminated
}

#[derive(Debug)]
/// Types of address specifications that precede commands
pub enum Address {
    Re(Option<Rc<Regex>>),   // Line that matches (optional) regex
    Line(usize),             // Specific line
    RelLine(usize),          // Relative line
    Last,                    // Last line
    StepMatch(usize),        // Lines matching specified step from first
    StepStart(usize, usize), // first~step starting a range: first, first+step, ...
    StepEnd(usize),          // Range ending at specified step from first
}

#[derive(Debug)]
/// A single part of an RE replacement
pub enum ReplacementPart {
    Literal(Vec<u8>), // Normal text
    WholeMatch,       // &
    Group(u32),       // \1 to \9
    Upper,            // \U: uppercase until \L or \E (GNU extension)
    Lower,            // \L: lowercase until \U or \E (GNU extension)
    UpperFirst,       // \u: uppercase next character (GNU extension)
    LowerFirst,       // \l: lowercase next character (GNU extension)
    End,              // \E: end \U/\L conversion (GNU extension)
}

// The maximum value allowed in regex quantifier
pub const RE_DUP_MAX: usize = 32767;

/// Regex modes (BRE or ERE)
#[derive(Copy, Clone, Debug)]
pub enum RegexMode {
    Basic,
    Extended,
}

#[derive(Debug)]
/// All specified replacements for an RE
pub struct ReplacementTemplate {
    pub parts: Vec<ReplacementPart>,
    pub max_group_number: usize, // Highest used group number (e.g. 8 for \8)
    /// Where the first reference to `max_group_number` appears in the script.
    pub max_group_location: Option<ScriptLocation>,
    /// With `--posix`, like GNU sed, a reference to a group the RE lacks
    /// expands to nothing instead of being an error.
    pub missing_groups_are_empty: bool,
}

impl Default for ReplacementTemplate {
    /// Create an empty template.
    fn default() -> Self {
        ReplacementTemplate::new(Vec::new())
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum CaseConversion {
    Upper,
    Lower,
}

impl CaseConversion {
    fn map_byte(self, byte: u8) -> u8 {
        match self {
            Self::Upper => byte.to_ascii_uppercase(),
            Self::Lower => byte.to_ascii_lowercase(),
        }
    }

    fn map_char(self, ch: char) -> char {
        // sed needs simple mappings. Rust's full mappings can expand one
        // character into several, e.g. ß to SS and İ to i plus a dot.
        const MAPPER: icu_casemap::CaseMapperBorrowed<'static> = icu_casemap::CaseMapper::new();
        if ch.is_ascii() {
            return char::from(self.map_byte(ch as u8));
        }
        match self {
            Self::Upper => MAPPER.simple_uppercase(ch),
            Self::Lower => MAPPER.simple_lowercase(ch),
        }
    }
}

fn append_converted(
    result: &mut Vec<u8>,
    input: &[u8],
    persistent: Option<CaseConversion>,
    mut single: Option<CaseConversion>,
    character_mode: CharacterMode,
) {
    result.reserve(input.len());
    let mut next_case = || single.take().or(persistent);
    if character_mode == CharacterMode::Byte || input.is_ascii() {
        for &b in input {
            result.push(next_case().map_or(b, |case| case.map_byte(b)));
        }
        return;
    }

    for chunk in input.utf8_chunks() {
        let mut chars = chunk.valid().chars();
        while let Some(ch) = chars.next() {
            let mapped = next_case().map_or(ch, |case| case.map_char(ch));
            result.extend_from_slice(mapped.encode_utf8(&mut [0; 4]).as_bytes());
            if persistent.is_none() {
                result.extend_from_slice(chars.as_str().as_bytes());
                break;
            }
        }
        if !chunk.invalid().is_empty() {
            // The invalid byte consumes a pending conversion too.
            next_case();
            result.extend_from_slice(chunk.invalid());
        }
    }
}

impl ReplacementTemplate {
    /// Construct from the parts
    pub fn new(parts: Vec<ReplacementPart>) -> Self {
        let max_group_number = parts
            .iter()
            .filter_map(|part| match part {
                ReplacementPart::Group(n) => Some(*n),
                _ => None,
            })
            .max()
            .unwrap_or(0);

        Self {
            parts,
            max_group_number: max_group_number.try_into().unwrap(),
            max_group_location: None,
            missing_groups_are_empty: false,
        }
    }

    fn render_parts<'a, E>(
        &self,
        character_mode: CharacterMode,
        group: impl Fn(usize) -> Result<&'a [u8], E>,
    ) -> Result<Vec<u8>, E> {
        if let [ReplacementPart::Literal(s)] = self.parts.as_slice() {
            return Ok(s.clone());
        }

        let mut result = Vec::new();
        let mut persistent = None;
        let mut single = None;
        let mut carried = None;
        for part in &self.parts {
            let direct = single.take();
            let first = direct.or(carried.take());
            let bytes = match part {
                ReplacementPart::Literal(s) => s.as_slice(),
                ReplacementPart::WholeMatch => group(0)?,
                ReplacementPart::Group(n) => group(*n as usize)?,
                ReplacementPart::Upper => {
                    persistent = Some(CaseConversion::Upper);
                    continue;
                }
                ReplacementPart::Lower => {
                    persistent = Some(CaseConversion::Lower);
                    continue;
                }
                ReplacementPart::End => {
                    persistent = None;
                    continue;
                }
                ReplacementPart::UpperFirst => {
                    single = Some(CaseConversion::Upper);
                    continue;
                }
                ReplacementPart::LowerFirst => {
                    single = Some(CaseConversion::Lower);
                    continue;
                }
            };

            if bytes.is_empty() {
                // GNU sed carries \u or \l past one empty capture only.
                carried = direct;
            } else if persistent.is_none() && first.is_none() {
                result.extend_from_slice(bytes);
            } else {
                append_converted(&mut result, bytes, persistent, first, character_mode);
            }
        }
        Ok(result)
    }

    /// Apply the template to the given RE captures.
    /// Example:
    /// let result = regex.replace_all(input, |caps: &Captures| {
    ///    template.apply_captures(&command, caps, character_mode) });
    /// A reused RE may have fewer groups than the template requires.
    pub fn apply_captures(
        &self,
        command: &Command,
        caps: &Captures<'_>,
        character_mode: CharacterMode,
    ) -> UResult<Vec<u8>> {
        if self.max_group_number > caps.len() - 1 && !self.missing_groups_are_empty {
            return runtime_error(
                &command.location,
                format!(
                    "invalid reference \\{} on command's RHS",
                    self.max_group_number
                ),
            );
        }

        self.render_parts(character_mode, |i| {
            Ok(caps.get(i)?.map(|m| m.as_bytes()).unwrap_or_default())
        })
    }

    /// Apply the template to the given RE single match.
    pub fn apply_match(&self, m: &Match<'_>, character_mode: CharacterMode) -> Vec<u8> {
        let Ok(result) = self.render_parts(character_mode, |i| {
            Ok::<_, Infallible>(if i == 0 { m.as_bytes() } else { &[] })
        });
        result
    }
}

#[derive(Debug, Default)]
/// Substitution command
pub struct Substitution {
    pub regex: Option<Rc<Regex>>,                     // Regular expression
    pub replacement: ReplacementTemplate,             // Specified broken-down replacement
    pub occurrence: usize,                            // Which occurrence to substitute
    pub global: bool,                                 // True if 'g' flag: also every later one
    pub print_flag: bool,                             // True if 'p' flag
    pub p_before_e: bool,                             // True if 'p' appears before 'e'
    pub ignore_case: bool,                            // True if 'I' flag
    pub execute: bool,                                // True if 'e' flag (GNU extension)
    pub multiline: bool,                              // True if 'm' or 'M' flag (GNU extension)
    pub write_file: Option<Rc<RefCell<NamedWriter>>>, // Writer to file if 'w' flag is used
}

#[derive(Debug, PartialEq, Eq)]
/// Result of parsing a transliteration string in byte or character mode.
pub enum ParsedTransliteration {
    Bytes(Vec<u8>),
    Text(String),
}

/// The block of the first and most common Unicode characters:
/// ASCII, Latin Extended, Greek, Curillic, Coptic, Arabic, etc.
/// It comprises all UCS-2 characters.  We use a fast lookup array for these.
const COMMON_UNICODE: usize = 2048;

#[derive(Debug)]
/// Transliteration command (y)
pub struct Transliteration {
    byte_fast: [u8; 256],
    unicode_fast: [char; COMMON_UNICODE],
    unicode_slow: HashMap<char, char>,
    pub(crate) is_byte_identity: bool,
}

impl Default for Transliteration {
    /// Create a new Transliteration with identity mapping for the fast-path.
    fn default() -> Self {
        let mut fast = [0u8; 256];
        for (slot, value) in fast.iter_mut().zip(0..=u8::MAX) {
            *slot = value;
        }
        let mut unicode_fast = ['\0'; COMMON_UNICODE];
        for (slot, cp) in unicode_fast.iter_mut().zip(0u32..) {
            *slot = char::from_u32(cp).unwrap_or('\0');
        }
        Self {
            byte_fast: fast,
            unicode_fast,
            unicode_slow: HashMap::new(),
            is_byte_identity: true,
        }
    }
}

impl Transliteration {
    /// Create through character mappings from `source` to `target`.
    pub fn from_strings(source: &str, target: &str) -> Self {
        let mut result = Self::default();
        for (from, to) in source.chars().zip(target.chars()) {
            result.insert(from, to);
        }
        result
    }

    /// Create through byte mappings from `source` to `target`.
    pub fn from_bytes(source: &[u8], target: &[u8]) -> Self {
        let mut result = Self::default();
        for (&from, &to) in source.iter().zip(target) {
            result.byte_fast[from as usize] = to;
        }
        result
    }

    /// Set a transliteration mapping from one character to another.
    fn insert(&mut self, from: char, to: char) {
        let cp = from as usize;
        if cp < COMMON_UNICODE {
            self.unicode_fast[cp] = to;
        } else {
            self.unicode_slow.insert(from, to);
        }
        if from.is_ascii() && to.is_ascii() {
            self.byte_fast[from as usize] = to as u8;
        } else {
            self.is_byte_identity = false;
        }
    }

    /// Look up a character transliteration.
    pub fn lookup_char(&self, ch: char) -> char {
        let cp = ch as usize;
        if cp < COMMON_UNICODE {
            self.unicode_fast[cp]
        } else {
            self.unicode_slow.get(&ch).copied().unwrap_or(ch)
        }
    }

    /// Fast byte lookup for pure ASCII transliterations.
    pub fn lookup_byte(&self, byte: u8) -> u8 {
        self.byte_fast[byte as usize]
    }
}

#[derive(Debug)]
/// An internally compiled command.
pub struct Command {
    pub code: char,                         // Command code
    pub addr1: Option<Address>,             // Start address
    pub addr2: Option<Address>,             // End address
    pub non_select: bool,                   // True if '!'
    pub start_line: Option<usize>,          // Start line number (or None if unlatched)
    pub range_started: bool,                // True once the range has been entered
    pub data: CommandData,                  // Command-specific data
    pub next: Option<Rc<RefCell<Command>>>, // Pointer to next command
    pub location: ScriptLocation,           // Command's definition location
}

impl Default for Command {
    fn default() -> Self {
        Command {
            code: '_',
            addr1: None,
            addr2: None,
            non_select: false,
            start_line: None,
            range_started: false,
            data: CommandData::None,
            next: None,
            location: ScriptLocation::default(),
        }
    }
}

impl Command {
    /// Construct with position information from the given providers.
    pub fn at_position(lines: &ScriptLineProvider, line: &ScriptCharProvider) -> Self {
        Command {
            location: ScriptLocation::at_position(lines, line),
            ..Default::default()
        }
    }
}

#[derive(Debug)]
/// Command-specific data
/// After parsing, t, T, b Label elements are converted into BranchTarget ones.
pub enum CommandData {
    None,
    BranchTarget(Option<Rc<RefCell<Command>>>), // Commands for 'b', 't', 'T', '{'
    Label(Option<String>),                      // Label name for 'b', 't', 'T', ':'
    Path(PathBuf),                              // File path for 'r'
    NamedReader(Rc<RefCell<NamedReader>>),      // Successive file lines for 'R'
    NamedWriter(Rc<RefCell<NamedWriter>>),      // File output for 'w'
    Number(usize),                              // Number for 'l', 'q', 'Q' (GNU)
    Substitution(Box<Substitution>),            // Substitute command 's'
    Text(Rc<[u8]>),                             // Text for 'a', 'c', 'i'
    Transliteration(Box<Transliteration>),      // Transliteration command 'y'
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
/// Flag for space modifications
pub enum SpaceFlag {
    Append,  // Append to contents
    Replace, // Replace contents
}

#[derive(Debug, Clone)]
/// Action to execute after reading a new input line
pub struct InputAction {
    /// Next command to execute (rather than commands from start)
    pub next_command: Option<Rc<RefCell<Command>>>,
    /// How the read line becomes the pattern space
    pub next_line: NextLine,
}

#[derive(Debug, Clone)]
/// How a line read by `n` or `N` becomes the pattern space
pub enum NextLine {
    /// Replace the pattern space with the line (`n`)
    Replace,
    /// Append the line, after a newline, to these contents (`N`)
    Append {
        contents: Vec<u8>,
        /// Whether the contents ended with a newline, used when no next line comes
        has_newline: bool,
    },
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::sed::fast_io::IOChunk;
    use rstest::rstest;

    // Return the captures for the RE applied to the specified string
    fn caps_for<'a>(re: &str, chunk: &'a mut IOChunk) -> Captures<'a> {
        Regex::new(re, CharacterMode::Utf8)
            .unwrap()
            .captures(chunk)
            .unwrap()
            .expect("captures")
    }

    #[rstest]
    // s/foo//
    #[case::empty_template(vec![], "foo", "foo", b"")]
    // s/abc/hello/
    #[case::literal_only(
        vec![ReplacementPart::Literal(b"hello".to_vec())],
        "abc",
        "abc",
        b"hello"
    )]
    // s/foo\d+/got: &/
    #[case::whole_match(
        vec![
            ReplacementPart::Literal(b"got: ".to_vec()),
            ReplacementPart::WholeMatch,
        ],
        r"foo\d+",
        "foo42",
        b"got: foo42"
    )]
    // s/foo(\d+)/number: \1/
    #[case::backreference(
        vec![
            ReplacementPart::Literal(b"number: ".to_vec()),
            ReplacementPart::Group(1),
        ],
        r"foo(\d+)",
        "foo42",
        b"number: 42"
    )]
    // s/(\w+):(\d+)/key: \1, value: \2/
    #[case::multiple_parts(
        vec![
            ReplacementPart::Literal(b"key: ".to_vec()),
            ReplacementPart::Group(1),
            ReplacementPart::Literal(b", value: ".to_vec()),
            ReplacementPart::Group(2),
        ],
        r"(\w+):(\d+)",
        "x:123",
        b"key: x, value: 123"
    )]
    #[case::unmatched_group(
        vec![ReplacementPart::Literal(b"X".to_vec()), ReplacementPart::Group(1)],
        "(a)?b",
        "b",
        b"X"
    )]
    #[case::pending_after_empty_group(
        vec![ReplacementPart::UpperFirst, ReplacementPart::Group(1), ReplacementPart::Literal(b"xy".to_vec())],
        "(b?)-",
        "-",
        b"Xy"
    )]
    #[case::persistent_after_empty_group(
        vec![ReplacementPart::Upper, ReplacementPart::Group(1), ReplacementPart::Literal(b"xy".to_vec())],
        "(b?)-",
        "-",
        b"XY"
    )]
    fn test_apply_captures(
        #[case] parts: Vec<ReplacementPart>,
        #[case] re: &str,
        #[case] input: &str,
        #[case] expected: &[u8],
    ) {
        let template = ReplacementTemplate::new(parts);
        let input = &mut IOChunk::new_from_str(input);
        let caps = caps_for(re, input);
        let cmd = Command::default();

        let result = template
            .apply_captures(&cmd, &caps, CharacterMode::Utf8)
            .unwrap();
        assert_eq!(result, expected);
    }

    #[test]
    fn test_apply_match_uses_matched_bytes() {
        let template = ReplacementTemplate::new(vec![
            ReplacementPart::Literal(b"<".to_vec()),
            ReplacementPart::WholeMatch,
            ReplacementPart::Literal(b">".to_vec()),
        ]);
        let m = Match::from_bytes(1, 3, b"\xE9x");

        assert_eq!(template.apply_match(&m, CharacterMode::Utf8), b"<\xE9x>");
    }

    #[rstest]
    #[case::continuation(b"\x80abc", b"\x80ABC")]
    #[case::overlong(b"\xC0\xAF", b"\xC0\xAF")]
    #[case::out_of_range(b"\xF5\x80\x80\x80", b"\xF5\x80\x80\x80")]
    #[case::truncated(b"\xE2\x82", b"\xE2\x82")]
    #[case::interrupted(b"\xE2\x28\xA1", b"\xE2\x28\xA1")]
    #[case::mixed("é € 😀abc".as_bytes(), "É € 😀ABC".as_bytes())]
    fn test_case_conversion_matched_bytes(#[case] input: &[u8], #[case] expected: &[u8]) {
        let template =
            ReplacementTemplate::new(vec![ReplacementPart::Upper, ReplacementPart::WholeMatch]);
        let m = Match::from_bytes(0, input.len(), input);
        assert_eq!(template.apply_match(&m, CharacterMode::Utf8), expected);
    }

    #[test]
    // s/(\w+):(\d+)/key: \1, value: \3/
    fn test_invalid_group() {
        let template = ReplacementTemplate::new(vec![
            ReplacementPart::Literal(b"key: ".to_vec()),
            ReplacementPart::Group(1),
            ReplacementPart::Literal(b", value: ".to_vec()),
            ReplacementPart::Group(3),
        ]);
        let input = &mut IOChunk::new_from_str("x:123");
        let caps = caps_for(r"(\w+):(\d+)", input);
        let cmd = Command::default();

        let result = template.apply_captures(&cmd, &caps, CharacterMode::Utf8);
        assert!(result.is_err());

        let msg = result.unwrap_err().to_string();
        assert!(msg.contains("invalid reference \\3"));
    }

    // max_group_number
    #[rstest]
    #[case::with_case_conversion(
        vec![ReplacementPart::UpperFirst, ReplacementPart::Group(2), ReplacementPart::End],
        2
    )]
    #[case::with_groups(
        vec![
            ReplacementPart::Literal(b"a".to_vec()),
            ReplacementPart::Group(2),
            ReplacementPart::WholeMatch,
            ReplacementPart::Group(5),
            ReplacementPart::Literal(b"z".to_vec()),
        ],
        5
    )]
    #[case::without_groups(
        vec![
            ReplacementPart::Literal(b"no".to_vec()),
            ReplacementPart::WholeMatch,
            ReplacementPart::Literal(b"groups".to_vec()),
        ],
        0
    )]
    fn test_max_group_number(#[case] parts: Vec<ReplacementPart>, #[case] expected: usize) {
        let template = ReplacementTemplate::new(parts);
        assert_eq!(template.max_group_number, expected);
    }

    // Transliteration
    // Creation and internal functions
    #[test]
    fn test_identity_lookup_fast_path() {
        let t = Transliteration::default();
        assert_eq!(t.lookup_char('A'), 'A');
        assert_eq!(t.lookup_char('z'), 'z');
        assert_eq!(t.lookup_char('\u{07FF}'), '\u{07FF}'); // highest 2-byte UTF-8 char
    }

    #[test]
    fn test_identity_lookup_slow_path() {
        let t = Transliteration::default();
        assert_eq!(t.lookup_char('\u{0800}'), '\u{0800}'); // just outside fast path
        assert_eq!(t.lookup_char('\u{1F600}'), '\u{1F600}'); // 😀
    }

    #[test]
    fn test_from_bytes_and_lookup_byte() {
        let t = Transliteration::from_bytes(b"a\xE9", b"Z!");
        assert_eq!(t.lookup_byte(b'a'), b'Z');
        assert_eq!(t.lookup_byte(0xE9), b'!');
        assert_eq!(t.lookup_byte(b'b'), b'b');
    }

    #[rstest]
    #[case::ascii_only("ab", "xy", true)]
    #[case::non_ascii_source("aé", "xy", false)]
    #[case::non_ascii_target("ab", "xé", false)]
    fn test_is_byte_identity_tracks_non_ascii_character_mappings(
        #[case] source: &str,
        #[case] target: &str,
        #[case] expected: bool,
    ) {
        assert_eq!(
            Transliteration::from_strings(source, target).is_byte_identity,
            expected
        );
    }

    #[test]
    fn test_insert_and_lookup_fast_path() {
        let mut t = Transliteration::default();
        t.insert('a', 'α');
        t.insert('b', 'β');
        assert_eq!(t.lookup_char('a'), 'α');
        assert_eq!(t.lookup_char('b'), 'β');
        assert_eq!(t.lookup_char('c'), 'c'); // unchanged
    }

    #[test]
    fn test_insert_and_lookup_slow_path() {
        let mut t = Transliteration::default();
        t.insert('🦀', 'c'); // U+1F980 Crab emoji -> 'c'
        assert_eq!(t.lookup_char('🦀'), 'c');
        assert_eq!(t.lookup_char('🦁'), '🦁'); // unchanged
    }

    #[test]
    fn test_overwrite_mapping() {
        let mut t = Transliteration::default();
        t.insert('x', '1');
        assert_eq!(t.lookup_char('x'), '1');
        t.insert('x', '2');
        assert_eq!(t.lookup_char('x'), '2');
    }

    #[test]
    fn test_all_fast_path_mapped_to_space() {
        let mut t = Transliteration::default();
        for cp in 0..COMMON_UNICODE {
            if let Some(ch) = u32::try_from(cp).ok().and_then(char::from_u32) {
                t.insert(ch, ' ');
            }
        }
        assert_eq!(t.lookup_char('A'), ' ');
        assert_eq!(t.lookup_char('\u{07FF}'), ' ');
    }

    // from_strings
    #[test]
    fn test_basic_transliteration() {
        let t = Transliteration::from_strings("abcδ", "1234");

        assert_eq!(t.lookup_char('a'), '1');
        assert_eq!(t.lookup_char('b'), '2');
        assert_eq!(t.lookup_char('c'), '3');
        assert_eq!(t.lookup_char('δ'), '4');
        assert_eq!(t.lookup_char('e'), 'e'); // not mapped, fallback
    }

    #[test]
    fn test_unicode_slow_path() {
        let source = "é漢🦀";
        let target = "e文c";
        let t = Transliteration::from_strings(source, target);

        assert_eq!(t.lookup_char('é'), 'e');
        assert_eq!(t.lookup_char('漢'), '文');
        assert_eq!(t.lookup_char('🦀'), 'c');
        assert_eq!(t.lookup_char('x'), 'x'); // fast fallback
        assert_eq!(t.lookup_char('文'), '文'); // slow fallback
    }

    #[test]
    fn test_overwrite_fast_path() {
        let t = Transliteration::from_strings("aa", "12");
        assert_eq!(t.lookup_char('a'), '2'); // last mapping wins
    }
}
