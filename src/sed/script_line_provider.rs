//! Provide the script contents line by line
//
// SPDX-License-Identifier: MIT
// Copyright (c) 2025 Diomidis Spinellis
//
// This file is part of the uutils sed package.
// It is licensed under the MIT License.
// For the full copyright and license information, please view the LICENSE
// file that was distributed with this source code.

use std::ffi::OsString;
use std::fmt;
use std::fs::File;
use std::io::{self, BufRead, BufReader};
#[cfg(unix)]
use std::os::unix::ffi::OsStringExt;
use std::path::PathBuf;

use uucore::display::Quotable;
use uucore::error::{FromIo, UResult, USimpleError};

#[derive(Debug, PartialEq)]
/// The specification of a script: through a string, raw bytes, or a file
pub enum ScriptValue {
    StringVal(String),
    BytesVal(Vec<u8>),
    PathVal(PathBuf),
}

impl ScriptValue {
    /// Convert a CLI script argument into a [`ScriptValue`], preserving
    /// non-UTF-8 bytes on Unix.
    pub fn from_os_string(value: OsString) -> UResult<Self> {
        match value.into_string() {
            Ok(s) => Ok(Self::StringVal(s)),
            #[cfg(unix)]
            Err(os) => Ok(Self::BytesVal(os.into_vec())),
            #[cfg(not(unix))]
            Err(_) => Err(USimpleError::new(
                1,
                "invalid UTF-8 in script argument".to_string(),
            )),
        }
    }
}

#[derive(Debug)]
/// The provider of script lines across all specified scripts
/// Scripts can be specified to sed as files or as strings.
pub struct ScriptLineProvider {
    sources: Vec<ScriptValue>,
    state: State,
}

/// Encapsulation of the script line provider's state
enum State {
    NotStarted, // Processing has not yet started
    Active {
        index: usize,
        reader: Box<dyn BufRead>, // Object on which read_line is called
        input_name: String,       // Input description (path or script string)
        line_number: usize,       // Current line number
    },
    // All scripts have been processed; keeps the last position for errors
    // raised at the end of the script.
    Done {
        input_name: String,
        line_number: usize,
    },
}

impl ScriptLineProvider {
    /// Construct the script provider from the specified script sources
    pub fn new(sources: Vec<ScriptValue>) -> Self {
        Self {
            sources,
            state: State::NotStarted,
        }
    }

    /// Return the currently processed script line number.
    pub fn get_line_number(&self) -> usize {
        match &self.state {
            State::Active { line_number, .. } | State::Done { line_number, .. } => *line_number,
            State::NotStarted => 0,
        }
    }

    /// Return the currently processed script descriptive name.
    pub fn get_input_name(&self) -> &str {
        match &self.state {
            State::Active { input_name, .. } | State::Done { input_name, .. } => {
                input_name.as_str()
            }
            State::NotStarted => "",
        }
    }

    /// Read one line from `reader`, without its trailing newline.
    fn read_trimmed_line(
        reader: &mut Box<dyn BufRead>,
        line_number: &mut usize,
    ) -> UResult<Option<Vec<u8>>> {
        let mut line = Vec::new();
        let bytes = reader.read_until(b'\n', &mut line)?;
        if bytes == 0 {
            Ok(None)
        } else {
            *line_number += 1;
            if line.ends_with(b"\n") {
                line.pop();
            }
            Ok(Some(line))
        }
    }

    /// Return the next script line to process across all scripts.
    pub fn next_line(&mut self) -> UResult<Option<Vec<u8>>> {
        loop {
            let advance = match &mut self.state {
                State::NotStarted => Some(0),
                State::Active {
                    index,
                    reader,
                    line_number,
                    ..
                } => match Self::read_trimmed_line(reader, line_number)? {
                    Some(line) => return Ok(Some(line)),
                    None => Some(*index + 1),
                },
                State::Done { .. } => {
                    return Ok(None);
                }
            };

            if let Some(next_index) = advance {
                self.advance_source(next_index)?;
            }
        }
    }

    /// Return the next script line from the currently active script source,
    /// without advancing to subsequent script sources if the current one has ended.
    pub fn next_line_within_source(&mut self) -> UResult<Option<Vec<u8>>> {
        match &mut self.state {
            State::Active {
                reader,
                line_number,
                ..
            } => Self::read_trimmed_line(reader, line_number),
            State::NotStarted | State::Done { .. } => Ok(None),
        }
    }

    // Move to the next available script source.
    fn advance_source(&mut self, next_index: usize) -> UResult<()> {
        if next_index >= self.sources.len() {
            self.state = State::Done {
                input_name: self.get_input_name().to_string(),
                line_number: self.get_line_number(),
            };
            return Ok(());
        }

        match &self.sources[next_index] {
            ScriptValue::StringVal(s) => {
                let cursor = std::io::Cursor::new(s.as_bytes().to_vec());
                self.state = State::Active {
                    index: next_index,
                    reader: Box::new(BufReader::new(cursor)),
                    input_name: format!("<script argument {}>", next_index + 1),
                    line_number: 0,
                };
            }
            ScriptValue::BytesVal(bytes) => {
                let cursor = std::io::Cursor::new(bytes.clone());
                self.state = State::Active {
                    index: next_index,
                    reader: Box::new(BufReader::new(cursor)),
                    input_name: format!("<script argument {}>", next_index + 1),
                    line_number: 0,
                };
            }
            ScriptValue::PathVal(p) => {
                if p.to_string_lossy() == "-" {
                    // Unlock stdin if the script before this one was read from it.
                    self.state = State::NotStarted;
                    self.state = State::Active {
                        index: next_index,
                        reader: Box::new(io::stdin().lock()),
                        input_name: "<stdin>".to_string(),
                        line_number: 0,
                    };
                } else {
                    // An unreadable script file is a fatal I/O error: exit 4.
                    let file = File::open(p)
                        .map_err_context(|| format!("error opening script file {}", p.quote()))
                        .map_err(|e| USimpleError::new(4, e.to_string()))?;
                    self.state = State::Active {
                        index: next_index,
                        reader: Box::new(BufReader::new(file)),
                        input_name: p.to_string_lossy().to_string(),
                        line_number: 0,
                    };
                }
            }
        }

        Ok(())
    }
}

impl fmt::Debug for State {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            State::NotStarted => f.debug_struct("NotStarted").finish(),
            State::Done {
                input_name,
                line_number,
            } => f
                .debug_struct("Done")
                .field("input_name", input_name)
                .field("line_number", line_number)
                .finish(),
            State::Active {
                index,
                input_name,
                line_number,
                ..
            } => f
                .debug_struct("Active")
                .field("index", index)
                .field("input_name", input_name)
                .field("line_number", line_number)
                .field("reader", &"<BufRead>")
                .finish(),
        }
    }
}

#[cfg(test)]
impl ScriptLineProvider {
    pub fn with_active_state(input_name: &str, line_number: usize) -> Self {
        Self {
            sources: vec![],
            state: State::Active {
                input_name: input_name.to_string(),
                line_number,
                index: 0,
                reader: Box::new(io::empty()),
            },
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;
    use tempfile::NamedTempFile;

    #[test]
    fn test_string_source() {
        let input = vec![
            ScriptValue::StringVal("line one\nline two\n".to_string()),
            ScriptValue::StringVal("line three".to_string()),
        ];
        let mut provider = ScriptLineProvider::new(input);

        let mut lines = Vec::new();
        while let Some(line) = provider.next_line().unwrap() {
            lines.push(String::from_utf8(line).unwrap().trim_end().to_string());
        }

        assert_eq!(lines, vec!["line one", "line two", "line three"]);
    }

    #[test]
    fn test_file_source() {
        let mut temp_file = NamedTempFile::new().unwrap();
        writeln!(temp_file, "file line 1").unwrap();
        writeln!(temp_file, "file line 2").unwrap();

        let input = vec![ScriptValue::PathVal(temp_file.path().to_path_buf())];
        let mut provider = ScriptLineProvider::new(input);

        let mut lines = Vec::new();
        while let Some(line) = provider.next_line().unwrap() {
            lines.push(String::from_utf8(line).unwrap().trim_end().to_string());
        }

        assert_eq!(lines, vec!["file line 1", "file line 2"]);
    }

    #[test]
    fn test_mixed_source() {
        let mut temp_file = NamedTempFile::new().unwrap();
        writeln!(temp_file, "file line 1").unwrap();
        writeln!(temp_file, "file line 2").unwrap();
        let temp_file2 = NamedTempFile::new().unwrap();

        let input = vec![
            ScriptValue::PathVal(temp_file.path().to_path_buf()),
            ScriptValue::StringVal("script line 1".to_string()),
            ScriptValue::PathVal(temp_file.path().to_path_buf()),
            ScriptValue::StringVal(String::new()),
            ScriptValue::PathVal(temp_file2.path().to_path_buf()),
            ScriptValue::StringVal("other script line 1".to_string()),
        ];
        let mut provider = ScriptLineProvider::new(input);

        let mut lines = Vec::new();
        while let Some(line) = provider.next_line().unwrap() {
            lines.push(String::from_utf8(line).unwrap().trim_end().to_string());
        }

        assert_eq!(
            lines,
            vec![
                "file line 1",
                "file line 2",
                "script line 1",
                "file line 1",
                "file line 2",
                "other script line 1",
            ]
        );
    }

    #[test]
    fn test_getters() {
        let input = vec![
            ScriptValue::StringVal("l1\nl2\n".to_string()),
            ScriptValue::StringVal("l3".to_string()),
        ];
        let mut provider = ScriptLineProvider::new(input);

        if let Some(line) = provider.next_line().unwrap() {
            assert_eq!(String::from_utf8(line).unwrap().trim(), "l1");
            assert_eq!(provider.get_line_number(), 1);
            assert_eq!(provider.get_input_name(), "<script argument 1>");
        } else {
            panic!("Expected a line");
        }

        if let Some(line) = provider.next_line().unwrap() {
            assert_eq!(String::from_utf8(line).unwrap().trim(), "l2");
            assert_eq!(provider.get_line_number(), 2);
            assert_eq!(provider.get_input_name(), "<script argument 1>");
        } else {
            panic!("Expected a line");
        }

        if let Some(line) = provider.next_line().unwrap() {
            assert_eq!(String::from_utf8(line).unwrap().trim(), "l3");
            assert_eq!(provider.get_line_number(), 1);
            assert_eq!(provider.get_input_name(), "<script argument 2>");
        } else {
            panic!("Expected a line");
        }
    }

    #[test]
    fn test_file_source_preserves_invalid_utf8_bytes() {
        let mut temp_file = NamedTempFile::new().unwrap();
        temp_file.write_all(b"s/\xC2\xE7/X/\n").unwrap();

        let input = vec![ScriptValue::PathVal(temp_file.path().to_path_buf())];
        let mut provider = ScriptLineProvider::new(input);

        assert_eq!(provider.next_line().unwrap().unwrap(), b"s/\xC2\xE7/X/");
    }

    #[test]
    fn test_bytes_source_preserves_invalid_utf8_bytes() {
        let input = vec![ScriptValue::BytesVal(b"s/\xC2\xE7/X/\ny/\xCE/Z/".to_vec())];
        let mut provider = ScriptLineProvider::new(input);

        assert_eq!(provider.next_line().unwrap().unwrap(), b"s/\xC2\xE7/X/");
        assert_eq!(provider.next_line().unwrap().unwrap(), b"y/\xCE/Z/");
        assert!(provider.next_line().unwrap().is_none());
    }
}
