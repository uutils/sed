// An abstraction for output files created on entry and flushed on exit
//
// SPDX-License-Identifier: MIT
// Copyright (c) 2025 Diomidis Spinellis
//
// This file is part of the uutils sed package.
// It is licensed under the MIT License.
// For the full copyright and license information, please view the LICENSE
// file that was distributed with this source code.

use crate::sed::error_handling::{ScriptLocation, runtime_error};

use std::cell::RefCell;
use std::fs::{File, OpenOptions};
use std::io::{BufWriter, Stdout, Write, stdout};
use std::path::{Path, PathBuf};
use std::rc::Rc;

use uucore::display::Quotable;
use uucore::error::UResult;

thread_local! {
    /// Global list of all writers that should be flushed at shutdown
    static FLUSH_LIST: RefCell<Vec<Rc<RefCell<NamedWriter>>>> = const { RefCell::new(Vec::new()) };
}

#[derive(Debug)]
/// Where a `NamedWriter` sends its lines
enum Sink {
    File(BufWriter<File>),
    /// `/dev/stdout`, which GNU sed treats as its standard output rather than
    /// a file to open (see `is_stdout`).
    Stdout(Stdout),
}

#[derive(Debug)]
/// Writer that tracks its file name for better error messages
pub struct NamedWriter {
    pub path: PathBuf,
    writer: Sink,
    location: ScriptLocation,
    pending_newline: bool, // The last line written lacked its newline
}

impl NamedWriter {
    /// Create a new writer, truncate the file, and register it for flushing.
    pub fn new(path: PathBuf, location: ScriptLocation) -> UResult<Rc<RefCell<Self>>> {
        let sink = if path == Path::new("/dev/stdout") {
            // Not opened, so a redirected stdout is not truncated.
            Sink::Stdout(stdout())
        } else {
            let file = OpenOptions::new()
                .create(true)
                .write(true)
                .truncate(true)
                .open(&path)
                .map_err(|e| {
                    runtime_error::<()>(&location, format!("creating file {}: {}", path.quote(), e))
                        .unwrap_err()
                })?;
            Sink::File(BufWriter::new(file))
        };

        let writer = Rc::new(RefCell::new(NamedWriter {
            path,
            writer: sink,
            location,
            pending_newline: false,
        }));

        FLUSH_LIST.with(|list| list.borrow_mut().push(Rc::clone(&writer)));
        Ok(writer)
    }

    /// Return true if this is `/dev/stdout`, which GNU sed treats as its own
    /// standard output rather than a file to open.
    pub fn is_stdout(&self) -> bool {
        matches!(self.writer, Sink::Stdout(_))
    }

    fn writer(&mut self) -> &mut dyn Write {
        match &mut self.writer {
            Sink::File(file) => file,
            Sink::Stdout(stdout) => stdout,
        }
    }

    /// Record whether the line about to be written lacks its newline, and
    /// return whether the previous one did.
    pub fn defer_newline(&mut self, missing: bool) -> bool {
        std::mem::replace(&mut self.pending_newline, missing)
    }

    /// Write String to the file, possibly with a newline, returning errors.
    pub fn write_line(&mut self, line: &str, newline: bool) -> UResult<()> {
        self.write_line_bytes(line.as_bytes(), newline)
    }

    /// Write bytes to the file, possibly with a newline, returning errors.
    /// A missing newline is written before any further line.
    pub fn write_line_bytes(&mut self, line: &[u8], newline: bool) -> UResult<()> {
        let pending = self.defer_newline(!newline);
        let writer = self.writer();
        (if pending {
            writer.write_all(b"\n")
        } else {
            Ok(())
        })
        .and_then(|()| writer.write_all(line))
        .and_then(|()| {
            if newline {
                writer.write_all(b"\n")
            } else {
                Ok(())
            }
        })
        .map_err(|e| {
            runtime_error::<()>(
                &self.location,
                format!("writing to file {}: {e}", self.path.quote()),
            )
            .unwrap_err()
        })
    }

    /// Flush the writer, returning a descriptive error.
    pub fn flush(&mut self) -> UResult<()> {
        self.writer().flush().map_err(|e| {
            runtime_error::<()>(
                &self.location,
                format!("writing to file {}: {}", self.path.quote(), e),
            )
            .unwrap_err()
        })
    }
}

/// Flush buffered content to the file, returning descriptive errors.
pub fn flush_all() -> UResult<()> {
    FLUSH_LIST.with(|cell| {
        for handle in cell.borrow().iter() {
            handle.borrow_mut().flush()?;
        }

        Ok(())
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use rstest::rstest;
    use std::fs;
    use tempfile::NamedTempFile;

    #[rstest]
    #[case::appends_newline(true, b"a\xE9\n")]
    #[case::appends_no_newline(false, b"a\xE9")]
    fn test_write_line_bytes(#[case] add_newline: bool, #[case] expected: &[u8]) {
        let file = NamedTempFile::new().unwrap();
        let path = file.path().to_path_buf();
        let writer = NamedWriter::new(path.clone(), ScriptLocation::default()).unwrap();

        writer
            .borrow_mut()
            .write_line_bytes(b"a\xE9", add_newline)
            .unwrap();
        writer.borrow_mut().flush().unwrap();

        assert_eq!(fs::read(path).unwrap(), expected);
    }

    #[test]
    fn test_write_line_bytes_reports_deferred_newline_error() {
        let file = NamedTempFile::new().unwrap();
        let path = file.path().to_path_buf();
        let mut writer = NamedWriter {
            path: path.clone(),
            // Unbuffered writes to a read-only handle fail immediately.
            writer: Sink::File(BufWriter::with_capacity(0, File::open(&path).unwrap())),
            location: ScriptLocation {
                input_name: Rc::from("script.sed"),
                line_number: 3,
                column_number: 7,
                ..ScriptLocation::default()
            },
            pending_newline: false,
        };

        writer.write_line_bytes(b"", false).unwrap();
        // Only the deferred newline has bytes to write.
        let error = writer.write_line_bytes(b"", false).unwrap_err();
        assert_eq!(error.code(), 2);
        let message = error.to_string();
        assert!(message.starts_with("script.sed:3:7: error: "));
        assert!(message.contains("writing to file"));
        assert!(message.contains(path.to_str().unwrap()));
    }
}
