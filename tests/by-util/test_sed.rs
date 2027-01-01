// Integration tests
//
// SPDX-License-Identifier: MIT
// Copyright (c) 2025 Diomidis Spinellis
//
// This file is part of the uutils sed package.
// It is licensed under the MIT License.
// For the full copyright and license information, please view the LICENSE
// file that was distributed with this source code.

use std::fs;
use std::io::{Read, Write};

#[cfg(unix)]
use assert_fs::fixture::{FileWriteStr, PathChild};

use rstest::rstest;
use sha2::{Digest, Sha256};
use tempfile::NamedTempFile;
use uutests::new_ucmd;
use uutests::util::TestScenario;
use uutests::util_name;

////////////////////////////////////////////////////////////
// Test application's invocation
#[test]
fn test_invalid_arg() {
    new_ucmd!().arg("--definitely-invalid").fails().code_is(1);
}

#[test]
fn test_version() {
    let short = new_ucmd!()
        .arg("-V")
        .succeeds()
        .no_stderr()
        .stdout_str()
        .to_owned();

    new_ucmd!()
        .arg("--version")
        .succeeds()
        .no_stderr()
        .stdout_is(&short);

    assert!(short.contains("uutils"));
}

#[test]
fn test_help_mentions_uutils() {
    new_ucmd!()
        .arg("--help")
        .succeeds()
        .no_stderr()
        .stdout_contains("part of uutils");
}

#[test]
fn test_debug() {
    new_ucmd!().args(&["--debug", ""]).succeeds();
}

#[test]
fn test_silent_alias() {
    new_ucmd!().args(&["--silent", ""]).succeeds();
}

#[test]
fn test_missing_script_file_exit_code() {
    new_ucmd!()
        .args(&["-f", "no-such-script-file.sed"])
        .fails_with_code(4)
        .stderr_contains("no-such-script-file.sed");
}

#[test]
fn test_missing_script_argument() {
    new_ucmd!()
        .args(&["-n"])
        .fails()
        .code_is(1)
        .stderr_contains("missing script");
}

#[test]
fn test_no_arguments() {
    new_ucmd!()
        .fails()
        .code_is(1)
        .stdout_contains("Stream editor for filtering and transforming text");
}

#[test]
fn test_positional_script_ok() {
    new_ucmd!().arg("l").succeeds().code_is(0);
}

#[test]
fn test_empty_positional_script_ok() {
    new_ucmd!().arg("").succeeds().code_is(0);
}

#[test]
fn test_e_script_ok() {
    new_ucmd!().args(&["-e", "l"]).succeeds();
}

#[test]
fn test_f_script_ok() {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-f", "script/hanoi.sed"])
        .succeeds()
        .stdout_is_bytes(b"");
}

////////////////////////////////////////////////////////////
// Test simple I/O processing
#[rstest]
fn test_no_script_stdin(
    #[values(
        "input/two-lines.txt",
        "input/no-new-line.txt",
        "input/dots-4k.txt",
        "input/dots-8k.txt",
        "input/dots-64k.txt"
    )]
    fixture: &str,
) {
    new_ucmd!()
        .arg("")
        .pipe_in_fixture(fixture)
        .succeeds()
        .stdout_is_fixture(fixture);
}

#[rstest]
fn test_no_script_file(
    #[values(
        "input/two-lines.txt",
        "input/no-new-line.txt",
        "input/dots-4k.txt",
        "input/dots-8k.txt",
        "input/dots-64k.txt"
    )]
    fixture: &str,
) {
    new_ucmd!()
        .args(&["-e", "", fixture])
        .succeeds()
        .stdout_is_fixture(fixture);
}

/// Test correct functioning of copy_file_range.
#[test]
fn test_multiple_input_files() {
    new_ucmd!()
        .args(&[
            "-e",
            "",
            "input/dots-64k.txt",
            "input/no-new-line.txt",
            "input/dots-64k.txt",
        ])
        .succeeds()
        .stdout_is_fixture("output/multiple_input_files");
}

#[rstest]
fn test_delete_stdin(
    #[values(
        "input/two-lines.txt",
        "input/no-new-line.txt",
        "input/dots-4k.txt",
        "input/dots-8k.txt",
        "input/dots-64k.txt"
    )]
    fixture: &str,
) {
    new_ucmd!()
        .arg("d")
        .pipe_in_fixture(fixture)
        .succeeds()
        .no_stdout();
}

#[rstest]
fn test_delete_file(
    #[values(
        "input/two-lines.txt",
        "input/no-new-line.txt",
        "input/dots-4k.txt",
        "input/dots-8k.txt",
        "input/dots-64k.txt"
    )]
    fixture: &str,
) {
    new_ucmd!()
        .args(&["-e", "d", fixture])
        .succeeds()
        .no_stdout();
}

#[rstest]
#[cfg(unix)]
fn test_special_file(
    #[values(
        "input/two-lines.txt",
        "input/no-new-line.txt",
        "input/dots-4k.txt",
        "input/dots-8k.txt",
        "input/dots-64k.txt"
    )]
    fixture: &str,
) {
    // To test path avoiding copy_file_range
    let devnull = fs::File::create("/dev/null").unwrap();

    new_ucmd!()
        .args(&["-e", "", fixture])
        .set_stdout(devnull)
        .succeeds();
}

/// Run sed with `args` and check that its output matches `output/<fixture>`.
fn check_output(args: &[&str], fixture: &str) {
    new_ucmd!()
        .args(args)
        .succeeds()
        .stdout_is_fixture(format!("output/{fixture}"));
}

////////////////////////////////////////////////////////////
// Individual command tests

// Input files
const LINES1: &str = "input/lines1";
const LINES2: &str = "input/lines2";
const NO_NEW_LINE: &str = "input/no-new-line.txt";

////////////////////////////////////////////////////////////
// Comments
#[rstest]
#[case::comment(&["-n", "-e", "4p;# comment", LINES1], "comment")]
#[case::comment_silent(&["-e", "#n", "-e", "4p", LINES1], "comment_silent")]
#[case::comment_no_silent(&["-e", "4p;#n comment", LINES1], "comment_no_silent")]
fn comments(#[case] args: &[&str], #[case] expected: &str) {
    check_output(args, expected);
}

////////////////////////////////////////////////////////////
// Address ranges: One and two, numeric and pattern
#[rstest]
#[case::addr_one_line(&["-n", "-e", "4p", LINES1], "addr_one_line")]
#[case::addr_straddle(&["-n", "-e", "20p", LINES1, LINES2], "addr_straddle")]
#[case::addr_last_one_file(&["-n", "-e", "$p", LINES1], "addr_last_one_file")]
#[case::addr_last_two_files(&["-n", "-e", "$p", LINES1, LINES2], "addr_last_two_files")]
#[case::addr_append_empty(&["-e", "$a\\\nhello", "input/empty"], "addr_append_empty")]
#[case::addr_last_empty(&["-n", "-e", "$p", LINES1, "input/empty", LINES2], "addr_last_empty")]
#[case::addr_past_last(&["-n", "-e", "20p", LINES1], "addr_past_last")]
#[case::addr_not_found(&["-n", "-e", "/NOTFOUND/p", LINES1], "addr_not_found")]
#[case::addr_found(&["-n", "/l1_7/p", LINES1], "addr_found")]
#[case::addr_found_space(&["-n", " /l1_7/ p", LINES1], "addr_found_space")]
#[case::addr_escaped_delimiter(&["-n", "\\_l1\\_7_p", LINES1], "addr_escaped_delimiter")]
#[case::addr_range_numeric(&["-n", "1,4p", LINES1], "addr_range_numeric")]
#[case::addr_range_to_last(&["-n", "1,$p", LINES1, LINES2], "addr_range_to_last")]
#[case::addr_range_to_pattern(&["-n", "1,/l2_9/p", LINES1, LINES2], "addr_range_to_pattern")]
#[case::addr_range_straddle(&["-n", "/l1_3/,/l2_3/p", LINES1, LINES2], "addr_range_straddle")]
#[case::addr_range_separate(
    &["-n", "--separate", "/l1_3/,/l2_3/p", LINES1, LINES2],
    "addr_range_separate"
)]
#[case::addr_range_from_zero_to_pattern(
    &["-n", "0,/_1/p", LINES1],
    "addr_range_from_zero_to_pattern"
)]
#[case::addr_pattern_to_last(&["-n", "/4/,$p", LINES1, LINES2], "addr_pattern_to_last")]
#[case::addr_pattern_to_straddle(&["-n", "/4/,20p", LINES1, LINES2], "addr_pattern_to_straddle")]
#[case::addr_pattern_to_pattern(&["-n", "/4/,/10/p", LINES1, LINES2], "addr_pattern_to_pattern")]
#[case::addr_pattern_straddle(&["-n", "/l2_3/,/l1_8/p", LINES1, LINES2], "addr_pattern_straddle")]
#[case::addr_range_reverse(&["-n", "12,3p", LINES1, LINES2], "addr_range_reverse")]
#[case::addr_pattern_range_reverse(
    &["-n", "/l1_7/,3p", LINES1, LINES2],
    "addr_pattern_range_reverse"
)]
#[case::addr_numeric_to_relative(&["-n", "13,+4p", LINES1, LINES2], "addr_numeric_to_relative")]
#[case::addr_pattern_to_relative(&["-n", "/l1_6/,+2p", LINES1, LINES2], "addr_pattern_to_relative")]
#[case::addr_numeric_relative_straddle(&["-n", "12,+1p", LINES1], "addr_numeric_relative_straddle")]
#[case::addr_first_separate(&["-n", "--separate", "1p", LINES1, LINES2], "addr_first_separate")]
#[case::addr_last_separate(&["-ns", "$p", LINES1, LINES2], "addr_last_separate")]
#[case::addr_two_lines_semicolon(&["-n", "-e", "4p;8p", LINES1], "addr_two_lines_semicolon")]
#[case::addr_two_lines_newline(&["-n", "-e", "4p\n8p", LINES1], "addr_two_lines_newline")]
#[case::addr_three_lines_semicolon(&["-n", "-e", "4p;8p;1p", LINES1], "addr_three_lines_semicolon")]
#[case::addr_one_line_negate(&["-n", "-e", "4!p", LINES1], "addr_one_line_negate")]
#[case::addr_range_numeric_negate(&["-n", "1,4!p", LINES1], "addr_range_numeric_negate")]
#[case::addr_pattern_to_pattern_negate(
    &["-n", "/1_4/,/10/!p", LINES1],
    "addr_pattern_to_pattern_negate"
)]
#[case::addr_empty_re_reuse(&["-n", "/_2/,//p", LINES1, LINES2], "addr_empty_re_reuse")]
#[case::addr_simple_negation(&["-e", r"4,12!s/^/^/", LINES1], "addr_simple_negation")]
#[case::addr_range_even(&["-n", "0~2p", LINES1], "addr_range_even")]
#[case::addr_range_odd(&["-n", "1~2p", LINES1], "addr_range_odd")]
#[case::addr_range_step_zero(&["-n", "10~0p", LINES1], "addr_range_step_zero")]
#[case::addr_range_end_multiple(&["-n", "/l1_2/,~10p", LINES1], "addr_range_end_multiple")]
fn addresses(#[case] args: &[&str], #[case] expected: &str) {
    check_output(args, expected);
}

#[rstest]
fn command_may_end_before_closing_brace(#[values("{p}", "1{p}", "/a/{p}")] script: &str) {
    new_ucmd!()
        .arg(script)
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("a\na\n");
}

#[rstest]
#[case::empty("{};s/a/x/")]
#[case::comment("/a/{\n# s/a/y/\n}\ns/a/x/")]
#[case::negated("/b/!{};s/a/x/")]
#[case::range("1,2{};s/a/x/")]
#[case::nested("{s/b/y/;{}};s/a/x/")]
#[case::nested_empty("{{}};s/a/x/")]
#[case::branch("b1;s/a/y/;:1;{};s/a/x/")]
fn commands_after_an_empty_block_are_executed(#[case] script: &str) {
    new_ucmd!()
        .arg(script)
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("x\n");
}

////////////////////////////////////////////////////////////

// Quantifiers: {m,n}
// m and n are considered to be the first and second numbers in the interval, respectively.

const REGEX_QUANTIFIERS_INPUT: &str =
    "Hello World\nHelo World\nHelllllo World\nHeo Word\nHeo Worl}d\n";

#[rstest]
#[case::ere_exactly_m(&["-E", "-e", "/l{2}/p"], "Hello World\nHelllllo World\n")]
#[case::ere_minimum_m(
    &["-E", "-e", "/l{1,}/p"],
    "Hello World\nHelo World\nHelllllo World\nHeo Worl}d\n"
)]
#[case::ere_m_to_n(&["-E", "-e", "/l{3,4}/p"], "Helllllo World\n")]
#[case::ere_comma_n(&["-E", "-e", "/l{,4}/p"], REGEX_QUANTIFIERS_INPUT)]
#[case::bre_minimum_m(&["-e", "/l\\{3,\\}/p"], "Helllllo World\n")]
#[case::bre_comma(&["-e", "/l\\{,\\}/p"], REGEX_QUANTIFIERS_INPUT)]
#[case::bre_only_closing_brace(&["-e", "/l\\}/p"], "Heo Worl}d\n")]
fn regex_quantifier(#[case] args: &[&str], #[case] expected: &str) {
    new_ucmd!()
        .arg("-n")
        .args(args)
        .pipe_in(REGEX_QUANTIFIERS_INPUT)
        .succeeds()
        .stdout_is(expected);
}

#[rstest]
#[case::ere_n_gt_m(&["-E", "-e", "/l{3,2}/p"], "Invalid content of \\{\\}")]
#[case::ere_negative_m(&["-E", "-e", "/l{-2,4}/p"], "Invalid content of \\{\\}")]
#[case::ere_invalid_m(&["-E", "-e", "/l{d,}/p"], "Invalid content of \\{\\}")]
#[case::ere_m_too_big(&["-E", "-e", "/l{32768,}/p"], "Regular expression too big")]
// The {,n} form must enforce the RE_DUP_MAX upper bound on n.
#[case::ere_leading_comma_n_too_big(&["-E", "-e", "/l{,32768}/p"], "Regular expression too big")]
#[case::ere_empty(&["-E", "-e", "/l{}/p"], "Invalid content of \\{\\}")]
#[case::ere_whitespace(&["-E", "-e", "/l{ }/p"], "Invalid content of \\{\\}")]
#[case::ere_unmatched_brace(&["-E", "-e", "/l{,/p"], "Unmatched \\{")]
#[case::ere_unmatched_brace_2(&["-E", "-e", "/l{m,n/p"], "Unmatched \\{")]
#[case::bre_unmatched_brace(&["-e", "/l\\{1,2}/p"], "Unmatched \\{")]
fn regex_quantifier_invalid(#[case] args: &[&str], #[case] message: &str) {
    new_ucmd!()
        .args(args)
        .fails()
        .code_is(1)
        .stderr_contains(message);
}

#[rstest]
#[case::star_first("/*/p", 3)]
#[case::plus_first("/+/p", 3)]
#[case::question_first("/?/p", 3)]
#[case::interval_first("/{2}/p", 5)]
#[case::star_after_alternation("/a|*b/p", 6)]
#[case::star_after_group_open("/(*a)/p", 6)]
#[case::star_after_caret("/^*/p", 4)]
#[case::star_after_dollar("/$*/p", 4)]
#[case::plus_after_inner_caret("/a^+/p", 5)]
#[case::subst_star_first("s/*/x/", 4)]
#[case::subst_plus_after_alternation("s/a|+b/x/", 7)]
#[case::subst_star_after_caret("s/^*/x/g", 5)]
fn test_ere_quantifier_without_preceding_atom(#[case] script: &str, #[case] column: usize) {
    new_ucmd!()
        .args(&["-n", "-E", "-e", script])
        .fails()
        .code_is(1)
        .stderr_only(format!(
            "sed: <script argument 1>:1:{column}: error: Invalid preceding regular expression\n"
        ));
}

/// Write a sed script to a temporary file. Tests pass it with `-f`, since on
/// Windows an argument like `/\(*/p` would go through glob expansion first.
fn script_file(script: &str) -> NamedTempFile {
    let mut file = NamedTempFile::new().expect("create temporary sed script");
    writeln!(file, "{script}").expect("write temporary sed script");
    file
}

fn script_path(file: &NamedTempFile) -> &str {
    file.path().to_str().expect("temporary path is UTF-8")
}

#[rstest]
fn test_ere_quantifier_after_atom(
    #[values(
        "/a**/p", "/a+?/p", "/()*/p", "/(a|)*/p", "/[a]*/p", "/a{1}*/p", "/\\(*/p", "/\\**/p"
    )]
    script: &str,
) {
    let file = script_file(script);
    new_ucmd!()
        .args(&["-n", "-E", "-f", script_path(&file)])
        .pipe_in("xa*b\n")
        .succeeds()
        .stdout_is("xa*b\n");
}

#[rstest]
#[case::plus_question(&["-E", "s/b+?/X/"], "abbc\n", "Xabbc\n")]
#[case::plus_question_global(&["-E", "s/b+?/X/g"], "abbc\n", "XaXcX\n")]
#[case::question_question(&["-E", "s/ab??/X/"], "abbc\n", "Xbc\n")]
#[case::plus_question_after_atom(&["-E", "s/ab+?/X/"], "abbc\n", "Xc\n")]
#[case::plus_triple_question(&["-E", "s/ab+???/X/"], "abbc\n", "Xc\n")]
#[case::group_plus_question(&["-E", "s/a(b)+?/X\\1/"], "abbc\n", "Xbc\n")]
#[case::bracket_plus_question(&["-E", "s/a[b]+?/X/"], "abbc\n", "Xc\n")]
#[case::plus_question_at_start(&["-E", "s/b+?/X/"], "bbc\n", "Xc\n")]
#[case::plus_question_case_insensitive(&["-E", "s/b+?/X/I"], "BBc\n", "Xc\n")]
#[case::plus_question_multiline(&["-E", "s/b+?/X/gM"], "bbc\n", "XcX\n")]
#[case::star_plus(&["-E", "s/ab*+b/X/"], "abbc\n", "Xc\n")]
#[case::star_plus_backref(&["-E", "s/(a)b*+b\\1/X/"], "abba\n", "X\n")]
#[case::bre_plus_question(&["s/ab\\+\\?/X/"], "abbc\n", "Xc\n")]
#[case::bre_group_star_question(&["s/a\\(b\\)*\\?b\\1/X/"], "abbb\n", "X\n")]
#[case::bre_address_plus_question(&["-n", "/ab\\+\\?c/p"], "abbc\n", "abbc\n")]
// A literal ? or + is still one.
#[case::escaped_question(&["-E", "s/a\\??/X/"], "a?bc\n", "Xbc\n")]
#[case::bracketed_question_plus(&["-E", "s/a[?+]+/X/"], "a?+c\n", "Xc\n")]
#[case::bre_literal_question_plus(&["s/b?+/X/"], "ab?+c\n", "aXc\n")]
fn test_quantifier_after_quantifier_stays_greedy(
    #[case] args: &[&str],
    #[case] input: &str,
    #[case] expected: &str,
) {
    new_ucmd!()
        .args(args)
        .pipe_in(input)
        .succeeds()
        .stdout_is(expected);
}

// With LC_ALL=C the \xa9 byte is a character of its own, so a\xa9+?
// only makes the \xa9 part optional and still matches a lone a.
#[rstest]
#[case::lone_a(b"ab\n", b"Xb\n")]
#[case::repeated_byte(b"a\xa9\xa9b\n", b"Xb\n")]
fn test_quantifier_after_quantifier_byte_mode(#[case] input: &[u8], #[case] expected: &[u8]) {
    new_ucmd!()
        .env("LC_ALL", "C")
        .args(&["-E", "s/a\\xa9+?/X/"])
        .pipe_in(input)
        .succeeds()
        .stdout_is_bytes(expected);
}

#[rstest]
#[case::caret_in_group("s/\\(^a\\)/x/g", "xb\n")]
#[case::caret_after_alternation("s/b\\|^a/x/g", "xx\n")]
#[case::caret_in_group_after_star("s/x*\\(^a\\)/y/", "yb\n")]
#[case::dollar_in_group("s/\\(b$\\)/x/", "ax\n")]
#[case::dollar_before_alternation("s/a$\\|b$/x/g", "ax\n")]
fn test_bre_anchors_in_subexpression(#[case] script: &str, #[case] expected: &str) {
    let file = script_file(script);
    new_ucmd!()
        .args(&["-f", script_path(&file)])
        .pipe_in("ab\n")
        .succeeds()
        .stdout_is(expected);
}

// A closing brace used as the regex delimiter must terminate the regex
// rather than being treated as a literal quantifier brace.
#[test]
fn ere_closing_brace_delimiter() {
    new_ucmd!()
        .args(&["-E", "-e", "s}x}-}g"])
        .pipe_in("axbxc\n")
        .succeeds()
        .stdout_is("a-b-c\n");
}

#[test]
fn ere_opening_brace_delimiter() {
    new_ucmd!()
        .args(&["-E", "-e", "s{x{-{g"])
        .pipe_in("axbxc\n")
        .succeeds()
        .stdout_is("a-b-c\n");
}

#[test]
fn bre_closing_brace_delimiter() {
    new_ucmd!()
        .args(&["-e", "s}x}-}g"])
        .pipe_in("axbxc\n")
        .succeeds()
        .stdout_is("a-b-c\n");
}

#[rstest]
// Substitution: s
#[case::subst_any(&["-e", r"s/./X/g", LINES1], "subst_any")]
#[case::subst_any_global(&["-e", r"s,.,X,g", LINES1], "subst_any_global")]
#[case::subst_escaped_magic_separator(
    &["-e", r"s.\..X.g", LINES1],
    "subst_escaped_magic_separator"
)]
#[case::subst_escaped_braced_separator(
    &["-e", r"s/[\/]/Q/", LINES1],
    "subst_escaped_braced_separator"
)]
#[case::subst_escaped_separator(&["-e", r"s_\__X_", LINES1], "subst_escaped_separator")]
#[case::subst_whole_match_group(&["-e", r"s/./(&)/g", LINES1], "subst_whole_match_group")]
#[case::subst_print(&["-ne", "s/1_1/S&/p", LINES1], "subst_print")]
#[case::subst_escaped_whole_match_group(
    &["-e", r"s/./(\&)/g", LINES1],
    "subst_escaped_whole_match_group"
)]
#[case::subst_numerical_groups(
    &["-e", r"s/\(.\)\(.\)\(.\)/x\3x\2x\1/g", LINES1],
    "subst_numerical_groups"
)]
#[case::subst_ere_numerical_groups(
    &[
        "--regexp-extended",
        "-e",
        r"s/(.)(.)(.)/x\3x\2x\1/g",
        LINES1
    ],
    "subst_ere_numerical_groups"
)]
#[case::subst_quantifier_zero_or_one(
    &["-e", r"s/_[0-9]\([0-9]\)\?/_x\1/g", LINES1],
    "subst_quantifier_zero_or_one"
)]
#[case::subst_quantifier_one_or_more(
    &["-e", r"s/_[0-9]\+/_x/g", LINES1],
    "subst_quantifier_one_or_more"
)]
#[case::subst_alternation_operator(&["-e", r"s/0\|1/x/g", LINES1], "subst_alternation_operator")]
#[case::subst_multiline(&["-e", "s/_/u0\\\nu1\\\nu2/g", LINES1], "subst_multiline")]
#[case::subst_numbered_replacement(&["-e", r"s/./X/4", LINES1], "subst_numbered_replacement")]
#[case::subst_brace(&["-e", r"s/[123]/X/g", LINES1], "subst_brace")]
#[case::subst_case_insensitive(&["-e", r"s/L/Line/", LINES1], "subst_case_insensitive")]
#[case::subst_no_new_line(&["-e", r"s/l/L/g", NO_NEW_LINE], "subst_no_new_line")]
#[case::subst_re_reuse(&["-e", r"2s//M/;1s/l/L/", LINES1], "subst_re_reuse")]
#[case::subst_newline_class(&["-n", r"1{;N;s/[\n]/X/;p;}", LINES1], "subst_newline_class")]
#[case::subst_newline_re(&["-n", r"1{;N;s/\n/X/;p;}", LINES1], "subst_newline_re")]
// Check appropriate selection and behavior of fast_Regex matcher
// Literal matcher
#[case::subst_literal_start(&["-e", r"s/^l1/L1/", LINES1], "subst_literal_start")]
#[case::subst_literal_end(&["-e", r"s/2$/TWO/", LINES1], "subst_literal_end")]
#[case::subst_literal(&["-e", r"s/_/-/", LINES1], "subst_literal")]
fn substitution(#[case] args: &[&str], #[case] expected: &str) {
    check_output(args, expected);
}

#[test]
fn subst_dot_matches_newline() {
    new_ucmd!()
        .arg("N;s/foo.*bar/X/")
        .pipe_in("foo\nbar\n")
        .succeeds()
        .stdout_is("X\n");
}

#[test]
fn subst_multiline_dot_does_not_match_newline() {
    new_ucmd!()
        .arg("N;s/foo.*bar/X/m")
        .pipe_in("foo\nbar\n")
        .succeeds()
        .stdout_is("foo\nbar\n");
}

#[test]
fn subst_multiline_flag_matches_embedded_line_start() {
    new_ucmd!()
        .arg("N;s/^./X/gm")
        .pipe_in("foo\nbar\n")
        .succeeds()
        .stdout_is("Xoo\nXar\n");
}

#[test]
fn subst_multiline_flag_matches_embedded_line_end() {
    new_ucmd!()
        .arg("N;s/.$/X/gM")
        .pipe_in("foo\nbar\n")
        .succeeds()
        .stdout_is("foX\nbaX\n");
}

#[rstest]
#[case::multiline("$!N;/^b$/Mp", "a\nb\n")]
#[case::without_modifier("$!N;/^b$/p", "")]
#[case::with_case_insensitive("$!N;/^B/ I M p", "a\nb\n")]
#[case::range("/^b/M,/c$/Mp", "b\nc\n")]
fn address_multiline_modifier(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!()
        .args(&["-n", script])
        .pipe_in("a\nb\nc\n")
        .succeeds()
        .stdout_is(expected);
}

////////////////////////////////////////////////////////////
// Bracket expressions
// A backslash is only special inside a bracket expression when it starts a
// character escape. Elsewhere it is an ordinary member of the set and does
// not quote the character that follows it.

#[test]
fn test_bracket_gnu_escapes_are_literal() {
    // [\w] holds a backslash and a w, it is not the GNU word class.
    new_ucmd!()
        .args(&["-e", r"s/[\w]/X/g"])
        .pipe_in("a\\w\n")
        .succeeds()
        .stdout_is("aXX\n");
}

#[test]
fn test_bracket_ends_at_escaped_closing_bracket() {
    // The class is [a\], so `bc]` are literal characters that follow it.
    new_ucmd!()
        .args(&["-e", r"s/[a\]bc]/X/g"])
        .pipe_in("abc]z\na]z\n")
        .succeeds()
        .stdout_is("Xz\na]z\n");
}

#[test]
fn test_bracket_keeps_escapes_and_ranges() {
    new_ucmd!()
        .args(&["-e", r"s/[\t]/X/g"])
        .pipe_in("a\tb\n")
        .succeeds()
        .stdout_is("aXb\n");
    new_ucmd!()
        .args(&["-e", r"s/[a-zA-Z]/X/g"])
        .pipe_in("a1Z\n")
        .succeeds()
        .stdout_is("X1X\n");
}

#[test]
fn test_posix_disables_gnu_character_escapes_in_brackets() {
    // Outside a bracket expression --posix keeps them, see
    // test_posix_keeps_gnu_character_escapes.
    new_ucmd!()
        .args(&["--posix", "-e", r"s/[\t]/X/g"])
        .pipe_in("a\tb\n")
        .succeeds()
        .stdout_is("a\tb\n");
    new_ucmd!()
        .args(&["--posix", "-e", r"s/[\t]/X/g"])
        .pipe_in("a\\tb\n")
        .succeeds()
        .stdout_is("aXXb\n");
    // \n is POSIX outside bracket expressions, but GNU sed disables it
    // here as well, so the newline added by N is not matched.
    new_ucmd!()
        .args(&["--posix", "-e", r"N;s/[\n]/X/"])
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("a\nb\n");
}

#[test]
fn test_bracket_escaped_delimiter_is_two_members() {
    // The backslash does not quote the delimiter, so the class holds both
    // a backslash and a slash.
    new_ucmd!()
        .args(&["-e", r"s/[\/]/X/g"])
        .pipe_in("a\\b/c\n")
        .succeeds()
        .stdout_is("aXbXc\n");
    new_ucmd!()
        .args(&["-e", r"s,[\,],X,g"])
        .pipe_in("a\\b/c\n")
        .succeeds()
        .stdout_is("aXb/c\n");
}

#[rstest]
#[case::before_n(r"s/[\\n]/X/g", "a\\nb\n", "aXXb\n")]
#[case::before_t(r"s/[\\t]/X/g", "a\\tb\n", "aXXb\n")]
#[case::before_hex(r"s/[\\x3a]/X/g", "a\\x3ab\n", "XXXXXb\n")]
#[case::two_pairs(r"s/[\\\\n]/X/g", "a\\nb\n", "aXXb\n")]
#[case::before_newline_escape(r"N;s/[\\\n]/X/g", "a\\nb\nc\n", "aXnbXc\n")]
fn test_bracket_escaped_backslash_is_one_member(
    #[case] script: &str,
    #[case] input: &str,
    #[case] expected: &str,
) {
    new_ucmd!()
        .args(&["-e", script])
        .pipe_in(input)
        .succeeds()
        .stdout_is(expected);
}

// [\[] and [[] both hold a literal [, they do not open a nested class.
#[rstest]
fn test_bracket_literal_open_bracket(#[values(r"s/[\[]/X/g", r"s/[[]/X/g")] script: &str) {
    new_ucmd!()
        .args(&["-e", script])
        .pipe_in("a[b\n")
        .succeeds()
        .stdout_is("aXb\n");
}

// Inside a class the regex crate reads &&, ~~ and -- as set operations, but in a
// bracket expression they are ordinary members, and so are a \ or [ written as
// an escape.
#[rstest]
#[case::double_ampersand(r"s/[a&&b]/X/g", "a&b\n", "XXX\n")]
#[case::double_tilde(r"s/[~~]/X/g", "c~d\n", "cXd\n")]
#[case::range_ending_in_dash(r"s/[!--]/X/g", "d-e&\n", "dXeX\n")]
#[case::range_starting_with_dash(r"s/[--x]/X/g", "-x.\n", "XXX\n")]
#[case::range_from_dash_to_dash(r"s/[---]/X/g", "a-b\n", "aXb\n")]
#[case::negated_range_starting_with_dash(r"s/[^--x]/X/g", "a-b,c\n", "a-bXc\n")]
#[case::escaped_backslash(r"s/[\x5c]/\//g", "C:\\Users\\me\n", "C:/Users/me\n")]
#[case::escaped_open_bracket(r"s/[\x5b]/X/g", "a[b\n", "aXb\n")]
#[case::escaped_ampersands(r"s/[\x26\x26]/X/g", "a&b\n", "aXb\n")]
fn test_bracket_set_operators_are_literal(
    #[case] script: &str,
    #[case] input: &str,
    #[case] expected: &str,
) {
    new_ucmd!()
        .args(&["-e", script])
        .pipe_in(input)
        .succeeds()
        .stdout_is(expected);
}

#[rstest]
#[case::known_name("s/[:alpha:]/X/")]
#[case::negated("s/[^:alpha:]/X/")]
#[case::unknown_name("s/[:foo:]/X/")]
#[case::single_letter("s/[:a:]/X/")]
#[case::name_with_space("s/[:al pha:]/X/")]
#[case::address("/[:alpha:]/d")]
fn test_single_bracket_character_class_is_rejected(#[case] script: &str) {
    new_ucmd!()
        .args(&["-e", script])
        .fails()
        .code_is(4)
        .stderr_contains("character class syntax is [[:space:]], not [:space:]");
}

#[rstest]
#[case::only_colons("s/[:::]/X/g", "a:b\n", "aXb\n")]
#[case::no_final_colon("s/[:a]/X/g", "a:b\n", "XXb\n")]
#[case::single_colon("s/[:]/X/g", "a:b]=.-1\n", "aXb]=.-1\n")]
#[case::two_colons("s/[::]/X/g", "a:b]=.-1\n", "aXb]=.-1\n")]
#[case::no_initial_colon("s/[a:]/X/g", "a:b]=.-1\n", "XXb]=.-1\n")]
#[case::colon_in_middle("s/[:a:b]/X/g", "a:b]=.-1\n", "XXX]=.-1\n")]
#[case::colon_at_end("s/[b:a:]/X/g", "a:b]=.-1\n", "XXX]=.-1\n")]
#[case::leading_close_bracket("s/[]:a:]/X/g", "a:b]=.-1\n", "XXbX=.-1\n")]
#[case::equals_signs("s/[=a=]/X/g", "a:b]=.-1\n", "X:b]X.-1\n")]
#[case::dots("s/[.a.]/X/g", "a:b]=.-1\n", "X:b]=X-1\n")]
#[case::range("s/[:a-c:]/X/g", "a:b]=.-1\n", "XXX]=.-1\n")]
#[case::nested_class("s/[:[:alpha:]:]/X/g", "a:b]=.-1\n", "XXX]=.-1\n")]
fn test_bracket_with_colons_is_a_set(
    #[case] script: &str,
    #[case] input: &str,
    #[case] expected: &str,
) {
    new_ucmd!()
        .args(&["-e", script])
        .pipe_in(input)
        .succeeds()
        .stdout_is(expected);
}

#[test]
fn test_bracket_backslash_b_is_not_backspace() {
    // sed has no \b character escape, so [\b] holds a backslash and a b.
    new_ucmd!()
        .args(&["-e", r"s/[\b]/X/g"])
        .pipe_in("a\\b\n")
        .succeeds()
        .stdout_is("aXX\n");
}

#[test]
fn test_backslash_b_is_not_an_escape() {
    // sed has no \b escape, so it is a word boundary in a regular expression
    // and a bare b everywhere else.
    new_ucmd!()
        .args(&["-e", r"s/\b/X/g"])
        .pipe_in("ab\n")
        .succeeds()
        .stdout_is("XabX\n");
    new_ucmd!()
        .args(&["-e", r"s/x/a\bc/"])
        .pipe_in("x\n")
        .succeeds()
        .stdout_is("abc\n");
    new_ucmd!()
        .args(&["-e", r"y/x/\b/"])
        .pipe_in("x\n")
        .succeeds()
        .stdout_is("b\n");
    new_ucmd!()
        .args(&["-e", r"a hell\bo"])
        .pipe_in("x\n")
        .succeeds()
        .stdout_is("x\nhellbo\n");
}

// A ) that closes no group is an error, as GNU sed's "Unmatched ) or \)",
// also when nothing else in the pattern needs a regular expression.
#[rstest]
#[case::bre(&["-e", r"s/a\)/X/"])]
#[case::bre_address(&["-n", "-e", r"/a\)/p"])]
#[case::ere(&["-E", "-e", "s/a)/X/"])]
#[case::ere_after_group(&["-E", "-e", "s/(a))/X/"])]
fn test_unmatched_close_paren_is_rejected(#[case] args: &[&str]) {
    new_ucmd!()
        .args(args)
        .pipe_in("a)\n")
        .ignore_stdin_write_error()
        .fails()
        .code_is(1)
        .stderr_contains("unopened group");
}

#[rstest]
#[case::bre_plain(&["-e", "s/a)/X/"])]
#[case::ere_escaped(&["-E", "-e", r"s/a\)/X/"])]
fn test_literal_close_paren_still_matches(#[case] args: &[&str]) {
    new_ucmd!()
        .args(args)
        .pipe_in("a)\n")
        .succeeds()
        .stdout_is("X\n");
}

#[test]
fn test_word_boundaries_without_other_regex_characters() {
    // \< and \> are word boundaries even when nothing else in the
    // pattern needs a regular expression.
    new_ucmd!()
        .args(&["-e", r"s/\<foo\>/X/g"])
        .pipe_in("foo <foo> food\n")
        .succeeds()
        .stdout_is("X <X> food\n");
    new_ucmd!()
        .args(&["-n", "-e", r"/\<bar/p"])
        .pipe_in("foobar\nbar\n<bar\n")
        .succeeds()
        .stdout_is("bar\n<bar\n");
}

#[test]
fn test_unknown_escape_is_the_bare_character() {
    new_ucmd!()
        .args(&["-e", r"s/x/a\qc/"])
        .pipe_in("x\n")
        .succeeds()
        .stdout_is("aqc\n");
}

// A \c at the end of the text takes the newline that ends it, giving
// control-newline ('J') and no trailing newline.
#[rstest]
#[case::append_backslash("a\\hello\\c", "a\nhelloJ")]
#[case::append_space("a hello\\c", "a\nhelloJ")]
// GNU sed ends `i` and `c` text with a newline instead.
#[case::insert_backslash("i\\hello\\c", "hello\na\n")]
#[case::insert_space("i hello\\c", "hello\na\n")]
#[case::change_backslash("c\\hello\\c", "hello\n")]
#[case::change_space("c hello\\c", "hello\n")]
fn test_trailing_backslash_c_does_not_panic(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!()
        .arg(script)
        .pipe_in("a\n")
        .succeeds()
        .stdout_is(expected);
}

#[test]
fn test_trailing_backslash_c_ends_the_text() {
    // The text ends there; the next script line is a new command.
    new_ucmd!()
        .arg("a hello\\c\n1d")
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("helloJb\nhelloJ");
    new_ucmd!()
        .args(&["-e", "a hello\\c", "-e", "p"])
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("a\na\nhelloJ");
    new_ucmd!()
        .arg("i hello\\c\n1d")
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("hello\nhello\nb\n");
    new_ucmd!()
        .arg("c hello\\c\n$d")
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("hello\nhello\n");
}

// The script fails to compile, so sed exits without reading any input;
// piping input in here would race with that and hit a broken pipe.
#[rstest]
#[case::substitute("s/a\\c\n/x/", "unterminated regular expression")]
#[case::transliterate("y/a/\\c\n/", "unterminated transliteration string")]
fn test_trailing_backslash_c_in_delimited_string_does_not_panic(
    #[case] script: &str,
    #[case] message: &str,
) {
    new_ucmd!()
        .arg(script)
        .fails()
        .code_is(1)
        .stderr_contains(message);
}

#[rstest]
#[case::upper_d(r"s/\D/X/", "aDb1\n", "aXb1\n")]
#[case::upper_a(r"s/\A/X/", "xAy\n", "xXy\n")]
#[case::zero(r"s/\0/X/", "x0y\n", "xXy\n")]
#[case::lower_p(r"s/\p/X/", "xpy\n", "xXy\n")]
fn test_unknown_regex_escape_is_literal(
    #[case] script: &str,
    #[case] input: &str,
    #[case] expected: &str,
) {
    new_ucmd!()
        .arg(script)
        .pipe_in(input)
        .succeeds()
        .stdout_is(expected);
}

#[test]
fn test_unknown_regex_escape_is_literal_in_ere_and_address() {
    new_ucmd!()
        .args(&["-E", r"s/\A/X/"])
        .pipe_in("xAy\n")
        .succeeds()
        .stdout_is("xXy\n");
    new_ucmd!()
        .args(&["-n", r"/\D/p"])
        .pipe_in("a\nD\n")
        .succeeds()
        .stdout_is("D\n");
}

// \u and \U digits that are not a Unicode scalar value (a surrogate or
// a value above U+10FFFF) are not an escape: the letter stands for
// itself, as with too few digits.
#[rstest]
#[case::regex_surrogate(r"s/\ud800/x/", "a\n")]
#[case::regex_above_max(r"s/\Udeadbeef/x/", "a\n")]
// The replacement side goes through the same escape parsing.
#[case::replacement_surrogate(r"s/a/\ud800/", "ud800\n")]
#[case::replacement_above_max(r"s/a/\Udeadbeef/", "Udeadbeef\n")]
fn test_invalid_unicode_escape_does_not_panic(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!()
        .arg(script)
        .pipe_in("a\n")
        .succeeds()
        .stdout_is(expected);
}

#[test]
fn test_invalid_unicode_escape_is_the_bare_letter() {
    new_ucmd!()
        .args(&["-e", r"s/\ud800/x/", "-e", r"s/\Udeadbeef/y/"])
        .pipe_in("ud800 Udeadbeef\n")
        .succeeds()
        .stdout_is("x y\n");
    // The script fails to compile, so sed exits without reading any input;
    // piping input in here would race with that and hit a broken pipe.
    new_ucmd!()
        .arg(r"y/a/\ud800/")
        .fails()
        .code_is(1)
        .stderr_contains("transliteration strings are not the same length");
}

#[test]
fn test_control_backslash_escape() {
    // \c\\ is a single control-backslash (0x1c) in the regex, the
    // replacement and y strings.
    new_ucmd!()
        .args(&["-e", r"s/b/\c\\/", "-e", r"s/\c\\/x/", "-e", r"y/a/\c\\/"])
        .pipe_in("ab\x1c\n")
        .succeeds()
        .stdout_is("\x1cx\x1c\n");
}

// GNU only allows \c\ when it is followed by a second backslash
#[rstest]
fn test_control_backslash_recursive_escape(
    #[values(r"s/b/\c\d/", r"s/\c\d/x/", r"y/a/\c\d/", r"a foo\c\d")] script: &str,
) {
    new_ucmd!()
        .args(&[script])
        .fails()
        .code_is(1)
        .stderr_contains(r"recursive escaping after \c not allowed");
}

#[rstest]
#[case::number_then_g("s/a/b/2g", "abbb\n")]
#[case::g_then_number("s/a/b/g2", "abbb\n")]
#[case::with_group(r"s/\(a\)/<\1>/3g", "aa<a><a>\n")]
fn subst_number_and_g_replace_from_that_match_on(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!()
        .arg(script)
        .pipe_in("aaaa\n")
        .succeeds()
        .stdout_is(expected);
}

// Fancy matcher
/// Substitute using a backreference under an explicit UTF-8 locale.
#[test]
fn subst_backref() {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-e", r"s/l\(.\)_\1/same-number/", LINES1])
        .succeeds()
        .stdout_is_fixture_bytes("output/subst_backref");
}

/// Substitute a Unicode range under an explicit UTF-8 locale.
#[test]
fn subst_greek() {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-e", r"s/[α-ω]/G/g", "input/unicode"])
        .succeeds()
        .stdout_is_fixture_bytes("output/subst_greek");
}

/// Substitute the final Unicode scalar under an explicit UTF-8 locale.
#[test]
fn subst_any_unicode() {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-e", r"s/.$/:-)/", "input/unicode"])
        .succeeds()
        .stdout_is_fixture_bytes("output/subst_any_unicode");
}

/// Substitute case-insensitive Unicode text under an explicit UTF-8 locale.
#[test]
fn subst_lcase() {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-e", r"s/κ/*/gi", "input/unicode"])
        .succeeds()
        .stdout_is_fixture_bytes("output/subst_lcase");
}

/// Substitute Unicode word matches under an explicit UTF-8 locale.
#[test]
fn subst_word() {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-E", "-e", r"s/\w+/WORD/g", "input/unicode"])
        .succeeds()
        .stdout_is_fixture_bytes("output/subst_word");
}

/// Match address back-references in byte mode (issue #543).
#[test]
fn address_backref_in_c_locale() {
    new_ucmd!()
        .env("LC_ALL", "C")
        .args(&["-n", r"/\(a\)b\1/p"])
        .pipe_in("aba\nabc\n")
        .succeeds()
        .stdout_is_bytes(b"aba\n");
}

/// An escaped digit that is also the s delimiter is that digit, not a back-reference.
#[rstest]
#[case::zero(r"s0a0\00", "0bc\n")]
#[case::without_group(r"s1a1\11", "1bc\n")]
#[case::with_group(r"s1(a)1\11", "1bc\n")]
#[case::after_reference(r"s2(a)2\1\22", "a2bc\n")]
fn subst_escaped_digit_delimiter_is_literal(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!()
        .args(&["-E", script])
        .pipe_in("abc\n")
        .succeeds()
        .stdout_is(expected);
}

/// Allow substitution back-references in byte mode.
#[test]
fn subst_backref_in_c_locale() {
    new_ucmd!()
        .env("LC_ALL", "C")
        .args(&["-e", r"s/\(.\)\1/X/"])
        .pipe_in("aa\n")
        .succeeds()
        .stdout_is_bytes(b"X\n");
}

/// Match back-references against invalid UTF-8 input in byte mode.
#[test]
fn subst_backref_matches_invalid_input_in_c_locale() {
    new_ucmd!()
        .env("LC_ALL", "C")
        .args(&["-e", r"s/\(.\)\1/[\1]/g"])
        .pipe_in(b"x\xE9\xE9y\xFF\xFF\n".to_vec())
        .succeeds()
        .stdout_is_bytes(b"x[\xE9]y[\xFF]\n");
}

/// Reject back-references combined with non-ASCII pattern bytes in byte mode.
#[test]
fn subst_backref_with_non_ascii_pattern_rejected_in_c_locale() {
    let mut script = NamedTempFile::new().expect("create temporary sed script");
    script
        .write_all(b"s/\\(\xE9\\)\\1/X/\n")
        .expect("write temporary sed script");
    let script_path = script.path().to_str().expect("temporary path is UTF-8");

    new_ucmd!()
        .env("LC_ALL", "C")
        .args(&["-f", script_path])
        .fails()
        .stderr_contains("back-references combined with non-ASCII bytes are not supported");
}

/// Allow substitution back-references when the locale selects UTF-8 mode.
#[test]
fn subst_backref_allowed_in_c_utf8_locale() {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-e", r"s/\(.\)\1/X/"])
        .pipe_in("aa\n")
        .succeeds()
        .stdout_is_bytes(b"X\n");
}

/// Match non-UTF-8 input bytes with byte escapes in byte mode.
#[test]
fn subst_byte_escape_matches_invalid_input_in_c_locale() {
    new_ucmd!()
        .env("LC_ALL", "C")
        .args(&["-e", r"s/\xE9/Z/"])
        .pipe_in(b"\xE9\n".to_vec())
        .succeeds()
        .stdout_is_bytes(b"Z\n");
}

/// Match raw invalid UTF-8 script bytes as literal bytes in UTF-8 mode.
#[test]
fn subst_raw_invalid_script_bytes_match_literal_in_c_utf8_locale() {
    let mut script = NamedTempFile::new().expect("create temporary sed script");
    script
        .write_all(b"s/\xC2\xE7\xCF\xC2/\xC6\xFC\xCB\xDC/\n")
        .expect("write temporary sed script");
    let script_path = script.path().to_str().expect("temporary path is UTF-8");

    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-f", script_path])
        .pipe_in(b"\xA4\xC4 \xC2\xE7\xCF\xC2\xA4\xCE\n".to_vec())
        .succeeds()
        .stdout_is_bytes(b"\xA4\xC4 \xC6\xFC\xCB\xDC\xA4\xCE\n");
}

#[test]
fn subst_write_file() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    let path = temp.path();
    let cmd = format!("s/_1/S_1/w {}", path.display());

    new_ucmd!().args(&["-n", &cmd, LINES1]).succeeds();

    let mut actual = String::new();
    temp.reopen()?.read_to_string(&mut actual)?;

    let expected = fs::read_to_string("tests/fixtures/sed/output/subst_write_file")?;
    assert_eq!(actual, expected, "Output did not match fixture");

    Ok(())
}

#[test]
fn test_subst_e_flag_basic() {
    new_ucmd!()
        .arg("s/.*/echo hi/e")
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("hi\n");
}

#[test]
fn test_subst_e_flag_preserves_unmatched_lines() {
    new_ucmd!()
        .args(&["-e", "s/^match$/echo replaced/e"])
        .pipe_in("no\nmatch\nno\n")
        .succeeds()
        .stdout_is("no\nreplaced\nno\n");
}

#[test]
fn test_subst_e_flag_strips_trailing_newline() {
    // echo produces "hello\n", e flag should strip trailing newline
    new_ucmd!()
        .arg("s/.*/echo hello/e")
        .pipe_in("x\n")
        .succeeds()
        .stdout_is("hello\n");
}

#[test]
#[cfg(unix)]
fn test_subst_e_flag_multiline_output() {
    // Command that produces multiple lines
    new_ucmd!()
        .arg(r#"s/.*/printf 'a\nb'/e"#)
        .pipe_in("x\n")
        .succeeds()
        .stdout_is("a\nb\n");
}

#[test]
fn test_subst_e_flag_combined_with_g() {
    // e flag with other flags
    new_ucmd!().arg("s/x/echo y/ge").pipe_in("x\n").succeeds();
}

#[cfg(unix)]
#[test]
fn test_subst_flags_ep_execute_then_print() {
    // 'ep': execute first, then prints the command's result.
    new_ucmd!()
        .arg("s/.*/echo hi/ep")
        .pipe_in("x\n")
        .succeeds()
        .stdout_is("hi\nhi\n");
}

#[cfg(unix)]
#[test]
fn test_subst_flags_pe_print_then_execute() {
    // 'pe': prints the pre-execution text first, then execute. The 'p'
    // and 'e' flags are applied in the order written, matching GNU sed.
    new_ucmd!()
        .arg("s/.*/echo hi/pe")
        .pipe_in("x\n")
        .succeeds()
        .stdout_is("echo hi\nhi\n");
}

#[rstest]
#[case::adjacent("s/a/b/pp")]
#[case::separated("s/a/b/pgp")]
fn test_subst_repeated_p_flag_rejected(#[case] script: &str) {
    new_ucmd!()
        .arg(script)
        .fails()
        .code_is(1)
        .stderr_contains("multiple `p' options to `s' command");
}

#[test]
fn test_subst_e_flag_rejected_with_posix() {
    // e flag is rejected at compile time if --posix or --sandbox is provided.
    new_ucmd!()
        .args(&["--posix", "s/.*/echo hi/e"])
        .fails()
        .stderr_contains("not allowed with --posix or --sandbox");
}

#[test]
fn test_subst_e_flag_rejected_with_sandbox() {
    new_ucmd!()
        .args(&["--sandbox", "s/.*/echo hi/e"])
        .fails()
        .stderr_contains("not allowed with --posix or --sandbox");
}

#[test]
fn test_subst_e_flag_command_failure() {
    // A non-existent command produces empty output but sed itself succeeds
    // (matching GNU sed behavior: the shell runs, the command inside fails)
    new_ucmd!()
        .arg("s/.*/nonexistent_command/e")
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("\n");
}

#[test]
fn test_subst_e_flag_no_match_no_exec() {
    // If substitution doesn't match, command should not execute
    new_ucmd!()
        .arg("s/nomatch/echo bad/e")
        .pipe_in("hello\n")
        .succeeds()
        .stdout_is("hello\n");
}

////////////////////////////////////////////////////////////
// GNU regular expression extensions and --posix
// Under --posix the GNU extensions \? \+ \| \w \W \s \S \b \B \< \> \` \'
// stand for the literal character following the backslash.

#[test]
fn test_posix_disables_gnu_bre_operators() {
    // The non-POSIX behavior is covered by the subst_quantifier_* and
    // subst_alternation_operator tests above.
    new_ucmd!()
        .args(&["--posix", "-e", r"/0\?/d"])
        .pipe_in("a\nb\n0?\n")
        .succeeds()
        .stdout_is("a\nb\n");
    new_ucmd!()
        .args(&["--posix", "-e", r"/a\+/d"])
        .pipe_in("a\nb\na+\n")
        .succeeds()
        .stdout_is("a\nb\n");
    new_ucmd!()
        .args(&["--posix", "-e", r"/a\|b/d"])
        .pipe_in("a\nb\na|b\n")
        .succeeds()
        .stdout_is("a\nb\n");
}

#[rstest]
fn test_q_rejects_two_addresses(#[values("2,3q", "2,3Q")] script: &str) {
    new_ucmd!()
        .args(&[script])
        .fails_with_code(1)
        .stderr_contains("expects up to 1 address(es), found 2");
}

#[test]
fn test_q_takes_one_address() {
    new_ucmd!()
        .args(&["2q"])
        .pipe_in("k\nl\nm\n")
        .succeeds()
        .stdout_is("k\nl\n");
}

#[test]
fn test_posix_l_takes_one_address() {
    new_ucmd!()
        .args(&["--posix", "-n", "2,3l"])
        .fails_with_code(1)
        .stderr_contains("command l expects up to 1 address(es), found 2");
    new_ucmd!()
        .args(&["-n", "2,3l"])
        .pipe_in("k\nl\nm\n")
        .succeeds()
        .stdout_is("l$\nm$\n");
}

#[test]
fn test_posix_missing_group_expands_to_empty() {
    new_ucmd!()
        .args(&["--posix", "-E", "s/(m)n/[\\1|\\3]/"])
        .pipe_in("lmno\n")
        .succeeds()
        .stdout_is("l[m|]o\n");
    // Also when the RE is only known at run time.
    new_ucmd!()
        .args(&["--posix", "/qr/s//<\\2>/"])
        .pipe_in("pqrs\n")
        .succeeds()
        .stdout_is("p<>s\n");

    new_ucmd!()
        .args(&["-E", "s/(m)n/[\\1|\\3]/"])
        .fails_with_code(1)
        .stderr_contains("invalid reference \\3");
}

#[rstest]
fn test_empty_regex_address_rejects_modifiers(
    #[values("//I,2p", "/k/p;//Mp", "\\,,Ip")] script: &str,
) {
    new_ucmd!()
        .args(&["-n", script])
        .fails_with_code(1)
        .stderr_contains("cannot specify modifiers on an empty regular expression");
}

#[test]
fn test_empty_regex_address_reuses_modifiers() {
    new_ucmd!()
        .args(&["-n", "/K/Ip;//p"])
        .pipe_in("k\nl\n")
        .succeeds()
        .stdout_is("k\nk\n");
}

#[test]
fn test_line_address_beyond_usize() {
    let huge = "4".repeat(40);
    new_ucmd!()
        .args(&["-n", &format!("3,{huge}p")])
        .pipe_in("r\ns\nt\nu\n")
        .succeeds()
        .stdout_is("t\nu\n");
    new_ucmd!()
        .args(&[&format!("{huge}Q")])
        .pipe_in("r\ns\n")
        .succeeds()
        .stdout_is("r\ns\n");
    new_ucmd!()
        .args(&["-n", &format!("2,+{huge}p")])
        .pipe_in("r\ns\nt\n")
        .succeeds()
        .stdout_is("s\nt\n");
    new_ucmd!()
        .args(&["-n", &format!("1~{huge}p")])
        .pipe_in("r\ns\nt\n")
        .succeeds()
        .stdout_is("r\n");
}

#[test]
fn test_posix_rejects_gnu_commands_and_addresses() {
    for (script, error) in [
        ("1,+1p", "unexpected `,'"),
        ("/a/,+2p", "unexpected `,'"),
        ("Q", "invalid command code `Q'"),
        ("Q7", "invalid command code `Q'"),
        ("q5", "extra characters after command"),
        ("$q 5", "extra characters after command"),
        ("/A/Ip", "invalid command code `I'"),
        ("/a/Mp", "invalid command code `M'"),
        ("1,/A/Ip", "invalid command code `I'"),
    ] {
        // No input: sed stops at the script, before it reads any.
        new_ucmd!()
            .args(&["--posix", "-n", "-e", script])
            .fails_with_code(1)
            .no_stdout()
            .stderr_contains(error);
    }
    // Without --posix they are accepted, and a plain q is POSIX.
    for (args, output) in [
        (&["-n", "1,+1p"][..], "a\nb\n"),
        (&["-n", "/A/Ip"][..], "a\n"),
        (&["Q"][..], ""),
    ] {
        new_ucmd!()
            .args(args)
            .pipe_in("a\nb\n")
            .succeeds()
            .stdout_is(output);
    }
    new_ucmd!()
        .args(&["--posix", "q"])
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("a\n");
}

#[test]
fn test_posix_disables_gnu_character_classes() {
    new_ucmd!()
        .args(&["--posix", "-e", r"/\w/d"])
        .pipe_in("a\nb\nw\n")
        .succeeds()
        .stdout_is("a\nb\n");
    new_ucmd!()
        .args(&["-e", r"/\w/d"])
        .pipe_in("a\nb\nw\n")
        .succeeds()
        .stdout_is("");
}

#[test]
fn test_posix_disables_gnu_extensions_in_ere() {
    new_ucmd!()
        .args(&["--posix", "-E", "-e", r"/\w/d"])
        .pipe_in("aw\nx\n")
        .succeeds()
        .stdout_is("x\n");
    new_ucmd!()
        .args(&["-E", "-e", r"/\w/d"])
        .pipe_in("aw\nx\n")
        .succeeds()
        .stdout_is("");
}

// Groups and quantifiers are POSIX, so --posix must leave them alone.
#[rstest]
fn test_posix_keeps_posix_regex_constructs(#[values(r"s/\(a\)a/X/", r"s/a\{2\}/X/")] script: &str) {
    new_ucmd!()
        .args(&["--posix", "-e", script])
        .pipe_in("aab\n")
        .succeeds()
        .stdout_is("Xb\n");
}

// \` and \' match only at the start and end of the pattern space,
// also with the M flag, in both BRE and ERE.
#[rstest]
#[case::start_only_once(r"s/\`./X/g", "ab\ncd\n", "Xb\nXd\n")]
#[case::multiline(r"N;s/\`/>/Mg;s/\'/</Mg", "ab\ncd\n", ">ab\ncd<\n")]
#[case::start_and_end(r"s/\`a/X/;s/a\'/Y/", "ab\nca\n", "Xb\ncY\n")]
fn test_buffer_start_and_end_anchors(
    #[values(None, Some("-E"))] mode: Option<&str>,
    #[case] script: &str,
    #[case] input: &str,
    #[case] expected: &str,
) {
    let mut ucmd = new_ucmd!();
    if let Some(flag) = mode {
        ucmd.arg(flag);
    }
    ucmd.args(&["-e", script])
        .pipe_in(input)
        .succeeds()
        .stdout_is(expected);
}

#[test]
fn test_buffer_start_and_end_anchors_with_ere_alternation() {
    new_ucmd!()
        .args(&["-E", "-e", r"s/\`(a|c)/X/;s/(a|b)\'/Y/"])
        .pipe_in("ab\nca\n")
        .succeeds()
        .stdout_is("XY\nXY\n");
}

// The character escapes are GNU extensions, but GNU sed keeps them under --posix.
#[rstest]
fn test_posix_keeps_gnu_character_escapes(
    #[values(r"s/\x61/X/", r"s/\o141/X/", r"s/\d097/X/")] script: &str,
) {
    new_ucmd!()
        .args(&["--posix", "-e", script])
        .pipe_in("ab\n")
        .succeeds()
        .stdout_is("Xb\n");
}

// GNU sed accepts the text right after `a\`, `i\` and `c\` under --posix too.
#[rstest]
#[case::append(r"a\bar", "foo\nbar\n")]
#[case::insert(r"i\(text", "(text\nfoo\n")]
#[case::change(r"c\bar", "bar\n")]
#[case::leading_spaces(r"a\  bar", "foo\n  bar\n")]
#[case::tab_escape(r"1a\b\tc", "foo\nb\tc\n")]
#[case::continued_line("a\\bar\\\nbaz", "foo\nbar\nbaz\n")]
fn test_posix_text_command_on_same_line(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!()
        .args(&["--posix", "-e", script])
        .pipe_in("foo\n")
        .succeeds()
        .stdout_is(expected);
}

#[test]
fn test_posix_text_command_next_line() {
    // The text on the following lines is read the same way as without --posix.
    new_ucmd!()
        .args(&["--posix", "-e", "a\\\n\\  b\\\nc\\x41"])
        .pipe_in("foo\n")
        .succeeds()
        .stdout_is("foo\n  b\ncA\n");
}

#[test]
fn test_posix_text_command_errors() {
    new_ucmd!()
        .args(&["--posix", "-e", "a bar"])
        .fails()
        .code_is(1)
        .stderr_contains("expects \\ followed by text");
    new_ucmd!()
        .args(&["--posix", "-e", "a\\"])
        .fails()
        .code_is(1)
        .stderr_contains("incomplete command");
}

#[test]
fn test_numeric_escape_keeps_the_low_byte() {
    // A \d or \o value above 255 wraps to a byte, as GNU sed does.
    new_ucmd!()
        .args(&["-e", r"1s/./\d513/;2s/./\o401/;3s/./\d321/;4s/./\d1234/"])
        .pipe_in("a\na\na\na\n")
        .succeeds()
        .stdout_is("\x01\n\x01\nA\n{4\n");
}

////////////////////////////////////////////////////////////
// e command (execute)
// The with-argument form writes the shell's raw, unmodified output to the
// stream, so its byte-exact terminator differs by platform: LF from /bin/sh
// on Unix, CRLF from cmd.exe on Windows. sed's own pattern-space auto-print
// always uses LF. Hence the parallel Unix/Windows tests below.
#[cfg(unix)]
#[test]
fn test_e_command_with_arg_basic() {
    // With an argument, the command runs immediately and its output is
    // written to the stream before the (unmodified) pattern space.
    new_ucmd!()
        .arg("e echo hi")
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("hi\na\n");
}

#[cfg(windows)]
#[test]
fn test_e_command_with_arg_basic() {
    new_ucmd!()
        .arg("e echo hi")
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("hi\r\na\n");
}

#[cfg(unix)]
#[test]
fn test_e_command_with_arg_no_space_required() {
    // No whitespace is required between 'e' and its argument.
    new_ucmd!()
        .arg("eecho hi")
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("hi\na\n");
}

#[cfg(windows)]
#[test]
fn test_e_command_with_arg_no_space_required() {
    new_ucmd!()
        .arg("eecho hi")
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("hi\r\na\n");
}

#[cfg(unix)]
#[test]
fn test_e_command_with_arg_runs_real_shell_command() -> Result<(), Box<dyn std::error::Error>> {
    // The argument is executed and not just its output captured.
    // Verify a real filesystem side effect, matching GNU sed's own
    // testsuite check for this command (testsuite/sandbox.sh).
    let temp_dir = assert_fs::TempDir::new()?;
    let marker = temp_dir.child("marker");

    new_ucmd!()
        .arg(format!("etouch {}", marker.path().display()))
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("a\n");

    assert!(marker.path().exists());
    Ok(())
}

#[test]
fn test_e_command_no_arg_pattern_space_becomes_command() {
    // With no argument, the pattern space itself is executed and replaced
    // by the command's output.
    new_ucmd!()
        .arg("e")
        .pipe_in("echo hi\n")
        .succeeds()
        .stdout_is("hi\n");
}

#[cfg(unix)]
#[test]
fn test_e_command_no_arg_strips_one_trailing_newline() {
    new_ucmd!()
        .arg("e")
        .pipe_in("printf \"a\\nb\\n\"\n")
        .succeeds()
        .stdout_is("a\nb\n");
}

#[cfg(unix)]
#[test]
fn test_e_command_with_arg_does_not_strip_trailing_newline() {
    // Unlike the no-argument form, e-with-argument writes the child's
    // stdout unmodified (echo's own newline is preserved).
    new_ucmd!()
        .arg("e echo hi")
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("hi\na\n");
}

#[cfg(windows)]
#[test]
fn test_e_command_with_arg_does_not_strip_trailing_newline() {
    // The preserved CRLF (rather than a stripped-then-LF "hi\n") is what
    // proves the with-argument form leaves the child's output unmodified.
    new_ucmd!()
        .arg("e echo hi")
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("hi\r\na\n");
}

#[cfg(unix)]
#[test]
fn test_e_command_with_address() {
    new_ucmd!()
        .arg("1e echo address")
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("address\na\nb\n");
}

#[cfg(windows)]
#[test]
fn test_e_command_with_address() {
    new_ucmd!()
        .arg("1e echo address")
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("address\r\na\nb\n");
}

#[cfg(unix)]
#[test]
fn test_e_command_semicolon_is_part_of_argument() {
    // Unlike most commands, ';' does not terminate e's argument.
    // Rest of the line is consumed unconditionally, so the shell (not
    // sed) is what splits on the ';' here.
    new_ucmd!()
        .arg("e echo hi; echo bye")
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("hi\nbye\na\n");
}

#[cfg(unix)]
#[test]
fn test_e_command_recognized_escape_decoded() {
    // Escape sequences in the argument are decoded by sed itself (\t is
    // the tab character) before the shell ever sees them, same as a/c/i.
    new_ucmd!()
        .arg(r#"e echo "hi\tthere""#)
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("hi\tthere\na\n");
}

#[cfg(unix)]
#[test]
fn test_e_command_unrecognized_escape_falls_back_to_literal() {
    // '\;' is not a recognized escape, so the backslash is dropped and
    // ';' is kept literally. It's then the shell's own ';' that splits
    // the resulting single-line command into two statements.
    new_ucmd!()
        .arg(r"e echo hi\;there")
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("hi\na\n")
        .stderr_contains("there");
}

#[cfg(unix)]
#[test]
fn test_e_command_backslash_continuation() {
    // A trailing backslash continues the argument onto the next script
    // line, joined by an embedded newline. The shell then treats that
    // as two separate statements.
    new_ucmd!()
        .arg("e echo hi \\\nthere")
        .pipe_in("x\n")
        .succeeds()
        .stdout_is("hi\nx\n")
        .stderr_contains("there");
}

#[test]
fn test_e_command_dangling_backslash_falls_back_to_no_arg() {
    // A leading backslash with nothing left to continue into at the end
    // of the script is treated the same as no argument at all.
    new_ucmd!()
        .arg(r"e\")
        .pipe_in("echo hi\n")
        .succeeds()
        .stdout_is("hi\n");
}

#[test]
fn test_e_command_rejected_with_posix() {
    new_ucmd!()
        .args(&["--posix", "e echo hi"])
        .fails()
        .stderr_contains("not allowed with --posix or --sandbox");
}

#[test]
fn test_e_command_rejected_with_sandbox() {
    new_ucmd!()
        .args(&["--sandbox", "e echo hi"])
        .fails()
        .stderr_contains("not allowed with --posix or --sandbox");
}

#[cfg(unix)]
#[test]
fn test_e_command_rejected_with_sandbox_no_side_effect() -> Result<(), Box<dyn std::error::Error>> {
    // Rejection happens at compile time, before any input is processed, so
    // the shell command must never run.
    let temp_dir = assert_fs::TempDir::new()?;
    let marker = temp_dir.child("marker");

    new_ucmd!()
        .args(&[
            "--sandbox",
            "-e",
            &format!("etouch {}", marker.path().display()),
        ])
        .fails();

    assert!(!marker.path().exists());
    Ok(())
}

#[test]
fn test_e_command_with_arg_command_failure() {
    // A failing command's own error goes to stderr. sed itself succeeds.
    new_ucmd!()
        .arg("e nonexistent_command")
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("a\n")
        .stderr_contains("nonexistent_command");
}

#[test]
fn test_e_command_no_arg_command_failure() {
    new_ucmd!()
        .arg("e")
        .pipe_in("nonexistent_command\n")
        .succeeds()
        .stdout_is("\n")
        .stderr_contains("nonexistent_command");
}

#[cfg(unix)]
#[test]
fn test_e_command_no_arg_non_utf8_output_passthrough() {
    // Non-UTF-8 shell output passes through as raw bytes, matching GNU
    // sed rather than being rejected. The pattern space is passed to
    // the shell verbatim, so its printf emits raw 0xff.
    new_ucmd!()
        .arg("e")
        .pipe_in("printf '\\377'\n")
        .succeeds()
        .stdout_is_bytes(b"\xff\n");
}

#[cfg(unix)]
#[test]
fn test_e_command_with_arg_non_utf8_output_passthrough() {
    // Same for the with-argument form (a separate execution path). The
    // doubled backslashes survive sed's own escape decoding as single ones,
    // so the shell's printf emits raw 0xff followed by a newline.
    new_ucmd!()
        .arg(r"e printf '\\377\\n'")
        .pipe_in("a\n")
        .succeeds()
        .stdout_is_bytes(b"\xff\na\n");
}

////////////////////////////////////////////////////////////
// Transliteration: y
#[rstest]
#[case::trans_simple(&["-e", r"y/0123456789/9876543210/", LINES1], "trans_simple")]
#[case::trans_delimiter(&["-e", r"y10\123456789198765432\101", LINES1], "trans_delimiter")]
#[case::trans_no_new_line(&["-e", r"y/l/L/", NO_NEW_LINE], "trans_no_new_line")]
#[case::trans_newline(&["-e", r"1N;2y/\n/X/", LINES1], "trans_newline")]
fn transliteration(#[case] args: &[&str], #[case] expected: &str) {
    check_output(args, expected);
}

/// Transliterate non-UTF-8 input bytes using byte escapes in byte mode.
#[test]
fn trans_byte_escape_matches_invalid_input_in_c_locale() {
    new_ucmd!()
        .env("LC_ALL", "C")
        .args(&["-e", r"y/\xE9/Z/"])
        .pipe_in(b"\xE9\n".to_vec())
        .succeeds()
        .stdout_is_bytes(b"Z\n");
}

/// Transliterate UTF-8 characters as characters when the locale selects UTF-8 mode.
#[test]
fn trans_utf8_character_in_c_utf8_locale() {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-e", r"y/κ/K/"])
        .pipe_in("κa\n")
        .succeeds()
        .stdout_is_bytes(b"Ka\n");
}

/// Transliterate a decoded hex escape as UTF-8 in UTF-8 mode.
#[test]
fn trans_utf8_escape_in_c_utf8_locale() {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-e", r"y/\xE9/Z/"])
        .pipe_in("é\n")
        .succeeds()
        .stdout_is_bytes(b"Z\n");
}

/// Treat raw invalid UTF-8 transliteration script bytes as single bytes in UTF-8 mode.
#[test]
fn trans_raw_invalid_script_byte_in_c_utf8_locale() {
    let mut script = NamedTempFile::new().expect("create temporary sed script");
    script
        .write_all(b"y/\xCE/Z/")
        .expect("write temporary sed script");
    let script_path = script.path().to_str().expect("temporary path is UTF-8");

    // Raw invalid 0xCE maps to 'Z', while valid UTF-8 α (0xCE 0xB1) is unchanged.
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-f", script_path])
        .pipe_in(b"\xCE\xCE\xB1\n".as_slice())
        .succeeds()
        .stdout_is_bytes(b"Z\xCE\xB1\n");

    // Target can also be a raw invalid UTF-8 byte, and invalid bytes in input pass through.
    let mut script_target = NamedTempFile::new().expect("create temporary sed script");
    script_target
        .write_all(b"y/a\xC3\xA9/\xA6X/")
        .expect("write temporary sed script");
    let script_target_path = script_target
        .path()
        .to_str()
        .expect("temporary path is UTF-8");

    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-f", script_target_path])
        .pipe_in(b"a\xC3\xA9\xCE\n".as_slice())
        .succeeds()
        .stdout_is_bytes(b"\xA6X\xCE\n");
}

#[test]
fn pattern_clear_with_z_command() {
    new_ucmd!()
        .arg("z")
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("\n\n");
}

#[test]
fn pattern_clear_with_z_command_silent_print() {
    new_ucmd!()
        .args(&["-n", "z;p"])
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("\n\n");
}

#[test]
fn pattern_clear_with_z_preserves_substitution_flag() {
    new_ucmd!()
        .args(&["-n", "s/a/b/;z;t changed;b;:changed;c\\\nchanged"])
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("changed\n");
}

#[test]
fn pattern_clear_with_z_is_non_posix() {
    new_ucmd!()
        .args(&["--posix", "z"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:1: error: invalid command code `z'\n");
}

////////////////////////////////////////////////////////////
// Rich diagnostics, drawn for a terminal and controlled by UUTILS_DIAG
// stderr is not a terminal here, so only the plain message is printed.
#[rstest]
fn diagnostics_stay_out_of_the_way_of_scripts(
    #[values(None, Some(""), Some("never"))] value: Option<&str>,
) {
    let mut command = new_ucmd!();
    if let Some(value) = value {
        command.env("UUTILS_DIAG", value);
    }
    command
        .args(&["--posix", "z"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:1: error: invalid command code `z'\n");
}

#[test]
fn diagnostics_underline_the_offending_character() {
    new_ucmd!()
        .env("UUTILS_DIAG", "always")
        .args(&["s/a/b/q"])
        .fails()
        .code_is(1)
        .stderr_is(concat!(
            "sed: <script argument 1>:1:7: error: invalid substitute flag: 'q'\n",
            "   ╭─[ <script argument 1>:1:7 ]\n",
            "   │\n",
            " 1 │ s/a/b/q\n",
            "   │       ─\n",
            "───╯\n",
        ));
}

#[test]
fn diagnostics_can_point_past_the_end_of_the_line() {
    new_ucmd!()
        .env("UUTILS_DIAG", "always")
        .args(&["/adrift"])
        .fails()
        .code_is(1)
        .stderr_is(concat!(
            "sed: <script argument 1>:1:8: error: unterminated regular expression\n",
            "   ╭─[ <script argument 1>:1:8 ]\n",
            "   │\n",
            " 1 │ /adrift\n",
            "   │        ─\n",
            "───╯\n",
        ));
}

#[test]
fn diagnostics_count_columns_in_bytes_like_the_message() {
    // `é` is two bytes: the header must use byte column 8, not 7.
    new_ucmd!()
        .env("UUTILS_DIAG", "always")
        .args(&["s/é/e/z"])
        .fails()
        .code_is(1)
        .stderr_is(concat!(
            "sed: <script argument 1>:1:8: error: invalid substitute flag: 'z'\n",
            "   ╭─[ <script argument 1>:1:8 ]\n",
            "   │\n",
            " 1 │ s/é/e/z\n",
            "   │       ─\n",
            "───╯\n",
        ));
}

#[test]
fn diagnostics_underline_the_second_number_flag() {
    new_ucmd!()
        .env("UUTILS_DIAG", "always")
        .args(&["s/a/b/2g3"])
        .fails()
        .code_is(1)
        .stderr_is(concat!(
            "sed: <script argument 1>:1:9: error: multiple number options to `s' command\n",
            "   ╭─[ <script argument 1>:1:9 ]\n",
            "   │\n",
            " 1 │ s/a/b/2g3\n",
            "   │         ─\n",
            "───╯\n",
        ));
}

#[test]
fn diagnostics_reach_errors_raised_after_the_line_was_read() {
    // Undefined labels are found after compilation; the gutter shows line 2.
    new_ucmd!()
        .env("UUTILS_DIAG", "always")
        .args(&["-e", "p\nb nowhere"])
        .fails()
        .code_is(1)
        .stderr_is(concat!(
            "sed: <script argument 1>:2:1: error: undefined label `nowhere'\n",
            "   ╭─[ <script argument 1>:2:1 ]\n",
            "   │\n",
            " 2 │ b nowhere\n",
            "   │ ─\n",
            "───╯\n",
        ));
}

#[test]
fn diagnostics_underline_the_invalid_back_reference() {
    // The message is raised after the flags are read; the caret still
    // points at the first `\3`, not past the end of the command.
    new_ucmd!()
        .env("UUTILS_DIAG", "always")
        .args(&[r"s/\(a\)/x\3\1\3/"])
        .fails()
        .code_is(1)
        .stderr_is(concat!(
            "sed: <script argument 1>:1:10: error: invalid reference \\3 on `s' command's RHS\n",
            "   ╭─[ <script argument 1>:1:10 ]\n",
            "   │\n",
            r" 1 │ s/\(a\)/x\3\1\3/",
            "\n",
            "   │          ─\n",
            "───╯\n",
        ));
}

#[test]
fn diagnostics_underline_the_invalid_back_reference_on_a_later_line() {
    // The replacement continues on line 2: the caret follows it there.
    new_ucmd!()
        .env("UUTILS_DIAG", "always")
        .args(&["-e", "s/\\(a\\)/x\\\ny\\2/"])
        .fails()
        .code_is(1)
        .stderr_is(concat!(
            "sed: <script argument 1>:2:2: error: invalid reference \\2 on `s' command's RHS\n",
            "   ╭─[ <script argument 1>:2:2 ]\n",
            "   │\n",
            r" 2 │ y\2/",
            "\n",
            "   │  ─\n",
            "───╯\n",
        ));
}

#[test]
fn diagnostics_line_up_under_wide_characters() {
    // `日本` takes four columns: the underline must sit under `q`.
    new_ucmd!()
        .env("UUTILS_DIAG", "always")
        .args(&["s/日本/x/q"])
        .fails()
        .code_is(1)
        .stderr_is(concat!(
            "sed: <script argument 1>:1:12: error: invalid substitute flag: 'q'\n",
            "   ╭─[ <script argument 1>:1:12 ]\n",
            "   │\n",
            " 1 │ s/日本/x/q\n",
            "   │          ─\n",
            "───╯\n",
        ));
}

#[test]
fn diagnostics_underline_a_wide_character_across_its_columns() {
    new_ucmd!()
        .env("UUTILS_DIAG", "always")
        .args(&["p日"])
        .fails()
        .code_is(1)
        .stderr_is(concat!(
            "sed: <script argument 1>:1:2: error: extra characters at the end of the p command\n",
            "   ╭─[ <script argument 1>:1:2 ]\n",
            "   │\n",
            " 1 │ p日\n",
            "   │  ──\n",
            "───╯\n",
        ));
}

#[test]
fn diagnostics_keep_tabs_and_widen_the_gutter() {
    // Line 10 starts with a tab, kept in the indent so the underline lines up.
    new_ucmd!()
        .env("UUTILS_DIAG", "always")
        .args(&[format!("{}\tpz", "p\n".repeat(9))])
        .fails()
        .code_is(1)
        .stderr_is(concat!(
            "sed: <script argument 1>:10:3: error: extra characters at the end of the p command\n",
            "    ╭─[ <script argument 1>:10:3 ]\n",
            "    │\n",
            " 10 │ \tpz\n",
            "    │ \t ─\n",
            "────╯\n",
        ));
}

#[test]
fn diagnostics_skip_scripts_that_are_not_utf8() {
    // A line that is not valid UTF-8 cannot be quoted: only the message.
    let mut script = NamedTempFile::new().expect("create temporary sed script");
    script
        .write_all(b"s/\xff/x/q\n")
        .expect("write temporary sed script");
    let script_path = script.path().to_str().expect("temporary path is UTF-8");

    new_ucmd!()
        .env("UUTILS_DIAG", "always")
        .args(&["-f", script_path])
        .fails()
        .code_is(1)
        .stderr_is(format!(
            "sed: {script_path}:1:7: error: invalid substitute flag: 'q'\n"
        ));
}

////////////////////////////////////////////////////////////
// Pattern space manipulation: D, d, H, h, N, n, P, p, q, x
#[rstest]
#[case::pattern_print_to_newline(&["-n", r"1{;N;P;P;p;}", LINES1], "pattern_print_to_newline")]
#[case::pattern_next_print(&["-n", r"N;N;P", LINES1], "pattern_next_print")]
#[case::pattern_delete_to_newline(&["-n", r"2N;3p;3D;3p", LINES1], "pattern_delete_to_newline")]
#[case::pattern_delete_no_newline(&["-e", r"2D", LINES1], "pattern_delete_no_newline")]
#[case::pattern_delete_print(&["-n", r"4d;p", LINES1], "pattern_delete_print")]
// FreeBSD sed does not produce any output for the following two
#[case::pattern_append_delete(&["-e", r"N;N;N;D", LINES1], "pattern_append_delete")]
#[case::pattern_append_delete_2(&["-e", r"N;N;N;D", LINES1, LINES2], "pattern_append_delete_2")]
#[case::pattern_append_delete2_separate(
    &["-s", r"N;N;N;D", LINES1, LINES2],
    "pattern_append_delete2_separate"
)]
#[case::pattern_hold_append_swap(
    &["-e", r"2h;3H;4g;5G;6x;6p;6x;6p", LINES1],
    "pattern_hold_append_swap"
)]
#[case::pattern_swap_separate(&["--separate", r"4x;6x", LINES1, LINES2], "pattern_swap_separate")]
#[case::pattern_next_output(&["-e", r"4n", LINES1], "pattern_next_output")]
#[case::pattern_next_no_output(&["-n", "-e", r"4n", LINES1], "pattern_next_no_output")]
#[case::pattern_next_print_output(&["-e", r"4n;p", LINES1], "pattern_next_print_output")]
#[case::pattern_next_print_no_output(
    &["-n", "-e", r"4n;p", LINES1],
    "pattern_next_print_no_output"
)]
#[case::pattern_quit(&[r"5q", LINES1], "pattern_quit")]
#[case::pattern_quit_2(&[r"5q", LINES1, LINES2], "pattern_quit_2")]
#[case::pattern_re_reuse(&["-n", r"/_1/p;//p", LINES1], "pattern_re_reuse")]
#[case::pattern_subst_re_reuse(&["-n", r"/_1/p;s//-N/p", LINES1], "pattern_subst_re_reuse")]
fn pattern_space(#[case] args: &[&str], #[case] expected: &str) {
    check_output(args, expected);
}

#[test]
fn test_next_continues_with_following_command() {
    new_ucmd!()
        .args(&["n;d"])
        .pipe_in("1\n2\n3\n4\n")
        .succeeds()
        .stdout_is("1\n3\n");
    new_ucmd!()
        .args(&["-n", "-e", "a A", "-e", "n;p"])
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("A\nb\n");
    // At the end of input, `n` ends processing.
    new_ucmd!()
        .args(&["n;q5"])
        .pipe_in("1\n")
        .succeeds()
        .stdout_is("1\n");
}

#[test]
fn test_next_reads_across_files_unless_separate() {
    new_ucmd!()
        .args(&["n;s/^/X/", "-", "input/two-lines.txt"])
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("a\nXline one\nline two\n");
    new_ucmd!()
        .args(&["-s", "n;s/^/X/", "-", "input/two-lines.txt"])
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("a\nline one\nXline two\n");
}

/// `$` is the last line of the last file that has input, even when empty
/// files follow it.
#[rstest]
fn test_last_line_address_before_empty_files(
    #[values(("$!d", "c\n"), ("$=", "a\nb\n3\nc\n"), ("$!N;P;D", "a\nb\nc\n"))] case: (&str, &str),
) {
    let (script, expected) = case;
    let scene = TestScenario::new(util_name!());
    let at = &scene.fixtures;
    at.write("lines", "a\nb\nc\n");
    at.write("empty", "");
    for files in [&["lines", "empty"][..], &["lines", "empty", "empty"]] {
        scene
            .ucmd()
            .arg(script)
            .args(files)
            .succeeds()
            .stdout_is(expected);
    }
}

#[test]
fn test_hold_replaces_longer_line() {
    let input = "a long line\nshort\n\nlast";
    new_ucmd!()
        .arg("h;g")
        .pipe_in(input)
        .succeeds()
        .stdout_is(input);
}

/// When `N` finds no next line it prints the pattern space without adding
/// the newline the last line lacks, as GNU sed does.
#[rstest]
fn test_append_next_at_end_keeps_missing_newline(
    #[values("N", "N;P;D", "N;N;N")] script: &str,
    #[values("a\nb\nc", "a\nb\nc\n")] input: &str,
) {
    new_ucmd!()
        .arg(script)
        .pipe_in(input)
        .succeeds()
        .stdout_is(input);
}

/// Join a file large enough that the pattern space outgrows every buffer.
#[rstest]
#[case::negated_address(r":a;N;$!ba;s/\n/,/g")]
#[case::block(r":a;$!{N;ba};s/\n/,/g")]
fn test_append_next_joins_many_lines(#[case] script: &str, #[values("", "\n")] end: &str) {
    let lines: Vec<String> = (1..=20_000).map(|i| format!("line {i}")).collect();
    new_ucmd!()
        .arg(script)
        .pipe_in(format!("{}{end}", lines.join("\n")))
        .succeeds()
        .stdout_only(format!("{}{end}", lines.join(",")));
}

#[test]
fn test_append_next_at_end_keeps_missing_newline_in_other_modes() -> std::io::Result<()> {
    new_ucmd!()
        .args(&["-s", "N"])
        .pipe_in("a\nb\nc")
        .succeeds()
        .stdout_is("a\nb\nc");
    // A newline that was there before `N` is still written.
    new_ucmd!()
        .arg("G;N")
        .pipe_in("a\nb\nc")
        .succeeds()
        .stdout_is("a\n\nb\nc\n\n");

    let dir = tempfile::tempdir()?;
    let path = dir.path().join("input");
    fs::write(&path, "a\nb\nc")?;
    new_ucmd!().args(&["-i", "N"]).arg(&path).succeeds();
    assert_eq!(fs::read_to_string(&path)?, "a\nb\nc");

    // With -s, a pending `N` is flushed at the end of each file.
    let first = dir.path().join("first");
    let second = dir.path().join("second");
    fs::write(&first, "a\nb\nc\n")?;
    fs::write(&second, "d")?;
    new_ucmd!()
        .args(&["-s", "N"])
        .arg(&first)
        .arg(&second)
        .succeeds()
        .stdout_is("a\nb\nc\nd");
    Ok(())
}

#[test]
fn test_quit_exit_code() {
    new_ucmd!()
        .args(&["5q 42", LINES1])
        .fails()
        .code_is(42)
        .stdout_is_fixture("output/pattern_quit");
}

#[test]
fn test_quit_now_exit_code() {
    new_ucmd!()
        .args(&["6Q 12", LINES1])
        .fails()
        .code_is(12)
        .stdout_is_fixture("output/pattern_quit");
}

// Test for delete command preventing automatic pattern printing
#[test]
fn test_delete_command_prevents_automatic_printing() {
    // Test 'd' command - delete line 2
    new_ucmd!()
        .args(&["2d"])
        .pipe_in("line1\nline2\nline3")
        .succeeds()
        .stdout_is("line1\nline3");
}

#[test]
fn test_delete_range_prevents_automatic_printing() {
    // Test 'd' command on range - delete lines 2-3
    new_ucmd!()
        .args(&["2,3d"])
        .pipe_in("line1\nline2\nline3\nline4")
        .succeeds()
        .stdout_is("line1\nline4");
}

#[test]
fn test_change_command_prevents_automatic_printing() {
    // Test 'c' command - change line 2
    new_ucmd!()
        .args(&["2c\\replaced"])
        .pipe_in("line1\nline2\nline3")
        .succeeds()
        .stdout_is("line1\nreplaced\nline3");
}

#[test]
fn test_change_negated_range_prints_text_for_every_line() {
    new_ucmd!()
        .args(&["2,4!c\\X"])
        .pipe_in("1\n2\n3\n4\n5\n6\n")
        .succeeds()
        .stdout_is("X\n2\n3\n4\nX\nX\n");
}

#[test]
fn test_uppercase_delete_prevents_automatic_printing() {
    // Test 'D' command - delete up to newline and restart
    new_ucmd!()
        .args(&["-e", "N", "-e", "D"])
        .pipe_in("line1\nline2\nline3")
        .succeeds()
        .stdout_is("line3");
}

////////////////////////////////////////////////////////////
// Command blocks: {}
#[rstest]
#[case::block_simple_range(
    &[
        "-e",
        r#"
4,12 {
	s/^/^/
	s/$/$/
	s/_/T/
}"#,
        LINES1
    ],
    "block_simple_range"
)]
#[case::block_negative_range(
    &[
        "-e",
        r#"
4,12 !{
	s/^/^/
	s/$/$/
	s/_/T/
}"#,
        LINES1
    ],
    "block_negative_range"
)]
#[case::block_negative_range_2(
    &[
        "-e",
        r#"
4,12 !{
	s/^/^/
	s/$/$/
	s/_/T/
}"#,
        LINES1,
        LINES2
    ],
    "block_negative_range_2"
)]
#[case::block_nested_selection(
    &[
        "-e",
        r#"
4,12 {
	s/^/^/
	/6/,/10/ {
		s/$/$/
		/8/ s/_/T/
	}
}"#,
        LINES1
    ],
    "block_nested_selection"
)]
#[case::block_nested_negative_selection(
    &[
        "-e",
        r#"
4,12 !{
	s/^/^/
	/6/,/10/ !{
		s/$/$/
		/8/ !s/_/T/
	}
}"#,
        LINES1
    ],
    "block_nested_negative_selection"
)]
fn command_blocks(#[case] args: &[&str], #[case] expected: &str) {
    check_output(args, expected);
}

#[rstest]
#[case::branch_plain(
    &[
        "-n",
        "-e",
        r#"
b label4
:label3
s/^/label3_/p
b end
:label4
2,12b label1
b label2
:label1
s/^/label1_/p
b
:label2
s/^/label2_/p
b label3
:end
"#,
        LINES1
    ],
    "branch_plain"
)]
#[case::branch_conditional_simple(
    &[
        "-n",
        "-e",
        r#"
s/l1_/l2_/
t ok
b
:ok
s/^/tested /p
"#,
        LINES1,
        LINES2
    ],
    "branch_conditional_simple"
)]
// SunOS and GNU sed behave as follows: lines 9-$ aren"#,t printed at all
#[case::branch_to_block(
    &[
        "-n",
        "-e",
        r#"
5,8b inside
1,5 {
	s/^/^/p
	:inside
	s/$/$/p
}
"#,
        LINES1
    ],
    "branch_to_block"
)]
// Check that t clears the substitution done flag
#[case::branch_test_clears(
    &[
        "-n",
        "-e",
        r#"
1,8s/^/^/
t l1
:l1
t l2
s/$/$/p
b
:l2
s/^/ERROR/
"#,
        LINES1
    ],
    "branch_test_clears"
)]
// Check that reading a line clears the substitution done flag
#[case::branch_cycle_clears(
    &[
        "-n",
        "-e",
        r#"
t l2
1,8s/^/^/p
2,7N
b
:l2
s/^/ERROR/p
"#,
        LINES1
    ],
    "branch_cycle_clears"
)]
#[case::branch_conditional_boundary(
    &[
        "-e",
        r#"
{
:b
}
s/l/m/
tb"#,
        LINES1
    ],
    "branch_conditional_boundary"
)]
// T branches when NO substitution was made (inverse of t).
// Lines not ending in "2" leave s/2$/X/ with no match, so T branches to
// :skip and keeps the original line; lines ending in "2" fall through and
// get the "SUB " mark.
#[case::branch_no_sub_simple(
    &[
        "-n",
        "-e",
        r#"
s/2$/X/
Tskip
s/^/SUB /
:skip
p
"#,
        LINES1
    ],
    "branch_no_sub_simple"
)]
// Check that T also clears the substitution-done flag, matching t.
// After s/// sets the flag, the first T sees a substitution so it does
// not branch but still clears the flag; the second T then sees no
// substitution and branches to :y. Reaching :y (CLEARED) rather than
// falling through to :x (NOTCLEARED) proves the first T cleared the flag.
#[case::branch_no_sub_clears(
    &[
        "-n",
        "-e",
        r#"
s/^/^/
Tx
Ty
:x
s/^/NOTCLEARED /p
b
:y
s/^/CLEARED /p
"#,
        LINES1
    ],
    "branch_no_sub_clears"
)]
fn branching(#[case] args: &[&str], #[case] expected: &str) {
    check_output(args, expected);
}

////////////////////////////////////////////////////////////
// Branching: :, b, t

#[test]
fn test_branch_no_sub_non_posix() {
    new_ucmd!()
        .args(&["--posix", "T"])
        .fails()
        .code_is(1)
        .stderr_contains("invalid command code");
}

////////////////////////////////////////////////////////////
// Text: a, c, i

// Check both POSIX and GNU parsing routines.

#[rstest]
#[case::text_simple_insert(
    &[
        "-e",
        r#"
2,4i\
extra
"#,
        LINES1
    ],
    "text_simple_insert"
)]
#[case::text_simple_append(
    &[
        "-e",
        r#"
2,4a\
extra
"#,
        LINES1
    ],
    "text_simple_append"
)]
#[case::text_delete(&["d", LINES1], "text_delete")]
// GNU syntax extensions:
// Text can follow the initial \.
// Character escapes are supported.
// Invalid escapes result in the escaped character.
#[case::text_insert_gnu(&["-e", "i\\>\\h\\elll\x08o\\nto\\\nall\\a", LINES1], "text_insert_gnu")]
fn text_commands(#[case] args: &[&str], #[case] expected: &str) {
    check_output(args, expected);
}

#[rstest]
#[case::text_insert_quit(
    &[
        "-e",
        r#"
5i\
hello
5q
"#,
        LINES1
    ],
    "text_insert_quit"
)]
#[case::text_insert_between_subst(
    &[
        "-n",
        "-e",
        r#"
s/^/before_i/p
20i\
inserted
s/^/after_i/p
"#,
        LINES1,
        LINES2
    ],
    "text_insert_between_subst"
)]
#[case::text_append_between_subst(
    &[
        "-n",
        "-e",
        r#"
5,12s/^/5-12/
s/^/before_a/p
/5-12/a\
appended
s/^/after_a/p
"#,
        LINES1,
        LINES2
    ],
    "text_append_between_subst"
)]
#[case::text_append_before_next(
    &[
        "-n",
        "-e",
        r#"
s/^/^/p
/l1_/a\
appended
8,10N
s/$/$/p
"#,
        LINES1,
        LINES2
    ],
    "text_append_before_next"
)]
#[case::text_change_global(
    &[
        "-n",
        "-e",
        r#"
c\
hello
"#,
        LINES1
    ],
    "text_change_global"
)]
#[case::text_change_line(
    &[
        "-e",
        r#"
8c\
hello
"#,
        LINES1
    ],
    "text_change_line"
)]
#[case::text_change_range(
    &[
        "-e",
        r#"
3,14c\
hello
"#,
        LINES1
    ],
    "text_change_range"
)]
#[case::text_change_reverse_range(
    &[
        "-e",
        r#"
8,3c\
hello
"#,
        LINES1
    ],
    "text_change_reverse_range"
)]
// Check that the pattern space is deleted.
#[case::text_change_print(
    &[
        "-n",
        "-e",
        r#"
c\
changed
p
"#,
        LINES1
    ],
    "text_change_print"
)]
fn text_commands_posix(
    #[values("--posix", "--follow-symlinks")] posix: &str,
    #[case] args: &[&str],
    #[case] expected: &str,
) {
    new_ucmd!()
        .arg(posix)
        .args(args)
        .succeeds()
        .stdout_is_fixture(format!("output/{expected}"));
}

////////////////////////////////////////////////////////////
// r, w, W commands
#[rstest]
#[case::read_ok(&["4r input/lines2", LINES1], "read_ok")]
#[case::read_missing(&["5r /xyzzyxyzy42", LINES1], "read_missing")]
#[case::read_empty(&["6r input/empty", LINES1], "read_empty")]
#[case::cmd_read_zero_addr(&["0r input/lines2", LINES1], "cmd_read_zero_addr")]
#[case::cmd_read_one_addr(&["1r input/lines2", LINES1], "cmd_read_one_addr")]
fn read_command(#[case] args: &[&str], #[case] expected: &str) {
    check_output(args, expected);
}

#[test]
fn sandbox_rejects_read_command() {
    new_ucmd!()
        .args(&["--sandbox", &format!("1r {LINES2}"), LINES1])
        .fails()
        .stderr_contains("command not allowed with --sandbox");
}

#[test]
fn sandbox_rejects_subst_write_flag() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    let cmd = format!("s/l1/x/w {}", temp.path().display());

    new_ucmd!()
        .args(&["--sandbox", &cmd, LINES1])
        .fails()
        .stderr_contains("command not allowed with --sandbox");

    let mut actual = String::new();
    temp.reopen()?.read_to_string(&mut actual)?;
    assert_eq!(actual, "");

    Ok(())
}

#[test]
fn sandbox_rejects_write_command() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    let cmd = format!("w {}", temp.path().display());

    new_ucmd!()
        .args(&["--sandbox", &cmd, LINES1])
        .fails()
        .stderr_contains("command not allowed with --sandbox");

    let mut actual = String::new();
    temp.reopen()?.read_to_string(&mut actual)?;
    assert_eq!(actual, "");

    Ok(())
}

#[test]
fn sandbox_rejects_first_line_write_command() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    let cmd = format!("W {}", temp.path().display());

    new_ucmd!()
        .args(&["--sandbox", &cmd, LINES1])
        .fails()
        .stderr_contains("command not allowed with --sandbox");

    let mut actual = String::new();
    temp.reopen()?.read_to_string(&mut actual)?;
    assert_eq!(actual, "");

    Ok(())
}

#[test]
fn write_single_file() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    let cmd = format!("3,12w {}", temp.path().display());

    new_ucmd!().args(&["-e", &cmd, LINES1]).succeeds();

    let mut actual = String::new();
    temp.reopen()?.read_to_string(&mut actual)?;

    let expected = fs::read_to_string("tests/fixtures/sed/output/write_single_file")?;
    assert_eq!(actual, expected, "Output did not match fixture");

    Ok(())
}

#[test]
fn write_same_file_from_two_commands() -> std::io::Result<()> {
    // Commands naming the same file share it, as in GNU sed.
    let temp = NamedTempFile::new()?;
    let path = temp.path().display();
    let w = format!("w {path}");
    let s = format!("s/a/X/w {path}");

    new_ucmd!()
        .args(&["-n", "-e", &w, "-e", &s])
        .pipe_in("a\nb\nc\n")
        .succeeds();

    let mut actual = String::new();
    temp.reopen()?.read_to_string(&mut actual)?;
    assert_eq!(actual, "a\nX\nb\nc\n");

    Ok(())
}

#[test]
fn write_same_file_from_two_w_commands() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    let w = format!("w {}", temp.path().display());

    new_ucmd!()
        .args(&["-n", "-e", &w, "-e", &w])
        .pipe_in("a\nb\n")
        .succeeds();

    let mut actual = String::new();
    temp.reopen()?.read_to_string(&mut actual)?;
    assert_eq!(actual, "a\na\nb\nb\n");

    Ok(())
}

// GNU sed writes /dev/stdout through its own output, in order.
#[rstest]
#[case::w_command(&["w /dev/stdout"], "a\nb\n", "a\na\nb\nb\n")]
#[case::upper_w_command(&["W /dev/stdout"], "a\nb\n", "a\na\nb\nb\n")]
#[case::subst_w_flag(&["s/a/X/w /dev/stdout"], "a\nb\n", "X\nX\nb\n")]
// With -n, and with a last line that has no newline.
#[case::subst_w_flag_quiet(&["-n", "s/a/X/w /dev/stdout"], "a\nb\n", "X\n")]
#[case::single_line_no_newline(&["w /dev/stdout"], "a", "aa")]
#[case::last_line_no_newline(&["w /dev/stdout"], "a\nb", "a\na\nbb")]
#[case::quiet_last_line_no_newline(&["-n", "w /dev/stdout"], "a\nb", "a\nb")]
fn write_dev_stdout_is_sed_output(
    #[case] args: &[&str],
    #[case] input: &str,
    #[case] expected: &str,
) {
    new_ucmd!()
        .args(args)
        .pipe_in(input)
        .succeeds()
        .stdout_is(expected);
}

#[test]
fn write_dev_stdout_with_in_place() -> std::io::Result<()> {
    // With -i, /dev/stdout is still the terminal, not the edited file.
    let dir = tempfile::tempdir()?;
    let path = dir.path().join("input");
    std::fs::write(&path, "a\nb\n")?;

    new_ucmd!()
        .args(&["-i", "s/a/X/w /dev/stdout", path.to_str().unwrap()])
        .succeeds()
        .stdout_is("X\n");

    assert_eq!(std::fs::read_to_string(&path)?, "X\nb\n");
    Ok(())
}

// GNU sed also writes /dev/stderr itself, so it does not truncate a log file.
#[rstest]
#[case::w_command("w /dev/stderr", "old\na\nb")]
#[case::upper_w_command("W /dev/stderr", "old\na\nb")]
#[case::subst_w_flag("s/a/X/w /dev/stderr", "old\nX\n")]
fn write_dev_stderr_keeps_log(#[case] script: &str, #[case] expected: &str) {
    let scene = TestScenario::new(util_name!());
    scene.fixtures.write("log", "old\n");
    let log = fs::OpenOptions::new()
        .append(true)
        .open(scene.fixtures.plus("log"))
        .unwrap();

    scene
        .ucmd()
        .args(&["-n", script])
        .pipe_in("a\nb")
        .set_stderr(log)
        .succeeds();

    assert_eq!(scene.fixtures.read("log"), expected);
}

#[test]
fn write_single_file_no_newline() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    let cmd = format!("w {}", temp.path().display());

    new_ucmd!()
        .args(&[cmd.as_str(), "input/no-new-line.txt"])
        .succeeds();

    let mut actual = String::new();
    temp.reopen()?.read_to_string(&mut actual)?;

    assert_eq!(actual, "Hello", "Output did not match expected");

    Ok(())
}

#[test]
fn write_two_files() -> std::io::Result<()> {
    let temp1 = NamedTempFile::new()?;
    let temp2 = NamedTempFile::new()?;
    let cmd = format!(
        "3,12w {}\n1,2w {}",
        temp1.path().display(),
        temp2.path().display()
    );

    new_ucmd!().args(&["-e", &cmd, LINES1]).succeeds();

    let mut actual = String::new();

    temp1.reopen()?.read_to_string(&mut actual)?;
    let expected = fs::read_to_string("tests/fixtures/sed/output/write_two_files_1")?;
    assert_eq!(actual, expected, "Output 1 did not match fixture");

    actual.clear();

    temp2.reopen()?.read_to_string(&mut actual)?;
    let expected = fs::read_to_string("tests/fixtures/sed/output/write_two_files_2")?;
    assert_eq!(actual, expected, "Output 2 did not match fixture");

    Ok(())
}

#[test]
fn write_first_line_newline() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    let cmd = format!("N;W {}", temp.path().display());

    new_ucmd!()
        .args(&["-n", "-e", &cmd])
        .pipe_in("abc\ndef\n")
        .succeeds();

    let mut actual = String::new();
    temp.reopen()?.read_to_string(&mut actual)?;
    assert_eq!(actual, "abc\n");

    Ok(())
}

#[test]
fn write_first_line_no_newline() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    let cmd = format!("W {}", temp.path().display());

    new_ucmd!()
        .args(&["-n", "-e", &cmd])
        .pipe_in("abc")
        .succeeds();

    let mut actual = String::new();
    temp.reopen()?.read_to_string(&mut actual)?;
    assert_eq!(actual, "abc");

    Ok(())
}

#[test]
fn write_first_line_with_w_command_is_non_posix() {
    new_ucmd!()
        .args(&["--posix", "W /tmp/out"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:1: error: invalid command code `W'\n");
}

#[test]
fn read_one_line_reads_successive_lines() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    fs::write(temp.path(), "one\ntwo\n")?;
    let cmd = format!("R {}", temp.path().display());

    // One line of the file is queued per cycle; the third cycle finds EOF.
    new_ucmd!()
        .args(&["-e", &cmd])
        .pipe_in("a\nb\nc\n")
        .succeeds()
        .stdout_is("a\none\nb\ntwo\nc\n");

    Ok(())
}

#[test]
fn read_one_line_missing_file_is_silent() {
    new_ucmd!()
        .args(&["-e", "R /nonexistent/xyzzy-42-does-not-exist"])
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("a\nb\n");
}

#[test]
fn sandbox_rejects_read_one_line_command() {
    new_ucmd!()
        .args(&["--sandbox", "R /tmp/out", LINES1])
        .fails()
        .stderr_contains("command not allowed with --sandbox");
}

#[test]
fn read_one_line_with_r_command_is_non_posix() {
    new_ucmd!()
        .args(&["--posix", "R /tmp/out"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:1: error: invalid command code `R'\n");
}

#[test]
fn read_one_line_appends_even_with_suppressed_autoprint() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    fs::write(temp.path(), "x1\nx2\n")?;
    let cmd = format!("R {}", temp.path().display());

    // `-n` suppresses the pattern space auto-print, but `R` still queues the
    // file's lines to the output stream (like `a`/`r`).
    new_ucmd!()
        .args(&["-n", "-e", &cmd])
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("x1\nx2\n");

    Ok(())
}

#[test]
fn read_one_line_stops_when_file_shorter_than_input() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    fs::write(temp.path(), "only\n")?;
    let cmd = format!("R {}", temp.path().display());

    // The file has one line; later cycles read nothing and emit no extra text.
    new_ucmd!()
        .args(&["-e", &cmd])
        .pipe_in("a\nb\nc\n")
        .succeeds()
        .stdout_is("a\nonly\nb\nc\n");

    Ok(())
}

#[test]
fn read_one_line_preserves_last_line_without_newline() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    // Final line has no trailing newline.
    fs::write(temp.path(), "N1\nN2")?;
    let cmd = format!("R {}", temp.path().display());

    // The unterminated last line is emitted verbatim, with no newline added.
    new_ucmd!()
        .args(&["-e", &cmd])
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("a\nN1\nb\nN2");

    Ok(())
}

#[test]
fn read_one_line_honors_address_and_advances_only_when_run() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    fs::write(temp.path(), "f1\nf2\nf3\n")?;
    let cmd = format!("2R {}", temp.path().display());

    // `R` runs only on the matched cycle, so the cursor advances only then:
    // line 2 pulls the file's first line, other cycles read nothing.
    new_ucmd!()
        .args(&["-e", &cmd])
        .pipe_in("a\nb\nc\n")
        .succeeds()
        .stdout_is("a\nb\nf1\nc\n");

    Ok(())
}

#[test]
fn read_one_line_distinct_files_have_independent_cursors() -> std::io::Result<()> {
    let f1 = NamedTempFile::new()?;
    let f2 = NamedTempFile::new()?;
    fs::write(f1.path(), "f1\nf2\nf3\n")?;
    fs::write(f2.path(), "x1\nx2\n")?;
    let r1 = format!("R {}", f1.path().display());
    let r2 = format!("R {}", f2.path().display());

    // Each `R` reads from its own file and advances its own cursor; the
    // shorter file simply runs out first.
    new_ucmd!()
        .args(&["-e", &r1, "-e", &r2])
        .pipe_in("a\nb\nc\n")
        .succeeds()
        .stdout_is("a\nf1\nx1\nb\nf2\nx2\nc\nf3\n");

    Ok(())
}

#[test]
fn read_one_line_same_file_shares_cursor() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    fs::write(temp.path(), "l1\nl2\n")?;
    let cmd = format!("R {}", temp.path().display());

    // Both `R` commands name the same file, so they share one cursor and read
    // successive lines ("l1" then "l2") rather than each restarting at "l1".
    new_ucmd!()
        .args(&["-e", &cmd, "-e", &cmd])
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("a\nl1\nl2\n");

    Ok(())
}

////////////////////////////////////////////////////////////
// =, l, F commands
#[rstest]
#[case::number_continuous(&["/l2_/=", LINES1, LINES2], "number_continuous")]
#[case::number_separate(&["-s", "/l._8/=", LINES1, LINES2], "number_separate")]
#[case::number_range(&["-e", "10,12=", LINES1], "number_range")]
#[case::number_range_out_of_bounds(&["-e", "47,60=", LINES1], "number_range_out_of_bounds")]
fn line_number_command(#[case] args: &[&str], #[case] expected: &str) {
    check_output(args, expected);
}

#[rstest]
#[case::list_ascii(&["-n", "l 60", "input/ascii"], "list_ascii")]
#[case::list_empty(&["-n", "l 60", "input/empty"], "list_empty")]
// List Unicode input without uutil extensions should generate octal bytes.
#[case::list_unicode_octal(&["l 60", "input/unicode"], "list_unicode_octal")]
fn list_command(#[case] args: &[&str], #[case] expected: &str) {
    check_output(args, expected);
}

#[test]
fn list_default_wrap_width() {
    new_ucmd!()
        .args(&["-n", "l"])
        .pipe_in(format!("{}\n", "a".repeat(70)))
        .succeeds()
        .stdout_is(format!("{}\\\na$\n", "a".repeat(69)));
}

#[rstest]
#[case::cli(&["-l", "5", "l"], "abcd\\\nefgh\\\nij$\n")]
#[case::command(&["-l", "5", "l 7"], "abcdef\\\nghij$\n")]
#[case::cli_zero(&["-l", "0", "l"], "abcdefghij$\n")]
#[case::command_zero(&["-l", "5", "l 0"], "abcdefghij$\n")]
#[case::command_overrides_cli_zero(&["-l", "0", "l 5"], "abcd\\\nefgh\\\nij$\n")]
#[case::one(&["-l", "1", "l"], "\\\na\\\nb\\\nc\\\nd\\\ne\\\nf\\\ng\\\nh\\\ni\\\nj$\n")]
fn list_wrap_width(#[case] args: &[&str], #[case] expected: &str) {
    new_ucmd!()
        .arg("-n")
        .args(args)
        .pipe_in("abcdefghij\n")
        .succeeds()
        .stdout_is(expected);
}

#[rstest]
#[case::unwrapped("l 0", format!("{}$\n", "\\001".repeat(2048)))]
#[case::wrapped("l 4101", format!("{}\\\n{}$\n", "\\001".repeat(1025), "\\001".repeat(1023)))]
fn list_long_line(#[case] script: &str, #[case] expected: String) {
    new_ucmd!()
        .args(&["-n", script])
        .pipe_in(format!("{}\n", "\x01".repeat(2048)))
        .succeeds()
        .stdout_is(expected);
}

#[rstest]
#[case::filename_file(&["-n", r"F", LINES1], "filename_file")]
// Non-ASCII filename
#[case::filename_αρχείο1(&[r"F", "input/αρχείο1"], "filename_αρχείο1")]
fn filename_command(#[case] args: &[&str], #[case] expected: &str) {
    check_output(args, expected);
}

#[test]
fn filename_stdin() {
    new_ucmd!()
        .args(&["-n", "F"])
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("-\n-\n");
}

#[test]
fn filename_non_posix() {
    new_ucmd!()
        .args(&["--posix", "F"])
        .fails()
        .code_is(1)
        .stderr_contains("invalid command code");
}

/// List Unicode input under an explicit UTF-8 locale
/// with uutil extensions enabled.
#[test]
fn list_unicode() {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["--uutil-extensions", "l 60", "input/unicode"])
        .succeeds()
        .stdout_is_fixture_bytes("output/list_unicode");
}

/// List Unicode input without uutil extensions should generate octal bytes,
/// even under an explicit UTF-8 locale.
#[test]
fn list_unicode_octal_env() {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["l 60", "input/unicode"])
        .succeeds()
        .stdout_is_fixture_bytes("output/list_unicode_octal");
}

/// List invalid UTF-8 bytes without decoding in byte mode.
#[test]
fn list_invalid_utf8_byte_locale() {
    new_ucmd!()
        .env("LC_ALL", "C")
        .args(&["-n", "l"])
        .pipe_in(b"\xE9\n".to_vec())
        .succeeds()
        .stdout_is_bytes(b"\\351$\n");
}

/// `l` shows an empty pattern space as `$`, even when the line lacked a
/// newline, as GNU sed does.
#[test]
fn list_empty_line_without_newline() {
    new_ucmd!()
        .args(&["-n", "s/a//;l"])
        .pipe_in("a")
        .succeeds()
        .stdout_is("$\n");
}

/// `l` shows a newline inside the pattern space as `\n`, as GNU sed does,
/// and folds it like any other escape.
#[test]
fn list_embedded_newline() {
    new_ucmd!()
        .args(&["-n", "N;l"])
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("a\\nb$\n");
    new_ucmd!()
        .args(&["-n", "G;l"])
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("a\\n$\n");
    new_ucmd!()
        .args(&["-n", "s/b/\\n/;l"])
        .pipe_in("abc\n")
        .succeeds()
        .stdout_is("a\\nc$\n");
    new_ucmd!()
        .args(&["-n", "N;l 3"])
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("a\\\n\\n\\\nb$\n");
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["--uutil-extensions", "-n", "N;l"])
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("a\\nb$\n");
}

////////////////////////////////////////////////////////////
// In-place editing
#[test]
fn in_place_edit_replace() -> std::io::Result<()> {
    let dir = tempfile::tempdir()?;
    let path = dir.path().join("input");

    std::fs::write(&path, "hello, world\n")?;

    new_ucmd!()
        .args(&["-i", "-e", "s/world/universe/", path.to_str().unwrap()])
        .succeeds();

    let actual = std::fs::read_to_string(&path)?;

    assert_eq!(actual, "hello, universe\n");
    Ok(())
}

#[test]
fn in_place_edit_without_files_is_an_error() {
    new_ucmd!()
        .args(&["-n", "-i", "-e", "p"])
        .pipe_in("a\n")
        .ignore_stdin_write_error()
        .fails()
        .code_is(1)
        .stderr_only("sed: no input files\n");
}

#[cfg(unix)]
#[test]
fn in_place_edit_read_only_file() -> std::io::Result<()> {
    use std::os::unix::fs::PermissionsExt;

    let dir = tempfile::tempdir()?;
    let path = dir.path().join("input");

    std::fs::write(&path, "hello, world\n")?;
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o444))?;

    new_ucmd!()
        .args(&["-i", "s/world/universe/", path.to_str().unwrap()])
        .succeeds();

    assert_eq!(std::fs::read_to_string(&path)?, "hello, universe\n");
    let mode = std::fs::metadata(&path)?.permissions().mode() & 0o7777;
    assert_eq!(mode, 0o444);
    assert_eq!(std::fs::read_dir(dir.path())?.count(), 1);
    Ok(())
}

// `sed -i SCRIPT FILE`: the argument after `-i` is the script, not a suffix.
#[test]
fn in_place_edit_script_after_bare_i() -> std::io::Result<()> {
    let dir = tempfile::tempdir()?;
    let path = dir.path().join("input");

    std::fs::write(&path, "hello, world\n")?;

    new_ucmd!()
        .args(&["-i", "s/world/universe/", path.to_str().unwrap()])
        .succeeds();

    let actual = std::fs::read_to_string(&path)?;
    assert_eq!(actual, "hello, universe\n");
    Ok(())
}

// As in GNU sed, BSD's detached suffix is a script or an input file.
#[rstest]
#[case::empty_suffix(&["-i", "", "-e", "s/world/universe/"], "''")]
#[case::bak_suffix(&["-i", ".bak", "-e", "s/world/universe/"], "'.bak'")]
// The empty argument is the script, and the script is an input file.
#[case::script_as_input(&["-i", "", "s/world/universe/"], "'s/world/universe/'")]
fn in_place_edit_detached_suffix_is_not_suffix(
    #[case] args: &[&str],
    #[case] missing: &str,
) -> std::io::Result<()> {
    let dir = tempfile::tempdir()?;
    let path = dir.path().join("input");
    std::fs::write(&path, "hello, world\n")?;

    new_ucmd!()
        .args(args)
        .arg(&path)
        .fails()
        .stderr_contains(format!("error opening input file {missing}"));
    Ok(())
}

#[test]
fn in_place_edit_backup() -> std::io::Result<()> {
    let dir = tempfile::tempdir()?;
    let path = dir.path().join("input");

    std::fs::write(&path, b"hello, world\n")?;

    new_ucmd!()
        .args(&["-i.bak", "-e", "s/world/universe/", path.to_str().unwrap()])
        .succeeds();

    // Read edited file
    let actual = std::fs::read_to_string(&path)?;
    assert_eq!(actual, "hello, universe\n");

    // Read backup file
    let backup_path = path.with_file_name(format!(
        "{}.bak",
        path.file_name().unwrap().to_string_lossy()
    ));
    let backup = std::fs::read_to_string(&backup_path)?;
    assert_eq!(backup, "hello, world\n");

    Ok(())
}

#[rstest]
#[case::short_attached("-i.bak", "hello, universe\nhello, universe\n")]
#[case::long_with_equals("--in-place=.bak", "hello, universe\nhello, universe\n")]
#[case::combined_with_quiet("-ni.bak", "hello, universe\n")]
fn in_place_edit_backup_forms(#[case] arg: &str, #[case] expected: &str) -> std::io::Result<()> {
    let dir = tempfile::tempdir()?;
    let path = dir.path().join("input");
    std::fs::write(&path, "hello, world\n")?;

    new_ucmd!()
        .args(&[arg, "s/world/universe/p", path.to_str().unwrap()])
        .succeeds();

    assert_eq!(std::fs::read_to_string(&path)?, expected);
    assert_eq!(
        std::fs::read_to_string(dir.path().join("input.bak"))?,
        "hello, world\n"
    );
    Ok(())
}

// As in GNU sed, the value of `-f` is not taken as `-i`.
#[test]
fn script_file_named_like_in_place_option() -> std::io::Result<()> {
    let dir = tempfile::tempdir()?;
    std::fs::write(dir.path().join("-ifoo.sed"), "s/world/universe/\n")?;
    std::fs::write(dir.path().join("input"), "hello, world\n")?;

    new_ucmd!()
        .current_dir(dir.path())
        .args(&["-f", "-ifoo.sed", "input"])
        .succeeds()
        .stdout_is("hello, universe\n");

    assert_eq!(
        std::fs::read_to_string(dir.path().join("input"))?,
        "hello, world\n"
    );
    Ok(())
}

#[cfg(unix)]
#[test]
fn in_place_edit_follow_symlink_edits_target() -> Result<(), Box<dyn std::error::Error>> {
    let temp_dir = assert_fs::TempDir::new()?;
    let target = temp_dir.child("target.txt");
    let link = temp_dir.child("link.txt");

    target.write_str("hello, world\n")?;

    std::os::unix::fs::symlink(target.path(), link.path())?;

    new_ucmd!()
        .args(&[
            "--follow-symlinks",
            "-i",
            "-e",
            "s/world/universe/",
            link.path().to_str().unwrap(),
        ])
        .succeeds();

    let actual = std::fs::read_to_string(target.path())?;
    assert_eq!(actual, "hello, universe\n");

    Ok(())
}

#[cfg(unix)]
#[test]
fn in_place_edit_symlink_replaced_when_not_following() -> Result<(), Box<dyn std::error::Error>> {
    let temp_dir = assert_fs::TempDir::new()?;
    let target = temp_dir.child("target.txt");
    let link = temp_dir.child("link.txt");

    target.write_str("hello, world\n")?;

    std::os::unix::fs::symlink(target.path(), link.path())?;

    // Run command without --follow-symlinks
    new_ucmd!()
        .args(&[
            "-i",
            "-e",
            "s/world/universe/",
            link.path().to_str().unwrap(),
        ])
        .succeeds();

    // The original target should be untouched
    let original = std::fs::read_to_string(target.path())?;
    assert_eq!(original, "hello, world\n");

    // The symlink path should now contain the edited content
    let edited = std::fs::read_to_string(link.path())?;
    assert_eq!(edited, "hello, universe\n");

    Ok(())
}

#[cfg(unix)]
#[test]
fn in_place_edit_follow_symlink_with_backup() -> Result<(), Box<dyn std::error::Error>> {
    let temp_dir = assert_fs::TempDir::new()?;
    let target = temp_dir.child("target.txt");
    let link = temp_dir.child("link.txt");

    target.write_str("hello, world\n")?;

    std::os::unix::fs::symlink(target.path(), link.path())?;

    new_ucmd!()
        .args(&[
            "--follow-symlinks",
            "-i.bak",
            "-e",
            "s/world/universe/",
            link.path().to_str().unwrap(),
        ])
        .succeeds();

    // Verify target was modified
    let edited = std::fs::read_to_string(target.path())?;
    assert_eq!(edited, "hello, universe\n");

    // Backup file is created alongside the target
    let backup_path = target.path().with_file_name(format!(
        "{}.bak",
        target.file_name().unwrap().to_string_lossy()
    ));
    let backup = std::fs::read_to_string(&backup_path)?;
    assert_eq!(backup, "hello, world\n");

    Ok(())
}

#[cfg(unix)]
#[test]
fn in_place_edit_symlink_replaced_with_backup() -> Result<(), Box<dyn std::error::Error>> {
    let temp_dir = assert_fs::TempDir::new()?;
    let target = temp_dir.child("target.txt");
    let link = temp_dir.child("link.txt");

    target.write_str("hello, world\n")?;

    std::os::unix::fs::symlink(target.path(), link.path())?;

    new_ucmd!()
        .args(&[
            "-i.bak",
            "-e",
            "s/world/universe/",
            link.path().to_str().unwrap(),
        ])
        .succeeds();

    // Target should remain untouched
    let unchanged = std::fs::read_to_string(target.path())?;
    assert_eq!(unchanged, "hello, world\n");

    // Symlink path should now contain the updated content
    let edited = std::fs::read_to_string(link.path())?;
    assert_eq!(edited, "hello, universe\n");

    // Backup of the symlink file (not the target) should exist
    let backup_path = link.path().with_file_name(format!(
        "{}.bak",
        link.file_name().unwrap().to_string_lossy()
    ));
    let backup = std::fs::read_to_string(&backup_path)?;
    assert_eq!(backup, "hello, world\n");

    Ok(())
}

// -i implies -s: each file is edited as a separate stream.

/// Create two input files in a fresh temporary directory.
/// The returned directory must be kept alive for the paths to stay valid.
fn two_inputs(
    first: &str,
    second: &str,
) -> std::io::Result<(tempfile::TempDir, std::path::PathBuf, std::path::PathBuf)> {
    let dir = tempfile::tempdir()?;
    let path1 = dir.path().join("input1");
    let path2 = dir.path().join("input2");
    std::fs::write(&path1, first)?;
    std::fs::write(&path2, second)?;
    Ok((dir, path1, path2))
}

const SEPARATE_FIRST: &str = "a1\na2\na3\n";
const SEPARATE_SECOND: &str = "b1\nb2\nb3\n";

// Arguments, the two inputs, and the two expected results.
#[rstest]
// $ is the last line of each file, and line numbers restart.
#[case::last_line(&["-i", "-e", "$d"], SEPARATE_FIRST, SEPARATE_SECOND, "a1\na2\n", "b1\nb2\n")]
#[case::first_line(&["-i", "-e", "1d"], SEPARATE_FIRST, SEPARATE_SECOND, "a2\na3\n", "b2\nb3\n")]
#[case::line_numbers(
    &["-i", "-e", "="],
    SEPARATE_FIRST,
    SEPARATE_SECOND,
    "1\na1\n2\na2\n3\na3\n",
    "1\nb1\n2\nb2\n3\nb3\n"
)]
// A range left open at the end of a file does not continue into the next.
#[case::open_range(
    &["-i", "-e", "/a3/,/b2/d"],
    SEPARATE_FIRST,
    SEPARATE_SECOND,
    "a1\na2\n",
    SEPARATE_SECOND
)]
// N does not join the last line of one file with the first of the next.
#[case::append_next(
    &["-i", "-e", r"N;s/\n/+/"],
    SEPARATE_FIRST,
    SEPARATE_SECOND,
    "a1+a2\na3\n",
    "b1+b2\nb3\n"
)]
// n on the last line of a file does not read the first line of the next.
#[case::next(
    &["-i", "-e", "n;s/^/X/"],
    SEPARATE_FIRST,
    SEPARATE_SECOND,
    "a1\nXa2\na3\n",
    "b1\nXb2\nb3\n"
)]
// Lines collected in the hold space stay in their own file.
#[case::hold_space(
    &["-i", "-e", r"H;$!d;x;s/\n/,/g"],
    SEPARATE_FIRST,
    SEPARATE_SECOND,
    ",a1,a2,a3\n",
    ",b1,b2,b3\n"
)]
// Q on the last line of the first file: the second one is never opened.
#[case::quit_silently(&["-i", "-e", "$Q"], SEPARATE_FIRST, SEPARATE_SECOND, "a1\na2\n", SEPARATE_SECOND)]
// q still quits for good, leaving the second file alone.
#[case::quit(&["-i", "-e", "2q"], SEPARATE_FIRST, SEPARATE_SECOND, "a1\na2\n", SEPARATE_SECOND)]
// With -n the pending N is dropped rather than carried into the next file.
#[case::quiet_append_next(
    &["-n", "-i", "-e", r"N;s/\n/+/;p"],
    SEPARATE_FIRST,
    SEPARATE_SECOND,
    "a1+a2\n",
    "b1+b2\n"
)]
#[case::quiet_append_next_single_line(&["-n", "-i", "-e", "N;p"], "a1\n", SEPARATE_SECOND, "", "b1\nb2\n")]
fn in_place_edit_separate(
    #[case] args: &[&str],
    #[case] first: &str,
    #[case] second: &str,
    #[case] expected1: &str,
    #[case] expected2: &str,
) -> std::io::Result<()> {
    let (_dir, path1, path2) = two_inputs(first, second)?;
    let mut argv = args.to_vec();
    argv.push(path1.to_str().unwrap());
    argv.push(path2.to_str().unwrap());

    new_ucmd!().args(&argv).succeeds();

    assert_eq!(std::fs::read_to_string(&path1)?, expected1, "first file");
    assert_eq!(std::fs::read_to_string(&path2)?, expected2, "second file");
    Ok(())
}

#[test]
fn in_place_edit_separate_backup() -> std::io::Result<()> {
    let (dir, path1, path2) = two_inputs("a1\na2\na3\n", "b1\nb2\nb3\n")?;

    new_ucmd!()
        .args(&[
            "-i.bak",
            "-e",
            "$d",
            path1.to_str().unwrap(),
            path2.to_str().unwrap(),
        ])
        .succeeds();

    assert_eq!(std::fs::read_to_string(&path1)?, "a1\na2\n");
    assert_eq!(std::fs::read_to_string(&path2)?, "b1\nb2\n");
    assert_eq!(
        std::fs::read_to_string(dir.path().join("input1.bak"))?,
        "a1\na2\na3\n"
    );
    assert_eq!(
        std::fs::read_to_string(dir.path().join("input2.bak"))?,
        "b1\nb2\nb3\n"
    );
    Ok(())
}

#[test]
fn join_lines_quiet_separate() -> std::io::Result<()> {
    let (_dir, path1, path2) = two_inputs("a1\na2\na3\n", "b1\nb2\nb3\n")?;

    // The same pending N, with -s instead of -i, writing to standard output.
    new_ucmd!()
        .args(&[
            "-n",
            "-s",
            "-e",
            r"N;s/\n/+/;p",
            path1.to_str().unwrap(),
            path2.to_str().unwrap(),
        ])
        .succeeds()
        .stdout_is("a1+a2\nb1+b2\n");
    Ok(())
}

////////////////////////////////////////////////////////////
// Large complex scripts

#[rstest]
// Math expression evaluation
#[case::math1(&["-f", "script/math.sed", "input/expression1"], "math1")]
// Calculate π (scaled) to several decimal places
#[case::pi(&["-f", "script/math.sed", "input/pi"], "pi")]
fn large_scripts(#[case] args: &[&str], #[case] expected: &str) {
    check_output(args, expected);
}

/// Solve the Towers of Hanoi puzzle under an explicit UTF-8 locale.
#[test]
fn hanoi() {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-f", "script/hanoi.sed", "input/hanoi"])
        .succeeds()
        .stdout_is_fixture_bytes("output/hanoi");
}

////////////////////////////////////////////////////////////
// Long-running scripts
// Test with cargo test -- --ignored

// Check the output of Bach's prelude in C major from WTC book I.
// Run with cargo test test_bach_prelude_matches -- --ignored.
#[test]
#[ignore] // Slow; produces 5.8 MB of raw audio.
fn test_bach_prelude_matches() {
    let res = new_ucmd!()
        .args(&["-E", "-f", "script/bach.sed"])
        .pipe_in("\n")
        .succeeds();

    // Compare SHA-256 output against GNU sed output.
    let mut hasher = Sha256::new();
    hasher.update(res.stdout());
    let digest = hasher.finalize();

    let got = hex::encode(digest);
    assert_eq!(
        got,
        "c4e50d6791a60692745e958dc48d43a40bccea2ce5cea31b7125a40604cc3219"
    );
}

// Draw the Mandelbrot set.
#[ignore] // Slow; takes > 15" on an i7 CPU
#[test]
fn test_mandelbrod() {
    new_ucmd!()
        .args(&["-En", "-f", "script/mandelbrot.sed", "input/newline"])
        .succeeds()
        .stdout_is_fixture("output/mandelbrot");
}

////////////////////////////////////////////////////////////
// Error handling
#[test]
fn test_invalid_backreference() {
    new_ucmd!()
        .args(&["-n", "-e", r"s/./X/;s//\1/", LINES1])
        .fails()
        .code_is(2)
        .stderr_is("sed: <script argument 1>:1:8: error: invalid reference \\1 on command's RHS\n");
}

#[test]
fn test_duplicate_label() {
    new_ucmd!()
        .args(&[":foo;:foo"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:6: error: duplicate label `foo'\n");
}

#[test]
fn test_undefined_label() {
    new_ucmd!()
        .args(&["b foo"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:1: error: undefined label `foo'\n");
}

#[test]
fn test_unmatched_brace_points_at_the_open_block() {
    // As in GNU sed, the location is that of the command that opened the
    // block left open.
    new_ucmd!()
        .args(&["-e", "p", "-e", "{", "-e", "p"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 2>:1:1: error: unmatched `{'\n");
}

#[test]
fn test_unmatched_brace_points_at_the_innermost_block() {
    // It is reported before an undefined label, as GNU sed does.
    new_ucmd!()
        .args(&["-e", "p;1{", "-e", "2{", "-e", "b nowhere"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 2>:1:1: error: unmatched `{'\n");
}

// The second block of the first expression opens with its address.
#[rstest]
#[case::line_address("1{;2{", 4)]
#[case::negated_last_line_address("$!{;/re/{", 5)]
fn test_unmatched_brace_points_at_the_address_of_the_block(
    #[case] script: &str,
    #[case] column: usize,
) {
    new_ucmd!()
        .args(&["-e", script, "-e", "p"])
        .fails()
        .code_is(1)
        .stderr_is(format!(
            "sed: <script argument 1>:1:{column}: error: unmatched `{{'\n"
        ));
}

#[test]
fn test_incomplete_test_command_posix() {
    new_ucmd!()
        .args(&["--posix", "i\\"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:3: error: incomplete command\n");
}

#[test]
fn test_error_at_end_of_script_keeps_its_position() {
    // The script is exhausted when the error is found: report its last line,
    // as GNU sed does ("-e expression #1").
    new_ucmd!()
        .args(&["s/a/b\\"])
        .fails()
        .code_is(1)
        .stderr_is(
            "sed: <script argument 1>:1:7: error: unterminated substitute replacement (unexpected EOF)\n",
        );
}

#[test]
fn test_error_at_end_of_script_file_keeps_its_position() {
    // The replacement on the last line of a script file runs past its end:
    // report that file and line.
    let mut script = NamedTempFile::new().expect("create temporary sed script");
    script
        .write_all(b"p\n$!d\ns/one/two\\")
        .expect("write temporary sed script");
    let script_path = script.path().to_str().expect("temporary path is UTF-8");

    new_ucmd!()
        .args(&["-f", script_path])
        .fails()
        .code_is(1)
        .stderr_is(format!(
            "sed: {script_path}:3:11: error: unterminated substitute replacement (unexpected EOF)\n"
        ));
}

#[rstest]
fn test_empty_text_commands_fail(#[values("a", "c", "i")] command: &str) {
    new_ucmd!()
        .args(&["-e", command])
        .fails()
        .code_is(1)
        .stderr_contains(format!("command `{command}' expects \\ followed by text"));
}

#[test]
fn test_addr0_non_posix() {
    new_ucmd!()
        .args(&["--posix", "0,/foo/p"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:2: error: address 0 is invalid in POSIX mode\n");
}

#[test]
fn test_addr0_second_required() {
    new_ucmd!()
        .args(&["0p"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:2: error: address 0 can only be used with ~step, a second regular expression, or a read command\n");
}

#[test]
fn test_addr0_second_re_only() {
    new_ucmd!()
        .args(&["0,4p"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:4: error: address 0 can only be used with ~step, a second regular expression, or a read command\n");
}

#[test]
fn test_step_match_non_posix() {
    new_ucmd!()
        .args(&["--posix", "3~2p"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:3: error: ~step is invalid in POSIX mode\n");
}

#[test]
fn test_step_end_non_posix() {
    new_ucmd!()
        .args(&["--posix", "3,~2p"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:4: error: ~step is invalid in POSIX mode\n");
}

// `N~` and `N,~` select line N alone, like a step of 0.
#[rstest]
fn test_step_without_number_is_zero(#[values("3~=", "3,~=", "3,~0=")] script: &str) {
    new_ucmd!()
        .args(&["-n", script])
        .pipe_in("q\nr\ns\nt\n")
        .succeeds()
        .stdout_is("3\n");
}

#[test]
fn test_step_match_starts_range() {
    // `first~step,addr2` starts the range on every line first~step selects.
    let input = "1\n2\n3\n4\n5\n6\n7\n8\n9\n10\n11\n12\n";
    for (script, expected) in [
        ("1~3,+1p", "1\n2\n4\n5\n7\n8\n10\n11\n"),
        ("1~3,5p", "1\n2\n3\n4\n5\n7\n10\n"),
        ("0~4,~3p", "4\n5\n6\n8\n9\n12\n"),
        ("2~3,/7/p", "2\n3\n4\n5\n6\n7\n8\n9\n10\n11\n12\n"),
        ("1~0,3p", "1\n2\n3\n"),
        ("3~2,1p", "3\n5\n7\n9\n11\n"),
        ("1d;1~0,3p", "2\n3\n"),
    ] {
        new_ucmd!()
            .args(&["-n", script])
            .pipe_in(input)
            .succeeds()
            .stdout_is(expected);
    }
    // Unlike `0,/x/`, `0~3,/x/` starts on line 3, so a match on line 1
    // does not end it.
    new_ucmd!()
        .args(&["-n", "0~3,/x/p"])
        .pipe_in("x\n2\n3\n4\nx\n6\n7\n")
        .succeeds()
        .stdout_is("3\n4\nx\n6\n7\n");
}

#[test]
fn test_step_match_zero_zero_range_start() {
    new_ucmd!()
        .args(&["-n", "0~0,3p"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:4: error: address 0 can only be used with ~step, a second regular expression, or a read command\n");
}

#[test]
fn test_step_match_zero_closes_range() {
    // `3~0` selects line 3 alone, so `c` prints its text there.
    new_ucmd!()
        .args(&["3~0c\\X"])
        .pipe_in("1\n2\n3\n4\n5\n")
        .succeeds()
        .stdout_is("1\n2\nX\n4\n5\n");
}

// The line right after a range can start the next one.
#[rstest]
#[case::relative_end("/a/,+1p", "a1\nb1\na2\nb2\na3\n")]
#[case::line_end("/a/,2p", "a1\nb1\na2\na3\n")]
fn test_range_restarts_right_after_it_ends(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!()
        .args(&["-n", script])
        .pipe_in("a1\nb1\na2\nb2\na3\n")
        .succeeds()
        .stdout_is(expected);
}

// The inner range is first evaluated on line 3, after its start line.
#[rstest]
#[case::end_after_start("3,6{ 1,4p }", "3\n4\n")]
#[case::start_on_first_line("3,6{ 3,4p }", "3\n4\n")]
#[case::end_on_first_line("3,6{ 1,3p }", "3\n")]
#[case::end_already_passed("3,6{ 1,2p }", "")]
#[case::step_end("3,6{ 1,~4p }", "3\n4\n")]
#[case::relative_end("3,6{ 1,+1p }", "3\n4\n")]
#[case::regex_end("3,6{ 1,/5/p }", "3\n4\n5\n")]
#[case::last_line_end("3,6{ 1,$p }", "3\n4\n5\n6\n")]
#[case::negated("3,6{ 1,2!p }", "3\n4\n5\n6\n")]
fn test_range_numeric_start_already_passed(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!()
        .args(&["-n", script])
        .pipe_in("1\n2\n3\n4\n5\n6\n7\n")
        .succeeds()
        .stdout_is(expected);
}

#[rstest]
#[case::end_line_deleted("3d;2,~3p", "2\n4\n")]
#[case::end_lines_deleted("3,4d;2,~3p", "2\n5\n")]
#[case::start_on_multiple("3,~3p", "3\n4\n5\n6\n")]
fn test_step_end_range_with_skipped_end(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!()
        .args(&["-n", script])
        .pipe_in("1\n2\n3\n4\n5\n6\n7\n8\n9\n10\n11\n12\n")
        .succeeds()
        .stdout_is(expected);
}

// Once the range has ended, it does not start again.
#[rstest]
#[case::regex_end_in_block("/[2468]/{ 1,/[48]/p }", "2\n4\n")]
#[case::any_regex_end_in_block("/[3579]/{ 2,/./p }", "3\n5\n")]
#[case::regex_end("1,/3/p", "1\n2\n3\n")]
#[case::zero_start("0,/2/p", "1\n2\n")]
#[case::zero_start_in_block("/[3-9]/{ 0,/5/p }", "3\n4\n5\n")]
fn test_range_numeric_start_passed_starts_once(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!()
        .args(&["-n", script])
        .pipe_in("1\n2\n3\n4\n5\n6\n7\n8\n9\n")
        .succeeds()
        .stdout_is(expected);
}

#[test]
fn test_range_numeric_start_passed_separate_files() -> std::io::Result<()> {
    // With -s the "started once" state is reset, so the range starts again in the second file.
    let input = "1\n2\n3\n4\n5\n6\n7\n";
    let (_dir, path1, path2) = two_inputs(input, input)?;

    new_ucmd!()
        .args(&[
            "-n",
            "-s",
            "3,6{ 1,4p }",
            path1.to_str().unwrap(),
            path2.to_str().unwrap(),
        ])
        .succeeds()
        .stdout_is("3\n4\n3\n4\n");
    Ok(())
}

#[test]
fn test_range_numeric_start_skipped_by_d() {
    new_ucmd!()
        .args(&["-e", "1,3d", "-e", "2,5s/$/!/"])
        .pipe_in("a\nb\nc\nd\ne\nf\n")
        .succeeds()
        .stdout_is("d!\ne!\nf\n");
}

#[rstest]
#[case::step_match("1~/x/p", 6)]
#[case::step_end("1,~/x/p", 7)]
fn test_step_non_numeric(#[case] script: &str, #[case] column: usize) {
    new_ucmd!()
        .args(&[script])
        .fails()
        .code_is(1)
        .stderr_is(format!(
            "sed: <script argument 1>:1:{column}: error: ~step can only be specified through numeric values\n"
        ));
}

#[test]
fn test_step_without_number_at_end_of_line() {
    new_ucmd!()
        .args(&["7~"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:3: error: command expected\n");
}

#[rstest]
fn test_addr0_step_zero(#[values("0~0p", "0~p")] script: &str) {
    new_ucmd!()
        .args(&[script])
        .fails()
        .code_is(1)
        .stderr_contains("address 0 can only be used with ~step");
}

#[rstest]
#[case::end_of_script("5,", 3)]
#[case::command("5,=", 3)]
#[case::space_then_command("5, x", 4)]
fn test_comma_without_second_address(#[case] script: &str, #[case] column: usize) {
    new_ucmd!()
        .args(&[script])
        .fails()
        .code_is(1)
        .stderr_is(format!(
            "sed: <script argument 1>:1:{column}: error: unexpected `,'\n"
        ));
}

#[rstest]
#[case::bare_s("s", 2, 's')]
#[case::s_with_address("1s", 3, 's')]
#[case::s_after_command("p;s", 4, 's')]
#[case::bare_y("y", 2, 'y')]
#[case::y_in_block("{y", 3, 'y')]
fn test_unterminated_s_or_y_command(
    #[case] script: &str,
    #[case] column: usize,
    #[case] command: char,
) {
    new_ucmd!()
        .args(&[script])
        .fails()
        .code_is(1)
        .stderr_is(format!(
            "sed: <script argument 1>:1:{column}: error: unterminated `{command}' command\n"
        ));
}

// The following test diverse ways in which regexes are matched.
// Search for 'regex\.' to find them in the code.
#[rstest]
#[case::is_match(
    r"/(\.+)+\1b$/p",
    "sed: <script argument 1>:1:1: 'input/dots-4k.txt':1 error: Error executing regex: Max limit for backtracking count exceeded\n"
)]
#[case::find(
    r"p;s/(\.+)+\1b$/X/",
    "sed: <script argument 1>:1:3: 'input/dots-4k.txt':1 error: Error executing regex: Max limit for backtracking count exceeded\n"
)]
#[case::captures(
    r"p;s/(\.+)+\1b$/\1/",
    "sed: <script argument 1>:1:3: 'input/dots-4k.txt':1 error: Error executing regex: Max limit for backtracking count exceeded\n"
)]
#[case::captures_iter(
    r"p;s/(\.+)+\1b$/\1/3",
    "sed: <script argument 1>:1:3: 'input/dots-4k.txt':1 error: error retrieving RE captures: Error executing regex: Max limit for backtracking count exceeded\n"
)]
fn test_fancy_regex_error(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-E", script, "input/dots-4k.txt"])
        .fails()
        .code_is(2)
        .stderr_is(expected);
}

#[test]
fn test_write_file_failure() {
    new_ucmd!()
        .args(&["w /xyzzy/xyzy", LINES1])
        .fails()
        .code_is(4)
        .stderr_contains("sed: <script argument 1>:1:1: error: creating file '/xyzzy/xyzy':");
}

#[test]
fn test_substitute_write_file_failure() {
    new_ucmd!()
        .args(&["s/a/b/w /xyzzy/xyzy", LINES1])
        .fails()
        .code_is(4)
        .stderr_contains("error: creating file '/xyzzy/xyzy':");
}

// A short output stays buffered, so the error only shows when flushing on exit.
#[cfg(target_os = "linux")]
#[test]
fn test_write_file_flush_error() {
    new_ucmd!()
        .args(&["-n", "w /dev/full", LINES1])
        .fails()
        .code_is(4)
        .stderr_contains("error: writing to file '/dev/full':");
}

// An output larger than the buffer fails while the script is still running.
#[cfg(target_os = "linux")]
#[test]
fn test_write_file_write_error() {
    let (at, mut ucmd) = uutests::at_and_ucmd!();
    at.write("large", &"line\n".repeat(10_000));
    ucmd.args(&["-n", "w /dev/full", "large"])
        .fails()
        .code_is(4)
        .stderr_contains("error: writing to file '/dev/full':");
}

#[test]
fn test_missing_substitute_re() {
    new_ucmd!()
        .args(&["l;s//foo/", LINES1])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:3: error: no previous regular expression\n");
}

#[test]
fn test_missing_address_re() {
    new_ucmd!()
        .args(&["l\np;//s/foo/bar/", LINES1])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:2:3: error: no previous regular expression\n");
}

#[test]
fn test_missing_negated_address_re() {
    new_ucmd!()
        .args(&["//!d"])
        .pipe_in("e\nf\n")
        .fails()
        .code_is(1)
        .no_stdout()
        .stderr_contains("no previous regular expression");
}

////////////////////////////////////////////////////////////
// issue #143: p with no trailing newline
#[test]
fn test_print_command_adds_newline() {
    new_ucmd!()
        .args(&["-e", "p"])
        .pipe_in("foo")
        .succeeds()
        .stdout_is("foo\nfoo");
}

#[test]
fn test_print_command_multiline_no_newline() {
    new_ucmd!()
        .args(&["-e", "p"])
        .pipe_in("a\nfoo")
        .succeeds()
        .stdout_is("a\na\nfoo\nfoo");
}

// -n p must not add a trailing newline when input has none
#[test]
fn test_print_command_silent_no_newline() {
    new_ucmd!()
        .args(&["-n", "p"])
        .pipe_in("foo")
        .succeeds()
        .stdout_is("foo");
}

// sanity: normal newline-terminated input is unaffected
#[test]
fn test_print_command_with_newline() {
    new_ucmd!()
        .args(&["-e", "p"])
        .pipe_in("foo\n")
        .succeeds()
        .stdout_is("foo\nfoo\n");
}

// issue #254: 2x missing newline
#[test]
fn test_exchange_command_adds_newline() {
    new_ucmd!()
        .args(&["2x"])
        .pipe_in("a\nb\nc\n")
        .succeeds()
        .stdout_is("a\n\nc\n");
}

// issue #306: 1x with no-newline input should output an empty line
#[test]
fn test_exchange_no_newline_outputs_empty_line() {
    new_ucmd!()
        .args(&["1x"])
        .pipe_in("abc")
        .succeeds()
        .stdout_is("\n");
}

// q with no newline input must not drop the trailing newline
#[test]
fn test_quit_no_newline() {
    new_ucmd!()
        .args(&["q"])
        .pipe_in("foo")
        .succeeds()
        .stdout_is("foo\n");
}

/// `Q` discards text queued by `a`, `r` and `R`, as GNU sed does.
#[test]
fn test_quit_silently_discards_appended_text() -> std::io::Result<()> {
    new_ucmd!()
        .args(&["-e", "a A", "-e", "Q"])
        .pipe_in("x\n")
        .succeeds()
        .stdout_is("");

    let dir = tempfile::tempdir()?;
    let (one, two, text) = (
        dir.path().join("1"),
        dir.path().join("2"),
        dir.path().join("text"),
    );
    fs::write(&one, "a")?;
    fs::write(&two, "b\n")?;
    fs::write(&text, "X\n")?;
    new_ucmd!()
        .args(&["-e", &format!("R {}", text.display()), "-e", "Q"])
        .pipe_in("x\n")
        .succeeds()
        .stdout_is("");
    new_ucmd!()
        .args(&["-e", &format!("2r {}", text.display()), "-e", "2Q"])
        .arg(&one)
        .arg(&two)
        .succeeds()
        .stdout_is("a");
    Ok(())
}

/// `Q` does not write a newline that the last line lacks, as GNU sed does.
#[test]
fn test_quit_silently_keeps_missing_newline() {
    new_ucmd!()
        .arg("p;Q")
        .pipe_in("a")
        .succeeds()
        .stdout_is("a");
}

#[test]
fn test_quit_after_print_adds_missing_newline() {
    new_ucmd!()
        .arg("p;q")
        .pipe_in("a")
        .succeeds()
        .stdout_is("a\na\n");
}

#[test]
fn test_quit_after_print_silent_adds_missing_newline() {
    new_ucmd!()
        .args(&["-n", "p;q"])
        .pipe_in("a")
        .succeeds()
        .stdout_is("a\n");
}

// P with single line no newline input
#[test]
fn test_print_first_line_no_newline() {
    new_ucmd!()
        .args(&["-n", "P"])
        .pipe_in("foo")
        .succeeds()
        .stdout_is("foo");
}

#[rstest]
#[case::newer_minor(
    "v4.10",
    "sed: <script argument 1>:1:6: error: expected newer version of sed\n"
)]
#[case::non_numeric_minor(
    "v4.a",
    "sed: <script argument 1>:1:5: error: invalid version of sed\n"
)]
// v999.0.0
#[case::newer_major(
    "v999",
    "sed: <script argument 1>:1:5: error: invalid version of sed\n"
)]
fn test_invalid_version(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!().arg(script).fails().stderr_is(expected);
}

// A lone major version means v4.0.0, and a bare v defaults to v4.9.0.
#[rstest]
fn test_valid_version(#[values("v4.9", "v4", "v")] script: &str) {
    new_ucmd!().arg(script).succeeds();
}

//--posix should reject GNU substitute flags i/I https://github.com/uutils/sed/issues/401
#[test]
fn test_posix_reject_flags() {
    new_ucmd!()
        .args(&["--posix", "s/a/b/i"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:7: error: unknown option to 's'\n");

    new_ucmd!()
        .args(&["--posix", "s/a/b/m"])
        .fails()
        .code_is(1)
        .stderr_is("sed: <script argument 1>:1:7: error: unknown option to 's'\n");
}

/// `r` first writes a newline that the line lacks, even when the file is
/// missing, and then copies the file unchanged, as GNU sed does.
#[test]
fn test_read_file_after_line_without_newline() -> std::io::Result<()> {
    let dir = tempfile::tempdir()?;
    let (one, two, text) = (
        dir.path().join("1"),
        dir.path().join("2"),
        dir.path().join("text"),
    );
    fs::write(&one, "a")?;
    fs::write(&two, "b\n")?;
    fs::write(&text, "X\nY")?;
    new_ucmd!()
        .arg(format!("1r {}", text.display()))
        .arg(&one)
        .arg(&two)
        .succeeds()
        .stdout_is("a\nX\nYb\n");

    let missing = dir.path().join("missing");
    new_ucmd!()
        .arg(format!("r {}", missing.display()))
        .pipe_in("x")
        .succeeds()
        .stdout_is("x\n");
    // `n` reads the next line without starting a new cycle, so `r` is not
    // applied to it.
    new_ucmd!()
        .args(&["-e", &format!("r {}", missing.display()), "-e", "n"])
        .pipe_in("x\ny")
        .succeeds()
        .stdout_is("x\ny");

    // Text queued by `R` that lacks a newline is not ended before `r`.
    let unterminated = dir.path().join("unterminated");
    fs::write(&unterminated, "R")?;
    new_ucmd!()
        .args(&["-e", &format!("R {}", unterminated.display())])
        .args(&["-e", &format!("r {}", text.display())])
        .pipe_in("x\ny\n")
        .succeeds()
        .stdout_is("x\nRX\nYy\nX\nY");
    new_ucmd!()
        .args(&["-n", "-e", &format!("R {}", unterminated.display())])
        .args(&["-e", &format!("r {}", text.display())])
        .pipe_in("x\ny\n")
        .succeeds()
        .stdout_is("RX\nYX\nY");
    Ok(())
}

/// `R` copies a line lacking a newline unchanged, as GNU sed does.
#[test]
fn test_read_one_line_without_newline_is_copied_unchanged() -> std::io::Result<()> {
    let temp = NamedTempFile::new()?;
    fs::write(temp.path(), "x")?;
    new_ucmd!()
        .arg(format!("R {}", temp.path().display()))
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("a\nxb\n");
    Ok(())
}

/// The output of the `e` command is copied unchanged, as GNU sed does.
#[cfg(unix)]
#[test]
fn test_execute_command_output_is_copied_unchanged() {
    new_ucmd!()
        .arg("1e printf hi")
        .pipe_in("a\nb\n")
        .succeeds()
        .stdout_is("hia\nb\n");
    // A line that lacks its newline is ended before the output, even when
    // there is none.
    new_ucmd!()
        .args(&["-n", "p;e true"])
        .pipe_in("a")
        .succeeds()
        .stdout_is("a\n");
}

/// Like GNU sed, blanks may come between `y` and a following `;`, `}` or comment.
#[test]
fn test_blanks_after_y_command() {
    new_ucmd!()
        .args(&["-n", "y/f/F/ # comment\np"])
        .pipe_in("foo\n")
        .succeeds()
        .stdout_is("Foo\n");
    new_ucmd!()
        .args(&["-n", "y/o/0/ ;p"])
        .pipe_in("foo\n")
        .succeeds()
        .stdout_is("f00\n");
    new_ucmd!()
        .args(&["-n", "{y/o/0/ };p"])
        .pipe_in("foo\n")
        .succeeds()
        .stdout_is("f00\n");
}

/// Like GNU sed, `addr1,+N` allows blanks after the `+` and reads a missing
/// `N` as 0.
#[rstest]
#[case::space("2,+ 1d", "1\n4\n")]
#[case::tab("2,+\t1d", "1\n4\n")]
#[case::missing_number("2,+d", "1\n3\n4\n")]
#[case::no_blank("2,+1d", "1\n4\n")]
fn test_relative_range_blank_or_missing_number(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!()
        .arg(script)
        .pipe_in("1\n2\n3\n4\n")
        .succeeds()
        .stdout_is(expected);
}

#[rstest]
#[case::after_substitute("s/a/A/#comment", "A\n")]
#[case::after_substitute_flag("s/a/A/g#comment", "A\n")]
#[case::after_substitute_and_space("s/a/A/ #comment", "A\n")]
#[case::after_transliterate("y/a/A/#c", "A\n")]
#[case::after_print("p#comment", "a\na\n")]
#[case::after_block("{p}#comment", "a\na\n")]
#[case::substitute_in_block("{s/a/A/}", "A\n")]
fn test_hash_comment_after_command(#[case] script: &str, #[case] expected: &str) {
    new_ucmd!()
        .args(&[script])
        .pipe_in("a\n")
        .succeeds()
        .stdout_is(expected);
}

#[test]
fn test_substitute_w_flag_keeps_hash_filename() {
    let scene = TestScenario::new(util_name!());
    scene
        .ucmd()
        .args(&["s/a/A/w#c"])
        .pipe_in("a\n")
        .succeeds()
        .stdout_is("A\n");
    assert_eq!(scene.fixtures.read("#c"), "A\n");
}

// A range whose numeric start and end are the same line is selected
// only once, even when a backward branch re-runs the command on it.
#[rstest]
fn test_numeric_range_not_restarted_by_branch(
    #[values(
        ":a;2,+0{s/x/y/;ta}",
        ":a;2,2{s/x/y/;ta}",
        ":a;2,0{s/x/y/;ta}",
        ":a;2,~0{s/x/y/;ta}",
        ":a;2,1{s/x/y/;ta}",
        ":a;2,${s/x/y/;ta}"
    )]
    script: &str,
) {
    new_ucmd!()
        .arg(script)
        .pipe_in("a\nxxx\n")
        .succeeds()
        .stdout_is("a\nyxx\n");
}

#[test]
fn test_numeric_range_regex_end_not_restarted_by_branch() {
    // Closed on line 2 by the regex, the range must not start again there
    // (or on line 3).
    new_ucmd!()
        .arg(":a;2,/x/{s/x/y/;ta}")
        .pipe_in("a\nxxx\nxx\n")
        .succeeds()
        .stdout_is("a\nyyx\nxx\n");
}

#[test]
fn test_numeric_range_branch_terminates() {
    new_ucmd!()
        .arg(":y;2,+0by")
        .pipe_in("1\n2\n3\n")
        .timeout(std::time::Duration::from_secs(5))
        .succeeds()
        .stdout_is("1\n2\n3\n");
}

#[test]
fn test_numeric_range_not_restarted_by_d_restart() {
    new_ucmd!()
        .arg("2,+0{N;D}")
        .pipe_in("a\nb\nc\nd\n")
        .succeeds()
        .stdout_is("a\nc\nd\n");
}

#[test]
fn test_posix_n_on_last_line_quits_without_printing() {
    // GNU prints the pattern space when N finds no next line; POSIX doesn't.
    new_ucmd!()
        .arg("N;s/\\n/,/")
        .pipe_in("a\nb\nc\n")
        .succeeds()
        .stdout_is("a,b\nc\n");
    new_ucmd!()
        .args(&["--posix", "N;s/\\n/,/"])
        .pipe_in("a\nb\nc\n")
        .succeeds()
        .stdout_is("a,b\n");
}

#[test]
fn test_posix_n_on_last_line_of_each_separate_file() {
    let scene = TestScenario::new(util_name!());
    scene.fixtures.write("f", "a\nb\nc\n");
    scene
        .ucmd()
        .args(&["--posix", "-s", "N;s/\\n/,/", "f", "f"])
        .succeeds()
        .stdout_is("a,b\na,b\n");
}

#[rstest]
fn test_multibyte_delimiter_rejected(
    #[values("s€x€y€", "y€x€y€", "\\€x€d")] script: &str
) {
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg(script)
        .pipe_in("x\n")
        .ignore_stdin_write_error()
        .fails_with_code(1)
        .stderr_contains("delimiter character is not a single-byte character");
}

#[test]
fn test_lone_lead_byte_delimiter() {
    let scene = TestScenario::new(util_name!());
    // 0xE2 starts a 3-byte UTF-8 sequence.
    scene.fixtures.write_bytes("prog", b"s\xe2x\xe2y\xe2\n");
    scene
        .ucmd()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-f", "prog"])
        .pipe_in("x\n")
        .ignore_stdin_write_error()
        .fails_with_code(1)
        .stderr_contains("delimiter character is not a single-byte character");
    // Any byte is a delimiter in the C locale.
    scene
        .ucmd()
        .env("LC_ALL", "C")
        .args(&["-f", "prog"])
        .pipe_in("x\n")
        .succeeds()
        .stdout_only("y\n");
}

#[test]
fn test_invalid_utf8_non_lead_byte_delimiter() {
    let scene = TestScenario::new(util_name!());
    // 0xA6 cannot start a UTF-8 sequence, so GNU sed treats it as a single-byte
    // delimiter even in UTF-8 locales, without splitting U+00A6 (0xC2 0xA6).
    scene.fixtures.write_bytes("subst", b"s\xa6a\xa6b\xa6\n");
    scene
        .ucmd()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-f", "subst"])
        .pipe_in("a\n")
        .succeeds()
        .stdout_only("b\n");

    scene
        .fixtures
        .write_bytes("utf8_inside", b"s\xa6\xc2\xa6\xa6X\xa6\n");
    scene
        .ucmd()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-f", "utf8_inside"])
        .pipe_in(b"\xc2\xa6\n".as_slice())
        .succeeds()
        .stdout_only("X\n");

    scene
        .fixtures
        .write_bytes("repl_utf8", b"s\xa6a\xa6\xc2\xa6\xa6\n");
    scene
        .ucmd()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-f", "repl_utf8"])
        .pipe_in("a\n")
        .succeeds()
        .stdout_is_bytes(b"\xc2\xa6\n");

    scene
        .fixtures
        .write_bytes("trans_utf8", b"y\xa6\xc2\xa6\xa6X\xa6\n");
    scene
        .ucmd()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-f", "trans_utf8"])
        .pipe_in(b"\xc2\xa6\n".as_slice())
        .succeeds()
        .stdout_only("X\n");
}

#[cfg(unix)]
#[test]
fn test_invalid_utf8_script_cli_arguments() {
    use std::ffi::OsStr;
    use std::os::unix::ffi::OsStrExt;

    // Positional script with invalid UTF-8 byte delimiter.
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg(OsStr::from_bytes(b"s\xa6a\xa6b\xa6"))
        .pipe_in("a\n")
        .succeeds()
        .stdout_only("b\n");

    // -e script with incomplete/invalid UTF-8 bytes in literal and regex patterns.
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg("-e")
        .arg(OsStr::from_bytes(b"s/\xc2\xe7/X/"))
        .pipe_in(b"\xc2\xe7\n".as_slice())
        .succeeds()
        .stdout_only("X\n");

    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg("-e")
        .arg(OsStr::from_bytes(b"s/\xce.*/X/"))
        .pipe_in(b"\xceabc\n".as_slice())
        .succeeds()
        .stdout_only("X\n");

    // Raw invalid UTF-8 lead byte matches the first byte of a valid multi-byte
    // character in `s`, leaving the trailing byte (whereas `y` leaves `α` intact).
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg("-e")
        .arg(OsStr::from_bytes(b"s/\xce.*/X/"))
        .pipe_in("α\n")
        .succeeds()
        .stdout_is_bytes(b"X\xb1\n");

    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg("-e")
        .arg(OsStr::from_bytes(b"y/\xce/X/"))
        .pipe_in("α\n")
        .succeeds()
        .stdout_only("α\n");

    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg("-e")
        .arg(OsStr::from_bytes(b"s/[\xce]/X/"))
        .pipe_in(b"\xce\n".as_slice())
        .succeeds()
        .stdout_is_bytes(b"\xce\n");

    // Dropping \xce must not synthesize [a-z] from [a\xce-z] or [a-] from [a-\xce].
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg("-e")
        .arg(OsStr::from_bytes(b"s/[a\xce-z]/X/"))
        .pipe_in("b\n")
        .fails()
        .code_is(1);

    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg("-e")
        .arg(OsStr::from_bytes(b"s/[a-\xce]/X/g"))
        .pipe_in(b"b-\xce\xc3\x8e\xc3\x8f\n".as_slice())
        .succeeds()
        .stdout_is_bytes(b"X-\xceX\xc3\x8f\n");

    // Back-references with raw invalid UTF-8 bytes in pattern or input.
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg("-e")
        .arg(OsStr::from_bytes(b"s/\\(a\\)\xce\\1/X/"))
        .pipe_in(b"a\xcea\n".as_slice())
        .succeeds()
        .stdout_only("X\n");

    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg("-e")
        .arg(OsStr::from_bytes(b"s/\\(\xce\\)\\1/X/"))
        .pipe_in(b"\xce\xce\n".as_slice())
        .succeeds()
        .stdout_only("X\n");

    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg("-e")
        .arg(OsStr::from_bytes(b"s/\\(a\\)\xce\\1/X/I"))
        .pipe_in(b"a\xceA\na\xeea\n".as_slice())
        .succeeds()
        .stdout_is_bytes(b"X\na\xeea\n");

    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-e", r"s/\(a\)\1/X/"])
        .pipe_in(b"aa\xce\n".as_slice())
        .succeeds()
        .stdout_is_bytes(b"X\xce\n");

    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .args(&["-e", r"s/\(.\)\1/X/"])
        .pipe_in(b"\xce\n".as_slice())
        .succeeds()
        .stdout_is_bytes(b"\xce\n");

    // Raw invalid UTF-8 bytes in -e replacement string.
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg("-e")
        .arg(OsStr::from_bytes(b"s/a/\xce/"))
        .pipe_in("a\n")
        .succeeds()
        .stdout_is_bytes(b"\xce\n");

    // -e transliteration with invalid UTF-8 byte.
    new_ucmd!()
        .env("LC_ALL", "C.UTF-8")
        .arg("-e")
        .arg(OsStr::from_bytes(b"y/a/\xa6/"))
        .pipe_in("a\n")
        .succeeds()
        .stdout_is_bytes(b"\xa6\n");
}

#[test]
fn test_script_from_stdin_twice() {
    // The second -f - must not wait for the lock of the first one.
    new_ucmd!()
        .args(&["-n", "-f", "-", "-f", "-", "input/two-lines.txt"])
        .timeout(std::time::Duration::from_secs(20))
        .pipe_in("=\n")
        .succeeds()
        .stdout_is("1\n2\n");
}

#[test]
fn test_posix_text_command_stops_at_expression_end() {
    for cmd in ["a\\", "i\\", "c\\"] {
        new_ucmd!()
            .args(&["--posix", "-e", cmd, "-e", "second fragment"])
            .ignore_stdin_write_error()
            .pipe_in("line\n")
            .fails()
            .code_is(1)
            .no_stdout()
            .stderr_contains("incomplete command");

        // GNU extension: without --posix the next fragment is the text.
        new_ucmd!()
            .args(&["-e", cmd, "-e", "second fragment"])
            .pipe_in("line\n")
            .succeeds()
            .stdout_contains("second fragment");
    }
}
