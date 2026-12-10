"""Tests for diff-simplify.py."""

import sys
import unittest
from pathlib import Path

SCRIPT_DIRECTORY = Path(__file__).parent
if str(SCRIPT_DIRECTORY) not in sys.path:
    sys.path.insert(0, str(SCRIPT_DIRECTORY))

from script_loader import load_script  # ruff: ignore[module-import-not-at-top-of-file]

diff_simplify = load_script("diff-simplify.py")

TESTS_DIR = SCRIPT_DIRECTORY / "diff-simplify-tests"


def hunk(*lines: str) -> str:
    """Return a diff that consists of the given lines.

    Args:
        *lines: the lines of the diff, without line terminators

    Returns:
        the diff
    """
    return "".join(line + "\n" for line in lines)


class GoalFileTest(unittest.TestCase):
    """Tests that compare the output for each NAME.diff file with NAME.diff.goal."""

    def test_goal_files(self):
        """The output for each test diff is its goal file."""
        diffs = sorted(TESTS_DIR.glob("*.diff"))
        self.assertTrue(diffs)
        for diff in diffs:
            with self.subTest(diff=diff.name):
                self.assertEqual(
                    diff_simplify.simplify_diff(diff.read_text(encoding="utf-8")),
                    diff.with_name(diff.name + ".goal").read_text(encoding="utf-8"),
                )


class ConsolidateTest(unittest.TestCase):
    """Tests for consolidating interleaved changes."""

    def test_merges_three_groups(self):
        """Three unbalanced change groups separated by short context are merged."""
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk(
                    "@@ -1,8 +1,9 @@",
                    "-a",
                    "+b",
                    "+c",
                    " d",
                    "+e",
                    "+f",
                    " g",
                    "-h",
                    "-i",
                    "-j",
                    "+k",
                    " }",
                    " last",
                )
            ),
            hunk(
                "@@ -1,8 +1,9 @@",
                "-a",
                "-d",
                "-g",
                "-h",
                "-i",
                "-j",
                "-}",
                "+b",
                "+c",
                "+d",
                "+e",
                "+f",
                "+g",
                "+k",
                "+}",
                " last",
            ),
        )

    def test_two_groups_are_not_merged(self):
        """Two change groups are not merged."""
        text = hunk("@@ -1,4 +1,4 @@", "-a", "+b", "+c", " d", "-e", "-f", "+g")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_balanced_groups_are_not_merged(self):
        """Line-for-line edits stay interleaved with their context."""
        text = hunk(
            "@@ -1,7 +1,7 @@",
            "-a",
            "+A",
            " b",
            "-c",
            "-d",
            "+C",
            "+D",
            " e",
            "-f",
            "-g",
            "+F",
            "+G",
        )
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_long_context_is_not_merged(self):
        """Context that is as long as an adjacent change group separates the groups."""
        text = hunk(
            "@@ -1,6 +1,10 @@",
            "-a",
            "+b",
            "+c",
            " d",
            " e",
            " f",
            "+g",
            "+h",
            " i",
            "-j",
            "+k",
            "+l",
        )
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_absorbs_all_closing_lines_at_end_of_hunk(self):
        """A merged region at the end of a hunk absorbs every closing line that follows it."""
        second_hunk = hunk("@@ -20,6 +17,4 @@", "-k1", "-k2", "+l", " m", "-n1", "-n2", "+o", " }")
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk(
                    "@@ -1,10 +1,7 @@",
                    "-a1",
                    "-a2",
                    "+b",
                    " c",
                    "-d1",
                    "-d2",
                    "+e",
                    " f",
                    "-g1",
                    "-g2",
                    "+h",
                    "   }",
                    " }",
                )
                + second_hunk
            ),
            hunk(
                "@@ -1,10 +1,7 @@",
                "-a1",
                "-a2",
                "-c",
                "-d1",
                "-d2",
                "-f",
                "-g1",
                "-g2",
                "-  }",
                "-}",
                "+b",
                "+c",
                "+e",
                "+f",
                "+h",
                "+  }",
                "+}",
            )
            + second_hunk,
        )

    def test_absorbs_closing_line_with_colon(self):
        """A merged region absorbs a closing line that ends a Python signature, such as "):"."""
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk(
                    "@@ -1,8 +1,9 @@",
                    "-a",
                    "+b",
                    "+c",
                    " d",
                    "+e",
                    "+f",
                    " g",
                    "-h",
                    "-i",
                    "-j",
                    "+k",
                    "    ):",
                    " last",
                )
            ),
            hunk(
                "@@ -1,8 +1,9 @@",
                "-a",
                "-d",
                "-g",
                "-h",
                "-i",
                "-j",
                "-   ):",
                "+b",
                "+c",
                "+d",
                "+e",
                "+f",
                "+g",
                "+k",
                "+   ):",
                " last",
            ),
        )

    def test_merged_region_has_no_common_prefix(self):
        """A merged region's first old line and first new line are not compared."""
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk(
                    "@@ -1,6 +1,6 @@",
                    "+x = 1;",
                    "+y",
                    " x",
                    "-p",
                    "-q",
                    "+r",
                    " s",
                    "-t",
                    "-u",
                    "+v",
                )
            ),
            hunk(
                "@@ -1,6 +1,6 @@",
                "-x",
                "-p",
                "-q",
                "-s",
                "-t",
                "-u",
                "+x = 1;",
                "+y",
                "+x",
                "+r",
                "+s",
                "+v",
            ),
        )

    def test_keeps_context_before_next_group(self):
        """Absorbing closing brackets leaves a context line before the next change group."""
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk(
                    "@@ -1,7 +1,11 @@",
                    "-a",
                    "+b",
                    "+c",
                    " d",
                    "+e",
                    "+f",
                    " g",
                    "-h",
                    "+i",
                    "+j",
                    " }",
                    " )",
                    "-k",
                    "+l",
                )
            ),
            hunk(
                "@@ -1,7 +1,11 @@",
                "-a",
                "-d",
                "-g",
                "-h",
                "-}",
                "+b",
                "+c",
                "+d",
                "+e",
                "+f",
                "+g",
                "+i",
                "+j",
                "+}",
                " )",
                "-k",
                "+l",
            ),
        )


class BlankCommonPrefixTest(unittest.TestCase):
    """Tests for blanking out a common prefix."""

    def test_common_prefix(self):
        """The prefix that a "+" line shares with the "-" line that it extends is blanked out."""
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk("@@ -1,3 +1,3 @@", " a", "-# one two", "-three", "+# one two, and", "+four")
            ),
            hunk("@@ -1,3 +1,4 @@", " a", " # one two", "+         , and", "-three", "+four"),
        )

    def test_tabs_are_kept(self):
        """A tab in the common prefix stays a tab."""
        self.assertEqual(
            diff_simplify.simplify_diff(hunk("@@ -1 +1 @@", "-\tx = 1;", "+\tx = 1; // one")),
            hunk("@@ -1,1 +1,2 @@", " \tx = 1;", "+\t       // one"),
        )

    def test_mark_blanked(self):
        """With mark_blanked, the blanked-out prefix starts with "»"."""
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk("@@ -1 +1 @@", "-# one two", "+# one two, and"), mark_blanked=True
            ),
            hunk("@@ -1,1 +1,2 @@", " # one two", "+»        , and"),
        )

    def test_mark_blanked_before_tab(self):
        """With mark_blanked, a "»" precedes a leading tab, which ends at the same tab stop."""
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk("@@ -1 +1 @@", "-\tx = 1;", "+\tx = 1; // one"), mark_blanked=True
            ),
            hunk("@@ -1,1 +1,2 @@", " \tx = 1;", "+»\t       // one"),
        )

    def test_wide_characters(self):
        """A wide character in the common prefix becomes two spaces."""
        self.assertEqual(
            diff_simplify.simplify_diff(hunk("@@ -1 +1 @@", "-日本", "+日本語")),
            hunk("@@ -1,1 +1,2 @@", " 日本", "+    語"),
        )

    def test_combining_marks(self):
        """A combining mark in the common prefix becomes no spaces."""
        self.assertEqual(
            diff_simplify.simplify_diff(hunk("@@ -1 +1 @@", "-e\u0301", "+e\u0301!")),
            hunk("@@ -1,1 +1,2 @@", " e\u0301", "+ !"),
        )

    def test_blank_line_is_not_a_prefix(self):
        """A blank "-" line stays a "-" line."""
        text = hunk("@@ -1 +1 @@", "-  ", "+  x")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_carriage_return(self):
        """A trailing carriage return does not prevent the simplification."""
        self.assertEqual(
            diff_simplify.simplify_diff(hunk("@@ -1 +1 @@", "-abc\r", "+abcd\r")),
            hunk("@@ -1,1 +1,2 @@", " abc\r", "+   d\r"),
        )

    def test_changed_line_terminator(self):
        """A line to which only a carriage return was appended is unchanged."""
        text = hunk("@@ -1 +1 @@", "-abc", "+abc\r")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_removed_carriage_return(self):
        """A line from which a carriage return was removed is unchanged."""
        text = hunk("@@ -1 +1 @@", "-abc\r", "+abcd")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_partial_prefix(self):
        """A "+" line that starts with only part of the "-" line is unchanged."""
        text = hunk("@@ -1 +1 @@", "-    foo(a);", "+    foo(b);")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_middle_old_line_is_not_extended(self):
        """A "-" line that is neither the first nor the last one stays a "-" line."""
        text = hunk("@@ -1,3 +1,2 @@", "-a", "-bc", "-x", "+bcd", "+ef")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_last_old_line(self):
        """A later "+" line that extends the last "-" line follows it as a continuation."""
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk("@@ -1,2 +1,4 @@", "-a", "-bc", "+d", "+e", "+bc, f", "+g"), mark_blanked=True
            ),
            hunk("@@ -1,2 +1,5 @@", "-a", "+d", "+e", " bc", "+» , f", "+g"),
        )

    def test_last_old_line_earliest_extension(self):
        """The last "-" line is paired with the earliest "+" line that extends it."""
        self.assertEqual(
            diff_simplify.simplify_diff(hunk("@@ -1,2 +1,3 @@", "-a", "-bc", "+bcd", "+bce", "+f")),
            hunk("@@ -1,2 +1,4 @@", "-a", " bc", "+  d", "+bce", "+f"),
        )

    def test_first_and_last_old_lines(self):
        """Both the first "-" line and the last "-" line can be extended."""
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk("@@ -1,3 +1,4 @@", "-ab", "-c", "-de", "+abx", "+y", "+def", "+z")
            ),
            hunk("@@ -1,3 +1,6 @@", " ab", "+  x", "-c", "+y", " de", "+  f", "+z"),
        )

    def test_only_old_line_extended_by_later_line(self):
        """A lone "-" line can be extended by a "+" line that is not the first one."""
        self.assertEqual(
            diff_simplify.simplify_diff(hunk("@@ -1 +1,2 @@", "-ab", "+x", "+abc")),
            hunk("@@ -1,1 +1,3 @@", "+x", " ab", "+  c"),
        )

    def test_closing_line_is_not_extended_by_later_line(self):
        """A "-" line such as "}" is not paired with a "+" line that does not follow it."""
        text = hunk("@@ -1,2 +1,2 @@", "-a", "-  }", "+b", "+  });")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_closing_line_is_extended_by_next_line(self):
        """A "-" line such as "}" is paired with the "+" line that immediately follows it."""
        self.assertEqual(
            diff_simplify.simplify_diff(hunk("@@ -1,2 +1,2 @@", "-a", "-  }", "+  } else {", "+b")),
            hunk("@@ -1,2 +1,3 @@", "-a", "   }", "+    else {", "+b"),
        )

    def test_closing_line_is_extended_by_first_unpaired_line(self):
        """A "-" line such as "}" is paired with the first "+" line that is not already paired."""
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk("@@ -1,2 +1,2 @@", "-foo", "-  }", "+foo bar", "+  } else {")
            ),
            hunk("@@ -1,2 +1,4 @@", " foo", "+    bar", "   }", "+    else {"),
        )

    def test_wordless_line_is_not_extended_by_later_line(self):
        """A "-" line that contains no letter or digit is not paired with a later "+" line."""
        text = hunk("@@ -1,2 +1,2 @@", "-a", "-   */", "+b", "+   */ int x;")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_comment_marker_line_is_not_extended_by_later_line(self):
        """A "-" line that is only "#" is not paired with a later "+" line."""
        text = hunk("@@ -1,2 +1,3 @@", "-x = 1", "-#", "+y = 2", "+z = 3", "+# unrelated comment")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_comment_marker_line_is_not_extended(self):
        """A "+" line that starts with a "-" line that is only " *" is unchanged."""
        text = hunk("@@ -1,2 +1 @@", "- * Old paragraph.", "- *", "+ * New text.")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_javadoc_opener_is_not_extended(self):
        """A "+" line that starts with a "-" line that is only "/**" is unchanged."""
        text = hunk(
            "@@ -1,4 +1,2 @@",
            "-  /**",
            "-   * Documentation.",
            "-   */",
            "-  void m() {}",
            "+  /** Documentation. */",
            "+  void n() {}",
        )
        self.assertEqual(diff_simplify.simplify_diff(text, mark_blanked=True), text)

    def test_block_comment_opener_is_not_extended(self):
        """A "+" line that starts with a "-" line that is only "/*" is unchanged."""
        text = hunk("@@ -1,3 +1,1 @@", "-  /*", "-   * Note.", "-   */", "+  /* Note. */")
        self.assertEqual(diff_simplify.simplify_diff(text, mark_blanked=True), text)

    def test_block_comment_opener_with_trailing_whitespace_is_not_extended(self):
        """A "+" line that starts with a "-" line that is only "/**" and whitespace is unchanged."""
        text = hunk("@@ -1,3 +1,1 @@", "-  /** ", "-   * Note.", "-   */", "+  /** Note. */")
        self.assertEqual(diff_simplify.simplify_diff(text, mark_blanked=True), text)

    def test_docstring_opener_is_not_extended(self):
        """A "+" line that starts with a "-" line that is only a docstring opener is unchanged."""
        text = hunk(
            "@@ -1,3 +1,1 @@", '-    """', "-    Return x.", '-    """', '+    """Return x."""'
        )
        self.assertEqual(diff_simplify.simplify_diff(text, mark_blanked=True), text)

    def test_replaced_punctuation(self):
        """A "+" line can replace the punctuation that ends the "-" line that it extends."""
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk(
                    "@@ -1 +1 @@",
                    "- * by another type variable.",
                    "+ * by another type variable, or an",
                )
            ),
            hunk(
                "@@ -1,1 +1,2 @@",
                "  * by another type variable.",
                "+                           , or an",
            ),
        )

    def test_replaced_punctuation_mark_blanked(self):
        """With mark_blanked, a replaced punctuation character is not blanked out."""
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk("@@ -1 +1 @@", "-Stop!", "+Stop? Go."), mark_blanked=True
            ),
            hunk("@@ -1,1 +1,2 @@", " Stop!", "+»   ? Go."),
        )

    def test_replaced_punctuation_with_carriage_return(self):
        """A trailing carriage return does not prevent replacing punctuation."""
        self.assertEqual(
            diff_simplify.simplify_diff(hunk("@@ -1 +1 @@", "-x;\r", "+x, y;\r")),
            hunk("@@ -1,1 +1,2 @@", " x;\r", "+ , y;\r"),
        )

    def test_punctuation_replaced_by_other_character(self):
        """A "+" line that replaces the "-" line's final punctuation by a letter is unchanged."""
        text = hunk("@@ -1 +1 @@", "-type variable.", "+type variables")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_letter_replaced_by_punctuation(self):
        """A "+" line that replaces the "-" line's final letter by punctuation is unchanged."""
        text = hunk("@@ -1 +1 @@", "-variables", "+variable, too")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_only_replaced_punctuation(self):
        """A "+" line can replace the "-" line's final punctuation without appending text."""
        self.assertEqual(
            diff_simplify.simplify_diff(hunk("@@ -1 +1 @@", "-variable.", "+variable,")),
            hunk("@@ -1,1 +1,2 @@", " variable.", "+        ,"),
        )

    def test_identical_lines(self):
        """A "+" line that is identical to the "-" line is unchanged."""
        text = hunk("@@ -1,2 +1,2 @@", "-variable.", "-a", "+variable.", "+b")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_only_punctuation_is_not_a_prefix(self):
        """A "-" line that has only punctuation after its whitespace stays a "-" line."""
        text = hunk("@@ -1 +1 @@", "-  .", "+  , x")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_no_newline_at_end_of_file(self):
        """A "-" line without a newline is not shown as context."""
        text = hunk(
            "@@ -1 +1 @@",
            "-abc",
            "\\ No newline at end of file",
            "+abcd",
            "\\ No newline at end of file",
        )
        self.assertEqual(diff_simplify.simplify_diff(text), text)


class ParseTest(unittest.TestCase):
    """Tests for parsing a diff."""

    def test_text_outside_hunks_is_unchanged(self):
        """Text that is not in a hunk, including text that looks like hunk lines, is unchanged."""
        text = hunk(
            "From: someone",
            "--- a/f",
            "+++ b/f",
            "@@ -1 +1 @@",
            "-x",
            "+xy",
            "--- a/g",
            "+++ b/g",
            "@@@ -1 -1 +1 @@@",
            "- x",
        )
        self.assertEqual(
            diff_simplify.simplify_diff(text),
            text.replace("@@ -1 +1 @@\n-x\n+xy\n", "@@ -1,1 +1,2 @@\n x\n+ y\n"),
        )

    def test_empty_context_line_without_space(self):
        """An empty context line from which a tool stripped the space is read as context."""
        self.assertEqual(
            diff_simplify.simplify_diff(hunk("@@ -1,2 +1,2 @@", "", "-a", "+b")),
            hunk("@@ -1,2 +1,2 @@", " ", "-a", "+b"),
        )

    def test_empty_crlf_context_line_without_space(self):
        """In a CRLF diff, an empty context line from which a tool stripped the space is context."""
        self.assertEqual(
            diff_simplify.simplify_diff(hunk("@@ -1,2 +1,2 @@\r", "\r", "-a\r", "+ab\r")),
            hunk("@@ -1,2 +1,3 @@\r", " \r", " a\r", "+ b\r"),
        )

    def test_overstated_hunk_header(self):
        """A hunk whose header claims too many lines ends at the next file's header."""
        next_file = hunk("--- a/g", "+++ b/g", "@@ -1 +1 @@", "-p", "+q")
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk("--- a/f", "+++ b/f", "@@ -1,5 +1,5 @@", "-x", "+xy", " c") + next_file
            ),
            hunk("--- a/f", "+++ b/f", "@@ -1,2 +1,3 @@", " x", "+ y", " c") + next_file,
        )

    def test_hunk_header_overstated_by_one_line(self):
        """A hunk whose header claims one old and one new line too many ends at a file header."""
        next_file = hunk("--- a/g", "+++ b/g", "@@ -1 +1 @@", "-p", "+q")
        self.assertEqual(
            diff_simplify.simplify_diff(
                hunk("--- a/f", "+++ b/f", "@@ -1,3 +1,3 @@", "-x", "+xy", " c") + next_file
            ),
            hunk("--- a/f", "+++ b/f", "@@ -1,2 +1,3 @@", " x", "+ y", " c") + next_file,
        )

    def test_overstated_hunk_header_before_separator(self):
        """A hunk whose header claims too many lines ends at a blank line or a signature."""
        for separator in ["", "-- "]:
            with self.subTest(separator=separator):
                self.assertEqual(
                    diff_simplify.simplify_diff(
                        hunk("@@ -1,3 +1,3 @@", "-a", "+ab", separator, "2.43.0")
                    ),
                    hunk("@@ -1,1 +1,2 @@", " a", "+ b", separator, "2.43.0"),
                )

    def test_hunk_ends_with_lines_like_separator(self):
        """A hunk can end with a blank line or a "-- " line."""
        for header, last, simplified_last in [
            ("@@ -1,2 +1,1 @@", "", " "),
            ("@@ -1,2 +1,0 @@", "-- ", "-- "),
        ]:
            with self.subTest(last=last):
                self.assertEqual(
                    diff_simplify.simplify_diff(hunk(header, "-a", last, "2.43.0")),
                    hunk(header, "-a", simplified_last, "2.43.0"),
                )

    def test_hunk_ends_with_lines_like_file_header(self):
        """A hunk can end with a "-" line and a "+" line that look like a file's header."""
        text = hunk("@@ -1,2 +1,2 @@", " a", "--- x", "+++ y", "@@ -9 +9 @@", "-p", "+q")
        self.assertEqual(diff_simplify.simplify_diff(text), text)

    def test_form_feed_is_not_a_line_break(self):
        """A form feed within a line does not end the line."""
        text = hunk("@@ -1 +1 @@", "-a\fb", "+c")
        self.assertEqual(diff_simplify.simplify_diff(text), text)


if __name__ == "__main__":
    unittest.main()
