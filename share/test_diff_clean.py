"""Tests for diff-clean.py.

The tests in emacs/diff-clean-tests.el test the Emacs commands that run diff-clean.py.
"""

import contextlib
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

SCRIPT_DIRECTORY = Path(__file__).parent
if str(SCRIPT_DIRECTORY) not in sys.path:
    sys.path.insert(0, str(SCRIPT_DIRECTORY))

from script_loader import load_script  # ruff: ignore[module-import-not-at-top-of-file]

diff_clean = load_script("diff-clean.py")

# The directory that holds the test inputs and .goal files, which the Emacs Lisp tests share.
# Each .goal file holds the expected result of simplifying the .diff file of the same base name.
TESTS_DIR = SCRIPT_DIRECTORY.parent / "emacs" / "diff-clean-tests"


def lines(*texts: str) -> str:
    """Return the text that consists of the given lines.

    Args:
        *texts: the lines, without line terminators

    Returns:
        the lines, each followed by a line terminator
    """
    return "".join(text + "\n" for text in texts)


def regroup(diff: str) -> str:
    """Return diff after running regroup_interleaved on it.

    Args:
        diff: a diff

    Returns:
        the regrouped diff
    """
    diff_lines = diff_clean.DiffLines.from_text(diff)
    diff_clean.regroup_interleaved(diff_lines)
    return diff_lines.to_text()


def collapse(diff: str) -> str:
    """Return diff after running collapse_identical_lines on it.

    Args:
        diff: a diff

    Returns:
        the collapsed diff
    """
    diff_lines = diff_clean.DiffLines.from_text(diff)
    diff_clean.collapse_identical_lines(diff_lines)
    return diff_lines.to_text()


def clean(diff: str, *remove_regexps: str) -> str:
    """Return diff after cleaning it, without removing the files that git ignores.

    Args:
        diff: a diff
        *remove_regexps: regexps for the names of files whose diffs to remove

    Returns:
        the cleaned diff
    """
    return diff_clean.clean_diff(diff, remove_regexps, remove_gitignored=False)


class GoalFileTest(unittest.TestCase):
    """Tests that use the files in TESTS_DIR."""

    def test_regroup_interleaved(self):
        """Changes interleaved with short context lines after "/**" are regrouped."""
        self.assertEqual(
            regroup((TESTS_DIR / "interleaved.diff").read_text(encoding="utf-8")),
            (TESTS_DIR / "interleaved.goal").read_text(encoding="utf-8"),
        )

    def test_regroup_not_interleaved(self):
        """A change after "/**" that no context line interrupts is unchanged."""
        diff = (TESTS_DIR / "not-interleaved.diff").read_text(encoding="utf-8")
        self.assertEqual(regroup(diff), diff)

    def test_meaning_preserving_regroups(self):
        """meaning_preserving regroups.

        In particular, collapse_identical_lines does not turn the "/**" lines at the start of the
        two blocks into a context line.
        """
        self.assertEqual(
            diff_clean.meaning_preserving(
                (TESTS_DIR / "interleaved.diff").read_text(encoding="utf-8")
            ),
            (TESTS_DIR / "interleaved.goal").read_text(encoding="utf-8"),
        )

    def test_collapse_and_regroup_twice(self):
        """Running collapse_and_regroup twice on the same lines is the same as running it once.

        The second run sees which lines the first run regrouped.
        """
        diff_lines = diff_clean.DiffLines.from_text(
            (TESTS_DIR / "interleaved.diff").read_text(encoding="utf-8")
        )
        diff_clean.collapse_and_regroup(diff_lines)
        once = diff_lines.to_text()
        self.assertEqual(once, (TESTS_DIR / "interleaved.goal").read_text(encoding="utf-8"))
        diff_clean.collapse_and_regroup(diff_lines)
        self.assertEqual(diff_lines.to_text(), once)


class RegroupTest(unittest.TestCase):
    """Tests for regroup_interleaved."""

    def test_stops_at_file_header(self):
        """Regrouping does not take in the header of the next file's diff."""
        self.assertEqual(
            regroup(
                lines(
                    "--- a/Foo.java",
                    "+++ b/Foo.java",
                    "@@ -1,3 +1,3 @@",
                    " /**",
                    "-x",
                    " }",
                    "+y",
                    "--- a/Bar.java",
                    "+++ b/Bar.java",
                    "@@ -1 +1 @@",
                    "-p",
                    "+q",
                )
            ),
            lines(
                "--- a/Foo.java",
                "+++ b/Foo.java",
                "@@ -1,3 +1,3 @@",
                "-/**",
                "-x",
                "-}",
                "+/**",
                "+}",
                "+y",
                "--- a/Bar.java",
                "+++ b/Bar.java",
                "@@ -1 +1 @@",
                "-p",
                "+q",
            ),
        )

    def test_stops_at_patch_signature(self):
        """Regrouping does not take in the "-- " line before a patch's signature."""
        diff = lines("@@ -1,3 +1,4 @@", "   /**", "+   * New doc.", "    */", " }", "-- ", "2.43.0")
        self.assertEqual(regroup(diff), diff)

    def test_no_newline_marker(self):
        r"""A "\ No newline at end of file" line stays with the line before it."""
        self.assertEqual(
            regroup(
                lines(
                    "@@ -1,3 +1,4 @@",
                    " /**",
                    "+a",
                    " }",
                    "-}",
                    "\\ No newline at end of file",
                    "+}",
                )
            ),
            lines(
                "@@ -1,3 +1,4 @@",
                "-/**",
                "-}",
                "-}",
                "\\ No newline at end of file",
                "+/**",
                "+a",
                "+}",
                "+}",
            ),
        )

    def test_closing_braces(self):
        """Regrouping takes in the "}" context lines that follow the last change.

        It stops at the blank context line, which is not a "}" line.
        """
        self.assertEqual(
            regroup(lines("@@ -1,7 +1,7 @@", " /**", "-x", " }", "+y", "   }", " }", " ", " z")),
            lines(
                "@@ -1,7 +1,7 @@",
                "-/**",
                "-x",
                "-}",
                "-  }",
                "-}",
                "+/**",
                "+}",
                "+y",
                "+  }",
                "+}",
                " ",
                " z",
            ),
        )

    def test_closing_braces_with_punctuation(self):
        """Regrouping takes in closing-brace context lines that have punctuation.

        Examples are "},", "}))", "});", and "};".
        """
        self.assertEqual(
            regroup(
                lines(
                    "@@ -1,8 +1,8 @@",
                    " /**",
                    "-x",
                    " }",
                    "+y",
                    "     },",
                    "    }))",
                    "   });",
                    " };",
                    " z",
                )
            ),
            lines(
                "@@ -1,8 +1,8 @@",
                "-/**",
                "-x",
                "-}",
                "-    },",
                "-   }))",
                "-  });",
                "-};",
                "+/**",
                "+}",
                "+y",
                "+    },",
                "+   }))",
                "+  });",
                "+};",
                " z",
            ),
        )

    def test_closing_brace_after_filler(self):
        """Regrouping does not take in a "}" context line that follows a filler line.

        The blank context line separates the "}" line from the last change.
        """
        self.assertEqual(
            regroup(lines("@@ -1,6 +1,6 @@", " /**", "-x", " }", "+y", " ", "   }", " z")),
            lines(
                "@@ -1,6 +1,6 @@",
                "-/**",
                "-x",
                "-}",
                "+/**",
                "+}",
                "+y",
                " ",
                "   }",
                " z",
            ),
        )

    def test_end_of_comment(self):
        """Regrouping takes in the "*/" context line that follows the last change.

        The old text and the new text each end with the "*/" that closes the "/**".
        """
        self.assertEqual(
            regroup(
                lines(
                    "@@ -1,6 +1,6 @@",
                    "   /**",
                    "-   * Returns x.",
                    "+   * Returns y.",
                    "    *",
                    "-   * @return x",
                    "+   * @return y",
                    "    */",
                    "   int f() {",
                )
            ),
            lines(
                "@@ -1,6 +1,6 @@",
                "-  /**",
                "-   * Returns x.",
                "-   *",
                "-   * @return x",
                "-   */",
                "+  /**",
                "+   * Returns y.",
                "+   *",
                "+   * @return y",
                "+   */",
                "   int f() {",
            ),
        )

    def test_end_of_comment_of_enclosing_scope(self):
        """Regrouping does not take in a "*/" line indented less than the "/**" line."""
        self.assertEqual(
            regroup(lines("@@ -1,5 +1,5 @@", "   /**", "-  x", "   }", "+  y", " */", " z")),
            lines(
                "@@ -1,5 +1,5 @@",
                "-  /**",
                "-  x",
                "-  }",
                "+  /**",
                "+  }",
                "+  y",
                " */",
                " z",
            ),
        )

    def test_closing_brace_before_change(self):
        """A "}" context line that a later change follows is part of the region.

        The region extends through the later change, not only through the "}" line.
        """
        self.assertEqual(
            regroup(lines("@@ -1,6 +1,5 @@", " /**", "-x", " }", "+y", "   }", "-w", " z")),
            lines(
                "@@ -1,6 +1,5 @@",
                "-/**",
                "-x",
                "-}",
                "-  }",
                "-w",
                "+/**",
                "+}",
                "+y",
                "+  }",
                " z",
            ),
        )

    def test_closing_brace_of_enclosing_scope(self):
        """Regrouping does not take in a "}" line indented less than the "/**" line.

        That "}" closes a scope that encloses the documented code, such as a class.
        """
        self.assertEqual(
            regroup(lines("@@ -1,5 +1,5 @@", "   /**", "-  x", "   }", "+  y", "   }", " }")),
            lines(
                "@@ -1,5 +1,5 @@",
                "-  /**",
                "-  x",
                "-  }",
                "-  }",
                "+  /**",
                "+  }",
                "+  y",
                "+  }",
                " }",
            ),
        )

    def test_closing_brace_no_newline_marker(self):
        r"""A "\ No newline at end of file" line after a "}" context line goes to both."""
        self.assertEqual(
            regroup(
                lines(
                    "@@ -1,4 +1,4 @@",
                    " /**",
                    "-x",
                    " }",
                    "+y",
                    " }",
                    "\\ No newline at end of file",
                )
            ),
            lines(
                "@@ -1,4 +1,4 @@",
                "-/**",
                "-x",
                "-}",
                "-}",
                "\\ No newline at end of file",
                "+/**",
                "+}",
                "+y",
                "+}",
                "\\ No newline at end of file",
            ),
        )

    def test_skips_combined_diff(self):
        """Regrouping leaves alone a hunk of a combined diff."""
        diff = lines("@@@ -1,2 -1,2 +1,4 @@@", "  /**", "+ * a", "  */", "+ }")
        self.assertEqual(regroup(diff), diff)

    def test_adds_final_newline(self):
        """A regrouped last line gets a line terminator, even if it had none."""
        self.assertEqual(
            regroup("@@ -1,3 +1,3 @@\n /**\n-x\n }\n+y"),
            lines("@@ -1,3 +1,3 @@", "-/**", "-x", "-}", "+/**", "+}", "+y"),
        )


class MeaningPreservingTest(unittest.TestCase):
    """Tests for meaning_preserving."""

    def assert_stable(self, diff: str, expected: str) -> None:
        """Assert that collapse_and_regroup turns diff into expected, and then changes nothing.

        Args:
            diff: a diff
            expected: the expected result
        """
        self.assertEqual(diff_clean.meaning_preserving(diff), expected)
        diff_lines = diff_clean.DiffLines.from_text(diff)
        diff_clean.collapse_and_regroup(diff_lines)
        self.assertEqual(diff_lines.to_text(), expected)
        diff_clean.collapse_and_regroup(diff_lines)
        self.assertEqual(diff_lines.to_text(), expected)

    def test_closing_braces(self):
        """The regrouped old text and new text end with the same "}" lines.

        collapse_identical_lines leaves them alone.
        """
        self.assert_stable(
            lines("@@ -1,5 +1,5 @@", " /**", "-x", " }", "+y", "   }", " }"),
            lines(
                "@@ -1,5 +1,5 @@",
                "-/**",
                "-x",
                "-}",
                "-  }",
                "-}",
                "+/**",
                "+}",
                "+y",
                "+  }",
                "+}",
            ),
        )

    def test_same_last_line(self):
        """The regrouped old text and new text end with the same line.

        collapse_identical_lines leaves it alone.
        """
        self.assert_stable(
            lines("@@ -1,3 +1,3 @@", " /**", "+a", " }", "-}"),
            lines("@@ -1,3 +1,3 @@", "-/**", "-}", "-}", "+/**", "+a", "+}"),
        )


class CollapseTest(unittest.TestCase):
    """Tests for collapse_identical_lines."""

    def test_first_lines(self):
        """A removed line and an identical added line just after it become a context line."""
        self.assertEqual(collapse(lines("-a", "+a", "-b", "+c")), lines(" a", "-b", "+c"))

    def test_last_lines(self):
        """The last removed line and an identical last added line become a context line."""
        self.assertEqual(collapse(lines("-b", "-a", "+c", "+a")), lines("-b", "+c", " a"))

    def test_match_before_replacement(self):
        """collapse_identical_lines makes a replacement that an earlier one enables.

        Turning "-x" ... "+x" into a context line makes "-y" adjacent to the added lines, which
        include "+y".
        """
        self.assertEqual(collapse(lines("-y", "-x", "+w", "+y", "+x")), lines("+w", " y", " x"))

    def test_merges_javadoc_start(self):
        """collapse_identical_lines merges "/**" lines that no regrouping created."""
        self.assertEqual(
            collapse(lines("-  /**", "+  /**", "-   * a", "+   * b")),
            lines("   /**", "-   * a", "+   * b"),
        )
        self.assertEqual(
            collapse(lines("-  /**", "-   * a", "+  /**", "+   * b")),
            lines("   /**", "-   * a", "+   * b"),
        )

    def test_case_matters(self):
        """A removed line and an added line that differ only in case are not collapsed."""
        diff = lines("@@ -1 +1 @@", "-b", "+B")
        self.assertEqual(collapse(diff), diff)

    def test_last_line_without_newline(self):
        """A last line without a line terminator is not collapsed."""
        self.assertEqual(collapse("-a\n+a"), "-a\n+a")

    def test_no_newline_marker(self):
        r"""A line before a "\ No newline at end of file" line is not collapsed.

        The removed line has a line terminator in the old file, and the added line has none in
        the new file, so the two lines differ.
        """
        diff = lines("@@ -1,2 +1,2 @@", " a", "-x", "+x", "\\ No newline at end of file")
        self.assertEqual(collapse(diff), diff)
        self.assertEqual(clean(FOO_HEADER + diff), FOO_HEADER + diff)
        self.assertEqual(remove_imports(FOO_HEADER + diff), FOO_HEADER + diff)


class RealignTest(unittest.TestCase):
    """Tests for realign_hunks."""

    def test_shifts_added_lines(self):
        """A run of added lines shifts earlier, so that it ends at a blank added line."""
        self.assertEqual(
            diff_clean.realign_hunks(lines("@@ -1,2 +1,4 @@", " a", " b", "+", "+a", "+b", " c")),
            lines("@@ -1,2 +1,4 @@", "+a", "+b", "+", " a", " b", " c"),
        )

    def test_shifts_removed_lines(self):
        """A run of removed lines shifts earlier, so that it ends at a blank removed line."""
        self.assertEqual(
            diff_clean.realign_hunks(lines("@@ -1,4 +1,2 @@", " a", "-", "-a", " c")),
            lines("@@ -1,4 +1,2 @@", "-a", "-", " a", " c"),
        )

    def test_different_context(self):
        """A run stays where it is if its lines after the blank line differ from the context."""
        diff = lines("@@ -1,2 +1,4 @@", " a", " b", "+", "+a", "+x", " c")
        self.assertEqual(diff_clean.realign_hunks(diff), diff)

    def test_no_newline_marker(self):
        r"""A run stays where it is if a "\ No newline at end of file" line follows it.

        Shifting the run would make the marker follow a context line.
        """
        diff = lines("@@ -1,2 +1,5 @@", " a", " x", "+a", "+", "+x", "\\ No newline at end of file")
        self.assertEqual(diff_clean.realign_hunks(diff), diff)


class ConcatenateTest(unittest.TestCase):
    """Tests for concatenate_hunks."""

    def test_added_lines(self):
        """Two runs of added lines separated only by punctuation are merged."""
        self.assertEqual(
            diff_clean.concatenate_hunks(lines(" a", "+b", " }", "+c", " d")),
            lines(" a", "-}", "+b", "+}", "+c", " d"),
        )

    def test_removed_lines(self):
        """Two runs of removed lines separated only by punctuation are merged."""
        self.assertEqual(
            diff_clean.concatenate_hunks(lines(" a", "-b", " )", "-c", " d")),
            lines(" a", "-b", "-)", "-c", "+)", " d"),
        )

    def test_after_empty_line(self):
        """Runs that follow an empty line are merged."""
        diff = lines(" a", "", "+b", " }", "+c", "", "-d", " )", "-e", "")
        self.assertEqual(
            diff_clean.concatenate_hunks(diff),
            lines(" a", "", "-}", "+b", "+}", "+c", "", "-d", "-)", "-e", "+)", ""),
        )

    def test_empty_line_between(self):
        """An empty line between the runs, which is a blank context line, is merged once."""
        self.assertEqual(
            diff_clean.concatenate_hunks(lines(" x", "+A", " }", "", "+B", " y")),
            lines(" x", "-}", "-", "+A", "+}", "+", "+B", " y"),
        )
        self.assertEqual(
            diff_clean.concatenate_hunks(lines(" x", "-A", " }", "", "-B", " y")),
            lines(" x", "-A", "-}", "-", "-B", "+}", "+", " y"),
        )

    def test_empty_crlf_line_between(self):
        """An empty line with a CRLF terminator between the runs is merged once."""
        self.assertEqual(
            diff_clean.concatenate_hunks(" x\r\n+A\r\n\r\n+B\r\n y\r\n"),
            " x\r\n-\r\n+A\r\n+\r\n+B\r\n y\r\n",
        )

    def test_not_punctuation(self):
        """Two runs separated by a context line that has a letter are not merged."""
        diff = lines(" a", "+b", " x", "+c", " d")
        self.assertEqual(diff_clean.concatenate_hunks(diff), diff)

    def test_no_newline_marker(self):
        r"""Two runs of removed lines are not merged if a "\ No newline" line follows them.

        Merging the runs would insert added lines before the "\ No newline at end of file" line.
        """
        diff = lines(" a", "-b", " )", "-c", "\\ No newline at end of file", "+d")
        self.assertEqual(diff_clean.concatenate_hunks(diff), diff)

    def test_no_newline_marker_added_lines(self):
        r"""Two runs of added lines are merged even if a "\ No newline" line follows them.

        The merge inserts removed lines before the first run, so the "\ No newline at end of
        file" line still follows the last added line.
        """
        diff = lines(" a", "+b", " )", "+c", "\\ No newline at end of file")
        self.assertEqual(
            diff_clean.concatenate_hunks(diff),
            lines(" a", "-)", "+b", "+)", "+c", "\\ No newline at end of file"),
        )

    def test_segments(self):
        """Merging within short segments of a diff has the same result as within all of it."""
        diff = lines(" a", "+b", " }", "+c", " d", "-e", " )", "-f", " g", "+h", " ]", "+i", " j")
        merged = lines(" a", "-}", "+b", "+}", "+c", " d", "-e", "-)", "-f", "+)", " g")
        merged += lines("-]", "+h", "+]", "+i", " j")
        self.assertEqual(diff_clean.concatenate_hunks(diff), merged)
        for size in range(1, len(diff) + 1):
            with mock.patch.object(diff_clean, "CONCATENATE_SEGMENT_SIZE", size):
                self.assertEqual(diff_clean.concatenate_hunks(diff), merged, size)


class EmptyPartsTest(unittest.TestCase):
    """Tests for remove_empty_parts."""

    def test_empty_hunk(self):
        """A hunk that has only context lines is removed."""
        self.assertEqual(
            diff_clean.remove_empty_parts(
                lines(
                    "--- a/f",
                    "+++ b/f",
                    "@@ -1,2 +1,2 @@ class Foo {",
                    " a",
                    " b",
                    "@@ -5 +5 @@",
                    "-c",
                    "+d",
                )
            ),
            lines("--- a/f", "+++ b/f", "@@ -5 +5 @@", "-c", "+d"),
        )

    def test_empty_file_section(self):
        """A file's section that has only empty hunks is removed."""
        self.assertEqual(
            diff_clean.remove_empty_parts(
                lines(
                    "diff --git a/f b/f",
                    "index 1..2 100644",
                    "--- a/f",
                    "+++ b/f",
                    "@@ -1 +1 @@",
                    " a",
                    "diff --git a/g b/g",
                    "--- a/g",
                    "+++ b/g",
                    "@@ -1 +1 @@",
                    "-a",
                    "+b",
                )
            ),
            lines("diff --git a/g b/g", "--- a/g", "+++ b/g", "@@ -1 +1 @@", "-a", "+b"),
        )

    def test_keeps_header_only_sections(self):
        """A section that is only a header is retained, as for a new empty file or a binary file."""
        diff = lines(
            "diff --git a/e b/e",
            "new file mode 100644",
            "index 0000000..e69de29",
            "diff --git a/b.png b/b.png",
            "index 1..2 100644",
            "Binary files a/b.png and b/b.png differ",
        )
        self.assertEqual(diff_clean.remove_empty_parts(diff), diff)

    def test_keeps_diff_finished(self):
        """The "Diff finished." line of Emacs's `diff` command is retained."""
        self.assertEqual(
            diff_clean.remove_empty_parts(
                lines("--- a/f", "+++ b/f", "@@ -1 +1 @@", " a", "", "Diff finished.  Mon")
            ),
            lines("--- a/f", "+++ b/f", "", "Diff finished.  Mon"),
        )


class RemoveFilesTest(unittest.TestCase):
    """Tests for removing the diffs of files that a regexp matches."""

    def test_git_section(self):
        """The section of a file that the regexp matches is removed, with its extended headers."""
        self.assertEqual(
            clean(
                lines(
                    "diff --git a/build/x b/build/y",
                    "similarity index 90%",
                    "rename from build/x",
                    "rename to build/y",
                    "index 1..2 100644",
                    "--- a/build/x",
                    "+++ b/build/y",
                    "@@ -1 +1 @@",
                    "-a",
                    "",
                    "+b",
                    "diff --git a/src/f b/src/f",
                    "--- a/src/f",
                    "+++ b/src/f",
                    "@@ -1 +1 @@",
                    "-a",
                    "+b",
                ),
                ".*/build/.*",
            ),
            lines(
                "diff --git a/src/f b/src/f",
                "--- a/src/f",
                "+++ b/src/f",
                "@@ -1 +1 @@",
                "-a",
                "+b",
            ),
        )

    def test_whole_name(self):
        """The regexp must match the whole filename."""
        diff = lines("diff -u a/x.json.txt b/x.json.txt", "--- a/x.json.txt", "+++ b/x.json.txt")
        self.assertEqual(
            clean(diff + lines("@@ -1 +1 @@", "-a", "+b"), r".*\.json"),
            diff + lines("@@ -1 +1 @@", "-a", "+b"),
        )

    def test_name_before_tab(self):
        """A filename can be followed by a tab and a timestamp, as diff writes."""
        self.assertEqual(
            clean(
                lines(
                    "diff -u a/x.json b/x.json",
                    "--- a/x.json\t2024-01-01 00:00:00",
                    "+++ b/x.json\t2024-01-02 00:00:00",
                    "@@ -1 +1 @@",
                    "-a",
                    "+b",
                ),
                r".*\.json",
            ),
            "",
        )

    def test_binary_section(self):
        """The section of a binary file that the regexp matches is removed."""
        self.assertEqual(
            clean(
                lines(
                    "diff --git a/i.png b/i.png",
                    "index 1..2 100644",
                    "Binary files a/i.png and b/i.png differ",
                    "Only in b: j",
                ),
                r".*\.png",
            ),
            lines("Only in b: j"),
        )

    def test_differ_lines(self):
        """A "Binary files" or "Files" line outside a section is removed, even with " and "."""
        self.assertEqual(
            clean(
                lines(
                    "Binary files a/x.png and b/x.png differ",
                    "Files a/salt and pepper.json and b/salt and pepper.json differ",
                    "Files a/y.txt and b/y.txt differ",
                ),
                r".*\.png",
                r".*\.json",
            ),
            lines("Files a/y.txt and b/y.txt differ"),
        )

    def test_only_in_lines(self):
        """An "Only in" line is removed if the regexp matches the file or its directory.

        The regexp is anchored at the end, so it does not match the directory "buildSrc".
        """
        self.assertEqual(
            clean(
                lines(
                    "Only in proj/build: x",
                    "Only in proj: build",
                    "Only in proj: buildSrc",
                    "Only in proj/src: y",
                ),
                ".*/build/.*",
            ),
            lines("Only in proj: buildSrc", "Only in proj/src: y"),
        )

    def test_ignore_case(self):
        """With ignore_case, a regexp matches case-insensitively, but keywords still need case."""
        diff = lines(
            "diff --git a/Build/x b/Build/x",
            "--- a/Build/x",
            "+++ b/Build/x",
            "@@ -1 +1 @@",
            "-a",
            "+b",
            "only in proj: build",
        )
        self.assertEqual(
            diff_clean.clean_diff(diff, [".*/build/.*"], remove_gitignored=False),
            diff,
        )
        self.assertEqual(
            diff_clean.clean_diff(diff, [".*/build/.*"], remove_gitignored=False, ignore_case=True),
            lines("only in proj: build"),
        )

    def test_section_after_removed_section(self):
        """A "diff" line before a removed section can start a section with the text after it."""
        self.assertEqual(
            clean(
                lines(
                    "diff -r a/y b/y",
                    "diff --git a/build/x b/build/x",
                    "--- a/build/x",
                    "+++ b/build/x",
                    "@@ -1 +1 @@",
                    "-a",
                    "index 1..2",
                    "--- a/y",
                    "+++ b/y",
                    "@@ -1 +1 @@",
                    "-a",
                    "Only in a: z",
                ),
                ".*/build/.*",
                "a/y",
            ),
            lines("Only in a: z"),
        )

    def test_diff_finished_is_not_a_section(self):
        """Emacs's "Diff finished." line does not start a file's section."""
        diff = lines(
            "diff -u a/x b/x",
            "--- a/x",
            "+++ b/x",
            "@@ -1 +1 @@",
            "-a",
            "+b",
            "",
            "Diff finished.  Mon",
            "Binary files a/b.bin and b/b.bin differ",
            "Only in a: c",
        )
        self.assertEqual(
            clean(diff, r".*\.bin"),
            diff.replace("Binary files a/b.bin and b/b.bin differ\n", ""),
        )


class GitignoredTest(unittest.TestCase):
    """Tests for removing the diffs of files that git ignores."""

    def test_gitignored(self):
        """The diffs of the files that git ignores are removed, unless remove_gitignored is false.

        A file is ignored even if it does not exist, as when a diff deletes it; and a file that
        git tracks is not ignored even if an ignore rule matches it.
        """
        diff = lines(
            "diff -ru a/x.log b/x.log",
            "--- a/x.log",
            "+++ b/x.log",
            "@@ -1 +1 @@",
            "-a",
            "+b",
            "diff -ru a/tracked.log b/tracked.log",
            "--- a/tracked.log",
            "+++ b/tracked.log",
            "@@ -1 +1 @@",
            "-a",
            "+b",
            "diff -ru a/y.txt b/y.txt",
            "--- a/y.txt",
            "+++ b/y.txt",
            "@@ -1 +1 @@",
            "-a",
            "+b",
            "Only in a/sub: z.log",
            "Only in a/sub: z.txt",
        )
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            subprocess.run(["git", "init", "--quiet"], cwd=root, check=True)
            (root / ".gitignore").write_text("*.log\n", encoding="utf-8")
            (root / "tracked.log").write_text("a\n", encoding="utf-8")
            (root / "sub").mkdir()
            subprocess.run(["git", "add", "--force", "tracked.log"], cwd=root, check=True)
            with contextlib.chdir(root):
                self.assertEqual(
                    diff_clean.clean_diff(diff),
                    lines(
                        "diff -ru a/tracked.log b/tracked.log",
                        "--- a/tracked.log",
                        "+++ b/tracked.log",
                        "@@ -1 +1 @@",
                        "-a",
                        "+b",
                        "diff -ru a/y.txt b/y.txt",
                        "--- a/y.txt",
                        "+++ b/y.txt",
                        "@@ -1 +1 @@",
                        "-a",
                        "+b",
                        "Only in a/sub: z.txt",
                    ),
                )
                self.assertEqual(diff_clean.clean_diff(diff, remove_gitignored=False), diff)

    def test_tilde(self):
        """A filename that starts with "~" is a filename, not a user's home directory."""
        diff = lines("Only in a: ~nosuchuser.log", "Only in a: ~nosuchuser.txt")
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            subprocess.run(["git", "init", "--quiet"], cwd=root, check=True)
            (root / ".gitignore").write_text("*.log\n", encoding="utf-8")
            (root / "a").mkdir()
            with contextlib.chdir(root):
                self.assertEqual(diff_clean.clean_diff(diff), lines("Only in a: ~nosuchuser.txt"))

    def test_not_in_repository(self):
        """No file is ignored if the files are in no git repository."""
        diff = lines("--- a/x.log", "+++ b/x.log", "@@ -1 +1 @@", "-a", "+b")
        with tempfile.TemporaryDirectory() as directory, contextlib.chdir(directory):
            self.assertEqual(diff_clean.clean_diff(diff), diff)


def remove_imports(diff: str) -> str:
    """Return diff after removing its import and package statements and cleaning it.

    This is what the Emacs command diff-clean-imports does in a directory where git ignores no
    file.

    Args:
        diff: a diff

    Returns:
        diff without its import and package statements, cleaned
    """
    return diff_clean.clean_diff(diff, remove_gitignored=False, imports=True)


def fix_hunk_headers(diff: str) -> str:
    """Return diff after running fix_hunk_headers on it.

    Args:
        diff: a diff

    Returns:
        diff with corrected hunk headers
    """
    diff_lines = diff_clean.DiffLines.from_text(diff)
    diff_clean.fix_hunk_headers(diff_lines)
    return diff_lines.to_text()


def keep_hunks_matching(diff: str, regexp: str) -> str:
    """Return diff after running keep_hunks_matching on it.

    Args:
        diff: a diff
        regexp: a Python regexp, in which "^" and "$" match at the start and end of a line

    Returns:
        diff without the hunks that do not match regexp
    """
    return diff_clean.keep_hunks_matching(diff, re.compile(regexp, re.MULTILINE))


FOO_HEADER = lines("--- a/Foo.java", "+++ b/Foo.java")


class ImportsTest(unittest.TestCase):
    """Tests of removing import and package statements."""

    def test_package_and_blank_lines(self):
        """Removing imports removes package and import lines and the blank lines below them."""
        self.assertEqual(
            remove_imports(
                FOO_HEADER
                + lines(
                    "@@ -1,8 +1,10 @@",
                    "-package a;",
                    "-",
                    "+package b;",
                    "+",
                    " import c.D;",
                    "-import e.F;",
                    "-",
                    "+import g.H;",
                    "+import i.J;",
                    "+  ",
                    "+",
                    " class Foo {",
                    "-  int x;",
                    "+  int y;",
                    " }",
                )
            ),
            FOO_HEADER + lines("@@ -6,3 +8,3 @@", " class Foo {", "-  int x;", "+  int y;", " }"),
        )

    def test_keeps_other_blank_lines(self):
        """Removing imports keeps a blank line that does not follow a same-side import.

        A blank line is retained if its indicator character differs from that of the removed
        import line just above it, or if it follows a context line.
        """
        self.assertEqual(
            remove_imports(
                FOO_HEADER
                + lines("@@ -1,3 +1,4 @@", "-import e.F;", "+", " class Foo {", "+", " }")
            ),
            FOO_HEADER + lines("@@ -2,2 +1,4 @@", "+", " class Foo {", "+", " }"),
        )

    def test_no_newline_marker(self):
        r"""Removing imports deletes the "\ No newline" line of a deleted line."""
        self.assertEqual(
            remove_imports(
                FOO_HEADER
                + lines(
                    "@@ -1,3 +1,1 @@",
                    "-class Foo {}",
                    "+class Bar {}",
                    "-import a.B;",
                    "-",
                    "\\ No newline at end of file",
                )
            ),
            FOO_HEADER + lines("@@ -1,1 +1,1 @@", "-class Foo {}", "+class Bar {}"),
        )

    def test_no_newline_marker_ends_diff(self):
        r"""Deleting a "\ No newline" line that ends the diff leaves a final line terminator.

        The diff has no line terminator after the "\ No newline" line.  After the deletion, the
        remaining hunk has only a context line, so cleaning removes it.
        """
        self.assertEqual(
            remove_imports(
                FOO_HEADER + "@@ -3,2 +3,1 @@\n x\n-import a.B;\n\\ No newline at end of file"
            ),
            FOO_HEADER,
        )

    def test_all_old_lines_deleted(self):
        """Removing imports numbers a side with no remaining lines by the line before."""
        self.assertEqual(
            remove_imports(
                FOO_HEADER
                + lines(
                    "@@ -4,2 +4,3 @@",
                    "-import a.B;",
                    "-import c.D;",
                    "+import e.F;",
                    "+",
                    "+class X {}",
                )
            ),
            FOO_HEADER + lines("@@ -5,0 +6,1 @@", "+class X {}"),
        )

    def test_crlf(self):
        """Removing imports cleans a diff whose lines end with CRLF."""
        self.assertEqual(
            remove_imports(
                FOO_HEADER
                + lines(
                    "@@ -1,3 +1,3 @@",
                    "-import a.B;\r",
                    "-\r",
                    "+import c.D;\r",
                    " class Foo {\r",
                    "+  int y;\r",
                )
            ),
            FOO_HEADER + lines("@@ -3,1 +2,2 @@", " class Foo {\r", "+  int y;\r"),
        )

    def test_stale_line_counts(self):
        """Removing imports cleans every hunk even if a header has a stale line count.

        The first header says that its hunk has 2 new lines, but the hunk has 1.
        """
        self.assertEqual(
            remove_imports(
                FOO_HEADER
                + lines(
                    "@@ -1,3 +1,2 @@",
                    "-import e.F;",
                    "-",
                    " class Foo {",
                    "@@ -10,4 +9,3 @@",
                    " x",
                    "-import z.Z;",
                    "-  int a;",
                    "+  int b;",
                    " y",
                )
            ),
            FOO_HEADER + lines("@@ -12,2 +10,2 @@", "-  int a;", "+  int b;", " y"),
        )

    def test_split_hunk(self):
        """Removing imports splits a hunk so that every line keeps its line number.

        The split comes before the next remaining line on the side, old or new, of a deleted
        line that follows a remaining line on that side, so the added line "+b" stays with the
        removed line "-a".
        """
        self.assertEqual(
            remove_imports(
                FOO_HEADER + lines("@@ -1,4 +1,3 @@", "-a", "-import x.Y;", "+b", " c", "-d", "+e")
            ),
            FOO_HEADER + lines("@@ -1,1 +1,1 @@", "-a", "+b", "@@ -3,2 +2,2 @@", " c", "-d", "+e"),
        )

    def test_split_hunk_new_side(self):
        """Removing imports splits a hunk after a deleted added line, too."""
        self.assertEqual(
            remove_imports(
                FOO_HEADER
                + lines("@@ -1,3 +1,5 @@", "-a", "+b", "+import x.Y;", "+", " c", "-d", "+e")
            ),
            FOO_HEADER + lines("@@ -1,1 +1,1 @@", "-a", "+b", "@@ -2,2 +4,2 @@", " c", "-d", "+e"),
        )

    def test_split_hunk_one_side(self):
        """A hunk that splitting creates can have lines on one side only.

        The first hunk has no new line, so its starting new line number is that of the new line
        that precedes it, which is 0 at the start of the file.
        """
        self.assertEqual(
            remove_imports(
                FOO_HEADER + lines("@@ -1,3 +1,2 @@", "-a", "-import x;", "-b", "+c", "+d")
            ),
            FOO_HEADER + lines("@@ -1,1 +0,0 @@", "-a", "@@ -3,1 +1,2 @@", "-b", "+c", "+d"),
        )

    def test_split_hunk_keeps_identical_pairs(self):
        """Splitting a hunk does not keep a removed line and an identical added line apart.

        Without the deleted import, the old lines and the new lines are the same, so no hunk
        remains.
        """
        self.assertEqual(
            remove_imports(
                FOO_HEADER + lines("@@ -1,3 +1,2 @@", "-a", "-import x.Y;", "-b", "+a", "+b")
            ),
            FOO_HEADER,
        )

    def test_split_hunk_header_suffix(self):
        """Each hunk that splitting creates keeps the text after the header's "@@"."""
        self.assertEqual(
            remove_imports(
                FOO_HEADER
                + lines("@@ -1,4 +1,3 @@ class Foo {", "-a", "-import x.Y;", "+b", " c", "-d", "+e")
            ),
            FOO_HEADER
            + lines(
                "@@ -1,1 +1,1 @@ class Foo {",
                "-a",
                "+b",
                "@@ -3,2 +2,2 @@ class Foo {",
                " c",
                "-d",
                "+e",
            ),
        )

    def test_new_file(self):
        """Removing imports keeps the imports of a file that the diff creates.

        Deleting them would split the hunk into two hunks whose old sides are both "-0,0".
        """
        diff = lines(
            "diff --git a/foo.py b/foo.py",
            "new file mode 100644",
            "--- /dev/null",
            "+++ b/foo.py",
            "@@ -0,0 +1,5 @@",
            '+"""Doc."""',
            "+",
            "+import os",
            "+",
            "+x = os.sep",
        )
        self.assertEqual(remove_imports(diff), diff)

    def test_deleted_file(self):
        """Removing imports keeps the imports of a file that the diff deletes.

        Deleting them would split the hunk into two hunks whose new sides are both "+0,0".
        """
        diff = lines(
            "diff --git a/foo.py b/foo.py",
            "deleted file mode 100644",
            "--- a/foo.py",
            "+++ /dev/null",
            "@@ -1,5 +0,0 @@",
            '-"""Doc."""',
            "-",
            "-import os",
            "-",
            "-x = os.sep",
        )
        self.assertEqual(remove_imports(diff), diff)

    def test_before_first_line(self):
        """Removing imports deletes imports inserted before an existing file's first line.

        In a diff with no context lines, the hunk header of such an insertion,
        "@@ -0,0 +1,2 @@", is the same as that of a file that the diff creates.
        """
        git_header = lines("diff --git a/Foo.java b/Foo.java") + FOO_HEADER
        self.assertEqual(
            remove_imports(
                git_header
                + lines(
                    "@@ -0,0 +1,2 @@",
                    "+import java.util.List;",
                    "+",
                    "@@ -5 +7 @@ class Foo {",
                    "-  int x;",
                    "+  List x;",
                )
            ),
            git_header + lines("@@ -5,1 +7,1 @@ class Foo {", "-  int x;", "+  List x;"),
        )

    def test_imports_come_first(self):
        """Removing imports precedes cleaning.

        Otherwise, cleaning would collapse the removed blank line and the added blank line that
        follow the package statements into a context line, which would remain.
        """
        self.assertEqual(
            remove_imports(
                FOO_HEADER
                + lines("@@ -1,3 +1,3 @@", "-package a;", "-", "+package b;", "+", " class Foo {")
            ),
            FOO_HEADER,
        )

    def test_in_hunk_unmodified(self):
        """remove_imports_in_hunk does not modify a hunk that has no import."""
        diff_lines = diff_clean.DiffLines.from_text(
            FOO_HEADER + lines("@@ -1,2 +1,2 @@", " x", "-a", "+b")
        )
        original = list(diff_lines.lines)
        self.assertEqual(diff_clean.remove_imports_in_hunk(diff_lines.lines, 2), 6)
        self.assertEqual(diff_lines.lines, original)


class FixHunkHeadersTest(unittest.TestCase):
    """Tests of fix_hunk_headers."""

    def test_unified(self):
        """fix_hunk_headers corrects the line counts and keeps the text after the "@@"."""
        self.assertEqual(
            fix_hunk_headers(
                FOO_HEADER + lines("@@ -1,5 +1,1 @@ class Foo {", " x", "-a", "+b", "+c")
            ),
            FOO_HEADER + lines("@@ -1,2 +1,3 @@ class Foo {", " x", "-a", "+b", "+c"),
        )

    def test_omitted_count(self):
        """fix_hunk_headers writes a line count that a header omits."""
        self.assertEqual(
            fix_hunk_headers(FOO_HEADER + lines("@@ -5 +7 @@", "-a", "+b")),
            FOO_HEADER + lines("@@ -5,1 +7,1 @@", "-a", "+b"),
        )

    def test_patch_signature(self):
        """In a git diff, the "-- " line that precedes a patch's signature is not removed."""
        hunk = lines(" x", "-a", "+b", "-- ", "2.43.0")
        self.assertEqual(
            fix_hunk_headers(
                lines("diff --git a/Foo.java b/Foo.java")
                + FOO_HEADER
                + lines("@@ -1,9 +1,9 @@")
                + hunk
            ),
            lines("diff --git a/Foo.java b/Foo.java")
            + FOO_HEADER
            + lines("@@ -1,2 +1,2 @@")
            + hunk,
        )
        self.assertEqual(
            fix_hunk_headers(FOO_HEADER + lines("@@ -1,9 +1,9 @@") + hunk),
            FOO_HEADER + lines("@@ -1,3 +1,2 @@") + hunk,
        )

    def test_context(self):
        """fix_hunk_headers corrects the ending line numbers of a context diff's hunk."""
        self.assertEqual(
            fix_hunk_headers(
                lines(
                    "*** a/Foo.java",
                    "--- b/Foo.java",
                    "***************",
                    "*** 1,9 ****",
                    "  x",
                    "! a",
                    "--- 1,9 ----",
                    "  x",
                    "! b",
                    "+ c",
                )
            ),
            lines(
                "*** a/Foo.java",
                "--- b/Foo.java",
                "***************",
                "*** 1,2 ****",
                "  x",
                "! a",
                "--- 1,3 ----",
                "  x",
                "! b",
                "+ c",
            ),
        )


class KeepHunksMatchingTest(unittest.TestCase):
    """Tests of keep_hunks_matching."""

    DIFF = (
        lines("diff --git a/Foo.java b/Foo.java")
        + FOO_HEADER
        + lines("@@ -1 +1 @@", "-a", "+b", "@@ -5 +5 @@ class Foo {", "-import X;", "+c")
        + lines("diff --git a/Bar.java b/Bar.java", "--- a/Bar.java", "+++ b/Bar.java")
        + lines("@@ -1 +1 @@", "-d", "+e")
    )

    def test_keeps_matching_hunks(self):
        """keep_hunks_matching keeps the matching hunks, and removes an empty file section."""
        self.assertEqual(
            keep_hunks_matching(self.DIFF, "^-import"),
            lines("diff --git a/Foo.java b/Foo.java")
            + FOO_HEADER
            + lines("@@ -5 +5 @@ class Foo {", "-import X;", "+c"),
        )

    def test_matches_header(self):
        """keep_hunks_matching matches the text of a hunk's header."""
        self.assertEqual(
            keep_hunks_matching(self.DIFF, "class Foo"),
            keep_hunks_matching(self.DIFF, "^-import"),
        )

    def test_no_newline_marker(self):
        r"""A "\ No newline at end of file" line belongs to the hunk before it."""
        diff = lines(
            "diff --git a/Foo.java b/Foo.java",
            "--- a/Foo.java",
            "+++ b/Foo.java",
            "@@ -1 +1 @@",
            "-a",
            "\\ No newline at end of file",
            "+b",
        )
        self.assertEqual(keep_hunks_matching(diff, "^\\+b"), diff)
        self.assertEqual(keep_hunks_matching(diff, "^\\+c"), "")


class MarkedDiffTest(unittest.TestCase):
    """Tests for carrying the regrouped lines through a cleaning."""

    def test_clean_twice(self):
        """Cleaning a diff again, with its regrouped lines, does not undo the regrouping."""
        once = diff_clean.clean_marked_diff(
            diff_clean.MarkedDiff((TESTS_DIR / "interleaved.diff").read_text(encoding="utf-8")),
            remove_gitignored=False,
        )
        goal = (TESTS_DIR / "interleaved.goal").read_text(encoding="utf-8")
        self.assertEqual(once.text, goal)
        self.assertEqual(once.regrouped_lines, (8, 19))
        twice = diff_clean.clean_marked_diff(once, remove_gitignored=False)
        self.assertEqual(twice, once)

    def test_clean_again_without_regrouped_lines(self):
        """Cleaning a diff again, without its regrouped lines, merges the "/**" lines."""
        goal = (TESTS_DIR / "interleaved.goal").read_text(encoding="utf-8")
        self.assertEqual(
            clean(goal), goal.replace("-  /**\n", "   /**\n", 1).replace("+  /**\n", "", 1)
        )

    def test_regrouped_lines_shift(self):
        """A regrouped line keeps its mark when removing a file's diff moves it."""
        goal = (TESTS_DIR / "interleaved.goal").read_text(encoding="utf-8")
        removed = lines(
            "diff --git a/build/x b/build/x",
            "--- a/build/x",
            "+++ b/build/x",
            "@@ -1 +1 @@",
            "-a",
            "+b",
        )
        result = diff_clean.clean_marked_diff(
            diff_clean.MarkedDiff(removed + goal, (14, 25)),
            [".*/build/.*"],
            remove_gitignored=False,
        )
        self.assertEqual(result, diff_clean.MarkedDiff(goal, (8, 19)))

    def test_ignores_other_lines(self):
        """A line number that does not name a removed or added "/**" line is ignored."""
        diff = lines("@@ -1,2 +1,2 @@", "-a", "+a", "-b", "+c")
        self.assertEqual(
            diff_clean.clean_marked_diff(
                diff_clean.MarkedDiff(diff, (0, 2, 3, 99)), remove_gitignored=False
            ),
            diff_clean.MarkedDiff(lines("@@ -1,2 +1,2 @@", " a", "-b", "+c")),
        )


class CommandLineTest(unittest.TestCase):
    """Tests that run diff-clean.py as a program."""

    def run_script(self, *args: str, stdin: str = "") -> subprocess.CompletedProcess[str]:
        """Run diff-clean.py.

        Args:
            *args: the command-line arguments
            stdin: the standard input

        Returns:
            the completed process
        """
        return subprocess.run(
            [sys.executable, str(SCRIPT_DIRECTORY / "diff-clean.py"), *args],
            input=stdin,
            capture_output=True,
            encoding="utf-8",
            check=False,
        )

    def test_standard_input(self):
        """The program reads standard input and accepts a regexp that starts with "-"."""
        completed = self.run_script(
            "--keep-gitignored",
            "--remove=-.*",
            stdin=lines("Only in -a: x", "Only in a: y", "-b", "+b"),
        )
        self.assertEqual(completed.returncode, 0, completed.stderr)
        self.assertEqual(completed.stdout, lines("Only in a: y", " b"))

    def test_file(self):
        """The program reads a file named on the command line."""
        completed = self.run_script("--keep-gitignored", str(TESTS_DIR / "interleaved.diff"))
        self.assertEqual(completed.returncode, 0, completed.stderr)
        self.assertEqual(
            completed.stdout, (TESTS_DIR / "interleaved.goal").read_text(encoding="utf-8")
        )

    def test_regrouped_lines(self):
        """The program reads and reports the regrouped lines."""
        goal = (TESTS_DIR / "interleaved.goal").read_text(encoding="utf-8")
        with tempfile.TemporaryDirectory() as directory:
            output = Path(directory) / "regrouped"
            completed = self.run_script(
                "--keep-gitignored",
                f"--regrouped-output={output}",
                str(TESTS_DIR / "interleaved.diff"),
            )
            self.assertEqual(completed.returncode, 0, completed.stderr)
            self.assertEqual(completed.stdout, goal)
            self.assertEqual(output.read_text(encoding="utf-8"), "8\n19\n")
            completed = self.run_script(
                "--keep-gitignored",
                "--regrouped=8,19",
                f"--regrouped-output={output}",
                stdin=goal,
            )
            self.assertEqual(completed.returncode, 0, completed.stderr)
            self.assertEqual(completed.stdout, goal)
            self.assertEqual(output.read_text(encoding="utf-8"), "8\n19\n")

    def test_imports(self):
        """With --imports, the program removes import statements."""
        completed = self.run_script(
            "--keep-gitignored",
            "--imports",
            stdin=FOO_HEADER + lines("@@ -1,2 +1,2 @@", "-import a.B;", "+import c.D;", " x"),
        )
        self.assertEqual(completed.returncode, 0, completed.stderr)
        self.assertEqual(completed.stdout, FOO_HEADER)

    def test_keep_hunks_matching(self):
        """With --keep-hunks-matching, the program removes the other hunks, and only them.

        --ignore-case makes the regexp match case-insensitively.  The program does not collapse
        the identical lines "-x" and "+x".
        """
        diff = FOO_HEADER + lines("@@ -1 +1 @@", "-x", "+x", "@@ -5 +5 @@", "-a", "+b")
        completed = self.run_script("--keep-hunks-matching=^-X", "--ignore-case", stdin=diff)
        self.assertEqual(completed.returncode, 0, completed.stderr)
        self.assertEqual(completed.stdout, FOO_HEADER + lines("@@ -1 +1 @@", "-x", "+x"))
        completed = self.run_script("--keep-hunks-matching=^-X", stdin=diff)
        self.assertEqual(completed.returncode, 0, completed.stderr)
        self.assertEqual(completed.stdout, FOO_HEADER)

    def test_remove_tests(self):
        """With --remove-tests, the program removes test files."""
        diff = lines(
            "diff --git a/src/test/T.java b/src/test/T.java",
            "--- a/src/test/T.java",
            "+++ b/src/test/T.java",
            "@@ -1 +1 @@",
            "-a",
            "+b",
            "diff --git a/src/Tests/U.java b/src/Tests/U.java",
            "--- a/src/Tests/U.java",
            "+++ b/src/Tests/U.java",
            "@@ -1 +1 @@",
            "-a",
            "+b",
        )
        completed = self.run_script("--keep-gitignored", "--remove-tests", stdin=diff)
        self.assertEqual(completed.returncode, 0, completed.stderr)
        self.assertEqual(completed.stdout, diff[diff.index("diff --git a/src/Tests") :])
        completed = self.run_script(
            "--keep-gitignored", "--remove-tests", "--ignore-case", stdin=diff
        )
        self.assertEqual(completed.returncode, 0, completed.stderr)
        self.assertEqual(completed.stdout, "")

    def test_keep_hunks_matching_with_imports(self):
        """The program rejects --keep-hunks-matching together with a cleaning option."""
        for option in ("--imports", "--remove=x", "--remove-tests"):
            completed = self.run_script("--keep-hunks-matching=x", option, stdin="")
            self.assertEqual(completed.returncode, 2)
            self.assertIn("--keep-hunks-matching cannot be used", completed.stderr)

    def test_invalid_regexp(self):
        """The program reports an invalid regexp."""
        completed = self.run_script("--remove=(", stdin="")
        self.assertEqual(completed.returncode, 2)
        self.assertIn("invalid regexp", completed.stderr)

    def test_bytes_that_are_not_utf8(self):
        """The program preserves bytes that are not UTF-8."""
        data = b"--- a/f\n+++ b/f\n@@ -1 +1 @@\n-\xe9\n+\xe9\n-x\n+y\n"
        completed = subprocess.run(
            [sys.executable, str(SCRIPT_DIRECTORY / "diff-clean.py"), "--keep-gitignored"],
            input=data,
            capture_output=True,
            check=False,
        )
        self.assertEqual(completed.returncode, 0, completed.stderr)
        self.assertEqual(completed.stdout, b"--- a/f\n+++ b/f\n@@ -1 +1 @@\n \xe9\n-x\n+y\n")


if __name__ == "__main__":
    unittest.main()
