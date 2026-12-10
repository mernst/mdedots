#!/usr/bin/env python3
"""Clean up a diff, to remove uninteresting changes.

Usage:
  diff-clean.py [--remove=REGEX]... [--remove-tests] [--ignore-case] [--keep-gitignored]
                [--imports] [--regrouped=LINES] [--regrouped-output=FILE] [FILE.diff]
  diff-clean.py --keep-hunks-matching=REGEX [--ignore-case]
                [--regrouped=LINES] [--regrouped-output=FILE] [FILE.diff]

Reads FILE.diff, or standard input if FILE.diff is absent, and writes the
cleaned diff to standard output.  The Emacs command `diff-clean`, in
emacs/diff-clean.el, runs this program on the diff in an Emacs buffer.

The cleaning has two steps, after removing the added and removed import and
package statements if --imports is given (see remove_imports):

 * Remove the diffs of some files:  each file whose name a --remove REGEX
   matches entirely (case-insensitively, with --ignore-case); with
   --remove-tests, each test file, whose name TEST_FILE_REGEXP matches in the
   same way; and, unless --keep-gitignored is given, each file that git
   ignores (see gitignored_filenames).  A filename is relative to the current
   directory.

 * Simplify the remaining diff without changing its meaning (see
   meaning_preserving):  remove trivial diffs, such as hunks or files with
   no differences, and reduce the size of hunks whose removed lines and added
   lines share a prefix or suffix.  These simplifications are useful after
   editing a diff to remove uninteresting changes.

The simplifications include regrouping the interleaved changes that follow a
context line that starts a Javadoc comment, as old text followed by new text.
Cleaning the result again would undo part of that regrouping, unless
--regrouped names the regrouped lines, as --regrouped-output reports them.
"""

import argparse
import dataclasses
import re
import signal
import subprocess
import sys
import unicodedata
from collections.abc import Callable, Collection, Iterable
from pathlib import Path

# The width of a tab stop, which Emacs uses by default to compute indentation.
TAB_WIDTH = 8


###########################################################################
### Removing the diffs of files
###

# Matches the start of a file's diff section:  a "diff" line, git's extended header lines, an
# optional "index" line, and either a "---"/"+++" pair of lines or a "Binary files X and Y
# differ" line, which git writes in place of the "---"/"+++" pair and the hunks for a binary file.
# Group 1 is the text after "--- ", group 2 is the text after "+++ ", and group 3 is the text
# between "Binary files " and " differ".
FILE_SECTION_START = re.compile(
    r"^diff .*\n"
    r"(?:(?:old mode|new mode|new file mode|deleted file mode|copy from|copy to"
    r"|rename from|rename to|similarity index|dissimilarity index) .*\n)*"
    r"(?:index .*\n)?"
    r"(?:--- (.*)\n\+\+\+ (.*)$|Binary files (.*) differ$)",
    re.MULTILINE,
)

# Matches the end of a file's diff section:  the newline before the next line that begins
# neither a diff line, a hunk header, a blank line, nor a "\ No newline at end of file" marker.  A
# blank line is within the diff because editing a diff can strip the leading space from a blank
# context line.
FILE_SECTION_END = re.compile(r"\n[^-+ @\\\n]")

# Matches an "Only in DIR: NAME" line and its line terminator.  Group 1 is "DIR: NAME".
ONLY_IN_LINE = re.compile(r"^Only in (.*)\n?", re.MULTILINE)

# Matches a line such as "Binary files X and Y differ" or "Files X and Y differ", and its line
# terminator.  Diff writes the former for a binary file, and, when it is run with --brief, the
# latter for any file.  Group 1 is "X and Y".
DIFFER_LINE = re.compile(r"^(?:Binary files |Files )(.*) differ$\n?", re.MULTILINE)

# Matches a filename in a diff:  in a "---" or "+++" line (group 1), in an "Only in DIR: NAME"
# line (groups 2 and 3), or in a "Binary files X and Y differ" or "Files X and Y differ" line
# (groups 4 and 5).
DIFF_FILENAME = re.compile(
    r"^(?:--- |\+\+\+ )([^\t\n]+)"
    r"|^Only in (.+): (.+)$"
    r"|^(?:Binary files |Files )(.+) and (.+) differ$",
    re.MULTILINE,
)


@dataclasses.dataclass(frozen=True)
class FileMatcher:
    """A test of whether a filename is one of some filenames or matches one of some regexps."""

    # The regexps.  A filename matches a regexp if the regexp matches it entirely.
    regexps: tuple[re.Pattern[str], ...]
    # The filenames, which are compared literally.  Testing a filename against a long list of
    # filenames is much faster this way than via a regexp for each filename.
    filenames: frozenset[str]

    @classmethod
    def from_regexps_and_filenames(
        cls, regexps: Iterable[str], filenames: Iterable[str], ignore_case: bool = False
    ) -> "FileMatcher":
        """Return a FileMatcher that matches the strings that regexps or filenames match.

        Args:
            regexps: some regexps, in Python syntax, such as ".*/build/.*"
            filenames: some filenames, such as "a/foo.log"
            ignore_case: true if the regexps match case-insensitively; the filenames always
                match case-sensitively

        Returns:
            a FileMatcher for regexps and filenames
        """
        flags = re.IGNORECASE if ignore_case else 0
        return cls(tuple(re.compile(regexp, flags) for regexp in regexps), frozenset(filenames))

    def matches(self, string: str) -> bool:
        """Return true if string is one of self.filenames or matches one of self.regexps entirely.

        Args:
            string: a filename

        Returns:
            true if this matches string
        """
        return string in self.filenames or any(regexp.fullmatch(string) for regexp in self.regexps)

    def matches_diff_filename(self, text: str) -> bool:
        """Return true if this matches the filename in text, which follows "--- " or "+++ ".

        Diff writes a tab and a timestamp after the filename, and git writes nothing after it,
        but a filename can contain a tab; so the filename is any prefix of text that ends before
        a tab, or all of text.

        Args:
            text: the text that follows "--- " or "+++ " on a line of a diff

        Returns:
            true if this matches a filename in text
        """
        if self.matches(text):
            return True
        return any(self.matches(text[: tab.start()]) for tab in re.finditer(r"\t", text))

    def matches_differ_line(self, text: str) -> bool:
        """Return true if this matches either of the two filenames in text.

        Because a filename can contain " and ", this tries every way of splitting text into two
        filenames.

        Args:
            text: the text between "files " and " differ", such as "X and Y"

        Returns:
            true if this matches a filename in text
        """
        start = 0
        while (index := text.find(" and ", start)) != -1:
            if self.matches(text[:index]) or self.matches(text[index + len(" and ") :]):
                return True
            start = index + 1
        return False


def remove_files(diff: str, matcher: FileMatcher) -> str:
    """Return diff without the diffs of the files that matcher matches.

    Removes the diff section of each file whose name in its "---" or "+++" line, or in its
    "Binary files X and Y differ" line, matcher matches; and each "Only in DIR: NAME", "Binary
    files X and Y differ", or "Files X and Y differ" line that names a file that matcher
    matches.

    Args:
        diff: a diff
        matcher: the files to remove

    Returns:
        diff without the diffs of the files that matcher matches
    """
    if not matcher.regexps and not matcher.filenames:
        return diff

    # Remove the diff sections.  The text that is kept accumulates in kept, rather than diff
    # being rebuilt for each removal, which would take time proportional to the size of diff
    # times the number of removals.  diff[:copied] has been either copied to kept or removed.
    # Each nonempty element of kept consists of whole lines.
    kept: list[str] = []
    copied = 0
    pos = 0
    while (match := FILE_SECTION_START.search(diff, pos)) is not None:
        if match[3] is not None:
            remove = matcher.matches_differ_line(match[3])
        else:
            remove = matcher.matches_diff_filename(match[1]) or matcher.matches_diff_filename(
                match[2]
            )
        if not remove:
            pos = match.end()
            continue
        begin = match.start()
        end_match = FILE_SECTION_END.search(diff, match.end())
        end = len(diff) if end_match is None else end_match.start() + 1
        if begin > copied:
            kept.append(diff[copied:begin])
        copied = pos = end
        # The removal joins the last kept line to the text after the removed section.  If that
        # line starts with "diff ", it can now start a file section, so the search resumes at
        # it.  This is rare, so rebuilding diff, which takes time proportional to its size, is
        # acceptable here.
        if kept:
            last_line_start = kept[-1].rfind("\n", 0, -1) + 1
            if kept[-1].startswith("diff ", last_line_start):
                diff = kept[-1][last_line_start:] + diff[end:]
                if last_line_start == 0:
                    kept.pop()
                else:
                    kept[-1] = kept[-1][:last_line_start]
                copied = pos = 0
    kept.append(diff[copied:])
    diff = "".join(kept)

    # An "Only in DIR: NAME" line puts ": " in place of the last "/" directory separator, so
    # neither a regexp nor a filename of matcher matches it; colon_matcher adjusts for that.  A
    # regexp that ends in ".*" can match an "Only in " line directly, because the ".*" absorbs
    # the ": ".
    colon_matcher = FileMatcher(
        tuple(
            re.compile(file_regexp_to_colon_regexp(regexp.pattern), regexp.flags)
            for regexp in matcher.regexps
        ),
        frozenset(file_name_to_colon_name(filename) for filename in matcher.filenames),
    )
    diff = ONLY_IN_LINE.sub(
        lambda m: "" if matcher.matches(m[1]) or colon_matcher.matches(m[1]) else m[0], diff
    )

    # Unlike git, diff writes these lines outside any file's diff section, so the loop above
    # does not remove them.  This runs after that loop, so that a line within a section that the
    # loop removes is not removed on its own, which would orphan the "diff" and "index" lines
    # above it.
    return DIFFER_LINE.sub(lambda m: "" if matcher.matches_differ_line(m[1]) else m[0], diff)


def file_regexp_to_colon_regexp(regexp: str) -> str:
    """Return a regexp that is like regexp but matches the names in "Only in DIR: NAME" lines.

    Changes the last "/" in regexp to ": ", which is what an "Only in " line writes in place of
    the last directory separator.  If regexp ends in "/.*", as in ".*/build/.*", the result also
    matches the line for the directory itself, as in "Only in proj: build".  The result is
    anchored at the end:  otherwise ".*: build" would match "proj: buildSrc".

    Args:
        regexp: a regexp, in Python syntax, that matches a filename such as "proj/build/x"

    Returns:
        a regexp that matches the same filename as "proj/build: x"
    """
    last_slash = re.search(r"/[^/]*\Z", regexp)
    result = (
        regexp
        if last_slash is None
        else regexp[: last_slash.start()] + ": " + regexp[last_slash.start() + 1 :]
    )
    if regexp.endswith("/.*"):
        return f"(?:{result})|(?:{file_regexp_to_colon_regexp(regexp[: -len('/.*')])})"
    return result


def file_name_to_colon_name(filename: str) -> str:
    """Return filename with its last "/" changed to ": ", as an "Only in " line writes it.

    Args:
        filename: a filename, such as "proj/build"

    Returns:
        the name as an "Only in " line writes it, such as "proj: build"
    """
    head, slash, tail = filename.rpartition("/")
    return f"{head}: {tail}" if slash else filename


###########################################################################
### Files that git ignores
###


def gitignored_filenames(diff: str) -> set[str]:
    """Return the filenames in diff that git ignores.

    Each is a filename as it appears in diff, except that a file named by an "Only in DIR: NAME"
    line is returned as "DIR/NAME".  A file is ignored if `git check-ignore` reports it in the
    repository that contains it.  Therefore, a file that git tracks is not ignored even if an
    ignore rule matches it, and a file in no git repository is not ignored.  The files can be in
    different repositories, as when diffing two checkouts.  gitignored_pathname describes how a
    filename in diff is mapped to a file on disk.

    Args:
        diff: a diff

    Returns:
        the filenames in diff that git ignores
    """
    diff_names: list[str] = []
    for match in DIFF_FILENAME.finditer(diff):
        if match[1] is not None:
            diff_names.append(match[1])
        elif match[2] is not None:
            diff_names.append(f"{match[2]}/{match[3]}")
        else:
            diff_names.extend((match[4], match[5]))

    # A map from a directory to a map from a basename to the filenames, as they appear in diff,
    # of the files with that basename.  Git runs once per directory rather than once per file,
    # because starting a process is much more expensive than testing one more file.  Two
    # filenames in diff can name the same file on disk, as git's "a/foo" and "b/foo" do.
    by_directory: dict[Path, dict[str, list[str]]] = {}
    for diff_name in diff_names:
        pathname = gitignored_pathname(diff_name)
        if pathname is not None:
            by_directory.setdefault(pathname.parent, {}).setdefault(pathname.name, []).append(
                diff_name
            )

    result: set[str] = set()
    for directory, by_basename in by_directory.items():
        for basename in gitignored_basenames(directory, by_basename):
            result.update(by_basename.get(basename, ()))
    return result


def gitignored_pathname(diff_name: str) -> Path | None:
    """Return the pathname on disk of diff_name.

    Git writes filenames with an "a/" or "b/" prefix, and "diff -r" writes them with the
    compared directory as a prefix, so diff_name without its first component is also a
    candidate.  An existing file is preferred, and otherwise a file in an existing directory,
    because git can report whether a nonexistent file would be ignored but must be run in a
    directory that exists.

    Args:
        diff_name: a filename that appears in a diff, relative to the current directory, such
            as "a/src/Foo.java"

    Returns:
        the absolute pathname of diff_name, or None if diff_name is "/dev/null" (which git
        writes for a created or deleted file) or if neither candidate is in an existing
        directory
    """
    if diff_name == "/dev/null":
        return None
    # A "~" in diff_name is part of a filename, as in "~$Report.docx", because the shell
    # expands a "~" before diff or git sees it.
    candidates = [Path(diff_name).absolute()]
    # A diff_name that has only one component has no prefix.
    prefix = re.match(r"[^/]+/", diff_name)
    if prefix is not None:
        candidates.append(Path(diff_name[prefix.end() :]).absolute())
    for candidate in candidates:
        if candidate.exists():
            return candidate
    # No candidate exists, as when the diff deletes a file.
    for candidate in candidates:
        if candidate.parent.is_dir():
            return candidate
    return None


def gitignored_basenames(directory: Path, basenames: Iterable[str]) -> list[str]:
    """Return the elements of basenames that git ignores.

    Args:
        directory: a directory
        basenames: the names of files in directory

    Returns:
        the elements of basenames that git ignores, or the empty list if directory does not
        exist or is not in a git repository
    """
    if not directory.is_dir():
        return []
    # Git exits with status 1 if no file is ignored, and with status 128 on an error such as
    # directory not being in a git repository.  In every case its standard output is exactly the
    # ignored files, so the exit status need not be examined.  Its standard error is discarded,
    # to keep messages such as "fatal: not a git repository" out of the result.  With -z, git
    # neither quotes a name that contains an unusual character nor splits a name at a newline.
    completed = subprocess.run(
        ["git", "check-ignore", "-z", "--stdin"],
        cwd=directory,
        input="".join(basename + "\0" for basename in basenames),
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
        encoding="utf-8",
        errors="surrogateescape",
        check=False,
    )
    return [basename for basename in completed.stdout.split("\0") if basename]


###########################################################################
### Meaning-preserving simplifications
###

# These simplifications are never applicable to a diff created by the diff program, but editing a
# diff, or removing the diffs of files, can make them applicable.

# Marks a regrouped line (see Line.regrouped) in the text of a diff, at the end of the line.  It is
# a lone surrogate, which decoding bytes with the "surrogateescape" error handler never produces,
# so it does not occur in a diff that this program reads.
REGROUPED_MARK = "\ud800"

# Matches a line that regroup_interleaved can mark as regrouped:  a removed or added line that
# consists of "/**" and whitespace, such as "-  /**".
REGROUPED_LINE = re.compile(r"[-+][ \t]*/\*\*[ \t]*")


@dataclasses.dataclass(frozen=True)
class MarkedDiff:
    """A diff and the line numbers of its regrouped lines.

    A regrouped line is the first removed line or the first added line of a region that
    regroup_interleaved regrouped.  collapse_identical_lines leaves such a line alone, so
    cleaning the diff again does not undo the regrouping.
    """

    text: str
    # The line numbers, starting at 1, of the regrouped lines of text, such as (5, 12).
    regrouped_lines: tuple[int, ...] = ()

    @classmethod
    def from_marked_text(cls, text: str) -> "MarkedDiff":
        """Return the MarkedDiff whose lines that end with REGROUPED_MARK are regrouped.

        Args:
            text: a diff, in which REGROUPED_MARK marks the regrouped lines

        Returns:
            text without the marks, and the line numbers of its regrouped lines
        """
        regrouped_lines = tuple(
            number
            for number, line in enumerate(text.split("\n"), start=1)
            if line.endswith(REGROUPED_MARK)
        )
        return cls(text.replace(REGROUPED_MARK, ""), regrouped_lines)

    def to_marked_text(self) -> str:
        """Return self.text, with REGROUPED_MARK at the end of each regrouped line.

        A line number that does not name a line that REGROUPED_LINE matches is ignored.

        Returns:
            self.text, in which REGROUPED_MARK marks the regrouped lines
        """
        lines = self.text.split("\n")
        for number in self.regrouped_lines:
            if 1 <= number <= len(lines) and REGROUPED_LINE.fullmatch(lines[number - 1]):
                lines[number - 1] += REGROUPED_MARK
        return "\n".join(lines)


def meaning_preserving(diff: str) -> str:
    """Return diff after simplifications that do not change its meaning.

    Args:
        diff: a diff

    Returns:
        the simplified diff
    """
    return MarkedDiff.from_marked_text(meaning_preserving_marked(diff)).text


def meaning_preserving_marked(diff: str) -> str:
    """Return diff after simplifications that do not change its meaning.

    Args:
        diff: a diff, in which REGROUPED_MARK can mark the regrouped lines

    Returns:
        the simplified diff, in which REGROUPED_MARK marks the regrouped lines
    """
    diff = realign_hunks(diff)
    diff = concatenate_hunks(diff)
    lines = DiffLines.from_text(diff)
    collapse_and_regroup(lines)
    return remove_empty_parts(lines.to_marked_text())


def collapse_and_regroup(lines: "DiffLines") -> None:
    """Run collapse_identical_lines and regroup_interleaved on lines until neither changes it.

    Each of them can create text that the other one changes.  The iteration terminates:  each
    regrouping turns a context line that starts a Javadoc comment into a removed line and an
    added line that collapse_identical_lines leaves alone, and collapse_identical_lines creates
    such a context line only from a removed line and an added line that no regrouping created.

    Args:
        lines: a diff, which this changes
    """
    while True:
        collapsed = collapse_identical_lines(lines)
        regrouped = regroup_interleaved(lines)
        if not (collapsed or regrouped):
            return


@dataclasses.dataclass
class Line:
    """A line of a diff, without its line terminator."""

    text: str
    # True if regroup_interleaved wrote this line as the first removed line or the first added
    # line of a region.  collapse_identical_lines leaves alone a match that contains such a
    # line.
    regrouped: bool = False

    @property
    def indicator(self) -> str:
        """The indicator character, which is the first character, or "" for an empty line."""
        return self.text[:1]


@dataclasses.dataclass
class DiffLines:
    """A diff, as a list of lines."""

    lines: list[Line]
    # True if the last line has a line terminator.
    final_newline: bool

    @classmethod
    def from_text(cls, text: str) -> "DiffLines":
        """Return the lines of text.

        Args:
            text: a diff, in which REGROUPED_MARK can mark the regrouped lines

        Returns:
            the lines of text
        """
        parts = text.split("\n")
        final_newline = parts[-1] == ""
        if final_newline:
            parts.pop()
        return cls(
            [
                Line(part[:-1], regrouped=True) if part.endswith(REGROUPED_MARK) else Line(part)
                for part in parts
            ],
            final_newline,
        )

    def to_text(self) -> str:
        """Return the text of self.

        Returns:
            the text of self
        """
        text = "\n".join(line.text for line in self.lines)
        return text + "\n" if self.lines and self.final_newline else text

    def to_marked_text(self) -> str:
        """Return the text of self, in which REGROUPED_MARK marks the regrouped lines.

        Returns:
            the text of self
        """
        text = "\n".join(
            line.text + REGROUPED_MARK if line.regrouped else line.text for line in self.lines
        )
        return text + "\n" if self.lines and self.final_newline else text

    def has_newline(self, index: int) -> bool:
        """Return true if the line at index has a line terminator.

        Args:
            index: the index of a line

        Returns:
            true if the line at index has a line terminator
        """
        return index < len(self.lines) - 1 or self.final_newline


def realign_hunks(diff: str) -> str:
    r"""Return diff with each run of added or removed lines shifted earlier, when possible.

    A run can be shifted when it contains a line that consists of its indicator character alone,
    which is a blank added or removed line, and its lines after the last such line are
    identical to the context lines that precede the run.  The shifted run ends at that blank
    line, which groups the changed lines more meaningfully.

    A run is a maximal run of added lines or of removed lines, each with a line terminator,
    that is followed by a line that is neither an added line, a removed line, nor a "\ No
    newline at end of file" line.  It is also preceded by a line that is neither an added nor a
    removed line.  An empty line, which is a blank context line, does not count as the
    preceding line; the line after it does, even if that line is an added or removed line, and
    then the run starts after it.  So, in the lines "", "+a", "+b", "+c", " d", the run is
    "+b", "+c".

    Args:
        diff: a diff, in which REGROUPED_MARK can mark the regrouped lines

    Returns:
        diff, with the runs shifted
    """
    # lines[index] has a line terminator if index < len(lines) - 1.
    lines = diff.split("\n")
    terminated = len(lines) - 1
    index = 0
    while index < terminated:
        # The line that precedes the run.
        if lines[index][:1] in ("-", "+") or (lines[index] == "" and index + 1 >= terminated):
            index += 1
            continue
        begin = index + 2 if lines[index] == "" else index + 1
        indicator = lines[begin][:1]
        if indicator not in ("-", "+"):
            index += 1
            continue
        end = begin
        while end < terminated and lines[end][:1] == indicator:
            end += 1
        # The run must be followed by a character that is neither "-" nor "+", which can be the
        # line terminator of an empty line.  It must not be "\" either:  a "\ No newline at end
        # of file" line describes the last line of the run, which the shift turns into a context
        # line.
        if lines[end][:1] in ("-", "+", "\\") or (end == terminated and lines[end] == ""):
            index += 1
            continue
        realign_run(lines, begin, end)
        index = end
    return "\n".join(lines)


def realign_run(lines: list[str], begin: int, end: int) -> None:
    """Shift the run lines[begin:end] earlier, if possible.

    See realign_hunks.

    Args:
        lines: the lines of a diff, without line terminators, which this changes
        begin: the index of the first line of a run of added lines or of removed lines
        end: the index of the line after the run
    """
    indicator = lines[begin][0]
    blank = end - 1
    while blank >= begin and lines[blank].removesuffix(REGROUPED_MARK) != indicator:
        blank -= 1
    if blank < begin:
        return
    # The lines after the blank line move, and as many context lines before the run become part
    # of it.  At least one line precedes those context lines.
    count = end - 1 - blank
    if count == 0 or begin - count < 1:
        return
    for offset in range(count):
        moved = lines[blank + 1 + offset].removesuffix(REGROUPED_MARK)
        if lines[begin - count + offset].removesuffix(REGROUPED_MARK) != " " + moved[1:]:
            return
    for offset in range(count):
        lines[begin - count + offset] = indicator + lines[begin - count + offset][1:]
        lines[blank + 1 + offset] = " " + lines[blank + 1 + offset][1:]


def concatenate_hunks(diff: str) -> str:
    """Return diff with each two changes that are separated only by punctuation merged.

    Args:
        diff: a diff

    Returns:
        diff, with the changes merged
    """
    diff = concatenate_hunks_with_indicator(diff, "+")
    return concatenate_hunks_with_indicator(diff, "-")


# The size, in characters, at which concatenate_hunks_with_indicator starts looking for the end
# of a segment of a diff.
CONCATENATE_SEGMENT_SIZE = 10000


def concatenate_hunks_with_indicator(diff: str, indicator: str) -> str:
    """Return diff with each two runs of lines that are separated only by punctuation merged.

    The runs consist of lines that start with indicator, and the context lines between them
    contain only brackets, braces, parentheses, "*", and whitespace.  Those context lines
    become part of the merged run, and they also appear with the opposite indicator character:
    before the first run for "+", where they belong to the old text, and after the second run
    for "-", where they belong to the new text.

    Args:
        diff: a diff
        indicator: "+" or "-"

    Returns:
        diff, with the runs merged
    """
    escaped = re.escape(indicator)
    # For "-", the first character after the second run cannot be "\":  a "\ No newline at end
    # of file" line describes the line before it, and the merge would insert added lines before
    # the "\" line.  For "+", the merge inserts lines before the first run, so the "\" line still
    # follows the last added line.
    cannot_follow = escaped + ("\\\\" if indicator == "-" else "")
    regexp = re.compile(
        # The line before the first run, which can be empty.
        rf"^(?!{escaped}).*\n"
        rf"((?:{escaped}.*\n)+)"
        r"(?: [\]\[(){}* \t\n\r]*\n)+"
        rf"((?:{escaped}.*\n)+)"
        # The first character after the second run.
        rf"[^{cannot_follow}]",
        re.MULTILINE,
    )
    # Each merge rebuilds the text that it is applied to, which takes time proportional to the
    # size of that text.  To keep the total time linear in the size of diff, this merges within
    # segments of about CONCATENATE_SEGMENT_SIZE characters, which overlap at a barrier line.  A
    # barrier line does not start with indicator and contains a character that the punctuation
    # lines cannot contain, so a barrier line can be the line before a merged run or the line
    # after it, but no merge changes a barrier line or spans one.  Therefore, merging within
    # each segment has the same result as merging within all of diff.
    barrier = re.compile(rf"^(?!{escaped}).*[^\]\[(){{}}* \t\r\n].*\n", re.MULTILINE)
    merged: list[str] = []
    segment_start = 0
    while (
        segment_end := barrier.search(diff, segment_start + CONCATENATE_SEGMENT_SIZE)
    ) is not None:
        segment = concatenate_runs(diff[segment_start : segment_end.end()], indicator, regexp)
        # The barrier line starts the next segment.
        merged.append(segment[: len(segment) - (segment_end.end() - segment_end.start())])
        segment_start = segment_end.start()
    merged.append(concatenate_runs(diff[segment_start:], indicator, regexp))
    return "".join(merged)


def concatenate_runs(text: str, indicator: str, regexp: re.Pattern[str]) -> str:
    """Return text with each two runs of lines that regexp matches merged.

    See concatenate_hunks_with_indicator.

    Args:
        text: some lines of a diff
        indicator: "+" or "-"
        regexp: the regexp, which concatenate_hunks_with_indicator builds, that matches the line
            before two runs of lines that start with indicator, the runs (groups 1 and 2), the
            punctuation lines between them, and the first character after them

    Returns:
        text, with the runs merged
    """
    opposite = {"+": "-", "-": "+"}[indicator]
    pos = 0
    while (match := regexp.search(text, pos)) is not None:
        change1_begin = match.start(1)
        punctuation_begin = match.end(1)
        punctuation_end = match.start(2)
        change2_end = match.end(2)
        punctuation = text[punctuation_begin:punctuation_end]
        text = (
            text[:punctuation_begin]
            + change_indicator(punctuation, " ", indicator)
            + text[punctuation_end:]
        )
        insertion_point = change1_begin if indicator == "+" else change2_end
        text = (
            text[:insertion_point]
            + change_indicator(punctuation, " ", opposite)
            + text[insertion_point:]
        )
        # Resume at the start of the line that precedes the merged runs.
        pos = text.rfind("\n", 0, change1_begin - 1) + 1
    return text


def change_indicator(text: str, old_indicator: str, new_indicator: str) -> str:
    """Return text with each line's indicator character old_indicator changed to new_indicator.

    A line whose indicator character is not old_indicator is unchanged.

    Args:
        text: some lines of a diff
        old_indicator: the indicator character to change, such as " "
        new_indicator: another indicator character, such as "+"

    Returns:
        text with the indicator characters changed
    """
    return re.sub("^" + re.escape(old_indicator), new_indicator, text, flags=re.MULTILINE)


# The rules of collapse_identical_lines.  Each is a regexp and its replacement.  In each regexp,
# group 1 is the text of the identical lines.  There is no rule for "the last removed line is
# identical to the first added line":  the rule for "the first removed line is identical to the
# first added line" already covers it.
COLLAPSE_RULES = (
    # The first two lines are identical (one removed, one added).
    (re.compile(r"^-(.*)\n\+\1\n", re.MULTILINE), r" \1\n"),
    # The first removed line is identical to the first added line.
    (re.compile(r"^-(.*)\n((-.*\n)+)\+\1\n", re.MULTILINE), r" \1\n\2"),
    # The last removed line is identical to the last added line.
    (re.compile(r"^-(.*)\n((\+.*\n)+)\+\1\n", re.MULTILINE), r"\2 \1\n"),
)


def collapse_identical_lines(lines: DiffLines, keep: Callable[[str], bool] | None = None) -> bool:
    """Collapse each removed line and identical added line of lines into a context line.

    This simplifies each hunk whose removed lines and added lines share a prefix or suffix.
    It leaves alone the lines that regroup_interleaved creates.  Otherwise, it would turn the
    "/**" lines at the start of the regrouped old text and new text into a context line, and
    then regroup_interleaved would regroup the lines again.

    Args:
        lines: a diff, which this changes
        keep: a function that takes the text of a removed line and an identical added line,
            without the indicator character, such as "int x;", and returns true if this leaves
            the two lines alone; or None to collapse every such pair of lines

    Returns:
        true if this changed lines
    """
    changed = False
    result: list[Line] = []
    index = 0
    while index < len(lines.lines):
        if lines.lines[index].indicator not in ("-", "+"):
            result.append(lines.lines[index])
            index += 1
            continue
        # A match of a rule contains only removed and added lines, so the rules can be applied
        # to each maximal run of such lines separately.
        run_end = index
        while run_end < len(lines.lines) and lines.lines[run_end].indicator in ("-", "+"):
            run_end += 1
        run = lines.lines[index:run_end]
        # A "\ No newline at end of file" line means that the line before it has no line
        # terminator in the file.
        final_newline = (
            lines.lines[run_end].indicator != "\\"
            if run_end < len(lines.lines)
            else lines.final_newline
        )
        run_result = collapse_identical_lines_in_run(run, final_newline, keep)
        if run_result is None:
            result.extend(run)
        else:
            result.extend(run_result)
            changed = True
        index = run_end
    lines.lines = result
    return changed


def collapse_identical_lines_in_run(
    run: list[Line], final_newline: bool, keep: Callable[[str], bool] | None = None
) -> list[Line] | None:
    """Return run after collapsing each removed line and identical added line into a context line.

    Args:
        run: a list of removed and added lines
        final_newline: true if the last line of run has a line terminator, both in the diff and
            in the file that it comes from
        keep: as for collapse_identical_lines

    Returns:
        the collapsed lines, or None if no lines were collapsed
    """
    text = "".join(line.text + "\n" for line in run)
    if not final_newline:
        text = text[:-1]
    # The offsets in text of the starts of the regrouped lines.
    regrouped = []
    offset = 0
    for line in run:
        if line.regrouped:
            regrouped.append(offset)
        offset += len(line.text) + 1

    changed = False
    for regexp, replacement in COLLAPSE_RULES:
        pos = 0
        while (match := regexp.search(text, pos)) is not None:
            if any(match.start() <= start < match.end() for start in regrouped) or (
                keep is not None and keep(match[1])
            ):
                # Leave the match alone, and resume at the next line.
                newline = text.find("\n", match.start())
                pos = len(text) if newline == -1 else newline + 1
                continue
            new_text = match.expand(replacement)
            delta = len(new_text) - (match.end() - match.start())
            text = text[: match.start()] + new_text + text[match.end() :]
            regrouped = [start + delta if start >= match.end() else start for start in regrouped]
            changed = True
            # The replacement can create a match that starts before it.  A match consists of
            # removed and added lines only, so it starts no earlier than the run of such lines
            # that precedes the replacement.
            pos = match.start()
            while pos > 0:
                previous = text.rfind("\n", 0, pos - 1) + 1
                if text[previous] not in "-+":
                    break
                pos = previous
    if not changed:
        return None

    if final_newline:
        text = text[:-1]
    result = []
    offset = 0
    regrouped_set = set(regrouped)
    for line_text in text.split("\n"):
        result.append(Line(line_text, offset in regrouped_set))
        offset += len(line_text) + 1
    return result


# Matches a context line that starts a Javadoc comment, such as "   /**".  Each such context line
# that is followed by a removed or added line starts a region for regroup_interleaved.
REGROUP_TRIGGER = re.compile(r" [ \t]*/\*\*[ \t]*")

# Matches, at the start of a line, the header of a hunk of a unified diff.  An example is
# "@@ -10,7 +12,8 @@", whose hunk has 7 old lines starting at line 10 of the old file and 8 new
# lines starting at line 12 of the new file.  Group "old" is the number of old lines, and group
# "new" is the number of new lines.  Each of those groups is absent, as in "@@ -10 +12,2 @@",
# when its number is 1.  Group "old_start" is the starting line number in the old file, and
# group "new_start" is the starting line number in the new file.
UNIFIED_HUNK_HEADER = re.compile(
    r"@@ -(?P<old_start>\d+)(?:,(?P<old>\d+))? \+(?P<new_start>\d+)(?:,(?P<new>\d+))? @@"
)

# Matches a context line that consists of a closing brace or the end of a comment.  The closing
# brace "}" can be followed by closing parentheses, closing brackets, commas, and semicolons, as
# in "   });", "   },", or "   }))".  The end of a comment is "*/", as in "    */".
REGROUP_CLOSING_LINE = re.compile(r" [ \t]*(?:\}[\]),;]*|\*/)[ \t\r]*")

# The Unicode general categories of the characters that Emacs's regexp class [:alnum:] matches:
# letters, marks, and numbers that are not other numbers, such as "½".
ALNUM_CATEGORIES = frozenset(["Lu", "Ll", "Lt", "Lm", "Lo", "Mn", "Mc", "Me", "Nl", "Nd"])


def is_regroup_filler(line: Line) -> bool:
    """Return true if line is a context line that has no letter or digit.

    Examples are "    */", "   }", and a blank line.  A blank context line can be empty,
    because editing a diff can strip the leading space from it.

    Args:
        line: a line of a diff

    Returns:
        true if line is a context line that has no letter or digit
    """
    return line.text == "" or (
        line.indicator == " "
        and not any(unicodedata.category(char) in ALNUM_CATEGORIES for char in line.text)
    )


def indentation(text: str) -> int:
    """Return the column of the first character of text that is neither a space nor a tab.

    Args:
        text: a line, without its line terminator

    Returns:
        the indentation of text
    """
    column = 0
    for char in text:
        if char == " ":
            column += 1
        elif char == "\t":
            column += TAB_WIDTH - column % TAB_WIDTH
        else:
            break
    return column


def hunk_remaining_counts(lines: list[Line], index: int) -> tuple[int, int] | None:
    """Return the numbers of old and new lines of the hunk that start at lines[index].

    The result's first element counts the context and removed lines from lines[index] to the
    end of the hunk, and its second element counts the context and added lines.  It is computed
    from the line counts in the hunk's header.

    Args:
        lines: the lines of a diff
        index: the index of a line in lines

    Returns:
        the numbers of old and new lines, or None if lines[index] is not in a hunk of a unified
        diff; an example is a hunk of a combined diff, whose header starts with "@@@" and which
        has an indicator column for each parent of a merge
    """
    header = index - 1
    while header >= 0 and not lines[header].text.startswith("@@"):
        header -= 1
    if header < 0:
        return None
    match = UNIFIED_HUNK_HEADER.match(lines[header].text)
    if match is None:
        return None
    old = 1 if match["old"] is None else int(match["old"])
    new = 1 if match["new"] is None else int(match["new"])
    for line in lines[header + 1 : index]:
        # An empty line is a blank context line.
        if line.indicator in (" ", "-", ""):
            old -= 1
        if line.indicator in (" ", "+", ""):
            new -= 1
    return old, new


def regroup_interleaved(diff_lines: DiffLines) -> bool:
    r"""Regroup the changes that follow each context line that starts a Javadoc comment.

    A region starts at a context line that consists of "/**" and that is followed by a removed
    or added line.  The region extends through the hunk's removed lines, added lines, and
    context lines that have no letter or digit, such as "   }" and "    */".  It ends at the
    last removed or added line before a context line that has a letter or digit, or before the
    end of the hunk.  The end of the hunk is computed from the line counts in its header, and a
    hunk without such a header, such as a hunk of a combined diff, is left alone.

    If a context line separates two of the region's changes, then the changes are likely to be
    unrelated, and they share only short lines such as "    */"; showing them interleaved is
    confusing.  So, replace the region by all of its old text as removed lines, followed by all
    of its new text as added lines.  The region then also takes in the context lines that
    consist of a closing brace or the end of a comment, such as "   }", "   });", or "    */",
    that immediately follow its last removed or added line, so that the old text and the new
    text each end with the braces and the "*/" that close them; REGROUP_CLOSING_LINE matches
    those lines.  The run of such lines stops before the first one that is indented less than
    the "/**" line, because such a line closes a construct that encloses the documented code,
    such as a class or an enclosing comment, and it belongs to neither text.  The "*/" that ends
    the Javadoc comment is indented more than the "/**" line, so the run takes it in.  Each
    context line of the region, including the "/**" line, appears in both.  A "\ No newline at
    end of file" line just after the region stays with the line that precedes it, and it appears
    in both if that line is a context line.

    The first removed line and the first added line, which are the "/**" lines, are marked as
    regrouped, so that collapse_identical_lines leaves the regrouped lines alone.

    Args:
        diff_lines: a diff, which this changes

    Returns:
        true if this changed diff_lines
    """
    lines = diff_lines.lines
    changed = False
    index = 0
    while index < len(lines):
        if not (
            index + 1 < len(lines)
            and REGROUP_TRIGGER.fullmatch(lines[index].text)
            and lines[index + 1].indicator in ("-", "+")
        ):
            index += 1
            continue
        counts = hunk_remaining_counts(lines, index)
        if counts is None or counts[0] <= 0 or counts[1] <= 0:
            index += 1
            continue
        region = find_regroup_region(lines, index, counts)
        if region is None:
            index += 1
            continue
        old_lines: list[Line] = []
        new_lines: list[Line] = []
        # The indicator character of the previous line.
        previous_indicator = None
        for line in lines[index:region]:
            # An empty line is a blank context line.
            indicator = line.indicator or " "
            if indicator == "\\":
                # A "\ No newline at end of file" line belongs to the line before it.
                if previous_indicator in (" ", "-"):
                    old_lines.append(Line(line.text, line.regrouped))
                if previous_indicator in (" ", "+"):
                    new_lines.append(Line(line.text, line.regrouped))
            else:
                text = line.text[1:]
                # The indicator character of a regrouped line is new, so a line that consists
                # of its indicator character alone is no longer regrouped.
                regrouped = line.regrouped and text != ""
                if indicator in (" ", "-"):
                    old_lines.append(Line("-" + text, regrouped))
                if indicator in (" ", "+"):
                    new_lines.append(Line("+" + text, regrouped))
            previous_indicator = indicator
        old_lines[0].regrouped = True
        new_lines[0].regrouped = True
        if region == len(lines):
            # Each regrouped line gets a line terminator.
            diff_lines.final_newline = True
        lines[index:region] = old_lines + new_lines
        index += len(old_lines) + len(new_lines)
        changed = True
    return changed


def find_regroup_region(lines: list[Line], begin: int, counts: tuple[int, int]) -> int | None:
    """Return the end of the region that starts at lines[begin], if its changes are interleaved.

    See regroup_interleaved.

    Args:
        lines: the lines of a diff
        begin: the index of a context line that consists of "/**"
        counts: the numbers of old and new lines of the hunk that start at lines[begin]

    Returns:
        the index of the line after the region, or None if no context line separates two of
        the region's changes
    """
    region_indentation = indentation(lines[begin].text)
    # The index of the line after the region's last removed or added line.
    region_end = None
    # The index of the line after the run of context lines that REGROUP_CLOSING_LINE matches, that
    # immediately follows region_end, and that is indented at least as much as the "/**" line;
    # or None if there is no such line.
    closing_lines_end = None
    # The numbers of old and new lines of the hunk after the current line.
    old_remaining = counts[0] - 1
    new_remaining = counts[1] - 1
    # True if the region has a context line after a change.
    context_after_change = False
    # True if a context line separates two of the region's changes.
    interleaved = False
    index = begin + 1
    while index < len(lines):
        line = lines[index]
        if line.indicator == "-" and old_remaining > 0:
            old_remaining -= 1
        elif line.indicator == "+" and new_remaining > 0:
            new_remaining -= 1
        elif old_remaining > 0 and new_remaining > 0 and is_regroup_filler(line):
            old_remaining -= 1
            new_remaining -= 1
            if region_end is not None:
                context_after_change = True
                if (
                    index == (region_end if closing_lines_end is None else closing_lines_end)
                    and REGROUP_CLOSING_LINE.fullmatch(line.text)
                    and indentation(line.text) >= region_indentation
                ):
                    closing_lines_end = index + 1
            index += 1
            continue
        else:
            break
        # The line is a removed or added line.
        if context_after_change:
            interleaved = True
        region_end = index + 1
        closing_lines_end = None
        index += 1

    if not interleaved or region_end is None:
        return None
    if closing_lines_end is not None:
        region_end = closing_lines_end
    # A "\ No newline at end of file" line belongs to the line before it, so it moves along
    # with that line.
    if region_end < len(lines) and lines[region_end].indicator == "\\":
        region_end += 1
    return region_end


# The header of a hunk is either a line ending in "@" (as in "@@ -1,2 +1,2 @@") or a line of the
# form "@@ ... @@ ..." whose trailing text names the enclosing function.  [@BCDFIOd] is what can
# start a line at the end of a hunk:  "@" a hunk header, "B" "Binary files ", "C" "Common
# subdirectories: ", "D" "Diff finished.", "F" "Files ", "I" "Index: ", "O" "Only in ", and "d"
# "diff ".  A hunk can also be followed by the blank line that precedes Emacs's "Diff finished."
# line, but any other blank line is within a hunk, because editing a diff can strip the leading
# space from a blank context line.  "B" and "F" are separate because diff writes "Binary files X
# and Y differ" for a binary file, but "Files X and Y differ" (with --brief) or "Files X and Y
# are identical" (with --report-identical-files) for a text file.  "D" and "d" both appear
# because they start two different lines, not because of case.

# Matches a hunk that has no added or removed lines.  Group 2 is the text following the hunk,
# which must be retained.
EMPTY_HUNK = re.compile(
    r"^@(?:.*@|@ .* @@ .*)\n( .*\n)*(?:\\ No newline at end of file\n)?"
    r"([@BCDFIOd]|\nDiff finished\.|\Z|--- )",
    re.MULTILINE,
)

# Matches a file's diff section that contains no hunks.  Group 1 is the text following the
# section, which must be retained.
EMPTY_FILE_SECTION = re.compile(
    r"^diff.*\n"
    # Git's extended header lines, which precede "index" and "---", are deliberately not
    # matched.  A section that contains one is not empty even if it contains no hunks:  that is
    # how git represents creating an empty file, a deletion, a rename, a copy, or a mode change.
    # The "index" line is matched only within the branch that requires the "---"/"+++" pair,
    # because a section consisting of "diff" and "index" alone is not empty either:  that is how
    # git represents a change to a binary file ("diff --git", "index", "Binary files X and Y
    # differ").
    r"(?:(?:index .*\n)?---.*\n\+\+\+.*\n)?"
    # The lines that can follow a file's section, which are the same lines that can follow a
    # hunk; see EMPTY_HUNK.
    r"(diff|Only in |Binary files |Files |Common subdirectories: |Index: "
    r"|\nDiff finished\.|\Z)",
    re.MULTILINE,
)


def remove_empty_parts(diff: str) -> str:
    """Return diff without its empty hunks and empty file sections.

    Args:
        diff: a diff

    Returns:
        diff without its empty hunks and empty file sections
    """
    diff = replace_iteratively(EMPTY_HUNK, r"\2", diff)
    return replace_iteratively(EMPTY_FILE_SECTION, r"\1", diff)


def replace_iteratively(regexp: re.Pattern[str], replacement: str, text: str) -> str:
    r"""Return text after replacing regexp by replacement until regexp no longer matches.

    Args:
        regexp: a regexp
        replacement: the replacement for each match, which can refer to groups as in "\1"
        text: some text

    Returns:
        text, with every match replaced
    """
    count = 1
    while count:
        text, count = regexp.subn(replacement, text)
    return text


###########################################################################
### Import and package statements
###

# Matches an added or removed import or package statement, such as "-import java.util.List;".
# The statement is a Java or Python import statement or a Java package statement.  Group 1 is the
# indicator character, "-" or "+".
IMPORT_LINE = re.compile(r"([-+])(?:import .*;|package .*;|import [\w., ]+|from .* import .*)\r?")

# Matches the text of a blank line, without its indicator character.
BLANK_TEXT = re.compile(r"[ \t]*\r?")


def remove_imports(diff: str) -> str:
    r"""Return diff without its added and removed import and package statements.

    Deletes every added or removed line that is a Java or Python import statement or a Java
    package statement (see IMPORT_LINE), along with the added or removed blank lines that
    immediately follow it and have the same indicator character.  Only hunks of a unified diff
    are cleaned, and the hunk of a file that the diff creates or deletes is left alone, because
    that file's imports are part of its content; see is_whole_file_hunk.  A "\ No newline at
    end of file" line that follows a deleted line is deleted too.  Hunks are split and their
    headers are adjusted so that every remaining line has its line number from the file.
    Before deleting, collapses each removed line and added line that are identical into a
    context line, as collapse_identical_lines does, so that a split does not separate the two
    lines of such a pair; but a pair of import or package statements, or of blank lines, is
    deleted instead.

    Args:
        diff: a diff, in which REGROUPED_MARK can mark the regrouped lines

    Returns:
        diff without its import and package statements, in which REGROUPED_MARK marks the
        regrouped lines
    """
    lines = DiffLines.from_text(diff)
    # remove_imports_in_hunk finds the end of each hunk from the line counts in its header,
    # which are stale if the diff has been edited.
    fix_hunk_headers(lines)
    # A split puts the removed lines before a deleted line and the added lines after it into
    # different hunks, and then collapse_identical_lines can no longer collapse a removed line
    # and an identical added line, as in "-a", "-import x.Y;", "-b", "+a", "+b".  Collapsing
    # such pairs does not change the line counts.  A pair of import lines or of blank lines is
    # left alone, because a context line is not deleted.
    collapse_identical_lines(
        lines,
        lambda text: bool(BLANK_TEXT.fullmatch(text) or IMPORT_LINE.fullmatch("-" + text)),
    )
    last_line = lines.lines[-1] if lines.lines else None
    index = 0
    while index < len(lines.lines):
        if (
            lines.lines[index].text.startswith("@@")
            and UNIFIED_HUNK_HEADER.match(lines.lines[index].text)
            and not is_whole_file_hunk(lines.lines, index)
        ):
            index = remove_imports_in_hunk(lines.lines, index)
        else:
            index += 1
    # If the deletions include the last line, the remaining last line has a line terminator.
    if lines.lines and lines.lines[-1] is not last_line:
        lines.final_newline = True
    # The deletions make the line counts in the hunk headers wrong, and the headers that
    # splitting inserts have line counts of 0.
    fix_hunk_headers(lines)
    return lines.to_marked_text()


def is_whole_file_hunk(lines: list[Line], header: int) -> bool:
    """Return true if the hunk whose header is lines[header] creates or deletes a file.

    The header is that of a hunk of a unified diff, and the hunk creates or deletes a file if
    one side of the hunk is empty and the file header that immediately precedes the hunk names
    "/dev/null" on that side, as in "--- /dev/null", "+++ b/foo.py", "@@ -0,0 +1,5 @@".
    Checking the file header distinguishes such a hunk from one with the same hunk header that
    inserts lines before the first line of an existing file, as in a diff with no context
    lines, or that changes an empty file.

    Args:
        lines: the lines of a diff
        header: the index of the header of a hunk of a unified diff

    Returns:
        true if the hunk creates or deletes a file
    """
    match = UNIFIED_HUNK_HEADER.match(lines[header].text)
    if match is None or header < 2:
        return False
    old_file = lines[header - 2].text
    new_file = lines[header - 1].text
    if not (old_file.startswith("--- ") and new_file.startswith("+++ ")):
        return False
    null_file = re.compile(r"/dev/null(?:[\t\r]|\Z)")
    return bool(
        (match["old"] == "0" and null_file.match(old_file, len("--- ")))
        or (match["new"] == "0" and null_file.match(new_file, len("+++ ")))
    )


def remove_imports_in_hunk(lines: list[Line], header: int) -> int:
    r"""Delete the import and package statements of the hunk whose header is lines[header].

    The hunk is a hunk of a unified diff, and the statements are the lines that IMPORT_LINE
    matches.  Also deletes the blank lines that immediately follow each such line and have the
    same indicator character, and a "\ No newline at end of file" line that follows the
    deleted lines.  Splits the hunk so that every remaining line has its line number from the
    file:  a deleted old line that follows a remaining old line of the same hunk starts a new
    hunk at the next remaining old line, and likewise for new lines.  Changes each starting
    line number in a header to that of the first line of its hunk on its side, old or new; if
    the hunk has no line on a side, its starting line number on that side becomes that of the
    last line of that side's file before the hunk, which can be a deleted line, as in
    "@@ -5,0 +6,1 @@" after old lines 4 and 5 are deleted.  Each header that splitting inserts
    gets the text that follows "@@" in the original header, such as the function context
    "class Foo {".  Does not correct the line counts:  the original header keeps its line
    counts, and each inserted header has line counts of 0, so the caller must recompute them,
    for example with fix_hunk_headers.

    Args:
        lines: the lines of a diff, which this changes
        header: the index of the header of a hunk of a unified diff

    Returns:
        the index of the line after the hunk
    """
    match = UNIFIED_HUNK_HEADER.match(lines[header].text)
    assert match is not None
    old_count = 1 if match["old"] is None else int(match["old"])
    new_count = 1 if match["new"] is None else int(match["new"])
    old_remaining = old_count
    new_remaining = new_count
    # The line numbers, in the old and new files, of the next old line and the next new line.
    # A side with no lines has the number of the line that precedes the hunk.
    old_line = int(match["old_start"]) + (0 if old_count > 0 else 1)
    new_line = int(match["new_start"]) + (0 if new_count > 0 else 1)
    # The text after the header's closing "@@", such as " class Foo {".
    header_suffix = lines[header].text[match.end() :]
    # The line numbers of the current hunk's first old line and first new line, or None if it
    # has none yet.
    old_first: int | None = None
    new_first: int | None = None
    # True if an old line, or a new line, was deleted after the current hunk's first old line,
    # or first new line.
    old_deleted = False
    new_deleted = False

    def set_starts() -> None:
        """Set the starting line numbers in the header of the current hunk."""
        header_match = UNIFIED_HUNK_HEADER.match(lines[header].text)
        assert header_match is not None
        text = lines[header].text
        old_start = old_first if old_first is not None else old_line - 1
        new_start = new_first if new_first is not None else new_line - 1
        lines[header].text = (
            text[: header_match.start("old_start")]
            + str(old_start)
            + text[header_match.end("old_start") : header_match.start("new_start")]
            + str(new_start)
            + text[header_match.end("new_start") :]
        )

    index = header + 1
    while (old_remaining > 0 or new_remaining > 0) and index < len(lines):
        import_match = IMPORT_LINE.fullmatch(lines[index].text)
        if import_match is not None:
            indicator = import_match[1]
            removed = indicator == "-"
            blank_line = re.compile(re.escape(indicator) + r"[ \t]*\r?")
            start = index
            deleted = 1
            index += 1
            while (
                (old_remaining if removed else new_remaining) > deleted
                and index < len(lines)
                and blank_line.fullmatch(lines[index].text)
            ):
                deleted += 1
                index += 1
            # The marker describes the last deleted line.
            if index < len(lines) and lines[index].indicator == "\\":
                index += 1
            del lines[start:index]
            index = start
            if removed:
                old_remaining -= deleted
                old_line += deleted
                old_deleted = old_deleted or old_first is not None
            else:
                new_remaining -= deleted
                new_line += deleted
                new_deleted = new_deleted or new_first is not None
            continue
        # An empty line is a blank context line.
        indicator = lines[index].indicator or "\n"
        old_side = indicator in (" ", "-", "\n")
        new_side = indicator in (" ", "+", "\n")
        if (old_side and old_deleted) or (new_side and new_deleted):
            # Start a new hunk at this line.
            set_starts()
            lines.insert(index, Line("@@ -0,0 +0,0 @@" + header_suffix))
            header = index
            index += 1
            old_first = None
            new_first = None
            old_deleted = False
            new_deleted = False
        if old_side:
            old_first = old_line if old_first is None else old_first
            old_line += 1
            old_remaining -= 1
        if new_side:
            new_first = new_line if new_first is None else new_first
            new_line += 1
            new_remaining -= 1
        index += 1
    # A "\ No newline at end of file" line that follows the hunk's last line belongs to the hunk.
    if index < len(lines) and lines[index].indicator == "\\":
        index += 1
    set_starts()
    return index


# Matches the header of a hunk of a context diff, for the old file, such as "*** 10,17 ****".
# Group "start" is the starting line number.
CONTEXT_OLD_HEADER = re.compile(r"\*\*\* (?P<start>[0-9]+),(?P<end>-?[0-9]*) \*\*\*\*")

# Matches the header of a hunk of a context diff, for the new file, such as "--- 12,20 ----".
# Group "start" is the starting line number, and group "end" is the ending line number.
CONTEXT_NEW_HEADER = re.compile(r"--- (?P<start>[0-9]+)(?:,(?P<end>[0-9]+))? ----")

# Matches a line of a context diff that is a header of a hunk.
CONTEXT_HEADER = re.compile(r"[-*][-*][-*] [0-9,]+ [-*][-*][-*][-*]")


def fix_hunk_headers(diff_lines: DiffLines) -> None:
    """Correct the line counts in the hunk headers of diff_lines, from the hunks' lines.

    This is a translation of `diff-fixup-modifs` in Emacs's diff-mode, as diff-mode runs it on
    a whole buffer.  It corrects the old and new line counts of each hunk of a unified diff, and
    the ending line numbers in each hunk of a context diff.  In a git diff, which contains a
    "diff --git" line, a "-- " line, which precedes the signature of a patch, is not a removed
    line.

    Args:
        diff_lines: a diff, which this changes
    """
    lines = diff_lines.lines
    git = any(line.text.startswith("diff --git") for line in lines)
    # The index of the line after the last line to examine.  The trailing empty lines are not
    # examined, nor is a last line that has no line terminator.
    end = len(lines)
    if not diff_lines.final_newline:
        end -= 1
        if len(lines[end].text) == 1:
            end = skip_trailing_empty_lines(lines, end)
    else:
        end = skip_trailing_empty_lines(lines, end)
    if git and end >= 1 and lines[end - 1].text == "-- ":
        end -= 1

    plus = minus = space = bang = 0
    for index in range(end - 1, -1, -1):
        text = lines[index].text
        unified = UNIFIED_HUNK_HEADER.match(text)
        file_header = (
            re.match(r"--- .", text)
            and index + 1 < len(lines)
            and lines[index + 1].text.startswith("+++ ")
        )
        if not (unified or CONTEXT_HEADER.fullmatch(text) or file_header):
            match text[:1]:
                case " ":
                    space += 1
                case "+":
                    plus += 1
                case "-":
                    if not (git and text == "-- "):
                        minus += 1
                case "!":
                    bang += 1
                case "\\" | "#":
                    pass
                case "":
                    space += 1
                case _:
                    plus = minus = space = bang = 0
            continue
        if unified:
            new_counts = {"old": str(space + minus), "new": str(space + plus)}
            # Replace the later group first, so that the earlier one does not move.
            for group, after in (("new", "new_start"), ("old", "old_start")):
                if unified[group] is not None:
                    text = (
                        text[: unified.start(group)]
                        + new_counts[group]
                        + text[unified.end(group) :]
                    )
                else:
                    text = (
                        text[: unified.end(after)]
                        + ","
                        + new_counts[group]
                        + text[unified.end(after) :]
                    )
            lines[index].text = text
        elif (context := CONTEXT_NEW_HEADER.fullmatch(text)) is not None:
            if space + bang + plus > 0 and context["end"] is not None:
                new_end = str(space + bang + plus - 1 + int(context["start"]))
                text = text[: context.start("end")] + new_end + text[context.end("end") :]
                lines[index].text = text
        elif (context := CONTEXT_OLD_HEADER.fullmatch(text)) is not None:
            if space + bang + minus > 0:
                old_end = str(space + bang + minus - 1 + int(context["start"])).zfill(
                    len(context["start"])
                )
                if old_end != context["start"]:
                    text = text[: context.start("end")] + old_end + text[context.end("end") :]
                    lines[index].text = text
        plus = minus = space = bang = 0


def skip_trailing_empty_lines(lines: list[Line], end: int) -> int:
    """Return end, decreased past the empty lines that precede it.

    An empty line that is the first line is not skipped.

    Args:
        lines: the lines of a diff
        end: the index of a line

    Returns:
        the smallest index such that each line from it to end, exclusive, is empty and is not
        the first line
    """
    while end - 1 >= 1 and lines[end - 1].text == "":
        end -= 1
    return end


###########################################################################
### Hunks that match a regexp
###


def keep_hunks_matching(diff: str, regexp: re.Pattern[str]) -> str:
    r"""Return diff without the hunks that do not contain a match for regexp.

    A hunk starts with a line that starts with "@@ ", and it extends to the next line that is
    empty or does not start with "-", "+", " ", or "\".  The match can be in the hunk's
    header.  Also removes the empty parts of the result, such as the header of a file whose
    hunks were all removed.

    Args:
        diff: a diff, in which REGROUPED_MARK can mark the regrouped lines
        regexp: a regexp, compiled with re.MULTILINE so that "^" and "$" match at the start and
            end of a line

    Returns:
        diff without the hunks that do not match regexp, in which REGROUPED_MARK marks the
        regrouped lines
    """
    diff_lines = DiffLines.from_text(diff)
    lines = diff_lines.lines
    index = 0
    while index < len(lines):
        if not lines[index].text.startswith("@@ "):
            index += 1
            continue
        end = index + 1
        while end < len(lines) and lines[end].indicator in ("-", "+", " ", "\\"):
            end += 1
        hunk = "".join(line.text + "\n" for line in lines[index:end])
        if not diff_lines.has_newline(end - 1):
            hunk = hunk[:-1]
        if regexp.search(hunk):
            index = end
        else:
            if end == len(lines):
                # The line before the hunk now ends the diff, with its line terminator.
                diff_lines.final_newline = True
            del lines[index:end]
    return remove_empty_parts(diff_lines.to_marked_text())


###########################################################################
### Main routine
###

# Matches the name of a test file:  a name that has a directory component such as "test",
# "tests", "jtreg", "systemTest", or "systemTests", as in "src/test/java/FooTest.java".
TEST_FILE_REGEXP = r".*/(tests?|jtreg|systemTests?)/.*"


def clean_diff(
    diff: str,
    remove_regexps: Collection[str] = (),
    remove_gitignored: bool = True,
    ignore_case: bool = False,
    imports: bool = False,
) -> str:
    """Return diff, cleaned up to remove uninteresting changes.

    Args:
        diff: a diff
        remove_regexps: regexps, in Python syntax, such as ".*/build/.*"; the result omits the
            diff of each file whose name one of them matches entirely
        remove_gitignored: true if the result omits the diff of each file that git ignores
        ignore_case: true if remove_regexps match case-insensitively
        imports: true if the result omits the added and removed import and package statements
            (see remove_imports)

    Returns:
        the cleaned diff
    """
    return clean_marked_diff(
        MarkedDiff(diff), remove_regexps, remove_gitignored, ignore_case, imports
    ).text


def clean_marked_diff(
    diff: MarkedDiff,
    remove_regexps: Collection[str] = (),
    remove_gitignored: bool = True,
    ignore_case: bool = False,
    imports: bool = False,
) -> MarkedDiff:
    """Return diff, cleaned up to remove uninteresting changes.

    Args:
        diff: a diff and its regrouped lines
        remove_regexps: regexps, in Python syntax, such as ".*/build/.*"; the result omits the
            diff of each file whose name one of them matches entirely
        remove_gitignored: true if the result omits the diff of each file that git ignores
        ignore_case: true if remove_regexps match case-insensitively
        imports: true if the result omits the added and removed import and package statements
            (see remove_imports)

    Returns:
        the cleaned diff and its regrouped lines
    """
    text = diff.to_marked_text()
    # Removing imports comes first, because simplifying would collapse a removed blank line
    # and an added blank line that follow import or package statements into a context line,
    # which remove_imports would not delete.
    if imports:
        text = remove_imports(text)
    filenames = gitignored_filenames(diff.text) if remove_gitignored else set()
    text = remove_files(
        text, FileMatcher.from_regexps_and_filenames(remove_regexps, filenames, ignore_case)
    )
    return MarkedDiff.from_marked_text(meaning_preserving_marked(text))


def keep_marked_hunks_matching(
    diff: MarkedDiff, regexp: str, ignore_case: bool = False
) -> MarkedDiff:
    """Return diff without the hunks that do not contain a match for regexp.

    See keep_hunks_matching.

    Args:
        diff: a diff and its regrouped lines
        regexp: a regexp, in Python syntax, in which "^" and "$" match at the start and end of
            a line
        ignore_case: true if regexp matches case-insensitively

    Returns:
        diff without the hunks that do not match regexp, and its regrouped lines
    """
    flags = re.MULTILINE | (re.IGNORECASE if ignore_case else 0)
    return MarkedDiff.from_marked_text(
        keep_hunks_matching(diff.to_marked_text(), re.compile(regexp, flags))
    )


def regexp_argument(text: str) -> str:
    """Return text if it is a valid regexp; for argparse.

    Args:
        text: a command-line argument

    Returns:
        text

    Raises:
        argparse.ArgumentTypeError: if text is not a valid regexp
    """
    try:
        re.compile(text)
    except re.error as e:
        msg = f"invalid regexp {text!r}: {e}"
        raise argparse.ArgumentTypeError(msg) from e
    return text


def line_numbers_argument(text: str) -> tuple[int, ...]:
    """Return the line numbers in text, such as "5,12"; for argparse.

    Args:
        text: a command-line argument:  line numbers separated by commas, or the empty string

    Returns:
        the line numbers, such as (5, 12)

    Raises:
        argparse.ArgumentTypeError: if text is not a list of line numbers
    """
    try:
        return tuple(int(number) for number in text.split(",") if number)
    except ValueError as e:
        msg = f"invalid line numbers {text!r}"
        raise argparse.ArgumentTypeError(msg) from e


def main(argv: list[str] | None = None) -> None:
    """Clean up the diff named on the command line, or the one on standard input.

    Args:
        argv: some command-line arguments, or None for sys.argv[1:]
    """
    # Exit quietly, rather than with a traceback, when a reader such as `head` or `less` exits.
    signal.signal(signal.SIGPIPE, signal.SIG_DFL)
    parser = argparse.ArgumentParser(
        description="Clean up a diff, to remove uninteresting changes."
    )
    parser.add_argument(
        "--remove",
        action="append",
        default=[],
        type=regexp_argument,
        metavar="REGEX",
        help="remove the diff of each file whose whole name REGEX matches; "
        'write "--remove=REGEX" if REGEX starts with "-"',
    )
    parser.add_argument(
        "--remove-tests",
        action="store_true",
        help="remove the diff of each test file, whose whole name TEST_FILE_REGEXP matches",
    )
    parser.add_argument(
        "--ignore-case",
        action="store_true",
        help="match each --remove REGEX, TEST_FILE_REGEXP, and the --keep-hunks-matching REGEX "
        "case-insensitively",
    )
    parser.add_argument(
        "--keep-gitignored",
        action="store_true",
        help="keep the diffs of the files that git ignores",
    )
    parser.add_argument(
        "--imports",
        action="store_true",
        help="before cleaning, remove the added and removed import and package statements",
    )
    parser.add_argument(
        "--keep-hunks-matching",
        type=regexp_argument,
        metavar="REGEX",
        help="instead of cleaning, remove each hunk that contains no match for REGEX, and "
        "then the file headers that have no hunks; not with --remove, --remove-tests, or "
        "--imports",
    )
    parser.add_argument(
        "--regrouped",
        default=(),
        type=line_numbers_argument,
        metavar="LINES",
        help="the line numbers, separated by commas, of the input lines that an earlier "
        "cleaning regrouped (see --regrouped-output); this cleaning leaves them alone",
    )
    parser.add_argument(
        "--regrouped-output",
        type=Path,
        metavar="FILE",
        help="write to FILE the line numbers, one per line, of the output lines that this "
        "cleaning regrouped:  the first removed line and the first added line of each region "
        'of interleaved changes that follows a context line consisting of "/**"',
    )
    parser.add_argument("file", nargs="?", help="the diff file (default: standard input)")
    args = parser.parse_args(argv)
    if args.keep_hunks_matching is not None and (args.remove or args.remove_tests or args.imports):
        parser.error(
            "--keep-hunks-matching cannot be used with --remove, --remove-tests, or --imports"
        )
    if args.file is None:
        data = sys.stdin.buffer.read()
    else:
        data = Path(args.file).read_bytes()
    # A diff can contain bytes that are not UTF-8; surrogateescape preserves them.
    text = data.decode("utf-8", "surrogateescape")
    if args.keep_hunks_matching is not None:
        result = keep_marked_hunks_matching(
            MarkedDiff(text, args.regrouped), args.keep_hunks_matching, args.ignore_case
        )
    else:
        result = clean_marked_diff(
            MarkedDiff(text, args.regrouped),
            [*args.remove, *([TEST_FILE_REGEXP] if args.remove_tests else [])],
            not args.keep_gitignored,
            args.ignore_case,
            args.imports,
        )
    if args.regrouped_output is not None:
        args.regrouped_output.write_text(
            "".join(f"{number}\n" for number in result.regrouped_lines), encoding="utf-8"
        )
    sys.stdout.buffer.write(result.text.encode("utf-8", "surrogateescape"))


if __name__ == "__main__":
    main()
