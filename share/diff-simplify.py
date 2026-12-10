#!/usr/bin/env python3
"""Simplify a unified diff, to make it easier for a person to read.

Usage:
  diff-simplify.py [--mark-blanked] [FILE.diff]

Reads FILE.diff, or standard input if FILE.diff is absent, and writes the
simplified diff to standard output.  The output is for reading, not for `patch`
or `git apply`.

The simplifications are:

 * Consolidate interleaved changes.  Within a hunk, two adjacent change groups
   (maximal runs of "-" and "+" lines) can be merged, along with the context
   between them, if the context is shorter than each of the two change groups
   and at least one of the change groups is not balanced (a balanced change
   group has as many "-" lines as "+" lines, as when it edits lines one for
   one).  Two balanced change groups are not merged, so a series of one-for-one
   edits, such as a renaming on several lines, stays interleaved with its
   context, where it is easiest to read.  Merges happen only if they combine at
   least three change groups into one region.  A merged region is written as
   all of its old lines, then all of its new lines.  It also absorbs each
   following context line that consists only of closing brackets and
   punctuation, such as "}" or "):", because such a line is often a
   coincidental match; but it leaves at least one context line before the next
   change group.

 * Blank out a common prefix.  If, in a change group that is not merged, a run
   of "-" lines is followed by a run of "+" lines, and the first "+" line
   starts with all of the (non-blank) first "-" line, then this program pairs
   the two lines:  the "-" line becomes a context line, and the common prefix
   in the "+" line becomes whitespace of the same display width.  So the "+"
   line shows only the text that was appended.  Then, if a "+" line that is not
   already paired starts with all of the last "-" line that is not already
   paired, then this program pairs that "-" line with the earliest such "+"
   line in the same way, as when a paragraph is rewrapped and text is appended
   to its last line.  For each pair, this program reorders the "-" and "+"
   lines so that the context line immediately precedes the "+" line that
   extends it.  This program pairs a last "-" line that contains no letter or
   digit, such as "}" or " */", only with the first "+" line that is not
   already paired, because a pairing with a later "+" line is usually
   coincidental.  The lines of a pair can differ in one punctuation character
   (see PUNCTUATION) that ends the "-" line, as when a sentence that ended with
   "." is continued after a ",":  then the "+" line shows its own punctuation
   character, followed by any appended text.  This makes the new side of the
   hunk show text that is not in the new file.  With --mark-blanked, the
   blanked-out prefix starts with "»", so the "+" line looks like a
   continuation of the line before it.  A "-" line that consists only of a
   block comment opener (see BLOCK_COMMENT_OPENERS) and whitespace is never
   extended:  a "+" line such as "/** Do it. */" usually replaces a multi-line
   comment rather than continuing the "/**" line.  Likewise, a "-" line that
   consists only of a comment marker (see COMMENT_MARKER_LINE), such as " *" or
   "#", is never extended:  a "+" line such as " * Do it." is usually a
   different comment line.

Each hunk header's line counts are updated to match the hunk's lines.
"""

import argparse
import dataclasses
import re
import signal
import sys
import unicodedata
from pathlib import Path

HUNK_HEADER = re.compile(r"@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@(.*)")

# The start of the file name in a "---" or "+++" line:  a prefix such as "a/" (git), /dev/null,
# or a name followed by a tab and a timestamp (diff -u).
FILE_HEADER_NAME = re.compile(r"[a-z]/|/dev/null|[^\t]*\t")

# A merge combines at least this many change groups.  Merging only two change groups often hides
# the context that shows how they relate, such as a method signature between a changed
# documentation comment and a changed method body.
MIN_MERGED_GROUPS = 3

# The character that starts a blanked-out prefix, with --mark-blanked.  It occupies one column.
BLANKED_MARK = "»"

# The punctuation characters that can end a "-" line whose "+" line replaces that character by
# another punctuation character, possibly followed by more text.  See extended_length.
PUNCTUATION = frozenset(".,;:?!")

# The strings that open a block comment or docstring, such as "/**" in Java and '"""' in Python.
# A "-" line that consists only of one of them, and whitespace, is not extended by any "+" line.
# See extended_length.
BLOCK_COMMENT_OPENERS = frozenset(["/*", "/**", '"""', "'''", "<!--", "(*", "{-"])

# Matches a line that consists only of a line comment marker, or of the "*" that continues a block
# comment, and whitespace, such as "#", " *", "//", "%", "--", or ";;".  No "+" line extends such
# a "-" line.  See extended_length.
COMMENT_MARKER_LINE = re.compile(r"\s*(?:#+|\*|//+|%+|--|;;+)\s*")

# A line that consists only of closing brackets and punctuation, and that is not blank.
CLOSING_LINE = re.compile(r"\s*[)\]};:,.][)\]};:,.\s]*")


@dataclasses.dataclass
class Line:
    """One line of a hunk's body."""

    kind: str
    """The kind of line:  " " for context, "-" for an old line, or "+" for a new line."""
    content: str
    """The line, without its kind character and without its line terminator."""
    no_newline: str | None = None
    r"""The "\ No newline at end of file" line that follows this one, if any."""

    def with_kind(self, kind: str) -> "Line":
        """Return a copy of this line, with the given kind.

        Args:
            kind: the kind of the new line

        Returns:
            a copy of this line, with the given kind
        """
        return dataclasses.replace(self, kind=kind)

    def text(self) -> str:
        r"""Return this line as it appears in a diff.

        Returns:
            this line, followed by its "\ No newline at end of file" line if any
        """
        result = self.kind + self.content + "\n"
        if self.no_newline is not None:
            result += self.no_newline + "\n"
        return result


def simplify_diff(text: str, mark_blanked: bool = False) -> str:
    """Simplify a unified diff.

    Args:
        text: a unified diff
        mark_blanked: true if each blanked-out prefix starts with BLANKED_MARK

    Returns:
        the simplified diff
    """
    # str.splitlines would also split at characters such as form feed.
    lines = text.split("\n")
    if lines[-1] == "":
        lines.pop()
    result: list[str] = []
    i = 0
    while i < len(lines):
        match = HUNK_HEADER.fullmatch(lines[i])
        if match is None:
            result.append(lines[i] + "\n")
            i += 1
            continue
        body, i = read_hunk_body(lines, i + 1, *header_counts(match))
        body = merge_change_groups(body, mark_blanked)
        result.append(hunk_header(match, body))
        result.extend(line.text() for line in body)
    return "".join(result)


def read_hunk_body(
    lines: list[str], start: int, old_count: int, new_count: int
) -> tuple[list[Line], int]:
    """Read the body of a hunk.

    Args:
        lines: the lines of the diff
        start: the index of the hunk's first body line
        old_count: the number of old lines in the hunk, according to its header
        new_count: the number of new lines in the hunk, according to its header

    Returns:
        the hunk's body, and the index of the first line after it
    """
    body: list[Line] = []
    i = start
    while i < len(lines):
        line = lines[i]
        if line.startswith("\\") and body:
            body[-1].no_newline = line
        elif ends_hunk(lines, i, old_count, new_count):
            break
        elif line.startswith(" ") and old_count > 0 and new_count > 0:
            body.append(Line(" ", line[1:]))
            old_count -= 1
            new_count -= 1
        elif line in {"", "\r"} and old_count > 0 and new_count > 0:
            # Some tools strip the space from an empty context line.
            body.append(Line(" ", line))
            old_count -= 1
            new_count -= 1
        elif line.startswith("-") and old_count > 0:
            body.append(Line("-", line[1:]))
            old_count -= 1
        elif line.startswith("+") and new_count > 0:
            body.append(Line("+", line[1:]))
            new_count -= 1
        else:
            break
        i += 1
    return body, i


def ends_hunk(lines: list[str], i: int, old_count: int, new_count: int) -> bool:
    """Return true if lines[i] follows a hunk whose header claims more lines than the hunk has.

    Diff tools do not produce such a header, but editing a .diff file can, for example by deleting
    lines from a hunk without updating its header.

    Such a line looks like a hunk line, but it is a file's "---" line, or a separator that is
    followed by a line that cannot continue the hunk:  a blank line, or the "-- " that precedes
    the signature of a patch from `git format-patch`.  A line that does not look like a hunk line,
    such as an "@@" hunk header, needs no check here, because read_hunk_body already stops at it.

    Args:
        lines: the lines of the diff
        i: the index of a line that might be within a hunk
        old_count: the number of old lines that remain in the hunk, according to its header
        new_count: the number of new lines that remain in the hunk, according to its header

    Returns:
        true if lines[i] follows a hunk whose header claims more lines than the hunk has
    """
    line = lines[i]
    if (line in {"", "\r"} and (old_count, new_count) != (1, 1)) or (
        line == "-- " and (old_count, new_count) != (1, 0)
    ):
        return i + 1 == len(lines) or not can_be_in_hunk(lines[i + 1])
    if not (
        i + 2 < len(lines)
        and line.startswith("--- ")
        and lines[i + 1].startswith("+++ ")
        and HUNK_HEADER.fullmatch(lines[i + 2]) is not None
    ):
        return False
    # If one old line and one new line remain, the "---" and "+++" lines could be the hunk's
    # last lines.  They are a file header only if they name files the way that diff tools do.
    return (old_count, new_count) != (1, 1) or all(
        FILE_HEADER_NAME.match(header[4:]) for header in lines[i : i + 2]
    )


def can_be_in_hunk(line: str) -> bool:
    """Return true if a line can be part of a hunk's body.

    Args:
        line: a line of a diff

    Returns:
        true if the line can be part of a hunk's body
    """
    return line[:1] in {" ", "-", "+", "\\"} or line in {"", "\r"}


def header_counts(match: re.Match[str]) -> tuple[int, int]:
    """Return the line counts in a hunk header.

    Args:
        match: the match of HUNK_HEADER against a hunk header

    Returns:
        the number of old lines and the number of new lines, according to the header
    """
    return int(match[2] or "1"), int(match[4] or "1")


def hunk_header(match: re.Match[str], body: list[Line]) -> str:
    """Return the header of a hunk, with line counts that match its body.

    Args:
        match: the match of HUNK_HEADER against the hunk's original header
        body: the hunk's body

    Returns:
        the hunk's header, followed by a newline
    """
    old_count = sum(1 for line in body if line.kind != "+")
    new_count = sum(1 for line in body if line.kind != "-")
    if (old_count, new_count) == header_counts(match):
        return match[0] + "\n"
    return f"@@ -{match[1]},{old_count} +{match[3]},{new_count} @@{match[5]}\n"


def runs(body: list[Line]) -> list[list[Line]]:
    """Split a hunk's body into alternating context runs and change groups.

    Args:
        body: the body of a hunk

    Returns:
        each maximal run of context lines, and each maximal run of "-" and "+" lines, in order
    """
    result: list[list[Line]] = []
    for line in body:
        if result and (result[-1][-1].kind == " ") == (line.kind == " "):
            result[-1].append(line)
        else:
            result.append([line])
    return result


def is_balanced(group: list[Line]) -> bool:
    """Return true if a change group has as many "-" lines as "+" lines.

    Args:
        group: a change group

    Returns:
        true if the change group has as many "-" lines as "+" lines
    """
    return sum(1 for line in group if line.kind == "-") * 2 == len(group)


def merge_change_groups(body: list[Line], mark_blanked: bool = False) -> list[Line]:
    """Merge a hunk's change groups that are separated by short context.

    Also blanks out common prefixes, using blank_common_prefix, in each change group that is not
    merged.  A merged region's first old line and first new line can come from different change
    groups, so they are not compared.

    Args:
        body: the body of a hunk
        mark_blanked: true if each blanked-out prefix starts with BLANKED_MARK

    Returns:
        the simplified body, in which each merged region's old lines precede its new lines
    """
    # Alternating context runs and change groups.
    parts = runs(body)
    result: list[Line] = []
    i = 0
    while i < len(parts):
        if parts[i][0].kind == " ":
            result.extend(parts[i])
            i += 1
            continue
        # parts[i] is a change group.  parts[j] is the last change group that merges with it.
        j = i
        while (
            j + 2 < len(parts)
            and len(parts[j + 1]) < min(len(parts[j]), len(parts[j + 2]))
            and not (is_balanced(parts[j]) and is_balanced(parts[j + 2]))
        ):
            j += 2
        if j - i < 2 * (MIN_MERGED_GROUPS - 1):
            result.extend(blank_common_prefix(parts[i], mark_blanked))
            i += 1
            continue
        region = [line for part in parts[i : j + 1] for line in part]
        # The context lines that follow the region and that it does not absorb.
        rest: list[Line] = []
        if j + 1 < len(parts):
            context = parts[j + 1]
            # Leave at least one context line before the next change group.
            limit = len(context) if j + 2 >= len(parts) else len(context) - 1
            absorbed = 0
            while absorbed < limit and CLOSING_LINE.fullmatch(context[absorbed].content):
                absorbed += 1
            region.extend(context[:absorbed])
            rest = context[absorbed:]
        result.extend(line.with_kind("-") for line in region if line.kind != "+")
        result.extend(line.with_kind("+") for line in region if line.kind != "-")
        result.extend(rest)
        i = j + 2
    return result


def blank_common_prefix(group: list[Line], mark_blanked: bool = False) -> list[Line]:
    """Blank out the prefix that a "+" line shares with a "-" line that the "+" line extends.

    In each run of "-" lines and the run of "+" lines that follows it, if the first "+" line
    extends the first "-" line (see extended_length), then the "-" line becomes a context line
    and the common prefix in the "+" line becomes whitespace of the same display width.  The
    last "-" line and the earliest "+" line that extends it are treated similarly; see
    blank_runs.

    Args:
        group: a change group
        mark_blanked: true if each blanked-out prefix starts with BLANKED_MARK (see blanked_prefix)

    Returns:
        the change group, with each common prefix blanked out
    """
    result: list[Line] = []
    i = 0
    while i < len(group):
        first_new = i
        while first_new < len(group) and group[first_new].kind == "-":
            first_new += 1
        end = first_new
        while end < len(group) and group[end].kind == "+":
            end += 1
        result.extend(blank_runs(group[i:first_new], group[first_new:end], mark_blanked))
        i = end
    return result


def blank_runs(old: list[Line], new: list[Line], mark_blanked: bool) -> list[Line]:
    """Return the lines of old and new, with the prefixes shared with "-" lines blanked out.

    If the first "+" line extends the first "-" line (see extended_length), then this procedure
    makes the "-" line a context line and blanks out the common prefix in the "+" line (see
    blanked_pair), and it moves the "+" line before the other "-" lines, so that the context line
    immediately precedes it.  Then, if a remaining "+" line extends the last remaining "-" line,
    this procedure treats that "-" line and the earliest such "+" line the same way, and it
    reorders the lines so that the context line immediately precedes that "+" line:  the other "-"
    lines, then the "+" lines that precede that "+" line, then the context line, then that "+"
    line, then the "+" lines that follow it.  If the last remaining "-" line contains no letter or
    digit, such as "}" or " */", then this procedure considers only the first remaining "+"
    line for it, because a later "+" line that extends such a "-" line usually does so
    coincidentally.  Neither reordering changes the old side or the new side of the hunk.

    Args:
        old: a run of "-" lines
        new: the run of "+" lines that follows them
        mark_blanked: true if each blanked-out prefix starts with BLANKED_MARK (see blanked_prefix)

    Returns:
        the lines of old and new, with the common prefixes blanked out
    """
    # The first "-" line as a context line and the blanked-out first "+" line, if any.
    first_pair: list[Line] = []
    if old and new:
        common = line_extended_length(old[0], new[0])
        if common is not None:
            first_pair = blanked_pair(old[0], new[0], common, mark_blanked)
            old = old[1:]
            new = new[1:]
    if old:
        wordless = not any(c.isalnum() for c in old[-1].content)
        for j, line in enumerate(new[:1] if wordless else new):
            common = line_extended_length(old[-1], line)
            if common is not None:
                return (
                    first_pair
                    + old[:-1]
                    + new[:j]
                    + blanked_pair(old[-1], line, common, mark_blanked)
                    + new[j + 1 :]
                )
    return first_pair + old + new


def line_extended_length(old: Line, new: Line) -> int | None:
    """Return the length of the prefix that the "+" line shares with the "-" line it extends.

    A line's trailing carriage return, as in a diff of a file with CRLF line terminators, is not
    part of the comparison, but the two lines must both have one or both lack one.  A "-" line
    that has no newline is never extended.

    Args:
        old: a "-" line
        new: a "+" line

    Returns:
        the length of the common prefix (see extended_length), or None if new does not extend old
    """
    if new.content.endswith("\r") != old.content.endswith("\r") or old.no_newline is not None:
        return None
    return extended_length(old.content.removesuffix("\r"), new.content.removesuffix("\r"))


def blanked_pair(old: Line, new: Line, common: int, mark_blanked: bool) -> list[Line]:
    """Return old as a context line, followed by new with its common prefix blanked out.

    Args:
        old: a "-" line
        new: a "+" line that extends old
        common: the length of the prefix that new shares with old
        mark_blanked: true if the blanked-out prefix starts with BLANKED_MARK (see blanked_prefix)

    Returns:
        old as a context line, and new with its first common characters blanked out
    """
    content = new.content
    return [
        old.with_kind(" "),
        dataclasses.replace(
            new, content=blanked_prefix(content[:common], mark_blanked) + content[common:]
        ),
    ]


def extended_length(old: str, new: str) -> int | None:
    """Return the length of the prefix that the new line shares with the old line it extends.

    The new line extends the old line if the lines differ and either the new line is longer and
    starts with all of the old line, which is not blank, or the old line ends with a punctuation
    character in PUNCTUATION and the new line starts with all of the rest of the old line, which
    is not blank, followed by a punctuation character in PUNCTUATION.  For example, "x = 1;"
    extends to "x = 1; // one", with a common prefix of length 6; "Stop." extends to
    "Stop, then go.", with a common prefix of length 4; and "Stop." extends to "Stop!", with a
    common prefix of length 4.

    No line extends an old line that consists only of a string in BLOCK_COMMENT_OPENERS and
    whitespace, because a new line such as "/** Do it. */" usually replaces a multi-line comment
    that starts with that old line.  No line extends an old line that COMMENT_MARKER_LINE matches,
    such as " *", because a new line such as " * Do it." is usually a different comment line.

    Args:
        old: a line, without its line terminator
        new: another line, without its line terminator

    Returns:
        the length of the common prefix, or None if the new line does not extend the old line
    """
    if (
        new == old
        or len(new) < len(old)
        or old.strip() in BLOCK_COMMENT_OPENERS
        or COMMENT_MARKER_LINE.fullmatch(old)
    ):
        return None
    if len(new) > len(old) and old.strip() and new.startswith(old):
        return len(old)
    shared = old[:-1]
    if (
        shared.strip()
        and old[-1] in PUNCTUATION
        and new[len(shared)] in PUNCTUATION
        and new.startswith(shared)
    ):
        return len(shared)
    return None


def blanked_prefix(text: str, mark_blanked: bool) -> str:
    """Return text that replaces a prefix of a line and occupies the same columns, when displayed.

    It is whitespace (see whitespace_like), except that if mark_blanked is true, it starts with
    BLANKED_MARK:  in place of a leading space, or before a leading tab, which still ends at the
    same tab stop.

    Args:
        text: the prefix to replace
        mark_blanked: true if the result starts with BLANKED_MARK

    Returns:
        text that occupies the same columns as the prefix
    """
    result = whitespace_like(text)
    if not mark_blanked or not result:
        return result
    if result.startswith(" "):
        return BLANKED_MARK + result[1:]
    return BLANKED_MARK + result


def whitespace_like(text: str) -> str:
    """Return whitespace that occupies the same columns as some text, when displayed.

    Each tab stays a tab.  Each other character becomes as many spaces as the columns that it
    occupies in a terminal:  two for a wide character such as a CJK ideograph or most emoji, and
    none for a zero-width character such as a combining mark.

    Args:
        text: the text whose columns to fill

    Returns:
        whitespace that occupies the same columns as the text
    """
    result: list[str] = []
    for char in text:
        if char == "\t":
            result.append("\t")
        elif unicodedata.category(char) in {"Mn", "Me", "Cf"}:
            continue
        elif unicodedata.east_asian_width(char) in {"W", "F"}:
            result.append("  ")
        else:
            result.append(" ")
    return "".join(result)


def main() -> None:
    """Simplify the diff named on the command line, or the one on standard input."""
    # Exit quietly, rather than with a traceback, when a reader such as `head` or `less` exits.
    signal.signal(signal.SIGPIPE, signal.SIG_DFL)
    parser = argparse.ArgumentParser(description="Simplify a unified diff, for reading.")
    parser.add_argument(
        "--mark-blanked",
        action="store_true",
        help=f'start each blanked-out prefix with "{BLANKED_MARK}"',
    )
    parser.add_argument("file", nargs="?", help="the diff file (default: standard input)")
    args = parser.parse_args()
    if args.file is None:
        data = sys.stdin.buffer.read()
    else:
        data = Path(args.file).read_bytes()
    # A diff can contain bytes that are not UTF-8; surrogateescape preserves them.
    text = data.decode("utf-8", "surrogateescape")
    sys.stdout.buffer.write(
        simplify_diff(text, args.mark_blanked).encode("utf-8", "surrogateescape")
    )


if __name__ == "__main__":
    main()
