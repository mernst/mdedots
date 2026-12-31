#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = [
#   "anthropic",
#   "numpy",
#   "pillow",
#   "pymupdf",
#   "pymupdf-fonts",
# ]
# ///

"""Cover the handwriting on scanned PDF files with typed transcriptions.

Usage:
    visible-ocr.py [options] INPUT [OUTPUT_DIR]

INPUT is a PDF file, a directory (meaning each file in it whose name ends in ".pdf",
in any case), or a glob pattern (quote it so that the shell does not expand it).  The
script skips each file whose name ends in "-ocr.pdf", which is presumably the output of
an earlier run.  OUTPUT_DIR defaults to the current directory.

For each input PDF file, the script writes a PDF file in OUTPUT_DIR whose name adds
"-ocr" before the extension; for example, for input file foo.pdf, the script writes
OUTPUT_DIR/foo-ocr.pdf.  On each output page, the script puts, beside each chunk of
handwriting, a box that has a solid white background and holds a typed transcription
of the chunk, in blue by default.  A chunk is the handwriting that a reader reads as one
unit, such as one margin comment or one answer to one part of an exam question.  The
script makes no box for a mark with no words, such as a check mark, an X, or a dash, and
no box for a drawing, such as a diagram, an arrow, an underline, or a circle:  a reader
sees each mark and each drawing, and a box would only hide handwriting.

Each box is just big enough for its transcription, in one font size.  The script puts
each box where a reader sees which handwriting it transcribes.  The script avoids
hiding handwriting, printed text, and drawings, but it can hide a rule, such as a line
on which to write an answer.  Where exactly the script puts each box depends on the
mode:
  --mode exam (the default), for answers on a scanned exam:  The box is level with the
    start of its answer, preferably in empty space to its right.  The box has as few
    lines as possible, and it leaves the lines below its answer for the next answer's
    box.  It hides as little of its own answer as it can.  A box that is lower than the
    start of its answer and that is beside another answer is at the right, under the end
    of its own answer, so that a reader does not take it for a transcription of the
    other answer.
  --mode feedback, for handwritten comments on a document:  If possible, the box is in
    empty space to the right of its comment.  Otherwise, if possible, it is in empty
    space elsewhere beside its comment.  Otherwise, if possible, it is in empty space
    within 1.5 inches of its comment, and a thin line connects the box to the comment.
    Otherwise, the script puts the box beside or over the comment, where it hides the
    least, preferring to hide the comment itself.

Each transcription is faithful to what the writer wrote, so that a grader can grade from
it:  it keeps each misspelling and error, it puts "[?]" after each doubtful word, and it
shows each unreadable word as "[illegible]".  It omits crossed-out text, and the script
makes no box for a scribble or a doodle.

Claude, through the Anthropic API, reads each page twice.  The first time, Claude finds
and transcribes each chunk on the whole page.  The second time, Claude reads a close-up
of each chunk of text, beside the whole page, and corrects its first transcription and
its first estimate of where the chunk is.  Each close-up spans the width of the page, so
that it shows each whole line of the chunk.  The script then shrinks the box of each
chunk to the ink inside it, and extends the box sideways over ink that continues the
same line of handwriting.
Both times, Claude sees the context of the handwriting:  the printed text on the page
(such as the question that a handwritten answer answers), the text layer of the PDF
file if it has one, and the --context file if any.  Claude reads each page on its own,
without the transcriptions of other pages, so that one student's answer on an earlier
page of a scan cannot influence how Claude reads another student's answer.

Examples:
    visible-ocr.py scanned.pdf
    visible-ocr.py scanned.pdf ./output
    visible-ocr.py ./scanned_exams ./output
    visible-ocr.py "./scanned_exams/2026-*.pdf" ./output
    visible-ocr.py --mode feedback --context handwriting-notes.md marked-up.pdf

Notes:
    - The script sends an image of each page to Anthropic.
    - Each page costs two requests to Claude, about 20 cents in all with the default
      model and effort.  The Anthropic Console's usage page shows what a run cost.
    - The script reads several pages at once, from one file or from several; --jobs
      sets how many.  More pages at once make the API's rate limits likelier to
      refuse requests; if the script fails because of them, use a smaller --jobs.
    - When Claude declines to read a page, the script puts a box saying so at the top
      of the page.  When Claude declines only to read the close-ups of a page, the
      script uses Claude's first transcriptions of the page.
    - The script retries each request to Claude several times when the API is busy.
      If the API stays busy, the script waits a minute or two and reads the page again.
    - When the script fails on a file, it reports the failure and continues with the
      next file.  It exits with status 1 if it failed on any file.
    - The script writes each output file under a temporary name, and renames it when
      it is complete, so a failure or an interruption leaves no partial output file.
    - Each output file also holds each page's chunks, with where Claude found each one,
      as JSON in a stream that viewers ignore.  The catalog of the PDF file refers to
      the stream by the key /VisibleOCRTranscriptions.

Prerequisites:
    - uv (https://docs.astral.sh/uv/)
    - Credentials for the Anthropic API (see https://platform.claude.com/).  If the
      environment variable ANTHROPIC_API_KEY is set, the script uses it as the API
      key.  Otherwise, if the file ~/private/anthropic_api_key exists, the script uses
      its text as the API key.  Otherwise, the script uses the credentials that the
      Anthropic SDK finds, such as a profile from `ant auth login`.
"""

from __future__ import annotations

import argparse
import base64
import concurrent.futures
import contextlib
import glob
import html
import io
import json
import math
import os
import sys
import tempfile
import time
import traceback
from pathlib import Path
from typing import Any, NamedTuple, NoReturn

import anthropic  # ty: ignore[import-not-found]
import numpy as np  # ty: ignore[import-not-found]
import pymupdf  # ty: ignore[import-not-found]
from PIL import Image  # ty: ignore[import-not-found]

# The default model.  The model must be Claude 4.7 or later, because the script sizes each
# image for the image limits of those models.
DEFAULT_MODEL = "claude-opus-5-5"

# The models for which the script requests a server-side fallback to another model when
# the model declines a request.
FALLBACK_MODELS = frozenset(
    {
        "claude-opus-5-5",
        "claude-opus-5",
        "claude-sonnet-5-5",
        "claude-fable-5-1",
        "claude-fable-5-2",
    }
)
FALLBACK_BETA = "server-side-fallback-2026-07-01"

# The largest image that Claude reads without shrinking it:  the longest edge in pixels,
# and the number of visual tokens, each of which covers 28x28 pixels.
MAX_IMAGE_EDGE = 2576
MAX_IMAGE_TOKENS = 4784

# The resolution at which the script renders each page, from which it cuts close-ups.
RENDER_DPI = 300
# The longest edge, in pixels, of a rendered page; a larger page renders at a lower DPI.
MAX_RENDER_EDGE = 6000

# The least margin, in points, above and below a chunk in its close-up, for a page that
# is PAGE_WIDTH points wide.
CLOSE_UP_MARGIN = 12
PAGE_WIDTH = 612

# The most close-ups that one request to Claude holds.
CLOSE_UPS_PER_REQUEST = 20

# How many times the client retries a request that fails because the API is busy or
# unavailable.
MAX_RETRIES = 8
# How many times the script reads a page when the API stays busy or unavailable after the
# client's retries, and how long, in seconds, it waits before each later attempt, times
# the number of the attempt.
MAX_PAGE_ATTEMPTS = 3
PAGE_RETRY_DELAY = 60

# The font size of each transcription, in points.
FONT_SIZE = 10
# The space, in points, between a box's edge and its text.
TEXT_INSET = 1.5
# The widths, in points, of the text of a box that the script tries, in addition to
# widths that depend on the handwriting.
TEXT_WIDTHS = (72, 108, 144, 216, 288, 432)
# The narrowest text, in points, of a box to the right of its handwriting.
MIN_RIGHT_WIDTH = 40

# The size, in points, of each cell of the grid in which the script looks for empty space.
GRID_CELL = 2
# A cell of the grid holds ink if it is darker than the page's background by more than
# this, on a scale from 0 (black) to 255 (white).
INK_CONTRAST = 12
# A horizontal line of ink at least this long and at most this thick, in points, is a rule
# (such as a line on which to write an answer), which a box can hide.
MIN_RULE_LENGTH = 36
MAX_RULE_THICKNESS = 6
# The script extends the box of a chunk of handwriting sideways over ink that is at most
# this far, in points, from the box and in the same line of handwriting.
MAX_WORD_GAP = 20
# A box is beside its handwriting if they are at most this far apart, in points.
BESIDE_GAP = 6
# The cost of hiding one cell of another box and of ink other than the box's own
# handwriting.
OTHER_BOX_COST = 20
OTHER_INK_COST = 10
# In feedback mode, the cost of hiding one cell of the box's own handwriting, and the cost
# of each point of distance between a box and its handwriting.  The script uses these
# costs only when no empty space near the handwriting is big enough for a box.
FEEDBACK_OWN_INK_COST = 1
FEEDBACK_DISTANCE_COST = 0.05
# In feedback mode, how far, in points, from its handwriting the script puts a box in
# empty space; it draws a line from a box that is not beside its handwriting.
FEEDBACK_SEARCH_RADIUS = 108
# In exam mode, the cost of hiding one cell of the box's own handwriting, and the costs of
# each point by which a box's top is above the top of its handwriting, of each point by
# which a box's top is below the top of its handwriting, of each point of a box's height
# (so a box with fewer lines is better), of each point by which a box extends below its
# handwriting (where it can take the place of the box of the next answer), and of each
# point by which a box extends to the left of its handwriting.
EXAM_OWN_INK_COST = 1
EXAM_ABOVE_COST = 6
EXAM_LOWER_COST = 1
EXAM_HEIGHT_COST = 3
EXAM_BELOW_COST = 2
EXAM_LEFT_COST = 1

# The description of the pages that Claude reads, for each mode.
MODE_PROMPTS = {
    "exam": "The pages are an exam on which students wrote answers by hand.",
    "feedback": "The pages are a document on which an instructor wrote comments by hand.",
}

SYSTEM_PROMPT = """\
You transcribe the handwriting on scanned pages, so that a reader who struggles to read \
the handwriting can read typed text instead.  A page is usually part of a paper or other \
document that an instructor marked up with handwritten comments, or part of an exam on \
which a student wrote answers by hand.  On an exam, the reader is a grader who grades \
the answers from your transcription, so a transcription that is better than what the \
student wrote is wrong.

Rules for each transcription:
- Transcribe exactly what the writer wrote, not what the writer meant or should have \
written.  Keep each misspelling, grammatical error, wrong answer, wrong number, and \
incomplete step.
- Use the context (such as the printed text on the page, the question that an answer \
responds to, and the other context that you are given) only to choose among readings \
that the handwriting itself supports.  Never use the context to complete, correct, or \
improve what the writer wrote.
- When the handwriting supports more than one reading of a word, give the most likely \
reading and write "[?]" immediately after it.
- Write "[illegible]" for a word that you cannot read at all.
- Omit crossed-out text:  transcribe only what the writer left standing.
- Keep the writer's line breaks where they separate items, such as the lines of a list, \
of a derivation, or of code.  Otherwise, join the lines of a paragraph with spaces.
- Write mathematics as plain text with Unicode symbols, such as "x² + 2x ≤ ∫ f(t) dt".
- In code, keep the indentation.

How to divide the handwriting into chunks:
- A chunk is the handwriting that a reader reads as one unit, such as one margin \
comment, one answer to one part of a question, or one label.  Do not merge separate \
comments or answers into one chunk, and do not split one comment or answer into several \
chunks.
- Never report printed text, not even printed text that has handwriting next to it.
- Never report crossed-out writing, and never report a scribble or a doodle:  a mark \
that is neither writing nor a symbol with a meaning, even if a stroke of it looks like a \
digit or a letter.
- Give each chunk a box:  the pixel coordinates, in the image of the whole page, of the \
left, top, right, and bottom edges of the chunk's ink.  The box must contain all of the \
chunk's ink and as little else as possible.
- Give each chunk a kind:
  - "text":  words, numbers, mathematics, or code.  Its text is its transcription.
  - "mark":  a symbol that stands alone, such as a check mark, an X, or a face.  Its \
text describes the mark in parentheses, such as "(check mark)" or "(smiling face)".
  - "drawing":  a diagram, a sketch, an arrow, a line, or a mark on printed text, such \
as an underline, a circle, or a bracket.  Its text describes the drawing briefly.  The \
reader still sees each drawing, so each label that is written inside a diagram is a \
separate "text" chunk.
- Set "code" to true for a chunk of program code, and to false otherwise."""

# The JSON schema of Claude's report of the chunks on a page.
FIND_SCHEMA: dict[str, Any] = {
    "type": "object",
    "properties": {
        "chunks": {
            "type": "array",
            "items": {
                "type": "object",
                "properties": {
                    "left": {"type": "integer"},
                    "top": {"type": "integer"},
                    "right": {"type": "integer"},
                    "bottom": {"type": "integer"},
                    "kind": {"type": "string", "enum": ["text", "mark", "drawing"]},
                    "text": {"type": "string"},
                    "code": {"type": "boolean"},
                },
                "required": ["left", "top", "right", "bottom", "kind", "text", "code"],
                "additionalProperties": False,
            },
        }
    },
    "required": ["chunks"],
    "additionalProperties": False,
}

# The JSON schema of Claude's corrected transcriptions and boxes of the chunks in close-ups.
REFINE_SCHEMA: dict[str, Any] = {
    "type": "object",
    "properties": {
        "chunks": {
            "type": "array",
            "items": {
                "type": "object",
                "properties": {
                    "number": {"type": "integer"},
                    "text": {"type": "string"},
                    "left": {"type": "integer"},
                    "top": {"type": "integer"},
                    "right": {"type": "integer"},
                    "bottom": {"type": "integer"},
                },
                "required": ["number", "text", "left", "top", "right", "bottom"],
                "additionalProperties": False,
            },
        }
    },
    "required": ["chunks"],
    "additionalProperties": False,
}


API_KEY_FILE = Path("~/private/anthropic_api_key").expanduser()
"""The file whose text, if the file exists, is the Anthropic API key."""


class Options(NamedTuple):
    """The settings for reading and covering handwriting."""

    model: str = DEFAULT_MODEL
    """The Claude model that reads the handwriting, such as "claude-opus-5-5"."""
    effort: str = "high"
    """How hard Claude works on each request:  "low", "medium", "high", "xhigh", or "max"."""
    context: str = ""
    """Text that helps Claude read the handwriting, or the empty string."""
    mode: str = "exam"
    """ "exam" for answers on an exam, or "feedback" for comments on a document."""
    color: tuple[float, float, float] = (0, 0, 1)
    """The color of each transcription and each box's border, as RGB components from 0 to 1."""


class Chunk(NamedTuple):
    """One chunk of handwriting on a page, which the script covers with a box."""

    rect: pymupdf.Rect
    """The chunk's box, in the coordinates of the displayed page.

    The displayed page is the page as a viewer shows it, after its rotation and CropBox
    apply.  Its origin is the top left corner, and its unit is the point (1/72 inch).
    """
    kind: str
    """ "text" for handwritten words, numbers, mathematics, or code; "mark" for a notice
    from the script, such as that Claude declined to read the page."""
    text: str
    """The transcription, or the notice."""
    code: bool
    """True if the chunk is program code."""


class PixelChunk(NamedTuple):
    """One chunk of handwriting as Claude reports it, in the pixels of a page image."""

    left: int
    top: int
    right: int
    bottom: int
    kind: str
    """ "text", "mark", or "drawing"."""
    text: str
    """The transcription, or a description of a mark or drawing."""
    code: bool
    """True if the chunk is program code."""


class PageDeclinedError(Exception):
    """Claude declined to read a page."""


class PageImage(NamedTuple):
    """An image of a page, which a Reader reads without using PyMuPDF."""

    number: int
    """The number of the page, counted from 1."""
    rendered: Image.Image
    """The image of the displayed page, from render_page."""
    points_per_pixel: float
    """The size of each pixel of `rendered`, in points."""


class Reader:
    """Reads the handwriting on the pages of one PDF file with Claude.

    Several threads can call read_page at once:  a Reader changes no state after its
    constructor, and it uses only PyMuPDF's geometry classes, such as Rect, because
    PyMuPDF does not support threads otherwise.
    """

    def __init__(
        self,
        client: anthropic.Anthropic,
        options: Options,
        document_text: str,
        page_count: int,
        name: str,
    ) -> None:
        """Creates a reader for a PDF file.

        Args:
            client: a client of the Anthropic API
            options: the settings for reading handwriting
            document_text: the text layer of the PDF file, or the empty string
            page_count: the number of pages of the PDF file
            name: the file name of the PDF file; used for diagnostics
        """  # ruff: ignore[non-imperative-mood] A constructor's summary is "Creates a ...".
        self.client = client
        self.options = options
        self.name = name
        self.page_count = page_count
        system = SYSTEM_PROMPT + "\n\n" + MODE_PROMPTS[options.mode]
        if options.context:
            system += (
                "\n\nContext that the user supplied about the handwriting:\n<context>\n"
                f"{options.context}\n</context>"
            )
        self.system: list[dict[str, Any]] = [
            {"type": "text", "text": system, "cache_control": {"type": "ephemeral"}}
        ]
        # The content that starts each request about the file, so that the API can cache it.
        self.document_blocks: list[dict[str, Any]] = []
        if document_text:
            self.document_blocks.append(
                {
                    "type": "text",
                    "text": "The text layer of the PDF file, which might include text that"
                    " is not on this page:\n<document_text>\n"
                    f"{document_text}\n</document_text>",
                    "cache_control": {"type": "ephemeral"},
                }
            )

    def read_page(self, page: PageImage) -> list[Chunk]:
        """Return the chunks of handwriting on `page` that the script covers.

        Args:
            page: an image of a page of the PDF file

        If Claude declines to find the handwriting on the page, the method raises
        PageDeclinedError.  If Claude declines only to read the close-ups, the method
        prints a warning and returns Claude's first transcriptions and boxes.

        Returns:
            each chunk of kind "text" whose transcription is not empty, in reading order
        """
        rendered = page.rendered
        overview = rendered.resize(fit_size(*rendered.size), Image.Resampling.LANCZOS)
        found = self.find_chunks(page.number, overview)
        # Convert each box to the pixels of the rendered page.
        x_scale = rendered.width / overview.width
        y_scale = rendered.height / overview.height
        chunks: list[PixelChunk] = []
        for c in found:
            left = max(0, min(c.left, c.right)) * x_scale
            right = min(overview.width, max(c.left, c.right)) * x_scale
            top = max(0, min(c.top, c.bottom)) * y_scale
            bottom = min(overview.height, max(c.top, c.bottom)) * y_scale
            if c.kind != "text" or right <= left or bottom <= top or not c.text.strip():
                continue
            chunks.append(
                c._replace(
                    left=round(left), top=round(top), right=round(right), bottom=round(bottom)
                )
            )

        texts = [i for i, c in enumerate(chunks) if c.kind == "text"]
        for start in range(0, len(texts), CLOSE_UPS_PER_REQUEST):
            batch = texts[start : start + CLOSE_UPS_PER_REQUEST]
            try:
                refined = self.refine_chunks(
                    page.number, overview, rendered, [chunks[i] for i in batch]
                )
            except PageDeclinedError:
                print(
                    f"visible-ocr.py: warning: {self.name}: Claude declined to read the"
                    f" close-ups of page {page.number}, so the output shows Claude's"
                    " first transcriptions",
                    file=sys.stderr,
                )
                continue
            for number, chunk in refined.items():
                chunks[batch[number - 1]] = chunk

        return [
            Chunk(
                rect=pymupdf.Rect(c.left, c.top, c.right, c.bottom) * page.points_per_pixel,
                kind=c.kind,
                # Keep the indentation of the first line of code.
                text=c.text.strip("\n") if c.code else c.text.strip(),
                code=c.code,
            )
            for c in chunks
            # Claude gives an empty transcription of a chunk that is all crossed out.
            if c.text.strip()
        ]

    def find_chunks(self, page_number: int, overview: Image.Image) -> list[PixelChunk]:
        """Return each chunk of handwriting that Claude finds in `overview`.

        Args:
            page_number: the number of the page, counted from 1
            overview: an image of the page, which fits the image limits of Claude

        Returns:
            each chunk, with its box in the pixels of `overview`
        """
        content = [
            *self.document_blocks,
            image_block(overview),
            {
                "type": "text",
                "text": f"This image is page {page_number} of {self.page_count}.  It is"
                f" {overview.width}x{overview.height} pixels.  Report each chunk of"
                " handwriting on the page, in reading order.",
            },
        ]
        result = self.ask(content, FIND_SCHEMA)
        return [PixelChunk(**chunk) for chunk in result["chunks"]]

    def refine_chunks(
        self,
        page_number: int,
        overview: Image.Image,
        rendered: Image.Image,
        chunks: list[PixelChunk],
    ) -> dict[int, PixelChunk]:
        """Return Claude's transcription and box of a close-up of each of `chunks`.

        Args:
            page_number: the number of the page, counted from 1
            overview: an image of the page, which fits the image limits of Claude
            rendered: a higher-resolution image of the page
            chunks: chunks on the page, with their boxes in the pixels of `rendered`

        Returns:
            a map from each chunk's number (its index in `chunks` plus 1) to the chunk with
            Claude's new transcription and, if Claude gives a box inside the close-up, its
            new box, in the pixels of `rendered`
        """
        content: list[dict[str, Any]] = [
            *self.document_blocks,
            image_block(overview),
            {
                "type": "text",
                "text": f"This image is page {page_number} of {self.page_count}.  Each"
                " image after it is a close-up of one chunk of handwriting on the page,"
                " after your first transcription of the chunk.  Read each close-up"
                " carefully, and give your final transcription of each chunk, following"
                " the same rules.  Correct the first transcription wherever the close-up"
                " shows that it is wrong.  If the whole chunk is crossed out or is a"
                " scribble, give an empty transcription.  A close-up can show the edges of"
                " other handwriting; transcribe only the chunk that the first"
                " transcription describes.  Also give the chunk's box:  the pixel"
                " coordinates, in the close-up, of the left, top, right, and bottom edges"
                " of the chunk's ink.  The box must contain all of the chunk's ink and as"
                " little else as possible; in particular, it must not contain printed"
                " text.",
            },
        ]
        close_ups = [close_up(rendered, chunk) for chunk in chunks]
        for number, (chunk, view) in enumerate(zip(chunks, close_ups, strict=True), start=1):
            content.extend(
                (
                    {
                        "type": "text",
                        "text": f"Chunk {number}.  Its close-up is {view.image.width}x"
                        f"{view.image.height} pixels.  First transcription:\n{chunk.text}",
                    },
                    image_block(view.image),
                )
            )
        result = self.ask(content, REFINE_SCHEMA)
        refined: dict[int, PixelChunk] = {}
        for item in result["chunks"]:
            number = item["number"]
            if not 1 <= number <= len(chunks):
                continue
            first = chunks[number - 1]
            in_close_up = first._replace(
                text=item["text"],
                left=item["left"],
                top=item["top"],
                right=item["right"],
                bottom=item["bottom"],
            )
            refined[number] = close_ups[number - 1].on_page(in_close_up) or first._replace(
                text=item["text"]
            )
        return refined

    def ask(self, content: list[dict[str, Any]], schema: dict[str, Any]) -> dict[str, Any]:
        """Return Claude's response to `content`, which follows `schema`.

        Args:
            content: the content blocks of the request
            schema: a JSON schema of the response

        Returns:
            the response, as a dict parsed from Claude's JSON

        Raises:
            PageDeclinedError: if Claude declines the request
        """
        extra: dict[str, Any] = {}
        if self.options.model in FALLBACK_MODELS:
            extra = {"betas": [FALLBACK_BETA], "fallbacks": "default"}
        with self.client.beta.messages.stream(
            model=self.options.model,
            max_tokens=64000,
            system=self.system,
            messages=[{"role": "user", "content": content}],
            output_config={
                "effort": self.options.effort,
                "format": {"type": "json_schema", "schema": schema},
            },
            **extra,
        ) as stream:
            message = stream.get_final_message()
        if message.stop_reason == "refusal":
            raise PageDeclinedError
        if message.stop_reason == "max_tokens":
            error_message = "Claude's response exceeded the maximum length"
            raise RuntimeError(error_message)
        # A "fallback" block separates the text of a model that declined from the text of
        # the model that took over.
        text = ""
        for block in message.content:
            if block.type == "fallback":
                text = ""
            elif block.type == "text":
                text += block.text
        return json.loads(text)


def render_page(page: pymupdf.Page) -> Image.Image:
    """Return an image of `page` as a viewer displays it, at high resolution.

    Args:
        page: a page

    Returns:
        an RGB image at RENDER_DPI, or at a lower resolution if the page is large
    """
    longest_edge = max(page.rect.width, page.rect.height)
    dpi = min(RENDER_DPI, MAX_RENDER_EDGE * 72 / longest_edge)
    pixmap = page.get_pixmap(dpi=round(dpi), alpha=False, colorspace=pymupdf.csRGB)
    return Image.frombytes("RGB", (pixmap.width, pixmap.height), pixmap.samples)


def fit_size(width: int, height: int) -> tuple[int, int]:
    """Return the largest size that fits Claude's image limits, for an image of `width` by `height`.

    Args:
        width: an image's width, in pixels
        height: the image's height, in pixels

    Returns:
        the width and height, which equal `width` and `height` if the image already fits
    """

    def fits(w: int, h: int) -> bool:
        return (
            math.ceil(w / 28) * 28 <= MAX_IMAGE_EDGE
            and math.ceil(h / 28) * 28 <= MAX_IMAGE_EDGE
            and math.ceil(w / 28) * math.ceil(h / 28) <= MAX_IMAGE_TOKENS
        )

    if fits(width, height):
        return width, height
    if height > width:
        h, w = fit_size(height, width)
        return w, h
    aspect = width / height
    # Binary search, in which lo always fits and hi never fits.
    lo, hi = 1, width
    while lo + 1 < hi:
        mid = (lo + hi) // 2
        if fits(mid, max(round(mid / aspect), 1)):
            lo = mid
        else:
            hi = mid
    return lo, max(round(lo / aspect), 1)


class CloseUp(NamedTuple):
    """An image of part of a page, around one chunk of handwriting."""

    image: Image.Image
    left: int
    """The left edge of the part, in the pixels of the image of the whole page."""
    top: int
    """The top edge of the part, in the pixels of the image of the whole page."""
    scale: float
    """The number of pixels of the image of the whole page per pixel of `image`."""

    def on_page(self, chunk: PixelChunk) -> PixelChunk | None:
        """Return `chunk` with its box in the pixels of the image of the whole page.

        Args:
            chunk: a chunk whose box is in the pixels of `image`

        Returns:
            the chunk, or None if its box is empty after the script clips it to `image`
        """
        left = max(0, min(chunk.left, chunk.right))
        right = min(self.image.width, max(chunk.left, chunk.right))
        top = max(0, min(chunk.top, chunk.bottom))
        bottom = min(self.image.height, max(chunk.top, chunk.bottom))
        if right <= left or bottom <= top:
            return None
        return chunk._replace(
            left=self.left + round(left * self.scale),
            top=self.top + round(top * self.scale),
            right=self.left + round(right * self.scale),
            bottom=self.top + round(bottom * self.scale),
        )


def close_up(rendered: Image.Image, chunk: PixelChunk) -> CloseUp:
    """Return a close-up of `chunk`, with a margin around it.

    Args:
        rendered: an image of a page
        chunk: a chunk of handwriting, with its box in the pixels of `rendered`

    Returns:
        the part of `rendered` around `chunk`, shrunk if necessary to fit the image limits
        of Claude.  The part spans the width of `rendered`, so that it shows all of each
        line of `chunk` even if `chunk`'s box is too narrow.
    """
    height = chunk.bottom - chunk.top
    margin = max(round(CLOSE_UP_MARGIN * rendered.width / PAGE_WIDTH), round(0.4 * height))
    top = max(0, chunk.top - margin)
    image = rendered.crop((0, top, rendered.width, min(rendered.height, chunk.bottom + margin)))
    width = image.width
    size = fit_size(*image.size)
    if size != image.size:
        image = image.resize(size, Image.Resampling.LANCZOS)
    return CloseUp(image, 0, top, width / image.width)


def image_block(image: Image.Image) -> dict[str, Any]:
    """Return a content block that shows Claude `image`.

    Args:
        image: an RGB image

    Returns:
        the content block, which holds the image as a JPEG file
    """
    buffer = io.BytesIO()
    image.save(buffer, format="JPEG", quality=90)
    data = base64.standard_b64encode(buffer.getvalue()).decode("ascii")
    return {"type": "image", "source": {"type": "base64", "media_type": "image/jpeg", "data": data}}


def chunk_html(chunk: Chunk) -> str:
    """Return the HTML that shows the transcription of `chunk`.

    Args:
        chunk: a chunk of handwriting

    Returns:
        the HTML
    """
    text = html.escape(chunk.text)
    if chunk.kind == "mark":
        return f"<i>{text}</i>"
    if chunk.code:
        return f'<span class="code">{text}</span>'
    return text


def chunk_css(color: tuple[float, float, float]) -> str:
    """Return the CSS of the transcription in a box.

    Args:
        color: the text color, as RGB components from 0 to 1

    Returns:
        the CSS
    """
    hex_color = "#" + "".join(f"{round(255 * c):02x}" for c in color)
    return (
        f"* {{font-family: sans-serif; font-size: {FONT_SIZE}pt; color: {hex_color};"
        " white-space: pre-wrap; margin: 0; padding: 0}"
        " .code {font-family: monospace}"
    )


def grow(rect: pymupdf.Rect, amount: float) -> pymupdf.Rect:
    """Return `rect` extended by `amount` on each side.

    Args:
        rect: a rectangle
        amount: the distance by which to move each side outward; a negative distance
            moves each side inward

    Returns:
        the extended rectangle
    """
    return pymupdf.Rect(rect.x0 - amount, rect.y0 - amount, rect.x1 + amount, rect.y1 + amount)


class BoxSize(NamedTuple):
    """The size of a box that holds a transcription, in points."""

    width: float
    height: float


def text_extent(text_html: str, css: str, width: float, max_height: float) -> pymupdf.Point | None:
    """Return the width and height that `text_html` fills when it wraps at `width`.

    Args:
        text_html: HTML
        css: the CSS of `text_html`
        width: the width at which the text wraps, in points
        max_height: the greatest height to allow, in points

    Returns:
        the bottom right corner of the text, whose top left corner is (0, 0), or None if
        the text is taller than `max_height`
    """
    # insert_htmlbox, which draws the text, adds the same margin.
    story = pymupdf.Story(html=text_html, user_css="body {margin:1px;}" + css)
    more, filled = story.place(pymupdf.Rect(0, 0, width, max_height))
    if more:
        return None
    return pymupdf.Rect(filled).br


def box_sizes(chunk: Chunk, text_html: str, css: str, page_rect: pymupdf.Rect) -> list[BoxSize]:
    """Return the sizes of box that are just big enough for `text_html`, in several shapes.

    Args:
        chunk: a chunk of handwriting
        text_html: the HTML of the chunk's transcription
        css: the CSS of `text_html`
        page_rect: the rectangle of the displayed page that holds the chunk

    Returns:
        the sizes, each at most the size of the page
    """
    max_width = page_rect.width - 2 * TEXT_INSET
    max_height = page_rect.height - 2 * TEXT_INSET

    def shrink(width: float) -> tuple[float, float] | None:
        """Return the narrowest text size that is no taller than at `width`.

        Returns:
            the width and height of the text, or None if it does not fit on the page
        """
        extent = text_extent(text_html, css, width, max_height)
        if extent is None:
            return None
        # A binary search, in which `hi` is always a width at which the text is no taller
        # than at `width`.
        lo, hi = 0.0, width
        while hi - lo > 1:
            mid = (lo + hi) / 2
            narrower = text_extent(text_html, css, mid, max_height)
            if narrower is not None and narrower.y <= extent.y + 0.1:
                hi = mid
            else:
                lo = mid
        # A word wider than `hi` makes the text wider than `hi`.
        narrowest = text_extent(text_html, css, hi, max_height) or extent
        return max(hi, narrowest.x), extent.y

    # The size of the text when the script wraps only lines wider than the page.
    natural = shrink(max_width)
    if natural is None:
        return []
    candidates = [natural]
    # The script does not wrap the lines of code.  It wraps prose that is narrower than
    # the narrowest of TEXT_WIDTHS only to fit it to the right of its handwriting.
    if not chunk.code:
        right_width = page_rect.x1 - chunk.rect.x1 - BESIDE_GAP - 2 * TEXT_INSET - 1
        widths = {chunk.rect.width / 2, chunk.rect.width, *TEXT_WIDTHS}
        narrowest = min(natural[0], TEXT_WIDTHS[0])
        if right_width >= MIN_RIGHT_WIDTH:
            widths.add(right_width)
            narrowest = min(narrowest, right_width)
        candidates.extend(shrink(w) for w in widths if narrowest <= w < natural[0])
    return sorted(
        {
            BoxSize(
                round(text_width + 2 * TEXT_INSET + 0.5, 1),
                round(text_height + 2 * TEXT_INSET + 0.5, 1),
            )
            for text_width, text_height in filter(None, candidates)
            if text_width <= max_width
        }
    )


def ink_map(page: pymupdf.Page) -> tuple[np.ndarray, float]:
    """Return a grid that shows where `page` holds ink, such as text or a drawing.

    The grid omits each rule, such as a line on which to write an answer, because a box
    can hide a rule without hiding anything that a reader needs.

    Args:
        page: a page

    Returns:
        a 2-D array of booleans, one row for each row of cells of the displayed page, in
        which a cell is True if it holds ink; and the size of each cell, in points
    """
    pixmap = page.get_pixmap(dpi=round(72 / GRID_CELL), colorspace=pymupdf.csGRAY, alpha=False)
    gray = np.frombuffer(pixmap.samples, dtype=np.uint8).reshape(pixmap.height, pixmap.width)
    cell = page.rect.width / pixmap.width
    ink = gray.astype(np.int16) < np.median(gray) - INK_CONTRAST
    # Omit each speck of dust or noise:  a cell of ink with fewer than two neighbors of ink.
    padded = np.pad(ink.astype(np.int8), 1)
    neighborhood = sum(
        padded[1 + dy : 1 + dy + ink.shape[0], 1 + dx : 1 + dx + ink.shape[1]]
        for dy in (-1, 0, 1)
        for dx in (-1, 0, 1)
    )
    ink &= neighborhood >= 3

    # A cell is part of a rule if it is in a long horizontal run of ink and in a short
    # vertical run of ink.  So the script keeps each stroke of handwriting that crosses a
    # rule.
    in_long_run = np.zeros_like(ink)
    min_run = math.ceil(MIN_RULE_LENGTH / cell)
    for row in range(ink.shape[0]):
        for start, end in ink_runs(ink[row]):
            if end - start >= min_run:
                in_long_run[row, start:end] = True
    in_thin_run = np.zeros_like(ink)
    max_thickness = max(1, math.floor(MAX_RULE_THICKNESS / cell))
    for column in range(ink.shape[1]):
        for start, end in ink_runs(ink[:, column]):
            if end - start <= max_thickness:
                in_thin_run[start:end, column] = True
    ink &= ~(in_long_run & in_thin_run)
    return ink, cell


def ink_runs(line: np.ndarray) -> list[tuple[int, int]]:
    """Return the start and end of each run of True values in `line`.

    Args:
        line: a 1-D array of booleans

    Returns:
        for each maximal run of True values, the index of its first element and the index
        just after its last element
    """
    edges = np.flatnonzero(np.diff(np.concatenate(([0], line.view(np.int8), [0]))))
    return list(zip(edges[::2].tolist(), edges[1::2].tolist(), strict=True))


def near_ink(ink: np.ndarray) -> np.ndarray:
    """Return a grid in which a cell is True if it or one of its neighbors holds ink.

    The script places each box by this grid, so that a box keeps a small gap from ink.

    Args:
        ink: a 2-D array of booleans, in which a cell is True if it holds ink

    Returns:
        the grid, of the same shape as `ink`
    """
    vertical = ink.copy()
    vertical[1:, :] |= ink[:-1, :]
    vertical[:-1, :] |= ink[1:, :]
    near = vertical.copy()
    near[:, 1:] |= vertical[:, :-1]
    near[:, :-1] |= vertical[:, 1:]
    return near


def cell_slices(rect: pymupdf.Rect, cell: float, shape: tuple[int, ...]) -> tuple[slice, slice]:
    """Return the rows and columns of the cells of a grid that `rect` overlaps.

    Args:
        rect: a rectangle, in the coordinates of the displayed page
        cell: the size of each cell of the grid, in points
        shape: the number of rows and columns of the grid

    Returns:
        a slice of the rows and a slice of the columns of the grid
    """
    return (
        slice(max(0, math.floor(rect.y0 / cell)), min(shape[0], math.ceil(rect.y1 / cell))),
        slice(max(0, math.floor(rect.x0 / cell)), min(shape[1], math.ceil(rect.x1 / cell))),
    )


def shrink_to_ink(rect: pymupdf.Rect, ink: np.ndarray, cell: float) -> pymupdf.Rect:
    """Return the smallest rectangle that holds the ink of `rect`.

    Claude's box of a chunk of handwriting can be bigger than the chunk.

    Args:
        rect: the box of a chunk of handwriting, in the coordinates of the displayed page
        ink: a 2-D array of booleans, in which a cell is True if it holds ink
        cell: the size of each cell of `ink`, in points

    Returns:
        the smallest rectangle that holds each cell of ink that overlaps `rect` grown by
        one cell, or `rect` if there is no such cell
    """
    rows, columns = cell_slices(grow(rect, cell), cell, ink.shape)
    region = ink[rows, columns]
    if not region.any():
        return rect
    inked_rows = np.flatnonzero(region.any(axis=1))
    inked_columns = np.flatnonzero(region.any(axis=0))
    return pymupdf.Rect(
        (columns.start + inked_columns[0]) * cell,
        (rows.start + inked_rows[0]) * cell,
        (columns.start + inked_columns[-1] + 1) * cell,
        (rows.start + inked_rows[-1] + 1) * cell,
    )


def extend_along_line(
    rect: pymupdf.Rect, ink: np.ndarray, cell: float, others: list[pymupdf.Rect]
) -> pymupdf.Rect:
    """Return `rect` extended sideways over the ink that continues its line of handwriting.

    Claude's box of a chunk of handwriting can be narrower than the chunk.  The returned
    rectangle takes in each run of ink, in the rows of `rect` that hold most of its ink,
    that is at most MAX_WORD_GAP from `rect` or from another such run, up to the nearest of
    `others` in the same rows.

    Args:
        rect: the box of a chunk of handwriting, in the coordinates of the displayed page
        ink: a 2-D array of booleans, in which a cell is True if it holds ink
        cell: the size of each cell of `ink`, in points
        others: the boxes of the other chunks on the page

    Returns:
        the extended rectangle, which equals `rect` if no ink continues its line
    """
    rows, columns = cell_slices(rect, cell, ink.shape)
    region = ink[rows, columns]
    if not region.any():
        return rect
    # The rows of the body of the handwriting, without the ascenders and descenders that
    # reach into the neighboring lines.
    per_row = region.sum(axis=1)
    body = np.flatnonzero(per_row >= 0.25 * per_row.max())
    body_top = rows.start + body[0]
    body_bottom = rows.start + body[-1] + 1
    inked = ink[body_top:body_bottom].any(axis=0)

    # The columns that the box can take in:  up to the nearest other box in the same rows.
    lowest, highest = 0, ink.shape[1]
    for other in others:
        if other.y1 <= body_top * cell or other.y0 >= body_bottom * cell:
            continue
        if other.x0 >= rect.x1:
            highest = min(highest, math.floor(other.x0 / cell))
        elif other.x1 <= rect.x0:
            lowest = max(lowest, math.ceil(other.x1 / cell))

    max_gap = math.ceil(MAX_WORD_GAP / cell)
    start, end = columns.start, columns.stop
    column = end
    while column < highest and column - end <= max_gap:
        if inked[column]:
            end = column + 1
        column += 1
    column = start - 1
    while column >= lowest and start - 1 - column <= max_gap:
        if inked[column]:
            start = column
        column -= 1
    if (start, end) == (columns.start, columns.stop):
        return rect
    return shrink_to_ink(pymupdf.Rect(start * cell, rect.y0, end * cell, rect.y1), ink, cell)


def box_costs(
    anchor: pymupdf.Rect, size: BoxSize, table: np.ndarray, cell: float
) -> tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray]:
    """Return the cost and position of each place for a box of `size`.

    Args:
        anchor: the box of a chunk of handwriting, in the coordinates of the displayed page
        size: the size of a box that holds the chunk's transcription
        table: the summed-area table of the cost of covering each cell of the displayed
            page, with a row and a column of zeros first
        cell: the size of each cell, in points

    Returns:
        four 2-D arrays, indexed by the row and column of the box's top left cell:  the
        total cost of the cells that the box covers; the top of the box, in points (one
        column); the left of the box, in points (one row); and the distance from the box
        to `anchor`, in points
    """
    height = math.ceil(size.height / cell)
    width = math.ceil(size.width / cell)
    covered = (
        table[height:, width:]
        - table[:-height, width:]
        - table[height:, :-width]
        + table[:-height, :-width]
    )
    tops = np.arange(table.shape[0] - height)[:, None] * cell
    lefts = np.arange(table.shape[1] - width)[None, :] * cell
    dx = np.maximum(0, np.maximum(anchor.x0 - (lefts + size.width), lefts - anchor.x1))
    dy = np.maximum(0, np.maximum(anchor.y0 - (tops + size.height), tops - anchor.y1))
    return covered, tops, lefts, np.hypot(dx, dy)


def summed_area_table(cost: np.ndarray) -> np.ndarray:
    """Return the summed-area table of `cost`, with a row and a column of zeros first.

    Args:
        cost: a 2-D array

    Returns:
        an array whose element [r, c] is the sum of `cost[:r, :c]`
    """
    table = np.zeros((cost.shape[0] + 1, cost.shape[1] + 1))
    table[1:, 1:] = cost.cumsum(axis=0).cumsum(axis=1)
    return table


def place_exam_box(
    anchor: pymupdf.Rect,
    sizes: list[BoxSize],
    cost: np.ndarray,
    cell: float,
    others: list[pymupdf.Rect],
) -> pymupdf.Rect | None:
    """Return where to put a box for the handwritten answer in `anchor`, in exam mode.

    The box is beside `anchor` or overlaps it.  First, the script finds the box that
    minimizes a score:  the total cost of the cells that it covers plus EXAM_ABOVE_COST
    times the distance by which its top is above the top of `anchor`, EXAM_LOWER_COST
    times the distance by which its top is below the top of `anchor`, EXAM_HEIGHT_COST
    times its height, EXAM_BELOW_COST times the distance by which it extends below
    `anchor`, and EXAM_LEFT_COST times the distance by which it extends to the left of
    `anchor`.  So the box is level with the start of the answer, has few lines, and
    leaves the lines below the answer for the next answer's box.

    Then, if the box's top is more than half a line below the top of `anchor` and the box
    is level with any of `others`, the script moves the box right, without letting it
    cover more:  as far as the right edge of `anchor`, or of the box if the box is
    already further right.  So a box that is beside another answer is under the end of its
    own answer, and a reader does not take it for a transcription of the other answer.

    Args:
        anchor: the box of a chunk of handwriting, in the coordinates of the displayed page
        sizes: the sizes that the box can have
        cost: a 2-D array that gives the cost of covering each cell of the displayed page
        cell: the size of each cell of `cost`, in points
        others: the box of each other chunk of handwriting on the page

    Returns:
        the box, or None if no size fits on the page
    """
    table = summed_area_table(cost)
    best: tuple[float, BoxSize, np.ndarray, np.ndarray, np.ndarray, int, int] | None = None
    for size in sizes:
        if size.height > cost.shape[0] * cell or size.width > cost.shape[1] * cell:
            continue
        covered, tops, lefts, distance = box_costs(anchor, size, table, cell)
        score = (
            covered
            + EXAM_ABOVE_COST * np.maximum(0, anchor.y0 - tops)
            + EXAM_LOWER_COST * np.maximum(0, tops - anchor.y0)
            + EXAM_HEIGHT_COST * size.height
            + EXAM_BELOW_COST * np.maximum(0, tops + size.height - anchor.y1)
            + EXAM_LEFT_COST * np.maximum(0, anchor.x0 - lefts)
        )
        score = np.where(distance <= BESIDE_GAP, score, np.inf)
        row, column = np.unravel_index(np.argmin(score), score.shape)
        if math.isfinite(score[row, column]) and (best is None or score[row, column] < best[0]):
            best = (float(score[row, column]), size, covered, lefts, distance, row, column)
    if best is None:
        return None
    _, size, covered, lefts, distance, row, column = best
    top = row * cell
    left = float(lefts[0, column])
    if top > anchor.y0 + FONT_SIZE / 2 and any(
        other.y0 < top + size.height and top < other.y1 for other in others
    ):
        rightmost = max(anchor.x1, left + size.width) - size.width
        candidates = np.flatnonzero(
            (lefts[0] <= rightmost)
            & (covered[row] <= covered[row, column])
            & (distance[row] <= BESIDE_GAP)
        )
        if candidates.size:
            left = float(lefts[0, max(column, int(candidates.max()))])
    return pymupdf.Rect(left, top, left + size.width, top + size.height)


def place_feedback_box(
    anchor: pymupdf.Rect, sizes: list[BoxSize], cost: np.ndarray, cell: float
) -> pymupdf.Rect | None:
    """Return where to put a box for the handwritten comment in `anchor`, in feedback mode.

    In order of preference, the box is:
     1. to the right of `anchor`, covering no cell of nonzero cost, with its top as near
        the top of `anchor` as possible and at most FONT_SIZE above it;
     2. elsewhere beside `anchor`, covering no cell of nonzero cost, as near `anchor` as
        possible;
     3. within FEEDBACK_SEARCH_RADIUS of `anchor`, covering no cell of nonzero cost, as
        near `anchor` as possible; or
     4. anywhere beside or over `anchor`, minimizing the total cost of the cells that it
        covers plus its distance from `anchor` times FEEDBACK_DISTANCE_COST.
    Among equally good places, the box with the fewest lines of text wins.

    Args:
        anchor: the box of a chunk of handwriting, in the coordinates of the displayed page
        sizes: the sizes that the box can have
        cost: a 2-D array that gives the cost of covering each cell of the displayed page
        cell: the size of each cell of `cost`, in points

    Returns:
        the box, or None if no size fits on the page
    """
    table = summed_area_table(cost)
    best: tuple[tuple[float, ...], pymupdf.Rect] | None = None
    for size in sizes:
        if size.height > cost.shape[0] * cell or size.width > cost.shape[1] * cell:
            continue
        covered, tops, lefts, distance = box_costs(anchor, size, table, cell)
        beside = distance <= BESIDE_GAP
        empty = covered < 0.5
        free = beside & empty
        nearby = (distance <= FEEDBACK_SEARCH_RADIUS) & empty
        right = (
            free
            & (lefts >= anchor.x1 - cell)
            & (tops >= anchor.y0 - FONT_SIZE)
            & (tops < anchor.y1)
        )
        if right.any():
            score = np.where(right, np.abs(tops - anchor.y0) + (lefts - anchor.x1), np.inf)
            tier = 1
        elif free.any():
            score = np.where(free, distance, np.inf)
            tier = 2
        elif nearby.any():
            score = np.where(nearby, distance, np.inf)
            tier = 3
        else:
            score = np.where(beside, covered + FEEDBACK_DISTANCE_COST * distance, np.inf)
            tier = 4
        index = np.unravel_index(np.argmin(score), score.shape)
        if not math.isfinite(score[index]):
            continue
        key = (tier, float(score[index]), size.height)
        top = float(tops[index[0], 0])
        left = float(lefts[0, index[1]])
        if best is None or key < best[0]:
            best = (key, pymupdf.Rect(left, top, left + size.width, top + size.height))
    return None if best is None else best[1]


def leader_line(rect: pymupdf.Rect, anchor: pymupdf.Rect) -> tuple[pymupdf.Point, pymupdf.Point]:
    """Return the ends of a line from the edge of `rect` toward the middle of `anchor`.

    Args:
        rect: a box
        anchor: another box

    Returns:
        the point of `rect` that is nearest the middle of `anchor`, and the point of
        `anchor` that is nearest that point
    """

    def nearest(point: pymupdf.Point, box: pymupdf.Rect) -> pymupdf.Point:
        return pymupdf.Point(min(max(point.x, box.x0), box.x1), min(max(point.y, box.y0), box.y1))

    start = nearest((anchor.tl + anchor.br) / 2, rect)
    return start, nearest(start, anchor)


def stamp_page(
    page: pymupdf.Page, chunks: list[Chunk], color: tuple[float, float, float], mode: str
) -> None:
    """Put beside each of `chunks` on `page` a white box that holds its transcription.

    Args:
        page: a page
        chunks: chunks of handwriting on the page, in reading order
        mode: "exam" or "feedback", which says where to put each box
        color: the color of each transcription, each box's border, and each line from a box
            to its handwriting, as RGB components from 0 to 1
    """
    ink, cell = ink_map(page)
    chunks = [chunk._replace(rect=shrink_to_ink(chunk.rect, ink, cell)) for chunk in chunks]
    chunks = [
        chunk._replace(
            rect=extend_along_line(
                chunk.rect, ink, cell, [other.rect for other in chunks if other is not chunk]
            )
        )
        for chunk in chunks
    ]
    ink = near_ink(ink)
    boxes = np.zeros_like(ink)
    css = chunk_css(color)

    # The box of each chunk's handwriting, the HTML of its transcription, and its box.
    placed: list[tuple[pymupdf.Rect, str, pymupdf.Rect]] = []
    for chunk in chunks:
        text_html = chunk_html(chunk)
        own = np.zeros_like(ink)
        own[cell_slices(chunk.rect, cell, ink.shape)] = True
        sizes = box_sizes(chunk, text_html, css, page.rect)
        if mode == "exam":
            cost = np.where(own, EXAM_OWN_INK_COST, OTHER_INK_COST) * ink + OTHER_BOX_COST * boxes
            others = [other.rect for other in chunks if other is not chunk]
            rect = place_exam_box(chunk.rect, sizes, cost.astype(float), cell, others)
        else:
            cost = np.where(own, FEEDBACK_OWN_INK_COST, OTHER_INK_COST) * ink
            cost = cost + OTHER_BOX_COST * boxes
            rect = place_feedback_box(chunk.rect, sizes, cost.astype(float), cell)
        if rect is None:
            # The transcription does not fit on the page at FONT_SIZE, so the script draws
            # it smaller, over the handwriting.
            rect = chunk.rect & page.rect
        boxes[cell_slices(rect, cell, ink.shape)] = True
        placed.append((chunk.rect, text_html, rect))

    # Drawing uses the coordinates of the unrotated page, but each box is in the
    # coordinates of the displayed page.
    derotation = page.derotation_matrix
    # Remove the page's rotation while drawing:  on a rotated page that has a CropBox,
    # PyMuPDF misplaces each drawing and each text box by the CropBox's offset.
    rotation = page.rotation
    page.set_rotation(0)
    # Draw each line first, so that no line crosses a box.
    for anchor, _, rect in placed:
        start, end = leader_line(rect, anchor)
        if abs(start - end) > BESIDE_GAP:
            page.draw_line(start * derotation, end * derotation, color=color, width=0.5)
    for _, text_html, rect in placed:
        unrotated = rect * derotation
        page.draw_rect(unrotated, color=color, fill=(1, 1, 1), width=0.5, overlay=True)
        inner = grow(unrotated, -TEXT_INSET)
        page.insert_htmlbox(inner, text_html, css=css, scale_low=0, rotate=rotation)
    page.set_rotation(rotation)


class FileJob:
    """One input PDF file, whose pages the script reads and covers, and its output file.

    Only the main thread uses a FileJob, because PyMuPDF does not support threads.
    """

    def __init__(
        self, input_pdf: str, output_pdf: str, client: anthropic.Anthropic, options: Options
    ) -> None:
        """Creates a job that opens `input_pdf`.

        Args:
            input_pdf: the file name of a PDF file
            output_pdf: the file name to write; it must differ from `input_pdf`
            client: a client of the Anthropic API
            options: the settings for reading and covering handwriting

        If `input_pdf` cannot be opened or is encrypted, the constructor raises an
        exception.
        """  # ruff: ignore[non-imperative-mood] A constructor's summary is "Creates a ...".
        self.input_pdf = input_pdf
        self.output_pdf = output_pdf
        self.options = options
        self.doc = pymupdf.open(input_pdf)
        if self.doc.needs_pass:
            self.doc.close()
            message = "the PDF file is encrypted"
            raise ValueError(message)
        document_text = "\n".join(page.get_text() for page in self.doc).strip()
        self.reader = Reader(client, options, document_text, self.doc.page_count, input_pdf)
        self.covered = 0
        """The number of pages that the script has covered."""
        self.transcriptions: dict[int, list[Chunk]] = {}
        """The chunks of each page that Claude read, keyed by the page's index."""
        self.finished = False
        """True if the script has written the output file or reported a failure."""

    def page_image(self, number: int) -> PageImage:
        """Return an image of the page whose number, counted from 0, is `number`.

        Args:
            number: the index of a page

        Returns:
            the image
        """
        page = self.doc[number]
        rendered = render_page(page)
        return PageImage(number + 1, rendered, page.rect.width / rendered.width)

    def cover_page(self, number: int, chunks: list[Chunk] | None) -> None:
        """Cover each of `chunks` on the page whose number, counted from 0, is `number`.

        Args:
            number: the index of a page
            chunks: the chunks of handwriting on the page, or None if Claude declined to
                read the page
        """
        page = self.doc[number]
        if chunks is None:
            print(
                f"visible-ocr.py: warning: {self.input_pdf}: Claude declined to read page"
                f" {number + 1}",
                file=sys.stderr,
            )
            notice = "(visible-ocr.py: Claude declined to read the handwriting on this page.)"
            width = page.rect.width
            chunks = [Chunk(pymupdf.Rect(width / 4, 10, 3 * width / 4, 30), "mark", notice, False)]
        else:
            self.transcriptions[number] = chunks
        stamp_page(page, chunks, self.options.color, self.options.mode)
        self.covered += 1
        print(f"{self.input_pdf}: finished page {number + 1} of {self.doc.page_count}", flush=True)

    def finish(self, failure: str | None) -> bool:
        """Write the output file, unless `failure` is not None; then report on the file.

        The method writes a temporary file in the directory of the output file and renames
        it only when it is complete, so a failure or an interruption leaves no partial
        output file.

        Args:
            failure: None if the script covered every page, or a description of the
                failure, such as "ValueError: the PDF file is encrypted"

        Returns:
            true if the script wrote the output file
        """
        self.finished = True
        try:
            if failure is None:
                self.save()
        except Exception as e:  # ruff: ignore[blind-except] A bad file must not stop the batch.
            failure = f"{type(e).__name__}: {e}"
        finally:
            self.doc.close()
        return report(self.input_pdf, self.output_pdf, failure)

    def save(self) -> None:
        """Write the output file."""
        embed_transcriptions(self.doc, self.transcriptions)
        # Embed only the glyphs that the transcriptions use.  subset_fonts also subsets each
        # font that the input embeds, so a failure need not involve the transcriptions' fonts.
        try:
            self.doc.subset_fonts()
        except Exception as e:  # ruff: ignore[blind-except] The output is fine, only larger.
            print(
                f"visible-ocr.py: warning: {self.input_pdf}: cannot subset fonts, so the output"
                f" embeds whole fonts: {type(e).__name__}: {e}",
                file=sys.stderr,
            )
        with tempfile.NamedTemporaryFile(
            dir=Path(self.output_pdf).parent, prefix=".visible-ocr-", suffix=".pdf", delete=False
        ) as temporary:
            temporary_pdf = temporary.name
        try:
            # garbage=1 removes unused objects; higher levels also deduplicate objects,
            # which is slow and memory-hungry on a large file and saves little here.
            self.doc.save(temporary_pdf, garbage=1, deflate=True)
            Path(temporary_pdf).replace(self.output_pdf)
        except BaseException:
            Path(temporary_pdf).unlink(missing_ok=True)
            raise


TRANSCRIPTIONS_KEY = "VisibleOCRTranscriptions"
"""The key, in the catalog of an output PDF file, of the stream that holds its chunks."""


def embed_transcriptions(doc: pymupdf.Document, transcriptions: dict[int, list[Chunk]]) -> None:
    """Put `transcriptions` in `doc`, as JSON in a stream that the catalog refers to.

    A viewer ignores the stream.  It lets a person or a program see where Claude found
    each chunk, without reading the page again.

    Args:
        doc: a PDF document
        transcriptions: the chunks of each page that Claude read, keyed by the page's
            index, counted from 0
    """
    pages = {
        str(number + 1): [
            {
                "rect": [round(v, 1) for v in chunk.rect],
                "kind": chunk.kind,
                "text": chunk.text,
                "code": chunk.code,
            }
            for chunk in chunks
        ]
        for number, chunks in sorted(transcriptions.items())
    }
    xref = doc.get_new_xref()
    doc.update_object(xref, "<<>>")
    doc.update_stream(xref, json.dumps({"pages": pages}, ensure_ascii=False).encode())
    doc.xref_set_key(doc.pdf_catalog(), TRANSCRIPTIONS_KEY, f"{xref} 0 R")


def process_files(work: list[tuple[str, str]], options: Options, jobs: int) -> bool:
    """Write a copy of each input file whose handwriting is covered by transcriptions.

    Worker threads read up to `jobs` pages at once, from one file or from several, with
    Claude.  The main thread does all the work that uses PyMuPDF, which does not support
    threads:  it renders each page, covers it, and writes each output file.  The function
    reports each failure on standard error and continues with the next file.

    Args:
        work: the file name of each input PDF file, and the file name to write for it
        options: the settings for reading and covering handwriting
        jobs: the most pages to read at once

    Returns:
        true if every file succeeded
    """
    client = anthropic.Anthropic(max_retries=MAX_RETRIES)
    succeeded = True
    # For each future, the file, the index of the page that it reads, the image of the page,
    # and the number of the attempt to read the page, counted from 1.
    pending: dict[concurrent.futures.Future[list[Chunk]], tuple[FileJob, int, PageImage, int]] = {}

    def read(job: FileJob, number: int, image: PageImage, attempt: int) -> None:
        """Start reading the page whose index is `number`, after a delay if `attempt` > 1."""
        delay = PAGE_RETRY_DELAY * (attempt - 1)

        def read_after_delay() -> list[Chunk]:
            time.sleep(delay)
            return job.reader.read_page(image)

        pending[executor.submit(read_after_delay)] = (job, number, image, attempt)

    def cover(future: concurrent.futures.Future[list[Chunk]]) -> None:
        """Cover the page that `future` read, and finish its file if it is complete."""
        nonlocal succeeded
        job, number, image, attempt = pending.pop(future)
        if job.finished:
            # The script already failed on the file.
            return
        try:
            try:
                chunks: list[Chunk] | None = future.result()
            except PageDeclinedError:
                chunks = None
            except (
                anthropic.RateLimitError,
                anthropic.InternalServerError,
                anthropic.APIConnectionError,
            ) as e:
                if attempt >= MAX_PAGE_ATTEMPTS:
                    raise
                print(
                    f"visible-ocr.py: warning: {job.input_pdf}: will read page {number + 1}"
                    f" again, because the API is unavailable: {type(e).__name__}: {e}",
                    file=sys.stderr,
                )
                read(job, number, image, attempt + 1)
                return
            job.cover_page(number, chunks)
        except Exception as e:  # ruff: ignore[blind-except] A bad file must not stop the batch.
            succeeded &= job.finish(f"{type(e).__name__}: {e}")
            return
        if job.covered == job.doc.page_count:
            succeeded &= job.finish(None)

    def wait_for_one() -> None:
        """Cover each page whose reading is done, after waiting for one to be done."""
        done, _ = concurrent.futures.wait(pending, return_when=concurrent.futures.FIRST_COMPLETED)
        for future in done:
            cover(future)

    executor = concurrent.futures.ThreadPoolExecutor(max_workers=jobs)
    try:
        for input_pdf, output_pdf in work:
            try:
                job = FileJob(input_pdf, output_pdf, client, options)
            except Exception as e:  # ruff: ignore[blind-except] A bad file must not stop the batch.
                succeeded &= report(input_pdf, output_pdf, f"{type(e).__name__}: {e}")
                continue
            if job.doc.page_count == 0:
                succeeded &= job.finish(None)
            for number in range(job.doc.page_count):
                while len(pending) >= jobs:
                    wait_for_one()
                if job.finished:
                    break
                try:
                    image = job.page_image(number)
                except Exception as e:  # ruff: ignore[blind-except] Such as a damaged page.
                    succeeded &= job.finish(f"{type(e).__name__}: {e}")
                    break
                print(f"{input_pdf}: reading page {number + 1} of {job.doc.page_count}", flush=True)
                read(job, number, image, 1)
        while pending:
            wait_for_one()
    finally:
        # On an exception such as KeyboardInterrupt, do not wait for the pending pages.
        executor.shutdown(wait=False, cancel_futures=True)
    return succeeded


def report(input_pdf: str, output_pdf: str, failure: str | None) -> bool:
    """Print whether the script succeeded on `input_pdf`.

    Args:
        input_pdf: the file name of an input PDF file
        output_pdf: the file name of its output file
        failure: None if the script succeeded, or a description of the failure

    Returns:
        true if `failure` is None
    """
    if failure is None:
        print(f"Wrote {output_pdf}", flush=True)
        return True
    print(f"visible-ocr.py: failed on {input_pdf}: {failure}", file=sys.stderr)
    return False


def input_files(input_spec: str) -> list[str]:
    """Return the PDF files that `input_spec` names.

    The result omits each file whose name ends in "-ocr.pdf", in any case, because such a
    file is presumably the output of an earlier run.

    Args:
        input_spec: a PDF file name, a directory name (meaning each file in it whose name
            ends in ".pdf", in any case), or a glob pattern

    Returns:
        the file names, sorted
    """
    if Path(input_spec).is_file():
        matches = [input_spec]
    elif Path(input_spec).is_dir():
        matches = [
            str(p) for p in Path(input_spec).iterdir() if p.suffix.lower() == ".pdf" and p.is_file()
        ]
    else:
        # Path.glob does not accept an absolute pattern.
        matches = [f for f in glob.glob(input_spec) if Path(f).is_file()]  # ruff: ignore[glob]
    return sorted(f for f in matches if not f.lower().endswith("-ocr.pdf"))


def parse_color(text: str) -> tuple[float, float, float]:
    """Return the RGB color that `text` specifies.

    Args:
        text: three comma-separated components from 0 to 1, such as "0,0,1"

    Returns:
        the components
    """
    parts = text.split(",")
    try:
        components = tuple(float(part) for part in parts)
    except ValueError:
        components = ()
    if len(components) != 3 or not all(0 <= c <= 1 for c in components):
        message = f"expected three comma-separated numbers from 0 to 1, such as 0,0,1: {text!r}"
        raise argparse.ArgumentTypeError(message)
    return (components[0], components[1], components[2])


def use_api_key_file() -> None:
    """Set the environment variable ANTHROPIC_API_KEY to the text of API_KEY_FILE.

    The function does nothing if ANTHROPIC_API_KEY is already set or if API_KEY_FILE does not
    exist.  Each Anthropic client that the script creates afterward uses the key in
    ANTHROPIC_API_KEY.  If API_KEY_FILE exists but cannot be read, the function raises
    OSError.
    """
    if "ANTHROPIC_API_KEY" not in os.environ and API_KEY_FILE.exists():
        os.environ["ANTHROPIC_API_KEY"] = API_KEY_FILE.read_text().strip()


def main() -> int:
    """Cover the handwriting on the PDF files that the command line names.

    Returns:
        the exit status: 0 if every file succeeded, 1 otherwise
    """
    parser = argparse.ArgumentParser(
        description=(__doc__ or "").split("\n\n")[0],
        epilog=f"See the top of {Path(__file__).resolve()} for more details.",
    )
    parser.add_argument("input", help="a PDF file, a directory, or a quoted glob pattern")
    parser.add_argument(
        "output_dir",
        nargs="?",
        default=".",
        help="the directory in which to write the output files (default: the current directory)",
    )
    parser.add_argument(
        "--model",
        default=DEFAULT_MODEL,
        help=f"the Claude model, Claude 4.7 or later (default: {DEFAULT_MODEL})",
    )
    parser.add_argument(
        "--effort",
        choices=["low", "medium", "high", "xhigh", "max"],
        default="high",
        help="how hard Claude works on each page (default: high)",
    )
    parser.add_argument(
        "--context",
        metavar="FILE",
        help="a text file that helps Claude read the handwriting, such as notes on a"
        " writer's handwriting quirks",
    )
    parser.add_argument(
        "--mode",
        choices=["exam", "feedback"],
        default="exam",
        help='"exam" for answers on a scanned exam, or "feedback" for comments on a document'
        " (default: exam)",
    )
    parser.add_argument(
        "--color", type=parse_color, default=(0, 0, 1), help='text color, such as "0,0,1"'
    )
    parser.add_argument(
        "--jobs",
        type=int,
        default=8,
        help="number of pages to read at once (default: 8)",
    )
    args = parser.parse_args()
    if args.jobs < 1:
        parser.error("--jobs must be at least 1")
    context = ""
    if args.context:
        try:
            context = Path(args.context).read_text()
        except OSError as e:
            parser.error(f"cannot read --context file: {e}")

    files = input_files(args.input)
    if not files:
        print(
            f"visible-ocr.py: no PDF files match {args.input!r}"
            ' (the script skips files whose names end in "-ocr.pdf")',
            file=sys.stderr,
        )
        return 1
    try:
        use_api_key_file()
    except OSError as e:
        print(f"visible-ocr.py: cannot read {API_KEY_FILE}: {e}", file=sys.stderr)
        return 1
    try:
        anthropic.Anthropic().models.retrieve(args.model)
    except anthropic.NotFoundError:
        print(f"visible-ocr.py: no such Claude model: {args.model}", file=sys.stderr)
        return 1
    except anthropic.AnthropicError as e:
        print(f"visible-ocr.py: cannot use the Anthropic API: {e}", file=sys.stderr)
        return 1

    output_dir = Path(args.output_dir)
    status = 0
    planned: dict[Path, str] = {}
    work: list[tuple[str, str]] = []
    # An output file's name ends in "-ocr" plus its input file's extension, and input_files
    # omits each file whose name ends in "-ocr.pdf", so the output file of an input file
    # whose name ends in ".pdf" overwrites no input file.
    for f in files:
        out_path = output_dir / f"{Path(f).stem}-ocr{Path(f).suffix}"
        resolved = out_path.resolve()
        if resolved in planned:
            other = planned[resolved]
            print(f"visible-ocr.py: skipping {f}: {other} also writes {out_path}", file=sys.stderr)
            status = 1
        else:
            planned[resolved] = f
            work.append((f, str(out_path)))

    output_dir.mkdir(parents=True, exist_ok=True)
    options = Options(
        model=args.model, effort=args.effort, context=context, mode=args.mode, color=args.color
    )
    try:
        if not process_files(work, options, args.jobs):
            status = 1
    except KeyboardInterrupt:
        print("visible-ocr.py: interrupted", file=sys.stderr)
        exit_now(130)
    except Exception:  # ruff: ignore[blind-except] Exit without waiting for worker threads.
        traceback.print_exc()
        exit_now(1)
    return status


def exit_now(status: int) -> NoReturn:
    """Exit with `status`, without waiting for the requests that worker threads are making.

    Args:
        status: the exit status
    """
    with contextlib.suppress(OSError):
        sys.stdout.flush()
        sys.stderr.flush()
    os._exit(status)


if __name__ == "__main__":
    sys.exit(main())
