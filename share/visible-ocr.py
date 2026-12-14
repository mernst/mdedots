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
of the chunk, in red by default.  A chunk is the handwriting that a reader reads as one
unit, such as one margin comment or one answer to one part of an exam question.  A
box for a mark with no words, such as a check mark, describes the mark, as in "(check
mark)".  The script makes no box for a drawing, such as a diagram, an arrow, an
underline, or a circle.

Each box is just big enough for its transcription.  The script puts each box in empty
space near its handwriting, so that the box hides no handwriting, printed text, or
drawing, and it draws a thin line from the box to the handwriting if they are apart.
When no empty space near the handwriting is big enough, the script puts the box where
it hides the least, preferring to hide the box's own handwriting and to use a smaller
font.

Each transcription is faithful to what the writer wrote, so that a grader can grade from
it:  it keeps each misspelling and error, it strikes through crossed-out text, it puts
"[?]" after each doubtful word, and it shows each unreadable word as "[illegible]".

Claude, through the Anthropic API, reads each page twice.  The first time, Claude finds
and transcribes each chunk on the whole page.  The second time, Claude reads a close-up
of each chunk of text, beside the whole page, and corrects its first transcription.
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
    visible-ocr.py --context handwriting-notes.md marked-up.pdf

Notes:
    - The script sends an image of each page to Anthropic.
    - Each page costs two requests to Claude.  The Anthropic Console's usage page
      shows what a run cost.
    - The script processes several files at once, one worker process per file; --jobs
      sets the number of worker processes.
    - When Claude declines to read a page, the script puts a box saying so at the top
      of the page.  When Claude declines only to read the close-ups of a page, the
      script uses Claude's first transcriptions of the page.
    - The script retries each request to Claude several times when the API is busy.
    - When the script fails on a file, it reports the failure and continues with the
      next file.  It exits with status 1 if it failed on any file.
    - The script writes each output file under a temporary name, and renames it when
      it is complete, so a failure or an interruption leaves no partial output file.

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
import glob
import html
import io
import json
import math
import os
import re
import sys
import tempfile
from pathlib import Path
from typing import Any, NamedTuple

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

# The most close-ups that one request to Claude holds.
CLOSE_UPS_PER_REQUEST = 20

# How many times the client retries a request that fails because the API is busy or
# unavailable.
MAX_RETRIES = 8

# The font size of a transcription, in points, and the smaller fraction of it that the
# script uses when no empty space is big enough for a box at full size.
FONT_SIZE = 11
MIN_FONT_SCALE = 0.7
# The space, in points, between a box's edge and its text.
TEXT_INSET = 1.5
# The widths, in points, of the text of a box that the script tries, in addition to
# widths that depend on the width of the handwriting.
TEXT_WIDTHS = (72, 108, 144, 216, 288, 432)

# The size, in points, of each cell of the grid in which the script looks for empty space.
GRID_CELL = 2
# A cell of the grid holds ink if it is darker than the page's background by more than
# this, on a scale from 0 (black) to 255 (white).
INK_CONTRAST = 12
# How far, in points, from its handwriting the script puts a box.
SEARCH_RADIUS = 108
# The cost of hiding one cell of the box's own handwriting, of other ink, and of another
# box, and the cost of each point of distance between a box and its handwriting.  The
# script uses these costs only when no empty space is big enough for a box.
OWN_INK_COST = 1
OTHER_INK_COST = 3
OTHER_BOX_COST = 20
DISTANCE_COST = 0.05
# The script draws a line from a box to its handwriting when they are farther apart than
# this, in points.
LEADER_GAP = 6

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
- Write crossed-out text as ~~text~~.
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

# The JSON schema of Claude's corrected transcriptions of the chunks in close-ups.
REFINE_SCHEMA: dict[str, Any] = {
    "type": "object",
    "properties": {
        "chunks": {
            "type": "array",
            "items": {
                "type": "object",
                "properties": {"number": {"type": "integer"}, "text": {"type": "string"}},
                "required": ["number", "text"],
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
    """The settings for reading and covering handwriting, which each worker process uses."""

    model: str = DEFAULT_MODEL
    """The Claude model that reads the handwriting, such as "claude-opus-5-5"."""
    effort: str = "high"
    """How hard Claude works on each request:  "low", "medium", "high", "xhigh", or "max"."""
    context: str = ""
    """Text that helps Claude read the handwriting, or the empty string."""
    color: tuple[float, float, float] = (1, 0, 0)
    """The color of each transcription and each box's border, as RGB components from 0 to 1."""


class Chunk(NamedTuple):
    """One chunk of handwriting on a page, which the script covers with a box."""

    rect: pymupdf.Rect
    """The chunk's box, in the coordinates of the displayed page.

    The displayed page is the page as a viewer shows it, after its rotation and CropBox
    apply.  Its origin is the top left corner, and its unit is the point (1/72 inch).
    """
    kind: str
    """ "text" for words, numbers, mathematics, or code; "mark" for a symbol such as ✓."""
    text: str
    """The transcription, or a description of a mark such as "(check mark)"."""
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


class Reader:
    """Reads the handwriting on the pages of one PDF file, in order, with Claude."""

    def __init__(self, options: Options, document_text: str, page_count: int, name: str) -> None:
        """Creates a reader for a PDF file.

        Args:
            options: the settings for reading handwriting
            document_text: the text layer of the PDF file, or the empty string
            page_count: the number of pages of the PDF file
            name: the file name of the PDF file; used for diagnostics
        """  # ruff: ignore[non-imperative-mood] A constructor's summary is "Creates a ...".
        self.client = anthropic.Anthropic(max_retries=MAX_RETRIES)
        self.options = options
        self.name = name
        self.page_count = page_count
        system = SYSTEM_PROMPT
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

    def read_page(self, page: pymupdf.Page) -> list[Chunk]:
        """Return the chunks of handwriting on `page` that the script covers.

        Args:
            page: a page of the PDF file

        If Claude declines to find the handwriting on the page, the method raises
        PageDeclinedError.  If Claude declines only to read the close-ups, the method
        prints a warning and returns Claude's first transcriptions.

        Returns:
            each chunk of kind "text" or "mark", in reading order
        """
        rendered = render_page(page)
        overview = rendered.resize(fit_size(*rendered.size), Image.Resampling.LANCZOS)
        found = self.find_chunks(page.number + 1, overview)
        # Convert each box to the pixels of the rendered page.
        x_scale = rendered.width / overview.width
        y_scale = rendered.height / overview.height
        chunks: list[PixelChunk] = []
        for c in found:
            left = max(0, min(c.left, c.right)) * x_scale
            right = min(overview.width, max(c.left, c.right)) * x_scale
            top = max(0, min(c.top, c.bottom)) * y_scale
            bottom = min(overview.height, max(c.top, c.bottom)) * y_scale
            if c.kind == "drawing" or right <= left or bottom <= top or not c.text.strip():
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
                    page.number + 1, overview, rendered, [chunks[i] for i in batch]
                )
            except PageDeclinedError:
                print(
                    f"visible-ocr.py: warning: {self.name}: Claude declined to read the"
                    f" close-ups of page {page.number + 1}, so the output shows Claude's"
                    " first transcriptions",
                    file=sys.stderr,
                )
                continue
            for number, text in refined.items():
                if 1 <= number <= len(batch) and text.strip():
                    i = batch[number - 1]
                    chunks[i] = chunks[i]._replace(text=text)

        points_per_pixel = page.rect.width / rendered.width
        return [
            Chunk(
                rect=pymupdf.Rect(c.left, c.top, c.right, c.bottom) * points_per_pixel,
                kind=c.kind,
                # Keep the indentation of the first line of code.
                text=c.text.strip("\n") if c.code else c.text.strip(),
                code=c.code,
            )
            for c in chunks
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
    ) -> dict[int, str]:
        """Return Claude's transcription of a close-up of each of `chunks`.

        Args:
            page_number: the number of the page, counted from 1
            overview: an image of the page, which fits the image limits of Claude
            rendered: a higher-resolution image of the page
            chunks: chunks on the page, with their boxes in the pixels of `rendered`

        Returns:
            a map from each chunk's number (its index in `chunks` plus 1) to its
            transcription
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
                " shows that it is wrong.  A close-up can show the edges of other"
                " handwriting; transcribe only the chunk that the first transcription"
                " describes.",
            },
        ]
        for number, chunk in enumerate(chunks, start=1):
            content.extend(
                (
                    {
                        "type": "text",
                        "text": f"Chunk {number}.  First transcription:\n{chunk.text}",
                    },
                    image_block(close_up(rendered, chunk)),
                )
            )
        result = self.ask(content, REFINE_SCHEMA)
        return {chunk["number"]: chunk["text"] for chunk in result["chunks"]}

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


def close_up(rendered: Image.Image, chunk: PixelChunk) -> Image.Image:
    """Return a close-up of `chunk`, with a margin around it.

    Args:
        rendered: an image of a page
        chunk: a chunk of handwriting, with its box in the pixels of `rendered`

    Returns:
        the part of `rendered` around `chunk`, shrunk if necessary to fit the image limits
        of Claude
    """
    margin = max(16, round(0.15 * max(chunk.right - chunk.left, chunk.bottom - chunk.top)))
    image = rendered.crop(
        (
            max(0, chunk.left - margin),
            max(0, chunk.top - margin),
            min(rendered.width, chunk.right + margin),
            min(rendered.height, chunk.bottom + margin),
        )
    )
    size = fit_size(*image.size)
    if size != image.size:
        image = image.resize(size, Image.Resampling.LANCZOS)
    return image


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
        HTML in which each ~~crossed-out~~ passage of the transcription is struck through
    """
    text = html.escape(chunk.text)
    text = re.sub(r"~~(.+?)~~", r"<s>\1</s>", text, flags=re.DOTALL)
    if chunk.kind == "mark":
        return f"<i>{text}</i>"
    if chunk.code:
        return f'<span class="code">{text}</span>'
    return text


def chunk_css(color: tuple[float, float, float], font_size: float) -> str:
    """Return the CSS of the transcription in a box.

    Args:
        color: the text color, as RGB components from 0 to 1
        font_size: the font size, in points

    Returns:
        the CSS
    """
    hex_color = "#" + "".join(f"{round(255 * c):02x}" for c in color)
    return (
        f"* {{font-family: sans-serif; font-size: {font_size}pt; color: {hex_color};"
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
    font_size: float
    """The font size of the transcription, in points."""


class Placement(NamedTuple):
    """A box that holds a transcription, where the script draws it."""

    rect: pymupdf.Rect
    """The box, in the coordinates of the displayed page."""
    font_size: float
    """The font size of the transcription, in points."""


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


def box_sizes(
    chunk: Chunk, text_html: str, color: tuple[float, float, float], page_rect: pymupdf.Rect
) -> list[BoxSize]:
    """Return the sizes of box that are just big enough for `text_html`, in several shapes.

    Args:
        chunk: a chunk of handwriting
        text_html: the HTML of the chunk's transcription
        color: the text color, as RGB components from 0 to 1
        page_rect: the rectangle of the displayed page that holds the chunk

    Returns:
        the sizes, each at most the size of the page, at the full font size and at a
        smaller font size
    """
    max_width = page_rect.width - 2 * TEXT_INSET
    max_height = page_rect.height - 2 * TEXT_INSET
    widths = {chunk.rect.width / 2, chunk.rect.width, chunk.rect.width * 3 / 2, *TEXT_WIDTHS}
    sizes: set[BoxSize] = set()
    for font_size in (FONT_SIZE, FONT_SIZE * MIN_FONT_SCALE):
        css = chunk_css(color, font_size)

        def shrink(width: float, css: str = css) -> tuple[float, float] | None:
            """Return the narrowest text size that is no taller than at `width`.

            Returns:
                the width and height of the text, or None if it does not fit on the page
            """
            extent = text_extent(text_html, css, width, max_height)
            if extent is None:
                return None
            # A binary search, in which `hi` is always a width at which the text is no
            # taller than at `width`.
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
            continue
        candidates = [natural]
        # The script does not wrap the lines of code, and it does not wrap prose that is
        # narrower than the narrowest of TEXT_WIDTHS.
        if not chunk.code:
            narrowest = min(natural[0], TEXT_WIDTHS[0])
            candidates.extend(shrink(w) for w in widths if narrowest <= w < natural[0])
        for candidate in candidates:
            if candidate is not None and candidate[0] <= max_width:
                text_width, text_height = candidate
                sizes.add(
                    BoxSize(
                        round(text_width + 2 * TEXT_INSET + 0.5, 1),
                        round(text_height + 2 * TEXT_INSET + 0.5, 1),
                        font_size,
                    )
                )
    return sorted(sizes)


def ink_map(page: pymupdf.Page) -> tuple[np.ndarray, float]:
    """Return a grid that shows where `page` holds ink, such as text or a drawing.

    Args:
        page: a page

    Returns:
        a 2-D array of booleans, one row for each row of cells of the displayed page, in
        which a cell is True if it or a neighboring cell holds ink; and the size of each
        cell, in points
    """
    pixmap = page.get_pixmap(dpi=round(72 / GRID_CELL), colorspace=pymupdf.csGRAY, alpha=False)
    gray = np.frombuffer(pixmap.samples, dtype=np.uint8).reshape(pixmap.height, pixmap.width)
    ink = gray.astype(np.int16) < np.median(gray) - INK_CONTRAST
    # Mark the neighbors of each cell of ink, so that a box keeps a small gap from ink.
    near = ink.copy()
    near[1:, :] |= ink[:-1, :]
    near[:-1, :] |= ink[1:, :]
    ink = near.copy()
    ink[:, 1:] |= near[:, :-1]
    ink[:, :-1] |= near[:, 1:]
    return ink, page.rect.width / pixmap.width


def place_box(
    anchor: pymupdf.Rect, sizes: list[BoxSize], cost: np.ndarray, cell: float
) -> Placement | None:
    """Return where to put a box for the handwriting in `anchor`.

    The box covers no cell of nonzero cost, if possible, and it is as close to `anchor` as
    possible.  If every place within SEARCH_RADIUS of `anchor` covers a cell of nonzero
    cost, the box minimizes the total cost of the cells that it covers plus its distance
    from `anchor` times DISTANCE_COST.

    Args:
        anchor: the box of a chunk of handwriting, in the coordinates of the displayed page
        sizes: the sizes that the box can have
        cost: a 2-D array that gives the cost of covering each cell of the displayed page
        cell: the size of each cell of `cost`, in points

    Returns:
        the box, or None if no size fits on the page
    """
    rows, columns = cost.shape
    table = np.zeros((rows + 1, columns + 1))
    table[1:, 1:] = cost.cumsum(axis=0).cumsum(axis=1)
    best: tuple[tuple[float, ...], Placement] | None = None
    for size in sizes:
        height = math.ceil(size.height / cell)
        width = math.ceil(size.width / cell)
        if height > rows or width > columns:
            continue
        # The cost of the box whose top left cell is each cell.
        covered = (
            table[height:, width:]
            - table[:-height, width:]
            - table[height:, :-width]
            + table[:-height, :-width]
        )
        tops = np.arange(rows - height + 1)[:, None] * cell
        lefts = np.arange(columns - width + 1)[None, :] * cell
        dx = np.maximum(0, np.maximum(anchor.x0 - (lefts + size.width), lefts - anchor.x1))
        dy = np.maximum(0, np.maximum(anchor.y0 - (tops + size.height), tops - anchor.y1))
        distance = np.hypot(dx, dy)
        nearby = distance <= SEARCH_RADIUS
        free = nearby & (covered < 0.5)
        if free.any():
            score = np.where(free, distance, np.inf)
            index = np.unravel_index(np.argmin(score), score.shape)
            key: tuple[float, ...] = (
                0,
                size.font_size != FONT_SIZE,
                float(score[index]),
                size.width * size.height,
            )
        else:
            score = np.where(nearby, covered + DISTANCE_COST * distance, np.inf)
            index = np.unravel_index(np.argmin(score), score.shape)
            key = (1, float(score[index]), size.width * size.height)
        if not math.isfinite(key[-2]):
            continue
        top = float(tops[index[0], 0])
        left = float(lefts[0, index[1]])
        rect = pymupdf.Rect(left, top, left + size.width, top + size.height)
        if best is None or key < best[0]:
            best = (key, Placement(rect, size.font_size))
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


def stamp_page(page: pymupdf.Page, chunks: list[Chunk], color: tuple[float, float, float]) -> None:
    """Put beside each of `chunks` on `page` a white box that holds its transcription.

    Args:
        page: a page
        chunks: chunks of handwriting on the page
        color: the color of each transcription, each box's border, and each line from a box
            to its handwriting, as RGB components from 0 to 1
    """
    ink, cell = ink_map(page)
    rows, columns = ink.shape
    boxes = np.zeros_like(ink)

    def cells(rect: pymupdf.Rect) -> tuple[slice, slice]:
        """Return the rows and columns of the cells that `rect` overlaps.

        Returns:
            a slice of the rows and a slice of the columns of `ink`
        """
        return (
            slice(max(0, math.floor(rect.y0 / cell)), min(rows, math.ceil(rect.y1 / cell))),
            slice(max(0, math.floor(rect.x0 / cell)), min(columns, math.ceil(rect.x1 / cell))),
        )

    placed: list[tuple[Chunk, str, Placement]] = []
    for chunk in chunks:
        text_html = chunk_html(chunk)
        own = np.zeros_like(ink)
        own[cells(chunk.rect)] = True
        cost = (np.where(own, OWN_INK_COST, OTHER_INK_COST) * ink + OTHER_BOX_COST * boxes).astype(
            float
        )
        sizes = box_sizes(chunk, text_html, color, page.rect)
        placement = place_box(chunk.rect, sizes, cost, cell)
        if placement is None:
            # The transcription does not fit on the page at a readable size.
            placement = Placement(chunk.rect & page.rect, FONT_SIZE)
        boxes[cells(placement.rect)] = True
        placed.append((chunk, text_html, placement))

    # Drawing uses the coordinates of the unrotated page, but each box is in the
    # coordinates of the displayed page.
    derotation = page.derotation_matrix
    # Draw each line first, so that no line crosses a box.
    for chunk, _, placement in placed:
        start, end = leader_line(placement.rect, chunk.rect)
        if abs(start - end) > LEADER_GAP:
            page.draw_line(start * derotation, end * derotation, color=color, width=0.5)
    for _, text_html, placement in placed:
        unrotated = placement.rect * derotation
        page.draw_rect(unrotated, color=color, fill=(1, 1, 1), width=0.5, overlay=True)
        css = chunk_css(color, placement.font_size)
        inner = grow(unrotated, -TEXT_INSET)
        page.insert_htmlbox(inner, text_html, css=css, scale_low=0, rotate=page.rotation)


def process_file(input_pdf: str, output_pdf: str, options: Options) -> None:
    """Write to `output_pdf` a copy of `input_pdf` whose handwriting is covered by transcriptions.

    The function writes a temporary file in the directory of `output_pdf` and renames it
    to `output_pdf` only when it is complete, so a failure or an interruption leaves no
    partial output file.

    Args:
        input_pdf: the file name of a PDF file
        output_pdf: the file name to write; it must differ from `input_pdf`
        options: the settings for reading and covering handwriting
    """
    doc = pymupdf.open(input_pdf)
    try:
        if doc.needs_pass:
            message = "the PDF file is encrypted"
            raise ValueError(message)
        document_text = "\n".join(page.get_text() for page in doc).strip()
        reader = Reader(options, document_text, doc.page_count, input_pdf)
        for page in doc:
            print(f"{input_pdf}: page {page.number + 1} of {doc.page_count}", flush=True)
            try:
                chunks = reader.read_page(page)
            except PageDeclinedError:
                print(
                    f"visible-ocr.py: warning: {input_pdf}: Claude declined to read page"
                    f" {page.number + 1}",
                    file=sys.stderr,
                )
                notice = "(visible-ocr.py: Claude declined to read the handwriting on this page.)"
                width = page.rect.width
                chunks = [
                    Chunk(pymupdf.Rect(width / 4, 10, 3 * width / 4, 30), "mark", notice, False)
                ]
            stamp_page(page, chunks, options.color)
        # Embed only the glyphs that the transcriptions use.  subset_fonts also subsets each
        # font that the input embeds, so a failure need not involve the transcriptions' fonts.
        try:
            doc.subset_fonts()
        except Exception as e:  # ruff: ignore[blind-except] The output is fine, only larger.
            print(
                f"visible-ocr.py: warning: {input_pdf}: cannot subset fonts, so the output"
                f" embeds whole fonts: {type(e).__name__}: {e}",
                file=sys.stderr,
            )
        with tempfile.NamedTemporaryFile(
            dir=Path(output_pdf).parent, prefix=".visible-ocr-", suffix=".pdf", delete=False
        ) as temporary:
            temporary_pdf = temporary.name
        try:
            # garbage=1 removes unused objects; higher levels also deduplicate objects,
            # which is slow and memory-hungry on a large file and saves little here.
            doc.save(temporary_pdf, garbage=1, deflate=True)
            Path(temporary_pdf).replace(output_pdf)
        except BaseException:
            Path(temporary_pdf).unlink(missing_ok=True)
            raise
    finally:
        doc.close()


def process_file_reporting(input_pdf: str, output_pdf: str, options: Options) -> str | None:
    """Run process_file, and return a description of its failure, if any.

    A worker process returns the description rather than raising the exception, because
    some exceptions, such as those of the Anthropic API, cannot pass between processes.

    Args:
        input_pdf: the file name of a PDF file
        output_pdf: the file name to write; it must differ from `input_pdf`
        options: the settings for reading and covering handwriting

    Returns:
        None if process_file succeeded, or a description of its exception, such as
        "ValueError: the PDF file is encrypted"
    """
    try:
        process_file(input_pdf, output_pdf, options)
    except Exception as e:  # ruff: ignore[blind-except] A bad file must not stop the batch.
        return f"{type(e).__name__}: {e}"
    return None


def process_files(work: list[tuple[str, str]], options: Options, jobs: int) -> bool:
    """Write a copy of each input file whose handwriting is covered by transcriptions.

    The function reports each failure on standard error and continues with the next file.

    Args:
        work: the file name of each input PDF file, and the file name to write for it
        options: the settings for reading and covering handwriting
        jobs: the number of worker processes; 1 means to process the files in this process

    Returns:
        true if every file succeeded
    """
    succeeded = True
    if jobs == 1 or len(work) == 1:
        for input_pdf, output_pdf in work:
            failure = process_file_reporting(input_pdf, output_pdf, options)
            succeeded &= report(input_pdf, output_pdf, failure)
        return succeeded
    executor = concurrent.futures.ProcessPoolExecutor(max_workers=min(jobs, len(work)))
    try:
        futures = {
            executor.submit(process_file_reporting, input_pdf, output_pdf, options): (
                input_pdf,
                output_pdf,
            )
            for input_pdf, output_pdf in work
        }
        for future in concurrent.futures.as_completed(futures):
            input_pdf, output_pdf = futures[future]
            try:
                failure = future.result()
            except Exception as e:  # ruff: ignore[blind-except] Such as a dead worker process.
                failure = f"{type(e).__name__}: {e}"
            succeeded &= report(input_pdf, output_pdf, failure)
    finally:
        # On an exception such as KeyboardInterrupt, do not wait for the pending files.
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
        text: three comma-separated components from 0 to 1, such as "1,0,0"

    Returns:
        the components
    """
    parts = text.split(",")
    try:
        components = tuple(float(part) for part in parts)
    except ValueError:
        components = ()
    if len(components) != 3 or not all(0 <= c <= 1 for c in components):
        message = f"expected three comma-separated numbers from 0 to 1, such as 1,0,0: {text!r}"
        raise argparse.ArgumentTypeError(message)
    return (components[0], components[1], components[2])


def use_api_key_file() -> None:
    """Set the environment variable ANTHROPIC_API_KEY to the text of API_KEY_FILE.

    The function does nothing if ANTHROPIC_API_KEY is already set or if API_KEY_FILE does not
    exist.  Each Anthropic client that the script creates afterward, in this process or in a
    worker process, uses the key in ANTHROPIC_API_KEY.  If API_KEY_FILE exists but cannot be
    read, the function raises OSError.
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
        "--color", type=parse_color, default=(1, 0, 0), help='text color, such as "1,0,0"'
    )
    parser.add_argument(
        "--jobs",
        type=int,
        default=min(4, os.cpu_count() or 1),
        help="number of files to process at once (default: 4, or the number of CPUs if fewer)",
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
    options = Options(model=args.model, effort=args.effort, context=context, color=args.color)
    if not process_files(work, options, args.jobs):
        status = 1
    return status


if __name__ == "__main__":
    sys.exit(main())
