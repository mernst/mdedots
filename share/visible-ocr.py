#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = [
#   "pymupdf",
#   "pymupdf-fonts",
#   "pytesseract",
#   "pillow",
# ]
# ///

"""Stamp visible OCR text onto scanned PDF files.

Usage:
    visible-ocr.py [options] INPUT OUTPUT_DIR

INPUT is a PDF file, a directory (meaning each file in it whose name ends in ".pdf",
in any case), or a glob pattern
(quote it so that the shell does not expand it).  For each input PDF file, the script
writes a PDF file of the same name in OUTPUT_DIR.  Each output page shows the scanned
page with the text that Tesseract recognized drawn on top of it, in red by default,
at the position and size of each recognized word.  The output is not meant to be
edited.

Examples:
    visible-ocr.py scanned.pdf ./output
    visible-ocr.py ./scanned_pdfs ./output
    visible-ocr.py "./scanned_pdfs/2026-*.pdf" ./output
    visible-ocr.py --lang deu+eng --jobs 4 scanned.pdf ./output

Notes:
    - The script runs Tesseract on the pages of all the files in parallel, one worker
      process per page at a time; --jobs sets the number of worker processes.  The
      main process stamps the files in order.
    - Each worker holds one rendered page at a time.  The main process holds the
      document that it is writing, which grows by the stamped text of each page,
      until it saves the document.
    - When the script fails on a file, it reports the failure and continues with the
      next file.  It exits with status 1 if it failed on any file.
    - The stamped text uses Noto Sans, which covers Latin, Greek, and Cyrillic
      characters.  For other scripts, pass --font with a TrueType font file.

Prerequisites:
    - uv (https://docs.astral.sh/uv/)
    - The Tesseract OCR program, and the language data for each language in --lang:
        * Ubuntu/Debian: sudo apt-get install tesseract-ocr
        * Rocky/RHEL:    sudo dnf install tesseract
        * macOS:         brew install tesseract
"""

from __future__ import annotations

import argparse
import concurrent.futures
import functools
import glob
import os
import sys
from pathlib import Path
from typing import TYPE_CHECKING, NamedTuple

import pymupdf  # ty: ignore[import-not-found]
import pytesseract  # ty: ignore[import-not-found]
from PIL import Image  # ty: ignore[import-not-found]

if TYPE_CHECKING:
    from collections.abc import Callable

# The name under which each output page refers to the stamped font.
FONT_RESOURCE_NAME = "ocrfont"

# The pymupdf-fonts name of the default font, Noto Sans Regular.
DEFAULT_FONT = "notos"


class WordPlacement(NamedTuple):
    """Where to draw one recognized word, in the coordinates of the displayed page.

    The displayed page is the page as a viewer shows it, after its rotation and CropBox
    apply.  Its origin is the top left corner, and its unit is the point (1/72 inch).
    """

    text: str
    """The recognized word, such as "Invoice"."""
    left: float
    """The x coordinate of the left edge of the word."""
    baseline: float
    """The y coordinate of the baseline of the word."""
    width: float
    """The width of the word's box in the scan."""
    fontsize: float
    """The font size that makes the stamped text as tall as the word's line in the scan."""


class Options(NamedTuple):
    """The settings for recognizing and stamping text, which each worker process also uses."""

    dpi: int = 300
    """The resolution at which to render each page for Tesseract."""
    lang: str = "eng"
    """Tesseract's language specification, such as "eng" or "deu+eng"."""
    min_confidence: float = 50
    """The lowest Tesseract confidence (0 to 100) of a word to stamp."""
    font: str = DEFAULT_FONT
    """A pymupdf-fonts font name such as "notos", or the file name of a TrueType font."""
    color: tuple[float, float, float] = (1, 0, 0)
    """The color of the stamped text, as RGB components from 0 to 1."""
    opacity: float = 1.0
    """The opacity of the stamped text, from 0 (invisible) to 1 (opaque)."""


def load_font(font: str) -> pymupdf.Font:
    """Return the font that `font` names.

    Args:
        font: a pymupdf-fonts font name such as "notos", or the file name of a TrueType
            font

    Returns:
        the font
    """
    if Path(font).is_file():
        return pymupdf.Font(fontfile=font)
    return pymupdf.Font(font)


# The state of a worker process, which init_worker sets.
_worker_options: Options
_worker_font: pymupdf.Font
# The file name of the document that _worker_doc holds, or None if it holds none.
_worker_doc_path: str | None = None
_worker_doc: pymupdf.Document | None = None


def init_worker(options: Options, limit_threads: bool) -> None:
    """Set this process's state, for ocr_page to use.

    Args:
        options: the settings for recognizing text
        limit_threads: true if each Tesseract run should use one thread, because other
            processes are also running Tesseract
    """
    global _worker_options, _worker_font
    if limit_threads:
        os.environ["OMP_THREAD_LIMIT"] = "1"
    _worker_options = options
    _worker_font = load_font(options.font)


def ocr_page(input_pdf: str, page_number: int) -> list[WordPlacement]:
    """Return where to draw each recognized word of page `page_number` of `input_pdf`.

    The process must have run init_worker.  The process keeps the document open for the
    next call, because a worker usually receives consecutive pages of one document.  Each
    worker process opens its own copy of the document, because a PyMuPDF document cannot
    be shared between processes.

    Args:
        input_pdf: the file name of a PDF file
        page_number: a page number, counted from 0

    Returns:
        the placement of each word whose confidence is at least the minimum confidence,
        in the displayed page's coordinates
    """
    global _worker_doc_path, _worker_doc
    if _worker_doc_path != input_pdf or _worker_doc is None:
        if _worker_doc is not None:
            _worker_doc.close()
        _worker_doc = None
        _worker_doc = pymupdf.open(input_pdf)
        _worker_doc_path = input_pdf
    options = _worker_options
    page = _worker_doc[page_number]
    pix = page.get_pixmap(dpi=options.dpi, colorspace=pymupdf.csGRAY, alpha=False)
    image = Image.frombytes("L", (pix.width, pix.height), pix.samples)
    del pix
    data = pytesseract.image_to_data(image, lang=options.lang, output_type=pytesseract.Output.DICT)
    return place_words(data, 72.0 / options.dpi, options.min_confidence, _worker_font)


def place_words(
    data: dict[str, list], scale: float, min_confidence: float, font: pymupdf.Font
) -> list[WordPlacement]:
    """Return where to draw each confident word of Tesseract's output `data`.

    All the words of a line get the same font size and baseline, so that the stamped
    line looks like a line of text.

    Args:
        data: the output of `pytesseract.image_to_data` with `Output.DICT`: a dict with
            keys such as "level", "line_num", "text", "conf", "left", and "height", each
            of which maps to a list with one element per box that Tesseract found
        scale: the number of points per pixel of the image that Tesseract read
        min_confidence: the lowest confidence (0 to 100) of a word to place
        font: the font in which to draw the words

    Returns:
        the placement of each word whose confidence is at least `min_confidence`, in
        points
    """
    # Tesseract's levels: 4 is a line of text, and 5 is a word.
    line_boxes: dict[tuple[int, int, int, int], tuple[int, int]] = {}
    for i, level in enumerate(data["level"]):
        if level == 4:
            line_boxes[line_key(data, i)] = (data["top"][i], data["height"][i])

    # The font size that makes the font's ascender-to-descender height 1 point.
    size_per_point = 1.0 / (font.ascender - font.descender)

    placements = []
    for i, level in enumerate(data["level"]):
        text = data["text"][i].strip()
        if level != 5 or not text or float(data["conf"][i]) < min_confidence:
            continue
        top, height = line_boxes.get(line_key(data, i), (data["top"][i], data["height"][i]))
        fontsize = height * scale * size_per_point
        baseline = (top + height) * scale + font.descender * fontsize
        placements.append(
            WordPlacement(
                text=text,
                left=data["left"][i] * scale,
                baseline=baseline,
                width=data["width"][i] * scale,
                fontsize=fontsize,
            )
        )
    return placements


def line_key(data: dict[str, list], i: int) -> tuple[int, int, int, int]:
    """Return the numbers that identify the line of the box at index `i` of `data`.

    Args:
        data: the output of `pytesseract.image_to_data` with `Output.DICT`
        i: the index of a box in the lists of `data`

    Returns:
        the page, block, paragraph, and line numbers of the box
    """
    return (data["page_num"][i], data["block_num"][i], data["par_num"][i], data["line_num"][i])


def stamp_page(
    page: pymupdf.Page,
    placements: list[WordPlacement],
    font: pymupdf.Font,
    font_buffer: bytes,
    color: tuple[float, float, float],
    opacity: float,
) -> None:
    """Draw each word of `placements` on `page`, stretched to the width of its box.

    Args:
        page: a page
        placements: where to draw each word, in the displayed page's coordinates
        font: the font in which to draw the words
        font_buffer: the contents of the font file of `font`
        color: the color of the text, as RGB components from 0 to 1
        opacity: the opacity of the text, from 0 (invisible) to 1 (opaque)
    """
    if not placements:
        return
    # PyMuPDF embeds the font in the document once, however many pages use it.
    page.insert_font(fontname=FONT_RESOURCE_NAME, fontbuffer=font_buffer)
    # Text insertion uses the coordinates of the unrotated page, but placements are in
    # the coordinates of the displayed page.
    derotation = page.derotation_matrix
    sideways = page.rotation in (90, 270)
    shape = page.new_shape()
    for word in placements:
        natural_width = font.text_length(word.text, fontsize=word.fontsize)
        stretch = word.width / natural_width if natural_width > 0 else 1.0
        # The stretch is along the displayed page's x axis, which is the unrotated
        # page's y axis on a sideways page.
        stretch_matrix = pymupdf.Matrix(1, stretch) if sideways else pymupdf.Matrix(stretch, 1)
        point = pymupdf.Point(word.left, word.baseline) * derotation
        shape.insert_text(
            point,
            word.text,
            fontname=FONT_RESOURCE_NAME,
            fontsize=word.fontsize,
            color=color,
            fill_opacity=opacity,
            stroke_opacity=opacity,
            rotate=page.rotation,
            morph=(point, stretch_matrix),
        )
    shape.commit(overlay=True)


class PageJob(NamedTuple):
    """The recognition of the text of one page, which might run in another process."""

    result: Callable[[], list[WordPlacement]]
    """Return the placement of each word of the page, waiting for it if necessary."""
    cancel: Callable[[], object]
    """Cancel the recognition if it has not started."""


def submit_pages(
    executor: concurrent.futures.Executor | None, input_pdf: str, page_count: int
) -> list[PageJob]:
    """Return a job that recognizes the text of each page of `input_pdf`.

    Args:
        executor: an executor whose worker processes ran init_worker, or None to recognize
            the text of each page in this process when its job's result is requested
        input_pdf: the file name of a PDF file
        page_count: the number of pages of the PDF file

    Returns:
        the job of each page, in page order
    """
    if executor is None:
        return [
            PageJob(functools.partial(ocr_page, input_pdf, i), lambda: False)
            for i in range(page_count)
        ]
    jobs = []
    for i in range(page_count):
        future = executor.submit(ocr_page, input_pdf, i)
        jobs.append(PageJob(future.result, future.cancel))
    return jobs


def stamp_file(input_pdf: str, output_pdf: str, page_jobs: list[PageJob], options: Options) -> None:
    """Write to `output_pdf` a copy of `input_pdf` with recognized text drawn on each page.

    Args:
        input_pdf: the file name of a PDF file
        output_pdf: the file name to write; it must differ from `input_pdf`
        page_jobs: the recognition of each page of the PDF file
        options: the settings for stamping text
    """
    stamp_font = load_font(options.font)
    font_buffer = stamp_font.buffer
    doc = pymupdf.open(input_pdf)
    try:
        for page_number, job in enumerate(page_jobs):
            stamp_page(
                doc[page_number],
                job.result(),
                stamp_font,
                font_buffer,
                options.color,
                options.opacity,
            )
        # Embed only the glyphs that the stamped text uses.  subset_fonts also subsets
        # each font that the input embeds, so a failure need not involve the stamped font.
        try:
            doc.subset_fonts()
        except Exception as e:  # ruff: ignore[blind-except] The output is fine, only larger.
            print(
                f"visible-ocr.py: warning: {input_pdf}: cannot subset fonts, so the output"
                f" embeds whole fonts: {type(e).__name__}: {e}",
                file=sys.stderr,
            )
        # garbage=1 removes unused objects; higher levels also deduplicate objects, which
        # is slow and memory-hungry on a large file and saves little here.
        doc.save(output_pdf, garbage=1, deflate=True)
    finally:
        doc.close()


def page_count_of(input_pdf: str) -> int:
    """Return the number of pages of `input_pdf`.

    Args:
        input_pdf: the file name of a PDF file

    Returns:
        the number of pages

    Raises:
        ValueError: if the PDF file is encrypted
    """
    with pymupdf.open(input_pdf) as doc:
        if doc.needs_pass:
            message = "the PDF file is encrypted"
            raise ValueError(message)
        return doc.page_count


def stamp_files(work: list[tuple[str, str]], options: Options, jobs: int) -> bool:
    """Write a copy of each input file with recognized text drawn on each page.

    The worker processes recognize the pages of all the files, while this process stamps
    the files in order.  The function reports each failure on standard error and
    continues with the next file.

    Args:
        work: the file name of each input PDF file, and the file name to write for it
        options: the settings for recognizing and stamping text
        jobs: the number of worker processes; 1 means to recognize text in this process

    Returns:
        true if every file succeeded
    """
    succeeded = True
    page_counts: list[tuple[str, str, int]] = []
    for input_pdf, output_pdf in work:
        try:
            page_counts.append((input_pdf, output_pdf, page_count_of(input_pdf)))
        except Exception as e:  # ruff: ignore[blind-except] A bad file must not stop the batch.
            report_failure(input_pdf, e)
            succeeded = False
    total_pages = sum(count for _, _, count in page_counts)

    executor = None
    if jobs > 1 and total_pages > 1:
        executor = concurrent.futures.ProcessPoolExecutor(
            max_workers=min(jobs, total_pages), initializer=init_worker, initargs=(options, True)
        )
    else:
        init_worker(options, limit_threads=False)
    try:
        # Submit every page before stamping any file, so that the worker processes stay busy
        # however the pages are divided among the files.
        submitted = [
            (input_pdf, output_pdf, submit_pages(executor, input_pdf, count))
            for input_pdf, output_pdf, count in page_counts
        ]
        for input_pdf, output_pdf, page_jobs in submitted:
            print(f"Processing {input_pdf} -> {output_pdf}", flush=True)
            try:
                stamp_file(input_pdf, output_pdf, page_jobs, options)
            except Exception as e:  # ruff: ignore[blind-except] A bad file must not stop the batch.
                # Do not wait for the rest of the failed file's pages.
                for job in page_jobs:
                    job.cancel()
                report_failure(input_pdf, e)
                succeeded = False
    finally:
        if executor is not None:
            # On an exception such as KeyboardInterrupt, do not wait for the pending pages.
            executor.shutdown(wait=False, cancel_futures=True)
    return succeeded


def report_failure(input_pdf: str, error: Exception) -> None:
    """Print to standard error that the script failed on `input_pdf` because of `error`.

    Args:
        input_pdf: the file name of an input PDF file
        error: the exception that the failure raised
    """
    message = f"failed on {input_pdf}: {type(error).__name__}: {error}"
    print(f"visible-ocr.py: {message}", file=sys.stderr)


def input_files(input_spec: str) -> list[str]:
    """Return the PDF files that `input_spec` names.

    Args:
        input_spec: a PDF file name, a directory name (meaning each file in it whose name
            ends in ".pdf", in any case), or a glob pattern

    Returns:
        the file names, sorted
    """
    if Path(input_spec).is_dir():
        return sorted(
            str(p) for p in Path(input_spec).iterdir() if p.suffix.lower() == ".pdf" and p.is_file()
        )
    if Path(input_spec).is_file():
        return [input_spec]
    # Path.glob does not accept an absolute pattern.
    matches = glob.glob(input_spec)  # ruff: ignore[glob]
    return sorted(f for f in matches if Path(f).is_file())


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


def main() -> int:
    """Stamp visible OCR text onto the PDF files that the command line names.

    Returns:
        the exit status: 0 if every file succeeded, 1 otherwise
    """
    parser = argparse.ArgumentParser(
        description=(__doc__ or "").split("\n\n")[0],
        epilog="See the top of this script for details.",
    )
    parser.add_argument("input", help="a PDF file, a directory, or a quoted glob pattern")
    parser.add_argument("output_dir", help="the directory in which to write the output files")
    parser.add_argument("--dpi", type=int, default=300, help="rendering resolution for OCR")
    parser.add_argument(
        "--lang", default="eng", help='Tesseract language(s), such as "eng" or "deu+eng"'
    )
    parser.add_argument(
        "--min-confidence",
        type=float,
        default=50,
        help="lowest Tesseract word confidence (0-100) to stamp",
    )
    parser.add_argument(
        "--color", type=parse_color, default=(1, 0, 0), help='text color, such as "1,0,0"'
    )
    parser.add_argument(
        "--opacity", type=float, default=1.0, help="text opacity, from 0 to 1 (default 1)"
    )
    parser.add_argument(
        "--font",
        default=DEFAULT_FONT,
        help="a pymupdf-fonts font name or a TrueType font file (default: Noto Sans)",
    )
    parser.add_argument(
        "--jobs",
        type=int,
        default=os.cpu_count() or 1,
        help="number of parallel Tesseract processes (default: the number of CPUs)",
    )
    args = parser.parse_args()
    if args.jobs < 1:
        parser.error("--jobs must be at least 1")
    if not 0 <= args.opacity <= 1:
        parser.error("--opacity must be from 0 to 1")

    files = input_files(args.input)
    if not files:
        print(f"visible-ocr.py: no PDF files match {args.input!r}", file=sys.stderr)
        return 1
    try:
        pytesseract.get_tesseract_version()
    except pytesseract.TesseractNotFoundError:
        print("visible-ocr.py: the tesseract program is not installed", file=sys.stderr)
        return 1

    output_dir = Path(args.output_dir)
    status = 0
    planned: dict[Path, str] = {}
    work: list[tuple[str, str]] = []
    for f in files:
        out_path = output_dir / Path(f).name
        resolved = out_path.resolve()
        if resolved == Path(f).resolve():
            print(f"visible-ocr.py: skipping {f}: the output would overwrite it", file=sys.stderr)
            status = 1
        elif resolved in planned:
            other = planned[resolved]
            print(f"visible-ocr.py: skipping {f}: {other} also writes {out_path}", file=sys.stderr)
            status = 1
        else:
            planned[resolved] = f
            work.append((f, str(out_path)))

    output_dir.mkdir(parents=True, exist_ok=True)
    options = Options(
        dpi=args.dpi,
        lang=args.lang,
        min_confidence=args.min_confidence,
        font=args.font,
        color=args.color,
        opacity=args.opacity,
    )
    if not stamp_files(work, options, args.jobs):
        status = 1
    return status


if __name__ == "__main__":
    sys.exit(main())
