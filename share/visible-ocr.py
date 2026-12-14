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
      next file.  It exits with status 1 if it failed on any file.  If a worker process
      dies (for example, because it runs out of memory), the script retries the file
      that it is stamping, alone, in a new set of worker processes.
    - The script writes each output file under a temporary name, and renames it when
      it is complete, so a failure or an interruption leaves no partial output file.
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
import tempfile
import xml.etree.ElementTree as ET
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
    """The font size of the word's line in the scan, as Tesseract estimates it."""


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
    global _worker_options
    if limit_threads:
        os.environ["OMP_THREAD_LIMIT"] = "1"
    _worker_options = options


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
    hocr = pytesseract.image_to_pdf_or_hocr(image, lang=options.lang, extension="hocr")
    return place_words(hocr, 72.0 / options.dpi, options.min_confidence)


# The hOCR classes of an element that holds one line of text.
HOCR_LINE_CLASSES = frozenset({"ocr_line", "ocr_header", "ocr_caption", "ocr_textfloat"})


def place_words(hocr: bytes, scale: float, min_confidence: float) -> list[WordPlacement]:
    """Return where to draw each confident word of Tesseract's hOCR output `hocr`.

    hOCR (https://kba.github.io/hocr-spec/1.2/) is XHTML in which each line and each word
    is an element whose "title" attribute holds properties such as
    "bbox 210 271 880 335; baseline 0.003 -2; x_size 82.2".  Each word takes its line's
    baseline and font size, so that a line with no descenders (such as "TOTAL 4500") gets
    the same size and baseline as a line with them.

    Args:
        hocr: the hOCR output of Tesseract for one page image
        scale: the number of points per pixel of the image that Tesseract read
        min_confidence: the lowest confidence (0 to 100) of a word to place

    Returns:
        the placement of each word whose confidence is at least `min_confidence`, in
        points
    """
    placements = []
    for line in ET.fromstring(hocr).iter():
        if line.get("class") not in HOCR_LINE_CLASSES:
            continue
        line_props = hocr_properties(line.get("title", ""))
        line_x0, line_y0, _, line_y1 = (float(v) for v in line_props["bbox"])
        # The baseline's slope, and its offset from the bottom left corner of the line's box.
        slope, offset = (float(v) for v in line_props.get("baseline", ["0", "0"]))
        # x_size is Tesseract's estimate of the font size, in pixels.
        size = float(line_props.get("x_size", [line_y1 - line_y0])[0])
        for word in line.iter():
            if word.get("class") != "ocrx_word":
                continue
            text = "".join(word.itertext()).strip()
            word_props = hocr_properties(word.get("title", ""))
            confidence = float(word_props.get("x_wconf", ["0"])[0])
            if not text or confidence < min_confidence:
                continue
            x0, _, x1, _ = (float(v) for v in word_props["bbox"])
            baseline = line_y1 + offset + slope * (x0 - line_x0)
            placements.append(
                WordPlacement(
                    text=text,
                    left=x0 * scale,
                    baseline=baseline * scale,
                    width=(x1 - x0) * scale,
                    fontsize=size * scale,
                )
            )
    return placements


def hocr_properties(title: str) -> dict[str, list[str]]:
    """Return the properties in the hOCR "title" attribute `title`.

    Args:
        title: an hOCR "title" attribute, such as "bbox 210 271 880 335; x_wconf 96"

    Returns:
        a map from each property's name to its values, such as
        {"bbox": ["210", "271", "880", "335"], "x_wconf": ["96"]}
    """
    properties = {}
    for item in title.split(";"):
        name, *values = item.split()
        if values:
            properties[name] = values
    return properties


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

    The function writes a temporary file in the directory of `output_pdf` and renames it
    to `output_pdf` only when it is complete, so a failure or an interruption leaves no
    partial output file.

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
        output_dir = Path(output_pdf).parent
        with tempfile.NamedTemporaryFile(
            dir=output_dir, prefix=".visible-ocr-", suffix=".pdf", delete=False
        ) as temporary:
            temporary_pdf = temporary.name
        try:
            doc.save(temporary_pdf, garbage=1, deflate=True)
            Path(temporary_pdf).replace(output_pdf)
        except BaseException:
            Path(temporary_pdf).unlink(missing_ok=True)
            raise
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

    def new_executor() -> concurrent.futures.ProcessPoolExecutor | None:
        if jobs == 1 or total_pages <= 1:
            return None
        return concurrent.futures.ProcessPoolExecutor(
            max_workers=min(jobs, total_pages), initializer=init_worker, initargs=(options, True)
        )

    executor = new_executor()
    if executor is None:
        init_worker(options, limit_threads=False)
    # The jobs of each file whose pages have been submitted, indexed like page_counts.
    pending: dict[int, list[PageJob]] = {}

    def submit(indices: range) -> None:
        for i in indices:
            if i not in pending:
                input_pdf, _, count = page_counts[i]
                pending[i] = submit_pages(executor, input_pdf, count)

    try:
        # Submit every page before stamping any file, so that the worker processes stay busy
        # however the pages are divided among the files.
        submit(range(len(page_counts)))
        for i, (input_pdf, output_pdf, _) in enumerate(page_counts):
            print(f"Processing {input_pdf} -> {output_pdf}", flush=True)
            retried = False
            while True:
                page_jobs = pending.pop(i)
                try:
                    stamp_file(input_pdf, output_pdf, page_jobs, options)
                except concurrent.futures.BrokenExecutor as e:
                    # A worker process died, perhaps on a page of a later file, and the
                    # pool can run nothing more.  Retry this file alone in a new pool, so
                    # that a second death shows that this file is the cause.
                    if executor is not None:
                        executor.shutdown(wait=False, cancel_futures=True)
                    executor = new_executor()
                    pending.clear()
                    if retried:
                        report_failure(input_pdf, e)
                        succeeded = False
                        break
                    retried = True
                    print(
                        f"visible-ocr.py: a worker process died; retrying {input_pdf} alone",
                        file=sys.stderr,
                    )
                    submit(range(i, i + 1))
                except Exception as e:  # ruff: ignore[blind-except] A bad file must not stop the batch.
                    # Do not wait for the rest of the failed file's pages.
                    for job in page_jobs:
                        job.cancel()
                    report_failure(input_pdf, e)
                    succeeded = False
                    break
                else:
                    break
            # After a retry, resubmit the later files' pages.
            submit(range(i + 1, len(page_counts)))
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
    try:
        load_font(args.font)
    except Exception as e:  # ruff: ignore[blind-except] PyMuPDF raises several types.
        parser.error(f"cannot load --font {args.font!r}: {e}")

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
