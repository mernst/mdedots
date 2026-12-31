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

"""Tests for visible-ocr.py.

visible-ocr.py's libraries, such as PyMuPDF, are not dependencies of this project, so the
pytest tests run this file as a uv script, whose header supplies them.  When run as a
script, this file makes "scanned" PDF files (pages that hold only an image of text), runs
visible-ocr.py on them with a simulated Claude, and checks the output files.  No test uses
the Anthropic API or its credentials.  The tests skip when uv is not installed.
"""

# The libraries of visible-ocr.py are importable only when this file runs as a uv script, so
# each function that uses them imports them.
# ruff: file-ignore[import-outside-top-level]

from __future__ import annotations

import base64
import contextlib
import functools
import io
import itertools
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from typing import TYPE_CHECKING, Any, NamedTuple

if TYPE_CHECKING:
    import types
    from collections.abc import Callable

SCRIPT_DIRECTORY = Path(__file__).parent
SCRIPT = SCRIPT_DIRECTORY / "visible-ocr.py"

# The baseline and text of each line of the scanned page, in the displayed page's points.
LINES = [
    (100, "Quarterly report for the eastern region"),
    (160, "Revenue increased by twelve percent"),
    (220, "Shipping costs declined in October"),
    (280, "TOTAL DUE 4500"),
]

# The left edge of each scanned line, in points.
LEFT = 50

# The font size of the scanned text, in points.
SCAN_FONT_SIZE = 20

# The size of the displayed page, in points.
PAGE_WIDTH = 612
PAGE_HEIGHT = 340

# The simulated Claude's first transcription of a chunk that it later finds is a scribble.
SCRIBBLE = "scribble"

# The text of the box on a page that Claude declined to read.
DECLINED_NOTICE = "Claude declined to read the handwriting on this page"


def run_uv(*args: str | Path) -> subprocess.CompletedProcess[str]:
    """Run a uv script, and return the result, which holds its output.

    Args:
        *args: the script and its arguments

    Returns:
        the result of the script, including its exit status and its output
    """
    command = ["uv", "run", "--quiet", "--script", *[str(a) for a in args]]
    return subprocess.run(command, capture_output=True, text=True, check=False)


@unittest.skipIf(shutil.which("uv") is None, "requires uv")
class VisibleOcrTest(unittest.TestCase):
    """Tests that run visible-ocr.py."""

    def run_check(self, name: str) -> None:
        """Run a check of CHECKS as a uv script, and fail if it reports a problem.

        Args:
            name: a key of CHECKS
        """
        result = run_uv(__file__, name)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    def test_exam_mode(self) -> None:
        """Checks the boxes on upright, rotated, and cropped pages, in exam mode."""
        self.run_check("exam")

    def test_feedback_mode(self) -> None:
        """Checks the boxes on upright, rotated, and cropped pages, in feedback mode."""
        self.run_check("feedback")

    def test_batch(self) -> None:
        """Runs the script on a directory that holds a bad file and an earlier output file."""
        self.run_check("batch")

    def test_declined_page(self) -> None:
        """Checks the notice on a page that Claude declines to read."""
        self.run_check("declined-page")

    def test_declined_close_ups(self) -> None:
        """Checks that the script uses the first transcriptions if Claude declines close-ups."""
        self.run_check("declined-close-ups")

    def test_api_unavailable(self) -> None:
        """Checks that the script reads a page again when the API is unavailable."""
        self.run_check("api-unavailable")

    def test_subset_failure(self) -> None:
        """Checks that the script writes its output when it cannot subset the fonts."""
        self.run_check("subset-failure")

    def test_no_matching_files(self) -> None:
        """Checks that a pattern that matches no file is an error."""
        with tempfile.TemporaryDirectory() as tmp:
            result = run_uv(SCRIPT, f"{tmp}/*.pdf", tmp)
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn("no PDF files match", result.stderr)

    def test_bad_color(self) -> None:
        """Checks that a color that does not exist is a usage error, not a traceback."""
        result = run_uv(SCRIPT, "--color", "0,0,2", "a.pdf", "out")
        self.assertEqual(result.returncode, 2, result.stdout + result.stderr)
        self.assertIn("expected three comma-separated numbers", result.stderr)
        self.assertNotIn("Traceback", result.stderr)

    def test_missing_argument(self) -> None:
        """Checks that a missing argument is an error, not a request for help."""
        result = run_uv(SCRIPT)
        self.assertEqual(result.returncode, 2, result.stdout + result.stderr)
        self.assertIn("required: input", result.stderr)


# Everything below runs only as a uv script, which supplies the libraries.


class Box(NamedTuple):
    """A rectangle on the displayed page, in points."""

    left: float
    top: float
    right: float
    bottom: float


def line_box(baseline: int, text: str) -> Box:
    """Return a rectangle that holds the ink of a scanned line.

    Args:
        baseline: the line's baseline, in points
        text: the line's text

    Returns:
        the rectangle
    """
    import pymupdf  # ty: ignore[import-not-found]

    width = pymupdf.get_text_length(text, fontname="helv", fontsize=SCAN_FONT_SIZE)
    return Box(LEFT, baseline - 16, LEFT + width, baseline + 5)


def make_scan(path: Path, rotation: int = 0, crop: bool = False, pages: int = 1) -> None:
    """Write to `path` a PDF file whose pages hold only an image of LINES.

    Each page is displayed upright: its image is rotated to compensate for its /Rotate.

    Args:
        path: the file name to write
        rotation: the /Rotate of each page: 0, 90, 180, or 270
        crop: true if each page's CropBox should be smaller than its MediaBox, with an
            origin other than (0, 0)
        pages: the number of pages
    """
    import pymupdf  # ty: ignore[import-not-found]

    upright = pymupdf.open()
    upright_page = upright.new_page(width=PAGE_WIDTH, height=PAGE_HEIGHT)
    for baseline, text in LINES:
        upright_page.insert_text((LEFT, baseline), text, fontsize=SCAN_FONT_SIZE, fontname="helv")
    image = upright_page.get_pixmap(dpi=200, colorspace=pymupdf.csGRAY)

    doc = pymupdf.open()
    margin = 40 if crop else 0
    size = (PAGE_WIDTH, PAGE_HEIGHT)
    for _ in range(pages):
        width, height = reversed(size) if rotation in (90, 270) else size
        page = doc.new_page(width=width + 2 * margin, height=height + 2 * margin)
        if crop:
            page.set_cropbox(pymupdf.Rect(margin, margin, margin + width, margin + height))
        # Insert the image before rotating the page:  on a rotated page that has a CropBox,
        # insert_image misplaces the image by the CropBox's offset.
        page.insert_image(page.rect, pixmap=image, rotate=rotation)
        page.set_rotation(rotation)
    doc.save(path)


def make_encrypted(path: Path) -> None:
    """Write to `path` a PDF file that requires a password.

    Args:
        path: the file name to write
    """
    import pymupdf  # ty: ignore[import-not-found]

    doc = pymupdf.open()
    doc.new_page()
    doc.save(path, encryption=pymupdf.PDF_ENCRYPT_AES_256, user_pw="pw")


def first_reading(index: int) -> str:
    """Return the simulated Claude's first transcription of a scanned line.

    Args:
        index: an index into LINES

    Returns:
        the transcription, which differs from the line's text
    """
    return f"First reading {index}"


class SimulatedClaude:
    """A replacement for `anthropic.Anthropic` that reads the pages that make_scan writes.

    When asked to find the handwriting on a page, it reports a wrong transcription of each
    of LINES, a check mark, and a scribble.  When asked to read close-ups, it reports the
    text of each line, and an empty transcription of the scribble.
    """

    declines_pages = False
    """True if Claude declines to find the handwriting on a page."""
    declines_close_ups = False
    """True if Claude declines to read close-ups."""
    failures = 0
    """The number of requests that will fail, because the API is unavailable, before one
    succeeds."""

    def __init__(self, **_kwargs: object) -> None:
        """Creates a simulated client of the Anthropic API."""  # ruff: ignore[non-imperative-mood]
        self.models = SimpleNamespace(retrieve=lambda _model: None)
        self.beta = SimpleNamespace(messages=SimpleNamespace(stream=self.stream))

    def stream(
        self, *, messages: list[dict[str, Any]], output_config: dict[str, Any], **_kwargs: object
    ) -> contextlib.AbstractContextManager[SimpleNamespace]:
        """Return a context manager for a stream that holds Claude's response.

        Args:
            messages: the messages of a request
            output_config: the output configuration of the request, which holds the JSON
                schema of the response

        Returns:
            the context manager
        """
        import anthropic  # ty: ignore[import-not-found]

        if SimulatedClaude.failures > 0:
            SimulatedClaude.failures -= 1
            raise anthropic.APIConnectionError(request=SimpleNamespace())
        content = messages[0]["content"]
        item_schema = output_config["format"]["schema"]["properties"]["chunks"]["items"]
        if "number" in item_schema["properties"]:
            declines = self.declines_close_ups
            chunks = read_close_ups(content)
        else:
            declines = self.declines_pages
            chunks = find_lines(content)
        message = SimpleNamespace(
            stop_reason="refusal" if declines else "end_turn",
            content=[SimpleNamespace(type="text", text=json.dumps({"chunks": chunks}))],
        )
        return contextlib.nullcontext(SimpleNamespace(get_final_message=lambda: message))


def ink_box(block: dict[str, Any]) -> tuple[tuple[int, int], dict[str, int]]:
    """Return the size of an image and the box of its ink.

    Args:
        block: a content block that holds a JPEG image

    Returns:
        the width and height of the image, and the edges of the smallest box that holds each
        dark pixel, keyed by "left", "top", "right", and "bottom"
    """
    from PIL import Image  # ty: ignore[import-not-found]

    image = Image.open(io.BytesIO(base64.b64decode(block["source"]["data"]))).convert("L")
    box = image.point(lambda gray: 255 if gray < 128 else 0).getbbox() or (0, 0, 0, 0)
    return image.size, dict(zip(("left", "top", "right", "bottom"), box, strict=True))


def find_lines(content: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Return the simulated Claude's report of the handwriting on a page.

    Args:
        content: the content blocks of a request that holds an image of the page

    Returns:
        the chunks, in the format of visible-ocr.py's FIND_SCHEMA
    """
    (width, _), _ = ink_box(next(block for block in content if block["type"] == "image"))
    scale = width / PAGE_WIDTH
    found = [
        ("text", first_reading(i), line_box(baseline, text))
        for i, (baseline, text) in enumerate(LINES)
    ]
    found += [
        ("mark", "(check mark)", Box(500, 300, 520, 320)),
        ("text", SCRIBBLE, Box(300, 300, 340, 320)),
    ]
    return [
        {
            "left": round(box.left * scale),
            "top": round(box.top * scale),
            "right": round(box.right * scale),
            "bottom": round(box.bottom * scale),
            "kind": kind,
            "text": text,
            "code": False,
        }
        for kind, text, box in found
    ]


def read_close_ups(content: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Return the simulated Claude's report of the handwriting in close-ups.

    Args:
        content: the content blocks of a request, in which each close-up follows a text
            block that gives the chunk's number and its first transcription

    Returns:
        the chunks, in the format of visible-ocr.py's REFINE_SCHEMA
    """
    transcriptions = {first_reading(i): text for i, (_, text) in enumerate(LINES)}
    transcriptions[SCRIBBLE] = ""
    chunks = []
    for label, image in itertools.pairwise(content):
        match = re.match(r"Chunk (\d+)\..*First transcription:\n(.*)", label.get("text", ""))
        if match:
            _, box = ink_box(image)
            chunks.append(
                {"number": int(match[1]), "text": transcriptions[match[2]], **box},
            )
    return chunks


def run_script(visible_ocr: types.ModuleType, *args: str | Path) -> tuple[int, str]:
    """Run visible-ocr.py's main function.

    Args:
        visible_ocr: the visible-ocr.py module
        *args: the command-line arguments

    Returns:
        the exit status and the standard error output
    """
    sys.argv = [str(SCRIPT), *[str(a) for a in args]]
    stderr = io.StringIO()
    with contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(stderr):
        status = visible_ocr.main()
    return status, stderr.getvalue()


def check_output(scan: Path, output: Path, expected: list[str]) -> list[str]:
    """Return a description of each problem with the transcriptions in `output`.

    Args:
        scan: a file that make_scan wrote
        output: visible-ocr.py's output for `scan`
        expected: the transcription that each page should have for each of LINES

    Returns:
        a description of each problem
    """
    import pymupdf  # ty: ignore[import-not-found]

    if not output.exists():
        return [f"visible-ocr.py did not write {output.name}"]
    problems = []
    doc = pymupdf.open(output)
    scan_doc = pymupdf.open(scan)
    if doc.page_count != scan_doc.page_count:
        return [f"{output.name} has {doc.page_count} pages, not {scan_doc.page_count}"]

    key_type, reference = doc.xref_get_key(doc.pdf_catalog(), "VisibleOCRTranscriptions")
    if key_type == "xref":
        embedded = json.loads(doc.xref_stream(int(reference.split()[0])))["pages"]
        texts = {number: [chunk["text"] for chunk in page] for number, page in embedded.items()}
    else:
        texts = {}
    if texts != {str(n + 1): expected for n in range(doc.page_count)}:
        problems.append(f"{output.name}: the embedded transcriptions are {texts}")

    for page, scan_page in zip(doc, scan_doc, strict=True):
        label = f"{output.name} page {page.number + 1}"
        # Each span of text, as its rectangle on the displayed page and its text.
        spans = []
        for line in (ln for b in page.get_text("dict")["blocks"] for ln in b.get("lines", [])):
            origin = pymupdf.Point(0, 0) * page.rotation_matrix
            direction = pymupdf.Point(line["dir"]) * page.rotation_matrix - origin
            if abs(direction - pymupdf.Point(1, 0)) > 0.01:
                problems.append(f"{label}: the text of a box has direction {direction}")
            for span in line["spans"]:
                spans.append((pymupdf.Rect(span["bbox"]) * page.rotation_matrix, span["text"]))
                if span["color"] != 0x0000FF:
                    problems.append(f"{label}: {span['text']!r} is not blue")
        got = " ".join(" ".join(text for _, text in spans).split())
        if got != " ".join(expected):
            problems.append(f"{label}: expected {expected}, got {got!r}")
            continue
        for (baseline, scanned), transcription in zip(LINES, expected, strict=True):
            box = pymupdf.Rect(line_box(baseline, scanned))
            # The scanned lines are far enough apart that a box that is level with a line is
            # level with no other line.
            level = [(r, text) for r, text in spans if r.y0 < box.y1 + 20 and r.y1 > box.y0 - 10]
            got = " ".join(" ".join(text for _, text in level).split())
            if got != transcription:
                problems.append(f"{label}: beside {scanned!r}, expected {transcription!r}: {got!r}")
            elif min(r.x0 for r, _ in level) < box.x1 or min(r.x0 for r, _ in level) > box.x1 + 20:
                problems.append(f"{label}: {transcription!r} is not just right of {box}: {level}")
            if page.get_pixmap(clip=box).samples != scan_page.get_pixmap(clip=box).samples:
                problems.append(f"{label}: a box hides part of {scanned!r}")
    return problems


def check_mode(visible_ocr: types.ModuleType, input_dir: Path, mode: str) -> list[str]:
    """Return each problem with the output for pages of each rotation, in mode `mode`.

    Args:
        visible_ocr: the visible-ocr.py module
        input_dir: an empty directory in which to write files
        mode: "exam" or "feedback"

    Returns:
        a description of each problem
    """
    scans = []
    for rotation in (0, 90, 180, 270):
        for crop in (False, True):
            scan = input_dir / f"rotate{rotation}{'-crop' if crop else ''}.pdf"
            make_scan(scan, rotation, crop)
            scans.append(scan)
    output_dir = input_dir / "out"
    status, stderr = run_script(visible_ocr, "--mode", mode, input_dir, output_dir)
    problems = []
    if status != 0 or stderr:
        problems.append(f"expected success, got status {status}: {stderr}")
    for scan in scans:
        output = output_dir / f"{scan.stem}-ocr.pdf"
        problems += check_output(scan, output, [text for _, text in LINES])
    return problems


def check_batch(visible_ocr: types.ModuleType, input_dir: Path) -> list[str]:
    """Return each problem when the script writes its output beside its input files.

    The input files are an encrypted file, a multi-page file, one-page files, and a file
    whose name says that it is the output of an earlier run.

    Args:
        visible_ocr: the visible-ocr.py module
        input_dir: an empty directory in which to write files

    Returns:
        a description of each problem
    """
    # The encrypted file sorts first, so a failure on it must not stop the batch.
    make_encrypted(input_dir / "a-locked.pdf")
    make_scan(input_dir / "multi.pdf", rotation=90, crop=True, pages=3)
    make_scan(input_dir / "one-a.pdf")
    make_scan(input_dir / "one-b.PDF", rotation=180, crop=True)
    make_scan(input_dir / "earlier-ocr.pdf")
    originals = {path: path.read_bytes() for path in input_dir.iterdir()}
    status, stderr = run_script(visible_ocr, "--jobs", "3", input_dir, input_dir)
    problems = []
    failed = "a-locked.pdf: ValueError: the PDF file is encrypted"
    if status != 1 or failed not in stderr or stderr.count("\n") != 1:
        problems.append(f"expected a failure on a-locked.pdf, got status {status}: {stderr}")
    problems += [
        f"visible-ocr.py changed its input file {path.name}"
        for path, contents in originals.items()
        if path.read_bytes() != contents
    ]
    expected = [text for _, text in LINES]
    outputs = {
        "multi-ocr.pdf": "multi.pdf",
        "one-a-ocr.pdf": "one-a.pdf",
        "one-b-ocr.PDF": "one-b.PDF",
    }
    for output, scan in outputs.items():
        problems += check_output(input_dir / scan, input_dir / output, expected)
    extra = {path.name for path in input_dir.iterdir() if path not in originals} - set(outputs)
    if extra:
        problems.append(f"visible-ocr.py wrote unexpected files: {sorted(extra)}")
    return problems


def check_one_file(
    visible_ocr: types.ModuleType, input_dir: Path, expected: list[str], warning: str
) -> list[str]:
    """Return each problem when the script succeeds on a one-page file with one warning.

    Args:
        visible_ocr: the visible-ocr.py module
        input_dir: an empty directory in which to write files
        expected: the transcription that the output should have for each of LINES
        warning: text that the script's standard error output should contain

    Returns:
        a description of each problem
    """
    scan = input_dir / "scan.pdf"
    make_scan(scan)
    status, stderr = run_script(visible_ocr, scan, input_dir)
    problems = check_output(scan, input_dir / "scan-ocr.pdf", expected)
    if status != 0 or warning not in stderr:
        problems.append(f"expected success and {warning!r}, got status {status}: {stderr}")
    return problems


def check_declined_page(visible_ocr: types.ModuleType, input_dir: Path) -> list[str]:
    """Return each problem when Claude declines to read a page.

    Args:
        visible_ocr: the visible-ocr.py module
        input_dir: an empty directory in which to write files

    Returns:
        a description of each problem
    """
    import pymupdf  # ty: ignore[import-not-found]

    SimulatedClaude.declines_pages = True
    make_scan(input_dir / "scan.pdf")
    status, stderr = run_script(visible_ocr, input_dir / "scan.pdf", input_dir)
    if status != 0 or "Claude declined to read page 1" not in stderr:
        return [f"expected success and a warning, got status {status}: {stderr}"]
    text = " ".join(pymupdf.open(input_dir / "scan-ocr.pdf")[0].get_text().split())
    return [] if DECLINED_NOTICE in text else [f"expected a notice on the page, got {text!r}"]


def check_declined_close_ups(visible_ocr: types.ModuleType, input_dir: Path) -> list[str]:
    """Return each problem when Claude declines to read the close-ups of a page.

    Args:
        visible_ocr: the visible-ocr.py module
        input_dir: an empty directory in which to write files

    Returns:
        a description of each problem
    """
    import pymupdf  # ty: ignore[import-not-found]

    SimulatedClaude.declines_close_ups = True
    make_scan(input_dir / "scan.pdf")
    status, stderr = run_script(visible_ocr, input_dir / "scan.pdf", input_dir)
    if status != 0 or "declined to read the close-ups of page 1" not in stderr:
        return [f"expected success and a warning, got status {status}: {stderr}"]
    text = " ".join(pymupdf.open(input_dir / "scan-ocr.pdf")[0].get_text().split())
    return [
        f"expected {first_reading(i)!r} on the page, got {text!r}"
        for i in range(len(LINES))
        if first_reading(i) not in text
    ]


def check_api_unavailable(visible_ocr: types.ModuleType, input_dir: Path) -> list[str]:
    """Return each problem when the API is unavailable for some or all attempts.

    Args:
        visible_ocr: the visible-ocr.py module
        input_dir: an empty directory in which to write files

    Returns:
        a description of each problem
    """
    visible_ocr.PAGE_RETRY_DELAY = 0
    SimulatedClaude.failures = visible_ocr.MAX_PAGE_ATTEMPTS - 1
    problems = check_one_file(
        visible_ocr, input_dir, [text for _, text in LINES], "will read page 1 again"
    )

    SimulatedClaude.failures = visible_ocr.MAX_PAGE_ATTEMPTS
    output_dir = input_dir / "out"
    status, stderr = run_script(visible_ocr, input_dir / "scan.pdf", output_dir)
    if status != 1 or "failed on" not in stderr:
        problems.append(f"expected a failure on scan.pdf, got status {status}: {stderr}")
    if list(output_dir.iterdir()):
        problems.append("visible-ocr.py wrote an output file for a page that it did not read")
    return problems


def check_subset_failure(visible_ocr: types.ModuleType, input_dir: Path) -> list[str]:
    """Return each problem when the script cannot subset the fonts of its output.

    Args:
        visible_ocr: the visible-ocr.py module
        input_dir: an empty directory in which to write files

    Returns:
        a description of each problem
    """
    import pymupdf  # ty: ignore[import-not-found]

    def fail(_self: object) -> None:
        message = "simulated subsetting failure"
        raise RuntimeError(message)

    pymupdf.Document.subset_fonts = fail
    return check_one_file(
        visible_ocr, input_dir, [text for _, text in LINES], "cannot subset fonts"
    )


# Each check takes the visible-ocr.py module and an empty directory in which to write files,
# and returns a description of each problem.
CHECKS: dict[str, Callable[[types.ModuleType, Path], list[str]]] = {
    "exam": functools.partial(check_mode, mode="exam"),
    "feedback": functools.partial(check_mode, mode="feedback"),
    "batch": check_batch,
    "declined-page": check_declined_page,
    "declined-close-ups": check_declined_close_ups,
    "api-unavailable": check_api_unavailable,
    "subset-failure": check_subset_failure,
}


def script_main() -> int:
    """Run the check that the command line names, and print each problem that it finds.

    Returns:
        the exit status: 0 if there are no problems, 1 otherwise
    """
    import anthropic  # ty: ignore[import-not-found]

    sys.path.insert(0, str(SCRIPT_DIRECTORY))
    from script_loader import load_script

    anthropic.Anthropic = SimulatedClaude
    # Because this variable is set, visible-ocr.py does not read the user's API key.
    os.environ["ANTHROPIC_API_KEY"] = "simulated"
    with tempfile.TemporaryDirectory() as tmp:
        problems = CHECKS[sys.argv[1]](load_script("visible-ocr.py"), Path(tmp))
    for problem in problems:
        print(problem)
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(script_main())
