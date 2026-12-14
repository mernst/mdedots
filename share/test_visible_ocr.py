# /// script
# requires-python = ">=3.11"
# dependencies = [
#   "pymupdf",
#   "pymupdf-fonts",
#   "pytesseract",
#   "pillow",
# ]
# ///

"""Tests for visible-ocr.py.

visible-ocr.py's libraries, such as PyMuPDF, are not dependencies of this project, so the
pytest tests run this file as a uv script, whose header supplies them.  When run as a
script, this file makes "scanned" PDF files (pages that hold only an image of text), runs
visible-ocr.py on them, and checks that the stamped text matches the scanned text in
content and position.  The tests skip when uv or the Tesseract program is not installed.
"""

# PyMuPDF is importable only when this file runs as a uv script, so each function that
# uses it imports it.
# ruff: file-ignore[import-outside-top-level]

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    import types

SCRIPT_DIRECTORY = Path(__file__).parent
SCRIPT = SCRIPT_DIRECTORY / "visible-ocr.py"

# The words of the scanned page, and the baseline of each line in the upright page.
LINES = [
    (100, "Quarterly report for the eastern region"),
    (160, "Revenue increased by twelve percent"),
    (220, "Shipping costs declined in October"),
    # A line with no descenders, whose box in the scan ends at its baseline.
    (280, "TOTAL DUE 4500"),
]

# The font size of the scanned text, in points.
SCAN_FONT_SIZE = 20

# The height of the upright page, in points.
PAGE_HEIGHT = 340

TOOLS_MISSING = shutil.which("uv") is None or shutil.which("tesseract") is None


def run(*args: str | Path) -> subprocess.CompletedProcess[str]:
    """Run `args` as a command, and return the result, which holds its output.

    Args:
        *args: the command and its arguments

    Returns:
        the result of the command, including its exit status and its output
    """
    return subprocess.run([str(a) for a in args], capture_output=True, text=True, check=False)


@unittest.skipIf(TOOLS_MISSING, "requires uv and tesseract")
class VisibleOcrTest(unittest.TestCase):
    """Tests that run visible-ocr.py."""

    def test_stamped_text_matches_scan(self) -> None:
        """Checks the stamped words and their positions on upright, rotated, and cropped pages."""
        result = run("uv", "run", "--quiet", "--script", __file__)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    def test_command_line(self) -> None:
        """Runs the command line on a batch that holds a bad file, and without Tesseract."""
        result = run("uv", "run", "--quiet", "--script", __file__, "--command-line")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    def test_no_matching_files(self) -> None:
        """Checks that a pattern that matches no file is an error."""
        with tempfile.TemporaryDirectory() as tmp:
            result = run("uv", "run", "--quiet", "--script", SCRIPT, f"{tmp}/*.pdf", tmp)
        self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
        self.assertIn("no PDF files match", result.stderr)

    def test_bad_font(self) -> None:
        """Checks that a font that does not exist is a usage error, not a traceback."""
        result = run(
            "uv", "run", "--quiet", "--script", SCRIPT, "--font", "nosuchfont", "a.pdf", "out"
        )
        self.assertEqual(result.returncode, 2, result.stdout + result.stderr)
        self.assertIn("cannot load --font", result.stderr)
        self.assertNotIn("Traceback", result.stderr)

    def test_missing_argument(self) -> None:
        """Checks that a missing argument is an error, not a request for help."""
        result = run("uv", "run", "--quiet", "--script", SCRIPT, "input.pdf")
        self.assertNotEqual(result.returncode, 0)

    def test_refuses_to_overwrite_input(self) -> None:
        """Checks that the script does not write over its input file."""
        with tempfile.TemporaryDirectory() as tmp:
            pdf = Path(tmp) / "scan.pdf"
            pdf.write_bytes(b"not a real PDF, which the script must not touch")
            result = run("uv", "run", "--quiet", "--script", SCRIPT, pdf, tmp)
            self.assertEqual(result.returncode, 1, result.stdout + result.stderr)
            self.assertIn("would overwrite", result.stderr)
            self.assertEqual(pdf.read_bytes(), b"not a real PDF, which the script must not touch")


# Everything below runs only as a uv script, which supplies PyMuPDF.


def make_scan(path: Path, rotation: int, crop: bool, pages: int = 1) -> None:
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
    upright_page = upright.new_page(width=612, height=PAGE_HEIGHT)
    for baseline, text in LINES:
        upright_page.insert_text((50, baseline), text, fontsize=SCAN_FONT_SIZE, fontname="helv")
    image = upright_page.get_pixmap(dpi=200, colorspace=pymupdf.csGRAY)

    doc = pymupdf.open()
    margin = 40 if crop else 0
    for _ in range(pages):
        width, height = (PAGE_HEIGHT, 612) if rotation in (90, 270) else (612, PAGE_HEIGHT)
        page = doc.new_page(width=width + 2 * margin, height=height + 2 * margin)
        if crop:
            page.set_cropbox(pymupdf.Rect(margin, margin, margin + width, margin + height))
        # Insert the image before rotating the page:  on a rotated page that has a CropBox,
        # insert_image misplaces the image by the CropBox's offset.
        page.insert_image(page.rect, pixmap=image, rotate=rotation)
        page.set_rotation(rotation)
    doc.save(path)


def check_output(path: Path, label: str) -> list[str]:
    """Return a description of each way that the stamped text of `path` differs from LINES.

    Args:
        path: the file name of visible-ocr.py's output for a file that make_scan wrote
        label: a description of the input file; used for diagnostics

    Returns:
        a description of each problem
    """
    import pymupdf  # ty: ignore[import-not-found]

    problems = []
    doc = pymupdf.open(path)
    for page in doc:
        # Each span of stamped text as (x, baseline, font size, text), in the displayed page's
        # coordinates.  A span holds one or more words.  The span's "size" mixes the font
        # size with the horizontal stretch, so the font size comes from the span's height.
        words = []
        for block in page.get_text("dict")["blocks"]:
            for line in block.get("lines", []):
                for span in line["spans"]:
                    origin = pymupdf.Point(span["origin"]) * page.rotation_matrix
                    height = (pymupdf.Rect(span["bbox"]) * page.rotation_matrix).height
                    size = height / (span["ascender"] - span["descender"])
                    words.append((origin.x, origin.y, size, span["text"].strip()))
        for baseline, text in LINES:
            line_words = sorted(w for w in words if abs(w[1] - baseline) < 12)
            got = " ".join(" ".join(w[3] for w in line_words).split())
            if got != text:
                problems.append(f"{label} page {page.number}: expected {text!r}, got {got!r}")
                continue
            if abs(line_words[0][0] - 50) > 4:
                problems.append(f"{label}: {text!r} starts at x={line_words[0][0]:.1f}, not 50")
            for _, y, size, word in line_words:
                if abs(y - baseline) > 1.5:
                    problems.append(f"{label}: {word!r} has baseline {y:.1f}, not {baseline}")
                if abs(size - SCAN_FONT_SIZE) > 0.1 * SCAN_FONT_SIZE:
                    problems.append(f"{label}: {word!r} has size {size:.1f}, not {SCAN_FONT_SIZE}")
    return problems


def check_command_line(input_dir: Path, output_dir: Path) -> list[str]:
    """Run visible-ocr.py's command line, and return a description of each problem.

    Args:
        input_dir: an empty directory in which to write the input files
        output_dir: a directory, which need not exist, in which to write the output files

    Returns:
        a description of each problem
    """
    import pymupdf  # ty: ignore[import-not-found]

    problems = []
    # The encrypted file sorts first, so a failure on it must not stop the batch.
    locked = pymupdf.open()
    locked.new_page()
    locked.save(input_dir / "a-locked.pdf", encryption=pymupdf.PDF_ENCRYPT_AES_256, user_pw="pw")
    make_scan(input_dir / "multi.pdf", rotation=90, crop=True, pages=3)
    # One-page files, one of whose names ends in upper case.
    make_scan(input_dir / "one-a.pdf", rotation=0, crop=False)
    make_scan(input_dir / "one-b.PDF", rotation=180, crop=True)
    command = [sys.executable, str(SCRIPT), "--jobs", "3", str(input_dir), str(output_dir)]
    result = subprocess.run(command, capture_output=True, text=True, check=False)
    if result.returncode != 1 or "failed on" not in result.stderr:
        problems.append(
            f"expected a failure on a-locked.pdf, got status {result.returncode}: {result.stderr}"
        )
    for name in ("multi.pdf", "one-a.pdf", "one-b.PDF"):
        if (output_dir / name).exists():
            problems += check_output(output_dir / name, name)
        else:
            problems.append(f"visible-ocr.py did not write {name}: {result.stderr}")

    # Without Tesseract on the path, the script must say so.
    result = subprocess.run(
        command, capture_output=True, text=True, check=False, env={"PATH": "/nonexistent"}
    )
    if result.returncode != 1 or "tesseract program is not installed" not in result.stderr:
        problems.append(
            f"expected a missing-Tesseract error, got status {result.returncode}: {result.stderr}"
        )
    return problems


def check_subset_failure(
    visible_ocr: types.ModuleType, input_dir: Path, output_dir: Path
) -> list[str]:
    """Return a description of each problem when the fonts of the output cannot be subset.

    Args:
        visible_ocr: the visible-ocr.py module
        input_dir: a directory in which to write the input file
        output_dir: an existing directory in which to write the output file

    Returns:
        a description of each problem
    """
    import pymupdf  # ty: ignore[import-not-found]

    def fail(_self: object) -> None:
        message = "simulated subsetting failure"
        raise RuntimeError(message)

    make_scan(input_dir / "subset.pdf", rotation=0, crop=False)
    work = [(str(input_dir / "subset.pdf"), str(output_dir / "subset.pdf"))]
    original = pymupdf.Document.subset_fonts
    pymupdf.Document.subset_fonts = fail
    try:
        succeeded = visible_ocr.stamp_files(work, visible_ocr.Options(), jobs=1)
    finally:
        pymupdf.Document.subset_fonts = original
    if not succeeded:
        return ["stamp_files failed when subset_fonts raised"]
    return check_output(output_dir / "subset.pdf", "subset.pdf")


def script_main() -> int:
    """Run visible-ocr.py on scanned files and report each problem with its output.

    With the argument "--command-line", run visible-ocr.py's command line, with several
    worker processes, on a directory that holds an encrypted file, a multi-page file, and
    one-page files, and then run it without Tesseract.  Otherwise, call visible-ocr.py's
    stamp_files function on a page of each rotation, with and without a CropBox, and on a
    file whose fonts cannot be subset.

    Returns:
        the exit status: 0 if there are no problems, 1 otherwise
    """
    sys.path.insert(0, str(SCRIPT_DIRECTORY))
    from script_loader import load_script

    visible_ocr = load_script("visible-ocr.py")
    problems = []
    with tempfile.TemporaryDirectory() as tmp:
        input_dir = Path(tmp) / "in"
        output_dir = Path(tmp) / "out"
        input_dir.mkdir()
        if sys.argv[1:] == ["--command-line"]:
            problems += check_command_line(input_dir, output_dir)
        else:
            output_dir.mkdir()
            names = []
            for rotation in (0, 90, 180, 270):
                for crop in (False, True):
                    name = f"rotate{rotation}{'-crop' if crop else ''}.pdf"
                    make_scan(input_dir / name, rotation, crop)
                    names.append(name)
            work = [(str(input_dir / name), str(output_dir / name)) for name in names]
            if not visible_ocr.stamp_files(work, visible_ocr.Options(), jobs=1):
                problems.append("stamp_files failed")
            for name in names:
                problems += check_output(output_dir / name, name)
            problems += check_subset_failure(visible_ocr, input_dir, output_dir)
    for problem in problems:
        print(problem)
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(script_main())
