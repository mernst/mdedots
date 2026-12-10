"""Tests for references-check.py that do not access the network."""

import contextlib
import io
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

SCRIPT_DIRECTORY = Path(__file__).parent
if str(SCRIPT_DIRECTORY) not in sys.path:
    sys.path.insert(0, str(SCRIPT_DIRECTORY))

from script_loader import load_script  # ruff: ignore[module-import-not-at-top-of-file]

references_check = load_script("references-check.py")


def candidate_dois(text: str) -> list[list[str]]:
    """Return the DOIs that references-check.py would look up for `text`.

    Args:
        text: the text of a reference

    Returns:
        for each DOI that occurs in `text`, the candidate DOIs that it might be, most likely first
    """
    return [
        references_check.doi_variants(raw) for raw in references_check.DOI_EXTENT_RE.findall(text)
    ]


def likeliest_dois(text: str) -> list[str]:
    """Return the DOIs that references-check.py would look up first for `text`.

    Args:
        text: the text of a reference

    Returns:
        for each DOI that occurs in `text`, the likeliest DOI that it might be
    """
    return [candidates[0] for candidates in candidate_dois(text)]


class DoiTest(unittest.TestCase):
    """Tests of finding the DOIs in a reference."""

    def test_period_then_word(self):
        """A DOI ends at a period that a capitalized word follows."""
        self.assertEqual(
            likeliest_dois("doi: 10.1145/3368089.3409741. Available: https://dl.acm.org/"),
            ["10.1145/3368089.3409741"],
        )

    def test_capitalized_word_without_period(self):
        """A DOI ends at a space that a capitalized word or a bracket follows."""
        self.assertEqual(
            likeliest_dois("doi: 10.1145/3368089.3409741 [Online]. Available: somewhere"),
            ["10.1145/3368089.3409741"],
        )
        self.assertEqual(
            likeliest_dois("doi: 10.1145/3368089.3409741 Accessed: 2024-01-01."),
            ["10.1145/3368089.3409741"],
        )

    def test_lowercase_word_without_period(self):
        """A DOI ends at a space between a digit and a lowercase word."""
        self.assertEqual(
            likeliest_dois("doi: 10.1145/3368089.3409741 and arXiv:2001.12345."),
            ["10.1145/3368089.3409741"],
        )

    def test_trailing_period(self):
        """A DOI omits the period that ends the reference."""
        self.assertEqual(
            likeliest_dois("Springer, 2002. doi: 10.1007/3-540-45937-5_13."),
            ["10.1007/3-540-45937-5_13"],
        )

    def test_line_break_before_digit(self):
        """A DOI continues across a space that a digit follows."""
        self.assertEqual(
            likeliest_dois("In ASE, 2025. doi: 10.1109/ASE6 3991.2025.00119."),
            ["10.1109/ASE63991.2025.00119"],
        )
        self.assertEqual(
            likeliest_dois("In ESEC/FSE, 2020. doi: 10.1145/3368089. 3409741."),
            ["10.1145/3368089.3409741"],
        )

    def test_dropped_underscore(self):
        """A space in a DOI is tried as nothing, then as an underscore."""
        self.assertEqual(
            candidate_dois("Springer, 2002. doi: 10.1007/3-540-45937-5 13."),
            [["10.1007/3-540-45937-513", "10.1007/3-540-45937-5_13", "10.1007/3-540-45937-5"]],
        )

    def test_line_break_after_hyphen_or_slash(self):
        """A DOI continues across a space that follows "-" or "/"."""
        self.assertEqual(
            likeliest_dois("In ICSE-SEIP, 2021. doi: 10.1109/ICSE- SEIP52600.2021.00012."),
            ["10.1109/ICSE-SEIP52600.2021.00012"],
        )
        self.assertEqual(
            likeliest_dois("In ASE, 2025. doi: 10.1109/ ASE63991.2025.00119."),
            ["10.1109/ASE63991.2025.00119"],
        )

    def test_line_break_after_period_before_lowercase(self):
        """A DOI continues across a space between a period and a lowercase letter."""
        self.assertEqual(
            likeliest_dois("Sci. Comput. Program., 2020. doi: 10.1016/j. scico.2020.102345."),
            ["10.1016/j.scico.2020.102345"],
        )

    def test_period_then_lowercase_word(self):
        """A DOI is also tried without a lowercase word that follows its period."""
        self.assertIn(
            "10.1145/3368089.3409741",
            candidate_dois("doi: 10.1145/3368089.3409741. arXiv:2001.12345")[0],
        )
        self.assertIn(
            "10.1145/3368089.3409741",
            candidate_dois("doi: 10.1145/3368089.3409741. https://doi.org/x")[0],
        )

    def test_number_after_doi(self):
        """A DOI is also tried without a number that follows it."""
        self.assertIn(
            "10.1145/3368089.3409741",
            candidate_dois("doi: 10.1145/3368089.3409741 2020.")[0],
        )

    def test_line_break_between_letters(self):
        """A DOI is also tried across a space between two letters."""
        self.assertIn(
            "10.1016/j.scico.2020.102345",
            candidate_dois("doi: 10.1016/j.sc ico.2020.102345.")[0],
        )
        self.assertIn(
            "10.1109/TSE.2019.2900193",
            candidate_dois("doi: 10.1109/TS E.2019.2900193.")[0],
        )

    def test_two_dois(self):
        """A DOI does not extend into a DOI that follows it."""
        self.assertEqual(
            likeliest_dois("doi: 10.1145/3368089.3409741 10.1109/ASE63991.2025.00119"),
            ["10.1145/3368089.3409741", "10.1109/ASE63991.2025.00119"],
        )


class NoReferencesTest(unittest.TestCase):
    """Tests of a file in which the script finds no reference."""

    def test_no_bracketed_labels(self):
        """The script reports that it found no reference, and exits with a failure status."""
        inputs = {
            "numbered": '1. A. Smith, "A paper," in ICSE, 2020.\n2. B. Jones, "Another," 2021.\n',
            "unlabeled": 'A. Smith, "A paper," in ICSE, 2020.\nB. Jones, "Another," 2021.\n',
        }
        for name, text in inputs.items():
            with self.subTest(name), tempfile.TemporaryDirectory() as directory:
                path = Path(directory) / "refs.txt"
                path.write_text(text, encoding="utf-8")
                stdout = io.StringIO()
                with (
                    mock.patch.object(sys, "argv", ["references-check.py", str(path)]),
                    mock.patch.object(references_check, "fetch", side_effect=AssertionError),
                    contextlib.redirect_stdout(stdout),
                    self.assertRaises(SystemExit) as raised,
                ):
                    references_check.main()
                self.assertIn("found no references", str(raised.exception.code))
                self.assertNotIn("confirmed", stdout.getvalue())


if __name__ == "__main__":
    unittest.main()
