"""Tests for mail-frequent-senders.py that do not access Gmail or OAuth credentials."""

from __future__ import annotations

import sys
import unittest
from pathlib import Path

SCRIPT_DIRECTORY = Path(__file__).parent
if str(SCRIPT_DIRECTORY) not in sys.path:
    sys.path.insert(0, str(SCRIPT_DIRECTORY))

from script_loader import load_script  # ruff: ignore[module-import-not-at-top-of-file]

mfs = load_script("mail-frequent-senders.py")


class ParseGmailSearchUrlTest(unittest.TestCase):
    """Tests for parse_gmail_search_url."""

    def test_search_url(self) -> None:
        """A search URL yields its browser slot and its decoded query."""
        url = "https://mail.google.com/mail/u/2/#search/category%3Aupdates+label%3Ainbox"
        self.assertEqual(mfs.parse_gmail_search_url(url), ("2", "category:updates label:inbox"))

    def test_open_message(self) -> None:
        """The id of an open message is not part of the query."""
        url = "https://mail.google.com/mail/u/0/#search/from%3Ax/FMfcgzQXJWDsKmcl"
        self.assertEqual(mfs.parse_gmail_search_url(url), ("0", "from:x"))

    def test_not_search(self) -> None:
        """A URL that is not a search is an error."""
        with self.assertRaises(ValueError):
            mfs.parse_gmail_search_url("https://mail.google.com/mail/u/0/#inbox")


class SenderCountsTest(unittest.TestCase):
    """Tests for sender_counts and refined_query."""

    def test_counts(self) -> None:
        """Each message counts toward its sender's lower-case address."""
        froms = {
            "a": "News <News@Example.com>",
            "b": "news@example.com",
            "c": "Other <other@example.org>",
        }

        class Batch:
            def __init__(self, callback):
                self.callback = callback
                self.ids = []

            def add(self, _request, request_id):
                self.ids.append(request_id)

            def execute(self):
                for message_id in self.ids:
                    response = {
                        "payload": {"headers": [{"name": "From", "value": froms[message_id]}]}
                    }
                    self.callback(message_id, response, None)

        class Messages:
            def get(self, **_kwargs):
                return None

        class Users:
            def messages(self):
                return Messages()

        class Service:
            def users(self):
                return Users()

            def new_batch_http_request(self, callback):
                return Batch(callback)

        counts = mfs.sender_counts(Service(), ["a", "b", "c"])
        self.assertEqual(counts, {"news@example.com": 2, "other@example.org": 1})
        self.assertEqual(
            mfs.refined_query("a OR b", "news@example.com"), "(a OR b) from:news@example.com"
        )


if __name__ == "__main__":
    unittest.main()
