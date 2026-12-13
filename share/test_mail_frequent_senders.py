"""Tests for mail-frequent-senders.py, and for the mail_review.py routines that it calls.

The tests do not access Gmail or OAuth credentials.
"""

from __future__ import annotations

import contextlib
import io
import sys
import types
import unittest
from pathlib import Path
from unittest import mock

SCRIPT_DIRECTORY = Path(__file__).parent
if str(SCRIPT_DIRECTORY) not in sys.path:
    sys.path.insert(0, str(SCRIPT_DIRECTORY))

import mail_review  # ruff: ignore[module-import-not-at-top-of-file]
from script_loader import load_script  # ruff: ignore[module-import-not-at-top-of-file]

mfs = load_script("mail-frequent-senders.py")


class FakeHttpError(Exception):
    """An exception with the HTTP status attribute of googleapiclient.errors.HttpError."""

    def __init__(self, status: int, message: str = "") -> None:
        """Creates an exception whose HTTP status is `status`."""  # ruff: ignore[non-imperative-mood]
        super().__init__(message or f"HTTP {status}")
        self.resp = types.SimpleNamespace(status=status)


def fake_service(froms, failures=None):
    """Return a fake Gmail API service whose messages have the From headers in `froms`.

    Args:
        froms: a map from a message id to the value of its From header, or to
            a pair of the values of its From header and its Subject header
        failures: a map from a message id to the HTTP statuses of the failures
            that successive requests for the message produce, after which the
            requests succeed

    Returns:
        An object with the methods of a Gmail API service that sender_counts calls.
    """
    failures = {key: list(value) for key, value in (failures or {}).items()}

    class Batch:
        def __init__(self, callback):
            self.callback = callback
            self.ids = []

        def add(self, _request, request_id):
            self.ids.append(request_id)

        def execute(self):
            for message_id in self.ids:
                if failures.get(message_id):
                    self.callback(message_id, None, FakeHttpError(failures[message_id].pop(0)))
                    continue
                value = froms[message_id]
                sender, subject = value if isinstance(value, tuple) else (value, "")
                headers = [{"name": "From", "value": sender}, {"name": "Subject", "value": subject}]
                response = {"payload": {"headers": headers}}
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

    return Service()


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

    def test_query_string(self) -> None:
        """A query string before the fragment is not part of the search."""
        url = "https://mail.google.com/mail/u/0/?ogbl#search/label%3Ainbox"
        self.assertEqual(mfs.parse_gmail_search_url(url), ("0", "label:inbox"))

    def test_encoded_slash(self) -> None:
        """Gmail encodes each "/" in a query as "%2F", so the query keeps it."""
        url = "https://mail.google.com/mail/u/0/#search/after%3A2024%2F01%2F01"
        self.assertEqual(mfs.parse_gmail_search_url(url), ("0", "after:2024/01/01"))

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

        counts = mail_review.sender_counts(fake_service(froms), ["a", "b", "c"])
        self.assertEqual(counts, {"from:news@example.com": 2, "from:other@example.org": 1})
        self.assertEqual(
            mail_review.refined_query("a OR b", "from:news@example.com"),
            "(a OR b) from:news@example.com",
        )

    def test_skips_unsearchable_address(self) -> None:
        """An address that a "from:" term cannot hold unquoted counts toward no sender."""
        froms = {"a": "Bank <alerts bank@x.com>", "b": "no-at-sign", "c": "ok@x.com"}
        counts = mail_review.sender_counts(fake_service(froms), ["a", "b", "c"])
        self.assertEqual(counts, {"from:ok@x.com": 1})

    def test_splits_google_voice_by_phone_number(self) -> None:
        """Google Voice messages count toward the phone number in the subject."""
        voice = "Google Voice <voice-noreply@google.com>"
        froms = {
            "a": (voice, "New voicemail from (206) 555-0123 at 8:57 AM"),
            "b": (voice, "New text message from (206) 555-0123"),
            "c": (voice, "New voicemail from +1 425-555-0199 at 2:08 PM"),
            "d": (voice, "Your Google Voice account"),
            "e": ("news@example.com", "Call (206) 555-0123"),
        }
        counts = mail_review.sender_counts(fake_service(froms), list(froms))
        self.assertEqual(
            counts,
            {
                'from:voice-noreply@google.com subject:"(206) 555-0123"': 2,
                'from:voice-noreply@google.com subject:"+1 425-555-0199"': 1,
                "from:voice-noreply@google.com": 1,
                "from:news@example.com": 1,
            },
        )

    @mock.patch.object(mail_review, "RETRY_BASE_SECONDS", 0)
    def test_retries_rate_limited_requests(self) -> None:
        """A request that the Gmail API rate-limits succeeds on a later attempt."""
        froms = {"a": "x@example.com", "b": "x@example.com"}
        service = fake_service(froms, {"a": [429, 503]})
        with contextlib.redirect_stderr(io.StringIO()) as stderr:
            counts = mail_review.sender_counts(service, ["a", "b"])
        self.assertEqual(counts, {"from:x@example.com": 2})
        self.assertEqual(stderr.getvalue().count("retrying"), 2)

    @mock.patch.object(mail_review, "RETRY_BASE_SECONDS", 0)
    def test_gives_up_after_max_attempts(self) -> None:
        """A request that the Gmail API keeps rate-limiting is an error."""
        service = fake_service({"a": "x@example.com"}, {"a": [429] * mail_review.MAX_ATTEMPTS})
        with (
            contextlib.redirect_stderr(io.StringIO()),
            self.assertRaisesRegex(mail_review.GmailStillFailingError, "still failing"),
        ):
            mail_review.sender_counts(service, ["a"])

    def test_skips_deleted_message(self) -> None:
        """A message that no longer exists counts toward no sender."""
        service = fake_service({"a": "x@example.com", "b": "x@example.com"}, {"b": [404]})
        with contextlib.redirect_stderr(io.StringIO()) as stderr:
            counts = mail_review.sender_counts(service, ["a", "b"])
        self.assertEqual(counts, {"from:x@example.com": 1})
        self.assertIn("no longer exist", stderr.getvalue())

    def test_other_error_fails(self) -> None:
        """A request that fails for a reason other than a rate limit is an error."""
        service = fake_service({"a": "x@example.com"}, {"a": [400]})
        with self.assertRaisesRegex(RuntimeError, "cannot read 1 message") as context:
            mail_review.sender_counts(service, ["a"])
        self.assertNotIsInstance(context.exception, mail_review.GmailStillFailingError)


class MessageIdsTest(unittest.TestCase):
    """Tests for message_ids."""

    @staticmethod
    def paged_service(pages):
        """Return a fake Gmail API service whose search results are `pages`.

        Args:
            pages: the message ids of each page of results

        Returns:
            An object with the methods of a Gmail API service that message_ids calls.
        """

        class Request:
            def __init__(self, index):
                self.index = index

            def execute(self):
                return {"messages": [{"id": message_id} for message_id in pages[self.index]]}

        class Messages:
            def list(self, **_kwargs):
                return Request(0)

            def list_next(self, request, _response):
                return Request(request.index + 1) if request.index + 1 < len(pages) else None

        class Users:
            def messages(self):
                return Messages()

        class Service:
            def users(self):
                return Users()

        return Service()

    def test_removes_duplicates(self) -> None:
        """An id that appears on two pages appears once in the result."""
        service = self.paged_service([["a", "b"], ["b", "c"]])
        self.assertEqual(mail_review.message_ids(service, "q"), ["a", "b", "c"])

    def test_limit(self) -> None:
        """With a limit, the result holds only the newest ids, and later pages are not read."""
        service = self.paged_service([["a", "b"], ["c", "d"], ["e"]])
        self.assertEqual(mail_review.message_ids(service, "q", limit=3), ["a", "b", "c"])


class SpamTrashTermTest(unittest.TestCase):
    """Tests for SPAM_TRASH_TERM_RE."""

    def test_spam_trash_term(self) -> None:
        """A query that names the spam or trash folder matches; another query does not."""
        for query in ("in:spam", "IN:Trash from:x", "(a OR b) in:anywhere"):
            self.assertIsNotNone(mfs.SPAM_TRASH_TERM_RE.search(query), query)
        for query in ("label:inbox", "inspam", "in:spammer"):
            self.assertIsNone(mfs.SPAM_TRASH_TERM_RE.search(query), query)


class MainTest(unittest.TestCase):
    """Tests for main."""

    def run_main(self, counts, *options):
        """Run main on a search whose senders have `counts`, and return the opened senders.

        Args:
            counts: a map from each sender to the number of messages that it sent
            options: command-line options, such as "--max-senders", "2"

        Returns:
            The sender of each search that main opens, in the order that main opens them.
        """
        url = "https://mail.google.com/mail/u/0/#search/label%3Ainbox"
        opened = []
        with (
            mock.patch.object(sys, "argv", ["mail-frequent-senders.py", *options, url]),
            mock.patch.object(mfs, "account_for_slot"),
            mock.patch.object(mfs, "gmail_service"),
            mock.patch.object(
                mail_review, "message_ids", return_value=["id"] * sum(counts.values())
            ),
            mock.patch.object(
                mail_review, "sender_counts", return_value=mail_review.Counter(counts)
            ),
            mock.patch.object(mail_review, "TAB_DELAY_SECONDS", 0),
            mock.patch.object(mail_review.webbrowser, "open_new_tab", side_effect=opened.append),
            contextlib.redirect_stdout(io.StringIO()),
        ):
            mfs.main()
        return [url.rsplit("from%3A", 1)[1].replace("%40", "@") for url in opened]

    def test_opens_most_frequent_first(self) -> None:
        """Open senders in decreasing order of count, and alphabetically among ties."""
        counts = {"from:b@x": 3, "from:a@x": 5, "from:c@x": 5, "from:d@x": 1}
        self.assertEqual(self.run_main(counts), ["a@x", "c@x", "b@x"])

    def test_max_senders(self) -> None:
        """Open only the most frequent senders when there are more than --max-senders."""
        counts = {"from:b@x": 3, "from:a@x": 5, "from:c@x": 4}
        self.assertEqual(self.run_main(counts, "--max-senders", "2"), ["a@x", "c@x"])
        self.assertEqual(self.run_main(counts, "--max-senders", "0"), ["a@x", "c@x", "b@x"])


if __name__ == "__main__":
    unittest.main()
