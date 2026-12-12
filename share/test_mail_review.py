"""Tests for the mail-review scripts that do not access Gmail or OAuth credentials."""

# The fake Google API objects intentionally implement only their public test surface.
# ruff: file-ignore[undocumented-public-method, undocumented-public-init, docstring-missing-returns, private-member-access]

from __future__ import annotations

import base64
import contextlib
import io
import stat
import sys
import tempfile
import types
import unittest
from pathlib import Path
from unittest import mock

SCRIPT_DIRECTORY = Path(__file__).parent
if str(SCRIPT_DIRECTORY) not in sys.path:
    sys.path.insert(0, str(SCRIPT_DIRECTORY))

import mail_review  # ruff: ignore[module-import-not-at-top-of-file]
from script_loader import load_script  # ruff: ignore[module-import-not-at-top-of-file]

mail_review_spam = load_script("mail-review-spam.py")
mail_review_weekly = load_script("mail-review-weekly.py")

REVIEWS = (
    (mail_review_spam.SPAM_REVIEW_SECTIONS, mail_review_spam.SPAM_REVIEW),
    (mail_review_weekly.WEEKLY_REVIEW_SECTIONS, mail_review_weekly.WEEKLY_REVIEW),
)


class FakeRequest:
    """A fake executable Gmail API request."""

    def __init__(self, result=None, error=None):
        self.result = {} if result is None else result
        self.error = error

    def execute(self):
        if self.error is not None:
            raise self.error
        return self.result


class FakeMessages:
    """A fake users.messages resource that records list arguments."""

    def __init__(self, request):
        self.request = request
        self.list_arguments = None

    def list(self, **arguments):
        self.list_arguments = arguments
        return self.request

    def list_next(self, _request, _response):
        return None


class FakeUsers:
    """A fake users resource."""

    def __init__(self, messages):
        self.messages_resource = messages

    def messages(self):
        return self.messages_resource


class FakeService:
    """A fake Gmail service."""

    def __init__(self, result=None, error=None):
        self.messages_resource = FakeMessages(FakeRequest(result, error))

    def users(self):
        return FakeUsers(self.messages_resource)


def session(email, slot, result=None, error=None):
    """Create a configured fake account session."""
    config = mail_review.AccountConfig(email, Path("unused-token.json"))
    return mail_review.AccountSession(config, slot, FakeService(result, error))


def protobuf_varint(value):
    """Encode a nonnegative protobuf varint."""
    encoded = bytearray()
    while value >= 0x80:
        encoded.append((value & 0x7F) | 0x80)
        value >>= 7
    encoded.append(value)
    return bytes(encoded)


def protobuf_field(number, value):
    """Encode a varint or length-delimited protobuf field."""
    if isinstance(value, int):
        return protobuf_varint(number << 3) + protobuf_varint(value)
    return protobuf_varint((number << 3) | 2) + protobuf_varint(len(value)) + value


def browser_account(email, *, valid=1, signed_out=0):
    """Return a synthetic account protobuf in Google's current format."""
    return b"".join(
        (
            protobuf_field(3, email.encode()),
            protobuf_field(9, valid),
            protobuf_field(10, b"gaia-id"),
            protobuf_field(14, signed_out),
        )
    )


def browser_payload(*accounts):
    """Wrap account protobufs in a base64 ListAccounts response."""
    response = b"".join(protobuf_field(1, account) for account in accounts)
    return base64.b64encode(response).decode()


GOOGLE_AUTH_ERROR = type("GoogleAuthError", (Exception,), {})
TRANSPORT_ERROR = type("TransportError", (GOOGLE_AUTH_ERROR,), {})
REQUESTS_CONNECTION_ERROR = type("ConnectionError", (OSError,), {})
REQUESTS_TIMEOUT = type("Timeout", (OSError,), {})


def fake_requests_module(post):
    """Return a stand-in for the requests library whose post is `post`.

    Args:
        post: a function that replaces `requests.post`
    """
    return types.SimpleNamespace(
        post=post, ConnectionError=REQUESTS_CONNECTION_ERROR, Timeout=REQUESTS_TIMEOUT
    )


class OfflineCredentials:
    """Expired credentials whose refresh request cannot reach Google."""

    valid = False
    expired = True
    refresh_token = "refresh"

    def refresh(self, _request):
        raise TRANSPORT_ERROR("Max retries exceeded with url: /token")


def fake_google_modules(from_authorized_user_file):
    """Return sys.modules entries that stand in for the Google client libraries."""
    return {
        "google": types.SimpleNamespace(),
        "google.auth": types.SimpleNamespace(),
        "google.auth.exceptions": types.SimpleNamespace(
            GoogleAuthError=GOOGLE_AUTH_ERROR, TransportError=TRANSPORT_ERROR
        ),
        "google.auth.transport": types.SimpleNamespace(),
        "google.auth.transport.requests": types.SimpleNamespace(Request=lambda: "request"),
        "google.oauth2": types.SimpleNamespace(),
        "google.oauth2.credentials": types.SimpleNamespace(
            Credentials=types.SimpleNamespace(from_authorized_user_file=from_authorized_user_file)
        ),
    }


def http_error(status, message="error"):
    """Return an exception shaped like googleapiclient.errors.HttpError."""
    return type(
        "FakeHttpError", (Exception,), {"resp": type("Response", (), {"status": status})()}
    )(message)


class MailReviewTest(unittest.TestCase):
    """Test API queries and browser-opening decisions."""

    @mock.patch.object(mail_review, "TAB_DELAY_SECONDS", 0)
    @mock.patch.object(mail_review.webbrowser, "open")
    def test_no_accounts_match_opens_no_tabs(self, browser_open):
        sessions = (
            session("one@example.com", "0", {}),
            session("two@example.com", "2", {"messages": []}),
        )
        mail_review.open_search("subject:none", sessions, mail_review_spam.SPAM_REVIEW)
        browser_open.assert_not_called()

    @mock.patch.object(mail_review, "TAB_DELAY_SECONDS", 0)
    @mock.patch.object(mail_review.webbrowser, "open")
    def test_only_matching_account_opens_encoded_url(self, browser_open):
        sessions = (
            session("one@example.com", "0", {}),
            session("two@example.com", "2", {"messages": [{"id": "1"}]}),
        )
        mail_review.open_search(
            'subject:"Müller test" to:a@example.com', sessions, mail_review_spam.SPAM_REVIEW
        )
        browser_open.assert_called_once_with(
            "https://mail.google.com/mail/u/2/#search/"
            "in%3Aspam%20subject%3A%22M%C3%BCller%20test%22%20to%3Aa%40example.com"
        )

    @mock.patch.object(mail_review, "TAB_DELAY_SECONDS", 0)
    @mock.patch.object(mail_review.webbrowser, "open")
    def test_review_without_prefix_searches_the_term_itself(self, browser_open):
        sessions = (session("one@example.com", "0", {"messages": [{"id": "1"}]}),)
        mail_review.open_search(
            "label:delay-weekly seworld", sessions, mail_review_weekly.WEEKLY_REVIEW
        )
        browser_open.assert_called_once_with(
            "https://mail.google.com/mail/u/0/#search/label%3Adelay-weekly%20seworld"
        )

    @mock.patch.object(mail_review, "TAB_DELAY_SECONDS", 0)
    @mock.patch.object(mail_review.webbrowser, "open")
    def test_both_accounts_match_in_account_order(self, browser_open):
        sessions = (
            session("one@example.com", "0", {"messages": [{"id": "1"}]}),
            session("two@example.com", "2", {"messages": [{"id": "2"}]}),
        )
        mail_review.open_search("(from:a OR from:b)", sessions, mail_review_spam.SPAM_REVIEW)
        self.assertEqual(
            [call.args[0].split("/u/")[1][0] for call in browser_open.call_args_list],
            ["0", "2"],
        )

    def test_spam_api_request_checks_one_spam_message(self):
        service = FakeService({"messages": [{"id": "1"}]})
        query = mail_review_spam.SPAM_REVIEW.query('subject:"hello"')
        self.assertTrue(
            mail_review.search_succeeds(
                service, query, mail_review_spam.SPAM_REVIEW.include_spam_trash
            )
        )
        self.assertEqual(
            service.messages_resource.list_arguments,
            {
                "userId": "me",
                "q": 'in:spam subject:"hello"',
                "includeSpamTrash": True,
                "maxResults": 1,
            },
        )

    def test_weekly_api_request_ignores_spam_and_trash(self):
        service = FakeService({"messages": [{"id": "1"}]})
        query = mail_review_weekly.WEEKLY_REVIEW.query("label:delay-bulk")
        self.assertTrue(
            mail_review.search_succeeds(
                service, query, mail_review_weekly.WEEKLY_REVIEW.include_spam_trash
            )
        )
        self.assertEqual(
            service.messages_resource.list_arguments,
            {
                "userId": "me",
                "q": "label:delay-bulk",
                "includeSpamTrash": False,
                "maxResults": 1,
            },
        )

    def test_browser_account_positions_become_slots(self):
        payload = browser_payload(
            browser_account("first@example.com"),
            browser_account("signed-out@example.com", signed_out=1),
            browser_account("THIRD@example.com"),
        )
        self.assertEqual(
            mail_review.parse_browser_accounts(payload),
            {"first@example.com": "0", "third@example.com": "2"},
        )

    def test_changed_browser_response_fails_loudly(self):
        with self.assertRaisesRegex(ValueError, "not valid base64"):
            mail_review.parse_browser_accounts("obsolete JSON response")

    def test_missing_expected_browser_account_requires_rewrite(self):
        class FakeResponse:
            text = browser_payload(browser_account("other@example.com"))

            def raise_for_status(self):
                pass

        fake_browser_cookie3 = types.SimpleNamespace(chrome=lambda **_arguments: object())
        fake_requests = fake_requests_module(lambda *_args, **_arguments: FakeResponse())
        with (
            mock.patch.dict(
                sys.modules,
                {"browser_cookie3": fake_browser_cookie3, "requests": fake_requests},
            ),
            self.assertRaisesRegex(RuntimeError, "must be rewritten"),
        ):
            mail_review.discover_browser_slots(("expected@example.com",))

    def test_unreachable_browser_account_server_reports_network_failure(self):
        def post(*_args, **_arguments):
            raise REQUESTS_CONNECTION_ERROR("Failed to resolve 'accounts.google.com'")

        fake_browser_cookie3 = types.SimpleNamespace(chrome=lambda **_arguments: object())
        with (
            mock.patch.dict(
                sys.modules,
                {"browser_cookie3": fake_browser_cookie3, "requests": fake_requests_module(post)},
            ),
            self.assertRaisesRegex(RuntimeError, "^network failure") as context,
        ):
            mail_review.discover_browser_slots(("expected@example.com",))
        self.assertNotIn("must be rewritten", str(context.exception))

    def test_browser_account_request_matches_chromium(self):
        cookie_jar = object()
        calls = []

        class FakeResponse:
            text = browser_payload(browser_account("expected@example.com"))

            def raise_for_status(self):
                pass

        def post(*args, **arguments):
            calls.append((args, arguments))
            return FakeResponse()

        fake_browser_cookie3 = types.SimpleNamespace(chrome=lambda **_arguments: cookie_jar)
        fake_requests = fake_requests_module(post)
        with mock.patch.dict(
            sys.modules,
            {"browser_cookie3": fake_browser_cookie3, "requests": fake_requests},
        ):
            self.assertEqual(
                mail_review.discover_browser_slots(("expected@example.com",)),
                {"expected@example.com": "0"},
            )

        self.assertEqual(calls[0][0], (mail_review.LIST_ACCOUNTS_URL,))
        self.assertEqual(
            calls[0][1],
            {
                "data": " ",
                "headers": {
                    "Content-Type": "application/x-www-form-urlencoded",
                    "Origin": "https://www.google.com",
                },
                "cookies": cookie_jar,
                "timeout": 10,
            },
        )

    def test_browser_slots_without_require_all_omit_missing_account(self):
        class FakeResponse:
            text = browser_payload(browser_account("present@example.com"))

            def raise_for_status(self):
                pass

        fake_browser_cookie3 = types.SimpleNamespace(chrome=lambda **_arguments: object())
        fake_requests = fake_requests_module(lambda *_args, **_arguments: FakeResponse())
        emails = ("missing@example.com", "present@example.com")
        with mock.patch.dict(
            sys.modules,
            {"browser_cookie3": fake_browser_cookie3, "requests": fake_requests},
        ):
            self.assertEqual(
                mail_review.discover_browser_slots(emails, require_all=False),
                {"present@example.com": "0"},
            )
            with self.assertRaisesRegex(RuntimeError, "missing@example.com"):
                mail_review.discover_browser_slots(emails)

    @mock.patch.object(mail_review, "TAB_DELAY_SECONDS", 0)
    @mock.patch.object(mail_review.webbrowser, "open")
    @mock.patch("builtins.input")
    @mock.patch.object(mail_review, "open_frequent_senders", return_value=2)
    def test_frequent_senders_open_before_section(self, open_frequent, user_input, browser_open):
        sessions = (session("one@example.com", "0", {"messages": [{"id": "1"}]}),)
        section = mail_review.Section("Heading", ("subject:a", "subject:b"))
        events = []
        open_frequent.side_effect = lambda *_args, **_kwargs: events.append("senders") or 2
        user_input.side_effect = lambda *_args: events.append("input")
        browser_open.side_effect = lambda *_args: events.append("search")
        with contextlib.redirect_stdout(io.StringIO()):
            mail_review.review_section(section, sessions, mail_review_spam.SPAM_REVIEW)
        open_frequent.assert_any_call(
            sessions[0].service,
            "0",
            "in:spam subject:a",
            include_spam_trash=True,
            min_messages=4,
            max_tabs=20,
        )
        self.assertEqual(events, ["senders", "senders", "input", "search", "search", "input"])

    @mock.patch.object(mail_review, "TAB_DELAY_SECONDS", 0)
    @mock.patch.object(mail_review.webbrowser, "open")
    @mock.patch("builtins.input")
    @mock.patch.object(mail_review, "open_frequent_senders", return_value=0)
    def test_no_frequent_senders_opens_section_without_extra_prompt(
        self, _open_frequent, user_input, browser_open
    ):
        sessions = (session("one@example.com", "0", {"messages": [{"id": "1"}]}),)
        section = mail_review.Section("Heading", ("subject:a", "subject:b"))
        with contextlib.redirect_stdout(io.StringIO()):
            mail_review.review_section(section, sessions, mail_review_weekly.WEEKLY_REVIEW)
        user_input.assert_called_once()
        self.assertEqual(browser_open.call_count, 2)

    @mock.patch.object(mail_review.webbrowser, "open")
    @mock.patch("builtins.input")
    @mock.patch.object(mail_review, "search_succeeds", return_value=False)
    @mock.patch.object(mail_review, "open_frequent_senders", return_value=1)
    def test_search_emptied_by_sender_review_is_not_opened(
        self, _open_frequent, _search_succeeds, user_input, browser_open
    ):
        sessions = (session("one@example.com", "0"),)
        section = mail_review.Section("Heading", ("subject:a",))
        with contextlib.redirect_stdout(io.StringIO()):
            mail_review.review_section(section, sessions, mail_review_spam.SPAM_REVIEW)
        self.assertEqual(user_input.call_count, 2)
        browser_open.assert_not_called()

    def test_sender_lookup_still_failing_warns(self):
        error = mail_review.GmailStillFailingError("still failing after 6 attempts")
        with (
            mock.patch.object(mail_review, "open_frequent_senders", side_effect=error),
            contextlib.redirect_stderr(io.StringIO()) as stderr,
        ):
            opened = mail_review.open_sender_searches(
                session("one@example.com", "0"), "subject:test", mail_review_spam.SPAM_REVIEW
            )
        self.assertEqual(opened, 0)
        self.assertIn("cannot find the frequent senders", stderr.getvalue())

    def test_sender_lookup_permanent_failure_stops(self):
        error = RuntimeError("cannot read 1 message(s); the first failure is HTTP 403")
        with (
            mock.patch.object(mail_review, "open_frequent_senders", side_effect=error),
            self.assertRaisesRegex(RuntimeError, "Gmail search failed for one@example.com"),
        ):
            mail_review.open_sender_searches(
                session("one@example.com", "0"), "subject:test", mail_review_spam.SPAM_REVIEW
            )

    @mock.patch.object(mail_review, "TAB_DELAY_SECONDS", 0)
    @mock.patch.object(mail_review.webbrowser, "open")
    def test_transient_error_opens_tab_with_warning(self, browser_open):
        with contextlib.redirect_stderr(io.StringIO()) as stderr:
            mail_review.open_search(
                "subject:test",
                (session("one@example.com", "0", error=http_error(503)),),
                mail_review_spam.SPAM_REVIEW,
            )
        browser_open.assert_called_once()
        self.assertIn("Gmail API unavailable for one@example.com", stderr.getvalue())

    @mock.patch.object(mail_review.webbrowser, "open")
    def test_permanent_error_stops_without_opening_tab(self, browser_open):
        with self.assertRaisesRegex(RuntimeError, "Gmail search failed for one@example.com"):
            mail_review.open_search(
                "subject:test",
                (session("one@example.com", "0", error=ValueError("bad")),),
                mail_review_spam.SPAM_REVIEW,
            )
        browser_open.assert_not_called()

    def test_token_file_is_private(self):
        with tempfile.TemporaryDirectory() as directory:
            token_path = Path(directory) / "tokens" / "account.json"
            mail_review._write_private_token(token_path, "secret")
            self.assertEqual(token_path.read_text(encoding="utf-8"), "secret")
            self.assertEqual(stat.S_IMODE(token_path.stat().st_mode), 0o600)

    def test_spam_folder_url(self):
        self.assertEqual(
            mail_review.gmail_folder_url("2", "spam"), "https://mail.google.com/mail/u/2/#spam"
        )

    @mock.patch.object(mail_review, "TAB_DELAY_SECONDS", 0)
    @mock.patch.object(mail_review.webbrowser, "open", return_value=False)
    def test_unopened_tab_warns(self, _browser_open):
        with contextlib.redirect_stderr(io.StringIO()) as stderr:
            mail_review.open_tab("https://mail.google.com/mail/u/0/#spam")
        self.assertIn("no browser accepted", stderr.getvalue())


class PrivateSearchesTest(unittest.TestCase):
    """Test the search terms that come from the private searches file."""

    def test_present_file_supplies_searches(self):
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "searches.json"
            path.write_text('{"senders": ["from:alice@example.org"]}', encoding="utf-8")
            with mock.patch.object(mail_review, "PRIVATE_SEARCHES_PATH", path):
                self.assertEqual(
                    mail_review.private_searches("senders"), ("from:alice@example.org",)
                )
                self.assertEqual(mail_review.private_searches("other"), ())

    def test_absent_file_supplies_no_searches(self):
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "absent.json"
            with mock.patch.object(mail_review, "PRIVATE_SEARCHES_PATH", path):
                self.assertEqual(mail_review.private_searches("senders"), ())

    def assert_unusable(self, contents, key="senders"):
        """Assert that `private_searches(key)` warns about a file holding `contents`."""
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "searches.json"
            path.write_text(contents, encoding="utf-8")
            with (
                mock.patch.object(mail_review, "PRIVATE_SEARCHES_PATH", path),
                contextlib.redirect_stderr(io.StringIO()) as stderr,
            ):
                self.assertEqual(mail_review.private_searches(key), ())
            self.assertIn(str(path), stderr.getvalue())

    def test_malformed_json_warns(self):
        self.assert_unusable('{"senders": ["from:alice@example.org",]}')

    def test_non_object_warns(self):
        self.assert_unusable('["from:alice@example.org"]')

    def test_string_value_warns(self):
        self.assert_unusable('{"senders": "from:alice@example.org"}')

    def test_non_string_element_warns(self):
        self.assert_unusable('{"senders": ["from:alice@example.org", 3]}')


class MissingLibraryMessageTest(unittest.TestCase):
    """Test the explanation of a missing library."""

    def test_names_missing_module(self):
        message = mail_review.missing_library_message(
            ModuleNotFoundError("No module named 'requests'", name="requests")
        )
        self.assertTrue(message.startswith("missing library requests; execute the script"))

    def test_unnamed_failure(self):
        message = mail_review.missing_library_message(ImportError("cannot import name 'x'"))
        self.assertTrue(message.startswith("cannot import name 'x'; execute the script"))


class TransientErrorTest(unittest.TestCase):
    """Test which Gmail failures let the review continue."""

    def test_server_and_throttling_errors_are_transient(self):
        for status in (408, 429, 500, 503):
            self.assertTrue(mail_review.is_transient_api_error(http_error(status)), status)

    def test_rate_limited_forbidden_is_transient(self):
        self.assertTrue(
            mail_review.is_transient_api_error(http_error(403, "userRateLimitExceeded"))
        )

    def test_unauthorized_forbidden_is_permanent(self):
        self.assertFalse(
            mail_review.is_transient_api_error(http_error(403, "insufficientPermissions"))
        )
        self.assertFalse(mail_review.is_transient_api_error(http_error(400, "badRequest")))

    def test_network_failures_are_transient(self):
        self.assertTrue(mail_review.is_transient_api_error(ConnectionResetError("reset")))
        self.assertTrue(mail_review.is_transient_api_error(TimeoutError("timed out")))

    def test_name_lookup_failure_is_transient(self):
        server_not_found = type("ServerNotFoundError", (Exception,), {})
        httplib2 = types.SimpleNamespace(ServerNotFoundError=server_not_found)
        with mock.patch.dict(sys.modules, {"httplib2": httplib2}):
            error = server_not_found("Unable to find the server")
            self.assertTrue(mail_review.is_transient_api_error(error))


class CachedCredentialsTest(unittest.TestCase):
    """Test when a cached authorization is reused and when the user must authorize again."""

    @contextlib.contextmanager
    def cached_token(self, from_authorized_user_file):
        """Run the body with a cache file that the fake Google libraries interpret.

        Yields:
            The account configuration whose token cache exists.
        """
        with tempfile.TemporaryDirectory() as directory:
            token_path = Path(directory) / "account.json"
            token_path.write_text("cached", encoding="utf-8")
            config = mail_review.AccountConfig("one@example.com", token_path)
            with mock.patch.dict(sys.modules, fake_google_modules(from_authorized_user_file)):
                yield config

    def test_absent_cache_requires_authorization(self):
        config = mail_review.AccountConfig("one@example.com", Path("no-such-token.json"))
        self.assertIsNone(mail_review.cached_credentials(config))

    def test_valid_cache_is_reused(self):
        credentials = types.SimpleNamespace(valid=True, expired=False, refresh_token=None)
        with self.cached_token(lambda _path, _scopes: credentials) as config:
            self.assertIs(mail_review.cached_credentials(config), credentials)

    def test_expired_cache_is_refreshed(self):
        class Refreshable:
            valid = False
            expired = True
            refresh_token = "refresh"

            def refresh(self, _request):
                self.valid = True

        credentials = Refreshable()
        with self.cached_token(lambda _path, _scopes: credentials) as config:
            self.assertIs(mail_review.cached_credentials(config), credentials)

    def test_revoked_cache_requires_authorization(self):
        class Revoked:
            valid = False
            expired = True
            refresh_token = "refresh"

            def refresh(self, _request):
                raise GOOGLE_AUTH_ERROR("Token has been expired or revoked")

        with (
            self.cached_token(lambda _path, _scopes: Revoked()) as config,
            contextlib.redirect_stderr(io.StringIO()) as stderr,
        ):
            self.assertIsNone(mail_review.cached_credentials(config))
        self.assertIn("unusable cached credentials", stderr.getvalue())

    def test_offline_refresh_reports_network_failure(self):
        with (
            self.cached_token(lambda _path, _scopes: OfflineCredentials()) as config,
            contextlib.redirect_stderr(io.StringIO()) as stderr,
            self.assertRaisesRegex(RuntimeError, "^network failure"),
        ):
            mail_review.cached_credentials(config)
        self.assertNotIn("unusable cached credentials", stderr.getvalue())

    def test_offline_refresh_does_not_start_authorization(self):
        installed_app_flow = mock.Mock()
        flow_modules = {
            "google_auth_oauthlib": types.SimpleNamespace(),
            "google_auth_oauthlib.flow": types.SimpleNamespace(InstalledAppFlow=installed_app_flow),
            "googleapiclient": types.SimpleNamespace(),
            "googleapiclient.discovery": types.SimpleNamespace(build=mock.Mock()),
        }
        with (
            self.cached_token(lambda _path, _scopes: OfflineCredentials()) as config,
            mock.patch.dict(sys.modules, flow_modules),
            tempfile.NamedTemporaryFile() as client_secret,
            contextlib.redirect_stdout(io.StringIO()),
            contextlib.redirect_stderr(io.StringIO()),
            self.assertRaisesRegex(RuntimeError, "^network failure"),
        ):
            mail_review.gmail_service(config, Path(client_secret.name))
        installed_app_flow.from_client_secrets_file.assert_not_called()

    def test_temporary_refresh_failure_does_not_start_authorization(self):
        class Unavailable:
            valid = False
            expired = True
            refresh_token = "refresh"

            def refresh(self, _request):
                refresh_error = type("RefreshError", (GOOGLE_AUTH_ERROR,), {"retryable": True})
                raise refresh_error("503 Service Unavailable")

        with (
            self.cached_token(lambda _path, _scopes: Unavailable()) as config,
            contextlib.redirect_stderr(io.StringIO()) as stderr,
            self.assertRaisesRegex(RuntimeError, "^Google is temporarily unavailable"),
        ):
            mail_review.cached_credentials(config)
        self.assertNotIn("unusable cached credentials", stderr.getvalue())

    def test_offline_profile_request_reports_network_failure(self):
        credentials = types.SimpleNamespace(valid=True, expired=False, refresh_token=None)
        service = mock.Mock()
        service.users().getProfile().execute.side_effect = ConnectionResetError("reset")
        flow_modules = {
            "google_auth_oauthlib": types.SimpleNamespace(),
            "google_auth_oauthlib.flow": types.SimpleNamespace(InstalledAppFlow=mock.Mock()),
            "googleapiclient": types.SimpleNamespace(),
            "googleapiclient.discovery": types.SimpleNamespace(
                build=mock.Mock(return_value=service)
            ),
        }
        with (
            self.cached_token(lambda _path, _scopes: credentials) as config,
            mock.patch.dict(sys.modules, flow_modules),
            self.assertRaisesRegex(RuntimeError, "^network failure"),
        ):
            mail_review.gmail_service(config)

    def test_malformed_cache_requires_authorization(self):
        def malformed(_path, _scopes):
            raise ValueError("not an authorized-user file")

        with (
            self.cached_token(malformed) as config,
            contextlib.redirect_stderr(io.StringIO()) as stderr,
        ):
            self.assertIsNone(mail_review.cached_credentials(config))
        self.assertIn("unusable cached credentials", stderr.getvalue())


class SectionDataTest(unittest.TestCase):
    """Test the review sections that each script works through."""

    def all_searches(self, sections):
        """Return every search term of a review, in review order."""
        return [search for section in sections for search in section.searches]

    def test_every_section_has_a_heading_and_searches(self):
        for sections, _review in REVIEWS:
            self.assertTrue(sections)
            for section in sections:
                self.assertTrue(section.heading.strip())
                self.assertTrue(section.searches, section.heading)
                for search in section.searches:
                    self.assertTrue(search.strip(), section.heading)

    def test_no_search_is_repeated(self):
        for sections, _review in REVIEWS:
            searches = self.all_searches(sections)
            repeated = sorted({search for search in searches if searches.count(search) > 1})
            self.assertEqual(repeated, [])

    def test_searches_have_balanced_parentheses_and_quotes(self):
        for sections, _review in REVIEWS:
            for search in self.all_searches(sections):
                self.assertEqual(search.count("("), search.count(")"), search)
                self.assertEqual(search.count('"') % 2, 0, search)

    def test_searches_are_not_url_encoded(self):
        # Gmail queries are written in plain text; `gmail_search_url` encodes them.
        for sections, _review in REVIEWS:
            for search in self.all_searches(sections):
                self.assertNotIn("%", search)
                self.assertNotIn("+", search)


if __name__ == "__main__":
    unittest.main()
