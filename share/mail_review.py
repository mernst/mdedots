"""Shared support for the Gmail scripts.

mail-review-spam.py, mail-review-weekly.py, mail-delete-closed-prs.py, and
mail-frequent-senders.py import this module, which must remain in the same
directory as those scripts.  Each script declares the dependencies that these
routines need; run a script directly or with `uv run --script`, so that uv
supplies them.

The Gmail API must be enabled for the application represented by
~/private/googleusercontent-oauth-client-secret.json.  On the first run, a
script asks the user to authorize each account; later runs use separate token
caches in ~/private.
"""

# Each script's uv header supplies the third-party libraries, which this file
# imports where they are used, so that running a script without them explains
# how to supply them.  They are not installed in this project's environment,
# which is why every such import also suppresses ty's import-not-found error.
# ruff: file-ignore[import-outside-top-level]

from __future__ import annotations

import base64
import binascii
import contextlib
import json
import re
import sys
import tempfile
import time
import webbrowser
from collections import Counter
from dataclasses import dataclass
from email.utils import parseaddr
from pathlib import Path
from typing import Any
from urllib.parse import quote


@dataclass(frozen=True)
class AccountConfig:
    """A Gmail identity and its OAuth token cache."""

    email: str
    token_path: Path


ACCOUNT_CONFIGS = (
    AccountConfig(
        "mernst" + "@" + "cs.washington.edu",
        Path.home() / "private/googleusercontent-oauth-token-mernst-cs-washington-edu.json",
    ),
    AccountConfig(
        "michael.ernst" + "@" + "gmail.com",
        Path.home() / "private/googleusercontent-oauth-token-michael-ernst-gmail-com.json",
    ),
)


GMAIL_READONLY_SCOPE = "https://www.googleapis.com/auth/gmail.readonly"
# Permits reading mail, changing labels, and moving mail to the trash, but not
# deleting mail permanently.
GMAIL_MODIFY_SCOPE = "https://www.googleapis.com/auth/gmail.modify"
# This identifies the application; by contrast, the oauth *tokens* identify an account.
CLIENT_SECRET_PATH = Path.home() / "private/googleusercontent-oauth-client-secret.json"
# This file holds the searches that name people, so that they are not in this
# public repository.  It is a JSON object that maps a key, such as
# "spam_false_positive_senders", to a list of search terms, such as
# ["from:alice@example.org"].
PRIVATE_SEARCHES_PATH = Path.home() / "private/mdedots/mail-review-searches.json"
GMAIL_URL_PREFIX = "https://mail.google.com/mail/u/"
LIST_ACCOUNTS_URL = (
    "https://accounts.google.com/ListAccounts"
    "?gpsia=1&source=ChromiumBrowser&json=standard&laf=b64bin"
)
DISCOVERY_FAILURE = (
    "Google browser-account discovery no longer works; mail_review.py must be rewritten"
)
NETWORK_FAILURE = "network failure; check the network connection and try again"
TEMPORARY_FAILURE = "Google is temporarily unavailable; try again later"
# Delay after opening a browser tab, to avoid overwhelming the browser.
TAB_DELAY_SECONDS = 0.1

# The Gmail API permits at most 100 requests per batch, but it reports a rate
# limit error for many batches larger than 50.
BATCH_SIZE = 50

# The number of seconds that sender_counts waits between batches.  A batch of
# 50 metadata requests uses 250 quota units, which is the Gmail API's limit
# per user per second.
BATCH_PAUSE_SECONDS = 1.0

# The number of times that sender_counts sends a request that the Gmail API
# rate-limits or fails with a server error, before sender_counts gives up.
MAX_ATTEMPTS = 6

# The number of seconds that sender_counts waits before its first retry.  It
# doubles the wait before each later retry.
RETRY_BASE_SECONDS = 2.0

# The number of messages, the newest ones, whose senders open_frequent_senders
# counts.  Reading the senders of 1000 messages takes about 20 seconds.
MAX_SENDER_MESSAGES = 1000

# Matches an email address that a Gmail "from:" term can hold unquoted, such
# as "news@example.com": it contains an "@", and no whitespace and no character
# that Gmail's search syntax uses, such as a parenthesis or a quotation mark.
SEARCHABLE_ADDRESS_RE = re.compile(r"[^\s()\"'{}<>]+@[^\s()\"'{}<>]+")

# Each address whose messages sender_counts splits by the phone number in the
# message's subject.  Google Voice sends every voicemail and text message from
# voice-noreply@google.com, with a subject such as
# "New voicemail from (206) 555-0123 at 8:57 AM" that names the caller.
SPLIT_BY_PHONE_ADDRESSES = frozenset({"voice-noreply" + "@" + "google.com"})

# Matches a phone number, such as "(206) 555-0123" or "+1 206-555-0123".
PHONE_NUMBER_RE = re.compile(r"\+?\(?\d[\d() -]{5,}\d")


@dataclass(frozen=True)
class AccountSession:
    """An account configuration paired with an authenticated Gmail service."""

    config: AccountConfig
    browser_slot: str
    service: Any


@dataclass(frozen=True)
class Review:
    """How one review script turns its search terms into Gmail queries.

    `query_prefix` restricts every search term of the review, and
    `include_spam_trash` determines whether the Gmail API also considers
    messages in the spam and trash folders, which it ignores by default.

    When `sender_min_messages` is not None, then before review_section opens
    a section's searches, it opens a search for each sender of at least
    `sender_min_messages` of a search's messages (for each search of the
    section, at most `sender_max_tabs` of them, for the most frequent
    senders), and it waits for the user to review those searches.
    """

    query_prefix: str = ""
    include_spam_trash: bool = False
    sender_min_messages: int | None = None
    sender_max_tabs: int = 10

    def query(self, search_term: str) -> str:
        """Restrict a search term to the part of the mailbox that this review covers.

        Returns:
            The complete Gmail query for the search term.
        """
        return f"{self.query_prefix} {search_term}" if self.query_prefix else search_term


@dataclass(frozen=True)
class Section:
    """A group of searches that the user reviews before continuing."""

    heading: str
    searches: tuple[str, ...]


class GmailStillFailingError(RuntimeError):
    """A Gmail API request still fails transiently after MAX_ATTEMPTS attempts."""


def warn(message: str) -> None:
    """Print a warning that is not part of the review's ordinary output."""
    print(f"Warning: {message}", file=sys.stderr)


def private_searches(key: str) -> tuple[str, ...]:
    """Return the search terms that file PRIVATE_SEARCHES_PATH lists under `key`.

    Args:
        key: a key of the JSON object in file PRIVATE_SEARCHES_PATH, such as
            "spam_false_positive_senders"

    Returns:
        The search terms, such as ("from:alice@example.org",), or an empty tuple if the
        file does not exist or does not contain `key`.  If the file is unreadable or
        malformed, or its value for `key` is not a list of strings, print a warning
        that names the file and return an empty tuple.
    """
    try:
        searches = json.loads(PRIVATE_SEARCHES_PATH.read_text(encoding="utf-8"))
    except FileNotFoundError:
        return ()
    except (OSError, ValueError) as error:
        warn(f"ignoring unusable file {PRIVATE_SEARCHES_PATH}: {error}")
        return ()
    if not isinstance(searches, dict):
        warn(f"ignoring file {PRIVATE_SEARCHES_PATH}, which does not hold a JSON object")
        return ()
    value = searches.get(key, [])
    if not isinstance(value, list) or not all(isinstance(search, str) for search in value):
        warn(f'ignoring "{key}" in file {PRIVATE_SEARCHES_PATH}, which is not a list of strings')
        return ()
    return tuple(value)


def missing_library_message(error: ImportError) -> str:
    """Return a message that explains the given failure to import a library.

    Args:
        error: the failure to import a library that a script's uv header declares

    Returns:
        A message that names the missing module, such as "google_auth_oauthlib",
        and says how to supply it.
    """
    missing = f"missing library {error.name}" if error.name else str(error)
    return (
        f"{missing}; execute the script directly or with `uv run --script` so that uv supplies it"
    )


def _read_varint(data: bytes, position: int) -> tuple[int, int]:
    """Read one protobuf varint.

    Returns:
        The decoded integer and the position following it.
    """
    result = 0
    for shift in range(0, 70, 7):
        if position >= len(data):
            raise ValueError("truncated protobuf varint")
        byte = data[position]
        position += 1
        result |= (byte & 0x7F) << shift
        if not byte & 0x80:
            return result, position
    raise ValueError("oversized protobuf varint")


def _parse_protobuf_fields(data: bytes) -> list[tuple[int, int, int | bytes]]:
    """Parse the protobuf wire types used by ListAccounts.

    Returns:
        Tuples containing field number, wire type, and field value.
    """
    fields: list[tuple[int, int, int | bytes]] = []
    position = 0
    while position < len(data):
        key, position = _read_varint(data, position)
        number, wire_type = key >> 3, key & 7
        if number == 0:
            raise ValueError("invalid protobuf field number zero")
        if wire_type == 0:
            value, position = _read_varint(data, position)
        elif wire_type == 1:
            end = position + 8
            if end > len(data):
                raise ValueError("truncated fixed64 protobuf field")
            value, position = data[position:end], end
        elif wire_type == 2:
            length, position = _read_varint(data, position)
            end = position + length
            if end > len(data):
                raise ValueError("truncated length-delimited protobuf field")
            value, position = data[position:end], end
        elif wire_type == 5:
            end = position + 4
            if end > len(data):
                raise ValueError("truncated fixed32 protobuf field")
            value, position = data[position:end], end
        else:
            message = f"unsupported protobuf wire type {wire_type}"
            raise ValueError(message)
        fields.append((number, wire_type, value))
    return fields


def _single_field(
    fields: list[tuple[int, int, int | bytes]], number: int, wire_type: int
) -> int | bytes | None:
    """Get an optional non-repeated protobuf field with the expected wire type.

    `fields` comes from `_parse_protobuf_fields`, so a wire-type 0 value is a
    varint that `_read_varint` decoded from the ListAccounts payload, and every
    other wire type carries the raw bytes of the field.

    Returns:
        The field value, or None when the field is absent.
    """
    matching = [value for field, wire, value in fields if field == number and wire == wire_type]
    wrong_wire = any(field == number and wire != wire_type for field, wire, _value in fields)
    if wrong_wire or len(matching) > 1:
        message = f"invalid or repeated protobuf field {number}"
        raise ValueError(message)
    return matching[0] if matching else None


def parse_browser_accounts(payload: str) -> dict[str, str]:
    """Parse Google's undocumented base64-protobuf browser-account response.

    Returns:
        A mapping from valid signed-in email addresses to Gmail browser slots.
    """
    if not payload.strip():
        raise ValueError("empty ListAccounts response")
    try:
        decoded = base64.b64decode(payload.strip(), validate=True)
    except (binascii.Error, ValueError) as error:
        raise ValueError("ListAccounts response is not valid base64") from error

    top_level_fields = _parse_protobuf_fields(decoded)
    if any(number == 1 and wire_type != 2 for number, wire_type, _ in top_level_fields):
        raise ValueError("invalid ListAccounts account field")
    account_messages = [
        value
        for number, wire_type, value in top_level_fields
        if number == 1 and wire_type == 2 and isinstance(value, bytes)
    ]
    if not account_messages:
        raise ValueError("ListAccounts response contains no accounts")

    result: dict[str, str] = {}
    seen_emails: set[str] = set()
    for index, account_message in enumerate(account_messages):
        fields = _parse_protobuf_fields(account_message)
        email_bytes = _single_field(fields, 3, 2)
        gaia_id = _single_field(fields, 10, 2)
        valid_session = _single_field(fields, 9, 0)
        signed_out = _single_field(fields, 14, 0)
        if not isinstance(email_bytes, bytes) or not email_bytes:
            message = f"missing email in ListAccounts record at position {index}"
            raise ValueError(message)
        if not isinstance(gaia_id, bytes) or not gaia_id:
            message = f"missing Gaia ID in ListAccounts record at position {index}"
            raise ValueError(message)
        if valid_session not in (None, 0, 1) or signed_out not in (None, 0, 1):
            message = f"invalid account state in ListAccounts record at position {index}"
            raise ValueError(message)
        try:
            email = email_bytes.decode("utf-8").casefold()
            gaia_id.decode("utf-8")
        except UnicodeDecodeError as error:
            message = f"invalid text in ListAccounts record at position {index}"
            raise ValueError(message) from error
        if email in seen_emails:
            message = f"duplicate browser account {email}"
            raise ValueError(message)
        seen_emails.add(email)
        # The Gmail /u/N/ slot is the account's position in the full list, so
        # signed-out accounts still occupy a position.
        if valid_session != 0 and signed_out != 1:
            result[email] = str(index)
    return result


def discover_browser_slots(
    expected_emails: tuple[str, ...], require_all: bool = True
) -> dict[str, str]:
    """Return the Gmail browser slot of each account, using cookies from Chrome's signed-in session.

    Args:
        expected_emails: email addresses, such as "me@example.com"
        require_all: True if this procedure raises RuntimeError when an address in
            `expected_emails` is not signed in; false if the result omits that address

    Returns:
        A mapping from each signed-in address in `expected_emails`, in lower case, to
        its numeric slot, such as "2" in "https://mail.google.com/mail/u/2/".
    """
    try:
        import browser_cookie3  # ty: ignore[import-not-found]
        import requests  # ty: ignore[import-not-found]
    except ImportError as error:
        raise RuntimeError(missing_library_message(error)) from error

    try:
        cookies = browser_cookie3.chrome(domain_name=".google.com")
        response = requests.post(
            LIST_ACCOUNTS_URL,
            data=" ",
            headers={
                "Content-Type": "application/x-www-form-urlencoded",
                "Origin": "https://www.google.com",
            },
            cookies=cookies,
            timeout=10,
        )
        response.raise_for_status()
        discovered = parse_browser_accounts(response.text)
        slots: dict[str, str] = {}
        for email in expected_emails:
            slot = discovered.get(email.casefold())
            if slot is None:
                if not require_all:
                    continue
                message = f"expected signed-in account is missing or invalid: {email}"
                raise ValueError(message)  # ruff: ignore[raise-within-try]
            slots[email.casefold()] = slot
        return slots
    except (requests.ConnectionError, requests.Timeout) as error:
        message = f"{NETWORK_FAILURE}: cannot reach {LIST_ACCOUNTS_URL}: {error}"
        raise RuntimeError(message) from error
    except Exception as error:
        message = f"{DISCOVERY_FAILURE}: {error}"
        raise RuntimeError(message) from error


def _write_private_token(path: Path, contents: str) -> None:
    """Atomically write an OAuth token cache readable only by its owner."""
    # `mkdir` honors `mode` only when it creates the directory, so an existing
    # directory keeps the permissions it already has.  The token file itself is
    # 0600, so no other user can read it; but another user who can write the
    # directory can replace the token file with one of their own choosing, and
    # another user who can read it can see the token file names.
    if path.parent.is_dir():
        directory_mode = path.parent.stat().st_mode
        if directory_mode & 0o022:
            warn(f"{path.parent} is writable by other users; they can replace token files")
        elif directory_mode & 0o055:
            warn(f"{path.parent} is accessible to other users; token file names are visible")
    else:
        path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    temporary_name: str | None = None
    try:
        with tempfile.NamedTemporaryFile(
            "w", encoding="utf-8", dir=path.parent, prefix=path.name + ".", delete=False
        ) as output:
            temporary_name = output.name
            Path(temporary_name).chmod(0o600)
            output.write(contents)
        Path(temporary_name).replace(path)
        temporary_name = None
        path.chmod(0o600)
    finally:
        if temporary_name is not None:
            with contextlib.suppress(FileNotFoundError):
                Path(temporary_name).unlink()


def cached_credentials(config: AccountConfig, scope: str = GMAIL_READONLY_SCOPE) -> Any | None:
    """Load an account's cached OAuth credentials, refreshing them if they have expired.

    Args:
        config: an account whose token cache holds credentials for the scope
        scope: the OAuth scope URL that the credentials grant, such as GMAIL_READONLY_SCOPE

    Returns:
        Usable credentials, or None if the user must authorize the account again.

    Raises:
        RuntimeError: if a Google client library is missing; if the refresh
            request cannot reach Google, as when the computer is offline; or if
            Google's token endpoint keeps failing with an error that Google
            marks as temporary, such as HTTP status 503.
    """
    if not config.token_path.exists():
        return None
    try:
        from google.auth.exceptions import (  # ty: ignore[import-not-found]
            GoogleAuthError,
            TransportError,
        )
        from google.auth.transport.requests import Request  # ty: ignore[import-not-found]
        from google.oauth2.credentials import Credentials  # ty: ignore[import-not-found]
    except ImportError as error:
        raise RuntimeError(missing_library_message(error)) from error

    try:
        credentials = Credentials.from_authorized_user_file(str(config.token_path), [scope])
        if not credentials.valid and credentials.expired and credentials.refresh_token:
            credentials.refresh(Request())
    except TransportError as error:
        # The refresh request did not reach Google, so the cache might be fine.
        # Authorizing the account again would need the network too.
        message = f"{NETWORK_FAILURE}: cannot refresh credentials in {config.token_path}: {error}"
        raise RuntimeError(message) from error
    except GoogleAuthError as error:
        if getattr(error, "retryable", False):
            # Google failed temporarily, as with HTTP status 503, so the cache
            # might be fine.
            message = (
                f"{TEMPORARY_FAILURE}: cannot refresh credentials in {config.token_path}: {error}"
            )
            raise RuntimeError(message) from error
        # The refresh token has expired or been revoked.  Authorizing the
        # account again fixes it.
        warn(f"ignoring unusable cached credentials in {config.token_path}: {error}")
        return None
    except (OSError, ValueError) as error:
        # The cache is unreadable or malformed.  Authorizing the account again
        # fixes it.
        warn(f"ignoring unusable cached credentials in {config.token_path}: {error}")
        return None
    return credentials if credentials.valid else None


def authenticate_account(
    config: AccountConfig, browser_slot: str, client_secret_path: Path
) -> AccountSession:
    """Authenticate one account and verify that Google returned the expected identity.

    Returns:
        The authenticated account session.
    """
    service = gmail_service(config, client_secret_path, browser_slot=browser_slot)
    return AccountSession(config, browser_slot, service)


def gmail_service(
    config: AccountConfig,
    client_secret_path: Path = CLIENT_SECRET_PATH,
    scope: str = GMAIL_READONLY_SCOPE,
    browser_slot: str | None = None,
) -> Any:
    """Return a Gmail service for the given account, asking the user to authorize it if necessary.

    The service is verified to belong to the account, and its credentials are
    written to the account's token cache.

    Args:
        config: an account whose token cache holds, or will hold, credentials for the scope
        client_secret_path: the OAuth client-secret file that identifies this application
        scope: the OAuth scope URL that the service needs, such as GMAIL_READONLY_SCOPE
        browser_slot: the account's Gmail browser slot, such as "0"; used for diagnostics

    Returns:
        A Gmail API service, as built by googleapiclient.discovery.build.
    """
    try:
        from google_auth_oauthlib.flow import InstalledAppFlow  # ty: ignore[import-not-found]
        from googleapiclient.discovery import build  # ty: ignore[import-not-found]
    except ImportError as error:
        raise RuntimeError(missing_library_message(error)) from error

    try:
        credentials = cached_credentials(config, scope)
        from_cache = credentials is not None
        if credentials is None:
            # Check this before asking the user to authorize, so that a missing
            # file is not reported only after the user has waited in a browser.
            if not client_secret_path.is_file():
                msg = f"OAuth client-secret file does not exist: {client_secret_path}"
                raise RuntimeError(msg)  # ruff: ignore[raise-within-try]
            slot = "" if browser_slot is None else f" (Gmail browser slot {browser_slot})"
            print(f"Authorize {config.email}{slot}.")
            flow = InstalledAppFlow.from_client_secrets_file(str(client_secret_path), [scope])
            credentials = flow.run_local_server(
                port=0,
                prompt="select_account",
                authorization_prompt_message="",
            )

        if not credentials.valid:
            raise RuntimeError(  # ruff: ignore[raise-within-try]
                "the OAuth authorization did not produce valid credentials"
            )

        service = build("gmail", "v1", credentials=credentials, cache_discovery=False)
        actual_email = service.users().getProfile(userId="me").execute()["emailAddress"]
        if actual_email.casefold() != config.email.casefold():
            if from_cache:
                msg = (
                    f"cached credentials in {config.token_path} belong to {actual_email}, "
                    f"but {config.email} was expected; delete that file and authorize again"
                )
            else:
                msg = (
                    f"authorized {actual_email}, but expected {config.email}; "
                    f"{config.token_path} was not written"
                )
            raise RuntimeError(msg)  # ruff: ignore[raise-within-try]
        _write_private_token(config.token_path, credentials.to_json())
        return service
    except RuntimeError:
        raise
    except Exception as error:
        if is_transient_api_error(error):
            # An HTTP status means that Google answered; otherwise the request
            # did not reach Google.
            has_status = getattr(getattr(error, "resp", None), "status", None) is not None
            failure = TEMPORARY_FAILURE if has_status else NETWORK_FAILURE
            msg = f"{failure}: cannot reach Gmail for {config.email}: {error}"
        else:
            msg = f"cannot authorize {config.email}: {error}"
        raise RuntimeError(msg) from error


def authenticate_accounts(
    browser_slots: dict[str, str],
    configs: tuple[AccountConfig, ...] = ACCOUNT_CONFIGS,
    client_secret_path: Path = CLIENT_SECRET_PATH,
) -> tuple[AccountSession, ...]:
    """Authenticate the given Gmail accounts.

    Returns:
        Authenticated sessions in configuration order.
    """
    return tuple(
        authenticate_account(config, browser_slots[config.email.casefold()], client_secret_path)
        for config in configs
    )


def start_sessions(
    configs: tuple[AccountConfig, ...] = ACCOUNT_CONFIGS,
    client_secret_path: Path = CLIENT_SECRET_PATH,
) -> tuple[AccountSession, ...]:
    """Find each account's current browser slot and authenticate it.

    Returns:
        Authenticated sessions in configuration order.
    """
    browser_slots = discover_browser_slots(tuple(config.email for config in configs))
    return authenticate_accounts(browser_slots, configs, client_secret_path)


def gmail_search_url(browser_slot: str, query: str) -> str:
    """Return the Gmail browser URL for a search.

    Returns:
        A URL with the complete search query encoded in its fragment.
    """
    return f"{GMAIL_URL_PREFIX}{browser_slot}/#search/{quote(query, safe='')}"


def gmail_folder_url(browser_slot: str, folder: str) -> str:
    """Return the Gmail browser URL for a folder such as "spam".

    Returns:
        A URL that shows one folder in one account.
    """
    return f"{GMAIL_URL_PREFIX}{browser_slot}/#{quote(folder, safe='')}"


def open_tab(url: str) -> None:
    """Open one Gmail URL in the browser."""
    if not webbrowser.open(url):
        warn(f"no browser accepted {url}")
    time.sleep(TAB_DELAY_SECONDS)


def refined_query(query: str, sender_term: str) -> str:
    """Return a Gmail query that restricts `query` to the messages that `sender_term` matches.

    Args:
        query: a Gmail query, such as "category:updates label:inbox"
        sender_term: a Gmail search term that matches one sender's messages,
            such as "from:news@example.com", as sender_term returns

    Returns:
        A query such as "(category:updates label:inbox) from:news@example.com".
    """
    return f"({query}) {sender_term}"


def sender_term(address: str, subject: str) -> str:
    """Return a Gmail search term that matches the messages of the sender of a message.

    Usually, the sender is the message's From address.  For an address in
    SPLIT_BY_PHONE_ADDRESSES, the sender is the phone number in the message's
    subject, if the subject contains one.

    Args:
        address: the address of a message's From header, such as "news@example.com"
        subject: the message's Subject header, such as
            "New voicemail from (206) 555-0123 at 8:57 AM"

    Returns:
        A search term such as "from:news@example.com", or
        'from:voice-noreply@google.com subject:"(206) 555-0123"'.
    """
    if address in SPLIT_BY_PHONE_ADDRESSES:
        match = PHONE_NUMBER_RE.search(subject)
        if match is not None:
            return f'from:{address} subject:"{match[0]}"'
    return f"from:{address}"


def message_ids(
    service: Any, query: str, include_spam_trash: bool = False, limit: int | None = None
) -> list[str]:
    """Return the id of each message that matches `query`, newest first.

    Args:
        service: a Gmail API service
        query: a Gmail query, such as "category:updates label:inbox"
        include_spam_trash: True if the search also considers messages in the
            spam and trash folders, which the Gmail API ignores by default
        limit: the most ids to return, for the newest messages, or None for no limit

    Returns:
        The id of each matching message, such as "18c2f0a1b2c3d4e5", without
        duplicates.  The Gmail API can return an id twice when mail arrives
        while this procedure reads the results.
    """
    ids: dict[str, None] = {}
    request = (
        service.users()
        .messages()
        .list(userId="me", q=query, includeSpamTrash=include_spam_trash, maxResults=500)
    )
    while request is not None and (limit is None or len(ids) < limit):
        response = request.execute()
        ids.update((message["id"], None) for message in response.get("messages", []))
        request = service.users().messages().list_next(request, response)
    return list(ids)[:limit]


def http_status(exception: Exception) -> int | None:
    """Return the HTTP status code of `exception`.

    Args:
        exception: the failure of a Gmail API request, usually a
            googleapiclient.errors.HttpError

    Returns:
        The HTTP status code, such as 404, or None if `exception` is not an
        HTTP error, as for a network failure.
    """
    status = getattr(getattr(exception, "resp", None), "status", None)
    return int(status) if status is not None else None


def sender_counts(service: Any, ids: list[str]) -> Counter[str]:
    """Return the number of messages from each sender, among the messages in `ids`.

    This procedure retries, with exponential backoff, each request that the
    Gmail API rate-limits or fails transiently, as is_transient_api_error
    determines.  It prints a warning
    for each message that no longer exists, such as one that was deleted after
    the search, and counts that message toward no sender.

    Args:
        service: a Gmail API service
        ids: message ids, such as "18c2f0a1b2c3d4e5"

    Returns:
        A map from each sender's search term, as sender_term returns, such as
        "from:news@example.com" (with the address in lower case), to the number
        of the messages that the term matches.  A message counts toward no
        sender if its From header has no address that a Gmail "from:" term can
        hold unquoted, as SEARCHABLE_ADDRESS_RE determines.  Such an address is
        common in spam.

    Raises:
        GmailStillFailingError: if a request still fails transiently after
            MAX_ATTEMPTS attempts, and no request fails for another reason.
        RuntimeError: if a request fails for another reason.
    """
    counts: Counter[str] = Counter()
    errors: list[str] = []
    missing: list[str] = []
    retry: list[str] = []

    def record(request_id: str, response: Any, exception: Exception | None) -> None:
        if exception is not None:
            if http_status(exception) == 404:
                missing.append(request_id)
            elif is_transient_api_error(exception):
                retry.append(request_id)
            else:
                errors.append(f"message {request_id}: {exception}")
            return
        headers = {
            header.get("name", "").casefold(): header.get("value", "")
            for header in response.get("payload", {}).get("headers", [])
        }
        address = parseaddr(headers.get("from", ""))[1].casefold()
        if SEARCHABLE_ADDRESS_RE.fullmatch(address):
            counts[sender_term(address, headers.get("subject", ""))] += 1

    messages = service.users().messages()
    pending = ids
    for attempt in range(MAX_ATTEMPTS):
        if attempt > 0:
            delay = RETRY_BASE_SECONDS * 2 ** (attempt - 1)
            warn(
                f"Gmail API rate-limited or failed {len(pending)} request(s);"
                f" retrying in {delay:g} seconds"
            )
            time.sleep(delay)
        for start in range(0, len(pending), BATCH_SIZE):
            if start > 0:
                time.sleep(BATCH_PAUSE_SECONDS)
            batch = service.new_batch_http_request(callback=record)
            for message_id in pending[start : start + BATCH_SIZE]:
                batch.add(
                    messages.get(
                        userId="me",
                        id=message_id,
                        format="metadata",
                        metadataHeaders=["From", "Subject"],
                    ),
                    request_id=message_id,
                )
            batch.execute()
        pending = retry.copy()
        retry.clear()
        if not pending:
            break
    if missing:
        warn(f"skipping {len(missing)} message(s) that no longer exist, such as {missing[0]}")
    if errors:
        msg = f"cannot read {len(errors)} message(s); the first failure is {errors[0]}"
        raise RuntimeError(msg)
    if pending:
        msg = (
            f"cannot read {len(pending)} message(s), such as {pending[0]}:"
            f" still failing after {MAX_ATTEMPTS} attempts"
        )
        raise GmailStillFailingError(msg)
    return counts


def frequent_senders(counts: Counter[str], min_messages: int) -> list[tuple[str, int]]:
    """Return each sender in `counts` of at least `min_messages` messages, with its count.

    Args:
        counts: a map from each sender's search term, such as
            "from:news@example.com", to the number of messages that the term matches
        min_messages: the least number of messages of a sender in the result

    Returns:
        Pairs of a sender and its count, most frequent first, and alphabetical
        among senders with equal counts.
    """
    return sorted(
        ((sender, count) for sender, count in counts.items() if count >= min_messages),
        key=lambda item: (-item[1], item[0]),
    )


def open_frequent_senders(
    service: Any,
    browser_slot: str,
    query: str,
    *,
    include_spam_trash: bool,
    min_messages: int,
    max_tabs: int,
) -> int:
    """Open a browser tab that searches for each frequent sender of the messages of `query`.

    Each tab shows `query` refined to one sender of at least `min_messages`
    of the messages that match `query`.  This procedure counts the senders of
    only the newest MAX_SENDER_MESSAGES messages.  It opens the tabs in
    decreasing order of message count, and it opens at most `max_tabs` of
    them, for the most frequent senders.

    Args:
        service: a Gmail API service
        browser_slot: the Gmail browser slot of the account that `service`
            reads, such as "2" in "https://mail.google.com/mail/u/2/"
        query: a Gmail query, such as "category:updates label:inbox"
        include_spam_trash: True if the search also considers messages in the
            spam and trash folders, which the Gmail API ignores by default
        min_messages: the least number of messages of a sender whose tab
            this procedure opens
        max_tabs: the most tabs that this procedure opens, or 0 for no limit

    Returns:
        The number of tabs that this procedure opened.
    """
    ids = message_ids(service, query, include_spam_trash, limit=MAX_SENDER_MESSAGES)
    if len(ids) < min_messages:
        # No sender can have min_messages messages; skip fetching their senders.
        return 0
    frequent = frequent_senders(sender_counts(service, ids), min_messages)
    if not frequent:
        return 0
    to_open = frequent[:max_tabs] if max_tabs > 0 else frequent
    for sender, _count in to_open:
        url = gmail_search_url(browser_slot, refined_query(query, sender))
        if not webbrowser.open_new_tab(url):
            warn(f"no browser accepted {url}")
        time.sleep(TAB_DELAY_SECONDS)
    return len(to_open)


def search_succeeds(service: Any, query: str, include_spam_trash: bool) -> bool:
    """Return whether a Gmail search has at least one result.

    Returns:
        Whether at least one matching message exists.
    """
    response = (
        service.users()
        .messages()
        .list(
            userId="me",
            q=query,
            includeSpamTrash=include_spam_trash,
            maxResults=1,
        )
        .execute()
    )
    return bool(response.get("messages"))


def is_transient_api_error(error: Exception) -> bool:
    """Return whether an API error is likely to be temporary.

    Returns:
        Whether the same request is likely to succeed if retried.
    """
    status = getattr(getattr(error, "resp", None), "status", None)
    if status in (408, 429) or (isinstance(status, int) and 500 <= status <= 599):
        return True
    # Gmail reports both throttling and permanent authorization failures as 403.
    if status == 403 and "ratelimitexceeded" in str(error).casefold():
        return True
    # OSError covers the connection, timeout, and TLS errors that the HTTP
    # client raises.  httplib2 reports a failed name lookup as
    # ServerNotFoundError, which is not an OSError.
    transient: list[type[Exception]] = [OSError]
    with contextlib.suppress(ImportError):
        from google.auth.exceptions import TransportError  # ty: ignore[import-not-found]

        transient.append(TransportError)
    with contextlib.suppress(ImportError):
        from httplib2 import ServerNotFoundError  # ty: ignore[import-not-found]

        transient.append(ServerNotFoundError)
    return isinstance(error, tuple(transient))


def has_results(session: AccountSession, query: str, review: Review) -> bool:
    """Return True if `query` has at least one result in the account of `session`.

    Args:
        session: an account session
        query: a Gmail query, such as "in:spam subject:test"
        review: the review whose search `query` is

    Returns:
        True if a message matches `query`, or if the Gmail API is temporarily
        unavailable, in which case this procedure prints a warning.

    Raises:
        RuntimeError: if the search fails for a reason other than a temporary one.
    """
    try:
        return search_succeeds(session.service, query, review.include_spam_trash)
    except Exception as error:
        if not is_transient_api_error(error):
            msg = f"Gmail search failed for {session.config.email}: {query}: {error}"
            raise RuntimeError(msg) from error
        # For a temporary failure, opening the tab is better than
        # terminating the review; at worst the tab shows no messages.
        warn(
            f"Gmail API unavailable for {session.config.email}; "
            f"opening search without checking: {query}"
        )
        return True


def open_sender_searches(session: AccountSession, query: str, review: Review) -> int:
    """Open a search for each frequent sender of the messages of `query`, as `review` specifies.

    Args:
        session: an account session
        query: a Gmail query, such as "in:spam subject:test"
        review: the review whose search `query` is, which has a sender_min_messages

    Returns:
        The number of tabs that this procedure opened.  If the Gmail API is
        temporarily unable to read the messages, even after retries, this
        procedure prints a warning and opens no tab.

    Raises:
        RuntimeError: if the Gmail API fails for a reason other than a temporary one.
    """
    assert review.sender_min_messages is not None
    try:
        return open_frequent_senders(
            session.service,
            session.browser_slot,
            query,
            include_spam_trash=review.include_spam_trash,
            min_messages=review.sender_min_messages,
            max_tabs=review.sender_max_tabs,
        )
    except Exception as error:
        if not isinstance(error, GmailStillFailingError) and not is_transient_api_error(error):
            msg = f"Gmail search failed for {session.config.email}: {query}: {error}"
            raise RuntimeError(msg) from error
        warn(f"cannot find the frequent senders for {session.config.email}: {query}: {error}")
        return 0


def open_search(search_term: str, sessions: tuple[AccountSession, ...], review: Review) -> None:
    """Open this search only for accounts in which it has results."""
    query = review.query(search_term)
    for session in sessions:
        if has_results(session, query, review):
            open_tab(gmail_search_url(session.browser_slot, query))


def review_section(section: Section, sessions: tuple[AccountSession, ...], review: Review) -> None:
    """Open the section's searches that have results, then wait for the user to review them.

    If `review` has a sender_min_messages, then first open a search for each
    frequent sender of each of the section's searches, in each account.  If
    that opens any tab, wait for the user to review those tabs before
    opening the section's searches.  The user's review typically leaves fewer
    messages for the section's searches, and none for some of them.
    """
    print(section.heading)
    if review.sender_min_messages is not None:
        opened = sum(
            open_sender_searches(session, review.query(search_term), review)
            for search_term in section.searches
            for session in sessions
        )
        if opened:
            input("Press ENTER")
    for search_term in section.searches:
        open_search(search_term, sessions, review)
    input("Press ENTER")


def review_sections(
    sections: tuple[Section, ...], sessions: tuple[AccountSession, ...], review: Review
) -> None:
    """Work through every section of a review, one at a time."""
    for section in sections:
        review_section(section, sessions, review)
