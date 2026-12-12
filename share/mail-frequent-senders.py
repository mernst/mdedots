#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.12"
# dependencies = [
#   "browser-cookie3",
#   "google-api-python-client",
#   "google-auth",
#   "google-auth-oauthlib",
#   "requests",
# ]
# ///

"""Open one Gmail search for each frequent sender of the messages that a Gmail search finds.

Usage: mail-frequent-senders.py [--min-messages N] [--max-senders M] GMAIL-SEARCH-URL

For example:

    mail-frequent-senders.py 'https://mail.google.com/mail/u/2/#search/category%3Aupdates+label%3Ainbox'

For each sender of at least N messages (default 3) that match the search, this
script opens a new browser window that shows the search refined to that sender,
as in "(category:updates label:inbox) from:news@example.com".  It opens the
windows in decreasing order of message count, and it opens at most M windows
(default 20), for the M most frequent senders.

See mail_review.py, in this directory, for the account configuration and the
authorization requirements.  The account in the URL (the "2" in "/u/2/") must
be one of the accounts that mail_review.py configures.
"""

from __future__ import annotations

import argparse
import re
import time
import webbrowser
from collections import Counter
from email.utils import parseaddr
from typing import Any
from urllib.parse import unquote_plus

from mail_review import (
    ACCOUNT_CONFIGS,
    TAB_DELAY_SECONDS,
    discover_browser_slots,
    gmail_search_url,
    gmail_service,
    warn,
)

# Matches a Gmail search URL, such as
# "https://mail.google.com/mail/u/2/#search/category%3Aupdates+label%3Ainbox".
# Group "slot" is the browser slot, such as "2", and group "query" is the
# encoded query.  When a message is open, Gmail appends "/" and the message's
# id to the URL; the query group excludes that suffix.  The query group cannot
# contain a "/", because Gmail encodes each "/" in a query as "%2F".
GMAIL_SEARCH_URL_RE = re.compile(
    r"https://mail\.google\.com/mail/u/(?P<slot>\d+)/#search/(?P<query>[^/]+)(?:/.*)?"
)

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

# The default for --max-senders.
DEFAULT_MAX_SENDERS = 20


def parse_gmail_search_url(url: str) -> tuple[str, str]:
    """Return the browser slot and the search query of `url`.

    Args:
        url: a Gmail search URL, such as
            "https://mail.google.com/mail/u/2/#search/category%3Aupdates+label%3Ainbox"

    Returns:
        The browser slot, such as "2", and the decoded query, such as
        "category:updates label:inbox".

    Raises:
        ValueError: if `url` is not a Gmail search URL.
    """
    match = GMAIL_SEARCH_URL_RE.fullmatch(url.strip())
    if match is None:
        msg = f"not a Gmail search URL (https://mail.google.com/mail/u/N/#search/...): {url}"
        raise ValueError(msg)
    return match["slot"], unquote_plus(match["query"])


def refined_query(query: str, sender: str) -> str:
    """Return a Gmail query that restricts `query` to messages from `sender`.

    Args:
        query: a Gmail query, such as "category:updates label:inbox"
        sender: an email address, such as "news@example.com"

    Returns:
        A query such as "(category:updates label:inbox) from:news@example.com".
    """
    return f"({query}) from:{sender}"


def message_ids(service: Any, query: str) -> list[str]:
    """Return the id of every message that matches `query`.

    Args:
        service: a Gmail API service
        query: a Gmail query, such as "category:updates label:inbox"

    Returns:
        The id of each matching message, such as "18c2f0a1b2c3d4e5".
    """
    ids: list[str] = []
    request = service.users().messages().list(userId="me", q=query, maxResults=500)
    while request is not None:
        response = request.execute()
        ids.extend(message["id"] for message in response.get("messages", []))
        request = service.users().messages().list_next(request, response)
    return ids


def is_transient(exception: Exception) -> bool:
    """Return True if `exception` is a Gmail API rate limit or server error.

    Args:
        exception: the failure of a Gmail API request, usually a
            googleapiclient.errors.HttpError

    Returns:
        True if `exception` reports HTTP status 429, a status of 500 or more, or
        a 403 rate limit error.
    """
    status = http_status(exception)
    if status is None:
        return False
    if status == 403:
        # The Gmail API reports some rate limits as 403 "rateLimitExceeded" or
        # "userRateLimitExceeded" rather than as 429.
        return "ratelimitexceeded" in str(exception).casefold().replace(" ", "")
    return status == 429 or status >= 500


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
    Gmail API rate-limits or fails with a server error.  It prints a warning
    for each message that no longer exists, such as one that was deleted after
    the search, and counts that message toward no sender.

    Args:
        service: a Gmail API service
        ids: message ids, such as "18c2f0a1b2c3d4e5"

    Returns:
        A map from each sender's email address, in lower case, such as
        "news@example.com", to the number of messages that the address sent.
        A message without a parseable From header counts toward no sender.

    Raises:
        RuntimeError: if a request fails for another reason, or if it still
            fails after MAX_ATTEMPTS attempts.
    """
    counts: Counter[str] = Counter()
    errors: list[str] = []
    missing: list[str] = []
    retry: list[str] = []

    def record(request_id: str, response: Any, exception: Exception | None) -> None:
        if exception is not None:
            if http_status(exception) == 404:
                missing.append(request_id)
            elif is_transient(exception):
                retry.append(request_id)
            else:
                errors.append(f"message {request_id}: {exception}")
            return
        headers = response.get("payload", {}).get("headers", [])
        for header in headers:
            if header.get("name", "").casefold() == "from":
                address = parseaddr(header.get("value", ""))[1].casefold()
                if address:
                    counts[address] += 1
                break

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
                        userId="me", id=message_id, format="metadata", metadataHeaders=["From"]
                    ),
                    request_id=message_id,
                )
            batch.execute()
        pending = retry.copy()
        retry.clear()
        if not pending:
            break
    errors.extend(
        f"message {message_id}: still failing after {MAX_ATTEMPTS} attempts"
        for message_id in pending
    )
    if missing:
        warn(f"skipping {len(missing)} message(s) that no longer exist, such as {missing[0]}")
    if errors:
        msg = f"cannot read {len(errors)} message(s); the first failure is {errors[0]}"
        raise RuntimeError(msg)
    return counts


def account_for_slot(slot: str) -> Any:
    """Return the account configuration whose Gmail browser slot is `slot`.

    Args:
        slot: a Gmail browser slot, such as "2" in "https://mail.google.com/mail/u/2/"

    Returns:
        The mail_review.AccountConfig that is signed in at `slot`.

    Raises:
        RuntimeError: if no configured account is signed in at `slot`.
    """
    slots = discover_browser_slots(
        tuple(config.email for config in ACCOUNT_CONFIGS), require_all=False
    )
    for config in ACCOUNT_CONFIGS:
        if slots.get(config.email.casefold()) == slot:
            return config
    signed_in = ", ".join(f"{email} at /u/{s}/" for email, s in slots.items()) or "none"
    msg = (
        f"no account that mail_review.py configures is signed in at /u/{slot}/;"
        f" signed-in configured accounts: {signed_in}"
    )
    raise RuntimeError(msg)


def main() -> None:
    """Open a Gmail search for each frequent sender of the messages that a search URL finds."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("url", help="a Gmail search URL")
    parser.add_argument(
        "--min-messages",
        type=int,
        default=3,
        help="open a search for each sender of at least this many messages (default: 3)",
    )
    parser.add_argument(
        "--max-senders",
        type=int,
        default=DEFAULT_MAX_SENDERS,
        help="open a search for at most this many senders, the most frequent ones"
        f" (default: {DEFAULT_MAX_SENDERS}; 0 means no limit)",
    )
    args = parser.parse_args()

    try:
        slot, query = parse_gmail_search_url(args.url)
    except ValueError as error:
        raise RuntimeError(str(error)) from error
    config = account_for_slot(slot)
    service = gmail_service(config, browser_slot=slot)

    ids = message_ids(service, query)
    print(f"{len(ids)} messages match: {query}")
    counts = sender_counts(service, ids)
    # Most frequent first; among senders with equal counts, alphabetical.
    frequent = sorted(
        ((sender, count) for sender, count in counts.items() if count >= args.min_messages),
        key=lambda item: (-item[1], item[0]),
    )
    if not frequent:
        print(f"No sender has {args.min_messages} or more messages.")
        return
    to_open = frequent[: args.max_senders] if args.max_senders > 0 else frequent
    for sender, count in to_open:
        print(f"{count:5}  {sender}")
        url = gmail_search_url(slot, refined_query(query, sender))
        if not webbrowser.open_new(url):
            warn(f"no browser accepted {url}")
        time.sleep(TAB_DELAY_SECONDS)
    unopened = frequent[len(to_open) :]
    if unopened:
        print(
            f"Did not open these {len(unopened)} less frequent sender(s);"
            " pass --max-senders to open more:"
        )
        for sender, count in unopened:
            print(f"{count:5}  {sender}")


if __name__ == "__main__":
    try:
        main()
    except (EOFError, KeyboardInterrupt):
        print("\nCancelled.")
    except RuntimeError as error:
        msg = f"mail-frequent-senders.py: {error}"
        raise SystemExit(msg) from error
