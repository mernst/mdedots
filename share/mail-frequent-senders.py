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

Usage: mail-frequent-senders.py [--min-messages N] GMAIL-SEARCH-URL

For example:

    mail-frequent-senders.py 'https://mail.google.com/mail/u/2/#search/category%3Aupdates+label%3Ainbox'

For each sender of at least N messages (default 3) that match the search, this
script opens a new browser window that shows the search refined to that sender,
as in "(category:updates label:inbox) from:news@example.com".  It opens the
windows in decreasing order of message count.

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
# id to the URL; the query group excludes that suffix.
GMAIL_SEARCH_URL_RE = re.compile(
    r"https://mail\.google\.com/mail/u/(?P<slot>\d+)/#search/(?P<query>[^/]+)(?:/.*)?"
)

# The Gmail API permits at most 100 requests per batch, but it reports a rate
# limit error for many batches larger than 50.
BATCH_SIZE = 50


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


def sender_counts(service: Any, ids: list[str]) -> Counter[str]:
    """Return the number of messages from each sender, among the messages in `ids`.

    Args:
        service: a Gmail API service
        ids: message ids, such as "18c2f0a1b2c3d4e5"

    Returns:
        A map from each sender's email address, in lower case, such as
        "news@example.com", to the number of messages that the address sent.
        A message without a parseable From header counts toward no sender.
    """
    counts: Counter[str] = Counter()
    errors: list[str] = []

    def record(request_id: str, response: Any, exception: Exception | None) -> None:
        if exception is not None:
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
    for start in range(0, len(ids), BATCH_SIZE):
        batch = service.new_batch_http_request(callback=record)
        for message_id in ids[start : start + BATCH_SIZE]:
            batch.add(
                messages.get(
                    userId="me", id=message_id, format="metadata", metadataHeaders=["From"]
                ),
                request_id=message_id,
            )
        batch.execute()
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
    slots = discover_browser_slots(tuple(config.email for config in ACCOUNT_CONFIGS))
    for config in ACCOUNT_CONFIGS:
        if slots[config.email.casefold()] == slot:
            return config
    configured = ", ".join(f"{email} at /u/{s}/" for email, s in slots.items())
    msg = f"no account that mail_review.py configures is at /u/{slot}/; configured: {configured}"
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
    frequent = [
        (sender, count) for sender, count in counts.most_common() if count >= args.min_messages
    ]
    if not frequent:
        print(f"No sender has {args.min_messages} or more messages.")
        return
    for sender, count in frequent:
        print(f"{count:5}  {sender}")
        url = gmail_search_url(slot, refined_query(query, sender))
        if not webbrowser.open_new(url):
            warn(f"no browser accepted {url}")
        time.sleep(TAB_DELAY_SECONDS)


if __name__ == "__main__":
    try:
        main()
    except (EOFError, KeyboardInterrupt):
        print("\nCancelled.")
    except RuntimeError as error:
        msg = f"mail-frequent-senders.py: {error}"
        raise SystemExit(msg) from error
