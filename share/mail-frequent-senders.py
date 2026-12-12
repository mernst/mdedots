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
script opens a new browser tab that shows the search refined to that sender,
as in "(category:updates label:inbox) from:news@example.com".  It opens the
tabs in decreasing order of message count, and it opens at most M tabs
(default 20), for the M most frequent senders.

See mail_review.py, in this directory, for the account configuration and the
authorization requirements.  The account in the URL (the "2" in "/u/2/") must
be one of the accounts that mail_review.py configures.
"""

from __future__ import annotations

import argparse
import re
from typing import Any
from urllib.parse import unquote_plus

from mail_review import (
    ACCOUNT_CONFIGS,
    discover_browser_slots,
    gmail_service,
    open_frequent_senders,
)

# Matches a Gmail search URL, such as
# "https://mail.google.com/mail/u/2/#search/category%3Aupdates+label%3Ainbox".
# Group "slot" is the browser slot, such as "2", and group "query" is the
# encoded query.  When a message is open, Gmail appends "/" and the message's
# id to the URL; the query group excludes that suffix.  The query group cannot
# contain a "/", because Gmail encodes each "/" in a query as "%2F".  The URL
# can have a query string before the fragment, as in "/mail/u/0/?ogbl#search/".
GMAIL_SEARCH_URL_RE = re.compile(
    r"https://mail\.google\.com/mail/u/(?P<slot>\d+)/(?:\?[^#]*)?#search/(?P<query>[^/]+)(?:/.*)?"
)

# Matches a Gmail query term that searches the spam or trash folder, such as
# "in:spam".  The Gmail API ignores those folders unless a request includes them.
SPAM_TRASH_TERM_RE = re.compile(r"\bin:(?:spam|trash|anywhere)\b", re.IGNORECASE)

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

    opened = open_frequent_senders(
        service,
        slot,
        query,
        include_spam_trash=SPAM_TRASH_TERM_RE.search(query) is not None,
        min_messages=args.min_messages,
        max_tabs=args.max_senders,
    )
    if not opened:
        print(f"No sender has {args.min_messages} or more messages that match: {query}")


if __name__ == "__main__":
    try:
        main()
    except (EOFError, KeyboardInterrupt):
        print("\nCancelled.")
    except RuntimeError as error:
        msg = f"mail-frequent-senders.py: {error}"
        raise SystemExit(msg) from error
