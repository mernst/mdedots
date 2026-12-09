"""Tests for mail-delete-closed-prs.py that do not access Gmail, GitHub, or OAuth credentials."""

# The fake Google API objects intentionally implement only their public test surface.
# ruff: file-ignore[undocumented-public-method, undocumented-public-init, docstring-missing-returns]

from __future__ import annotations

import contextlib
import io
import sys
import unittest
from pathlib import Path
from typing import ClassVar, NamedTuple
from unittest import mock

SCRIPT_DIRECTORY = Path(__file__).parent
if str(SCRIPT_DIRECTORY) not in sys.path:
    sys.path.insert(0, str(SCRIPT_DIRECTORY))

from script_loader import load_script  # ruff: ignore[module-import-not-at-top-of-file]

mdcp = load_script("mail-delete-closed-prs.py")

GITHUB, AZURE, CIRCLECI = mdcp.SOURCES
IssueRef = mdcp.IssueRef
BranchRef = mdcp.BranchRef
RefState = mdcp.RefState
Ref = mdcp.Ref
Disposition = mdcp.Disposition


def thread(subjects, senders=None, starred=False):
    """Return a thread summary whose messages have the given subjects."""
    if senders is None:
        senders = ("notifications@github.com",) * len(subjects)
    message_ids = tuple(f"m{index}" for index in range(len(subjects)))
    return mdcp.ThreadSummary("t1", message_ids, tuple(subjects), tuple(senders), starred)


def pr(number, state, head):
    """Return a pull request, as a dict like one parsed from GitHub's JSON for PR_FIELDS.

    The dict has the keys "number", "state", and "headRepository".  `head` is
    the GitHub slug "ORG/REPO" of the pull request's head repository.
    """
    return {"number": number, "state": state, "headRepository": {"nameWithOwner": head}}


def pull_request_connection(pull_requests, has_next_page):
    """Return a dict like one parsed from GitHub's JSON for a pullRequests field.

    The dict has the keys "nodes" and "pageInfo".
    """
    return {"nodes": list(pull_requests), "pageInfo": {"hasNextPage": has_next_page}}


def repository(
    pull_requests=(), parent=None, default_branch="master", has_next_page=False, is_fork=None
):
    """Return a repository, as a dict like one parsed from GitHub's JSON for a BranchRef.

    The dict has the keys "isFork", "defaultBranchRef", "pullRequests", and
    "parent".  By default, the repository is a fork if it has a parent.
    """
    return {
        "isFork": parent is not None if is_fork is None else is_fork,
        "defaultBranchRef": {"name": default_branch},
        "pullRequests": pull_request_connection(pull_requests, has_next_page),
        "parent": parent,
    }


def parent_repository(slug, pull_requests=(), has_next_page=False):
    """Return a parent repository, as a dict like one parsed from GitHub's JSON for a BranchRef.

    The dict has the keys "nameWithOwner" and "pullRequests".
    """
    return {
        "nameWithOwner": slug,
        "pullRequests": pull_request_connection(pull_requests, has_next_page),
    }


class SourceTest(unittest.TestCase):
    """Test the Gmail searches of the sources."""

    def test_query(self):
        self.assertEqual(GITHUB.query, "from:notifications@github.com")
        self.assertEqual(AZURE.query, "from:azuredevops@microsoft.com subject:Build")


class ModifyAccountTest(unittest.TestCase):
    """Test the derivation of the modify-scope token cache."""

    def test_modify_account(self):
        config = mdcp.AccountConfig(
            "user@example.com", Path("/p/googleusercontent-oauth-token-user-example-com.json")
        )
        self.assertEqual(
            mdcp.modify_account(config),
            mdcp.AccountConfig(
                "user@example.com",
                Path("/p/googleusercontent-oauth-token-gmail-modify-user-example-com.json"),
            ),
        )

    def test_unrecognized_cache_name(self):
        config = mdcp.AccountConfig("user@example.com", Path("/p/token-user.json"))
        with self.assertRaisesRegex(RuntimeError, "cannot derive a modify-scope cache"):
            mdcp.modify_account(config)


class ParseSubjectTest(unittest.TestCase):
    """Test the parsing of notification subjects."""

    def test_github_pull_request(self):
        self.assertEqual(
            mdcp.parse_github_subject("[codespecs/daikon] spinfo: match names (PR #926)"),
            IssueRef("codespecs/daikon", 926),
        )

    def test_github_issue_reply(self):
        self.assertEqual(
            mdcp.parse_github_subject("Re: [plume-lib/plume-util] A (nested) bug (Issue #12)"),
            IssueRef("plume-lib/plume-util", 12),
        )

    def test_github_old_format(self):
        self.assertEqual(
            mdcp.parse_github_subject("[randoop/randoop] Create API (#943)"),
            IssueRef("randoop/randoop", 943),
        )

    def test_github_other_notification(self):
        self.assertIsNone(mdcp.parse_github_subject("[codespecs/daikon] Run failed: CI - main"))
        self.assertIsNone(mdcp.parse_github_subject("[codespecs/daikon] Mention PR #926 here"))
        self.assertIsNone(
            mdcp.parse_github_subject("[md-reader/md-reader] Feedback (Discussion #51)")
        )
        self.assertIsNone(mdcp.parse_github_subject("[mernst/daikon] Run failed: CI - x (84af65d)"))

    def test_azure(self):
        self.assertEqual(
            mdcp.parse_azure_subject(
                "[Build failed] mernst.daikon - mernst/daikon:splitter-quant-calls"
                " - daikon - 5429bfbb"
            ),
            BranchRef("mernst/daikon", "splitter-quant-calls"),
        )
        self.assertEqual(
            mdcp.parse_azure_subject(
                "[Build succeeded] mernst.fjalar - mernst/fjalar:dependabot/x-1.2 - daikon - b79"
            ),
            BranchRef("mernst/fjalar", "dependabot/x-1.2"),
        )
        self.assertIsNone(mdcp.parse_azure_subject("Azure DevOps personal access token added"))

    def test_circleci(self):
        self.assertEqual(
            mdcp.parse_circleci_subject(
                "[CircleCI] Workflow failed: mernst / daikon on nonce-fixer-pairing"
            ),
            BranchRef("mernst/daikon", "nonce-fixer-pairing"),
        )
        self.assertIsNone(mdcp.parse_circleci_subject("Your AI software factory | Commit #19"))


class DefaultWindowTest(unittest.TestCase):
    """Test the default search window."""

    def test_no_terms(self):
        self.assertEqual(mdcp.with_default_window(""), "newer_than:31d")

    def test_terms_without_date(self):
        self.assertEqual(mdcp.with_default_window("in:inbox"), "in:inbox newer_than:31d")

    def test_terms_with_date(self):
        for query in (
            "newer_than:7d",
            "in:inbox older_than:1y",
            "after:2000/01/01",
            "-before:2026/01/01",
            "(NEWER:2026/10/01)",
        ):
            with self.subTest(query=query):
                self.assertEqual(mdcp.with_default_window(query), query)


class ThreadSummaryTest(unittest.TestCase):
    """Test the summarizing of Gmail threads."""

    def test_from_gmail_thread(self):
        gmail_thread = {
            "id": "abc",
            "messages": [
                {
                    "id": "m1",
                    "labelIds": ["INBOX"],
                    "payload": {
                        "headers": [
                            {"name": "Subject", "value": "[o/r] Title\r\n (PR #1)"},
                            {"name": "From", "value": "A Person <notifications@github.com>"},
                        ]
                    },
                },
                {
                    "id": "m2",
                    "labelIds": ["STARRED"],
                    "payload": {"headers": [{"name": "From", "value": "Me@Example.com"}]},
                },
            ],
        }
        self.assertEqual(
            mdcp.ThreadSummary.from_gmail_thread(gmail_thread),
            mdcp.ThreadSummary(
                "abc",
                ("m1", "m2"),
                ("[o/r] Title (PR #1)", ""),
                ("notifications@github.com", "me@example.com"),
                True,
            ),
        )


class ThreadVerdictTest(unittest.TestCase):
    """Test the decision whether to trash a thread."""

    REF = IssueRef("o/r", 1)
    OTHER_REF = IssueRef("o/r", 2)
    SUBJECT = "[o/r] Title (PR #1)"
    OTHER_SUBJECT = "[o/r] Other (PR #2)"
    CLOSED = RefState(True, "PR o/r#1 merged")
    OPEN = RefState(False, "PR o/r#2 open")

    def verdict(self, summary, states):
        return mdcp.thread_verdicts([mdcp.Candidate(GITHUB, summary)], lambda _refs: states)[
            0
        ].disposition

    def test_closed(self):
        self.assertIs(
            self.verdict(thread([self.SUBJECT]), {self.REF: self.CLOSED}), Disposition.TRASH
        )

    def test_open(self):
        self.assertIs(
            self.verdict(thread([self.SUBJECT]), {self.REF: self.OPEN}), Disposition.NOT_CLOSED
        )

    def test_every_ref_must_be_closed(self):
        summary = thread([self.SUBJECT, self.OTHER_SUBJECT])
        states = {self.REF: self.CLOSED, self.OTHER_REF: self.OPEN}
        self.assertIs(self.verdict(summary, states), Disposition.NOT_CLOSED)

    def test_unknown(self):
        unknown = RefState(None, "GitHub did not report o/r")
        self.assertIs(
            self.verdict(thread([self.SUBJECT]), {self.REF: unknown}), Disposition.UNKNOWN
        )
        self.assertIs(self.verdict(thread([self.SUBJECT]), {}), Disposition.UNKNOWN)

    def test_starred(self):
        summary = thread([self.SUBJECT], starred=True)
        self.assertIs(self.verdict(summary, {self.REF: self.CLOSED}), Disposition.STARRED)

    def test_other_sender(self):
        summary = thread(
            [self.SUBJECT, "Re: " + self.SUBJECT],
            senders=("notifications@github.com", "me@example.com"),
        )
        self.assertIs(self.verdict(summary, {self.REF: self.CLOSED}), Disposition.OTHER_SENDER)

    def test_kept_threads_are_not_looked_up(self):
        looked_up = []

        def lookup(refs):
            looked_up.extend(refs)
            return {self.REF: self.CLOSED, self.OTHER_REF: self.CLOSED}

        found = [
            mdcp.Candidate(GITHUB, thread([self.SUBJECT], starred=True)),
            mdcp.Candidate(GITHUB, thread([self.OTHER_SUBJECT])),
        ]
        verdicts = mdcp.thread_verdicts(found, lookup)
        self.assertEqual(
            [verdict.disposition for verdict in verdicts],
            [Disposition.STARRED, Disposition.TRASH],
        )
        self.assertEqual(looked_up, [self.OTHER_REF])

    def test_unparsed(self):
        summary = thread([self.SUBJECT, "[o/r] Run failed: CI - main"])
        self.assertIs(self.verdict(summary, {self.REF: self.CLOSED}), Disposition.UNPARSED)


class RefStateTest(unittest.TestCase):
    """Test the interpretation of GitHub's answers."""

    BRANCH = BranchRef("mernst/daikon", "my-branch")

    def test_issue_and_pull_request(self):
        ref = IssueRef("o/r", 5)

        def state(typename, value):
            return mdcp.ref_state(
                ref, {"issueOrPullRequest": {"__typename": typename, "state": value}}
            )

        self.assertEqual(state("PullRequest", "MERGED"), RefState(True, "PR o/r#5 merged"))
        self.assertEqual(state("PullRequest", "CLOSED"), RefState(True, "PR o/r#5 closed"))
        self.assertEqual(state("Issue", "CLOSED"), RefState(True, "issue o/r#5 closed"))
        self.assertFalse(state("Issue", "OPEN").closed)
        self.assertIsNone(mdcp.ref_state(ref, {"issueOrPullRequest": None}).closed)
        self.assertIsNone(mdcp.ref_state(ref, None).closed)

    def test_default_branch(self):
        ref = BranchRef("mernst/fjalar", "master")
        merged = repository([pr(1, "MERGED", "mernst/fjalar")])
        self.assertFalse(mdcp.ref_state(ref, merged).closed)

    def test_branch_without_pull_request(self):
        self.assertEqual(
            mdcp.ref_state(self.BRANCH, repository()),
            RefState(False, "no PR from mernst/daikon:my-branch"),
        )

    def test_branch_with_merged_pull_request_to_parent(self):
        parent = parent_repository("codespecs/daikon", [pr(918, "MERGED", "mernst/daikon")])
        self.assertEqual(
            mdcp.ref_state(self.BRANCH, repository(parent=parent)),
            RefState(True, "PR from mernst/daikon:my-branch: codespecs/daikon#918 merged"),
        )

    def test_branch_with_open_pull_request(self):
        parent = parent_repository(
            "codespecs/daikon",
            [pr(918, "CLOSED", "mernst/daikon"), pr(964, "OPEN", "mernst/daikon")],
        )
        self.assertFalse(mdcp.ref_state(self.BRANCH, repository(parent=parent)).closed)

    def test_other_owners_branch_is_ignored(self):
        # A pull request from a deleted fork has no head repository.
        from_deleted_fork = {"number": 901, "state": "MERGED", "headRepository": None}
        parent = parent_repository(
            "codespecs/daikon",
            [
                pr(900, "MERGED", "someone/daikon"),
                pr(902, "CLOSED", "mernst/daikon-old"),
                from_deleted_fork,
            ],
        )
        self.assertEqual(
            mdcp.ref_state(self.BRANCH, repository(parent=parent)),
            RefState(False, "no PR from mernst/daikon:my-branch"),
        )

    def test_same_repository_pull_request(self):
        ref = BranchRef("codespecs/daikon", "feature")
        self.assertTrue(
            mdcp.ref_state(ref, repository([pr(7, "CLOSED", "codespecs/daikon")])).closed
        )

    def test_too_many_pull_requests(self):
        parent = parent_repository(
            "codespecs/daikon", [pr(918, "MERGED", "mernst/daikon")], has_next_page=True
        )
        self.assertIsNone(mdcp.ref_state(self.BRANCH, repository(parent=parent)).closed)
        self.assertIsNone(mdcp.ref_state(self.BRANCH, repository(has_next_page=True)).closed)

    def test_unreported_pull_requests(self):
        parent = parent_repository("codespecs/daikon")
        parent["pullRequests"] = None
        self.assertIsNone(mdcp.ref_state(self.BRANCH, repository(parent=parent)).closed)
        partial = repository([pr(7, "CLOSED", "mernst/daikon")])
        partial["pullRequests"]["nodes"].append(None)
        self.assertIsNone(mdcp.ref_state(self.BRANCH, partial).closed)

    def test_unreported_parent(self):
        self.assertIsNone(mdcp.ref_state(self.BRANCH, repository(is_fork=True)).closed)

    def test_unknown_repository(self):
        self.assertIsNone(mdcp.ref_state(self.BRANCH, None).closed)


class RefStatesTest(unittest.TestCase):
    """Test the batching of GitHub queries."""

    def test_batches_and_aliases(self):
        refs = [IssueRef("o/r", number) for number in range(3)] + [IssueRef("o/r", 0)]
        queries = []

        def run_graphql(query):
            queries.append(query)
            count = query.count("issueOrPullRequest")
            return {
                f"r{index}": {"issueOrPullRequest": {"__typename": "Issue", "state": "CLOSED"}}
                for index in range(count)
            }

        with mock.patch.object(mdcp, "GITHUB_BATCH_SIZE", 2):
            states = mdcp.ref_states(refs, run_graphql)
        self.assertEqual(len(queries), 2)
        self.assertIn('r0: repository(owner: "o", name: "r")', queries[0])
        self.assertIn("issueOrPullRequest(number: 1)", queries[0])
        self.assertEqual(set(states), set(refs))
        self.assertTrue(all(state.closed for state in states.values()))

    def test_branch_query_escapes_names(self):
        field = mdcp.ref_query_field("r0", BranchRef("o/r", 'a"b'))
        self.assertIn(r'headRefName: "a\"b"', field)
        self.assertIn("parent { nameWithOwner pullRequests", field)
        self.assertIn("pageInfo { hasNextPage }", field)
        self.assertIn("isFork", field)

    def test_failed_query_makes_states_unknown(self):
        refs = [IssueRef("o/r", 1), IssueRef("o/r", 2)]

        def run_graphql(query):
            if "number: 1)" in query:
                raise mdcp.GraphQLError("timed out")
            return {"r0": {"issueOrPullRequest": {"__typename": "Issue", "state": "CLOSED"}}}

        with mock.patch.object(mdcp, "GITHUB_BATCH_SIZE", 1):
            states = mdcp.ref_states(refs, run_graphql)
        self.assertEqual(states[refs[0]], RefState(None, "GitHub query failed: timed out"))
        self.assertTrue(states[refs[1]].closed)


class FakeBatch:
    """A fake Gmail batch request whose requests succeed or fail as the test specifies."""

    def __init__(self, callback, outcomes, batch_errors):
        self.callback = callback
        self.outcomes = outcomes
        self.batch_errors = batch_errors
        self.request_ids = []

    def add(self, _request, request_id):
        self.request_ids.append(request_id)

    def execute(self):
        if self.batch_errors:
            raise self.batch_errors.pop(0)
        for request_id in self.request_ids:
            outcome = self.outcomes[request_id].pop(0)
            if isinstance(outcome, Exception):
                self.callback(request_id, None, outcome)
            else:
                self.callback(request_id, outcome, None)


class FakeBatchService:
    """A fake Gmail service that creates FakeBatch requests.

    `batch_errors` holds exceptions that the next batches raise as a whole.
    """

    def __init__(self, outcomes, batch_errors=()):
        self.outcomes = outcomes
        self.batch_errors = list(batch_errors)
        self.batches = []

    def new_batch_http_request(self, callback):
        batch = FakeBatch(callback, self.outcomes, self.batch_errors)
        self.batches.append(batch.request_ids)
        return batch


def http_error(status, message="error"):
    """Return an exception shaped like googleapiclient.errors.HttpError."""
    return type(
        "FakeHttpError", (Exception,), {"resp": type("Response", (), {"status": status})()}
    )(message)


class BatchExecuteTest(unittest.TestCase):
    """Test the retrying and pacing of Gmail batch requests."""

    UNITS = 10

    def requests(self, outcomes):
        return {request_id: lambda: None for request_id in outcomes}

    def execute(self, service, outcomes, sleeps):
        return mdcp.batch_execute(service, self.requests(outcomes), self.UNITS, sleeps.append)

    def test_transient_failure_is_retried(self):
        outcomes = {"a": [http_error(429), "A"], "b": ["B"]}
        sleeps = []
        result = self.execute(FakeBatchService(outcomes), outcomes, sleeps)
        self.assertEqual(result, mdcp.BatchResult({"a": "A", "b": "B"}, {}))
        self.assertEqual(sleeps, [1])

    def test_permanent_failure_is_reported(self):
        not_found = http_error(404, "not found")
        outcomes = {"a": [not_found], "b": [http_error(503), "B"]}
        result = self.execute(FakeBatchService(outcomes), outcomes, [])
        self.assertEqual(result, mdcp.BatchResult({"b": "B"}, {"a": not_found}))

    def test_repeated_transient_failure_is_reported(self):
        unavailable = http_error(503)
        outcomes = {"a": [unavailable] * (mdcp.GMAIL_RETRIES + 1), "b": ["B"]}
        sleeps = []
        result = self.execute(FakeBatchService(outcomes), outcomes, sleeps)
        self.assertEqual(result, mdcp.BatchResult({"b": "B"}, {"a": unavailable}))
        self.assertEqual(sleeps, [2**attempt for attempt in range(mdcp.GMAIL_RETRIES)])

    def test_failure_of_whole_batch_is_retried(self):
        outcomes = {"a": ["A"], "b": ["B"]}
        service = FakeBatchService(outcomes, [TimeoutError("timed out")])
        result = self.execute(service, outcomes, [])
        self.assertEqual(result, mdcp.BatchResult({"a": "A", "b": "B"}, {}))

    def test_batches_are_paced(self):
        outcomes = {str(index): ["R"] for index in range(mdcp.GMAIL_BATCH_SIZE * 2 + 1)}
        sleeps = []
        service = FakeBatchService(outcomes)
        result = self.execute(service, outcomes, sleeps)
        self.assertEqual(len(result.responses), len(outcomes))
        self.assertEqual(
            [len(request_ids) for request_ids in service.batches],
            [mdcp.GMAIL_BATCH_SIZE, mdcp.GMAIL_BATCH_SIZE, 1],
        )
        interval = mdcp.GMAIL_BATCH_SIZE * self.UNITS / mdcp.GMAIL_QUOTA_UNITS_PER_SECOND
        self.assertEqual(sleeps, [interval, interval])


class FakeGmailRequest:
    """A fake Gmail API request, which returns the result of `function` when executed."""

    def __init__(self, function):
        self.function = function

    def execute(self, num_retries=0):
        del num_retries
        return self.function()


class FakeGmailBatch:
    """A fake Gmail batch request, which executes its requests one at a time."""

    def __init__(self, callback):
        self.callback = callback
        self.requests = []

    def add(self, request, request_id):
        self.requests.append((request_id, request))

    def execute(self):
        for request_id, request in self.requests:
            try:
                response = request.execute()
            except Exception as error:  # ruff: ignore[blind-except]
                self.callback(request_id, None, error)
            else:
                self.callback(request_id, response, None)


class FakeGmail:
    """A fake Gmail service that holds threads and records the messages that it trashes.

    The service implements the users(), users().threads(), and users().messages()
    resources itself.  Its constructor's arguments are:

    * `searches`: a map from a Gmail query to the pages of thread ids that
      threads.list returns for it; a query that is absent matches no thread
    * `threads`: a map from a thread id to the thread, as a dict like one parsed
      from the Gmail API's JSON, with keys "id" and "messages"
    * `errors`: a map from a thread id or message id to the exception that a
      threads.get or messages.trash request for it raises
    """

    def __init__(self, searches, threads, errors=None):
        self.searches = searches
        self.thread_data = threads
        self.errors = {} if errors is None else errors
        self.list_arguments = []
        self.trashed = []

    def users(self):
        return self

    def threads(self):
        return self

    def messages(self):
        return self

    def new_batch_http_request(self, callback):
        return FakeGmailBatch(callback)

    def list(self, **arguments):
        self.list_arguments.append(arguments)
        pages = self.searches.get(arguments["q"], [[]])
        index = int(arguments["pageToken"] or 0)
        response = {}
        if pages[index]:
            response["threads"] = [{"id": thread_id} for thread_id in pages[index]]
        if index + 1 < len(pages):
            response["nextPageToken"] = str(index + 1)
        return FakeGmailRequest(lambda: response)

    def get(self, **arguments):
        thread_id = arguments["id"]

        def run():
            if thread_id in self.errors:
                raise self.errors[thread_id]
            return self.thread_data[thread_id]

        return FakeGmailRequest(run)

    def trash(self, **arguments):
        message_id = arguments["id"]

        def run():
            if message_id in self.errors:
                raise self.errors[message_id]
            self.trashed.append(message_id)
            return {"id": message_id}

        return FakeGmailRequest(run)


def gmail_thread(thread_id, subject, message_ids, sender="notifications@github.com"):
    """Return a thread, as a dict like one parsed from the Gmail API's JSON for threads.get.

    The dict has the keys "id" and "messages".  Every message of the thread has
    subject `subject` and sender `sender`.
    """
    headers = [{"name": "Subject", "value": subject}, {"name": "From", "value": sender}]
    return {
        "id": thread_id,
        "messages": [
            {"id": message_id, "labelIds": ["INBOX"], "payload": {"headers": headers}}
            for message_id in message_ids
        ],
    }


class ThreadIdsTest(unittest.TestCase):
    """Test the listing of the threads that a Gmail search finds."""

    def test_every_page_is_read(self):
        service = FakeGmail({"q": [["t1", "t2"], ["t3"], ["t4"]]}, {})
        self.assertEqual(mdcp.thread_ids(service, "q"), ["t1", "t2", "t3", "t4"])
        self.assertEqual(
            [arguments["pageToken"] for arguments in service.list_arguments], [None, "1", "2"]
        )

    def test_no_match(self):
        self.assertEqual(mdcp.thread_ids(FakeGmail({}, {}), "q"), [])

    def test_failed_search(self):
        class FailingGmail(FakeGmail):
            def list(self, **_arguments):
                return FakeGmailRequest(mock.Mock(side_effect=http_error(400, "bad query")))

        with self.assertRaisesRegex(RuntimeError, "Gmail search failed: q: bad query"):
            mdcp.thread_ids(FailingGmail({}, {}), "q")


class TrashMessagesTest(unittest.TestCase):
    """Test the moving of messages to the trash."""

    def test_failures_are_returned(self):
        not_found = http_error(404, "not found")
        service = FakeGmail({}, {}, {"m2": not_found})
        self.assertEqual(mdcp.trash_messages(service, ["m1", "m2", "m3"]), {"m2": not_found})
        self.assertEqual(service.trashed, ["m1", "m3"])


class CandidatesTest(unittest.TestCase):
    """Test the collection of the threads that the sources' searches find."""

    def test_thread_found_by_two_sources_belongs_to_the_first(self):
        azure_subject = "[Build failed] mernst.daikon - mernst/daikon:b - daikon - 5429bfbb"
        service = FakeGmail(
            {
                f"{GITHUB.query} in:inbox": [["t1", "t2"]],
                f"{AZURE.query} in:inbox": [["t2", "t3"]],
            },
            {
                "t1": gmail_thread("t1", "[o/r] One (PR #1)", ["m1"]),
                "t2": gmail_thread("t2", "[o/r] Two (PR #2)", ["m2"]),
                "t3": gmail_thread("t3", azure_subject, ["m3"], "azuredevops@microsoft.com"),
            },
        )
        with contextlib.redirect_stdout(io.StringIO()) as stdout:
            search = mdcp.candidates(service, "in:inbox")
        self.assertEqual(
            [(candidate.source, candidate.thread.thread_id) for candidate in search.candidates],
            [(GITHUB, "t1"), (GITHUB, "t2"), (AZURE, "t3")],
        )
        self.assertEqual(search.failures, {})
        self.assertEqual(
            stdout.getvalue(), "GitHub: 2 threads\nAzure DevOps: 1 threads\nCircleCI: 0 threads\n"
        )

    def test_failed_fetch_is_reported(self):
        not_found = http_error(404, "not found")
        service = FakeGmail(
            {GITHUB.query: [["t1", "t2"]]},
            {"t1": gmail_thread("t1", "[o/r] One (PR #1)", ["m1"])},
            {"t2": not_found},
        )
        with contextlib.redirect_stdout(io.StringIO()):
            search = mdcp.candidates(service, "")
        self.assertEqual([candidate.thread.thread_id for candidate in search.candidates], ["t1"])
        self.assertEqual(search.failures, {"t2": not_found})


class MainResult(NamedTuple):
    """The outcome of a call to main()."""

    status: int
    """main()'s exit status."""
    stdout: str
    """What main() printed to standard output."""
    stderr: str
    """What main() printed to standard error."""


class MainTest(unittest.TestCase):
    """Test the whole script, with fake Gmail and GitHub services."""

    CLOSED = RefState(True, "closed")
    OPEN = RefState(False, "open")
    AZURE_SUBJECT = "[Build failed] mernst.daikon - mernst/daikon:gone - daikon - 5429bfbb"
    # The GitHub search finds t1, t2, and t3, and the Azure DevOps search finds
    # t3 again and t4.  t2 is about an open pull request, and every other thread
    # is about a closed one.
    STATES: ClassVar[dict[Ref, RefState]] = {
        IssueRef("o/r", 1): CLOSED,
        IssueRef("o/r", 2): OPEN,
        IssueRef("o/r", 3): CLOSED,
        BranchRef("mernst/daikon", "gone"): CLOSED,
    }

    def service(self, errors=None):
        """Return a fake Gmail service whose searches find the threads that STATES describes."""
        window = mdcp.DEFAULT_WINDOW
        return FakeGmail(
            {
                f"{GITHUB.query} {window}": [["t1", "t2"], ["t3"]],
                f"{AZURE.query} {window}": [["t3", "t4"]],
            },
            {
                "t1": gmail_thread("t1", "[o/r] One (PR #1)", ["m1a", "m1b"]),
                "t2": gmail_thread("t2", "[o/r] Two (PR #2)", ["m2"]),
                "t3": gmail_thread("t3", "[o/r] Three (PR #3)", ["m3"]),
                "t4": gmail_thread("t4", self.AZURE_SUBJECT, ["m4"], "azuredevops@microsoft.com"),
            },
            errors,
        )

    def ref_states(self, refs):
        """Return the state of each of the given refs, as STATES gives it."""
        return {ref: self.STATES[ref] for ref in refs}

    def run_main(self, service, *arguments):
        """Return the outcome of main() on `arguments`, with Gmail service `service`.

        Args:
            service: a fake Gmail service
            arguments: the command line, without the program name

        Returns:
            main()'s exit status and what main() printed to standard output and to
            standard error.
        """
        with (
            mock.patch.object(sys, "argv", ["mail-delete-closed-prs.py", *arguments]),
            mock.patch.object(mdcp, "gmail_service", return_value=service) as gmail_service,
            mock.patch.object(mdcp, "ref_states", self.ref_states),
            contextlib.redirect_stdout(io.StringIO()) as stdout,
            contextlib.redirect_stderr(io.StringIO()) as stderr,
        ):
            status = mdcp.main()
        self.assertEqual(gmail_service.call_args.args[2], mdcp.GMAIL_MODIFY_SCOPE)
        return MainResult(status, stdout.getvalue(), stderr.getvalue())

    def test_without_delete_trashes_nothing(self):
        service = self.service()
        result = self.run_main(service)
        self.assertEqual(result.status, 0)
        self.assertEqual(service.trashed, [])
        self.assertIn("Kept 1 threads: 1 not closed.", result.stdout)
        self.assertIn("Would trash 3 threads; pass --delete to trash them.", result.stdout)

    def test_delete_trashes_messages_of_closed_threads(self):
        service = self.service()
        result = self.run_main(service, "--delete")
        self.assertEqual(result.status, 0)
        self.assertEqual(service.trashed, ["m1a", "m1b", "m3", "m4"])
        self.assertIn("Trashed 3 threads.", result.stdout)

    def test_failed_trash_fails(self):
        service = self.service({"m1b": http_error(404, "not found")})
        result = self.run_main(service, "--delete")
        self.assertEqual(result.status, 1)
        self.assertEqual(service.trashed, ["m1a", "m3", "m4"])
        self.assertIn("Trashed 2 threads.", result.stdout)
        self.assertIn("cannot trash message m1b: not found", result.stderr)

    def test_failed_fetch_fails_but_trashes_the_rest(self):
        service = self.service({"t3": http_error(404, "not found")})
        result = self.run_main(service, "--delete")
        self.assertEqual(result.status, 1)
        self.assertEqual(service.trashed, ["m1a", "m1b", "m4"])
        self.assertIn("Trashed 2 threads.", result.stdout)
        self.assertIn("cannot fetch thread t3: not found", result.stderr)

    def test_query_restricts_every_search(self):
        service = FakeGmail({}, {})
        result = self.run_main(service, "--query", "in:inbox")
        self.assertEqual(result.status, 0)
        self.assertEqual(
            [arguments["q"] for arguments in service.list_arguments],
            [f"{source.query} in:inbox {mdcp.DEFAULT_WINDOW}" for source in mdcp.SOURCES],
        )
        self.assertIn("No threads to trash.", result.stdout)


if __name__ == "__main__":
    unittest.main()
