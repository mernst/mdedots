"""Tests for some of the shell functions of fix-ci.

fix-ci cannot be sourced, because it acts on a pull request when it runs.  Therefore, each test
runs only the definitions of the functions under test, which it extracts from the text of fix-ci.
"""

import json
import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path
from typing import NamedTuple

FIX_CI = Path(__file__).parent / "fix-ci"

FUNCTION_NAMES = ("script_exports", "script_gradle_properties", "step_exports")
"""The names of step_exports and of each function of fix-ci that it calls."""

GH_STUB = """
gh() {
  local json
  case "$1 $2" in
    "pr view") json=$PR ;;
    "pr list") json=$PRS ;;
    "api graphql")
      if [ -z "$VIEWER_RESPONSE" ]; then echo '{"message": "Bad credentials"}'; return 1; fi
      json=$VIEWER_RESPONSE ;;
  esac
  while [ "$1" != --jq ]; do shift; done
  jq -r "$2" <<< "$json"
}
"""
"""A shell function that replaces the program `gh`.

It applies the `--jq` filter to the JSON that an environment variable holds.
"""


def function_definition(name: str) -> str:
    """Return the definition of a shell function in fix-ci.

    Args:
        name: the name of a function whose definition starts with a line "NAME() {" and ends with
            the next line "}"

    Returns:
        the text of the definition
    """
    pattern = rf"^{re.escape(name)}\(\) \{{\n.*?^\}}\n"
    match = re.search(pattern, FIX_CI.read_text(encoding="utf-8"), re.DOTALL | re.MULTILINE)
    if match is None:
        message = f"fix-ci does not define {name}"
        raise AssertionError(message)
    return match.group()


def variable_definition(name: str) -> str:
    """Return the assignment that sets a shell variable in fix-ci.

    Args:
        name: the name of a variable that a line "NAME='VALUE'" sets

    Returns:
        the text of the line
    """
    pattern = rf"^{re.escape(name)}='.*'$"
    match = re.search(pattern, FIX_CI.read_text(encoding="utf-8"), re.MULTILINE)
    if match is None:
        message = f"fix-ci does not set {name}"
        raise AssertionError(message)
    return match.group()


def pull_request(number: int, owner: str | None, branch: str = "b") -> dict:
    """Return a pull request, as a dict in the format of `gh pr view --json`.

    The id of the owner of its base repository is "org".

    Args:
        number: the pull request's number
        owner: the id of the owner of the head repository, or None if that repository was deleted
        branch: the name of the head branch

    Returns:
        the pull request, with keys such as "number" and "headRefOid"
    """
    return {
        "number": number,
        "headRefOid": f"oid{number}",
        "headRefName": branch,
        "baseRefName": "main",
        "headRepository": None if owner is None else {"id": f"{owner}/repository"},
        "headRepositoryOwner": None if owner is None else {"id": owner},
        "isCrossRepository": owner != "org",
    }


class OtherOpenPrsTest(unittest.TestCase):
    """Tests of other_open_prs."""

    def trusted(self, pr: dict, others: list[dict], viewer: str | None) -> dict[int, bool]:
        """Return whether other_open_prs trusts each pull request that it prints.

        Args:
            pr: the pull request of the current branch
            others: the other open pull requests
            viewer: the id of the logged-in user, or None if it cannot be read

        Returns:
            a dict from the number of each pull request to True if its head branch is trusted
        """
        response = "" if viewer is None else json.dumps({"data": {"viewer": {"id": viewer}}})
        environment = {
            "PR": json.dumps(pr),
            "PRS": json.dumps([pr, *others]),
            "VIEWER_RESPONSE": response,
        }
        result = subprocess.run(
            ["bash", "-c", GH_STUB + function_definition("other_open_prs") + "other_open_prs"],
            capture_output=True,
            check=True,
            env={**os.environ, "pr_base_url": "https://github.com/org/repository", **environment},
            text=True,
            timeout=30,
        )
        self.assertEqual(result.stderr, "")
        lines = [line.split(" ") for line in result.stdout.splitlines()]
        for number, oid, _, base in lines:
            self.assertEqual(oid, f"oid{number}")
            self.assertEqual(base, "main")
        return {int(number): trusted == "true" for number, _, trusted, _ in lines}

    def test_branch_in_base_repository(self):
        """For a branch in the base repository, the logged-in user's own fork is trusted."""
        others = [
            pull_request(2, "org", "c"),
            pull_request(3, "me"),
            pull_request(4, "stranger"),
            pull_request(5, None),
        ]
        self.assertEqual(
            self.trusted(pull_request(1, "org"), others, "me"),
            {2: True, 3: True, 4: False, 5: False},
        )

    def test_branch_in_fork(self):
        """For a branch in a fork, every repository of the fork's owner is trusted."""
        others = [pull_request(2, "org"), pull_request(3, "friend", "c"), pull_request(4, "me")]
        self.assertEqual(
            self.trusted(pull_request(1, "friend"), others, "me"), {2: True, 3: True, 4: True}
        )

    def test_unknown_viewer(self):
        """If the logged-in user cannot be read, only the other two kinds are trusted."""
        others = [pull_request(2, "org", "c"), pull_request(3, "me"), pull_request(4, None)]
        self.assertEqual(
            self.trusted(pull_request(1, "org"), others, None), {2: True, 3: False, 4: False}
        )


class ReadablePrsContextTest(unittest.TestCase):
    """Tests of set_readable_prs_context."""

    def readable_prs_context(self, prs: str | None) -> str:
        """Return the value to which set_readable_prs_context sets readable_prs_context.

        Args:
            prs: what other_open_prs prints, or None if it fails

        Returns:
            the text for Claude Code
        """
        stub = "return 1" if prs is None else 'printf "%s" "$PRS"'
        script = (
            "set_pr_base() { pr_base_url=https://github.com/org/repository; }\n"
            f"other_open_prs() {{ {stub}; }}\n"
            f"{function_definition('set_readable_prs_context')}"
            'set_readable_prs_context\nprintf "%s" "$readable_prs_context"'
        )
        result = subprocess.run(
            ["bash", "-c", script],
            capture_output=True,
            check=True,
            env={**os.environ, "PRS": prs or ""},
            text=True,
            timeout=30,
        )
        self.assertEqual(result.stderr, "")
        return result.stdout

    def test_trusted(self):
        """The text names each pull request whose branch is trusted, and no other."""
        context = self.readable_prs_context("2 aaa true main\n3 bbb false main\n4 ccc true main\n")
        self.assertIn("read only these:  #2, #4.", context)
        self.assertNotIn("#3", context)

    def test_none_trusted(self):
        """If no branch is trusted, or there is no pull request, the text permits none."""
        for prs in ("3 bbb false main\n", ""):
            with self.subTest(prs=prs):
                context = self.readable_prs_context(prs)
                self.assertIn("read no other pull request", context)
                self.assertNotIn("#", context)

    def test_unreadable(self):
        """If the pull requests cannot be read, the text permits none."""
        self.assertIn("read no other pull request", self.readable_prs_context(None))

    def test_prompt(self):
        """The prompt contains the text, after the text about other pull requests."""
        self.assertIn(
            "${other_prs_context}${readable_prs_context}\n", FIX_CI.read_text(encoding="utf-8")
        )


class StepExportsTest(unittest.TestCase):
    """Tests of step_exports."""

    @classmethod
    def setUpClass(cls):
        """Extract the functions under test."""
        cls.functions = "".join(function_definition(name) for name in FUNCTION_NAMES)

    def step_exports(self, step: str, files: dict[str, str] | None = None) -> list[str]:
        """Return the lines that step_exports prints for a CI step.

        Args:
            step: the script of a CI step, such as "./ci/test.sh part1"
            files: the contents of each script of the repository, indexed by the script's path
                relative to the top-level directory, such as "ci/test.sh"

        Returns:
            the assignments that step_exports prints, such as ["ORG_GRADLE_PROJECT_a=1"]
        """
        with tempfile.TemporaryDirectory() as directory:
            toplevel = Path(directory) / "repository"
            toplevel.mkdir()
            for path, contents in (files or {}).items():
                file = toplevel / path
                file.parent.mkdir(parents=True, exist_ok=True)
                file.write_text(contents + "\n", encoding="utf-8")
            step_file = Path(directory) / "step"
            step_file.write_text(step + "\n", encoding="utf-8")
            result = subprocess.run(
                [
                    "bash",
                    "-c",
                    self.functions + 'step_exports "$1" "$2"',
                    "bash",
                    step_file,
                    toplevel,
                ],
                capture_output=True,
                check=False,
                text=True,
                timeout=30,
            )
        self.assertEqual(result.stderr, "")
        return result.stdout.splitlines()

    def test_step_script(self):
        """step_exports prints each variable that the step's script exports, whatever its name."""
        self.assertEqual(
            self.step_exports("export ORG_GRADLE_PROJECT_a=1 && export B=2; ./gradlew test"),
            ["ORG_GRADLE_PROJECT_a=1", "B=2"],
        )

    def test_omitted_exports(self):
        """step_exports omits an `export` in a comment or with a value special to the shell."""
        for step in ("# export A=1", "./gradlew test # export A=1", 'export A="$B"', "export A=$B"):
            with self.subTest(step=step):
                self.assertEqual(self.step_exports(step), [])

    def test_repository_script(self):
        """step_exports prints only Gradle properties from a script that the step names."""
        files = {"ci/a.sh": "export JAVA21_HOME=/jdk21\nexport ORG_GRADLE_PROJECT_a=1"}
        for step in ("./ci/a.sh part1", "ci/a.sh", "bash ci/a.sh", "true && ./ci/a.sh"):
            with self.subTest(step=step):
                self.assertEqual(self.step_exports(step, files), ["ORG_GRADLE_PROJECT_a=1"])

    def test_ignored_repository_script(self):
        """step_exports ignores a script that the step names in an unsupported way."""
        export = "export ORG_GRADLE_PROJECT_a=1"
        files = {"ci/a.sh": export, "ci/a": export}
        for step in (
            'bash "$PWD/ci/a.sh"',
            "cd ci && ./a.sh",
            "./ci/a",
            "# ./ci/a.sh",
            "./ci/missing.sh",
        ):
            with self.subTest(step=step):
                self.assertEqual(self.step_exports(step, files), [])

    def test_sourced_script(self):
        """step_exports reads a script that a repository script sources."""
        for command in (
            'source "$SCRIPT_DIR"/env.sh',
            'source "$SCRIPT_DIR/env.sh"',
            'source "${SCRIPT_DIR}"/env.sh arg',
            '. "$(dirname "$0")/env.sh"',
            "source env.sh",
            "[ -f x ] && source ./env.sh",
            'if true; then source "$SCRIPT_DIR"/env.sh; fi',
        ):
            with self.subTest(command=command):
                files = {"ci/a.sh": command, "ci/env.sh": "export ORG_GRADLE_PROJECT_a=1"}
                self.assertEqual(self.step_exports("./ci/a.sh", files), ["ORG_GRADLE_PROJECT_a=1"])

    def test_sourced_script_in_other_directory(self):
        """step_exports uses the directory in the path of a sourced script."""
        files = {
            "ci/a.sh": 'source "$SCRIPT_DIR/../lib/env.sh"',
            "ci/env.sh": "export ORG_GRADLE_PROJECT_wrong=1",
            "lib/env.sh": "export ORG_GRADLE_PROJECT_right=1",
        }
        self.assertEqual(self.step_exports("./ci/a.sh", files), ["ORG_GRADLE_PROJECT_right=1"])

    def test_script_that_is_run(self):
        """step_exports reads a script that a repository script runs, and what that one sources."""
        for command in (
            'exec "$SCRIPT_DIR"/b.sh part1',
            '"${SCRIPT_DIR}"/b.sh',
            'true && bash "$(dirname "$0")/b.sh"',
            'exec sh "$SCRIPT_DIR/b.sh"',
        ):
            with self.subTest(command=command):
                files = {
                    "ci/a.sh": command,
                    "ci/b.sh": 'source "$SCRIPT_DIR"/env.sh',
                    "ci/env.sh": "export ORG_GRADLE_PROJECT_a=1",
                }
                self.assertEqual(self.step_exports("./ci/a.sh", files), ["ORG_GRADLE_PROJECT_a=1"])

    def test_script_that_is_not_run(self):
        """step_exports ignores a script that a repository script only mentions."""
        for command in ('cat "$SCRIPT_DIR"/b.sh', '# source "$SCRIPT_DIR"/b.sh'):
            with self.subTest(command=command):
                files = {"ci/a.sh": command, "ci/b.sh": "export ORG_GRADLE_PROJECT_a=1"}
                self.assertEqual(self.step_exports("./ci/a.sh", files), [])

    def test_cycle(self):
        """step_exports reads each script once, even if two scripts source each other."""
        files = {
            "ci/a.sh": 'source "$SCRIPT_DIR"/b.sh\nexport ORG_GRADLE_PROJECT_a=1',
            "ci/b.sh": 'source "$SCRIPT_DIR"/a.sh\nexport ORG_GRADLE_PROJECT_b=2',
        }
        self.assertEqual(
            self.step_exports("./ci/a.sh", files),
            ["ORG_GRADLE_PROJECT_b=2", "ORG_GRADLE_PROJECT_a=1"],
        )

    def test_step_script_takes_precedence(self):
        """step_exports prefers the step's script to a repository script."""
        files = {"ci/a.sh": "export ORG_GRADLE_PROJECT_v=8"}
        self.assertEqual(
            self.step_exports("export ORG_GRADLE_PROJECT_v=25 && ./ci/a.sh", files),
            ["ORG_GRADLE_PROJECT_v=25"],
        )

    def test_last_export_takes_precedence(self):
        """step_exports prefers the last value if one script exports a variable repeatedly."""
        self.assertEqual(self.step_exports("export V=8\nexport V=25"), ["V=25"])

    def test_sourcing_script_takes_precedence(self):
        """step_exports prefers a repository script to a script that it sources."""
        files = {
            "ci/a.sh": 'export ORG_GRADLE_PROJECT_v=25\nsource "$SCRIPT_DIR"/env.sh',
            "ci/env.sh": "export ORG_GRADLE_PROJECT_v=8",
        }
        self.assertEqual(self.step_exports("./ci/a.sh", files), ["ORG_GRADLE_PROJECT_v=25"])

    def test_conditional_export(self):
        """step_exports prints an `export` in an `if` statement, even if CI does not execute it."""
        files = {
            "ci/a.sh": 'if [ "$1" = part2 ]; then export ORG_GRADLE_PROJECT_a=1; fi',
        }
        self.assertEqual(self.step_exports("./ci/a.sh part1", files), ["ORG_GRADLE_PROJECT_a=1"])


class SameJobsElsewhereTest(unittest.TestCase):
    """Tests of same_jobs_elsewhere."""

    def same_jobs_elsewhere(self, jobs: list[str], checks: list[dict[str, str]]) -> str:
        """Return the text that same_jobs_elsewhere prints for a pull request.

        Args:
            jobs: the names of the jobs to look for, such as ["junit_jdk25"]
            checks: the checks of the pull request, each a dict in the form of an element of the
                "statusCheckRollup" list that `gh pr view --json statusCheckRollup` prints

        Returns:
            the text that same_jobs_elsewhere prints, such as "; there, junit_jdk25 failed"
        """
        # This shell function replaces the `gh` program.
        gh = "gh() { printf '%s' \"$rollup\"; }\n"
        result = subprocess.run(
            [
                "bash",
                "-c",
                gh
                + function_definition("same_jobs_elsewhere")
                + 'pr_base_url=unused; rollup=$1; same_jobs_elsewhere 1 "$2"',
                "bash",
                json.dumps({"statusCheckRollup": checks}),
                "\n".join(jobs),
            ],
            capture_output=True,
            check=False,
            text=True,
            timeout=30,
        )
        self.assertEqual(result.stderr, "")
        return result.stdout.rstrip("\n")

    def test_failures(self):
        """Each failed job is reported, whichever CI service ran the job."""
        checks = [
            {"name": "build", "workflowName": "CI", "conclusion": "FAILURE"},
            {"context": "ci/circleci: lint", "state": "ERROR"},
            {
                "name": "randoop.randoop (systemTest)",
                "conclusion": "TIMED_OUT",
                "detailsUrl": "https://dev.azure.com/randoop/randoop/_build/results?buildId=1",
            },
        ]
        self.assertEqual(
            self.same_jobs_elsewhere(["build", "lint", "systemTest"], checks),
            "; there, build failed and lint failed and systemTest failed",
        )

    def test_superseded_failure(self):
        """A failed run of a check is not reported if a later run of the check passed."""
        checks = [
            {
                "name": "build",
                "workflowName": "CI",
                "startedAt": "2026-01-01T00:00:00Z",
                "conclusion": "FAILURE",
            },
            {
                "name": "build",
                "workflowName": "CI",
                "startedAt": "2026-01-01T00:00:01Z",
                "conclusion": "SUCCESS",
            },
        ]
        self.assertEqual(self.same_jobs_elsewhere(["build"], checks), "")

    def test_success_of_same_named_check(self):
        """A job is not reported as passed, because the check might be of another CI service."""
        checks = [
            {"name": "junit", "workflowName": "CI", "conclusion": "SUCCESS"},
            {"name": "build", "conclusion": "FAILURE"},
        ]
        self.assertEqual(self.same_jobs_elsewhere(["junit"], checks), "")

    def test_circleci_workflow(self):
        """The check of a whole CircleCI workflow is not mistaken for a job with its name."""
        checks = [
            {
                "name": "build",
                "conclusion": "FAILURE",
                "detailsUrl": "https://app.circleci.com/workflow/00000000-0000-0000-0000-000000000000",
            },
        ]
        self.assertEqual(self.same_jobs_elsewhere(["build"], checks), "")

    def test_cancelled(self):
        """A cancelled job is not reported, even if another check with its name passed."""
        checks = [
            {"name": "build", "workflowName": "CI", "conclusion": "CANCELLED"},
            {"name": "build", "workflowName": "Other", "conclusion": "SUCCESS"},
        ]
        self.assertEqual(self.same_jobs_elsewhere(["build"], checks), "")


def environment_for_other_repository() -> dict[str, str]:
    """Return the environment variables, without those that tell git which repository to use.

    Git sets variables such as GIT_DIR when it runs a hook.  They take precedence over the
    current directory, so a git command that a test runs would change the wrong repository.

    Returns:
        the value of each variable, indexed by the variable's name
    """
    names = subprocess.run(
        ["git", "rev-parse", "--local-env-vars"],
        capture_output=True,
        check=True,
        text=True,
        timeout=30,
    ).stdout.split()
    return {name: value for name, value in os.environ.items() if name not in names}


class PullRequest(NamedTuple):
    """An open pull request other than the one that fix-ci fixes.

    Attributes:
        number: the pull request's number, such as 12
        branch: the name of its head branch
        base: the name of its base branch
        trusted: true if fix-ci permits Claude Code to read the CI logs of the pull request
    """

    number: int
    branch: str
    base: str = "main"
    trusted: bool = True


class OtherPrsContextTest(unittest.TestCase):
    """Tests of set_other_prs_context."""

    def setUp(self):
        """Create a repository whose branch "main" has one commit, and a clone of it.

        The clone plays the role of the base repository on GitHub.
        """
        self.environment = environment_for_other_repository()
        temporary_directory = tempfile.TemporaryDirectory()
        self.addCleanup(temporary_directory.cleanup)
        self.repository = Path(temporary_directory.name) / "repository"
        self.repository.mkdir()
        self.git("init", "-q", "-b", "main")
        self.commit("main")
        self.base_repository = Path(temporary_directory.name) / "base.git"
        self.git("clone", "-q", "--bare", ".", str(self.base_repository))

    def git(self, *args: str) -> str:
        """Run git in the repository.

        Args:
            args: the arguments of git, such as "rev-parse" and "HEAD"

        Returns:
            the standard output of git, without its trailing newline
        """
        identity = ["-c", "user.name=Test", "-c", "user.email=test@example.com"]
        return subprocess.run(
            ["git", *identity, *args],
            capture_output=True,
            check=True,
            cwd=self.repository,
            env=self.environment,
            text=True,
            timeout=30,
        ).stdout.rstrip("\n")

    def commit(self, message: str) -> None:
        """Make an empty commit on the current branch.

        Args:
            message: the commit message
        """
        self.git("commit", "-q", "--allow-empty", "-m", message)

    def create_branch(self, name: str, start: str = "main", merged: str | None = None) -> None:
        """Create and check out a branch, and make a commit on it.

        Args:
            name: the name of the new branch
            start: the branch at whose head the new branch starts
            merged: a branch to merge into the new branch before the commit, or None
        """
        self.git("checkout", "-q", "-b", name, start)
        if merged is not None:
            self.git("merge", "-q", "--no-ff", "-m", f"Merge {merged}", merged)
        self.commit(name)

    def other_prs_context(
        self, *prs: PullRequest, base: str = "main", rerun_output: str = ""
    ) -> str:
        """Return the text that set_other_prs_context computes when branch "feature" is checked out.

        Args:
            prs: the other open pull requests
            base: the name of the base branch of the pull request whose head branch is "feature"
            rerun_output: the output of `rerun-failed-ci`

        Returns:
            the value of variable other_prs_context
        """
        self.git("push", "-q", str(self.base_repository), "--all")
        base_oid = self.git("rev-parse", base)
        self.git("checkout", "-q", "feature")
        lines = [
            f"{pr.number} {self.git('rev-parse', pr.branch)} {str(pr.trusted).lower()} {pr.base}"
            for pr in prs
        ]
        # Each stub replaces a program or function that reads GitHub.
        script = f"""
            PROGRAM=fix-ci
            rerun_output=$RERUN_OUTPUT
            {variable_definition("not_transient_line_re")}
            other_prs_context=""
            pr_base_url=file://{self.base_repository}
            pr_base_oid={base_oid}
            set_pr_base() {{ return 0; }}
            failed_job_names() {{ echo lint; }}
            same_jobs_elsewhere() {{ echo "; there, $2 failed"; }}
            other_open_prs() {{ printf '%s\\n' "$PRS"; }}
            {function_definition("only_own_commits_since_success")}
            {function_definition("own_commits")}
            {function_definition("newest_contained")}
            {function_definition("set_other_prs_context")}
            set_other_prs_context
            printf '%s' "$other_prs_context"
        """
        result = subprocess.run(
            ["bash", "-c", script],
            capture_output=True,
            check=False,
            cwd=self.repository,
            env={**self.environment, "RERUN_OUTPUT": rerun_output, "PRS": "\n".join(lines)},
            text=True,
            timeout=30,
        )
        self.assertEqual(result.stderr, "")
        return result.stdout

    def listed(self, text: str) -> list[int]:
        """Return the number of each pull request in the lists in a text, in order.

        Args:
            text: a text with lines such as "- #12 (at 9f51fe10f); there, lint failed"

        Returns:
            the pull requests' numbers, such as [12]
        """
        return [
            int(number)
            for number in re.findall(
                r"^- #(\d+) \(at [0-9a-f]{9}\); there, lint failed$", text, re.MULTILINE
            )
        ]

    def test_prerequisites(self):
        """A pull request on which this one builds is listed before one that builds on it."""
        self.create_branch("first")
        self.create_branch("second", merged="first")
        self.create_branch("feature", merged="second")
        text = self.other_prs_context(PullRequest(3, "second"), PullRequest(7, "first"))
        self.assertEqual(self.listed(text), [7, 3])
        self.assertIn("contains commits of these other open pull requests", text)
        self.assertNotIn("some of this pull request's own commits", text)

    def test_dependent(self):
        """A pull request that builds on this one is listed only as containing its commits."""
        self.create_branch("feature")
        self.create_branch("merges-feature", merged="feature")
        self.create_branch("starts-at-feature", start="feature")
        text = self.other_prs_context(
            PullRequest(3, "merges-feature"), PullRequest(7, "starts-at-feature")
        )
        self.assertEqual(self.listed(text), [3, 7])
        self.assertIn("contain some of this pull request's own commits", text)
        self.assertNotIn("contains commits of these other open pull requests", text)

    def test_prerequisite_and_dependent(self):
        """The prerequisites are listed before the pull requests that build on this one."""
        self.create_branch("first")
        self.create_branch("feature", merged="first")
        self.create_branch("last", merged="feature")
        text = self.other_prs_context(PullRequest(3, "last"), PullRequest(7, "first"))
        self.assertEqual(self.listed(text), [7, 3])

    def test_unrelated(self):
        """A pull request that shares only commits of the default branch is not listed."""
        self.create_branch("feature")
        self.create_branch("unrelated")
        self.assertEqual(self.other_prs_context(PullRequest(3, "unrelated")), "")

    def assert_only_prerequisites(self, text: str, numbers: list[int]) -> None:
        """Assert that a text lists certain pull requests, all as ones that this one builds on.

        Args:
            text: the value of variable other_prs_context
            numbers: the expected pull requests' numbers, in order
        """
        self.assertEqual(self.listed(text), numbers)
        self.assertIn("contains commits of these other open pull requests", text)
        self.assertNotIn("some of this pull request's own commits", text)

    def test_starts_at_prerequisite(self):
        """A pull request at whose head this one's branch starts is a prerequisite."""
        self.create_branch("first")
        self.create_branch("second", start="first")
        self.create_branch("feature", start="second")
        text = self.other_prs_context(PullRequest(3, "second"), PullRequest(7, "first"))
        self.assert_only_prerequisites(text, [7, 3])

    def test_base_is_prerequisite(self):
        """A pull request whose head branch is this one's base branch is a prerequisite."""
        self.create_branch("first")
        self.create_branch("feature", start="first")
        text = self.other_prs_context(PullRequest(7, "first"), base="first")
        self.assert_only_prerequisites(text, [7])

    def test_prerequisite_advanced(self):
        """The order does not depend on commits that the later pull request has not merged."""
        self.create_branch("first")
        self.create_branch("second", merged="first")
        self.create_branch("feature", merged="second")
        self.git("checkout", "-q", "first")
        for i in range(5):
            self.commit(f"first {i}")
        text = self.other_prs_context(PullRequest(3, "second"), PullRequest(7, "first"))
        self.assert_only_prerequisites(text, [7, 3])

    def test_sibling_of_merged_prerequisite(self):
        """A pull request that starts at a prerequisite that this one merged is not listed."""
        self.create_branch("first")
        self.create_branch("sibling", start="first")
        self.create_branch("feature", merged="first")
        text = self.other_prs_context(PullRequest(7, "first"), PullRequest(9, "sibling"))
        self.assert_only_prerequisites(text, [7])

    def test_sibling_of_starting_prerequisite(self):
        """A pull request that starts at the same prerequisite as this one is not listed."""
        self.create_branch("first")
        self.create_branch("sibling", start="first")
        self.create_branch("feature", start="first")
        text = self.other_prs_context(PullRequest(7, "first"), PullRequest(9, "sibling"))
        self.assert_only_prerequisites(text, [7])

    def test_other_base_branch(self):
        """A pull request that shares only commits of its own base branch is not listed."""
        self.create_branch("develop")
        self.create_branch("other", start="develop")
        self.create_branch("feature", merged="develop")
        self.assertEqual(self.other_prs_context(PullRequest(9, "other", base="develop")), "")

    def test_untrusted_prerequisite(self):
        """The text names only a commit that HEAD contains if someone else controls the branch."""
        self.create_branch("first")
        contained = self.git("rev-parse", "first")
        self.create_branch("feature", merged="first")
        self.git("checkout", "-q", "first")
        self.commit("later")
        later = self.git("rev-parse", "first")
        text = self.other_prs_context(PullRequest(7, "first", trusted=False))
        self.assertIn(f"- #7 (at {contained[:9]}); someone else controls its branch", text)
        self.assertNotIn(later[:9], text)

    def test_only_own_commits_since_success(self):
        """A prerequisite is listed only if the failure might come from a commit that it added."""
        self.create_branch("first")
        self.create_branch("feature", merged="first")
        self.create_branch("last", start="feature")
        self.git("checkout", "-q", "feature")
        self.commit("feature 2")
        prs = [PullRequest(3, "last"), PullRequest(7, "first")]
        # "feature~2" is the merge of "first", and "feature~3" precedes it.
        for commit, numbers in [("feature~2", [3]), ("feature~3", [7, 3])]:
            with self.subTest(commit=commit):
                rerun_output = (
                    "  lint: not transient; error: A.java:1: error: cannot find symbol\n"
                    f"    last succeeded at commit {self.git('rev-parse', '--short=9', commit)}"
                    " (1 tested commit earlier)"
                )
                text = self.other_prs_context(*prs, rerun_output=rerun_output)
                self.assertEqual(self.listed(text), numbers)


if __name__ == "__main__":
    unittest.main()
