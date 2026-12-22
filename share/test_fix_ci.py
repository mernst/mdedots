"""Tests for shell functions of fix-ci.

fix-ci cannot be sourced, because it acts on a pull request when it runs.  Therefore, each test
runs only the definitions of the functions under test, which it extracts from the text of fix-ci.
"""

import json
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

FIX_CI = Path(__file__).parent / "fix-ci"

FUNCTION_NAMES = ("script_exports", "script_gradle_properties", "step_exports")
"""The names of step_exports and of each function of fix-ci that it calls."""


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


if __name__ == "__main__":
    unittest.main()
