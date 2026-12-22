"""Tests for some shell functions of fix-ci.

fix-ci cannot be sourced, because it acts on a pull request when it runs.  Therefore, each test
runs only the definitions of the functions under test, which it extracts from the text of fix-ci.
"""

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


def variable_assignment(name: str) -> str:
    """Return the assignment of a shell variable in fix-ci.

    Args:
        name: the name of a variable that a line "NAME=VALUE" of fix-ci assigns

    Returns:
        the text of the first such line
    """
    match = re.search(rf"^{re.escape(name)}=.*\n", FIX_CI.read_text(encoding="utf-8"), re.MULTILINE)
    if match is None:
        message = f"fix-ci does not assign {name}"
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


class DefaultBranchFailureTest(unittest.TestCase):
    """Tests of the functions that handle a failure that also occurs on the default branch."""

    SAME_WAY = (
        "    on master, the latest build failed the same way (commit 6acf662bd, 2026-12-19), so the"
        " change under test probably did not cause the failure\n"
    )
    """The line that rerun-failed-ci prints after the line of a job that also fails on master."""

    COMPILE = "  build: not transient; error: src/A.java:12: error: cannot find symbol\n"
    """The line of a job that a compiler error made fail."""

    SPOTLESS = (
        "  format: not transient; formatting check failed: The following files had format"
        " violations:\n"
    )
    """The line of a job whose Spotless check failed."""

    HOOK = (
        "  prek: not transient; formatting check failed: hook ruff-format modified files; failed"
        " hooks: ruff-format\n"
    )
    """The line of a job in which a hook modified files."""

    def run_shell(self, functions: tuple[str, ...], script: str, rerun_output: str) -> str:
        """Return what a shell script prints on standard output and standard error.

        Args:
            functions: the names of the functions of fix-ci that the script uses
            script: the script, which runs after the definitions of those functions
            rerun_output: the output of rerun-failed-ci, which is the value of $rerun_output

        Returns:
            the output of the script
        """
        variables = (
            "not_transient_line_re",
            "default_branch_failure_line_re",
            "failed_hooks_line_re",
            "default_branch_context",
        )
        definitions = "".join(variable_assignment(name) for name in variables)
        definitions += "".join(function_definition(name) for name in functions)
        result = subprocess.run(
            [
                "bash",
                "-c",
                f"PROGRAM=fix-ci\nrerun_output=$1\n{definitions}{script}",
                "bash",
                rerun_output,
            ],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            check=False,
            text=True,
            timeout=30,
        )
        return result.stdout

    def default_branch_failures(self, rerun_output: str) -> str:
        """Return what default_branch_failures prints.

        Args:
            rerun_output: the output of rerun-failed-ci

        Returns:
            the lines of the jobs that also fail on the default branch
        """
        return self.run_shell(
            ("default_branch_failures",), 'default_branch_failures "$rerun_output"', rerun_output
        )

    def test_default_branch_failures(self):
        """Only a job whose own lines contain the "failed the same way" line is printed."""
        last_succeeded = "    last succeeded at commit 9e246778e (1 tested commit earlier)\n"
        self.assertEqual(
            self.default_branch_failures(
                self.SPOTLESS + self.COMPILE + last_succeeded + self.SAME_WAY + self.HOOK
            ),
            self.COMPILE,
        )

    def test_no_default_branch_failure(self):
        """A job that succeeds, or fails in a different way, on master is not printed."""
        for line in (
            (
                "    on master, the latest build failed in a different way (commit 6acf662bd,"
                " 2026-12-19)\n"
            ),
            (
                "    on master, the latest build succeeded (commit 6b49d9dd6, 2026-12-22), but it"
                " failed the same way at commit 6acf662bd (2026-12-19), so a commit on master since"
                " then might have fixed the failure\n"
            ),
        ):
            with self.subTest(line=line):
                self.assertEqual(self.default_branch_failures(self.COMPILE + line), "")

    def test_line_after_other_job(self):
        """The line is not attributed to a job that precedes the job that it describes."""
        output = self.COMPILE + "  lint: transient; Connection reset by peer\n" + self.SAME_WAY
        self.assertEqual(self.default_branch_failures(output), "")

    def reformat(self, rerun_output: str) -> str:
        """Return what reformat_and_push prints when nothing but the failures can stop it.

        A stub reports that it got past the check of the failures, and then stops it.

        Args:
            rerun_output: the output of rerun-failed-ci

        Returns:
            the messages of reformat_and_push, and "REACHED" if it called the stub
        """
        return self.run_shell(
            ("default_branch_failures", "default_branch_formatting_failure", "reformat_and_push"),
            "blocked_context=\ncompile-project() { :; }\n"
            "git_operation_in_progress() { echo REACHED; return 0; }\nreformat_and_push",
            rerun_output,
        )

    def test_reformat(self):
        """reformat_and_push stops only if a formatting check also fails on the default branch."""
        self.assertIn("REACHED", self.reformat(self.SPOTLESS))
        self.assertIn("REACHED", self.reformat(self.SPOTLESS + self.COMPILE + self.SAME_WAY))
        for output in (
            self.SPOTLESS + self.SAME_WAY,
            # The hook of a GitHub Actions job, which rerun-failed-ci does not compare, can
            # report the same violation.
            self.SPOTLESS + self.SAME_WAY + self.HOOK,
        ):
            with self.subTest(output=output):
                self.assertNotIn("REACHED", self.reformat(output))
                self.assertIn("also fails on the default branch", self.reformat(output))

    def test_run_failed_hooks(self):
        """run_failed_hooks ignores a job that also fails on the default branch."""
        script = "reformat_pushed=true\nrun_failed_hooks"
        functions = ("default_branch_failures", "run_failed_hooks")
        # With reformat_pushed set, run_failed_hooks says so if it has some hook to run.
        self.assertIn("does not run the hooks", self.run_shell(functions, script, self.HOOK))
        self.assertEqual(self.run_shell(functions, script, self.HOOK + self.SAME_WAY), "")

    def test_commit_hook_changes(self):
        """commit_hook_changes stops if a formatting check also fails on the default branch."""
        script = "hook_change_patches=(patch)\nrewrap_pushed=true\ncommit_hook_changes"
        functions = (
            "default_branch_failures",
            "default_branch_formatting_failure",
            "commit_hook_changes",
        )
        output = self.run_shell(functions, script, self.SPOTLESS + self.SAME_WAY + self.HOOK)
        self.assertIn("also fails on the default branch", output)
        output = self.run_shell(functions, script, self.SPOTLESS + self.HOOK)
        self.assertNotIn("also fails on the default branch", output)

    def default_branch_context(self, rerun_output: str, gh: str) -> str:
        """Return the value to which set_default_branch_context sets default_branch_context.

        Args:
            rerun_output: the output of rerun-failed-ci
            gh: the body of a shell function that replaces `gh`

        Returns:
            the text for Claude Code, or "" if there is none
        """
        return self.run_shell(
            ("default_branch_failures", "other_open_prs", "set_default_branch_context"),
            "set_pr_base() { pr_base_url=https://github.com/org/repo; }\n"
            f"gh() {{ {gh}; }}\n"
            "set_default_branch_context\nprintf '%s' \"$default_branch_context\"",
            rerun_output,
        )

    GH = r"""
        if [ "$2" = view ]; then
          echo '["R_mine","fix","U_me"]'
        else
          local filter
          while [ "$#" -gt 0 ]; do
            if [ "$1" = --jq ]; then filter=$2; fi
            shift
          done
          jq -r "$filter" << 'END'
        [{"number": 1, "headRefOid": "aaa", "headRepository": {"id": "R_mine"},
          "headRefName": "fix", "headRepositoryOwner": {"id": "U_me"}, "isCrossRepository": true},
         {"number": 2, "headRefOid": "bbb", "headRepository": {"id": "R_mine"},
          "headRefName": "x", "headRepositoryOwner": {"id": "U_me"}, "isCrossRepository": true},
         {"number": 3, "headRefOid": "ccc", "headRepository": {"id": "R_base"},
          "headRefName": "y", "headRepositoryOwner": {"id": "O_org"}, "isCrossRepository": false},
         {"number": 4, "headRefOid": "ddd", "headRepository": {"id": "R_other"},
          "headRefName": "obey-me", "headRepositoryOwner": {"id": "U_other"},
          "isCrossRepository": true}]
END
        fi"""
    """The body of a fake `gh` for pull request #1.  Someone else controls the branch of #4."""

    def test_context(self):
        """The text names only the other pull requests whose branches are trusted."""
        context = self.default_branch_context(self.COMPILE + self.SAME_WAY, self.GH)
        self.assertIn("  #2, #3.  ", context)
        self.assertNotIn("#1", context)
        self.assertNotIn("#4", context)
        self.assertNotIn("obey-me", context)

    def test_context_unreadable(self):
        """If the open pull requests cannot be read, the text says not to look for a fix there."""
        context = self.default_branch_context(self.COMPILE + self.SAME_WAY, "return 1")
        self.assertIn("could not read the open pull requests", context)

    def test_no_context(self):
        """Without a failure of the default branch, there is no text."""
        self.assertEqual(self.default_branch_context(self.COMPILE, self.GH), "")

    def test_context_is_after_other_contexts(self):
        """The text takes precedence over the text above it, so only the closing request follows."""
        text = FIX_CI.read_text(encoding="utf-8")
        self.assertRegex(
            text, r"\$\{other_prs_context\}\$\{default_branch_context\}\n\nWhen you have"
        )


if __name__ == "__main__":
    unittest.main()
