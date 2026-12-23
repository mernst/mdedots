"""Tests for the shell functions of fix-ci that find the variables that a CI step exports.

fix-ci cannot be sourced, because it acts on a pull request when it runs.  Therefore, each test
runs only the definitions of the functions under test, which it extracts from the text of fix-ci.
"""

import re
import subprocess
import tempfile
import unittest
from pathlib import Path

FIX_CI = Path(__file__).parent / "fix-ci"

FUNCTION_NAMES = (
    "without_comments",
    "script_assignments",
    "called_scripts",
    "process_assignments",
    "step_assignments",
    "step_exports",
    "step_undetermined_exports",
)
"""The names of the functions under test and of each function of fix-ci that they call."""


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
    """Tests of step_exports and step_undetermined_exports."""

    @classmethod
    def setUpClass(cls):
        """Extract the functions under test."""
        cls.functions = "".join(function_definition(name) for name in FUNCTION_NAMES)

    def run_function(
        self, function: str, step: str, files: dict[str, str] | None = None
    ) -> list[str]:
        """Return the lines that a function of fix-ci prints for a CI step.

        Args:
            function: the name of the function, "step_exports" or "step_undetermined_exports"
            step: the script of a CI step, such as "./ci/test.sh part1"
            files: the contents of each script of the repository, indexed by the script's path
                relative to the top-level directory, such as "ci/test.sh"

        Returns:
            the lines that the function prints, such as ["ORG_GRADLE_PROJECT_a=1"]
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
                    self.functions + '"$3" "$1" "$2"',
                    "bash",
                    step_file,
                    toplevel,
                    function,
                ],
                capture_output=True,
                check=False,
                text=True,
                timeout=30,
            )
        self.assertEqual(result.stderr, "")
        return result.stdout.splitlines()

    def step_exports(self, step: str, files: dict[str, str] | None = None) -> list[str]:
        """Return the lines that step_exports prints for a CI step.

        Args:
            step: the script of a CI step, as for run_function
            files: the contents of each script of the repository, as for run_function

        Returns:
            the assignments that step_exports prints, such as ["ORG_GRADLE_PROJECT_a=1"]
        """
        return self.run_function("step_exports", step, files)

    def assert_undetermined(
        self, expected: list[str], step: str, files: dict[str, str] | None = None
    ) -> None:
        """Assert that step_exports prints nothing and step_undetermined_exports prints `expected`.

        Args:
            expected: the lines that step_undetermined_exports should print
            step: the script of a CI step
            files: the contents of each script of the repository, as for run_function
        """
        self.assertEqual(self.step_exports(step, files), [])
        self.assertEqual(self.run_function("step_undetermined_exports", step, files), expected)

    def test_step_script(self):
        """step_exports prints each variable that the step's script exports, whatever its name."""
        self.assertEqual(
            self.step_exports("export ORG_GRADLE_PROJECT_a=1 && export B=2; ./gradlew test"),
            ["ORG_GRADLE_PROJECT_a=1", "B=2"],
        )

    def test_comment(self):
        """An `export` in a comment has no effect."""
        for step in ("# export A=1", "./gradlew test # export A=1"):
            with self.subTest(step=step):
                self.assert_undetermined([], step)

    def test_quoted_value(self):
        """step_exports removes the quotes around a value that the shell does not change."""
        for step in ('export A="1"', "export A='1'"):
            with self.subTest(step=step):
                self.assertEqual(self.step_exports(step), ["A=1"])

    def test_value_that_the_shell_changes(self):
        """A variable is undetermined if the shell computes its value."""
        for assignment in (
            'A="$B"',
            "A=$B",
            "A=${B:-1}",
            'A="$(dirname "$0")"',
            "A=$(cat f)",
            'A="1 2"',
            'A="unterminated',
            "A=(1)",
        ):
            with self.subTest(assignment=assignment):
                shown = {'A="unterminated': 'A="', "A=(1)": "A=("}.get(assignment, assignment)
                self.assert_undetermined([f"`{shown}`"], f"export {assignment}")

    def test_repository_script(self):
        """step_exports prints only Gradle properties from a script that the step names."""
        files = {"ci/a.sh": "export JAVA21_HOME=/jdk21\nexport ORG_GRADLE_PROJECT_a=1"}
        for step in (
            "./ci/a.sh part1",
            "ci/a.sh",
            "bash ci/a.sh",
            "true && ./ci/a.sh",
            'bash "$PWD/ci/a.sh"',
        ):
            with self.subTest(step=step):
                self.assertEqual(self.step_exports(step, files), ["ORG_GRADLE_PROJECT_a=1"])

    def test_ignored_repository_script(self):
        """step_exports ignores a script that the step names in an unsupported way."""
        export = "export ORG_GRADLE_PROJECT_a=1"
        files = {"ci/a.sh": export, "ci/a": export}
        for step in (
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
            ["ORG_GRADLE_PROJECT_a=1", "ORG_GRADLE_PROJECT_b=2"],
        )

    def test_script_that_runs_itself(self):
        """step_exports terminates if a repository script runs itself."""
        files = {"ci/a.sh": 'export ORG_GRADLE_PROJECT_a=1\n"$SCRIPT_DIR"/a.sh again'}
        self.assertEqual(self.step_exports("./ci/a.sh", files), ["ORG_GRADLE_PROJECT_a=1"])

    def test_path_relative_to_toplevel(self):
        """A path in a repository script can be relative to the top-level directory."""
        for command in (
            "source ci/env.sh",
            ". ./ci/env.sh",
            'source "$REPO_ROOT"/ci/env.sh',
            'exec "$REPO_ROOT"/ci/env.sh',
        ):
            with self.subTest(command=command):
                files = {"ci/a.sh": command, "ci/env.sh": "export ORG_GRADLE_PROJECT_a=1"}
                self.assertEqual(self.step_exports("./ci/a.sh", files), ["ORG_GRADLE_PROJECT_a=1"])

    def test_agreeing_assignments(self):
        """step_exports prints a variable once if every assignment gives it the same value."""
        files = {"ci/a.sh": 'export ORG_GRADLE_PROJECT_v="25"\n./gradlew test'}
        self.assertEqual(
            self.step_exports("export ORG_GRADLE_PROJECT_v=25 && ./ci/a.sh", files),
            ["ORG_GRADLE_PROJECT_v=25"],
        )

    def test_step_script_disagrees_with_repository_script(self):
        """A variable is undetermined if a repository script gives it another value."""
        files = {"ci/a.sh": '[ -n "$ORG_GRADLE_PROJECT_v" ] || export ORG_GRADLE_PROJECT_v=8'}
        for step, value in (
            ("export ORG_GRADLE_PROJECT_v=25 && ./ci/a.sh", "25"),
            ('export ORG_GRADLE_PROJECT_v="25" && ./ci/a.sh', "25"),
            ("ORG_GRADLE_PROJECT_v=25 ./ci/a.sh", "25"),
            ("export ORG_GRADLE_PROJECT_v=$JDK && ./ci/a.sh", "$JDK"),
        ):
            with self.subTest(step=step):
                self.assert_undetermined(
                    [f"`ORG_GRADLE_PROJECT_v={value}` or `ORG_GRADLE_PROJECT_v=8`"], step, files
                )

    def test_script_disagrees_with_itself(self):
        """A variable is undetermined if one script gives it several values."""
        self.assert_undetermined(["`V=8` or `V=25`"], "export V=8\nexport V=25")
        files = {
            "ci/a.sh": 'if [ "$1" = part1 ]; then export ORG_GRADLE_PROJECT_q=true; '
            "else export ORG_GRADLE_PROJECT_q=false; fi"
        }
        self.assert_undetermined(
            ["`ORG_GRADLE_PROJECT_q=true` or `ORG_GRADLE_PROJECT_q=false`"],
            "./ci/a.sh part1",
            files,
        )

    def test_script_disagrees_with_sourced_script(self):
        """A variable is undetermined if a script and a script that it sources disagree."""
        files = {
            "ci/a.sh": 'export ORG_GRADLE_PROJECT_v=25\nsource "$SCRIPT_DIR"/env.sh',
            "ci/env.sh": "export ORG_GRADLE_PROJECT_v=8",
        }
        self.assert_undetermined(
            ["`ORG_GRADLE_PROJECT_v=25` or `ORG_GRADLE_PROJECT_v=8`"], "./ci/a.sh", files
        )

    def test_export_does_not_reach_caller(self):
        """An `export` in a script that the step runs does not affect the step's own Gradle task."""
        files = {"ci/setup.sh": "export ORG_GRADLE_PROJECT_a=1"}
        self.assert_undetermined([], "./ci/setup.sh && ./gradlew test", files)

    def test_export_does_not_reach_sibling(self):
        """An `export` in a script that the step runs does not affect the next script."""
        files = {"ci/setup.sh": "export ORG_GRADLE_PROJECT_a=1", "ci/test.sh": "./gradlew test"}
        self.assert_undetermined([], "./ci/setup.sh && ./ci/test.sh", files)

    def test_export_reaches_some_gradle_commands(self):
        """A variable is undetermined if it is set for only some of the Gradle commands."""
        files = {"ci/setup.sh": "export ORG_GRADLE_PROJECT_a=1\n./gradlew assemble"}
        self.assert_undetermined(
            ["`ORG_GRADLE_PROJECT_a=1` or no assignment to `ORG_GRADLE_PROJECT_a`"],
            "./ci/setup.sh && ./gradlew test",
            files,
        )

    def test_export_in_script_that_step_sources(self):
        """An `export` in a script that the step sources affects the step's own Gradle task."""
        files = {"ci/env.sh": "export ORG_GRADLE_PROJECT_a=1"}
        for command in ("source", "."):
            with self.subTest(command=command):
                self.assertEqual(
                    self.step_exports(f"{command} ./ci/env.sh && ./gradlew test", files),
                    ["ORG_GRADLE_PROJECT_a=1"],
                )

    def test_export_reaches_script_that_is_run(self):
        """An `export` affects a Gradle command in a script that the exporting script runs."""
        files = {
            "ci/a.sh": 'export ORG_GRADLE_PROJECT_a=1\n"$SCRIPT_DIR"/b.sh',
            "ci/b.sh": "./gradlew test",
        }
        self.assertEqual(
            self.step_exports("export B=2 && ./ci/a.sh", files), ["B=2", "ORG_GRADLE_PROJECT_a=1"]
        )

    def test_conditional_export(self):
        """step_exports prints an `export` in an `if` statement, even if CI does not execute it."""
        files = {
            "ci/a.sh": 'if [ "$1" = part2 ]; then export ORG_GRADLE_PROJECT_a=1; fi',
        }
        self.assertEqual(self.step_exports("./ci/a.sh part1", files), ["ORG_GRADLE_PROJECT_a=1"])


if __name__ == "__main__":
    unittest.main()
