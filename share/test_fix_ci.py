"""Tests for some of the shell functions of fix-ci.

fix-ci cannot be sourced, because it acts on a pull request when it runs.  Therefore, each test
runs only the definitions of the functions under test, which it extracts from the text of fix-ci.
"""

import os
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


class JtregContextTest(unittest.TestCase):
    """Tests of set_jtreg_context."""

    def jtreg_context(self, version_line: str, test_root: str = "a/TEST.ROOT") -> tuple[str, str]:
        """Run set_jtreg_context in a repository.

        Args:
            version_line: the first line that `jtreg -version` prints, such as "jtreg 8.1+1"
            test_root: the only file in the repository, as a path relative to its top-level
                directory

        Returns:
            the value of variable jtreg_context, and the standard error
        """
        with tempfile.TemporaryDirectory() as directory:
            repository = Path(directory) / "repository"
            file = repository / test_root
            file.parent.mkdir(parents=True)
            file.touch()
            jtreg = Path(directory) / "bin" / "jtreg"
            jtreg.parent.mkdir()
            jtreg.write_text(f"#!/bin/sh\necho '{version_line}'\necho 'Installed in /x'\n")
            jtreg.chmod(0o755)
            script = f"""
                git init -q && git add .
                PROGRAM=fix-ci
                jtreg_context=""
                {function_definition("set_jtreg_context")}
                set_jtreg_context
                printf '%s' "$jtreg_context"
            """
            result = subprocess.run(
                ["bash", "-c", script],
                capture_output=True,
                check=False,
                cwd=repository,
                env={**os.environ, "PATH": f"{jtreg.parent}:{os.environ['PATH']}"},
                text=True,
                timeout=30,
            )
        return result.stdout, result.stderr

    def test_old_version(self):
        """A jtreg before version 6.1 yields a text for Claude Code and a warning."""
        for line, version in (
            ("jtreg, version 5.1 src b01", "5.1"),
            ("jtreg, version 4.2 fcs b16", "4.2"),
            ("jtreg 6+1", "6"),
        ):
            with self.subTest(line=line):
                context, warning = self.jtreg_context(line)
                self.assertIn(f"PATH is version {version}.  ", context)
                self.assertIn("23, pass `-vmoption:-Djava.security.manager=allow` to", context)
                self.assertIn("pass `-othervm` in place of `-agentvm`", context)
                self.assertIn("`-cpa:PATH`", context)
                self.assertRegex(context, r"script named `jtreg` that runs `/\S*/bin/jtreg` with")
                self.assertIn("`--no-daemon`", context)
                self.assertIn(
                    f"fix-ci: jtreg {version}, which is on the PATH, cannot run tests in"
                    " `-agentvm` mode with JDK 18 or later;",
                    warning,
                )

    def test_new_version(self):
        """A jtreg of version 6.1 or later yields nothing."""
        for line in ("jtreg 6.1+1", "jtreg 7.5.2+1", "jtreg 8+2", "jtreg 10.1+1"):
            with self.subTest(line=line):
                self.assertEqual(self.jtreg_context(line), ("", ""))

    def test_unknown_version(self):
        """A jtreg whose version cannot be read yields nothing."""
        self.assertEqual(self.jtreg_context("jtreg (unknown) (unknown)"), ("", ""))

    def test_no_test_suite(self):
        """A repository without a jtreg test suite yields nothing."""
        self.assertEqual(self.jtreg_context("jtreg, version 5.1 src b01", "a/B.java"), ("", ""))

    def test_test_suite_at_top_level(self):
        """The root directory of the test suite can be the top level of the repository."""
        context, _ = self.jtreg_context("jtreg, version 5.1 src b01", "TEST.ROOT")
        self.assertNotEqual(context, "")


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


if __name__ == "__main__":
    unittest.main()
