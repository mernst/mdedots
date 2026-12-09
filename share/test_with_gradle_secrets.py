"""Tests for with-gradle-secrets that do not read the GNOME keyring or run Gradle."""

# ruff: file-ignore[undocumented-public-method, docstring-missing-returns]

from __future__ import annotations

import contextlib
import io
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from typing import ClassVar, NamedTuple
from unittest import mock

SCRIPT_DIRECTORY = Path(__file__).parent
if str(SCRIPT_DIRECTORY) not in sys.path:
    sys.path.insert(0, str(SCRIPT_DIRECTORY))

from script_loader import load_script  # ruff: ignore[module-import-not-at-top-of-file]

wgs = load_script("with-gradle-secrets")


class MainResult(NamedTuple):
    """The outcome of a call to main(), which does not run Gradle."""

    execvpe: mock.Mock
    """A mock of os.execvpe, which main() calls instead of running Gradle."""
    stderr: str
    """What main() printed to standard error."""


def which_finds_only_secret_tool(command):
    """Return the path of `command`, on a machine whose PATH holds secret-tool but not Gradle."""
    return "/usr/bin/secret-tool" if command == "secret-tool" else None


class IsPropertiesTaskTest(unittest.TestCase):
    """Test the recognition of the task that prints credentials."""

    def test_properties_and_its_abbreviations(self):
        for argument in ("properties", "Properties", "prop", "PROP", "p", "pRT", ":lib:properties"):
            with self.subTest(argument=argument):
                self.assertTrue(wgs.is_properties_task(argument))

    def test_other_tasks_and_options(self):
        for argument in (
            "build",
            "publish",
            "publishToMavenCentral",
            "processResources",
            "projects",
            ":lib:build",
            "--info",
            "-p",
            "-Pprop=value",
            "--properties",
        ):
            with self.subTest(argument=argument):
                self.assertFalse(wgs.is_properties_task(argument))


class ShShebangOptionsTest(unittest.TestCase):
    """Test the recognition of a script that sh or dash runs."""

    def options(self, first_line):
        """Return sh_shebang_options of a file whose first line is `first_line`."""
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "gradlew"
            path.write_text(first_line + "\necho hello\n", encoding="utf-8")
            return wgs.sh_shebang_options(str(path))

    def test_sh_and_dash(self):
        self.assertEqual(self.options("#!/bin/sh"), [])
        self.assertEqual(self.options("#!/bin/sh -e"), ["-e"])
        self.assertEqual(self.options("#!/bin/dash"), [])
        self.assertEqual(self.options("#!/usr/bin/env sh"), [])
        self.assertEqual(self.options("#!/usr/bin/env -S sh -e"), ["-e"])

    def test_other_interpreters(self):
        self.assertIsNone(self.options("#!/bin/bash"))
        self.assertIsNone(self.options("#!/usr/bin/env bash"))
        self.assertIsNone(self.options("#!/usr/bin/env python3"))
        self.assertIsNone(self.options("#!/usr/bin/env -S"))

    def test_not_a_shebang(self):
        self.assertIsNone(self.options("echo hello"))
        self.assertIsNone(self.options("#!"))

    def test_missing_file(self):
        self.assertIsNone(wgs.sh_shebang_options("/no/such/directory/gradlew"))


class CommandLineTest(unittest.TestCase):
    """Test the choice and the refusal of commands."""

    def assert_exits(self, args, message):
        """Assert that command_line(args) exits with an error message that contains `message`."""
        with self.assertRaises(SystemExit) as context:
            wgs.command_line(args)
        self.assertIn(message, str(context.exception.code))

    def test_refuses_other_commands(self):
        self.assert_exits(["make", "build"], "refusing to run make")
        self.assert_exits(["sh", "-c", "env"], "write gradle or gradlew right after the shell")
        self.assert_exits(["bash"], "write gradle or gradlew right after the shell")
        self.assert_exits(["sh", "printenv"], "refusing to run printenv")

    def test_refuses_properties_task(self):
        for args in (
            ["./gradlew", "properties"],
            ["gradle", "--info", "build", "PROP"],
            ["sh", "./gradlew", ":lib:pRT"],
        ):
            with self.subTest(args=args):
                self.assert_exits(args, "refusing to run the properties task")

    @contextlib.contextmanager
    def gradlew(self, first_line):
        """Run the body with a gradlew script whose first line is `first_line`.

        Yields:
            The script's path.
        """
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "gradlew"
            path.write_text(first_line + "\n", encoding="utf-8")
            yield str(path)

    def test_sh_script_runs_with_bash(self):
        with self.gradlew("#!/bin/sh -e") as path:
            self.assertEqual(wgs.command_line([path, "build"]), [*wgs.BASH, "-e", path, "build"])

    def test_bash_script_runs_itself(self):
        with self.gradlew("#!/usr/bin/env bash") as path:
            self.assertEqual(wgs.command_line([path, "build"]), [path, "build"])

    def test_preceding_shell(self):
        with self.gradlew("#!/bin/sh") as path:
            self.assertEqual(
                wgs.command_line(["/bin/sh", path, "build"]), [*wgs.BASH, path, "build"]
            )
            self.assertEqual(wgs.command_line(["dash", path, "build"]), [*wgs.BASH, path, "build"])
            self.assertEqual(wgs.command_line(["bash", path, "build"]), ["bash", path, "build"])

    def test_command_on_path(self):
        with (
            self.gradlew("#!/bin/sh") as path,
            mock.patch.object(wgs.shutil, "which", return_value=path),
        ):
            self.assertEqual(wgs.command_line(["gradle", "build"]), [*wgs.BASH, path, "build"])

    def test_command_not_on_path(self):
        with mock.patch.object(wgs.shutil, "which", return_value=None):
            self.assertEqual(wgs.command_line(["gradle", "build"]), ["gradle", "build"])


class KeyringValueTest(unittest.TestCase):
    """Test the interpretation of secret-tool's results, without running secret-tool."""

    def value(self, returncode, stdout="", stderr=""):
        """Return keyring_value, when secret-tool has the given results."""
        result = subprocess.CompletedProcess([], returncode, stdout, stderr)
        with mock.patch.object(wgs.subprocess, "run", return_value=result) as run:
            value = wgs.keyring_value("signing.password")
        self.assertEqual(
            run.call_args.args[0],
            ["secret-tool", "lookup", "service", "gradle", "key", "signing.password"],
        )
        return value

    def test_found(self):
        self.assertEqual(self.value(0, "fake value\n"), "fake value")

    def test_absent(self):
        self.assertIsNone(self.value(1))
        self.assertIsNone(self.value(0, ""))

    def test_unreadable_keyring(self):
        with self.assertRaises(SystemExit) as context:
            self.value(1, stderr="Cannot autolaunch D-Bus without X11 $DISPLAY\n")
        self.assertIn("secret-tool cannot read the keyring", str(context.exception.code))


class MainTest(unittest.TestCase):
    """Test the environment that main() gives Gradle, without running Gradle."""

    VALUES: ClassVar[dict[str, str]] = {
        "mavenCentralUsername": "fake-user",
        "signing.password": "fake-password",
    }

    def run_main(self, *arguments, home=None, environ=None):
        """Return the outcome of main() on `arguments`, with the keyring values in VALUES.

        Args:
            arguments: a command line, without the program name
            home: a home directory, or None for a fresh empty directory
            environ: the environment variables of the process, or None for none

        Returns:
            The mock of os.execvpe and what main() printed to standard error.
        """
        with contextlib.ExitStack() as stack:
            if home is None:
                home = stack.enter_context(tempfile.TemporaryDirectory())
            stack.enter_context(mock.patch.object(sys, "argv", ["with-gradle-secrets", *arguments]))
            stack.enter_context(
                mock.patch.object(wgs.shutil, "which", which_finds_only_secret_tool)
            )
            stack.enter_context(
                mock.patch.object(wgs.pathlib.Path, "home", return_value=Path(home))
            )
            stack.enter_context(mock.patch.object(wgs, "keyring_value", self.VALUES.get))
            stack.enter_context(mock.patch.dict(wgs.os.environ, environ or {}, clear=True))
            execvpe = stack.enter_context(mock.patch.object(wgs.os, "execvpe"))
            stderr = stack.enter_context(contextlib.redirect_stderr(io.StringIO()))
            wgs.main()
            return MainResult(execvpe, stderr.getvalue())

    def test_credentials_are_in_the_environment_not_the_command_line(self):
        execvpe = self.run_main("gradle", "publish", environ={"HOME": "/home/user"}).execvpe
        file, args, env = execvpe.call_args.args
        self.assertEqual((file, args), ("gradle", ["gradle", "publish"]))
        self.assertEqual(env["HOME"], "/home/user")
        self.assertEqual(env["ORG_GRADLE_PROJECT_mavenCentralUsername"], "fake-user")
        self.assertEqual(env["ORG_GRADLE_PROJECT_signing.password"], "fake-password")
        self.assertNotIn("ORG_GRADLE_PROJECT_mavenCentralPassword", env)
        self.assertNotIn("ORG_GRADLE_PROJECT_signing.secretKeyRingFile", env)
        for value in self.VALUES.values():
            self.assertNotIn(value, " ".join(args))

    def test_secret_key_ring_file(self):
        variable = "ORG_GRADLE_PROJECT_signing.secretKeyRingFile"
        with tempfile.TemporaryDirectory() as home:
            secring = Path(home) / ".gnupg" / "secring.gpg"
            secring.parent.mkdir()
            secring.write_bytes(b"")
            execvpe = self.run_main("gradle", "publish", home=home).execvpe
            self.assertEqual(execvpe.call_args.args[2][variable], str(secring))
            execvpe = self.run_main(
                "gradle", "publish", home=home, environ={variable: "/elsewhere/secring.gpg"}
            ).execvpe
            self.assertEqual(execvpe.call_args.args[2][variable], "/elsewhere/secring.gpg")

    def test_verbose_lists_missing_properties(self):
        result = self.run_main("--verbose", "gradle", "build")
        self.assertEqual(
            result.stderr,
            "with-gradle-secrets: the GNOME keyring holds no value for: mavenCentralPassword"
            " SONATYPE_NEXUS_USERNAME SONATYPE_NEXUS_PASSWORD gradle.publish.key"
            " gradle.publish.secret\n",
        )

    def test_quiet_lists_nothing(self):
        self.assertEqual(self.run_main("gradle", "build").stderr, "")

    def test_properties_task_is_refused_before_reading_the_keyring(self):
        keyring_value = mock.Mock(side_effect=AssertionError("read the keyring"))
        with (
            mock.patch.object(sys, "argv", ["with-gradle-secrets", "./gradlew", "properties"]),
            mock.patch.object(wgs.shutil, "which", which_finds_only_secret_tool),
            mock.patch.object(wgs, "keyring_value", keyring_value),
            mock.patch.object(wgs.os, "execvpe") as execvpe,
            self.assertRaises(SystemExit) as context,
        ):
            wgs.main()
        self.assertIn("refusing to run the properties task", str(context.exception.code))
        keyring_value.assert_not_called()
        execvpe.assert_not_called()

    def test_empty_keyring(self):
        with (
            mock.patch.object(sys, "argv", ["with-gradle-secrets", "gradle", "build"]),
            mock.patch.object(wgs.shutil, "which", which_finds_only_secret_tool),
            mock.patch.object(wgs, "keyring_value", return_value=None),
            mock.patch.object(wgs.os, "execvpe") as execvpe,
            self.assertRaises(SystemExit) as context,
        ):
            wgs.main()
        self.assertIn("holds no Gradle credentials", str(context.exception.code))
        execvpe.assert_not_called()


if __name__ == "__main__":
    unittest.main()
