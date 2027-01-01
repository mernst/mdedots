"""Tests for restart-dead-claude-sessions.py."""

import contextlib
import getpass
import io
import json
import math
import os
import subprocess
import sys
import tempfile
import unittest
from collections.abc import Sequence
from pathlib import Path
from typing import Any
from unittest import mock

SCRIPT_DIRECTORY = Path(__file__).parent
if str(SCRIPT_DIRECTORY) not in sys.path:
    sys.path.insert(0, str(SCRIPT_DIRECTORY))

from script_loader import load_script  # ruff: ignore[module-import-not-at-top-of-file]

restart = load_script("restart-dead-claude-sessions.py")

START = 1_000_000.0
"""The time that the simulated desktop session started, in seconds since the epoch."""

DEATH = START + 50_000
"""The time that the simulated desktop session ended, in seconds since the epoch."""

EXIT_RECORDS = [{"type": "last-prompt"}, {"type": "cost-state"}]
"""The records that Claude Code writes to a transcript when it exits."""


def logind(boot_id: str, time: float, message: str) -> dict[str, str]:
    """Return a journal entry of systemd-logind.

    Args:
        boot_id: a boot id.
        time: the time of the entry, in seconds since the epoch.
        message: the text of the entry.

    Returns:
        A journal entry, in the format of `journalctl --output=json`.
    """
    timestamp = str(int(time * 1e6))
    return {"_BOOT_ID": boot_id, "__REALTIME_TIMESTAMP": timestamp, "MESSAGE": message}


def login(session_id: str, user: str | None = None, session_type: str = "wayland") -> str:
    """Return the message that systemd-logind logs when a user logs in.

    Args:
        session_id: a login session id, such as "2".
        user: a user name, or None for the current user.
        session_type: a type of login session, such as "wayland" or "tty".

    Returns:
        The message that systemd-logind logs.
    """
    user = user or getpass.getuser()
    return (
        f"New session '{session_id}' of user '{user}' with class 'user' and type '{session_type}'."
    )


class RestartTestCase(unittest.TestCase):
    """A test case that supplies a simulated journal and Claude Code configuration directory."""

    def setUp(self) -> None:
        """Create the configuration directory, and replace the script's use of the real ones."""
        temp_dir = tempfile.TemporaryDirectory()
        self.addCleanup(temp_dir.cleanup)
        self.tmp = Path(temp_dir.name).resolve()
        self.config_dir = self.tmp / "config"
        self.work_dir = self.tmp / "work_dir.1"
        self.work_dir.mkdir()
        self.boots: list[dict[str, Any]] = [
            {
                "boot_id": "old",
                "first_entry": int((START - 50) * 1e6),
                "last_entry": int((DEATH + 5) * 1e6),
            },
            {
                "boot_id": "current",
                "first_entry": int((DEATH + 90) * 1e6),
                "last_entry": int((DEATH + 900) * 1e6),
            },
        ]
        self.entries = [
            logind("old", START, login("2")),
            logind("old", DEATH, "Session 2 logged out. Waiting for processes to exit."),
            logind("old", DEATH + 3, "Removed session 2."),
            logind("current", DEATH + 100, login("2")),
        ]
        for name, value in (
            ("CONFIG_DIRS", [self.config_dir]),
            ("START_DELAY", 0),
            ("journal_json", self.journal_json),
        ):
            patcher = mock.patch.object(restart, name, value)
            patcher.start()
            self.addCleanup(patcher.stop)

    def journal_json(self, *args: str) -> list[Any]:
        """Return the simulated journal's response to a `journalctl` command.

        Args:
            args: command-line arguments for `journalctl`.

        Returns:
            The JSON values that `journalctl` would print.
        """
        return [self.boots] if "--list-boots" in args else self.entries

    def make_transcript(
        self,
        session_id: str,
        modified: float,
        end: Sequence[dict[str, Any]] = (),
        entrypoint: str = "cli",
        model: str = "claude-opus-5-6",
        mode: str = "bypassPermissions",
        effort: str | None = None,
    ) -> None:
        """Create a transcript whose session ran in `self.work_dir`.

        Args:
            session_id: a session id.
            modified: the time that the transcript was last written, in seconds since the epoch.
            end: the records that follow the conversation.
            entrypoint: how the session was started:  "cli" if it is interactive.
            model: a model id.
            mode: a permission mode.
            effort: an effort level, or None to omit it from the transcript.
        """
        cwd = str(self.work_dir)
        records = [
            {"type": "permission-mode", "permissionMode": mode},
            {
                "type": "user",
                "entrypoint": entrypoint,
                "cwd": cwd,
                "message": {"content": "Fix  the\nbug"},
            },
            {
                "type": "assistant",
                "cwd": f"{cwd}/subdirectory",
                "message": {"model": model},
                **({"effort": effort} if effort else {}),
            },
            *end,
        ]
        project = "".join(c if c.isascii() and c.isalnum() else "-" for c in cwd)
        transcript = self.config_dir / "projects" / project / f"{session_id}.jsonl"
        transcript.parent.mkdir(parents=True, exist_ok=True)
        transcript.write_text("".join(json.dumps(record) + "\n" for record in records))
        os.utime(transcript, (modified, modified))

    def make_session_file(self, session_id: str, pid: int, start_time: str | None) -> None:
        """Create the file in which Claude Code records a running session.

        Args:
            session_id: a session id.
            pid: the process id of the session.
            start_time: the time that the process started, in the format of process_start_time.
        """
        file = self.config_dir / "sessions" / f"{pid}.json"
        file.parent.mkdir(parents=True, exist_ok=True)
        file.write_text(json.dumps({"pid": pid, "sessionId": session_id, "procStart": start_time}))

    def dead_ids(self, *, latest: float = DEATH, logged_out: bool = False) -> set[str]:
        """Return the id of each session that the script finds to be dead.

        Args:
            latest: the latest time that the desktop session might have ended.
            logged_out: True if the journal records that the desktop session logged out.

        Returns:
            The id of each session that died at `DEATH`.
        """
        death = restart.SessionEnd(DEATH, latest, logged_out)
        return {session.session_id for session in restart.dead_sessions(START, death)}

    def run_main(
        self, *args: str, failures: Sequence[Exception | None] = ()
    ) -> tuple[int, str, list[list[str]]]:
        """Run the script, without starting any program.

        Args:
            args: the script's command-line arguments.
            failures: for each `ptyxis` command, the exception that running it raises, or None if
                it succeeds.  Each later command succeeds.

        Returns:
            The exit status, the standard output, and each `ptyxis` command that the script would
            run.
        """
        commands: list[list[str]] = []

        def run(command: list[str], **_kwargs: object) -> None:
            """Record a `ptyxis` command, and raise the corresponding exception, if any.

            Args:
                command: a command.
            """
            if command[0] != "ptyxis":
                return
            commands.append(command)
            failure = failures[len(commands) - 1] if len(commands) <= len(failures) else None
            if failure:
                raise failure

        output = io.StringIO()
        with (
            mock.patch.object(sys, "argv", ["restart-dead-claude-sessions.py", *args]),
            mock.patch.object(subprocess, "run", run),
            contextlib.redirect_stdout(output),
            contextlib.redirect_stderr(io.StringIO()),
        ):
            status = restart.main()
        return status, output.getvalue(), commands


class DesktopSessionsTest(RestartTestCase):
    """Tests for desktop_sessions."""

    def ends(self) -> list[Any]:
        """Return the end of each desktop session.

        Returns:
            The `SessionEnd` of each desktop session, or None for a session that has not ended.
        """
        return [session.end for session in restart.desktop_sessions()]

    def test_logout(self) -> None:
        """A session ends when systemd-logind says that it logged out."""
        self.assertEqual(
            self.ends(), [restart.SessionEnd(DEATH, DEATH + 100, logged_out=True), None]
        )

    def test_logout_without_later_login(self) -> None:
        """After the last logout, a process of the session might end at any later time."""
        del self.entries[3]
        self.assertEqual(self.ends(), [restart.SessionEnd(DEATH, math.inf, logged_out=True)])

    def test_delayed_journal(self) -> None:
        """The time of an event is when systemd-logind logged it, not when journald received it."""
        for entry in self.entries:
            time = int(entry["__REALTIME_TIMESTAMP"])
            entry["_SOURCE_REALTIME_TIMESTAMP"] = str(time)
            entry["__REALTIME_TIMESTAMP"] = str(time + 53_000_000)
        self.assertEqual(
            [session.start for session in restart.desktop_sessions()], [START, DEATH + 100]
        )
        self.assertEqual(
            self.ends(), [restart.SessionEnd(DEATH, DEATH + 100, logged_out=True), None]
        )

    def test_power_loss(self) -> None:
        """A session whose end is not in the journal ends between its boot and the next one."""
        del self.entries[1:3]
        self.assertEqual(
            self.ends(), [restart.SessionEnd(DEATH + 5, DEATH + 90, logged_out=False), None]
        )

    def test_other_sessions_are_ignored(self) -> None:
        """A remote login and another user's login are not the user's desktop sessions."""
        self.entries = [
            logind("current", START, login("5", session_type="tty")),
            logind("current", START, login("c1", user="another-user")),
        ]
        self.assertEqual(self.ends(), [])


class DeadSessionsTest(RestartTestCase):
    """Tests for dead_sessions."""

    def test_killed_by_signal(self) -> None:
        """A session that exited at about the time of death is dead."""
        self.make_transcript("before", DEATH - 3, EXIT_RECORDS)
        self.make_transcript("after", DEATH + 5, EXIT_RECORDS)
        self.assertEqual(self.dead_ids(), {"before", "after"})

    def test_killed_without_exiting(self) -> None:
        """A session that never exited is dead, even if it was idle for a long time."""
        self.make_transcript("idle", DEATH - 20_000)
        self.assertEqual(self.dead_ids(), {"idle"})

    def test_killed_before_logout(self) -> None:
        """A session that was killed long before a recorded logout is not dead."""
        self.make_transcript("killed", DEATH - 20_000)
        self.make_transcript("logout", DEATH + 1, EXIT_RECORDS)
        self.assertEqual(self.dead_ids(logged_out=True), {"logout"})

    def test_died_slowly_after_logout(self) -> None:
        """A session that exited between a recorded logout and the next login is dead."""
        self.make_transcript("slow", DEATH + 200, EXIT_RECORDS)
        self.make_transcript("after-login", DEATH + 1000, EXIT_RECORDS)
        self.assertEqual(self.dead_ids(latest=DEATH + 300, logged_out=True), {"slow"})

    def test_written_after_last_journal_entry(self) -> None:
        """After a power loss, a session is dead if it was active after the last journal entry."""
        self.make_transcript("active", DEATH + 200)
        self.make_transcript("exited", DEATH + 200, EXIT_RECORDS)
        self.assertEqual(self.dead_ids(latest=DEATH + 300), {"active"})

    def test_exited_earlier(self) -> None:
        """A session that the user exited before the time of death is not dead."""
        self.make_transcript("exited", DEATH - 300, EXIT_RECORDS)
        self.assertEqual(self.dead_ids(), set())

    def test_resumed_after_exit(self) -> None:
        """A session that was resumed after it exited, and then never exited, is dead."""
        end = [*EXIT_RECORDS, {"type": "user", "message": {"content": "Continue"}}]
        self.make_transcript("resumed", DEATH - 300, end)
        self.assertEqual(self.dead_ids(), {"resumed"})

    def test_resumed_without_prompt(self) -> None:
        """A session that was resumed, but that received no prompt, is dead."""
        end = [*EXIT_RECORDS, {"type": "session-owner"}, {"type": "api-request-route"}]
        self.make_transcript("resumed", DEATH - 300, end)
        self.make_transcript("resumed-and-exited", DEATH - 300, [*end, *EXIT_RECORDS])
        self.assertEqual(self.dead_ids(), {"resumed"})

    def test_outside_desktop_session(self) -> None:
        """A session that was last active before or after the desktop session is not dead."""
        self.make_transcript("earlier", START - 100)
        self.make_transcript("later", DEATH + 1000)
        self.assertEqual(self.dead_ids(), set())

    def test_noninteractive(self) -> None:
        """A session that `claude -p` started is not included."""
        self.make_transcript("print", DEATH, EXIT_RECORDS, entrypoint="sdk-cli")
        self.assertEqual(self.dead_ids(), set())

    def test_entrypoint_changed(self) -> None:
        """A session is interactive if its most recent use was interactive."""
        prompt = {"type": "user", "message": {"content": "Continue"}}
        cli = [{**prompt, "entrypoint": "cli"}, *EXIT_RECORDS]
        sdk_cli = [{**prompt, "entrypoint": "sdk-cli"}, *EXIT_RECORDS]
        self.make_transcript("now-interactive", DEATH, cli, entrypoint="sdk-cli")
        self.make_transcript("now-noninteractive", DEATH, sdk_cli, entrypoint="cli")
        self.assertEqual(self.dead_ids(), {"now-interactive"})

    @unittest.skipUnless(Path("/proc/self/stat").exists(), "requires /proc")
    def test_running(self) -> None:
        """A session that is running is not dead."""
        self.make_transcript("running", DEATH, EXIT_RECORDS)
        pid = os.getpid()
        self.make_session_file("running", pid, restart.process_start_time(pid))
        self.assertEqual(self.dead_ids(), set())

    @unittest.skipUnless(Path("/proc/self/stat").exists(), "requires /proc")
    def test_reused_process_id(self) -> None:
        """A session is dead if a different process now has its process id."""
        self.make_transcript("dead", DEATH, EXIT_RECORDS)
        self.make_session_file("dead", os.getpid(), "1")
        self.assertEqual(self.dead_ids(), {"dead"})


class MainTest(RestartTestCase):
    """Tests for main."""

    def setUp(self) -> None:
        """Create a dead session."""
        super().setUp()
        self.make_transcript("dead", DEATH, EXIT_RECORDS)

    def test_restart(self) -> None:
        """The script resumes the session in its original directory, and sends it a message."""
        status, output, commands = self.run_main()
        self.assertEqual(status, 0)
        self.assertIn(f"dead  {restart.format_time(DEATH)}  {self.work_dir}  (Fix the bug)", output)
        self.assertEqual(len(commands), 1)
        command = commands[0]
        self.assertEqual(command[0], "ptyxis")
        self.assertIn(f"--working-directory={self.work_dir}", command)
        self.assertIn(f"CLAUDE_CONFIG_DIR={self.config_dir}", command)
        claude_args = command[command.index("-ic") + 3 :]
        self.assertEqual(
            claude_args[:-1],
            ["--model", "opus", "--dangerously-skip-permissions", "--resume", "dead"],
        )
        self.assertIn("Continue the work that was interrupted", claude_args[-1])

    def test_no_message(self) -> None:
        """With --no-message, the command ends with the session id."""
        _, _, commands = self.run_main("--no-message")
        self.assertEqual(commands[0][-2:], ["--resume", "dead"])

    def test_model_and_permission_mode(self) -> None:
        """A session resumes with the model and permission mode that it had."""
        self.make_transcript("dead", DEATH, EXIT_RECORDS, model="claude-fable-5-2", mode="plan")
        _, _, commands = self.run_main("--no-message")
        self.assertEqual(
            commands[0][-6:],
            ["--model", "fable", "--permission-mode", "plan", "--resume", "dead"],
        )

    def test_effort(self) -> None:
        """A session resumes with the effort level that it had."""
        self.make_transcript("dead", DEATH, EXIT_RECORDS, effort="max")
        _, _, commands = self.run_main("--no-message")
        command = commands[0]
        self.assertEqual(command[command.index("--effort") + 1], "max")

    def test_failed_restart(self) -> None:
        """If a session cannot be restarted, the script restarts the others and reports failure."""
        self.make_transcript("dead2", DEATH, EXIT_RECORDS)
        self.make_transcript("dead3", DEATH, EXIT_RECORDS)
        failures = [subprocess.CalledProcessError(1, "ptyxis"), FileNotFoundError("ptyxis")]
        status, _, commands = self.run_main("--no-message", failures=failures)
        self.assertEqual(status, 1)
        self.assertEqual({command[-1] for command in commands}, {"dead", "dead2", "dead3"})

    def test_ptyxis_does_not_start(self) -> None:
        """If the Ptyxis service cannot be started, the script restarts nothing."""
        error = subprocess.CalledProcessError(1, "gdbus")
        with mock.patch.object(restart, "start_ptyxis", side_effect=error):
            status, _, commands = self.run_main()
        self.assertEqual((status, commands), (1, []))

    def test_dry_run(self) -> None:
        """With --dry-run, the script lists the session but runs no command."""
        _, output, commands = self.run_main("--dry-run")
        self.assertIn(str(self.work_dir), output)
        self.assertEqual(commands, [])

    def test_pattern(self) -> None:
        """The script restarts only a session whose line of output matches the pattern."""
        self.assertEqual(len(self.run_main(r"work_dir\.\d")[2]), 1)
        self.assertEqual(self.run_main("no-such-directory")[2], [])

    def test_at(self) -> None:
        """With --at, the script uses that time rather than the end of the desktop session."""
        self.make_transcript("later", DEATH + 500, EXIT_RECORDS)
        time = restart.datetime.fromtimestamp(DEATH + 500, tz=restart.UTC).isoformat()
        _, _, commands = self.run_main("--no-message", "--at", time)
        self.assertEqual([command[-1] for command in commands], ["later"])

    def test_missing_directory(self) -> None:
        """If the session's directory no longer exists, the script reports failure."""
        self.work_dir.rmdir()
        status, _, commands = self.run_main()
        self.assertEqual((status, commands), (1, []))


if __name__ == "__main__":
    unittest.main()
