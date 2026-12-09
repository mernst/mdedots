"""Tests for clean-disk-space.py."""

import contextlib
import io
import json
import os
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path
from unittest import mock

SCRIPT_DIRECTORY = Path(__file__).parent
if str(SCRIPT_DIRECTORY) not in sys.path:
    sys.path.insert(0, str(SCRIPT_DIRECTORY))

from script_loader import load_script  # ruff: ignore[module-import-not-at-top-of-file]

clean_disk_space = load_script("clean-disk-space.py")

# A session id, and the name of its session directory as Claude Code 2.1.340 computes it.
SESSION_ID = "7aa8b709-8c91-4d9f-99bf-11f3d62bfe4a"
SESSION_DIR_NAME = "228851375607"


def make_file(path: Path, content: str = "x") -> Path:
    """Create a file, and the directories that contain it.

    Args:
        path: a file to create.
        content: the file's content.

    Returns:
        `path`.
    """
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content)
    return path


def dead_pid() -> int:
    """Return the process id of a process that has exited.

    Returns:
        The process id of a child process that this procedure started and waited for.
    """
    child = subprocess.Popen([sys.executable, "-c", ""])
    child.wait()
    return child.pid


class TempDirTestCase(unittest.TestCase):
    """A test case that runs each test in a fresh temporary directory, `self.tmp`."""

    def setUp(self) -> None:
        """Create the temporary directory, and clear the script's caches."""
        temp_dir = tempfile.TemporaryDirectory()
        self.addCleanup(temp_dir.cleanup)
        self.tmp = Path(temp_dir.name).resolve()
        clean_disk_space.subdirectories.cache_clear()
        clean_disk_space.running_claude_sessions.cache_clear()
        self.addCleanup(clean_disk_space.running_claude_sessions.cache_clear)


class SessionDirNameTest(unittest.TestCase):
    """Tests for session_dir_name."""

    def test_matches_claude_code(self) -> None:
        """The name is the one that Claude Code uses for the session."""
        self.assertEqual(clean_disk_space.session_dir_name(SESSION_ID), SESSION_DIR_NAME)

    def test_has_12_digits(self) -> None:
        """The name has 12 decimal digits, even when the number has leading zeros."""
        for i in range(200):
            name = clean_disk_space.session_dir_name(f"session-{i}")
            self.assertRegex(name, r"\A[0-9]{12}\Z")


class RunningClaudeSessionsTest(TempDirTestCase):
    """Tests for running_claude_sessions."""

    def test_running_sessions(self) -> None:
        """The result contains only the sessions whose processes exist."""
        config = self.tmp / "config"
        make_file(
            config / "sessions" / "1.json",
            json.dumps({"pid": os.getpid(), "sessionId": "running"}),
        )
        make_file(
            config / "sessions" / "2.json",
            json.dumps({"pid": dead_pid(), "sessionId": "exited"}),
        )
        make_file(config / "sessions" / "3.json", "not JSON")
        make_file(config / "sessions" / "4.json", json.dumps(["not", "an", "object"]))
        make_file(config / "sessions" / "5.json", json.dumps({"pid": os.getpid()}))
        with mock.patch.object(clean_disk_space, "claude_config_dirs", return_value=[config]):
            self.assertEqual(clean_disk_space.running_claude_sessions(), {"running"})

    def test_pid_domain_and_start_time(self) -> None:
        """A record from another PID domain is running; one with a reused PID is not."""
        config = self.tmp / "config"
        local = "linux:local-machine:pid:[1]"
        start = clean_disk_space.process_start_time(os.getpid())
        records = {
            "same-start": {"pid": os.getpid(), "pidDomain": local, "procStart": start},
            "other-start": {"pid": os.getpid(), "pidDomain": local, "procStart": "1"},
            "other-machine": {
                "pid": dead_pid(),
                "pidDomain": "linux:other-machine:pid:[1]",
                "procStart": "1",
            },
            "same-machine-exited": {"pid": dead_pid(), "pidDomain": local},
        }
        for i, (session_id, record) in enumerate(records.items()):
            make_file(
                config / "sessions" / f"{i}.json", json.dumps({**record, "sessionId": session_id})
            )
        with (
            mock.patch.object(clean_disk_space, "claude_config_dirs", return_value=[config]),
            mock.patch.object(clean_disk_space, "local_pid_domain", return_value=local),
        ):
            self.assertEqual(
                clean_disk_space.running_claude_sessions(), {"same-start", "other-machine"}
            )

    def test_no_config_dir(self) -> None:
        """A configuration directory that does not exist records no sessions."""
        with mock.patch.object(
            clean_disk_space, "claude_config_dirs", return_value=[self.tmp / "missing"]
        ):
            self.assertEqual(clean_disk_space.running_claude_sessions(), frozenset())


class CleanClaudeSessionsTest(TempDirTestCase):
    """Tests for the cleaning of Claude Code's directory of session directories."""

    def setUp(self) -> None:
        """Create a TMPDIR whose "s" directory holds several session directories."""
        super().setUp()
        self.tmpdir = self.tmp / "claude-1000"
        sessions = self.tmpdir / "s"
        # Each directory below changed before the cutoff, unless a file in it has a
        # modification time after the cutoff.
        self.cutoff = time.time() + 1000
        self.stale = sessions / "000000000001"
        make_file(self.stale / "scratchpad" / "big.log")
        make_file(self.stale / "stray.txt")
        self.recent = sessions / "000000000002"
        recent_file = make_file(self.recent / "scratchpad" / "notes.txt")
        os.utime(recent_file, (self.cutoff + 1000, self.cutoff + 1000))
        self.running = sessions / SESSION_DIR_NAME
        make_file(self.running / "scratchpad" / "notes.txt")
        self.other_name = sessions / "not-a-session"
        make_file(self.other_name / "file.txt")

    def clean(self, running_sessions: set[str], claude_running: bool, dry_run: bool = False) -> str:
        """Run clean_tmpdir on `self.tmpdir`.

        Args:
            running_sessions: ids of the sessions that are running.
            claude_running: true if a Claude Code process is running.
            dry_run: true if the directories should be reported, but not deleted.

        Returns:
            What clean_tmpdir printed to standard error.
        """
        command_lines = [["/usr/bin/claude", "--resume"]] if claude_running else [["bash"]]
        stderr = io.StringIO()
        with (
            mock.patch.object(
                clean_disk_space,
                "running_claude_sessions",
                return_value=frozenset(running_sessions),
            ),
            mock.patch.object(
                clean_disk_space, "process_command_lines", return_value=command_lines
            ),
            contextlib.redirect_stdout(io.StringIO()),
            contextlib.redirect_stderr(stderr),
        ):
            self.assertTrue(clean_disk_space.clean_tmpdir(self.tmpdir, self.cutoff, 0, dry_run))
        return stderr.getvalue()

    def test_deletes_only_stale_sessions_that_are_not_running(self) -> None:
        """A stale session directory is deleted, unless its session is running."""
        self.clean({SESSION_ID}, claude_running=True)
        self.assertFalse(self.stale.exists())
        self.assertTrue(self.recent.exists())
        self.assertTrue(self.running.exists())
        self.assertTrue(self.other_name.exists())

    def test_dry_run(self) -> None:
        """A dry run deletes nothing."""
        self.clean({SESSION_ID}, claude_running=True, dry_run=True)
        self.assertTrue(self.stale.exists())

    def test_no_running_session_matches(self) -> None:
        """If Claude Code runs but no running session has a directory, nothing is deleted."""
        stderr = self.clean({"some-other-session"}, claude_running=True)
        self.assertIn("Not cleaning", stderr)
        self.assertTrue(self.stale.exists())
        self.assertTrue(self.running.exists())

    def test_claude_not_running(self) -> None:
        """If no Claude Code process runs, each stale session directory is deleted."""
        self.clean(set(), claude_running=False)
        self.assertFalse(self.stale.exists())
        self.assertFalse(self.running.exists())
        self.assertTrue(self.recent.exists())


class CleanClaudeProjectTest(TempDirTestCase):
    """Tests for the cleaning of Claude Code project subdirectories."""

    def test_project_subdirectory(self) -> None:
        """Stale scratchpads of sessions that are not running are deleted."""
        tmpdir = self.tmp / "claude-1000"
        project_dir = self.tmp / "my.project"
        project_dir.mkdir()
        project = tmpdir / clean_disk_space.encode(str(project_dir))
        stale = make_file(project / "stale-session" / "scratchpad" / "file").parent
        tasks = make_file(project / "stale-session" / "tasks" / "file").parent
        running = make_file(project / SESSION_ID / "scratchpad" / "file").parent
        missing_project = make_file(
            tmpdir / clean_disk_space.encode(str(self.tmp / "missing")) / "s1" / "tasks" / "f"
        ).parents[2]
        with (
            mock.patch.object(
                clean_disk_space, "running_claude_sessions", return_value=frozenset({SESSION_ID})
            ),
            contextlib.redirect_stdout(io.StringIO()),
        ):
            self.assertTrue(clean_disk_space.clean_tmpdir(tmpdir, time.time() + 1000, 0, False))
        self.assertFalse(stale.exists())
        self.assertTrue(tasks.exists())
        self.assertTrue(running.exists())
        self.assertFalse(missing_project.exists())


class CorrespondsToDirectoryTest(TempDirTestCase):
    """Tests for corresponds_to_directory."""

    def test_existing_directory(self) -> None:
        """The encoding of an existing directory corresponds to it."""
        directory = self.tmp / "a.b" / "c_d"
        directory.mkdir(parents=True)
        self.assertTrue(
            clean_disk_space.corresponds_to_directory(clean_disk_space.encode(str(directory)))
        )

    def test_missing_directory(self) -> None:
        """The encoding of a directory that does not exist corresponds to nothing."""
        (self.tmp / "a").mkdir()
        name = clean_disk_space.encode(str(self.tmp / "a" / "missing"))
        self.assertFalse(clean_disk_space.corresponds_to_directory(name))

    def test_file(self) -> None:
        """The encoding of a file that is not a directory corresponds to nothing."""
        make_file(self.tmp / "file")
        name = clean_disk_space.encode(str(self.tmp / "file"))
        self.assertFalse(clean_disk_space.corresponds_to_directory(name))

    def test_truncated(self) -> None:
        """A truncated name corresponds to a directory whose encoding it starts."""
        directory = self.tmp
        while len(clean_disk_space.encode(str(directory))) <= clean_disk_space.MAX_ENCODED_LENGTH:
            directory /= "subdirectory"
        directory.mkdir(parents=True)
        encoded = clean_disk_space.encode(str(directory))
        name = encoded[: clean_disk_space.MAX_ENCODED_LENGTH] + "-1a2b3c"
        self.assertTrue(clean_disk_space.corresponds_to_directory(name))
        missing = clean_disk_space.encode(str(self.tmp / "missing")) + "-" * 300
        self.assertFalse(clean_disk_space.corresponds_to_directory(missing))


class BuildOutputCandidatesTest(TempDirTestCase):
    """Tests for build_output_candidates."""

    def test_candidates(self) -> None:
        """The candidates are the shallow build directories of each working copy."""
        root = self.tmp
        project = root / "group" / "project"
        (project / ".git").mkdir(parents=True)
        (project / "build").mkdir()
        (project / "sub" / "target").mkdir(parents=True)
        (project / "sub" / "build" / "inner" / "build").mkdir(parents=True)
        (project / "a" / "b" / "c" / "build").mkdir(parents=True)
        (project / "node_modules" / "build").mkdir(parents=True)
        (project / "repo-named-build" / "build" / ".git").mkdir(parents=True)
        clone = project / "clone"
        clone.mkdir()
        make_file(clone / ".git", "gitdir: elsewhere")
        (clone / "target").mkdir()
        (root / "not-a-working-copy" / "build").mkdir(parents=True)
        candidates = clean_disk_space.build_output_candidates(root)
        self.assertEqual(
            {key: sorted(value) for key, value in candidates.items()},
            {
                project: [project / "build", project / "sub" / "build", project / "sub" / "target"],
                clone: [clone / "target"],
            },
        )


class IgnoredAndUntrackedTest(TempDirTestCase):
    """Tests for ignored_and_untracked."""

    def git(self, *args: str) -> None:
        """Run git in `self.tmp`.

        Args:
            *args: the arguments to git.
        """
        subprocess.run(["git", "-C", str(self.tmp), *args], check=True, capture_output=True)

    def test_ignored_and_untracked(self) -> None:
        """The result is the directories that git ignores and that hold no tracked file."""
        self.git("init", "--quiet")
        make_file(self.tmp / ".gitignore", "build/\ntarget/\n")
        ignored = make_file(self.tmp / "build" / "out.class").parent
        tracked = make_file(self.tmp / "target" / "keep").parent
        self.git("add", "--force", "target/keep")
        unignored = make_file(self.tmp / "out" / "out.class").parent
        self.assertEqual(
            clean_disk_space.ignored_and_untracked(self.tmp, [ignored, tracked, unignored]),
            [ignored],
        )

    def test_not_a_working_copy(self) -> None:
        """Outside a git working copy directory, the result is empty."""
        directory = make_file(self.tmp / "build" / "out.class").parent
        with mock.patch.dict(os.environ, {"GIT_CEILING_DIRECTORIES": str(self.tmp.parent)}):
            self.assertEqual(clean_disk_space.ignored_and_untracked(self.tmp, [directory]), [])


if __name__ == "__main__":
    unittest.main()
