"""Tests for build-slot."""

import contextlib
import fcntl
import io
import json
import os
import pty
import select
import signal
import subprocess
import sys
import tempfile
import textwrap
import threading
import time
import unittest
from collections.abc import Callable, Sequence
from pathlib import Path
from typing import Any
from unittest import mock

SCRIPT_DIRECTORY = Path(__file__).parent
if str(SCRIPT_DIRECTORY) not in sys.path:
    sys.path.insert(0, str(SCRIPT_DIRECTORY))

from script_loader import load_script  # ruff: ignore[module-import-not-at-top-of-file]

build_slot = load_script("build-slot")

SCRIPT = SCRIPT_DIRECTORY / "build-slot"

COUNT_SIGINTS = textwrap.dedent("""\
    import signal, sys, time
    count = 0
    def handle(signum, frame):
        global count
        count += 1
    signal.signal(signal.SIGINT, handle)
    print("ready", flush=True)
    deadline = time.monotonic() + 1.5
    while time.monotonic() < deadline:
        time.sleep(0.05)
    with open(sys.argv[1], "w") as f:
        f.write(str(count))
""")
"""A Python program that writes, to the file that its argument names, how many SIGINTs it got."""


def signal_setup(ignored: Sequence[signal.Signals] = ()) -> Callable[[], None]:
    """Return a function that sets the signal actions of a child process.

    The child process gets the default action for each signal that build-slot forwards, even if
    the test runs in the background, where SIGINT is ignored.

    Args:
        ignored: a sequence of signals that the child process ignores

    Returns:
        a function for the preexec_fn argument of subprocess.Popen
    """

    def setup() -> None:
        for signum in build_slot.FORWARDED_SIGNALS:
            signal.signal(signum, signal.SIG_IGN if signum in ignored else signal.SIG_DFL)

    return setup


class SettingsTest(unittest.TestCase):
    """Tests of reading the settings."""

    def test_defaults(self):
        """Unset and empty variables give the defaults."""
        settings = build_slot.Settings.from_environment({"BUILD_SLOTS": ""})
        self.assertEqual(settings.slots, 6)
        self.assertEqual(settings.min_free_mb, 10000)
        self.assertEqual(settings.pressure_limit_percent, 5)
        self.assertEqual(settings.reserve_mb, 10000)
        self.assertEqual(settings.growth_seconds, 300)
        self.assertEqual(settings.worker_mb, 1500)
        self.assertEqual(settings.lock_dir, Path(f"/tmp/build-slots-{os.geteuid()}"))

    def test_invalid_values(self):
        """A value that is not a canonical integer, or that is too small, is rejected."""
        for name, value in [
            ("BUILD_SLOTS", "0"),
            ("BUILD_SLOTS", "08"),
            ("BUILD_MIN_FREE_MB", "10G"),
            ("BUILD_PRESSURE_LIMIT", "5%"),
            ("BUILD_GROWTH_SECONDS", "-1"),
            ("BUILD_GROWTH_SECONDS", "1" * 20),
            ("BUILD_WORKER_MB", "0"),
        ]:
            with self.subTest(name=name, value=value), self.assertRaises(build_slot.SettingsError):
                build_slot.Settings.from_environment({name: value})

    def test_relative_lock_dir(self):
        """A relative lock directory is rejected."""
        with self.assertRaises(build_slot.SettingsError):
            build_slot.Settings.from_environment({"BUILD_SLOT_LOCK_DIR": "locks"})


class MemoryTest(unittest.TestCase):
    """Tests of parsing the memory statistics."""

    def test_mem_available_mb(self):
        """MemAvailable is converted from kB to MB."""
        meminfo = "MemTotal:       65536000 kB\nMemAvailable:   20480000 kB\n"
        self.assertEqual(build_slot.mem_available_mb(meminfo), 20000)
        self.assertIsNone(build_slot.mem_available_mb("MemTotal:  1 kB\n"))

    def test_memory_pressure_percent(self):
        """The "some avg10" value is rounded down."""
        pressure = (
            "some avg10=7.89 avg60=1.00 avg300=0.50 total=1234\n"
            "full avg10=3.00 avg60=0.00 avg300=0.00 total=99\n"
        )
        self.assertEqual(build_slot.memory_pressure_percent(pressure), 7)
        self.assertEqual(build_slot.memory_pressure_percent(""), 0)

    def test_no_pressure_file(self):
        """The memory pressure is treated as 0 if the kernel does not report it."""
        with mock.patch.object(Path, "read_text", side_effect=FileNotFoundError):
            self.assertIsNone(build_slot.pressure_reason(1))


class ReservationTest(unittest.TestCase):
    """Tests of computing how much memory to reserve, and of limiting Gradle's workers."""

    def test_reservation_mb(self):
        """A reservation shrinks as the command uses memory and as time passes."""
        settings = build_slot.Settings.from_environment({})
        for used_mb, age_seconds, expected in [
            (0, 0, 10000),
            (0, -5, 10000),
            (4000, 0, 6000),
            (0, 150, 5000),
            # The smaller of 6000 and 5000, not their combination.
            (4000, 150, 5000),
            (8000, 150, 2000),
            (20000, 0, 0),
            (0, 300, 0),
        ]:
            with self.subTest(used_mb=used_mb, age_seconds=age_seconds):
                self.assertEqual(
                    build_slot.reservation_mb(settings, used_mb, age_seconds), expected
                )

    def test_no_reservation(self):
        """If BUILD_GROWTH_SECONDS is 0, no memory is reserved."""
        settings = build_slot.Settings.from_environment({"BUILD_GROWTH_SECONDS": "0"})
        self.assertEqual(build_slot.reservation_mb(settings, 0, 0), 0)

    def test_limited_gradle_opts(self):
        """GRADLE_OPTS changes only if the limit is new and is less than Gradle's default."""
        with mock.patch.object(os, "sched_getaffinity", return_value=set(range(16))):
            limit = build_slot.limited_gradle_opts
            self.assertEqual(limit("", 6), "-Dorg.gradle.workers.max=6")
            self.assertEqual(limit("-Xmx64m", 6), "-Xmx64m -Dorg.gradle.workers.max=6")
            self.assertIsNone(limit("-Dorg.gradle.workers.max=9", 6))
            self.assertIsNone(limit("", 16))


class LockDirTest(unittest.TestCase):
    """Tests of the lock directory checks and of admission."""

    def setUp(self):
        """Create a temporary lock directory."""
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.lock_dir = Path(temporary.name) / "locks"
        self.settings = build_slot.Settings(
            slots=2,
            min_free_mb=0,
            pressure_limit_percent=101,
            reserve_mb=0,
            growth_seconds=600,
            worker_mb=1,
            lock_dir=self.lock_dir,
        )

    def hold(self, name: str) -> None:
        """Lock the given file in the lock directory until the test ends.

        Args:
            name: a lock file's name, such as "slot1.lock"
        """
        fd = os.open(self.lock_dir / name, os.O_WRONLY | os.O_CREAT, 0o600)
        self.addCleanup(os.close, fd)
        fcntl.flock(fd, fcntl.LOCK_EX)

    def admit(self) -> Any:
        """Return the result of try_admit, closing the file descriptors of an admission.

        Returns:
            the result of try_admit
        """
        result = build_slot.try_admit(self.settings, admit_timeout=0.3)
        if isinstance(result, build_slot.Admission):
            os.close(result.admit_fd)
            os.close(result.slot_fd)
        return result

    def test_rejects_symbolic_link(self):
        """A symbolic link in the lock directory is rejected."""
        build_slot.prepare_lock_dir(self.lock_dir)
        (self.lock_dir / "slot1.lock").symlink_to("/etc/passwd")
        with self.assertRaises(build_slot.LockDirError):
            build_slot.prepare_lock_dir(self.lock_dir)

    def test_rejects_lock_dir_symbolic_link(self):
        """A lock directory that is a symbolic link is rejected."""
        self.lock_dir.symlink_to(self.lock_dir.parent)
        with self.assertRaises(build_slot.LockDirError):
            build_slot.prepare_lock_dir(self.lock_dir)

    def test_makes_lock_dir_private(self):
        """The lock directory is accessible only to its owner."""
        self.lock_dir.mkdir(mode=0o777)
        self.lock_dir.chmod(0o777)
        build_slot.prepare_lock_dir(self.lock_dir)
        self.assertEqual(self.lock_dir.stat().st_mode & 0o777, 0o700)

    def test_rejects_directory_of_other_things_without_changing_it(self):
        """A lock directory that holds a subdirectory is rejected and keeps its permissions."""
        self.lock_dir.mkdir(mode=0o755)
        self.lock_dir.chmod(0o755)
        (self.lock_dir / "subdirectory").mkdir()
        with self.assertRaises(build_slot.LockDirError):
            build_slot.prepare_lock_dir(self.lock_dir)
        self.assertEqual(self.lock_dir.stat().st_mode & 0o777, 0o755)

    def test_admits_into_first_free_slot(self):
        """A command is admitted into the first free slot."""
        build_slot.prepare_lock_dir(self.lock_dir)
        self.hold("slot1.lock")
        result = self.admit()
        assert isinstance(result, build_slot.Admission)
        self.assertEqual(result.slot, 2)

    def test_all_slots_in_use(self):
        """No command is admitted while every slot is in use."""
        build_slot.prepare_lock_dir(self.lock_dir)
        self.hold("slot1.lock")
        self.hold("slot2.lock")
        self.assertEqual(self.admit(), build_slot.Reason("slots", "all 2 slots are in use"))

    def hold_admission(self, pid: int) -> None:
        """Lock the admission lock file until the test ends, as the given process would.

        Args:
            pid: a process id, such as 12345, to write into the admission lock file
        """
        self.hold("admit.lock")
        (self.lock_dir / "admit.lock").write_text(f"{pid}\n", encoding="utf-8")

    def test_admission_lock_held(self):
        """No command is admitted while another process holds the admission lock."""
        build_slot.prepare_lock_dir(self.lock_dir)
        self.hold_admission(os.getpid())
        self.assertEqual(
            self.admit(),
            build_slot.Reason(
                "admission", f"build-slot process {os.getpid()} holds the admission lock"
            ),
        )

    def test_admission_lock_held_by_stopped_process(self):
        """The reason says that the process that holds the admission lock is stopped."""
        build_slot.prepare_lock_dir(self.lock_dir)
        holder = subprocess.Popen(["sleep", "30"])
        self.addCleanup(holder.wait)
        self.addCleanup(holder.kill)
        holder.send_signal(signal.SIGSTOP)
        deadline = time.monotonic() + 5
        while build_slot.process_stat_fields(holder.pid)[0] != "T":
            self.assertLess(time.monotonic(), deadline)
            time.sleep(0.05)
        self.hold_admission(holder.pid)
        message = f"build-slot process {holder.pid}, which holds the admission lock, is stopped"
        self.assertEqual(self.admit(), build_slot.Reason("admission", message))

    def test_records_process_id(self):
        """Taking a slot writes this process's id into the admission lock file."""
        build_slot.prepare_lock_dir(self.lock_dir)
        (self.lock_dir / "admit.lock").write_text("999999999\n", encoding="utf-8")
        self.assertIsInstance(self.admit(), build_slot.Admission)
        admit_lock = (self.lock_dir / "admit.lock").read_text(encoding="utf-8")
        self.assertEqual(admit_lock, f"{os.getpid()}\n")

    def test_memory_checked_only_while_a_slot_is_busy(self):
        """Memory is checked while another slot is busy, but not while no slot is busy."""
        build_slot.prepare_lock_dir(self.lock_dir)
        self.settings = self.settings._replace(min_free_mb=10**9)
        self.assertIsInstance(self.admit(), build_slot.Admission)
        self.hold("slot1.lock")
        result = self.admit()
        assert isinstance(result, build_slot.Reason)
        self.assertEqual(result.kind, "memory")

    def test_pressure_checked_only_while_a_slot_is_busy(self):
        """The memory pressure is checked while another slot is busy, but not while none is."""
        build_slot.prepare_lock_dir(self.lock_dir)
        # No memory pressure is below 0%.
        self.settings = self.settings._replace(pressure_limit_percent=0)
        self.assertIsInstance(self.admit(), build_slot.Admission)
        self.hold("slot1.lock")
        result = self.admit()
        assert isinstance(result, build_slot.Reason)
        self.assertEqual(result.kind, "pressure")

    def admit_with_memory(self, available_mb: int, cpus: int = 16) -> Any:
        """Return the result of try_admit on a machine that has the default memory settings.

        Args:
            available_mb: the memory that is available, in MB
            cpus: the number of CPUs

        Returns:
            the result of try_admit
        """
        self.settings = build_slot.Settings.from_environment(
            {"BUILD_SLOT_LOCK_DIR": str(self.lock_dir), "BUILD_PRESSURE_LIMIT": "101"}
        )
        with (
            mock.patch.object(build_slot, "mem_available_mb", return_value=available_mb),
            mock.patch.object(os, "sched_getaffinity", return_value=set(range(cpus))),
        ):
            return self.admit()

    def test_idle_machine_admits_several_commands(self):
        """With 57 GB available, 5 commands start at once, and the first 3 can use every CPU."""
        build_slot.prepare_lock_dir(self.lock_dir)
        workers = []
        for slot in [1, 2, 3, 4, 5]:
            result = self.admit_with_memory(57000)
            assert isinstance(result, build_slot.Admission)
            self.assertEqual(result.slot, slot)
            workers.append(result.workers)
            self.hold(f"slot{slot}.lock")
        self.assertEqual(workers[:3], [16, 16, 16])
        self.assertIn(workers[3], [11, 12])
        self.assertIn(workers[4], [4, 5])
        result = self.admit_with_memory(57000)
        assert isinstance(result, build_slot.Reason)
        self.assertEqual(result.kind, "memory")

    def test_reservation_ends(self):
        """No memory is reserved for a command that has run for a long time."""
        build_slot.prepare_lock_dir(self.lock_dir)
        self.hold("slot1.lock")
        self.assertIsInstance(self.admit_with_memory(20000), build_slot.Reason)
        old = time.time() - 600
        os.utime(self.lock_dir / "slot1.lock", (old, old))
        result = self.admit_with_memory(20000)
        assert isinstance(result, build_slot.Admission)
        self.assertEqual(result.workers, 6)

    def test_workers_of_only_command(self):
        """While no slot is busy, a command gets at least 4 workers, or 1 per CPU if fewer."""
        build_slot.prepare_lock_dir(self.lock_dir)
        for available_mb, cpus, workers in [(1000, 16, 4), (1000, 2, 2), (50000, 2, 2)]:
            with self.subTest(available_mb=available_mb, cpus=cpus):
                result = self.admit_with_memory(available_mb, cpus)
                assert isinstance(result, build_slot.Admission)
                self.assertEqual(result.workers, workers)

    def test_taking_slot_erases_previous_process_id(self):
        """Taking a slot erases the process id of the slot's previous command."""
        build_slot.prepare_lock_dir(self.lock_dir)
        (self.lock_dir / "slot1.lock").write_text("999999999\n", encoding="utf-8")
        self.assertIsInstance(self.admit(), build_slot.Admission)
        self.assertEqual((self.lock_dir / "slot1.lock").read_text(encoding="utf-8"), "")

    def test_touches_lock_files(self):
        """Taking a slot marks its lock file and the admission lock file as modified."""
        build_slot.prepare_lock_dir(self.lock_dir)
        old = time.time() - 20 * 24 * 60 * 60
        for name in ["admit.lock", "slot1.lock"]:
            (self.lock_dir / name).touch()
            os.utime(self.lock_dir / name, (old, old))
        self.assertIsInstance(self.admit(), build_slot.Admission)
        for name in ["admit.lock", "slot1.lock"]:
            self.assertGreater((self.lock_dir / name).stat().st_mtime, time.time() - 60)

    def test_lock_of_deleted_file_is_not_taken(self):
        """A lock file that is deleted and re-created while a process waits for it is relocked."""
        build_slot.prepare_lock_dir(self.lock_dir)
        path = self.lock_dir / "admit.lock"
        old_fd = os.open(path, os.O_WRONLY | os.O_CREAT, 0o600)
        fcntl.flock(old_fd, fcntl.LOCK_EX)
        results: list[int | None] = []
        waiter = threading.Thread(
            target=lambda: results.append(build_slot.lock_with_timeout(path, 2))
        )
        waiter.start()
        time.sleep(0.3)
        # The file is deleted, another process locks a new file that has the same name, and the
        # process that held the old file's lock exits.
        path.unlink()
        self.hold("admit.lock")
        os.close(old_fd)
        waiter.join()
        if results[0] is not None:
            os.close(results[0])
        self.assertIsNone(results[0])


class ForwarderTest(unittest.TestCase):
    """Tests of sending signals to COMMAND."""

    def test_signal_that_cannot_be_sent(self):
        """A signal that cannot be sent to COMMAND, which runs as another user, is reported."""
        if Path("/proc/1").stat().st_uid == os.geteuid():
            self.skipTest("this user owns process 1")
        forwarder = build_slot.Forwarder(1)
        stderr = io.StringIO()
        with contextlib.redirect_stderr(stderr):
            forwarder.handle(signal.SIGCONT, None)
        self.assertEqual(forwarder.received, {signal.SIGCONT})
        self.assertIn("build-slot: cannot send SIGCONT to COMMAND", stderr.getvalue())


class RunCommandTest(unittest.TestCase):
    """Tests of run_command."""

    def test_process_id_cannot_be_written(self):
        """build-slot waits for the command even if the command's process id cannot be written."""
        admit_fd = os.open(os.devnull, os.O_WRONLY)
        # Each write to /dev/full fails with ENOSPC, like a write to a full file system.
        slot_fd = os.open("/dev/full", os.O_WRONLY)
        self.addCleanup(os.close, slot_fd)
        admission = build_slot.Admission(1, admit_fd, slot_fd, 1)
        with self.assertRaises(SystemExit) as raised:
            build_slot.run_command(["sh", "-c", "exit 3"], admission, [], False)
        self.assertEqual(raised.exception.code, 3)


class CommandTest(unittest.TestCase):
    """Tests that run build-slot."""

    def setUp(self):
        """Create a temporary lock directory, and set build-slot's environment."""
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.directory = Path(temporary.name)
        self.env = os.environ | {
            "BUILD_SLOT_LOCK_DIR": str(self.directory / "locks"),
            "BUILD_SLOTS": "6",
            "BUILD_MIN_FREE_MB": "0",
            "BUILD_PRESSURE_LIMIT": "101",
            "BUILD_RESERVE_MB": "0",
            "BUILD_WORKER_MB": "1",
        }

    def run_build_slot(self, *command: str, stdin: str = "") -> subprocess.CompletedProcess[str]:
        """Run build-slot with the given command, and wait for it to exit.

        Args:
            *command: a command and its arguments
            stdin: the standard input

        Returns:
            the completed process
        """
        return subprocess.run(
            [str(SCRIPT), *command],
            env=self.env,
            input=stdin,
            capture_output=True,
            text=True,
            timeout=30,
            check=False,
            preexec_fn=signal_setup(),
            # Outside the terminal's foreground process group, as when the tests run from a
            # terminal, build-slot forwards SIGINT and SIGQUIT.
            process_group=0,
        )

    def start(self, *command: str, ignored: Sequence[signal.Signals] = ()) -> subprocess.Popen[str]:
        """Start build-slot with the given command.

        Args:
            *command: a command and its arguments
            ignored: the signals that build-slot ignores when it starts

        Returns:
            the build-slot process
        """
        process = subprocess.Popen(
            [str(SCRIPT), *command],
            env=self.env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            preexec_fn=signal_setup(ignored),  # ruff: ignore[subprocess-popen-preexec-fn]
            process_group=0,
        )
        self.addCleanup(process.wait)
        self.addCleanup(process.kill)
        self.addCleanup(lambda: process.stdout and process.stdout.close())
        self.addCleanup(lambda: process.stderr and process.stderr.close())
        return process

    def start_ready(
        self, *command: str, ignored: Sequence[signal.Signals] = ()
    ) -> subprocess.Popen[str]:
        """Start build-slot with the given command, and wait until it prints "ready".

        Args:
            *command: a command, which prints "ready" when it is ready, and its arguments
            ignored: the signals that build-slot ignores when it starts

        Returns:
            the build-slot process
        """
        process = self.start(*command, ignored=ignored)
        assert process.stdout is not None
        self.assertEqual(process.stdout.readline(), "ready\n")
        return process

    def test_exit_status(self):
        """build-slot exits with the command's exit status."""
        result = self.run_build_slot("sh", "-c", "exit 3")
        self.assertEqual(result.returncode, 3)
        self.assertRegex(result.stderr, r"^build-slot: got slot 1 of 6 at ")

    def test_stdin_and_arguments(self):
        """The command gets build-slot's standard input and its arguments, even "-n"."""
        result = self.run_build_slot(
            "sh", "-c", 'cat; printf "%s\\n" "$*"', "sh", "-n", "a b", stdin="hi\n"
        )
        self.assertEqual(result.returncode, 0)
        self.assertEqual(result.stdout, "hi\n-n a b\n")

    def test_dollar_signs_in_arguments(self):
        """The command gets arguments that contain "$" unchanged."""
        result = self.run_build_slot(
            "printf", "%s|", "$$", "${HOME}/x", "$1", "$(CC)", "$NO_SUCH_VARIABLE"
        )
        self.assertEqual(result.returncode, 0)
        self.assertEqual(result.stdout, "$$|${HOME}/x|$1|$(CC)|$NO_SUCH_VARIABLE|")

    def test_script_without_interpreter_line(self):
        """An executable script that has no "#!" line runs as a shell script."""
        script = self.directory / "no-interpreter-line"
        script.write_text('echo "hi $1"\nexit 4\n', encoding="utf-8")
        script.chmod(0o755)
        result = self.run_build_slot(str(script), "there")
        self.assertEqual(result.returncode, 4)
        self.assertEqual(result.stdout, "hi there\n")

    def test_command_in_path_not_executable(self):
        """A command that is in $PATH but is not executable gives status 126."""
        bin_dir = self.directory / "bin"
        bin_dir.mkdir()
        (bin_dir / "not-executable-for-build-slot").write_text("echo hi\n", encoding="utf-8")
        self.env["PATH"] = f"{bin_dir}:{self.env['PATH']}"
        result = self.run_build_slot("not-executable-for-build-slot")
        self.assertEqual(result.returncode, 126)
        self.assertIn("Permission denied", result.stderr)

    def test_command_not_found(self):
        """A command that does not exist gives status 127."""
        result = self.run_build_slot("no-such-command-for-build-slot")
        self.assertEqual(result.returncode, 127)
        self.assertIn("No such file or directory", result.stderr)

    def test_command_not_executable(self):
        """A command that is not executable gives status 126."""
        script = self.directory / "not-executable"
        script.write_text("echo hi\n", encoding="utf-8")
        result = self.run_build_slot(str(script))
        self.assertEqual(result.returncode, 126)

    def test_usage(self):
        """With no command, build-slot prints its usage and exits with status 2."""
        result = self.run_build_slot()
        self.assertEqual(result.returncode, 2)
        self.assertIn("Usage:  build-slot COMMAND", result.stderr)

    def test_invalid_setting(self):
        """An invalid setting gives status 2."""
        self.env["BUILD_SLOTS"] = "0"
        result = self.run_build_slot("true")
        self.assertEqual(result.returncode, 2)
        self.assertIn("BUILD_SLOTS", result.stderr)

    def test_next_command_does_not_wait(self):
        """If memory permits, a command is admitted immediately after another one starts."""
        first = self.start_ready("sh", "-c", "echo ready; sleep 4")
        start = time.monotonic()
        result = self.run_build_slot("true")
        self.assertLess(time.monotonic() - start, 3)
        self.assertEqual(result.returncode, 0)
        self.assertIn("got slot 2 of 6", result.stderr)
        self.assertEqual(first.wait(timeout=10), 0)

    def test_records_command_process_id(self):
        """The slot's lock file contains the process id of the command."""
        process = self.start_ready("sh", "-c", "echo ready; echo $$; sleep 1")
        assert process.stdout is not None
        pid = process.stdout.readline()
        slot_lock = self.directory / "locks" / "slot1.lock"
        self.assertEqual(slot_lock.read_text(encoding="utf-8"), pid)

    def test_limits_gradle_workers(self):
        """The command's GRADLE_OPTS limits the number of workers if memory is scarce."""
        if len(os.sched_getaffinity(0)) <= build_slot.MIN_WORKERS:
            self.skipTest("Gradle's default is no greater than the smallest limit")
        self.env["BUILD_MIN_FREE_MB"] = "999999999"
        self.env["GRADLE_OPTS"] = "-Xmx64m"
        result = self.run_build_slot("sh", "-c", 'echo "$GRADLE_OPTS"')
        self.assertEqual(result.stdout, "-Xmx64m -Dorg.gradle.workers.max=4\n")
        self.assertIn("; a Gradle build is limited to 4 workers\n", result.stderr)

    def test_does_not_limit_gradle_workers(self):
        """The command's GRADLE_OPTS is unchanged if memory is plentiful."""
        self.env["GRADLE_OPTS"] = "-Xmx64m"
        result = self.run_build_slot("sh", "-c", 'echo "$GRADLE_OPTS"')
        self.assertEqual(result.stdout, "-Xmx64m\n")
        self.assertNotIn("workers", result.stderr)

    def test_waiting_signal_kills(self):
        """A signal that arrives while build-slot waits for a slot kills it promptly."""
        self.env["BUILD_SLOTS"] = "1"
        lock_dir = self.directory / "locks"
        build_slot.prepare_lock_dir(lock_dir)
        fd = os.open(lock_dir / "slot1.lock", os.O_WRONLY | os.O_CREAT, 0o600)
        self.addCleanup(os.close, fd)
        fcntl.flock(fd, fcntl.LOCK_EX)
        process = self.start("true")
        assert process.stderr is not None
        self.assertIn("all 1 slots are in use", process.stderr.readline())
        process.send_signal(signal.SIGTERM)
        self.assertEqual(process.wait(timeout=5), -signal.SIGTERM)

    def test_signals_are_forwarded(self):
        """build-slot sends SIGHUP, SIGINT, and SIGTERM to the command and dies from them."""
        for signum in [signal.SIGHUP, signal.SIGINT, signal.SIGTERM]:
            with self.subTest(signal=signum.name):
                process = self.start_ready("sh", "-c", "echo ready; exec sleep 10")
                process.send_signal(signum)
                self.assertEqual(process.wait(timeout=5), -signum)

    def test_sigint_is_never_lost(self):
        """A SIGINT at any moment kills build-slot promptly, even as Python or COMMAND starts."""
        for attempt in range(40):
            process = self.start("sleep", "10")
            time.sleep(attempt * 0.002)
            process.send_signal(signal.SIGINT)
            with self.subTest(delay=attempt * 0.002):
                self.assertEqual(process.wait(timeout=5), -signal.SIGINT)

    def test_dies_from_earlier_of_two_signals(self):
        """build-slot dies from the signal that killed the command, even if another came later."""
        process = self.start_ready(
            "sh",
            "-c",
            "trap '' HUP; trap 'kill $!; sleep 0.5; exit 143' TERM; echo ready; sleep 10 & wait",
        )
        process.send_signal(signal.SIGTERM)
        time.sleep(0.1)
        process.send_signal(signal.SIGHUP)
        self.assertEqual(process.wait(timeout=5), -signal.SIGTERM)

    def test_stopped_build_slot_releases_admission_lock(self):
        """While build-slot is stopped, the next command can be admitted."""
        first = self.start_ready("sh", "-c", "echo ready; sleep 3")
        first.send_signal(signal.SIGTSTP)
        start = time.monotonic()
        self.assertEqual(self.run_build_slot("true").returncode, 0)
        self.assertLess(time.monotonic() - start, 2)
        first.send_signal(signal.SIGCONT)
        self.assertEqual(first.wait(timeout=10), 0)

    def test_exit_status_128_plus_signal(self):
        """A command that exits with 128 plus the signal's number, as a JVM does, counts."""
        process = self.start_ready("sh", "-c", "trap 'exit 130' INT; echo ready; sleep 10 & wait")
        process.send_signal(signal.SIGINT)
        self.assertEqual(process.wait(timeout=5), -signal.SIGINT)

    def test_sigquit_is_forwarded_but_not_fatal(self):
        """A command that handles SIGQUIT keeps running, and so does build-slot."""
        process = self.start_ready(
            "sh", "-c", "trap 'echo got QUIT' QUIT; echo ready; sleep 1 & wait; wait"
        )
        process.send_signal(signal.SIGQUIT)
        stdout, _ = process.communicate(timeout=5)
        self.assertEqual(process.returncode, 0)
        self.assertEqual(stdout, "got QUIT\n")

    def test_ignored_signal_stays_ignored(self):
        """A signal that build-slot ignores when it starts, as under nohup, stays ignored."""
        process = self.start_ready("sh", "-c", "echo ready; sleep 1", ignored=[signal.SIGHUP])
        process.send_signal(signal.SIGHUP)
        self.assertEqual(process.wait(timeout=5), 0)

    def interrupt_in_terminal(self, *command: str) -> int:
        """Run build-slot with the given command in a new terminal, and type Ctrl-C there.

        Ctrl-C is typed after the command prints "ready".

        Args:
            *command: a command, which prints "ready" when it is ready, and its arguments

        Returns:
            build-slot's exit status, or the negated number of the signal that killed it
        """
        pid, master = pty.fork()
        if pid == 0:
            # If execve fails, the child exits instead of running the rest of the tests.
            try:
                signal_setup()()
                argv = [str(SCRIPT), *command]
                os.execve(argv[0], argv, self.env)
            finally:
                os._exit(127)
        self.addCleanup(os.close, master)
        output = b""
        deadline = time.monotonic() + 10
        while b"ready" not in output and time.monotonic() < deadline:
            if select.select([master], [], [], 1)[0]:
                output += os.read(master, 1024)
        self.assertIn(b"ready", output)
        os.write(master, b"\x03")
        with contextlib.suppress(OSError):
            while select.select([master], [], [], 5)[0] and os.read(master, 1024):
                pass
        deadline = time.monotonic() + 10
        while (wait_result := os.waitpid(pid, os.WNOHANG)) == (0, 0):
            if time.monotonic() >= deadline:
                os.kill(pid, signal.SIGKILL)
                os.waitpid(pid, 0)
                self.fail("build-slot did not exit")
            time.sleep(0.05)
        return os.waitstatus_to_exitcode(wait_result[1])

    def test_terminal_interrupt_reaches_command_once(self):
        """A Ctrl-C in the terminal reaches the command once, not twice."""
        result_file = self.directory / "count"
        status = self.interrupt_in_terminal(sys.executable, "-c", COUNT_SIGINTS, str(result_file))
        self.assertEqual(status, 0)
        self.assertEqual(result_file.read_text(encoding="utf-8"), "1")

    def test_terminal_interrupt_reaches_command_in_new_process_group(self):
        """A Ctrl-C in the terminal reaches a command, such as timeout, in a new process group."""
        start = time.monotonic()
        status = self.interrupt_in_terminal(
            "timeout", "30", "sh", "-c", "echo ready; exec sleep 30"
        )
        self.assertEqual(status, -signal.SIGINT)
        self.assertLess(time.monotonic() - start, 10)


class DirectCommandTest(CommandTest):
    """The tests of CommandTest, without a user D-Bus session, so without a systemd scope."""

    def setUp(self):
        """Do what CommandTest.setUp does, and remove XDG_RUNTIME_DIR from the environment."""
        super().setUp()
        self.env.pop("XDG_RUNTIME_DIR", None)


def cgroup(pid: int | str) -> str:
    """Return the cgroup of the given process.

    Args:
        pid: a process id, or "self"

    Returns:
        the cgroup, such as "/user.slice/user-1000.slice/user@1000.service/app.slice/run-p1.scope"
    """
    return Path(f"/proc/{pid}/cgroup").read_text(encoding="utf-8").strip().removeprefix("0::")


SHOW_CGROUPS = textwrap.dedent("""\
    setsid sleep 30 </dev/null >/dev/null 2>&1 &
    echo "$!"
    cat /proc/self/cgroup
""")
"""A shell program that starts a daemon, then prints the daemon's process id and its own cgroup."""


class ScopeTest(unittest.TestCase):
    """Tests of running the command in a transient systemd scope."""

    def setUp(self):
        """Create a temporary lock directory, and set build-slot's environment."""
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.directory = Path(temporary.name)
        self.env = os.environ | {
            "BUILD_SLOT_LOCK_DIR": str(self.directory / "locks"),
            "BUILD_SLOTS": "6",
            "BUILD_MIN_FREE_MB": "0",
            "BUILD_PRESSURE_LIMIT": "101",
            "BUILD_RESERVE_MB": "0",
            "BUILD_WORKER_MB": "1",
        }

    def show_cgroups(self) -> tuple[str, str]:
        """Run SHOW_CGROUPS via build-slot.

        Returns:
            the cgroup of the command, and the cgroup of the daemon that it started
        """
        result = subprocess.run(
            [str(SCRIPT), "sh", "-c", SHOW_CGROUPS],
            env=self.env,
            capture_output=True,
            text=True,
            timeout=30,
            check=True,
        )
        daemon, command_cgroup = result.stdout.splitlines()
        daemon_cgroup = cgroup(daemon)
        os.kill(int(daemon), signal.SIGTERM)
        return command_cgroup.removeprefix("0::"), daemon_cgroup

    def test_user_scope_available(self):
        """A user scope is available only if systemd-run can use the user's D-Bus socket."""
        self.assertFalse(build_slot.is_user_scope_available({}))
        environ = {"XDG_RUNTIME_DIR": str(self.directory)}
        self.assertFalse(build_slot.is_user_scope_available(environ))
        # A file that is not a socket.
        (self.directory / "bus").touch()
        self.assertFalse(build_slot.is_user_scope_available(environ))

    def test_user_scope_unavailable_in_unreadable_directory(self):
        """A user scope is unavailable if XDG_RUNTIME_DIR cannot be searched."""
        if os.geteuid() == 0:
            self.skipTest("root can search every directory")
        runtime_dir = self.directory / "runtime"
        runtime_dir.mkdir(mode=0)
        self.addCleanup(runtime_dir.chmod, 0o700)
        self.assertFalse(build_slot.is_user_scope_available({"XDG_RUNTIME_DIR": str(runtime_dir)}))

    def test_command_runs_directly_when_systemd_run_fails(self):
        """If systemd-run cannot create a scope, the command runs in build-slot's cgroup."""
        (self.directory / "bus").touch()
        self.env["XDG_RUNTIME_DIR"] = str(self.directory)
        self.env.pop("DBUS_SESSION_BUS_ADDRESS", None)
        command_cgroup, daemon_cgroup = self.show_cgroups()
        self.assertEqual(command_cgroup, cgroup("self"))
        self.assertEqual(daemon_cgroup, command_cgroup)

    def test_command_and_daemon_run_in_new_scope(self):
        """The command, and a daemon that it starts, run in a new scope."""
        if not build_slot.is_user_scope_available(os.environ):
            self.skipTest("no user systemd scope is available")
        command_cgroup, daemon_cgroup = self.show_cgroups()
        self.assertRegex(command_cgroup, r"/build-slot-[0-9]+-[0-9]+\.scope$")
        self.assertNotEqual(command_cgroup, cgroup("self"))
        self.assertEqual(daemon_cgroup, command_cgroup)

    def test_scope_memory_mb(self):
        """The memory of a command in its own scope is measured, and that of others is not."""
        if not build_slot.is_user_scope_available(os.environ):
            self.skipTest("no user systemd scope is available")
        program = "x = b'x' * 200_000_000; print('ready', flush=True); input()"
        for in_scope in [True, False]:
            if not in_scope:
                self.env.pop("XDG_RUNTIME_DIR", None)
            with (
                self.subTest(in_scope=in_scope),
                subprocess.Popen(
                    [str(SCRIPT), sys.executable, "-c", program],
                    env=self.env,
                    stdin=subprocess.PIPE,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.DEVNULL,
                    text=True,
                ) as process,
            ):
                assert process.stdout is not None
                self.assertEqual(process.stdout.readline(), "ready\n")
                slot_lock = self.directory / "locks" / "slot1.lock"
                pid = int(slot_lock.read_text(encoding="utf-8"))
                memory_mb = build_slot.scope_memory_mb(pid)
                process.communicate("\n", timeout=10)
                if in_scope:
                    self.assertGreater(memory_mb, 150)
                    self.assertLess(memory_mb, 400)
                else:
                    self.assertEqual(memory_mb, 0)
                # The command has exited.
                self.assertEqual(build_slot.scope_memory_mb(pid), 0)

    def test_command_runs_directly_without_user_bus(self):
        """Without a user D-Bus session, the command runs in build-slot's cgroup."""
        self.env.pop("XDG_RUNTIME_DIR", None)
        command_cgroup, daemon_cgroup = self.show_cgroups()
        self.assertEqual(command_cgroup, cgroup("self"))
        self.assertEqual(daemon_cgroup, command_cgroup)


FAKE_SYSTEMD_RUN = textwrap.dedent("""\
    #!/bin/sh
    while [ "$1" != -- ]; do
      case $1 in --unit=*) echo "${1#--unit=}" > "$FAKE_DIRECTORY/scope" ;; esac
      shift
    done
    shift
    exec "$@"
""")
"""A replacement for systemd-run that records the scope's name and runs the command directly."""

FAKE_JOURNALCTL = textwrap.dedent("""\
    #!/bin/sh
    echo "$*" >> "$FAKE_DIRECTORY/journalctl-arguments"
    if [ -n "$KILLED_UNIT" ]; then
      unit=$KILLED_UNIT
      [ "$unit" != own ] || unit=$(cat "$FAKE_DIRECTORY/scope")
      echo "{\\"USER_UNIT\\": \\"$unit\\", \\"__REALTIME_TIMESTAMP\\": \\"$KILL_TIME\\"}"
    fi
""")
"""A replacement for journalctl that reports a kill of $KILLED_UNIT, or of the command's scope."""


class OomReportTest(unittest.TestCase):
    """Tests of the report that the machine ran out of memory.

    They replace systemd-run and journalctl, so they do not need a user systemd instance.
    """

    FUTURE = 10**16
    """A time, in microseconds since the epoch, that is after COMMAND starts."""

    def setUp(self):
        """Create the replacement programs, and set build-slot's environment."""
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.directory = Path(temporary.name)
        (self.directory / "bus").touch()
        for name, text in [("systemd-run", FAKE_SYSTEMD_RUN), ("journalctl", FAKE_JOURNALCTL)]:
            program = self.directory / name
            program.write_text(text, encoding="utf-8")
            program.chmod(0o755)
        self.env = os.environ | {
            "BUILD_SLOT_LOCK_DIR": str(self.directory / "locks"),
            "BUILD_MIN_FREE_MB": "0",
            "BUILD_PRESSURE_LIMIT": "101",
            "BUILD_RAMP_SECONDS": "0",
            "FAKE_DIRECTORY": str(self.directory),
            "PATH": f"{self.directory}:{os.environ['PATH']}",
            "XDG_RUNTIME_DIR": str(self.directory),
        }

    def report(self, command: str, killed_unit: str, kill_time: int, status: int) -> str:
        """Run build-slot, and return what it prints on standard error after it gets a slot.

        Args:
            command: a shell command
            killed_unit: the unit whose kill the journal reports, such as "other.scope"; or "own",
                which means the command's scope; or "", which means that nothing was killed
            kill_time: the time of the kill, in microseconds since the epoch
            status: the expected exit status of build-slot

        Returns:
            the report, or "" if there is none
        """
        result = subprocess.run(
            [str(SCRIPT), "sh", "-c", command],
            env=self.env | {"KILLED_UNIT": killed_unit, "KILL_TIME": str(kill_time)},
            capture_output=True,
            text=True,
            timeout=30,
            check=False,
        )
        self.assertEqual(result.returncode, status)
        return result.stderr.partition("\n")[2]

    def test_own_scope_killed(self):
        """If the command's scope was killed, the report says that this is why it failed."""
        report = self.report("kill -KILL $$", "own", self.FUTURE, 137)
        self.assertRegex(
            report,
            r"^build-slot: the machine ran out of memory, and .* killed processes of COMMAND"
            r" \(build-slot-[0-9]+-[0-9]+\.scope at [0-9:]{8}\)",
        )

    def test_other_scope_killed(self):
        """If another scope was killed, the report says that this is only a possible cause."""
        report = self.report("exit 1", "other.scope", self.FUTURE, 1)
        self.assertIn("processes that COMMAND did not start (other.scope at ", report)
        self.assertIn("If COMMAND used one of them", report)

    def test_no_report(self):
        """There is no report if the command succeeded or no kill while it ran was reported.

        A message about a slice does not count, because its time is not the time of a kill.
        """
        for command, killed_unit, kill_time, status in [
            ("exit 1", "", 0, 1),
            ("exit 1", "other.scope", 1, 1),
            ("exit 1", "app.slice", self.FUTURE, 1),
            ("exit 0", "other.scope", self.FUTURE, 0),
        ]:
            with self.subTest(command=command, killed_unit=killed_unit, kill_time=kill_time):
                self.assertEqual(self.report(command, killed_unit, kill_time, status), "")

    def test_unreadable_journal(self):
        """If journalctl fails or prints something else, there is no report."""
        for text in ["exit 1", "echo not JSON", 'echo \'{"USER_UNIT": "a.scope"}\'']:
            with self.subTest(text=text):
                journalctl = self.directory / "journalctl"
                journalctl.write_text(f"#!/bin/sh\n{text}\n", encoding="utf-8")
                self.assertEqual(self.report("exit 1", "", 0, 1), "")

    def test_kill_reported_before_journalctl_fails(self):
        """If journalctl reports a kill and later fails, the report still names the kill."""
        kill = build_slot.OomKill("other.scope", self.FUTURE)
        stderr = io.StringIO()
        with (
            mock.patch.object(build_slot, "OOM_REPORT_SECONDS", 0.1),
            mock.patch.object(build_slot, "OOM_POLL_SECONDS", 0.2),
            mock.patch.object(build_slot, "oom_kills_since", side_effect=[[kill], []]) as poll,
            contextlib.redirect_stderr(stderr),
        ):
            build_slot.report_oom_kills(0, "mine.scope")
        self.assertEqual(poll.call_count, 2)
        self.assertIn("other.scope", stderr.getvalue())

    def test_own_scope_takes_precedence(self):
        """If the command's scope and another were killed, the report names only the former."""
        kills = build_slot.OomKill.from_journal(
            "\n".join(
                json.dumps({"USER_UNIT": unit, "__REALTIME_TIMESTAMP": "1798804410314420"})
                for unit in ["other.scope", "mine.scope"]
            )
        )
        report = build_slot.oom_report(kills, "mine.scope")
        self.assertIn("mine.scope", report)
        self.assertNotIn("other.scope", report)


if __name__ == "__main__":
    unittest.main()
