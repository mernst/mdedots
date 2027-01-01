#!/usr/bin/env python3
"""Restart each Claude Code session that died when the desktop session last ended.

A desktop session ends when the machine reboots, crashes, or loses power, when
the desktop itself crashes, or when the user logs out.  This script finds the
most recent such time in the systemd journal, finds each interactive Claude Code
session that was running then, and resumes each in its own Ptyxis window, in its
original directory.  It tells each Claude Code session to continue its
interrupted work.

Usage:
  restart-dead-claude-sessions.py [--dry-run] [--no-message] [--at TIME] [PATTERN]

  --dry-run, -n  Print the sessions that would be restarted, but do not restart
                 them.
  --no-message   Resume each session, but do not tell it to continue.
  --at TIME      Use TIME, such as "2026-12-30 22:13:28", as the time that the
                 sessions died.  This is useful if the sessions died but the
                 desktop session did not, as when the terminal emulator crashes.
                 The script also restarts each session that was killed earlier in
                 the desktop session, because the script cannot tell when a
                 session was killed.
  PATTERN        Restart only each session whose line of output matches this
                 Python regular expression, such as "randoop".

This script skips each session that is already running, so it is safe to rerun.

A session was running at the time of death if either of these is true:
 * Its transcript was last written at about the time of death.  Claude Code
   writes to the transcript when a signal such as SIGHUP or SIGTERM ends it.
   If the journal records a logout, then the transcript can instead have been last
   written at any time between the logout and the next login, because a process can
   take minutes to end if the machine is short of memory.
 * The journal does not record a logout, as after a power loss; the transcript was
   last written during the desktop session that ended; and the transcript lacks
   the "cost-state" record that Claude Code writes when it exits.
   After a recorded logout, such a session is one that was killed earlier.
The output shows when each transcript was last written.
The transcript format is undocumented, so a new version of Claude Code might
require changes to this script.
"""

import argparse
import getpass
import itertools
import json
import math
import re
import subprocess
import sys
import time
from collections.abc import Iterator
from dataclasses import dataclass
from datetime import UTC, datetime
from pathlib import Path
from typing import Any

# Each Claude Code configuration directory.
CONFIG_DIRS = [Path.home() / ".claude-cse", Path.home() / ".claude-personal"]

# A transcript that was last written within this many seconds before or after the
# time of death was written because its session was dying.  After a recorded logout,
# SECONDS_AFTER_DEATH is instead relative to the next login.
SECONDS_BEFORE_DEATH = 10
SECONDS_AFTER_DEATH = 60

# The number of seconds to wait between starting one session and the next.
START_DELAY = 2

# Matches the systemd-logind message for the start of a graphical session.
# Group 1 is the session id, such as "68", and group 2 is the user name.
SESSION_START = re.compile(
    r"New session '(\w+)' of user '([^']+)' with class 'user' and type '(?:wayland|x11|mir)'"
)

# Matches the systemd-logind message for the end of a session.
# Group 1 is the session id, such as "68".
SESSION_END = re.compile(r"(?:Session (\w+) logged out|Removed session (\w+))\.")


@dataclass
class SessionEnd:
    """The end of a graphical login session.  Each time is in seconds since the epoch."""

    time: float
    """The time that the session ended.  It is too early if the machine lost power, because
    the last few minutes of the journal might not have been written to disk."""
    latest_time: float
    """The latest time that the session, including each of its processes, might have ended.
    After a recorded logout, it is the start of the next graphical login session, or infinity
    if there is none."""
    logged_out: bool
    """True if the journal records that the session logged out, which also happens when the
    desktop crashes."""


@dataclass
class DesktopSession:
    """A graphical login session."""

    start: float
    """The time that the session started, in seconds since the epoch."""
    end: SessionEnd | None
    """The end of the session, or None if it has not ended."""


@dataclass
class ClaudeSession:
    """An interactive Claude Code session that is not running."""

    config_dir: Path
    """The Claude Code configuration directory that contains the transcript."""
    session_id: str
    """A UUID such as "f97bb999-efc6-4970-95de-2afbdc133f2c"."""
    directory: Path
    """The directory in which the session was started."""
    model: str
    """A model alias, such as "opus"."""
    permission_mode: str | None
    """A permission mode, such as "bypassPermissions", or None if unknown."""
    effort: str | None
    """An effort level, such as "high", or None if unknown."""
    last_written: float
    """The time that the transcript was last written, in seconds since the epoch."""
    first_prompt: str
    """The start of the first prompt that the user typed; used for diagnostics."""

    def __str__(self) -> str:
        """Return a one-line description of this session.

        Returns:
            A one-line description of this session.
        """
        return (
            f"{self.session_id[:8]}  {format_time(self.last_written)}  {self.directory}"
            f"  ({self.first_prompt})"
        )

    def command(self, message: str | None) -> list[str]:
        """Return the command that resumes this session in a new window.

        Args:
            message: a prompt to send to the session, or None to send no prompt.

        Returns:
            The command that resumes this session in a new window.
        """
        claude = ["--model", self.model]
        if self.effort is not None:
            claude += ["--effort", self.effort]
        if self.permission_mode == "bypassPermissions":
            claude.append("--dangerously-skip-permissions")
        elif self.permission_mode not in (None, "default"):
            claude += ["--permission-mode", str(self.permission_mode)]
        # The `claude` shell function does the same for these directories.
        if re.search(r"/avocado-agent(-[^/]*)?(/|$)", str(self.directory)):
            claude += ["--setting-sources", "user,local"]
        claude += ["--resume", self.session_id]
        if message is not None:
            claude.append(message)
        return [
            "ptyxis",
            "--new-window",
            f"--working-directory={self.directory}",
            f"--title={self.directory.name}",
            "--",
            "env",
            f"CLAUDE_CONFIG_DIR={self.config_dir}",
            # An interactive shell, to set PATH as in any other terminal.
            "bash",
            "-ic",
            # `command` bypasses the `claude` shell function, which rewrites
            # .claude.json and might corrupt that file if several sessions start
            # at once.  When Claude Code exits, the window remains open.
            'command claude "$@"; exec bash -i',
            "bash",
            *claude,
        ]


def format_time(time_in_seconds: float) -> str:
    """Return a time in the local time zone, such as "2026-12-30 22:13:28".

    Args:
        time_in_seconds: a time, in seconds since the epoch.

    Returns:
        The time in the local time zone.
    """
    return (
        datetime.fromtimestamp(time_in_seconds, tz=UTC).astimezone().strftime("%Y-%m-%d %H:%M:%S")
    )


def continue_message(death_string: str) -> str:
    """Return the prompt that tells a session to continue its interrupted work.

    Args:
        death_string: the time that the session died, such as "2026-12-30 22:13:28".

    Returns:
        The prompt that tells a session to continue its interrupted work.
    """
    return (
        f"At about {death_string}, a crash, reboot, or logout killed this Claude session and"
        " every background task that it was running.  Continue the work that was interrupted:"
        "  check the current state, and rerun each background task that was killed and whose"
        " result you still need.  If nothing was interrupted, then start no new work; just tell"
        " me the status in a sentence or two, and repeat any question that is waiting for my"
        " answer.  This message does not answer any question that you asked me, nor does it"
        " approve anything that you proposed."
    )


def journal_json(*args: str) -> list[Any]:
    """Return the JSON values that `journalctl` prints, one per line of output.

    Args:
        args: command-line arguments for `journalctl`.

    Returns:
        The JSON values that `journalctl` prints.
    """
    result = subprocess.run(
        ["journalctl", "--no-pager", "--output=json", *args],
        stdout=subprocess.PIPE,
        text=True,
        check=True,
    )
    return [json.loads(line) for line in result.stdout.splitlines()]


def desktop_sessions() -> list[DesktopSession]:
    """Return the current user's graphical login sessions, from oldest to newest.

    Returns:
        The current user's graphical login sessions, from oldest to newest.
    """
    boots = journal_json("--list-boots")[0]
    # Maps from the id of each boot but the current one to the end of a desktop session that
    # was running when the boot ended.
    boot_ends = {
        boot["boot_id"]: SessionEnd(
            boot["last_entry"] / 1e6, next_boot["first_entry"] / 1e6, logged_out=False
        )
        for boot, next_boot in itertools.pairwise(boots)
    }

    result: list[DesktopSession] = []
    # Maps from a boot id and a session id to a session that has not ended.
    # Session ids are unique only within a boot.
    unfinished: dict[tuple[str, str], DesktopSession] = {}
    user = getpass.getuser()
    for entry in journal_json("--unit=systemd-logind"):
        message = entry.get("MESSAGE")
        if not isinstance(message, str):
            continue
        boot_id = entry["_BOOT_ID"]
        # Prefer the time that systemd-logind sent the message.  The time that journald received
        # it can be much later, if the machine is short of memory.
        timestamp = (
            int(entry.get("_SOURCE_REALTIME_TIMESTAMP") or entry["__REALTIME_TIMESTAMP"]) / 1e6
        )
        if (match := SESSION_START.match(message)) and match[2] == user:
            session = DesktopSession(timestamp, None)
            result.append(session)
            unfinished[boot_id, match[1]] = session
        elif match := SESSION_END.match(message):
            ended = unfinished.pop((boot_id, match[1] or match[2]), None)
            if ended:
                ended.end = SessionEnd(timestamp, math.inf, logged_out=True)
    for session, next_session in itertools.pairwise(result):
        if session.end:
            session.end.latest_time = max(session.end.time, next_session.start)
    # After a power loss, the journal does not record the end of the session.
    for (boot_id, _), session in unfinished.items():
        session.end = boot_ends.get(boot_id)
    return result


def process_start_time(pid: int) -> str | None:
    """Return the time that a process started.

    Args:
        pid: a process id.

    Returns:
        The time that the process started, in clock ticks since the machine booted, such as
        "13171976"; or None if there is no such process.
    """
    try:
        stat = Path(f"/proc/{pid}/stat").read_text(encoding="utf-8", errors="replace")
    except OSError:
        return None
    # The second field is the command name in parentheses, which can contain spaces and
    # parentheses.  The start time is the 22nd field.
    return stat.rpartition(")")[2].split()[19]


def running_session_ids(config_dir: Path) -> set[str]:
    """Return the id of each Claude Code session that is running.

    Args:
        config_dir: a Claude Code configuration directory.

    Returns:
        The id of each Claude Code session that is running.
    """
    result = set()
    for file in config_dir.glob("sessions/*.json"):
        try:
            session = json.loads(file.read_text(encoding="utf-8"))
            # The file of a session that a power loss ended can remain, and another process can
            # have the same process id, so also compare the start times.
            if process_start_time(session["pid"]) == session["procStart"]:
                result.add(session["sessionId"])
        except (OSError, ValueError, KeyError):
            # The session exited just now, or the file is malformed.
            continue
    return result


def read_transcript(transcript: Path) -> Iterator[dict[str, Any]]:
    """Yield each record of a transcript.

    Args:
        transcript: a JSON Lines file.

    Yields:
        Each record of the transcript, as a dict with keys such as "type" and "cwd".
    """
    with transcript.open(encoding="utf-8", errors="replace") as lines:
        for line in lines:
            try:
                record = json.loads(line)
            except ValueError:
                # A power loss can truncate a line.
                continue
            if isinstance(record, dict):
                yield record


def dead_session(config_dir: Path, transcript: Path, death: SessionEnd) -> ClaudeSession | None:
    """Return the session of `transcript`, or None if it was not running at `death`.

    Also return None if the session is not interactive or has no conversation.

    Args:
        config_dir: the Claude Code configuration directory that contains `transcript`.
        transcript: a transcript that was last written before or shortly after `death`.
        death: the end of a desktop session.

    Returns:
        The session of `transcript`, or None if it was not running at `death`.
    """
    interactive = False
    exited = False
    has_conversation = False
    directory = None
    model = "opus"
    permission_mode = None
    effort = None
    first_prompt = ""
    for record in read_transcript(transcript):
        record_type = record.get("type")
        if entrypoint := record.get("entrypoint"):
            # The entrypoint changes if, for example, the user interactively resumes a session
            # that `claude -p` started.
            interactive = entrypoint == "cli"
        cwd = record.get("cwd")
        # A session can change its directory, but it can be resumed only from the
        # directory for which its transcript's directory is named.
        if (
            directory is None
            and cwd
            and re.sub(r"[^A-Za-z0-9]", "-", cwd) == transcript.parent.name
        ):
            directory = Path(cwd)
        if record_type == "permission-mode":
            permission_mode = record.get("permissionMode")
        elif record_type == "cost-state":
            exited = True
        elif record_type == "session-owner":
            # Claude Code writes this record when it resumes a session, even if the user
            # then types no prompt.
            exited = False
        elif record_type in ("user", "assistant"):
            has_conversation = True
            exited = False
            message = record.get("message") or {}
            if match := re.match(r"claude-([a-z]+)-", message.get("model") or ""):
                model = match[1]
            effort = record.get("effort") or effort
            content = message.get("content")
            if (
                not first_prompt
                and record_type == "user"
                and not record.get("isMeta")
                and isinstance(content, str)
                and not content.startswith("<")
            ):
                first_prompt = " ".join(content.split())[:60]

    last_written = transcript.stat().st_mtime
    # After a logout, a process can take minutes to end.  After a power loss, a session that
    # exited after the last journal entry might have exited normally.
    latest_time = death.latest_time if death.logged_out else death.time
    written_at_death = (
        death.time - SECONDS_BEFORE_DEATH <= last_written <= latest_time + SECONDS_AFTER_DEATH
    )
    died = written_at_death or not (exited or death.logged_out)
    if not (interactive and has_conversation and died):
        return None
    if directory is None:
        print(f"Cannot determine the directory of {transcript}", file=sys.stderr)
        return None
    return ClaudeSession(
        config_dir=config_dir,
        session_id=transcript.stem,
        directory=directory,
        model=model,
        permission_mode=permission_mode,
        effort=effort,
        last_written=last_written,
        first_prompt=first_prompt,
    )


def dead_sessions(start_time: float, death: SessionEnd) -> list[ClaudeSession]:
    """Return each Claude Code session that died at `death` and is not running.

    Args:
        start_time: the time that the desktop session started, in seconds since
            the epoch.
        death: the end of the desktop session.

    Returns:
        Each Claude Code session that died at `death` and is not running.
    """
    result = []
    for config_dir in CONFIG_DIRS:
        running = running_session_ids(config_dir)
        for transcript in config_dir.glob("projects/*/*.jsonl"):
            if transcript.stem in running:
                continue
            modified = transcript.stat().st_mtime
            if not start_time <= modified <= death.latest_time + SECONDS_AFTER_DEATH:
                continue
            session = dead_session(config_dir, transcript, death)
            if session:
                result.append(session)
    return sorted(result, key=lambda session: str(session.directory))


def start_ptyxis() -> None:
    """Start the Ptyxis service if it is not running, without opening a window.

    If the service were not running, then the first `ptyxis` command would become the service,
    and would not exit until the user closed every window.

    If the service does not start, then `subprocess.run` raises an exception.
    """
    subprocess.run(
        [
            "gdbus",
            "call",
            "--session",
            "--dest=org.freedesktop.DBus",
            "--object-path=/org/freedesktop/DBus",
            "--method=org.freedesktop.DBus.StartServiceByName",
            "org.gnome.Ptyxis",
            "0",
        ],
        stdout=subprocess.DEVNULL,
        check=True,
    )


def main() -> int:
    """Run the script, and return its exit status.

    Returns:
        0 if the script handled every session, and 1 otherwise.
    """
    parser = argparse.ArgumentParser(
        description="Restart each Claude Code session that died when the desktop last ended."
    )
    parser.add_argument(
        "-n",
        "--dry-run",
        action="store_true",
        help="print the sessions, but do not restart them",
    )
    parser.add_argument(
        "--no-message",
        action="store_true",
        help="do not tell each session to continue its work",
    )
    parser.add_argument(
        "--at",
        type=datetime.fromisoformat,
        metavar="TIME",
        help='the time that the sessions died, such as "2026-12-30 22:13:28"',
    )
    parser.add_argument(
        "pattern",
        nargs="?",
        default="",
        type=re.compile,
        metavar="PATTERN",
        help="restart only each session whose line of output matches this regular expression",
    )
    args = parser.parse_args()

    desktops = desktop_sessions()
    if args.at:
        at = args.at.timestamp()
        death = SessionEnd(at, at, logged_out=False)
        starts = [d.start for d in desktops if d.start <= at]
        # If the journal does not go back far enough, look back 1 day.
        start_time = starts[-1] if starts else at - 24 * 60 * 60
    else:
        ended = [(d.end, d.start) for d in desktops if d.end is not None]
        if not ended:
            print(
                "The journal records no end of a desktop session; use --at.",
                file=sys.stderr,
            )
            return 1
        death, start_time = max(ended, key=lambda end_and_start: end_and_start[0].time)

    death_string = format_time(death.time)
    sessions = [
        session for session in dead_sessions(start_time, death) if args.pattern.search(str(session))
    ]
    print(f"Sessions that died at {death_string} and are not running: {len(sessions)}")

    if sessions and not args.dry_run:
        try:
            start_ptyxis()
        except (OSError, subprocess.CalledProcessError) as e:
            print(f"Cannot start Ptyxis: {e}", file=sys.stderr)
            return 1

    message = None if args.no_message else continue_message(death_string)
    status = 0
    for session in sessions:
        if not session.directory.is_dir():
            print(f"No such directory: {session}", file=sys.stderr)
            status = 1
            continue
        print(session, flush=True)
        if args.dry_run:
            continue
        try:
            subprocess.run(session.command(message), stdin=subprocess.DEVNULL, check=True)
        except (OSError, subprocess.CalledProcessError) as e:
            # Do not print `e`, which contains the whole command, including the message.
            print(f"Cannot restart {session.session_id}: {type(e).__name__}", file=sys.stderr)
            status = 1
        time.sleep(START_DELAY)
    return status


if __name__ == "__main__":
    sys.exit(main())
