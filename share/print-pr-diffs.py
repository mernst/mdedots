#!/usr/bin/env python3

"""Make a printable PDF of the diff of each ready pull request that `pr-status` reports.

Usage: print-pr-diffs.py [--dry-run] [--no-pr-status] [--user LOGIN] [DIR ...]

A PR is ready if it is unblocked (it depends on no other open PR), it is assigned
to the user or to no one, it has a working copy directory under a DIR, and its CI
has not failed.  A PR whose CI is still running, or whose CI results GitHub did
not report, counts as ready.

The user is the GitHub login LOGIN that --user gives, such as "mernst", or else
the value of `git config github.user` in the DIR.  Logins are compared without
regard to case.  If the user is unknown, every PR that is assigned to anyone is
skipped.

For each ready PR, this program creates ~/tmp/REPO-USERNAME-N-BRANCH.diff.pdf,
where REPO is the repository's key in pr-status's config, such as
"checker-framework"; USERNAME is the GitHub username of the person who opened the
PR, such as "mernst", with each "/" replaced by "-", as in "app-dependabot"; N is
the PR's number; and BRANCH is the branch of the PR's working copy directory, with
each "/" replaced by "-", as in "fix-foo" for branch "fix/foo".  If the working
copy directory has a detached HEAD, the file is ~/tmp/REPO-USERNAME-N.diff.pdf.

With --no-pr-status, this program does not run `pr-status` other than as
`pr-status --print-unblocked-prs`, so it uses the PRs that the most recent run of
`pr-status` recorded.

With --dry-run, this program prints the ready PRs and the skipped PRs, and it runs
no command other than `git config --get github.user` and `pr-status
--print-unblocked-prs`.  That is, --dry-run implies --no-pr-status.

If `pr-status` does not report the PRs of a DIR, this program prints a message and
goes on to the next DIR.

The exit status is 0 if `pr-status` succeeded in every DIR and every ready PR's PDF
was moved to ~/tmp/, and 1 otherwise.

"""

import argparse
import json
import shlex
import shutil
import subprocess
import sys
from pathlib import Path
from typing import Any, NamedTuple

# The directory to which this program moves the PDFs.
OUTPUT_DIR = Path.home() / "tmp"

# The directory that holds this program, `difffontify`, and `diff-clean.py`.  This
# program might be run via a symbolic link.
SHARE = Path(__file__).resolve().parent

# The file, in a directory in which `pr-status` runs, where `pr-status` records the
# PRs that `pr-status --print-unblocked-prs` prints.
PR_STATUS_SNAPSHOT = ".pr-status-snapshot.json"


class PrStatusOutcome(NamedTuple):
    """The outcome of a run of `pr-status` that records the open PRs."""

    # True if the run recorded the PRs, even if it failed afterward.
    recorded: bool
    # The reason that the run failed, such as "pr-status -C ~/research/types
    # --previous-arguments --no-change-report failed", or None if it succeeded.
    failure: str | None


class PullRequest(NamedTuple):
    """An unblocked pull request that `pr-status --print-unblocked-prs` reports."""

    # The repository's key in pr-status's config, such as "checker-framework".
    repo: str
    # The PR's number, such as 6008 in "checker-framework#6008".
    number: int
    # The PR's URL, such as "https://github.com/typetools/checker-framework/pull/6008".
    url: str
    # The GitHub username of the person who opened the PR, such as "mernst" or
    # "app/dependabot".
    author: str
    # The GitHub logins of the PR's assignees, such as ["mernst"], or [] if no one is
    # assigned to it.
    assignees: list[str]
    # The PR's first working copy directory, or None if the PR has none.
    directory: Path | None
    # True if the PR's CI failed.
    ci_failed: bool

    @classmethod
    def from_json(cls, pr: dict[str, Any]) -> "PullRequest":
        """Return the PullRequest that the given JSON object describes.

        Args:
            pr: a PR, as a dict parsed from the JSON that `pr-status
                --print-unblocked-prs` prints, with keys such as "repo", "number",
                "url", "author", "assignees", "directories", and "ci".

        Returns:
            The PullRequest.
        """
        directories = pr["directories"]
        return cls(
            repo=pr["repo"],
            number=pr["number"],
            url=pr["url"],
            author=pr["author"],
            assignees=pr["assignees"],
            directory=Path(directories[0]) if directories else None,
            ci_failed=pr["ci"] == "failed",
        )

    def label(self) -> str:
        """Return the PR's name.

        Returns:
            The PR's name, such as "checker-framework#6008".
        """
        return f"{self.repo}#{self.number}"


def read_snapshot(directory: Path) -> bytes | None:
    """Return the contents of the given directory's `pr-status` snapshot.

    Args:
        directory: a directory in which `pr-status` runs, such as ~/research/types.

    Returns:
        The contents of the directory's PR_STATUS_SNAPSHOT, or None if it cannot be read.
    """
    try:
        return (directory / PR_STATUS_SNAPSHOT).read_bytes()
    except OSError:
        return None


def run_pr_status(directory: Path) -> PrStatusOutcome:
    """Run `pr-status` in the given directory, so that it records the PRs that are open now.

    Args:
        directory: a directory in which `pr-status` runs, such as ~/research/types.

    Returns:
        The outcome of the run.  The run recorded the PRs if it succeeded or if it
        changed the directory's PR_STATUS_SNAPSHOT.
    """
    cmd = ["pr-status", "-C", str(directory), "--previous-arguments", "--no-change-report"]
    command = shlex.join(cmd)
    print(f"+ {command}", flush=True)
    old_snapshot = read_snapshot(directory)
    try:
        result = subprocess.run(cmd, stdin=subprocess.DEVNULL, check=False)
    except OSError as error:
        return PrStatusOutcome(recorded=False, failure=f"{command}: {error}")
    if result.returncode == 0:
        return PrStatusOutcome(recorded=True, failure=None)
    new_snapshot = read_snapshot(directory)
    recorded = new_snapshot is not None and new_snapshot != old_snapshot
    return PrStatusOutcome(recorded=recorded, failure=f"{command} failed")


def unblocked_prs(directory: Path) -> list[PullRequest] | str:
    """Return the unblocked PRs that `pr-status` reports for the given directory.

    Args:
        directory: a directory in which `pr-status` runs, such as ~/research/types.

    Returns:
        The PRs, in the order that `pr-status --print-unblocked-prs` prints them,
        or else the reason that `pr-status` did not report them, such as "pr-status:
        --print-unblocked-prs: .pr-status-snapshot.json does not record the unblocked PRs,
        ...".
    """
    cmd = ["pr-status", "-C", str(directory), "--print-unblocked-prs"]
    command = shlex.join(cmd)
    try:
        result = subprocess.run(cmd, capture_output=True, text=True, check=False)
    except OSError as error:
        return f"{command}: {error}"
    if result.returncode != 0:
        return result.stderr.strip() or f"{command} failed"
    try:
        return [PullRequest.from_json(pr) for pr in json.loads(result.stdout)]
    except KeyError as error:
        return (
            f"{command}: the snapshot records no {error}, because an older version of"
            " pr-status wrote it; run pr-status to rewrite it"
        )
    except (ValueError, TypeError) as error:
        return f"{command}: unexpected output: {error!r}"


def configured_user(directory: Path) -> str | None:
    """Return the user's GitHub login that git's configuration records for the given directory.

    If git cannot be run, this prints a message.

    Args:
        directory: a directory, such as ~/research/types.

    Returns:
        The value of `git config github.user` in the directory, such as "mernst",
        or None if git's configuration does not set it or git cannot be run.
    """
    cmd = ["git", "-C", str(directory), "config", "--get", "github.user"]
    try:
        result = subprocess.run(cmd, capture_output=True, text=True, check=False)
    except OSError as error:
        print(f"print-pr-diffs: {shlex.join(cmd)}: {error}", file=sys.stderr)
        return None
    return result.stdout.strip() or None


def skip_reason(pr: PullRequest, user: str | None) -> str | None:
    """Return the reason that the given PR is not ready.

    Args:
        pr: an unblocked PR.
        user: the user's GitHub login, such as "mernst", or None if it is unknown.

    Returns:
        The reason that the PR is not ready, such as "CI failed", or None if it is ready.
    """
    if pr.assignees:
        assignees = ", ".join(pr.assignees)
        if user is None:
            return (
                f"assigned to {assignees}, and the user is unknown"
                " (give --user LOGIN, or set `git config github.user`)"
            )
        if user.casefold() not in {assignee.casefold() for assignee in pr.assignees}:
            return f"assigned to {assignees}"
    if pr.ci_failed:
        return "CI failed"
    if pr.directory is None:
        return "no working copy directory"
    return None


def run(cmd: list[str], directory: Path, **kwargs) -> bool:
    """Run the given command in the given directory, and return True if it succeeds.

    Args:
        cmd: a command and its arguments.
        directory: the directory in which to run the command.
        kwargs: other arguments to `subprocess.run`.

    Returns:
        True if the command exits with status 0.
    """
    print(f"+ (cd {shlex.quote(str(directory))} && {shlex.join(cmd)})", flush=True)
    return subprocess.run(cmd, cwd=directory, check=False, **kwargs).returncode == 0


def clean_diff(diff_file: Path) -> bool:
    """Simplify `diff_file` in place, without the changes to tests and to import statements.

    Runs diff-clean.py, which also removes the diffs of the files that git ignores.

    Args:
        diff_file: a file that contains a diff.

    Returns:
        True if diff-clean.py succeeded.
    """
    cleaned_file = diff_file.with_name(diff_file.name + ".cleaned")
    with cleaned_file.open("wb") as out:
        succeeded = run(
            [
                str(SHARE / "diff-clean.py"),
                "--ignore-case",
                "--remove-tests",
                "--imports",
                diff_file.name,
            ],
            diff_file.parent,
            stdout=out,
        )
    if succeeded:
        cleaned_file.replace(diff_file)
    else:
        cleaned_file.unlink()
    return succeeded


def current_branch(directory: Path) -> str | None:
    """Return the branch of the working copy in `directory`.

    Args:
        directory: a working copy directory.

    Returns:
        The branch, such as "fix/foo", or None if the working copy has a detached
        HEAD or `directory` is not a git working copy directory.
    """
    result = subprocess.run(
        ["git", "branch", "--show-current"],
        cwd=directory,
        capture_output=True,
        text=True,
        check=False,
    )
    branch = result.stdout.strip()
    if result.returncode != 0 or not branch:
        return None
    return branch


def print_pr(pr: PullRequest) -> str | None:
    """Make the PDF of the given PR's diff and move it to OUTPUT_DIR.

    Args:
        pr: a PR that has a working copy directory.

    Returns:
        None if the PDF was moved to OUTPUT_DIR, or else the reason that it was not,
        such as "git-diff-upstream failed".
    """
    assert pr.directory is not None
    directory = pr.directory
    if not directory.is_dir():
        return f"no directory {directory}"
    # A working copy with a detached HEAD gets a PDF too, because git-diff-upstream
    # needs no branch.
    branch = current_branch(directory)
    branch_suffix = "" if branch is None else f"-{branch.replace('/', '-')}"
    diff_file = directory / f"{pr.number}{branch_suffix}.diff"
    with diff_file.open("w", encoding="utf-8") as out:
        if not run(["git-diff-upstream"], directory, stdout=out):
            return "git-diff-upstream failed"
    if not clean_diff(diff_file):
        return "diff-clean.py failed"
    if diff_file.stat().st_size == 0:
        return f"{diff_file} is empty after cleaning"
    if not run([str(SHARE / "difffontify"), diff_file.name], directory):
        return "difffontify failed"
    pdf_file = directory / f"{diff_file.name}.pdf"
    destination = OUTPUT_DIR / f"{pr.repo}-{pr.author.replace('/', '-')}-{pdf_file.name}"
    shutil.move(pdf_file, destination)
    print(f"Wrote {destination}", flush=True)
    return None


def main() -> None:
    """Make PDFs of the diffs of the ready PRs of the directories that argv names."""
    parser = argparse.ArgumentParser(
        description="Make a printable PDF of the diff of each ready PR that `pr-status` reports."
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="list the PRs; run only `pr-status --print-unblocked-prs` (implies --no-pr-status)",
    )
    parser.add_argument(
        "--no-pr-status",
        action="store_true",
        help="use the PRs that the most recent run of pr-status recorded, rather than running it",
    )
    parser.add_argument(
        "--user",
        metavar="LOGIN",
        help="the GitHub login of the user; a PR that is assigned to someone else is skipped"
        " (default: `git config github.user` in the DIR)",
    )
    parser.add_argument(
        "directories",
        metavar="DIR",
        nargs="*",
        type=Path,
        default=[Path()],
        help="a directory in which `pr-status` runs (default: the current directory)",
    )
    args = parser.parse_args()
    if args.user is not None and not args.user.strip():
        parser.error("--user LOGIN: LOGIN must not be empty")

    # A list of (PR, reason it was skipped), and the ready PRs.
    skipped: list[tuple[PullRequest, str]] = []
    ready: list[PullRequest] = []
    # A map from each directory in which `pr-status` failed or did not report the PRs
    # to the reasons, such as
    # ["pr-status -C ~/research/types --previous-arguments --no-change-report failed"].
    failed_directories: dict[Path, list[str]] = {}
    for directory in args.directories:
        if not (args.no_pr_status or args.dry_run):
            outcome = run_pr_status(directory)
            if outcome.failure is not None:
                failed_directories.setdefault(directory, []).append(outcome.failure)
                if not outcome.recorded:
                    print(f"print-pr-diffs: {outcome.failure}", file=sys.stderr)
                    continue
                print(
                    f"print-pr-diffs: {outcome.failure}, but it recorded the PRs; continuing",
                    file=sys.stderr,
                )
        prs = unblocked_prs(directory)
        if isinstance(prs, str):
            print(f"print-pr-diffs: {prs}", file=sys.stderr)
            failed_directories.setdefault(directory, []).append(prs)
            continue
        user = args.user if args.user is not None else configured_user(directory)
        for pr in prs:
            reason = skip_reason(pr, user)
            if reason is None:
                ready.append(pr)
            else:
                skipped.append((pr, reason))

    if not args.dry_run:
        OUTPUT_DIR.mkdir(parents=True, exist_ok=True)
    failed: list[tuple[PullRequest, str]] = []
    printed: list[PullRequest] = []
    for pr in ready:
        if args.dry_run:
            print(f"Ready: {pr.label()} in {pr.directory}")
            continue
        print(f"\n===== {pr.label()} =====", flush=True)
        try:
            reason = print_pr(pr)
        except OSError as error:
            reason = str(error)
        if reason is None:
            printed.append(pr)
        else:
            failed.append((pr, reason))

    print("\n===== Summary =====")
    if not args.dry_run:
        print(f"Moved to {OUTPUT_DIR}: {', '.join(pr.label() for pr in printed) or '(none)'}")
    for directory, reasons in failed_directories.items():
        print(f"Failed: {directory}: {'; '.join(reasons)}")
    for pr, reason in failed:
        print(f"Failed: {pr.label()}: {reason}")
    for pr, reason in skipped:
        print(f"Skipped: {pr.label()}: {reason}")
    sys.exit(1 if failed or failed_directories else 0)


if __name__ == "__main__":
    main()
