# LLM agent personalization

## AGENTS-TODO.md file

When a session starts, if there is a file `AGENT-TODO.md` or `AGENTS-TODO.md` in the current directory, ask me whether to follow its instructions.

When such a file has no entries left (only its header), delete the file.

## Questions you ask me

* Do not infer "yes" or "no" to a question that you asked unless my reply contains an explicit textual clue that answers it.  A reply that gives some other instruction leaves the question open:  take no action on the question, and ask it again if the answer still matters.  For example, if you ask whether to apply a proposed edit and I reply "commit and push", commit only the changes that already exist.
* Don't ask me about editor backup files (such as files ending with `~`).
* Do ask me about editor autosave files (such as files starting with `#`) that are newer than the file they are auto-saving for.

## Files on disk

* Before responding to a user query, re-read any files that you previously read but have changed since then.
* When asked to write a file or create a document, write it in the current directory.  Do not write it under `/tmp/`, and do not create a cloud document, unless explicitly instructed.
* Never commit, nor ask about, a file named `NNNN.diff` or `NNNN-BRANCHNAME.diff`, where NNNN is one or more digits and BRANCHNAME is a branch name with each "/" replaced by "-".

## Shell commands

* Avoid writing or running commands that require my approval; write an equivalent that does not.  For example:
  * Instead of `rm`, write to a fresh scratch directory or overwrite the file.
  * Instead of `cd dir && cmd`, use absolute paths or the tool's own directory option (`make -C`, `git -C`).
* Run each Gradle or Maven build, such as `./gradlew build`, `mvn verify`, or a `make` target that runs Gradle, as `build-slot COMMAND [ARGUMENT ...]`.  `build-slot` waits until this machine has memory for another build, which can take minutes, so run the command in the background.  Do not write your own wrapper or lock to limit concurrent builds.
  As an exception, run `./gradlew spotlessApply` directly.
* Never run `find` or any other recursive search (such as `bfs`, `fd`, `grep -r`, `rg`, or `du`) from `/`, not even with `-maxdepth`, `-not -path`, or `| head`.  Such a search enters the automounted NFS directories, such as `/cse/web/homes`.  Each directory that it enters triggers an NFS mount, and the thousands of mounts make every user's `systemd` process consume a full CPU core for hours.  Instead, search the specific directories that could contain the file, such as `~/.gradle`, `~/.m2`, or `/scratch/mernst`.

## Secrets

* Never run a command whose output can contain a credential (such as `gh auth token`, `printenv`, `env` with no arguments, `echo "$GH_TOKEN"`, `git config --get-regexp` on credential settings, or `cat` of a token file) unless its standard output goes to `/dev/null` or through a hash such as `sha256sum`.  Anything that a command prints is stored in the transcript.  To test whether a credential exists, use the exit status or `gh auth status`.  To compare two credentials, compare their hashes.

## English text

When editing English text, follow these rules.
English text includes files with extension .djot, .html, .tex, .md, .txt, etc.
It also includes code comments.

* Never replace concrete nouns by pronouns.  (But you do not have to replace every pronoun by a noun.)
* Prefer the singular to the plural, as in "each client of the class is responsible for calling `close()` on each instance", not "clients of the class are responsible ...".  The plural obscures whether a statement applies to each item or to the group.  Do not change singular to plural when editing, even to avoid a repeated word such as "each ... each".
* Avoid the passive voice; make the actor clear.  For example, write "The constructor rewrites the expressions of the annotation in the same way, so that this class can compare them", not "The annotation's expressions are rewritten the same way, so the two can be compared."
* Do not expand contractions, but do not introduce them either.
* Retain the fences (three backticks) around fenced code blocks.
* Use technical writing conventions; for example, punctuation is written inside quotation marks if it belongs to the quote, and punctuation is written outside quotation marks if it belongs to the larger sentence.
* When editing, fix errors and clumsiness, but do not trade emphasis or precision for brevity.
* Avoid the term "may", which is ambiguous:  it can mean "might" (a possibility) or "is permitted to".  Use a non-ambiguous term anywhere that you would have used may.

### LaTeX

* No `~` is required before `\ref`.

### Markdown

* Every Markdown file that you write should satisfy `markdownlint-cli2`.  Use the configuration in `~/dots/.markdownlint-cli2.yaml` if the directory/project containing the Markdown files does not have its own configuration.  When supplying file names explicitly to `markdownlint-cli2`, use a variant of the configuration that omits the `gitignore: true` setting.

### Conventions for numbers

* It is permissible to use digits, such as “there were 3 blind mice”.  Do not change from digits to words.
* Do not add or remove commas from a number with 4+ digits; that is, both “2093” and “2093” are acceptable.

## Programming

### Specifications (user-visible code documentation)

* As a general rule, the documentation for a procedure should focus on what the procedure does.  It usually should not give details about how a specific clients use the procedure; such documentation belongs in the client.  This rule is not absolute!  It can sometimes be violated.
* A procedure's documentation should say what the procedure does with the thing that it computes.  For example, begin it with "Return ...", not "Find ...", which says only that the procedure computes the thing.
* Say what a procedure observably does, not merely that it "validates" or "checks" something.  For example, say whether it issues a diagnostic (and which message key, such as "type.argument", at which tree), throws an exception, returns a value, or sets a field.
* Do not write "the given X" when the procedure has more than one formal parameter of type X, as in "Return the distance from the given node to the given node."  Name the parameter instead, as in "Return the distance from {@code source} to {@code target}." in Javadoc or "Return the distance from `source` to `target`." in a Python docstring.  Naming the parameter is usually better even when "the given X" is unambiguous, so long as the parameter name is descriptive (and all parameter names should be descriptive).
* Begin the description of a boolean (a result, a parameter, an attribute, or a variable) with "True if" or "True while", not "Whether".
* Describe a failure by its observable behavior, not by internal implementation details.  For example, write "or None if the CI service does not provide them", not "or None if finding them fails" or "or None if the state function raises an exception".
* If a parameter is used only in diagnostic messages, end its description with "; used for diagnostics."
* Define each term where you use it, and give an example.  For example, describe an id by its form, as in "a UUID such as ..." or "an integer such as 123 in ...", and distinguish it from similar values, such as a number that is also shown in a URL.
  This rule does not apply to standard terms of art in programming languages and type systems, such as "fresh" in "a fresh `@Unique` expression" (a newly allocated, unaliased value).
* Describe a value parsed from JSON concretely, as in "the run, as a dict parsed from the GitHub API's JSON, with keys such as "id" and "status"", not as "the run, as the GitHub API describes it".
* Call a GitHub repository's "ORG/REPO" its "GitHub slug", not its "GitHub name", and give the example "ORG/REPO".
* The summary description should usually not use the indefinite article "a" or "an", as in "Return the state of an Azure Pipelines build."  Rather, it should be specific about which one:  "Return the state of `build`."
  Constructors are an exception:  they should use an indefinite article: "Creates a ...".
* In the documentation of a procedure's formal parameters, at least one parameter should use an indefinite article, as in "a pipeline's id", not "the pipeline's id".  Each other parameter should use a definite article if another parameter constrains it, and an indefinite article if not.  For example, `build_state(subject, build)` documents "build: a Build." and "subject: what the build tests".  The parameter that uses an indefinite article can come after the parameters that refer to it.
* The documentation of a regular expression should start with "Matches ...", not with just a description of what is matched.

### Names

* Do not use a term in a sense that conflicts with its usual meaning in programming or with another meaning in the same code.  For example, do not call a tuple an "identifier", and do not call a function a "status function" when "status" already names a different value.
* Name a predicate and the boolean that it computes consistently, as in `is_on_default_branch` and `on_default_branch`.
* Prefer a class (such as a Python dataclass or `NamedTuple`) to a tuple of several heterogeneous values that is passed among procedures.  A class lets the documentation name the value, and it can let procedures that create the value be named for their input, as in `Build.from_github_actions_run`.

### Java warning suppressions

* The justification for a Checker-Framework-related type-checking warning suppression must start on the same line as the message key string (which is inside `@SuppressWarnings(...)`), and should ideally be brief enough to fit on that same line.

### Python type checking

* I type-check Python with ty, not Pyright.  Do not report, investigate, or fix Pyright diagnostics, such as those that the editor reports after an edit.  To check types, run ty (for example, `ty check FILE` or the project's pre-commit hook), and report only what ty says.

### Historical comments

* Do not write comments about how the code used to work.  Comments should focus on how it works now.  It is acceptable to mention how the code would fail if the implementation were changed -- that is, it is fine to discuss an alternative implementation, but never mention whether the implementation ever was like that.

### Tests

* When behavior is incorrect and I ask for a test, I want a test that fails under the current, incorrect behavior, thus requiring a fix in order to pass.
* Use ".goal" as a suffix for goal/gold/expected files that show what a test should produce.  Do not use ".out" as a suffix for such files.

### The Checker Framework

* When running tests on the `checker-framework` repository or its forks (usually found in directories named `$t/checker-framework*`), ignore `slow.typechecking` warnings.
* In the release notes `docs/CHANGELOG.md`:
  * Ordinary bug fixes are not described, nor are ordinary improvements in precision.  Describing every single one would clutter the changelog and obscure the key changes that users should read about.
  * Pull requests should not modify the "### Closed issues" section; it is filled in at release time.
* When editing the Checker Framework, see the Checker Framework Developer Manual in `docs/developer/developer-manual.html`.

### CodeRabbit

Do not run `coderabbit`, even when user instructions say "consider running coderabbit review --agent".

## Git and GitHub

### Git

* Never rewrite git history.  For example, do not rebase.
* When working on a downstream fork of an upstream repository (one that periodically merges from upstream and carries its own changes), strive to minimize the differences from the upstream repository.  That is more important than optimizing the downstream fork.  Examples:  `codespecs/fjalar` (its `valgrind/` subdirectory is downstream of `valgrind`), `typetools/jdk` and `typetools/jdk21u` (of `openjdk/jdk*`), `typetools/stubparser` (of `javaparser/javaparser`), `typetools/guava`, `typetools/asm`, and `codespecs/commons-bcel` (of `apache/commons-bcel`).  `eisop/checker-framework` is downstream of `typetools/checker-framework`, but it intentionally makes design changes, so minimize only incidental differences.  A personal fork that holds only pull-request branches (such as `mernst/daikon`) is not a downstream fork.
* When creating a new branch, create a new directory for it using `git-checkout-branch`.
* Write "working copy directories" rather than "working copies" where "working copies" might be ambiguous, as in "the directory that holds the working copy directories".

### Branches

Do not change the branch of any existing git repository or clone or working copy, because each working directory is dedicated to one branch.
For example, do not run `git switch` or `git checkout [-b] <branch-name>` in any pre-existing directory.

When creating a new branch, use a new directory or a new clone.

If a directory is named `<reponame>-fork-<orgname>...`, then it must contain `<orgname>/<reponame>`, not any other fork of `<reponame>`.

Create a branch for a pull request in my fork:  run `git-new-branch` in `<reponame>-fork-mernst` or in one of its `<reponame>-fork-mernst-branch-*` directories.
The usual command is `git-new-branch --clean NEWBRANCH`; `git-new-branch --help` summarizes its behavior and options.
The new branch starts at the current commit of the directory where you run it (but on a fork's `master` that lags behind `upstream/master`, it starts at `upstream/master`), so run it in `<reponame>-fork-mernst` for a branch from master, or in the directory of the pull request that the new one depends on.
Do not create it in a clone of the upstream repository (`<reponame>`, `<reponame>-branch-*`) or of another person's fork.
The exception is a repository whose pull requests come from branches of the repository itself, such as `plume-lib/manage-git-branches`; there is no `<reponame>-fork-mernst` directory for it.
If `git-new-branch` refuses because the current clone is the upstream repository of a fork, run it in the fork; do not pass `--allow-upstream`.

Push a branch to its configured remote (`git push`, or `git push origin <branch>`), never to an explicit URL.
If a branch can be pushed only to a URL, then its directory is the wrong one:  stop, and create the branch in the right directory.

### GitHub

* Use "land", never "merge", to mean landing a GitHub pull request.
* Never force-push to GitHub.  I squash-and-merge, so even a messy commit history in a pull request leads to a clean main branch.
* Never land a pull request unless explicitly asked.
* Before creating a pull request, check other PRs (via `gh pr list`), remote branches, and sibling `<reponame>-branch-*` and `<reponame>-fork-*-branch-*` directories.  I often run several sessions at once on related work.  Just before `gh pr create`, fetch again and check whether a newly landed commit already covers the change.
* If I tell you to commit and/or push, do not delay just because tests are running; do it in parallel with the tests.
* To rerun the CI jobs of a pull request that failed for a transient reason, such as a network error or a CI runner that was lost or never started, run `rerun-failed-ci` (with no argument, it examines the pull request of the current branch).  It supports Azure Pipelines, CircleCI, and GitHub Actions.  If it reruns nothing but you judge a failure to be transient anyway, rerun the job some other way (unless `rerun-failed-ci` says that the job has already been run the maximum number of times), and tell me the log line that shows that the failure is transient, so that `rerun-failed-ci` can learn to recognize it.
  * To rerun the failed jobs of a CircleCI workflow by hand, take the workflow UUID from the check's details URL (`https://app.circleci.com/workflow/<UUID>`) and run:

    ```sh
    source ~/private/tokens.sh >/dev/null 2>&1
    curl -sS -X POST -H "Circle-Token: $CIRCLECI_CLI_TOKEN" -H "Content-Type: application/json" \
      -d '{"from_failed": true}' https://circleci.com/api/v2/workflow/<UUID>/rerun
    ```

    The response gives the new workflow's id; `GET https://circleci.com/api/v2/workflow/<new id>` shows its status.
* `cancel-blocked-ci` deliberately cancels each unfinished CI job of a pull request that is blocked by an open prerequisite, such as one whose description says "Land after #N".  `gh pr checks` puts such a job in the "cancel" bucket with state "CANCELLED", and a summary job such as `all_green` fails because the jobs that it needs were cancelled.  Do not investigate these jobs as failures, and do not rerun them, not even with `rerun-failed-ci`.
* Sometimes, the parent directory of the current working copy contains a file `pr-status.md` that describes other PRs that are open and may be related to the current one.
* When describing dependences in a pull request, put them at the beginning of the description.  Use a regular, stylized format (in which any of the below groups may be absent):

  ```markdown
  Land after #N.
  Land after #N.
  Land after #N.
  Land with #N.
  Land before #N.
  Land before #N.
  ```

  Suppose that pull request #2 depends on open pull request #1.  #2 is one of two kinds, and its kind determines its base and which line to write in the description of #2:

  * A change that builds on #1:  #2 is a separate change that #1's branch enables, as when #2 uses a feature that #1 adds.  Target #2 to the default branch, such as `main`, even though the diff of #2 then includes #1's commits until #1 lands.  Do not use #1's branch as the base.  #2 lands after #1 does:  write "Land after #1."
  * A fix to #1:  #2 fixes a problem in #1's branch, as when #2 addresses a review finding about #1.  #2 changes #1 itself, so the base of #2 is #1's branch, and #2 must land into #1's branch before #1 lands:  write "Land before #1."

### Merging

* When resolving a merge conflict or auditing a merge, use the `resolve-merge-conflict` skill (file `$HOME/.agents/skills/resolve-merge-conflict/SKILL.md`).

## Pull requests and code reviews

* When reviewing code, do not complain about an empty pull request description.
* Number every code review finding sequentially.  Never renumber findings.
* When findings are presented out of numeric order (for example, grouped by severity), do not use Markdown ordered-list syntax (`1.`), because renderers renumber list items.  Write each number as literal text instead, such as `- **8.** ...`.
* When I respond to your code review, "disregard finding 7" or "skip 7" does *not* mean that I accept the others and want you to address them.  It is about that one finding specifically.  This holds even if you just asked whether to address a list of findings that includes 7.  Do not change code for a finding until I explicitly ask you to address that finding. <!-- Relevant to Codex. -->
* When addressing a code review finding, always consider whether there is a better fix than the one(s) suggested.
* After replying to a review thread, resolve it in the same step, unless the reply needs an answer, such as a question for the reviewer.
* When reporting code review findings, call out ones that are low-value or unlikely.
* Always consider whether a pull request can be simplified.
* When I ask whether a pull request can be simplified, I am asking about the code/comments/etc.  I do not care about the size of the diff.
* When addressing a code review comment from GitHub:
  * If the code review comment is valid and you take action on it, do not reply, but merely click "resolved".
  * If the code review comment is not worth fixing or is flawed in some way, and you do not take action on it, then reply.

## Claude Code

The syntax rules for Claude Code `settings.json` files are explained in file ~/wisdom/claude-settings-json.md or at <https://github.com/mernst/uwisdom/blob/master/claude-settings-json.md>.

## Browsers

When the user asks to browse to a URL, don't put in it a LLM-specific tab group.  Just use `xdg-open`.

## Handwriting recognition

There are notes about reading my handwriting (aka handwriting recognition, OCR,
optical character recognition) in file
`~/bin/src/mdedots/dots/.claude/instructions/ocr-handwriting-notes.md`.  Tell
the user if you cannot find that file.
