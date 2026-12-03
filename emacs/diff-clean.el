;;; -*- lexical-binding: t -*-

;; This file contains functions that simplify diffs.
;; Also see file conflict-resolve.el, which is for version control conflicts (not diffs).

;; Typical workflow for simplifying diffs:
;; (diff-clean)
;; and optionally see other functions.


(require 'subr-x)       ; for `string-trim', which older Emacs versions define there

(eval-when-compile
  (require 'etags))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Diff-clean
;;;

;; diff-clean simplifies a diff file.  It does nothing to the
;; underlying files.  It does not operate on a file containing merge
;; conflicts.


(defvar diff-clean-removed-files
  nil
  "A list of regular expressions of filenames that should not be shown in diffs.
Each regexp must match the entire filename: add .* at the beginning and end as
necessary.
Do not use anchoring characters ^ and $.
`diff-clean' translates each regexp for the program `diff-clean-command';
`diff-clean--python-regexp' lists the constructs that it translates.
In many cases, using diff's --exclude or --exclude-from is better, but those
only match basenames whereas this handles pathnames.")

(defcustom diff-clean-command
  (let ((sibling (expand-file-name
                  "../share/diff-clean.py"
                  (file-name-directory
                   (file-truename (or load-file-name buffer-file-name
                                      default-directory))))))
    (if (file-executable-p sibling) sibling "diff-clean.py"))
  "Program that `diff-clean' runs to clean up a diff.
It reads a diff on standard input and writes the cleaned diff to standard
output.  `diff-clean--run-command' describes its arguments.  The default is
diff-clean.py, in the directory share/ that is a sibling of this library's
directory, or else on the search path."
  :type 'string
  :group 'diff-mode)

(defun diff-clean (&optional dont-remove-gitignored)
  "Clean up the current buffer's diff to remove uninteresting changes.
Remove the files that git ignores, and the files that match
`diff-clean-removed-files'.
Remove trivial diffs, such as hunks or files with empty/no differences.
Reduce size of diffs with common prefix or suffix.
The latter two changes are semantics-preserving and are useful after
editing a diff buffer to remove uninteresting changes.
With a prefix argument, or if DONT-REMOVE-GITIGNORED is non-nil, keep the
diffs of the files that git ignores.  A file is ignored if `git check-ignore'
reports it in the repository that contains it, so a file that git tracks is
not ignored even if an ignore rule matches it.
`diff-clean-command' does the work; `diff-clean--run-command' describes how."
  (interactive "P")
  (diff-clean--run-command diff-clean-removed-files dont-remove-gitignored))

(defun diff-clean--run-command (regexps dont-remove-gitignored &optional extra-args)
  "Replace the current buffer's diff by the output of `diff-clean-command'.
The output omits the diff of each file whose name one of REGEXPS, which are
Emacs regexps as in `diff-clean-removed-files', matches entirely.  Each of
REGEXPS matches case-insensitively if `case-fold-search' is non-nil.  If
DONT-REMOVE-GITIGNORED is nil, the output also omits the diff of each file
that git ignores.  A filename in the diff is relative to `default-directory',
or to the root directory if `default-directory' is not a local directory that
exists.
EXTRA-ARGS is a list of further arguments for the program, such as
\(\"--imports\").
The program's arguments \"--regrouped\" and \"--regrouped-output\" carry the
text property `diff-clean-regrouped' from the current buffer to the program
and back.  The property marks the first line of the old text and the first
line of the new text of each region that the program regrouped, as the
program's documentation describes, so that cleaning a diff again does not undo
a regrouping.
Signals an error, whose message includes the program's standard error, if the
program fails."
  (let* ((regrouped (diff-clean--regrouped-line-numbers))
         ;; This is computed before the temporary files are created, because
         ;; `diff-clean--python-regexp' can signal an error.
         (remove-args (mapcar (lambda (regexp)
                                ;; "--remove=" rather than "--remove", in case
                                ;; the regexp starts with "-".
                                (concat "--remove=" (diff-clean--python-regexp regexp)))
                              regexps))
         (regrouped-file (make-temp-file "diff-clean-regrouped"))
         (args (append (and case-fold-search '("--ignore-case"))
                       (and dont-remove-gitignored '("--keep-gitignored"))
                       (and regrouped
                            (list (concat "--regrouped="
                                          (mapconcat #'number-to-string regrouped ","))))
                       (list (concat "--regrouped-output=" regrouped-file))
                       extra-args
                       remove-args))
         (default-directory (if (and (not (file-remote-p default-directory))
                                     (file-accessible-directory-p default-directory))
                                default-directory
                              "/"))
         (coding-system-for-write 'utf-8-unix)
         (coding-system-for-read 'utf-8-unix)
         (output (generate-new-buffer " *diff-clean*"))
         (error-file (make-temp-file "diff-clean-errors")))
    (unwind-protect
        (let ((status (apply #'call-process-region (point-min) (point-max)
                             diff-clean-command nil (list output error-file) nil
                             args)))
          (unless (eql 0 status)
            (error "Program %s failed: %s" diff-clean-command
                   (with-temp-buffer
                     (insert-file-contents error-file)
                     (string-trim (buffer-string)))))
          (let ((inhibit-read-only t))
            ;; Unlike erasing the buffer and inserting the output, this keeps
            ;; point and markers in the text that the program did not change.
            ;; If comparing the texts takes more than a second, it replaces the
            ;; whole text instead.  Before Emacs 31, `replace-region-contents'
            ;; takes a function rather than a buffer.
            (if (>= emacs-major-version 31)
                (replace-region-contents (point-min) (point-max) output 1)
              (with-no-warnings
                (replace-buffer-contents output 1))))
          (diff-clean--set-regrouped-lines
           (with-temp-buffer
             (insert-file-contents regrouped-file)
             (mapcar #'string-to-number (split-string (buffer-string) "\n" t)))))
      (kill-buffer output)
      (delete-file error-file)
      (delete-file regrouped-file))))

(defun diff-clean--regrouped-line-numbers ()
  "Return the numbers of the regrouped lines of the current buffer.
A regrouped line has the text property `diff-clean-regrouped'.  The result is
a list of line numbers, starting at 1 for the first line of the accessible
portion of the buffer, in increasing order, such as (5 12)."
  (save-excursion
    (let ((result '())
          (position (point-min)))
      (while (setq position (text-property-not-all position (point-max)
                                                   'diff-clean-regrouped nil))
        (goto-char position)
        (push (line-number-at-pos) result)
        (forward-line 1)
        (setq position (point)))
      (nreverse result))))

(defun diff-clean--set-regrouped-lines (line-numbers)
  "Make the lines whose numbers are LINE-NUMBERS the regrouped lines.
LINE-NUMBERS is a list of line numbers in increasing order, starting at 1 for
the first line of the accessible portion of the current buffer, such as (5 12).
Each of those lines gets the text property `diff-clean-regrouped', and the
rest of the accessible portion loses it.  Does not mark the buffer modified."
  (with-silent-modifications
    (remove-list-of-text-properties (point-min) (point-max) '(diff-clean-regrouped))
    (save-excursion
      (goto-char (point-min))
      (let ((line 1))
        (dolist (number line-numbers)
          (forward-line (- number line))
          (setq line number)
          (put-text-property (point) (line-end-position) 'diff-clean-regrouped t))))))

(defconst diff-clean--python-character-classes
  '(("alnum" . "a-zA-Z0-9")
    ("alpha" . "a-zA-Z")
    ("blank" . " \\t")
    ("digit" . "0-9")
    ("lower" . "a-z")
    ("space" . "\\s")
    ("upper" . "A-Z")
    ("word" . "\\w")
    ("xdigit" . "0-9a-fA-F"))
  "Alist from the name of an Emacs character class to Python bracket text.
An example is the class \"digit\", as in the Emacs regexp \"[[:digit:]]\",
whose text in a Python bracket expression is \"0-9\".  The text for a class
other than \"space\" and \"word\" matches only ASCII characters.")

(defun diff-clean--python-regexp (regexp)
  "Return a Python regexp that matches what REGEXP, an Emacs regexp, matches.
An example is the Emacs regexp \".*/\\(build\\|target\\)/.*\", whose
translation is \".*/(build|target)/.*\".
REGEXP can contain groups (including shy groups), alternatives, intervals,
back-references, bracket expressions with the character classes in
`diff-clean--python-character-classes', and the backslash constructs for word
characters, word boundaries, whitespace, and the start and end of the string.
The constructs for the start of a word and the end of a word each become a
word boundary.  Signals an error if REGEXP contains any other construct, such
as an explicitly numbered group, the construct that matches at point, a
symbol boundary, or a syntax class other than whitespace."
  (let ((result '())
        (index 0)
        (length (length regexp))
        ;; True if the next character starts REGEXP, a group, or an
        ;; alternative, or follows a \"^\" that does, where Emacs treats
        ;; \"*\", \"+\", and \"?\" literally.
        (at-start t))
    (while (< index length)
      (let ((char (aref regexp index)))
        (cond
         ((eq char ?\\)
          (when (= (1+ index) length)
            (error "Regexp ends with a backslash: %S" regexp))
          (let ((next (aref regexp (1+ index))))
            (setq index (+ index 2))
            (cond
             ((eq next ?\()
              (cond ((string-prefix-p "?:" (substring regexp index))
                     (push "(?:" result)
                     (setq index (+ index 2)))
                    ((string-prefix-p "?" (substring regexp index))
                     (error "Unsupported explicitly numbered group in regexp %S"
                            regexp))
                    (t
                     (push "(" result)))
              (setq at-start t))
             ((eq next ?|)
              (push "|" result)
              (setq at-start t))
             ((and (memq next '(?s ?S))
                   (< index length)
                   (memq (aref regexp index) '(?- ?\s)))
              (push (string ?\\ next) result)
              (setq index (1+ index))
              (setq at-start nil))
             (t
              (push (cond ((eq next ?\)) ")")
                          ((eq next ?{) "{")
                          ((eq next ?}) "}")
                          ((eq next ?`) "\\A")
                          ((eq next ?') "\\Z")
                          ((memq next '(?w ?W ?b ?B)) (string ?\\ next))
                          ((memq next '(?< ?>)) "\\b")
                          ((<= ?1 next ?9) (string ?\\ next))
                          ((or (eq next ?=) (eq next ?_)
                               (and (< next 128)
                                    (string-match-p "[[:alnum:]]" (string next))))
                           (error "Unsupported construct \"\\%c\" in regexp %S"
                                  next regexp))
                          ;; A quoted special character, such as "\\.", is
                          ;; quoted in Python too.
                          (t (string ?\\ next)))
                    result)
              (setq at-start nil)))))
         ((eq char ?\[)
          (let ((translated (diff-clean--python-bracket-expression regexp index)))
            (push (car translated) result)
            (setq index (cdr translated)))
          (setq at-start nil))
         (t
          (push (cond ((memq char '(?* ?+ ??))
                       (if at-start (string ?\\ char) (string char)))
                      ((eq char ?^)
                       (if at-start "^" "\\^"))
                      ((eq char ?$)
                       (let ((rest (substring regexp (1+ index))))
                         (if (or (string-empty-p rest)
                                 (string-prefix-p "\\)" rest)
                                 (string-prefix-p "\\|" rest))
                             "$"
                           "\\$")))
                      ;; Characters that are special in Python but not in Emacs.
                      ((memq char '(?\( ?\) ?{ ?} ?|))
                       (string ?\\ char))
                      (t (string char)))
                result)
          (setq at-start (and at-start (eq char ?^)))
          (setq index (1+ index))))))
    (apply #'concat (nreverse result))))

(defun diff-clean--python-bracket-expression (regexp index)
  "Return the Python translation of the bracket expression at INDEX in REGEXP.
REGEXP is an Emacs regexp, such as \"a[^/]*\", and INDEX is the index of a
\"[\" in it, such as 1.  The result is a cons such as (\"[^/]\" . 5), whose car
is the Python bracket expression and whose cdr is the index in REGEXP after the
bracket expression.  See `diff-clean--python-regexp'."
  (let ((parts (list "["))
        (index (1+ index))
        (length (length regexp)))
    (when (and (< index length) (eq (aref regexp index) ?^))
      (push "^" parts)
      (setq index (1+ index)))
    ;; A "]" that starts the set is a member of it.
    (when (and (< index length) (eq (aref regexp index) ?\]))
      (push "\\]" parts)
      (setq index (1+ index)))
    (while (and (< index length) (not (eq (aref regexp index) ?\])))
      (let ((char (aref regexp index)))
        (if (and (eq char ?\[)
                 (< (1+ index) length)
                 (eq (aref regexp (1+ index)) ?:))
            (let* ((close (or (string-search ":]" regexp (+ index 2))
                              (error "Unterminated character class in regexp %S"
                                     regexp)))
                   (name (substring regexp (+ index 2) close))
                   (python (or (cdr (assoc name diff-clean--python-character-classes))
                               (error "Unsupported character class [:%s:] in regexp %S"
                                      name regexp))))
              (push python parts)
              (setq index (+ close 2)))
          ;; Within an Emacs bracket expression, a backslash is an ordinary
          ;; character.  Python warns about "[" and about a doubled "&", "~",
          ;; or "|" in a set, which it reserves for set operations.
          (push (if (memq char '(?\\ ?\[ ?& ?~ ?|)) (string ?\\ char) (string char))
                parts)
          (setq index (1+ index)))))
    (when (>= index length)
      (error "Unterminated bracket expression in regexp %S" regexp))
    (push "]" parts)
    (cons (apply #'concat (nreverse parts)) (1+ index))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Remove whole files
;;;

;; These names may need to be changed, so that completing "diff-clean" is easier to do.

(defun diff-clean-more-files (regex &optional dont-remove-gitignored)
  "Like `diff-clean', but also removes the files that match REGEX.
The regex matches the whole filename. It must not start with ^ nor end with $.
DONT-REMOVE-GITIGNORED is as in `diff-clean'."
  (interactive "sRegex for whole filename (no ^$): \nP")
  (diff-clean--run-command (cons regex diff-clean-removed-files)
                           dont-remove-gitignored))

(defun diff-clean-only-files (regex)
  "Like `diff-clean', but removes only the specified files.
Removes the files that match the regex; unlike `diff-clean', removes neither
the files that git ignores nor the files listed in `diff-clean-removed-files'.
The regex matches the whole filename. It must not start with ^ nor end with $."
  (interactive "sRegex for whole filename (no ^$): ")
  (diff-clean--run-command (list regex) t))

(defun diff-clean-target (&optional dont-remove-gitignored)
  "Like `diff-clean', but also removes generated files.
DONT-REMOVE-GITIGNORED is as in `diff-clean'."
  (interactive "P")
  (diff-clean-more-files ".*/target/.*" dont-remove-gitignored))

;; This name may need to be changed, so that completing "diff-clean" is easier to do.
(defun diff-clean-build (&optional dont-remove-gitignored)
  "Like `diff-clean', but also removes generated files.
DONT-REMOVE-GITIGNORED is as in `diff-clean'."
  (interactive "P")
  (diff-clean-more-files ".*/build/.*" dont-remove-gitignored))

(defun diff-clean-backup (&optional dont-remove-gitignored)
  "Remove backup files from the current buffer's diff.
DONT-REMOVE-GITIGNORED is as in `diff-clean'."
  (interactive "P")
  (diff-clean-more-files ".*~" dont-remove-gitignored))

(defun diff-clean-javadoc (&optional dont-remove-gitignored)
  "Like `diff-clean', but also removes Javadoc files.
DONT-REMOVE-GITIGNORED is as in `diff-clean'."
  (interactive "P")
  (diff-clean-more-files ".*/docs/api/.*" dont-remove-gitignored))

(defun diff-clean-json (&optional dont-remove-gitignored)
  "Like `diff-clean', but also removes JSON files.
DONT-REMOVE-GITIGNORED is as in `diff-clean'."
  (interactive "P")
  (diff-clean-more-files ".*\\.json" dont-remove-gitignored))

(defun diff-clean-tests (&optional dont-remove-gitignored)
  "Like `diff-clean', but also removes test files.
A test file has a directory component such as \"test\", \"tests\", \"jtreg\",
\"systemTest\", or \"systemTests\", as in \"src/test/java/FooTest.java\".
`diff-clean-command' defines the test files, in TEST_FILE_REGEXP.
DONT-REMOVE-GITIGNORED is as in `diff-clean'."
  (interactive "P")
  (diff-clean--run-command diff-clean-removed-files dont-remove-gitignored
                           '("--remove-tests")))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Meaning-preserving transformations
;;;

;; These transformations are never applicable to a diff created by the
;; diff program, but other transformations may make them applicable.

(defun diff-clean-meaning-preserving ()
  "Simplify the current buffer's diff without changing its meaning.
Removes trivial diffs, such as hunks or files with no differences, and
reduces the size of hunks whose removed lines and added lines share a prefix
or suffix.  These are the simplifications that `diff-clean' makes, but unlike
`diff-clean', this command removes no file's diff."
  (interactive)
  (diff-clean--run-command nil t))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Non-meaning-preserving transformations
;;;

(defun diff-clean-imports (&optional dont-remove-gitignored)
  "Clean up the current buffer's diff to remove import and package statements.
Deletes every added or removed line that is a Java or Python import statement
or a Java package statement, along with the added or removed blank lines that
immediately follow it and have the same indicator character, then cleans up
the diff as `diff-clean' does.  Cleans only the hunks of a unified diff, and
leaves alone the hunk of a file that the diff creates or deletes, because that
file's imports are part of its content.  Also deletes a \"\\ No newline at end
of file\" line that follows a deleted line.  Splits hunks and adjusts their
headers so that every remaining line has its line number from the file.
Before deleting, collapses each removed line and added line that are identical
into a context line, so that a split does not separate the two lines of such a
pair; but deletes a pair of import or package statements, or of blank lines.
DONT-REMOVE-GITIGNORED is as in `diff-clean'."
  (interactive "P")
  (diff-clean--run-command diff-clean-removed-files dont-remove-gitignored
                           '("--imports")))

(defun diff-clean-delete-non-matching-hunks (regexp)
  "Delete the hunks of the current buffer's diff that contain no match for REGEXP.
A hunk starts with a line that starts with \"@@ \", and it extends to the
next line that is empty or does not start with \"-\", \"+\", \" \", or
\"\\\".  The match can be in the hunk's header.  REGEXP is an Emacs regexp,
which `diff-clean--python-regexp' translates, and it matches
case-insensitively if `case-fold-search' is non-nil.  Also deletes the header
of each file whose hunks were all deleted, but does not otherwise simplify the
diff."
  (interactive "sRegexp: ")
  (diff-clean--run-command
   nil t (list (concat "--keep-hunks-matching=" (diff-clean--python-regexp regexp)))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; General refactoring
;;;

;; This was necessary once in the Checker Framework annotated JDK.
(defun standardize-array-declarations ()
  "Convert Java array declarations to put the brackets on the element type.
For example, convert \"short a2[]\" to \"short[] a2\", or
\"@PolySigned short a2 @Nullable []\" to \"@PolySigned short @Nullable [] a2\"."
  (interactive)
  (tags-query-replace
   (concat
    "\\([^@]\\)\\b\\([A-Z][a-z][A-Za-z0-9]+\\|byte\\|short\\|int\\|long\\|float\\|double\\|boolean\\|char\\) "
    "\\([A-Za-z0-9]+\\)\\(\\( ?@[A-Za-z0-9]+ ?\\)*\\[\\]\\)")
   "\\1\\2\\4 \\3")
  )


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; End of file
;;;

(provide 'diff-clean)
