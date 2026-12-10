;;; difffontify.el --- Print a fontified diff  -*- lexical-binding: t -*-

;; Package-Requires: ((emacs "30.1"))

;;; Commentary:

;; `difffontify-pdf' writes the diff in the current `diff-mode' buffer to a PDF
;; file, and `difffontify-print' prints it.  Each line of a hunk is fontified
;; as it would be in a buffer visiting its file.  In a "git diff", where a
;; file's old and new names, such as "a/foo.c" and "b/foo.c", name the same
;; file on disk, the deleted lines are fontified in the context of that
;; file, as the added lines are.  The output is legible in black and white:
;; the font (bold, oblique) distinguishes syntactic categories, and deleted
;; lines are shaded.  A prefix argument to either command inverts
;; `difffontify-color' for that call.  Before fontifying,
;; `difffontify-simplify-command' simplifies the diff for reading.
;;
;; Each page's header shows the diff's name and the page number.  The first
;; page's header also shows the date.  Each other page's header also shows the
;; file and the function at the top of the page, if the page starts within a
;; hunk.  A page that starts elsewhere, such as in a file header (the "diff ",
;; "index ", "--- ", and "+++ " lines), gets nothing more in its header.  The
;; function is the last one that is defined before the top of the page, in a
;; hunk line or in the hunk header, where "diff -p" and "git diff" write the
;; definition line that precedes the hunk.  For a file in a programming
;; language, the header omits the definition's annotations, modifiers, and
;; return type, as in "count(int x) {" for
;; "@Pure public int count(@NonNull int x) {".  To fit beside the page
;; number, a header that is too long first shortens the function's formal
;; parameters, and then the start of the file name, leaving its last path
;; components.
;;
;; An SVG, JPEG, or PNG file appears as a picture, not as text.  The diff's
;; text shows a note such as "[New version: image 2, after the diff]" in
;; place of the file's hunks, or after "Binary files ... differ" or, from
;; "diff -r", "Only in DIR: FILE".  Image 2 is on its own page after the
;; diff's text.
;; The page's header shows "image 2, new version", and the line below it
;; shows the file's name.  Each image comes from the hunk, if the diff adds
;; or deletes the file; otherwise from git, if the diff's directory is in a
;; git repository that has the blob that the diff's "index" line names; and
;; otherwise from the file on disk.  If some version of an SVG file cannot
;; be found, the diff's text shows the SVG file's hunks as XML instead.
;; Writing the images requires the programs rsvg-convert and pdfunite.
;;
;; From the command line, to write FILE.diff.pdf:
;;   emacs -Q --batch -l difffontify.el -f difffontify-batch-pdf FILE.diff ...

;;; Code:

(require 'cl-lib)
(require 'diff-mode)
(require 'ps-print)
(require 'subr-x)
(require 'xml)

(defgroup difffontify nil
  "Print diffs with syntax highlighting."
  :group 'diff-mode)

(defcustom difffontify-color nil
  "Non-nil means that `difffontify-pdf' and `difffontify-print' use color.
Nil means black and white.  A prefix argument to either command inverts
this."
  :type 'boolean)

(defcustom difffontify-lpr-command "lpr"
  "Program that `difffontify-print' runs, with a PDF file as its argument."
  :type 'string)

(defcustom difffontify-simplify-command
  (let ((sibling (expand-file-name
                  "../share/diff-simplify.py"
                  (file-name-directory (or load-file-name buffer-file-name
                                           default-directory)))))
    (if (file-executable-p sibling) sibling "diff-simplify.py"))
  "Program that simplifies a diff for reading, or nil to not simplify it.
It is run with the argument \"--mark-blanked\".  It reads a diff on standard
input and writes the simplified diff to standard output.  The default is
diff-simplify.py, in the directory share/ that is a sibling of this
library's directory, or else on the search path.  For example, it replaces
the prefix that a \"+\" line shares with the \"-\" line that the \"+\" line
extends by \"»\" and whitespace (see `difffontify--blanked-prefix'), so the
\"+\" line looks like a continuation line that shows only the text that was
appended."
  :type '(choice (const :tag "Do not simplify" nil) string))

(defcustom difffontify-latin-1-command "iconv-latin-1"
  "Program that converts UTF-8 to Latin 1, approximating other characters.
It reads standard input and writes standard output, and preserves line breaks.
`ps-print' prints each character that is not in Latin 1 as \"?\"."
  :type 'string)

(defconst difffontify--paper-type 'letter)
(defconst difffontify--font-size 8.7)
(defconst difffontify--margin 36
  "Page margins, in points.")
(defconst difffontify--header-font-size 10)

(defconst difffontify--diff-faces
  '((diff-file-header nil nil bold)
    ;; These diff faces are listed, without attributes, so that
    ;; `difffontify--wrap-lines' can recognize hunk lines.
    (diff-indicator-added nil nil)
    (diff-added nil nil)
    (diff-context nil nil))
  "Face specifications for diff faces, except deleted lines, in both modes.")

(defconst difffontify--mono-faces
  `((font-lock-keyword-face nil nil bold)
    (font-lock-builtin-face nil nil bold)
    (font-lock-type-face nil nil bold)
    (font-lock-warning-face nil nil bold)
    (font-lock-function-name-face nil nil bold italic)
    ;; Inherits from `font-lock-function-name-face', but only definitions are
    ;; highlighted.
    (font-lock-function-call-face nil nil)
    (font-lock-comment-face nil nil italic)
    (font-lock-comment-delimiter-face nil nil italic)
    (font-lock-doc-face nil nil italic)
    (font-lock-doc-markup-face nil nil italic)
    (font-lock-preprocessor-face nil nil italic)
    (diff-removed nil "#e6e6e6")
    (diff-indicator-removed nil "#e6e6e6")
    ,@difffontify--diff-faces)
  "Face specifications for black and white.
The format is that of `ps-black-white-faces'.  A face that is not listed,
and does not inherit from a listed face, is printed in the regular font.")

(defconst difffontify--color-faces
  `((font-lock-keyword-face "#00008b" nil bold)
    (font-lock-builtin-face "#00008b" nil bold)
    (font-lock-type-face "#00008b" nil bold)
    (font-lock-warning-face "#8b0000" nil bold)
    (font-lock-function-name-face "#5a005a" nil bold italic)
    (font-lock-function-call-face nil nil)
    (font-lock-comment-face "#006400" nil italic)
    (font-lock-comment-delimiter-face "#006400" nil italic)
    (font-lock-doc-face "#006400" nil italic)
    (font-lock-doc-markup-face "#006400" nil italic)
    (font-lock-preprocessor-face "#6b3a00" nil italic)
    (font-lock-string-face "#8b0000" nil)
    (diff-removed nil "#ffe4e4")
    (diff-indicator-removed nil "#ffe4e4")
    ,@difffontify--diff-faces)
  "Face specifications for color, in the format of `ps-black-white-faces'.
Each face has the same font as in `difffontify--mono-faces', so that a color
printout is legible on a black-and-white printer.  Each foreground color has
a contrast ratio of at least 7:1 against white.")

(defvar ps-multibyte-buffer)            ; in ps-mule.el
(defvar c-buffer-is-cc-mode)            ; in cc-vars.el
(declare-function c-foreign-init-lit-pos-cache "cc-engine" ())

(defvar difffontify--header-title nil
  "The diff's name, which starts each page header.")

(defvar-local difffontify--images nil
  "The images that follow the diff's text, as a list of `difffontify--image'.
Image N, which a note in the diff's text names, is element N - 1.")

(defvar difffontify--new-side nil
  "The new side of the hunk whose old side is being fontified, or nil.
It is non-nil if the old side is fontified using the new file.  It is a cons
\(TEXT . LINE), as returned by `difffontify--new-side-of-hunk'.")


;;; Commands

;;;###autoload
(defun difffontify-pdf (&optional invert-color)
  "Write the current buffer's diff, with syntax highlighting, to a PDF file.
The file is named after the diff file, or for a `*Diff*' buffer, after the
new file or directory.  An existing file is overwritten.  Use color if
`difffontify-color' is non-nil; a prefix argument INVERT-COLOR inverts that.
Return the PDF file name."
  (interactive "P")
  (let ((pdf (difffontify--pdf-file-name)))
    (difffontify--write-pdf pdf (difffontify--title pdf)
                            (difffontify--color-p invert-color))
    (message "Wrote %s" pdf)
    pdf))

;;;###autoload
(defun difffontify-print (&optional invert-color)
  "Print the diff in the current buffer, with syntax highlighting.
Run `difffontify-lpr-command' on a temporary PDF file, and delete the file if
printing succeeds.  Use color if `difffontify-color' is non-nil; a prefix
argument INVERT-COLOR inverts that."
  (interactive "P")
  (let ((title (difffontify--title (difffontify--pdf-file-name)))
        (pdf (make-temp-file "difffontify-" nil ".pdf")))
    (condition-case err
        (difffontify--write-pdf pdf title (difffontify--color-p invert-color))
      ;; `make-temp-file' created the file, so delete it.
      (t (delete-file pdf)
         (signal (car err) (cdr err))))
    (with-temp-buffer
      (if (eql 0 (call-process difffontify-lpr-command nil t nil pdf))
          (progn
            (delete-file pdf)
            (message "Printed %s" title))
        (let ((output (string-trim (buffer-string))))
          (error "%s failed, so %s was not deleted%s"
                 difffontify-lpr-command pdf
                 (if (string-empty-p output) "" (concat ": " output))))))))

(defun difffontify-batch-pdf ()
  "Write a PDF file for each diff file named in `command-line-args-left'.
Usage:
  emacs -Q --batch -l difffontify.el -f difffontify-batch-pdf FILE.diff ..."
  (unless noninteractive
    (error "`difffontify-batch-pdf' is only for batch mode"))
  (dolist (file command-line-args-left)
    (with-current-buffer (find-file-noselect file)
      (difffontify-pdf)))
  (setq command-line-args-left nil))


;;; File names

(defun difffontify--color-p (invert)
  "Return non-nil if the output should use color.
INVERT non-nil inverts `difffontify-color'."
  (xor invert difffontify-color))

(defun difffontify--pdf-file-name ()
  "Return the name of the PDF file for the diff in the current buffer."
  (if buffer-file-name
      (concat buffer-file-name ".pdf")
    (let ((new (difffontify--new-file-name)))
      (expand-file-name
       (if new
           (concat (file-name-nondirectory (directory-file-name new))
                   ".diff.pdf")
         "diff.pdf")))))

(defun difffontify--new-file-name ()
  "Return the new file or directory in the current buffer's diff, or nil.
In a `*Diff*' buffer, the first line is the diff command, whose last
argument is the new file or directory.  Otherwise, use the first \"+++\"
line."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (cond ((looking-at "diff .*")
             (car (last (split-string-shell-command (match-string 0)))))
            ((re-search-forward "^\\+\\+\\+ \\([^\t\n]+\\)" nil t)
             (match-string 1))))))

(defun difffontify--title (pdf)
  "Return the page header for the PDF file named PDF."
  (if buffer-file-name
      (file-name-nondirectory buffer-file-name)
    (file-name-nondirectory (file-name-sans-extension pdf))))


;;; Fontification

(defun difffontify--faces (color)
  "Return the face specifications for COLOR (non-nil) or black and white."
  (if color difffontify--color-faces difffontify--mono-faces))

(defun difffontify--prepare (color)
  "Return a new buffer that holds the current buffer's diff, ready to print.
The diff is simplified (see `difffontify--simplify'), each character's
`face' property is a list of faces from `difffontify--faces' for COLOR, each
line has a `difffontify-location' property (see
`difffontify--mark-locations'), long lines are wrapped, and the \"Diff
finished\" line that ends a `*Diff*' buffer is omitted.  The changes to
each image file are replaced by notes, and `difffontify--images' holds the
images (see `difffontify--extract-images').  The caller must kill the
buffer."
  (let ((text (save-restriction
                (widen)
                (buffer-substring-no-properties (point-min) (point-max))))
        ;; `diff-mode' highlights a hunk using the real files only if
        ;; `diff-default-directory' is non-nil.  `diff' sets it; for a diff
        ;; file, the compared files' names are relative to the diff file's
        ;; directory.
        (dir (or diff-default-directory
                 (and buffer-file-name (file-name-directory buffer-file-name))
                 default-directory))
        (buffer (generate-new-buffer " *difffontify*"))
        images)
    (with-current-buffer buffer
      (insert text)
      (setq default-directory dir)
      (difffontify--delete-diff-finished)
      ;; Before simplifying, which can change the hunks' lines.
      (setq images (difffontify--extract-images))
      (difffontify--simplify)
      ;; A fresh buffer, rather than the user's buffer, so that the user's
      ;; settings (such as `diff-refine', whose faces would hide the syntax
      ;; faces) and hooks do not affect the result, and the user's buffer is
      ;; not modified.
      (let ((diff-font-lock-syntax 'hunk-also)
            ;; `image-mode' signals an error when the display cannot show
            ;; images, as in batch mode, and it never highlights text.
            ;; Without it, an SVG file falls through to `xml-mode'.
            (auto-mode-alist (cl-remove-if (lambda (entry)
                                             (eq (cdr entry) 'image-mode))
                                           auto-mode-alist))
            (diff-refine nil)
            (diff-font-lock-prettify nil)
            (orig-fontify-hunk (symbol-function 'diff-syntax-fontify-hunk))
            (orig-fontify-props (symbol-function 'diff-syntax-fontify-props))
            (orig-file-names (symbol-function 'diff-hunk-file-names))
            (orig-font-lock-ensure (symbol-function 'font-lock-ensure)))
        (delay-mode-hooks (diff-mode))
        (setq-local diff-default-directory dir)
        (setq tab-width 8)
        (cl-letf (((symbol-function 'diff-syntax-fontify-hunk)
                   (lambda (beg end old)
                     (let ((difffontify--new-side
                            (and old (difffontify--new-side-of-hunk
                                      orig-file-names beg end))))
                       (funcall orig-fontify-hunk beg end old))))
                  ((symbol-function 'diff-syntax-fontify-props)
                   (lambda (file text line-nb &optional hunk-only)
                     (difffontify--fontify-props
                      orig-fontify-props file text line-nb hunk-only)))
                  ((symbol-function 'font-lock-ensure)
                   (lambda (&optional beg end)
                     (difffontify--font-lock-ensure
                      orig-font-lock-ensure beg end)))
                  ((symbol-function 'diff-hunk-file-names)
                   ;; When fontifying the old side using the new file, the
                   ;; old side's file names are the new side's.
                   (lambda (&optional old)
                     (mapcar #'difffontify--strip-git-prefix
                             (funcall orig-file-names
                                      (and old
                                           (not difffontify--new-side)))))))
          ;; Major modes for the compared files print messages, such as
          ;; Python's "Can't guess python-indent-offset".
          (let ((inhibit-message t))
            (font-lock-ensure))))
      (difffontify--embolden-diff-lines)
      (difffontify--flatten-faces (difffontify--faces color))
      (difffontify--latin-1)
      (difffontify--mark-locations)
      (difffontify--wrap-lines (difffontify--line-width))
      ;; `ps-print' calls `font-lock-ensure', which would replace the faces.
      (setq-local font-lock-ensure-function #'ignore)
      ;; After calling `diff-mode', which kills local variables.
      (setq difffontify--images images)
      (set-buffer-modified-p nil))
    buffer))

(defun difffontify--delete-diff-finished ()
  "Delete the \"Diff finished\" line, and the blank line before it, at the end.
`diff' appends them to a `*Diff*' buffer, and a diff file saved from that
buffer contains them too."
  (save-excursion
    (goto-char (point-max))
    (when (re-search-backward "^\nDiff finished.*\n?\\'"
                              (line-beginning-position -1) t)
      (replace-match ""))))

(defun difffontify--simplify ()
  "Replace the diff in the current buffer by its simplification.
Run `difffontify-simplify-command' on the buffer, if it is non-nil."
  (when difffontify-simplify-command
    (let ((coding-system-for-write 'utf-8-unix)
          (coding-system-for-read 'utf-8-unix)
          (output (generate-new-buffer " *difffontify-simplify*")))
      (unwind-protect
          (let ((status (call-process-region (point-min) (point-max)
                                             difffontify-simplify-command
                                             nil output nil
                                             "--mark-blanked")))
            (unless (eql 0 status)
              (error "Program %s failed: %s" difffontify-simplify-command
                     (string-trim (with-current-buffer output
                                    (buffer-string)))))
            (erase-buffer)
            (insert-buffer-substring output))
        (kill-buffer output)))))

(defun difffontify--fontify-props (orig file text line-nb hunk-only)
  "Call ORIG, which is `diff-syntax-fontify-props'.
Pass it FILE, TEXT, LINE-NB, and HUNK-ONLY.  If `difffontify--new-side' is
non-nil, TEXT is the old side of a hunk, and the current buffer holds the
new file; then first try fontifying TEXT in place of the new side (see
`difffontify--old-side-props').  When `diff-mode' highlights a hunk using a
real file but cannot find the hunk text in the file, it does not highlight
the hunk at all.  That happens if `difffontify--simplify' blanked out a
prefix of a line in the hunk; then use the file's text for that line (see
`difffontify--unblanked-props').  It also happens if the file was changed
after the diff was made, or if the diff ignored whitespace \(diff -b); then
highlight the hunk text alone."
  (or (and difffontify--new-side
           (not hunk-only)
           (difffontify--old-side-props orig file text line-nb))
      (funcall orig file text line-nb hunk-only)
      (and (not hunk-only)
           (difffontify--unblanked-props orig text line-nb))
      (and (not hunk-only)
           ;; As in `diff-syntax-fontify-hunk', an error from the file's major
           ;; mode does not prevent highlighting the rest of the diff.
           (with-temp-buffer
             (insert text)
             (with-demoted-errors "%S"
               (funcall orig file text line-nb t))))))

(defun difffontify--font-lock-ensure (orig beg end)
  "Call ORIG, which is `font-lock-ensure', on BEG and END.
If the current buffer is in a CC Mode major mode, such as `java-mode', first
clear CC Mode's caches of where comments and strings are.  In Emacs 30.2 and
31.1, `c-common-init' leaves wrong entries in those caches:  it calls
`c-unmark-<>-around-region' as though the whole buffer had just been
inserted, so that function gives every character punctuation syntax while it
looks for comments, and it caches what it finds.  When the region to fontify
starts inside a comment, as when a hunk starts in the middle of a Javadoc
comment, `c-font-lock-doc-comments' can then take the start of an earlier
comment for the start of the comment, and signal \"Invalid search bound
\(wrong side of point)\"."
  (when (bound-and-true-p c-buffer-is-cc-mode)
    (c-foreign-init-lit-pos-cache))
  (funcall orig beg end))

(defun difffontify--new-side-of-hunk (file-names beg end)
  "Return the new side of the given hunk, for fontifying its old side.
BEG and END delimit a hunk in the current buffer, which is in `diff-mode'.
FILE-NAMES is the original `diff-hunk-file-names', which returns the hunk's
file names as they appear in the diff, such as (\"a/src/Foo.java\").

The result is a cons (TEXT . LINE), where TEXT is the text of the new side
without its final newline, and LINE is the line of the new file where it
starts, as in (\"int x;\" . 42).  If the hunk only deletes lines, then TEXT
is \"\" and the deleted lines follow line LINE, as in (\"\" . 41) for the
header \"@@ -42 +41,0 @@\".  Return nil unless the hunk is a unified hunk
and the diff's old and new file names are the same file name prefixed by
\"a/\" and \"b/\", as in \"git diff\" for a file that was not renamed.

`difffontify--strip-git-prefix' maps both of those names to the same file,
which holds one version, usually the new one.  The old side, which is not
in that file, would be fontified without the file's context; for example,
deleted lines in a block comment would not be shown as a comment.  So the
old side is fontified using the new file (see
`difffontify--old-side-props'), and both sides get the same context."
  (save-excursion
    (goto-char beg)
    (and (let ((old (car (funcall file-names t)))
               (new (car (funcall file-names nil))))
           (and old new
                (string-prefix-p "a/" old)
                (string-prefix-p "b/" new)
                (equal (substring old 2) (substring new 2))))
         (looking-at "@@ -[0-9]+\\(?:,[0-9]+\\)? \\+\\([0-9]+\\)")
         (let ((line (string-to-number (match-string 1)))
               (text (ignore-errors
                       (diff-hunk-text (buffer-substring-no-properties beg end)
                                       t nil))))
           ;; Trim only newlines, unlike `diff-syntax-fontify-hunk':  the
           ;; last line's trailing whitespace is needed to match the whole
           ;; line in the file (see `difffontify--join-blanked').
           (and text (cons (string-trim-right text "\n+") line))))))

(defun difffontify--old-side-props (orig file text line-nb)
  "Return the properties of TEXT, the old side of a hunk, from the new file.
ORIG is `diff-syntax-fontify-props'.  FILE is the name of the new file,
which selects the major mode, as in \"src/Foo.java\".  LINE-NB is the old
side's (START-LINE COUNT) from the hunk header, as in (42 7) for
\"@@ -42,7 +41,6 @@\".  The current buffer holds the new file, and
`difffontify--new-side' holds the new side of the hunk.

Replace the new side in the buffer by TEXT, or insert TEXT after the new
side's line if the new side is empty, and return the result of calling
ORIG on FILE, TEXT, and LINE-NB with the line where TEXT now starts.  The
new side can have blanked prefixes (see `difffontify--unblanked-props'), but
TEXT has none.  Return nil if the buffer does not contain the new side."
  (let* ((new-text (car difffontify--new-side))
         (line (cdr difffontify--new-side))
         (start
          (if (string-empty-p new-text)
              ;; The hunk only deletes lines, which follow line LINE.
              (progn
                (goto-char (point-min))
                (and (zerop (forward-line line))
                     (progn
                       (unless (bolp)
                         (insert "\n"))
                       (save-excursion (insert "\n"))
                       (point))))
            (let ((found (difffontify--join-blanked-near
                          (split-string new-text "\n") line t)))
              (and found
                   (let ((start (car found)))
                     (delete-region
                      start
                      (+ start (length (string-join (cadr found) "\n"))))
                     start))))))
    (and start
         (progn
           (goto-char start)
           (insert text)
           (funcall orig file text
                    (cons (line-number-at-pos start) (cdr line-nb)))))))

(defun difffontify--unblanked-props (orig text line-nb)
  "Return the properties of TEXT, a hunk with blanked prefixes, or nil.
ORIG is `diff-syntax-fontify-props', and LINE-NB is as for ORIG.  The
current buffer holds the file that the hunk is from, in its major mode.

`difffontify--simplify' can split a line of the file into two lines of
TEXT:  a prefix of the line, followed by the line with that prefix replaced
by \"»\" and whitespace (see `difffontify--blanked-prefix').  The first
line of the pair can also end with a punctuation character that the file's
line replaces by another one, as when \"Stop.\" becomes \"Stop, then go.\";
then the second line shows the file's punctuation character, and the first
line's punctuation character takes the properties of the file's one.  Join
each such pair of lines into the file's line, call ORIG on the result, and
give each line of the pair the properties of its part of the file's line.  Look
for the result at line (car LINE-NB) of the file, and then anywhere in the
file, as ORIG does.  Return nil if TEXT contains no such pair, or if the
result is not in the file."
  (let* ((joined (cdr (difffontify--join-blanked-near
                       (split-string text "\n") (car line-nb))))
         (props (and joined
                     (funcall orig nil (string-join (car joined) "\n")
                              line-nb))))
    (and props
         (cl-mapcan
          (lambda (line-props split)
            (if (null split)
                (list line-props)
              (cl-destructuring-bind (line-length prefix-length blanked-length)
                  split
                (list (difffontify--props-part line-props 0 line-length 0)
                      (difffontify--props-part
                       line-props prefix-length nil
                       (- prefix-length blanked-length))))))
          props (cdr joined)))))

(defun difffontify--join-blanked-near (lines line &optional unsplit)
  "Return LINES, a hunk's lines, as lines of the file in the current buffer.
Look for them at line LINE of the file, and then at the start of each line,
as `diff-syntax-fontify-props' does.  The result is a cons (START . JOINED),
where START is the position of the first of the file's lines and JOINED is
the result of `difffontify--join-blanked', which is passed UNSPLIT.  Return
nil if the file does not contain the lines."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- line))
    (let ((joined (difffontify--join-blanked lines unsplit)))
      (unless joined
        (goto-char (point-min))
        (while (not (or (eobp)
                        (setq joined
                              (difffontify--join-blanked lines unsplit))))
          (forward-line 1)))
      (and joined (cons (line-beginning-position) joined)))))

(defun difffontify--join-blanked (lines &optional unsplit)
  "Return LINES, a hunk's lines, as the lines of the file at point, or nil.
In LINES, a line of the file can be split into two lines, as described in
`difffontify--unblanked-props'.  The result is a cons (FILE-LINES . SPLITS).
FILE-LINES are the lines of the file, starting at the line at point, that
LINES show.  SPLITS has one element per element of FILE-LINES:  nil if the
line is one of LINES, or else a list (LINE-LENGTH PREFIX-LENGTH
BLANKED-LENGTH) if LINES show the line as a line of length LINE-LENGTH
that starts with a prefix of the file's line, of length PREFIX-LENGTH,
followed by a line that starts with the prefix's replacement, of length
BLANKED-LENGTH (see `difffontify--split').  Return nil if LINES do not show
the file's lines at point, or if they split no line and UNSPLIT is nil."
  (save-excursion
    (forward-line 0)
    (let (file-lines splits)
      (catch 'mismatch
        (while lines
          (when (eobp)
            (throw 'mismatch nil))
          (let ((line (pop lines))
                (file-line (buffer-substring-no-properties
                            (point) (line-end-position)))
                split)
            (cond ((equal line file-line)
                   (push nil splits))
                  ((and lines
                        (setq split
                              (difffontify--split line (car lines) file-line)))
                   (pop lines)
                   (push split splits))
                  (t (throw 'mismatch nil)))
            (push file-line file-lines)
            (forward-line 1)))
        (and (or unsplit (cl-some #'identity splits))
             (cons (nreverse file-lines) (nreverse splits)))))))

(defconst difffontify--replaceable-punctuation '(?. ?, ?\; ?: ?? ?!)
  "The punctuation characters that can end a line that a simplified diff splits.
A punctuation character that ends the first line of such a pair can be
replaced by another one in the file's line.  It matches PUNCTUATION in
diff-simplify.py.")

(defun difffontify--split (line next file-line)
  "Return how LINE and NEXT, two lines of a hunk, show FILE-LINE, or nil.
The result is a list (LINE-LENGTH PREFIX-LENGTH BLANKED-LENGTH), as
described in `difffontify--join-blanked', if LINE is FILE-LINE's prefix of
length PREFIX-LENGTH, and NEXT is the replacement of that prefix (see
`difffontify--blanked-prefix'), of length BLANKED-LENGTH, followed by the
rest of FILE-LINE.  The prefix is not blank.  LINE can also end with a
character in `difffontify--replaceable-punctuation' that follows that
prefix, if the rest of FILE-LINE starts with a character in that list.  For
example, \"x.\" and \"», y\" show \"x, y\", and the result is (2 1 1)."
  (let* ((line-length (length line))
         (shortened-length (1- line-length)))
    (cl-loop for prefix-length
             in (if (and (< 0 shortened-length (length file-line))
                         (memq (aref line shortened-length)
                               difffontify--replaceable-punctuation)
                         (memq (aref file-line shortened-length)
                               difffontify--replaceable-punctuation))
                    (list line-length shortened-length)
                  (list line-length))
             for prefix = (substring line 0 prefix-length)
             for blanked = (difffontify--blanked-prefix prefix)
             when (and (not (string-blank-p prefix))
                       (string-prefix-p blanked next)
                       (equal file-line
                              (concat prefix
                                      (substring next (length blanked)))))
             return (list line-length prefix-length (length blanked)))))

(defun difffontify--props-part (line-props start end shift)
  "Return the part of LINE-PROPS from column START to END, moved left by SHIFT.
LINE-PROPS is a list of elements (FROM TO FACE), as in the result of
`diff-syntax-fontify-props'.  END nil means the end of the line."
  (cl-loop for (from to face) in line-props
           for part-from = (max from start)
           for part-to = (if end (min to end) to)
           when (< part-from part-to)
           collect (list (- part-from shift) (- part-to shift) face)))

(defun difffontify--blanked-prefix (text)
  "Return the text that replaces TEXT, a prefix of a line, in a simplified diff.
It occupies the same columns as TEXT, when displayed, as in
\"diff-simplify.py --mark-blanked\":  it is \"»\" and whitespace.  Each tab
stays a tab, and each other character becomes as many spaces as its width:
two for a wide character such as a CJK ideograph, and none for a combining
mark.  Then \"»\" replaces a leading space, or precedes a leading tab, which
still ends at the same tab stop."
  (let ((whitespace
         (mapconcat (lambda (char)
                      (if (eq char ?\t)
                          "\t"
                        (make-string (char-width char) ?\s)))
                    text "")))
    (cond ((string-empty-p whitespace) whitespace)
          ((string-prefix-p " " whitespace)
           (concat "»" (substring whitespace 1)))
          (t (concat "»" whitespace)))))

(defun difffontify--strip-git-prefix (file)
  "Return FILE, a file name from a diff, without a leading \"a/\" or \"b/\".
\"git diff\" writes the old file \"dir/foo.c\" as \"a/dir/foo.c\" and the new
file as \"b/dir/foo.c\"."
  (if (string-match-p "\\`[ab]/" file)
      (substring file 2)
    file))

(defun difffontify--embolden-diff-lines ()
  "Give the `diff-file-header' face to each file header line.
These lines start with \"diff \" (from \"diff -r\", \"git diff\", or the first
line of a `*Diff*' buffer), \"--- \", or \"+++ \".  `diff-mode' gives the first
kind the same face as other header lines, and gives the `diff-file-header'
face to only the file name in the others."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "^\\(?:diff \\|--- \\|\\+\\+\\+ \\).*$" nil t)
      ;; A deleted line can start with "--- ", but its face is not
      ;; `diff-header'.
      (when (memq 'diff-header
                  (ensure-list (get-text-property (match-beginning 0) 'face)))
        (add-face-text-property (match-beginning 0) (match-end 0)
                                'diff-file-header)))))

(defun difffontify--flatten-faces (specs)
  "Replace overlay faces and `face' properties by lists of faces from SPECS.
SPECS is in the format of `ps-black-white-faces'.  At each position, the list
holds the overlays' faces (`diff-mode' highlights syntax with overlays)
followed by the `face' property's faces, each replaced by itself or the
nearest face it inherits from that is in SPECS, or omitted if there is none.
`ps-print' uses only an overlay's face, if there is one, so without this,
syntax-highlighted text on a deleted line would not be shaded."
  (let ((pos (point-min))
        runs)
    (while (< pos (point-max))
      (let ((next (min (next-single-property-change pos 'face nil (point-max))
                       (next-overlay-change pos)))
            (overlays (sort (cl-remove-if-not (lambda (o) (overlay-get o 'face))
                                              (overlays-at pos))
                            (lambda (o1 o2)
                              (> (or (overlay-get o1 'priority) 0)
                                 (or (overlay-get o2 'priority) 0))))))
        (push (list pos next
                    (delete-dups
                     (difffontify--spec-faces
                      (append
                       (mapcar (lambda (o) (overlay-get o 'face)) overlays)
                       (ensure-list (get-text-property pos 'face)))
                      specs)))
              runs)
        (setq pos next)))
    (remove-overlays)
    (dolist (run runs)
      (put-text-property (nth 0 run) (nth 1 run) 'face (nth 2 run)))))

(defun difffontify--spec-faces (face specs)
  "Return a list of the faces in SPECS that correspond to FACE.
FACE is a value of a `face' property:  a face, an anonymous face, or a list
of them."
  (cond ((null face) nil)
        ((symbolp face)
         (let ((spec-face (difffontify--spec-face face specs)))
           (and spec-face (list spec-face))))
        ((keywordp (car face))
         (difffontify--spec-faces (plist-get face :inherit) specs))
        ((memq (car face) '(foreground-color background-color))
         nil)
        (t
         (mapcan (lambda (f) (difffontify--spec-faces f specs)) face))))

(defun difffontify--spec-face (face specs)
  "Return FACE or the nearest face it inherits from that is in SPECS, or nil."
  (let (seen)
    (while (and face
                (not (assq face specs))
                (not (memq face seen)))
      (push face seen)
      (let ((inherit (and (facep face) (face-attribute face :inherit nil nil))))
        (setq face (if (listp inherit) (car inherit) inherit))))
    (and face (assq face specs) face)))


;;; Latin 1

(defun difffontify--latin-1 ()
  "Replace each character that is not in Latin 1 by an approximation, or \"?\".
The replacement has the same text properties as the character."
  (save-excursion
    (let ((replacements (difffontify--latin-1-replacements
                         (difffontify--non-latin-1-chars))))
      (goto-char (point-min))
      (while (re-search-forward "[^\u0000-\u00ff]" nil t)
        (let ((props (text-properties-at (1- (point))))
              (replacement (gethash (char-before) replacements)))
          (delete-char -1)
          (insert (apply #'propertize replacement props)))))))

(defun difffontify--latin-1-string (string)
  "Return STRING, with each character that is not in Latin 1 approximated.
See `difffontify--latin-1'."
  (with-temp-buffer
    (insert string)
    (difffontify--latin-1)
    (buffer-string)))

(defun difffontify--non-latin-1-chars ()
  "Return a list of the distinct characters in the buffer that are not in Latin 1."
  (save-excursion
    (goto-char (point-min))
    (let (chars)
      (while (re-search-forward "[^\u0000-\u00ff]" nil t)
        (cl-pushnew (char-before) chars))
      chars)))

(defun difffontify--latin-1-replacements (chars)
  "Return a hash table that maps each of CHARS to its Latin-1 approximation.
Run `difffontify-latin-1-command' on CHARS, one per line."
  (let ((table (make-hash-table))
        ;; A character that UTF-8 cannot encode, such as a raw byte, would make
        ;; the program read all of its input as Windows-1252.
        (unicode (cl-remove-if (lambda (c) (> c (max-char t))) chars)))
    (dolist (c chars)
      (puthash c "?" table))
    (when unicode
      (with-temp-buffer
        (insert (mapconcat #'string unicode "\n") "\n")
        (let* ((coding-system-for-write 'utf-8-unix)
               (coding-system-for-read 'latin-1-unix)
               (status (call-process-region (point-min) (point-max)
                                            difffontify-latin-1-command
                                            t t nil))
               (lines (split-string (buffer-string) "\n")))
          (unless (and (eql 0 status)
                       ;; The output ends with a newline.
                       (= (length lines) (1+ (length unicode))))
            (error "Program %s failed: %s" difffontify-latin-1-command
                   (string-trim (buffer-string))))
          (cl-mapc (lambda (c line) (puthash c line table))
                   unicode lines))))
    table))

;;; Locations

(defconst difffontify--hunk-header-re
  (concat diff-hunk-header-re "\\|^@@@+ .* @@@+")
  "Matches a hunk header, including one in a combined diff from \"git diff\".
In a combined diff (as for a merge), a hunk header such as
\"@@@ -1,3 -1,3 +1,4 @@@\" has one more \"@\" at each end than the diff
has parents, and each line of the hunk starts with one prefix character per
parent.")

(defun difffontify--mark-locations ()
  "Give each line of each hunk a `difffontify-location' property.
Its value is a cons (FILE . FUNCTION), such as (\"src/Foo.java\" .
\"bar() {\"), that holds the file and the function (or nil) at that line,
for the page header.  The hunk header is part of the hunk, and lines
outside hunks get no property.  The function comes from the last line of
the hunk, up to and including that line, that defines a function (that has
`font-lock-function-name-face'), or else from the function context in the
hunk header; see `difffontify--function'.  Call this after
`difffontify--flatten-faces', which gives that face to definitions only."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward difffontify--hunk-header-re nil t)
      (goto-char (match-beginning 0))
      (let* ((start (point))
             (prefix-length (difffontify--hunk-prefix-length))
             ;; At least the hunk header, so that the loop terminates.
             (end (max (save-excursion (difffontify--end-of-hunk))
                       (line-beginning-position 2)))
             (file (difffontify--hunk-file))
             (code (and file (difffontify--code-file-p file)))
             (function (difffontify--function (difffontify--hunk-function)
                                              code))
             (location (difffontify--location file function)))
        (while (< (point) end)
          (let ((bol (point))
                (eol (line-end-position)))
            (when (and (> bol start) (difffontify--defines-function-p bol eol))
              (setq function (difffontify--function
                              (buffer-substring-no-properties
                               (min (+ bol prefix-length) eol) eol)
                              code)
                    location (difffontify--location file function)))
            (forward-line 1)
            ;; Each line of the hunk until the next definition gets the same
            ;; cons, so the lines' text properties form one interval.
            (put-text-property bol (min (point) end)
                               'difffontify-location location)))
        (goto-char end)))))

(defun difffontify--location (file function)
  "Return the location for FILE and FUNCTION, which can be nil.
It is (FILE . FUNCTION), or nil if FILE is nil."
  (and file (cons file function)))

(defun difffontify--code-file-p (file)
  "True if FILE is in a programming language.
That is, the major mode that `auto-mode-alist' gives for FILE's name derives
from `prog-mode'.  This loads the major mode, if necessary."
  (let ((mode (assoc-default file auto-mode-alist #'string-match)))
    (and (symbolp mode)
         (fboundp mode)
         (progn
           (let ((definition (indirect-function mode)))
             (when (autoloadp definition)
               (autoload-do-load definition)))
           (provided-mode-derived-p mode 'prog-mode)))))

(defun difffontify--function (definition code)
  "Return DEFINITION, a line that defines a function, for a page header.
CODE is true if DEFINITION is in a programming language; then omit its
annotations, modifiers, and return type (see
`difffontify--simplify-definition').  Prose, such as the function context
that \"git diff\" writes for a Markdown file, is not simplified.  Also omit
leading and trailing whitespace, and replace each other run of spaces and
tabs by one space, because a page header has no tab stops.  Return nil if
DEFINITION is nil or nothing remains."
  (and definition
       (let ((result (string-trim
                      (replace-regexp-in-string "[ \t]+" " " definition))))
         (when code
           (setq result (difffontify--simplify-definition result)))
         (and (not (string-empty-p result)) result))))

(defconst difffontify--annotation-re
  (concat "@[[:alpha:]_$][[:alnum:]_$.]*"
          ;; Arguments, with parentheses nested at most one level.
          "\\(?:([^()]*\\(?:([^()]*)[^()]*\\)*)\\)? ?")
  "Matches a Java annotation and the space after it, if any.
Examples are \"@Override\" and \"@SuppressWarnings(\"unchecked\")\".  It also
matches the Java keyword \"@interface\".")

(defconst difffontify--modifiers-re
  (concat "\\`\\(?:"
          (regexp-opt '("public" "protected" "private" "static" "final"
                        "abstract" "synchronized" "native" "strictfp" "default"
                        "transient" "volatile" "sealed" "non-sealed")
                      "\\(?:")
          " \\)+")
  "Matches the Java modifiers, such as \"public static \", that start a line.")

(defconst difffontify--return-type-re
  (concat "\\`\\([^(=]*[] *&>]\\)"
          "\\([[:alpha:]_$~][[:alnum:]_$:~]*\\(?:<[^()]*>\\)? ?(\\)")
  "Matches a function definition that starts with a return type or keyword.
Examples are \"int f(\", \"Map<K, V> get(\", and \"def f(\".  Group 1
matches the text before the function name, and group 2 matches the function
name (and any type parameters) through the \"(\" that follows it.  Text that
contains \"=\" before the \"(\", as in JavaScript's \"const f = function(\",
is not a return type.")

(defconst difffontify--keep-before-name-re
  (concat "\\(?:\\`\\|[^[:alnum:]_$]\\)"
          (regexp-opt '("class" "interface" "enum" "record" "struct" "union"
                        "operator")
                      "\\(?:")
          " \\'")
  "Matches text that ends with a keyword that must stay before the next word.
Examples are \"class \", as in Python's \"class Foo(Base):\", and
\"operator \", as in C++'s \"operator int()\".")

(defconst difffontify--keyword-name-re
  (concat "\\`" (regexp-opt '("function" "async") "\\(?:") " ?(")
  "Matches a keyword and the \"(\" after it, at the start of a string.
An example is \"function(\", as in JavaScript's \"foo: function(x) {\".  The
keyword is not a function name.")

(defun difffontify--simplify-definition (definition)
  "Return DEFINITION, a line that defines a function, simplified.
DEFINITION has no tabs, no runs of spaces, and no leading or trailing
whitespace.  Omit Java annotations, leading Java modifiers, and the return
type or keyword (such as \"def\") before the function name.  For example,
return \"count(int x) {\" for \"@Pure public static int count(@NonNull int x)
{\"."
  (let* ((case-fold-search nil)
         (result
          (string-trim
           (replace-regexp-in-string
            " +" " "
            (replace-regexp-in-string
             difffontify--annotation-re
             (lambda (annotation)
               (if (equal (string-trim-right annotation) "@interface")
                   annotation
                 ""))
             definition)))))
    (setq result (replace-regexp-in-string difffontify--modifiers-re "" result))
    (when (and (string-match difffontify--return-type-re result)
               (not (string-match-p difffontify--keep-before-name-re
                                    (match-string 1 result)))
               (not (string-match-p difffontify--keyword-name-re
                                    (substring result (match-beginning 2)))))
      (setq result (substring result (match-beginning 2))))
    result))

(defun difffontify--hunk-prefix-length ()
  "Return the number of prefix characters in each line of the hunk at point.
For example, it is 1 for \"+\" in a unified diff, and 2 for \"! \" in a
context diff or \"< \" in a normal diff."
  (cond ((looking-at "@\\(@+\\)@ ") (length (match-string 1)))
        ((looking-at "@@ ") 1)
        (t 2)))

(defun difffontify--end-of-hunk ()
  "Return the end of the hunk whose header is at point."
  (if (looking-at "@@@")
      (progn
        (forward-line 1)
        (if (re-search-forward "^[^-+ \\]" nil t)
            (match-beginning 0)
          (point-max)))
    (diff-end-of-hunk)))

(defun difffontify--hunk-file ()
  "Return the name of the file that the hunk at point changes, or nil.
It is the new file, or the old file if the hunk deletes the file.  A \"git
diff\" prefix such as \"b/\" is omitted."
  (let ((name (cl-find "/dev/null" (diff-hunk-file-names) :test-not #'equal)))
    (and name (difffontify--strip-git-prefix (substring-no-properties name)))))

(defun difffontify--hunk-function ()
  "Return the function context in the hunk header at point, or nil.
\"diff -p\" and \"git diff\" write it after the line numbers, as in
\"@@ -10,7 +10,8 @@ void bar() {\"."
  (and (looking-at "\\(?:@@+ .*? @@+\\|\\*\\{15\\}\\)\\(.*\\)")
       (match-string-no-properties 1)))

(defun difffontify--defines-function-p (bol eol)
  "Return non-nil if the text from BOL to EOL defines a function.
That is, some of it has `font-lock-function-name-face', other than a LaTeX
environment name, as in \"\\begin{equation}\"."
  (save-excursion
    (let ((pos bol)
          found)
      (while (and (not found) (< pos eol))
        (goto-char pos)
        (if (and (memq 'font-lock-function-name-face
                       (get-text-property pos 'face))
                 (not (looking-back "\\\\\\(?:begin\\|end\\){" bol)))
            (setq found t)
          (setq pos (next-single-property-change pos 'face nil eol))))
      found)))

(defun difffontify--header ()
  "Return the parts of the left part of the current page's header.
The result is a list of four strings (TITLE FILE NAME PARAMETERS), any of
which but TITLE can be empty.  TITLE is `difffontify--header-title',
followed on the first page by the date.  On each other page, FILE and the
function come from the location (see `difffontify--mark-locations') at
point, if any:  NAME is \":  \" and the function up to the \"(\" that
starts its formal parameters, and PARAMETERS is the rest of the function.
For example, the parts can be (\"x.diff      \" \"src/Foo.java\" \":  get\"
\"(int n) {\").  Call this at the start of each page, with point at the
beginning of the page's first line."
  (let ((location (and (not (bobp))
                       (get-text-property (point) 'difffontify-location)))
        (separator "      "))
    (cond ((bobp)
           (list (concat difffontify--header-title separator
                         (format-time-string "%Y-%m-%d"))
                 "" "" ""))
          ((null location)
           (list difffontify--header-title "" "" ""))
          (t
           (let ((function (cdr location)))
             (if (and function
                      ;; A "(" before the function name, as in Lisp's "(defun
                      ;; foo (n)", does not start the formal parameters.
                      (string-match "\\`[^(]*[[:alnum:]_$>][ \t]*(" function))
                 (list (concat difffontify--header-title separator)
                       (car location)
                       (concat ":  " (substring function 0 (1- (match-end 0))))
                       (substring function (1- (match-end 0))))
               (list (concat difffontify--header-title separator)
                     (car location)
                     (if function (concat ":  " function) "")
                     "")))))))

(defun difffontify--output-header ()
  "Write PostScript that sets the current page's `DifffontifyHeaderParts'.
Its value is an array of the strings that `difffontify--header' returns.
`ps-print' calls this at the start of each page, with point at the beginning
of the page's first line."
  (ps-output "/DifffontifyHeaderParts [")
  (dolist (part (difffontify--header))
    ;; `ps-output-string' would write each non-ASCII character of a
    ;; multibyte string as its UTF-8 bytes, but the header font uses Latin 1.
    (ps-output-string (encode-coding-string part 'latin-1))
    (ps-output " "))
  (ps-output "] def\n"))

(defconst difffontify--header-prologue
  "% The parts of the left part of the current page's header:
% [TITLE FILE NAME PARAMETERS], as in Emacs's `difffontify--header'.
/DifffontifyHeaderParts [() () () ()] def

% The number of pages of images that follow the pages that ps-print writes.
/DifffontifyImagePages 0 def

% -- string
% Return the page number, followed if ShowNofN is true by \"/\" and the
% number of pages in the PDF, which includes DifffontifyImagePages.  This is
% ps-print's pagenumberstring, except for DifffontifyImagePages.
/DifffontifyPageNumber{
  PageNumber 32 string cvs
  ShowNofN{(/)strcat PageCount DifffontifyImagePages add 32 string cvs strcat}if
}def

% string -- width
/DfWidth{stringwidth pop}def

% string1 ... stringN N -- string1...stringN
% Return the concatenation of N strings, where N is at least 1.
/DfConcat{1 sub{strcat}repeat}def

% string max -- length
% Return the length of the longest prefix of string that is at most max wide.
/DfPrefixLength{
  /DfMax exch def
  dup length
  {dup 0 le{exit}if
   2 copy 0 exch getinterval DfWidth DfMax le{exit}if
   1 sub}loop
  exch pop
}def

% string max at-slash -- start true
% string max at-slash -- false
% Return the start of the longest suffix of string that is at most max wide.
% If at-slash is true, the suffix must start with \"/\".  Return false if there
% is no such suffix.
/DfSuffixStart{
  /DfAtSlash exch def /DfMax exch def /DfString exch def
  false
  0 1 DfString length{
    /DfStart exch def
    DfAtSlash{
      DfStart DfString length lt{DfString DfStart get 47 eq}{false}ifelse
    }{true}ifelse{
      DfString DfStart DfString length DfStart sub getinterval
      DfWidth DfMax le{pop DfStart true exit}if
    }if
  }for
}def

% -- string
% Return the left part of the current page's header, from
% DifffontifyHeaderParts, shortened if necessary so that it fits beside the
% page number.  To shorten it, first replace the end of PARAMETERS by \"...\",
% keeping the \"(\" and at least one character after it.  If that is not
% enough, omit PARAMETERS, and if that is not enough, also replace the start
% of FILE by \"...\", leaving whole path components if possible.  If that is
% not enough, replace the end of the whole header by \"...\".  Call this while
% showing the header, when the header font is the current font.
/DifffontifyHeader{
  /DfAvailable
    PrintHeaderWidth HFPad 2 mul sub
    DifffontifyPageNumber DfWidth sub
    (    ) DfWidth sub
  def
  DifffontifyHeaderParts aload pop
  /DfParameters exch def /DfName exch def /DfFile exch def /DfTitle exch def
  % ---- the width of the parts that are never shortened, except as a whole
  /DfFixed DfTitle DfWidth DfName DfWidth add def
  DfFixed DfFile DfWidth add DfParameters DfWidth add DfAvailable le{
    DfTitle DfFile DfName DfParameters 4 DfConcat
  }{
    % ---- the length of the prefix of the formal parameters that fits
    DfParameters
    DfAvailable DfFixed sub DfFile DfWidth sub (...) DfWidth sub
    DfPrefixLength
    dup 2 ge{
      % ---- shorten the formal parameters
      DfParameters 0 3 -1 roll getinterval
      DfTitle DfFile DfName 4 -1 roll (...) 5 DfConcat
    }{
      pop
      DfFixed DfFile DfWidth add DfAvailable le{
        % ---- omit the formal parameters
        DfTitle DfFile DfName 3 DfConcat
      }{
        /DfFileMax DfAvailable DfFixed sub (...) DfWidth sub def
        DfFile length 0 gt DfFileMax 0 ge and{
          % ---- shorten the file name too
          DfFile DfFileMax true DfSuffixStart
          not{DfFile DfFileMax false DfSuffixStart pop}if
          DfFile exch dup DfFile length exch sub getinterval
          DfTitle (...) 3 -1 roll DfName 4 DfConcat
        }{
          DfTitle DfFile DfName DfParameters 4 DfConcat
          dup DfAvailable (...) DfWidth sub DfPrefixLength
          0 exch getinterval (...) strcat
        }ifelse
      }ifelse
    }ifelse
  }ifelse
}def
"
  "PostScript code that `ps-print' puts in its prologue, for the page header.
Emacs does not know the widths of the characters in the header font.")

;;; Images

(defconst difffontify--image-types
  '(("\\.svg\\'" . "image/svg+xml")
    ("\\.jpe?g\\'" . "image/jpeg")
    ("\\.png\\'" . "image/png"))
  "The kinds of files that the PDF shows as pictures.
Each element is (REGEXP . TYPE).  REGEXP matches a file name, ignoring case,
and TYPE is the media type of such a file, as in \"image/jpeg\".")

(defconst difffontify--unified-hunk-header-re
  "^@@ -[0-9]+\\(?:,\\([0-9]+\\)\\)? \\+[0-9]+\\(?:,\\([0-9]+\\)\\)? @@"
  "Matches the header of a hunk in a unified diff, as in \"@@ -1,4 +1,5 @@\".
Group 1 matches the number of old lines and group 2 the number of new lines;
either is absent if it is 1.")

(cl-defstruct (difffontify--image (:constructor difffontify--image-create)
                                  (:copier nil))
  "A version of an image file that a diff changes.
The PDF shows it on its own page, after the diff's text."
  (file nil :documentation "The file's name in the diff, without a \"git
diff\" prefix, as in \"docs/figure.svg\".")
  (side nil :documentation "The symbol `old' or `new'.")
  (type nil :documentation "The file's media type, as in \"image/jpeg\".")
  (data nil :documentation "The file's contents, as a unibyte string."))

(cl-defstruct (difffontify--section (:constructor difffontify--section-create)
                                    (:copier nil))
  "The part of a unified diff that changes one file."
  (start nil :documentation "The position of the section's first line.")
  (end nil :documentation "The position after the section's last line.")
  (old nil :documentation "The old file's name, as in \"a/foo.svg\" or
\"/dev/null\", or nil if the section does not name it.")
  (new nil :documentation "The new file's name, like `old'.")
  (old-hash nil :documentation "The abbreviated hash of the old file's git
blob, as in \"d1d32fbf23\", from the \"index\" line of \"git diff\", or nil.")
  (new-hash nil :documentation "The new file's hash, like `old-hash'.")
  (hunks nil :documentation "The position of the first hunk header, or nil
if the section has no hunk.")
  (binary nil :documentation "True if the section has no hunks:  it says
\"Binary files OLD and NEW differ\" or \"Only in DIR: FILE\".")
  (only nil :documentation "For a section that is a line \"Only in DIR:
FILE\", from \"diff -r\", the cons (DIR . FILE), as in (\"new/src\" .
\"logo.png\"); otherwise nil."))

(defun difffontify--extract-images ()
  "Replace the changes to each image file in the current buffer by notes.
Return the images, as a list of `difffontify--image' in the order of the
notes.  The current buffer holds a unified diff, which this has not yet
simplified.  An image file is one that `difffontify--image-types' matches.
The note for image 2, if it is the new version, is \"[New version: image 2,
after the diff]\".  The notes replace the file's hunks, or follow its
\"Binary files ... differ\" or \"Only in DIR: FILE\" line.  If some version
of an SVG file cannot be found (see `difffontify--version-data'), leave its
hunks unchanged."
  (let ((number 0)
        edits
        images)
    (dolist (section (difffontify--sections))
      (let ((section-images (difffontify--section-images section)))
        (when section-images
          (push (cons section
                      (mapcar (lambda (image)
                                (format
                                 "[%s version: image %d, after the diff]\n"
                                 (if (eq (difffontify--image-side image) 'old)
                                     "Old"
                                   "New")
                                 (cl-incf number)))
                              section-images))
                edits)
          (setq images (append images section-images)))))
    ;; `edits' is in reverse order, so each edit leaves the positions of the
    ;; remaining ones unchanged.
    (dolist (edit edits)
      (let* ((section (car edit))
             (start (or (difffontify--section-hunks section)
                        (difffontify--section-end section))))
        (delete-region start (difffontify--section-end section))
        (goto-char start)
        (unless (or (bobp) (eq (char-before) ?\n))
          (insert "\n"))
        (apply #'insert (cdr edit))))
    images))

(defun difffontify--sections ()
  "Return the sections of the unified diff in the current buffer, in order.
The result is a list of `difffontify--section'.  A section starts at a line
that starts with \"diff \", or at a \"--- \" line that a \"+++ \" line
follows or a \"Binary files\" line, if either is outside the hunks of the
section before it.  A section ends where the next one starts, or at a line
after its hunks that is not part of a hunk.  A line \"Only in DIR: FILE\",
which \"diff -r\" writes for a file in only one of the trees that it
compares, is a section by itself; see `difffontify--set-only-names'."
  (save-excursion
    (goto-char (point-min))
    (let (sections current)
      (cl-flet ((finish ()
                  (when current
                    (setf (difffontify--section-end current) (point))
                    (push current sections)
                    (setq current nil)))
                (named-or-done-p ()
                  ;; True if the current section names its files, so a line
                  ;; that names files starts a new section.
                  (or (null current)
                      (difffontify--section-old current)
                      (difffontify--section-hunks current)
                      (difffontify--section-binary current))))
        (while (not (eobp))
          (if (and current
                   (difffontify--section-old current)
                   (not (difffontify--section-binary current))
                   (looking-at difffontify--unified-hunk-header-re))
              (progn
                (unless (difffontify--section-hunks current)
                  (setf (difffontify--section-hunks current) (point)))
                (difffontify--skip-hunk))
            (cond
             ((looking-at "diff ")
              (finish)
              (setq current (difffontify--section-create :start (point))))
             ((looking-at "--- \\([^\t\n]*\\).*\n\\+\\+\\+ \\([^\t\n]*\\)")
              (when (named-or-done-p)
                (finish)
                (setq current (difffontify--section-create :start (point))))
              (setf (difffontify--section-old current)
                    (match-string-no-properties 1)
                    (difffontify--section-new current)
                    (match-string-no-properties 2))
              (forward-line 1))
             ((looking-at "Binary files \\(.*\\) and \\(.*\\) differ$")
              (when (named-or-done-p)
                (finish)
                (setq current (difffontify--section-create :start (point))))
              (setf (difffontify--section-old current)
                    (match-string-no-properties 1)
                    (difffontify--section-new current)
                    (match-string-no-properties 2)
                    (difffontify--section-binary current) t))
             ((looking-at "Only in \\(.*\\): \\(.*\\)$")
              (finish)
              (push (difffontify--section-create
                     :start (point)
                     :end (line-beginning-position 2)
                     :binary t
                     :only (cons (match-string-no-properties 1)
                                 (match-string-no-properties 2)))
                    sections))
             ((and current
                   (not (difffontify--section-old current))
                   (looking-at "index \\([0-9a-f]+\\)\\.\\.\\([0-9a-f]+\\)"))
              (setf (difffontify--section-old-hash current)
                    (match-string-no-properties 1)
                    (difffontify--section-new-hash current)
                    (match-string-no-properties 2)))
             ((and current
                   (or (difffontify--section-hunks current)
                       (difffontify--section-binary current)))
              (finish)))
            (forward-line 1)))
        (finish))
      (setq sections (nreverse sections))
      (difffontify--set-only-names sections)
      sections)))

(defun difffontify--set-only-names (sections)
  "Set the file names of each section in SECTIONS that is an \"Only in\" line.
The line \"Only in DIR: FILE\" names the file DIR/FILE, which is in only
one of the trees that \"diff -r\" compares.  If DIR is in the new tree,
set the section's new file name to DIR/FILE and its old file name to
\"/dev/null\", as for a file that the diff adds, and conversely if DIR is
in the old tree.  If the trees are unknown (see `difffontify--tree-roots'),
leave the names nil."
  (let ((roots (difffontify--tree-roots sections)))
    (when roots
      (dolist (section sections)
        (let ((only (difffontify--section-only section)))
          (when only
            (let ((name (concat (file-name-as-directory (car only))
                                (cdr only))))
              (cond ((difffontify--in-tree-p (car only) (cdr roots))
                     (setf (difffontify--section-old section) "/dev/null"
                           (difffontify--section-new section) name))
                    ((difffontify--in-tree-p (car only) (car roots))
                     (setf (difffontify--section-old section) name
                           (difffontify--section-new section)
                           "/dev/null"))))))))))

(defun difffontify--tree-roots (sections)
  "Return the trees that \"diff -r\" compares in SECTIONS, or nil.
The result is a cons (OLD . NEW) of directory names.  They come from the
first section in SECTIONS whose old and new file names both exist and
differ before their last components; OLD and NEW are the names without the
components that they share at the end.  For example, for \"old/src/a.c\"
and \"new/src/a.c\", the result is (\"old\" . \"new\").  Return nil if no
section has such names."
  (cl-some
   (lambda (section)
     (let ((old (difffontify--section-old section))
           (new (difffontify--section-new section)))
       (and old new
            (not (equal old "/dev/null"))
            (not (equal new "/dev/null"))
            (let ((old-parts (reverse (split-string old "/")))
                  (new-parts (reverse (split-string new "/"))))
              (while (and (cdr old-parts)
                          (cdr new-parts)
                          (equal (car old-parts) (car new-parts)))
                (setq old-parts (cdr old-parts)
                      new-parts (cdr new-parts)))
              (let ((old-root (string-join (reverse old-parts) "/"))
                    (new-root (string-join (reverse new-parts) "/")))
                (and (not (equal old-root new-root))
                     (cons old-root new-root)))))))
   sections))

(defun difffontify--in-tree-p (dir root)
  "Return non-nil if the directory DIR is ROOT or is inside ROOT."
  (or (equal dir root)
      (string-prefix-p (file-name-as-directory root) dir)))

(defun difffontify--skip-hunk ()
  "Move point past the unified hunk whose header is at point.
The counts in the hunk header tell where the hunk ends.  An empty line
counts as a context line, because some programs delete trailing whitespace.
Stop early at a line that cannot be in a hunk."
  (looking-at difffontify--unified-hunk-header-re)
  (let ((old (if (match-beginning 1) (string-to-number (match-string 1)) 1))
        (new (if (match-beginning 2) (string-to-number (match-string 2)) 1)))
    (forward-line 1)
    (while (and (or (> old 0) (> new 0))
                (memq (char-after) '(?- ?+ ?\s ?\n ?\\)))
      (pcase (char-after)
        (?- (cl-decf old))
        (?+ (cl-decf new))
        ((or ?\s ?\n) (cl-decf old) (cl-decf new)))
      (forward-line 1))
    ;; "\ No newline at end of file" can follow the hunk's last line.
    (when (eq (char-after) ?\\)
      (forward-line 1))))

(defun difffontify--section-images (section)
  "Return the versions of the image file that SECTION changes.
The result is a list of `difffontify--image', the old version before the new
one.  Return nil if SECTION does not change an image file (see
`difffontify--image-types'), or if it changes an SVG file whose hunks it
shows and some version of the file cannot be found.  A file that does not
exist, as for the new version of a deleted file, has no version."
  (let* ((old (difffontify--section-old section))
         (new (difffontify--section-new section))
         (old-p (and old (not (equal old "/dev/null"))))
         (new-p (and new (not (equal new "/dev/null"))))
         (file (and (or old-p new-p)
                    (difffontify--strip-git-prefix (if new-p new old))))
         (type (and file (difffontify--media-type file))))
    (when (and type
               (or (difffontify--section-hunks section)
                   (difffontify--section-binary section)))
      (let ((images
             (delq nil
                   (mapcar
                    (lambda (side)
                      (let ((data (difffontify--version-data section side)))
                        (and data
                             (difffontify--image-create
                              :file file :side side :type type :data data))))
                    (append (and old-p '(old)) (and new-p '(new)))))))
        (and (or (difffontify--section-binary section)
                 (= (length images) (+ (if old-p 1 0) (if new-p 1 0))))
             images)))))

(defun difffontify--media-type (file)
  "Return the media type of FILE, as in \"image/jpeg\", or nil.
It is nil if FILE is not an image file (see `difffontify--image-types')."
  (let ((case-fold-search t))
    (cdr (cl-find-if (lambda (entry) (string-match-p (car entry) file))
                     difffontify--image-types))))

(defun difffontify--version-data (section side)
  "Return the contents of the file that SECTION changes, as a unibyte string.
SIDE is `old' or `new', for the version before or after the change.  Look in
the following places, in order, and return nil if none has the version:
 - SECTION's hunk, if SECTION adds or deletes the file, so that the hunk
   holds the whole file.
 - The git repository that holds `default-directory', using the blob hash
   from SECTION's \"index\" line.
 - The file system, relative to `default-directory'.  This place does not
   apply to the old version if SECTION's old and new file names are the
   same file, as in \"git diff\", because that file holds the new version."
  (let* ((old (difffontify--section-old section))
         (new (difffontify--section-new section))
         (name (if (eq side 'old) old new))
         (other (if (eq side 'old) new old)))
    (or (and (equal other "/dev/null")
             (difffontify--section-hunks section)
             (difffontify--hunk-contents section side))
        (difffontify--git-blob (if (eq side 'old)
                                   (difffontify--section-old-hash section)
                                 (difffontify--section-new-hash section)))
        (and (or (eq side 'new)
                 (not (equal (difffontify--strip-git-prefix old)
                             (difffontify--strip-git-prefix new))))
             (let ((file (expand-file-name
                          (difffontify--strip-git-prefix name))))
               (and (file-readable-p file)
                    (file-regular-p file)
                    (with-temp-buffer
                      (set-buffer-multibyte nil)
                      (insert-file-contents-literally file)
                      (buffer-string))))))))

(defun difffontify--hunk-contents (section side)
  "Return the lines of SECTION's hunks that SIDE has, as a unibyte string.
SIDE is `old' or `new'.  The lines are encoded in UTF-8, without their
prefixes (\"-\", \"+\", or \" \"), and each ends with a newline unless a
\"\\ No newline at end of file\" line follows it."
  (save-excursion
    (goto-char (difffontify--section-hunks section))
    (let ((prefix (if (eq side 'old) ?- ?+))
          (end (difffontify--section-end section))
          lines
          (final-newline t))
      (while (< (point) end)
        (let ((char (char-after)))
          (cond ((memq char (list prefix ?\s))
                 (push (buffer-substring-no-properties (1+ (point))
                                                       (line-end-position))
                       lines)
                 (setq final-newline t))
                ((eq char ?\n)
                 (push "" lines)
                 (setq final-newline t))
                ((eq char ?\\)
                 (setq final-newline nil))))
        (forward-line 1))
      (encode-coding-string
       (concat (string-join (nreverse lines) "\n")
               (if (and lines final-newline) "\n" ""))
       'utf-8))))

(defun difffontify--git-blob (hash)
  "Return the contents of the git blob HASH, as a unibyte string, or nil.
HASH is an abbreviated hash, as in \"d1d32fbf23\", or nil.  Look in the git
repository that holds `default-directory'.  Return nil if HASH is nil or all
zeros, or if git is not installed or cannot find the blob."
  (and hash
       (not (string-match-p "\\`0+\\'" hash))
       (executable-find "git")
       (with-temp-buffer
         (set-buffer-multibyte nil)
         (let ((coding-system-for-read 'binary))
           (and (eql 0 (call-process "git" nil '(t nil) nil
                                     "cat-file" "blob" hash))
                (buffer-string))))))

(defun difffontify--image-page (image data number title page pages)
  "Return an SVG document that is a page of the PDF and shows IMAGE.
IMAGE is a `difffontify--image', and it is image NUMBER.  DATA is the
contents to show, as a unibyte string:  IMAGE's contents, or for an SVG
file, the contents with an explicit \"viewBox\" attribute, without which
the image would be stretched to fill the page.  The page's header is like
that of a page of the diff's text:  it shows TITLE, \"image NUMBER, new
version\" (or \"old version\"), and \"PAGE/PAGES\" at the right.  The line
below the header shows IMAGE's file name, shortened at the left if it is
too long.  The image fills the rest of the page, keeping its proportions."
  (let* ((dimensions (cdr (assq difffontify--paper-type
                                ps-page-dimensions-database)))
         (width (nth 0 dimensions))
         (height (nth 1 dimensions))
         (margin difffontify--margin)
         (header-baseline (+ margin 10))
         (file-baseline (+ header-baseline 16))
         (image-top (+ file-baseline 10))
         (text-width (- width (* 2 margin)))
         ;; Courier's characters are 0.6 em wide.
         (file-chars (floor text-width (* 0.6 difffontify--header-font-size)))
         (font-size difffontify--header-font-size))
    (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%spt\" height=\"%spt\" viewBox=\"0 0 %s %s\">
<g font-size=\"%s\" font-weight=\"bold\" xml:space=\"preserve\">
<text x=\"%s\" y=\"%s\" font-family=\"Helvetica\">%s</text>
<text x=\"%s\" y=\"%s\" font-family=\"Helvetica\" text-anchor=\"end\">%d/%d</text>
<text x=\"%s\" y=\"%s\" font-family=\"Courier\">%s</text>
</g>
<image x=\"%s\" y=\"%s\" width=\"%s\" height=\"%s\" preserveAspectRatio=\"xMidYMin meet\" href=\"data:%s;base64,%s\"/>
</svg>
"
            width height width height
            font-size
            margin header-baseline
            (xml-escape-string
             (format "%s      image %d, %s version" title number
                     (difffontify--image-side image)))
            (- width margin) header-baseline page pages
            margin file-baseline
            (xml-escape-string
             (difffontify--shorten-file-name (difffontify--image-file image)
                                             file-chars))
            margin image-top text-width (- height margin image-top)
            (difffontify--image-type image)
            (base64-encode-string data t))))

(defun difffontify--shorten-file-name (file length)
  "Return FILE, a file name, shortened to at most LENGTH characters.
If FILE is too long, omit leading directories and write \".../\" in their
place, as in \".../confidential/figure.svg\"; if the last component alone is
too long, return its last LENGTH characters."
  (if (<= (length file) length)
      file
    (let ((components (split-string file "/")))
      (while (and (cdr components)
                  (> (+ 4 (length (string-join components "/"))) length))
        (setq components (cdr components)))
      (let ((result (concat ".../" (string-join components "/"))))
        (if (<= (length result) length)
            result
          (substring file (- length)))))))

(defun difffontify--ps-page-count (ps)
  "Return the number of pages in PS, a PostScript file that `ps-print' wrote.
It is the number on the file's \"%%Pages:\" line."
  (with-temp-buffer
    (insert-file-contents ps)
    (goto-char (point-max))
    (if (re-search-backward "^%%Pages: \\([0-9]+\\)" nil t)
        (string-to-number (match-string 1))
      (error "No %%%%Pages line in %s" ps))))


;;; Wrapping

(defun difffontify--line-width ()
  "Return the number of characters that fit on a printed line."
  (floor (- (nth 1 (assq difffontify--paper-type ps-page-dimensions-database))
            (* 2 difffontify--margin))
         ;; Each Courier character is 0.6 em wide.
         (* 0.6 difffontify--font-size)))

(defun difffontify--wrap-lines (width)
  "Wrap lines that are wider than WIDTH columns.
Each wrapped line ends with \"\\\" in the rightmost column, so that it is
not confused with a \"\\\" in the text, and each continuation line starts
with \"»\".  In a hunk, the \"»\" replaces the prefix character.  The marks
are in the regular font, but on a deleted line they are shaded."
  (goto-char (point-min))
  (while (not (eobp))
    (let ((bol (point)))
      (end-of-line)
      (if (<= (current-column) width)
          (forward-line 1)
        (let* ((prefix-faces (get-text-property bol 'face))
               (hunk-line (cl-intersection prefix-faces
                                           '(diff-indicator-removed
                                             diff-indicator-added
                                             diff-context)))
               (mark-faces (and (memq 'diff-indicator-removed prefix-faces)
                                '(diff-removed))))
          (goto-char (difffontify--break-position bol width))
          (insert (propertize (concat (make-string
                                       (max 0 (- width 1 (current-column))) ?\s)
                                      "\\\n")
                              'face mark-faces)
                  (propertize "»"
                              'face (and hunk-line prefix-faces)
                              'difffontify-location
                              (get-text-property bol 'difffontify-location)))
          ;; The continuation line might need to be wrapped too.
          (forward-line 0))))))

(defun difffontify--break-position (bol width)
  "Return the position at which to wrap the line that starts at BOL.
Text before the position fits in WIDTH - 1 columns, leaving room for the
\"\\\".  Break after the last space or tab in the second half of the line, if
any."
  (goto-char bol)
  (move-to-column (1- width))
  ;; A tab can extend past the column.
  (when (> (current-column) (1- width))
    (backward-char))
  ;; At least 2 characters precede the break, so the continuation line, which
  ;; starts with a 1-character mark, is shorter than this line.  Otherwise, a
  ;; character too wide to fit after the mark would cause an infinite loop.
  (let ((end (max (point) (min (+ bol 2) (line-end-position))))
        (limit (progn (move-to-column (/ width 2)) (point))))
    (goto-char end)
    (if (and (< limit end) (re-search-backward "[ \t]" limit t))
        (1+ (point))
      end)))


;;; Output

(defun difffontify--write-pdf (pdf title color)
  "Write the current buffer's diff to file PDF, with page header TITLE.
Use color if COLOR is non-nil.  Each image that the diff changes (see
`difffontify--extract-images') gets its own page, after the diff's text."
  (unless (derived-mode-p 'diff-mode)
    (user-error "Not in a diff buffer"))
  (unless (executable-find "ps2pdf")
    (user-error "Program ps2pdf not found; install Ghostscript"))
  (unless (executable-find difffontify-latin-1-command)
    (user-error "Program %s not found" difffontify-latin-1-command))
  (let* ((buffer (difffontify--prepare color))
         (images (buffer-local-value 'difffontify--images buffer))
         (dir (make-temp-file "difffontify-" t))
         (ps (expand-file-name "diff.ps" dir))
         ;; Ghostscript writes the PDF file in the temporary directory, and
         ;; Emacs moves it into place, because a security policy may forbid
         ;; Ghostscript to write to PDF's directory.  For example, Ubuntu's
         ;; AppArmor profile for Ghostscript forbids writing under ~/bin/.
         (temp-pdf (expand-file-name "diff.pdf" dir)))
    (unwind-protect
        (progn
          (when images
            (dolist (program '("rsvg-convert" "pdfunite"))
              (unless (executable-find program)
                (user-error "Program %s not found; the diff changes images"
                            program))))
          (difffontify--write-ps buffer ps title color)
          (condition-case err
              (progn
                ;; The PostScript file does not specify a paper size, and
                ;; Ghostscript's default might differ.
                (difffontify--run "ps2pdf"
                                  (format "-sPAPERSIZE=%s"
                                          difffontify--paper-type)
                                  ps temp-pdf)
                (when images
                  (setq temp-pdf (difffontify--append-images
                                  images temp-pdf
                                  (difffontify--ps-page-count ps)
                                  title dir))))
            ;; An existing PDF file is out of date.
            (error (when (file-exists-p pdf)
                     (delete-file pdf))
                   (signal (car err) (cdr err))))
          (rename-file temp-pdf pdf t))
      (kill-buffer buffer)
      (delete-directory dir t))))

(defun difffontify--run (program &rest args)
  "Run PROGRAM with arguments ARGS.
If PROGRAM fails, signal an error whose message includes PROGRAM's output."
  (with-temp-buffer
    (unless (eql 0 (apply #'call-process program nil t nil args))
      (error "Program %s failed: %s" program (string-trim (buffer-string))))))

(defun difffontify--append-images (images text-pdf text-pages title dir)
  "Write a PDF file that holds TEXT-PDF's pages, then a page for each image.
IMAGES is a list of `difffontify--image', TEXT-PDF is a PDF file of the
diff's text, which has TEXT-PAGES pages, and TITLE is the diff's name, for
the page headers.  Write the new PDF file, and temporary files, in the
directory DIR.  Return the new PDF file's name."
  (let ((pages (+ text-pages (length images)))
        (number 0)
        image-pdfs)
    (dolist (image images)
      (cl-incf number)
      (let ((svg (expand-file-name (format "image-%d.svg" number) dir))
            (image-pdf (expand-file-name (format "image-%d.pdf" number) dir))
            (data (difffontify--image-data image)))
        (when (equal (difffontify--image-type image) "image/svg+xml")
          (setq data (difffontify--normalize-svg data dir)))
        (let ((coding-system-for-write 'utf-8-unix))
          (with-temp-file svg
            (insert (difffontify--image-page image data number title
                                             (+ text-pages number) pages))))
        (difffontify--run "rsvg-convert" "-f" "pdf" "-o" image-pdf svg)
        (push image-pdf image-pdfs)))
    (let ((result (expand-file-name "with-images.pdf" dir)))
      (apply #'difffontify--run "pdfunite"
             (append (list text-pdf) (nreverse image-pdfs) (list result)))
      result)))

(defun difffontify--normalize-svg (data dir)
  "Return DATA, the contents of an SVG file, rewritten by rsvg-convert.
The result is a unibyte string, an SVG document with the same appearance
whose root element has a \"viewBox\" attribute.  Write temporary files in
the directory DIR."
  (let ((input (expand-file-name "normalize-input.svg" dir))
        (output (expand-file-name "normalize-output.svg" dir)))
    (let ((coding-system-for-write 'binary))
      (write-region data nil input nil 'silent))
    (difffontify--run "rsvg-convert" "-f" "svg" "-o" output input)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally output)
      (buffer-string))))

(defun difffontify--write-ps (buffer ps title color)
  "Write BUFFER, prepared by `difffontify--prepare', to PostScript file PS.
TITLE is the page header.  Use color if COLOR is non-nil."
  (with-current-buffer buffer
    (let ((difffontify--header-title (difffontify--latin-1-string title))
          ;; The `black-white' mode prints each face according to
          ;; `ps-black-white-faces' rather than according to its appearance on
          ;; the screen, so the output does not depend on the user's faces.
          ;; Despite the name, the specifications can have colors.
          (ps-print-color-p 'black-white)
          (ps-black-white-faces (difffontify--faces color))
          (ps-use-face-background t)
          (ps-default-fg nil)
          (ps-default-bg nil)
          (ps-paper-type difffontify--paper-type)
          (ps-landscape-mode nil)
          (ps-number-of-columns 1)
          (ps-n-up-printing 1)
          (ps-font-family 'Courier)
          (ps-font-size difffontify--font-size)
          (ps-left-margin difffontify--margin)
          (ps-right-margin difffontify--margin)
          (ps-top-margin difffontify--margin)
          (ps-bottom-margin difffontify--margin)
          (ps-line-spacing 0)
          (ps-paragraph-spacing 0)
          (ps-print-header t)
          (ps-print-header-frame nil)
          (ps-print-only-one-header nil)
          (ps-print-footer nil)
          (ps-header-lines 1)
          (ps-header-offset 10)
          (ps-header-line-pad 0.15)
          (ps-header-font-family 'Helvetica)
          (ps-header-font-size difffontify--header-font-size)
          (ps-header-title-font-size difffontify--header-font-size)
          (ps-user-defined-prologue
           (concat difffontify--header-prologue
                   (format "/DifffontifyImagePages %d def\n"
                           (length difffontify--images))))
          ;; This hook runs at the start of each page, because each sheet of
          ;; paper holds one page.
          (ps-print-begin-sheet-hook (list #'difffontify--output-header))
          ;; ps-print executes a procedure when it shows the header.
          (ps-left-header '("/DifffontifyHeader load"))
          (ps-right-header '("/DifffontifyPageNumber load"))
          (ps-show-n-of-n t)
          (ps-selected-pages nil)
          (ps-even-or-odd-pages nil)
          (ps-banner-page-when-duplexing nil)
          (ps-print-control-characters 'control-8-bit)
          (ps-multibyte-buffer nil)
          (ps-zebra-stripes nil)
          (ps-line-number nil)
          (ps-print-background-image nil)
          (ps-print-background-text nil)
          (ps-spool-duplex nil)
          (ps-razzle-dazzle nil))
      ;; `ps-print' ignores colors if `display-color-p' is nil, as in batch
      ;; mode, and `color-values' approximates colors on a terminal (for
      ;; example, "#e6e6e6" becomes white).  All the colors in
      ;; `difffontify--faces' are "#RRGGBB", which `tty-color-standard-values'
      ;; converts exactly.
      (cl-letf (((symbol-function 'display-color-p) (lambda (&rest _) t))
                ((symbol-function 'color-values)
                 (lambda (color &rest _) (tty-color-standard-values color))))
        ;; `difffontify--header' recognizes the first page by point being at
        ;; the beginning of the buffer.  `ps-print' moves point to the start
        ;; of each later page, but not to the start of the first page.
        (save-excursion
          (goto-char (point-min))
          (ps-print-region-with-faces (point-min) (difffontify--print-end)
                                      ps))))))

(defun difffontify--print-end ()
  "Return the position at which to stop printing the current buffer.
It is just after the last non-whitespace character.  `ps-print' starts a new
page for a newline that ends a full page, even if nothing follows it, and for
a form feed, even one at the end of a line, so printing any whitespace after
that character could produce a last page that is empty.  Return the end of
the buffer if the buffer contains only whitespace."
  (save-excursion
    (goto-char (point-max))
    (skip-chars-backward " \t\n\r\f\v")
    (if (bobp)
        (point-max)
      (point))))

(provide 'difffontify)

;;; difffontify.el ends here
