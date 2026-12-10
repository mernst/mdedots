;;; difffontify-tests.el --- Tests for difffontify  -*- lexical-binding: t -*-

;;; Commentary:

;; Run the tests with:
;;   emacs --batch -L . -l difffontify-tests.el -f ert-run-tests-batch-and-exit
;;
;; The test inputs are in difffontify-tests/.  langs.diff is the output of
;; "diff -u -b -r old new" in that directory, and nofiles.diff is the same
;; diff with the directory names changed to ones that do not exist.  git.diff
;; is the output of "git diff --no-index old/Foo.java new/Foo.java", and
;; git-same-file.diff is the same diff with the old file name changed to
;; "a/new/Foo.java", as in a "git diff" of a working tree, and with a deleted
;; line changed so that diff-simplify.py does not make it a context line.
;; images.diff is in the format of "git diff", but its blob hashes are not
;; in any repository.  It adds images/added.svg, which does not exist, and
;; images/photo.jpg, and it changes images/new.svg, whose old version has
;; the same contents as images/old.svg.  trees.diff is the output of
;; "diff -u -r trees/old trees/new", which says "Only in" for
;; trees/old/gone.jpg and trees/new/photo.png.
;; Each .goal file holds the expected text of the buffer that
;; `difffontify--prepare' returns, with each run of text that has faces
;; written as ⟨FACES|TEXT⟩ (see `difffontify-tests--markup').
;;
;; To regenerate the .goal files, set the environment variable
;; DIFFFONTIFY_UPDATE_GOALS to a non-empty value and run the tests.

;;; Code:

(require 'ert)
(require 'subr-x)
(require 'difffontify)

(defconst difffontify-tests--dir
  (expand-file-name "difffontify-tests/"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The directory that holds the test inputs and .goal files.")

(defface difffontify-tests--keyword-like '((t :inherit font-lock-keyword-face))
  "A face that inherits from `font-lock-keyword-face'."
  :group 'difffontify)


;;; Goal files

(defun difffontify-tests--face-name (face)
  "Return an abbreviation of the name of FACE."
  (string-remove-suffix "-face"
                        (string-remove-prefix "font-lock-" (symbol-name face))))

(defun difffontify-tests--markup ()
  "Return the current buffer's text, with runs of text that have faces marked.
A run with faces F1 and F2 is written as ⟨F1+F2|TEXT⟩, with abbreviated face
names.  A run is the longest text whose faces are `equal', and is split at
newlines, so each line of the result corresponds to a line of the buffer."
  (let ((pos (point-min))
        parts)
    (while (< pos (point-max))
      (let ((next (next-single-property-change pos 'face nil (point-max)))
            (faces (get-text-property pos 'face)))
        (while (and (< next (point-max))
                    (equal (get-text-property next 'face) faces))
          (setq next (next-single-property-change next 'face nil (point-max))))
        (push (if (null faces)
                  (buffer-substring-no-properties pos next)
                (let ((names (mapconcat #'difffontify-tests--face-name
                                        faces "+")))
                  (mapconcat (lambda (line)
                               (if (string-empty-p line)
                                   ""
                                 (format "⟨%s|%s⟩" names line)))
                             (split-string
                              (buffer-substring-no-properties pos next) "\n")
                             "\n")))
              parts)
        (setq pos next)))
    (apply #'concat (nreverse parts))))

(defun difffontify-tests--check-goal (diff-file goal-file color)
  "Check that preparing DIFF-FILE, with COLOR, yields the contents of GOAL-FILE.
Both names are relative to `difffontify-tests--dir'."
  (let* ((goal-file (expand-file-name goal-file difffontify-tests--dir))
         (diff-buffer (find-file-noselect
                       (expand-file-name diff-file difffontify-tests--dir)))
         (actual (with-current-buffer diff-buffer
                   (let ((buffer (difffontify--prepare color)))
                     (unwind-protect
                         (with-current-buffer buffer
                           (difffontify-tests--markup))
                       (kill-buffer buffer))))))
    (kill-buffer diff-buffer)
    (if (not (string-empty-p (or (getenv "DIFFFONTIFY_UPDATE_GOALS") "")))
        (with-temp-file goal-file
          (insert actual))
      (should (equal actual
                     (with-temp-buffer
                       (insert-file-contents goal-file)
                       (buffer-string)))))))

(ert-deftest difffontify-tests-langs ()
  "Highlighting using the real files, in black and white."
  (difffontify-tests--check-goal "langs.diff" "langs.goal" nil))

(ert-deftest difffontify-tests-langs-color ()
  "Highlighting using the real files, in color."
  (difffontify-tests--check-goal "langs.diff" "langs-color.goal" t))

(ert-deftest difffontify-tests-nofiles ()
  "Highlighting using only the hunk text, because the files do not exist."
  (difffontify-tests--check-goal "nofiles.diff" "nofiles.goal" nil))


;;; File names

(defun difffontify-tests--diff-buffer (old new)
  "Return a `*Diff*' buffer comparing OLD and NEW in `difffontify-tests--dir'.
The caller must kill the buffer."
  (let ((default-directory difffontify-tests--dir)
        (diff-switches '("-u" "-b" "-r")))
    (diff-no-select (expand-file-name old) (expand-file-name new) nil t
                    (generate-new-buffer "*Diff test*"))))

(ert-deftest difffontify-tests-pdf-file-name-diff-file ()
  "The PDF for a diff file is named after the diff file."
  (let ((buffer (find-file-noselect
                 (expand-file-name "langs.diff" difffontify-tests--dir))))
    (unwind-protect
        (with-current-buffer buffer
          (should (equal (difffontify--pdf-file-name)
                         (expand-file-name "langs.diff.pdf"
                                           difffontify-tests--dir)))
          (should (equal (difffontify--title (difffontify--pdf-file-name))
                         "langs.diff")))
      (kill-buffer buffer))))

(ert-deftest difffontify-tests-pdf-file-name-diff-buffer-files ()
  "The PDF for a `*Diff*' buffer comparing files is named after the new file."
  (let ((buffer (difffontify-tests--diff-buffer "old/Foo.java" "new/Foo.java")))
    (unwind-protect
        (with-current-buffer buffer
          (should (equal (difffontify--pdf-file-name)
                         (expand-file-name "Foo.java.diff.pdf"
                                           difffontify-tests--dir)))
          (should (equal (difffontify--title (difffontify--pdf-file-name))
                         "Foo.java.diff")))
      (kill-buffer buffer))))

(ert-deftest difffontify-tests-pdf-file-name-diff-buffer-directories ()
  "The PDF for a `*Diff*' buffer comparing directories is named after the new."
  (let ((buffer (difffontify-tests--diff-buffer "old" "new")))
    (unwind-protect
        (with-current-buffer buffer
          (should (equal (difffontify--pdf-file-name)
                         (expand-file-name "new.diff.pdf"
                                           difffontify-tests--dir))))
      (kill-buffer buffer))))

(ert-deftest difffontify-tests-diff-buffer-uses-files ()
  "In a `*Diff*' buffer, a hunk inside a Java block comment is a comment."
  (let ((buffer (difffontify-tests--diff-buffer "old/Foo.java" "new/Foo.java")))
    (unwind-protect
        (with-current-buffer buffer
          (let ((prepared (difffontify--prepare nil)))
            (unwind-protect
                (with-current-buffer prepared
                  (goto-char (point-min))
                  (search-forward "License line 12.")
                  (should (memq 'font-lock-comment-face
                                (get-text-property (1- (point)) 'face)))
                  (search-forward ", revised.")
                  (should (memq 'font-lock-comment-face
                                (get-text-property (match-beginning 0)
                                                   'face))))
              (kill-buffer prepared))))
      (kill-buffer buffer))))

;;; Images

(defun difffontify-tests--file-bytes (file)
  "Return the contents of FILE, relative to `difffontify-tests--dir'.
The result is a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally
     (expand-file-name file difffontify-tests--dir))
    (buffer-string)))

(defun difffontify-tests--image-summary (image)
  "Return IMAGE, a `difffontify--image', as a list (FILE SIDE TYPE DATA)."
  (list (difffontify--image-file image)
        (difffontify--image-side image)
        (difffontify--image-type image)
        (difffontify--image-data image)))

(ert-deftest difffontify-tests-images-git-diff ()
  "In images.diff, a new SVG file and a new JPEG file are images.
The SVG file comes from its hunk, and the JPEG file from the disk.  A note
replaces the SVG file's hunk and follows the JPEG file's \"Binary files\"
line.  The old version of the modified SVG file images/new.svg cannot be
found, so its hunk remains."
  (let ((buffer (find-file-noselect
                 (expand-file-name "images.diff" difffontify-tests--dir))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((prepared (difffontify--prepare nil)))
            (unwind-protect
                (with-current-buffer prepared
                  (should
                   (equal (mapcar #'difffontify-tests--image-summary
                                  difffontify--images)
                          `(("images/added.svg" new "image/svg+xml"
                             ,(concat "<svg xmlns=\"http://www.w3.org/2000/svg\""
                                      " width=\"10\" height=\"10\">\n"
                                      "  <circle cx=\"5\" cy=\"5\" r=\"4\"/>\n"
                                      "</svg>\n"))
                            ("images/photo.jpg" new "image/jpeg"
                             ,(difffontify-tests--file-bytes
                               "images/photo.jpg")))))
                  (goto-char (point-min))
                  (search-forward "+++ b/images/added.svg\n")
                  (should (looking-at
                           (regexp-quote
                            (concat "[New version: image 1, after the diff]\n"
                                    "diff --git a/images/photo.jpg"))))
                  (search-forward "Binary files /dev/null and b/images/photo.jpg differ\n")
                  (should (looking-at
                           (regexp-quote
                            (concat "[New version: image 2, after the diff]\n"
                                    "diff --git a/images/new.svg"))))
                  (should (search-forward "<circle" nil t)))
              (kill-buffer prepared))))
      (kill-buffer buffer))))

(ert-deftest difffontify-tests-images-svg-uses-xml-mode ()
  "A hunk of an SVG file is highlighted as XML, even in batch mode.
In images.diff, the hunk of images/new.svg remains, and `diff-mode'
highlights it using the file.  `auto-mode-alist' maps \".svg\" to
`image-mode', which signals an error when the display cannot show images."
  (let ((buffer (find-file-noselect
                 (expand-file-name "images.diff" difffontify-tests--dir))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((prepared (difffontify--prepare nil)))
            (unwind-protect
                (with-current-buffer prepared
                  (goto-char (point-min))
                  (search-forward "+++ b/images/new.svg")
                  (search-forward "<circle")
                  (should (get-text-property (1- (point)) 'face)))
              (kill-buffer prepared))))
      (kill-buffer buffer))))

(ert-deftest difffontify-tests-images-diff-buffer ()
  "In a `*Diff*' buffer comparing two SVG files, both versions are images.
Both come from the disk."
  (let ((buffer (difffontify-tests--diff-buffer "images/old.svg"
                                                "images/new.svg")))
    (unwind-protect
        (with-current-buffer buffer
          (let ((prepared (difffontify--prepare nil)))
            (unwind-protect
                (with-current-buffer prepared
                  (should
                   (equal (mapcar #'difffontify-tests--image-summary
                                  difffontify--images)
                          (let ((file (expand-file-name "images/new.svg"
                                                        difffontify-tests--dir)))
                            `((,file old "image/svg+xml"
                                     ,(difffontify-tests--file-bytes
                                       "images/old.svg"))
                              (,file new "image/svg+xml"
                                     ,(difffontify-tests--file-bytes
                                       "images/new.svg"))))))
                  (goto-char (point-min))
                  (should (search-forward
                           (concat "[Old version: image 1, after the diff]\n"
                                   "[New version: image 2, after the diff]")
                           nil t))
                  (should-not (search-forward "<circle" nil t)))
              (kill-buffer prepared))))
      (kill-buffer buffer))))

(ert-deftest difffontify-tests-images-diff-r ()
  "In trees.diff, from \"diff -r\", each version of each image is an image.
Each comes from the disk.  The tree of each \"Only in\" file comes from the
names in the section for trees/new/a.svg."
  (let ((buffer (find-file-noselect
                 (expand-file-name "trees.diff" difffontify-tests--dir))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((prepared (difffontify--prepare nil)))
            (unwind-protect
                (with-current-buffer prepared
                  (should
                   (equal (mapcar #'difffontify-tests--image-summary
                                  difffontify--images)
                          `(("trees/new/a.svg" old "image/svg+xml"
                             ,(difffontify-tests--file-bytes "trees/old/a.svg"))
                            ("trees/new/a.svg" new "image/svg+xml"
                             ,(difffontify-tests--file-bytes "trees/new/a.svg"))
                            ("trees/old/gone.jpg" old "image/jpeg"
                             ,(difffontify-tests--file-bytes
                               "trees/old/gone.jpg"))
                            ("trees/new/photo.png" new "image/png"
                             ,(difffontify-tests--file-bytes
                               "trees/new/photo.png")))))
                  (goto-char (point-min))
                  (search-forward "+++ trees/new/a.svg")
                  (forward-line 1)
                  (should (looking-at
                           (regexp-quote
                            (concat "[Old version: image 1, after the diff]\n"
                                    "[New version: image 2, after the diff]\n"
                                    "Only in trees/old: gone.jpg\n"
                                    "[Old version: image 3, after the diff]\n"
                                    "Only in trees/new: photo.png\n"
                                    "[New version: image 4, after the diff]")))))
              (kill-buffer prepared))))
      (kill-buffer buffer))))

(ert-deftest difffontify-tests-images-only-in-unknown-tree ()
  "An \"Only in\" line stays alone if no section tells which tree it is in."
  (with-temp-buffer
    (setq default-directory difffontify-tests--dir)
    (insert "Only in trees/new: photo.png\n")
    (should-not (difffontify--extract-images))
    (should (equal (buffer-string) "Only in trees/new: photo.png\n"))))

(ert-deftest difffontify-tests-tree-roots ()
  "The trees are the file names without the components they share at the end."
  (cl-flet ((roots (old new)
              (difffontify--tree-roots
               (list (difffontify--section-create :old old :new new)))))
    (should (equal (roots "old/src/a.c" "new/src/a.c") '("old" . "new")))
    (should (equal (roots "/x/old/a.c" "/x/new/a.c") '("/x/old" . "/x/new")))
    (should (equal (roots "a.c" "b.c") '("a.c" . "b.c")))
    (should-not (roots "src/a.c" "src/a.c"))
    (should-not (roots "/dev/null" "new/a.c"))))

(ert-deftest difffontify-tests-sections-hunk-lines-like-headers ()
  "A hunk's lines \"--- x\" and \"+++ y\" do not start a new section."
  (with-temp-buffer
    (insert "--- a.svg\n+++ b.svg\n@@ -1,2 +1,2 @@\n"
            "--- x\n+++ y\n context\n")
    (let ((sections (difffontify--sections)))
      (should (= (length sections) 1))
      (should (equal (difffontify--section-new (car sections)) "b.svg"))
      (should (= (difffontify--section-end (car sections)) (point-max))))))

(ert-deftest difffontify-tests-shorten-file-name ()
  "A long file name loses leading directories, or else leading characters."
  (should (equal (difffontify--shorten-file-name "a/b/c.svg" 20) "a/b/c.svg"))
  (should (equal (difffontify--shorten-file-name "aaa/bbb/c.svg" 12)
                 ".../c.svg"))
  (should (equal (difffontify--shorten-file-name "aaa/bbbbbbbbbb.svg" 8)
                 "bbbb.svg")))

(ert-deftest difffontify-tests-normalize-svg ()
  "An SVG document that has no \"viewBox\" gets one, from its size."
  (skip-unless (executable-find "rsvg-convert"))
  (let ((dir (make-temp-file "difffontify-tests-" t)))
    (unwind-protect
        (should (string-match-p
                 "<svg [^>]*viewBox=\"0 0 20 10\""
                 (difffontify--normalize-svg
                  (concat "<svg xmlns=\"http://www.w3.org/2000/svg\""
                          " width=\"20\" height=\"10\">"
                          "<circle cx=\"5\" cy=\"5\" r=\"4\"/></svg>")
                  dir)))
      (delete-directory dir t))))

(ert-deftest difffontify-tests-images-pdf ()
  "The PDF for images.diff has a page of text and a page for each image.
Each page's header counts all three pages."
  (skip-unless (and (executable-find "ps2pdf")
                    (executable-find difffontify-latin-1-command)
                    (executable-find "rsvg-convert")
                    (executable-find "pdfunite")
                    (executable-find "pdftotext")))
  (let ((buffer (find-file-noselect
                 (expand-file-name "images.diff" difffontify-tests--dir)))
        (dir (make-temp-file "difffontify-tests-" t)))
    (unwind-protect
        (let ((pdf (expand-file-name "images.diff.pdf" dir)))
          (with-current-buffer buffer
            (difffontify--write-pdf pdf "images.diff" nil))
          (cl-flet ((page-text (page)
                      (with-temp-buffer
                        (call-process "pdftotext" nil t nil
                                      "-f" (number-to-string page)
                                      "-l" (number-to-string page)
                                      pdf "-")
                        (buffer-string))))
            (should (string-match-p "^1/3$" (page-text 1)))
            (should (string-match-p "image 1, new version" (page-text 2)))
            (should (string-match-p "^images/added\\.svg$" (page-text 2)))
            (should (string-match-p "^2/3$" (page-text 2)))
            (should (string-match-p "image 2, new version" (page-text 3)))
            (should (string-match-p "^images/photo\\.jpg$" (page-text 3)))
            (should (string-match-p "^3/3$" (page-text 3)))))
      (kill-buffer buffer)
      (delete-directory dir t))))

(ert-deftest difffontify-tests-git-diff-uses-files ()
  "In a \"git diff\" file, the new file \"b/new/Foo.java\" is \"new/Foo.java\"."
  (let ((buffer (find-file-noselect
                 (expand-file-name "git.diff" difffontify-tests--dir))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((prepared (difffontify--prepare nil)))
            (unwind-protect
                (with-current-buffer prepared
                  (goto-char (point-min))
                  (search-forward "License line 12.")
                  (should (memq 'font-lock-comment-face
                                (get-text-property (1- (point)) 'face)))
                  (search-forward ", revised.")
                  (should (memq 'font-lock-comment-face
                                (get-text-property (match-beginning 0)
                                                   'face))))
              (kill-buffer prepared))))
      (kill-buffer buffer))))

(ert-deftest difffontify-tests-git-diff-old-side-uses-new-file ()
  "In a \"git diff\" file whose old and new files are the same file on disk,
a deleted line inside a Java block comment is a comment.  The file holds the
new version, so the old side is fontified using the new file."
  (let ((buffer (find-file-noselect
                 (expand-file-name "git-same-file.diff"
                                   difffontify-tests--dir))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((prepared (difffontify--prepare nil)))
            (unwind-protect
                (with-current-buffer prepared
                  (goto-char (point-min))
                  (search-forward "- * License line twelve.")
                  (should (memq 'font-lock-comment-face
                                (get-text-property (1- (point)) 'face))))
              (kill-buffer prepared))))
      (kill-buffer buffer))))

(defun difffontify-tests--git-diff-faces (contents diff search)
  "Return the faces of the last character of SEARCH in the printed DIFF.
DIFF is a \"git diff\" of a/Foo.java and b/Foo.java, and CONTENTS is the
text of the new version of Foo.java.  Write them to a temporary directory,
and search the buffer that `difffontify--prepare' returns for SEARCH."
  (let ((dir (make-temp-file "difffontify-tests" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "Foo.java" dir)
            (insert contents))
          (with-temp-file (expand-file-name "git.diff" dir)
            (insert diff))
          (let ((buffer (find-file-noselect (expand-file-name "git.diff" dir))))
            (unwind-protect
                (with-current-buffer buffer
                  (let ((prepared (difffontify--prepare nil)))
                    (unwind-protect
                        (with-current-buffer prepared
                          (goto-char (point-min))
                          (search-forward search)
                          (get-text-property (1- (point)) 'face))
                      (kill-buffer prepared))))
              (kill-buffer buffer))))
      (delete-directory dir t))))

(defconst difffontify-tests--comment-java
  "/*\n * One.\n * Three.  \n */\nclass Foo {}\n"
  "A Java file whose block comment has a line with trailing spaces.")

(ert-deftest difffontify-tests-git-diff-old-side-no-context ()
  "In a \"git diff -U0\" hunk that only deletes a line inside a Java block
comment, the deleted line is a comment."
  (should (memq 'font-lock-comment-face
                (difffontify-tests--git-diff-faces
                 difffontify-tests--comment-java
                 (concat "diff --git a/Foo.java b/Foo.java\n"
                         "--- a/Foo.java\n"
                         "+++ b/Foo.java\n"
                         "@@ -3 +2,0 @@\n"
                         "- * Deleted.\n")
                 "- * Deleted."))))

(ert-deftest difffontify-tests-git-diff-old-side-trailing-whitespace ()
  "In a \"git diff\" hunk whose last line ends with spaces, a deleted line
inside a Java block comment is a comment."
  (should (memq 'font-lock-comment-face
                (difffontify-tests--git-diff-faces
                 difffontify-tests--comment-java
                 (concat "diff --git a/Foo.java b/Foo.java\n"
                         "--- a/Foo.java\n"
                         "+++ b/Foo.java\n"
                         "@@ -2,3 +2,2 @@\n"
                         "  * One.\n"
                         "- * Deleted.\n"
                         "  * Three.  \n")
                 "- * Deleted."))))

(defun difffontify-tests--filler-comment-lines (count)
  "Return COUNT lines of the body of a Java block comment, as one string."
  (apply #'concat (make-list count "   * Filler line for CC Mode's cache.\n")))

(ert-deftest difffontify-tests-git-diff-old-side-cc-mode-cache ()
  "In a \"git diff\" hunk that starts inside a long Java block comment that
follows a semicolon, a deleted line is a doc comment.  CC Mode caches the
state of every 3000th position of the buffer; each of the two block comments
in Foo.java contains one of those positions.  `c-common-init' leaves a wrong
entry in another CC Mode cache, which says that the semicolon is inside the
first block comment (see `difffontify--font-lock-ensure')."
  (should (memq 'font-lock-doc-face
                (difffontify-tests--git-diff-faces
                 (concat "class Foo {\n"
                         "  /**\n"
                         (difffontify-tests--filler-comment-lines 100)
                         "   */\n"
                         "  int x;\n"
                         "\n"
                         "  /**\n"
                         (difffontify-tests--filler-comment-lines 100)
                         "   */\n"
                         "  void f() {}\n"
                         "}\n")
                 (concat "diff --git a/Foo.java b/Foo.java\n"
                         "--- a/Foo.java\n"
                         "+++ b/Foo.java\n"
                         "@@ -107,2 +107,1 @@\n"
                         "-   * Deleted.\n"
                         "    * Filler line for CC Mode's cache.\n")
                 "-   * Deleted."))))

(ert-deftest difffontify-tests-new-side-of-hunk ()
  "The old side is fontified using the new file only if the old and new file
names are the same file name with \"a/\" and \"b/\" prefixes."
  (dolist (case '(("git-same-file.diff" . t) ("git.diff" . nil)))
    (with-temp-buffer
      (insert-file-contents (expand-file-name (car case)
                                              difffontify-tests--dir))
      (diff-mode)
      (goto-char (point-min))
      (re-search-forward diff-hunk-header-re)
      (goto-char (match-beginning 0))
      (let ((new-side (difffontify--new-side-of-hunk
                       #'diff-hunk-file-names
                       (point) (save-excursion (diff-end-of-hunk)))))
        (if (cdr case)
            (should (equal (cdr new-side) 10))
          (should-not new-side))))))

(ert-deftest difffontify-tests-diff-finished ()
  "The \"Diff finished\" line at the end of a `*Diff*' buffer is omitted."
  (let ((buffer (difffontify-tests--diff-buffer "old/foo.sh" "new/foo.sh")))
    (unwind-protect
        (with-current-buffer buffer
          (should (string-match-p "\n\nDiff finished" (buffer-string)))
          (let ((prepared (difffontify--prepare nil)))
            (unwind-protect
                (with-current-buffer prepared
                  (should (string-suffix-p " A heredoc line.\n"
                                           (buffer-string))))
              (kill-buffer prepared))))
      (kill-buffer buffer))))


;;; Simplification

(ert-deftest difffontify-tests-blanked-prefix ()
  "A tab stays a tab, a wide character becomes two spaces, a combining mark
becomes nothing, and \"»\" replaces the first space."
  (should (equal (difffontify--blanked-prefix "a\t中e\u0301") "»\t   ")))

(ert-deftest difffontify-tests-blanked-prefix-tab ()
  "\"»\" precedes a leading tab."
  (should (equal (difffontify--blanked-prefix "\tx") "»\t ")))

(ert-deftest difffontify-tests-unblanked-props ()
  "A file's line that is split into two lines of a hunk is found and fontified.
The hunk's line number is wrong, so the hunk is found by searching the file."
  (with-temp-buffer
    (insert "other\n中(x); // c\nmore\n")
    (let* ((calls nil)
           (orig (lambda (file text line-nb &optional hunk-only)
                   (push (list file text line-nb hunk-only) calls)
                   (list '((0 1 type) (1 5 plain) (6 10 comment))
                         '((0 4 plain)))))
           ;; "中(x);" occupies 6 columns.
           (text (concat "中(x);\n»" (make-string 5 ?\s) " // c\nmore")))
      (should (equal (difffontify--unblanked-props orig text '(1 3))
                     '(((0 1 type) (1 5 plain))
                       ((7 11 comment))
                       ((0 4 plain)))))
      (should (equal calls '((nil "中(x); // c\nmore" (1 3) nil)))))))

(ert-deftest difffontify-tests-unblanked-props-punctuation ()
  "A split line can end with a punctuation character that the file replaces.
The first line's \".\" takes the properties of the file's \",\"."
  (with-temp-buffer
    (insert "/* Stop, go. */\n")
    (let* ((orig (lambda (_file _text _line-nb &optional _hunk-only)
                   (list '((0 15 comment)))))
           (text "/* Stop.\n»      , go. */"))
      (should (equal (difffontify--unblanked-props orig text '(1 1))
                     '(((0 8 comment))
                       ((7 15 comment))))))))

(ert-deftest difffontify-tests-split ()
  "A line's prefix, or all of it but a final punctuation character, is split."
  (should (equal (difffontify--split "x" "» y" "x y") '(1 1 1)))
  (should (equal (difffontify--split "x." "», y" "x, y") '(2 1 1)))
  (should (equal (difffontify--split "x." "»  y" "x. y") '(2 2 2)))
  (should-not (difffontify--split "x-" "», y" "x, y"))
  (should-not (difffontify--split "x." "», y" "x; y"))
  (should-not (difffontify--split "x." "»y" "xy"))
  (should-not (difffontify--split " ." "», y" " , y"))
  (should-not (difffontify--split " " "»y" " y")))

(ert-deftest difffontify-tests-unblanked-props-none ()
  "A hunk that splits no line of the file is not fontified again."
  (with-temp-buffer
    (insert "foo(x);\n")
    (should-not (difffontify--unblanked-props
                 (lambda (&rest _) (error "Unexpected call"))
                 "foo(x);" '(1 1)))))

(ert-deftest difffontify-tests-no-simplify ()
  "Nil `difffontify-simplify-command' leaves the diff as it is."
  (let ((difffontify-simplify-command nil)
        (diff "@@ -1 +1 @@\n-foo\n+foo bar\n"))
    (with-temp-buffer
      (insert diff)
      (difffontify--simplify)
      (should (equal (buffer-string) diff)))))

(ert-deftest difffontify-tests-simplify ()
  "`difffontify-simplify-command' blanks out a common prefix.
The blanked-out prefix starts with \"»\"."
  (with-temp-buffer
    (insert "@@ -1 +1 @@\n-foo\n+foo bar\n")
    (difffontify--simplify)
    (should (equal (buffer-string) "@@ -1,1 +1,2 @@\n foo\n+»   bar\n"))))


;;; Faces

(ert-deftest difffontify-tests-spec-face ()
  "A face maps to itself or to the nearest listed face it inherits from."
  (should (eq (difffontify--spec-face 'font-lock-keyword-face
                                      difffontify--mono-faces)
              'font-lock-keyword-face))
  (should (eq (difffontify--spec-face 'difffontify-tests--keyword-like
                                      difffontify--mono-faces)
              'font-lock-keyword-face))
  ;; `font-lock-function-call-face' inherits from
  ;; `font-lock-function-name-face', but is listed itself.
  (should (eq (difffontify--spec-face 'font-lock-function-call-face
                                      difffontify--mono-faces)
              'font-lock-function-call-face))
  (should (null (difffontify--spec-face 'font-lock-variable-name-face
                                        difffontify--mono-faces)))
  (should (null (difffontify--spec-face 'no-such-face
                                        difffontify--mono-faces))))

(ert-deftest difffontify-tests-spec-faces ()
  "A `face' property value maps to a list of listed faces."
  (should (equal (difffontify--spec-faces '(font-lock-keyword-face diff-removed)
                                          difffontify--mono-faces)
                 '(font-lock-keyword-face diff-removed)))
  (should (equal (difffontify--spec-faces
                  '(:inherit font-lock-comment-face :weight bold)
                  difffontify--mono-faces)
                 '(font-lock-comment-face)))
  (should (equal (difffontify--spec-faces '(foreground-color . "red")
                                          difffontify--mono-faces)
                 nil)))

(defun difffontify-tests--contrast (color)
  "Return the contrast ratio of COLOR, a \"#RRGGBB\" string, against white."
  (let* ((channels
          (mapcar (lambda (i)
                    (let ((c (/ (string-to-number
                                 (substring color i (+ i 2)) 16)
                                255.0)))
                      (if (<= c 0.03928)
                          (/ c 12.92)
                        (expt (/ (+ c 0.055) 1.055) 2.4))))
                  '(1 3 5)))
         (luminance (+ (* 0.2126 (nth 0 channels))
                       (* 0.7152 (nth 1 channels))
                       (* 0.0722 (nth 2 channels)))))
    (/ 1.05 (+ luminance 0.05))))

(ert-deftest difffontify-tests-color-contrast ()
  "Each foreground color has a contrast ratio of at least 7:1 against white."
  (dolist (spec difffontify--color-faces)
    (when (nth 1 spec)
      (should (>= (difffontify-tests--contrast (nth 1 spec)) 7)))))

(ert-deftest difffontify-tests-same-fonts ()
  "The color and black-and-white specifications give each face the same font."
  (dolist (spec difffontify--mono-faces)
    (should (equal (nthcdr 3 spec)
                   (nthcdr 3 (assq (car spec) difffontify--color-faces))))))


;;; Latin 1 and wrapping

(ert-deftest difffontify-tests-latin-1 ()
  "Characters outside Latin 1 are replaced, keeping their text properties."
  (with-temp-buffer
    (insert "é “λ” " (propertize "∀" 'face '(font-lock-keyword-face))
            " ő Ł λ 中 " (unibyte-char-to-multibyte #x81))
    (difffontify--latin-1)
    (should (equal (buffer-string) "é \"lambda\" forall o L lambda ? ?"))
    (goto-char (point-min))
    (search-forward "forall")
    (should (equal (get-text-property (match-beginning 0) 'face)
                   '(font-lock-keyword-face)))
    (should (equal (get-text-property (1- (match-end 0)) 'face)
                   '(font-lock-keyword-face)))))

(ert-deftest difffontify-tests-wrap ()
  "Long lines are wrapped at a space, with marks, shaded on a deleted line."
  (with-temp-buffer
    (insert (propertize "-" 'face '(diff-indicator-removed))
            (propertize "aaa bbbb cccc dddd\n" 'face '(diff-removed))
            "header line that is long\n")
    (difffontify--wrap-lines 12)
    (should (equal (buffer-string)
                   (concat "-aaa bbbb  \\\n»cccc dddd\n"
                           "header     \\\n»line that \\\n»is long\n")))
    (goto-char (point-min))
    (search-forward "bbbb  \\")
    (should (equal (get-text-property (- (match-end 0) 2) 'face)
                   '(diff-removed)))
    (should (equal (get-text-property (1- (match-end 0)) 'face)
                   '(diff-removed)))
    (search-forward "»")
    (should (equal (get-text-property (match-beginning 0) 'face)
                   '(diff-indicator-removed)))
    (search-forward "header     \\")
    (should (null (get-text-property (1- (match-end 0)) 'face)))))

(ert-deftest difffontify-tests-wrap-tab ()
  "A tab that extends past the wrap column is moved to the continuation line."
  (with-temp-buffer
    ;; The tab occupies columns 10 through 15.
    (insert "+abcdefghi\tjklmnop\n")
    (difffontify--wrap-lines 12)
    (should (equal (buffer-string) "+abcdefghi \\\n»\tjkl\\\n»mnop\n"))))


;;; Page headers

(defun difffontify-tests--call-prepared (function)
  "Call FUNCTION in the black-and-white prepared copy of the current buffer.
That is, in the buffer that `difffontify--prepare' returns.  Return the
result of FUNCTION, and kill the prepared buffer."
  (let ((buffer (difffontify--prepare nil)))
    (unwind-protect
        (with-current-buffer buffer
          (funcall function))
      (kill-buffer buffer))))

(defun difffontify-tests--locations ()
  "Return the `difffontify-location' properties in the current buffer.
The result is a list of elements (LINE . LOCATION), one for each line whose
location differs from the previous line's, where LINE is a line number such
as 1 for the first line.  LOCATION is a string such as \"src/Foo.java:
bar() {\" or \"src/Foo.java\", or nil."
  (save-excursion
    (goto-char (point-min))
    (let ((previous 'none)
          result)
      (while (not (eobp))
        (let* ((property (get-text-property (point) 'difffontify-location))
               (location (if (cdr property)
                             (concat (car property) ":  " (cdr property))
                           (car property))))
          (unless (equal location previous)
            (push (cons (line-number-at-pos) location) result)
            (setq previous location)))
        (forward-line 1))
      (nreverse result))))

(defun difffontify-tests--text-locations (&rest lines)
  "Return the locations, as by `difffontify-tests--locations', for LINES.
LINES are the lines of a diff, without newlines.  The locations are those in
the buffer that `difffontify--prepare' returns for the diff."
  (with-temp-buffer
    (insert (mapconcat (lambda (line) (concat line "\n")) lines))
    (delay-mode-hooks (diff-mode))
    (difffontify-tests--call-prepared #'difffontify-tests--locations)))

(ert-deftest difffontify-tests-locations-git ()
  "Locations come from file headers, hunk headers, and definitions in hunks."
  (should (equal (difffontify-tests--text-locations
                  "diff --git a/Bar.java b/Bar.java"
                  "index 1111111..2222222 100644"
                  "--- a/Bar.java"
                  "+++ b/Bar.java"
                  "@@ -5,6 +5,7 @@ public class Bar {"
                  "   int x;"
                  " "
                  "   void first() {"
                  "+    x++;"
                  "   }"
                  " "
                  "   void second() {"
                  "diff --git a/Gone.py b/Gone.py"
                  "deleted file mode 100644"
                  "index 3333333..0000000"
                  "--- a/Gone.py"
                  "+++ /dev/null"
                  "@@ -1,2 +0,0 @@"
                  "-def gone():"
                  "-    pass")
                 '((1 . nil)
                   (5 . "Bar.java:  class Bar {")
                   (8 . "Bar.java:  first() {")
                   (12 . "Bar.java:  second() {")
                   (13 . nil)
                   (18 . "Gone.py")
                   (19 . "Gone.py:  gone():")))))

(ert-deftest difffontify-tests-locations-combined ()
  "A combined diff, as for a merge, has locations."
  (should (equal (difffontify-tests--text-locations
                  "diff --cc f.c"
                  "index 1111111,2222222..3333333"
                  "--- a/f.c"
                  "+++ b/f.c"
                  "@@@ -1,3 -1,3 +1,4 @@@ int main() {"
                  "  int a;"
                  "- int b;"
                  " -int c;"
                  "++int d;"
                  "  return 0;")
                 '((1 . nil)
                   (5 . "f.c:  main() {")))))

(ert-deftest difffontify-tests-locations-svn ()
  "The lines that precede a file's \"---\" line have no location."
  (should (equal (difffontify-tests--text-locations
                  "Index: a.c"
                  (make-string 67 ?=)
                  "--- a.c\t(revision 1)"
                  "+++ a.c\t(working copy)"
                  "@@ -1 +1 @@ void f() {"
                  "-  x = 1;"
                  "+  x = 2;"
                  "Index: b.c"
                  (make-string 67 ?=)
                  "--- b.c\t(revision 1)"
                  "+++ b.c\t(working copy)"
                  "@@ -1 +1 @@"
                  "-y"
                  "+z")
                 '((1 . nil)
                   (5 . "a.c:  f() {")
                   (8 . nil)
                   (12 . "b.c")))))

(ert-deftest difffontify-tests-locations-normal ()
  "A normal diff, which names its files only in the \"diff\" line."
  (should (equal (difffontify-tests--text-locations
                  "diff -r old/x.c new/x.c"
                  "5c5"
                  "< a"
                  "---"
                  "> b"
                  "Only in new: y.c")
                 '((1 . nil)
                   (2 . "new/x.c")
                   (6 . nil)))))

(ert-deftest difffontify-tests-locations-whitespace ()
  "In a location, a run of spaces and tabs is one space."
  (should (equal (difffontify-tests--text-locations
                  "--- a/m.c"
                  "+++ b/m.c"
                  "@@ -1,2 +1,2 @@ static\tint  g(void)"
                  " static int"
                  "-f(void)\t{"
                  "+h(void)\t{")
                 '((1 . nil)
                   (3 . "m.c:  g(void)")
                   (5 . "m.c:  f(void) {")
                   (6 . "m.c:  h(void) {")))))

(ert-deftest difffontify-tests-locations-langs ()
  "Locations in a diff of several files, including LaTeX environments."
  (let ((buffer (find-file-noselect
                 (expand-file-name "langs.diff" difffontify-tests--dir))))
    (unwind-protect
        (should (equal
                 (with-current-buffer buffer
                   (difffontify-tests--call-prepared
                    #'difffontify-tests--locations))
                 '((1 . nil)
                   (4 . "new/foo.el")
                   (7 . "new/foo.el:  (defun foo-double (n)")
                   (13 . nil)
                   (16 . "new/Foo.java")
                   (33 . "new/Foo.java:  count() {")
                   (38 . "new/Foo.java:  log() {")
                   (44 . nil)
                   (47 . "new/foo.py")
                   (57 . nil)
                   (60 . "new/foo.sh")
                   (69 . nil)
                   (72 . "new/foo.tex")
                   (73 . "new/foo.tex:  \\section{Introduction}")
                   (80 . nil)
                   (83 . "new/Makefile")
                   (87 . "new/Makefile:  all: foo")
                   (89 . "new/Makefile:  foo: foo.c"))))
      (kill-buffer buffer))))

(ert-deftest difffontify-tests-simplify-definition ()
  "A function name omits annotations, modifiers, and the return type."
  (should (equal (difffontify--simplify-definition
                  (concat "@Pure @SuppressWarnings(\"x\") public static"
                          " @Nullable Map<String, List<Integer>>"
                          " get(@NonNull String key, int n) {"))
                 "get(String key, int n) {"))
  (should (equal (difffontify--simplify-definition "public <T> List<T> f(T x)")
                 "f(T x)"))
  (should (equal (difffontify--simplify-definition "public Foo(int x) {")
                 "Foo(int x) {"))
  (should (equal (difffontify--simplify-definition
                  "public static class Inner {")
                 "class Inner {"))
  (should (equal (difffontify--simplify-definition
                  "std::string Foo::bar(int x)")
                 "Foo::bar(int x)"))
  (should (equal (difffontify--simplify-definition "int *f(void)") "f(void)"))
  (should (equal (difffontify--simplify-definition "class Foo(Base):")
                 "class Foo(Base):"))
  (should (equal (difffontify--simplify-definition "(defun foo (n)")
                 "(defun foo (n)"))
  (should (equal (difffontify--simplify-definition "\\section{Intro}")
                 "\\section{Intro}"))
  (should (equal (difffontify--simplify-definition
                  "@Foo(bar(1)) public void f() {")
                 "f() {"))
  (should (equal (difffontify--simplify-definition "public @interface Anno {")
                 "@interface Anno {"))
  (should (equal (difffontify--simplify-definition "Foo::operator int() const")
                 "Foo::operator int() const"))
  (should (equal (difffontify--simplify-definition "const f = function(x) {")
                 "const f = function(x) {"))
  (should (equal (difffontify--simplify-definition "f: function(x) {")
                 "f: function(x) {")))

(ert-deftest difffontify-tests-function ()
  "Only a definition in a programming language is simplified."
  (should (equal (difffontify--function " public\tint  f(int x) " t)
                 "f(int x)"))
  (should (equal (difffontify--function "Run the tests (make check)." nil)
                 "Run the tests (make check)."))
  (should (equal (difffontify--function " a\t b " nil) "a b"))
  (should (null (difffontify--function "@Override" t)))
  (should (null (difffontify--function nil t))))

(ert-deftest difffontify-tests-code-file-p ()
  "Files in programming languages are recognized by their names."
  (should (difffontify--code-file-p "src/Foo.java"))
  (should (difffontify--code-file-p "foo.py"))
  (should-not (difffontify--code-file-p "README.md"))
  (should-not (difffontify--code-file-p "notes.txt")))

(ert-deftest difffontify-tests-locations-share-strings ()
  "Lines with the same location share one cons, and so one interval."
  (with-temp-buffer
    (insert "--- a/f.txt\n+++ b/f.txt\n@@ -1,3 +1,3 @@\n a\n-b\n+c\n d\n")
    (delay-mode-hooks (diff-mode))
    (difffontify-tests--call-prepared
     (lambda ()
       (goto-char (point-min))
       (search-forward "@@")
       (should (null (next-single-property-change
                      (point) 'difffontify-location)))))))

(ert-deftest difffontify-tests-wrap-location ()
  "A continuation line has the location of the line that was wrapped."
  (with-temp-buffer
    (insert (propertize "+aaa bbbb cccc dddd\n"
                        'difffontify-location '("f.c" . "g()")))
    (difffontify--wrap-lines 12)
    (goto-char (point-min))
    (search-forward "»")
    (should (equal (get-text-property (match-beginning 0) 'difffontify-location)
                   '("f.c" . "g()")))))

(defun difffontify-tests--headers (ps)
  "Return the parts of the left parts of the page headers in PostScript file PS.
Each element of the result is the text of a PostScript array of strings,
such as \"(x.diff      ) (f.c) (:  g\\() (int n\\)) \".  In PostScript, each
backslash and parenthesis in a string is preceded by a backslash."
  (with-temp-buffer
    (insert-file-contents ps)
    (search-forward "%%EndProlog")
    (let (headers)
      (while (re-search-forward "^/DifffontifyHeaderParts \\[\\(.*\\)\\] def$"
                                nil t)
        (push (match-string 1) headers))
      (nreverse headers))))

(ert-deftest difffontify-tests-headers ()
  "The first page header has the date, and others have the location."
  (let* ((dir (make-temp-file "difffontify-tests-" t))
         (ps (expand-file-name "out.ps" dir))
         (buffer (find-file-noselect
                  (expand-file-name "langs.diff" difffontify-tests--dir))))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (difffontify-tests--call-prepared
             (lambda ()
               ;; Start elsewhere than the first page, as after preparing.
               (goto-char (point-max))
               (difffontify--write-ps (current-buffer) ps "langs.diff" nil))))
          (should (equal
                   (difffontify-tests--headers ps)
                   (list (concat "(langs.diff      "
                                 (format-time-string "%Y-%m-%d")
                                 ") () () () ")
                         (concat "(langs.diff      ) (new/foo.tex) "
                                 "(:  \\\\section{Introduction}) () ")))))
      (kill-buffer buffer)
      (delete-directory dir t))))

(defun difffontify-tests--page-line-counts (text)
  "Return the number of printed lines on each page of the printout of TEXT.
The result is a list with one element per page.  Every line is counted,
including an empty line, except that a page that shows no text, not even
whitespace, counts as 0."
  (let* ((dir (make-temp-file "difffontify-tests-" t))
         (ps (expand-file-name "out.ps" dir)))
    (unwind-protect
        (with-temp-buffer
          (insert text)
          (difffontify--write-ps (current-buffer) ps "x.diff" nil)
          (erase-buffer)
          (insert-file-contents ps)
          (search-forward "%%EndProlog")
          (let (counts)
            (while (re-search-forward "^%%Page:" nil t)
              (let ((end (save-excursion
                           (if (re-search-forward "^%%Page:" nil t)
                               (match-beginning 0)
                             (point-max))))
                    (shows-text nil)
                    (line-breaks 0))
                ;; `ps-print' shows text with "(...) S" and whitespace with
                ;; "N W", and it separates consecutive lines with "PHL",
                ;; "LHL", or "SL".
                (while (re-search-forward
                        "^\\(?:\\(([^\n]*) S\\|[0-9.]+ W\\)\\|PHL\\|LHL\\|SL\\)$"
                        end t)
                  (if (match-beginning 1)
                      (setq shows-text t)
                    (setq line-breaks (1+ line-breaks))))
                (push (if (or shows-text (> line-breaks 0)) (1+ line-breaks) 0)
                      counts)))
            (nreverse counts)))
      (delete-directory dir t))))

(ert-deftest difffontify-tests-no-empty-last-page ()
  "Neither a newline that ends a full page nor trailing whitespace adds a page.
The trailing whitespace can include a form feed at the end of the last line
that shows text."
  (let* ((per-page (car (difffontify-tests--page-line-counts
                         (apply #'concat (make-list 200 "+line\n")))))
         (page (apply #'concat (make-list per-page "+line\n"))))
    (should (equal (difffontify-tests--page-line-counts page)
                   (list per-page)))
    (should (equal (difffontify-tests--page-line-counts
                    (concat page " \n\n\f\n \t\n"))
                   (list per-page)))
    (should (equal (difffontify-tests--page-line-counts
                    (concat page "+line\n \n"))
                   (list per-page 1)))
    (should (equal (difffontify-tests--page-line-counts "+x\n+\f\n")
                   '(2)))
    (should (equal (difffontify-tests--page-line-counts "+x\n-\f\n \n")
                   '(2)))
    (should (equal (difffontify-tests--page-line-counts "+x\n\t\n\n+y\n")
                   '(4)))))

(ert-deftest difffontify-tests-header-parts ()
  "The formal parameters are separate from the function name."
  (let ((difffontify--header-title "x.diff"))
    (with-temp-buffer
      (insert "+first\n")
      (dolist (location '(("f.c" . "get(int n) {")
                          ("f.el" . "(defun foo (n)")
                          ("f.tex" . "\\section{Intro}")
                          ("f.c")))
        (let ((start (point)))
          (insert "+line\n")
          (put-text-property start (point) 'difffontify-location location)))
      (should (equal (cl-loop for line from 2 to 5
                              collect (progn (goto-char (point-min))
                                             (forward-line (1- line))
                                             (difffontify--header)))
                     '(("x.diff      " "f.c" ":  get" "(int n) {")
                       ("x.diff      " "f.el" ":  (defun foo (n)" "")
                       ("x.diff      " "f.tex" ":  \\section{Intro}" "")
                       ("x.diff      " "f.c" "" "")))))))

(defun difffontify-tests--rendered-header (file function &optional title)
  "Return the left part of the second page's header, as printed.
FILE and FUNCTION are the location of every line, and the header title is
TITLE, which defaults to \"x.diff\".  Each run of spaces in the result is
one space."
  (setq title (or title "x.diff"))
  (let* ((dir (make-temp-file "difffontify-tests-" t))
         (ps (expand-file-name "out.ps" dir)))
    (unwind-protect
        (with-temp-buffer
          (dotimes (_ 100)
            (insert (propertize "+line\n" 'difffontify-location
                                (cons file function))))
          (difffontify--write-ps (current-buffer) ps title nil)
          (erase-buffer)
          ;; Ghostscript reads standard input, because a security policy
          ;; might forbid it to read files in DIR.
          (call-process "gs" ps t nil "-q" "-dNOPAUSE" "-dBATCH"
                        "-sDEVICE=txtwrite" "-sOutputFile=-" "-")
          (goto-char (point-min))
          (and (re-search-forward
                (concat "^ *\\(" (regexp-quote title) " .*?\\) +2/2") nil t)
               (replace-regexp-in-string " +" " " (match-string 1))))
      (delete-directory dir t))))

(defconst difffontify-tests--parameters
  (concat "("
          (mapconcat (lambda (i) (format "String argument%d" i))
                     (number-sequence 1 12) ", ")
          ") {")
  "Formal parameters that are too long to fit in a page header.")

(ert-deftest difffontify-tests-header-fits ()
  "A page header that fits is not shortened."
  (skip-unless (executable-find "gs"))
  (should (equal (difffontify-tests--rendered-header "src/Foo.java"
                                                     "get(int n) {")
                 "x.diff src/Foo.java: get(int n) {")))

(ert-deftest difffontify-tests-header-latin-1 ()
  "A page header can hold characters in Latin 1 that are not in ASCII."
  (skip-unless (executable-find "gs"))
  (should (equal (difffontify-tests--rendered-header
                  "caf\u00e9.c" "na\u00efve(int x)" "r\u00e9sum\u00e9.diff")
                 "r\u00e9sum\u00e9.diff caf\u00e9.c: na\u00efve(int x)")))

(ert-deftest difffontify-tests-header-parameters-shortened ()
  "To fit, a page header first shortens the formal parameters."
  (skip-unless (executable-find "gs"))
  (should (string-match-p
           (concat "\\`x\\.diff src/Foo\\.java: get(String argument1,"
                   " String argument2, String argument3, .*\\.\\.\\.\\'")
           (difffontify-tests--rendered-header
            "src/Foo.java" (concat "get" difffontify-tests--parameters)))))

(ert-deftest difffontify-tests-header-parameters-omitted ()
  "If too few formal parameters fit, a page header omits them all.
It never shows the \"(\" alone, as in \"get(...\"."
  (skip-unless (executable-find "gs"))
  (let (omitted)
    ;; Names of a range of lengths, because the length that leaves room for
    ;; the name but not for any parameters depends on the font.  The range
    ;; is wider than that room, which is about 3 characters.
    (dolist (length (number-sequence 40 90 2))
      (let* ((name (make-string length ?g))
             (header (difffontify-tests--rendered-header
                      "src/Foo.java"
                      (concat name difffontify-tests--parameters))))
        (should-not (string-search "(..." header))
        (when (equal header (concat "x.diff src/Foo.java: " name))
          (setq omitted t))))
    (should omitted)))

(ert-deftest difffontify-tests-header-file-shortened ()
  "To fit, a page header next shortens the start of the file name."
  (skip-unless (executable-find "gs"))
  (should (string-match-p
           (concat "\\`x\\.diff \\.\\.\\./\\(?:directory/\\)+last/Foo\\.java:"
                   " computeSomething\\'")
           (difffontify-tests--rendered-header
            (concat (mapconcat #'identity (make-list 30 "directory") "/")
                    "/last/Foo.java")
            (concat "computeSomething" difffontify-tests--parameters))))
  ;; Part of the last component, if the whole component does not fit.
  (should (string-match-p
           "\\`x\\.diff \\.\\.\\.f+\\.java: computeSomething\\'"
           (difffontify-tests--rendered-header
            (concat "src/" (make-string 300 ?f) ".java")
            (concat "computeSomething" difffontify-tests--parameters)))))

(ert-deftest difffontify-tests-header-truncated ()
  "A page header whose function name is too long to fit is truncated."
  (skip-unless (executable-find "gs"))
  (should (string-match-p
           "\\`x\\.diff src/Foo\\.java: g+\\.\\.\\.\\'"
           (difffontify-tests--rendered-header
            "src/Foo.java" (concat (make-string 300 ?g) "(int n)")))))

;;; PDF

(ert-deftest difffontify-tests-pdf ()
  "A PDF file is written, and no PostScript file is left behind."
  (skip-unless (executable-find "ps2pdf"))
  (let* ((temporary-file-directory (make-temp-file "difffontify-tests-" t))
         (pdf (expand-file-name "out.pdf" temporary-file-directory))
         (buffer (find-file-noselect
                  (expand-file-name "langs.diff" difffontify-tests--dir))))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (difffontify--write-pdf pdf "langs.diff" nil))
          (should (equal (directory-files temporary-file-directory nil
                                          "\\`[^.]")
                         '("out.pdf")))
          (should (string-match-p "/MediaBox *\\[0 0 612 792\\]"
                                  (with-temp-buffer
                                    (insert-file-contents-literally pdf)
                                    (buffer-string))))
          (should (string-prefix-p "%PDF"
                                   (with-temp-buffer
                                     (insert-file-contents-literally
                                      pdf nil 0 4)
                                     (buffer-string)))))
      (kill-buffer buffer)
      (delete-directory temporary-file-directory t))))

(ert-deftest difffontify-tests-print-error ()
  "If printing fails before `lpr' runs, no temporary file is left behind."
  (let ((temporary-file-directory (make-temp-file "difffontify-tests-" t)))
    (unwind-protect
        (with-temp-buffer
          (should-error (difffontify-print) :type 'user-error)
          (should (null (directory-files temporary-file-directory nil
                                         "\\`[^.]"))))
      (delete-directory temporary-file-directory t))))

(provide 'difffontify-tests)

;;; difffontify-tests.el ends here
