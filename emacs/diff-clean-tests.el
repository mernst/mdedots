;;; diff-clean-tests.el --- Tests for diff-clean  -*- lexical-binding: t -*-

;;; Commentary:

;; Run the tests with:
;;   emacs --batch -L . -l diff-clean.el -l diff-clean-tests.el -f ert-run-tests-batch-and-exit
;;
;; The test inputs are the .diff files in diff-clean-tests/.  Each .goal file
;; holds the expected result of simplifying the .diff file of the same base
;; name.  A .diff file without a .goal file is one that the simplification
;; leaves unchanged.

;;; Code:

(require 'ert)
(require 'diff-clean)

(defconst diff-clean-tests--dir
  (expand-file-name "diff-clean-tests/"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The directory that holds the test inputs and .goal files.")

(defun diff-clean-tests--file-contents (file)
  "Return the contents of FILE, a name relative to `diff-clean-tests--dir'."
  (with-temp-buffer
    (insert-file-contents (expand-file-name file diff-clean-tests--dir))
    (buffer-string)))

(defun diff-clean-tests--apply-to-string (function text &optional times)
  "Return TEXT, a diff, after calling FUNCTION on it TIMES times.
TIMES defaults to 1."
  (with-temp-buffer
    (insert text)
    (dotimes (_ (or times 1))
      (funcall function))
    (buffer-string)))

(defun diff-clean-tests--apply (function file &optional times)
  "Return the contents of FILE after calling FUNCTION on them TIMES times.
FILE is a name relative to `diff-clean-tests--dir'.  TIMES defaults to 1."
  (diff-clean-tests--apply-to-string
   function (diff-clean-tests--file-contents file) times))


;;; diff-clean-meaning-preserving

(ert-deftest diff-clean-tests-meaning-preserving-regroups ()
  "`diff-clean-meaning-preserving' regroups, and running it again changes nothing.
In particular, the second run does not collapse the \"/**\" lines at the start
of the two blocks into a context line."
  (let ((goal (diff-clean-tests--file-contents "interleaved.goal")))
    (should (equal (diff-clean-tests--apply #'diff-clean-meaning-preserving
                                            "interleaved.diff")
                   goal))
    (should (equal (diff-clean-tests--apply #'diff-clean-meaning-preserving
                                            "interleaved.diff" 2)
                   goal))))

(ert-deftest diff-clean-tests-meaning-preserving-closing-braces ()
  "Running `diff-clean-meaning-preserving' twice is the same as running it once.
The regrouped old text and new text end with the same \"}\" lines, which the
second run does not collapse into context lines."
  (let* ((text "@@ -1,5 +1,5 @@\n /**\n-x\n }\n+y\n   }\n }\n")
         (once (diff-clean-tests--apply-to-string
                #'diff-clean-meaning-preserving text)))
    (should (equal once (concat "@@ -1,5 +1,5 @@\n"
                                "-/**\n-x\n-}\n-  }\n-}\n"
                                "+/**\n+}\n+y\n+  }\n+}\n")))
    (should (equal (diff-clean-tests--apply-to-string
                    #'diff-clean-meaning-preserving text 2)
                   once))))

(ert-deftest diff-clean-tests-meaning-preserving-same-last-line ()
  "Running `diff-clean-meaning-preserving' twice is the same as running it once.
The regrouped old text and new text end with the same line, which the second
run does not collapse into a context line."
  (let* ((text "@@ -1,3 +1,3 @@\n /**\n+a\n }\n-}\n")
         (once (diff-clean-tests--apply-to-string
                #'diff-clean-meaning-preserving text)))
    (should (equal once "@@ -1,3 +1,3 @@\n-/**\n-}\n-}\n+/**\n+a\n+}\n"))
    (should (equal (diff-clean-tests--apply-to-string
                    #'diff-clean-meaning-preserving text 2)
                   once))))

;;; diff-clean-imports

(ert-deftest diff-clean-tests-imports-package-and-blank-lines ()
  "`diff-clean-imports' removes package and import lines and the blank lines below them."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-imports
                  (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                          "@@ -1,8 +1,10 @@\n"
                          "-package a;\n-\n+package b;\n+\n"
                          " import c.D;\n"
                          "-import e.F;\n-\n"
                          "+import g.H;\n+import i.J;\n+  \n+\n"
                          " class Foo {\n"
                          "-  int x;\n+  int y;\n"
                          " }\n"))
                 (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                         "@@ -6,3 +8,3 @@\n"
                         " class Foo {\n"
                         "-  int x;\n+  int y;\n"
                         " }\n"))))

(ert-deftest diff-clean-tests-imports-keeps-other-blank-lines ()
  "`diff-clean-imports' keeps a blank line that does not follow a same-side import.
A blank line is retained if its indicator character differs from that of
the removed import line just above it, or if it follows a context line."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-imports
                  (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                          "@@ -1,3 +1,4 @@\n"
                          "-import e.F;\n+\n"
                          " class Foo {\n"
                          "+\n"
                          " }\n"))
                 (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                         "@@ -2,2 +1,4 @@\n"
                         "+\n"
                         " class Foo {\n"
                         "+\n"
                         " }\n"))))

(ert-deftest diff-clean-tests-imports-no-newline-marker ()
  "`diff-clean-imports' deletes the \"\\ No newline\" line of a deleted line."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-imports
                  (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                          "@@ -1,3 +1,1 @@\n"
                          "-class Foo {}\n+class Bar {}\n"
                          "-import a.B;\n-\n"
                          "\\ No newline at end of file\n"))
                 (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                         "@@ -1,1 +1,1 @@\n"
                         "-class Foo {}\n+class Bar {}\n"))))

(ert-deftest diff-clean-tests-imports-all-old-lines-deleted ()
  "`diff-clean-imports' numbers a side with no remaining lines by the line before."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-imports
                  (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                          "@@ -4,2 +4,3 @@\n"
                          "-import a.B;\n-import c.D;\n"
                          "+import e.F;\n+\n+class X {}\n"))
                 (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                         "@@ -5,0 +6,1 @@\n"
                         "+class X {}\n"))))

(ert-deftest diff-clean-tests-imports-crlf ()
  "`diff-clean-imports' cleans a diff whose lines end with CRLF."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-imports
                  (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                          "@@ -1,3 +1,3 @@\n"
                          "-import a.B;\r\n-\r\n+import c.D;\r\n"
                          " class Foo {\r\n"
                          "+  int y;\r\n"))
                 (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                         "@@ -3,1 +2,2 @@\n"
                         " class Foo {\r\n"
                         "+  int y;\r\n"))))

(ert-deftest diff-clean-tests-imports-stale-line-counts ()
  "`diff-clean-imports' cleans every hunk even if a header has a stale line count.
The first header says that its hunk has 2 new lines, but the hunk has 1."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-imports
                  (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                          "@@ -1,3 +1,2 @@\n"
                          "-import e.F;\n-\n"
                          " class Foo {\n"
                          "@@ -10,4 +9,3 @@\n"
                          " x\n"
                          "-import z.Z;\n"
                          "-  int a;\n+  int b;\n"
                          " y\n"))
                 (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                         "@@ -12,2 +10,2 @@\n"
                         "-  int a;\n+  int b;\n"
                         " y\n"))))

(ert-deftest diff-clean-tests-imports-split-hunk ()
  "`diff-clean-imports' splits a hunk so that every line keeps its line number.
The split comes before the next remaining line on the side, old or new, of a
deleted line that follows a remaining line on that side, so the added line
\"+b\" stays with the removed line \"-a\"."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-imports
                  (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                          "@@ -1,4 +1,3 @@\n"
                          "-a\n-import x.Y;\n+b\n"
                          " c\n"
                          "-d\n+e\n"))
                 (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                         "@@ -1,1 +1,1 @@\n"
                         "-a\n+b\n"
                         "@@ -3,2 +2,2 @@\n"
                         " c\n"
                         "-d\n+e\n"))))

(ert-deftest diff-clean-tests-imports-split-hunk-new-side ()
  "`diff-clean-imports' splits a hunk after a deleted added line, too."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-imports
                  (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                          "@@ -1,3 +1,5 @@\n"
                          "-a\n+b\n+import x.Y;\n+\n"
                          " c\n"
                          "-d\n+e\n"))
                 (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                         "@@ -1,1 +1,1 @@\n"
                         "-a\n+b\n"
                         "@@ -2,2 +4,2 @@\n"
                         " c\n"
                         "-d\n+e\n"))))

(ert-deftest diff-clean-tests-imports-split-hunk-one-side ()
  "A hunk that splitting creates can have lines on one side only.
The first hunk has no new line, so its starting new line number is that of
the new line that precedes it, which is 0 at the start of the file."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-imports
                  (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                          "@@ -1,3 +1,2 @@\n"
                          "-a\n-import x;\n-b\n+c\n+d\n"))
                 (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                         "@@ -1,1 +0,0 @@\n"
                         "-a\n"
                         "@@ -3,1 +1,2 @@\n"
                         "-b\n+c\n+d\n"))))

(ert-deftest diff-clean-tests-imports-split-hunk-keeps-identical-pairs ()
  "Splitting a hunk does not keep a removed line and an identical added line apart.
Without the deleted import, the old lines and the new lines are the same, so
no hunk remains."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-imports
                  (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                          "@@ -1,3 +1,2 @@\n"
                          "-a\n-import x.Y;\n-b\n+a\n+b\n"))
                 "--- a/Foo.java\n+++ b/Foo.java\n")))

(ert-deftest diff-clean-tests-imports-split-hunk-header-suffix ()
  "Each hunk that splitting creates keeps the text after the header's \"@@\"."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-imports
                  (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                          "@@ -1,4 +1,3 @@ class Foo {\n"
                          "-a\n-import x.Y;\n+b\n"
                          " c\n"
                          "-d\n+e\n"))
                 (concat "--- a/Foo.java\n+++ b/Foo.java\n"
                         "@@ -1,1 +1,1 @@ class Foo {\n"
                         "-a\n+b\n"
                         "@@ -3,2 +2,2 @@ class Foo {\n"
                         " c\n"
                         "-d\n+e\n"))))

(ert-deftest diff-clean-tests-imports-new-file ()
  "`diff-clean-imports' keeps the imports of a file that the diff creates.
Deleting them would split the hunk into two hunks whose old sides are both
\"-0,0\"."
  (let ((diff (concat "diff --git a/foo.py b/foo.py\n"
                      "new file mode 100644\n"
                      "--- /dev/null\n+++ b/foo.py\n"
                      "@@ -0,0 +1,5 @@\n"
                      "+\"\"\"Doc.\"\"\"\n+\n"
                      "+import os\n+\n"
                      "+x = os.sep\n")))
    (should (equal (diff-clean-tests--apply-to-string #'diff-clean-imports diff)
                   diff))))

(ert-deftest diff-clean-tests-imports-deleted-file ()
  "`diff-clean-imports' keeps the imports of a file that the diff deletes.
Deleting them would split the hunk into two hunks whose new sides are both
\"+0,0\"."
  (let ((diff (concat "diff --git a/foo.py b/foo.py\n"
                      "deleted file mode 100644\n"
                      "--- a/foo.py\n+++ /dev/null\n"
                      "@@ -1,5 +0,0 @@\n"
                      "-\"\"\"Doc.\"\"\"\n-\n"
                      "-import os\n-\n"
                      "-x = os.sep\n")))
    (should (equal (diff-clean-tests--apply-to-string #'diff-clean-imports diff)
                   diff))))

(ert-deftest diff-clean-tests-imports-before-first-line ()
  "`diff-clean-imports' deletes imports inserted before an existing file's first line.
In a diff with no context lines, the hunk header of such an insertion,
\"@@ -0,0 +1,2 @@\", is the same as that of a file that the diff creates."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-imports
                  (concat "diff --git a/Foo.java b/Foo.java\n"
                          "--- a/Foo.java\n+++ b/Foo.java\n"
                          "@@ -0,0 +1,2 @@\n"
                          "+import java.util.List;\n+\n"
                          "@@ -5 +7 @@ class Foo {\n"
                          "-  int x;\n+  List x;\n"))
                 (concat "diff --git a/Foo.java b/Foo.java\n"
                         "--- a/Foo.java\n+++ b/Foo.java\n"
                         "@@ -5,1 +7,1 @@ class Foo {\n"
                         "-  int x;\n+  List x;\n"))))

;;; diff-clean, which runs `diff-clean-command'

(ert-deftest diff-clean-tests-diff-clean-removes-files-and-simplifies ()
  "`diff-clean' removes the files that `diff-clean-removed-files' matches.
It also collapses a removed line and an identical added line."
  (let ((diff-clean-removed-files '(".*/\\(build\\|target\\)/.*"))
        (case-fold-search nil))
    (should (equal (diff-clean-tests--apply-to-string
                    (lambda () (diff-clean t))
                    (concat "diff --git a/build/x b/build/x\n"
                            "--- a/build/x\n+++ b/build/x\n@@ -1 +1 @@\n-a\n+b\n"
                            "diff --git a/Build/x b/Build/x\n"
                            "--- a/Build/x\n+++ b/Build/x\n@@ -1 +1 @@\n-a\n+b\n"
                            "diff --git a/Foo.java b/Foo.java\n"
                            "--- a/Foo.java\n+++ b/Foo.java\n@@ -1,2 +1,2 @@\n"
                            "-x\n-y\n+x\n+z\n"))
                   (concat "diff --git a/Build/x b/Build/x\n"
                           "--- a/Build/x\n+++ b/Build/x\n@@ -1 +1 @@\n-a\n+b\n"
                           "diff --git a/Foo.java b/Foo.java\n"
                           "--- a/Foo.java\n+++ b/Foo.java\n@@ -1,2 +1,2 @@\n"
                           " x\n-y\n+z\n")))))

(ert-deftest diff-clean-tests-diff-clean-case-fold-search ()
  "`diff-clean' matches `diff-clean-removed-files' case-insensitively if
`case-fold-search' is non-nil."
  (let ((diff-clean-removed-files '(".*/build/.*"))
        (case-fold-search t))
    (should (equal (diff-clean-tests--apply-to-string
                    (lambda () (diff-clean t))
                    (concat "diff --git a/Build/x b/Build/x\n"
                            "--- a/Build/x\n+++ b/Build/x\n@@ -1 +1 @@\n-a\n+b\n"
                            "Only in proj: BUILD\n"))
                   ""))))

(ert-deftest diff-clean-tests-diff-clean-only-files ()
  "`diff-clean-only-files' removes only the files that its argument matches."
  (let ((diff-clean-removed-files '(".*/build/.*"))
        (case-fold-search nil))
    (should (equal (diff-clean-tests--apply-to-string
                    (lambda () (diff-clean-only-files ".*\\.json"))
                    (concat "Only in a: x.json\n"
                            "Only in a/build: y\n"))
                   "Only in a/build: y\n"))))

(ert-deftest diff-clean-tests-diff-clean-gitignored ()
  "`diff-clean' removes the files that git ignores, relative to `default-directory'."
  (let* ((directory (file-name-as-directory (make-temp-file "diff-clean-tests" t)))
         (default-directory directory)
         (diff-clean-removed-files '())
         (diff (concat "diff -ru a/x.log b/x.log\n"
                       "--- a/x.log\n+++ b/x.log\n@@ -1 +1 @@\n-a\n+b\n"
                       "diff -ru a/y.txt b/y.txt\n"
                       "--- a/y.txt\n+++ b/y.txt\n@@ -1 +1 @@\n-a\n+b\n")))
    (unwind-protect
        (progn
          (should (eql 0 (call-process "git" nil nil nil "init" "--quiet")))
          (with-temp-file ".gitignore"
            (insert "*.log\n"))
          (should (equal (diff-clean-tests--apply-to-string #'diff-clean diff)
                         (concat "diff -ru a/y.txt b/y.txt\n"
                                 "--- a/y.txt\n+++ b/y.txt\n@@ -1 +1 @@\n-a\n+b\n")))
          (should (equal (diff-clean-tests--apply-to-string
                          (lambda () (diff-clean t)) diff)
                         diff)))
      (delete-directory directory t))))

(ert-deftest diff-clean-tests-diff-clean-twice ()
  "Running `diff-clean' twice is the same as running it once.
The program learns which lines the first run regrouped, so the second run does
not turn the \"/**\" lines at the start of the two blocks into a context line."
  (let ((diff-clean-removed-files '())
        (goal (diff-clean-tests--file-contents "interleaved.goal")))
    (should (equal (diff-clean-tests--apply (lambda () (diff-clean t)) "interleaved.diff")
                   goal))
    (should (equal (diff-clean-tests--apply (lambda () (diff-clean t)) "interleaved.diff" 2)
                   goal))))

(ert-deftest diff-clean-tests-diff-clean-then-imports ()
  "`diff-clean-imports' after `diff-clean-tests' keeps the regrouping."
  (let ((diff-clean-removed-files '()))
    (should (equal (diff-clean-tests--apply-to-string
                    (lambda ()
                      (diff-clean-tests t)
                      (diff-clean-imports))
                    (concat (diff-clean-tests--file-contents "interleaved.diff")
                            "diff --git a/src/test/T.java b/src/test/T.java\n"
                            "--- a/src/test/T.java\n+++ b/src/test/T.java\n"
                            "@@ -1 +1 @@\n-a\n+b\n"))
                   (diff-clean-tests--file-contents "interleaved.goal")))))

(ert-deftest diff-clean-tests-diff-clean-command-fails ()
  "`diff-clean' signals an error, and leaves the buffer alone, if its program fails."
  (let ((diff-clean-command "false"))
    (with-temp-buffer
      (insert "-a\n+a\n")
      (should-error (diff-clean t))
      (should (equal (buffer-string) "-a\n+a\n")))))

;;; diff-clean-delete-non-matching-hunks

(ert-deftest diff-clean-tests-delete-non-matching-hunks ()
  "`diff-clean-delete-non-matching-hunks' keeps only the hunks that match its regexp.
It also deletes the header of the file whose hunks were all deleted, and it
matches case-insensitively if `case-fold-search' is non-nil."
  (let ((diff (concat "diff --git a/Foo.java b/Foo.java\n"
                      "--- a/Foo.java\n+++ b/Foo.java\n"
                      "@@ -1 +1 @@\n-a\n+b\n"
                      "@@ -5 +5 @@\n-import X;\n+c\n"
                      "diff --git a/Bar.java b/Bar.java\n"
                      "--- a/Bar.java\n+++ b/Bar.java\n"
                      "@@ -1 +1 @@\n-d\n+e\n"))
        (goal (concat "diff --git a/Foo.java b/Foo.java\n"
                      "--- a/Foo.java\n+++ b/Foo.java\n"
                      "@@ -5 +5 @@\n-import X;\n+c\n")))
    (let ((case-fold-search nil))
      (should (equal (diff-clean-tests--apply-to-string
                      (lambda () (diff-clean-delete-non-matching-hunks "^-import"))
                      diff)
                     goal))
      (should (equal (diff-clean-tests--apply-to-string
                      (lambda () (diff-clean-delete-non-matching-hunks "^-IMPORT"))
                      diff)
                     "")))
    (let ((case-fold-search t))
      (should (equal (diff-clean-tests--apply-to-string
                      (lambda () (diff-clean-delete-non-matching-hunks "^-IMPORT"))
                      diff)
                     goal)))))

;;; diff-clean--python-regexp

(ert-deftest diff-clean-tests-python-regexp-groups ()
  "`diff-clean--python-regexp' translates groups, alternatives, and intervals."
  (should (equal (diff-clean--python-regexp ".*/\\(java\\|stub\\)parser.*/target/.*")
                 ".*/(java|stub)parser.*/target/.*"))
  (should (equal (diff-clean--python-regexp "\\(?:ab\\)\\{2,3\\}\\(c\\)\\1")
                 "(?:ab){2,3}(c)\\1")))

(ert-deftest diff-clean-tests-python-regexp-literals ()
  "`diff-clean--python-regexp' quotes the characters that only Python treats specially.
Those are parentheses, braces, and \"|\" everywhere; \"*\", \"+\", and \"?\" where
Emacs treats them literally; and \"^\" and \"$\" where they are not anchors."
  (should (equal (diff-clean--python-regexp "a\\.b(c)|{d}") "a\\.b\\(c\\)\\|\\{d\\}"))
  (should (equal (diff-clean--python-regexp "*a\\(+b\\|?c\\)") "\\*a(\\+b|\\?c)"))
  (should (equal (diff-clean--python-regexp "a^b$c") "a\\^b\\$c"))
  (should (equal (diff-clean--python-regexp "^*a$") "^\\*a$")))

(ert-deftest diff-clean-tests-python-regexp-backslash-constructs ()
  "`diff-clean--python-regexp' translates backslash constructs."
  (should (equal (diff-clean--python-regexp "\\`a\\'") "\\Aa\\Z"))
  (should (equal (diff-clean--python-regexp "\\<a\\w\\W\\s-\\S-\\>") "\\ba\\w\\W\\s\\S\\b")))

(ert-deftest diff-clean-tests-python-regexp-bracket-expressions ()
  "`diff-clean--python-regexp' translates bracket expressions."
  (should (equal (diff-clean--python-regexp "[^/]*") "[^/]*"))
  (should (equal (diff-clean--python-regexp "[]a]") "[\\]a]"))
  ;; An Emacs bracket expression has no escape sequences.
  (should (equal (diff-clean--python-regexp "[\\[]") "[\\\\\\[]"))
  (should (equal (diff-clean--python-regexp "[[:digit:]a-f]") "[0-9a-f]")))

(ert-deftest diff-clean-tests-python-regexp-unsupported ()
  "`diff-clean--python-regexp' signals an error for a construct that it does not translate."
  (should-error (diff-clean--python-regexp "\\_<a"))
  (should-error (diff-clean--python-regexp "\\=a"))
  (should-error (diff-clean--python-regexp "\\(?1:a\\)"))
  (should-error (diff-clean--python-regexp "[[:punct:]]"))
  (should-error (diff-clean--python-regexp "[a"))
  (should-error (diff-clean--python-regexp "a\\")))

(provide 'diff-clean-tests)

;;; diff-clean-tests.el ends here
