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


;;; diff-clean-regroup-interleaved

(ert-deftest diff-clean-tests-regroup-interleaved ()
  "Changes interleaved with short context lines after \"/**\" are regrouped."
  (should (equal (diff-clean-tests--apply #'diff-clean-regroup-interleaved
                                          "interleaved.diff")
                 (diff-clean-tests--file-contents "interleaved.goal"))))

(ert-deftest diff-clean-tests-regroup-not-interleaved ()
  "A change after \"/**\" that no context line interrupts is unchanged."
  (should (equal (diff-clean-tests--apply #'diff-clean-regroup-interleaved
                                          "not-interleaved.diff")
                 (diff-clean-tests--file-contents "not-interleaved.diff"))))

(ert-deftest diff-clean-tests-meaning-preserving-regroups ()
  "`diff-clean-meaning-preserving' regroups, and running it again changes nothing.
In particular, `diff-clean-prefix-suffix' does not turn the \"/**\" lines at
the start of the two blocks into a context line."
  (let ((goal (diff-clean-tests--file-contents "interleaved.goal")))
    (should (equal (diff-clean-tests--apply #'diff-clean-meaning-preserving
                                            "interleaved.diff")
                   goal))
    (should (equal (diff-clean-tests--apply #'diff-clean-meaning-preserving
                                            "interleaved.diff" 2)
                   goal))))

(ert-deftest diff-clean-tests-regroup-stops-at-file-header ()
  "Regrouping does not take in the header of the next file's diff."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-regroup-interleaved
                  (concat "--- a/Foo.java\n+++ b/Foo.java\n@@ -1,3 +1,3 @@\n"
                          " /**\n-x\n }\n+y\n"
                          "--- a/Bar.java\n+++ b/Bar.java\n@@ -1 +1 @@\n"
                          "-p\n+q\n"))
                 (concat "--- a/Foo.java\n+++ b/Foo.java\n@@ -1,3 +1,3 @@\n"
                         "-/**\n-x\n-}\n+/**\n+}\n+y\n"
                         "--- a/Bar.java\n+++ b/Bar.java\n@@ -1 +1 @@\n"
                         "-p\n+q\n"))))

(ert-deftest diff-clean-tests-regroup-stops-at-patch-signature ()
  "Regrouping does not take in the \"-- \" line before a patch's signature."
  (let ((text (concat "@@ -1,3 +1,4 @@\n   /**\n+   * New doc.\n    */\n }\n"
                      "-- \n2.43.0\n")))
    (should (equal (diff-clean-tests--apply-to-string
                    #'diff-clean-regroup-interleaved text)
                   text))))

(ert-deftest diff-clean-tests-regroup-no-newline-marker ()
  "A \"\\ No newline at end of file\" line stays with the line before it."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-regroup-interleaved
                  (concat "@@ -1,3 +1,4 @@\n"
                          " /**\n+a\n }\n-}\n\\ No newline at end of file\n+}\n"))
                 (concat "@@ -1,3 +1,4 @@\n"
                         "-/**\n-}\n-}\n\\ No newline at end of file\n"
                         "+/**\n+a\n+}\n+}\n"))))

(ert-deftest diff-clean-tests-regroup-closing-braces ()
  "Regrouping takes in the \"}\" context lines that follow the last change.
It stops at the blank context line, which is not a \"}\" line."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-regroup-interleaved
                  (concat "@@ -1,7 +1,7 @@\n"
                          " /**\n-x\n }\n+y\n   }\n }\n \n z\n"))
                 (concat "@@ -1,7 +1,7 @@\n"
                         "-/**\n-x\n-}\n-  }\n-}\n"
                         "+/**\n+}\n+y\n+  }\n+}\n"
                         " \n z\n"))))

(ert-deftest diff-clean-tests-regroup-closing-braces-with-punctuation ()
  "Regrouping takes in closing-brace context lines that have punctuation.
Examples are \"},\", \"}))\", \"});\", and \"};\"."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-regroup-interleaved
                  (concat "@@ -1,8 +1,8 @@\n"
                          " /**\n-x\n }\n+y\n     },\n    }))\n   });\n };\n z\n"))
                 (concat "@@ -1,8 +1,8 @@\n"
                         "-/**\n-x\n-}\n-    },\n-   }))\n-  });\n-};\n"
                         "+/**\n+}\n+y\n+    },\n+   }))\n+  });\n+};\n"
                         " z\n"))))

(ert-deftest diff-clean-tests-regroup-closing-brace-after-filler ()
  "Regrouping does not take in a \"}\" context line that follows a filler line.
The \"*/\" context line separates the \"}\" line from the last change."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-regroup-interleaved
                  (concat "@@ -1,6 +1,6 @@\n"
                          " /**\n-x\n }\n+y\n     */\n   }\n z\n"))
                 (concat "@@ -1,6 +1,6 @@\n"
                         "-/**\n-x\n-}\n"
                         "+/**\n+}\n+y\n"
                         "     */\n   }\n z\n"))))

(ert-deftest diff-clean-tests-regroup-closing-brace-before-change ()
  "A \"}\" context line that a later change follows is part of the region.
The region extends through the later change, not only through the \"}\" line."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-regroup-interleaved
                  (concat "@@ -1,6 +1,5 @@\n"
                          " /**\n-x\n }\n+y\n   }\n-w\n z\n"))
                 (concat "@@ -1,6 +1,5 @@\n"
                         "-/**\n-x\n-}\n-  }\n-w\n"
                         "+/**\n+}\n+y\n+  }\n"
                         " z\n"))))

(ert-deftest diff-clean-tests-regroup-closing-brace-of-enclosing-scope ()
  "Regrouping does not take in a \"}\" line indented less than the \"/**\" line.
That \"}\" closes a scope that encloses the documented code, such as a class."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-regroup-interleaved
                  (concat "@@ -1,5 +1,5 @@\n"
                          "   /**\n-  x\n   }\n+  y\n   }\n }\n"))
                 (concat "@@ -1,5 +1,5 @@\n"
                         "-  /**\n-  x\n-  }\n-  }\n"
                         "+  /**\n+  }\n+  y\n+  }\n"
                         " }\n"))))

(ert-deftest diff-clean-tests-regroup-closing-brace-no-newline-marker ()
  "A \"\\ No newline at end of file\" line after a \"}\" context line goes to both."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-regroup-interleaved
                  (concat "@@ -1,4 +1,4 @@\n"
                          " /**\n-x\n }\n+y\n }\n"
                          "\\ No newline at end of file\n"))
                 (concat "@@ -1,4 +1,4 @@\n"
                         "-/**\n-x\n-}\n-}\n"
                         "\\ No newline at end of file\n"
                         "+/**\n+}\n+y\n+}\n"
                         "\\ No newline at end of file\n"))))

(ert-deftest diff-clean-tests-meaning-preserving-closing-braces ()
  "Running `diff-clean-meaning-preserving' twice is the same as running it once.
The regrouped old text and new text end with the same \"}\" lines, which
`diff-clean-prefix-suffix' leaves alone."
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
The regrouped old text and new text end with the same line, which
`diff-clean-prefix-suffix' leaves alone."
  (let* ((text "@@ -1,3 +1,3 @@\n /**\n+a\n }\n-}\n")
         (once (diff-clean-tests--apply-to-string
                #'diff-clean-meaning-preserving text)))
    (should (equal once "@@ -1,3 +1,3 @@\n-/**\n-}\n-}\n+/**\n+a\n+}\n"))
    (should (equal (diff-clean-tests--apply-to-string
                    #'diff-clean-meaning-preserving text 2)
                   once))))

(ert-deftest diff-clean-tests-regroup-skips-combined-diff ()
  "Regrouping leaves alone a hunk of a combined diff."
  (let ((text "@@@ -1,2 -1,2 +1,4 @@@\n  /**\n+ * a\n  */\n+ }\n"))
    (should (equal (diff-clean-tests--apply-to-string
                    #'diff-clean-regroup-interleaved text)
                   text))))


;;; diff-clean-prefix-suffix

(ert-deftest diff-clean-tests-prefix-suffix-match-before-replacement ()
  "`diff-clean-prefix-suffix' makes a replacement that an earlier one enables.
Turning \"-x\" ... \"+x\" into a context line makes \"-y\" adjacent to the
added lines, which include \"+y\"."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-prefix-suffix "-y\n-x\n+w\n+y\n+x\n")
                 "+w\n y\n x\n")))

(ert-deftest diff-clean-tests-prefix-suffix-merges-javadoc-start ()
  "`diff-clean-prefix-suffix' merges \"/**\" lines that no regrouping created."
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-prefix-suffix "-  /**\n+  /**\n-   * a\n+   * b\n")
                 "   /**\n-   * a\n+   * b\n"))
  (should (equal (diff-clean-tests--apply-to-string
                  #'diff-clean-prefix-suffix "-  /**\n-   * a\n+  /**\n+   * b\n")
                 "   /**\n-   * a\n+   * b\n")))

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

(ert-deftest diff-clean-tests-imports-in-hunk-unmodified ()
  "`diff-clean-imports-in-hunk' does not modify a hunk that has no import."
  (with-temp-buffer
    (insert "--- a/Foo.java\n+++ b/Foo.java\n@@ -1,2 +1,2 @@\n x\n-a\n+b\n")
    (set-buffer-modified-p nil)
    (goto-char (point-min))
    (forward-line 2)
    (diff-clean-imports-in-hunk)
    (should-not (buffer-modified-p))))

(provide 'diff-clean-tests)

;;; diff-clean-tests.el ends here
