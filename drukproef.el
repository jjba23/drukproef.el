;;; drukproef.el --- Pin a program's output and compare it  -*- lexical-binding: t -*-

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;; Author: Josep Bigorra <jjbigorra@gmail.com>
;; URL: https://github.com/jjba23/drukproef.el
;; Version: 0.1.0
;; Keywords: tools, testing, golden, snapshots
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A /drukproef/ is a printer's proof sheet: what came off the press, kept to
;; be looked at.  A test that asks "is there an `<h1>' in there" passes while
;; the page a person reads has changed in every other line, so this pins the
;; output itself: a file of what the program produced last time, compared
;; line by line with what it produces now, so that a change arrives as a diff
;; -- what it says now next to what it said before -- rather than as an
;; invitation to look at a page and guess.
;;
;; The harness is three verbs and a report:
;;
;;   * `drukproef-compare' hands a rendering to its golden file: it passes
;;     when the two are the same, fails with the first lines that differ when
;;     they are not, and writes the file when updating;
;;   * `drukproef-skip' says a fixture was not compared, and why -- a
;;     program or a library the machine does not have -- so that a skipped
;;     one is never counted as a passed one;
;;   * `drukproef-finish' prints the verdict and returns the number of
;;     failures, so a batch script can exit non-zero with it.
;;
;; Updating is deliberate: `drukproef-update' is the environment variable
;; `DRUKPROEF_UPDATE', set for one run, and the pages it writes are a diff in
;; the commit that says they are the pages one wanted.

;;; Code:

(require 'subr-x)

(defgroup drukproef nil
  "Pin a program's output, and compare it with what it says now."
  :group 'tools
  :prefix "drukproef-")

(defvar drukproef-update (getenv "DRUKPROEF_UPDATE")
  "Whether `drukproef-compare' writes the golden files instead of comparing.

It is the environment variable `DRUKPROEF_UPDATE', read once when this file
is loaded: writing a golden file is a decision taken on the command line and
not a setting left on in a session.")

(defvar drukproef-passed 0
  "How many renderings matched their golden file.")

(defvar drukproef-failed 0
  "How many renderings differed from their golden file, or could not be made.")

(defvar drukproef-skipped 0
  "How many fixtures were not compared at all.")

(defvar drukproef-diff-lines 4
  "How many differing lines a failed comparison shows by default.")

(defun drukproef-lines (text)
  "Return TEXT as a list of lines, without the newline that ends it."
  (split-string (string-remove-suffix "\n" text) "\n"))

(defun drukproef-diff (actual expected &optional limit)
  "Describe how ACTUAL differs from EXPECTED, line by line.

LIMIT, `drukproef-diff-lines' by default, is how many differing lines are
shown: the point is a diff one can read, not a full one.  The answer is a
sentence saying how many lines differ and of how many."
  (let* ((limit (or limit drukproef-diff-lines))
         (actual-lines (drukproef-lines actual))
         (expected-lines (drukproef-lines expected))
         (rows (max (length actual-lines) (length expected-lines)))
         (shown 0)
         (found 0))
    (dotimes (index rows)
      (let ((mine (nth index actual-lines))
            (theirs (nth index expected-lines)))
        (unless (equal mine theirs)
          (setq found (1+ found))
          (when (< shown limit)
            (setq shown (1+ shown))
            (when (and (> index 0) (= shown 1))
              (message "       %-4s kept:   %s" index (nth (1- index) expected-lines)))
            (message "       %-4s golden: %s" (1+ index)
                     (if theirs theirs "<nothing: the page ends here>"))
            (message "       %-4s now:    %s" (1+ index)
                     (if mine mine "<nothing: the page ends here>"))))))
    (format "%d line%s %s, of %d"
            found (if (= found 1) "" "s") (if (= found 1) "differs" "differ")
            rows)))

(defun drukproef-compare (label text file)
  "Compare LABEL's TEXT with the golden FILE, and return TEXT.

With `drukproef-update' set, FILE is written with TEXT and the comparison
is passed.  A FILE that does not exist is a failure rather than a reason to
write one: a golden file arrives when somebody says so, and the message
says what to set to say it."
  (cond
    (drukproef-update
      (make-directory (file-name-directory file) t)
      (with-temp-file file (insert text))
      (setq drukproef-passed (1+ drukproef-passed))
      (message "  wrote %s (%d bytes)" label (length text)))
    ((not (file-exists-p file))
     (setq drukproef-failed (1+ drukproef-failed))
     (message "  FAIL %s: %s does not exist -- write it with DRUKPROEF_UPDATE=1"
              label file))
    (t
      (let ((expected (with-temp-buffer
                        (insert-file-contents file)
                        (buffer-string))))
        (if (equal text expected)
          (progn (setq drukproef-passed (1+ drukproef-passed))
            (message "  ok   %s" label))
          (setq drukproef-failed (1+ drukproef-failed))
          (message "  FAIL %s" label)
          (message "       %s" (drukproef-diff text expected))))))
  text)

(defun drukproef-skip (label why)
  "Record that LABEL was not compared, because WHY."
  (setq drukproef-skipped (1+ drukproef-skipped))
  (message "  skip %s: %s" label why))

(defun drukproef-finish ()
  "Print the verdict for everything compared, and return the failures.

A script that wants the exit code of a run takes this number and exits with
it; nothing here kills Emacs, because a caller may have more to do."
  (message "\n== %d matched, %d changed, %d skipped =="
           drukproef-passed drukproef-failed drukproef-skipped)
  (when (> drukproef-failed 0)
    (message "\nRun DRUKPROEF_UPDATE=1 to write the golden files as they are now,
then read the diff."))
  drukproef-failed)

(provide 'drukproef)

;;; drukproef.el ends here
