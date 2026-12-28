;;; drukproef-test.el --- The proof sheet and the comparison  -*- lexical-binding: t -*-

;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:

;; What a comparison says when the two match, when they do not, when the
;; golden file is missing, and what updating writes.  Nothing here needs a
;; program: the "rendering" is a string and the golden file is a temporary
;; one.  The counters are bound in each test, since they are the run's
;; verdict and not a global to be left dirty.
;;
;;   maak test

;;; Code:

(require 'cl-lib)
(require 'ert)

(add-to-list 'load-path
             (expand-file-name ".." (file-name-directory (file-truename load-file-name))))
(require 'drukproef)

(defun drukproef-test--file (text)
  "Return a temporary file holding TEXT."
  (let ((file (make-temp-file "drukproef-test-" nil ".txt")))
    (with-temp-file file (insert text))
    file))

(ert-deftest drukproef/the-same-text-is-a-pass ()
  (let ((file (drukproef-test--file "one\ntwo\n"))
        (drukproef-passed 0) (drukproef-failed 0) (drukproef-update nil))
    (unwind-protect
      (progn
        (drukproef-compare "a page" "one\ntwo\n" file)
        (should (= drukproef-failed 0))
        (should (= drukproef-passed 1)))
      (delete-file file))))

(ert-deftest drukproef/a-changed-line-is-a-failure-and-says-which ()
  (let ((file (drukproef-test--file "one\ntwo\n"))
        (drukproef-passed 0) (drukproef-failed 0) (drukproef-update nil))
    (unwind-protect
      (progn
        (drukproef-compare "a page" "one\nTWO\n" file)
        (should (= drukproef-failed 1))
        (should (string-match-p "1 line differs, of 2"
                                (drukproef-diff "one\nTWO\n" "one\ntwo\n"))))
      (delete-file file))))

(ert-deftest drukproef/missing-golden-file-fails-rather-than-being-written ()
  (let ((file (make-temp-file "drukproef-missing-" nil ".txt"))
        (drukproef-passed 0) (drukproef-failed 0) (drukproef-update nil))
    (delete-file file)
    (unwind-protect
      (progn
        (drukproef-compare "a page" "one\ntwo\n" file)
        (should (= drukproef-failed 1))
        (should-not (file-exists-p file)))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest drukproef/updating-writes-the-page-and-an-empty-one-is-not-the-same ()
  (let ((file (make-temp-file "drukproef-update-" nil ".txt"))
        (drukproef-passed 0) (drukproef-failed 0) (drukproef-update t))
    (unwind-protect
      (progn
        (drukproef-compare "a page" "one\ntwo\n" file)
        (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                       "one\ntwo\n"))
        (should (= drukproef-failed 0)))
      (delete-file file))))

(ert-deftest drukproef/a-skip-is-not-a-pass ()
  (let ((drukproef-passed 0) (drukproef-failed 0) (drukproef-skipped 0))
    (drukproef-skip "a fixture" "no reader installed")
    (should (= drukproef-passed 0))
    (should (= drukproef-skipped 1))
    (should (= (drukproef-finish) 0))))

(provide 'drukproef-test)
;;; drukproef-test.el ends here
