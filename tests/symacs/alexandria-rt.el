;;; alexandria-rt.el --- Run the RT subset used by upstream Alexandria
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-rt-run (tests expected compiled compare)
  (let ((passed 0) (failed 0) (known 0))
    ;; Guix 009b7e5 predates TYPE=.6. Check the source independently
    ;; so a dropped registration in the reader still fails the suite.
    (let ((count (with-temp-buffer
                   (insert-file-contents
                    (expand-file-name "alexandria-1/tests.lisp" (getenv "ALEXANDRIA_SOURCE")))
                   (goto-char (point-min))
                   (if (re-search-forward "^(deftest type=\\.6[ \t\n]" nil t) 250 249))))
      (unless (= count (length tests))
        (error "Expected %d RT tests, registered %d" count (length tests))))
    (dolist (entry (reverse tests))
      (let* ((name (car entry)) (*package* (cadr entry))
             (form (nth 2 entry)) (want (nth 3 entry)) result problem)
        (condition-case err
            (setq result (sxcl--top-level form nil (if compiled :bytecode :eval)))
          (error (setq problem (error-message-string err))))
        (cond ((and (null problem) (funcall compare want result))
               (incf passed))
              (t
               (if (memq name expected) (incf known) (incf failed))
               (princ (format "\n%s %s %s\n" (if (memq name expected) "XFAIL" "FAIL")
                              name (or problem (format "expected %S got %S" want result))))))))
    (princ (format "\nRT %s: %d passed, %d failed, %d expected failures, %d total\n"
                   (if compiled "compiled" "source") passed failed known (length tests)))
    (zerop failed)))

(load (expand-file-name "alexandria-system.el" (file-name-directory load-file-name)) nil t t)
(sxcl-test-load-alexandria "cached")
(sxcl-eval-string
 "(defpackage :rtest (:use :cl)
    (:export :deftest :do-tests :*compile-tests* :*expected-failures*))
  (in-package :rtest)
  (defvar *compile-tests* nil)
  (defvar *expected-failures* nil)
  (defvar *tests* nil)
  (defmacro deftest (name form &rest expected)
    `(push (list ',name *package* ',form ',expected) *tests*))
  ;; RT compares active vector contents, preserving character case.
  (defun same (x y)
    (cond ((eql x y) t)
          ((and (numberp x) (numberp y))
           (if (and (integerp x) (integerp y)) (= x y) (equal x y)))
          ((and (consp x) (consp y)) (and (same (car x) (car y)) (same (cdr x) (cdr y))))
          ((and (vectorp x) (vectorp y))
           (and (= (length x) (length y)) (every #'same x y)))
          ((and (arrayp x) (arrayp y))
           (and (equal (array-dimensions x) (array-dimensions y))
                (loop for i below (array-total-size x)
                      always (same (row-major-aref x i) (row-major-aref y i)))))))
  (defun do-tests ()
    (elisp:sxcl-rt-run *tests* *expected-failures* *compile-tests* #'same))
  (in-package :cl-user)")
(dolist (path '("alexandria-1/tests.lisp" "alexandria-2/tests.lisp"))
  (sxcl-load-file (expand-file-name path (getenv "ALEXANDRIA_SOURCE"))))
(unless (car (sxcl-eval-string (if (equal (getenv "SXCL_RT_MODE") "compiled")
                                   "(alexandria/tests::run-tests :compiled t)"
                                 "(alexandria/tests::run-tests)")))
  (kill-emacs 1))
