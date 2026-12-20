;;; binding-arrows-tests.el --- Unmodified upstream tests of macros and SETF
;; SPDX-License-Identifier: GPL-3.0-or-later
(let ((mode (getenv "SXCL_ARROWS_MODE")))
  (unless (member "sxcl-load-asd" (all-completions "sxcl-load-" obarray 'commandp))
    (error "Cannot load an ASD from M-x"))
  (if (equal mode "source")
      (sxcl-load-asd (expand-file-name "binding-arrows.asd" (getenv "SXCL_ARROWS")))
    (sxcl-eval-string
     "(let ((asdf:*central-registry* (list (elisp:getenv \"SXCL_ARROWS\"))))
        (asdf:load-system :binding-arrows))"))
  ;; Only the three test forms used in t/test.lisp. Save the original bodies
  ;; so a single failing macro expansion cannot obscure later tests.
  (sxcl-eval-string
   "(defpackage #:hu.dwim.stefil (:use #:cl) (:export #:defsuite* #:deftest #:is))
    (in-package #:hu.dwim.stefil)
    (defvar *tests* nil)
    (defmacro defsuite* (name) nil)
    (defmacro is (form) `(unless ,form (error \"Failed %S\" ',form)))
    (defmacro deftest (name args &body body)
      `(push (list ',name *package* '(progn ,@body)) *tests*))")
  (sxcl-load-file (expand-file-name "t/test.lisp" (getenv "SXCL_ARROWS")))
  (let ((tests (car (sxcl-eval-string "hu.dwim.stefil::*tests*"))) (passed 0))
    (dolist (test (reverse tests))
      (let ((*package* (second test)))
        (condition-case problem
            (progn
              (sxcl--top-level (third test) nil (if (equal mode "source") :eval :bytecode))
              (incf passed))
          (error (princ (format "%s failed: %s\n" (car test) (error-message-string problem)))))))
    (princ (format "binding-arrows %s: %d/%d tests passed\n" mode passed (length tests)))
    (unless (= 45 (length tests) passed) (error "Incomplete binding-arrows suite"))))
