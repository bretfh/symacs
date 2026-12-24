;;; miser-library-tests.el --- Run upstream Lisp tests on SXCL
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Replace the test VM's exit primitive with a return to this batch job.
;; The unchanged harness owns registration, assertions and failure counts.
(sxcl-eval-string
 "(defpackage :miser-internal/kernel/primitives (:use :cl) (:export :%exit))
  (in-package :miser-internal/kernel/primitives)
  (defun %exit (status) (throw :test-exit status))
  (in-package :cl-user)")

(let ((mode (getenv "SXCL_IR_MODE"))
      (source (expand-file-name "tests/lisp/" (getenv "MISER_SOURCE")))
      (out (getenv "SXCL_IR_OUTPUT")))
  (dolist (suite '("harness" "lists" "sequences" "loop" "integer-tests" "string-tests"
                   "stream-tests" "path-tests" "format-tests" "array-tests" "hash-tests"
                   "condition-tests" "structure-tests" "type-tests" "clos-tests"))
    (let ((file (expand-file-name (concat suite ".lisp")
                                  (if (string-match "-tests$" suite) out source)))
          (unit (expand-file-name (concat suite ".sxclc") out)))
      (cond ((equal mode "source") (sxcl-load-file file))
            ((equal mode "compile")
             (sxcl-compile-file file unit)
             (when (equal suite "harness") (sxcl-load-compiled-file unit)))
            ((equal mode "reload") (sxcl-load-compiled-file unit))
            (t (error "Unknown test mode %s" mode)))))
  (let ((file (expand-file-name "pprint-tests.lisp" out))
        (unit (expand-file-name "pprint-tests.sxclc" out)))
    ;; The host fixture expects uppercase symbols in literal output.
    (progv (list (car (sxcl--exported sxcl--cl "*print-case*"))) '(:upcase)
      (cond ((equal mode "compile") (sxcl-compile-file file unit))
            ((equal mode "reload") (sxcl-load-compiled-file unit))
            (t (sxcl-load-file file))))
    (unless (or (equal mode "compile")
                (car (sxcl-eval-string "(plusp sxcl-pprint-tests::*checks*)")))
      (error "Missing Miser pprint checks")))
  (unless (equal mode "compile")
    (let ((result (progv (list (car (sxcl--exported sxcl--cl "*print-case*"))) '(:upcase)
                    (sxcl-eval-string
                     "(in-package :miser-internal/tests/lisp/harness)
                      (unless *tests* (error \"No tests registered\"))
                      (catch :test-exit (run-tests) :missing-exit)"))))
      (unless (equal result '(0)) (error "Miser library tests failed in %s" mode)))))
