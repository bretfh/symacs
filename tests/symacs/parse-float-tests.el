;;; parse-float-tests.el --- Transitive invalidation across two upstream projects
;; SPDX-License-Identifier: GPL-3.0-or-later

(load (expand-file-name "alexandria-system.el" (file-name-directory load-file-name)) nil t t)

(let ((mode (getenv "SXCL_PARSE_MODE"))
      (root (getenv "PARSE_FLOAT_SOURCE")))
  (sxcl-test-load-alexandria mode)
  (sxcl-eval-string
   "(asdf:load-asd (merge-pathnames \"parse-float.asd\"
                     (uiop:ensure-directory-pathname (elisp:getenv \"PARSE_FLOAT_SOURCE\"))))")
  (sxcl-eval-string
   (if (equal mode "source") "(asdf:operate 'asdf:load-source-op :parse-float)"
     "(asdf:load-system :parse-float)"))
  (unless (equal (sxcl-eval-string "(parse-float:parse-float \" -12.5e1x\" :junk-allowed t :type 'number)")
                 '(-125 8))
    (error "Wrong parsed value or stopping position"))
  ;; Just the lisp-unit test declaration and numeric assertion used here.
  (sxcl-eval-string
   "(defpackage :lisp-unit (:use :cl) (:export :define-test :assert-equal))
    (in-package :lisp-unit)
    (defvar *checks* 0)
    (defmacro define-test (name &body forms)
      (declare (ignore name))
      `(defun run-test () ,@forms))
    (defun assert-equal (expected actual)
      (incf *checks*)
      (unless (and (eq (floatp expected) (floatp actual)) (= expected actual))
        (error \"Expected ~S, got ~S\" expected actual)))
    (in-package :cl-user)")
  (sxcl-load-file (expand-file-name "tests/parse-float.lisp" root))
  (let ((count (car (sxcl-eval-string "(lisp-unit::run-test) lisp-unit::*checks*"))))
    (unless (= count 183) (error "Unexpected assertion count %d" count))
    (princ (format "parse-float %s passed %d upstream assertions.\n" mode count))))
