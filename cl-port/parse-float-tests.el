;;; parse-float-tests.el --- Transitive invalidation across two upstream projects
;; SPDX-License-Identifier: GPL-3.0-or-later

(load (expand-file-name "alexandria-system.el" (file-name-directory load-file-name)) nil t t)

(let ((mode (getenv "SXCL_PARSE_MODE")) (out (getenv "SXCL_PARSE_OUTPUT"))
      (root (getenv "PARSE_FLOAT_SOURCE")))
  (if (equal mode "load")
      (unless (= 24 (length (sxcl-load-system out))) (error "Incomplete client system"))
    (let* ((units (sxcl-test-alexandria-units (getenv "ALEXANDRIA_SOURCE")
                                              (expand-file-name "parse-float.asd" root)))
           (unit (assoc "alexandria.alexandria-1.definitions" units))
           (copy (expand-file-name "definitions.lisp" out))
           (*read-eval* t))
      ;; Change the contents of a private copy, keeping its path fixed.
      (unless (equal mode "source")
        (sxcl--file-output copy (concat (sxcl--file-input (cadr unit))
                                        (if (equal mode "change") "\n;; changed input\n" ""))
                           :supersede)
        (setcar (cdr unit) copy))
      (let ((built (sxcl-build-system units out
                                      :mode (if (equal mode "source") :source :build)
                                      :force (equal mode "build"))))
        (unless (cond ((equal mode "build") (= 24 (length built)))
                      ((equal mode "change")
                       (equal built '("alexandria.alexandria-1.definitions"
                                      "alexandria.alexandria-1.control-flow"
                                      "alexandria.alexandria-1.features"
                                      "parse-float.package" "parse-float.parse-float")))
                      (t (null built)))
          (error "Unexpected recompilation in %s: %S" mode built))
        (princ (format "parse-float %s rebuilt %d units.\n" mode (length built))))))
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
