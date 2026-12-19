;;; alexandria-tests.el --- Compile a real command against an external CL library
;; SPDX-License-Identifier: GPL-3.0-or-later

(let ((mode (getenv "SXCL_ALEXANDRIA_MODE"))
      (src (expand-file-name "alexandria-1/" (getenv "ALEXANDRIA_SOURCE")))
      (out (getenv "SXCL_ALEXANDRIA_OUTPUT")))
  ;; Load prerequisites in the compiler process for their macro functions.
  ;; The third process sees only the compiled units, including the command.
  (dolist (name '("package" "definitions" "binding" "strings" "conditions" "arrays" "trail-demo"))
    (let* ((client (equal name "trail-demo"))
           (file (if client (expand-file-name "trail-demo.lisp" (file-name-directory load-file-name))
                   (expand-file-name (concat name ".lisp") src)))
           (unit (expand-file-name (concat name ".sxclc") out)))
      (cond ((equal mode "source") (sxcl-load-file file))
            ((equal mode "compile")
             (sxcl-compile-file file unit)
             (unless client (sxcl-load-compiled-file unit)))
            ((equal mode "reload") (sxcl-load-compiled-file unit))
            (t (error "Unknown Alexandria mode %s" mode)))))
  (unless (equal mode "compile")
    (dolist (name '("trail-demo:remember" "trail-demo:visit"))
      (unless (member name (all-completions name obarray 'commandp))
        (error "M-x cannot find %s" name)))
    (unless (eq (trail-demo:visit) :empty) (error "Unexpected previous state"))
    (switch-to-buffer "Alexandria trail")
    (insert "here")
    (let ((source (current-buffer)))
      (dotimes (i 5) (trail-demo:remember "end"))
      (goto-char (point-min))
      (insert "still ")
      (switch-to-buffer "Other buffer")
      ;; A partial edit must leave the last successful definition callable.
      ;; Reload the original command without resetting the DEFVAR state.
      (unless (condition-case nil
                  (progn
                    (sxcl-eval-string
                     "(in-package :trail-demo)
                      (defun visit () (interactive) :changed)
                      (error \"incomplete edit\")
                      (defun visit () (interactive) :too-late)")
                    nil)
                (error (eq (trail-demo:visit) :changed)))
        (error "Failed edit lost the last command definition"))
      (sxcl-load-file
       (if (equal mode "source")
           (expand-file-name "trail-demo.lisp" (file-name-directory load-file-name))
         (expand-file-name "trail-demo.sxclc" out)))
      (garbage-collect)
      (call-interactively 'trail-demo:visit)
      (unless (and (eq source (current-buffer)) (= (point) (point-max))
                   (equal (buffer-string) "still here"))
        (error "Lost the live location across copy, edit or collection"))
      (dotimes (i 4)
        (unless (equal (trail-demo:visit) "end") (error "Lost trail entry")))
      (when (trail-demo:visit) (error "Expected empty trail")))
    (princ (format "Alexandria %s passed command lookup, live redefinition, vector growth, marker edits and GC.\n" mode))))
