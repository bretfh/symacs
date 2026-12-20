;;; compilation-tests.el --- CL compilation boundaries and diagnostics
;; SPDX-License-Identifier: GPL-3.0-or-later

(let ((default-directory (file-name-as-directory
                          (expand-file-name "compile-units" (getenv "SXCL_BUILD_ROOT")))))
  (make-directory default-directory t)
  (sxcl--file-output "first.lisp"
    ";; Caller precedes both definitions.\n(defun sxcl-first (x)
       (values (sxcl-later x) (funcall #'sxcl-later x)))" :supersede)
  (sxcl--file-output "last.lisp" "(defun sxcl-later (x) (+ x 2))" :supersede)
  (sxcl--file-output "warning.lisp"
    "(eval-when (:compile-toplevel) (warn \"warning from expansion\"))" :supersede)
  (sxcl--file-output "broken.lisp" "(defun sxcl-broken () (abandoned))\n(" :supersede)
  (dolist (compiled '(nil t))
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((seen nil) (*error-output* (make-string-output-stream)))
                (handler-bind ((style-warning (lambda (w)
                                                (push (princ-to-string w) seen)
                                                (muffle-warning w))))
                  (multiple-value-bind (file warnings failure) (compile-file \"first.lisp\")
                    (values (pathnamep file) warnings failure (length seen)
                            (and (search \"first.lisp:2: Undefined function sxcl-later in sxcl-first\"
                                         (car seen)) t)
                            (get-output-stream-string *error-output*)))))" compiled)
            '(t t nil 1 t "")) 'unit-source-diagnostic)
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((*error-output* (make-string-output-stream)))
                (multiple-value-bind (path warnings failure) (compile-file \"warning.lisp\")
                  (values (pathnamep path) warnings failure
                          (and (search \"warning from expansion\"
                                       (get-output-stream-string *error-output*)) t))))" compiled)
            '(t t t t)) 'unit-non-style-warning)
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((*error-output* (make-string-output-stream)))
                (with-compilation-unit ()
                  (compile-file \"first.lisp\")
                  (with-compilation-unit () (compile-file \"last.lisp\")))
                (values (fboundp 'sxcl-later) (get-output-stream-string *error-output*)))" compiled)
            '(nil "")) 'unit-forward-call)
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((count 0))
                (handler-bind ((style-warning (lambda (w) (incf count) (muffle-warning w))))
                  (with-compilation-unit ()
                    (compile-file \"first.lisp\")
                    (with-compilation-unit (:override t)
                      (compile-file \"first.lisp\"))
                    (unless (= count 1) (error \"override lost\"))
                    (compile-file \"last.lisp\")))
                count)" compiled)
            '(1)) 'unit-override)
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((*error-output* (make-string-output-stream)))
                (handler-case (compile-file \"broken.lisp\") (error () nil))
                (compile-file \"last.lisp\")
                (get-output-stream-string *error-output*))" compiled)
            '("")) 'unit-abort)
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((*error-output* (make-string-output-stream)))
                (multiple-value-bind (fn w fail)
                    (compile nil '(lambda () (sxcl-missing) (sxcl-missing)))
                  (values (compiled-function-p fn) w fail
                          (count #\\Newline (get-output-stream-string *error-output*)))))" compiled)
            '(t t nil 1)) 'compile-warning)
    (sxcl-check
     (equal (sxcl-eval-string
             "(multiple-value-bind (fn warnings failure)
                  (compile nil '(lambda (x)
                                  (declare (ftype (function (integer) integer) sxcl-promised))
                                  (flet ((sxcl-local (n) (sxcl-promised n)))
                                    (sxcl-local x))))
                (values (compiled-function-p fn) warnings failure))" compiled)
            '(t nil nil)) 'declared-reference))
  ;; A lexical Elisp extension invokes the CL compiler. The lexical
  ;; pass has already decided that the binding in the callee is dynamic.
  (let ((lexical-binding t))
    (sxcl-eval-string
     "(defvar *unit-binding* :outside)
      (defun unit-binding () *unit-binding*)
      (defun unit-live () (let ((*unit-binding* :live)) (unit-binding)))")
    (sxcl--file-output "binding.lisp"
      "(defun unit-disk () (let ((*unit-binding* :disk)) (unit-binding)))" :supersede)
    (sxcl-check (equal (sxcl-eval-string
                        "(compile 'unit-live)
                         (load (compile-file \"binding.lisp\"))
                         (values (let ((*unit-binding* :memory)) (unit-binding))
                                 (unit-live) (unit-disk) (unit-binding))" t)
                       '(:memory :live :disk :outside)) 'compile-from-lexical-elisp)
    (sxcl-check lexical-binding 'caller-binding-restored))
  (save-window-excursion
    (sxcl-check (equal (sxcl--compile-for-editor "first.lisp" nil)
                       (expand-file-name "first.lisp.sxclc")) 'editor-output)
    (sxcl-check (and (equal (buffer-name) "*SXCL Compilation*")
                     buffer-read-only (eq (key-binding "\r") 'sxcl-project-visit)
                     (eq (key-binding "q") 'quit-window)
                     (looking-at ".*Undefined function sxcl-later")) 'editor-warning)
    (sxcl-project-visit)
    (sxcl-check (and (equal buffer-file-name (expand-file-name "first.lisp"))
                     (looking-at "(defun sxcl-first")) 'editor-source)
    (sxcl-pop-definition)
    (sxcl--compile-for-editor "warning.lisp" nil)
    (sxcl-check (looking-at ".*warning from expansion") 'editor-compile-time)
    (sxcl--compile-for-editor "last.lisp" nil)
    (sxcl-check (eobp) 'editor-refresh))
  (sxcl-check (equal (sxcl-eval-string
                      "(load \"first.lisp.sxclc\") (load \"last.lisp.sxclc\") (sxcl-first 40)")
                     '(42 42)) 'unit-runtime))
(princ "Compilation units, forward calls, warning flags and cleanup passed.\n")
