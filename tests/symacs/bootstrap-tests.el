;;; bootstrap-tests.el --- Rebuild one compiler module in fresh editors
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Each test supplies the module name, installed function names and a
;; results function. The first entry is called during self-compilation.
(defun sxcl-bootstrap-seed ()
  (load (sxcl--library-file sxcl-bootstrap-module nil) nil t t)
  (dolist (name sxcl-bootstrap-entries)
    (unless (eq (car-safe (symbol-function name)) 'lambda)
      (error "Missing Elisp bootstrap definition of %S" name))))

(defun sxcl-bootstrap-check ()
  (let (installed)
    (dolist (name sxcl-bootstrap-entries)
      (let ((fn (symbol-function name)))
        (unless (eq (type-of fn) 'sxcl-closure)
          (error "Missing SXCL closure for %S" name))
        (push (cons name fn) installed)))
    (let ((actual (sxcl-bootstrap-results)))
      (unwind-protect
          (progn
            (sxcl-bootstrap-seed)
            (unless (equal actual (sxcl-bootstrap-results))
              (error "%s disagrees with its Elisp seed" sxcl-bootstrap-module)))
        (dolist (entry installed) (fset (car entry) (cdr entry))))))
  (message "Elisp and SXCL agree on %s" sxcl-bootstrap-module))

(defun sxcl-bootstrap-build ()
  (sxcl-bootstrap-check)
  (sxcl-bootstrap-seed)
  (sxcl-compile-library))

(defun sxcl-bootstrap-rebuild ()
  (sxcl-bootstrap-check)
  ;; Keep the spelling of private symbols stable between self-builds.
  (let* ((*package* sxcl--runtime) (*gensym-counter* 0)
         (entry (car sxcl-bootstrap-entries))
         (sxcl-bootstrap-installed (symbol-function entry))
         sxcl-bootstrap-used)
    ;; Fail if the compiler ever bypasses the installed SXCL function.
    (unwind-protect
        (progn
          (fset entry (lambda (&rest args)
                        (setq sxcl-bootstrap-used t)
                        (apply sxcl-bootstrap-installed args)))
          (sxcl-compile-file (sxcl--library-file sxcl-bootstrap-module nil)
                             (sxcl--library-file sxcl-bootstrap-module t))
          (unless sxcl-bootstrap-used (error "Rebuild bypassed %S" entry)))
      (fset entry sxcl-bootstrap-installed))))
