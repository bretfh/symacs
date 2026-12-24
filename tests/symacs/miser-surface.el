;;; miser-surface.el --- Compare package names without evaluating upstream code
;; SPDX-License-Identifier: GPL-3.0-or-later
(let* ((file (expand-file-name "src/kernel/common-lisp.lisp" (getenv "MISER_SOURCE")))
       (form (with-temp-buffer
               (insert-file-contents file)
               (goto-char (point-min))
               (read (current-buffer))))
       (names (cdr (assq :export (cddr form))))
       (seen (make-hash-table :test 'equal))
       missing)
  (unless (and (eq (car form) 'defpackage)
               (equal (symbol-name (cadr form)) "common-lisp")
               (= (length names) 978))
    (error "Unexpected Common Lisp manifest in %s" file))
  (dolist (symbol names)
    (let ((name (symbol-name symbol)))
      (when (gethash name seen) (error "Duplicate CL symbol %s" name))
      (puthash name t seen)
      (unless (sxcl--exported sxcl--cl name) (push name missing))))
  (princ (format "%d/%d CL names exported, %d missing. This measures names only.\n"
                 (- (length names) (length missing)) (length names) (length missing)))
  (with-temp-buffer
    (dolist (name (nreverse missing)) (insert name "\n"))
    (write-region (point-min) (point-max) (getenv "SXCL_MISSING") nil 'silent))
  (when missing (error "CL package lost exported names, see %s" (getenv "SXCL_MISSING"))))
