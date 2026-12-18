;;; interop-tests.el --- Dialect boundaries. SPDX-License-Identifier: GPL-3.0-or-later
(load (expand-file-name "interop.el" sxcl-directory) nil t)
(sxcl-check (equal (sxcl-interop-demo) '(t (6 2) "XYabc")) 'interpreted-edit-hook)

;; The explicit package must win in *both* directions. A list returned by
;; SXEmacs Elisp is one value, even when its producer is named VALUES.
(dolist (compilep '(nil t))
  (sxcl-check (equal (sxcl-eval-values '(values (/ 3 2) (elisp:/ 3 2)) compilep)
                     '(3/2 1)) 'raw-form)
  (dolist (example
           '(("(list (/ 3 2) (funcall #'/ 3 2) (apply 'cl:/ '(3 2))
                    (elisp:/ 3 2) (funcall #'elisp:/ 3 2))" (3/2 3/2 3/2 1 1))
             ("(elisp:values 1 2)" (1 2))
             ("(funcall #'elisp:values 1 2)" (1 2))
             ("(elisp:values-list '(1 2))" (1 2))
             ("(elisp:funcall #'values 1 2)" 1)
             ("(elisp:apply #'values '(1 2))" 1)
             ("(funcall #'funcall #'values 1 2)" 1 2)
             ("(funcall #'apply #'values 1 '(2 3))" 1 2 3)
             ("(apply 'values '(4 nil))" 4 nil)
             ("(funcall #'values-list nil)")
             ("(funcall #'values nil)" nil)
             ("(values (eq 'cl:/ 'elisp:/) (eq 'values 'elisp:values))" nil nil)
             ("(flet ((values (x) (1+ x))) (values 3))" 4)))
    (sxcl-check (equal (sxcl-eval-string (car example) compilep) (cdr example))
                (list 'dialect compilep (car example)))))

;; Package lookup in the Elisp macro also reaches non-command exports.
(let ((*package* sxcl--user))
  (sxcl-eval-string
   "(defpackage :sxcl-interop (:use :cl :editor) (:export :where))
    (in-package :sxcl-interop)
    (defun where (m) (values (marker-buffer m) m))"))
(sxcl-check (not (fboundp 'sxcl-interop:where)) 'no-global-alias)
(sxcl-check-form
 '(let* ((m (point-marker))
         (pair (sxcl (multiple-value-list (sxcl-interop:where m)))))
    (list (eq (car pair) (current-buffer)) (eq (cadr pair) m)))
 '(t t))
(sxcl-check-form
 '(list (sxcl (multiple-value-list (funcall #'values 1 2)))
        (sxcl (multiple-value-list (elisp:values 1 2)))
        (sxcl (elisp:/ 3 2)) (/ 3 2) (values 1 2))
 '((1 2) ((1 2)) 1 1 (1 2)))
(princ "SXCL/Elisp hook, package and calling convention checks passed\n")
