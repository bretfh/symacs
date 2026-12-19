;;; emit-tests.el --- Compare lowering, execution and source locations
;; SPDX-License-Identifier: GPL-3.0-or-later

(defconst sxcl-bootstrap-module "emit")
(defconst sxcl-bootstrap-entries '(sxcl--emit-form sxcl--emit-tagbody sxcl--emit-go))

(defun sxcl-emit-result (form)
  ;; Compare private symbols by their references and names across passes.
  (let ((print-gensym '(t)) (print-gensym-alist nil)
        (*gensym-counter* 0))
    (prin1-to-string (sxcl--emit-form form 'result nil))))

(defun sxcl-bootstrap-results ()
  (let ((source
         ";; source\n(defun sxcl-emit-probe (x)
            (let ((n x))
              (flet ((advance () (setq n (1+ n))))
                (catch 'answer
                  (unwind-protect
                      (throw 'answer (values (advance) (list n x)))
                    (advance))))))
          (multiple-value-call #'list (sxcl-emit-probe 41) (values 7 8))")
        results)
    (dolist (compiled '(nil t))
      (let* ((sxcl--debug-build t)
             (actual (sxcl-eval-string source compiled "probe.sxcl"))
             (where (sxcl-definition 'sxcl-emit-probe)))
        (unless (and (equal actual '((42 (42 41) 7 8)))
                     (equal where '((x) nil "probe.sxcl" 11)))
          (error "Lost values or source location: %S %S" actual where))
        (push (list actual where) results))
      ;; Backquote uses the editor's reader macro, even inside an SXCL macro.
      (unless (equal (sxcl-eval-string
                      "(macrolet ((twice (x) `(+ ,x ,x))) (twice 21))" compiled)
                     '(42))
        (error "Lost backquote expansion"))
      (let ((deep 0))
        (dotimes (n 72) (setq deep (list '1+ deep)))
        (unless (equal (sxcl-eval-values deep compiled) '(72))
          (error "Nested call lowering failed"))))
    (dolist (form '((quote (1 2)) (if condition (values a b) nil)
                    (let ((x 41)) (setq x (1+ x)) x)
                    (multiple-value-call (function list) (values 1 2) 3)
                    (save-excursion (multiple-value-prog1 (values x y) (cleanup)))
                    (block done (return-from done (values 1 2)))
                    (tagbody a (funcall (lambda () (go 10))) 10 (go a))))
      (push (sxcl-emit-result form) results))
    (dolist (bad '((if x) (return-from nowhere) (function 3) (throw x)
                   (go nowhere) (tagbody a a) (tagbody 4.5) (tagbody a (go a b))))
      (let ((failure (condition-case err (progn (sxcl--emit-form bad nil nil) nil)
                       (error err))))
        (unless failure (error "Accepted malformed form %S" bad))
        (push failure results)))
    results))
