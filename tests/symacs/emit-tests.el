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
             (actual (sxcl-eval-string source compiled "probe.lisp"))
             (where (sxcl-definition (sxcl 'sxcl-emit-probe))))
        (unless (and (equal actual '((42 (42 41) 7 8)))
                     (equal where (sxcl '((x) nil "probe.lisp" 11))))
          (error "Lost values or source location: %S %S" actual where))
        (push (list actual where) results))
      ;; Backquote uses the editor's reader macro, even inside an SXCL macro.
      (unless (equal (sxcl-eval-string
                      "(macrolet ((twice (x) `(+ ,x ,x))) (twice 21))" compiled)
                     '(42))
        (error "Lost backquote expansion"))
      ;; A later malformed binding and an error in the body must each
      ;; unwind prior bindings. Check the specific error in both modes.
      (let ((sxcl-progv-outer 31))
        (dolist (test '((wrong-type-argument "(progv '(elisp:sxcl-progv-outer 8) '(12 13) nil)")
                        (malformed-list "(progv '(elisp:sxcl-progv-outer . bad) '(12) nil)")
                        (malformed-list "(progv '(elisp:sxcl-progv-outer) '(12 . bad) nil)")
                        (error "(progv '(elisp:sxcl-progv-outer) '(12) (error \"stop\"))")
                        (void-variable "(progv '(elisp:sxcl-progv-outer) nil (symbol-value 'elisp:sxcl-progv-outer))")))
          (let ((failure (condition-case err
                             (progn (sxcl-eval-string (cadr test) compiled) nil)
                           (error err))))
            (unless (and (eq (car failure) (car test)) (= sxcl-progv-outer 31))
              (error "PROGV failed to signal or unwind: %S %S" test failure)))))
      (with-temp-buffer
        (set (make-local-variable 'sxcl-progv-buffer) 19)
        (unless (and (equal (sxcl-eval-string
                             "(progv '(elisp:sxcl-progv-buffer) '(11)
                                (elisp:garbage-collect)
                                (symbol-value 'elisp:sxcl-progv-buffer))" compiled)
                            '(11))
                     (local-variable-p 'sxcl-progv-buffer (current-buffer))
                     (= (symbol-value 'sxcl-progv-buffer) 19))
          (error "PROGV lost a buffer-local binding")))
      (let ((deep 0))
        (dotimes (n 72) (setq deep (list '1+ deep)))
        (unless (equal (sxcl-eval-values deep compiled) '(72))
          (error "Nested call lowering failed"))))
    (dolist (form '((quote (1 2)) (if condition (values a b) nil)
                    (let ((x 41)) (setq x (1+ x)) x)
                    (multiple-value-call (function list) (values 1 2) 3)
                    (save-excursion (multiple-value-prog1 (values x y) (cleanup)))
                    (progv names values (values a b))
                    (block done (return-from done (values 1 2)))
                    (tagbody a (funcall (lambda () (go 10))) 10 (go a))))
      (push (sxcl-emit-result form) results))
    (dolist (bad '((if x) (return-from nowhere) (function 3) (throw x)
                   (progv) (progv names)
                   (go nowhere) (tagbody a a) (tagbody 4.5) (tagbody a (go a b))))
      (let ((failure (condition-case err (progn (sxcl--emit-form bad nil nil) nil)
                       (error err))))
        (unless failure (error "Accepted malformed form %S" bad))
        (push failure results)))
    results))
