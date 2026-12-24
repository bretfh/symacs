;;; expand-tests.el --- Test expansion through both implementations
;; SPDX-License-Identifier: GPL-3.0-or-later

(defconst sxcl-bootstrap-module "expand")
(defconst sxcl-bootstrap-entries '(sxcl--expand sxcl--macro-function sxcl--symbol-macro
                                  sxcl--expand-code sxcl--compiler-call sxcl--compiler-arguments))

(defun sxcl-expand-check-depth ()
  ;; A symbol macro with no terminal form must reach the recursion limit.
  (let* ((scope (list (cons 'a (cons sxcl--symbol-expansion 'a))))
         (result (condition-case err (sxcl--expand 'a scope :all) (error err))))
    (unless (equal result '(error "Recursive macro: a"))
      (error "Missing recursion guard: %S" result))
    result))

(defun sxcl-bootstrap-results ()
  (let ((source
         "(defmacro sxcl-expand-head (x) (list 'sxcl-expand-tail x))
          (defmacro sxcl-expand-tail (x) x)
          (macrolet ((inspect (form &environment env)
                       (list 'quote
                             (list (multiple-value-list (macroexpand-1 form env))
                                   (multiple-value-list (macroexpand form env))))))
            (symbol-macrolet ((item (sxcl-expand-head 7)) (nothing nil))
              (list (inspect item)
                    (inspect nothing)
                    (let ((item 2)) (cons item (inspect item)))
                    (inspect (sxcl-expand-head 3))
                    (macrolet ((sxcl-expand-tail (x) (list '+ 1 x)))
                      (inspect (sxcl-expand-head 4)))
                    (flet ((sxcl-expand-head (x) x)) (inspect (sxcl-expand-head 5))))))")
        (expected
         `(((((sxcl-expand-head 7) t) (7 t))
            ((nil t) (nil t))
            (2 (item nil) (item nil))
            (((sxcl-expand-tail 3) t) (3 t))
            (((sxcl-expand-tail 4) t) ((,(sxcl--read-symbol '+) 1 4) t))
            (((sxcl-expand-head 5) nil) ((sxcl-expand-head 5) nil)))))
        results)
    (dolist (compiled '(nil t))
      (let ((actual (sxcl-eval-string source compiled)))
        (unless (equal actual (sxcl--resolve-form expected))
          (error "Wrong lexical expansion (compiled=%S): %S" compiled actual))
        (push actual results)))
    (unless (equal (sxcl--expand (sxcl '(sxcl-expand-head 42)) nil) 42)
      (error "Expected an unwrapped primary expansion"))
    (cons (sxcl-expand-check-depth) results)))
