;;; interop-tests.el --- Dialect boundaries. SPDX-License-Identifier: GPL-3.0-or-later
(load (expand-file-name "../tests/symacs/interop.el" sxcl-directory) nil t)
(sxcl-check (equal (sxcl-interop-demo) '(t (6 2) "XYabc")) 'interpreted-edit-hook)

(sxcl-check-form
 '(sxcl (let ((fn (lambda () (load-time-value (list (load-time-value :inner))))))
          (list (eq (funcall fn) (funcall fn)) (car (funcall fn)))))
 '(t :inner))
(sxcl-check-form
 '(sxcl (list (symbol-name 'hello) (elisp:symbol-name 'hello) (string :hello)))
 '("HELLO" "hello" "HELLO"))

(defvar sxcl-shared-spelling :editor)
(defun sxcl-shared-spelling () :editor-function)
(defmacro sxcl-same-macro () :editor-macro)
(sxcl-check
 (equal (sxcl-eval-string
         "(values (find-symbol \"SXCL-SHARED-SPELLING\" :cl-user)
                  (eq (symbol-package 'elisp:sxcl-shared-spelling) (find-package :elisp)))")
        '(nil t)) 'no-implicit-editor-import)
(dolist (compiled '(nil t))
  (sxcl-check
   (equal (sxcl-eval-string
           "(defparameter sxcl-shared-spelling :private)
            (defun sxcl-shared-spelling () :private-function)
            (defmacro sxcl-same-macro () :private-macro)
            (values sxcl-shared-spelling (sxcl-shared-spelling) (sxcl-same-macro)
                    elisp:sxcl-shared-spelling (elisp:sxcl-shared-spelling)
                    (eq 'sxcl-shared-spelling 'elisp:sxcl-shared-spelling)
                    (eq (symbol-package 'sxcl-shared-spelling) (find-package :cl-user)))"
           compiled)
          '(:private :private-function :private-macro :editor :editor-function nil t))
   'separate-user-bindings))
(sxcl-check-form
 '(list sxcl-shared-spelling (sxcl-shared-spelling) (sxcl-same-macro)
        (sxcl (sxcl-shared-spelling)) (sxcl (sxcl-same-macro)))
 '(:editor :editor-function :editor-macro :private-function :private-macro))
(sxcl-eval-string "(defun sxcl-only-in-reader () 42)")
(sxcl-check (not (intern-soft "sxcl-only-in-reader")) 'no-reader-interning)
(sxcl-check
 (equal (sxcl-eval-string
         "(let ((seen nil))
            (do-symbols (sym :cl-user)
              (when (eq sym 'sxcl-shared-spelling) (push sym seen))
              (when (eq sym 'elisp:sxcl-shared-spelling) (error \"Leaked Elisp symbol\")))
            (values (length seen) (eq (first seen) 'sxcl-shared-spelling)))")
        '(1 t)) 'user-package-iteration)

(sxcl-check
 (equal (sxcl-eval-string
         "(defstruct :interop-keyword slot)
          (typep (make-interop-keyword) :interop-keyword)") '(t))
 'keyword-structure-name)

;; Check the entire exported function namespace, including aliases.
(dolist (compiled '(nil t))
  (sxcl-check
   (equal (sxcl-eval-string
           "(let ((shared nil))
              (do-external-symbols (s :cl)
                (when (and (fboundp s) (not (macro-function s)) (not (special-operator-p s))
                           (eq s (find-symbol (symbol-name s) :elisp)))
                  (push s shared)))
              shared)" compiled) '(nil)) 'private-cl-operator-cells))

;; LOOP-FINISH is bound by the CL expansion. An explicit ELISP:LOOP
;; must never pick up the CL expander through an editor symbol property.
(dolist (compiled '(nil t))
  (sxcl-check
   (equal (sxcl-eval-string
           "(values (eq 'loop 'elisp:loop)
                    (eq 'loop-finish 'elisp:loop-finish)
                    (macro-function 'elisp:loop)
                    (loop for x from 1 to 6
                          when (> x 3) do (loop-finish)
                          collect x))" compiled)
          '(nil nil nil (1 2 3))) 'private-cl-loop))

(let ((saved (symbol-function 'second)))
  (unwind-protect
      (progn
        (fset 'second (lambda (xs) :editor))
        (dolist (compiled '(nil t))
          (sxcl-check
           (equal (sxcl-eval-string
                   "(let ((xs (list 1 2 3)))
                      (setf (second xs) 42)
                      (values (second xs) (funcall #'second xs) (funcall 'second xs)
                              (funcall (symbol-function 'second) xs)
                              (mapcar #'second (list xs)) (elisp:second xs)
                              (funcall #'elisp:second xs)))" compiled)
                  '(42 42 42 42 (42) :editor :editor)) 'separate-list-accessors)))
    (fset 'second saved)))

;; Loading CL must not install these functions in the editor obarray.
(dolist (name '(inspect restart-name compute-restarts find-restart invoke-restart
                get-setf-expansion evenp oddp))
  (let ((cl-name (sxcl--read-symbol name)))
    (sxcl-check (and (not (eq name cl-name)) (fboundp cl-name)
                     (not (and (fboundp name) (sxcl-definition (symbol-function name)))))
                (list 'private-cl-function name))))

(let ((even (symbol-function 'evenp)) (insert-fn (symbol-function 'insert)))
  (sxcl-eval-string "(defpackage :private-ops (:use :cl :editor) (:shadow :evenp :insert))")
  (dolist (compiled '(nil t))
    (dolist (form '("(defun evenp (x) :replaced)"
                    "(defmacro evenp (x) :replaced)"
                    "(defparameter evenp :replaced)"
                    "(define-symbol-macro evenp :replaced)"
                    "(defconstant evenp :replaced)"
                    "(setf (symbol-function 'evenp) #'oddp)"
                    "(setf (macro-function 'evenp) (lambda (form env) :replaced))"
                    "(setf (fdefinition '(setf car)) #'identity)"
                    "(defsetf car identity)"
                    "(define-setf-expander car (x) nil)"
                    "(define-compiler-macro evenp (x) :replaced)"
                    "(compile 'evenp '(lambda (n) :replaced))"
                    "(defun car (x) :replaced)"
                    "(deftype evenp () 'integer)"
                    "(defclass evenp () ())"
                    "(setf (find-class 'evenp) (find-class 'integer))"
                    "(define-method-combination evenp)"
                    "(defgeneric print-object (object stream))"
                    "(fmakunbound 'if)"
                    "(fmakunbound 'evenp)"))
      (sxcl-check
       (equal (sxcl-eval-string
               (concat "(handler-case (progn " form " nil)
                          (package-error (e) (eq (package-error-package e) (find-package :cl))))")
               compiled) '(t))
       (list 'protected-cl-definition form compiled)))
    (sxcl-check
     (equal (sxcl-eval-string
             "(handler-case (defun insert (x) :replaced)
                (package-error (e) (eq (package-error-package e) (find-package :editor))))"
             compiled) '(t)) 'protected-editor-definition)
    (sxcl-check
     (equal (sxcl-eval-string
             "(defun private-ops::evenp (x) :private)
              (defun private-ops::insert (x) x)
              (values (private-ops::insert (private-ops::evenp 2)) (evenp 2)
                      (flet ((evenp (x) x)) (evenp 3))
                      (macrolet ((evenp (x) x)) (evenp 4)))" compiled)
            '(:private t 3 4)) 'local-operator-bindings)
    (sxcl-check (and (eq even (symbol-function 'evenp))
                     (eq insert-fn (symbol-function 'insert))
                     (not (get 'evenp 'sxcl-macro))
                     (not (get 'evenp 'sxcl-compiler-macro)))
                'unchanged-editor-operators))
  ;; Use the function cell explicitly. The Elisp compiler inlines direct
  ;; calls to EVENP as a bit test even when it has been rebound.
  (unwind-protect
      (progn
        (fset 'evenp (lambda (x) :elisp))
        (dolist (compiled '(nil t))
          (sxcl-check (equal (sxcl-eval-string
                              "(values (evenp 2) (funcall #'evenp 3) (funcall #'elisp:evenp 2))"
                              compiled) '(t nil :elisp))
                      'independent-primitive-cells)))
    (fset 'evenp even)))

(sxcl-eval-string "(defmacro invalid-branch () (error \"bad clause\"))")
(dolist (compiled '(nil t))
  (sxcl-check
   (equal (sxcl-eval-string
           "(values (if t :ok (invalid-branch))
                    (handler-case (invalid-branch) (program-error () :caught))
                    (ignore-errors (invalid-branch))
                    (handler-case (macroexpand '(invalid-branch)) (simple-error () :direct)))"
           compiled) '(:ok :caught nil :direct))
   'nested-macro-error)
  (sxcl-check
   (condition-case nil
       (progn (sxcl-eval-string "(defun invalid-definition () (invalid-branch))" compiled) nil)
     (error t)) 'reject-invalid-definition))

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
         (pair (sxcl (multiple-value-list (sxcl-interop:where elisp:m)))))
    (list (eq (car pair) (current-buffer)) (eq (cadr pair) m)))
 '(t t))
(sxcl-check-form
 '(list (sxcl (multiple-value-list (funcall #'values 1 2)))
        (sxcl (multiple-value-list (elisp:values 1 2)))
        (sxcl (elisp:/ 3 2)) (/ 3 2) (values 1 2))
 '((1 2) ((1 2)) 1 1 (1 2)))
;; Loading GNU-style entry points must leave the dumped code usable.
;; The old private names accepted a start index and a copy flag.
(require 'cl-lib)
(sxcl-check-form
 '(list (position 2 [1 2 3 2] :from-end t)
        (cl-position 2 [1 2 3 2] :from-end t)
        (remove-duplicates '(1 2 1))
        (cl-delete-duplicates (list 1 2 1))
        (remove* 2 '(1 2 3))
        (substitute 4 2 [1 2 3])
        (search '(2 3) '(1 2 3)))
 '(3 3 (2 1) (2 1) (1 3) [1 4 3] 1))
(sxcl-check-form
 '(let ((predicate (sxcl (let ((limit 3))
                           (lambda (x) (values (> x limit) x))))))
    (garbage-collect)
    (list (cl-find-if predicate '(2 4 6))
          (sxcl (multiple-value-list (funcall elisp:predicate 4)))
          (sxcl (multiple-value-list (elisp:cl-values 1 2)))
          (cl-loop for x in '(3 5) collect (/ x 2))
          (sxcl (loop for x in '(3 5) collect (/ x 2)))))
 '(4 (t 4) ((1 2)) (1 2) (3/2 5/2)))
(princ "SXCL/Elisp hook, package and calling convention checks passed\n")
