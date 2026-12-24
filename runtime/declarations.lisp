;;;; declarations.lisp --- Global declarations and compiler macro definitions
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defconstant most-positive-fixnum elisp:most-positive-fixnum)
(defconstant most-negative-fixnum elisp:most-negative-fixnum)
(defconstant array-dimension-limit most-positive-fixnum)
(defconstant array-total-size-limit most-positive-fixnum)
;; The SXEmacs bytecode frame has a 16-bit depth. A call needs a
;; slot for its callee as well as its arguments. CL limits are exclusive.
(defconstant call-arguments-limit 65535)
(defconstant lambda-parameters-limit call-arguments-limit)
(defconstant multiple-values-limit call-arguments-limit)

(defconstant lambda-list-keywords
  (if (boundp 'lambda-list-keywords) (symbol-value 'lambda-list-keywords)
    '(&optional &rest &key &allow-other-keys &aux &body &whole &environment)))

;; The argument is already interned in the caller's packages.
(defun eval (form)
  (values-list (sxcl--top-level form nil :eval)))

(defun compiled-function-p (object)
  (or (elisp:subrp object) (elisp:compiled-function-p object)
      ;; A generic's entry closure only dispatches. Compiling that
      ;; closure says nothing about the methods in the live generic.
      (and (sxcl--compiled-closure-p object)
           (not (elisp:gethash object sxcl--generic-names)))))

(deftype compiled-function () '(and function (satisfies compiled-function-p)))

(defun function-lambda-expression (function)
  "Return the retained lambda, possible lexical context and source name."
  (unless (functionp function)
    (error 'type-error :datum function :expected-type 'function))
  (let ((info (sxcl--closure-properties function)))
    (if (and (elisp:vectorp info) (= (length info) 5)
             (null (aref info 0)) (eq (aref info 1) :sxcl-lambda))
        (values (aref info 4) (aref info 3) (aref info 2))
      (values nil t nil))))

(defun compile-file-pathname (file &key output-file &allow-other-keys)
  (pathname (sxcl--compiled-path
             (namestring (sxcl--physical-path file))
             (when output-file (namestring (sxcl--physical-path output-file))))))

;; Like Miser's compiler/compile-file.lisp, report unresolved calls at
;; normal unit exit. A later file may supply a definition without loading
;; it into the running editor. See MISER-LICENSE.
(defun sxcl--finish-compilation-unit (unit)
  (dolist (name (reverse (aref unit 2)))
    (unless (or (gethash name (aref unit 0)) (elisp:fboundp name)
                (elisp:get name 'sxcl-ftype))
      (destructuring-bind (caller file line position) (gethash name (aref unit 1))
        (warn 'sxcl-undefined-function-warning
              :location (when file (cons file position))
              :format-control "~AUndefined function ~A~A"
              :format-arguments
              (list (if file (elisp:format "%s:%d: " file (or line 1)) "")
                    (sxcl--build-label name)
                    (if caller (concat " in " (sxcl--build-label caller)) "")))))))

(defun sxcl--call-with-compilation-unit (override thunk)
  (declare (special sxcl--compilation-unit))
  (if (and sxcl--compilation-unit (not override))
      (funcall thunk)
    (let ((unit (vector (make-hash-table :test 'eq) (make-hash-table :test 'eq) nil)))
      ;; Finish outside the binding so a handler can start its own compilation.
      (multiple-value-prog1
          (let ((sxcl--compilation-unit unit))
            (declare (special sxcl--compilation-unit))
            (funcall thunk))
        (sxcl--finish-compilation-unit unit)))))

(defmacro with-compilation-unit ((&key override) &body forms)
  "Defer undefined function warnings until the outermost unit finishes."
  `(sxcl--call-with-compilation-unit ,override (lambda () ,@forms)))

(defun sxcl--compilation-results (thunk)
  (let ((warnings nil) (failure nil))
    (handler-bind ((warning (lambda (condition)
                              (setq warnings t)
                              (unless (typep condition 'style-warning) (setq failure t)))))
      (let ((result (sxcl--call-with-compilation-unit nil thunk)))
        (values result warnings failure)))))

(defun compile (name &optional (definition nil supplied))
  "Compile a lambda, live closure or existing global definition."
  (sxcl--compilation-results
   (lambda () (sxcl--compile-definition name definition supplied))))

(defun sxcl--compile-definition (name definition supplied)
  (let* ((op (and name (sxcl--function-name name)))
         (macro (and op (not supplied) (elisp:get op 'sxcl-macro)))
         (source (if supplied definition (or macro (fdefinition name))))
         (info (sxcl-definition source))
         (fn (cond ((compiled-function-p source) source)
                   ((and (consp source) (eq (car source) 'lambda))
                    (car (sxcl--top-level (list 'function source) nil :bytecode)))
                   ((eq (elisp:type-of source) 'elisp:sxcl-closure)
                    (sxcl--compile-lowered source))
                   (t (error 'type-error :datum source :expected-type '(or function list))))))
    ;; Publish only after compilation succeeds. Preserve source navigation,
    ;; including the live marker in an unsaved definition.
    (when (and op (or supplied (not (eq source fn))))
      (let ((doc (if supplied (elisp:documentation fn t) (elisp:get op 'sxcl-function-doc))))
        (if macro (sxcl--define-macro op fn (car info) doc)
          (sxcl--define-function op fn (car info) doc))))
    (when info (elisp:puthash fn info sxcl--definitions))
    (let ((generic (elisp:gethash source sxcl--generic-names)))
      (when generic
        (elisp:puthash fn generic sxcl--generic-names)
        ;; Recompiling the dispatcher preserves its method table. Keep
        ;; the forward link in step with the published function cell.
        (when (and (eq op generic) (eq source (elisp:get op 'sxcl-generic)))
          (put op 'sxcl-generic fn))))
    (or name fn)))

(defun proclaim (spec)
  (unless (consp spec) (error "Expected a declaration specifier"))
  (let ((kind (car spec)) (args (cdr spec)))
    (case kind
      (special
       (dolist (name args)
         (put (sxcl--check-special name) 'sxcl-special t)))
      ((inline notinline)
       (dolist (name args)
         (put (sxcl--function-name name) 'sxcl-inline-policy kind)))
      (ftype
       (dolist (name (cdr args))
         (put (sxcl--function-name name) 'sxcl-ftype (car args))))
      (type
       (dolist (name (cdr args))
         (put (sxcl--variable name) 'sxcl-declared-type (car args))))
      (declaration
       (dolist (name args) (put name 'sxcl-declaration t)))
      (optimize
       (dolist (quality args)
         (let ((entry (if (consp quality) quality (list quality 3))))
           (unless (and (= (length entry) 2) (typep (cadr entry) '(integer 0 3)))
             (error "Invalid optimization quality %S" quality))
           (put (car entry) 'sxcl-optimization (cadr entry)))))
      (otherwise
       (cond ((elisp:get kind 'sxcl-declaration))
             ((sxcl--declaration-type-p kind) (proclaim (cons 'type spec)))
             (t (error "Unsupported proclamation %S" spec))))))
  nil)

(defmacro declaim (&rest declarations)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     ,@(mapcar (lambda (spec) `(proclaim ',spec)) declarations)))

;; Compiler macros have independent function cells. The bytecode emitter
;; may always decline an optimization and call the ordinary definition.
(defun compiler-macro-function (name &optional environment)
  (sxcl--find-compiler-macro (sxcl--function-name name) environment))

(defun (setf compiler-macro-function) (function name &optional environment)
  (when environment (error "Cannot alter a lexical environment"))
  (let ((op (sxcl--check-definition (sxcl--function-name name))))
    (sxcl--record-binding :compiler-macro op function)
    (when function (sxcl--remember-definition function nil))
    (put op 'sxcl-compiler-macro-doc (when function (elisp:documentation function t)))
    (put op 'sxcl-compiler-macro function))
  function)

(defmacro define-compiler-macro (name params &body body)
  (let ((block (if (consp name) (cadr name) name)))
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setf (compiler-macro-function ',name)
             (sxcl--compiler-lambda ,block ,params ,@body))
       ',name)))

(defun sxcl--structure-name-p (name)
  (or (elisp:get name 'sxcl-structure) (elisp:get name 'sxcl-sequence-layout)))

(defmethod documentation (name kind)
  (case kind
    (function (let ((generic (elisp:gethash name sxcl--generic-names)))
                (if (and (functionp name) (not generic))
                    (elisp:gethash name sxcl--function-docs)
                  (elisp:get (or generic (sxcl--function-name name)) 'sxcl-function-doc))))
    (setf (elisp:get name 'sxcl-setf-doc))
    (compiler-macro (elisp:get (sxcl--function-name name) 'sxcl-compiler-macro-doc))
    (variable (elisp:get name 'variable-documentation))
    (method-combination (third (elisp:get name 'sxcl-combiner)))
    (structure (and (sxcl--structure-name-p name) (elisp:get name 'sxcl-type-doc)))
    (type (elisp:get (if (symbolp name) name (sxcl--class-key name)) 'sxcl-type-doc))
    (otherwise
     (when (eq kind t)
       (cond ((packagep name) (sxcl--namespace-documentation (sxcl--namespace name)))
             ((typep name 'class) (documentation name 'type))
             ((functionp name) (documentation name 'function))
             ((typep name 'method) (elisp:gethash name sxcl--function-docs))
             ((typep name 'method-combination)
              (documentation (car (slot-value name 'sxcl--options)) 'method-combination)))))))

(defmethod (setf documentation) (text name kind)
  (case kind
    (function (let ((generic (elisp:gethash name sxcl--generic-names)))
                (if (and (functionp name) (not generic))
                    (elisp:puthash name text sxcl--function-docs)
                  (put (or generic (sxcl--function-name name)) 'sxcl-function-doc text))))
    (setf (put name 'sxcl-setf-doc text))
    (compiler-macro (put (sxcl--function-name name) 'sxcl-compiler-macro-doc text))
    (variable (put name 'variable-documentation text))
    (method-combination
     (let ((info (elisp:get name 'sxcl-combiner)))
       (unless info (error "Undefined method combination %S" name))
       ;; Keep the identity that records the defining unit and is
       ;; checked by the effective method cache.
       (setf (cdr (cdr info)) (list text))))
    (structure
     (unless (sxcl--structure-name-p name) (error "Undefined structure ~S" name))
     (put name 'sxcl-type-doc text))
    (type (put (if (symbolp name) name (sxcl--class-key name)) 'sxcl-type-doc text))
    (otherwise
     (cond ((and (eq kind t) (packagep name))
            (sxcl--set-package-documentation name text))
           ((and (eq kind t) (typep name 'class))
            (setf (documentation name 'type) text))
           ((and (eq kind t) (functionp name))
            (setf (documentation name 'function) text))
           ((and (eq kind t) (typep name 'method))
            (elisp:puthash name text sxcl--function-docs))
           (t (error "Unsupported documentation type %S" kind)))))
  text)
