;;;; core.lisp --- Initial macros written in the editor's Lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; Define the host bridge before the first macros need it. These
;; functions use the compiler's primitive DEFUN during a source boot.
(defun sxcl--apply-expander (expander form env)
  ;; Preserve all five results when called by GET-SETF-EXPANSION.
  (let ((sxcl--expansion-scope env))
    (declare (special sxcl--expansion-scope))
    (funcall expander form env)))

(defun sxcl--symbol-expander (expansion)
  (lambda (form environment)
    (declare (ignore form environment))
    expansion))

(defun sxcl--cl-macro-function (name &optional env)
  (let ((expander (sxcl--macro-function name env)))
    (if expander
      (let ((fn (lambda (form scope) (sxcl--apply-expander expander form scope))))
        (if (eq expander (elisp:get name 'sxcl-macro))
          (elisp:puthash fn (elisp:get name 'sxcl-function-doc) sxcl--function-docs))
        fn))))

(defun sxcl--cl-macroexpand-1 (form &optional env)
  (let ((result (sxcl--expand form env :once)))
    (values (car result) (cdr result))))

(defun sxcl--cl-macroexpand (form &optional env)
  (let ((result (sxcl--expand form env :all)))
    (values (car result) (cdr result))))

(defun sxcl-find-symbol (name &optional (package *package*))
  (let ((entry (sxcl--symbol-entry name package nil)))
    (values (car entry) (cdr entry))))

(defun sxcl-intern (name &optional (package *package*))
  (let ((entry (sxcl--symbol-entry name package t)))
    (values (car entry) (cdr entry))))

(defun sxcl-gethash (key table &optional default)
  (let* ((absent (list nil)) (value (elisp:gethash (sxcl--hash-key key table) table absent)))
    (if (eq value absent) (values default nil) (values value t))))

;; Macroexpand to private compiler operations. Keeping the original
;; operator in the expansion preserves source identity for definitions
;; and avoids re-expanding a macro inside its own lowering.
(defmacro return (&optional value) (list 'return-from nil value))
(defmacro multiple-value-list (value) (list 'sxcl--primitive 'multiple-value-list value))
(defmacro multiple-value-bind (variables expression &body forms)
  (cons 'sxcl--primitive (cons 'multiple-value-bind (cons variables (cons expression forms)))))
(defmacro handler-bind (handlers &body forms)
  ;; Expose the handler expressions to code walkers. The binding list
  ;; itself is syntax, and cannot be walked as a function call.
  (let ((pairs nil))
    (dolist (pair handlers)
      (unless (and (= (length pair) 2) (or (symbolp (car pair)) (consp (car pair))
                                          (sxcl--class-symbol (car pair))))
        (error "Expected a condition type and handler: %S" pair))
      (push (list 'cons (list 'quote (car pair)) (cadr pair)) pairs))
    (cons 'sxcl--with-handlers (cons (cons 'list (nreverse pairs)) forms))))
(defmacro lambda (parameters &body forms)
  (cons 'sxcl--primitive (cons 'lambda (cons parameters forms))))
(defmacro defvar (&whole form name &optional value doc)
  (declare (ignore name value doc))
  (cons 'sxcl--primitive form))
(defmacro defparameter (&whole form name value &optional doc)
  (declare (ignore name value doc))
  (cons 'sxcl--primitive form))
(defmacro defun (&whole form name parameters &body forms)
  (declare (ignore name parameters forms))
  (cons 'sxcl--primitive form))

(defmacro defmacro (&whole form name parameters &body forms)
  (declare (ignore name parameters forms))
  (cons 'sxcl--primitive form))
(defmacro defpackage (&whole form name &rest options)
  (declare (ignore name options))
  (cons 'sxcl--primitive form))
(defmacro in-package (&whole form name)
  (declare (ignore name))
  (cons 'sxcl--primitive form))

(defmacro when (test &body forms)
  `(if ,test (progn ,@forms)))

(defmacro unless (test &body forms)
  `(if ,test nil (progn ,@forms)))

(defmacro and (&rest forms)
  (if forms
      (if (cdr forms) `(if ,(car forms) (and ,@(cdr forms))) (car forms))
      t))

(defmacro or (&rest forms)
  (if (cdr forms)
      (let ((value (gensym)))
        `(let ((,value ,(car forms)))
           (if ,value ,value (or ,@(cdr forms)))))
      (car forms)))

(defmacro cond (&rest clauses)
  (when clauses
    (let ((clause (car clauses)))
      (if (cdr clause)
          `(if ,(car clause) (progn ,@(cdr clause)) (cond ,@(cdr clauses)))
        `(or ,(car clause) (cond ,@(cdr clauses)))))))

;; Elisp expands its own macros during CL calls. Its temporary symbols
;; must not consume numbers from a dynamically bound CL counter.
(defvar *gensym-counter* 0)

(defun gensym (&optional (prefix "G"))
  (unless (if (integerp prefix) (>= prefix 0) (stringp prefix))
    (error 'type-error :datum prefix :expected-type '(or string (integer 0 *))))
  (if (integerp prefix)
      (make-symbol (concat "G" (elisp:number-to-string prefix)))
    (let ((n *gensym-counter*))
      (unless (and (integerp n) (>= n 0))
        (error 'type-error :datum n :expected-type '(integer 0 *)))
      (setq *gensym-counter* (1+ n))
      (make-symbol (concat prefix (elisp:number-to-string n))))))

(defmacro destructuring-bind (pattern expression &body forms)
  `(let* ,(sxcl--destructure pattern expression) ,@forms))

;; Elisp CHAR= takes exactly two arguments and observes case-fold-search.
(defun char= (first &rest rest)
  (while (and rest (eq first (car rest))) (setq rest (cdr rest)))
  (null rest))

(defun special-operator-p (name)
  (unless (symbolp name) (error 'type-error :datum name :expected-type 'symbol))
  (if (memq name '(block catch eval-when flet function go if labels let let*
                   locally load-time-value macrolet multiple-value-call multiple-value-prog1
                   progn progv quote return-from setq symbol-macrolet tagbody
                   the throw unwind-protect)) t nil))

(defun fboundp (name)
  (let ((op (if (symbolp name) name (sxcl--function-name name))))
    (if (or (and (not (memq op '(declare ignore inline real))) (elisp:fboundp op))
            (sxcl--global-macro op) (special-operator-p op)) t nil)))

(defmacro define-symbol-macro (name expansion)
  (sxcl--variable name)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (sxcl--define-symbol-macro ',name ',expansion)))

(defmacro defconstant (name value &optional doc)
  (sxcl--variable name)
  (unless (or (null doc) (stringp doc)) (error "Expected a documentation string"))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (sxcl--define-constant ',name ,value ,doc)))

(defun constantp (form &optional environment)
  ;; Recognize the portable minimum without running arbitrary code.
  (when (and (symbolp form) (sxcl--symbol-macro form environment))
    (setq form (macroexpand form environment)))
  (cond ((symbolp form) (or (null form) (eq form t) (keywordp form)
                            (sxcl--note-constant form)))
        ((consp form) (and (eq (car form) 'quote) (consp (cdr form)) (null (cddr form))))
        (t t)))

(defun sxcl--split-declarations (body)
  ;; Declarations belong to the bindings outside the implicit TAGBODY.
  (let ((decls nil))
    (while (eq (car-safe (car body)) 'declare)
      (setq decls (cons (car body) decls) body (cdr body)))
    (values (nreverse decls) body)))

(defmacro dotimes ((var count &optional result) &body forms)
  (multiple-value-bind (decls body) (sxcl--split-declarations forms)
    (let ((n (gensym)))
      `(block nil
         (let ((,n ,count) (,var 0))
           ,@decls
           (while (< ,var ,n)
             (tagbody ,@body)
             (incf ,var))
           ,result)))))

(defmacro dolist ((var items &optional result) &body forms)
  (multiple-value-bind (decls body) (sxcl--split-declarations forms)
    (let ((tail (gensym)))
      `(block nil
         (let ((,tail ,items) (,var nil))
           ,@decls
           (while ,tail
             (setq ,var (car ,tail) ,tail (cdr ,tail))
             (tagbody ,@body))
           (setq ,var nil)
           ,result)))))

;; These editor macros expand entirely into forms SXCL can lower. Hand
;; Elisp only the outer form. The body still sees SXCL lexical bindings,
;; local macros, and the caller's multiple-value slot.
(defmacro with-current-buffer (buffer &body forms)
  (elisp:macroexpand `(with-current-buffer ,buffer ,@forms)))

(defmacro with-temp-buffer (&body forms)
  (elisp:macroexpand (cons 'with-temp-buffer forms)))

(defmacro save-match-data (&body forms)
  (elisp:macroexpand (cons 'save-match-data forms)))

(defvar *compile-print* nil)
(defvar *compile-verbose* nil)
(defvar *load-print* nil)
(defvar *load-verbose* nil)

(defun sxcl--report-form (form)
  (let ((*print-circle* t) (*print-length* 12) (*print-level* 4))
    (declare (special *print-circle* *print-length* *print-level*))
    (prin1 form)
    (terpri)))

(defun sxcl--check-source-format (format)
  (unless (member format '(:default :utf-8))
    (error "Unsupported source external format ~S" format)))

(defun sxcl--cl-compile-file (file &key output-file (verbose *compile-verbose*)
                                 (print *compile-print*) (external-format :default))
  (sxcl--check-source-format external-format)
  (let ((input (namestring (sxcl--physical-path file)))
        (sxcl--compile-report print))
    (declare (special sxcl--compile-report))
    (unless (file-exists-p input)
      (sxcl--file-fail (pathname file) "No such file"))
    (when verbose (format t "~&; Compiling ~A~%" input))
    (sxcl--compilation-results
     (lambda ()
       (truename (sxcl--compile-file-1
                  input (when output-file (namestring (sxcl--physical-path output-file)))))))))

(defun sxcl--cl-load (file &key (if-does-not-exist t) (verbose *load-verbose*)
                         (print *load-print*) (external-format :default))
  (unless (streamp file) (sxcl--check-source-format external-format))
  (let ((sxcl--load-report print))
    (declare (special sxcl--load-report))
    (if (streamp file)
        (sxcl--load-stream file verbose print)
      (let ((input (namestring (sxcl--single-file file))))
        (cond ((file-exists-p input)
               (when verbose (format t "~&; Loading ~A~%" input))
               (sxcl-load-file input)
               t)
              (if-does-not-exist (sxcl--file-fail (pathname file) "No such file")))))))
