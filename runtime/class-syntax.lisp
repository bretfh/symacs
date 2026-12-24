;;;; class-syntax.lisp --- Class definitions and generated accessors
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl--replace-accessors (name methods)
  ;; Remove exactly the generated methods. A later user DEFMETHOD with
  ;; the same specializers is a different object and must survive.
  (dolist (entry (elisp:get name 'sxcl-accessors))
    (let ((op (car entry)))
      (sxcl--detach-method op (cdr entry))))
  (put name 'sxcl-accessors methods))

(defun sxcl--set-class-defaults (key defaults)
  (put key 'sxcl-default-forms (mapcar (lambda (d) (cons (first d) (second d))) defaults))
  (put key 'sxcl-default-initargs (mapcar (lambda (d) (cons (first d) (third d))) defaults)))

(defun sxcl--define-class (name parents slots metaclass options &optional defaults doc)
  (if sxcl--mop-ready
      (sxcl--mop-class-definition name parents slots metaclass options defaults doc)
    (let ((key (sxcl--install-named-class name parents slots metaclass options)))
      (put key 'sxcl-type-doc doc)
      (sxcl--set-class-defaults key defaults)
      key)))

(defun sxcl--install-named-class (name parents slots metaclass options)
  ;; Redefinition requires both the current binding and a matching name.
  ;; A displaced class still owns its layout, descendants and specializers.
  (let* ((old (find-class name nil))
         (key (cond ((and old (eq name (sxcl--public-class-name old)))
                     (sxcl--class-key old))
                    ((elisp:get name 'sxcl-class) (make-symbol (symbol-name name)))
                    (t name)))
         (class (sxcl--install-class key parents slots nil nil metaclass options)))
    (unless (eq key name)
      (setf (gethash class sxcl--class-names) name)
      (setf (find-class name) class))
    key))

(defun sxcl--accessor-form (name slot op writer)
  (let ((obj (gensym)) (new (gensym)))
    (if writer
        `(defmethod ,op (,new (,obj ,name)) (setf (slot-value ,obj ',slot) ,new))
      `(defmethod ,op ((,obj ,name)) (slot-value ,obj ',slot)))))

(defmacro defclass (name parents slots &rest options)
  (sxcl--variable name)
  (let ((names nil) (specs nil) (methods nil) (checks nil) (accessors nil)
        (defaults nil) (seen nil) (doc nil) (metaclass nil) (extra nil) (identity (gensym)))
    (dolist (option options)
      (case (car option)
        (:metaclass
         (unless (and (null metaclass) (= (length option) 2))
           (elisp:sxcl--program-error "Invalid or duplicate metaclass for %S" name))
         (setq metaclass (sxcl--variable (cadr option))))
        (:documentation
         (unless (and (null doc) (= (length option) 2) (stringp (cadr option)))
           (elisp:sxcl--program-error "Invalid or duplicate class documentation for %S" name))
         (setq doc (cadr option)))
        (:default-initargs
         (when seen (elisp:sxcl--program-error "Duplicate :default-initargs for %S" name))
         (setq seen t)
         (let ((args (cdr option)))
           (while args
             (let ((key (pop args)))
               (unless (and args (symbolp key) (not (assq key defaults)))
                 (elisp:sxcl--program-error "Invalid or duplicate default initarg %S" key))
               (push (cons key (pop args)) defaults)))))
        (t
         (unless (and (symbolp (car option))
                      (not (memq (car option) '(:name :direct-superclasses :allow-other-keys))))
           (elisp:sxcl--program-error "Invalid class option %S" option))
         (when (assq (car option) extra) (elisp:sxcl--program-error "Duplicate class option %S" (car option)))
         (push option extra))))
    (dolist (slot slots)
      (let* ((spec (if (symbolp slot) (list slot) slot))
             (key (sxcl--variable (car spec))) (args (cdr spec))
             (declared nil) (slot-doc nil) (custom nil) (readers nil) (writers nil)
             (init nil) (initargs nil) (allocation nil))
        (when (memq key names) (elisp:sxcl--program-error "Duplicate slot %S" key))
        (push key names)
        (while args
          (unless (cdr args) (elisp:sxcl--program-error "Missing slot option value"))
          (let ((option (pop args)) (value (pop args)))
            (cond
             ((eq option :type)
              (when declared (elisp:sxcl--program-error "Duplicate slot type for %S" key))
              (setq declared (list value)))
             ((eq option :documentation)
              (unless (and (null slot-doc) (stringp value))
                (elisp:sxcl--program-error "Invalid or duplicate slot documentation for %S" key))
              (setq slot-doc value))
             ((eq option :allocation)
              (when allocation (elisp:sxcl--program-error "Duplicate allocation for %S" key))
              (setq allocation value))
             ((eq option :initform)
              (when init (elisp:sxcl--program-error "Duplicate initializer for %S" key))
              (setq init `(lambda () ,value)))
             ((eq option :initarg)
              (unless (symbolp value) (elisp:sxcl--program-error "Expected initarg name for %S" key))
              (push value initargs))
             ((memq option '(:accessor :reader :writer))
              (unless (eq option :writer)
                (push value readers)
                (push (sxcl--accessor-form name key value nil) methods))
              (unless (eq option :reader)
                (let ((writer (if (eq option :writer) value (list 'setf value))))
                  (push writer writers)
                  (push (sxcl--accessor-form name key writer t) methods))))
             ((and metaclass (not (eq metaclass 'standard-class)))
              (let ((entry (assq option custom)))
                (if entry (setcdr entry (append (cdr entry) (list value)))
                  (push (list option value) custom))))
             (t (elisp:sxcl--program-error "Unsupported slot option %S" option)))))
        (push `(list ',key ',(nreverse initargs) ,init
                     ,(when (eq allocation :class) :class)
                     ',(if declared (car declared) t) ,slot-doc
                     ',(and init (third init)) ',(nreverse readers) ',(nreverse writers)
                     ',(mapcan (lambda (x) (list (car x) (cdr x))) custom) ',allocation)
              specs)))
    (dolist (method methods)
      (let* ((op (sxcl--function-name (cadr method)))
             (arity (length (nth 2 method))))
        (when (assq op checks) (elisp:sxcl--program-error "Duplicate accessor %S" op))
        (push (list op arity 0 nil) checks)
        (push `(cons ',op ,method) accessors)))
    `(progn
       (dolist (spec ',checks)
         (sxcl--check-generic (car spec) (cdr spec)))
       (let ((,identity (sxcl--define-class ',name ',(or parents '(standard-object))
                                      (list ,@(nreverse specs)) ',metaclass
                                      ',(mapcan (lambda (entry) (list (car entry) (cdr entry)))
                                                (nreverse extra))
                                      (list ,@(mapcar (lambda (entry)
                                                       `(list ',(car entry) ',(cdr entry)
                                                              (lambda () ,(cdr entry))))
                                                     (nreverse defaults)))
                                      ,doc)))
         (sxcl--remember-definition (find-class ',name) nil)
         (let ((sxcl--accessor-owner ,identity))
           (sxcl--replace-accessors ,identity (list ,@accessors)))
         (find-class ',name)))))

;; A snapshot of the combination options can be passed to
;; ENSURE-GENERIC-FUNCTION without retaining the source generic.
(defclass method-combination (mop:metaobject)
  ((sxcl--options :initarg :options)))

(defun sxcl-method-combination (generic)
  (let ((name (sxcl--generic-name generic)))
    (make-instance 'method-combination
                   :options (copy-list (or (elisp:get name 'sxcl-combination) '(standard))))))

;; Capture the instance once. Each reference still goes through current
;; slot storage or generic dispatch, even in an escaping closure.
(defmacro with-slots (specs instance &body forms)
  (let ((object (gensym)) (bindings nil))
    (dolist (spec specs)
      (destructuring-bind (variable slot) (if (symbolp spec) (list spec spec) spec)
        (sxcl--variable slot)
        (push `(,variable (slot-value ,object ',slot)) bindings)))
    `(let ((,object ,instance))
       (symbol-macrolet ,(nreverse bindings) ,@forms))))

(defmacro with-accessors (specs instance &body forms)
  (let ((object (gensym)) (bindings nil))
    (dolist (spec specs)
      (destructuring-bind (variable accessor) spec
        (sxcl--variable accessor)
        (push `(,variable (,accessor ,object)) bindings)))
    `(let ((,object ,instance))
       (symbol-macrolet ,(nreverse bindings) ,@forms))))
