;;;; conditions.lisp --- Conditions shared with the editor debugger
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar *print-escape* t)
(defvar *print-readably* nil)
(defgeneric print-object (object stream))

(defclass condition () ())

(defun sxcl--install-report (name method)
  ;; Remove only the method the previous DEFINE-CONDITION installed.
  ;; A subsequently defined independent method belongs to its author.
  (let ((old (elisp:get name 'sxcl-condition-report)))
    (when old (sxcl--detach-method 'print-object old))
    (put name 'sxcl-condition-report method))
  name)

(defmacro define-condition (name parents slots &rest options)
  (let ((class-options nil) (report nil) (object (gensym)) (out (gensym)))
    (dolist (option options)
      (case (car option)
        (:default-initargs (push option class-options))
        (:documentation (unless (stringp (cadr option)) (error "Expected documentation")))
        (:report
         (unless (and (null report) (= (length option) 2))
           (error "Expected one condition report"))
         (setq report
               `(defmethod print-object ((,object ,name) ,out)
                  (if *print-escape*
                      (call-next-method)
                    ,(if (stringp (cadr option))
                         `(write-string ,(cadr option) ,out)
                       `(funcall (function ,(cadr option)) ,object ,out)))
                  ,object)))
        (otherwise (error "Unknown condition option: %S" option))))
    `(progn
       (dolist (parent ',parents)
         (unless (memq 'condition (elisp:get parent 'sxcl-cpl))
           (error "Expected a condition superclass: %S" parent)))
       (defclass ,name ,(or parents '(condition)) ,slots ,@(nreverse class-options))
       (sxcl--install-report ',name ,report))))

(define-condition serious-condition (condition) ())
(define-condition error (serious-condition) ())
(define-condition warning (condition) ())
(define-condition simple-condition (condition)
  ((control :initarg :format-control :reader simple-condition-format-control)
   (arguments :initarg :format-arguments :initform nil
              :reader simple-condition-format-arguments)))
(define-condition simple-error (simple-condition error) ())
(define-condition simple-warning (simple-condition warning) ())
(define-condition type-error (error)
  ((datum :initarg :datum :reader type-error-datum)
   (expected :initarg :expected-type :reader type-error-expected-type)))
(define-condition simple-type-error (simple-condition type-error) ())
(define-condition cell-error (error)
  ((name :initarg :name :reader cell-error-name)))
(define-condition unbound-variable (cell-error) ())
(define-condition undefined-function (cell-error) ())
(define-condition unbound-slot (cell-error)
  ((instance :initarg :instance :reader unbound-slot-instance)))
(define-condition print-not-readable (error)
  ((object :initarg :object :reader print-not-readable-object)))
(define-condition program-error (error) ())
(define-condition sxcl-argument-error (program-error simple-condition) ())
(define-condition control-error (error) ())
(define-condition style-warning (warning) ())
(define-condition sxcl-undefined-function-warning (style-warning simple-condition)
  ((location :initarg :location :initform nil :reader sxcl--warning-location)))
(define-condition stream-error (error)
  ((stream :initarg :stream :reader stream-error-stream)))
(define-condition end-of-file (stream-error) ())
(define-condition parse-error (error) ())
(define-condition reader-error (parse-error stream-error)
  ((message :initarg :message :initform "Invalid reader syntax" :reader sxcl--reader-message))
  (:report (lambda (c out) (write-string (sxcl--reader-message c) out))))
(define-condition arithmetic-error (error)
  ((operation :initarg :operation :reader arithmetic-error-operation)
   (operands :initarg :operands :reader arithmetic-error-operands)))
(define-condition division-by-zero (arithmetic-error) ())
(define-condition floating-point-inexact (arithmetic-error) ())
(define-condition floating-point-invalid-operation (arithmetic-error) ())
(define-condition floating-point-overflow (arithmetic-error) ())
(define-condition floating-point-underflow (arithmetic-error) ())
(define-condition storage-condition (serious-condition) ())

(defvar sxcl--condition-intersections (make-hash-table :test 'equal))

(defun sxcl--condition-intersection (parents)
  ;; Give intersections of condition classes an ordinary CLOS layout.
  ;; Drop redundant superclasses before computing class precedence.
  (when (and parents (every (lambda (p) (and (symbolp p) (find-class p nil)
                                               (subtypep p 'condition))) parents))
    (let ((bases (remove-if (lambda (p)
                              (some (lambda (q) (and (not (eq p q)) (subtypep q p))) parents))
                            (remove-duplicates parents))))
      (or (gethash bases sxcl--condition-intersections)
          (let ((key (gensym "CONDITION-")))
            (sxcl--install-class key bases nil nil)
            (setf (gethash bases sxcl--condition-intersections) key))))))

(defun make-condition (type &rest arguments)
  ;; Compound designators can denote more than one condition class.
  ;; Choose an instantiable member, preferring the order of the operands.
  (when (and (consp type) (member (car type) '(or and)))
    (let ((candidate
            (find-if (lambda (name)
                       (and (symbolp name) (find-class name nil)
                            (subtypep name 'condition) (subtypep name type)))
                     (append (cdr type) '(simple-type-error simple-error simple-warning)))))
      (when (and (not candidate) (eq (car type) 'and))
        (setq candidate (sxcl--condition-intersection (cdr type))))
      (when candidate (setq type candidate))))
  (let ((class (if (symbolp type) (find-class type nil) type)))
    (unless (and (sxcl--class-symbol class)
                 (memq 'condition (elisp:get (sxcl--class-key class) 'sxcl-cpl)))
      (sxcl--raise 'type-error (list :datum type :expected-type 'condition)))
    (apply #'make-instance class arguments)))

(defun sxcl--coerce-condition (datum arguments default)
  (let ((sxcl--condition-building t))
    (declare (special sxcl--condition-building))
    (cond ((or (stringp datum) (functionp datum))
           (make-condition default :format-control datum :format-arguments arguments))
          ((symbolp datum) (apply #'make-condition datum arguments))
          ((typep datum 'condition)
           (when arguments
             (sxcl--raise 'type-error (list :datum arguments :expected-type 'null)))
           datum)
          (t (sxcl--raise 'type-error (list :datum datum :expected-type
                                           '(or string function symbol condition)))))))

(defun sxcl--native-message (class native)
  ;; A diagnostic is data. Its text can contain arbitrary FORMAT directives.
  (make-condition class :format-control "~A"
                  :format-arguments (list (error-message-string native))))

(defun sxcl--native-condition (native)
  (let ((sxcl--condition-building t))
    (declare (special sxcl--condition-building))
    (case (car native)
      (wrong-type-argument
       (make-condition 'type-error :datum (caddr native)
                       :expected-type (list 'satisfies (cadr native))))
      (invalid-function
       (let ((fn (cadr native)))
         (if (elisp:subrp fn)
             (make-condition 'undefined-function :name (elisp:intern (elisp:subr-name fn)))
           (sxcl--native-message 'simple-error native))))
      (relation-error
       (let ((bad (member-if-not #'realp (cdr native))))
         (if bad (make-condition 'type-error :datum (car bad) :expected-type 'real)
           (sxcl--native-message 'simple-error native))))
      (no-catch (make-condition 'control-error))
      (malformed-property-list
       (make-condition 'type-error :datum (cadr native) :expected-type '(satisfies elisp:proper-list-p)))
      (malformed-list
       (make-condition 'type-error :datum (cadr native) :expected-type '(satisfies elisp:proper-list-p)))
      (wrong-number-of-arguments
       (sxcl--native-message 'sxcl-argument-error native))
      (void-variable (make-condition 'unbound-variable :name (cadr native)))
      (void-function (make-condition 'undefined-function :name (cadr native)))
      (otherwise (sxcl--native-message 'simple-error native)))))

(defun sxcl--simple-report (text arguments)
  ;; The bootstrap compiler still uses Elisp percent escapes.
  (cond ((and (stringp text) (not (string-match "~" text)))
         (if arguments (apply #'elisp:format text arguments) text))
        (t (apply #'format nil text arguments))))

(defun sxcl--default-report (object)
  (let ((name (sxcl--class-key (class-of object))))
    (cond ((typep object 'end-of-file) "End of file")
          ((typep object 'division-by-zero) "Division by zero")
          ((and (typep object 'simple-condition) (slot-boundp object 'control))
           (sxcl--simple-report (simple-condition-format-control object)
                                (simple-condition-format-arguments object)))
          ((and (typep object 'type-error) (slot-boundp object 'datum)
                (slot-boundp object 'expected))
           (elisp:format "Expected %S, got %S" (type-error-expected-type object)
                         (type-error-datum object)))
          ((and (typep object 'cell-error) (slot-boundp object 'name))
           (elisp:format "%s: %S" name (cell-error-name object)))
          (t (elisp:symbol-name name)))))

(defun sxcl--condition-message (object)
  (cond ((not (typep object 'condition)) (error-message-string object))
        ((fboundp 'sxcl--printed-string) (princ-to-string object))
        (t (sxcl--default-report object))))

(defvar *break-on-signals* nil)

(defun sxcl--break-on-signal (condition)
  (when *break-on-signals*
    (let ((type *break-on-signals*) (*break-on-signals* nil))
      (when (typep condition type)
        (sxcl--pause-condition condition)))))

(defun signal (datum &rest arguments)
  (let ((condition (sxcl--coerce-condition datum arguments 'simple-condition))
        (clusters *sxcl-handler-clusters*))
    (when *break-on-signals* (sxcl--break-on-signal condition))
    (while clusters
      (sxcl--run-cluster clusters condition nil)
      (pop clusters)))
  nil)

(defun sxcl--raise (datum arguments)
  ;; The native handler sees the very same data tail. Elisp still gets
  ;; an ordinary printable (error MESSAGE), even across a nested error.
  (let* ((condition (sxcl--coerce-condition datum arguments 'simple-error))
         (data (list (sxcl--error-description condition)))
         (*sxcl-signalled-error* (cons data condition)))
    (when *break-on-signals* (sxcl--break-on-signal condition))
    (when (and *debugger-hook* (null *sxcl-handler-clusters*))
      (sxcl--call-debugger-hook condition))
    (elisp:signal 'elisp:error data)))

(defmacro ignore-errors (&body forms)
  `(handler-case (progn ,@forms) (error (condition) (values nil condition))))

(defmacro check-type (place type &optional description)
  (let ((value (gensym)) (new (gensym)) (again (gensym)))
    ;; A replacement is itself the next value to test. Re-reading the
    ;; place here would repeat side effects a third time.
    `(let ((,value ,place))
       (tagbody
         ,again
         (unless (typep ,value ',type)
           (setq ,value
             (restart-case
                 (error 'simple-type-error :datum ,value :expected-type ',type
                        :format-control "Expected ~A, got ~S"
                        :format-arguments (list ,(or description `',type) ,value))
               (store-value (,new)
                 :report "Store a new value and check again"
                 :interactive sxcl--replacement-arguments
                 (setf ,place ,new) ,new)))
           (go ,again))))))

(defun sxcl--correctable-case (place clauses typep)
  (let ((key (gensym)) (new (gensym)) (again (gensym)) (done (gensym)))
    (let ((retry `(progn
                    (setq ,key
                          (restart-case
                              (error 'type-error :datum ,key
                                     :expected-type ',(sxcl--case-expected clauses typep))
                            (store-value (,new)
                              :report "Store a new value and retry dispatch"
                              :interactive sxcl--replacement-arguments
                              (setf ,place ,new) ,new)))
                    (go ,again))))
      `(let ((,key ,place))
         (block ,done
           (tagbody
             ,again
             (return-from ,done
               ,(if typep (sxcl--typecase-form key clauses t retry)
                  (sxcl--case-form key clauses t retry)))))))))

(defmacro ctypecase (place &body clauses)
  (sxcl--correctable-case place clauses t))

(defmacro ccase (place &body clauses)
  (sxcl--correctable-case place clauses nil))
