;;;; classes.lisp --- Class layout and native instance storage
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Precedence and lazy updates adapt Miser src/clos/classes.lisp
;;;; and src/clos/metaobjects.lisp to SXEmacs records.
;;;; See MISER-LICENSE.

(defpackage :symacs-mop
  (:nicknames :mop :sxcl-mop)
  (:use :cl)
  (:import-from :cl
   :add-method :allocate-instance :class-name :compute-applicable-methods
   :ensure-generic-function :make-instance :method-qualifiers :remove-method
   :built-in-class :class :function :generic-function :method :method-combination
   :standard-class :standard-generic-function :standard-method :standard-object :t)
  (:export
   :add-method :allocate-instance :class-name :compute-applicable-methods
   :ensure-generic-function :make-instance :method-qualifiers :remove-method
   :built-in-class :class :function :generic-function :method :method-combination
   :standard-class :standard-generic-function :standard-method :standard-object :t
   :classp :ensure-finalized :subclassp :metaobject :specializer :eql-specializer :forward-referenced-class
   :funcallable-standard-class :funcallable-standard-object
   :slot-definition :direct-slot-definition :effective-slot-definition
   :standard-slot-definition :standard-direct-slot-definition
   :standard-effective-slot-definition :standard-accessor-method
   :standard-reader-method :standard-writer-method
   :class-direct-superclasses :class-direct-subclasses :class-precedence-list
   :class-direct-slots :class-slots :class-direct-default-initargs
   :class-default-initargs :class-finalized-p :class-prototype
   :ensure-class :ensure-class-using-class :validate-superclass :finalize-inheritance
   :compute-class-precedence-list :compute-slots :compute-effective-slot-definition
   :compute-default-initargs :direct-slot-definition-class :effective-slot-definition-class
   :slot-definition-name :slot-definition-allocation :slot-definition-type
   :slot-definition-initargs :slot-definition-initform :slot-definition-initfunction
   :slot-definition-readers :slot-definition-writers :slot-definition-location
   :slot-value-using-class :slot-boundp-using-class :slot-makunbound-using-class
   :standard-instance-access :funcallable-standard-instance-access
   :set-funcallable-instance-function
   :generic-function-name :generic-function-methods :generic-function-lambda-list
   :generic-function-argument-precedence-order :generic-function-method-class
   :generic-function-method-combination :generic-function-declarations
   :ensure-generic-function-using-class :compute-discriminating-function
   :compute-applicable-methods-using-classes :compute-effective-method
   :find-method-combination :make-method-lambda :extract-lambda-list
   :extract-specializer-names :method-function :method-generic-function
   :method-lambda-list :method-specializers :accessor-method-slot-definition
   :reader-method-class :writer-method-class :intern-eql-specializer
   :eql-specializer-object :specializer-direct-methods :specializer-direct-generic-functions
   :add-direct-method :remove-direct-method :add-direct-subclass :remove-direct-subclass
   :add-dependent :remove-dependent :map-dependents :update-dependent))

(defvar sxcl--mop-ready nil)
(defvar sxcl--installing-class nil)
(defvar sxcl--accessor-owner nil)
(defvar sxcl--unbound-slot (gensym))
(defvar sxcl--class-names (make-hash-table :test 'eq :weakness 'key))
(defvar sxcl--generic-names (make-hash-table :test 'eq :weakness 'key))

(defun find-class (name &optional (errorp t) (environment nil supplied))
  (declare (ignore environment))
  (when (and supplied elisp:sxcl--compile-classes)
    (let ((local (gethash name elisp:sxcl--compile-classes)))
      (when local (return-from find-class local))))
  (when elisp:sxcl--build-watch (sxcl--note-class-use name))
  (let ((binding (elisp:get name 'sxcl-class-binding)))
    (or (unless (eq binding :unbound) (or binding (elisp:get name 'sxcl-class)))
        (when errorp (error "Unknown class %S" name)))))

(defun (setf find-class) (class name &optional errorp environment)
  "Bind a name without changing the class name, storage or methods."
  (declare (ignore errorp environment))
  (unless (symbolp name) (error 'type-error :datum name :expected-type 'symbol))
  (sxcl--check-definition name)
  (unless (or (null class) (sxcl--class-symbol class))
    (error 'type-error :datum class :expected-type '(or null class)))
  (when (and (elisp:get name 'sxcl-builtin) (not (eq class (elisp:get name 'sxcl-class))))
    (error "Cannot replace the binding of a built-in class: %S" name))
  (when (and class (elisp:get name 'sxcl-type-expander))
    (error "Already a defined type: %S" name))
  (when elisp:sxcl--generation-files (sxcl--touch-clos :name name))
  (put name 'sxcl-class-binding
       (unless (eq class (elisp:get name 'sxcl-class)) (or class :unbound)))
  class)

(defun sxcl--class-key (class)
  (or (sxcl--class-symbol class) (error "Expected a class")))

;; Establish the metaclass cycle before the ordinary superclass graph.
;; The three kernel metaclasses have no user slots.  Their instances
;; share an empty layout until a custom metaclass supplies its own.
(defvar sxcl--empty-class-layout (vector nil nil nil))
(dolist (name '(standard-class built-in-class structure-class))
  (unless (find-class name nil)
    (put name 'sxcl-class
         (sxcl--allocate-class name (find-class 'standard-class nil)
                               (list sxcl--empty-class-layout)))))

;; Check the proposed parent list against every affected class before
;; changing the graph. Each row imposes its local left-to-right order.
(defun sxcl--precedence (name changed parents)
  (let ((todo (list name)) (pending nil) (recent nil) (orders nil))
    (while todo
      (let ((base (pop todo)))
        (unless (memq base pending)
          (let ((supers (if (eq base changed) parents (elisp:get base 'sxcl-parents))))
            (push base pending)
            (push (cons base supers) orders)
            (setq todo (append supers todo))))))
    (while pending
      (let ((choices nil) (blocked nil))
        (dolist (order orders) (setq blocked (append (cdr order) blocked)))
        (dolist (base pending) (unless (memq base blocked) (push base choices)))
        (unless choices (error "Inconsistent superclass order for %S" name))
        (let ((next (block choose
                      (dolist (child recent)
                        (dolist (p (if (eq child changed) parents (elisp:get child 'sxcl-parents)))
                          (when (memq p choices) (return-from choose p))))
                      (car choices))))
          (push next recent)
          (setq pending (delq next pending)
                orders (mapcar (lambda (row) (if (eq (car row) next) (cdr row) row))
                               orders)))))
    (nreverse recent)))

(defun sxcl--descendants (name)
  (let ((pending (list name)) (seen nil))
    (while pending
      (let ((item (pop pending)))
        (unless (memq item seen)
          (push item seen)
          (setq pending (append (elisp:get item 'sxcl-children) pending)))))
    (nreverse seen)))

(defun sxcl--compute-slots (order changed slots)
  ;; Direct slots start with (name initarg-names initializer-thunk shared-cell).
  ;; Optional trailing fields retain declared type and documentation. A missing
  ;; initializer can be inherited. An explicit nil initializer is a thunk.
  (let ((result nil))
    (dolist (base order)
      (dolist (spec (if (eq base changed) slots (elisp:get base 'sxcl-slots)))
        (let ((prior (assq (car spec) result)))
          (if prior
              (progn
                (setf (nth 1 prior) (append (cadr prior) (cadr spec)))
                (unless (nth 2 prior)
                  (setf (nth 2 prior) (nth 2 spec))
                  (when (nthcdr 6 prior) (setf (nth 6 prior) (nth 6 spec)))))
            (push (copy-sequence spec) result)))))
    (nreverse result)))

;; A layout is [effective-slot-specs successor]. The class only holds the
;; newest layout. Older versions live as long as an instance needs them.
(defun sxcl--same-storage-p (specs old)
  ;; Replacing a shared cell changes the layout even if the name survives.
  (and (equal (mapcar #'car specs) (mapcar #'car old))
       (dolist (spec specs t)
         (unless (eq (nth 3 spec) (nth 3 (car old))) (return nil))
         (pop old))))

(defun sxcl--publish-layout (name specs force)
  ;; All instances of this layout accept the same slot initargs. Method
  ;; keys depend on the operation and the actual arguments at dispatch.
  (let ((old (elisp:get name 'sxcl-layout)) (keys nil))
    (dolist (spec specs) (setq keys (append (cadr spec) keys)))
    (when elisp:sxcl--generation-files
      (sxcl--touch-clos :name name)
      (when old (sxcl--touch-clos :layout old)))
    (if (and old (not force)
             (sxcl--same-storage-p specs (aref old 0)))
        (progn (setf (aref old 0) specs) (setf (aref old 2) keys))
      (let ((new (vector specs nil keys)))
        (when old (setf (aref old 1) new))
        (put name 'sxcl-layout new)))
    (put name 'sxcl-effective-slots nil)))

(defun sxcl--new-storage (name)
  (when (elisp:get name 'sxcl-incomplete)
    (error "Class %S is waiting for superclass %S" name (elisp:get name 'sxcl-incomplete)))
  (let ((layout (elisp:get name 'sxcl-layout)))
    (cons layout
          (mapcar (lambda (spec)
                    (or (nth 3 spec) (cons (car spec) sxcl--unbound-slot)))
                  (aref layout 0)))))

(defun sxcl--class-object (name old meta options parents)
  (let ((metaclass (find-class meta)))
    (cond ((or (memq meta '(standard-class structure-class built-in-class))
               ;; Generic functions need their metaclass before MAKE-INSTANCE
               ;; itself can be defined as a generic function.
               (and (eq meta 'mop:funcallable-standard-class) (not sxcl--mop-ready)))
           (when options (elisp:sxcl--program-error "Unsupported class options %S" options))
           (or old (sxcl--allocate-class name metaclass (list sxcl--empty-class-layout))))
          (t
           ;; Pass custom DEFCLASS options as unevaluated lists.  The
           ;; normal protocol dispatches on the actual metaclass object.
           (let ((args (list* :name name :direct-superclasses
                              (mapcar #'find-class parents) options)))
             (if (not old)
                 (apply #'make-instance metaclass args)
               (let* ((storage (sxcl--current-storage old))
                      (saved (mapcar (lambda (cell) (cons cell (cdr cell))) (cdr storage)))
                      (done nil))
                 (unwind-protect
                     (progn
                       (apply #'reinitialize-instance old args)
                       (setq done t)
                       old)
                   (unless done
                     (dolist (pair saved) (setcdr (car pair) (cdr pair))))))))))))

(defun sxcl--public-class-name (class)
  (values (gethash class sxcl--class-names (sxcl--class-key class))))

(defun sxcl--instance-family (order)
  ;; A slot layout cannot add or remove a native dispatch payload.
  (cond ((memq 'standard-generic-function order)
         (when (memq 'standard-method order)
           (error "A generic function cannot also be a method"))
         'standard-generic-function)
        ((memq 'standard-method order) 'standard-method)))

(defun sxcl--install-class (name parents slots builtin &optional structure metaclass options)
  (sxcl--check-definition name)
  (when (and (not structure) (elisp:get name 'sxcl-structure))
    (error "Cannot redefine structure %S as a class" name))
  ;; Resolve superclass aliases once. Later rebinding an alias must
  ;; not silently change the precedence order of an existing class.
  (setq parents (mapcar (lambda (parent)
                          (let ((class (find-class parent nil)))
                            (if class (sxcl--class-key class) (sxcl--variable parent))))
                        parents))
  (let* ((old (elisp:get name 'sxcl-class)) (plans nil) (class nil) (pending nil)
         (meta (cond (structure 'structure-class)
                     ((and builtin (eq name 'structure-object)) 'structure-class)
                     ((and builtin (memq name '(mop:funcallable-standard-object generic-function
                                                standard-generic-function)))
                      'mop:funcallable-standard-class)
                     ((and builtin (not (memq name '(standard-object class standard-class
                                                     structure-class built-in-class method mop:metaobject mop:specializer
                                                     standard-method mop:funcallable-standard-class))))
                      'built-in-class)
                     (metaclass metaclass)
                     ((elisp:get name 'sxcl-forward) 'standard-class)
                     (old (sxcl--class-key (sxcl--instance-class old)))
                     (t 'standard-class))))
    (when (and old (not (elisp:get name 'sxcl-forward))
               (not (eq (sxcl--instance-class old) (find-class meta))))
      (error "Cannot change the metaclass of %S" name))
    (unless (or builtin structure (eq meta 'standard-class)
                (memq 'standard-class (elisp:get meta 'sxcl-cpl)))
      (error "Expected a subclass of standard-class, got %S" meta))
    (when (elisp:get name 'sxcl-type-expander) (error "Already a defined type: %S" name))
    (when (and (not builtin) (elisp:get name 'sxcl-builtin))
      (error "Cannot redefine built-in class %S" name))
    (dolist (parent parents)
      (when (memq parent (cdr (memq parent parents)))
        (error "Duplicate superclass %S" parent))
      (unless (find-class parent nil)
        (when (or (elisp:get parent 'sxcl-type-expander)
                  (elisp:get parent 'sxcl-class)
                  (not (eq meta 'standard-class)))
          (error "Not a standard superclass: %S" parent))
        (push parent pending))
      ;; Structures share native storage but have their own class hierarchy.
      (unless (or builtin (memq parent '(standard-object standard-class standard-generic-function standard-method mop:metaobject mop:specializer))
                  (memq parent '(mop:funcallable-standard-class mop:funcallable-standard-object))
                  (and structure (or (eq parent 'structure-object) (elisp:get parent 'sxcl-structure)))
                  (not (or (elisp:get parent 'sxcl-builtin) (elisp:get parent 'sxcl-structure))))
        (error "Expected a standard superclass, got %S" parent)))
    ;; Effective specs copy the outer list, retaining the defining class's
    ;; binding cell. A new declaration on a subclass shadows that cell.
    (dolist (spec slots)
      (when (eq (nth 3 spec) :class)
        (let ((old-cell (nth 3 (assq (car spec) (elisp:get name 'sxcl-slots)))))
          (setf (nth 3 spec) (or old-cell (cons (car spec) sxcl--unbound-slot))))))
    (dolist (child (sxcl--descendants name))
      (let* ((order (sxcl--precedence child name parents))
             (missing (find-if (lambda (base)
                                 (and (not (eq base name))
                                      (or (memq base pending) (elisp:get base 'sxcl-forward))))
                               order)))
        (let ((family (sxcl--instance-family order)))
          (when (and (elisp:get child 'sxcl-layout)
                     (not (eq family (sxcl--instance-family (elisp:get child 'sxcl-cpl)))))
            (error "Incompatible native representation for %S" child)))
        ;; Never replace a working layout by one missing a superclass.
        (when (and missing (elisp:get child 'sxcl-layout))
          (error "Unresolved superclass %S for existing class %S" missing child))
        (let ((effective (sxcl--compute-slots order name slots)))
          (push (list child order effective missing) plans))))
    ;; Initialize new shared slots once, after validating the hierarchy
    ;; and before publishing any layout. Preserve even an unbound old cell.
    (dolist (spec slots)
      ;; Allocation is direct, but the initializer can come from the
      ;; first superclass which supplies one in the new precedence list.
      (let ((cell (nth 3 spec))
            (init (nth 2 (assq (car spec) (third (assq name plans))))))
        (when (and cell init (not (nth 3 (assq (car spec) (elisp:get name 'sxcl-slots)))))
          (setcdr cell (funcall init)))))
    (let ((undo (when (and sxcl--mop-ready (not (or builtin structure)))
                  (elisp:sxcl--class-graph-snapshot name parents plans)))
          (done nil))
      (unwind-protect
          (progn
            (setq class (sxcl--publish-class name old meta options parents pending
                                             slots plans builtin structure))
            (setq done t))
        (unless done (mapc #'elisp:sxcl--undo-generation undo))))
    (when (and old sxcl--mop-ready) (sxcl--notify-dependents class :direct-superclasses parents))
    (when elisp:sxcl--generation-files (sxcl--watch-clos :class name class))
    class))

(defun sxcl--publish-class (name old meta options parents pending slots plans builtin structure)
  (let ((class nil))
    (let ((sxcl--installing-class t))
      (setq class (sxcl--class-object name (unless (elisp:get name 'sxcl-forward) old)
                                       meta options parents)))
    (when (and old (elisp:get name 'sxcl-forward))
      ;; Resolve the placeholder in place. Existing direct superclass
      ;; references and methods must still denote this same class object.
      (when elisp:sxcl--generation-files (sxcl--touch-clos :instance old))
      (sxcl--swap-instance-state old class)
      (setq class old))
    (unless (and (eq (sxcl--class-symbol class) name)
                 (eq (sxcl--instance-class class) (find-class meta)))
      (error "Metaclass did not allocate a class named %S" name))
    (when (and sxcl--mop-ready (not (or builtin structure)))
      (dolist (parent parents)
        (let ((super (elisp:get parent 'sxcl-class)))
          (when (and super (not (mop:validate-superclass class super)))
            (error "Invalid superclass ~S for ~S" parent name)))))
    (when elisp:sxcl--generation-files
      (sxcl--touch-clos :name name)
      (dolist (parent (append parents (elisp:get name 'sxcl-parents)))
        (sxcl--touch-clos :name parent))
      (sxcl--index-definition (if structure :structure :class) (sxcl--build-label name)))
    ;; A forward reference gets a stable class object. Its first real
    ;; DEFCLASS reuses that object and publishes all waiting layouts.
    (dolist (parent pending)
      (put parent 'sxcl-class
           (sxcl--allocate-class parent (find-class (if sxcl--mop-ready 'mop:forward-referenced-class 'standard-class))
                                 (list sxcl--empty-class-layout)))
      (put parent 'sxcl-forward t)
      (put parent 'sxcl-incomplete parent))
    (put name 'sxcl-forward nil)
    (put name 'sxcl-class class)
    (dolist (parent (elisp:get name 'sxcl-parents))
      (unless (memq parent parents)
        (if sxcl--mop-ready
            (mop:remove-direct-subclass (elisp:get parent 'sxcl-class) class)
          (put parent 'sxcl-children (delq name (elisp:get parent 'sxcl-children))))))
    (dolist (parent parents)
      (unless (memq parent (elisp:get name 'sxcl-parents))
        (if sxcl--mop-ready
            (mop:add-direct-subclass (elisp:get parent 'sxcl-class) class)
          (put parent 'sxcl-children (cons name (elisp:get parent 'sxcl-children))))))
    (put name 'sxcl-parents parents)
    (put name 'sxcl-builtin builtin)
    (put name 'sxcl-slots slots)
    (put name 'sxcl-direct-slots nil)
    (dolist (plan (reverse plans))
      (let ((child (car plan)) (order (cadr plan)))
        (when elisp:sxcl--generation-files (sxcl--touch-clos :name child))
        (put child 'sxcl-incomplete (fourth plan))
        (unless (fourth plan)
          (when (and sxcl--mop-ready (not (or structure builtin)))
            (let ((computed (mapcar #'sxcl--class-key
                                    (mop:compute-class-precedence-list (elisp:get child 'sxcl-class)))))
              (unless (equal computed order)
                (unless (and (eq child (car computed)) (= (length order) (length computed))
                             (subsetp order computed))
                  (error "Invalid computed precedence list for ~S" child))
                (setq order computed)
                (setf (nth 2 plan) (sxcl--compute-slots order name slots)))))
          (sxcl--publish-layout child (nth 2 plan) (not (equal order (elisp:get child 'sxcl-cpl)))))
        (put child 'sxcl-cpl order)))
    (put name 'sxcl-class-binding nil)
    (when (and sxcl--mop-ready (not (or builtin structure)))
      (dolist (plan (reverse plans))
        (unless (fourth plan)
          (mop:finalize-inheritance (elisp:get (first plan) 'sxcl-class)))))
    class))

(defun sxcl--invalidate-instances (class)
  (let ((name (if (symbolp class) (sxcl--class-key (find-class class)) (sxcl--class-key class))))
    (when (elisp:get name 'sxcl-builtin) (error "Cannot invalidate built-in class %S" name))
    (dolist (child (sxcl--descendants name))
      (sxcl--publish-layout child (aref (elisp:get child 'sxcl-layout) 0) t)))
  class)

(dolist (entry '((t) (standard-object t) (mop:metaobject standard-object)
                 (mop:specializer mop:metaobject) (class mop:specializer)
                 (structure-object t) (structure-class class)
                 (standard-class class) (built-in-class class) (number t) (complex number) (real number) (rational real)
                 (integer rational) (ratio rational) (float real) (single-float float) (double-float float) (character t)
                 (sequence t) (list sequence) (cons list) (symbol t) (null symbol list)
                 (array t) (vector array sequence) (string vector) (bit-vector vector)
                 (function t) (mop:funcallable-standard-class standard-class)
                 (mop:funcallable-standard-object standard-object function)
                 (generic-function mop:metaobject mop:funcallable-standard-object)
                 (standard-generic-function generic-function)
                 (method mop:metaobject) (standard-method method) (restart t) (random-state t) (package t) (hash-table t) (elisp:record t) (buffer t) (marker t) (extent t)))
  (sxcl--install-class (car entry) (cdr entry) nil t))

(defun class-of (object)
  (or (sxcl--instance-class object)
      (find-class
       (cond ((null object) 'null)
             ((integerp object) 'integer)
             ((floatp object) (if (elisp:sxcl--single-float-p object) 'single-float 'double-float))
             ((characterp object) 'character)
             ((elisp:stringp object) 'string)
             ((and (elisp:vectorp object) (packagep object)) 'package)
             ((random-state-p object) 'random-state)
             ((sxcl--array-header object) (sxcl--array-class object))
             ((elisp:bit-vector-p object) 'bit-vector)
             ;; A GNU record tag may name a completely unrelated CL class.
             ((sxcl--complex-p object) 'complex)
             ((elisp:recordp object) 'elisp:record)
             ((eq (elisp:type-of object) 'bigq) 'ratio)
             ((and (elisp:vectorp object) (= (elisp:length object) 6)
                   (eq (aref object 5) sxcl--restart-tag)) 'restart)
             ((and (not (symbolp object)) (functionp object)) 'function)
             ((consp object) 'cons)
             ((elisp:vectorp object) 'vector)
             ((find-class (elisp:type-of object) nil) (elisp:type-of object))
             (t t)))))

(defun sxcl-type-of (object)
  (cond ((eq object t) 'boolean)
        ((keywordp object) 'keyword)
        ((integerp object)
         (cond ((minusp object) (if (< object elisp:most-negative-fixnum) 'bignum 'fixnum))
               ((<= object 1) 'bit)
               ((<= object elisp:most-positive-fixnum) (list 'integer 0 elisp:most-positive-fixnum))
               (t (list 'integer (1+ elisp:most-positive-fixnum) '*))))
        ((floatp object) (if (elisp:sxcl--single-float-p object) 'single-float 'double-float))
        ((characterp object) (if (standard-char-p object) 'standard-char 'character))
        ((and (arrayp object) (sxcl--simple-array-p object))
         (list 'simple-array (array-element-type object) (array-dimensions object)))
        ((compiled-function-p object) 'compiled-function)
        ((sxcl--instance-class object)
         (let* ((class (class-of object)) (name (sxcl--public-class-name class)))
           (if (and name (eq class (find-class name nil))) name class)))
        ;; BIGZ, BIGQ and SUBR describe host storage. CL callers need
        ;; a type specifier accepted by TYPEP, including for native functions.
        (t (sxcl--class-key (class-of object)))))

(defun sxcl--class-typep (object type)
  (let ((name (sxcl--class-key (if (symbolp type) (find-class type) type))))
    (if (memq name (elisp:get (sxcl--class-key (class-of object)) 'sxcl-cpl)) t nil)))

(defvar sxcl--updating-instances nil)

(defun sxcl--migrate (object old next)
  ;; Fresh binding cells share the values. A failing hook can assign a
  ;; retained slot without corrupting the previous version of the object.
  (let ((bindings nil) (added nil) (removed nil) (properties nil) (done nil))
    (dolist (spec (aref next 0))
      (let* ((key (car spec)) (prior (assq key (cdr old))))
        (unless (or prior (nth 3 spec)) (push key added))
        (push (or (nth 3 spec)
                  (cons key (if prior (cdr prior) sxcl--unbound-slot)))
              bindings)))
    (dolist (pair (cdr old))
      (unless (or (nth 3 (assq (car pair) (aref (car old) 0)))
                  (and (assq (car pair) bindings)
                       (not (nth 3 (assq (car pair) (aref next 0))))))
        (push (car pair) removed)
        (unless (eq (cdr pair) sxcl--unbound-slot)
          (setq properties (cons (car pair) (cons (cdr pair) properties))))))
    (let ((sxcl--updating-instances (cons object sxcl--updating-instances)))
      (declare (special sxcl--updating-instances))
      (unwind-protect
          (progn
            (when elisp:sxcl--generation-files (sxcl--touch-clos :instance object))
            (sxcl--set-instance-storage object (cons next (nreverse bindings)))
            (update-instance-for-redefined-class
             object (nreverse added) (nreverse removed) properties)
            (setq done t))
        (unless done (sxcl--set-instance-storage object old))))))

(defun sxcl--current-storage (object)
  ;; A hook can inspect this object and can cause another object to update.
  ;; Finish each pending transition in turn, including a slot removed and
  ;; added back between two accesses.
  (let ((storage (sxcl--instance-storage object)))
    (when (and storage (not (memq object sxcl--updating-instances)))
      (while (aref (car storage) 1)
        (sxcl--migrate object storage (aref (car storage) 1))
        (setq storage (sxcl--instance-storage object))))
    storage))

(defun sxcl--instance-slots (object)
  (aref (car (sxcl--current-storage object)) 0))

(defun sxcl--slot (object name)
  (assq name (cdr (sxcl--current-storage object))))

(defun sxcl--protocol-slot (object name)
  ;; Ordinary storage uses the native cell path. A user metaclass may
  ;; specialize the slot protocol or supply its own effective slots.
  (when sxcl--mop-ready
    (let ((class (sxcl--instance-class object)))
      (when (and class (not (memq (sxcl--class-symbol (sxcl--instance-class class))
                                  '(standard-class structure-class built-in-class))))
        (find name (mop:class-slots class) :key #'mop:slot-definition-name :test #'eq)))))

(defun slot-exists-p (object name)
  (if (or (sxcl--slot object name) (sxcl--protocol-slot object name)) t nil))

(defun slot-boundp (object name)
  (let ((slot (sxcl--protocol-slot object name)))
    (when slot (return-from slot-boundp (mop:slot-boundp-using-class (class-of object) object slot))))
  (let ((binding (sxcl--slot object name)))
    (if binding
        (not (eq (cdr binding) sxcl--unbound-slot))
      (if (slot-missing (class-of object) object name 'slot-boundp) t nil))))

(defun slot-makunbound (object name)
  (let ((slot (sxcl--protocol-slot object name)))
    (when slot (return-from slot-makunbound (mop:slot-makunbound-using-class (class-of object) object slot))))
  (let ((binding (sxcl--slot object name)))
    (if binding
        (progn
          (when elisp:sxcl--generation-files (sxcl--touch-clos :slot binding))
          (setcdr binding sxcl--unbound-slot))
      (slot-missing (class-of object) object name 'slot-makunbound)))
  object)

(defun slot-value (object name)
  (let ((slot (sxcl--protocol-slot object name)))
    (when slot (return-from slot-value (mop:slot-value-using-class (class-of object) object slot))))
  (let ((binding (sxcl--slot object name)))
    (cond ((not binding)
           (values (slot-missing (class-of object) object name 'slot-value)))
          ((eq (cdr binding) sxcl--unbound-slot)
           (values (slot-unbound (class-of object) object name)))
          (t (cdr binding)))))

(defun (setf slot-value) (value object name)
  (let ((slot (sxcl--protocol-slot object name)))
    (when slot
      (setf (mop:slot-value-using-class (class-of object) object slot) value)
      (return-from slot-value value)))
  (let ((binding (sxcl--slot object name)))
    (if binding
        (progn
          (when elisp:sxcl--generation-files (sxcl--touch-clos :slot binding))
          (setcdr binding value))
      (slot-missing (class-of object) object name 'setf value)))
  value)

(defun sxcl--fill-slots (object names args)
  ;; Allocation and migration both produce cells in effective slot order.
  ;; An initform can run arbitrary Lisp, including changing the class.
  ;; Switch back to named access if it invalidates this walk.
  (let* ((storage (sxcl--current-storage object))
         (cells (cdr storage)))
    (dolist (spec (aref (car storage) 0))
      (let* ((slot (car spec)) (cell (unless (sxcl--protocol-slot object slot) (car cells))) (keys (cadr spec))
             (init (nth 2 spec)) (tail (and keys args)))
        (pop cells)
        (while (and tail (not (memq (car tail) keys))) (setq tail (cddr tail)))
        (when (or tail (and init (or (eq names t) (memq slot names))
                            (if cell (eq (cdr cell) sxcl--unbound-slot)
                              (not (slot-boundp object slot)))))
          (let ((value (if tail (cadr tail) (funcall init))))
            (when (and cell (not tail)
                       (or (aref (car storage) 1)
                           (not (eq storage (sxcl--instance-storage object)))))
              (setq cells nil cell nil))
            (if cell
                (progn
                  (when elisp:sxcl--generation-files (sxcl--touch-clos :slot cell))
                  (setcdr cell value))
              (setf (slot-value object slot) value))))))
    object))

(defun sxcl--default-initargs (name args)
  ;; MAKE-INSTANCE already checked the argument shape. Build the index
  ;; only if there is a default to shadow. A supplied NIL counts.
  (let ((seen nil) (extra nil) (class (elisp:get name 'sxcl-class)))
    (flet ((supply (key init)
             (unless seen (setq seen (sxcl--keywords args nil t)))
             (unless (assq key seen)
               (push (list key) seen)
               (push key extra)
               (push (funcall init) extra))))
      (if (and sxcl--mop-ready class
               (not (eq (sxcl--instance-class class) (find-class 'standard-class))))
          (dolist (entry (mop:class-default-initargs class))
            (supply (first entry) (third entry)))
        (dolist (base (elisp:get name 'sxcl-cpl))
          (dolist (entry (elisp:get base 'sxcl-default-initargs))
            (supply (car entry) (cdr entry))))))
    (if extra (append args (nreverse extra)) args)))

(defun sxcl--blank-instance (class &optional args)
  (let ((name (sxcl--class-key class)))
    (when (and (elisp:get name 'sxcl-builtin)
               (not (memq 'standard-class (elisp:get name 'sxcl-cpl))))
      (error "Cannot instantiate built-in class %S" name))
    (when (sxcl--instance-family (elisp:get name 'sxcl-cpl))
      (error "A dispatcher or method function is required for %S" name))
    (if (memq 'standard-class (elisp:get name 'sxcl-cpl))
        (sxcl--allocate-class (sxcl--variable (getf args :name))
                              class (sxcl--new-storage name))
      (sxcl--allocate-instance class (sxcl--new-storage name)))))

(defun sxcl--new-local-slots (previous current)
  (let ((added nil))
    (dolist (spec (sxcl--instance-slots current) (nreverse added))
      (unless (or (nth 3 spec) (slot-exists-p previous (car spec)))
        (push (car spec) added)))))

(defun sxcl--change-class (object class args)
  ;; First complete lazy redefinitions, then prepare the next layout off
  ;; to the side. Exchange both fields at once so all references see the
  ;; new class when the update method runs, including self-references.
  (when (sxcl--class-symbol object)
    (error "Cannot change a class object's metaclass"))
  (when (memq object sxcl--updating-instances)
    (error "Recursive class change during an instance update"))
  (let* ((old (sxcl--current-storage object))
         (key (sxcl--class-key class))
         (family (sxcl--instance-family (elisp:get key 'sxcl-cpl)))
         (prior (sxcl--class-key (class-of object)))
         (other
          (cond ((not (eq family (sxcl--instance-family (elisp:get prior 'sxcl-cpl))))
                 (error "Cannot change native representation from %S to %S" prior key))
                ((eq family 'standard-generic-function)
                 (sxcl--initialize-generic (lambda (&rest args) (apply object args))
                                           class (sxcl--new-storage key)))
                ((eq family 'standard-method)
                 (sxcl--make-method class (sxcl--new-storage key)
                                    (copy-seq (sxcl--method-data object))))
                (t (allocate-instance class))))
         (target (sxcl--instance-storage other)))
    (unless (and old target (not (eq object other)) (eq (class-of other) class))
      (error "Invalid instance for class change"))
    (dolist (spec (aref (car target) 0))
      (let ((prior (assq (car spec) (cdr old))))
        (when (and prior (not (nth 3 spec)))
          (setcdr (assq (car spec) (cdr target)) (cdr prior)))))
    (let ((done nil)
          (sxcl--updating-instances (cons object (cons other sxcl--updating-instances))))
      (declare (special sxcl--updating-instances))
      (when elisp:sxcl--generation-files (sxcl--touch-clos :instance object))
      (sxcl--swap-instance-state object other)
      (unwind-protect
          (progn
            (apply #'update-instance-for-different-class other object args)
            (setq done t))
        (unless done (sxcl--swap-instance-state object other))))
    object))
