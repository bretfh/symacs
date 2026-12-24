;;;; structures.lisp --- CL structures on native instances, lists and vectors
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Slot inheritance and positional constructor expansion adapted from
;;;; Miser src/kernel/defstruct.lisp at bd780c8. See MISER-LICENSE.

;; A :type definition describes offsets into an ordinary sequence. It
;; creates no class, even when :named adds a recognizable tag. Layouts
;; are (kind element-type length tags slot-positions). Inherited slots and
;; tags keep their offsets when a child adds padding or another name.
(defun sxcl--sequence-layout (name type parent slots named offset)
  (let* ((kind (if (consp type) (car type) type))
         (element (if (consp type) (cadr type) t))
         (base (elisp:get parent 'sxcl-sequence-layout))
         (next (+ offset (if base (third base) 0)))
         (tags (fourth base))
         (positions (fifth base)))
    (unless (and (or (member type '(list vector))
                     (and (eq kind 'vector) (= (length type) 2)))
                 (or (eq parent 'structure-object)
                     (and base (eq kind (first base)) (equal element (second base))))
                 (or (not named) (typep name element)))
      (error "Invalid structure layout for %S" name))
    (when named (push (cons name next) tags) (incf next))
    (dolist (slot slots)
      (unless (assq (car slot) positions)
        (push (cons (car slot) next) positions)
        (incf next)))
    (list kind element next tags positions)))

(defun sxcl--sequence-structure-p (object name)
  (destructuring-bind (kind element size tags positions)
      (elisp:get name 'sxcl-sequence-layout)
    (declare (ignore positions))
    (and (if (eq kind 'list)
             ;; Only the prefix belonging to this structure is needed.
             (loop with tail = object repeat size
                   always (and (consp tail) (progn (setq tail (cdr tail)) t)))
           (and (vectorp object) (>= (length object) size)
                (equal (array-element-type object) (upgraded-array-element-type element))))
         (loop for (tag . pos) in tags always (eq tag (elt object pos))))))

(defun sxcl--check-sequence-structure (object name)
  (unless (sxcl--sequence-structure-p object name)
    (error 'type-error :datum object :expected-type (car (elisp:get name 'sxcl-sequence-layout))))
  object)

(defun sxcl--sequence-slot (value type)
  (unless (or (eq type t) (typep value type))
    (error 'type-error :datum value :expected-type type))
  value)

(defun sxcl--construct-sequence-structure (layout specs index)
  (destructuring-bind (kind element size tags positions) layout
    (let ((object (if (eq kind 'list) (make-list size)
                    (make-array size :element-type element))))
      (dolist (tag tags) (setf (elt object (cdr tag)) (car tag)))
      (dolist (spec specs)
        (let* ((entry (assq (car (cadr spec)) index))
               (value (if entry (cdr entry) (funcall (third spec)))))
          (setf (elt object (cdr (assq (car spec) positions)))
                (sxcl--sequence-slot value (fifth spec)))))
      object)))

(defun sxcl--install-structure (name parent specs read-only accessors keyword doc layout)
  (sxcl--check-definition name)
  ;; Keep existing objects valid across an evaluation of the same source.
  (let ((old (elisp:get name 'sxcl-sequence-layout)))
    (when (and (or old (find-class name nil))
               (not (and (equal old layout)
                         (or old (elisp:get name 'sxcl-structure))
                         (eq parent (car (elisp:get name 'sxcl-parents)))
                         (equal (mapcar #'car specs) (mapcar #'car (elisp:get name 'sxcl-slots)))
                         (equal read-only (elisp:get name 'sxcl-read-only)))))
      (error "Incompatible structure definition %S" name)))
  (if layout
      (progn
        (when elisp:sxcl--generation-files
          (sxcl--touch-clos :name name)
          (sxcl--index-definition :structure (sxcl--build-label name))
          (sxcl--watch-clos :class name layout))
        (put name 'sxcl-sequence-layout layout)
        (put name 'sxcl-parents (list parent))
        (put name 'sxcl-slots specs))
    (progn
      (sxcl--install-class name (list parent) specs nil t)
      (put name 'sxcl-structure t)
      (put name 'sxcl-keyword-constructor keyword)
      (sxcl--remember-definition (find-class name) nil)))
  (put name 'sxcl-read-only read-only)
  (put name 'sxcl-structure-accessors accessors)
  (put name 'sxcl-type-doc doc)
  name)

(defun sxcl--construct-structure (name args)
  (let* ((specs (elisp:get name 'sxcl-slots))
         (index (sxcl--keywords args (mapcar (lambda (spec) (car (cadr spec))) specs) nil))
         (layout (elisp:get name 'sxcl-sequence-layout)))
    (if layout (sxcl--construct-sequence-structure layout specs index)
      (sxcl--fill-slots (sxcl--blank-instance (find-class name)) t args))))

(defun sxcl--check-structure (object name)
  (unless (typep object name)
    (error 'type-error :datum object :expected-type name))
  object)

(defun copy-structure (object)
  (sxcl--check-structure object 'structure-object)
  (let ((copy (sxcl--blank-instance (class-of object))))
    ;; Copy cells, sharing slot values. Never run an initializer twice.
    (dolist (slot (sxcl--instance-slots object))
      (setf (slot-value copy (car slot)) (slot-value object (car slot))))
    copy))

(defun sxcl--structure-symbol (name)
  ;; Structure and slot names need not be legal variable names.
  (unless (symbolp name) (error 'type-error :datum name :expected-type 'symbol))
  name)

(defun sxcl--structure-name (prefix suffix)
  (values (intern (concat prefix suffix) *package*)))

(defun sxcl--slot-by-name (key specs)
  ;; An override or parameter may be in a different package.
  (find-if (lambda (spec) (string= (symbol-name key) (symbol-name (car spec)))) specs))

(defun sxcl--structure-default (name key)
  (funcall (nth 2 (assq key (elisp:get name 'sxcl-slots)))))

(defun sxcl--structure-slots (parent overrides slots)
  ;; Keep inherited slot identity and the parent's lexical initializer.
  ;; Return (key form read-only type) rows in construction order.
  (let ((fixed (elisp:get parent 'sxcl-read-only)) (result nil) (replaced nil))
    (dolist (spec (elisp:get parent 'sxcl-slots))
      (let ((key (car spec)))
        (push (list key `(sxcl--structure-default ',parent ',key)
                    (not (null (memq key fixed))) (nth 4 spec)) result)))
    (dolist (item (append overrides slots))
      (let* ((slot (if (consp item) item (list item)))
             (key (sxcl--structure-symbol (car slot)))
             (prior (sxcl--slot-by-name key result))
             (options (sxcl--keywords (cddr slot) '(:read-only :type) nil))
             (declared (assq :type options))
             (readonly (assq :read-only options)))
        (cond (overrides
               (pop overrides)
               (when (or (null prior) (memq prior replaced))
                 (error "Unknown or repeated included slot %S" key))
               (push prior replaced)
               (when (and (nth 2 prior) readonly (not (cdr readonly)))
                 (error "Included slot %S must remain read-only" key))
               (setf (nth 1 prior) (cadr slot))
               (when declared (setf (nth 3 prior) (cdr declared)))
               (when (cdr readonly) (setf (nth 2 prior) t)))
              (prior (error "Duplicate structure slot %S" key))
              (t (push (list key (cadr slot) (cdr readonly)
                             (if declared (cdr declared) t)) result)))))
    (nreverse result)))

(defun sxcl--boa-definition (constructor name params slots)
  ;; Leave arity, keyword aliases and supplied-p bindings to the ordinary
  ;; lambda-list compiler. Only fill defaults omitted from the lambda list.
  (let ((section nil) (arguments nil) (bindings nil) (keys nil))
    (dolist (param params)
      (if (memq param '(&optional &rest &key &allow-other-keys &aux))
          (setq section param)
        (let* ((spec (if (consp param) param (list param)))
               (var (if (consp (car spec)) (cadr (car spec)) (car spec)))
               (slot (sxcl--slot-by-name var slots)))
          (when slot
            (push (cons (car slot) var) bindings)
            (when (and (memq section '(&optional &key)) (null (cdr spec)))
              (setq param (list (car spec)
                                `(sxcl--structure-default ',name ',(car slot))))))
          (when (cddr spec)
            (let ((supplied (sxcl--slot-by-name (nth 2 spec) slots)))
              (when supplied (push (cons (car supplied) (nth 2 spec)) bindings))))))
      (push param arguments))
    (dolist (binding bindings)
      (push (cdr binding) keys)
      (push (intern (symbol-name (car binding)) :keyword) keys))
    `(defun ,constructor ,(nreverse arguments)
       (sxcl--construct-structure ',name (list ,@keys)))))

(defun sxcl--inherited-accessor (parent key accessor)
  (dolist (base (or (elisp:get parent 'sxcl-cpl) (list parent)))
    (when (eq accessor (cdr (assq key (elisp:get base 'sxcl-structure-accessors))))
      (return t))))

(defmacro defstruct (description &rest slots)
  (let* ((head (if (consp description) description (list description)))
         (name (sxcl--structure-symbol (car head))) (base (symbol-name name))
         (prefix (concat base "-"))
         (copier (sxcl--structure-name "COPY-" base))
         (predicate (sxcl--structure-name base "-P"))
         (doc (when (stringp (car slots)) (pop slots)))
         (parent 'structure-object) (overrides nil) (constructors nil) (keyword nil)
         (storage nil) (layout nil) (named nil) (offset 0) (printer nil)
         (seen nil) (specs nil) (read-only nil) (accessors nil) (definitions nil)
         (args (gensym)) (object (gensym)) (value (gensym)))
    (dolist (option (cdr head))
      (when (symbolp option) (setq option (list option)))
      (unless (and (consp option)
                   (or (cdr option) (memq (car option) '(:named :conc-name :copier :predicate :constructor)))
                   (or (not (eq (car option) :named)) (null (cdr option)))
                   (or (eq (car option) :constructor) (not (memq (car option) seen)))
                   (or (eq (car option) :include)
                       (and (eq (car option) :constructor) (= (length option) 3))
                       (<= (length option) 2)))
        (error "Unsupported or repeated DEFSTRUCT option %S" option))
      (push (car option) seen)
      (let ((arg (cadr option)))
        (case (car option)
          (:include
           (unless (and (or (elisp:get arg 'sxcl-structure) (elisp:get arg 'sxcl-sequence-layout))
                        (not (eq name arg)))
             (error "Cannot include %S in %S" arg name))
           (when elisp:sxcl--build-watch (sxcl--note-class-use arg))
           (setq parent arg overrides (cddr option)))
          (:conc-name (setq prefix (and arg (string arg))))
          (:constructor (push (or (cdr option) (list (sxcl--structure-name "MAKE-" base))) constructors))
          (:predicate (when (cdr option) (setq predicate arg)))
          (:copier (when (cdr option) (setq copier arg)))
          (:type (unless arg (error "Invalid structure type")) (setq storage arg))
          (:named (setq named t))
          (:initial-offset
           (unless (and (integerp arg) (>= arg 0)) (error "Invalid initial offset %S" arg))
           (setq offset arg))
          ((:print-object :print-function)
           (when printer (error "Multiple structure printers for %S" name))
           (setq printer option))
          (otherwise (error "Unsupported DEFSTRUCT option %S" option)))))
    (setq slots (sxcl--structure-slots parent overrides slots))
    (cond (storage
           (when printer (error "Cannot specialize PRINT-OBJECT for a sequence structure"))
           (unless named
             (when (and (memq :predicate seen) predicate)
               (error "A sequence predicate requires :NAMED"))
             (setq predicate nil))
           (setq layout (sxcl--sequence-layout name storage parent slots named offset)))
          ((or named (memq :initial-offset seen) (elisp:get parent 'sxcl-sequence-layout))
           (error "Missing :TYPE for %S" name)))
    (when printer
      (let ((fn (cadr printer)) (stream (gensym)))
        (push `(defmethod print-object ((,object ,name) ,stream)
                 (funcall (function ,fn) ,object ,stream
                          ,@(when (eq (car printer) :print-function)
                              '((1- (length sxcl--print-path)))))
                 ,object)
              definitions)))
    (unless constructors
      (setq constructors (list (list (sxcl--structure-name "MAKE-" base)))))
    (dolist (entry constructors)
      (cond ((null (car entry))
             (when (or (cdr entry) (cdr constructors))
               (error "Invalid suppressed constructor for %S" name)))
            ((cdr entry)
             (push (sxcl--boa-definition (car entry) name (cadr entry) slots) definitions))
            (keyword (error "Duplicate keyword constructor for %S" name))
            (t (setq keyword (car entry))
               (push `(defun ,keyword (&rest ,args)
                        (sxcl--construct-structure ',name ,args)) definitions))))
    (dolist (slot slots)
      (let* ((key (car slot))
             (accessor (if prefix (sxcl--structure-name prefix (symbol-name key)) key))
             (initarg (intern (symbol-name key) :keyword)))
        (push `(list ',key '(,initarg) (lambda () ,(cadr slot)) nil ',(nth 3 slot)) specs)
        (when (nth 2 slot) (push key read-only))
        (push (cons key accessor) accessors)
        (unless (sxcl--inherited-accessor parent key accessor)
          (let* ((pos (and layout (cdr (assq key (fifth layout)))))
                 (place (if layout
                            `(elt (sxcl--check-sequence-structure ,object ',name) ,pos)
                          `(slot-value (sxcl--check-structure ,object ',name) ',key))))
            (push `(defun ,accessor (,object) ,place) definitions)
            (unless (nth 2 slot)
              (push `(defun (setf ,accessor) (,value ,object)
                       (setf ,place ,(if layout `(sxcl--sequence-slot ,value ',(fourth slot)) value)))
                    definitions))))))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (sxcl--install-structure ',name ',parent (list ,@(nreverse specs))
                                  ',read-only ',accessors ',keyword ,doc ',layout))
       ,@(when predicate
           (list `(defun ,predicate (,object)
                    (,(if layout 'sxcl--sequence-structure-p 'typep) ,object ',name))))
       ,@(when copier
           (list `(defun ,copier (,object)
                    ,(if layout `(copy-seq (sxcl--check-sequence-structure ,object ',name))
                       `(copy-structure (sxcl--check-structure ,object ',name))))))
       ,@(nreverse definitions)
       ',name)))

;; The two-stage protocol also works for structures. As in Miser
;; src/kernel/objects.lisp and hash-tables.lisp (see MISER-LICENSE),
;; quote the original objects in the initializer. The linker substitutes
;; the new identities before it runs any of these assignments.
(defgeneric make-load-form (object &optional environment))

(defmethod make-load-form (object &optional environment)
  (declare (ignore environment))
  (error "Cannot save literal instance of ~S without a MAKE-LOAD-FORM method"
         (sxcl--class-key (class-of object))))

(defmethod make-load-form ((object package) &optional environment)
  (declare (ignore environment))
  ;; Resolve the canonical name in the receiving image. Local nicknames
  ;; in the loading package must not redirect a compiled literal.
  (let ((name (package-name object)))
    (unless name (error "Cannot save a deleted package"))
    (list 'or (list 'sxcl--global-package name)
          (list 'sxcl--package-failure name "Missing package %s" name))))

(defmethod make-load-form ((object class) &optional environment)
  (declare (ignore environment))
  `(find-class ',(sxcl--class-key object)))

(defun sxcl--allocate-structure-literal (name slots)
  (let ((class (find-class name)))
    (unless (and (elisp:get name 'sxcl-structure)
                 (equal slots (mapcar #'car (elisp:get name 'sxcl-slots))))
      (error "Recompile after changing structure ~S" name))
    (sxcl--blank-instance class)))

(defun make-load-form-saving-slots (object &key (slot-names nil supplied) environment)
  "Recreate an instance without running its constructor or slot initforms."
  (declare (ignore environment))
  (unless (sxcl--instance-class object)
    (error 'type-error :datum object :expected-type '(or standard-object structure-object)))
  (let* ((specs (sxcl--instance-slots object))
         (name (sxcl--class-key (class-of object))) (stores nil))
    (when supplied
      (dolist (key slot-names)
        (unless (assq key specs) (error "No slot ~S in ~S" key name))))
    (dolist (spec specs)
      (let ((key (car spec)))
        ;; Class cells belong to the receiving image. An explicit
        ;; SLOT-NAMES can request one, but the default saves local slots.
        (when (if supplied (memq key slot-names) (not (nth 3 spec)))
          (push (if (slot-boundp object key)
                    `(setf (slot-value ',object ',key) ',(slot-value object key))
                  `(slot-makunbound ',object ',key))
                stores))))
    (values (if (elisp:get name 'sxcl-structure)
                `(sxcl--allocate-structure-literal ',name ',(mapcar #'car specs))
              `(allocate-instance (find-class ',name)))
            `(progn ,@(nreverse stores)))))

(defmethod make-load-form ((object hash-table) &optional environment)
  (declare (ignore environment))
  (let ((stores nil))
    (maphash (lambda (key value)
               (push `(setf (gethash ',key ',object) ',value) stores))
             object)
    (values `(make-hash-table :test ',(hash-table-test object)
                             :size ,(hash-table-size object)
                             :rehash-size ,(hash-table-rehash-size object)
                             :rehash-threshold ,(hash-table-rehash-threshold object))
            `(progn ,@(nreverse stores)))))

;; Named structure literals are a file format feature. Keep that
;; convenience local to the compiler. An explicit MAKE-LOAD-FORM call
;; without a user method has the same error protocol as STANDARD-OBJECT.
(defun sxcl--literal-forms (object)
  (multiple-value-bind (create initialize)
      (if (and (typep object 'structure-object)
               (equal (compute-applicable-methods #'make-load-form (list object))
                      (list (find-method #'make-load-form nil (list (find-class t))))))
          (make-load-form-saving-slots object)
        (make-load-form object nil))
    (vector create initialize)))
