;;; oclosure.el --- Typed callable objects on the editor's lexical closures
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Only declared slots are published. Mutable slots share the very same
;; cells as the body, even when accessed from another nested function.
;; The remaining captures stay in the private environment as usual.

;;;###autoload
(defun oclosure-type (object)
  "Return the declared closure type of OBJECT or nil."
  (let ((data (sxcl--closure-properties object)))
    (and data (aref data 0))))

(defun oclosure-p (object)
  "Return non-nil for a typed Elisp closure."
  (and (oclosure-type object) t))

(defun oclosure--slot-info (object name)
  (let* ((type (oclosure-type object))
         (slots (cdr (get type 'oclosure-layout)))
         (index 1))
    (while (and slots (not (eq name (caar slots))))
      (setq slots (cdr slots) index (1+ index)))
    (unless slots (error "Unknown slot %S on %S" name type))
    (list type index (cadar slots))))

(defun oclosure--slot-value (object name)
  (apply #'oclosure--get object (oclosure--slot-info object name)))

(defun oclosure--set-slot-value (object name value)
  (let ((info (oclosure--slot-info object name)))
    (unless (nth 2 info) (signal 'setting-constant (list name)))
    (oclosure--set object (car info) (cadr info) value)))

(defun oclosure--is-a (object type)
  (let ((name (oclosure-type object)))
    (while (and name (not (eq name type)))
      (setq name (car (get name 'oclosure-layout))))
    (and name t)))

(defun oclosure--get (object type index mutable)
  (unless (oclosure--is-a object type)
    (signal 'wrong-type-argument (list type object)))
  (let ((value (aref (sxcl--closure-properties object) index)))
    (if mutable (car value) value)))

;;;###autoload
(defmacro oclosure-define (name &optional doc &rest slots)
  "Declare a callable type NAME and its exposed lexical SLOTS.
Support :predicate, :copier, one :parent and slots with :mutable and :type."
  (let ((options (cdr-safe name)) parent predicate copiers layout defs)
    (when (consp name) (setq name (car name)))
    (unless (or (null doc) (stringp doc)) (push doc slots) (setq doc nil))
    (dolist (option options)
      (cond ((eq (car option) :predicate) (setq predicate (cadr option)))
            ((eq (car option) :copier) (push (cdr option) copiers))
            ((memq (car option) '(:parent :include))
             (when (or parent (cddr option)) (error "Expected one parent"))
             (setq parent (cadr option)))
            (t (error "Unsupported closure option: %S" option))))
    (when parent
      (let ((base (get parent 'oclosure-layout))
            (ancestor parent))
        (unless base (error "Unknown closure type: %S" parent))
        (while ancestor
          (when (eq name ancestor) (error "Circular closure ancestry: %S" name))
          (setq ancestor (car (get ancestor 'oclosure-layout))))
        (setq layout (copy-sequence (cdr base)))))
    (dolist (spec slots)
      (let* ((key (if (consp spec) (car spec) spec))
             (options (cdr-safe spec))
             (mutable (plist-get options :mutable)))
        (when (assq key layout) (error "Duplicate slot name: %S" key))
        (setq layout (append layout (list (list key mutable (plist-get options :type)))))))
    (dolist (copier copiers)
      (let ((args (cadr copier)) (object (make-symbol "object")))
        (dolist (arg args)
          (unless (assq arg layout) (error "Unknown slot for copier: %S" arg)))
        ;; Omitting the argument list selects the keyword copier.
        ;; An explicit empty argument list copies without any overrides.
        (if (cdr copier)
            (push `(defun ,(car copier) (,object ,@args)
                     (oclosure--copy ,object ',name ',args (list ,@args))) defs)
          (push `(defun ,(car copier) (,object &rest changes)
                   (oclosure--copy-keywords ,object ',name changes)) defs))))
    (when predicate
      (push `(defun ,predicate (object) (oclosure--is-a object ',name)) defs))
    (let ((i 0))
      (dolist (slot layout)
        (setq i (1+ i))
        (let ((reader (intern (format "%s--%s" name (car slot)))))
          (push `(defun ,reader (object)
                   ,(format "Return the %s slot of a %s closure." (car slot) name)
                   (oclosure--get object ',name ,i ,(and (cadr slot) t))) defs)
          (when (cadr slot)
            (push `(defsetf ,reader (object) (value)
                     (list 'oclosure--set object '',name ,i value)) defs)))))
    `(progn
       (eval-and-compile
         (put ',name 'oclosure-layout ',(cons parent layout))
         (put ',name 'oclosure-copiers ,(and copiers t))
         (put ',name 'oclosure-documentation ,doc))
       ,@(nreverse defs)
       ',name)))

(defun oclosure--set (object type index value)
  (unless (oclosure--is-a object type)
    (signal 'wrong-type-argument (list type object)))
  (setcar (aref (sxcl--closure-properties object) index) value))

(defun oclosure--copy-keywords (object type changes)
  (let ((slots (cdr (get type 'oclosure-layout))) keys values)
    (while changes
      (let* ((key (pop changes))
             (slot (and (keywordp key) (intern-soft (substring (symbol-name key) 1)))))
        (unless (and changes (assq slot slots)) (error "Invalid copier keyword: %S" key))
        (unless (memq slot keys)
          (push slot keys)
          (push (car changes) values))
        (setq changes (cdr changes))))
    (oclosure--copy object type keys values)))

(defun oclosure--copy (object type names values)
  "Rebind public slots and preserve the private captures of OBJECT."
  (unless (oclosure--is-a object type)
    (signal 'wrong-type-argument (list type object)))
  (let* ((actual (oclosure-type object))
         (props (sxcl--closure-properties object))
         (factory (aref props (1- (length props))))
         (changes (mapcar* #'cons names values))
         (i 0) fields)
    (dolist (slot (cdr (get actual 'oclosure-layout)))
      (setq i (1+ i))
      (let ((update (assq (car slot) changes)))
        (push (if update (cdr update) (oclosure--get object actual i (cadr slot)))
              fields)))
    (apply factory factory (nreverse fields))))

(defun oclosure--emit (form scope &optional factory)
  (let* ((type (caadr form))
         (class (get type 'oclosure-layout))
         (slots (cdr class))
         (outer scope)
         entries bindings fields)
    (unless class (error "Unknown closure type: %S" type))
    ;; Evaluate initializers in source order in the surrounding scope.
    ;; Slot order in the metadata is fixed by the type declaration.
    (dolist (field (cdadr form))
      (let ((key (car field)))
        (unless (assq key slots) (error "Unknown slot: %S" key))
        (when (assq key entries) (error "Duplicate slot: %S" key))
        (when (cddr field) (error "Invalid slot binding: %S" field))
        (push (list key (lexical--emit (cadr field) outer)) entries)))
    (setq entries (nreverse entries))
    (dolist (slot slots)
      (unless (assq (car slot) entries)
        (setq entries (append entries (list (list (car slot) nil))))))
    (dolist (field entries)
      (let* ((key (car field))
             (slot (assq key slots))
             (entry (lexical--entry key t))
             (flags (cadr entry)))
        (setcar flags 'captured)
        (when (cadr slot) (setcdr flags t))
        (push entry scope)
        (push (list (cddr entry) (list lexical--access (list flags) (cadr field))) bindings)))
    (dolist (slot slots)
      (push (cddr (assq (car slot) scope)) fields))
    (when factory (push (lexical--emit factory outer) fields))
    (let ((fn (lexical--lambda (nth 2 form) (nthcdr 3 form) scope nil nil
                               (cons 'vector (cons (list 'quote type) (nreverse fields))))))
      (dolist (slot slots)
        (when (and (not (cadr slot)) (cdr (cadr (assq (car slot) scope))))
          (error "Slot %S cannot be mutated" (car slot))))
      (list 'let (nreverse bindings) fn))))

;;;###autoload
(defmacro oclosure-lambda (type-and-slots args &rest body)
  "Make a typed lexical function with public ARGS and private captures."
  (let* ((type (car type-and-slots)) (parent type))
    (while (and parent (not (get parent 'oclosure-copiers)))
      (setq parent (car (get parent 'oclosure-layout))))
    (if (null parent)
        (cons 'oclosure--function (cons type-and-slots (cons args body)))
      ;; Compile the body once inside a function of the slot values.
      ;; The factory closes over the original lexical scope.  Its first
      ;; parameter lets copies retain that factory without a global table.
      (let ((factory (make-symbol "factory")) (self (make-symbol "self"))
            (slots (cdr (get type 'oclosure-layout))) temps init params)
        (dolist (field (cdr type-and-slots))
          (let ((temp (make-symbol "value")))
            (unless (assq (car field) slots) (error "Unknown slot: %S" field))
            (when (assq (car field) temps) (error "Duplicate slot: %S" (car field)))
            (when (cddr field)
              (error "Invalid slot binding: %S" field))
            (push (cons (car field) temp) temps)
            (push (list temp (cadr field)) init)))
        (dolist (slot slots)
          (push (list (car slot) (make-symbol "slot")) params))
        (setq params (nreverse params))
        `(let ((,factory (lambda (,self ,@(mapcar #'cadr params))
                          (oclosure--copyable ,self (,type ,@params) ,args ,@body)))
               ,@(nreverse init))
           (funcall ,factory ,factory
                    ,@(mapcar (lambda (slot) (cdr (assq (car slot) temps))) slots)))))))

(defun oclosure--emit-copyable (form scope)
  (oclosure--emit (cons 'oclosure--function (cddr form)) scope (cadr form)))

(lexical-register-emitter 'oclosure--copyable 'oclosure--emit-copyable)

(lexical-register-emitter 'oclosure--function 'oclosure--emit)
(provide 'oclosure)
;;; oclosure.el ends here
