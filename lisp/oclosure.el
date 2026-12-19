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
Support a :predicate, one :parent and slots with :mutable and :type."
  (let ((options (cdr-safe name)) parent predicate layout defs)
    (when (consp name) (setq name (car name)))
    (unless (or (null doc) (stringp doc)) (push doc slots) (setq doc nil))
    (dolist (option options)
      (cond ((eq (car option) :predicate) (setq predicate (cadr option)))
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
        (when (assq key layout) (error "Duplicate slot: %S" key))
        (setq layout (append layout (list (list key mutable (plist-get options :type)))))))
    (when predicate
      (push `(defun ,predicate (object) (oclosure--is-a object ',name)) defs))
    (let ((i 0))
      (dolist (slot layout)
        (setq i (1+ i))
        (let ((reader (intern (format "%s--%s" name (car slot)))))
          (push `(defun ,reader (object)
                   (oclosure--get object ',name ,i ,(and (cadr slot) t))) defs)
          (when (cadr slot)
            (push `(defsetf ,reader (object) (value)
                     (list 'oclosure--set object '',name ,i value)) defs)))))
    `(progn
       (eval-and-compile
         (put ',name 'oclosure-layout ',(cons parent layout))
         (put ',name 'oclosure-documentation ,doc))
       ,@(nreverse defs)
       ',name)))

(defun oclosure--set (object type index value)
  (unless (oclosure--is-a object type)
    (signal 'wrong-type-argument (list type object)))
  (setcar (aref (sxcl--closure-properties object) index) value))

(defun oclosure--emit (form scope)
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
    (let ((fn (lexical--lambda (nth 2 form) (nthcdr 3 form) scope nil nil
                               (cons 'vector (cons (list 'quote type) (nreverse fields))))))
      (dolist (slot slots)
        (when (and (not (cadr slot)) (cdr (cadr (assq (car slot) scope))))
          (error "Assignment to read-only slot: %S" (car slot))))
      (list 'let (nreverse bindings) fn))))

;;;###autoload
(defmacro oclosure-lambda (type-and-slots args &rest body)
  "Make a typed lexical function with public ARGS and private captures."
  (cons 'oclosure--function (cons type-and-slots (cons args body))))

(lexical-register-emitter 'oclosure--function 'oclosure--emit)
(provide 'oclosure)
;;; oclosure.el ends here
