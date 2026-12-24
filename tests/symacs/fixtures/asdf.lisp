;;;; asdf.lisp --- Load local declarative systems into the running editor
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :asdf
  (:use :cl)
  (:export :*central-registry* :load-asd :load-system :system :find-system
           :component-name :component-pathname :component-version :system-description :system-depends-on
           :operation :load-op :test-op :program-op :operate :perform :test-system
           :primary-system-name
           :system-source-file :system-source-directory :system-relative-pathname))

(defpackage :asdf-user (:use :cl :asdf :uiop))

(defvar asdf:*central-registry* nil
  "Directories containing trusted NAME.asd files, in lookup order.")
(defvar sxcl--asd-files (make-hash-table :test 'equal))
(defvar sxcl--asd-live (make-hash-table :test 'equal))
(defvar sxcl-asd-cache-directory nil
  "Optional directory for local system bytecode. Defaults to the XDG cache.")

(defclass asdf:system ()
  ((name :reader asdf:component-name :initarg :name)
   (file :reader sxcl--asd-source :initarg :file)
   (definition :accessor sxcl--asd-form :initarg :definition)))

(defvar sxcl--asd-systems (make-hash-table :test 'equal))

(defun sxcl--system-name (designator)
  (if (typep designator 'asdf:system) (asdf:component-name designator)
    (sxcl--asd-system-name designator)))

(defun asdf:primary-system-name (system)
  (let ((name (sxcl--system-name system)))
    (subseq name 0 (position #\/ name))))

(defun asdf:load-asd (file)
  "Register all systems in FILE without loading components. Return the first name."
  (let* ((path (elisp:file-truename (elisp:expand-file-name (namestring file))))
         (entries (sxcl--asd-definitions path)))
    (dolist (entry entries) (puthash (car entry) path sxcl--asd-files))
    (caar entries)))

(defun sxcl--asd-locate (name)
  (let* ((primary (asdf:primary-system-name name)) (file (concat primary ".asd")))
    (or (gethash name sxcl--asd-files) (gethash primary sxcl--asd-files)
        (dolist (base asdf:*central-registry*)
          (let ((path (elisp:expand-file-name file (namestring base))))
            (when (elisp:file-regular-p path) (return (elisp:file-truename path))))))))

(defun asdf:find-system (system &optional (errorp t))
  "Resolve a local system, including a secondary name in its primary's file."
  (if (typep system 'asdf:system) system
    (let* ((name (sxcl--system-name system)) (path (sxcl--asd-locate name))
           (form (and path (sxcl--asd-definition path name))))
      (cond (form
             (let ((prior (gethash name sxcl--asd-systems)))
               (if (and prior (equal (sxcl--asd-source prior) path))
                   (progn (setf (sxcl--asd-form prior) form) prior)
                 (puthash name (make-instance 'asdf:system :name name :file path :definition form)
                          sxcl--asd-systems))))
            (errorp (error "No system %s in the local ASDF registry" name))))))

(defun asdf:system-source-file (system)
  (pathname (sxcl--asd-source (asdf:find-system system))))

(defun asdf:system-source-directory (system)
  (pathname (directory-namestring (asdf:system-source-file system))))

(defmethod asdf:component-pathname ((system asdf:system))
  (let ((options (cddr (sxcl--asd-form system)))
        (base (asdf:system-source-directory system)))
    (if (getf options :pathname)
        (uiop:ensure-directory-pathname
         (sxcl--asd-path (namestring base) nil options nil))
      base)))

(defun asdf:system-relative-pathname (system path)
  (uiop:subpathname (asdf:system-source-directory system) path))

(defun asdf:system-description (system)
  (getf (cddr (sxcl--asd-form (asdf:find-system system))) :description))

(defun asdf:system-depends-on (system)
  (mapcar #'car (sxcl--asd-requirements (cddr (sxcl--asd-form (asdf:find-system system))))))

(defun asdf:component-version (system)
  (let ((object (asdf:find-system system)))
    (sxcl--asd-version (sxcl--asd-source object) (sxcl--asd-form object))))

(defun sxcl--asd-plan (name)
  (let ((seen (make-hash-table :test 'equal)) (definitions nil))
    (labels ((visit (id)
               (case (gethash id seen)
                 (:visiting (error "Circular system dependency at %s" id))
                 (:done nil)
                 (otherwise
                  (puthash id :visiting seen)
                  (let* ((obj (asdf:find-system id)) (form (sxcl--asd-form obj)))
                    (mapc #'visit (sxcl--asd-dependencies (cddr form)))
                    (push (cons (sxcl--asd-source obj) form) definitions)
                    (puthash id :done seen))))))
      (visit name))
    (nreverse definitions)))

(defun sxcl--asd-cache ()
  (let ((base (elisp:getenv "XDG_CACHE_HOME")))
    (elisp:expand-file-name
     (or sxcl-asd-cache-directory
         (elisp:expand-file-name "sxcl/systems"
                                 (if (and base (elisp:file-name-absolute-p base))
                                     base "~/.cache"))))))

(defun sxcl--asd-load (name force)
  (let* ((definitions (sxcl--asd-plan name))
         (cache (sxcl--asd-cache)) (compiler (sxcl--compiler-key))
         (outputs (make-hash-table :test 'equal)) (keys (make-hash-table :test 'equal))
         (metadata (make-hash-table :test 'equal))
         (groups nil) (changed nil) (resident nil) (pending nil))
    (multiple-value-bind (order members versions) (sxcl--asd-expand definitions)
      (dolist (entry definitions)
        (let* ((form (cdr entry)) (id (sxcl--asd-system-name (second form)))
               (dir (elisp:expand-file-name (sxcl--asd-id id) cache))
               (files (remove-if-not (lambda (unit) (member (car unit) (gethash (sxcl--asd-id id) members)
                                                             :test #'equal)) order))
               (deps (sxcl--asd-dependencies (cddr form)))
               (description (list (car entry) (sxcl--file-key (car entry)) (gethash id versions)))
               (signature (sxcl--input-key
                           (list compiler description files
                                 (mapcar (lambda (unit) (sxcl--file-key (second unit))) files)
                                 (mapcar (lambda (dep) (gethash dep keys)) deps))))
               (old (gethash dir sxcl--asd-live)))
          (puthash dir description metadata)
          (puthash id signature keys)
          (if (and (not force) old (equal signature (car old)))
              (setq resident (append (cdr old) resident))
            (progn
              (dolist (unit files) (puthash (car unit) dir outputs))
              (push (cons dir files) groups)
              (push (cons dir signature) pending)))))
      (when groups
        (let ((active (remove-if-not (lambda (unit) (gethash (car unit) outputs)) order)))
          (setq changed (sxcl--build-graph active outputs (nreverse groups) force resident metadata)))
        ;; A failed load rolls back definitions. Only a committed generation
        ;; may satisfy future requests for this system or its dependencies.
        (dolist (item pending)
          (puthash (car item) (cons (cdr item) (sxcl--system-records (car item))) sxcl--asd-live)))
      changed)))

(defun asdf:load-system (system &key force)
  "Load a local declarative system and its dependencies. FORCE rebuilds the graph."
  (let ((*package* (find-package :cl-user)))
    (let ((name (sxcl--system-name system)))
      (unless (equal name "uiop") (sxcl--asd-load name force)))
    t))

;; Treat operations as ordinary generic functions on the same classes
;; that extension code can specialize. Discovery never evaluates :PERFORM.
(defclass asdf:operation () ())
(defclass asdf:load-op (asdf:operation) ())
(defclass asdf:test-op (asdf:operation) ())
(defclass asdf:program-op (asdf:operation) ())
(defgeneric asdf:perform (operation component))

(defmethod asdf:perform ((op asdf:load-op) (system asdf:system))
  (asdf:load-system system))

(defmethod asdf:perform ((op asdf:test-op) (system asdf:system))
  (let ((args (cddr (sxcl--asd-form system)))
        (*package* (find-package :asdf-user))
        (*load-pathname* (asdf:system-source-file system)))
    (let ((*load-truename* *load-pathname*))
      (loop while args do
        (let ((key (pop args)) (spec (pop args)))
          (when (eq key :perform)
            (unless (and (sxcl--asd-test-op-p spec) (= (length (second spec)) 2)
                         (every #'symbolp (second spec)))
              (error "Invalid TEST-OP action ~S" spec))
            ;; Resolve symbols only after all components have installed
            ;; their packages. Pass the live operation and system objects.
            (funcall (eval (sxcl--resolve-form (cons 'lambda (cdr spec)))) op system)))))))

(defun sxcl--test-plan (system)
  ;; Resolve and check the complete dependency graph before running a
  ;; single test. Each invocation gets a fresh visit table.
  (let ((state (make-hash-table :test 'equal)) (order nil))
    (labels ((visit (object)
               (let ((name (asdf:component-name object)))
                 (case (gethash name state)
                   (:active (error "Circular TEST-OP dependency at ~A" name))
                   (:done nil)
                   (otherwise
                    (setf (gethash name state) :active)
                    (let ((options (cddr (sxcl--asd-form object))))
                      (sxcl--asd-options :system options)
                      (loop while options do
                        (let ((key (pop options)) (clauses (pop options)))
                          (when (eq key :in-order-to)
                            (dolist (entry clauses)
                              (dolist (edge (cdr entry))
                                (unless (and (sxcl--asd-test-op-p edge) (cdr edge))
                                  (error "Unsupported TEST-OP dependency ~S" edge))
                                (dolist (id (cdr edge)) (visit (asdf:find-system id)))))))))
                    (setf (gethash name state) :done)
                    (push object order))))))
      (visit system))
    (nreverse order)))

(defun asdf:operate (operation system &key force)
  (let* ((op (if (symbolp operation) (make-instance operation) operation))
         (object (asdf:find-system system)))
    (check-type op asdf:operation)
    (cond ((typep op 'asdf:test-op)
           (let ((plan (sxcl--test-plan object)))
             (asdf:load-system object :force force)
             (dolist (item plan)
               (unless (eq item object) (asdf:load-system item))
               (asdf:perform op item))))
          ((typep op 'asdf:load-op)
           (when force (asdf:load-system object :force t))
           (asdf:perform op object))
          (t (asdf:perform op object)))
    op))

(defun asdf:test-system (system &key force)
  (asdf:operate 'asdf:test-op system :force force)
  t)

(defun sxcl--call-with-asd (file fn)
  (let* ((name (asdf:load-asd file))
         (asdf:*central-registry* (cons (asdf:system-source-directory name)
                                        asdf:*central-registry*))
         (*package* (find-package :cl-user)))
    (funcall fn name)))

(defun sxcl-build-asd (file directory &rest registry)
  "Build a standalone system in DIRECTORY using additional REGISTRY directories."
  (let ((asdf:*central-registry* (append registry asdf:*central-registry*)))
    (sxcl--call-with-asd
     file (lambda (name)
            (sxcl-build-system (sxcl--asd-expand (sxcl--asd-plan name))
                               (namestring directory))))))

(defun sxcl-load-asd (file &optional read-eval)
  "Load a trusted local system. With a prefix enable #. in component source."
  (interactive #E"fLoad trusted system definition: \nP")
  (let ((*read-eval* (or read-eval *read-eval*)))
    (sxcl--call-with-asd
     file (lambda (name)
            ;; A warning opens the byte compiler's temporary display buffer.
            ;; Keep its log available without splitting the user's window.
            (save-window-excursion (asdf:load-system name))
            (message "Loaded %s" name)
            name))))
