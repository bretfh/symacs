;;; sxcl-build.el --- Live bindings and compile-time observations
;; SPDX-License-Identifier: GPL-3.0-or-later

;; A build owns definitions by output directory. Ordinary DEFVAR state,
;; buffers, packages and arbitrary top-level side effects stay live.
(defvar sxcl--installed-bindings (make-hash-table :test 'equal))
(defvar sxcl--generation-files nil)
(defvar sxcl--generation-bindings nil)
(defvar sxcl--generation-definitions nil)
(defvar sxcl--generation-watch nil)
(defvar sxcl--generation-dispatch nil)
(defvar sxcl--generation-undo nil)
(defvar sxcl--build-place nil)
(defvar sxcl--last-build-error nil)
(defconst sxcl--absent (make-symbol "unbound"))

(defun sxcl--binding-value (kind name)
  (case kind
    (:constant (if (boundp name) (symbol-value name) sxcl--absent))
    (:macro (get name 'sxcl-macro))
    (:symbol-macro (get name 'sxcl-symbol-macro))
    (:combination (get name 'sxcl-combiner))
    (:compiler-macro (get name 'sxcl-compiler-macro))
    (t (if (fboundp name) (symbol-function name) sxcl--absent))))

(defun sxcl--binding-snapshot (kind name)
  (list kind name (sxcl--binding-value kind name)
        (get name (case kind
                    (:constant 'variable-documentation)
                    (:compiler-macro 'sxcl-compiler-macro-doc)
                    (t 'sxcl-function-doc)))
        (get name (if (eq kind :constant) 'sxcl-constant 'sxcl-macro))))

(defun sxcl--restore-binding (entry)
  (let ((kind (car entry)) (name (cadr entry)) (value (nth 2 entry)))
    (case kind
      (:constant
       (if (eq value sxcl--absent) (makunbound name) (set name value))
       (put name 'variable-documentation (nth 3 entry))
       (put name 'sxcl-constant (nth 4 entry)))
      (:symbol-macro (put name 'sxcl-symbol-macro value))
      (:combination (put name 'sxcl-combiner value))
      (:compiler-macro
       (put name 'sxcl-compiler-macro value)
       (put name 'sxcl-compiler-macro-doc (nth 3 entry)))
      (t
       (unless (eq kind :macro)
         (if (eq value sxcl--absent) (fmakunbound name) (fset name value)))
       (unless (eq kind :alias)
         (put name 'sxcl-function-doc (nth 3 entry))
         (put name 'sxcl-macro (nth 4 entry))
         (when (assq name sxcl--traces) (sxcl--refresh-traces)))))))

(defun sxcl--build-label (name)
  (let ((pkg (get name 'sxcl-home)) (reader (get name 'sxcl-accessor)))
    (cond (reader (format "(setf %s)" (sxcl--build-label reader)))
          (pkg (sxcl--command-alias pkg name))
          (t (symbol-name name)))))

(defun sxcl--index-definition (kind label &optional command)
  (let* ((file (nth 1 sxcl--origin))
         (defs (gethash file sxcl--generation-definitions))
         (definition (list kind label (nth 2 sxcl--origin) command)))
    (when (and (gethash file sxcl--generation-files) (not (member definition defs)))
      (puthash file (cons definition defs) sxcl--generation-definitions))))

(defun sxcl--record-binding (kind name value)
  ;; Called immediately before installing a managed binding. Remember
  ;; both what to restore and which object we may retire next time.
  (when sxcl--generation-files
    (let* ((file (nth 1 sxcl--origin)) (owner (gethash file sxcl--generation-files)))
      (when owner
        (let* ((before (sxcl--binding-snapshot kind name))
               (provider (and sxcl--provider-files (gethash file sxcl--provider-files)))
               (label (sxcl--build-label name))
               (pos (nth 2 sxcl--origin)))
          (push before sxcl--generation-undo)
          (puthash owner (cons (list value file before) (gethash owner sxcl--generation-bindings))
                   sxcl--generation-bindings)
          (unless (eq kind :alias)
            (sxcl--index-definition kind label (and (eq kind :function) (commandp value) t)))
          (when (and provider (not (eq value sxcl--absent)) (memq kind '(:constant :function)))
            (puthash (if (eq kind :constant) name value)
                     (list nil provider (if (eq kind :constant) :constant :helper) label pos)
                     sxcl--generation-watch)))))))

(defun sxcl--retire-bindings (owner)
  (dolist (item (gethash owner sxcl--installed-bindings))
    (let* ((file (cadr item)) (before (nth 2 item))
           (kind (car before)) (name (cadr before))
           (live (sxcl--binding-value kind name)))
      ;; C-M-x may have replaced the original closure from the same
      ;; source. Keep unrelated replacements made outside the project.
      (when (or (eq (car item) live)
                (and (memq kind '(:macro :symbol-macro :compiler-macro :combination :function))
                     (not (symbolp live)) (equal file (nth 2 (sxcl-definition live)))))
        (push (sxcl--binding-snapshot kind name) sxcl--generation-undo)
        (sxcl--restore-binding before)))))

;; Keep only the first state of each object touched during a build. The
;; table dies with the transaction, even for instances migrated by user
;; update methods. Restoration must not call user code or migrate again.
(defvar sxcl--generation-seen nil)
(defvar sxcl--installed-methods nil)
(defvar sxcl--generation-methods nil)

(defun sxcl--save-origin (object)
  (when object
    (push (list :origin object (gethash object sxcl--definitions)) sxcl--generation-undo)))

(defun sxcl--touch-clos (kind object)
  (unless (gethash object sxcl--generation-seen)
    (puthash object t sxcl--generation-seen)
    (when (eq kind :name)
      (sxcl--save-origin (get object 'sxcl-class))
      (sxcl--save-origin (get object 'sxcl-generic)))
    (push
     (list kind object
           (case kind
             (:name
              (mapcar (lambda (key)
                        (let ((value (get object key)))
                          (cons key (if (memq key '(sxcl-children sxcl-methods))
                                        (copy-sequence value) value))))
                      '(sxcl-class sxcl-class-binding sxcl-type-expander sxcl-forward sxcl-incomplete sxcl-parents sxcl-children sxcl-cpl sxcl-builtin
                        sxcl-slots sxcl-default-initargs sxcl-layout sxcl-accessors
                        sxcl-condition-report sxcl-structure sxcl-read-only
                        sxcl-structure-accessors sxcl-sequence-layout sxcl-keyword-constructor sxcl-type-doc
                        sxcl-generic sxcl-generic-class sxcl-method-shape sxcl-methods sxcl-inline-methods
                        sxcl-precedence sxcl-combination sxcl-combiner sxcl-effective
                        sxcl-dispatch-cache sxcl-generic-keys sxcl-function-doc)))
             (:layout (copy-sequence object))
             (:method (aref object 5))
             (:slot (cdr object))
             (:instance (cons (sxcl--instance-class object) (sxcl--instance-storage object)))))
     sxcl--generation-undo)))

(defun sxcl--undo-generation (entry)
  (let ((object (cadr entry)) (old (nth 2 entry)))
    (case (car entry)
      (:name
       (let ((generic (get object 'sxcl-generic)))
         (dolist (property old) (put object (car property) (cdr property)))
         (when (and generic (not (eq generic (get object 'sxcl-generic))))
           (remhash generic sxcl--generic-names))))
      (:origin (if old (puthash object old sxcl--definitions)
                 (remhash object sxcl--definitions)))
      (:layout (dotimes (i (length old)) (aset object i (aref old i))))
      (:method (aset object 5 old))
      (:slot (setcdr object old))
      (:instance (sxcl--swap-instance-state object (sxcl--allocate-instance (car old) (cdr old))))
      (t (sxcl--restore-binding entry)))))

(defun sxcl--watch-clos (kind name object)
  ;; An expander can start selecting a more specific method without
  ;; changing any of the methods it called during the preceding build.
  ;; Watch the generic itself and group its providers by printable name
  ;; so a cached client can compare them in a fresh process.
  (let ((provider (and sxcl--provider-files
                       (gethash (nth 1 sxcl--origin) sxcl--provider-files))))
    (when provider
      (let* ((label (sxcl--build-label name))
             (use (list provider kind label (nth 2 sxcl--origin))))
        (if (eq kind :class)
            (puthash object (cons nil use) sxcl--generation-watch)
          (let ((providers (gethash label sxcl--generation-dispatch)))
            (unless (assoc provider providers)
              (puthash label (cons use providers) sxcl--generation-dispatch)))
          (puthash object (list nil nil :dispatch label) sxcl--generation-watch))))))

(defun sxcl--note-class-use (name)
  (dolist (base (or (get name 'sxcl-cpl) (list name)))
    (let ((entry (gethash (or (get base 'sxcl-class) (get base 'sxcl-sequence-layout))
                          sxcl--build-watch)))
      (when entry (setcar entry t)))))

(defun sxcl--dispatch-providers (label)
  (mapcar 'car (gethash label sxcl--generation-dispatch)))

;; Newest first. Remember the exact method displaced by a definition,
;; including one supplied by an editor extension outside this project.
(defun sxcl--record-method (name method displaced)
  (let ((owner (gethash (nth 1 sxcl--origin) sxcl--generation-files)))
    (when owner
      (sxcl--watch-clos :method name (get name 'sxcl-generic))
      (push (list owner name method displaced) sxcl--generation-methods)
      (sxcl--index-definition
       :method
       (format "%s %s (%s)" (sxcl--build-label name)
               (if (aref method 0) (mapconcat 'prin1-to-string (aref method 0) " ") ":primary")
               (mapconcat (lambda (spec)
                            (if (consp spec)
                                (let ((print-length 3) (print-level 2))
                                  (format "%S" spec))
                              (sxcl--build-label spec)))
                          (aref method 1) " "))))))

(defun sxcl--replace-project-method (name method prior)
  ;; C-M-x in the owning file replaces the installed method. An override
  ;; from another file or the scratch buffer remains independent.
  (let ((file (nth 1 sxcl--origin)))
    (when (and file (equal file (nth 2 (sxcl-definition prior))))
      (catch 'updated
        (dolist (entry sxcl--installed-methods)
          (when (and (eq name (cadr entry)) (eq prior (nth 2 entry)))
            (setcar (nthcdr 2 entry) method)
            (throw 'updated t)))))))

(defun sxcl--retire-methods (directories)
  ;; If a surviving project shadows a retiring method, splice that method
  ;; out of the chain instead of resurrecting it when the survivor reloads.
  (let ((retired (make-hash-table :test 'eq)))
    (dolist (entry sxcl--installed-methods)
      (when (member (car entry) directories)
        (puthash (nth 2 entry) (nth 3 entry) retired)))
    (dolist (entry sxcl--installed-methods)
      (let ((name (cadr entry)) (method (nth 2 entry)) (prior (nth 3 entry)))
        (while (and prior (not (eq (gethash prior retired sxcl--absent) sxcl--absent)))
          (setq prior (gethash prior retired)))
        (if (member (car entry) directories)
            (when (eq (aref method 5) name)
              (sxcl--detach-method name method)
              (when (and prior (not (aref prior 5))) (sxcl--attach-method name prior)))
          (push (list (car entry) name method prior) sxcl--generation-methods))))
    (setq sxcl--generation-methods (nreverse sxcl--generation-methods))))

(defun sxcl--call-with-generation (files directories thunk)
  ;; Retire all old definitions before the first compiler runs. A
  ;; removed macro or helper must not be inherited from yesterday's load.
  (let ((sxcl--generation-files files)
        (sxcl--generation-bindings (make-hash-table :test 'equal))
        (sxcl--generation-definitions (make-hash-table :test 'equal))
        (sxcl--generation-watch (make-hash-table :test 'eq))
        (sxcl--generation-dispatch (make-hash-table :test 'equal))
        (sxcl--build-watch nil)
        (sxcl--generation-seen (make-hash-table :test 'eq))
        (sxcl--generation-methods nil)
        (sxcl--generation-undo nil) result done)
    (unwind-protect
        (progn
          (dolist (dir directories) (sxcl--retire-bindings dir))
          (sxcl--retire-methods directories)
          (setq result (funcall thunk))
          (dolist (dir directories)
            (puthash dir (gethash dir sxcl--generation-bindings) sxcl--installed-bindings))
          (setq sxcl--installed-methods sxcl--generation-methods done t)
          result)
      (unless done
        (dolist (entry sxcl--generation-undo) (sxcl--undo-generation entry))))))

(defun sxcl--unit-definitions (file)
  (reverse (gethash file sxcl--generation-definitions)))

(defun sxcl--note-constant (name)
  (when sxcl--build-watch
    (let ((entry (gethash name sxcl--build-watch)))
      (when entry (setcar entry t))))
  (get name 'sxcl-constant))

(defun sxcl--compile-observing (source target)
  (let ((sxcl--observed-macros (list nil)) (uses nil))
    ;; Only the compiler and code it executes see the watch table.
    ;; Loading a cached unit must never count its ordinary runtime calls.
    (let ((sxcl--build-watch sxcl--generation-watch))
      (sxcl-compile-file source target))
    (maphash (lambda (key entry)
               (when (car entry)
                 (if (eq (nth 2 entry) :dispatch)
                     (setq uses (append (gethash (nth 3 entry) sxcl--generation-dispatch) uses))
                   (push (cdr entry) uses))
                 (setcar entry nil)))
             sxcl--generation-watch)
    (append (nreverse (cdr sxcl--observed-macros))
            (sort uses (lambda (a b) (string< (prin1-to-string a) (prin1-to-string b)))))))

(defun sxcl--build-at (file position phase)
  (when sxcl--build-place
    (setcar sxcl--build-place (list file (or position 1) phase))))

(defun sxcl--diagnose-build (project thunk)
  (let ((sxcl--build-place (list (list project 1 :project))))
    (setq sxcl--last-build-error nil)
    (condition-case problem
        (funcall thunk)
      (error
       (setq sxcl--last-build-error
             (list project (car sxcl--build-place) (error-message-string problem)))
       (when (and (boundp 'sxcl-current-project)
                  (equal project (plist-get sxcl-current-project :file))
                  (get-buffer "*SXCL Project*"))
         (with-current-buffer "*SXCL Project*"
           (condition-case nil (sxcl-project-status) (error nil))))
       (signal (car problem) (cdr problem))))))

(provide 'sxcl-build)
