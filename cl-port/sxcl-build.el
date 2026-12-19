;;; sxcl-build.el --- Live bindings and compile-time observations
;; SPDX-License-Identifier: GPL-3.0-or-later

;; A build owns definitions by output directory. Ordinary DEFVAR state,
;; buffers, packages and arbitrary top-level side effects stay live.
(defvar sxcl--installed-bindings (make-hash-table :test 'equal))
(defvar sxcl--generation-files nil)
(defvar sxcl--generation-bindings nil)
(defvar sxcl--generation-definitions nil)
(defvar sxcl--generation-watch nil)
(defvar sxcl--generation-undo nil)
(defvar sxcl--build-place nil)
(defvar sxcl--last-build-error nil)
(defconst sxcl--absent (make-symbol "unbound"))

(defun sxcl--binding-value (kind name)
  (case kind
    (:constant (if (boundp name) (symbol-value name) sxcl--absent))
    (:macro (get name 'sxcl-macro))
    (:compiler-macro (get name 'sxcl-compiler-macro))
    (t (if (fboundp name) (symbol-function name) sxcl--absent))))

(defun sxcl--binding-snapshot (kind name)
  (list kind name (sxcl--binding-value kind name)
        (get name (if (eq kind :constant) 'variable-documentation 'sxcl-function-doc))
        (get name (if (eq kind :constant) 'sxcl-constant 'sxcl-macro))))

(defun sxcl--restore-binding (entry)
  (let ((kind (car entry)) (name (cadr entry)) (value (nth 2 entry)))
    (case kind
      (:constant
       (if (eq value sxcl--absent) (makunbound name) (set name value))
       (put name 'variable-documentation (nth 3 entry))
       (put name 'sxcl-constant (nth 4 entry)))
      (:compiler-macro (put name 'sxcl-compiler-macro value))
      (t
       (unless (eq kind :macro)
         (if (eq value sxcl--absent) (fmakunbound name) (fset name value)))
       (unless (eq kind :alias)
         (put name 'sxcl-function-doc (nth 3 entry))
         (put name 'sxcl-macro (nth 4 entry)))))))

(defun sxcl--record-binding (kind name value)
  ;; Called immediately before installing a managed binding. Remember
  ;; both what to restore and which object we may retire next time.
  (when sxcl--generation-files
    (let* ((file (nth 1 sxcl--origin)) (owner (gethash file sxcl--generation-files)))
      (when owner
        (let* ((before (sxcl--binding-snapshot kind name))
               (provider (and sxcl--provider-files (gethash file sxcl--provider-files)))
               (pkg (get name 'sxcl-home))
               (label (if pkg (sxcl--command-alias pkg name) (symbol-name name)))
               (pos (nth 2 sxcl--origin)))
          (push before sxcl--generation-undo)
          (puthash owner (cons (list value file before) (gethash owner sxcl--generation-bindings))
                   sxcl--generation-bindings)
          (unless (eq kind :alias)
            (let* ((defs (gethash file sxcl--generation-definitions))
                   (definition (list kind label pos (and (eq kind :function) (commandp value) t))))
              (unless (member definition defs)
                (puthash file (cons definition defs) sxcl--generation-definitions))))
          (when (and provider (memq kind '(:constant :function)))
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
                (and (memq kind '(:macro :compiler-macro :function))
                     (not (symbolp live)) (equal file (nth 2 (sxcl-definition live)))))
        (push (sxcl--binding-snapshot kind name) sxcl--generation-undo)
        (sxcl--restore-binding before)))))

(defun sxcl--call-with-generation (files directories thunk)
  ;; Retire all old definitions before the first compiler runs. A
  ;; removed macro or helper must not be inherited from yesterday's load.
  (let ((sxcl--generation-files files)
        (sxcl--generation-bindings (make-hash-table :test 'equal))
        (sxcl--generation-definitions (make-hash-table :test 'equal))
        (sxcl--generation-watch (make-hash-table :test 'eq))
        (sxcl--build-watch nil)
        (sxcl--generation-undo nil) result done)
    (unwind-protect
        (progn
          (dolist (dir directories) (sxcl--retire-bindings dir))
          (setq result (funcall thunk))
          (dolist (dir directories)
            (puthash dir (gethash dir sxcl--generation-bindings) sxcl--installed-bindings))
          (setq done t)
          result)
      (unless done
        (dolist (entry sxcl--generation-undo) (sxcl--restore-binding entry))))))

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
                 (push (cdr entry) uses)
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
