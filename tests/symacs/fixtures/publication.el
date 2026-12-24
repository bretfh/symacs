;;; SPDX-License-Identifier: GPL-3.0-or-later
;; These two checks also run before the Common Lisp compiler loads.
;; Use the same bytes as sxcl--input-key and sxcl--file-key.
(defun sxcl--artifact-digest (file)
  (md5 (sxcl--file-input file) nil nil 'utf-8-unix))

(defun sxcl--verified-unit (target digest)
  (cond ((and (file-readable-p target)
              (or (null digest) (equal digest (sxcl--artifact-digest target))))
         target)
        (digest
         (let ((old (sxcl--recovery-path target digest)))
           (and (file-regular-p old) (not (file-symlink-p old))
                (equal digest (sxcl--artifact-digest old)) old)))))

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
            (when (eq (aref (sxcl--method-data method) 5) name)
              (sxcl--detach-method name method)
              (when (and prior (not (aref (sxcl--method-data prior) 5))) (sxcl--attach-method name prior)))
          (push (list (car entry) name method prior) sxcl--generation-methods))))
    (setq sxcl--generation-methods (nreverse sxcl--generation-methods))))

(defun sxcl--call-with-generation (files directories thunk &optional editor)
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
        (sxcl--generation-outputs nil)
        (sxcl--generation-undo nil) result done)
    (unwind-protect
        (progn
          (when editor (sxcl--retire-bindings sxcl--boot-commands))
          (dolist (dir directories)
            (sxcl--retire-bindings (gethash dir sxcl--installed-bindings)))
          (sxcl--retire-methods directories)
          (setq result (funcall thunk))
          (sxcl--publish-outputs)
          (let ((inhibit-quit t))
            (dolist (dir directories)
              (puthash dir (gethash dir sxcl--generation-bindings) sxcl--installed-bindings))
            ;; Keep the startup snapshots through rollback and retries.
            (when editor (setq sxcl--boot-commands nil))
            (setq sxcl--installed-methods sxcl--generation-methods done t))
          result)
      (let ((inhibit-quit t))
        (unwind-protect
            (sxcl--finish-outputs done)
          (unless done
            (dolist (entry sxcl--generation-undo) (sxcl--undo-generation entry))))))))

(defun sxcl--unit-definitions (file)
  (reverse (gethash file sxcl--generation-definitions)))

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

(defun sxcl--record-build-error (project failure)
  (setq sxcl--last-build-error failure)
  (let ((state (and (boundp 'sxcl--open-projects)
                    (cdr (assoc project sxcl--open-projects)))))
    (when state (plist-put state :error failure))))

(defun sxcl--diagnose-build (project thunk)
  (let ((sxcl--build-place (list (list project 1 :project))))
    (condition-case problem
        (prog1 (funcall thunk) (sxcl--record-build-error project nil))
      (error
       (sxcl--record-build-error
        project (list project (car sxcl--build-place) (error-message-string problem)))
       (when (and (boundp 'sxcl-current-project)
                  (equal project (plist-get sxcl-current-project :file))
                  (get-buffer "*SXCL Project*"))
         (with-current-buffer "*SXCL Project*"
           (condition-case nil (sxcl-project-status) (error nil))))
       (signal (car problem) (cdr problem))))))
