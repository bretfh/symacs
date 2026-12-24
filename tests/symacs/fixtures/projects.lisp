;;;; projects.lisp --- Build libraries and navigate the live editor project
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defun symacs-develop (&optional directory)
  "Build and open the running editor's Common Lisp sources as a project.
With a prefix argument, select a trusted checkout's runtime directory."
  (interactive "P")
  (let* ((descriptor "symacs.sxcl-project")
         (base (cond ((stringp directory) directory)
                     ((or directory
                          (not (elisp:file-readable-p (elisp:expand-file-name descriptor sxcl-directory))))
                      (elisp:read-directory-name "Trusted runtime directory: "))
                     (t sxcl-directory))))
    (sxcl-open-project (elisp:expand-file-name descriptor base))))

(defun sxcl--project-plan (file)
  ;; Compute the complete graph first. Shared prerequisites are visited once,
  ;; including in a diamond. Names identify units across project boundaries.
  (let ((seen (make-hash-table :test 'equal)) (outputs (make-hash-table :test 'equal))
        (directories (make-hash-table :test 'equal)) (groups nil) (editor nil))
    (labels ((visit (path)
               (let* ((path (elisp:file-truename path)) (cached (gethash path seen)))
                 (cond
                  ((eq cached :visiting) (error "Circular project dependency at %s" path))
                  (cached cached)
                  (t
                   (sxcl--build-at path 1 :project)
                   (puthash path :visiting seen)
                   (let* ((base (elisp:file-name-directory path))
                          (spec (sxcl--system-data path))
                          (out (elisp:file-truename (elisp:expand-file-name (getf spec :output) base)))
                          (units (if (getf spec :editor-library)
                                     (progn
                                       (when (or (not (equal path file)) (getf spec :requires)
                                                 (getf spec :units))
                                         (error "The editor library must be a standalone project"))
                                       (setq editor t)
                                       (mapcar (lambda (name)
                                                 (list name (elisp:expand-file-name
                                                             (concat name ".lisp") base)))
                                               sxcl-library))
                                   (sxcl--absolute-units (getf spec :units) base)))
                          (all nil))
                     (when (gethash out directories) (error "Shared output directory %s" out))
                     (puthash out path directories)
                     (dolist (child (getf spec :requires))
                       (dolist (unit (cdr (visit (elisp:expand-file-name child base))))
                         (pushnew unit all :test #'eq)))
                     (sxcl--build-at path 1 :project)
                     (dolist (unit units)
                       (when (gethash (car unit) outputs) (error "Duplicate project unit %s" (car unit)))
                       (puthash (car unit) out outputs))
                     (let* ((order (sxcl--system-order (append (nreverse all) units)))
                            (group (cons out order)))
                       (push group groups)
                       (puthash path group seen)
                       group)))))))
      (let ((root (visit file)))
        (values root outputs (nreverse groups) editor)))))

(defun sxcl-build-project (file &key force)
  "Compile a trusted SXCL project description and its prerequisites.
Return changed unit names and the root output directory."
  (let ((path (elisp:file-truename (elisp:expand-file-name file))))
    (values-list
     (sxcl--diagnose-build
      path
      (lambda ()
        (multiple-value-bind (root outputs groups editor) (sxcl--project-plan path)
          ;; Never inherit a source buffer's local package during a build.
          (let ((*package* (find-package :cl-user)))
            (list (sxcl--build-graph (cdr root) outputs groups force nil nil editor) (car root)))))))))

(defvar sxcl-current-project nil)
(defvar sxcl--open-projects nil)

;; Only explicitly opened projects participate. Visiting a source must
;; never discover and execute a project file from the filesystem.
(defun sxcl--project-owns (project file)
  (and project file
       (or (equal file (getf project :file))
           (find file (getf project :records) :test #'equal
                 :key (lambda (entry) (getf entry :source))))))

(defun sxcl--buffer-project ()
  (let ((file elisp:buffer-file-name) (owner nil))
    (when (and file (not (sxcl--project-owns sxcl-current-project file)))
      (dolist (pair sxcl--open-projects)
        (when (sxcl--project-owns (cdr pair) file)
          (when owner
            (error "Shared project source. Use M-x sxcl-switch-project to choose a project"))
          (setq owner (cdr pair)))))
    (or owner sxcl-current-project)))

(defvar sxcl-project-map
  (let ((map (elisp:copy-keymap sxcl-compilation-map)))
    (set-keymap-name map 'sxcl-project-map)
    (define-key map #E"\r" 'sxcl-project-visit)
    (define-key map "p" 'sxcl-switch-project)
    (define-key map "g" 'sxcl-rebuild-project)
    (define-key map "r" 'sxcl-reload-project)
    (define-key map "d" 'sxcl-project-find-definition)
    (define-key map "e" 'sxcl-project-error)
    (define-key map "s" 'sxcl-project-search)
    (define-key map "f" 'sxcl-project-find-file)
    map))

(defun sxcl--project-field (key)
  (unless sxcl-current-project (error "Use M-x sxcl-open-project first"))
  (getf sxcl-current-project key))

(defun sxcl--project-buffer (&optional editor)
  (unless (eq (current-buffer) (get-buffer-create "*SXCL Project*"))
    (switch-to-buffer "*SXCL Project*"))
  (use-local-map sxcl-project-map)
  (setq major-mode 'sxcl-project-mode mode-name "SXCL Project"
        buffer-read-only t)
  (erase-buffer)
  (insert (elisp:format #E"%s\n" (sxcl--project-field :file))
          (if editor
              #E"RET source  TAB details  g build  r reload  d def  e error  f file  s search  q quit\n\n"
            #E"RET source  g build  r reload  d def  e error  f file  s search  p project  q quit\n\n")))

(defun sxcl--project-state (entry pending)
  (let* ((file (getf entry :source)) (buffer (elisp:get-file-buffer file))
         (name (getf entry :name))
         (why (cond ((not (elisp:file-readable-p file)) "missing")
                    ((not (equal (sxcl--file-key file) (getf entry :input))) "changed")
                    ((or (some (lambda (dep) (gethash dep pending)) (getf entry :needs))
                         (some (lambda (use) (gethash (car use) pending)) (getf entry :uses)))
                     "stale"))))
    (when why (puthash name t pending))
    (cond ((and buffer (elisp:buffer-modified-p buffer)) "unsaved")
          (why why)
          ((sxcl--project-field :reload) "loaded")
          ((elisp:member name (sxcl--project-field :changed)) "built")
          (t "cached"))))

(defun sxcl-project-error ()
  "Visit the failing source location from the last project build."
  (interactive)
  (sxcl--use-project (sxcl--buffer-project))
  ;; A failed first open has no entry in the session yet. Keep that
  ;; location reachable without confusing errors from two open roots.
  (let* ((last sxcl--last-build-error)
         (failure (if (and last (not (elisp:assoc (car last) sxcl--open-projects)))
                      last (getf sxcl-current-project :error)))
         (where (second failure)))
    (unless failure (error "No project build error"))
    (sxcl--visit-source (car where) (second where))
    (message "%s" (third failure))))

(defun sxcl--project-definitions (commands-only)
  (sxcl--use-project (sxcl--buffer-project))
  (let ((choices nil))
    (dolist (entry (sxcl--project-field :records))
      (dolist (definition (getf entry :definitions))
        (destructuring-bind (kind name pos command) definition
          (cond ((not commands-only)
                 (push (list (elisp:format "%s  %s  %s" name kind (getf entry :name))
                             (getf entry :source) pos) choices))
                (command
                 (let ((symbol (if (find #\: name) (elisp:intern-soft name)
                                 (find-symbol (string-upcase name) :cl-user))))
                   (when (elisp:commandp symbol)
                     (push (cons name symbol) choices))))))))
    (nreverse choices)))

(defun sxcl--project-select (prompt commands-only)
  (let ((choices (sxcl--project-definitions commands-only)))
    (unless choices (error "No project entries available"))
    (cdr (elisp:assoc (completing-read prompt choices nil t) choices))))

(defun sxcl-project-find-definition ()
  "Complete a definition in the active project, including classes and methods."
  (interactive)
  (apply #'sxcl--visit-source (sxcl--project-select "Project definition: " nil)))

(defun sxcl-project-run-command ()
  "Run an interactive command from the project in the current buffer."
  (interactive)
  (elisp:call-interactively (sxcl--project-select "Project command: " t)))

(defun sxcl--project-use-row (use records seed)
  (let ((provider (find (car use) records :test #'equal
                        :key (lambda (item) (getf item :name)))))
    (sxcl--diagnostic-row
     (elisp:format "         %s%s %s    %s"
                   (if seed "seed " "")
                   (case (second use)
                     (:macro "macro") (:symbol-macro "symbol macro")
                     (:compiler-macro "compiler macro") (:combination "method combination")
                     (:helper "compile-time call") (:constant "constant")
                     (:generic "generic") (:method "method") (:class "class"))
                   (third use) (car use))
     (getf provider :source) (fourth use))))

(defun sxcl--project-clients (name records)
  ;; A helper may appear hundreds of times. Link each client just once.
  (dolist (client records)
    (when (or (elisp:member name (getf client :needs))
              (elisp:assoc name (getf client :uses))
              (elisp:assoc name (getf client :seed)))
      (sxcl--diagnostic-row (concat "         used by  " (getf client :name))
                         (getf client :source)))))

(defun sxcl--project-display (&optional expanded focus)
  (let* ((records (sxcl--project-field :records))
         (pending (make-hash-table :test 'equal))
         (root (elisp:file-name-directory (sxcl--project-field :file)))
         (inhibit-read-only t))
    (declare (special inhibit-read-only))
    (sxcl--project-buffer (getf (car records) :editor))
    (let ((failure (sxcl--project-field :error)))
      (when failure
        (destructuring-bind (file pos phase) (second failure)
          (sxcl--diagnostic-row
           (elisp:format "FAILED  %s  %s  %s" phase (elisp:file-relative-name file root)
                         (third failure)) file pos))))
    (let ((position nil))
      (dolist (entry records)
        (let* ((name (getf entry :name)) (file (getf entry :source))
               (editor (getf entry :editor)) (open (equal name expanded))
               (start (point)))
          (when (equal name focus) (setq position start))
          (sxcl--diagnostic-row
           (elisp:format "%-8s %-20s %s%s"
                         (sxcl--project-state entry pending)
                         name (elisp:file-relative-name file root)
                         (if editor
                             (elisp:format "   %s %d definitions, %d uses"
                                           (if open "-" "+") (length (getf entry :definitions))
                                           (+ (length (getf entry :uses)) (length (getf entry :seed))))
                           "")) file)
          (when (getf entry :needs)
            (insert "         requires  " (mapconcat #'identity (getf entry :needs) ", ") #E"\n"))
          (when (or open (not editor))
            (dolist (use (getf entry :seed)) (sxcl--project-use-row use records t))
            (dolist (use (getf entry :uses)) (sxcl--project-use-row use records nil))
            (when editor (sxcl--project-clients name records)))
          (when editor
            (elisp:put-text-property start (point) 'sxcl-project-unit (cons name open)))))
      (sxcl--finish-diagnostics)
      (when position (goto-char position)))))

(defun sxcl-project-toggle-details ()
  "Show a Symacs unit's compile-time dependencies and callers, or fold them."
  (interactive)
  (let ((unit (elisp:get-text-property (point) 'sxcl-project-unit)))
    (unless unit (error "Move to an editor unit in the project status buffer"))
    (sxcl--project-display (unless (cdr unit) (car unit)) (car unit))))

(define-key sxcl-project-map #E"\t" 'sxcl-project-toggle-details)
(define-key sxcl-project-map #(elisp:tab) 'sxcl-project-toggle-details)

(defun sxcl--use-project (project &optional show)
  ;; Resolve the owner before changing buffers. A refresh in the
  ;; background must leave point and the selected source buffer alone.
  (let ((changed (not (eq project sxcl-current-project))))
    (when changed
      (let ((pair (elisp:assoc (getf project :file) sxcl--open-projects)))
        (when (and pair (not (eq pair (car sxcl--open-projects))))
          (setq sxcl--open-projects (cons pair (elisp:delq pair sxcl--open-projects)))))
      (setq sxcl-current-project project
            sxcl--last-build-error (getf project :error)))
    (cond (show (sxcl--project-display))
          ((and changed (get-buffer "*SXCL Project*"))
           (with-current-buffer "*SXCL Project*" (sxcl--project-display))))))

(defun sxcl-project-status ()
  "Show source changes, the last error and compile-time dependencies."
  (interactive)
  (sxcl--use-project (sxcl--buffer-project) t))

(defun sxcl--read-project ()
  ;; Put the active project last so completion UIs that preselect the
  ;; first candidate agree with the default of the built-in minibuffer.
  (let* ((choices (append (cdr sxcl--open-projects) (list (car sxcl--open-projects))))
         (previous (caar choices)))
    (completing-read (elisp:format "Switch project (default %s): "
                                   (elisp:abbreviate-file-name previous))
                     choices nil t nil nil previous)))

(defun sxcl-switch-project (&optional file)
  "Select an open project without reloading it. RET returns to the previous project."
  (interactive)
  (unless sxcl--open-projects (error "Use M-x sxcl-open-project first"))
  (let* ((path (if file (elisp:file-truename (elisp:expand-file-name file))
                 (sxcl--read-project)))
         (project (cdr (elisp:assoc path sxcl--open-projects))))
    (unless project (error "Project is not open: %s" path))
    (sxcl--use-project project t)))

(defun sxcl--project-activate (file directory changed reload &optional show records)
  (let* ((pair (elisp:assoc file sxcl--open-projects))
         (project (list :file file :output directory :records (or records (sxcl--system-records directory))
                        :changed changed :reload reload :error (getf (cdr pair) :error))))
    (if pair (setf (cdr pair) project)
      (push (cons file project) sxcl--open-projects))
    (sxcl--use-project project show)))

(defun sxcl-open-project (file)
  "Build and open a trusted SXCL project. This executes project code."
  (interactive "fOpen trusted SXCL project: ")
  (let ((path (elisp:file-truename (elisp:expand-file-name file))))
    (multiple-value-bind (changed directory) (sxcl-build-project path)
      (sxcl--project-activate path directory changed nil t))))

(defun sxcl-rebuild-project (&optional force)
  "Rebuild saved project sources in this editor. A prefix forces every unit."
  (interactive "P")
  (sxcl--use-project (sxcl--buffer-project))
  (let ((file (sxcl--project-field :file)))
    (multiple-value-bind (changed directory) (sxcl-build-project file :force force)
      (sxcl--project-activate file directory changed nil)
      (message "SXCL rebuilt %d of %d units" (length changed) (length (sxcl--project-field :records)))
      changed)))

(defun sxcl-save-and-rebuild-project ()
  "Save only the current project source buffer, then rebuild its project."
  (interactive)
  (let ((project (sxcl--buffer-project)))
    (unless (sxcl--project-owns project elisp:buffer-file-name)
      (error "This buffer is outside the open SXCL projects"))
    (sxcl--use-project project)
    (when (elisp:buffer-modified-p) (elisp:save-buffer))
    (sxcl-rebuild-project)))

(defun sxcl-reload-project ()
  "Reinstall the last published project without compiling current edits."
  (interactive)
  (sxcl--use-project (sxcl--buffer-project))
  (let* ((directory (sxcl--project-field :output))
         (names (sxcl-load-system directory)))
    (sxcl--project-activate (sxcl--project-field :file) directory nil t)
    (message "SXCL reloaded %d units" (length names))
    names))

(defun sxcl-project-find-file ()
  "Complete a project unit name and open its source."
  (interactive)
  (sxcl--use-project (sxcl--buffer-project))
  (let ((files (mapcar (lambda (entry) (cons (getf entry :name) (getf entry :source)))
                       (sxcl--project-field :records))))
    (sxcl--visit-source (cdr (elisp:assoc (completing-read "Project unit: " files nil t) files)))))

(defun sxcl-project-search (pattern)
  "Find matching lines in project units using the editor's regexp syntax."
  (interactive "sSearch project (regexp): ")
  (sxcl--use-project (sxcl--buffer-project))
  (let ((records (sxcl--project-field :records)) (inhibit-read-only t)
        (results nil))
    (declare (special inhibit-read-only))
    (dolist (entry records)
      (let* ((file (getf entry :source)) (live (elisp:get-file-buffer file))
             (buffer (or live (generate-new-buffer " *sxcl search*"))))
        (unwind-protect
            (with-current-buffer buffer
              (save-excursion
                (save-restriction
                  (widen)
                  (unless live (insert (sxcl--file-input file)))
                  (goto-char (point-min))
                  (while (and (not (eobp)) (re-search-forward pattern nil t))
                    (let ((position (match-beginning 0)))
                      (goto-char position)
                      (beginning-of-line)
                      (push (list (elisp:format "%s:%d  %s" (getf entry :name) (line-number)
                                                (buffer-substring (point) (line-end-position)))
                                  file position) results)
                      (forward-line 1))))))
          (unless live (kill-buffer buffer)))))
    (sxcl--project-buffer)
    (dolist (row (nreverse results)) (apply #'sxcl--diagnostic-row row))
    (sxcl--finish-diagnostics)))

(defun sxcl-inspector-rebuild (&optional force)
  "Build saved project files, then inspect the same object again."
  (interactive "P")
  (let ((view (current-buffer)))
    (save-window-excursion (sxcl-rebuild-project force))
    (with-current-buffer view (sxcl-inspector-refresh))))


(defun sxcl-project-visit () (interactive) (sxcl-visit-diagnostic))
    (define-key sxcl-mode-map #E"\C-c\C-s" 'sxcl-save-and-rebuild-project)
    (define-key sxcl-mode-map #E"\C-c\C-x" 'sxcl-project-run-command)
    (define-key sxcl-mode-map #E"\C-c\C-p" 'sxcl-project-status)
    (define-key sxcl-mode-map #E"\C-c\C-l" 'sxcl-rebuild-project)

(define-key sxcl-inspector-map #E"\C-c\C-l" 'sxcl-inspector-rebuild)
