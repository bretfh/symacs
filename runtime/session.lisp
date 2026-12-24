;;;; session.lisp --- Return to local files in the interactive editor
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar sxcl-save-session t
  "Save local file positions and M-x history on a normal interactive exit.")
(defvar sxcl-session-limit 100)
(defvar sxcl--session-file nil)
(defvar sxcl--places nil)
(defvar sxcl--touched nil)
(defvar sxcl--old-commands nil)

(defun sxcl--local-name-p (path)
  ;; Don't trigger remote handlers or remember Git's transient edit buffers.
  (and (elisp:stringp path) (> (length path) 1) (char= (char path 0) #\/)
       (not (string-match #E"[\n\r\t]" path))
       (not (string-match "/\\.git/" path))
       (not (find-file-name-handler path 'insert-file-contents))
       (not (equal path sxcl--session-file))))

(defun sxcl--session-path ()
  (let ((base (getenv "XDG_STATE_HOME")))
    (expand-file-name "sxcl/session"
                      (if (and base (string-match "^/" base)) base "~/.local/state"))))

(defun sxcl--session-data ()
  ;; Read only plain records. Never pass a history file to either Lisp reader.
  (let ((places nil) (commands nil))
    (when (and (file-regular-p sxcl--session-file)
               (not (file-symlink-p sxcl--session-file)))
      (with-temp-buffer
        (insert (sxcl--file-input sxcl--session-file))
        (goto-char (point-min))
        (while (re-search-forward #E"^\\([0-9]+\\|M\\)\t\\(.+\\)$" nil t)
          (let ((kind (match-string 1)) (text (match-string 2)))
            (cond ((equal kind "M") (push text commands))
                  ((and (< (length kind) 16) (sxcl--local-name-p text))
                   (push (cons text (string-to-number kind)) places)))))))
    (values (nreverse places) (nreverse commands))))

(defun sxcl--recent-first (items)
  (let ((seen (make-hash-table :test 'equal)) (result nil) (left sxcl-session-limit))
    (dolist (item items (nreverse result))
      (let ((key (if (consp item) (car item) item)))
        (when (and (> left 0) (elisp:stringp key) (not (gethash key seen))
                   (not (string-match #E"[\n\r\t]" key)))
          (puthash key t seen)
          (decf left)
          (push item result))))))

(defun sxcl--remember-place ()
  (let ((path elisp:buffer-file-name))
    (when (and sxcl-save-session (sxcl--local-name-p path))
      (let ((entry (cons path (point))))
        (setq sxcl--touched (cons entry (elisp:delete (elisp:assoc path sxcl--touched)
                                                      sxcl--touched)))))))

(defun sxcl--visit-place ()
  (let ((path elisp:buffer-file-name))
    (when (and sxcl-save-session (sxcl--local-name-p path))
      (let ((entry (or (elisp:assoc path sxcl--touched) (elisp:assoc path sxcl--places))))
        (when (and entry (= (point) (point-min)) (not elisp:revert-buffer-in-progress-p))
          (goto-char (max (point-min) (min (point-max) (cdr entry))))))
      (add-hook 'kill-buffer-hook #'sxcl--remember-place nil t)
      (sxcl--remember-place))))

(defun sxcl--file-places ()
  ;; The selected file wins over older entries, even when visited by Dired.
  (let ((live nil))
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when (sxcl--local-name-p elisp:buffer-file-name)
          (push (cons elisp:buffer-file-name (point)) live))))
    (append (nreverse live) sxcl--touched)))

(defun sxcl--write-session ()
  (when (and sxcl-save-session sxcl--session-file)
    (handler-case
        (let* ((file sxcl--session-file)
               (dir (file-name-directory file))
               (local (sxcl--file-places))
               (commands nil))
          ;; Merge at exit so a second editor doesn't drop newly visited files.
          (dolist (cmd elisp:read-command-history)
            (when (eq cmd (car sxcl--old-commands)) (return))
            (push cmd commands))
          (when (or local commands)
            (multiple-value-bind (old history) (sxcl--session-data)
              (unless (file-directory-p dir) (make-directory dir t))
              (unless (file-symlink-p file)
                (with-temp-buffer
                  (dolist (entry (sxcl--recent-first (append local old)))
                    (insert (elisp:format #E"%d\t%s\n" (cdr entry) (car entry))))
                  (dolist (cmd (sxcl--recent-first (append (nreverse commands) history)))
                    (insert #E"M\t" cmd #E"\n"))
                  (sxcl--file-output file (buffer-string) :supersede)
                  (set-file-modes file #o600))))))
      (error (e) (message "Could not save SXCL history: %s" e)))))

(defun sxcl-start-session ()
  "Load file positions and command names after the user's init file."
  (when (and sxcl-save-session (not sxcl--session-file))
    (setq sxcl--session-file (sxcl--session-path))
    (handler-case
        (multiple-value-bind (places commands) (sxcl--session-data)
          (setq sxcl--places places
                sxcl--old-commands commands
                elisp:read-command-history (append elisp:read-command-history commands)
                elisp:file-name-history (append elisp:file-name-history (mapcar #'car places))))
      (error (e) (message "Could not read SXCL history: %s" e)))
    (add-hook 'find-file-hooks #'sxcl--visit-place t)
    (add-hook 'after-save-hook #'sxcl--remember-place)
    (add-hook 'kill-emacs-hook #'sxcl--write-session)))

(defun sxcl--recent-files ()
  (let ((places (sxcl--recent-first (append (sxcl--file-places) sxcl--places))))
    (unless places (error "No recent files"))
    places))

(defun sxcl-recent-file ()
  "Choose a recently visited local file and return to its saved position."
  (interactive)
  (let* ((files (sxcl--recent-files))
         (path (completing-read "Recent file: " files nil t)))
    (unless (file-regular-p path) (error "Missing file %s" path))
    (find-file path)))

(defun sxcl-resume ()
  "Reopen the most recently visited local file that still exists."
  (interactive)
  (dolist (entry (sxcl--recent-files) (error "No recent file still exists"))
    (when (and (file-regular-p (car entry)) (file-readable-p (car entry)))
      (return (find-file (car entry))))))

(unless (lookup-key global-map #E"\C-xrf")
  (define-key global-map #E"\C-xrf" 'sxcl-recent-file))
