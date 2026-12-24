;;;; editor.lisp --- Commands for the running SXCL editor
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-location ()
  (values (current-buffer) (point-marker)))

(defun sxcl-describe-location ()
  "Report the current buffer and position."
  (interactive)
  (multiple-value-bind (buf pos) (sxcl-location)
    (message "%s at %d" (buffer-name buf) (marker-position pos))))

(defvar sxcl-saved-location nil "Closure holding the last remembered marker.")

(defun sxcl-remember-location ()
  "Remember point across edits and buffer switches."
  (interactive)
  (setq sxcl-saved-location
        (let ((pos (point-marker)))
          (lambda () (values (marker-buffer pos) pos))))
  (message "Remembered %s at %d" (buffer-name) (point)))

(defun sxcl-return-to-location ()
  "Visit the live marker saved by sxcl-remember-location."
  (interactive)
  (unless sxcl-saved-location (error "No remembered location"))
  (multiple-value-bind (buf pos) (funcall sxcl-saved-location)
    (unless (buffer-live-p buf) (error "Remembered buffer is gone"))
    (switch-to-buffer buf)
    (goto-char pos)))

(defun sxcl-line-matches (text &key (buffer (current-buffer)) (limit 100))
  "Return line markers for literal TEXT and whether results were truncated."
  (unless (> (length text) 0) (error "Empty search string"))
  (with-current-buffer buffer
    (let ((start (point)) (matches nil) (count 0) (more nil))
      (unwind-protect
          (progn
            (goto-char (point-min))
            (block scan
              (while (search-forward text nil t)
                (when (>= count limit)
                  (setq more t)
                  (return-from scan))
                (beginning-of-line)
                (push (point-marker) matches)
                (incf count)
                (unless (= (forward-line 1) 0) (return-from scan))))
            (values (nreverse matches) more))
        (goto-char start)))))

(defvar sxcl-next-match-function nil "The current search and remaining matches.")

(defun sxcl-find-lines (text &optional (limit 100))
  "Visit the first line containing TEXT. Use sxcl-next-line-match to continue."
  (interactive "sFind lines containing: ")
  (multiple-value-bind (matches more) (sxcl-line-matches text :limit limit)
    (unless matches (error "No matching lines"))
    (setq sxcl-next-match-function
          (lambda ()
            (unless matches (error "No more matching lines"))
            (let ((pos (car matches)))
              (setq matches (cdr matches))
              (unless (marker-buffer pos) (error "Search buffer is gone"))
              (switch-to-buffer (marker-buffer pos))
              (goto-char pos)
              (message "%d more matching lines%s" (length matches)
                       (if more " (search truncated)" "")))))
    (funcall sxcl-next-match-function)))

(defun sxcl-next-line-match ()
  "Jump to the next live marker saved by sxcl-find-lines."
  (interactive)
  (unless sxcl-next-match-function (error "Run sxcl-find-lines first"))
  (funcall sxcl-next-match-function))
