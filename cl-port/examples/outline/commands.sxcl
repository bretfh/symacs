(in-package :outline-tools)

(defun demote ()
  "Add one star to the current heading."
  (interactive)
  (with-heading (level)
    (insert (heading-prefix 1))))

(defun promote ()
  "Remove one star from the current heading."
  (interactive)
  (with-heading (level)
    (when (= level 1) (error "Already at the top level"))
    (delete-region (point) (1+ (point)))))

(defun next-heading ()
  (interactive)
  (let ((start (point)))
    (elisp:end-of-line)
    (if (elisp:re-search-forward #E"^\\*+[ \t]" nil t)
        (beginning-of-line)
      (progn (goto-char start) (message "Last heading")))))

(defun previous-heading ()
  (interactive)
  (let ((start (point)))
    (beginning-of-line)
    (unless (elisp:re-search-backward #E"^\\*+[ \t]" nil t)
      (goto-char start)
      (message "First heading"))))

;; Hold onto an editor object while editing its class and methods.
(defclass heading ()
  ((location :initarg :at :reader heading-location)
   (level :initarg :level :accessor saved-level)))

(defvar *heading* nil)

(defgeneric visit (target))

(defmethod visit ((target heading))
  (let* ((where (heading-location target)) (buffer (marker-buffer where)))
    (unless buffer (error "The heading's buffer has been killed"))
    (switch-to-buffer buffer)
    (goto-char where)
    (beginning-of-line)
    (let ((level (heading-level)))
      (unless level (error "The saved line is no longer a heading"))
      (message "Saved at level %d, now level %d" (saved-level target) level))))

(defun remember-heading ()
  "Remember the current heading across edits and project rebuilds."
  (interactive)
  (with-heading (level)
    (setq *heading* (make-instance 'heading :at (elisp:copy-marker (point) t)
                                           :level level))
    (message "Remembered level %d heading" level)))

(defun saved-heading ()
  (or *heading* (error "Run outline-tools:remember-heading first")))

(defun visit-heading ()
  "Return to the remembered heading in its original buffer."
  (interactive)
  (visit (saved-heading)))

(defun inspect-heading ()
  "Open the remembered heading in the live inspector."
  (interactive)
  (inspect (saved-heading)))
