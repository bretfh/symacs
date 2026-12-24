;;;; review.lisp --- Keep a review queue of edits across live buffers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(defpackage :review
  (:use :cl :editor)
  (:export :pin :jump :next :previous :replace-line :drop :clear))
(in-package :review)

(defclass edit ()
  ((number :initarg :number :reader edit-number)
   (note :initarg :note :reader note)
   (anchor :initarg :anchor :reader anchor)
   (highlight :initarg :highlight :reader highlight)))

(defvar *edits* nil)
(defvar *serial* 0)

(defun label (edit)
  (let ((where (anchor edit)))
    (with-current-buffer (marker-buffer where)
      (format nil "~D  ~A:~D  ~A" (edit-number edit) (buffer-name)
              (elisp:line-number (marker-position where)) (note edit)))))

(defun release (edit)
  (elisp:delete-overlay (highlight edit))
  (set-marker (anchor edit) nil))

(defun prune ()
  (setq *edits* (remove-if-not (lambda (edit) (marker-buffer (anchor edit))) *edits*)))

(defun active ()
  (or (first (prune)) (error "No live edits in the review queue")))

(defun highlight-line (edit)
  (elisp:move-overlay (highlight edit) (elisp:line-beginning-position)
                      (elisp:line-end-position) (current-buffer)))

(defun visit (edit)
  (let ((where (anchor edit)))
    (switch-to-buffer (marker-buffer where))
    (goto-char where)
    (highlight-line edit)
    (let ((title (label edit)))
      (elisp:overlay-put (highlight edit) 'elisp:help-echo title)
      (message "%s (%d in review)" title (length *edits*)))
    (values (current-buffer) where)))

(defun pin (note)
  "Queue the most recent edit in this buffer. Leave point where it was."
  (interactive "sReview note: ")
  (prune)
  (save-excursion
    ;; A pin is a fresh undo search even on consecutive invocations.
    (let ((elisp:last-command nil) (elisp:this-command 'elisp:goto-last-change))
      (declare (special elisp:last-command elisp:this-command))
      (elisp:goto-last-change nil))
    (let* ((where (copy-marker (point) t))
           (overlay (elisp:make-overlay (elisp:line-beginning-position)
                                        (elisp:line-end-position) (current-buffer) t t))
           (edit (make-instance 'edit :number (incf *serial*) :note note
                                :anchor where :highlight overlay))
           (title (label edit)))
      (elisp:overlay-put overlay 'elisp:face 'elisp:highlight)
      (elisp:overlay-put overlay 'elisp:help-echo title)
      (push edit *edits*)
      (message "Pinned %s" title)
      where)))

(defun jump ()
  "Visit a queued edit by note or buffer name."
  (interactive)
  (active)
  (let* ((choices (mapcar (lambda (edit) (cons (label edit) edit)) *edits*))
         (answer (elisp:completing-read "Review edit: " choices nil t)))
    (alexandria:when-let ((edit (cdr (elisp:assoc answer choices))))
      (setq *edits* (cons edit (remove edit *edits*)))
      (visit edit))))

(defun next ()
  "Visit the next older edit, wrapping at the end."
  (interactive)
  (active)
  (setq *edits* (alexandria:rotate *edits* -1))
  (visit (first *edits*)))

(defun previous ()
  "Visit the next newer edit."
  (interactive)
  (active)
  (setq *edits* (alexandria:rotate *edits* 1))
  (visit (first *edits*)))

(defun replace-line (text)
  "Replace the current review line as one ordinary editor command."
  (interactive "*sReplacement line: ")
  (let* ((edit (active)) (where (anchor edit))
         (start (elisp:line-beginning-position)) (end (elisp:line-end-position)))
    (unless (and (eq (current-buffer) (marker-buffer where))
                 (<= start (marker-position where) end))
      (error "Visit the active review line first"))
    (when (elisp:string-match #E"[\n\r]" text) (error "Expected one line"))
    (delete-region start end)
    (goto-char start)
    (insert text)
    (highlight-line edit)))

(defun drop ()
  "Resolve the active edit and advance to the next one."
  (interactive)
  (active)
  (release (pop *edits*))
  (alexandria:when-let ((edit (first *edits*))) (visit edit)))

(defun clear ()
  "Remove all review markers and highlights without changing the text."
  (interactive)
  (mapc #'release (prune))
  (setq *edits* nil))
