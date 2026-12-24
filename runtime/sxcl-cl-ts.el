;;; sxcl-cl-ts.el --- Let cl-ts query the running Common Lisp image
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'seq)
(require 'nadvice)

(defun sxcl-cl-ts--connection (original)
  (or (funcall original) 'symacs))

;; cl-ts defers the decision until a SLY/SLIME response arrives. The
;; in-process image has already answered when the first lookup returns.
(defvar sxcl-cl-ts--answered nil)
(defun sxcl-cl-ts--lookup (original &rest args)
  (let (sxcl-cl-ts--answered)
    (let ((value (apply original args)))
      (if sxcl-cl-ts--answered (apply original args) value))))

(defun sxcl-cl-ts--eval (original form answer)
  ;; cl-ts constructs the query and quotes the name and package as strings.
  ;; Do not read or evaluate forms from the buffer during redisplay.
  (if (not (eq (cl-ts--connection) 'symacs))
      (funcall original form answer)
    (let ((*package* *package*) (*read-eval* nil))
      (funcall answer (sxcl-prin1-to-string (car (sxcl-eval-string form))))
      (setq sxcl-cl-ts--answered t))))

(defvar-local sxcl-cl-ts--packages nil)
(defvar-local sxcl-cl-ts--tables nil)
(defvar sxcl-cl-ts--current nil)

(defun sxcl-cl-ts--package (original)
  (if (eq (cl-ts--connection) 'symacs)
      sxcl-cl-ts--current
    (funcall original)))

(defun sxcl-cl-ts--sections (root)
  ;; Recognize only literal, top-level package declarations. In particular
  ;; a line inside a multiline string or block comment cannot switch images.
  (unless (eq root (car sxcl-cl-ts--packages))
    (save-excursion
      (save-match-data
        (goto-char (point-min))
        (let ((case-fold-search t) sections)
          (while (re-search-forward
                  "^[ \t]*\\((\\)\\(?:cl:\\)?in-package[ \t\n]+\\(?:\"\\([^\"]+\\)\"\\|#?:?\\([^() \t\n]+\\)\\)[ \t\n]*)" nil t)
            (let* ((start (match-beginning 1))
                   (node (treesit-node-first-child-for-pos root start t)))
              (when (and (equal start (treesit-node-start node))
                         (equal (match-end 0) (treesit-node-end node)))
                (push (cons start (or (match-string-no-properties 2)
                                      (upcase (match-string-no-properties 3)))) sections))))
          (setq sxcl-cl-ts--packages (cons root (nreverse sections)))))))
  (cdr sxcl-cl-ts--packages))

(defun sxcl-cl-ts--fontify (original root override start end &rest args)
  (if (not (and cl-ts-ask-image (eq (cl-ts--connection) 'symacs)))
      (apply original root override start end args)
    (let ((sections (sxcl-cl-ts--sections root)) sxcl-cl-ts--current)
      (while (< start end)
        (while (and sections (<= (caar sections) start))
          (setq sxcl-cl-ts--current (cdr (pop sections))))
        (let* ((stop (if sections (min end (caar sections)) end))
               (cl-ts--image
                (if (not sxcl-cl-ts--current) cl-ts--image
                  (or (cdr (assoc sxcl-cl-ts--current sxcl-cl-ts--tables))
                      (cdar (push (cons sxcl-cl-ts--current (make-hash-table :test 'equal))
                                  sxcl-cl-ts--tables))))))
          (apply original root override start stop args)
          (setq start stop))))))

(defun sxcl-cl-ts--invalidate (&rest ignored)
  ;; A successful editor evaluation may introduce or redefine any head.
  ;; Background queries never commit workspace history.
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (eq major-mode 'cl-ts-mode) (eq (cl-ts--connection) 'symacs))
        (clrhash cl-ts--image)
        (setq sxcl-cl-ts--tables nil)
        (cl-ts--schedule-flush)))))

(defun sxcl-cl-ts--setup ()
  (when (eq (cl-ts--connection) 'symacs)
    (setq-local cl-ts--image (make-hash-table :test 'equal))
    (setq-local *package* *package*)
    (setq-local *readtable* (sxcl (copy-readtable)))
    (let ((map (make-sparse-keymap)))
      (set-keymap-parents map (list sxcl-mode-map (current-local-map)))
      (use-local-map map))))

(dolist (fn '(cl-ts--image-rule cl-ts--features))
  (advice-add fn :around #'sxcl-cl-ts--lookup))
(advice-add 'cl-ts--connection :around #'sxcl-cl-ts--connection)
(advice-add 'cl-ts--image-eval :around #'sxcl-cl-ts--eval)
(advice-add 'cl-ts--buffer-package :around #'sxcl-cl-ts--package)
(advice-add 'cl-ts--fontify :around #'sxcl-cl-ts--fontify)
(advice-add 'sxcl--workspace-form :after #'sxcl-cl-ts--invalidate)
(add-hook 'cl-ts-mode-hook #'sxcl-cl-ts--setup)
(provide 'sxcl-cl-ts)
