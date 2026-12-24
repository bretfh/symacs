;;; interop.el --- A live Elisp/SXCL buffer hook. SPDX-License-Identifier: GPL-3.0-or-later
(require 'sxcl)

(defvar sxcl-observed nil)

(defun sxcl-record-edit (m n)
  (setq sxcl-observed (list m (marker-position m) n)))

(sxcl-defun sxcl-watch-edits (m)
  (let ((n 0))
    (lambda (start end old)
      (declare (ignore start end old))
      (elisp:sxcl-record-edit m (incf n)))))

(defun sxcl-interop-symbol ()
  (sxcl 'sxcl-watch-edits))

(defun sxcl-interop-callback (m)
  (sxcl (sxcl-watch-edits elisp:m)))

(defun sxcl-interop-demo ()
  "Return marker identity, (position count), and text after two edits."
  (with-temp-buffer
    (insert "abc")
    (let ((m (point-marker)) (sxcl-observed nil))
      (add-hook 'after-change-functions (sxcl-watch-edits m) nil t)
      (garbage-collect)
      (goto-char (point-min))
      (insert "X")
      (insert "Y")
      (list (eq m (car sxcl-observed)) (cdr sxcl-observed) (buffer-string)))))
