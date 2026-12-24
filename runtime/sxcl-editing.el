;;; sxcl-editing.el --- Editing primitives used by GNU packages -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; GNU packages read the login name as a variable and add completion
;; providers to this hook during initialization, before any buffer uses it.
(defvar user-login-name (user-login-name))
(defvar completion-at-point-functions nil)

(unless (fboundp 'syntax-ppss)
  (defun syntax-ppss (&optional pos)
    "Parse from the accessible start to POS, defaulting to point.
Use the current syntax table. Reparse after edits and narrowing."
    (save-excursion
      (save-match-data
        (parse-partial-sexp (point-min) (or pos (point)))))))

(defvar yank-excluded-properties t)
(unless (fboundp 'insert-for-yank)
  (defun insert-for-yank (text)
    "Insert TEXT from the kill ring, respecting its yank handlers.
The caller obtains TEXT with current-kill, including Wayland transfers."
    (let ((start 0) (limit (length text)))
      (while (< start limit)
        (let* ((end (or (next-single-property-change start 'yank-handler text)
                        limit))
               (spec (get-text-property start 'yank-handler text))
               (handler (car-safe spec))
               (piece (substring text start end)))
          (if handler
              (funcall handler (or (nth 1 spec) piece))
            (insert piece))
          (setq start end))))))

(provide 'sxcl-editing)
