;;; entry.el --- Public SXCL startup and script entry points
;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar *script-args* nil "Arguments following the current SXCL script.")
(defvar sxcl-init-file nil "SXCL startup file selected for this session.")

(defun sxcl-load-init ()
  "Read the interactive SXCL init file.  Never consult the current directory."
  (setq sxcl-init-file (expand-file-name "init.sxcl" user-emacs-directory))
  (when (file-exists-p sxcl-init-file)
    (condition-case problem
        (sxcl-load-file sxcl-init-file)
      (error
       (display-warning 'sxcl
                        (format "While loading %s: %s\nUse sxcl -Q for a clean session."
                                sxcl-init-file (error-message-string problem)))))))

(defun sxcl-run-script ()
  "Run a source file or compiled unit.  The script controls its output."
  ;; The launcher's -- has already ended early option processing.
  (let* ((file (expand-file-name (pop command-line-args-left)))
         (*script-args* command-line-args-left))
    (setq command-line-args-left nil)
    (if (sxcl--compiled-file-p file)
        (sxcl-load-compiled-file file)
      (let ((*package* *package*) (*readtable* *readtable*))
        (sxcl-eval-string
         (with-temp-buffer
           (insert-file-contents file)
           (goto-char (point-min))
           ;; Keep the first newline and all source offsets for diagnostics.
           (when (looking-at "#!") (replace-match ";;"))
           (buffer-string))
         nil file)))))

(provide 'sxcl-entry)
