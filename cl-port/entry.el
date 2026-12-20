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
                                sxcl-init-file (error-message-string problem))))))
  (sxcl-start-session))

(defun sxcl--decode-argument (argument)
  (decode-coding-string argument (sxcl--file-coding)))

(defun sxcl-run-project ()
  "Open only the project explicitly named by --project."
  (let ((path (sxcl--decode-argument (getenv "SXCL_PROJECT_FILE"))))
    (setenv "SXCL_PROJECT_FILE" nil)
    (sxcl-open-project path)))

(defun sxcl-run-expression ()
  "Read the launcher's UTF-8 CL expression and print all its values."
  (let ((terminal-coding-system (sxcl--file-coding)))
    (princ (sxcl-format-values
            (sxcl-eval-string (sxcl--decode-argument (getenv "SXCL_INPUT")) nil nil nil t)))
    (terpri)))

(defun sxcl-run-script ()
  "Run a source file or compiled unit.  The script controls its output."
  ;; The launcher's -- has already ended early option processing.
  (let* ((file (expand-file-name (pop command-line-args-left)))
         (terminal-coding-system (sxcl--file-coding))
         (*script-args* (mapcar 'sxcl--decode-argument command-line-args-left)))
    (setq command-line-args-left nil)
    (if (sxcl--compiled-file-p file)
        (sxcl-load-compiled-file file)
      (let ((*package* *package*) (*readtable* *readtable*))
        (sxcl-eval-string
         (with-temp-buffer
           (insert (sxcl--file-input file))
           (goto-char (point-min))
           ;; Keep the first newline and all source offsets for diagnostics.
           (when (looking-at "#!") (replace-match ";;"))
           (buffer-string))
         nil file)))))

(provide 'sxcl-entry)
