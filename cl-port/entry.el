;;; entry.el --- Public SXCL startup and script entry points
;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar *script-args* nil "Arguments following the current SXCL script.")
(defvar sxcl-init-file nil "SXCL startup file selected for this session.")

(defun sxcl-load-init ()
  "Read the interactive SXCL init file.  Never consult the current directory."
  (let* ((xdg (getenv "XDG_CONFIG_HOME"))
         (base (if (and xdg (file-name-absolute-p xdg)) xdg "~/.config")))
    (setq sxcl-init-file (expand-file-name "sxcl/init.sxcl" base))
    (when (file-exists-p sxcl-init-file)
      (condition-case problem
          (sxcl-load-file sxcl-init-file)
        (error
         (display-warning 'sxcl
                          (format "While loading %s: %s\nUse sxcl -Q for a clean session."
                                  sxcl-init-file (error-message-string problem))))))))

(defun sxcl-run-script ()
  "Run a source file or compiled unit.  The script controls its output."
  ;; The launcher's -- has already ended early option processing.
  (let* ((file (expand-file-name (pop command-line-args-left)))
         (*script-args* command-line-args-left))
    (setq command-line-args-left nil)
    (if (sxcl--compiled-file-p file)
        (sxcl-load-compiled-file file)
      (let ((*package* *package*) text start)
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (when (looking-at "#!") (forward-line 1))
          (setq start (point)
                text (buffer-substring start (point-max))))
        (sxcl-eval-string text nil file start)))))

(provide 'sxcl-entry)
