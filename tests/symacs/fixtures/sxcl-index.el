;;; sxcl-index.el --- Browse the running compiler with Magit sections
;; SPDX-License-Identifier: GPL-3.0-or-later

(sxcl--prepare-extension)
(unless (featurep 'sxcl-tower)
  (load (expand-file-name "tower.el" (file-name-directory load-file-name)) nil t))
(require 'magit-section)

(defun sxcl-index-visit ()
  "Toggle a compiler stage or open the definition at point."
  (interactive)
  (if (get-text-property (line-beginning-position) 'sxcl-source)
      (sxcl-tower-visit)
    (call-interactively 'magit-section-toggle)))

(defun sxcl-compiler-index ()
  "Browse the running compiler. TAB folds a stage and RET follows a source row."
  (interactive)
  (switch-to-buffer (get-buffer-create "*SXCL Compiler*"))
  (magit-section-mode)
  (setq default-directory sxcl-directory mode-name "SXCL Compiler")
  (setq-local sxcl-left-fringe-width 14)
  (setq-local sxcl-left-fringe-action 'magit-section-toggle)
  (let ((map (make-sparse-keymap)))
    (set-keymap-parents map (list magit-section-mode-map))
    (define-key map "\r" 'sxcl-index-visit)
    (define-key map [return] 'sxcl-index-visit)
    (define-key map "q" 'quit-window)
    (use-local-map map))
  (let ((inhibit-read-only t))
    (erase-buffer)
    (magit-insert-section (compiler)
      (insert "TAB fold stage    RET visit definition    q quit\n\n")
      (dolist (stage sxcl-tower-stages)
        (magit-insert-section (stage (car stage))
          (magit-insert-heading (propertize (car stage) 'face 'font-lock-function-name-face))
          (sxcl-tower-rows stage "   "))))
    (magit-section-show magit-root-section)
    (goto-char (point-min))
    (forward-line 2)
    (set-buffer-modified-p nil)))

(provide 'sxcl-index)
