;;; x11.el --- Native frame defaults for the SXCL launcher
;; SPDX-License-Identifier: GPL-3.0-or-later

;; These are normal SXEmacs faces. Font lock, extents and the redisplay
;; engine select the face and lay out each run, including the minibuffer.
(defun sxcl-frame-faces (frame)
  (when (eq (frame-type frame) 'x)
    (dolist (spec '((default "#e0e4ed" "#151923")
                    (text-cursor "#151923" "#84e1c4")
                    (zmacs-region "#ffffff" "#394e6d")
                    (highlight "#ffffff" "#334059")
                    (isearch "#151923" "#f6c177")
                    (modeline "#d7e1ec" "#313b50")
                    (modeline-buffer-id "#dfeaf6")
                    (modeline-mousable "#92e3cd")
                    (modeline-mousable-minor-mode "#adc6fa")
                    (font-lock-comment-face "#94a8ba")
                    (font-lock-doc-string-face "#c9d89a")
                    (font-lock-string-face "#c9d89a")
                    (font-lock-function-name-face "#84e1c4")
                    (font-lock-variable-name-face "#f6c177")
                    (font-lock-keyword-face "#a6baff")
                    (font-lock-builtin-face "#c6a9f5")
                    (font-lock-constant-face "#f1a8bc")
                    (font-lock-type-face "#8acfe3")
                    (font-lock-reference-face "#8acfe3")))
      (when (find-face (car spec))
        (set-face-foreground (car spec) (cadr spec) frame)
        (when (nth 2 spec) (set-face-background (car spec) (nth 2 spec) frame))))))

(defun sxcl-frame-toolbar ()
  ;; The original icons are live toolbar buttons, local to SXCL buffers.
  (when (and (featurep 'toolbar) (boundp 'toolbar-vector-open))
    (set-specifier default-toolbar
                   (list toolbar-vector-open toolbar-vector-dired toolbar-vector-save
                         toolbar-vector-cut toolbar-vector-copy toolbar-vector-paste
                         toolbar-vector-undo toolbar-vector-replace
                         [toolbar-compile-icon sxcl-compile-defun t "Compile this SXCL definition"]
                         [toolbar-debug-icon sxcl-debug-defun t "Debug this SXCL definition"]
                         toolbar-vector-info)
                   (current-buffer))))

(when (eq (frame-type) 'x)
  (setq frame-title-format "SXCL  /  %b")
  (sxcl-frame-faces (selected-frame))
  (add-hook 'create-frame-hook 'sxcl-frame-faces)
  (add-hook 'sxcl-mode-hook 'sxcl-frame-toolbar))
