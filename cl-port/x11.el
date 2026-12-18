;;; x11.el --- Native frame defaults for the SXCL launcher
;; SPDX-License-Identifier: GPL-3.0-or-later

;; These are normal SXEmacs faces. Font lock, extents and the redisplay
;; engine select the face and lay out each run, including the minibuffer.
(defun sxcl-frame-faces (frame)
  (when (eq (frame-type frame) 'x)
    ;; Take the cyan, silver and black from the original X11 frames.
    (dolist (spec '((default "#efefed" "#020405")
                    (text-cursor "#000000" "#ff6161")
                    (zmacs-region "#ffffff" "#214d79")
                    (highlight "#ffffff" "#154655")
                    (isearch "#000000" "#ffcc33")
                    (modeline "#171717" "#d9d9d9")
                    (modeline-buffer-id "#36eeee" "#020405")
                    (modeline-mousable "#770000")
                    (modeline-mousable-minor-mode "#085828")
                    (font-lock-comment-face "#45c6ca")
                    (font-lock-doc-string-face "#a7e8a1")
                    (font-lock-string-face "#a7e8a1")
                    (font-lock-function-name-face "#ffcf55")
                    (font-lock-variable-name-face "#88d8ff")
                    (font-lock-keyword-face "#ff95dd")
                    (font-lock-builtin-face "#dab4ff")
                    (font-lock-constant-face "#ffa985")
                    (font-lock-type-face "#72d9ff")
                    (font-lock-reference-face "#72d9ff")))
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
                         nil toolbar-vector-info)
                   (current-buffer))))

(defun sxcl-frame-modeline ()
  ;; Keep the original clickable extents and mode menus. The old
  ;; fixed-width identification took 26 columns even on a 40-column split.
  (setq-default
   modeline-buffer-identification
   (list (cons modeline-buffer-id-left-extent " ")
         (cons modeline-buffer-id-right-extent "%b "))
   modeline-format
   (list "" (cons modeline-modified-extent "%*%+") " "
         (cons modeline-buffer-id-extent 'modeline-buffer-identification)
         " L%l C%c  " (cons -3 "%p") "  %[("
         (cons modeline-minor-mode-extent (list "" 'mode-name 'minor-mode-alist))
         (cons modeline-narrowed-extent "%n") 'modeline-process ")%] "
         'global-mode-string "%-")))

(when (eq (frame-type) 'x)
  (setq frame-title-format "%b  -  SXCL")
  ;; Use the same setters as Options so its checkmarks track the frame.
  (customize-set-variable 'toolbar-captioned-p nil)
  (customize-set-variable 'gutter-buffers-tab-visible-p nil)
  (set-specifier horizontal-scrollbar-visible-p nil)
  (when (and (fboundp 'accelerate-menu) (not (lookup-key global-map [f10])))
    (define-key global-map [f10] 'accelerate-menu))
  (sxcl-frame-modeline)
  (sxcl-frame-faces (selected-frame))
  (add-hook 'create-frame-hook 'sxcl-frame-faces)
  (add-hook 'sxcl-mode-hook 'sxcl-frame-toolbar)
  (require 'mwheel)
  (setq mwheel-scroll-amount '(3 . 1)
        mwheel-follow-mouse t)
  (mwheel-install))
