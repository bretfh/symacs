;;; sxcl-evil.el --- Load upstream Evil on native SXCL keymaps
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-enable-evil (directory)
  "Enable Evil from DIRECTORY prepared by cl-port/stage-evil."
  (interactive "DStaged Evil sources: ")
  (unless (file-readable-p (expand-file-name "evil.el" directory))
    (error "Run cl-port/stage-evil in the requested directory first"))
  (add-to-list 'load-path (expand-file-name directory))
  (require 'macroexp)
  (require 'cl-generic)
  (require 'button)
  (require 'ring)
  (require 'tabulated-list)
  (autoload 'defadvice "advice" nil nil 'macro)
  (autoload 'define-inline "inline" nil nil 'macro)
  (autoload 'define-button-type "button")
  (autoload 'rx "rx" nil nil 'macro)
  (autoload 'rx-define "rx" nil nil 'macro)
  (autoload 'tool-bar-local-item "tool-bar")
  (autoload 'tool-bar-local-item-from-menu "tool-bar")
  ;; Evil rewrites the first cons of a GNU keymap. Native maps store the
  ;; same prompt separately. Install before any auxiliary maps are built.
  (eval-after-load 'evil-common
    '(advice-add 'evil-set-keymap-prompt :override 'set-keymap-prompt))
  ;; Harbor already supplies a distinct Escape event.
  (setq evil-intercept-esc nil)
  (require 'evil)
  (evil-mode 1))

(provide 'sxcl-evil)
