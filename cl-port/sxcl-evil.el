;;; sxcl-evil.el --- Load upstream Evil on native SXCL keymaps
;; SPDX-License-Identifier: GPL-3.0-or-later

(sxcl--prepare-extension "SXCL_EVIL_DIR")
(require 'button)
(require 'ring)
(require 'tabulated-list)
(autoload 'defadvice "advice" nil nil 'macro)
;; Evil edits the first cons of a GNU keymap. Native maps store a prompt
;; separately. Install before Evil creates its first auxiliary keymap.
(eval-after-load 'evil-common
  '(advice-add 'evil-set-keymap-prompt :override 'set-keymap-prompt))
;; Harbor sends decoded Escape events.
(setq evil-intercept-esc nil)
(require 'evil)
(provide 'sxcl-evil)
