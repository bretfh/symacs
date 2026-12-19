;;; sxcl-completion.el --- Opt in to Orderless and Vertico
;; SPDX-License-Identifier: GPL-3.0-or-later

(sxcl--prepare-extension "SXCL_COMPLETION_DIR")
(require 'nadvice)
(require 'crm)
(sxcl-enable-orderless)
(require 'vertico)
(require 'vertico-directory)
(setq vertico-count 10 vertico-scroll-margin 0 vertico-resize nil)
;; SXEmacs dispatches these keys directly instead of GNU command remapping.
(define-key vertico-map [down] 'vertico-next)
(define-key vertico-map [up] 'vertico-previous)
(define-key vertico-map "\C-n" 'vertico-next)
(define-key vertico-map "\C-p" 'vertico-previous)
(define-key vertico-map [backspace] 'vertico-directory-delete-char)
(define-key vertico-map "?" 'minibuffer-completion-help)
(define-key vertico-map "\r" 'vertico-directory-enter)
(define-key vertico-map "\177" 'vertico-directory-delete-char)
(define-key vertico-map [(meta backspace)] 'vertico-directory-delete-word)

(provide 'sxcl-completion)
