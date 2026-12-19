;;; sxcl-completion.el --- Opt in to Orderless and Vertico
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-enable-completion (&optional directory)
  "Load the GNU clients staged by cl-port/stage-completion in DIRECTORY.
Default to the directory named by SXCL_COMPLETION_DIR."
  (interactive "DStaged completion sources: ")
  (let ((dir (or directory (getenv "SXCL_COMPLETION_DIR"))))
    (unless (and dir (file-readable-p (expand-file-name "vertico.el" dir)))
      (error "Run cl-port/stage-completion in the requested directory first"))
    (add-to-list 'load-path (expand-file-name dir)))
  (unless (fboundp 'version<)
    (load (expand-file-name "elisp-version.el" sxcl-directory) nil t))
  (require 'macroexp)
  (autoload 'define-inline "inline" nil nil 'macro)
  (autoload 'rx "rx" nil nil 'macro)
  (autoload 'rx-define "rx" nil nil 'macro)
  (autoload 'tool-bar-local-item "tool-bar")
  (autoload 'tool-bar-local-item-from-menu "tool-bar")
  (autoload 'define-button-type "button")
  (require 'cl-generic)
  (require 'nadvice)
  (require 'crm)
  (require 'orderless)
  (require 'vertico)
  (require 'vertico-directory)
  (setq completion-styles '(orderless basic)
        completion-category-defaults nil
        completion-category-overrides '((file (styles partial-completion)))
        vertico-count 10
        vertico-scroll-margin 0
        vertico-resize nil)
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
  (unless vertico-mode (vertico-mode 1)))

(let ((dir (getenv "SXCL_COMPLETION_DIR")))
  (when (and dir (not (equal dir ""))) (sxcl-enable-completion dir)))

(provide 'sxcl-completion)
