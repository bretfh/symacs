;;; sxcl-completion.el --- Opt in to Orderless and Vertico
;; SPDX-License-Identifier: GPL-3.0-or-later

(sxcl--prepare-extension "SXCL_COMPLETION_DIR")
(require 'nadvice)
(require 'crm)
(sxcl-enable-orderless)
(defface completions-annotations
  '((t (:inherit font-lock-comment-face)))
  "Secondary information alongside completion candidates."
  :group 'minibuffer)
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
(defun sxcl--vertico-enter (&optional arg)
  "Finish filtering queued input before accepting a candidate."
  (interactive "P")
  ;; The interruptible post-command refresh skips work with RET pending.
  ;; Vertico's pre-command hook also skips directory commands once there
  ;; is metadata, even in a command prompt with stale candidates.
  (vertico--update)
  (vertico-directory-enter arg))
(define-key vertico-map "\r" 'sxcl--vertico-enter)
(define-key vertico-map "\177" 'vertico-directory-delete-char)
(define-key vertico-map [(meta backspace)] 'vertico-directory-delete-word)

;; SXEmacs enters the recursive edit without a post-command hook.
;; Let the prompt appear first. A key, cancel or nested prompt may
;; supersede this request before the command loop gets back to it.
(defun sxcl--vertico-first-frame (overlay)
  (let ((window (active-minibuffer-window)))
    (when (and window (eq window (selected-window))
               (eq (window-buffer window) (current-buffer))
               (eq overlay vertico--candidates-ov)
               (eq vertico--input t))
      (vertico--exhibit))))

(defun sxcl--vertico-start ()
  (when (and (eq vertico--input t) (overlayp vertico--candidates-ov))
    (add-timeout 0.001 'sxcl--vertico-first-frame vertico--candidates-ov)))

(add-hook 'minibuffer-setup-hook 'sxcl--vertico-start t)

(provide 'sxcl-completion)
