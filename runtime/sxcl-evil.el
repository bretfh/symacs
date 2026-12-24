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
;; Inactive marks still have a position. GNU Evil uses mark-marker both
;; for moving them and for remembering the bounds of a linewise paste.
(defvar transient-mark-mode zmacs-regions)
(defvar mark-active nil)
(defvar deactivate-mark nil)
(unless (fboundp 'transient-mark-mode)
  (defun transient-mark-mode (&optional arg)
    "Use active regions in this buffer when ARG is positive."
    (interactive "P")
    (setq-local transient-mark-mode
                (if arg (> (prefix-numeric-value arg) 0)
                  (not transient-mark-mode)))
    (unless transient-mark-mode (deactivate-mark))
    (setq-local zmacs-regions transient-mark-mode)))

(defun sxcl-evil--with-mark (function &rest args)
  "Let FUNCTION use the mark without activating a visible region."
  (let ((zmacs-regions nil))
    (apply function args)))

(dolist (function '(evil-move-mark evil-exchange-point-and-mark
                    evil-yank-line-handler evil-yank-block-handler))
  (advice-add function :around #'sxcl-evil--with-mark))

(defun sxcl-evil--filename ()
  "Find a filename at point, including at the start of the last line."
  (or (thing-at-point 'filename)
      ;; The GNU thing-at-point regexp can miss the boundary in a
      ;; multibyte buffer. Do not cross whitespace or quoting characters.
      (save-excursion
        (let ((chars "^ \t\r\n\"'<>[]()"))
          (skip-chars-backward chars (line-beginning-position))
          (let ((start (point)))
            (skip-chars-forward chars (line-end-position))
            (when (< start (point))
              (buffer-substring-no-properties start (point))))))))

(defun sxcl-evil-find-file ()
  "Visit a local filename at point. Fall back to FFAP for other targets."
  (interactive)
  (require 'ffap)
  (let ((name (sxcl-evil--filename)))
    (if (and name (not (ffap-file-remote-p name)) (file-regular-p name))
        (find-file name)
      (call-interactively 'find-file-at-point))))

(define-key evil-normal-state-map "gf" #'sxcl-evil-find-file)
(define-key evil-insert-state-map (kbd "C-y") #'yank)
(defvar line-move-visual nil)

(defun sxcl-evil--redo (count)
  "Reverse the last native undo in this buffer."
  (unless (and (eq last-command 'undo) (eq last-undo-buffer (current-buffer)))
    (user-error "Use C-r immediately after an undo in this buffer"))
  (let ((last-command nil)) (undo count))
  (setq this-command 'evil-redo))

(when (and (null evil-undo-system) (eq evil-redo-function 'evil--redo-placeholder))
  (setq evil-redo-function #'sxcl-evil--redo))

(defun sxcl-evil--org-keys ()
  ;; A decoded Tab event and C-i can arrive through different keymaps.
  (dolist (key (list [tab] "\t"))
    (evil-define-key* 'normal org-mode-map key #'org-cycle)
    (evil-define-key* 'motion org-mode-map key #'org-cycle)))
(eval-after-load 'org '(sxcl-evil--org-keys))

;; Personal init files often replace Evil's mode lists between loading
;; the library and enabling the mode. Restore defaults for unassigned
;; modes at that boundary, without overriding explicit state choices.
(defun sxcl-evil--section-states ()
  (dolist (mode '(magit-mode magit-section-mode magit-status-mode magit-diff-mode
                  magit-log-mode magit-revision-mode magit-refs-mode magit-process-mode
                  elpaca-ui-mode elpaca-manager-mode elpaca-log-mode))
    (unless (evil-initial-state mode)
      (evil-set-initial-state mode 'emacs))))

(sxcl-evil--section-states)
(add-hook 'evil-mode-hook #'sxcl-evil--section-states)

(provide 'sxcl-evil)
