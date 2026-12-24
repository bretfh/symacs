;;; sxcl-vc.el --- Shared GNU VC environment for project and Magit
;; SPDX-License-Identifier: GPL-3.0-or-later

(sxcl--prepare-extension)
(require 'easy-mmode)
(let ((root (getenv "SXCL_BUILD_ROOT")))
  ;; Browse-url and EPA are shared by Org and VC.
  (add-to-list 'load-path (expand-file-name "org-runtime/gnu" root))
  (add-to-list 'load-path (expand-file-name "magit-runtime" root)))
(load (expand-file-name "sxcl-faces.el" sxcl-directory) nil t)

;; GNU VC builds its toolbar from the Edit menu, including in batch mode.
(defvar menu-bar-edit-menu
  (let ((map (make-sparse-keymap "Edit")))
    (define-key map [cut] '("Cut" . kill-region))
    (define-key map [copy] '("Copy" . kill-ring-save))
    (define-key map [paste] '("Paste" . yank))
    map))
(unless (lookup-key global-map [menu-bar])
  (define-key global-map [menu-bar] (make-sparse-keymap)))
(unless (lookup-key global-map [menu-bar edit])
  (define-key global-map [menu-bar edit] (cons "Edit" menu-bar-edit-menu)))

;; stage-magit ships GNU VC's Git backend. Let VC skip probing
;; unrelated backends on every visit, save and revert.
(defvar vc-handled-backends '(Git))
(defvar idle-update-delay 0.5)
(defvar mode-line-misc-info nil)
(defvar internal--daemon-sockname nil)
(defun daemonp () "SXCL runs as a standalone editor." nil)
(require 'vc-hooks)
(provide 'sxcl-vc)
