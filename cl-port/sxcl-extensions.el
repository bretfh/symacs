;;; sxcl-extensions.el --- Commands available before the first M-x
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl--extension-override (variable)
  (let ((path (and variable (getenv variable))))
    (and path (> (length path) 0) (expand-file-name path))))

(defun sxcl--prepare-extension (&optional variable)
  ;; Add GNU sources only when a package is first requested. The editor
  ;; starts without running third-party code or consulting a package manager.
  (let* ((root (or (getenv "SXCL_BUILD_ROOT")
                   (expand-file-name ".build" sxcl-directory)))
         (gnu (expand-file-name "gnu-editor" root))
         (override (sxcl--extension-override variable)))
    (when (file-directory-p gnu) (add-to-list 'load-path gnu))
    (add-to-list 'load-path (expand-file-name "vendor" sxcl-directory))
    (when override (add-to-list 'load-path override)))
  (unless (fboundp 'version<)
    (load (expand-file-name "elisp-version.el" sxcl-directory) nil t))
  (require 'macroexp)
  (autoload 'define-inline "inline" nil nil 'macro)
  (autoload 'rx "rx" nil nil 'macro)
  (autoload 'rx-define "rx" nil nil 'macro)
  (autoload 'tool-bar-local-item "tool-bar")
  (autoload 'tool-bar-local-item-from-menu "tool-bar")
  (autoload 'define-button-type "button")
  (autoload 'thing-at-point "thingatpt")
  (autoload 'bounds-of-thing-at-point "thingatpt")
  (require 'cl-generic))

(defun sxcl-enable-orderless ()
  "Match space-separated completion patterns in any order."
  (interactive)
  (unless (featurep 'orderless)
    (sxcl--prepare-extension "SXCL_COMPLETION_DIR")
    (require 'orderless))
  (setq completion-styles '(orderless basic)
        completion-category-defaults nil
        completion-category-overrides '((file (styles partial-completion)))))

(defun sxcl-enable-completion ()
  "Enable Vertico and Orderless in the minibuffer."
  (interactive)
  (vertico-mode 1)
  (sxcl-enable-orderless))

(defun sxcl-enable-evil ()
  "Enable modal editing in the editor."
  (interactive)
  (evil-mode 1))

(let ((evil (expand-file-name "sxcl-evil" sxcl-directory))
      (dirvish (expand-file-name "sxcl-dirvish" sxcl-directory)))
  (autoload 'evil-mode evil "Toggle modal editing globally." t)
  (autoload 'evil-local-mode evil "Toggle modal editing in this buffer." t)
  (autoload 'vertico-mode (expand-file-name "sxcl-completion" sxcl-directory)
    "Toggle vertical minibuffer completion." t)
  (autoload 'dirvish dirvish "Browse a directory in Dirvish." t)
  (autoload 'dirvish-dwim dirvish "Browse a directory in the current window." t)
  (autoload 'dirvish-override-dired-mode dirvish "Toggle Dirvish for Dired visits." t)
  (autoload 'sxcl-tower (expand-file-name "tower" sxcl-directory)
    "Visit the running compiler and follow its source links." t))

(dolist (fn '(define-fringe-bitmap fringe-bitmap-p destroy-fringe-bitmap))
  (autoload fn (expand-file-name "sxcl-fringe" sxcl-directory)))

(let ((consult (expand-file-name "sxcl-consult" sxcl-directory)))
  (autoload 'consult-line consult "Preview and select a line in the current buffer." t)
  (autoload 'consult-line-multi consult "Search across the project's live buffers." t)
  (autoload 'consult-buffer consult "Preview and switch buffers." t)
  (autoload 'consult-find consult "Find files by name in the project or directory." t)
  (autoload 'consult-git-grep consult "Search tracked files with Git." t)
  (autoload 'consult-ripgrep consult "Search file contents with ripgrep." t))
(autoload 'project-current (expand-file-name "sxcl-project" sxcl-directory))

(autoload 'magit-status (expand-file-name "sxcl-magit" sxcl-directory)
  "Show Git status for the current repository." t)

(autoload 'sxcl-compiler-index (expand-file-name "sxcl-index" sxcl-directory)
  "Browse the compiler by stage using Magit sections." t)

(autoload 'sxcl-dispatch (expand-file-name "sxcl-transient" sxcl-directory)
  "Open the SXCL evaluation and compiler menu." t)

(autoload 'org-mode (expand-file-name "sxcl-org" sxcl-directory)
  "Edit outlines and TODO headings in Org." t)
(add-to-list 'auto-mode-alist '("\\.org\\'" . org-mode))

(provide 'sxcl-extensions)
