;;; sxcl-org.el --- Org on the editor's native outline and overlay machinery
;; SPDX-License-Identifier: GPL-3.0-or-later

(sxcl--prepare-extension)
(let ((root (expand-file-name "org-runtime" (getenv "SXCL_BUILD_ROOT"))))
  (add-to-list 'load-path (expand-file-name "gnu" root))
  (add-to-list 'load-path (expand-file-name "org" root)))

;; GNU Outline splices list keymaps to flatten three menus. Native maps
;; can share the actual submaps directly.
(defvar outline-minor-mode-menu-bar-map (make-sparse-keymap))
(eval-after-load 'outline
  '(define-key outline-minor-mode-menu-bar-map [outline]
     (cons "Outline" outline-mode-menu-bar-map)))

(define-error 'treesit-error "Tree-sitter error")
(defun treesit-available-p () "Return nil on builds without a Tree-sitter runtime." nil)
(define-error 'iter-end-of-sequence "End of iterator")
(autoload 'define-short-documentation-group "shortdoc" nil nil 'macro)
(autoload 'defadvice "advice" nil nil 'macro)

;; Pick native overlays and avoid starting optional link packages or
;; persisting parser state on the first visit.
(defvar org-fold-core-style 'overlays)
(defvar org-element-use-cache nil)
(defvar org-modules nil)
(defvar org-persist--disable-when-emacs-Q nil)
(defvar org-persist-directory (expand-file-name "org-persist/" user-emacs-directory))
;; These sources allocate hundreds of MB of short-lived forms. Avoid
;; tracing the editor heap every 500 KB during the initial load.
(let ((gc-cons-threshold (max gc-cons-threshold (* 8 1024 1024))))
  (require 'button)
  (require 'ring)
  (require 'tabulated-list)
  (require 'kinsoku)
  (require 'org-loaddefs)
  (require 'org-faces)
  (require 'org))
(provide 'sxcl-org)
