;;; sxcl-elpaca.el --- Use an explicit Elpaca source installation -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar sxcl-elpaca-directory nil
  "Private Elpaca tree created by stage-elpaca or install-elisp.")
(defvar sxcl-elpaca-local-orders nil
  "Additional local file recipes offered by elpaca-try.")
(defvar sxcl-elpaca-init-orders nil
  "File recipes already requested by the init file.")

(defun sxcl-elpaca--file-menu (request &optional item)
  "Serve local file recipes, including single package dependency lookups."
  (when (eq request 'index)
    (let ((orders (append sxcl-elpaca-init-orders sxcl-elpaca-local-orders)))
      (if item
          (let ((order (assq item orders)))
            (and order (sxcl-elpaca--entry order)))
        (mapcar (lambda (order) (cons (car order) (sxcl-elpaca--entry order))) orders)))))

(defun sxcl-elpaca--entry (order)
  (list :source (if (memq order sxcl-elpaca-init-orders) "Init file" "Local")
        :description (file-name-nondirectory (plist-get (cdr order) :main))
        :recipe (cdr order)))

(defun sxcl-elpaca--menus ()
  ;; Elpaca excludes queued packages from elpaca-try. Do not restrict
  ;; completion to the same declarations that were queued at startup.
  (let ((menus (list 'sxcl-elpaca--file-menu)))
    (dolist (entry '(("melpa.eld" elpaca-menu-melpa "elpaca-menu-melpa")
                     ("gnu-elpa.eld" elpaca-menu-gnu-elpa "elpaca-menu-elpa")
                     ("nongnu-elpa.eld" elpaca-menu-nongnu-elpa "elpaca-menu-elpa")))
      (when (file-readable-p (expand-file-name (car entry) elpaca-cache-directory))
        (autoload (cadr entry) (caddr entry))
        (push (cadr entry) menus)))
    (nreverse menus)))

;; GNU tabulated-list passes a sixth argument to retain the full text
;; of truncated cells. The native five-argument primitive handles width.
(defun sxcl-elpaca--column (original text end &optional start padding ellipsis tooltip)
  (let ((label (funcall original text end start padding ellipsis)))
    (if (and tooltip ellipsis (> (string-width text) end) (> (length label) 0))
        (propertize label 'help-echo text)
      label)))

(eval-after-load 'elpaca-ui
  '(advice-add 'truncate-string-to-width :around #'sxcl-elpaca--column))

(defun sxcl-enable-elpaca (&optional directory)
  "Load a staged Elpaca installation from DIRECTORY.
Offer local recipes and existing package indexes without fetching on startup."
  (interactive)
  (let* ((root (file-name-as-directory
                (expand-file-name (or directory sxcl-elpaca-directory
                                      (expand-file-name "elpaca/" user-emacs-directory)))))
         (src (expand-file-name "sources/elpaca/" root)))
    (unless (file-readable-p (expand-file-name "elpaca.el" src))
      (user-error "Stage Elpaca in %s with tools/stage-elpaca" src))
    (when (and (featurep 'elpaca)
               (not (file-equal-p root elpaca-directory)))
      (error "Elpaca already uses %s" elpaca-directory))
    (sxcl--prepare-extension)
    ;; URL and the other shared GNU libraries are staged alongside Org.
    (add-to-list 'load-path (expand-file-name "org-runtime/gnu" (getenv "SXCL_BUILD_ROOT")))
    (require 'button)
    (require 'ring)
    (require 'tabulated-list)
    (setq sxcl-elpaca-directory root
          elpaca-directory root
          elpaca-sources-directory (expand-file-name "sources/" root)
          elpaca-builds-directory (expand-file-name "builds/" root)
          elpaca-cache-directory (expand-file-name "cache/" root))
    (add-to-list 'load-path src)
    (add-to-list 'load-path (expand-file-name "extensions/" src))
    ;; The bootstrap and UI staging in stage-elpaca target the 0.12 installer.
    (defvar elpaca-installer-version 0.12)
    (require 'elpaca)
    ;; SXCL has no GNU startup buffer selector. Keep interactive log queries.
    (remove-hook 'elpaca-log-functions 'elpaca-log-initial-queues)
    ;; A GNU Emacs release number is not a dependency we can install.
    (add-to-list 'elpaca-ignored-dependencies 'emacs)
    (setq elpaca-menu-functions (sxcl-elpaca--menus))
    (defvar elpaca-manager-default-search-query "#unique #installed")
    (autoload 'elpaca-manager "elpaca-manager" nil t)
    (autoload 'elpaca-log "elpaca-log" nil t)))

(defun sxcl-enable-elpaca-use-package ()
  "Enable upstream use-package and its Elpaca integration."
  (interactive)
  (unless (featurep 'elpaca) (sxcl-enable-elpaca))
  ;; GNU :bind declarations expect M-g to be a prefix. Only convert
  ;; the stock SXEmacs binding when opting into use-package.
  (let ((map (current-global-map)))
    (when (eq (lookup-key map (kbd "M-g")) 'goto-line)
      (let ((prefix (make-sparse-keymap)))
        (define-key prefix (kbd "g") #'goto-line)
        (define-key prefix (kbd "M-g") #'goto-line)
        (define-key map (kbd "M-g") prefix))))
  (require 'use-package)
  (require 'elpaca-use-package)
  (elpaca-use-package-mode 1))

(provide 'sxcl-elpaca)
