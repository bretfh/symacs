;;; extension-tests.el --- Discover and invoke shipped commands at startup
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Use the lookup table and predicate read-extended-command uses. Do not
;; load a package first, even when checking the installed editor from /tmp.
(load (expand-file-name "native.el" sxcl-directory) nil t)
(dolist (package '(evil vertico orderless dirvish org sxcl-tower))
  (when (featurep package) (error "Loaded %S before M-x" package)))
(dolist (name '("evil-mode" "evil-local-mode" "vertico-mode" "sxcl-enable-orderless"
                "sxcl-enable-completion" "sxcl-enable-evil" "dirvish" "dirvish-dwim"
                "dirvish-override-dired-mode" "sxcl-tower" "org-mode" "dired" "dired-jump"))
  (unless (member name (all-completions name obarray 'commandp))
    (error "Missing M-x %s" name)))

(switch-to-buffer "Editor fixture")
(command-execute 'evil-mode)
(unless (and evil-mode (eq evil-state 'normal) (commandp 'evil-mode))
  (error "Evil did not install a toggleable command"))
(command-execute 'evil-mode)
(when evil-mode (error "Evil stayed enabled"))
(command-execute 'sxcl-enable-orderless)
(unless (and (eq 'orderless (car completion-styles)) (not (featurep 'vertico)))
  (error "Orderless did not load independently"))
(command-execute 'vertico-mode)
(unless vertico-mode (error "Vertico did not start"))
(command-execute 'vertico-mode)
(when vertico-mode (error "Vertico stayed enabled"))
;; Walk the entire table again, including newly advised commands.
(unless (member "evil-mode" (all-completions "" obarray 'commandp))
  (error "Evil disappeared after loading"))
(setq default-directory (file-name-as-directory sxcl-directory))
(command-execute 'dirvish)
(unless (and (eq major-mode 'dired-mode) (dirvish-p (dirvish-curr))
             (eq (key-binding "q") 'dirvish-quit) (not dirvish-override-dired-mode))
  (error "Expected a local Dirvish session"))
(princ "M-x discovers bundled commands, toggles Evil and Vertico, and visits Dirvish.\n")
