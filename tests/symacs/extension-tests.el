;;; extension-tests.el --- Discover and invoke shipped commands at startup
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Use the lookup table and predicate read-extended-command uses. Do not
;; load a package first, even when checking the installed editor from /tmp.
(load (expand-file-name "native.el" sxcl-directory) nil t)
(unless (and (stringp user-login-name) (boundp 'completion-at-point-functions))
  (error "Missing login or completion variables at editor startup"))
(dolist (package '(consult evil vertico orderless dirvish org transient magit magit-section sxcl-tower))
  (when (featurep package) (error "Loaded %S before M-x" package)))
(dolist (name '("consult-line" "consult-line-multi" "consult-buffer"
                "consult-find" "consult-git-grep" "consult-ripgrep"
                "evil-mode" "evil-local-mode" "vertico-mode" "sxcl-enable-orderless"
                "sxcl-enable-completion" "sxcl-enable-evil" "sxcl-enable-elpaca" "dirvish" "dirvish-dwim"
                "sxcl-disassemble" "sxcl-show-trace" "sxcl-pprint-last-sexp" "sxcl-trace-function" "sxcl-untrace-function"
                "dirvish-override-dired-mode" "sxcl-inspect-dispatch" "sxcl-dispatch" "magit-status" "org-mode" "dired" "dired-jump"))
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

;; Run the upstream prefix after other packages have installed advice.
;; A batch stream has very little room. Growing this menu must never
;; delete the window that will evaluate the chosen suffix.
(switch-to-buffer "Dispatch.lisp")
(sxcl-mode)
(insert "(values (+ 40 2) 1/3)")
(let ((source (selected-window)) (previous (key-binding "e")))
  (command-execute 'sxcl-dispatch)
  (unless (and (featurep 'transient) (window-live-p source)
               (eq (key-binding "e") 'sxcl-dispatch-values)
               (window-live-p transient--window))
    (error "Transient did not install its temporary maps"))
  (execute-kbd-macro "q")
  (unless (and (eq (selected-window) source) (eq previous (key-binding "e"))
               (not (window-live-p transient--window)))
    (error "Transient did not restore the editor on quit"))
  (command-execute 'sxcl-dispatch)
  (execute-kbd-macro "-ce")
  (unless (and (eq previous (key-binding "e")) (not transient--prefix)
               (buffer-live-p sxcl-values-buffer)
               (with-current-buffer sxcl-values-buffer
                 (and sxcl-values-compiled
                      (equal (mapcar #'prin1-to-string sxcl-values-objects)
                             '("42" "1/3")))))
    (error "Transient did not deliver compiled values")))
(princ "Transient restored keys and sent compiled SXCL values to the editor.\n")

(dolist (name '(sxcl-tower sxcl-compiler-index sxcl-remember-location
                sxcl-return-to-location sxcl-open-project sxcl-load-asd))
  (when (fboundp name) (error "Unexpected demo or prototype in editor: %s" name)))
(unless (equal (sxcl-eval-string "(list (find-package :asdf) (find-package :uiop))")
               '((nil nil)))
  (error "Local stubs occupied upstream package names"))
