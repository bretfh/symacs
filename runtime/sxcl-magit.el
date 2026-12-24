;;; sxcl-magit.el --- Load the upstream Git porcelain on first use
;; SPDX-License-Identifier: GPL-3.0-or-later

(unless (featurep 'sxcl-vc)
  (load (expand-file-name "sxcl-vc.el" sxcl-directory) nil t))
;; Never choose a GNU Emacs client from PATH to edit an SXCL commit.
(defvar with-editor-emacsclient-executable nil)
(autoload 'magit-patch "magit-patch" nil t)
(defun sxcl-magit-check-commands ()
  "Signal a missing command in the staged Magit workflow."
  (dolist (command '(magit-status magit-refresh magit-stage magit-unstage
                      magit-commit-create with-editor-finish with-editor-cancel))
    (unless (commandp command)
      (error "Magit integration requires command %s" command))))

(let ((gc-cons-threshold (max gc-cons-threshold (* 8 1024 1024))))
  (require 'button)
  (require 'ring)
  (require 'tabulated-list)
  (require 'transient)
  (require 'uniquify)
  (require 'magit))

(provide 'sxcl-magit)
