;;; sxcl-magit.el --- Load the upstream Git porcelain on first use
;; SPDX-License-Identifier: GPL-3.0-or-later

(unless (featurep 'sxcl-vc)
  (load (expand-file-name "sxcl-vc.el" sxcl-directory) nil t))
;; Never choose a GNU Emacs client from PATH to edit an SXCL commit.
(defvar with-editor-emacsclient-executable nil)
(autoload 'magit-patch "magit-patch" nil t)
(let ((gc-cons-threshold (max gc-cons-threshold (* 8 1024 1024))))
  (require 'button)
  (require 'ring)
  (require 'tabulated-list)
  (require 'transient)
  (require 'uniquify)
  ;; Keep upstream's GNU Emacs version warning in *Warnings* without
  ;; replacing the file window on the first status visit.
  (let ((display-warning-suppressed-classes
         (cons 'magit display-warning-suppressed-classes)))
    (require 'magit)))

(provide 'sxcl-magit)
