;;; sxcl-project.el --- GNU project discovery using the shared VC runtime
;; SPDX-License-Identifier: GPL-3.0-or-later

(unless (featurep 'sxcl-vc)
  (load (expand-file-name "sxcl-vc.el" sxcl-directory) nil t))
(require 'project)

(provide 'sxcl-project)
