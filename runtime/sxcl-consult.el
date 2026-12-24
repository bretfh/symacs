;;; sxcl-consult.el --- Load Consult from source on the first search
;; SPDX-License-Identifier: GPL-3.0-or-later

(sxcl--prepare-extension)
(defvar recentf-mode nil)
(autoload 'split-string-shell-command "shell")
(require 'consult)

(provide 'sxcl-consult)
