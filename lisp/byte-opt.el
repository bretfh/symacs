;;; byte-opt.el --- Load the native byte compiler optimizer
;; SPDX-License-Identifier: GPL-3.0-or-later

;; GNU clients require byte-opt for the optimizer's function properties.
(require 'bytecomp)
(unless (featurep 'byte-opt)
  (load "byte-optimize" nil t))

;;; byte-opt.el ends here
