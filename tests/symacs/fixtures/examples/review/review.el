;;; review.el --- Load the two compiled libraries from this installation
;; SPDX-License-Identifier: GPL-3.0-or-later
(let ((root (file-name-directory load-file-name)))
  (load (expand-file-name "packages/activate.el" root) nil t t)
  (sxcl-load-system (expand-file-name "cl" root)))
