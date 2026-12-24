;;;; directory.lisp --- Use the current Dired selection from SXCL
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :directory
  (:use :cl :editor)
  (:export :copy-paths))

(in-package :directory)

(defun copy-paths ()
  "Copy the absolute names of marked files, or the file at point, one per line."
  (interactive)
  (let* ((paths (elisp:dired-get-marked-files))
         (text (elisp:mapconcat #'identity paths (string #\newline))))
    (elisp:kill-new text)
    (values text (length paths))))
