;;; sxcl-faces.el --- Buffer-specific face choices for the Harbor view
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun define-obsolete-face-alias (obsolete-face current-face when)
  (put obsolete-face 'face-alias current-face)
  (put obsolete-face 'byte-obsolete-face (list current-face when))
  obsolete-face)

(defvar-local face-remapping-alist nil)

(defun face-remap-add-relative (face &rest specs)
  "Display FACE using SPECS before its base face in the current buffer.
Return a cookie for removing just this remapping."
  (let ((entry (assq face face-remapping-alist)))
    (unless entry
      (setq entry (list face face))
      (push entry face-remapping-alist))
    (setcdr entry (cons specs (cdr entry)))
    (cons face specs)))

(defun face-remap-remove-relative (cookie)
  "Undo the buffer-local remapping recorded by COOKIE."
  (let ((entry (assq (car cookie) face-remapping-alist)))
    (when (and entry (memq (cdr cookie) (cdr entry)))
      (setcdr entry (delq (cdr cookie) (cdr entry)))
      (unless (cddr entry)
        (setq face-remapping-alist (delq entry face-remapping-alist)))
      t)))

(provide 'sxcl-faces)
