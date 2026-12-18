;;; lazy-marker.el --- Save a first observation and a live marker  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'sxcl)
(require 'thunk)
(require 'ring)

(defun sxcl-lazy-marker (marker)
  "Return an SXCL function giving MARKER's first observed and current positions."
  (thunk-let ((first-position (marker-position marker)))
    (sxcl (lambda ()
            (values first-position (elisp:marker-position marker))))))

(defun sxcl-lazy-marker-demo ()
  "Keep a callback in a GNU ring and force its Elisp thunk from SXCL."
  (with-temp-buffer
    (insert "abc")
    (let ((history (make-ring 2)))
      (ring-insert history (sxcl-lazy-marker (point-marker)))
      (garbage-collect)
      (goto-char (point-min))
      (insert "X")
      (let ((before (sxcl (multiple-value-list
                           (funcall (elisp:ring-ref history 0))))))
        (insert "Y")
        (garbage-collect)
        (list before
              (sxcl (multiple-value-list (funcall (elisp:ring-ref history 0))))
              (buffer-string))))))

(defun sxcl-test-lazy-marker ()
  (let ((result (sxcl-lazy-marker-demo)))
    (unless (equal result '((5 5) (5 6) "XYabc"))
      (error "Unexpected marker observations %S" result))
    (prin1 result)
    (terpri)))
