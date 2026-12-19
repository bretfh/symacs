;;;; An optional CL client of Alexandria and the running editor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(defpackage :trail-demo
  (:use :cl :editor)
  (:export :remember :visit))

(in-package :trail-demo)

(alexandria:define-constant +capacity+ 4)
(defvar *places* nil)

(defun remember (&optional (label (alexandria:required-argument 'label)))
  (interactive "sLabel: ")
  (unless (typep label 'alexandria:string-designator)
    (error "Expected a string designator"))
  (let ((places (or *places* (make-array +capacity+ :adjustable t :fill-pointer 0))))
    (vector-push-extend (cons label (point-marker)) places)
    ;; Keep an independent vector and the original live markers.
    (setq *places* (alexandria:copy-array places))))

(defun visit ()
  (interactive)
  (alexandria:if-let (places *places*)
    (alexandria:when-let* ((entry (and (plusp (length places)) (vector-pop places)))
                           (position (cdr entry))
                           (buffer (marker-buffer position)))
      (switch-to-buffer buffer)
      (goto-char position)
      (car entry))
    :empty))
