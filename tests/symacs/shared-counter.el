;;; shared-counter.el --- One lexical cell in both dialects  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'sxcl)

(defun sxcl-shared-counter (n)
  "Return an Elisp reader, an SXCL incrementer and an Elisp writer."
  (list (lambda () n)
        (sxcl (lambda () (values (incf n) (/ n 2))))
        (lambda (value) (setq n value))))

(defun sxcl-shared-counter-demo ()
  "Use the three functions after their defining call has returned."
  (let* ((counter (sxcl-shared-counter 39))
         (reader (car counter))
         (inc (cadr counter))
         (writer (nth 2 counter)))
    (garbage-collect)
    (list (funcall inc)
          (funcall reader)
          (sxcl (multiple-value-list (funcall inc)))
          (funcall writer 100)
          (funcall inc)
          (funcall reader))))
