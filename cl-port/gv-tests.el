;;; gv-tests.el --- Generalized variable expansion checks  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(gv-define-expander sxcl-plus-one
  (lambda (do source)
    (gv-letplace (read-value write-value) source
      (funcall do `(1+ ,read-value)
               (lambda (rhs)
                 (let ((tmp (make-symbol "value")))
                   `(let ((,tmp ,rhs))
                      ,(funcall write-value `(1- ,tmp))
                      ,tmp)))))))

(defun sxcl-check-gv ()
  (let ((x 0) (v (vector 2 8)) (hits 0))
    (list (mapcar #'booleanp '(nil t 1 0 () (nil) :false))
          (setf (sxcl-plus-one x) 7) x
          (setf (sxcl-plus-one (aref v (progn (setq hits (1+ hits)) 1)))
                (progn (setq hits (1+ hits)) 13))
          (aref v 1) hits
          (setf (sxcl-plus-one (sxcl-plus-one x)) 10) x)))

(defun sxcl-test-gv ()
  (prin1 (sxcl-check-gv))
  (terpri)
  (byte-compile 'sxcl-check-gv)
  (prin1 (sxcl-check-gv))
  (terpri))
