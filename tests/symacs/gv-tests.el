;;; gv-tests.el --- Generalized variable expansion checks  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-cell-at (vector index) (aref vector index))
(gv-define-setter sxcl-cell-at (new vector index)
  (list 'aset vector index new))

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
  (let ((v (vector nil)) (reads 0) (misses 0))
    (dotimes (i 3)
      (with-memoization (aref v (progn (setq reads (1+ reads)) 0))
        (setq misses (1+ misses))
        (and (> i 0) 42)))
    (prin1 (list v reads misses))
    (terpri))
  (let ((x 0) (v (vector 2 8)) (hits 0))
    (list (mapcar #'booleanp '(nil t 1 0 () (nil) :false))
          (setf (if (progn (setq hits (1+ hits)) nil)
                    (aref v (error "inactive place")) x)
                (progn (setq hits (1+ hits)) 8))
          x hits
          (setf (sxcl-plus-one x) 7) x
          (setf (sxcl-plus-one (aref v (progn (setq hits (1+ hits)) 1)))
                (progn (setq hits (1+ hits)) 13))
          (aref v 1) hits
          (setf (sxcl-cell-at v (progn (setq hits (1+ hits)) 0))
                (progn (setq hits (1+ hits)) 42))
          (aref v 0) hits
          (setf (sxcl-plus-one (sxcl-plus-one x)) 10) x)))

(defun sxcl-test-gv ()
  (prin1 (sxcl-check-gv))
  (terpri)
  (byte-compile 'sxcl-check-gv)
  (prin1 (sxcl-check-gv))
  (terpri))
