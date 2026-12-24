;;;; Shared with SBCL. Each bit represents a situation in EVAL-WHEN.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(defpackage :phases (:use :cl) (:export :events :answer :reader-answer))
(in-package :phases)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *events* nil)
  (defun note (n) (push n *events*))
  (defun events () (reverse *events*)))

;; These helpers must be present for macro expansion and absent in a fresh
;; editor loading the compiled file. Their results go into the bytecode.
(eval-when (:compile-toplevel :execute)
  (defun offset (base n) (+ base n))
  (defmacro matrix (base)
    `(progn
       (eval-when () (note ,base))
       (eval-when (:compile-toplevel) (note ,(offset base 1)))
       (eval-when (:load-toplevel) (note ,(offset base 2)))
       (eval-when (:compile-toplevel :load-toplevel) (note ,(offset base 3)))
       (eval-when (:execute) (note ,(offset base 4)))
       (eval-when (:compile-toplevel :execute) (note ,(offset base 5)))
       (eval-when (:load-toplevel :execute) (note ,(offset base 6)))
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (note ,(offset base 7)))))
  (defmacro define-answer ((name form) &environment env)
    (multiple-value-bind (result expanded) (macroexpand form env)
      (unless expanded (error "Missing local macro"))
      `(defun ,name () ,result))))

(matrix 0)
(eval-when (:compile-toplevel :load-toplevel :execute) (matrix 10))
(eval-when (:compile-toplevel) (matrix 20))
(eval-when (:load-toplevel) (matrix 30))
(eval-when (:execute) (matrix 40))

(macrolet ((double (x) (list '+ x x))
           (twice (x) (list 'double x)))
  (define-answer (answer (twice 21))))

(eval-when (:compile-toplevel :execute)
  (setq *readtable* (copy-readtable))
  (set-macro-character #\@
    (lambda (stream char)
      (declare (ignore char))
      (note 50)
      (list '+ (read stream t nil t) (read stream t nil t)))))

#| Syntax inside #| nested comments |# should not matter: ( " |#
(locally
  (symbol-macrolet ((offsets #(#O10 #| middle |# 24 #| end |#)))
    (defun reader-answer ()
      (destructuring-bind ((a . b) &optional ((c d) (list a b)) &aux (n (+ c d)))
          '((#X0F . #B11))
        @n (aref offsets (if (char= #\Space #\ ) 1 0))))))
