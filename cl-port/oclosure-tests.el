;;; oclosure-tests.el --- Exercise callable objects -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'cl-lib)
(require 'oclosure)

(oclosure-define (sxcl-count (:predicate sxcl-count-p))
  "A function with a name and a counter."
  label (count :mutable t))

(oclosure-define (sxcl-derived (:parent sxcl-count)) limit)
(oclosure-define (sxcl-no-next))

(defun sxcl-make-count (initial step)
  (let ((order nil))
    (let ((f (oclosure-lambda (sxcl-derived
                               (count (progn (push 'count order) initial))
                               (label (progn (push 'label order) "demo")))
                 (&optional change)
               (setq count (+ count (or change step)))
               (lambda () count))))
      (list f order))))

(defun sxcl-test-oclosure ()
  (let* ((pair (sxcl-make-count 1 2))
         (a (car pair))
         (b (car (sxcl-make-count 5 4)))
         (read-a (funcall a))
         (marker (oclosure-lambda (sxcl-no-next) (&rest args) (length args))))
    (garbage-collect)
    (prin1 (list (cadr pair) (functionp a) (oclosure-type a)
                 (oclosure-type marker) (oclosure-type 'ignore)
                 (oclosure-type (lambda () 0)) (oclosure-type 12)
                 (and (sxcl-count-p a) t) (sxcl-count-p marker)
                 (sxcl-count--label a) (sxcl-derived--limit a)
                 (funcall read-a) (sxcl-derived--count a)
                 (funcall (funcall b)) (apply marker '(x y z))))
    (terpri)
    (setf (sxcl-count--count a) 30)
    (garbage-collect)
    (prin1 (list (funcall read-a) (funcall (funcall a 4))
                 (sxcl-count--count a) (sxcl-count--count b)
                 (condition-case nil (funcall a 1 2)
                   (wrong-number-of-arguments 'arity))))
    (terpri)))
