;;; cl-lib-tests.el --- Run unchanged in both editors  -*- lexical-binding: nil; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'cl-lib)

(cl-defsubst sxcl-test-cl-local (x)
  (setq x (1+ x))
  x)

(cl-defun sxcl-test-cl-offset (x &key (delta 3 supplied))
  (when supplied (cl-return-from sxcl-test-cl-offset (list 'given (+ x delta))))
  (list 'default (+ x delta)))

(cl-defmacro sxcl-test-cl-pair ((x y) &body body)
  (list 'let (list (list x y)) (cons 'progn body)))

(defun sxcl-test-outer (x) (+ x 10))

(defun sxcl-test-cl-lib ()
  ;; Each result is plain data, printable by both editors.
  (dolist
      (result
       (list
        (let ((other (lambda (x) (+ x 2))))
          (cl-flet ((sxcl-test-outer (x) (1+ (sxcl-test-outer x)))
                    (delegated other))
            (list 'local-functions (sxcl-test-outer 1)
                  (funcall #'sxcl-test-outer 2) (delegated 3)
                  (cl-flet ((delegated (x) (1+ (delegated x)))) (delegated 4))
                  'sxcl-test-outer)))
        (cl-flet ((unused sxcl-test-unbound)) 'unused-ok)
        (let ((f (cl-function (lambda (x &key (n 2)) (+ x n)))))
          (list 'lambda (funcall f 1) (funcall f 1 :n 5)))
        (let ((outer 4))
          (list 'inline (sxcl-test-cl-local outer) outer (sxcl-test-cl-local 6)))
        (list 'position (cl-position 2 [1 2 3 2] :from-end t)
              (cl-position 2 '(1 2 2 2) :start 2 :end 3)
              (cl-position 1 '(1 2 3)) (cl-position 9 '(1 2 3))
              (funcall #'cl-position 'b '((a 1) (b 2)) :key #'car))
        (list 'predicates (cl-position-if #'null [1 nil 3 nil] :from-end t)
              (cl-position-if-not #'numberp '(3 4 a))
              (cl-find-if #'numberp '(a 1 2) :start 1 :from-end t)
              (cl-find-if-not #'numberp [1 2 a])
              (apply #'cl-find 'b '((a . 1) (b . 2)) '(:key car)))
        (let* ((record (list 'k 4)) (records (list '(k 0) record)))
          (list 'identity (eq record (cl-find 'k records :key #'car :from-end t))
                (eq (cdr records) (cl-member 4 records :key #'cadr))
                (eq records (cl-adjoin record records))))
        (list 'tails (cl-member "x" (list "y" (copy-sequence "x") "z") :test #'equal)
              (cl-member-if #'numberp '(x 2 3))
              (cl-member-if-not #'numberp '(1 x 3)))
        (list 'counts (cl-count 1 '(0 1 1 1) :start 2)
              (cl-count-if #'numberp '(1 a 2))
              (cl-count-if-not #'numberp [1 a 2 b]))
        (let ((xs (list 1 2 3 2 4)))
          (list 'remove (cl-remove 2 xs :count 1 :from-end t)
                (cl-remove-if #'numberp [1 a 3 b])
                (cl-remove-if-not #'numberp '(1 a 3 b)) xs))
        (let ((xs (list 1 2 1 3 2)))
          (list 'duplicates (cl-remove-duplicates xs) xs
                (cl-delete-duplicates (copy-sequence xs) :from-end t)
                (cl-remove-duplicates [1 2 1 2] :start 1)
                (cl-delete-duplicates (list '(x 1) '(x 2) '(y 3)) :key #'car)))
        (list 'strings (cl-position 97 "aba" :from-end t)
              (cl-find-if #'integerp "abc") (cl-count 98 "abba")
              (cl-remove 97 "aba") (cl-remove-duplicates "abac"))
        (list 'one-value (cl-values) (cl-values 1 2)
              (cl-values-list '(3 4)) (cl-multiple-value-list 5))
        (let ((n 0) a b)
          (list 'binding
                (cl-multiple-value-bind (x y z) (cl-values (cl-incf n) n)
                  (list x y z))
                (cl-multiple-value-setq (a b) (cl-values 6 7 8)) a b n))
        (list 'iteration
              (cl-loop for x in '(3 5) collect (/ x 2))
              (cl-loop for i from 1 to 5 when (> i 2) sum i)
              (cl-loop for (a b) in '((1 2) (3 4)) collect (+ a b)))
        (let ((i -1) (v (vector 7 8)) (xs (list 'a)))
          (cl-incf (aref v (cl-incf i)) 3)
          (cl-decf (aref v 1))
          (cl-pushnew 'a xs)
          (cl-pushnew 'b xs)
          (list 'places i v xs))
        (cl-destructuring-bind ((x y) &optional (z 4)) '((1 2))
          (list 'pattern x y z))
        (list 'definitions (sxcl-test-cl-offset 5)
              (sxcl-test-cl-offset 5 :delta 0)
              (sxcl-test-cl-pair (x 20) (+ x x)))
        (list 'exits
              (cl-loop for x in '(1 2 3) do (when (= x 2) (cl-return x)))
              (cl-block found (cl-loop for n from 0 to 5
                                       do (when (> n 2) (cl-return-from found n)))
                        nil))
        (list 'bad-key
              (condition-case nil
                  (cl-position 1 '(1 2) :unknown t)
                (error 'rejected)))
        (with-temp-buffer
          (insert "abc")
          (let ((m (point-marker)))
            (goto-char 1)
            (insert "XY")
            (list 'editor (eq m (cl-find 6 (list m) :key #'marker-position))
                  (buffer-string))))))
    (prin1 result)
    (terpri))
  ;; Include empty slices and duplicates straddling either boundary.
  ;; Print the input too so a diff identifies the failing call directly.
  (dolist (seq '((97 98 97 99 98) [97 98 97 99 98] "abacb"))
    (dotimes (end (1+ (length seq)))
      (dotimes (start (1+ end))
        (dolist (backwards '(nil t))
          (let ((args (list :start start :end end :from-end backwards)))
            (prin1
             (list 'slice seq start end backwards
                   (apply #'cl-position 98 seq args)
                   (apply #'cl-find-if #'integerp seq args)
                   (apply #'cl-remove 98 seq :count 1 args)
                   (apply #'cl-remove-duplicates seq args)
                   (apply #'cl-delete-duplicates (copy-sequence seq) args)))
            (terpri)))))))
