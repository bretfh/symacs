;;; libraries-tests.el --- Exercise the installed GNU sources  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'cl-lib)
(require 'thunk)
(require 'ring)

(defun sxcl-test-lazy-pair (n)
  (list (thunk-delay (setq n (1+ n)))
        (lambda () n)))

(defun sxcl-test-libraries ()
  (prin1 (mapcar (lambda (path) (and (string-match mounted-file-systems path) t))
                 '("/net/build" "/mnt" "/media/usb" "/tmp_mnt/x" "/afs/x"
                   "/tmp/test" "/home/media/" "relative")))
  (terpri)
  (let* ((pair (sxcl-test-lazy-pair 41))
         (delay (car pair))
         (read-count (cadr pair))
         (attempts 0)
         (retry (thunk-delay (cl-incf attempts)
                             (if (= attempts 1) (error "retry") nil)))
         (ring (make-ring 3)))
    (garbage-collect)
    (dolist
        (answer
         (list
          (list 'force (thunk-evaluated-p delay) (funcall read-count)
                (thunk-force delay) (thunk-evaluated-p delay)
                (thunk-force delay) (funcall read-count))
          (list 'retry (condition-case nil (thunk-force retry) (error 'failed))
                (thunk-evaluated-p retry) (thunk-force retry)
                (thunk-evaluated-p retry) (thunk-force retry) attempts)
          (let ((n 10))
            (thunk-let ((a (cl-incf n)) (_unused (error "eager")))
              (list 'lazy n a a n)))
          (thunk-let ((x 3))
            (list 'shadow x (let ((x 42)) x) (funcall (lambda (x) x) 13)))
          (let* ((xs (list 7))
                 (read-it (cl-symbol-macrolet ((a (car xs))) (lambda () a))))
            (cl-symbol-macrolet ((a (car xs)))
              (setq a 42)
              (list 'place (funcall read-it) a xs)))
          (let ((n 10))
            (thunk-let* ((a (cl-incf n)) (b (+ a a)))
              (list 'dependent n b a n)))
          (let ((x 17))
            (list 'scopes
                  (thunk-let ((x 3) (y x)) (list x y))
                  (thunk-let* ((x 3) (y x)) (list x y))))
          (list 'invalid
                (condition-case nil
                    (macroexpand '(thunk-let ((1 2)) 3))
                  (error 'rejected)))
          (list 'type (cl-typep ring 'ring) (cl-typep 2 'ring) (ring-empty-p ring))
          (progn
            (dolist (i '(1 2 3 4 5)) (ring-insert ring i))
            (list 'wrapped (ring-length ring) (ring-elements ring)
                  (ring-ref ring -1) (ring-member ring 4)))
          (let ((copy (ring-copy ring)))
            (list 'copy (ring-remove copy 1) (ring-elements copy)
                  (ring-elements ring)))
          (progn
            (ring-resize ring 2)
            (ring-extend ring 2)
            (ring-insert-at-beginning ring 8)
            (list 'resize (ring-size ring) (ring-elements ring)))
          (let ((count 0))
            (list 'cases
                  (pcase (progn (cl-incf count) '(a 2))
                    (`(,(pred integerp) ,_) 'bad)
                    (`(,x ,y) (list x y))
                    (_ 'bad))
                  (pcase '(1 2 3) (`(,a ,b) (+ a b)) (_ 'fallback))
                  count))
          (list 'character-cases
                (pcase 48 (?0 'zero) (_ 'bad))
                (pcase (aref "0" 0) (48 'zero) (_ 'bad))
                (pcase ?- (?0 'zero) (?- 'dash) (_ 'bad))
                (pcase "0" (?0 'bad) (_ 'string)))
          (let ((count 0) (mandatory nil))
            (list 'let-patterns
                  (pcase 'x ((let 'nil mandatory) 'optional) (_ 'bad))
                  (pcase 4
                    ((and x (let `(,a . ,b) (progn (cl-incf count) (cons x (1+ x))))
                          (guard (< a b))) (list a b))
                    (_ 'bad))
                  (pcase 2 ((and 1 (let 'ignored (cl-incf count))) 'bad)
                    ((let (or 'rest 'key) mandatory) 'bad) (_ 'fallback))
                  count))
          (let ((n 0) (x 'outside) pairs)
            (list 'pattern-iteration
                  (pcase-dolist (`(,x . ,y) (progn (cl-incf n) '((a . 1) (b . 2))))
                    (push (list x y) pairs))
                  (pcase-dolist (item nil) (error "Should not visit %S" item))
                  n x (nreverse pairs)))
          (progn
            (define-error 'sxcl-read-error "Read failure")
            (define-error 'sxcl-parse-error "Parse failure")
            (define-error 'sxcl-incomplete "Incomplete"
              '(sxcl-read-error sxcl-parse-error))
            (list 'multiple-parents
                  (get 'sxcl-incomplete 'error-conditions)
                  (get 'sxcl-read-error 'error-conditions)
                  (condition-case nil (signal 'sxcl-incomplete nil)
                    (sxcl-read-error 'read))
                  (condition-case nil (signal 'sxcl-incomplete nil)
                    (sxcl-parse-error 'parse))))
          (list 'join (mapconcat #'symbol-name '(a b c))
                (mapconcat #'identity ["ab" "cd"] nil)
                (mapconcat #'identity nil))
          (let ((expr (read "`(,x ,@y)")))
            (list 'reader-markers
                  (eq (car expr) backquote-backquote-symbol)
                  (eq (car (car (cadr expr))) backquote-unquote-symbol)
                  (eq (car (cadr (cadr expr))) backquote-splice-symbol)))
          (list 'guard
                (pcase 'word ((pred (not numberp)) 'word) (_ 'bad))
                (pcase 1 ((pred (not numberp)) 'bad) (_ 'number))
                (pcase '(a . 7)
                  ((and `(a . ,v) (guard (> v 3))) (funcall (lambda () v)))
                  (_ 'bad))
                (pcase "word" ((app length (and n (pred integerp))) n)))
          (list 'destructure
                (funcall (pcase-lambda (`(,a ,b)) (list a b)) '(1))
                (pcase-let* ((`(,x ,y) '(1 2)) (z (+ x y))) z))
          (let ((n 0))
            (list 'assert (cl-assert t nil "%s" (cl-incf n)) n
                  (condition-case nil
                      (cl-assert (= n 1) nil "%s" (cl-incf n))
                    (error 'failed)) n))
          (list 'reduce (cl-reduce #'- '(1 2 3) :from-end t)
                (cl-reduce #'+ "ABC" :initial-value 1))))
      (prin1 answer)
      (terpri))))
