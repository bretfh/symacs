;;; control-tests.el --- Control forms in a package with only CL visible
;; SPDX-License-Identifier: GPL-3.0-or-later
(dolist (compiled '(nil t))
  (let ((*package* sxcl--user))
    (sxcl-eval-string "(defpackage :control-tests (:use :cl)) (in-package :control-tests)")
    (dolist (case
             '(("(let ((calls 0))
                   (values (case (incf calls) ((1 2) 42) (otherwise 0)) calls
                           (ecase :a ((:b :a) 5)) (case nil ((nil) 6))))" (42 1 5 6))
               ("(values (multiple-value-list (prog1 (values 1 2) 0))
                         (prog2 0 42 99) (case :none (:a 2))
                         (multiple-value-list (ecase t ((t) (values 2 3)))))" ((1) 42 nil (2 3)))
               ("(loop :for part :in '(10 20 30) :for (w h) :in '((1 2) (3 4))
                       :for extra := (+ part w) :collect (+ extra h))" ((13 27)))
               ("(loop for (x y) on '(1 2 3 4 5) by #'cddr collect (list x y))"
                (((1 2) (3 4) (5 nil))))
               ("(loop for (x nil . y) in '((1 2 . 3) (4 5 . 6)) collect (+ x y))" ((4 10)))
               ("(loop for x across #(1 2 3) when (oddp x) append (list x x))" ((1 1 3 3)))
               ("(loop for i from 1 below 10 by 2 sum i)" (25))
               ("(loop for i downfrom 10 above 0 by 3 collect i)" ((10 7 4 1)))
               ("(loop for x = 2 then (* 2 x) while (< x 40) collect x)" ((2 4 8 16 32)))
               ("(loop for i from 0 for x in '(1 2) finally (return (values x i)))" (2 2))
               ("(let ((n 1))
                   (loop repeat 3 initially (incf n) do (incf n) (incf n)
                         finally (return n)))" (8))
               ("(let ((n 0)) (loop (when (= n 3) (return (values n 9))) (incf n)))" (3 9))
               ("(values (loop repeat 0 always nil) (loop for x in '(1 2 3) never (evenp x))
                         (loop for i from 2 to 4 thereis (when (oddp i) i))
                         (loop for x in '(2 4 6) count (evenp x)))" (t nil 3 3))
               ("(values (multiple-value-list (round 5 2)) (multiple-value-list (round -7 2))
                         (multiple-value-list (truncate -7 3)) (multiple-value-list (ceiling 7 3))
                         (multiple-value-list (floor 7 -3)))" ((2 1) (-4 1) (-2 -1) (3 -2) (-3 -2)))))
      (let ((actual (sxcl-eval-string (car case) compiled)))
        (sxcl-check (equal actual (cadr case)) (list 'control case actual compiled))))
    (dolist (bad '("(case 1 (otherwise 2) (1 3))" "(ecase 1 (2 3))"
                   "(loop for x in)" "(loop for i from 0 below 4 by 0 collect i)"
                   "(loop repeat 0 sum 1 collect 2)" "(loop for i from 1 for i from 2 return i)"
                   "(loop repeat 0 do)" "(floor 3 0)"
                   "(go missing)" "(tagbody 1 1)" "(tagbody 1.0)"
                   "(tagbody here (go here extra))" "(tagbody (go outside))"
                   "(do ((x 1 2 3)) (t))" "(do* () ())" "(psetq x)"
                   "(multiple-value-setq ((car x)) 1)"))
      (sxcl-check (condition-case nil (progn (sxcl-eval-string bad compiled) nil)
                    (error t)) (list 'control-error bad)))
    ;; The closure survives but its target has left dynamic extent.
    (sxcl-check
     (condition-case nil
         (progn
           (sxcl-eval-string
            "(funcall (let (f) (tagbody (setq f (lambda () (go dead))) dead) f))"
            compiled)
           nil)
       (no-catch t))
     (list 'expired-tagbody compiled))))
(message "SXCL control, iteration and quotient checks passed")
