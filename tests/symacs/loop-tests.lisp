;;;; loop-tests.lisp --- Shared LOOP corpus for SXCL and SBCL
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(defpackage :loop-tests (:use :cl) (:export :results :final-index))
(in-package :loop-tests)

;; ANSI-TEST marks the terminating value in FINALLY as a spec problem.
(defun final-index ()
  (loop for i from 0 below 3 and j from 1 finally (return (list i j))))

(defun results ()
  (list
   `(,@(loop :for (a . b) :in '((1 . 2) (3 . 4)) :collect (+ a b)))
   (loop with count fixnum and rate of-type double-float
         return (list count (floatp rate) (zerop rate)))
   (loop with (a . b) of-type (fixnum . float)
         return (list a (floatp b)))
   (loop for i of-type float below 3.0 by 1.0 collect (list (floatp i) (truncate i)))
   (loop repeat 0 sum 17 of-type fixnum)
   (loop for (tag . amount) of-type (symbol . fixnum) in '((:a . 3) (:b . 5))
         collect (list tag amount))
   (let ((table (make-hash-table)) (calls 0))
     (setf (gethash 1 table) 10 (gethash 2 table) 20)
     (list (loop for k being the hash-keys of (progn (incf calls) table)
                 using (hash-value v) sum (+ k v)) calls
           (loop for v being each hash-value in table using (hash-key k)
                 sum (- v k))))
   (let ((table (make-hash-table)))
     (setf (gethash nil table) nil (gethash t table) 1)
     (loop for key being the hash-keys of table
           do (remhash key table) count t into n finally (return (list n (hash-table-count table)))))
   ;; Named exits preserve multiple values and skip FINALLY.
   (multiple-value-list
    (loop named scan for n below 10
          if (= n 4) return (values n (* n n))
          finally (return-from scan -1)))
   (loop named outer for i from 1 to 10
         do (loop for j below 3
                  when (= (+ i j) 6) do (return-from outer (list i j))))
   (loop named find-it for x in '(nil nil 5 6) thereis x)
   (loop named check for i below 4 never (= i 2))
   (loop named check for n in '(2 4 6) always (evenp n))
   (loop named none repeat 0 collect 5)
   (loop named scan for n below 10
         when (= n 4) do (loop-finish)
         sum n into total finally (return-from scan total))
   (loop for n below 4
         collect (loop for k below 4 when (= n k) do (loop-finish) collect k))
   (loop for n below 8 do (when (> n 1) (loop-finish)) collect n)

   ;; With AND, both initializers and steps can read the old bindings.
   (let ((x 2) (y 5))
     (loop with x = y and y = x repeat 2 collect (list x y)))
   (loop with (base scale) = '(5 2) with finish = (+ base 6)
         for i from base upto finish by scale collect i)
   (loop for a = 0 then b and b = 1 then (+ a b) repeat 10 collect a)
   (loop for i from 2 below 6 and q = 9 then i collect (list i q))
   (loop for i from 2 below 6 for q = 9 then i collect (list i q))
   (loop for x in '(9 8 7) and y across #(1 2 3 4) and i from 1
         collect (list i x y))
   (loop for i from 0 and x in '(1 2) finally (return (list x i)))
   (loop for i from 0 for x in '(1 2) finally (return (list x i)))
   (loop for i from 0 below 3 and j from 1 collect (list i j))

   ;; Explicit accumulators remain visible in the body and epilogue.
   (multiple-value-list
    (loop for n below 9 when (oddp n) collect n into odds and sum n into total
                        else collect n into evens end
          finally (return (values odds evens total))))
   (loop for n from 1 to 4 collecting n into seen
         collect (list (car seen) (length seen)))
   (loop for n in '(3 9 2 7) summing n into total
         counting (oddp n) into count
         minimizing n into low maximizing n into high
         finally (return (list total count low high)))
   (loop for n in '(-5 -2 -9) maximize n)
   (loop for n in '(5 2 9) minimize n)
   (loop for x in '(1 2) collect x into xs do (identity xs))
   (loop repeat 0 collecting 1 into xs summing 1 into n
         finally (return (list xs n)))
   (loop for x in '(1 2 3) collect x append (list x x))
   (let ((input (list 1 2)))
     (list (loop for x in (list input nil) append x into xs
                 finally (return (eq xs input))) input))
   (let ((input (list 1 2)))
     (list (loop repeat 1 nconc input into xs collect 3 into xs
                 finally (return (eq xs input))) input))

   ;; IT captures a single test evaluation. END closes the nearest IF.
   (let ((calls 0))
     (list (loop for n below 5 if (progn (incf calls) (and (oddp n) (* n 10)))
                   collect it else collect n end)
           calls))
   (loop for n from 1 to 6
         if (oddp n) if (> n 2) collect n else collect (- n) end
         else collect 0 end)
   (loop for x in '(nil 4 nil 2) unless x collect 0 else collect x end)
   (loop for n below 4 when (oddp n) do (incf n) and collect n end)
   (loop for x in '(1 2 3) if (= x 2) return x else do (identity x) end)
   (let ((calls 0))
     (list (loop for i from 1 below (progn (incf calls) 7)
                 by (progn (incf calls) 2)
                 maximizing (progn (incf calls) (+ i 20)))
           calls))
   (loop :for (x . y) :in '((1 . 2) (3 . 4)) :for i :from 0
         :collect (+ i x y) :into rows :finally (return rows))))
