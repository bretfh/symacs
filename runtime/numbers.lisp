;;;; numbers.lisp --- CL numeric and character input on the editor heap
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar *read-default-float-format* 'single-float)
(defconstant most-positive-single-float 3.4028234663852886f38)
(defconstant most-negative-single-float (- most-positive-single-float))
(defconstant most-positive-short-float most-positive-single-float)
(defconstant most-negative-short-float most-negative-single-float)
(defconstant most-positive-double-float elisp:most-positive-float)
(defconstant most-negative-double-float elisp:most-negative-float)
(defconstant most-positive-long-float most-positive-double-float)
(defconstant most-negative-long-float most-negative-double-float)

;; EPSILON is the first representable value above half an ulp at one.
(defconstant least-positive-double-float (elisp:sxcl--scale-float 1d0 -1074))
(defconstant least-negative-double-float (- least-positive-double-float))
(defconstant least-positive-normalized-double-float (elisp:sxcl--scale-float 1d0 -1022))
(defconstant least-negative-normalized-double-float (- least-positive-normalized-double-float))
(defconstant double-float-epsilon (elisp:sxcl--scale-float 1.0000000000000002d0 -53))
(defconstant double-float-negative-epsilon (elisp:sxcl--scale-float 1.0000000000000002d0 -54))
(defconstant least-positive-single-float (elisp:sxcl--scale-float 1f0 -149))
(defconstant least-negative-single-float (- least-positive-single-float))
(defconstant least-positive-normalized-single-float (elisp:sxcl--scale-float 1f0 -126))
(defconstant least-negative-normalized-single-float (- least-positive-normalized-single-float))
(defconstant single-float-epsilon (elisp:sxcl--scale-float 1.0000001192092896f0 -24))
(defconstant single-float-negative-epsilon (elisp:sxcl--scale-float 1.0000001192092896f0 -25))
(defconstant least-positive-short-float least-positive-single-float)
(defconstant least-negative-short-float least-negative-single-float)
(defconstant least-positive-normalized-short-float least-positive-normalized-single-float)
(defconstant least-negative-normalized-short-float least-negative-normalized-single-float)
(defconstant short-float-epsilon single-float-epsilon)
(defconstant short-float-negative-epsilon single-float-negative-epsilon)
(defconstant least-positive-long-float least-positive-double-float)
(defconstant least-negative-long-float least-negative-double-float)
(defconstant least-positive-normalized-long-float least-positive-normalized-double-float)
(defconstant least-negative-normalized-long-float least-negative-normalized-double-float)
(defconstant long-float-epsilon double-float-epsilon)
(defconstant long-float-negative-epsilon double-float-negative-epsilon)

(defun sxcl--cl-float (number &optional (prototype (if (floatp number) number 1f0)))
  (unless (elisp:numberp number)
    (error 'type-error :datum number :expected-type 'real))
  (unless (floatp prototype)
    (error 'type-error :datum prototype :expected-type 'float))
  (let ((result (elisp:float number prototype)))
    (unless (floatp result)
      (error 'floating-point-overflow :operation 'float :operands (list number prototype)))
    (when (and (zerop result) (not (zerop number)))
      (error 'floating-point-underflow :operation 'float :operands (list number prototype)))
    result))

(defun float-radix (value) (check-type value float) 2)
(defun float-digits (value) (check-type value float) (if (elisp:sxcl--single-float-p value) 24 53))

(defun decode-float (value)
  (check-type value float)
  (values-list (elisp:sxcl--float-parts value)))

(defun float-sign (value &optional (magnitude (float 1 value)))
  (check-type magnitude float)
  (* (float (nth-value 2 (decode-float value)) magnitude) (abs magnitude)))

(defun float-precision (value)
  (multiple-value-bind (fraction exponent) (decode-float value)
    (cond ((zerop fraction) 0)
          ((elisp:sxcl--single-float-p value) (min 24 (+ exponent 149)))
          (t (min 53 (+ exponent 1074))))))

(defun scale-float (value exponent)
  (check-type value float)
  (check-type exponent integer)
  ;; Even the largest binary64 significand cannot survive a shift of
  ;; 2099 places down, nor the smallest a shift of 2099 places up.
  (let ((result (elisp:sxcl--scale-float value (max -2099 (min 2099 exponent)))))
    (cond ((not (floatp result))
           (error 'floating-point-overflow :operation 'scale-float :operands (list value exponent)))
          ((and (zerop result) (not (zerop value)))
           (error 'floating-point-underflow :operation 'scale-float :operands (list value exponent)))
          (t result))))

(defun integer-decode-float (value)
  (multiple-value-bind (fraction exponent sign) (decode-float value)
    (if (zerop fraction) (values 0 0 (elisp:truncate sign))
      (let ((bits (float-precision value)))
        (values (elisp:truncate (scale-float fraction bits)) (- exponent bits) (elisp:truncate sign))))))

(deftype bignum () '(and integer (not fixnum)))
(deftype keyword () '(and symbol (satisfies keywordp)))

(defun rational (real)
  (if (rationalp real) real
    (multiple-value-bind (mantissa exponent sign) (integer-decode-float real)
      (if (minusp exponent)
          (/ (* mantissa sign) (ash 1 (- exponent)))
        (ash (* mantissa sign) exponent)))))

;; Adapted from Miser src/numbers/real.lisp (%simplest and rationalize).
;; See MISER-LICENSE. Derive adjacent spacings from the decoded exponent
;; instead of converting between a VM word and an IEEE bit pattern.
(defun sxcl--simplest-rational (low high closed)
  (let ((integer (ceiling low)))
    (when (and (not closed) (= integer low)) (incf integer))
    (if (or (< integer high) (and closed (= integer high))) integer
      (let* ((whole (floor low)) (left (- low whole)) (right (/ (- high whole))))
        (+ whole (/ (if (zerop left)
                        (if (and (not closed) (integerp right)) (1+ right) (ceiling right))
                      (sxcl--simplest-rational right (/ left) closed))))))))

(defun rationalize (real)
  (if (rationalp real) real
    (multiple-value-bind (m e sign) (integer-decode-float real)
      (if (or (zerop m) (>= e 0)) (rational real)
        (let* ((exact (abs (rational real)))
               (half (/ (ash 1 (- 1 e))))
               ;; Powers of two border a binade of half the spacing.
               (lower (if (and (> e (if (= (float-digits real) 24) -149 -1074))
                                     (= m (ash 1 (1- (float-digits real))))) (/ half 2) half)))
          (* sign (sxcl--simplest-rational (- exact lower) (+ exact half) (evenp m))))))))

(defun sxcl--float-power (base power)
  (let* ((prototype (or (sxcl--float-prototype base power) 1f0))
         ;; Preserve parity before converting an integer exponent to
         ;; binary64. A negative integer power is a reciprocal.
         (negative (and (integerp power) (oddp power)
                        (if (floatp base) (minusp (float-sign base)) (minusp base))))
         (result (elisp:sxcl--pow (float (if (integerp power) (abs base) base) prototype)
                                  ;; At 2^64 even the closest binary64 neighbors
                                  ;; of one are beyond overflow or underflow.
                                  (if (integerp power)
                                      (float (min (ash 1 64) (max (- (ash 1 64)) power)) 1d0)
                                    (float power 1d0)))))
    (cond ((not (floatp result))
           (error 'floating-point-overflow :operation 'expt :operands (list base power)))
          ((and (zerop result) (not (zerop base)))
           (error 'floating-point-underflow :operation 'expt :operands (list base power)))
          (negative (- result))
          (t result))))

(defun expt (base power)
  (check-type base number)
  (check-type power number)
  (cond ((zerop power)
         (let* ((prototype (sxcl--float-prototype (realpart base) (realpart power)))
                (one (if prototype (float 1 prototype) 1)))
           (if (or (complexp base) (complexp power)) (complex one (if (floatp one) 0.0 0)) one)))
        ((and (zerop base) (not (plusp (realpart power))))
         (error 'division-by-zero :operation 'expt :operands (list base power)))
        ((and (integerp power) (complexp base))
         (let ((n (abs power)) (result 1))
           (while (plusp n)
             (when (oddp n) (setq result (* result base)))
             (setq n (floor n 2))
             (when (plusp n) (setq base (* base base))))
           (if (minusp power) (/ result) result)))
        ((and (integerp power) (floatp base)) (sxcl--float-power base power))
        ((integerp power)
         (if (minusp power) (/ (elisp:expt base (- power))) (elisp:expt base power)))
        ((and (rationalp power) (= power 1/2)) (sqrt base))
        ((or (complexp base) (complexp power) (minusp base))
         (if (and (zerop base) (plusp (realpart power))) (* base power)
           (exp (* power (log base)))))
        (t (sxcl--float-power base power))))


(defun sxcl--cl-make-random-state (&optional state)
  (check-type state (or boolean random-state))
  (elisp:make-random-state state))

(defun random (limit &optional (state *random-state*))
  (unless (and (or (integerp limit) (floatp limit)) (plusp limit))
    (error 'type-error :datum limit :expected-type '(or (integer 1) (float (0)))))
  (unless (random-state-p state)
    (error 'type-error :datum state :expected-type 'random-state))
  ;; Use the native generator for a power-of-two range. Reject excess
  ;; samples instead of folding them onto the low end with MOD.
  (cond ((floatp limit) (loop for sample = (float (elisp:random* limit state) limit)
                         when (< sample limit) return sample))
        ((= limit 1) 0)
        (t
         (let ((bits (integer-length (1- limit))) (value limit))
           (while (>= value limit)
             (setq value 0)
             (let ((left bits))
               (while (plusp left)
                 (let ((width (min left 22)))
                   (setq value (+ (ash value width) (elisp:random* (ash 1 width) state))
                         left (- left width))))))
           value))))

(defun digit-char-p (char &optional (radix 10))
  (check-type radix (integer 2 36))
  (let* ((code (char-code char))
         (weight (cond ((<= 48 code 57) (- code 48))
                       ((<= 65 code 90) (- code 55))
                       ((<= 97 code 122) (- code 87)))))
    (and weight (< weight radix) weight)))

(defun sxcl--white-char-p (char)
  (memq (char-code char) '(9 10 11 12 13 32)))

(defun parse-integer (string &key (start 0) end (radix 10) junk-allowed)
  (check-type string string)
  (check-type radix (integer 2 36))
  (let ((stop (sxcl--sequence-end string start end)) (i start) (sign 1)
        (value nil) (digit nil))
    (while (and (< i stop) (sxcl--white-char-p (char string i))) (incf i))
    (when (< i stop)
      (case (char string i)
        (#\- (setq sign -1) (incf i))
        (#\+ (incf i))))
    (while (and (< i stop) (setq digit (digit-char-p (char string i) radix)))
      (setq value (+ (* radix (or value 0)) digit))
      (incf i))
    (unless junk-allowed
      (while (and (< i stop) (sxcl--white-char-p (char string i))) (incf i))
      (unless (and value (= i stop)) (error 'parse-error)))
    (values (and value (* sign value)) i)))

(defun char-equal (first &rest rest)
  (let ((key (char-upcase first)))
    (dolist (char rest t)
      (unless (char= key (char-upcase char)) (return nil)))))

(defun constantly (value) (lambda (&rest arguments) (declare (ignore arguments)) value))

(defun sxcl--cl-character (object) (coerce object 'character))

(deftype base-char () 'character)
;; Every editor character is representable in a base string.
(deftype extended-char () nil)
(deftype base-string (&optional size) (list 'vector 'base-char size))
(deftype simple-base-string (&optional size) (list 'simple-array 'base-char (list size)))

(defun complement (function)
  (lambda (&rest arguments) (not (apply function arguments))))

(defun rationalp (number) (elisp:rationalp number))

(defun numerator (number)
  (check-type number rational)
  (elisp:canonicalize-number (elisp:numerator number)))

(defun denominator (number)
  (check-type number rational)
  (elisp:canonicalize-number (elisp:denominator number)))

(defun gcd (&rest numbers)
  (dolist (n numbers) (sxcl--check-integer n))
  (if numbers (elisp:canonicalize-number (abs (apply #'elisp:gcd numbers))) 0))

(defun lcm (&rest numbers)
  (dolist (n numbers) (sxcl--check-integer n))
  (cond ((null numbers) 1)
        ((some #'zerop numbers) 0)
        (t (elisp:canonicalize-number (abs (apply #'elisp:lcm numbers))))))

(defun isqrt (n)
  (check-type n (integer 0))
  (when (zerop n) (return-from isqrt 0))
  (let ((x (ash 1 (ceiling (integer-length n) 2))))
    (loop
      (let ((next (floor (+ x (floor n x)) 2)))
        (when (>= next x) (return x))
        (setq x next)))))

(defun sxcl--complex-equal (first rest)
  (dolist (other rest t)
    (unless (and (= (realpart first) (realpart other))
                 (= (imagpart first) (imagpart other)))
      (return nil))))

(defun sxcl--complex-product (numbers)
  (let ((a (realpart (car numbers))) (b (imagpart (car numbers))))
    (dolist (factor (cdr numbers) (complex a b))
      (let ((c (realpart factor)) (d (imagpart factor)))
        (psetq a (- (* a c) (* b d)) b (+ (* a d) (* b c)))))))

(defun sxcl--complex-quotient (number divisors)
  ;; Divide through by the larger component before forming the norm.
  ;; Squaring a large floating denominator would overflow even for z/z.
  (unless divisors (setq divisors (list number) number 1))
  (let ((a (realpart number)) (b (imagpart number)))
    (dolist (divisor divisors (complex a b))
      (let* ((c (realpart divisor)) (d (imagpart divisor))
             (scale (max (abs c) (abs d)))
             (x (/ c scale)) (y (/ d scale))
             (norm (+ (* x x) (* y y)))
             (u (/ a scale)) (v (/ b scale)))
        (psetq a (/ (+ (* u x) (* v y)) norm)
               b (/ (- (* v x) (* u y)) norm))))))

(defun conjugate (number)
  (if (complexp number) (complex (realpart number) (- (imagpart number)))
    (realpart number)))

(defun sxcl--real-math (function x)
  (let* ((raw (funcall function (float x 1d0)))
         (value (and (floatp raw) (elisp:float raw (if (floatp x) x 1f0)))))
    (unless (floatp value)
      (error 'floating-point-overflow :operation (find-symbol (symbol-name function) :cl)
             :operands (list x)))
    value))

(defun sxcl--complex-math-result (function z)
  (let* ((x (realpart z)) (y (imagpart z))
         (prototype (or (sxcl--float-prototype x y) 1f0))
         (parts (elisp:sxcl--complex-math function (float x prototype) (float y prototype))))
    (unless (and (floatp (car parts)) (floatp (cdr parts)))
      (error (if (memq function '(elisp:atan elisp:atanh elisp:log))
                 'division-by-zero 'floating-point-overflow)
             :operation (find-symbol (symbol-name function) :cl) :operands (list z)))
    (when (and (eq function 'elisp:exp) (zerop (car parts)) (zerop (cdr parts)))
      (error 'floating-point-underflow :operation 'exp :operands (list z)))
    (complex (car parts) (cdr parts))))

(defun sxcl--magnitude (number)
  (let* ((a (abs (realpart number))) (b (abs (imagpart number)))
         (big (max a b)) (small (min a b)))
    (if (zerop big) big
      (let ((ratio (/ small big)))
        (* big (sxcl--real-math 'elisp:sqrt (+ 1 (* ratio ratio))))))))

(defun signum (number)
  (cond ((zerop number) number)
        ((complexp number) (/ number (abs number)))
        ((floatp number) (float-sign number))
        ((minusp number) -1)
        (t 1)))

(defun sxcl--positive-root (number)
  ;; Keep perfect rational squares exact even beyond the float range.
  (when (rationalp number)
    (let* ((n (numerator number)) (a (isqrt n)))
      (when (= (* a a) n)
        (let* ((d (denominator number)) (b (isqrt d)))
          (when (= (* b b) d)
            (return-from sxcl--positive-root (/ a b)))))))
  (sxcl--real-math 'elisp:sqrt number))

(defun sxcl--cl-sqrt (number)
  (check-type number number)
  (if (complexp number)
      (sxcl--complex-math-result 'elisp:sqrt number)
    (if (minusp number) (complex 0 (sxcl--positive-root (- number)))
      (sxcl--positive-root number))))

(defconstant pi 3.141592653589793d0)

(defun phase (number)
  (if (complexp number) (atan (imagpart number) (realpart number))
    (float (if (sxcl--negative-sign-p number) pi 0) (if (floatp number) number 1f0))))
(defun cis (angle) (complex (sxcl--real-math 'elisp:cos angle) (sxcl--real-math 'elisp:sin angle)))

(defun sin (z)
  (if (complexp z) (sxcl--complex-math-result 'elisp:sin z)
    (sxcl--real-math 'elisp:sin z)))

(defun cos (z)
  (if (complexp z) (sxcl--complex-math-result 'elisp:cos z)
    (sxcl--real-math 'elisp:cos z)))

(defun tan (z)
  (if (complexp z) (sxcl--complex-math-result 'elisp:tan z)
    (sxcl--real-math 'elisp:tan z)))

(defun sinh (z)
  (if (complexp z) (sxcl--complex-math-result 'elisp:sinh z)
    (sxcl--real-math 'elisp:sinh z)))

(defun cosh (z)
  (if (complexp z) (sxcl--complex-math-result 'elisp:cosh z)
    (sxcl--real-math 'elisp:cosh z)))

(defun tanh (z)
  (if (complexp z) (sxcl--complex-math-result 'elisp:tanh z)
    (sxcl--real-math 'elisp:tanh z)))

(defun exp (z)
  (if (complexp z) (sxcl--complex-math-result 'elisp:exp z)
    (let* ((raw (elisp:exp (float z 1d0)))
           (result (and (floatp raw) (elisp:float raw (if (floatp z) z 1f0)))))
      (cond ((not (floatp result))
             (error 'floating-point-overflow :operation 'exp :operands (list z)))
            ((zerop result)
             (error 'floating-point-underflow :operation 'exp :operands (list z)))
            (t result)))))

(defun sxcl--log (z prototype)
  ;; Choose precision across both arguments before evaluating either
  ;; logarithm. Scale huge integers before converting them to floats.
  (cond ((zerop z) (error 'division-by-zero :operation 'log :operands (list z)))
        ((complexp z)
         (let ((value (complex (float (realpart z) prototype) (float (imagpart z) prototype))))
           (complex (sxcl--log (abs value) prototype) (phase value))))
        ((minusp z) (complex (sxcl--log (- z) prototype) (float pi prototype)))
        ((and (integerp z) (> (integer-length z) 1000))
         (let ((shift (- (integer-length z) 53)))
           (float (+ (elisp:log (float (ash z (- shift)) 1d0))
                     (* shift (elisp:log 2d0))) prototype)))
        ((and (rationalp z) (not (integerp z))
              (> (abs (- (integer-length (numerator z)) (integer-length (denominator z)))) 1000))
         (float (- (sxcl--log (numerator z) 1d0) (sxcl--log (denominator z) 1d0)) prototype))
        (t (float (elisp:log (float z 1d0)) prototype))))

(defun log (z &optional base)
  (let ((prototype (or (sxcl--float-prototype (realpart z) (and base (realpart base))) 1f0)))
    (cond ((null base) (sxcl--log z prototype))
          ((zerop base) (float 0 prototype))
          (t (/ (sxcl--log z prototype) (sxcl--log base prototype))))))

(defun asin (z)
  (cond ((complexp z) (sxcl--complex-math-result 'elisp:asin z))
        ((<= -1 z 1) (sxcl--real-math 'elisp:asin z))
        (t (let ((a (sxcl--real-math 'elisp:acosh (abs z))))
             (complex (float-sign (float z) (float (/ pi 2) a))
                      (if (plusp z) (- a) a))))))

(defun acos (z)
  (cond ((complexp z) (sxcl--complex-math-result 'elisp:acos z))
        ((<= -1 z 1) (sxcl--real-math 'elisp:acos z))
        (t (- (float (/ pi 2) (float z)) (asin z)))))

(defun atan (y &optional (x nil supplied))
  (when supplied
    (check-type y real)
    (check-type x real))
  (cond (supplied
         (let ((prototype (or (sxcl--float-prototype y x) 1f0)))
           (float (elisp:atan (float y prototype) (float x prototype)) prototype)))
        ((complexp y) (sxcl--complex-math-result 'elisp:atan y))
        (t (sxcl--real-math 'elisp:atan y))))

(defun asinh (z)
  (if (complexp z) (sxcl--complex-math-result 'elisp:asinh z)
    (sxcl--real-math 'elisp:asinh z)))

(defun acosh (z)
  (if (and (realp z) (>= z 1)) (sxcl--real-math 'elisp:acosh z)
    (sxcl--complex-math-result 'elisp:acosh z)))

(defun atanh (z)
  (cond ((complexp z) (sxcl--complex-math-result 'elisp:atanh z))
        ((= (abs z) 1) (error 'division-by-zero :operation 'atanh :operands (list z)))
        ((< -1 z 1) (sxcl--real-math 'elisp:atanh z))
        (t (/ (- (log (+ 1 z)) (log (- 1 z))) 2))))
