;;;; digits.lisp --- Decimal conversion using exact integer margins
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Adapted from Miser bd780c8, src/format/digits.lisp. See MISER-LICENSE.

;; Steele and White, How to Print Floating-Point Numbers Accurately (1990)
;; and Burger and Dybvig, Printing Floating-Point Numbers Quickly and
;; Accurately (1996), sections 2-4 and 6.

(defun sxcl--fixnum-digits (integer base characters)
  "Push the digits of the nonnegative fixnum INTEGER in BASE onto CHARACTERS,
and return them."
  (loop
    (multiple-value-bind (quotient remainder) (floor integer base)
      (push (digit-char remainder base) characters)
      (setq integer quotient))
    (when (zerop integer)
      (return characters))))

(defun sxcl--unsigned-digits (integer base)
  "Return the digits of a nonnegative INTEGER in BASE."
  (unless (<= 2 base 36)
    (error "Invalid FORMAT radix: ~S." base))
  (let ((characters '()))
    (when (> integer most-positive-fixnum)
      ;; Divide a bignum by the largest power of BASE that is a fixnum, and
      ;; take the digits of each fixnum remainder, padded to the power.
      (let ((width 1) (chunk base))
        (loop
          (when (> (* chunk base) most-positive-fixnum)
            (return))
          (setq chunk (* chunk base) width (+ width 1)))
        (loop
          (when (<= integer most-positive-fixnum)
            (return))
          (multiple-value-bind (quotient remainder) (floor integer chunk)
            (let ((digits (sxcl--fixnum-digits remainder base '())))
              (dotimes (i (- width (length digits)))
                (push #\0 digits))
              (setq characters (append digits characters)))
            (setq integer quotient)))))
    (coerce (sxcl--fixnum-digits integer base characters) 'string)))

(defun sxcl--negative-p (number)
  "True if NUMBER is negative, including a floating-point negative zero."
  (cond ((floatp number) (minusp (float-sign number)))
        (t (minusp number))))

(defun sxcl--float-digit-list (float)
  "Return the shortest list of decimal digit characters of a finite nonzero
FLOAT's magnitude and the position of its decimal point. R/S is its scaled
value; MARGIN/S is the lower margin and also the upper unless UNEQUAL,
when the upper margin is twice as wide. Include the boundaries for even
significands. When two digits round-trip, choose the nearer, or the even
digit on a tie."
  (multiple-value-bind (significand exponent) (integer-decode-float float)
    (let* ((precision (float-digits float))
           (minimum (if (= precision 24) -149 -1074)))
      ;; Some hosts left-normalize subnormals; Miser returns their raw bits.
      (when (< exponent minimum)
        (setq significand (ash significand (- exponent minimum)) exponent minimum))
      (let* ((unequal (and (= significand (ash 1 (1- precision))) (> exponent minimum)))
             (shift (if unequal 2 1))
             (k (ceiling (* (+ exponent (integer-length significand) -1) 30103) 100000))
             ;; Dividing by 10^k shifts the binary exponent by -k, leaving
             ;; only the power of five to multiply into the numerator or denominator.
             (binary (- exponent k))
             (r (ash significand (+ shift (max binary 0))))
             (s (ash (if (plusp k) (expt 5 k) 1) (+ shift (max (- binary) 0))))
             (margin (ash 1 (max binary 0)))
             (even (evenp significand))
             (digits '()))
        (when (minusp k)
          (let ((scale (expt 5 (- k))))
            (setq r (* r scale) margin (* margin scale))))
        ;; Make k the least exponent for which the upper bound is below 10^k.
        (loop
          (let ((high (+ r (if unequal (* margin 2) margin))))
            (cond ((if even (>= high s) (> high s))
                   (setq s (* s 10) k (1+ k)))
                  ((if even (< (* high 10) s) (<= (* high 10) s))
                   (setq r (* r 10) margin (* margin 10) k (1- k)))
                  (t (return)))))
        (loop
          (multiple-value-bind (digit remainder) (truncate (* r 10) s)
            (setq r remainder margin (* margin 10))
            (let* ((upper (+ r (if unequal (* margin 2) margin)))
                   (low (if even (<= r margin) (< r margin)))
                   (high (if even (>= upper s) (> upper s))))
              (when (and high (or (not low)
                                  (let ((twice (* r 2)))
                                    (or (> twice s) (and (= twice s) (oddp digit))))))
                (incf digit))
              (push (digit-char digit) digits)
              (when (or low high)
                (return (values (nreverse digits) k))))))))))

(defun sxcl--shortest-digits (number)
  "Return the shortest round-tripping decimal representation of finite NUMBER.
The three values are an unsigned digit string, the decimal point's
position relative to its start, and a negative-sign flag (including -0).
Thus 12.5 returns \"125\", 2, NIL. Ties are rounded to an even last digit.
NUMBER must be a binary single- or double-float."
  (unless (floatp number)
    (error 'type-error :datum number :expected-type 'float))
  (let ((negative (sxcl--negative-p number)))
    (cond ((zerop number) (values "0" 1 negative))
          (t (multiple-value-bind (digits point) (sxcl--float-digit-list number)
               (values (coerce digits 'string) point negative))))))

(defun sxcl--fixed-digits (number places)
  "Round finite real NUMBER to PLACES fractional decimal digits, ties to even.
Return an unsigned digit string, its decimal point position, and a
negative-sign flag. Trailing zeros are retained; leading fractional zeros
are represented by a zero or negative point position. Negative PLACES
rounds to the left of the decimal point. No floating-point scaling occurs."
  (unless (realp number)
    (error 'type-error :datum number :expected-type 'real))
  (unless (integerp places)
    (error 'type-error :datum places :expected-type 'integer))
  (let* ((exact (abs (rational number)))
         (power (expt 10 (abs places)))
         (rounded (cond ((minusp places) (round (numerator exact)
                                               (* (denominator exact) power)))
                        (t (round (* (numerator exact) power) (denominator exact)))))
         (digits (sxcl--unsigned-digits rounded 10)))
    (values digits (- (length digits) places) (sxcl--negative-p number))))

(defun sxcl--radix-text (number radix)
  (let ((text (sxcl--unsigned-digits (abs number) radix)))
    (if (minusp number) (concat "-" text) text)))
