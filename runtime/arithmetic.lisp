;;;; arithmetic.lisp --- CL division on the editor numeric tower
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; Only the last call enters the editor's numeric tower. Check the CL
;; operands before the host can turn a zero divisor into an infinity.
(defun sxcl--divide (number &rest divisors)
  (dolist (operand (cons number divisors))
    (unless (numberp operand)
      (error 'type-error :datum operand :expected-type 'number)))
  (let ((floating (floatp number)))
    (dolist (divisor (or divisors (list number)))
      (when (floatp divisor) (setq floating t))
      (when (zerop divisor)
        ;; Unary division has an implicit numerator of one.
        (error (if (and floating divisors (zerop number))
                   'floating-point-invalid-operation 'division-by-zero)
               :operation '/ :operands (cons number divisors)))))
  (when (or (sxcl--complex-p number) (elisp:some #'sxcl--complex-p divisors))
    (return-from sxcl--divide (sxcl--complex-quotient number divisors)))
  (let ((elisp:common-lisp-slash t))
    (declare (special elisp:common-lisp-slash))
    (elisp:sxcl--real-operation 'elisp:/ (cons number divisors))))

(defun sxcl--negative-sign-p (real)
  (minusp (if (floatp real) (float-sign real) real)))

(defun sxcl--quotient (operation number divisor rounding &optional floating)
  (unless (elisp:numberp number)
    (error 'type-error :datum number :expected-type 'real))
  (unless (elisp:numberp divisor)
    (error 'type-error :datum divisor :expected-type 'real))
  (when (zerop divisor)
    (error 'division-by-zero :operation operation :operands (list number divisor)))
  ;; Divide the represented values exactly. Even a single rounding of
  ;; 1 / 0.1d0 to binary64 would change its floor from 9 to 10.
  (let* ((a (if (floatp number) (rational number) number))
         (b (if (floatp divisor) (rational divisor) divisor))
         (q (funcall rounding (/ a b)))
         (r (- a (* b q)))
         (prototype (sxcl--float-prototype number divisor)))
    (values (cond ((not floating) q)
                  ((and (zerop q) (not (eq (sxcl--negative-sign-p number)
                                            (sxcl--negative-sign-p divisor)))) (float -0f0 (or prototype 1f0)))
                  (t (float q (or prototype 1f0))))
            (cond ((and (floatp number) (zerop number)) (float number prototype))
                  (prototype (float r prototype))
                  (t r)))))

(defun sxcl--nearest-even (ratio)
  (let ((base (elisp:truncate ratio)))
    (let ((distance (abs (- ratio base))))
      (if (or (< distance 1/2) (and (= distance 1/2) (evenp base)))
          base
        (if (minusp ratio) (1- base) (1+ base))))))

(defun sxcl--cl-round (number &optional (divisor 1))
  (sxcl--quotient 'round number divisor #'sxcl--nearest-even))

(defun fround (number &optional (divisor 1))
  (sxcl--quotient 'fround number divisor #'sxcl--nearest-even t))

(defun sxcl--cl-floor (number &optional (divisor 1))
  (sxcl--quotient 'floor number divisor #'elisp:floor))

(defun ffloor (number &optional (divisor 1))
  (sxcl--quotient 'ffloor number divisor #'elisp:floor t))

(defun sxcl--cl-ceiling (number &optional (divisor 1))
  (sxcl--quotient 'ceiling number divisor #'elisp:ceiling))

(defun fceiling (number &optional (divisor 1))
  (sxcl--quotient 'fceiling number divisor #'elisp:ceiling t))

(defun sxcl--cl-truncate (number &optional (divisor 1))
  (sxcl--quotient 'truncate number divisor #'elisp:truncate))

(defun ftruncate (number &optional (divisor 1))
  (sxcl--quotient 'ftruncate number divisor #'elisp:truncate t))

(defun mod (number divisor)
  (nth-value 1 (sxcl--quotient 'mod number divisor #'elisp:floor)))

(defun rem (number divisor)
  (nth-value 1 (sxcl--quotient 'rem number divisor #'elisp:truncate)))
