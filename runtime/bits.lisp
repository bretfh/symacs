;;;; bits.lisp --- Integer logic and generalized byte fields
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Adapted from Robert Smith's Miser src/numbers/bits.lisp at bd780c8.
;;;; See MISER-LICENSE. Use the editor's arbitrary precision operators.

(defun sxcl--check-integer (value)
  (unless (integerp value)
    (error 'type-error :datum value :expected-type 'integer))
  value)

(defun ash (integer count)
  (elisp:ash (sxcl--check-integer integer) (sxcl--check-integer count)))

(defun lognot (integer) (elisp:lognot (sxcl--check-integer integer)))

(defun logcount (integer)
  (elisp:logcount (sxcl--check-integer integer)))

(defun sxcl--bit-fold (op integers identity)
  (let ((result identity))
    (dolist (integer integers result)
      (sxcl--check-integer integer)
      (setq result
            (case op
              (:and (elisp:logand result integer))
              (:ior (elisp:logior result integer))
              (:xor (elisp:logxor result integer))
              (:eqv (elisp:lognot (elisp:logxor result integer))))))))

(defconstant boole-clr 0)
(defconstant boole-set 1)
(defconstant boole-1 2)
(defconstant boole-2 3)
(defconstant boole-c1 4)
(defconstant boole-c2 5)
(defconstant boole-and 6)
(defconstant boole-ior 7)
(defconstant boole-xor 8)
(defconstant boole-eqv 9)
(defconstant boole-nand 10)
(defconstant boole-nor 11)
(defconstant boole-andc1 12)
(defconstant boole-andc2 13)
(defconstant boole-orc1 14)
(defconstant boole-orc2 15)

(defun logand (&rest integers)
  "Return the bitwise intersection, or -1 with no arguments."
  (sxcl--bit-fold ':and integers -1))

(defun logior (&rest integers)
  "Return the bitwise union, or zero with no arguments."
  (sxcl--bit-fold ':ior integers 0))

(defun logxor (&rest integers)
  "Return the bitwise exclusive or, or zero with no arguments."
  (sxcl--bit-fold ':xor integers 0))

(defun logeqv (&rest integers)
  "Return the bitwise equivalence, or -1 with no arguments."
  (sxcl--bit-fold ':eqv integers -1))

(defun lognand (a b)
  "Return the complement of the bitwise intersection."
  (lognot (logand a b)))

(defun lognor (a b)
  "Return the complement of the bitwise union."
  (lognot (logior a b)))

(defun logandc1 (a b)
  "Return the intersection of complemented A and B."
  (logand (lognot a) b))

(defun logandc2 (a b)
  "Return the intersection of A and complemented B."
  (logand a (lognot b)))

(defun logorc1 (a b)
  "Return the union of complemented A and B."
  (logior (lognot a) b))

(defun logorc2 (a b)
  "Return the union of A and complemented B."
  (logior a (lognot b)))

(defun logtest (a b)
  "Return true if A and B have any set bits in common."
  (not (eql (logand a b) 0)))

(defun sxcl--bit-nonnegative (integer)
  (sxcl--check-integer integer)
  (when (minusp integer)
    (error 'type-error :datum integer :expected-type '(integer 0 *)))
  integer)

(defun logbitp (index integer)
  "Test bit INDEX, including sign-extension bits."
  (sxcl--bit-nonnegative index)
  (not (eql (logand (ash integer (- index)) 1) 0)))

(defun boole (operation a b)
  "Apply one of the sixteen BOOLE bitwise operations to integers A and B."
  (sxcl--check-integer a)
  (sxcl--check-integer b)
  (case operation
    ((0) 0) ((1) -1) ((2) a) ((3) b) ((4) (lognot a)) ((5) (lognot b))
    ((6) (logand a b)) ((7) (logior a b)) ((8) (logxor a b)) ((9) (logeqv a b))
    ((10) (lognand a b)) ((11) (lognor a b))
    ((12) (logandc1 a b)) ((13) (logandc2 a b))
    ((14) (logorc1 a b)) ((15) (logorc2 a b))
    (otherwise (error 'type-error :datum operation :expected-type '(integer 0 15)))))

(defun byte (size position)
  "Construct a byte specifier with nonnegative SIZE and POSITION."
  (cons (sxcl--bit-nonnegative size) (sxcl--bit-nonnegative position)))

(defun sxcl--bit-spec (specifier)
  (unless (and (consp specifier) (integerp (car specifier)) (integerp (cdr specifier))
               (not (minusp (car specifier))) (not (minusp (cdr specifier))))
    (error 'type-error :datum specifier
           :expected-type '(cons (integer 0 *) (integer 0 *))))
  (values (car specifier) (cdr specifier)))

(defun byte-size (specifier)
  "Return a byte specifier's size."
  (values (sxcl--bit-spec specifier)))

(defun byte-position (specifier)
  "Return a byte specifier's position."
  (multiple-value-bind (size position) (sxcl--bit-spec specifier)
    (declare (ignore size))
    position))

(defun ldb (bytespec integer)
  "Extract an unsigned byte from INTEGER."
  (sxcl--check-integer integer)
  (multiple-value-bind (size position) (sxcl--bit-spec bytespec)
    (let ((shifted (ash integer (- position))))
      (cond ((eql size 0) 0)
            ((and (not (minusp shifted)) (>= size (integer-length shifted))) shifted)
            (t (logand shifted (1- (ash 1 size))))))))

(defun ldb-test (bytespec integer)
  "Test a byte without constructing an unbounded mask for a negative integer."
  (sxcl--check-integer integer)
  (multiple-value-bind (size position) (sxcl--bit-spec bytespec)
    (let ((shifted (ash integer (- position))))
      (cond ((eql size 0) nil)
            ((and (minusp shifted) (> size (integer-length shifted))) t)
            (t (not (eql (ldb (byte size 0) shifted) 0)))))))

(defun mask-field (bytespec integer)
  "Extract a field without shifting its bits down."
  (ash (ldb bytespec integer) (byte-position bytespec)))

(defun dpb (newbyte bytespec integer)
  "Replace INTEGER's byte with the low bits of NEWBYTE."
  (sxcl--check-integer newbyte)
  (sxcl--check-integer integer)
  (multiple-value-bind (size position) (sxcl--bit-spec bytespec)
    (cond ((eql size 0) integer)
          (t (logxor integer
                     (ash (logxor (ldb bytespec integer) (ldb (byte size 0) newbyte))
                          position))))))

(defun deposit-field (newbyte bytespec integer)
  "Replace INTEGER's field with the corresponding bits of NEWBYTE."
  (dpb (ldb bytespec newbyte) bytespec integer))

(defun sxcl--field-place (op put spec place env)
  (multiple-value-bind (vars inputs stores write read) (get-setf-expansion place env)
    (unless (= (length stores) 1) (error "Expected a single integer place"))
    (let ((field (gensym)) (value (gensym)))
      (values (cons field vars) (cons spec inputs) (list value)
              `(let ((,(car stores) (,put ,value ,field ,read)))
                 ,write ,value)
              `(,op ,field ,read)))))

(define-setf-expander ldb (spec place &environment env)
  (sxcl--field-place 'ldb 'dpb spec place env))

(define-setf-expander mask-field (spec place &environment env)
  (sxcl--field-place 'mask-field 'deposit-field spec place env))
