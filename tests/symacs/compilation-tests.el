;;; compilation-tests.el --- CL compilation boundaries and diagnostics
;; SPDX-License-Identifier: GPL-3.0-or-later

;; ZEROP uses numeric equality once the function name is resolved.
(let* ((fn (car (sxcl-eval-string "(lambda (x) (zerop x))" t)))
       (slow (car (sxcl-eval-string "(lambda (x) (declare (notinline zerop)) (zerop x))" t))))
  (sxcl-check (string-match "\tcl-num-eq" (sxcl--disassembly (sxcl--function-code fn)))
              'inline-zerop)
  (sxcl-check (not (string-match "\tcl-num-eq" (sxcl--disassembly (sxcl--function-code slow))))
              'notinline-zerop)
  (dolist (x (car (sxcl-eval-string
                   "(list 0 1 -1 (1+ most-positive-fixnum) 1/2 0f0 -0d0 0.5d0
                          #c(0d0 -0d0) #c(0 1) #c(1/2 -1/3))")))
    (sxcl-check (eq (funcall fn x) (funcall slow x)) (list 'numeric-zerop x)))
  (sxcl-check (condition-case nil (progn (funcall fn :bad) nil) (error t))
              'zerop-type-error))
(sxcl-check
 (equal (sxcl-eval-string
         "(funcall (lambda () (let ((i -1))
                               (values (zerop (incf i)) i
                                       (flet ((zerop (x) (1+ x))) (zerop 9))))))" t)
        '(t 0 10))
 'zerop-evaluation-and-shadowing)

(let* ((fn (car (sxcl-eval-string
                 "(lambda (x y v)
                    (declare (type fixnum x))
                    (setf (aref v x) (+ (aref v x) y))
                    (list (+ x 1) (- x 1) (- x y) (* x y) (/ x y)
                          (= x y) (evenp x) (oddp y)))" t)))
       (listing (sxcl--disassembly (sxcl--function-code fn))))
  (dolist (op '("cl-add" "cl-sub" "cl-mul" "cl-div" "cl-num-eq"
                "cl-evenp" "cl-oddp" "cl-inc" "cl-dec" "cl-aref" "cl-aset"))
    (sxcl-check (string-match (concat "\t" op "\\>") listing) (list 'missing-op op listing))))
(let* ((fn (car (sxcl-eval-string
                 "(lambda (x y) (declare (notinline +)) (+ x y))" t)))
       (listing (sxcl--disassembly (sxcl--function-code fn))))
  (sxcl-check (not (string-match "\tcl-add" listing)) 'notinline-add))

(let* ((fn (car (sxcl-eval-string
                 "(lambda (x flag)
                    (declare (type double-float x))
                    (let* ((s (if flag 1f0 2d0)) (next (* s 2d0)))
                      (incf x (/ next 2d0))
                      (setq s (- x s))
                      s))" t)))
       (listing (sxcl--disassembly (sxcl--function-code fn))))
  (dolist (op '("cl-finit" "cl-fset" "cl-fbox" "cl-fmul" "cl-fdiv" "cl-fadd" "cl-fsub"))
    (sxcl-check (string-match (concat "\t" op "\\>") listing) (list 'missing-op op listing)))
  (sxcl-check (= (funcall fn 7.0 t) 7.0) 'unboxed-mixed-floats))

(let* ((fn (car (sxcl-eval-string
                 "(lambda (n) (declare (type fixnum n))
                    (let ((s 0)) (dotimes (i n s) (incf s i))))" t)))
       (listing (sxcl--disassembly (sxcl--function-code fn))))
  (dolist (op '("cl-arg" "cl-iinit" "cl-iset" "cl-ilt" "cl-iadd" "cl-iget"))
    (sxcl-check (string-match (concat "\t" op "\\>") listing) (list 'missing-op op listing)))
  (sxcl-check (not (string-match "\tvarbind" listing)) (list 'loop-binding listing))
  (sxcl-check (= (funcall fn 100) 4950) 'integer-sum))
(let* ((fn (car (sxcl-eval-string
                 "(lambda (n) (declare (type fixnum n))
                    (let ((s 0)) (loop for i from 0 below n by 2 do (incf s i)) s))" t)))
       (listing (sxcl--disassembly (sxcl--function-code fn))))
  (sxcl-check (string-match "\tcl-istep" listing) (list 'loop-step listing))
  (sxcl-check (= (funcall fn 10) 20) 'integer-step))

(sxcl-check
 (equal (sxcl-eval-string
         "(funcall (lambda (n)
                     (let ((x 0) (s 2d0))
                       (setq x (list n))
                       (incf s 1)
                       (elisp:garbage-collect)
                       (list x s (setq x 40) (incf x 2)))) 17)" t)
        '(((17) 3.0 40 42)))
 'integer-spill-across-gc)

;; Recursive bytecode uses bounded groups of frames. Check the public
;; backtrace and dynamic binding both within and across those groups.
(defvar sxcl-test-depth :outer)
(defun sxcl-test-stack ()
  (garbage-collect)
  (let ((i 0) frames entry)
    (while (setq entry (backtrace-frame i))
      (when (eq (cadr entry) 'sxcl-test-recur)
        (push (nth 2 entry) frames))
      (setq i (1+ i)))
    (list sxcl-test-depth (length frames) (car frames))))
(defun sxcl-test-recur (sxcl-test-depth)
  (cond ((= sxcl-test-depth 0) (sxcl-test-stack))
        ((< sxcl-test-depth 0) (throw 'sxcl-test-exit sxcl-test-depth))
        (t (sxcl-test-recur (1- sxcl-test-depth)))))
(byte-compile 'sxcl-test-recur)
(sxcl-check (equal (sxcl-test-recur 53) '(0 54 53)) 'recursive-backtrace)
(sxcl-check (eq sxcl-test-depth :outer) 'recursive-dynamic-binding)

(defun sxcl-test-unwind (sxcl-test-depth)
  (if (= sxcl-test-depth 0)
      (throw 'sxcl-test-exit sxcl-test-depth)
    (1+ (sxcl-test-unwind (1- sxcl-test-depth)))))
(byte-compile 'sxcl-test-unwind)
(sxcl-check (and (eq (catch 'sxcl-test-exit (sxcl-test-unwind 49)) 0)
                 (eq sxcl-test-depth :outer)) 'recursive-unwind)
(let ((max-lisp-eval-depth 120))
  (sxcl-check (condition-case nil (progn (sxcl-test-unwind 300) nil)
                (error t)) 'recursive-depth-limit))
(sxcl-check (eq sxcl-test-depth :outer) 'recursive-depth-restored)

;; Redefinition followed by GC must not discard the active program.
(defun sxcl-test-replace (n)
  (if (= n 2)
      (progn (fset 'sxcl-test-replace (lambda (ignored) 40))
             (garbage-collect)
             (sxcl-test-replace 1))
    (1+ (sxcl-test-replace (1- n)))))
(byte-compile 'sxcl-test-replace)
(sxcl-check (= (sxcl-test-replace 4) 42) 'recursive-live-function)

(sxcl-check
 (equal (sxcl-eval-string
         "(defun sxcl-recursive-sum (n x y)
            (if (zerop n)
                (progn (elisp:garbage-collect) (+ x y))
                (+ n (sxcl-recursive-sum (1- n) y x))))
          (values (sxcl-recursive-sum 53 2 3) (sxcl-recursive-sum 1 2 3))" t)
        '(1436 6))
 'recursive-cl-frames)

;; A fused update can overflow, return its value, or see a non-integer
;; after a prior iteration. Compare with the interpreter in every case.
(let* ((source '(lambda (x y)
                  (let ((s x) (i 0))
                    (while (< i 4) (setq s (+ s y) i (1+ i)))
                    (list s (setq s (- s y)) (setq i (1- i))))))
       (fn (byte-compile (copy-tree source))))
  (dolist (pair (list (list most-positive-fixnum 1) (list most-negative-fixnum -1)
                      '(7 3) '(1.5 2.5) '(12 -3)))
    (sxcl-check (equal (apply source pair) (apply fn pair)) (list 'vm-update pair))))
(dolist (form '((let ((x 1.5) (y -2.0) (n 3)) (+ x (/ y n)))
                (let ((x 1.5) (y -2.0) (n 3)) (- x (/ y n)))
                (let ((x 3) (y 4)) (list (< x y) (>= x y) (<= y x) (> y x) (= x x)))
                (let ((v (make-bit-vector 65 0))) (aset v 64 1) (aref v 64))))
  (sxcl-check-form form (eval form)))

;; A failed step must leave the last accepted index in its slot.
;; Compare interpreted and compiled loops for both endpoint conventions,
;; a late promotion to bignum, and a live float changing representation.
(dolist (src
         '("(let ((i 0) (j 0) (sum 0))
              (loop while (< i 21) do (setq sum (+ sum j) i (+ i 2) j i))
              (values i j sum))"
           "(let ((s 0)) (loop for i from 1 to 19 by 3 do (incf s i)
                                finally (return (values s i))))"
           "(let ((s 0)) (loop for i downfrom 19 above 1 by 3 do (incf s i)
                                finally (return (values s i))))"
           "(let ((s 0)) (loop for i downfrom 19 downto 1 by 3 do (incf s i)
                                finally (return (values s i))))"
           "(let ((s 0)) (loop for i from 5 below 5 do (incf s i)
                                finally (return (values s i))))"
           "(let ((s (- most-positive-fixnum 16)) (x 0d0))
              (dotimes (i 19 (values s x)) (incf x 0.5d0) (incf s i)))"
           "(let ((s 16777216f0))
              (dotimes (i 33 (values s (type-of s))) (incf s 1f0)))"
           "(let ((s 0f0))
              (dotimes (i 29 (values s (type-of s)))
                (incf s (/ (if (oddp i) 1f0 -1f0) (1+ i)))))"
           "(let ((s 0f0))
              (dotimes (i 23 (values s (type-of s)))
                (incf s (if (evenp i) 0.25f0 0.5d0))))"
           "(let ((s 0d0))
              (handler-case (dotimes (i 12 s) (incf s (/ 1d0 (- i 6))))
                (arithmetic-error () s)))"))
  (let* ((form (concat "(funcall (lambda () " src "))"))
         (expected (sxcl-eval-string form)))
    (sxcl-check (equal expected (sxcl-eval-string form t)) (list 'slot-loop src))))

(let* ((lexical-binding t)
       (source '(lambda (n)
                  (let ((i 0) (s 0.0) (x 0))
                    (while (< i n)
                      (setq s (+ s (/ (if (= (logand i 1) 0) 1.0 -1.0) (1+ i)))
                            x (+ x i) i (1+ i)))
                    (list s i x))))
       (fn (byte-compile (copy-tree source)))
       (slow (eval (copy-tree source) t)))
  (dolist (n '(0 1 2 9 321))
    (sxcl-check (equal (funcall fn n) (funcall slow n)) (list 'lexical-loop n))))

;; Dynamic arithmetic must publish complete iterations on a side exit.
;; The second update can overflow after the first one has succeeded.
(let* ((lexical-binding nil)
       (source '(lambda (n start)
                  (let ((i 0) (s 0.0) (x start))
                    (while (< i n)
                      (setq s (+ s (/ (if (= 0 (logand i 1)) 1.0 -1.0) (1+ i)))
                            x (+ x i) i (1+ i)))
                    (list s x i))))
       (fast (byte-compile (copy-tree source))))
  (dolist (x (list 0 2.5 (- most-positive-fixnum 7)))
    (dolist (n '(0 1 3 10 1024))
      (sxcl-check (equal (funcall source n x) (funcall fast n x))
                  (list 'dynamic-loop n x)))))

;; A stride can change during the loop. Only an invariant step may
;; move out of the instruction stream. Check the final counter too.
(dolist (lexical-binding '(nil t))
  (dolist (src '((lambda (v)
                   (let ((i 29))
                     (while (>= i 0) (aset v i 1) (setq i (- i 3)))
                     (list i v)))
                 (lambda (v)
                   (let ((i 0) (j 0) (sum 0))
                     (while (< i 21)
                       (setq sum (+ sum j) i (+ i 2) j i))
                     (list i j sum)))
                 (lambda (v)
                   (let ((i 0) (d 1))
                     (while (< i 30)
                       (aset v i 1) (setq d (1+ d) i (+ i d)))
                     (list i d v)))
                 (lambda (v)
                   (let ((i 0) (n 30))
                     (while (< i n)
                       (aset v i i) (setq n (1- n) i (1+ i)))
                     (list i n v)))))
    (let ((fn (byte-compile (copy-tree src)))
          (slow (eval (copy-tree src) lexical-binding)))
      (sxcl-check (equal (funcall fn (make-vector 30 0))
                         (funcall slow (make-vector 30 0)))
                  (list 'loop-stride lexical-binding src)))))
(sxcl-check
 (equal (sxcl-eval-string
         "(funcall (lambda ()
                     (let ((a (make-array 20 :element-type 'bit :initial-element 0)))
                       (loop for i downfrom 19 downto 1 by 3 do (setf (aref a i) 1)
                             finally (return (values i (coerce a 'list)))))))" t)
        '(1 (0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1 0 0 1)))
 'descending-counted-array)

;; An array error after several successful trips must leave the earlier
;; stores intact and the first out-of-range operation must still signal.
(let* ((source '(lambda (v n)
                  (let ((j 0))
                    (while (< j n) (aset v j 1) (setq j (1+ j)))
                    j)))
       (fn (byte-compile (copy-tree source))))
  (dolist (v (list (make-vector 7 0) (make-bit-vector 7 0)))
    (sxcl-check (condition-case nil (progn (funcall fn v 9) nil)
                  (args-out-of-range t)) 'dynamic-loop-bounds)
    (dotimes (i 7) (sxcl-check (= (aref v i) 1) 'dynamic-loop-store))))

;; Even a call that originally resolved to a built-in may now observe
;; the real binding, change it, collect, or exit non-locally.
(defvar sxcl-test-total :outside)
(fset 'sxcl-test-bits (symbol-function 'logand))
(let ((fn (byte-compile
           '(lambda (n)
              (let ((i 0) (sxcl-test-total 0))
                (while (< i n)
                  (setq sxcl-test-total (+ sxcl-test-total (sxcl-test-bits i 1))
                        i (1+ i)))
                sxcl-test-total)))))
  (sxcl-check (= (funcall fn 10) 5) 'dynamic-loop-builtin)
  (fset 'sxcl-test-bits
        (lambda (i mask)
          (when (= i 3) (garbage-collect) (throw 'sxcl-total sxcl-test-total))
          (+ mask sxcl-test-total)))
  (sxcl-check (= (catch 'sxcl-total (funcall fn 10)) 7) 'dynamic-loop-observed)
  (sxcl-check (eq sxcl-test-total :outside) 'dynamic-loop-restored))

;; Keep the lexical compiler's private slots distinct from dynamic
;; bindings and from cells shared with a closure.
(let* ((lexical-binding t)
       (fn (byte-compile
            '(lambda (n)
               (let ((i 0) (s 0.0))
                 (while (< i n)
                   (setq s (+ s (/ (if (< i 1) 1.0 3.0) 2))
                         i (1+ i)))
                 (list s i)))))
       (listing (sxcl--disassembly fn)))
  (dolist (op '("cl-iinit" "cl-iadd" "cl-finit" "cl-fdiv" "cl-fadd" "cl-fbox"))
    (sxcl-check (string-match (concat "\t" op "\\>") listing)
                (list 'lexical-instruction op listing)))
  (sxcl-check (equal (funcall fn 4) '(5.0 4)) 'lexical-mixed-loop)
  (dolist (source
           '((lambda (x) (let ((s 0.0)) (setq s x) (setq s (/ s 2)) s))
             (lambda (x) (let ((s 2.5))
                           (setq s (+ s (progn (setq s 30.0) x)))
                           (list s (setq s (1+ s)) (setq s (1- s)))))
             (lambda (x) (let ((i 0))
                           (setq i (list x)) (garbage-collect)
                           (list i (setq i 2) (setq i (1+ i)))))
             (lambda (x) (let ((s 0.0))
                           (let ((read (lambda () s)))
                             (setq s (+ s x)) (funcall read))))
             (lambda (x) (let ((sxcl-test-depth 0.0))
                           (setq sxcl-test-depth (+ sxcl-test-depth x))
                           (symbol-value 'sxcl-test-depth)))))
    (let ((interpreted (eval (copy-tree source) t))
          (compiled (byte-compile (copy-tree source))))
      (dolist (x '(7 2.5 -3))
        (sxcl-check (equal (funcall interpreted x) (funcall compiled x))
                    (list 'lexical-value source x))))))
(sxcl-check (eq sxcl-test-depth :outer) 'lexical-special-restored)

;; A non-tail call consumes only the primary value. Exercise all five
;; argument positions after GC and forward multiple values separately.
(sxcl-check
 (equal (sxcl-eval-string
         "(defun sxcl-direct-five (a b c d e)
            (elisp:garbage-collect)
            (list e d c b a))
          (defun sxcl-pair-result (n) (values n (1+ n)))
          (defun sxcl-primary-results (n)
            (values (sxcl-direct-five n 2 3 4 5)
                    (+ n (sxcl-pair-result n))))
          (multiple-value-call #'values
            (sxcl-primary-results 1) (sxcl-pair-result 6))" t)
        '((5 4 3 2 1) 2 6 7))
 'nested-cl-arguments-and-values)

;; Capturing lexical state can require an ordinary function call.
;; Both the environment and the arguments must survive collection.
(sxcl-check
 (equal (sxcl-eval-string
         "(let ((bias 7))
            (defun sxcl-captured-five (a b c d e)
              (elisp:garbage-collect)
              (list bias e d c b a)))
          (defun sxcl-call-five (n) (sxcl-captured-five n 2 3 4 5))
          (sxcl-call-five 1)" t)
        '((7 5 4 3 2 1)))
 'nested-closure-args)

;; A direct call may bind a buffer-local parameter. Preserve both the
;; buffer's value and the outer binding on normal and non-local returns.
(defvar sxcl-test-local :default)
(defun sxcl-test-local-leaf (sxcl-test-local escape)
  (garbage-collect)
  (if escape (throw 'sxcl-local sxcl-test-local) sxcl-test-local))
(defun sxcl-test-local-caller (n escape)
  (sxcl-test-local-leaf (1+ n) escape))
(byte-compile 'sxcl-test-local-leaf)
(byte-compile 'sxcl-test-local-caller)
(with-temp-buffer
  (set (make-local-variable 'sxcl-test-local) :buffer)
  (sxcl-check (and (= (sxcl-test-local-caller 10 nil) 11)
                   (eq sxcl-test-local :buffer)
                   (= (catch 'sxcl-local (sxcl-test-local-caller 20 t)) 21)
                   (eq sxcl-test-local :buffer))
              'nested-buffer-local))
(sxcl-check (eq sxcl-test-local :default) 'nested-default-restored)

;; A return into arithmetic must still promote and accept non-fixnums.
(defun sxcl-test-identity (x) x)
(defun sxcl-test-add-result (x y) (+ x (sxcl-test-identity y)))
(byte-compile 'sxcl-test-identity)
(byte-compile 'sxcl-test-add-result)
(dolist (pair (list '(9 -2) '(10 1.25) (list most-positive-fixnum 1)
                    (list most-negative-fixnum -1)))
  (sxcl-check (equal (apply '+ pair) (apply 'sxcl-test-add-result pair))
              (list 'nested-add pair)))
(sxcl-check
 (equal (sxcl-eval-string
         "(defun sxcl-return-number (x) x)
          (defun sxcl-add-result (x y) (+ x (sxcl-return-number y)))
          (values (= (sxcl-add-result most-positive-fixnum 1)
                     (1+ most-positive-fixnum))
                  (sxcl-add-result 1 1/2)
                  (sxcl-add-result 2 3.5d0))" t)
        (sxcl-eval-string "(values t 3/2 5.5d0)"))
 'nested-cl-add)
(sxcl-check
 (equal (sxcl-eval-string
         "(defun sxcl-divide-result (x y) (/ x (sxcl-return-number y)))
          (values (sxcl-divide-result 7 2) (sxcl-divide-result -6 2)
                  (sxcl-divide-result 3 2d0)
                  (handler-case (sxcl-divide-result 1 0)
                    (arithmetic-error () :zero)))" t)
        (sxcl-eval-string "(values 7/2 -3 1.5d0 :zero)"))
 'nested-cl-divide)

;; Switch code objects, arities and dynamic bindings across the limit
;; of one stack group. Collect while the caller's program is suspended.
(defun sxcl-test-chain-a (n sxcl-test-depth)
  (if (= n 0) (progn (garbage-collect) sxcl-test-depth)
    (1+ (sxcl-test-chain-b (1- n) sxcl-test-depth 1))))
(defun sxcl-test-chain-b (n value delta)
  (+ delta (sxcl-test-chain-a (1- n) value)))
(byte-compile 'sxcl-test-chain-a)
(byte-compile 'sxcl-test-chain-b)
(sxcl-check (and (= (sxcl-test-chain-a 40 2) 42) (eq sxcl-test-depth :outer))
            'mutual-elisp-frames)
(sxcl-check
 (equal (sxcl-eval-string
         "(defun sxcl-chain-a (n x)
            (if (zerop n) (progn (elisp:garbage-collect) x)
                (1+ (sxcl-chain-b (1- n) x 1))))
          (defun sxcl-chain-b (n x d) (+ d (sxcl-chain-a (1- n) x)))
          (sxcl-chain-a 40 2)" t)
        '(42))
 'mutual-cl-frames)

(fset 'sxcl-test-mask (symbol-function 'logand))
(let ((fn (byte-compile '(lambda (x) (sxcl-test-mask x 1)))))
  (sxcl-check (= 1 (funcall fn 3)) 'mask-subr)
  (fset 'sxcl-test-mask (lambda (x y) (+ x y)))
  (sxcl-check (= 4 (funcall fn 3)) 'mask-redefined))

;; The collector must see boxed values owned only by the native frame.
(sxcl-check
 (equal (sxcl-eval-string
         "(funcall (lambda ()
                     (let ((x 1d0))
                       (incf x 1)
                       (let ((prior x))
                         (elisp:garbage-collect)
                         (incf x 1)
                         (let ((same (eq x x)))
                           (setq x (list x prior))
                           (elisp:garbage-collect)
                           (and same (equal x '(3d0 2d0))))))))" t)
        '(t))
 'float-boxes-across-gc)

(sxcl-check
 (equal (sxcl-eval-string
         "(macrolet ((pair (op)
                       `(list ',op (lambda (x y) (,op x y))
                                   (lambda (x y) (declare (notinline ,op)) (,op x y))
                                   (lambda (x y)
                                     (let ((v 0d0))
                                       (setq v x)
                                       (setq v (,op v y)))))))
            (flet ((capture (fn x y)
                     (handler-case (funcall fn x y)
                       (arithmetic-error (e)
                         (list (type-of e) (arithmetic-error-operands e)))
                       (type-error (e) (list (type-of e) (type-error-datum e))))))
              (let ((numbers (list 0 1 -1 2 -3 most-positive-fixnum most-negative-fixnum
                                   (+ (ash 1 56) (ash 1 32) 1) (ash 1 65)
                                   3/7 -2/5 0f0 -0f0 0d0 -0d0 1.5f0 -2.5d0
                                   least-positive-single-float most-positive-single-float
                                   least-positive-double-float most-positive-double-float
                                   #c(3 4) #c(1/2 -1/3))))
                (dolist (ops (list (pair +) (pair -) (pair *) (pair /) (pair =)) t)
                  (dolist (a numbers)
                    (dolist (b numbers)
                      (let ((fast (capture (second ops) a b))
                            (slow (capture (third ops) a b))
                            (slot (capture (fourth ops) a b)))
                        (unless (and (equal fast slow) (equal slot slow))
                          (error \"Mismatch on (~S ~S ~S), got ~S and ~S, expected ~S\"
                                 (first ops) a b fast slot slow)))))))))" t)
        '(t))
 'numeric-instructions-match-notinline)

(let ((default-directory (file-name-as-directory
                          (expand-file-name "compile-units" (getenv "SXCL_BUILD_ROOT")))))
  (make-directory default-directory t)
  (sxcl--file-output "first.lisp"
    ";; Caller precedes both definitions.\n(defun sxcl-first (x)
       (values (sxcl-later x) (funcall #'sxcl-later x)))" :supersede)
  (sxcl--file-output "last.lisp" "(defun sxcl-later (x) (+ x 2))" :supersede)
  (sxcl--file-output "warning.lisp"
    "(eval-when (:compile-toplevel) (warn \"warning from expansion\"))" :supersede)
  (sxcl--file-output "broken.lisp" "(defun sxcl-broken () (abandoned))\n(" :supersede)
  (dolist (compiled '(nil t))
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((seen nil) (*error-output* (make-string-output-stream)))
                (handler-bind ((style-warning (lambda (w)
                                                (push (princ-to-string w) seen)
                                                (muffle-warning w))))
                  (multiple-value-bind (file warnings failure) (compile-file \"first.lisp\")
                    (values (pathnamep file) warnings failure (length seen)
                            (and (search \"first.lisp:2: Undefined function sxcl-later in sxcl-first\"
                                         (car seen)) t)
                            (get-output-stream-string *error-output*)))))" compiled)
            '(t t nil 1 t "")) 'unit-source-diagnostic)
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((*error-output* (make-string-output-stream)))
                (multiple-value-bind (path warnings failure) (compile-file \"warning.lisp\")
                  (values (pathnamep path) warnings failure
                          (and (search \"warning from expansion\"
                                       (get-output-stream-string *error-output*)) t))))" compiled)
            '(t t t t)) 'unit-non-style-warning)
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((*error-output* (make-string-output-stream)))
                (with-compilation-unit ()
                  (compile-file \"first.lisp\")
                  (with-compilation-unit () (compile-file \"last.lisp\")))
                (values (fboundp 'sxcl-later) (get-output-stream-string *error-output*)))" compiled)
            '(nil "")) 'unit-forward-call)
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((count 0))
                (handler-bind ((style-warning (lambda (w) (incf count) (muffle-warning w))))
                  (with-compilation-unit ()
                    (compile-file \"first.lisp\")
                    (with-compilation-unit (:override t)
                      (compile-file \"first.lisp\"))
                    (unless (= count 1) (error \"override lost\"))
                    (compile-file \"last.lisp\")))
                count)" compiled)
            '(1)) 'unit-override)
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((*error-output* (make-string-output-stream)))
                (handler-case (compile-file \"broken.lisp\") (error () nil))
                (compile-file \"last.lisp\")
                (get-output-stream-string *error-output*))" compiled)
            '("")) 'unit-abort)
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((*error-output* (make-string-output-stream)))
                (multiple-value-bind (fn w fail)
                    (compile nil '(lambda () (sxcl-missing) (sxcl-missing)))
                  (values (compiled-function-p fn) w fail
                          (count #\\Newline (get-output-stream-string *error-output*)))))" compiled)
            '(t t nil 1)) 'compile-warning)
    (sxcl-check
     (equal (sxcl-eval-string
             "(multiple-value-bind (fn warnings failure)
                  (compile nil '(lambda (x)
                                  (declare (ftype (function (integer) integer) sxcl-promised))
                                  (flet ((sxcl-local (n) (sxcl-promised n)))
                                    (sxcl-local x))))
                (values (compiled-function-p fn) warnings failure))" compiled)
            '(t nil nil)) 'declared-reference))
  ;; A lexical Elisp extension invokes the CL compiler. The lexical
  ;; pass has already decided that the binding in the callee is dynamic.
  (let ((lexical-binding t))
    (sxcl-eval-string
     "(defvar *unit-binding* :outside)
      (defun unit-binding () *unit-binding*)
      (defun unit-live () (let ((*unit-binding* :live)) (unit-binding)))")
    (sxcl--file-output "binding.lisp"
      "(defun unit-disk () (let ((*unit-binding* :disk)) (unit-binding)))" :supersede)
    (sxcl-check (equal (sxcl-eval-string
                        "(compile 'unit-live)
                         (load (compile-file \"binding.lisp\"))
                         (values (let ((*unit-binding* :memory)) (unit-binding))
                                 (unit-live) (unit-disk) (unit-binding))" t)
                       '(:memory :live :disk :outside)) 'compile-from-lexical-elisp)
    (sxcl-check lexical-binding 'caller-binding-restored))
  (save-window-excursion
    (sxcl-check (equal (sxcl--compile-for-editor "first.lisp" nil)
                       (expand-file-name "first.sxclc")) 'editor-output)
    (sxcl-check (and (equal (buffer-name) "*SXCL Compilation*")
                     buffer-read-only (eq (key-binding "\r") 'sxcl-visit-diagnostic)
                     (eq (key-binding "q") 'quit-window)
                     (looking-at ".*Undefined function sxcl-later")) 'editor-warning)
    (sxcl-visit-diagnostic)
    (sxcl-check (and (equal buffer-file-name (expand-file-name "first.lisp"))
                     (looking-at "(defun sxcl-first")) 'editor-source)
    (sxcl-pop-definition)
    (sxcl--compile-for-editor "warning.lisp" nil)
    (sxcl-check (looking-at ".*warning from expansion") 'editor-compile-time)
    (sxcl--compile-for-editor "last.lisp" nil)
    (sxcl-check (eobp) 'editor-refresh))
  (sxcl-check (equal (sxcl-eval-string
                      "(load \"first.sxclc\") (load \"last.sxclc\") (sxcl-first 40)")
                     '(42 42)) 'unit-runtime))
(princ "Compilation units, forward calls, warning flags and cleanup passed.\n")
