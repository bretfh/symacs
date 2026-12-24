;;; sxcl-primitives.el --- Common Lisp operations on editor objects
;; SPDX-License-Identifier: GPL-3.0-or-later

(defconst sxcl--complex-tag 'sxcl-complex)

(defun sxcl--complex-p (value)
  (and (recordp value) (eq (aref value 0) sxcl--complex-tag)))

(defun sxcl--cl-numberp (value)
  (or (numberp value) (sxcl--complex-p value)))

(defun sxcl--cl-equal (a b)
  ;; A displaced string or bit vector has a descriptor, but EQUAL
  ;; compares the active elements just as it does for a native vector.
  (cond ((eq a b) t)
        ((sxcl--cl-numberp a) (sxcl-eql a b))
        ((and (consp a) (consp b))
         (while (and (consp a) (consp b) (sxcl--cl-equal (car a) (car b)))
           (setq a (cdr a) b (cdr b)))
         (if (and (consp a) (consp b)) nil (sxcl--cl-equal a b)))
        ((and (sxcl--pathname-class-p (sxcl--instance-class a))
              (sxcl--pathname-class-p (sxcl--instance-class b)))
         (and (eq (sxcl--instance-class a) (sxcl--instance-class b))
              (equal (sxcl--path-text a) (sxcl--path-text b))
              (or (not (save-match-data (string-match "[*?]" (sxcl--path-text a))))
                  (sxcl--same-pattern-p a b))))
        ((or (sxcl--array-header a) (sxcl--array-header b))
         (and (or (and (sxcl--cl-stringp a) (sxcl--cl-stringp b))
                  (and (sxcl--bit-vector-p a) (sxcl--bit-vector-p b)))
              (sxcl--equal-vector-elements a b)))
        ;; General vectors and hash tables compare by identity in CL.
        ((or (vectorp a) (hash-table-p a)) nil)
        (t (equal a b))))

(defun sxcl--checked-complex-p (value)
  ;; Validate operands while choosing between native and complex arithmetic.
  (cond ((numberp value) nil)
        ((sxcl--complex-p value) t)
        (t (sxcl--cl-error (car (sxcl--exported sxcl--cl "type-error"))
                           :datum value :expected-type 'number))))

(defun sxcl--complex-operands-p (numbers &optional complex)
  (dolist (value numbers)
    (when (sxcl--checked-complex-p value) (setq complex t)))
  complex)

(defun sxcl--float-prototype (a b)
  ;; Rational operands take the format of the other operand.
  (cond ((and (floatp a) (not (sxcl--single-float-p a))) a)
        ((floatp b) b)
        ((floatp a) a)))

(defun sxcl--float-error (name op args)
  (sxcl--cl-error (car (sxcl--exported sxcl--cl name))
                  :operation (car (sxcl--exported sxcl--cl (symbol-name op)))
                  :operands args))

(defun sxcl--float-step (op a b prototype args)
  ;; Infinities are separate editor objects. Signal at the CL boundary,
  ;; including when only the final conversion to single overflows.
  (let* ((x (float a prototype)) (y (float b prototype))
         (lost (or (and (floatp x) (zerop x) (not (zerop a)))
                   (and (floatp y) (zerop y) (not (zerop b)))))
         (raw (and (not lost) (floatp x) (floatp y) (funcall op x y)))
         (result (and (floatp raw) (float raw prototype))))
    (cond (lost (sxcl--float-error "floating-point-underflow" op args))
          ((not (floatp result))
           (sxcl--float-error "floating-point-overflow" op args))
          ((and (zerop result) (memq op '(* /)) (not (zerop x)) (not (zerop y)))
           (sxcl--float-error "floating-point-underflow" op args))
          (t result))))

(defun sxcl--real-operation (op args)
  ;; Round each step before promoting the result for the next operand.
  (if (not (some 'floatp args)) (apply op args)
    (let ((value (car args)))
      (when (and (not (cdr args)) (memq op '(- /)))
        (setq value (sxcl--float-step op (if (eq op '-) -0.0 1) value value args)))
      (dolist (other (cdr args) value)
        (let ((prototype (sxcl--float-prototype value other)))
          (setq value
                (if prototype (sxcl--float-step op value other prototype args)
                  (funcall op value other))))))))

(defun sxcl--cl-multiply (&rest numbers)
  (if (sxcl--complex-operands-p numbers)
      (sxcl--complex-product numbers)
    (sxcl--real-operation '* numbers)))

(defun sxcl--cl-zerop (value)
  (if (sxcl--checked-complex-p value)
      (and (zerop (aref value 1)) (zerop (aref value 2)))
    (zerop value)))

(defun sxcl--cl-numeric-equal (first &rest rest)
  (if (sxcl--complex-operands-p rest (sxcl--checked-complex-p first))
      (sxcl--complex-equal first rest)
    (apply '= first rest)))

(defun sxcl--cl-distinct (first &rest rest)
  ;; CL compares every pair. The editor compares adjacent values.
  (let ((complex (sxcl--complex-operands-p rest (sxcl--checked-complex-p first))))
    (catch 'duplicate
      (while rest
        (dolist (other rest)
          (when (if complex (sxcl--complex-equal first (list other)) (= first other))
            (throw 'duplicate nil)))
        (setq first (pop rest)))
      t)))

(defun sxcl--cl-abs (value)
  (cond ((sxcl--checked-complex-p value) (sxcl--magnitude value))
        ((floatp value) (float (abs value) value))
        (t (abs value))))

(defun sxcl--checked-real (value)
  (if (numberp value) value
    (sxcl--cl-error (car (sxcl--exported sxcl--cl "type-error"))
                    :datum value :expected-type (car (sxcl--exported sxcl--cl "real")))))

(defun sxcl--cl-plusp (value) (> (sxcl--checked-real value) 0))
(defun sxcl--cl-minusp (value) (< (sxcl--checked-real value) 0))

(defun sxcl--cl-min (first &rest rest)
  (dolist (x rest) (sxcl--checked-real x))
  (apply 'min (sxcl--checked-real first) rest))

(defun sxcl--cl-max (first &rest rest)
  (dolist (x rest) (sxcl--checked-real x))
  (apply 'max (sxcl--checked-real first) rest))

(defun sxcl--cl-increment (value)
  (if (and (numberp value) (not (floatp value))) (1+ value) (sxcl--cl-add value 1)))

(defun sxcl--cl-decrement (value)
  (if (and (numberp value) (not (floatp value))) (1- value) (sxcl--cl-subtract value 1)))

(defun sxcl--cl-add (&rest numbers)
  (if (sxcl--complex-operands-p numbers)
      (sxcl--complex-sum 'sxcl--cl-add numbers)
    (sxcl--real-operation '+ numbers)))

(defun sxcl--cl-subtract (first &rest rest)
  (if (sxcl--complex-operands-p rest (sxcl--checked-complex-p first))
      (sxcl--complex-sum 'sxcl--cl-subtract (cons first rest))
    (sxcl--real-operation '- (cons first rest))))

;; Ordinary rank-one arrays use the editor's native fast path.
;; Indirect arrays carry one replaceable descriptor in a tagged record.
(defvar sxcl--array-tag (make-symbol "sxcl-array"))

(defun sxcl--array-header (x)
  (and (recordp x) (eq (aref x 0) sxcl--array-tag) (aref x 1)))

(defun sxcl--cl-aref (array &rest indices)
  (let ((index (car indices)))
    (cond ((sxcl--array-header array) (sxcl--array-ref array indices))
          ;; Keep compiler vectors and editor records on the primitive
          ;; path. Invalid CL subscripts need a recoverable TYPE-ERROR.
          ((and (null (cdr indices)) (integerp index) (>= index 0)
                (or (recordp array) (and (arrayp array) (< index (length array)))))
           (aref array index))
          (t (sxcl--array-ref array indices)))))

(defun sxcl--require-sequence (seq)
  ;; SXEmacs also treats tables and internal package vectors as sequences.
  (unless (or (listp seq) (stringp seq) (bit-vector-p seq)
              (and (vectorp seq)
                   (or (not (fboundp 'sxcl--simple-vector-p))
                       (sxcl--simple-vector-p seq)))
              (and (sxcl--array-header seq) (= (sxcl--array-rank seq) 1)))
    (sxcl--cl-error (car (sxcl--exported sxcl--cl "type-error"))
                    :datum seq :expected-type 'sequence))
  seq)

(defun sxcl--cl-length (seq)
  (sxcl--require-sequence seq)
  (if (and (recordp seq) (sxcl--array-header seq))
      (sxcl--active-length seq)
    (length seq)))

(defun sxcl--cl-vectorp (x)
  (cond ((vectorp x) (sxcl--simple-vector-p x))
        ((arrayp x) t)
        ((sxcl--array-header x) (= (sxcl--array-rank x) 1))))

(defun sxcl--cl-stringp (x)
  (or (stringp x) (and (sxcl--array-header x) (sxcl--string-array-p x))))

(defun sxcl--proper-list (items)
  (unless (proper-list-p items)
    (sxcl--cl-error (car (sxcl--exported sxcl--cl "type-error"))
                    :datum items :expected-type
                    (list (car (sxcl--exported sxcl--cl "satisfies")) 'proper-list-p)))
  items)

(defun sxcl--cl-mapcar (fn items &rest others)
  (if (null others) (mapcar fn (sxcl--proper-list items))
    (apply 'mapcar* fn (sxcl--proper-list items)
           (mapcar 'sxcl--proper-list others))))

(defun sxcl--cl-mapc (fn items &rest others)
  (apply 'mapc fn (sxcl--proper-list items) (mapcar 'sxcl--proper-list others))
  items)

(defun sxcl--cl-nthcdr (index items)
  (unless (natnump index)
    (sxcl--cl-error (car (sxcl--exported sxcl--cl "type-error"))
                    :datum index :expected-type '(integer 0)))
  (nthcdr index items))

;; The compiler selects these fixed arities after lexical resolution.
;; Keep ordinary function calls available for interpreted forms, larger
;; arities, NOTINLINE and the VM's general case.
(defconst sxcl--binary-operations
  '((sxcl--cl-add . sxcl--op-add)
    (sxcl--cl-subtract . sxcl--op-sub)
    (sxcl--cl-multiply . sxcl--op-mul)
    (sxcl--divide . sxcl--op-div)
    (sxcl--cl-numeric-equal . sxcl--op-num-eq)
    (sxcl--cl-aref . sxcl--op-aref)))

(dolist (op sxcl--binary-operations)
  (defalias (cdr op) (car op)))
(defalias 'sxcl--op-aset 'sxcl--store-aref)

(defalias 'sxcl--op-inc 'sxcl--cl-increment)
(defalias 'sxcl--op-dec 'sxcl--cl-decrement)
(defconst sxcl--evenp (car (sxcl--exported sxcl--cl "evenp")))
(defconst sxcl--oddp (car (sxcl--exported sxcl--cl "oddp")))
(defalias 'sxcl--op-evenp sxcl--evenp)
(defalias 'sxcl--op-oddp sxcl--oddp)

;; Hints belong to a particular lexical binding, never a package
;; symbol. They guide instruction selection, not the run-time checks.
(defconst sxcl--numeric-types
  (mapcar (lambda (entry)
            (cons (car (sxcl--exported sxcl--cl (car entry))) (cdr entry)))
          '(("integer" . integer) ("fixnum" . integer) ("bignum" . integer)
            ("signed-byte" . integer) ("unsigned-byte" . integer)
            ("single-float" . single) ("short-float" . single)
            ("double-float" . double) ("long-float" . double) ("float" . float))))

(defun sxcl--numeric-declaration (spec)
  (let* ((decl (if (eq (car-safe spec) 'type) (cdr spec) spec))
         (type (car-safe decl))
         (kind (and type (cdr (assq (if (consp type) (car type) type)
                                    sxcl--numeric-types)))))
    (when kind (mapcar (lambda (name) (cons name kind)) (cdr decl)))))

(defconst sxcl--float-operations
  '((sxcl--op-add . sxcl--op-fadd) (sxcl--op-sub . sxcl--op-fsub)
    (sxcl--op-mul . sxcl--op-fmul) (sxcl--op-div . sxcl--op-fdiv)))

(defun sxcl--numeric-type (form)
  (cond
   ((integerp form) 'integer)
   ((floatp form) (if (sxcl--single-float-p form) 'single 'double))
   ((eq (car-safe form) lexical--access)
    (get (byte-ir--lexical-name form) 'byte-ir-type))
   ((memq (car-safe form) '(sxcl--op-inc sxcl--op-dec))
    (sxcl--numeric-type (cadr form)))
   ((assq (car-safe form) sxcl--float-operations)
    (let ((left (sxcl--numeric-type (cadr form)))
          (right (sxcl--numeric-type (nth 2 form))))
      (cond ((or (eq left 'double) (eq right 'double)) 'double)
            ((or (eq left 'float) (eq right 'float)) 'float)
            ((or (eq left 'single) (eq right 'single))
             (if (and left right) 'single 'float))
            ((and (eq left 'integer) (eq right 'integer)
                  (not (eq (car form) 'sxcl--op-div))) 'integer))))
   ((eq (car-safe form) 'if)
    (let ((a (sxcl--numeric-type (nth 2 form))) (b (sxcl--numeric-type (nth 3 form))))
      (cond ((eq a b) a)
            ((and (memq a '(single double float)) (memq b '(single double float))) 'float))))
   ((eq (car-safe form) 'progn) (sxcl--numeric-type (car (last form))))))

(defun sxcl--primitive-call (name op args scope)
  ;; ZEROP compares a number with zero. Use CL numeric equality so
  ;; fixnums stay in the VM and ratios, floats and complex values use
  ;; the normal CL comparison. Keep NAME for the NOTINLINE check.
  (when (and (eq op 'sxcl--cl-zerop) args (null (cdr args)))
    (setq op 'sxcl--cl-numeric-equal args (list (car args) 0)))
  (let ((instruction
         (cond ((and (eq op 'sxcl--store-aref) (= (length args) 3)) 'sxcl--op-aset)
               ((and args (null (cdr args)))
                (cond ((eq op 'sxcl--cl-increment) 'sxcl--op-inc)
                      ((eq op 'sxcl--cl-decrement) 'sxcl--op-dec)
                      ((eq op sxcl--evenp) 'sxcl--op-evenp)
                      ((eq op sxcl--oddp) 'sxcl--op-oddp)))
               ((= (length args) 2) (cdr (assq op sxcl--binary-operations))))))
    (when (and instruction
               (not (eq (or (cdr (assoc (cons 'sxcl-inline name) scope))
                            (get name 'sxcl-inline-policy)) 'notinline)))
      ;; The unit step keeps the original arithmetic operation even for
      ;; signed zero. Don't commute arguments past any possible effects.
      (if (and (memq instruction '(sxcl--op-add sxcl--op-sub))
               (eq (cadr args) 1) (eq (sxcl--numeric-type (car args)) 'integer))
          (list (if (eq instruction 'sxcl--op-add) 'sxcl--op-inc 'sxcl--op-dec) (car args))
        (cons instruction args)))))

(defvar sxcl--frame-locals nil)

(defun sxcl--local-update (form)
  ;; INCF and DECF evaluate their delta before reading the old value.
  ;; Fold their temporary only for a single update with two local reads.
  (let* ((bindings (cadr form)) (binding (car bindings))
         (temp (cdr (assq (car-safe binding) byte-ir--integer-slots)))
         (source (and temp (byte-ir--integer-read (nth 2 (cadr binding)))))
         (body (nth 2 form)))
    (when (and source (null (cdr bindings)) (null (cdddr form)))
      (while (and (eq (byte-ir--op body) 'progn) (null (cddr body)))
        (setq body (cadr body)))
      (let* ((target (cdr (assq (byte-ir--lexical-name body) byte-ir--integer-slots)))
             (rhs (and target (nth 2 body))))
        (when (and (memq (byte-ir--op rhs) '(add sub))
                   (eq target (byte-ir--integer-read (cadr rhs)))
                   (not (eq target temp))
                   (eq temp (byte-ir--integer-read (nth 2 rhs))))
          (list (if (eq (byte-ir--op rhs) 'add) 'sxcl--op-iadd 'sxcl--op-isub)
                (+ target (lsh source 4))))))))

(defconst sxcl--loop-comparisons '(ge le gt lt))

(defun sxcl--integer-step (form)
  ;; Recognize the checked update emitted by a leading numeric LOOP:
  ;; (let ((next (+ counter delta)))
  ;;   (if (>= next bound) nil (progn (setq counter next) t))).
  ;; The comparison, update and final value must all match. No general
  ;; expression may be delayed or evaluated a second time.
  (let* ((bindings (cadr form)) (binding (car bindings))
         (body (nth 2 form)))
    (when (and (null (cdr bindings)) (null (cdddr form))
               (eq (byte-ir--op body) 'if) (= (length body) 4) (null (nth 2 body)))
      (let* ((next (cdr (assq (car-safe binding) byte-ir--integer-slots)))
             (add (and next (nth 2 (cadr binding))))
             (op (byte-ir--op add))
             (test (cadr body)) (commit (nth 3 body))
             (mode (position (byte-ir--op test) sxcl--loop-comparisons)))
        (when (and mode (memq op '(add sub inc dec))
                   (eq (zerop (logand mode 1)) (and (memq op '(add inc)) t))
                   (= (length test) 3) (eq (byte-ir--integer-read (cadr test)) next)
                   (eq (byte-ir--op commit) 'progn) (= (length commit) 3) (eq (nth 2 commit) t))
          (let ((var (byte-ir--integer-read (cadr add)))
                (by (if (memq op '(inc dec)) 0
                      (byte-ir--integer-read (nth 2 add))))
                (end (byte-ir--integer-read (nth 2 test)))
                (write (cadr commit)))
            (when (and (eq (byte-ir--op write) 'progn) (= (length write) 2))
              (setq write (cadr write)))
            (when (and var by end (not (eq next end))
                       (eq (cdr (assq (byte-ir--lexical-name write) byte-ir--integer-slots)) var)
                       (eq (byte-ir--integer-read (nth 2 write)) next))
              (list 'sxcl--op-istep (+ var (lsh by 4) (lsh end 8) (lsh mode 12))))))))))

(defun sxcl--fold-binding (form)
  (or (sxcl--local-update form) (sxcl--integer-step form)))

(defconst sxcl--ir-operators
  (append '((sxcl--op-add . add) (sxcl--op-sub . sub) (sxcl--op-mul . mul)
            (sxcl--op-div . div) (sxcl--op-inc . inc) (sxcl--op-dec . dec))
          (mapcar (lambda (entry)
                    (cons (car (sxcl--exported sxcl--cl (car entry))) (cdr entry)))
                  '(("<" . lt) (">=" . ge) (">" . gt) ("<=" . le)))))

(defun sxcl--lower-frame (code arguments)
  (let ((byte-ir--elisp nil) (byte-ir--operators sxcl--ir-operators)
        (byte-ir--fold-binding 'sxcl--fold-binding)
        (byte-ir--frame-locals sxcl--frame-locals))
    (byte-ir--lower-frame code arguments)))
