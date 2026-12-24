;;;; arrays.lisp --- Array shape and storage on the editor heap
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defconstant array-rank-limit 256)

;; Header fields are dimensions, total size, upgraded element type,
;; storage (or immediate displacement target), offset, fill pointer,
;; adjustability and displacement. A zero fill pointer is active.
(defun arrayp (x)
  (if (elisp:vectorp x) (simple-vector-p x)
    (if (or (elisp:arrayp x) (sxcl--array-header x)) t nil)))

(defun sxcl--array-rank (array)
  (length (elisp:aref (sxcl--array-header array) 0)))

(defun sxcl--string-array-p (array)
  (and (= (sxcl--array-rank array) 1) (memq (array-element-type array) '(character nil)) t))

(defun sxcl--array-class (array)
  (cond ((/= (sxcl--array-rank array) 1) 'array)
        ((sxcl--string-array-p array) 'string)
        ((eq (array-element-type array) 'bit) 'bit-vector)
        (t 'vector)))

(defun sxcl--array-descriptor (array)
  (or (sxcl--array-header array)
      (unless (arrayp array)
        (error 'type-error :datum array :expected-type 'array))))

(defun array-rank (array)
  (let ((h (sxcl--array-descriptor array)))
    (if h (length (elisp:aref h 0)) 1)))

(defun array-dimensions (array)
  (let ((h (sxcl--array-descriptor array)))
    (if h (copy-sequence (elisp:aref h 0)) (list (length array)))))

(defun array-total-size (array)
  (let ((h (sxcl--array-descriptor array)))
    (if h (elisp:aref h 1) (length array))))

(defun array-element-type (array)
  (let ((h (sxcl--array-descriptor array)))
    (cond (h (let ((type (elisp:aref h 2))) (if (consp type) (copy-list type) type)))
          ((elisp:stringp array) 'character)
          ((elisp:bit-vector-p array) 'bit)
          (t t))))

(defun upgraded-array-element-type (type &optional environment)
  (cond ((eq type t) t)
        ((null type) nil)
        ((equal type '(unsigned-byte 8)) '(unsigned-byte 8))
        ((eq type 'character) 'character)
        ((eq type 'bit) 'bit)
        ((subtypep type 'bit environment) 'bit)
        ((subtypep type 'character environment) 'character)
        (t t)))

(defun simple-vector-p (object) (sxcl--simple-vector-p object))

(defun sxcl--simple-vector-p (object)
  (and (elisp:vectorp object) (eq (sxcl--class-key (class-of object)) 'vector)))

(defun simple-string-p (object)
  (and (stringp object) (sxcl--simple-array-p object)))
(defun simple-bit-vector-p (object) (elisp:bit-vector-p object))
(defun bit-vector-p (object)
  (or (simple-bit-vector-p object)
      (and (sxcl--array-header object) (eq (sxcl--array-class object) 'bit-vector))))

(defun adjustable-array-p (array)
  (let ((h (sxcl--array-descriptor array)))
    (and h (elisp:aref h 6))))

(defun array-displacement (array)
  (let ((h (sxcl--array-descriptor array)))
    (if (and h (elisp:aref h 7))
        (values (elisp:aref h 3) (elisp:aref h 4))
      (values nil 0))))

(defun sxcl--simple-array-p (array)
  (let ((h (sxcl--array-header array)))
    (if h (not (or (elisp:aref h 5) (elisp:aref h 6) (elisp:aref h 7)))
      (elisp:arrayp array))))

(defun sxcl--check-index (index limit)
  (unless (and (integerp index) (>= index 0) (< index limit))
    (error 'type-error :datum index :expected-type (list 'integer 0 (list limit))))
  index)

(defun array-dimension (array axis)
  (sxcl--check-index axis (array-rank array))
  (nth axis (array-dimensions array)))

(defun sxcl--row-index (array indices check)
  (let* ((h (sxcl--array-descriptor array))
         (dims (if h (elisp:aref h 0) (list (length array))))
         (result 0))
    (unless (= (length dims) (length indices))
      (error "Expected ~D subscripts, got ~D" (length dims) (length indices)))
    (dolist (dim dims result)
      (let ((i (pop indices)))
        (cond (check (sxcl--check-index i dim))
              ((not (integerp i)) (error 'type-error :datum i :expected-type 'integer))
              ((not (and (<= 0 i) (< i dim))) (return nil)))
        (setq result (+ (* result dim) i))))))

(defun array-in-bounds-p (array &rest indices)
  (if (sxcl--row-index array indices nil) t nil))

(defun array-row-major-index (array &rest indices)
  (sxcl--row-index array indices t))

(defun sxcl--checked-element (type value)
  ;; OCTET and NIL vectors have native vector backing. Keep the declared
  ;; element type on the shared header and validate before a store.
  (when (or (null type) (and (consp type) (not (typep value type))))
    (error 'type-error :datum value :expected-type type))
  value)

(defun sxcl--array-access (array index write value)
  ;; Follow each immediate owner. An adjustable owner may have replaced
  ;; its storage since the view was created.
  (let ((h (sxcl--array-header array)))
    (when (and write h) (sxcl--checked-element (elisp:aref h 2) value))
    (while h
      (sxcl--check-index index (elisp:aref h 1))
      (setq index (+ index (elisp:aref h 4)) array (elisp:aref h 3)
            h (sxcl--array-header array)))
    (if write (elisp:aset array index value) (elisp:aref array index))))

(defun sxcl--array-ref (array indices)
  (sxcl--array-access array (sxcl--row-index array indices t) nil nil))

(defun row-major-aref (array index)
  (sxcl--check-index index (array-total-size array))
  (sxcl--array-access array index nil nil))

(defun sxcl--store-row (array index value)
  (sxcl--check-index index (array-total-size array))
  (sxcl--array-access array index t value))

(defsetf row-major-aref sxcl--store-row)

(defun svref (vector index)
  (unless (simple-vector-p vector) (error "Expected a simple vector"))
  (aref vector index))

(defun sxcl--store-svref (vector index value)
  (unless (simple-vector-p vector) (error "Expected a simple vector"))
  (elisp:aset vector index value))

(defsetf svref sxcl--store-svref)

(defun char (string index)
  (unless (stringp string) (error "Expected a string"))
  (aref string index))

(defun schar (string index)
  (unless (simple-string-p string) (error "Expected a simple string"))
  (aref string index))

(defun sxcl--store-char (string index value)
  (unless (stringp string) (error "Expected a string"))
  (sxcl--store-aref string index value))

(defun sxcl--store-schar (string index value)
  (unless (simple-string-p string) (error "Expected a simple string"))
  (elisp:aset string index value))

(defsetf char sxcl--store-char)
(defsetf schar sxcl--store-schar)

(defun sxcl--require-bit-array (array simple)
  (unless (and (eq (array-element-type array) 'bit)
               (or (not simple) (sxcl--simple-array-p array)))
    (error "Expected a bit array")))

(defun bit (array &rest indices)
  (sxcl--require-bit-array array nil)
  (apply #'aref array indices))

(defun sbit (array &rest indices)
  (sxcl--require-bit-array array t)
  (apply #'aref array indices))

(defun sxcl--store-bit (array &rest args)
  (sxcl--require-bit-array array nil)
  (apply #'sxcl--store-aref array args))

(defun sxcl--store-sbit (array &rest args)
  (sxcl--require-bit-array array t)
  (apply #'sxcl--store-aref array args))

(defsetf bit sxcl--store-bit)
(defsetf sbit sxcl--store-sbit)

;; Validate dimensions before writing. A displaced destination can
;; overlap either input at a different offset, so stage its result.
(defun sxcl--bit-array-operation (operation a b destination)
  (sxcl--require-bit-array a nil)
  (let* ((dims (array-dimensions a)) (size (array-total-size a))
         (target (if (eq destination t) a destination)))
    (dolist (operand (append (when operation (list b)) (when target (list target))))
      (sxcl--require-bit-array operand nil)
      (unless (equal dims (array-dimensions operand))
        (error "Bit array dimensions differ")))
    ;; The low bits of BOOLE(1100,1010) give the truth table
    ;; indexed by 2*x+y. Compute that once for the entire array.
    (let* ((truth (when b (boole operation 12 10)))
           (direct (and (simple-bit-vector-p a) (or (not b) (simple-bit-vector-p b))
                        (or (not target) (simple-bit-vector-p target))))
           ;; Displaced arrays can overlap at different offsets. Only a
           ;; simple vector can safely reuse either operand as the result.
           (result (or (and direct target) (make-array dims :element-type 'bit))))
      (when direct
        (return-from sxcl--bit-array-operation
          (elisp:sxcl--combine-bits (or truth 3) a b result)))
      (dotimes (i size)
        (let ((x (row-major-aref a i)))
          (setf (row-major-aref result i)
                (if b (elisp:logand 1 (elisp:ash truth (- (+ (* 2 x) (row-major-aref b i)))))
                  (- 1 x)))))
      (if target
          (dotimes (i size target)
            (setf (row-major-aref target i) (row-major-aref result i)))
        result))))

(defun bit-and (a b &optional destination)
  (sxcl--bit-array-operation boole-and a b destination))

(defun bit-ior (a b &optional destination)
  (sxcl--bit-array-operation boole-ior a b destination))

(defun bit-xor (a b &optional destination)
  (sxcl--bit-array-operation boole-xor a b destination))

(defun bit-eqv (a b &optional destination)
  (sxcl--bit-array-operation boole-eqv a b destination))

(defun bit-nand (a b &optional destination)
  (sxcl--bit-array-operation boole-nand a b destination))

(defun bit-nor (a b &optional destination)
  (sxcl--bit-array-operation boole-nor a b destination))

(defun bit-andc1 (a b &optional destination)
  (sxcl--bit-array-operation boole-andc1 a b destination))

(defun bit-andc2 (a b &optional destination)
  (sxcl--bit-array-operation boole-andc2 a b destination))

(defun bit-orc1 (a b &optional destination)
  (sxcl--bit-array-operation boole-orc1 a b destination))

(defun bit-orc2 (a b &optional destination)
  (sxcl--bit-array-operation boole-orc2 a b destination))

(defun bit-not (a &optional destination)
  (sxcl--bit-array-operation nil a nil destination))

(defun array-has-fill-pointer-p (array)
  (let ((h (sxcl--array-descriptor array)))
    (if (and h (elisp:aref h 5)) t nil)))

(defun sxcl--active-length (array)
  (unless (= (sxcl--array-rank array) 1)
    (error 'type-error :datum array :expected-type 'sequence))
  (let ((h (sxcl--array-header array)))
    (or (elisp:aref h 5) (elisp:aref h 1))))

(defun fill-pointer (vector)
  (unless (array-has-fill-pointer-p vector)
    (error 'type-error :datum vector :expected-type '(and vector (satisfies array-has-fill-pointer-p))))
  (elisp:aref (sxcl--array-header vector) 5))

(defun sxcl--store-fill-pointer (vector value)
  (unless (array-has-fill-pointer-p vector)
    (error 'type-error :datum vector :expected-type '(and vector (satisfies array-has-fill-pointer-p))))
  (sxcl--check-index value (1+ (array-total-size vector)))
  (elisp:aset (sxcl--array-header vector) 5 value))

(defsetf fill-pointer sxcl--store-fill-pointer)

(defun sxcl--shape (dimensions)
  (let ((dims (if (integerp dimensions) (list dimensions) (copy-sequence dimensions)))
        (size 1))
    (unless (and (listp dims) (< (length dims) array-rank-limit))
      (error "Expected fewer than %d array dimensions" array-rank-limit))
    (dolist (d dims)
      (unless (and (integerp d) (>= d 0)) (error "Invalid array dimension %S" d))
      (setq size (* size d)))
    (values dims size)))

(defun sxcl--allocate-elements (kind size value)
  (case kind
    (character (elisp:make-string size value))
    ((nil) (if (zerop size) "" (make-vector size nil)))
    (bit (make-bit-vector size value))
    (otherwise (make-vector size value))))

(defun sxcl--initial-contents (storage dims contents offset type)
  (if dims
      (progn
        (unless (and (or (listp contents) (vectorp contents))
                     (= (car dims) (length contents)))
          (error "Initial contents do not match dimension %d" (car dims)))
        (dotimes (i (car dims) offset)
          (setq offset (sxcl--initial-contents storage (cdr dims) (elt contents i) offset type))))
    (progn (elisp:aset storage offset (sxcl--checked-element type contents)) (1+ offset))))

(defun sxcl--make-array (dims size type initial initialp contents contentsp
                         adjustable fill target offset offsetp)
  (when (or (and initialp contentsp) (and target (or initialp contentsp))
            (and offsetp (not target)))
    (error "Incompatible array initialization arguments"))
  (when fill
    (unless (= (length dims) 1) (error "Only a vector can have a fill pointer"))
    (when (eq fill t) (setq fill size))
    (sxcl--check-index fill (1+ size)))
  (when target
    (unless (and (integerp offset) (>= offset 0)
                 (equal type (array-element-type target))
                 (<= (+ offset size) (array-total-size target)))
      (error "Invalid array displacement")))
  (when (and initialp (plusp size)) (sxcl--checked-element type initial))
  (unless initialp
    (setq initial (case type (bit 0) (character #\Space) (otherwise (when (consp type) 0)))))
  (let ((storage (or target (sxcl--allocate-elements type size initial))))
    (when contentsp (sxcl--initial-contents storage dims contents 0 type))
    (if (and (= (length dims) 1) (memq type '(t bit character))
             (not (or adjustable fill target))) storage
      (elisp:record sxcl--array-tag
                    (vector dims size type storage offset fill
                            (if (or adjustable fill) t nil) (if target t nil))))))

(defun make-array (dimensions &key (element-type t) (initial-element nil initialp)
                   (initial-contents nil contentsp) adjustable fill-pointer
                   displaced-to (displaced-index-offset 0 offsetp))
  (multiple-value-bind (dims size) (sxcl--shape dimensions)
    (sxcl--make-array dims size (upgraded-array-element-type element-type)
                      initial-element initialp initial-contents contentsp adjustable
                      fill-pointer displaced-to displaced-index-offset offsetp)))

(defun sxcl--copy-intersection (old new source dest from to)
  ;; The coordinates that survive a reshape have the same subscripts.
  ;; Their linear offsets can differ when any trailing dimension changes.
  (if source
      (dotimes (i (min (car source) (car dest)))
        (sxcl--copy-intersection old new (cdr source) (cdr dest)
                                 (+ (* from (car source)) i)
                                 (+ (* to (car dest)) i)))
    (sxcl--array-access new to t (sxcl--array-access old from nil nil))))

(defun adjust-array (array dimensions &key (element-type (array-element-type array))
                     (initial-element nil initialp) (initial-contents nil contentsp)
                     fill-pointer displaced-to (displaced-index-offset 0 offsetp))
  (multiple-value-bind (dims size) (sxcl--shape dimensions)
    (let ((type (upgraded-array-element-type element-type))
          (mutable (adjustable-array-p array)) (base displaced-to))
      (unless (and (= (length dims) (array-rank array)) (equal type (array-element-type array)))
        (error "ADJUST-ARRAY must preserve rank and storage type"))
      (when (and fill-pointer (not (array-has-fill-pointer-p array)))
        (error "Cannot add a fill pointer with ADJUST-ARRAY"))
      (when (and (not fill-pointer) (array-has-fill-pointer-p array))
        (setq fill-pointer (fill-pointer array)))
      (when mutable
        (while base
          (when (eq base array) (error "Circular array displacement"))
          (setq base (array-displacement base))))
      (let ((replacement (sxcl--make-array dims size type initial-element initialp
                                          initial-contents contentsp mutable fill-pointer
                                          displaced-to displaced-index-offset offsetp)))
        (unless (or contentsp displaced-to (zerop size) (zerop (array-total-size array)))
          (sxcl--copy-intersection array replacement (array-dimensions array) dims 0 0))
        (if mutable
            (progn (elisp:aset array 1 (sxcl--array-header replacement)) array)
          replacement)))))

(defun vector-push (element vector)
  (let ((index (fill-pointer vector)))
    (when (< index (array-total-size vector))
      (setf (aref vector index) element (fill-pointer vector) (1+ index))
      index)))

(defun vector-push-extend (element vector &optional (extension (max 1 (array-total-size vector))))
  (unless (and (integerp extension) (plusp extension))
    (error 'type-error :datum extension :expected-type '(integer 1)))
  (or (vector-push element vector)
      (progn
        (unless (adjustable-array-p vector)
          (error "Cannot extend vector"))
        (adjust-array vector (+ (array-total-size vector) extension))
        (vector-push element vector))))

(defun vector-pop (vector)
  (let ((index (1- (fill-pointer vector))))
    (when (< index 0) (error "Cannot pop an empty vector"))
    (prog1 (aref vector index) (setf (fill-pointer vector) index))))

;; Use a single, expanded specifier for TYPEP and SUBTYPEP. A rank
;; specifier of 2 means (* *), whereas NIL is the shape of a scalar.
(defun sxcl--array-type (form env)
  (let* ((op (car form)) (args (cdr form))
         (x (if args (car args) '*)) (y (if (cdr args) (cadr args) '*))
         (general (memq op '(array simple-array)))
         (simple (memq op '(simple-array simple-vector simple-string simple-bit-vector)))
         (type (case op
                 ((string simple-string) 'character)
                 ((bit-vector simple-bit-vector) 'bit)
                 (simple-vector t)
                 (otherwise (if (eq x '*) '* (upgraded-array-element-type x env)))))
         (dims (if general y (list (if (eq op 'vector) y x)))))
    (sxcl--type-arity form 0 (if (or general (eq op 'vector)) 2 1))
    (cond ((integerp dims)
           (unless (and (>= dims 0) (< dims array-rank-limit))
             (error "Invalid array rank %S" dims))
           (let ((rank dims))
             (setq dims nil)
             (dotimes (i rank) (push '* dims))))
          ((not (eq dims '*))
           (unless (and (listp dims) (< (length dims) array-rank-limit))
             (error "Invalid dimensions %S" dims))
           (dolist (dim dims)
             (unless (or (eq dim '*) (and (integerp dim) (>= dim 0)))
               (error "Invalid array dimension %S" dim)))))
    (list (if simple 'simple-array 'array) type dims)))

(defun sxcl--shape-matches (dims pattern)
  (or (eq pattern '*)
      (and (listp dims) (= (length dims) (length pattern))
           (dolist (item pattern t)
             (unless (or (eq item '*) (eql item (car dims))) (return nil))
             (pop dims)))))

(defun sxcl--matches-array (object spec)
  (and (arrayp object)
       (or (eq (car spec) 'array) (sxcl--simple-array-p object))
       (or (eq (cadr spec) '*) (equal (cadr spec) (array-element-type object)))
       (sxcl--shape-matches (array-dimensions object) (caddr spec))))

(defun sxcl--array-subtype (a b)
  (if (and (or (eq (car b) 'array) (eq (car a) 'simple-array))
           (or (eq (cadr b) '*) (equal (cadr a) (cadr b)))
           (sxcl--shape-matches (caddr a) (caddr b))) :yes :no))

;; Short displays never expose the backing allocation or an inactive tail.
(defun sxcl--array-description (array)
  (elisp:format "#<array %s %s>" (array-element-type array) (array-dimensions array)))
