;;; object-tests.el --- Generalized assignment, classes, dispatch and the inspector.
;; SPDX-License-Identifier: GPL-3.0-or-later
(defun sxcl-object-check (text expected)
  (dolist (compilep '(nil t))
    (let ((result (sxcl-eval-string text compilep)))
      (sxcl-check (equal (sxcl--resolve-form expected) result)
                  (list text (if compilep 'compiled 'interpreted) result)))))

(sxcl-object-check
 "(handler-case (locally (car 'not-a-list) t) (type-error () :caught))"
 '(:caught))

(sxcl-object-check
 "(destructuring-bind (&whole (a . b) c . d) '(1 . 2) (list a b c d))"
 '((1 2 1 2)))
(sxcl-object-check
 "(list (macrolet ((nil () 42)) (nil))
        (flet (((setf value) (v) (+ 1 v))) (funcall #'(setf value) 41))
        (funcall (coerce 'identity 'function) 42)
        (mismatch '(1 2 3) '(1 8 3) :from-end t))"
 '((42 42 42 2)))
(sxcl-object-check
 "(list (handler-case (mapcar #'identity #(a)) (type-error () :vector))
        (handler-case (find 1 nil :key) (program-error () :odd))
        (handler-case (values-list '(1 . 2)) (type-error () :tail))
        (handler-case (char-code 65) (type-error () :integer)))"
 '((:vector :odd :tail :integer)))

(sxcl-object-check
 "(let ((log nil) (cell (list nil)))
    (push (progn (push 1 log) 'x) (car (progn (push 2 log) cell)))
    (values (reverse log) cell))" '((1 2) ((x))))
(sxcl-object-check
 "(let ((v (vector 1 2 3)) (i 0))
    (psetf (aref v (incf i)) (aref v 2)
           (aref v (incf i)) (aref v 1))
    (values i v))" '(2 [1 3 2]))
(sxcl-object-check
 "(defun sxcl-cell (x) (car x))
  (defun (setf sxcl-cell) (new x) (elisp:setcar x new))
  (let ((c (list 1)) (n 0))
    (incf (sxcl-cell (progn (incf n) c)) 6)
    (values c n (funcall #'(setf sxcl-cell) 9 c)))" '((9) 1 9))
(sxcl-object-check
 "(define-setf-expander sxcl-tail (x)
     (let ((temp (gensym)) (store (gensym)))
       (values (list temp) (list x) (list store)
               (list 'elisp:setcdr temp store) (list 'cdr temp))))
  (let ((x (cons 1 2)))
    (incf (sxcl-tail x) 3)
    x)" '((1 . 5)))
(sxcl-object-check
 "(let ((h (make-hash-table)) (n 0))
    (setf (gethash 'a h (incf n)) 7)
    (values n (gethash 'a h)))" '(1 7))
(sxcl-object-check
 "(defparameter *sxcl-read-log* nil)
  (defun sxcl-observe (x) (push (car x) *sxcl-read-log*) (car x))
  (defsetf sxcl-observe elisp:setcar)
  (let ((a (list 1)) (b (list 2)) (c (list 3)) (n 0))
    (rotatef (sxcl-observe (progn (incf n) a)))
    (rotatef (sxcl-observe a) (sxcl-observe b) (sxcl-observe c))
    (values n (reverse *sxcl-read-log*) a b c))" '(1 (1 2 3) (2) (3) (1)))
(sxcl-object-check
 "(let ((sym (gensym)) (n 0))
    (setf (get sym 'prop (incf n)) 10)
    (values n (get sym 'prop)))" '(1 10))
(sxcl-check (sxcl (let ((h (make-hash-table)))
                    (setf (gethash 'key h) t)
                    (gethash 'key h))) 'elisp-hash-place)
(sxcl-source-error "(setf (nth -1 (list 1)) 2)")
(sxcl-source-error "(setf (car nil))")
(sxcl-source-error "(setf :keyword 3)")

(sxcl-object-check
 "(let ((calls 0) (v (vector 1 2)) (result nil))
    (symbol-macrolet ((first-cell (aref v (progn (incf calls) 0)))
                      (alias first-cell) (absent nil))
      (incf alias 9)
      (setq result calls alias 42)
      (values result calls (aref v 0) (let ((alias 7)) alias) absent)))"
 '(1 2 42 7 nil))
(sxcl-object-check
 "(macrolet ((probe (form &environment env)
                (list 'quote (multiple-value-list (macroexpand form env)))))
    (symbol-macrolet ((item (car data)) (nothing nil))
      (values (probe item) (probe nothing) (let ((item 1)) (list item (probe item))))))"
 '(((car data) t) (nil t) (1 (item nil))))
(sxcl-object-check
 "(let ((sxcl-shadow 1))
    (declare (special sxcl-shadow))
    (let ((sxcl-shadow 2))
      (values sxcl-shadow (locally (declare (special sxcl-shadow)) sxcl-shadow))))"
 '(2 1))
(sxcl-source-error "(symbol-macrolet ((x 0) (x 1)) x)")
(sxcl-source-error "(symbol-macrolet ((x 0)) (declare (special x)) x)")
(sxcl-source-error "(symbol-macrolet ((x y) (y x)) x)")

(sxcl-object-check
 "(defclass sxcl-base ()
    ((score :initform 1 :initarg :start :accessor sxcl-score)
     (items :initform (list 0) :reader sxcl-items)
     (label :accessor sxcl-label)))
  (defclass sxcl-left (sxcl-base) ())
  (defclass sxcl-right (sxcl-base) ())
  (defclass sxcl-leaf (sxcl-left sxcl-right) ((score :initform 7)))
  (let ((a (make-instance 'sxcl-leaf :start 8))
        (b (make-instance (find-class 'sxcl-leaf))))
    (setf (car (sxcl-items a)) 3)
    (incf (sxcl-score a))
    (values (sxcl-score a) (sxcl-score b) (sxcl-items a) (sxcl-items b)
            (slot-exists-p a 'label) (slot-boundp a 'label)
            (eq (class-of b) (find-class 'sxcl-leaf))))"
 '(9 7 (3) (0) t nil t))
(sxcl-object-check
 "(let* ((x (make-instance 'sxcl-base)) (calls 0)
         (adjust (with-slots ((n score) items) (progn (incf calls) x)
                   (lambda (delta)
                     (incf (car items))
                     (setq n (+ n delta))))))
    (funcall adjust 9)
    (elisp:garbage-collect)
    (with-accessors ((value sxcl-score)) x
      (incf value 2)
      (values calls (funcall adjust 30) value (sxcl-items x))))"
 '(1 42 42 (2)))
(sxcl-object-check
 "(let ((x (make-instance 'sxcl-base)))
    (handler-bind ((error (lambda (e) (invoke-restart 'store-value 13))))
      (sxcl-label x))
    (let ((value (sxcl-label x)))
      (slot-makunbound x 'label)
      (values value (slot-boundp x 'label))))" '(13 nil))
(sxcl-source-error "(make-instance 'sxcl-base :bad-key 1)")
(sxcl-source-error "(slot-value (make-instance 'sxcl-leaf) 'missing)")
(sxcl-source-error "(defclass sxcl-pretend-buffer (buffer) ())")
(sxcl-source-error "(defclass sxcl-leaf (sxcl-leaf) ())")
(sxcl-source-error "(defclass sxcl-bad-order (sxcl-base sxcl-left) ())")
(sxcl-object-check "(find-class 'sxcl-bad-order nil)" '(nil))

(sxcl-object-check
 "(defmethod sxcl-order ((x sxcl-base)) '(base))
  (defmethod sxcl-order ((x sxcl-left)) (cons 'left (call-next-method)))
  (defmethod sxcl-order ((x sxcl-right)) (cons 'right (call-next-method)))
  (defmethod sxcl-order ((x sxcl-leaf)) (cons 'leaf (call-next-method)))
  (sxcl-order (make-instance 'sxcl-leaf))"
 '((leaf left right base)))
(sxcl-object-check
 "(defparameter *sxcl-events* nil)
  (defgeneric sxcl-count (x))
  (defmethod sxcl-count :around ((x sxcl-leaf))
    (push 'enter *sxcl-events*)
    (multiple-value-prog1 (call-next-method) (push 'exit *sxcl-events*)))
  (defmethod sxcl-count :before ((x sxcl-base)) (push 'before-base *sxcl-events*))
  (defmethod sxcl-count :before ((x sxcl-leaf)) (push 'before-leaf *sxcl-events*))
  (defmethod sxcl-count ((x sxcl-base))
    (push 'primary *sxcl-events*) (values (sxcl-score x) (next-method-p)))
  (defmethod sxcl-count :after ((x sxcl-base)) (push 'after-base *sxcl-events*))
  (defmethod sxcl-count :after ((x sxcl-leaf)) (push 'after-leaf *sxcl-events*))
  (values (multiple-value-list (sxcl-count (make-instance 'sxcl-leaf)))
          (reverse *sxcl-events*))"
 '((7 nil) (enter before-leaf before-base primary after-base after-leaf exit)))
(sxcl-object-check
 "(defmethod sxcl-route ((a number) (b integer)) 'second)
  (defmethod sxcl-route ((a integer) (b number)) 'first)
  (defmethod sxcl-route ((a (eql 5)) (b number)) 'exact)
  (values (sxcl-route 4 5) (sxcl-route 5 3) (sxcl-route 1.5 4))"
 '(first exact second))
(sxcl-object-check
 "(let ((x (list 1)) (y (list 1)))
    (defmethod sxcl-identity-method ((value (eql x))) 1)
    (defmethod sxcl-identity-method ((value (eql y))) 2)
    (defmethod sxcl-identity-method ((value (eql x))) 3)
    (values (sxcl-identity-method x) (sxcl-identity-method y)))" '(3 2))
(sxcl-object-check
 "(defmethod sxcl-live-read ((x sxcl-base)) (sxcl-score x))
  (let* ((x (make-instance 'sxcl-leaf)) (old (sxcl-live-read x)))
    (defmethod sxcl-live-read ((x sxcl-base)) (* 2 (sxcl-score x)))
    (values old (sxcl-live-read x)))" '(7 14))
(sxcl-object-check
 "(defmethod sxcl-replace ((x number)) x)
  (defmethod sxcl-replace ((x integer)) (call-next-method (1+ x)))
  (sxcl-replace 4)" '(5))
(sxcl-source-error "(defmethod sxcl-replace ((x integer)) (call-next-method 1.5))
                    (sxcl-replace 4)")
(sxcl-source-error "(sxcl-replace 'no-method)")
(sxcl-source-error "(defmethod sxcl-order ((x sxcl-base) y) y)")
(sxcl-source-error "(defgeneric sxcl-bad (a b) (:argument-precedence-order a a))")
(sxcl-source-error "(defgeneric sxcl-bad (a b) (:argument-precedence-order b))")
(sxcl-source-error "(defgeneric sxcl-bad (a &optional b) (:argument-precedence-order a b))")
(sxcl-source-error "(defgeneric sxcl-bad (a &optional (b 3)))")
(sxcl-object-check "(defmethod sxcl-optional (x &optional (y x)) y)
                    (sxcl-optional 42)" '(42))
(sxcl-source-error "(sxcl-optional 1 2 3)")
(sxcl-source-error "(defmethod sxcl-optional (x &rest tail) tail)")
(sxcl-source-error "(defmethod sxcl-optional (x &optional a b) a)")
(sxcl-object-check "(sxcl-optional 4 5)" '(5))

(sxcl-object-check
 "(defgeneric sxcl-inline (object)
    (:method ((obj t)) (declare (ignore obj)) :fallback)
    (:method ((obj integer)) (declare (ignorable obj)) :number))
  (defmethod sxcl-inline ((obj string)) :custom)
  (let ((before (sxcl-inline 5)))
    (defgeneric sxcl-inline (object)
      (:method ((obj t)) (declare (ignore obj)) :new))
    (values before (sxcl-inline 5) (sxcl-inline \"text\")))"
 '(:number :new :custom))

(sxcl-object-check
 "(defstruct sxcl-label (id 4 :read-only t) (text 7))
  (let ((item (make-sxcl-label)))
    (values (eq (type-of (class-of item)) 'structure-class) (sxcl-inspection-fields item)
            (prin1-to-string item)
            (handler-case (sxcl-label-text 1) (type-error () :wrong-type))))"
 '(t (("id" 4 nil) ("text" 7 text)) "#S(sxcl-label :id 4 :text 7)" :wrong-type))
(sxcl-source-error "(setf (sxcl-label-id (make-sxcl-label)) 0)")
(sxcl-source-error "(make-sxcl-label :typo 0)")
(sxcl-source-error "(defstruct sxcl-label other)")
(sxcl-source-error "(defstruct (sxcl-bad (:type list) (:predicate bad-p)) item)")
(sxcl-source-error "(defstruct (sxcl-bad (:type (vector bit)) :named) item)")
(sxcl-source-error "(defstruct (sxcl-bad (:initial-offset 1)) item)")
(sxcl-object-check
 "(defstruct (sxcl-vector-structure (:type vector) :named) (x 1 :type integer))
  (let ((v (make-array 2 :adjustable t :initial-contents '(sxcl-vector-structure 42))))
    (values (sxcl-vector-structure-p v) (sxcl-vector-structure-x v)
            (setf (sxcl-vector-structure-x v) 43)
            (handler-case (setf (sxcl-vector-structure-x v) :bad) (type-error () :type))
            (aref v 1)))"
 '(t 42 43 :type 43))
(sxcl-source-error "(defstruct (sxcl-bad (:type list) (:include sxcl-vector-structure)) y)")
(sxcl-source-error "(defstruct (sxcl-vector-structure (:type vector) :named) x y)")
(sxcl-source-error "(defstruct (sxcl-bad (:include sxcl-label (id 1 :read-only nil))))")
(sxcl-source-error "(defstruct (sxcl-bad (:include sxcl-label (missing 1))))")
(sxcl-source-error "(defstruct (sxcl-bad (:include sxcl-label)) text)")
(sxcl-source-error "#S(sxcl-label :id 1 :unknown nil)")
(sxcl-object-check
 "(let ((item #S(sxcl-label :id 1 :id 2 :allow-other-keys t :other 3)))
    (values (sxcl-label-id item) (sxcl-label-text item)))"
 '(1 7))
(sxcl-object-check
 "(defstruct (sxcl-base-pair (:conc-name nil)) sxcl-common-x)
  (defstruct (sxcl-child-pair (:include sxcl-base-pair) (:conc-name nil))
    sxcl-other-y)
  (values (sxcl-common-x (make-sxcl-base-pair :sxcl-common-x 1))
          (sxcl-common-x (make-sxcl-child-pair :sxcl-common-x 2)))" '(1 2))

;; An accessor leads to its generating class. The inspector can jump to
;; that class even when a function shares its name.
(save-window-excursion
  (let ((sxcl-definition-history nil)
        (source (generate-new-buffer " *sxcl-class-source*")))
    (unwind-protect
        (progn
          (switch-to-buffer source)
          (sxcl-mode)
          (insert "(defstruct (sxcl-coordinate (:conc-name sxcl-axis-)) x y)\n"
                  "(defclass sxcl-place () ((x :initform 1 :accessor sxcl-place-x)))\n"
                  "(defun sxcl-place () 0)\n"
                  "(defgeneric sxcl-describe (x))\n"
                  "(defmethod sxcl-other ((x sxcl-place)) (sxcl-place-x x))\n")
          (sxcl-eval-buffer t)
          (goto-char (point-min))
          (insert ";; Move the definitions\n")
          (garbage-collect)
          (dolist (entry '((sxcl-axis-x "(defstruct (sxcl-coordinate ")
                           (sxcl-place-x "(defclass sxcl-place ")
                           (sxcl-describe "(defgeneric sxcl-describe ")
                           (sxcl-other "(defmethod sxcl-other ")
                           (sxcl-place "(defun sxcl-place ")))
            (sxcl-find-definition (sxcl--read-symbol (car entry)))
            (sxcl-check (looking-at (cadr entry)) entry)
            (sxcl-pop-definition))
          (insert "(make-instance 'sxcl-place)\n")
          (command-execute (key-binding "\C-c\C-i"))
          (sxcl-check (eq major-mode 'sxcl-inspector-mode) 'inspect-last)
          (command-execute (key-binding "d"))
          (sxcl-check (and (eq (current-buffer) source)
                           (looking-at "(defclass sxcl-place ")) 'inspector-source)
          (command-execute (key-binding "\e,"))
          (sxcl-check (eq major-mode 'sxcl-inspector-mode) 'inspector-return)
          (command-execute (key-binding "q")))
      (when (buffer-live-p source) (kill-buffer source)))))

;; The only references to the marker and the instance are in Lisp objects.
;; Force GC and update through the inspector, an accessor and plain Elisp.
(sxcl-eval-string
 "(defclass sxcl-note ()
   ((score :initform 5 :accessor sxcl-note-score)
    (here :initarg :here :reader sxcl-note-here)))
  (defmethod sxcl-where ((x buffer)) (buffer-name x))
  (defmethod sxcl-where ((x marker))
    (values (sxcl-where (marker-buffer x)) (marker-position x)))" t)
(save-window-excursion
  (let ((target (generate-new-buffer " *sxcl-inspection-test*")) item)
    (unwind-protect
        (progn
          (switch-to-buffer target)
          (insert "abc")
          (setq item (sxcl (make-instance 'sxcl-note :here (point-marker))))
          (goto-char 1)
          (insert "xyz")
          (garbage-collect)
          (sxcl-check (equal (sxcl (multiple-value-list (sxcl-where (sxcl-note-here elisp:item))))
                             (list (buffer-name target) 7)) 'native-methods)
          (sxcl-check (eq (type-of item) 'sxcl-instance) 'native-record)
          (funcall (sxcl #'inspect) item)
          (sxcl-check (eq (sxcl-inspected-object sxcl-inspection-state) item) 'inspected)
          (sxcl-check (condition-case nil (progn (sxcl-inspector-edit "(error \"bad\")") nil)
                        (error (= (funcall (sxcl 'sxcl-note-score) item) 5))) 'failed-edit)
          (sxcl-inspector-edit "(* 6 7)")
          (sxcl-check (= (funcall (sxcl 'sxcl-note-score) item) 42) 'updated)
          (forward-line 1)
          (command-execute (key-binding "\r"))
          (sxcl-check (eq (sxcl-inspected-object sxcl-inspection-state) (funcall (sxcl 'sxcl-note-here) item))
                      'inspected-marker)
          (command-execute (key-binding "\r"))
          (sxcl-check (eq (sxcl-inspected-object sxcl-inspection-state) target) 'inspected-buffer)
          (sxcl-check (condition-case nil (progn (sxcl-inspector-edit "123") nil)
                        (error t)) 'read-only-field)
          (command-execute (key-binding "b"))
          (command-execute (key-binding "b"))
          (sxcl-check (eq item (sxcl-inspected-object sxcl-inspection-state)) 'parent)
          (command-execute (key-binding "q"))
          (sxcl-check (not (buffer-live-p sxcl-inspector-buffer)) 'closed))
      (when (buffer-live-p target) (kill-buffer target)))))

;; A method may require keys its siblings do not bind. Rejected methods
;; must not evict the existing definition or change the generic's policy.
(sxcl-object-check
 "(defgeneric sxcl-columns (x &key width))
  (defmethod sxcl-columns (x &key width) width)
  (defmethod sxcl-columns ((x integer) &key width align)
    (list align (call-next-method)))
  (sxcl-columns 3 :width 9 :align :left)"
 '((:left 9)))
(dolist (bad '("(sxcl-columns 'word :align t)"
               "(sxcl-columns 3 :width)"
               "(sxcl-columns 'word :allow-other-keys nil :allow-other-keys t :bogus 4)"
               "(defmethod sxcl-columns (x &key align) :wrong)"
               "(defgeneric sxcl-columns (x &key width align))"
               "(defgeneric sxcl-bad-key (x &key (n 42)))"
               "(find-method #'sxcl-columns nil nil nil)"
               "(add-method #'sxcl-columns (find-method #'sxcl-columns nil (list (find-class t))))"))
  (sxcl-source-error bad))
(sxcl-object-check "(sxcl-columns 'word :width 7)" '(7))
(sxcl-object-check
 "(defclass sxcl-init-test () (x))
  (defmethod initialize-instance :after ((o sxcl-init-test) &key value)
    (setf (slot-value o 'x) value))
  (let ((o (make-instance 'sxcl-init-test :value 5)))
    (values (handler-case (reinitialize-instance o :value 8)
              (error (e) :rejected)) (slot-value o 'x)))"
 '(:rejected 5))
(sxcl-object-check
 "(defun sxcl-snapshot-fn () :old)
  (defparameter *snapshot* #'sxcl-snapshot-fn)
  (defun sxcl-snapshot-fn () :new)
  (values (funcall *snapshot*) (funcall 'sxcl-snapshot-fn))"
 '(:old :new))

;; Preview argument dispatch, retain the exact objects across GC and
;; refresh after removing a method. None of the user methods may run.
(save-window-excursion
  (let ((source (generate-new-buffer " *sxcl dispatch source*"))
        (sxcl-definition-history nil))
    (unwind-protect
        (progn
          (switch-to-buffer source)
          (sxcl-mode)
          (insert "(defparameter *dispatch-count* 0)\n"
                  "(defgeneric sxcl-proof-call (x))\n"
                  "(defmethod sxcl-proof-call (x) (error \"ran the fallback\"))\n"
                  "(defmethod sxcl-proof-call ((x integer)) (error \"ran the method\"))\n")
          (sxcl-eval-buffer)
          (sxcl-inspect-dispatch "(sxcl-proof-call (incf *dispatch-count*))")
          (sxcl-check (search-forward "sxcl-proof-call (integer)" nil t) 'inspect-order)
          (beginning-of-line)
          (command-execute (key-binding "\r"))
          (garbage-collect)
          (sxcl-check (search-forward "#<class integer>" nil t) 'inspect-specializer)
          (command-execute (key-binding "d"))
          (sxcl-check (and (eq (current-buffer) source)
                           (looking-at "(defmethod sxcl-proof-call ((x integer))"))
                      'method-origin)
          (command-execute (key-binding "\e,"))
          (command-execute (key-binding "b"))
          (sxcl-eval-string
           "(remove-method #'sxcl-proof-call
              (find-method #'sxcl-proof-call nil (list (find-class 'integer))))")
          (command-execute (key-binding "g"))
          (sxcl-check (and (not (string-match "sxcl-proof-call (integer)" (buffer-string)))
                           (string-match "sxcl-proof-call (t)" (buffer-string))
                           (equal '(1) (sxcl-eval-string "*dispatch-count*")))
                      'inspect-dispatch-recompute)
          (command-execute (key-binding "q")))
      (when (buffer-live-p source) (kill-buffer source)))))

;; T denotes the universal type even before the default position.
(sxcl-object-check "(typecase 3 (t 1) (integer 2))" '(1))
(sxcl-object-check
 "(defgeneric sxcl-recompiled (x) (:method ((x integer)) (1+ x)))
  (let ((method (find-method #'sxcl-recompiled nil (list (find-class 'integer)))))
    (compile 'sxcl-recompiled)
    (values (eq method (find-method #'sxcl-recompiled nil (list (find-class 'integer))))
            (sxcl-recompiled 8)))"
 '(t 9))
(dolist (bad '("(typep 0 '(unsigned-byte 0))"
               "(typep 0 '(signed-byte -1))"
               "(typep 2 '(integer 0 2 4))"
               "(typep 3 '(mod 0))"
               "(typep 0 '(not integer symbol))"
               "(etypecase 3 (symbol :wrong))"
               "(deftype integer () 'symbol)"
               "(deftype sxcl-cycle () 'sxcl-cycle) (typep 1 'sxcl-cycle)"))
  (sxcl-source-error bad))

(sxcl-object-check
 "(defpackage :type-client (:use :cl))
  (in-package :type-client)
  (deftype octet () '(unsigned-byte 8))
  (defclass point () ())
  (defun classify (value)
    (typecase value (octet :tiny) (point :point) (otherwise :other)))
  (in-package :cl-user)
  (values (type-client::classify 255) (type-client::classify 256)
          (type-client::classify (make-instance 'type-client::point)))"
 '(:tiny :other :point))

(sxcl-object-check
 "(defun sxcl-type-trap (x) (error \"A subtype query ran a predicate\"))
  (values (multiple-value-list
           (subtypep '(eql 7) '(satisfies sxcl-type-trap)))
          (multiple-value-list
           (subtypep '(unsigned-byte 9999999999) '(signed-byte 10000000000)))
          (multiple-value-list (subtypep '(integer (1) (2)) 'symbol))
          (multiple-value-list (subtypep 'bit '(member 1 0))))"
 '((nil nil) (t t) (t t) (t t)))

(sxcl-object-check
 "(defclass sxcl-type-parent () ())
  (defclass sxcl-type-child () ())
  (let ((class (find-class 'sxcl-type-child)))
    (let ((previous (subtypep class 'sxcl-type-parent)))
      (defclass sxcl-type-child (sxcl-type-parent) ())
      (values previous (subtypep class 'sxcl-type-parent))))"
 '(nil t))

(sxcl-source-error "(deftype sxcl-cycle () 'sxcl-cycle) (subtypep 'sxcl-cycle t)")
(sxcl-object-check
 "(defclass sxcl-live-alias () ())
  (let* ((name 'sxcl-live-alias) (class (find-class name)) (instance (make-instance class)))
    (unwind-protect
        (progn
          (setf (find-class name) (find-class 'integer))
          (values (eq (type-of instance) class) (typep instance class)
                  (typep instance name) (typep 42 name)))
      (setf (find-class name) class)))"
 '(t t nil t))
(sxcl-object-check
 "(let* ((alias 'sxcl-alias-name) (class (find-class 'sxcl-live-alias)))
    (setf (find-class alias) class)
    (defclass sxcl-alias-child (sxcl-alias-name) ())
    (defmethod sxcl-alias-action ((item sxcl-alias-name)) :original)
    (setf (find-class alias) (find-class 'integer))
    (let ((item (make-instance 'sxcl-alias-child)))
      (values (typep item class) (typep item alias) (sxcl-alias-action item))))"
 '(t nil :original))
;; Use a fresh name in each run so the second pass also starts unresolved.
(sxcl-object-check
 "(let ((parent (gensym)) (child (gensym)) (root (gensym)))
    (eval `(defclass ,child (,parent) ((a :initform 2))))
    (let ((held (find-class parent)))
      (eval `(defclass ,parent (,root) ((b :initform 10))))
      (values (eq held (find-class parent))
              (handler-case (make-instance child) (error () :pending))
              (handler-case (eval `(defclass ,root (,child) ())) (error () :cycle))
              (progn (eval `(defclass ,root () ((c :initform 30))))
                     (let ((item (make-instance child)))
                       (+ (slot-value item 'a) (slot-value item 'b) (slot-value item 'c)))))))"
 '(t :pending :cycle 42))

(sxcl-object-check
 "(defgeneric sxcl-action (x) (:method-combination append :most-specific-last))
  (defmethod sxcl-action append (x) (list :inspect))
  (defmethod sxcl-action append ((x buffer)) (list :save))
  (sxcl-action (current-buffer))"
 '((:inspect :save)))
;; Invalid short-combination qualifiers matter only for applicable methods.
(sxcl-object-check
 "(defgeneric sxcl-short (x) (:method-combination append))
  (defmethod sxcl-short append (x) (list x))
  (defmethod sxcl-short list ((x integer)) :wrong)
  (defmethod sxcl-short :before ((x string)) :wrong)
  (defmethod sxcl-short ((x cons)) :wrong)
  (sxcl-short :ok)"
 '((:ok)))
(dolist (bad '("(sxcl-short 1)" "(sxcl-short \"x\")" "(sxcl-short '(x))"))
  (sxcl-source-error bad))
(dolist (bad '("(defgeneric sxcl-action (x) (:method-combination standard))"
               "(defgeneric sxcl-action (x) (:method-combination append :first))"
               "(defgeneric sxcl-action (x) (:method-combination standard :most-specific-first))"
               "(defgeneric sxcl-action (x) (:method-combination unknown-combination))"
               "(defgeneric sxcl-action (x) (:method-combination list) (:method-combination append))"
               "(define-method-combination list :operator +)"))
  (sxcl-source-error bad))
(sxcl-object-check "(sxcl-action (current-buffer))" '((:inspect :save)))
(sxcl-object-check
 "(defgeneric sxcl-other-action (x) (:method-combination list))
  (let* ((gf #'sxcl-action)
         (method (find-method gf '(append) (list (find-class 'buffer)))))
    (unwind-protect
        (progn
          (remove-method gf method)
          (add-method #'sxcl-other-action method)
          (handler-case (sxcl-other-action (current-buffer))
            (error () (values :rejected (sxcl-action (current-buffer))))))
      (remove-method #'sxcl-other-action method)
      (add-method gf method)))"
 '(:rejected (:inspect)))


(sxcl-object-check
 "(defparameter *sxcl-plans* 0)
  (define-method-combination sxcl-edit ()
      ((actions (:edit *) :required t))
    \"Run editor actions.\"
    (incf *sxcl-plans*)
    (cons 'list (mapcar (lambda (m) (list 'call-method m)) actions)))
  (defgeneric sxcl-edit-item (x) (:method-combination sxcl-edit))
  (defmethod sxcl-edit-item :edit :base (x) :base)
  (defmethod sxcl-edit-item :edit :buffer ((x buffer)) (eq x (current-buffer)))
  (let* ((gf #'sxcl-edit-item) (b (current-buffer))
         (m (find-method gf '(:edit :buffer) (list (find-class 'buffer)))))
    (values (documentation 'sxcl-edit 'method-combination)
            (funcall gf b)
            (progn (setf (documentation 'sxcl-edit 'method-combination) \"Edited.\")
                   (documentation (elisp:sxcl-method-combination gf) t))
            (funcall gf b) *sxcl-plans*
            (second (assoc \"Qualifiers\" (sxcl-inspection-fields m) :test #'equal))
            (progn (remove-method gf m) (funcall gf b))
            (progn (add-method gf m) (funcall gf b)) *sxcl-plans*))"
 '("Run editor actions." (t :base) "Edited." (t :base) 1 (:edit :buffer) (:base) (t :base) 3))
(sxcl-object-check
 "(defmethod sxcl-edit-item :edit :buffer ((x buffer)) :new)
  (sxcl-edit-item (current-buffer))"
 '((:new :base)))
(sxcl-eval-string
 "(define-method-combination sxcl-edit () ((actions (:edit *) :order :most-specific-last))
    (cons 'list (mapcar (lambda (m) (list 'call-method m)) actions)))")
(sxcl-object-check "(sxcl-edit-item (current-buffer))" '((:base :new)))

(sxcl-object-check
 "(define-method-combination sxcl-sections ()
     ((main () :required t))
    (:arguments &whole whole a &optional (n 10) (more 20) &rest keys &key (x 30))
    `(list ,whole ,a ,n ,more ,keys ,x (call-method ,(car main))))
  (defgeneric sxcl-section-args (a b &optional n &rest keys) (:method-combination sxcl-sections))
  (defmethod sxcl-section-args (a b &optional n &rest keys) b)
  (values (sxcl-section-args 1 2) (sxcl-section-args 3 4 5 :other 6 :x 7))"
 '(((1 2) 1 10 20 nil 30 2) ((3 4 5 :other 6 :x 7) 3 5 20 (:other 6 :x 7) 7 4)))
(sxcl-eval-string
 "(define-method-combination sxcl-checked (&optional (order :most-specific-first))
      ((needed () :required t :order order) (extra (:extra)))
    (list 'call-method (first needed)))
  (defgeneric sxcl-checked-fn (x) (:method-combination sxcl-checked))
  (defmethod sxcl-checked-fn :extra (x) :extra)
  (defmethod sxcl-checked-fn ((x integer)) x)
  (defmethod sxcl-checked-fn :unmatched ((x symbol)) :bad)")
(dolist (form '("(sxcl-checked-fn 0.5)" "(sxcl-checked-fn :x)"
                "(defmethod sxcl-order :one :two (x) x)"
                "(define-method-combination broken () ((a (:test) :unknown t)) nil)"
                "(defgeneric sxcl-invalid-order (x) (:method-combination sxcl-checked :wrong))
                 (defmethod sxcl-invalid-order (x) x) (sxcl-invalid-order 1)"))
  (sxcl-source-error form))
(sxcl-object-check "(sxcl-checked-fn 42)" '(42))

;; Updating the generic through the functional interface preserves
;; inline methods. Copy its combination to another function on demand.
(sxcl-object-check
 "(defgeneric sxcl-dynamic-left (x)
    (:method-combination list :most-specific-last)
    (:method list (x) :base)
    (:method list ((x integer)) :integer))
  (let* ((gf #'sxcl-dynamic-left)
         (target (gensym))
         (comb (elisp:sxcl-method-combination gf))
         (other (ensure-generic-function target :lambda-list '(x) :method-combination comb))
         (m (find-method gf '(list) (list (find-class 'integer)))))
    (ensure-generic-function 'sxcl-dynamic-left :documentation \"Changed\")
    (unwind-protect
        (progn
          (remove-method gf m)
          (add-method other m)
          (values (funcall gf 2) (funcall other 2)
                  (documentation 'sxcl-dynamic-left 'function)
                  (typep comb 'method-combination)))
      (remove-method other m) (add-method gf m) (fmakunbound target)))"
 '((:base) (:integer) "Changed" t))
(sxcl-object-check
 "(defgeneric sxcl-empty-generic (a))
  (let ((saved #'sxcl-empty-generic))
    (ensure-generic-function 'sxcl-empty-generic :lambda-list '(a b))
    (defmethod sxcl-empty-generic (a b) (+ a b))
    (prog1 (funcall saved 20 22)
      (remove-method saved (first (compute-applicable-methods saved '(20 22))))))"
 '(42))
(sxcl-object-check
 "(defclass sxcl-counter-generic (standard-generic-function)
    ((calls :initform 0 :accessor sxcl-counter-calls)))
  (defclass sxcl-counter-method (standard-method)
    ((bias :initform 39 :accessor sxcl-counter-bias)))
  (defmethod initialize-instance :after ((m sxcl-counter-method) &key specializers)
    (when (eq (first specializers) (find-class 'integer)) (incf (sxcl-counter-bias m))))
  (defgeneric sxcl-counter (value))
  (let ((g #'sxcl-counter))
    (ensure-generic-function 'sxcl-counter
      :generic-function-class (find-class 'sxcl-counter-generic)
      :method-class (find-class 'sxcl-counter-method))
    (defmethod sxcl-counter ((value integer))
      (+ value (sxcl-counter-bias (find-method #'sxcl-counter nil '(integer)))))
    (let ((m (find-method g nil '(integer))))
      (incf (sxcl-counter-calls g))
      (values (eq g #'sxcl-counter) (sxcl-counter-calls g) (funcall g 2)
              (handler-case (change-class m 'sxcl-counter-generic) (error () :rejected))
              (eq g (ensure-generic-function 'sxcl-counter
                       :generic-function-class 'standard-generic-function))
              (eq m (find-method g nil '(integer))) (funcall g 3))))"
 '(t 1 42 :rejected t t 43))
(sxcl-source-error "(defclass sxcl-counter-method (standard-object) ())")
(sxcl-source-error "(make-instance 'sxcl-counter-generic)")
(sxcl-source-error "(ensure-generic-function 'car)")
(sxcl-source-error "(ensure-generic-function 'sxcl-action :method-class 'standard-class)")
(sxcl-source-error "(ensure-generic-function 'sxcl-action :lambda-list '(x y))")
(sxcl-source-error "(ensure-generic-function 'sxcl-action :method-combination 'standard)")
(sxcl-object-check "(sxcl-action (current-buffer))" '((:inspect :save)))

(sxcl-object-check
 "(values
   (handler-case (* most-positive-single-float 2f0)
     (floating-point-overflow (c)
       (and (eq (arithmetic-error-operation c) '*)
            (equal (arithmetic-error-operands c) (list most-positive-single-float 2f0)))))
   (handler-case (scale-float 1d0 1024) (floating-point-overflow () :overflow))
   (handler-case (scale-float 1f0 -150) (floating-point-underflow () :underflow))
   (handler-case (float (ash 1 128) 0f0) (floating-point-overflow () :overflow))
   (handler-case (* least-positive-single-float 0.25f0) (floating-point-underflow () :underflow)))"
 '(t :overflow :underflow :overflow :underflow))

(sxcl-object-check
 "(values (handler-case (read-from-string \"1.0e40\") (reader-error () :range))
          (handler-case (read-from-string \"1d309\") (reader-error () :range))
          (let ((*read-default-float-format* 'double-float))
            (eql (read-from-string \"1.0e40\") 1d40)))"
 '(:range :range t))

;; The native mapper must reject ordinary records without aborting. A CL
;; vector view follows the active elements instead of its record fields.
(sxcl-check
 (condition-case nil (progn (mapcar 'identity (record 'sxcl-not-a-sequence 42)) nil)
   (wrong-type-argument t))
 'map-record-type-error)

;; Fill-pointer vectors use a replaceable storage descriptor. They can
;; grow even when the caller did not explicitly request adjustability.
(dolist (compiled '(nil t))
  (sxcl-check (equal (sxcl-eval-string
                      "(let ((v (make-array 2 :fill-pointer t)))
                         (values (adjustable-array-p v) (vector-push-extend 1 v) (length v)
                                 (aref v 2)))" compiled)
                     '(t 2 3 1)) 'extend-fill-vector))

(dolist (bad '("(make-array -1)"
               "(make-array '(2 2) :initial-contents '((1 2) (3)))"
               "(make-array 2 :initial-element nil :initial-contents nil)"
               "(make-array '(2 2) :fill-pointer 0)"
               "(make-array 3 :fill-pointer 4)"
               "(make-array 3 :displaced-to #(0 1 2) :displaced-index-offset 1)"
               "(make-array 1 :displaced-index-offset 0)"
               "(make-array 1 :element-type 'bit :displaced-to #(0))"
               "(adjust-array (vector 1 2) 3 :fill-pointer 0)"
               "(setf (fill-pointer (make-array 3 :fill-pointer 0)) -1)"
               "(vector-pop (make-array 2 :fill-pointer 0))"
               "(vector-push-extend 1 (make-array 2))"
               "(vector-push-extend 1 (make-array 2 :fill-pointer t) 0)"
               "(elt (make-array 3 :fill-pointer 1) 1)"
               "(setf (elt (make-array 3 :fill-pointer 1) 1) 42)"
               "(length (make-array '(1 1)))"
               "(aref (make-array '(1 2)) 0 2)"
               "(aref (make-array '(1 2)) 0)"
               "(setf (aref (make-array '(2 2)) -1 0) 1)"
               "(typep #(a) '(array t -1))"))
  (sxcl-source-error bad))

(sxcl-object-check
 "(let* ((a (make-array 4 :initial-element 7 :adjustable t))
         (b (make-array 2 :displaced-to a :displaced-index-offset 2)))
    (values (handler-case (adjust-array a 1 :displaced-to b) (error () :cycle))
            (handler-case (adjust-array a 3 :initial-contents '(1 2)) (error () :shape))
            (array-total-size a) (aref b 1)))"
 '(:cycle :shape 4 7))

(sxcl-object-check
 "(let ((v (make-array 4 :fill-pointer 2 :initial-contents '(1 2 :hidden :hidden))))
    (values (prin1-to-string v) (prin1-to-string (make-array '(2 2) :initial-element 0))))"
 '("#(1 2)" "#2A((0 0) (0 0))"))

(dolist (compiled '(nil t))
  (save-window-excursion
    (sxcl-eval-string
     "(defparameter *sxcl-grid* (make-array '(2 3) :adjustable t :initial-element 9))
      (inspect *sxcl-grid*)" compiled)
    (unwind-protect
        (progn
          (search-forward "[1, 1]")
          (sxcl-eval-string "(adjust-array *sxcl-grid* '(2 4) :initial-element 11)" compiled)
          (garbage-collect)
          (sxcl-inspector-refresh)
          (sxcl-check (equal (car (sxcl--current-field)) "[1, 1]") 'array-cursor)
          (sxcl-inspector-edit "(* 6 7)")
          (sxcl-check (equal (sxcl-eval-string "(values (aref *sxcl-grid* 1 1)
                                                    (row-major-aref *sxcl-grid* 4))" compiled)
                             '(42 9)) 'array-edit))
      (sxcl-inspector-close))))


;; Keep report methods live as a class is redefined in a buffer.
(sxcl-object-check
 "(define-condition sxcl-base-error (error) () (:report \"base\"))
  (define-condition sxcl-child-error (sxcl-base-error) () (:report \"child\"))
  (defparameter *sxcl-live-error* (make-condition 'sxcl-child-error))
  (defparameter *sxcl-initial-report* (princ-to-string *sxcl-live-error*))
  (define-condition sxcl-child-error (sxcl-base-error) ())
  (values *sxcl-initial-report* (princ-to-string *sxcl-live-error*))"
 '("child" "base"))
(sxcl-object-check
 "(define-condition sxcl-user-error (error) () (:report \"old\"))
  (defmethod print-object ((x sxcl-user-error) stream)
    (write-string \"replacement\" stream) x)
  (define-condition sxcl-user-error (error) ())
  (princ-to-string (make-condition 'sxcl-user-error))"
 '("replacement"))
(sxcl-object-check
 "(define-condition sxcl-broken (error) ()
    (:report (lambda (c stream) (error \"broken report\"))))
  (let ((c (make-condition 'sxcl-broken)))
    (handler-case (error c) (error (caught) (eq c caught))))"
 '(t))
(sxcl-object-check
 "(let ((v (vector nil)) (cell (list 1)))
    (setf (aref v 0) v (cdr cell) cell)
    (values (prin1-to-string v) (prin1-to-string cell)
            (handler-case (write-to-string v :readably t)
              (print-not-readable (c) (eq v (print-not-readable-object c))))))"
 '("#(#<circular>)" "(1 . #<circular>)" t))
(sxcl-object-check
 "(defclass sxcl-stream-check () ())
  (defvar *sxcl-destination* nil)
  (defmethod print-object ((object sxcl-stream-check) out)
    (when (eq *sxcl-destination* out) (write-string \"same\" out)) object)
  (with-output-to-string (out)
    (let ((*sxcl-destination* out))
      (format out \"~S ~A\" (make-instance 'sxcl-stream-check)
              (make-instance 'sxcl-stream-check))))"
 '("same same"))

(sxcl-object-check
 "(values (format nil \"~,2F|~,2E|~$\" 0.125d0 9.999d0 -12.5d0)
          (format nil \"abc~(~A~10Tz~)\" \"dEF\")
          (multiple-value-list (elisp:sxcl--shortest-digits least-positive-double-float))
          (multiple-value-list (elisp:sxcl--shortest-digits -0.0d0))
          (multiple-value-list (elisp:sxcl--fixed-digits 9.999d0 2))
          (handler-case (format nil \"~{x~}\" '(1)) (error () :stopped))
          (format nil \"~3{x~}\" '(1))
          (with-output-to-string (stream)
            (elisp:sxcl--format-parts stream
              '((\"{\" nil #\\Space ((\"d\" 3 #\\0) (\"^\" nil #\\Space) \",\"))
                (\"[\" nil #\\Space (1 (\"a\") (\"b\")))) '((3 4) 8))))"
 '("0.12|1.00d+1|-12.50" "abcdef    z" ("5" -323 nil) ("0" 1 t)
   ("1000" 2 nil) :stopped "xxx" "003,004b"))

(sxcl-object-check
 "(let ((x 3) (y 4))
    (values (handler-case
                (setf (the (values integer integer) (values x y)) (values 9 :bad))
              (type-error (c) (type-error-datum c)))
            x y))"
 '(:bad 3 4))
(sxcl-object-check
 "(let ((x 0))
    (values (multiple-value-list (setf (values (values) x) (values 1 2))) x))"
 '((nil 2) 2))

(sxcl-object-check
 "(loop for op in '(+ - * = /= abs zerop)
        collect (handler-case (funcall op :bad)
                  (type-error (c)
                    (and (eq (type-error-expected-type c) 'number)
                         (eq (type-error-datum c) :bad)))))"
 '((t t t t t t t)))

;; SXCL divides the exact represented inputs, including subnormals.
(sxcl-object-check
 "(let ((tiny least-positive-double-float) (big most-positive-double-float))
    (multiple-value-bind (q r) (floor 1 0.1d0)
      (values q (= 1 (+ (* q (rational 0.1d0)) (rational r)))
              (= (truncate big tiny) (/ (rational big) (rational tiny)))
              (eql (sqrt 9/4) 3/2)
              (eql (sqrt (ash 1 2400)) (ash 1 1200)))))"
 '(9 t t t t))

;; Every path must retain the CL operator and the original argument list.
(sxcl-object-check
 "(let ((seen nil))
    (dolist (op '(/ mod rem floor ceiling round truncate ffloor fceiling fround ftruncate))
      (handler-case (funcall op 9 0)
        (division-by-zero (c)
          (when (and (eq op (arithmetic-error-operation c))
                     (equal '(9 0) (arithmetic-error-operands c)))
            (push op seen)))))
    (values (length seen)
            (handler-case (/ 0) (arithmetic-error (c) (arithmetic-error-operands c)))
            (handler-case (/ 18 2 0 3)
              (division-by-zero (c) (arithmetic-error-operands c)))
            (elisp:/ 7 2)))"
 '(11 (0) (18 2 0 3) 3))
(sxcl-object-check
 "(with-input-from-string (s \")\")
    (handler-case (read s nil :clean-end)
      (reader-error (c)
        (values (eq s (stream-error-stream c))
                (plusp (length (princ-to-string c)))))))"
 '(t t))
(sxcl-object-check
 "(handler-case (apply #'car nil) (program-error () :arity))"
 '(:arity))

;; A metaclass can supply state and allocation policy for an editor
;; object. Redefining either level must retain both object identities.
(dolist (compilep '(nil t))
  (let ((class (car (sxcl-eval-string
    "(defclass sxcl-window-kind (standard-class)
       ((label :initarg :label :reader sxcl-window-label)
        (created :initform 0 :accessor sxcl-window-count)))
     (defmethod allocate-instance :after ((class sxcl-window-kind) &rest args)
       (incf (sxcl-window-count class)))
     (defmethod reinitialize-instance :after ((class sxcl-window-kind) &rest args)
       (when (equal (sxcl-window-label class) '(:fail)) (error \"bad label\")))
     (defclass sxcl-view-node ()
       ((where :initarg :where :reader sxcl-node-buffer))
       (:metaclass sxcl-window-kind) (:label :original))" compilep))))
    (sxcl-check (eq (type-of class) 'sxcl-class) 'native-class)
    (sxcl-eval-string
     "(setf (sxcl-window-count (find-class 'sxcl-view-node)) 0)
      (defparameter *sxcl-node* (make-instance 'sxcl-view-node :where (elisp:current-buffer)))
      (defclass sxcl-view-node ()
        ((where :initarg :where :reader sxcl-node-buffer)
         (version :initform 2 :reader sxcl-node-version))
        (:label :new))
      (defclass sxcl-window-kind (standard-class)
        ((created :initform 0 :accessor sxcl-window-count)
         (label :initarg :label :reader sxcl-window-label)
         (family :initform :editor :reader sxcl-window-family)))" compilep)
    (garbage-collect)
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((c (class-of *sxcl-node*)))
                (values c (type-of c) (sxcl-window-count c) (sxcl-window-label c)
                        (sxcl-window-family c) (sxcl-node-version *sxcl-node*)
                        (eq (elisp:current-buffer) (sxcl-node-buffer *sxcl-node*))
                        (typep c 'standard-class)))" compilep)
            (list class (sxcl 'sxcl-window-kind) 1 '(:new) :editor 2 t t))
     'metaclass-redefinition)
    (dolist (bad '("(defclass sxcl-view-node () () (:label :fail))"
                   "(defclass sxcl-view-node () () (:metaclass standard-class))"
                   "(defclass sxcl-bad () () (:metaclass integer))"
                   "(defclass sxcl-bad () () (:metaclass standard-class) (:metaclass standard-class))"
                   "(defclass sxcl-bad () () (:unknown t))"))
      (sxcl-check (condition-case nil (progn (sxcl-eval-string bad compilep) nil)
                    (error t)) (list 'invalid-class bad)))
    (sxcl-check
     (equal (sxcl-eval-string
             "(values (find-class 'sxcl-bad nil)
                      (sxcl-window-label (class-of *sxcl-node*))
                      (sxcl-node-version *sxcl-node*))" compilep)
            '(nil (:new) 2))
     'failed-metaclass-redefinition)))

;; Warming an accessor must not retain the receiver or mix up classes
;; after an update, including a new EQL method for a single object.
(sxcl-object-check
 "(defclass sxcl-route-a () ())
  (defclass sxcl-route-b () ())
  (defclass sxcl-route-leaf (sxcl-route-a) ())
  (defmethod sxcl-route (prefix (x sxcl-route-a)) (list prefix :a))
  (defmethod sxcl-route (prefix (x sxcl-route-b)) (list prefix :b))
  (defparameter *sxcl-route-x* (make-instance 'sxcl-route-leaf))
  (defparameter *sxcl-route-first* (sxcl-route 1 *sxcl-route-x*))
  (defclass sxcl-route-leaf (sxcl-route-b) ())
  (defparameter *sxcl-route-second* (sxcl-route 2 *sxcl-route-x*))
  (defmethod sxcl-route (prefix (x (eql *sxcl-route-x*))) (list prefix :only))
  (values *sxcl-route-first* *sxcl-route-second*
          (sxcl-route 3 *sxcl-route-x*) (sxcl-route 4 (make-instance 'sxcl-route-leaf)))"
 '((1 :a) (2 :b) (3 :only) (4 :b)))

(sxcl-object-check
 "(flet ((fault (type op &rest args)
           (handler-case (progn (apply op args) nil)
             (arithmetic-error (c)
               (and (typep c type) (eq op (arithmetic-error-operation c))
                    (equal args (arithmetic-error-operands c)))))))
    (values
      (fault 'floating-point-overflow 'sinh 100f0)
      (fault 'floating-point-overflow 'cosh 800d0)
      (fault 'floating-point-overflow 'exp 800d0)
      (fault 'floating-point-underflow 'exp -800d0)
      (fault 'floating-point-underflow 'float 1d-200 1f0)
      (fault 'floating-point-underflow '/ 1f0 (/ 1 (ash 1 220)))
      (fault 'floating-point-overflow 'scale-float 1d0 (ash 1 90))
      (fault 'floating-point-underflow 'scale-float -1f0 (- (ash 1 90)))
      (fault 'floating-point-overflow 'expt 2d0 (ash 1 2000))
      (fault 'floating-point-underflow 'expt 2f0 (- (ash 1 2000)))
      (fault 'division-by-zero 'expt 0f0 -2)
      (fault 'division-by-zero 'expt 0 #c(0 1))
      (fault 'division-by-zero 'atan #c(0 1))
      (fault 'division-by-zero 'atanh #c(1d0 0d0))
      (fault 'division-by-zero 'atanh -1f0)
      (eql -1f0 (expt -1f0 (1+ (ash 1 2000))))))"
 (make-list 16 t))

(sxcl-object-check
 "(mop:ensure-class 'tracking-row
    :direct-slots '((:name state :readers (row-state) :writers ((setf row-state)))))
  (let* ((class (find-class 'tracking-row)) (row (make-instance class))
         (slot (first (mop:class-direct-slots class)))
         (reader (find-method #'row-state nil (list class)))
         (writer (find-method #'(setf row-state) nil (list (find-class t) class))))
    (setf (row-state row) 42)
    (values (row-state row)
            (typep reader 'mop:standard-reader-method)
            (typep writer 'mop:standard-writer-method)
            (eq slot (mop:accessor-method-slot-definition reader))
            (eq slot (mop:accessor-method-slot-definition writer))
            (eq class (first (mop:method-specializers reader)))
            (progn (mop:ensure-class 'tracking-row :direct-slots nil)
                   (mop:method-generic-function reader))
            (member writer (mop:specializer-direct-methods class))))"
 '(42 t t t t t nil nil))

(sxcl-object-check
 "(defclass method-watcher () ((events :initform nil :accessor method-events)))
  (defmethod mop:update-dependent ((gf standard-generic-function) (w method-watcher) &rest args)
    (push (car args) (method-events w)))
  (defgeneric watched-row (value))
  (let ((watcher (make-instance 'method-watcher)))
    (mop:add-dependent #'watched-row watcher)
    (let ((method (defmethod watched-row ((value integer)) value)))
      (mop:set-funcallable-instance-function #'watched-row (lambda (value) (+ value 1)))
      (let ((first (watched-row 5)))
        (remove-method #'watched-row method)
        (mop:remove-dependent #'watched-row watcher)
        (add-method #'watched-row method)
        (unwind-protect
            (values first (watched-row 5) (method-events watcher))
          (remove-method #'watched-row method)))))"
 '(6 5 (remove-method add-method)))

(sxcl-object-check
 "(defclass row-metaclass (standard-class) ())
  (defmethod mop:compute-default-initargs :around ((class row-metaclass))
    (cons (list :computed 40 (lambda () 40)) (call-next-method)))
  (defclass row-with-defaults ()
    ((computed :initarg :computed :reader computed-value)
     (other :initarg :other :reader other-value))
    (:default-initargs :other (+ 1 1))
    (:metaclass row-metaclass))
  (let* ((class (find-class 'row-with-defaults))
         (default (first (mop:class-direct-default-initargs class)))
         (row (make-instance class)))
    (values (+ (computed-value row) (other-value row)) (second default)
            (funcall (third default)) (computed-value (make-instance class :computed nil))))"
 '(42 (+ 1 1) 2 nil))

(sxcl-object-check
 "(defclass validated-class (standard-class) ())
  (defclass base-a () ())
  (defclass base-b () ())
  (defmethod mop:compute-slots :after ((class validated-class))
    (when (member (find-class 'base-b) (mop:class-direct-superclasses class))
      (error 'program-error)))
  (defclass validated-row (base-a) ((tag :initform :saved :reader validated-tag))
    (:metaclass validated-class))
  (defclass validated-child (validated-row) ())
  (let* ((class (find-class 'validated-row))
         (child (make-instance 'validated-child))
         (slot (first (mop:class-slots class))))
    (values (handler-case
                (mop:ensure-class 'validated-row :direct-superclasses (list (find-class 'base-b))
                                  :direct-slots '((:name replacement)))
              (program-error () :rejected))
            (eq slot (first (mop:class-slots class)))
            (typep child 'base-a) (typep child 'base-b)
            (member class (mop:class-direct-subclasses (find-class 'base-b)))
            (validated-tag child)
            (validated-tag (make-instance class))))"
 '(:rejected t t nil nil :saved :saved))

(sxcl-object-check
 "(defclass ordered-generic (standard-generic-function) ()
    (:metaclass mop:funcallable-standard-class))
  (defgeneric ordered-methods (object)
    (:method-combination list :most-specific-last)
    (:generic-function-class ordered-generic))
  (defmethod ordered-methods list ((object t)) :any)
  (defmethod ordered-methods list ((object integer)) :integer)
  (ordered-methods 7)"
 '((:any :integer)))

(princ "SXCL place, instance, method and inspector checks passed\n")
