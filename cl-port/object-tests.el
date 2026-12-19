;;; object-tests.el --- Generalized assignment, classes, dispatch and the inspector.
;; SPDX-License-Identifier: GPL-3.0-or-later
(defun sxcl-object-check (text expected)
  (dolist (compilep '(nil t))
    (let ((result (sxcl-eval-string text compilep)))
      (sxcl-check (equal expected result)
                  (list text (if compilep 'compiled 'interpreted) result)))))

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
  (defun (setf sxcl-cell) (new x) (setcar x new))
  (let ((c (list 1)) (n 0))
    (incf (sxcl-cell (progn (incf n) c)) 6)
    (values c n (funcall #'(setf sxcl-cell) 9 c)))" '((9) 1 9))
(sxcl-object-check
 "(define-setf-expander sxcl-tail (x)
     (let ((temp (gensym)) (store (gensym)))
       (values (list temp) (list x) (list store)
               (list 'setcdr temp store) (list 'cdr temp))))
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
  (defsetf sxcl-observe setcar)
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
    (garbage-collect)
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

;; An accessor leads to its generating class. The inspector can jump to
;; that class even when a function shares its name.
(save-window-excursion
  (let ((sxcl-definition-history nil)
        (source (generate-new-buffer " *sxcl-class-source*")))
    (unwind-protect
        (progn
          (switch-to-buffer source)
          (sxcl-mode)
          (insert "(defclass sxcl-place () ((x :initform 1 :accessor sxcl-place-x)))\n"
                  "(defun sxcl-place () 0)\n"
                  "(defgeneric sxcl-describe (x))\n"
                  "(defmethod sxcl-other ((x sxcl-place)) (sxcl-place-x x))\n")
          (sxcl-eval-buffer t)
          (goto-char (point-min))
          (insert ";; Move the definitions\n")
          (garbage-collect)
          (dolist (entry '((sxcl-place-x "(defclass sxcl-place ")
                           (sxcl-describe "(defgeneric sxcl-describe ")
                           (sxcl-other "(defmethod sxcl-other ")
                           (sxcl-place "(defun sxcl-place ")))
            (sxcl-find-definition (car entry))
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
          (sxcl-check (equal (sxcl (multiple-value-list (sxcl-where (sxcl-note-here item))))
                             (list (buffer-name target) 7)) 'native-methods)
          (sxcl-check (eq (type-of item) 'sxcl-instance) 'native-record)
          (inspect item)
          (sxcl-check (eq (sxcl-inspected-object sxcl-inspection-state) item) 'inspected)
          (sxcl-check (condition-case nil (progn (sxcl-inspector-edit "(error \"bad\")") nil)
                        (error (= (sxcl-note-score item) 5))) 'failed-edit)
          (sxcl-inspector-edit "(* 6 7)")
          (sxcl-check (= (sxcl-note-score item) 42) 'updated)
          (forward-line 1)
          (command-execute (key-binding "\r"))
          (sxcl-check (eq (sxcl-inspected-object sxcl-inspection-state) (sxcl-note-here item))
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
(princ "SXCL place, instance, method and inspector checks passed\n")
