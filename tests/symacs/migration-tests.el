;;; migration-tests.el --- Live class redefinition on the editor heap.
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Evaluate whole histories twice. Compiled code must also consult the
;; current class, even when accessors and the object predate a change.
(sxcl-object-check
 "(defclass sxcl-record ()
    ((v :initform 3 :accessor sxcl-record-v)
     (lost :initform nil) missing))
  (defclass sxcl-record-left (sxcl-record) ())
  (defclass sxcl-record-right (sxcl-record) ())
  (defclass sxcl-record-leaf (sxcl-record-left sxcl-record-right)
    ((extra :initform (list 5))))
  (defparameter *record* (make-instance 'sxcl-record-leaf))
  (defparameter *original* (class-of *record*))
  (defparameter *extra* (slot-value *record* 'extra))
  (defparameter *updates* nil)
  (slot-makunbound *record* 'v)
  (defmethod update-instance-for-redefined-class :after
      ((item sxcl-record) added removed props &rest args)
    (elisp:garbage-collect)
    (push (list added removed props (slot-value item 'new)) *updates*))
  (let ((seed 17))
    (defclass sxcl-record ()
      ((new :initform (incf seed) :reader sxcl-record-new)
       (v :initform 99 :accessor sxcl-record-v))))
  (elisp:garbage-collect)
  (values (eq *original* (class-of *record*)) *updates*
          (sxcl-record-new *record*) (slot-boundp *record* 'v)
          (eq *extra* (slot-value *record* 'extra)) *updates*
          (sxcl-record-new (make-instance 'sxcl-record-leaf)))"
 '(t nil 18 nil t (((new) (lost missing) (lost nil) 18)) 19))

;; Multiple pending updates cannot collapse a delete and a fresh addition.
(sxcl-object-check
 "(defclass sxcl-renamed () ((old :initform 42)))
  (defparameter *rename* (make-instance 'sxcl-renamed))
  (defparameter *history* nil)
  (defmethod update-instance-for-redefined-class :after
      ((item sxcl-renamed) added removed props &rest args)
    (when (elisp:memq 'old removed) (setf (slot-value item 'new) (getf props 'old)))
    (push (list added removed) *history*))
  (defclass sxcl-renamed () (new))
  (defclass sxcl-renamed () (new (old :initform 5)))
  (values (slot-value *rename* 'new) (slot-value *rename* 'old) (reverse *history*))"
 '(42 5 (((new) (old)) ((old) nil))))

;; Preserve the previous storage after either an error or a nonlocal exit.
(sxcl-object-check
 "(defclass sxcl-retry () ((x :initform 7)))
  (defparameter *retry* (make-instance 'sxcl-retry))
  (defparameter *attempts* 0)
  (defclass sxcl-retry () (x (y :initform 2)))
  (defmethod update-instance-for-redefined-class :after
      ((item sxcl-retry) added removed props &rest args)
    (incf *attempts*)
    (unless (= *attempts* 3)
      (setf (slot-value item 'x) -1)
      (if (= *attempts* 1) (error \"retry\") (throw 'aborted :thrown))))
  (values (handler-case (slot-value *retry* 'y) (error (e) :caught))
          (catch 'aborted (slot-value *retry* 'x))
          (slot-value *retry* 'x) (slot-value *retry* 'y) *attempts*)"
 '(:caught :thrown 7 2 3))

(sxcl-object-check
 "(defclass sxcl-reinit () ((x :initarg :x :initform 1) (y :initform 2)))
  (defparameter *invalidations* 0)
  (defmethod update-instance-for-redefined-class :before
      ((item sxcl-reinit) added removed props &rest args) (incf *invalidations*))
  (let ((item (make-instance 'sxcl-reinit)))
    (slot-makunbound item 'y)
    (reinitialize-instance item :x 3)
    (let ((bound (slot-boundp item 'y)))
      (shared-initialize item '(y))
      (make-instances-obsolete 'sxcl-reinit)
      (values bound (slot-value item 'x) (slot-value item 'y) *invalidations*)))"
 '(nil 3 2 1))

(sxcl-object-check
 "(defclass sxcl-parent-a () ((a :initform 11)))
  (defclass sxcl-parent-b () ((b :initform 22)))
  (defclass sxcl-move (sxcl-parent-a) ((own :initform 33)))
  (defclass sxcl-move-child (sxcl-move) ())
  (defmethod sxcl-origin ((x sxcl-parent-a)) :a)
  (defmethod sxcl-origin ((x sxcl-parent-b)) :b)
  (defparameter *moving* (make-instance 'sxcl-move-child))
  (defclass sxcl-move (sxcl-parent-b) (own))
  (values (typep *moving* 'sxcl-parent-a) (typep *moving* 'sxcl-parent-b)
          (sxcl-origin *moving*) (slot-exists-p *moving* 'a)
          (slot-value *moving* 'b) (slot-value *moving* 'own))"
 '(nil t :b nil 22 33))

;; A locally valid reordering can make a diamond impossible. Reject it
;; before publishing the new parent list, layout or generated methods.
(sxcl-eval-string
 "(defclass sxcl-ab (sxcl-parent-a sxcl-parent-b) ((x :initform 2 :reader sxcl-ab-x)))
  (defclass sxcl-both (sxcl-parent-a sxcl-parent-b) ())
  (defclass sxcl-diamond (sxcl-ab sxcl-both) ())
  (defparameter *diamond* (make-instance 'sxcl-diamond))")
(sxcl-source-error "(defclass sxcl-ab (sxcl-parent-b sxcl-parent-a) (changed))")
(sxcl-source-error "(defclass sxcl-ab (sxcl-diamond) ())")
(sxcl-source-error "(defclass sxcl-ab (sxcl-parent-a sxcl-parent-a) ())")
(sxcl-source-error "(defclass sxcl-ab () ((changed :reader car)))")
(sxcl-source-error "(defclass sxcl-ab () ((x :reader duplicate) (y :reader duplicate)))")
(sxcl-source-error "(defclass buffer () ())")
(sxcl-object-check
 "(values (sxcl-origin *diamond*) (sxcl-ab-x *diamond*)
          (slot-exists-p *diamond* 'changed))" '(:a 2 nil))

(sxcl-object-check
 "(defclass sxcl-replace-slots ()
    ((x :initform 4 :accessor sxcl-remove-me :reader sxcl-keep-me)))
  (defmethod sxcl-remove-me ((x t)) :fallback)
  (defmethod sxcl-keep-me ((x sxcl-replace-slots)) :custom)
  (defparameter *replace* (make-instance 'sxcl-replace-slots))
  (defclass sxcl-replace-slots () ((x :reader sxcl-added)))
  (values (sxcl-remove-me *replace*) (sxcl-keep-me *replace*) (sxcl-added *replace*)
          (handler-case (setf (sxcl-remove-me *replace*) 7) (error (e) :gone)))"
 '(:fallback :custom 4 :gone))

;; Fix a broken initializer in the running image and retry on the same
;; instance. Self references and retained values must keep their identity.
(sxcl-object-check
 "(defclass sxcl-fix () ((kept :initform 7) self))
  (defparameter *fix* (make-instance 'sxcl-fix))
  (setf (slot-value *fix* 'self) *fix*)
  (defclass sxcl-fix () (kept self (new :initform (error \"bad initializer\"))))
  (defparameter *failure* (handler-case (slot-value *fix* 'new) (error (e) :failed)))
  (defclass sxcl-fix () ((kept :initform 99) self (new :initform 10)))
  (values *failure* (slot-value *fix* 'new) (slot-value *fix* 'kept)
          (eq *fix* (slot-value *fix* 'self)))" '(:failed 10 7 t))

;; Recursively migrate a second object whose update reaches back into
;; the first one. Each object must run its own hook exactly once.
(sxcl-object-check
 "(defclass sxcl-link () (peer))
  (defparameter *link-a* (make-instance 'sxcl-link))
  (defparameter *link-b* (make-instance 'sxcl-link))
  (setf (slot-value *link-a* 'peer) *link-b* (slot-value *link-b* 'peer) *link-a*)
  (defmethod update-instance-for-redefined-class :after
      ((item sxcl-link) added removed props &rest args)
    (incf (slot-value (slot-value item 'peer) 'visits)))
  (defclass sxcl-link () (peer (visits :initform 0)))
  (values (slot-value *link-a* 'visits) (slot-value *link-b* 'visits))"
 '(1 1))

;; Simulate a user editing an actual unsaved class from the inspector.
(save-window-excursion
  (let ((source (generate-new-buffer " *sxcl-migrate*"))
        (sxcl-definition-history nil))
    (unwind-protect
        (progn
          (switch-to-buffer source)
          (sxcl-mode)
          (insert "(defclass sxcl-bookmark ()\n"
                  "  ((score :initform 5 :accessor sxcl-bookmark-score)\n"
                  "   (here :initform (point-marker) :reader sxcl-bookmark-here)))\n")
          (sxcl-eval-buffer)
          (let* ((item (sxcl (make-instance 'sxcl-bookmark)))
                 (marker (funcall (sxcl 'sxcl-bookmark-here) item))
                 (position (marker-position marker))
                 (addition "(label :initform \"saved\" :reader sxcl-bookmark-label)\n   "))
            (funcall (sxcl #'inspect) item)
            (sxcl-inspector-edit "42")
            (command-execute (key-binding "d"))
            (search-forward "((score")
            (backward-char 6)
            (insert addition)
            (command-execute (key-binding "\e\C-x"))
            (garbage-collect)
            (command-execute (key-binding "\e,"))
            (sxcl-check (and (eq major-mode 'sxcl-inspector-mode)
                             (eq (nth 2 (sxcl--current-field)) (sxcl 'score))
                             (equal (mapcar 'car (sxcl-inspection-rows sxcl-inspection-state))
                                    '("label" "score" "here")))
                        'refresh-on-return)
            (sxcl-check (and (eq item (sxcl-inspected-object sxcl-inspection-state))
                             (= (funcall (sxcl 'sxcl-bookmark-score) item) 42)
                             (equal (funcall (sxcl 'sxcl-bookmark-label) item) "saved")
                             (eq marker (funcall (sxcl 'sxcl-bookmark-here) item))
                             (eq (marker-buffer marker) source)
                             (= (marker-position marker) (+ position (length addition))))
                        'retained-live-marker)
            (command-execute (key-binding "q"))))
      (when (buffer-live-p source) (kill-buffer source)))))

;; A layout change can keep the slot name but change its storage.
(sxcl-object-check
 "(defclass sxcl-pool () ((item :allocation :class :initform 1)))
  (defclass sxcl-pool-child (sxcl-pool) ())
  (defparameter *pool-a* (make-instance 'sxcl-pool))
  (defparameter *pool-b* (make-instance 'sxcl-pool-child))
  (setf (slot-value *pool-a* 'item) 7)
  (defclass sxcl-pool () ((item :allocation :class :initform 2)))
  (defparameter *pool-prior* (slot-value *pool-b* 'item))
  (defclass sxcl-pool () ((item :initform 3)))
  (setf (slot-value *pool-a* 'item) 8)
  (defparameter *pool-copy* (slot-value *pool-b* 'item))
  (defclass sxcl-pool () ((item :allocation :class :initform 4)))
  (defparameter *pool-new* (slot-value *pool-b* 'item))
  (setf (slot-value *pool-a* 'item) 9)
  (values *pool-prior* *pool-copy* *pool-new* (slot-value *pool-b* 'item))"
 '(7 7 4 9))

(sxcl-source-error "(defclass bad-alloc () ((x :allocation :heap)))")
(sxcl-source-error "(defclass bad-alloc () ((x :allocation :class :allocation :instance)))")
(sxcl-object-check
 "(defclass sxcl-shared-unbound () ((item :allocation :class :initform 3)))
  (let ((old (make-instance 'sxcl-shared-unbound)))
    (slot-makunbound old 'item)
    (values (slot-boundp old 'item)
            (slot-boundp (make-instance 'sxcl-shared-unbound) 'item)
            (slot-value old 'item)))"
 '(nil t 3))

;; A transition can follow pending redefinitions. The old and new objects
;; must both survive a collection in the hook. A nonlocal exit restores
;; the original storage, including any self reference and unbound cell.
(sxcl-object-check
 "(defclass move-source () ((self) (x :initform 8) empty))
  (defclass move-target () (self x (empty :initform 20) (extra :initform 9)))
  (defmethod update-instance-for-different-class :after
      ((before move-source) (after move-target) &key fail)
    (elisp:garbage-collect)
    (setf (slot-value after 'x) (+ (slot-value before 'x) (slot-value before 'late)))
    (when fail (throw 'cancel :cancelled)))
  (defparameter *moving-object* (make-instance 'move-source))
  (setf (slot-value *moving-object* 'self) *moving-object*)
  (defclass move-source () (self x empty (late :initform 7)))
  (let ((item *moving-object*))
    (values (catch 'cancel (change-class item 'move-target :fail t))
            (typep item 'move-source) (slot-value item 'x)
            (handler-case (change-class item 'move-target :invalid 3)
              (error (e) :rejected))
            (typep item 'move-source)
            (eq item (change-class item 'move-target))
            (eq item (slot-value item 'self))
            (slot-value item 'x) (slot-boundp item 'empty) (slot-value item 'extra)))"
 '(:cancelled t 8 :rejected t t t 15 nil 9))

(sxcl-object-check
 "(let ((nonce 10))
    (defclass lexical-default () ((x :initarg :x)) (:default-initargs :x (incf nonce))))
  (defclass inherit-default (lexical-default) ())
  (let ((item (make-instance 'inherit-default :x nil)))
    (values (slot-value item 'x)
            (slot-value (make-instance 'inherit-default) 'x)
            (slot-value (make-instance 'lexical-default) 'x)))"
 '(nil 11 12))
(sxcl-source-error "(defclass repeated-default () () (:default-initargs :x 2 :x 3))")
(sxcl-source-error "(defclass odd-default () () (:default-initargs :x))")
(sxcl-source-error "(allocate-instance (find-class 'integer))")
(sxcl-source-error "(change-class (make-instance 'lexical-default) 'integer)")
;; A same-shape superclass edit can replace the entire keyword set.
(sxcl-object-check
 "(defclass key-source () ((x :initarg :old)))
  (defclass key-child (key-source) ())
  (defparameter *key-child* (make-instance 'key-child :old 1))
  (defclass key-source () ((x :initarg :new :initarg :alias)))
  (values (handler-case (reinitialize-instance *key-child* :old 3)
            (error (e) :rejected))
          (slot-value *key-child* 'x)
          (slot-value (make-instance 'key-child :alias nil :new 4) 'x)
          (slot-value (make-instance 'key-child :new 5 :unknown 1
                                     :allow-other-keys t :allow-other-keys nil) 'x)
          (handler-case (make-instance 'key-child :unknown 1
                                       :allow-other-keys nil :allow-other-keys t)
            (error (e) :rejected)))"
 '(:rejected 1 nil 5 :rejected))

;; An initializer may move the object to another layout halfway through
;; SHARED-INITIALIZE. Both this value and the next must reach the new cells.
(sxcl-object-check
 "(defparameter *switching* nil)
  (defclass init-target () (y x))
  (defclass init-source ()
    ((x :initform (progn (change-class *switching* 'init-target) 7))
     (y :initarg :y)))
  (setq *switching* (allocate-instance (find-class 'init-source)))
  (shared-initialize *switching* t :y 9)
  (values (typep *switching* 'init-target)
          (slot-value *switching* 'x) (slot-value *switching* 'y))"
 '(t 7 9))
(sxcl-source-error "(make-instance 'key-child :new)")
(sxcl-source-error "(make-instance 'key-child 5 9 :allow-other-keys t)")
(princ "SXCL class redefinition and live migration checks passed\n")
