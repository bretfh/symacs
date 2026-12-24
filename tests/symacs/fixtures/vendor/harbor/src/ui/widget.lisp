(defpackage #:harbor/ui
  (:use #:cl)
  (:import-from #:harbor/graph #:value #:place #:same #:as-handler)
  (:local-nicknames (#:g #:harbor/graph))
  (:export

   #:widget #:parts #:label #:rule #:gap #:picture #:calendar #:slider #:ring
   #:column #:row #:stack #:box #:center #:centerbox #:scroll #:action #:choice
   #:icon #:button #:image #:rows #:glyph #:positioned #:snapshot #:shot
   #:on-click #:on-change #:set-on-click #:set-on-change
   #:text #:value #:css-class-name #:hint #:hoveredp #:pressedp #:releasesp #:chosen #:expand
   #:background-color #:background-image #:border-radius #:font-size
   #:padding #:margin #:min-width #:min-height
   #:top #:left #:bottom #:right #:width #:height #:fraction
   #:upright #:spacing #:align #:offset #:fixed-width #:fixed-height
   #:before #:after #:mark-of #:low #:high #:track #:thickness #:diameter #:turn
   #:year #:month #:day #:path #:start #:middle #:end
   #:confirm #:*clicked* #:clicked-place #:anchored #:find-hinted

   #:medium #:text-size #:line-height #:measure #:lay #:paint
   #:boldp #:italicp #:underlinep #:family-of
   #:restyle #:style-of #:with-pass #:under #:clicked #:clicked-at #:value-at
   #:scrolling-under #:hovering #:hover #:press-at #:unpress

   #:face #:fg #:bg #:bold #:italic #:underline #:ink #:attrs #:in-force
   #:with-faces #:faces-in-force #:faces #:sheet
   #:theme #:themes #:themed #:define-theme #:set-face
   #:active #:color #:metric #:unhex #:hex
   #:style #:styles #:put-rules #:defstyles #:put-sheet #:selector #:rules #:resolve
   #:property #:properties #:classes #:glass #:mono #:radius #:hovered

   #:surface #:surfaces #:defsurface #:defwindow #:create-surface #:*surface-up-hook* #:surface-up
   #:*keyboard-surface* #:keyboard-surface #:harbor-file #:*root*
   #:forget-surface #:name #:tree #:size #:visiblep #:windowp #:title #:shown
   #:show #:hide #:toggle
   #:reserve
   #:where #:anchor-edges #:anchor-width #:anchor-height #:anchor-reserve
   #:anchor-margin #:anchor-keyboard #:anchor-output #:anchor-layer #:anchor-rect #:passivep #:lockp #:app-id
   #:keyboardp #:output-of #:on-declare #:on-forget))
(in-package #:harbor/ui)

(defclass widget ()
  ((parts   :initarg :parts   :accessor parts   :initform nil)
   (chosen  :initarg :chosen  :accessor chosen  :initform nil)
   (face    :initarg :face    :accessor face    :initform nil)
   (css-class-name :initarg :class :accessor css-class-name :initform nil)
   (hint    :initarg :hint    :accessor hint    :initform nil)
   (hovered :initform nil     :accessor hoveredp)
   (pressed :initform nil     :accessor pressedp)
   (border-radius :initarg :border-radius :accessor border-radius :initform 0)
   (background-color :initarg :background-color :accessor background-color
                     :initform nil)
   (background-image :initarg :background-image :accessor background-image
                     :initform nil)
   (font-size :initarg :font-size :accessor font-size :initform nil)
   (padding :initarg :padding :accessor padding :initform nil)
   (margin  :initarg :margin  :accessor margin  :initform nil)
   (expand  :initarg :expand  :accessor expand  :initform 0)
   (min-width  :initarg :min-width  :accessor min-width  :initform 0)
   (min-height :initarg :min-height :accessor min-height :initform 0)
   (top     :initform 0 :accessor top)
   (left    :initform 0 :accessor left)
   (bottom  :initform 0 :accessor bottom)
   (right   :initform 0 :accessor right)))

(defclass label (widget)
  ((text :initarg :text :accessor text :initform "")))

(defclass rule (widget)
  ((glyph   :initarg :glyph   :accessor rule-glyph :initform (code-char #x2500))
   (upright :initarg :upright :accessor upright    :initform nil)))

(defclass gap (widget) ())

(defclass column (widget)
  ((spacing :initarg :spacing :accessor spacing :initform 0)
   (align   :initarg :align   :accessor align   :initform :start)))

(defclass row (widget)
  ((spacing :initarg :spacing :accessor spacing :initform 1)
   (align   :initarg :align   :accessor align   :initform :start)))

(defclass stack (widget) ())

(defclass box (widget)
  ((fixed-width :initarg :fixed-width :accessor fixed-width :initform 0)
   (align :initarg :align :accessor align :initform :left)))

(defclass center (widget) ())

(defclass centerbox (widget)
  ((start   :initarg :start   :accessor start   :initform nil)
   (middle  :initarg :middle  :accessor middle  :initform nil)
   (end     :initarg :end     :accessor end     :initform nil)))

(defclass scroll (widget)
  ((offset :initarg :offset :accessor offset :initform 0)
   (fixed-height :initarg :fixed-height :accessor fixed-height :initform 10)))

(defclass action (widget)
  ((on-click :initarg :on-click :accessor on-click :initform nil)
   (on-release :initarg :on-release :accessor releasesp :initform nil)))

(defclass choice (widget)
  ((on-click :initarg :on-click :accessor on-click :initform nil)
   (before   :initarg :before   :accessor before   :initform "> ")
   (after    :initarg :after    :accessor after    :initform "  ")))

(defclass slider (widget)
  ((value   :initarg :value   :accessor value   :initform 0)
   (low     :initarg :low     :accessor low     :initform 0)
   (high    :initarg :high    :accessor high    :initform 100)
   (track   :initarg :track   :accessor track   :initform 16)
   (on-change :initarg :on-change :accessor on-change :initform nil)))

(defclass ring (widget)
  ((value     :initarg :value     :accessor value     :initform 0)
   (low       :initarg :low       :accessor low       :initform 0)
   (high      :initarg :high      :accessor high      :initform 100)
   (thickness :initarg :thickness :accessor thickness :initform 5)
   (diameter  :initarg :diameter  :accessor diameter  :initform 56)
   (turn      :initarg :turn      :accessor turn      :initform 0)))

(defclass calendar (widget)
  ((year  :initarg :year  :accessor year  :initform 2000)
   (month :initarg :month :accessor month :initform 1)
   (day   :initarg :day   :accessor day   :initform 1)))

(defclass picture (widget)
  ((path :initarg :path :accessor path :initform "")))

(defmethod parts ((w centerbox))
  (remove nil (list (start w) (middle w) (end w))))

(defgeneric width (w)
  (:method ((w widget)) (- (right w) (left w))))

(defgeneric height (w)
  (:method ((w widget)) (- (bottom w) (top w))))

(defun fraction (w)
  (let* ((span (max 1 (- (high w) (low w))))
         (v (max 0 (min span (- (or (value w) 0) (low w))))))
    (/ v span)))

(defgeneric set-on-click (widget does)
  (:method ((w widget) does) (setf (on-click w) (as-handler does)) w))

(defgeneric set-on-change (widget does)
  (:method ((w widget) does) (setf (on-change w) does) w))

(defmethod initialize-instance :after ((w gap) &key)
  (when (zerop (expand w)) (setf (expand w) 1)))

(defmethod initialize-instance :after ((w rule) &key)
  (when (and (upright w) (char= (rule-glyph w) (code-char #x2500)))
    (setf (rule-glyph w) (code-char #x2502))))

(defmethod initialize-instance :after ((w slider) &key)
  (unless (numberp (value w)) (setf (value w) 0))
  (unless (numberp (low w))  (setf (low w) 0))
  (unless (numberp (high w)) (setf (high w) 100)))

(defmethod initialize-instance :after ((w ring) &key)
  (unless (numberp (value w)) (setf (value w) 0))
  (unless (numberp (low w))  (setf (low w) 0))
  (unless (numberp (high w)) (setf (high w) 100)))

(defgeneric confirm (question thunk))

(defun glyph (code)
  (if (integerp code) (string (code-char code)) (princ-to-string code)))

(defun %click (props)
  (let ((thunk (as-handler (getf props :on-click)))
        (ask (getf props :confirm)))
    (cond ((null thunk) nil)
          ((null ask) thunk)
          (t (lambda () (confirm ask thunk))))))

(defun %one (parts) (when (first parts) (list (first parts))))

(defun %without (props &rest keys)
  (loop :for (k v) :on props :by #'cddr
        :unless (member k keys) :append (list k v)))

(defun %split (args)
  (let ((props nil) (rest args))
    (loop :while (and rest (keywordp (car rest)) (cdr rest))
          :do (let ((key (pop rest)))
                (setf props (append props (list key (pop rest))))))
    (values props
            (loop :for c :in rest :when c :append (if (listp c) c (list c))))))

(defun %shown (it)
  (let ((v (value it))) (if (null v) "" v)))

(defun label (text &rest props)
  (apply #'make-instance 'label
         :text (let ((it (%shown text)))
                 (if (stringp it) it (princ-to-string it)))
         props))

(defun icon (code &rest props)
  (let* ((g (glyph (%shown code)))
         (thunk (%click props)))
    (if thunk
        (apply #'make-instance 'action
               :on-click thunk
               :parts (list (make-instance 'label :text g
                                                  :class (getf props :glyph-class)
                                                  :face (getf props :face)
                                                  :font-size (getf props :font-size)))
               (%without props :face :font-size :on-click :confirm :glyph-class))
        (apply #'make-instance 'label :text g
               (%without props :on-click :confirm :glyph-class)))))

(defun button (&rest args)
  (multiple-value-bind (props parts) (%split args)
    (apply #'make-instance 'action :on-click (%click props)
           :parts (%one parts)
           (%without props :on-click :confirm))))

(defun column (&rest args)
  (multiple-value-bind (props parts) (%split args)
    (apply #'make-instance 'column :parts parts props)))

(defun row (&rest args)
  (multiple-value-bind (props parts) (%split args)
    (apply #'make-instance 'row :parts parts props)))

(defun stack (&rest args)
  (multiple-value-bind (props parts) (%split args)
    (apply #'make-instance 'stack :parts parts props)))

(defun box (&rest args)
  (multiple-value-bind (props parts) (%split args)
    (apply #'make-instance 'box :parts (%one parts) props)))

(defun center (&rest args)
  (multiple-value-bind (props parts) (%split args)
    (apply #'make-instance 'center :parts (%one parts) props)))

(defun centerbox (&key class hint expand start center end)
  (make-instance 'centerbox :class class :hint hint :expand (or expand 0)
                            :start start :middle center :end end))

(defun scroll (&rest args)
  (multiple-value-bind (props parts) (%split args)
    (apply #'make-instance 'scroll :parts (%one parts) props)))

(defun gap (&rest props) (apply #'make-instance 'gap props))

(defun rule (&rest props) (apply #'make-instance 'rule props))

(defun %bound (subject)
  (let ((p (place subject)))
    (if p
        (values (or (value p) 0) (lambda (v) (setf (value p) v)))
        (values (or subject 0) nil))))

(defun slider (&rest args)
  (let ((subject (first args)))
    (if (keywordp subject)
        (apply #'make-instance 'slider args)
        (multiple-value-bind (now writes) (%bound subject)
          (apply #'make-instance 'slider :value now :on-change writes
                 (cl:rest args))))))

(defun ring (&rest args)
  (let ((subject (first args)))
    (if (keywordp subject)
        (multiple-value-bind (props parts) (%split args)
          (apply #'make-instance 'ring :parts (%one parts) props))
        (multiple-value-bind (props parts) (%split (cl:rest args))
          (apply #'make-instance 'ring
                 :parts (%one parts)
                 :value (%bound subject)
                 props)))))

(defun choice (&rest args)
  (multiple-value-bind (props parts) (%split args)
    (apply #'make-instance 'choice :parts (%one parts)
           :on-click (%click props)
           (%without props :on-click :confirm))))

(defun calendar (&rest props) (apply #'make-instance 'calendar props))

(defun image (where &rest props)
  (apply #'make-instance 'picture :path (princ-to-string (%shown where)) props))

(defun rows (items builder &rest props)
  (let ((all (let ((it (value items))) (if (listp it) it (list it)))))
    (apply #'make-instance 'column
           :parts (loop :for item :in all
                        :for i :from 0
                        :collect (funcall builder item i))
           props)))

(defvar *clicked* nil)

(defun clicked-place () *clicked*)

(defclass positioned (widget)
  ((x :initarg :x :accessor positioned-x :initform 0)
   (y :initarg :y :accessor positioned-y :initform 0)
   (w :initarg :width :accessor positioned-width :initform nil)
   (h :initarg :height :accessor positioned-height :initform nil)))

(defun positioned (part &rest props)
  (apply #'make-instance 'positioned :parts (list part) props))

(defclass snapshot (widget)
  ((shot :initarg :shot :accessor shot :initform nil)))

(defun snapshot (shot &rest props)
  (apply #'make-instance 'snapshot :shot shot props))

(defclass anchored (widget)
  ((to    :initarg :to    :accessor anchored-to    :initform nil)
   (match :initarg :match :accessor anchored-match :initform nil)))

(defun anchored (part to &rest props)
  (apply #'make-instance 'anchored :parts (list part) :to to props))
