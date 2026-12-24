;;;; compiled-tests.lisp --- Fresh-process fixture. GPL-3.0-or-later
(defpackage :trail
  (:use :cl :editor)
  (:nicknames :tr)
  (:export :new :visit :hits :where :jump :watch :stamp :tag))
(in-package :trail)

(defvar *loads* 0)
(incf *loads*)
(defclass stop ()
  ((pos :initform (point-marker) :reader where)
   (hits :initform 0 :accessor hits)))

(defmacro stamp (item)
  `(values (where ,item) (hits ,item) *loads*))

(defun new () (make-instance 'stop))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *defaults* 0))
(defstruct waypoint (serial (incf *defaults*)) target next)
(defun circle () #1=#S(waypoint :target (#2=(hidden) #2#) :next #1#))
(defun graph () #1=#2A((hidden #1#) (#2=(cl:car) #2#)))
(defun tag () '(hidden hidden #:hidden #:hidden))
(defun hidden (x) (incf (hits x)))

(defgeneric visit (item))
(defmethod visit ((x stop))
  (hidden x)
  (stamp x))

(defun watch (item)
  (let ((calls 0))
    (lambda ()
      (incf calls)
      (multiple-value-call #'values (visit item) calls))))

(defun jump ()
  "Return the current editor buffer."
  (interactive)
  (current-buffer))

(defpackage :client-of-trail
  (:use :cl)
  (:import-from :trail :visit)
  (:export :again))
(in-package :client-of-trail)
(defun hidden () 'hidden)
(defun again (x) (visit x))
(values (hidden) 'trail::hidden)
