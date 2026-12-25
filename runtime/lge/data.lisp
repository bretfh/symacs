;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Only the registry and fault log use LGE's data layer in the editor.
;;;; The command loop is single threaded. Keep immutable snapshots so
;;;; a listener may change subscriptions while an event is in flight.
(defpackage #:lisp-graphics/data
  (:use #:cl)
  (:export #:box #:held #:put! #:swap! #:table #:all #:keep! #:drop!
           #:keys #:at #:do-map))
(in-package #:lisp-graphics/data)

(defun box (value) (list value))
(defun held (box) (car box))
(defun put! (box value) (setf (car box) value))
(defun swap! (box function &rest args)
  (put! box (apply function (held box) args)))
(defun table () (box nil))
(defun all (table) (held table))
(defun drop! (table key)
  (put! table (remove key (all table) :key #'car :test #'equal))
  nil)
(defun keep! (table key value)
  (put! table (acons key value (remove key (all table) :key #'car :test #'equal)))
  value)
(defun keys (map) (mapcar #'car map))
(defun at (map key) (cdr (assoc key map :test #'equal)))
(defmacro do-map ((key value map) &body body)
  (let ((entry (gensym)))
    `(dolist (,entry ,map)
       (let ((,key (car ,entry)) (,value (cdr ,entry))) ,@body))))
