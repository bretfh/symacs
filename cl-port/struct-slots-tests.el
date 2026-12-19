;;; struct-slots-tests.el --- Class layouts and slot metadata -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'cl-lib)
(require 'cl-macs)

;; Mirror the shape of a class descriptor and an EIEIO subclass.  The
;; positional constructor binds an inherited slot and initializes the rest.
(cl-defstruct (sxcl-test-layout (:constructor nil) (:copier nil))
  (name nil :type symbol)
  parents
  (slots nil :type vector)
  (index-table (make-hash-table) :type hash-table))

(cl-defstruct (sxcl-test-child (:include sxcl-test-layout)
                              (:constructor nil)
                              (:constructor sxcl-test-child-new (name))
                              (:copier nil))
  children
  (rank 7 :read-only t :type integer)
  (label nil :type t :documentation "Visible name"))

(cl-defstruct (sxcl-test-flat (:type list) (:initial-offset 2))
  a b)

(cl-defstruct (sxcl-test-tagged (:type vector) :named (:initial-offset 2))
  a (b 1 :type integer))

(defun sxcl-test-struct-slots ()
  (dolist (name '(sxcl-test-layout sxcl-test-child sxcl-test-flat sxcl-test-tagged))
    (prin1 (list name (cl-struct-sequence-type name) (cl-struct-slot-info name)))
    (terpri)
    (prin1 (mapcar (lambda (slot)
                     (condition-case nil (cl-struct-slot-offset name slot)
                       (cl-struct-unknown-slot 'missing)))
                   '(cl-tag-slot cl-skip-slot name parents index-table rank a b)))
    (terpri))
  (let* ((one (sxcl-test-child-new 'alpha))
         (two (sxcl-test-child-new 'beta))
         (names (list two)))
    (setf (sxcl-test-layout-parents one) names)
    (setf (sxcl-test-child-slots one) [x y])
    (puthash 'x 1 (sxcl-test-layout-index-table one))
    (garbage-collect)
    (prin1 (list (sxcl-test-layout-p one)
                 (sxcl-test-child-name one)
                 (eq names (sxcl-test-child-parents one))
                 (sxcl-test-layout-slots one)
                 (gethash 'x (sxcl-test-child-index-table one))
                 (gethash 'x (sxcl-test-child-index-table two))
                 (sxcl-test-child-rank one)))
    (terpri))
  ;; Modifying the returned list must leave the registered layout intact.
  (let* ((descriptor (cl--find-class 'sxcl-test-layout))
         (info (cl-struct-slot-info descriptor)))
    (setcar (nth 1 info) 'replacement)
    (prin1 (list (cadr (cl-struct-slot-info descriptor))
                 (cl-struct-slot-offset descriptor 'parents)))
    (terpri)))
