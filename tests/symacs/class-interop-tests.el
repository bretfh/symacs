;;; class-interop-tests.el --- Shared symbols and separate hierarchies -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'sxcl)
(require 'cl-lib)
(require 'cl-generic)

(declare-function sxcl-cl-wrap "class-interop-tests" (record))
(declare-function sxcl-cl-peer "class-interop-tests" (object))
(declare-function sxcl-cl-read "class-interop-tests" (object))

(cl-defstruct sxcl-el-base value)
(cl-defstruct (sxcl-both (:include sxcl-el-base)) peer)
(cl-defgeneric sxcl-el-read (object))
(cl-defmethod sxcl-el-read ((object t)) :foreign)
(cl-defmethod sxcl-el-read ((object sxcl-el-base)) (sxcl-el-base-value object))
(cl-defmethod sxcl-el-read ((object sxcl-both))
  (list :elisp (cl-call-next-method)))

(defun sxcl-test-class-interop (compiled)
  ;; ELISP: selects the very same symbol as the structure above, even
  ;; when the SXCL reader would normally intern a fresh package symbol.
  (let ((descriptor (cl--find-class 'sxcl-both))
        (record (make-sxcl-both :value 40)))
    (sxcl-eval-string
     "(defclass sxcl-cl-base () ())
      (defclass elisp:sxcl-both (sxcl-cl-base) ((peer :initarg :peer)))
      (defun elisp:sxcl-cl-wrap (record)
        (make-instance 'elisp:sxcl-both :peer record))
      (defun elisp:sxcl-cl-peer (object) (slot-value object 'peer))
      (defmethod elisp:sxcl-cl-read ((x t)) :foreign)
      (defmethod elisp:sxcl-cl-read ((x sxcl-cl-base)) :before)
      (defmethod elisp:sxcl-cl-read ((x elisp:sxcl-both))
        (list (call-next-method) (elisp:sxcl-el-read (slot-value x 'peer))))"
     compiled)
    (let ((class (car (sxcl-eval-string "(find-class 'elisp:sxcl-both)" compiled))))
      (unless (and descriptor class (not (eq descriptor class))
                   (eq 'sxcl-both (cl--class-name descriptor))
                   (eq 'sxcl-both (car (sxcl-eval-string
                                        "(class-name (find-class 'elisp:sxcl-both))" compiled))))
        (error "The two class registries collided"))
      ;; Keep the native instance reachable through its peer across GC.
      (setf (sxcl-both-peer record) (sxcl-cl-wrap record))
      (garbage-collect)
      (let ((object (sxcl-both-peer record)))
        (unless (and (eq record (sxcl-cl-peer object))
                     (eq :foreign (sxcl-el-read object))
                     (eq :foreign (sxcl-cl-read record))
                     (equal '(:before (:elisp 40)) (sxcl-cl-read object)))
          (error "Dispatch crossed class hierarchies"))
        ;; SXCL reads the updated Elisp slot through the original record.
        ;; Changing SXCL's superclass also changes its next method.
        (setf (sxcl-el-base-value record) 42)
        (sxcl-eval-string
         "(defclass sxcl-new-base () ((added :initform 7)))
          (defmethod elisp:sxcl-cl-read ((x sxcl-new-base)) (slot-value x 'added))
          (defclass elisp:sxcl-both (sxcl-new-base) (peer))"
         compiled)
        (garbage-collect)
        (unless (and (eq descriptor (cl--find-class 'sxcl-both))
                     (eq class (car (sxcl-eval-string "(find-class 'elisp:sxcl-both)" compiled)))
                     (eq object (sxcl-both-peer record))
                     (eq record (sxcl-cl-peer object))
                     (equal '(7 (:elisp 42)) (sxcl-cl-read object))
                     (equal '(:elisp 42) (sxcl-el-read record)))
          (error "Class migration lost an identity, slot or method"))))))
