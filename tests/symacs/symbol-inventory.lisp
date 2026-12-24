;;;; symbol-inventory.lisp --- Compare the ANSI manifest with the live CL package
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :cl-test (:use :cl))
(in-package :cl-test)
(load (elisp:getenv "SXCL_CL_MANIFEST"))

;; Roles overlap. For example + is both a function and a history variable.
;; The ANSI-TEST list supplies the reference names even for missing exports.
(defparameter *class-names*
  (union *cl-types-that-are-classes-symbols*
         (union *cl-system-class-symbols* *cl-class-symbols*)))

(loop for name in *cl-symbol-names* for sym in *cl-symbols* do
  (multiple-value-bind (actual status) (find-symbol name :common-lisp)
    (let* ((external (and (eq status :external) (eq sym actual)))
           (class (and external (find-class sym nil)))
           (special (and external (special-operator-p sym)))
           (macro (and external (macro-function sym)))
           (fn (and external (not special) (not macro) (fboundp sym)))
           (generic (and fn (typep (fdefinition sym) 'generic-function)))
           (value (and external (boundp sym))))
      (elisp:princ (elisp:format "CL	%s	%s	%s" name
                               (if external "external" "missing")
                               (elisp:symbol-name sym)))
      (flet ((role (label names evidence)
               (when (member sym names)
                 (elisp:princ (elisp:format "	%s=%s" label
                                          (cond ((not external) "absent")
                                                ((eq evidence :context) "context")
                                                (evidence "present") (t "absent")))))))
        (role "function" *cl-function-symbols* fn)
        (role "generic" *cl-standard-generic-function-symbols* generic)
        (role "macro" *cl-macro-symbols* macro)
        (role "operator" *cl-special-operator-symbols* special)
        (role "accessor" *cl-accessor-symbols*
              (and fn (or (elisp:get sym 'sxcl-updater) (elisp:get sym 'sxcl-expander)
                          (fboundp (list 'setf sym)) :context)))
        (role "variable" *cl-variable-symbols* value)
        (role "constant" *cl-constant-symbols* (and value (constantp sym)))
        (role "class" *class-names* class)
        (role "condition" *cl-condition-type-symbols* (and class (subtypep sym 'condition)))
        (role "type" *cl-type-symbols* (or class (elisp:get sym 'sxcl-type-expander) :context))
        (role "type constructor" *cl-type-specifier-symbols* :context)
        (role "declaration" *cl-declaration-symbols* :context)
        (role "restart" *cl-restart-symbols* :context)
        (role "local function" *cl-local-function-symbols* :context)
        (role "local macro" *cl-local-macro-symbols* :context)
        (role "lambda keyword" lambda-list-keywords :context)
        (role "declaration" '(declare) :context)
        (role "function" '(ed) fn)
        (role "optimization quality" '(compilation-speed debug safety space speed) :context)
        (role "documentation kind" '(compiler-macro structure variable) :context)
        (role "default clause" '(otherwise) :context)
        (role "method combination" '(standard) :context))
      (elisp:terpri))))
