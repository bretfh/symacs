;;; expand.lisp --- Expand ordinary and symbol macros in lexical scope
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Bootstrap these definitions as Elisp before compiling them as SXCL.
;; Keep to the common subset checked by runtime/check-expand.

(defun sxcl--symbol-macro (name scope)
  ;; ASSQ stops at the nearest variable binding, including a lexical
  ;; binding that shadows an outer symbol macro. NIL is a valid expansion.
  (let ((entry (assq name scope)))
    (if entry
        (when (eq (car-safe (cdr entry)) sxcl--symbol-expansion) (cdr entry))
      (sxcl--global-symbol-macro name))))

;; Macro expanders are SXCL closures. Keep them off the Elisp function
;; cell so loading, for example, SXCL's WHEN does not change Elisp.
(defun sxcl--macro-function (op scope)
  (when (symbolp op)
    (let ((entry (sxcl--assoc-equal (cons 'function op) scope)))
      (if entry
          (unless (symbolp (cdr entry)) (cdr entry))
        (let ((fn (sxcl--global-macro op)))
          (if (and fn sxcl--observed-macros)
              (sxcl--observe-expander op fn :macro)
            fn))))))

(defun sxcl--expand (form scope &optional report)
  "Expand outer macros. With :once or :all, return (FORM . EXPANDED-P)."
  (let ((depth 0) macro expansion)
    (while (and (or (zerop depth) (not (eq report :once)))
                (or (setq expansion (and form (symbolp form) (sxcl--symbol-macro form scope)))
                    (setq macro (and (consp form) (sxcl--macro-function (car form) scope)))))
      (when (> (setq depth (1+ depth)) 100) (error "Recursive macro: %S" form))
      (setq form (if expansion (sxcl--expand-symbol expansion form scope)
                   (sxcl--run-macro-hook macro form scope))))
    (if report (cons form (> depth 0)) form)))

;; A compiler macro sees the original &whole form in either spelling.
;; Only its argument cursor skips FUNCALL's literal function designator.
(defun sxcl--compiler-arguments (form)
  (if (eq (car form) sxcl--funcall-symbol) (cddr form) (cdr form)))

(defun sxcl--compiler-call (form scope)
  (let ((op (car form)))
    (when (symbolp op)
      (if (eq op sxcl--funcall-symbol)
          (let ((fn (cadr form)))
            (when (and (not (sxcl--assoc-equal (cons 'function op) scope))
                       (eq (car-safe fn) 'function) (cdr fn) (null (cddr fn)))
              (let ((name (cadr fn)))
                (when (or (and name (symbolp name)) (eq (car-safe name) 'setf))
                  (sxcl--compiler-macro (sxcl--function-name name) scope)))))
        (sxcl--compiler-macro op scope)))))

(defun sxcl--expand-code (form scope)
  ;; MACROEXPAND and source interpretation only see ordinary macros.
  ;; Returning the identical call declines expansion.
  (setq form (sxcl--expand-expression form scope))
  (when sxcl--compiling
    (let ((depth 0) macro next)
      (while (and (consp form) (setq macro (sxcl--compiler-call form scope))
                  (not (eq form (setq next (sxcl--run-macro-hook macro form scope)))))
        (when (> (setq depth (1+ depth)) 100) (error "Recursive compiler macro"))
        (setq form (sxcl--expand next scope)))))
  form)
