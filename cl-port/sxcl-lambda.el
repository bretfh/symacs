;;; sxcl-lambda.el --- Ordinary and destructuring lambda lists
;; SPDX-License-Identifier: GPL-3.0-or-later

;; The caller's list also belongs to &rest. Build a separate index so
;; that duplicate keywords keep their leftmost value, even when it is nil.
(defun sxcl--keywords (args accepted allow)
  (let (index)
    (while args
      (unless (cdr args) (error "Odd number of keyword arguments"))
      (let ((key (car args)))
        (unless (symbolp key) (error "Expected a keyword name: %S" key))
        (unless (assq key index) (push (cons key (cadr args)) index)))
      (setq args (cddr args)))
    (unless (or allow (cdr (assq :allow-other-keys index)))
      (dolist (pair index)
        (unless (or (eq (car pair) :allow-other-keys) (memq (car pair) accepted))
          (error "Unknown keyword argument: %S" (car pair)))))
    index))

(defun sxcl--param-spec (item limit)
  (let ((spec (if (symbolp item) (list item) item)))
    (unless (and (consp spec) (<= (length spec) limit))
      (error "Bad parameter spec: %S" item))
    spec))

(defun sxcl--pattern-list (pattern)
  "Normalize &BODY and dotted tails without changing the caller's form."
  (unless (listp pattern) (error "Expected a destructuring list: %S" pattern))
  (let (items)
    (while (consp pattern)
      (let ((item (pop pattern)))
        (push (if (eq item '&body) '&rest item) items)))
    (nconc (nreverse items) (and pattern (list '&rest pattern)))))

(defun sxcl--required-car (tail)
  (unless (consp tail) (error "Missing destructuring argument in %S" tail))
  (car tail))

(defun sxcl--require-empty (tail)
  (when tail (error "Unexpected trailing destructuring arguments: %S" tail)))

(defun sxcl--destructure (pattern expression &optional names)
  "Turn PATTERN and EXPRESSION into sequential bindings.
NAMES is shared between levels to catch repeated variables."
  (cadr (sxcl--parameters (sxcl--pattern-list pattern)
                          (list expression) (or names (list nil)))))

(defun sxcl--parameters (params &optional input names)
  "Return (FORMALS BINDINGS ARITY) for the Elisp calling convention.
Required arguments use direct slots. An optional or keyword argument
needs a presence test independent of its value. Use the remaining list
for that test, and lower the defaults to sequential lexical bindings.
For destructuring, INPUT holds a single expression. Consume its list
with a private cursor instead of binding incoming argument slots."
  (let ((section 'required) required bindings keys key-bindings aux
        (optional 0) rest keyp allow
        (tail (make-symbol "sxcl-tail"))
        (index (make-symbol "sxcl-keywords")))
    (unless names (setq names (list nil)))
    (when input
      (push (list tail (car input)) bindings)
      (when (eq (car params) '&whole)
        (pop params)
        (push (list (sxcl--variable (pop params)) tail) bindings)))
    (dolist (item params)
      (cond
       ((eq section 'rest)
        (setq rest (list item tail) section 'after-rest))
       ((and (eq item '&optional) (eq section 'required))
        (setq section 'optional))
       ((and (eq item '&rest) (memq section '(required optional)))
        (setq section 'rest))
       ((and (eq item '&key) (memq section '(required optional after-rest)))
        (setq section 'key keyp t))
       ((and (eq item '&allow-other-keys) (eq section 'key))
        (setq allow t section 'after-key))
       ((and (eq item '&aux) (not (eq section 'aux)))
        (setq section 'aux))
       ((and (symbolp item) (string-match "^&" (symbol-name item)))
        (error "Misplaced or unknown lambda-list keyword: %S" item))
       ((eq section 'required)
        (if input
            (progn
              (push (list item (list 'sxcl--required-car tail)) bindings)
              (push (list tail (list 'cdr tail)) bindings))
          (let ((arg (make-symbol "sxcl-arg")))
            (push arg required)
            (push (list item arg) bindings))))
       ((eq section 'optional)
        (let ((spec (sxcl--param-spec item 3)))
          (push (list (car spec) (list 'if tail (list 'car tail) (cadr spec))) bindings)
          (when (cddr spec)
            (push (list (sxcl--variable (nth 2 spec)) (list 'if tail t nil)) bindings))
          ;; Rebind the private cursor. Each default sees earlier parameters.
          (push (list tail (list 'cdr tail)) bindings)
          (setq optional (1+ optional))))
       ((eq section 'key)
        (let* ((spec (sxcl--param-spec item 3))
               (target (car spec))
               (entry (make-symbol "sxcl-key"))
               (name (if (consp target) (cadr target) target))
               (key (if (consp target) (car target)
                      (intern (concat ":" (symbol-name (sxcl--variable name)))))))
          (when (and (consp target)
                     (or (/= (length target) 2) (not (symbolp key))))
            (error "Bad keyword alias: %S" target))
          (when (memq key keys) (error "Duplicate keyword: %S" key))
          (push key keys)
          (push (list entry (list 'assq (list 'quote key) index)) key-bindings)
          (push (list name (list 'if entry (list 'cdr entry) (cadr spec))) key-bindings)
          (when (cddr spec)
            (push (list (sxcl--variable (nth 2 spec)) (list 'if entry t nil)) key-bindings))))
       ((eq section 'aux)
        (let ((spec (sxcl--param-spec item 2)))
          (sxcl--variable (car spec))
          (push spec aux)))
       (t (error "Unexpected parameter: %S" item))))
    (when (eq section 'rest) (error "Missing variable after &rest"))
    (unless (or rest keyp)
      (cond (input (push (list (make-symbol "sxcl-check")
                               (list 'sxcl--require-empty tail)) bindings))
            ((> optional 0) (pop bindings))))
    (when rest (push rest bindings))
    (when keyp
      (push (list index (list 'sxcl--keywords tail (list 'quote keys) allow)) bindings))
    (let* ((min (length required))
           (max (unless (or rest keyp) (+ min optional)))
           (ordered (append (nreverse bindings) (nreverse key-bindings) (nreverse aux)))
           inits)
      ;; Expand a nested target in place so later defaults see its variables.
      (dolist (binding ordered)
        (let ((name (car binding)))
          (if (and input (listp name))
              (dolist (nested (sxcl--destructure name (cadr binding) names))
                (push nested inits))
            (unless (eq name tail)
              (sxcl--variable name)
              (when (memq name (car names)) (error "Duplicate parameter: %S" name))
              (push name (car names)))
            (push binding inits))))
      (list (append (nreverse required)
                    (when (or rest keyp (> optional 0)) (list '&rest tail)))
            (nreverse inits)
            (if (equal min max) min (list 'quote (cons min max)))))))

(provide 'sxcl-lambda)
