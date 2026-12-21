;;; sxcl-lambda.el --- Ordinary and destructuring lambda lists
;; SPDX-License-Identifier: GPL-3.0-or-later

;; The caller's list also belongs to &rest. Build a separate index so
;; that duplicate keywords keep their leftmost value, even when it is nil.
(defun sxcl--keywords (args accepted allow)
  (let (index)
    (while args
      (unless (cdr args) (sxcl--program-error "Odd number of keyword arguments"))
      (let ((key (car args)))
        (unless (symbolp key) (sxcl--program-error "Expected a keyword name: %S" key))
        (unless (assq key index) (push (cons key (cadr args)) index)))
      (setq args (cddr args)))
    (unless (or allow (cdr (assq :allow-other-keys index)))
      (dolist (pair index)
        (unless (or (eq (car pair) :allow-other-keys) (memq (car pair) accepted))
          (sxcl--program-error "Unknown keyword argument: %S" (car pair)))))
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
  (unless (consp tail) (sxcl--program-error "Missing destructuring argument in %S" tail))
  (car tail))

(defun sxcl--require-empty (tail)
  (when tail (sxcl--program-error "Unexpected trailing destructuring arguments: %S" tail)))

(defun sxcl--destructure (pattern expression &optional names)
  "Turn PATTERN and EXPRESSION into sequential bindings.
NAMES is shared between levels to catch repeated variables."
  (cadr (sxcl--parameters (sxcl--pattern-list pattern)
                          (list expression) names)))

(defun sxcl--parameter-keyword (name)
  ;; Use the editor's keyword obarray even inside another SXCL package.
  (intern (concat ":" (sxcl--name-key (sxcl--cl-symbol-name (sxcl--variable name))))))

;; The first closures, including the parser itself, need a lambda list.
;; Read the same definition as Elisp until the SXCL library takes over.
(load (expand-file-name "lambda.sxcl" sxcl-directory) nil t t)

(defun sxcl--parameters (params &optional input names)
  ;; Share a fresh set of names across all levels of each lambda list.
  (sxcl--parse-parameters params input (or names (list nil))))

(provide 'sxcl-lambda)
