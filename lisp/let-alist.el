;;; let-alist.el --- Bind dotted names to nested alist entries
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun let-alist--remove-dot (symbol)
  "Strip one leading dot from SYMBOL, if present."
  (let ((name (symbol-name symbol)))
    (if (and (> (length name) 1) (eq (aref name 0) ?.))
        (intern (substring name 1))
      symbol)))

(defun let-alist--list-to-sexp (keys source)
  "Build a lookup in SOURCE from a path of KEYS, innermost first."
  (dolist (key (reverse keys))
    (setq source (list 'cdr (list 'assq (list 'quote key) source))))
  source)

(defun let-alist--access-sexp (symbol source)
  "Build a lookup for SYMBOL in SOURCE. Two dots escape to the outer scope."
  (let* ((key (let-alist--remove-dot symbol)) (name (symbol-name key)))
    (if (and (> (length name) 0) (eq (aref name 0) ?.))
        key
      (let-alist--list-to-sexp
       (nreverse (mapcar 'intern (split-string name "\\."))) source))))

(defun let-alist--collect (form bindings)
  ;; Walk the original forms before macro expansion. This also discovers
  ;; references inside backquoted vectors and dotted pairs. Only the input
  ;; expression of a nested let-alist belongs to the current scope.
  (cond
   ((symbolp form)
    (let ((key (let-alist--remove-dot form)))
      (if (or (eq key form) (assq form bindings)) bindings
        (cons (cons form key) bindings))))
   ((vectorp form)
    (let ((i 0))
      (while (< i (length form))
        (setq bindings (let-alist--collect (aref form i) bindings)
              i (1+ i)))
      bindings))
   ((not (consp form)) bindings)
   ((eq (car form) 'quote) bindings)
   ((eq (car form) 'let-alist) (let-alist--collect (cadr form) bindings))
   (t
    (while (consp form)
      (setq bindings (let-alist--collect (car form) bindings)
            form (cdr form)))
    (if form (let-alist--collect form bindings) bindings))))

(defun let-alist--deep-dot-search (form)
  "List the dotted symbols in FORM and their keys in order of use."
  (nreverse (let-alist--collect form nil)))

;;;###autoload
(defmacro let-alist (alist &rest body)
  "Evaluate ALIST once and bind dotted names used in BODY.
The name .user.name looks up name in the user entry. Missing keys
yield nil. Use ..user to refer to an outer binding of .user."
  (let ((source (make-symbol "alist")) bindings)
    (dolist (entry (let-alist--deep-dot-search (cons 'progn body)))
      (push (list (car entry) (let-alist--access-sexp (car entry) source)) bindings))
    (list 'let (list (list source alist))
          (cons 'let (cons (nreverse bindings) body)))))

(put 'let-alist 'lisp-indent-function 1)
(provide 'let-alist)
;;; let-alist.el ends here
