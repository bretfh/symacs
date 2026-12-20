;;; gv.el --- Generalized variables using SXEmacs setf methods
;; SPDX-License-Identifier: GPL-3.0-or-later

;; A GNU expander passes a getter and a setter to a continuation.  Native
;; methods describe the same place with temporaries, a store symbol and
;; two forms.  Bind those temporaries once around the continuation's code.

;;;###autoload
(defun gv-setter (name)
  "Return the function name for the generic setter of NAME."
  (when (or (get name 'gv-expander) (get name 'setf-method))
    (error "A place expander already exists for %S" name))
  (intern (format "(setf %s)" name)))

(defun gv--declaration (kind name args handler)
  (cond
   ((symbolp handler)
    (if (eq kind 'gv-setter)
        `(defsetf ,name ,handler)
      `(gv-define-expander ,name #',handler)))
   ((and (eq (car-safe handler) 'lambda) (= (length (cadr handler)) 1))
    (let ((params (cons (caadr handler) args)))
      (if (eq kind 'gv-setter)
          `(gv-define-setter ,name ,params ,@(cddr handler))
        `(gv-define-expander ,name (lambda ,params ,@(cddr handler))))))
   (t (error "Unsupported %s declaration for %s" kind name))))

;;;###autoload
(defun gv--expander-defun-declaration (name args handler)
  (gv--declaration 'gv-expander name args handler))

;;;###autoload
(defun gv--setter-defun-declaration (name args handler)
  (gv--declaration 'gv-setter name args handler))

;;;###autoload
(defmacro gv-define-setter (name arglist &rest body)
  "Expand assignments to NAME with BODY.
ARGLIST names the new value first and then the place arguments.
The native setf method supplies temporaries for the place arguments."
  (unless (and (consp arglist) (symbolp (car arglist)))
    (error "Expected a value parameter for %S" name))
  (list* 'defsetf name (cdr arglist) (list (car arglist)) body))

;;;###autoload
(defmacro gv-define-simple-setter (name setter &optional fix-return)
  "Set NAME by passing the place arguments and new value to SETTER."
  (let ((args (make-symbol "args")) (val (make-symbol "value")))
    `(gv-define-setter ,name (,val &rest ,args)
       (let ((call (cons ',setter (append ,args (list ,val)))))
         ,(if fix-return `(list 'progn call ,val) 'call)))))

;;;###autoload
(defmacro gv-define-expander (name handler)
  "Register HANDLER for generalized references to NAME.
HANDLER takes a continuation followed by NAME's unevaluated arguments."
  `(put ',name 'gv-expander ,handler))

;;;###autoload
(defun gv-get (place do)
  "Call DO with the getter form and setter function for PLACE.
Return code that evaluates PLACE's arguments once, in order."
  (let ((handler (and (consp place) (symbolp (car place))
                      (get (car place) 'gv-expander))))
    (if handler
        (apply handler do (cdr place))
      (let* ((method (get-setf-method place))
             (bindings (mapcar* #'list (car method) (nth 1 method)))
             (stores (nth 2 method)))
        (unless (= (length stores) 1)
          (error "Expected one store for %S" place))
        (lexical-let ((store (car stores)) (write (nth 3 method)))
          (let ((body (funcall do (nth 4 method)
                               (lambda (value)
                                 `(let ((,store ,value)) ,write)))))
            (if bindings `(let* ,bindings ,body) body)))))))

;;;###autoload
(defmacro gv-letplace (vars place &rest body)
  "Bind VARS to the getter and setter for PLACE while expanding BODY."
  `(gv-get ,place (lambda ,vars ,@body)))

;;;###autoload
(defmacro with-memoization (place &rest body)
  "Return the non-nil value of PLACE, or compute, store and return BODY."
  (gv-letplace (read-value store) place
    (let ((tmp (make-symbol "result")))
      `(or ,read-value
           (let ((,tmp (progn ,@body)))
             ,(funcall store tmp)
             ,tmp)))))

;;;###autoload
(defun gv--setf (place value)
  "Expand assignment of VALUE to a registered generalized PLACE."
  (lexical-let ((form value))
    (gv-get place (lambda (_read setter) (funcall setter form)))))

(defmacro gv-synthetic-place (getter _setter)
  "Read GETTER or apply SETTER to the store form when used as a place."
  getter)

(define-setf-method gv-synthetic-place (getter setter)
  (let ((value (make-symbol "value")))
    (list nil nil (list value) (funcall (eval setter) value) getter)))

(gv-define-expander if
  (lambda (do test then else)
    ;; Only the selected branch evaluates its place and value expressions.
    (list 'if test (gv-get then do) (gv-get else do))))

(gv-define-expander cond
  (lambda (do &rest clauses)
    (let (forms)
      (dolist (clause clauses)
        (unless (cdr clause) (error "Missing place in cond clause %S" clause))
        (push (append (butlast clause) (list (gv-get (car (last clause)) do))) forms))
      (cons 'cond (nreverse forms)))))

(defmacro gv-delay-error (place)
  "Read PLACE normally. Delay an invalid store until it is attempted."
  place)

(gv-define-expander gv-delay-error
  (lambda (do place)
    (condition-case problem
        (gv-get place do)
      (gv-invalid-place
       (lexical-let ((reason (cdr problem)))
         (funcall do place (lambda (_)
                             (list 'signal ''gv-invalid-place (list 'quote reason)))))))))

(defmacro gv-ref (place)
  "Make a reader and writer for a generalized PLACE, evaluating it once."
  (gv-letplace (getter setter) place
    (let ((val (make-symbol "value")))
      `(cons (lambda () ,getter) (lambda (,val) ,(funcall setter val))))))

(defun gv-deref (ref)
  "Read a reference produced by gv-ref."
  (funcall (car ref)))

(defun gv--set-deref (ref value)
  (funcall (cdr ref) value))

(defsetf gv-deref gv--set-deref)

(provide 'gv)
;;; gv.el ends here
