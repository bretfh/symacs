;;; gv.el --- Generalized variables using SXEmacs setf methods
;; SPDX-License-Identifier: GPL-3.0-or-later

;; A GNU expander passes a getter and a setter to a continuation.  Native
;; methods describe the same place with temporaries, a store symbol and
;; two forms.  Bind those temporaries once around the continuation's code.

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
(defun gv--setf (place value)
  "Expand assignment of VALUE to a registered generalized PLACE."
  (lexical-let ((form value))
    (gv-get place (lambda (_read setter) (funcall setter form)))))

(provide 'gv)
;;; gv.el ends here
