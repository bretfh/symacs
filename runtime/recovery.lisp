;;;; recovery.lisp --- Nonlocal handlers and named restarts
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; The same clusters serve editor errors and CL SIGNAL. A handler runs
;; with its own cluster and all younger clusters disabled. The native
;; handler stack enforces that rule on editor entry. Binding the tail
;; here also enforces it when handlers cross between the two languages.
(defvar *sxcl-handler-clusters* nil)
(defvar *sxcl-signalled-error* nil)
(defvar *debugger-hook* nil)

(defun sxcl--call-debugger-hook (condition)
  (when *debugger-hook*
    (let ((hook *debugger-hook*) (*debugger-hook* nil))
      (funcall hook condition hook))))

(defun sxcl--run-cluster (cluster condition native)
  (let ((*sxcl-handler-clusters* (cdr cluster)))
    (dolist (pair (car cluster))
      (let ((type (car pair)))
        (when (or (and native (memq type (elisp:get (car native) 'error-conditions)))
                  ;; A native error symbol need not name a CL class.
                  ;; A nonmatch must leave the original error intact.
                  (and (not (and (symbolp type) (elisp:get type 'error-conditions)
                                 (not (find-class type nil))))
                       (typep condition type)))
          (funcall (cdr pair) condition))))))

(defun sxcl--call-with-handlers (pairs thunk)
  (let* ((cluster (cons pairs *sxcl-handler-clusters*))
         (*sxcl-handler-clusters* cluster))
    (elisp:call-with-condition-handler
     (lambda (native)
       ;; A CL handler can signal back into Elisp without unwinding.
       (when (and (memq pairs *sxcl-handler-clusters*)
                  (memq 'elisp:error (elisp:get (car native) 'error-conditions)))
         (let* ((original (and *sxcl-signalled-error*
                               (eq (cdr native) (car *sxcl-signalled-error*))))
                (condition (if original (cdr *sxcl-signalled-error*)
                             (sxcl--native-condition native))))
           (sxcl--run-cluster cluster condition native)
           ;; Only a declining outermost handler gets here. A handler
           ;; that transferred control already unwound this callback.
           (when (and original (null (cdr cluster)) *debugger-hook*)
             (let ((*sxcl-handler-clusters* nil))
               (sxcl--call-debugger-hook condition))))))
     thunk)))

;; A handler always receives one condition. A handler-case clause can
;; omit its variable, which makes its corresponding continuation nullary.
(defun sxcl--case-handler (continuation)
  (lambda (condition)
    (if (= (function-max-args continuation) 0)
        (funcall continuation)
      (funcall continuation condition))))

;; Return a thunk across the block boundary. Only execute its body after
;; cleanup and after removing the handler cluster from dynamic scope.
(defmacro handler-case (form &rest clauses)
  (let ((done (gensym)) (failed (gensym)) (caught (gensym)) (ok nil) (handlers nil))
    (dolist (clause clauses)
      (let ((type (car clause)) (args (cadr clause)) (body (cddr clause)))
        (if (eq type :no-error)
            (progn
              (when ok (error "Duplicate :no-error clause"))
              (setq ok `(lambda ,args (return-from ,done (progn ,@body)))))
          (progn
            (when (cdr args) (error "Expected zero or one condition variable"))
            (push `(,type (sxcl--case-handler
                           (lambda ,(when args (list caught))
                             (return-from ,failed
                               (lambda ()
                                 (let ,(when args (list (list (car args) caught)))
                                   ,@body))))))
                  handlers)))))
    (let ((protected `(handler-bind ,(nreverse handlers) ,form)))
      `(block ,done
         (funcall
          (block ,failed
            ,(if ok
                 `(multiple-value-call ,ok ,protected)
               `(return-from ,done ,protected))))))))

(defvar *sxcl-restarts* nil "Active SXCL restarts in dynamic search order.")

(defvar sxcl--restart-tag (gensym))

(defun sxcl--make-restart (name fn report prompt test)
  (vector name fn report prompt test sxcl--restart-tag))

(defun restart-name (restart) (aref restart 0))

(defvar *sxcl-restart-associations* nil)

(defmacro with-condition-restarts (condition restarts &body forms)
  `(let ((*sxcl-restart-associations*
          (cons (cons ,condition ,restarts) *sxcl-restart-associations*)))
     ,@forms))

(defun sxcl--restart-visible (entry condition)
  (let ((test (aref entry 4)) (visible t))
    (when condition
      (dolist (pair *sxcl-restart-associations*)
        (when (memq entry (cdr pair))
          (setq visible (eq condition (car pair)))
          (when visible (return)))))
    (and visible (or (null test) (funcall test condition)))))

(defun compute-restarts (&optional condition)
  (let ((visible nil))
    (dolist (entry *sxcl-restarts* (nreverse visible))
      (when (sxcl--restart-visible entry condition) (push entry visible)))))

(defun find-restart (designator &optional condition)
  (dolist (entry *sxcl-restarts*)
    (when (and (or (eq entry designator)
                   (and designator (eq (restart-name entry) designator)))
               (sxcl--restart-visible entry condition))
      (return entry))))

(defun sxcl--active-restart (designator)
  (or (if (symbolp designator) (find-restart designator)
        (and (memq designator *sxcl-restarts*) designator))
      (error 'control-error)))

(defun invoke-restart (designator &rest arguments)
  (apply (aref (sxcl--active-restart designator) 1) arguments))

(defun invoke-restart-interactively (designator)
  (let* ((entry (sxcl--active-restart designator)) (prompt (aref entry 3)))
    (apply (aref entry 1) (when (and prompt (not (eq prompt t))) (funcall prompt)))))

(defun store-value (value &optional condition)
  (let ((entry (find-restart 'store-value condition)))
    (when entry (invoke-restart entry value))))

(defun use-value (value &optional condition)
  (let ((entry (find-restart 'use-value condition)))
    (when entry (invoke-restart entry value))))

(defun sxcl--restart-form (form entries)
  ;; The association belongs only to a direct signalling form. Evaluate
  ;; the arguments once and let the handlers see the same object.
  (cond
    ((and (consp form) (eq (car form) 'cerror))
     (let ((report (gensym)) (datum (gensym)) (arguments (gensym)) (object (gensym)))
       `(let* ((,report ,(cadr form)) (,datum ,(caddr form))
               (,arguments (list ,@(cddr (cdr form))))
               (,object (if (typep ,datum 'condition) ,datum
                          (sxcl--coerce-condition ,datum ,arguments 'simple-error))))
          (with-condition-restarts ,object ,entries
            (apply #'cerror ,report ,object ,arguments)))))
    ((and (consp form) (memq (car form) '(signal error warn)))
      (let ((object (gensym)))
        `(let ((,object (sxcl--coerce-condition
                         ,(cadr form) (list ,@(cddr form))
                         ',(case (car form) (error 'simple-error)
                                 (warn 'simple-warning) (otherwise 'simple-condition)))))
           (with-condition-restarts ,object ,entries (,(car form) ,object)))))
    (t form)))

(defmacro restart-case (form &environment env &rest clauses)
  ;; A macro expanding directly into a signalling form has the same
  ;; condition association as the signalling form itself.
  (setq form (macroexpand form env))
  (when (and (consp form)
             (or (and (memq (car form) '(signal error warn)) (null (cdr form)))
                 (and (eq (car form) 'cerror) (null (cddr form)))))
    (error 'program-error))
  (let ((done (gensym)) (transfer (gensym)) (cluster (gensym)) (entries nil))
    (dolist (clause clauses)
      (let* ((name (car clause)) (params (cadr clause)) (body (cddr clause))
            (report nil) (prompt (if params nil t)) (test nil) (args (gensym))
            (seen nil))
        (while (memq (car body) '(:test :report :interactive))
          (let ((key (pop body)) (option (pop body)))
            (when (memq key seen) (error "Duplicate restart option %S" key))
            (push key seen)
            (case key
              (:report
               (setq report (if (stringp option) option `(function ,option))))
              (:test (setq test `(function ,option)))
              (:interactive (setq prompt `(function ,option))))))
        (unless (or name report) (error "An anonymous restart needs a report"))
        (push `(sxcl--make-restart ',name
                       (lambda (&rest ,args)
                         (return-from ,transfer
                           (lambda () (apply (lambda ,params ,@body) ,args))))
                       ,report ,prompt ,test)
              entries)))
    `(block ,done
       (funcall
        (block ,transfer
          (let* ((,cluster (list ,@(nreverse entries)))
                 (*sxcl-restarts* (append ,cluster *sxcl-restarts*)))
            (return-from ,done ,(sxcl--restart-form form cluster))))))))

(defun sxcl-choose-restart (condition)
  "Offer restarts that can obtain their arguments in the editor."
  (let ((choices nil))
    (dolist (entry (compute-restarts condition))
      (when (aref entry 3)
        (push (cons (sxcl--restart-label entry) entry)
              choices)))
    (when choices
      (let* ((options (nreverse choices))
             (prompt (elisp:format "%s. Restart (TAB lists choices): "
                             (sxcl--condition-message condition)))
             (answer (completing-read prompt options nil t)))
        (when (elisp:assoc answer options)
          (invoke-restart-interactively (cdr (elisp:assoc answer options))))))))
