;;;; restarts.lisp --- Interactive reports and standard recovery operations
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl--restart-label (entry)
  (let ((report (aref entry 2)))
    (cond ((stringp report) report)
          (report (with-output-to-string (out) (funcall report out)))
          (t (elisp:symbol-name (restart-name entry))))))

(defmethod print-object ((object restart) stream)
  (if *print-escape* (call-next-method)
    (write-string (sxcl--restart-label object) stream))
  object)

(defmacro restart-bind (bindings &body forms)
  (let ((entries nil))
    (dolist (binding bindings)
      (destructuring-bind (name fn &rest options) binding
        (let ((report nil) (prompt nil) (test nil) (seen nil))
          (while options
            (let ((key (pop options)))
              (unless (and options (not (memq key seen)))
                (error "Invalid restart option %S" key))
              (push key seen)
              (case key
                (:report-function (setq report (pop options)))
                (:interactive-function (setq prompt (pop options)))
                (:test-function (setq test (pop options)))
                (otherwise (error "Unknown restart option %S" key)))))
          (unless (or name report) (error "An anonymous restart needs a report"))
          (let ((function (gensym)))
            (push `(let ((,function ,fn))
                     (sxcl--make-restart ',name ,function ,report
                                        (or ,prompt (eql (function-min-args ,function) 0))
                                        ,test))
                  entries)))))
    `(let ((*sxcl-restarts* (append (list ,@(nreverse entries)) *sxcl-restarts*)))
       ,@forms)))

(defmacro with-simple-restart ((name text &rest arguments) &body forms)
  (let ((stream (gensym)))
    `(restart-case (progn ,@forms)
       (,name () :report (lambda (,stream) (format ,stream ,text ,@arguments))
              (values nil t)))))

(defun continue (&optional condition)
  (let ((entry (find-restart 'continue condition)))
    (when entry (invoke-restart entry))))

(defun abort (&optional condition)
  (let ((entry (find-restart 'abort condition)))
    (unless entry (error 'control-error))
    (invoke-restart entry)
    (error 'control-error)))

(defun muffle-warning (&optional condition)
  (let ((entry (find-restart 'muffle-warning condition)))
    (unless entry (error 'control-error))
    (invoke-restart entry)))

(defun warn (datum &rest arguments)
  (let ((object (sxcl--coerce-condition datum arguments 'simple-warning)))
    (check-type object warning)
    (restart-case
        (signal object)
      (muffle-warning () :report "Muffle this warning" (return-from warn nil)))
    (write-line (sxcl--condition-message object) *error-output*)
    nil))

(defun cerror (text datum &rest arguments)
  (let ((object (if (typep datum 'condition) datum
                  (sxcl--coerce-condition datum arguments 'simple-error))))
    (restart-case
        (error object)
      (continue () :report (lambda (stream) (apply #'format stream text arguments)) nil))))

(defmacro assert (test &optional places (datum nil supplied) &rest args)
  (let ((again (gensym)))
    `(tagbody
       ,again
       (unless ,test
         (restart-case
             ,(if supplied `(error ,datum ,@args) `(error "Assertion failed: ~S" ',test))
           (continue ()
             :report "Retry the assertion"
             :interactive
             (lambda ()
               ,@(mapcar (lambda (place)
                           `(when (y-or-n-p "Replace ~S? " ',place)
                              (setf ,place (car (sxcl--replacement-arguments)))))
                         places)
               nil)
             (go ,again)))))))
