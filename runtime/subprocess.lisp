;;;; Native child processes and UTF-8 streams. SPDX-License-Identifier: GPL-3.0-or-later

(defclass sxcl-child ()
  ((process :initarg :process :reader sxcl--child)
   (stderr :initarg :stderr :reader sxcl--child-stderr)
   (files :initarg :files :accessor sxcl--child-files)))

(defun sxcl--wait-child (child)
  (let ((proc (sxcl--child child)) (err (sxcl--child-stderr child)))
    (loop while (or (elisp:process-live-p proc) (and err (elisp:process-live-p err)))
          do (elisp:accept-process-output nil 0.05))
    (loop while (sxcl--child-files child) do (close (pop (sxcl--child-files child))))))

(defun sxcl--child-status (child)
  (let ((proc (sxcl--child child)))
    (if (elisp:process-live-p proc)
        :running
      (progn
        (sxcl--wait-child child)
        (if (eq (elisp:process-status proc) 'elisp:signal) :signaled :exited)))))

(defun sxcl--child-input (input missing)
  (cond ((or (null input) (eq input :stream)) nil)
        ((pathnamep input)
         (with-open-file (s input :if-does-not-exist missing)
           (when s (sxcl--child-input s missing))))
        (t
         (with-output-to-string (s)
           (let ((chunk (make-string 4096)) (source (if (eq input t) *standard-input* input)))
             (loop for n = (read-sequence chunk source)
                   while (plusp n) do (write-string chunk s :end n)))))))

(defun sxcl--pipe-filter (target queue)
  (cond ((eq target :stream)
         (lambda (proc text)
           (declare (ignore proc))
           (push text (car queue))))
        (target (lambda (proc text) (declare (ignore proc)) (write-string text target)))
        (t #'elisp:ignore)))

(defun sxcl--reader-pipe (proc target queue)
  (when (eq target :stream)
    (make-instance 'sxcl-editor-input :direction :input :text "" :start 0 :end 0
      :refill (lambda (nowait)
                (when nowait (elisp:accept-process-output nil 0))
                (loop while (and (not nowait) (not (car queue)) (elisp:process-live-p proc))
                      do (elisp:accept-process-output nil 0.05))
                (cond ((car queue)
                       (let ((chunks (car queue)))
                         (setf (car queue) nil)
                         (elisp:mapconcat #'identity (nreverse chunks) "")))
                      ((elisp:process-live-p proc) t))))))

(defun sxcl--start-child (command input output error-output directory
                           if-input-does-not-exist if-output-exists if-error-output-exists
                           element-type external-format)
  (unless (and (member element-type '(character :default)) (member external-format '(:default :utf-8)))
    (error "Expected UTF-8 character pipes"))
  (let* ((args (if (stringp command) (list elisp:shell-file-name "-c" command) command))
         (data (sxcl--child-input input if-input-does-not-exist))
         (coding (sxcl--file-coding))
         (outq (list nil)) (errq (list nil))
         (files nil) (proc nil) (err nil) (info nil))
    (flet ((sink (target default policy)
             (cond ((or (null target) (eq target :stream)) target)
                   ((eq target t) default)
                   ((streamp target) (if (output-stream-p target) target
                                       (error 'stream-error :stream target)))
                   ((or (stringp target) (pathnamep target))
                    (let ((s (open target :direction :output :if-exists policy
                                          :if-does-not-exist :create)))
                      (unless s (error "Cannot open subprocess output ~S" target))
                      (push s files)
                      s))
                   (t (error "Unsupported subprocess output ~S" target)))))
      (unwind-protect
          (let* ((out (sink output *standard-output* if-output-exists))
                 (errors (unless (eq error-output :output)
                           (sink error-output *error-output* if-error-output-exists)))
                 (elisp:default-directory
                  (if directory (elisp:expand-file-name (elisp:file-name-as-directory (namestring directory)))
                    elisp:default-directory)))
            (declare (special elisp:default-directory))
            (unless (elisp:file-directory-p elisp:default-directory)
              (error "Invalid working directory ~A" elisp:default-directory))
            (unless (eq error-output :output)
              (setq err (elisp:make-pipe-process :name "sxcl stderr" :noquery t
                         :coding coding :filter (sxcl--pipe-filter errors errq) :sentinel #'elisp:ignore)))
            (setq proc (elisp:make-process :name (first args) :command args
                         :connection-type 'elisp:pipe :coding coding :noquery t :stderr err
                         :filter (sxcl--pipe-filter out outq) :sentinel #'elisp:ignore))
            (unless (eq input :stream)
              (when (and data (plusp (length data))) (elisp:process-send-string proc data))
              (when (elisp:process-live-p proc) (elisp:process-send-eof proc)))
            (let ((input-stream (when (eq input :stream)
                                  (make-instance 'sxcl-pipe-output :direction :output :process proc)))
                  (output-stream (sxcl--reader-pipe proc out outq))
                  (error-stream (sxcl--reader-pipe err errors errq)))
              (setq info (make-instance 'sxcl-child :process proc :stderr err :files files))
              (values info input-stream output-stream error-stream)))
        (unless info
          (dolist (p (list proc err))
            (when (and p (elisp:process-live-p p)) (elisp:delete-process p)))
          (dolist (s files) (close s :abort t)))))))
