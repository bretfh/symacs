;;;; uiop.lisp --- Local Unix files and processes for CL systems
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :uiop
  (:use :cl)
  (:export :symbol-call :getenv :getcwd :native-namestring :parse-native-namestring
           :absolute-pathname-p :relative-pathname-p :file-pathname-p
           :directory-pathname-p :ensure-directory-pathname :pathname-directory-pathname
           :merge-pathnames* :subpathname :file-exists-p :directory-exists-p
           :directory-files :subdirectories :collect-sub*directories :read-file-string :read-file-lines
           :run-program :launch-program :wait-process :process-alive-p :terminate-process
           :process-info :process-info-pid :process-info-input :process-info-output
           :process-info-error-output :close-streams :slurp-input-stream
           :subprocess-error :subprocess-error-code :subprocess-error-command
           :subprocess-error-process))

(in-package :uiop)

(defun symbol-call (package name &rest arguments)
  (let ((symbol (find-symbol (string name) package)))
    (unless (and symbol (fboundp symbol))
      (error "No function ~A in ~A" name package))
    (apply symbol arguments)))

(defun getenv (name) (elisp:getenv name))

(defun getcwd ()
  "Resolve against the current editor buffer's working directory."
  (pathname (elisp:file-name-as-directory elisp:default-directory)))

(defun native-namestring (path) (namestring (translate-logical-pathname path)))
(defun parse-native-namestring (text) (pathname text))

(defun absolute-pathname-p (path)
  (when (and path (eq (first (pathname-directory path)) :absolute)) (pathname path)))

(defun relative-pathname-p (path)
  (when (and path (not (absolute-pathname-p path))) (pathname path)))

(defun directory-pathname-p (path)
  (and path (null (pathname-name path)) (null (pathname-type path))))

(defun file-pathname-p (path)
  (when (and path (not (directory-pathname-p path))) (pathname path)))

(defun ensure-directory-pathname (path)
  (when path
    (when (wild-pathname-p path) (error "Expected a non-wild directory"))
    (if (directory-pathname-p path) (pathname path)
      (pathname (elisp:file-name-as-directory (namestring path))))))

(defun pathname-directory-pathname (path)
  (when path (pathname (directory-namestring path))))

(defun merge-pathnames* (path &optional (defaults *default-pathname-defaults*))
  (cond ((null path) (and defaults (pathname defaults)))
        ((or (null defaults) (absolute-pathname-p path)) (pathname path))
        ((absolute-pathname-p defaults) (merge-pathnames path defaults))
        (t
         (let ((file (make-pathname :name (or (pathname-name path) (pathname-name defaults))
                                    :type (or (pathname-type path) (pathname-type defaults)))))
           (pathname (elisp:concat (directory-namestring defaults)
                                   (directory-namestring path) (namestring file)))))))

(defun subpathname (base relative &key type)
  (when (absolute-pathname-p relative) (error "Expected a relative subpath"))
  (let ((path (merge-pathnames* relative (pathname-directory-pathname base))))
    (if type (make-pathname :defaults path :type type) path)))

(defun file-exists-p (path)
  (when path
    (let ((file (probe-file path)))
      (when (and file (elisp:file-regular-p (namestring file))) file))))

(defun directory-exists-p (path)
  (when path
    (let ((dir (probe-file path)))
      (when (and dir (elisp:file-directory-p (namestring dir)))
        (ensure-directory-pathname dir)))))

(defun directory-files (directory &optional (pattern "*.*"))
  (remove-if-not #'file-exists-p
                 (directory (subpathname (ensure-directory-pathname directory) pattern))))

(defun subdirectories (directory)
  (directory (subpathname (ensure-directory-pathname directory) "*/")))

(defun collect-sub*directories (directory collectp recursep collector)
  "Visit selected directories in preorder, avoiding cycles through links."
  (let ((seen (make-hash-table :test 'equal)))
    (labels ((visit (dir)
               (let ((key (elisp:file-truename (namestring dir))))
                 (when (and (not (gethash key seen)) (funcall collectp dir))
                   (setf (gethash key seen) t)
                   (funcall collector dir)
                   (dolist (child (subdirectories dir))
                     (when (funcall recursep child) (visit child)))))))
      (visit directory)))
  nil)

(defun read-file-string (file &key (external-format :default))
  (with-open-file (in file :external-format external-format)
    (with-output-to-string (out)
      (let ((chunk (make-string 4096)))
        (loop for count = (read-sequence chunk in)
              while (plusp count) do (write-string chunk out :end count))))))

(defun read-file-lines (file &key (external-format :default))
  (with-open-file (in file :external-format external-format)
    (loop for line = (read-line in nil nil) while line collect line)))

;; Keep the editor process itself alive through its CL streams. Filters run
;; in the editor event loop and never wait for a reader or the other pipe.
(defclass process-info ()
  ((child :initarg :child :reader child)
   (stderr :initarg :stderr :reader stderr)
   (input :initarg :input :reader process-info-input)
   (output :initarg :output :reader process-info-output)
   (errors :initarg :errors :reader process-info-error-output)
   (owned :initarg :owned :accessor owned-files)
   (code :initform nil :accessor exit-code)
   (signal :initform nil :accessor exit-signal)))

(define-condition subprocess-error (error)
  ((code :initarg :code :reader subprocess-error-code)
   (command :initarg :command :reader subprocess-error-command)
   (process :initarg :process :reader subprocess-error-process))
  (:report (lambda (c s)
             (format s "Command ~S exited with status ~D"
                     (subprocess-error-command c) (subprocess-error-code c)))))

(defun process-info-pid (info) (elisp:process-id (child info)))
(defun process-alive-p (info) (and (elisp:process-live-p (child info)) t))

(defun terminate-process (info &key urgent)
  (when (process-alive-p info)
    (if urgent (elisp:kill-process (child info)) (elisp:signal-process (process-info-pid info) 15))))

(defun close-streams (info)
  (dolist (s (list (process-info-input info) (process-info-output info)
                   (process-info-error-output info)))
    (when s (close s :abort (and (eq s (process-info-input info))
                                 (not (process-alive-p info)))))))

(defun wait-process (info)
  (unless (exit-code info)
    (let ((proc (child info)) (err (stderr info)))
      (loop while (or (elisp:process-live-p proc) (and err (elisp:process-live-p err)))
            do (elisp:accept-process-output nil 0.05))
      (let ((code (elisp:process-exit-status proc)))
        (if (eq (elisp:process-status proc) 'elisp:signal)
            (setf (exit-signal info) code (exit-code info) (+ 128 code))
          (setf (exit-code info) code)))
      (loop while (owned-files info) do (close (pop (owned-files info))))))
  (if (exit-signal info) (values (exit-code info) (exit-signal info)) (exit-code info)))

(defun command-arguments (command shell)
  ;; A list always passes its elements literally. Even a forced shell
  ;; receives them as positional arguments, never interpolated text.
  (cond ((stringp command)
         (if shell (list elisp:shell-file-name "-c" command) (list command)))
        ((and (consp command) (every #'stringp command))
         (if shell (list* elisp:shell-file-name "-c" "exec \"$@\"" "sxcl" command)
           command))
        (t (error "Expected a command string or argument list, got ~S" command))))

(defun drain-stream (stream)
  (with-output-to-string (s)
    (let ((chunk (make-string 4096)))
      (loop for n = (read-sequence chunk stream)
            while (plusp n) do (write-string chunk s :end n)))))

(defun program-input (input missing)
  (cond ((or (null input) (eq input :stream)) nil)
        ((or (stringp input) (pathnamep input))
         (with-open-file (s input :if-does-not-exist missing)
           (when s (drain-stream s))))
        ((eq input t) (drain-stream *standard-input*))
        ((streamp input) (drain-stream input))
        ((functionp input) (with-output-to-string (s) (funcall input s)))
        ((and (consp input) (stringp (car input)))
         (with-output-to-string (s)
           (write-string (car input) s)
           (when (getf (cdr input) :terpri) (terpri s))))
        (t (error "Unsupported subprocess input ~S" input))))

(defun pipe-filter (target queue)
  (cond ((eq target :stream)
         (lambda (proc text)
           (declare (ignore proc))
           (push text (car queue))))
        (target (lambda (proc text) (declare (ignore proc)) (write-string text target)))
        (t #'elisp:ignore)))

(defun reader-pipe (proc target queue)
  (when (eq target :stream)
    (make-instance 'elisp:sxcl-editor-input :direction :input :text "" :start 0 :end 0
      :refill (lambda (nowait)
                (when nowait (elisp:accept-process-output nil 0))
                (loop while (and (not nowait) (not (car queue)) (elisp:process-live-p proc))
                      do (elisp:accept-process-output nil 0.05))
                (cond ((car queue)
                       (let ((chunks (car queue)))
                         (setf (car queue) nil)
                         (elisp:mapconcat #'identity (nreverse chunks) "")))
                      ((elisp:process-live-p proc) t))))))

(defun launch-program (command &key input output error-output directory
                               (if-input-does-not-exist :error)
                               (if-output-exists :supersede) (if-error-output-exists :supersede)
                               (element-type 'character) (external-format :default)
                               (force-shell (stringp command)))
  (unless (and (eq element-type 'character) (member external-format '(:default :utf-8)))
    (error "Expected UTF-8 character pipes"))
  (let* ((args (command-arguments command force-shell))
         (data (program-input input if-input-does-not-exist))
         (coding (elisp:sxcl--file-coding))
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
                  (if directory (elisp:expand-file-name (native-namestring (ensure-directory-pathname directory)))
                    elisp:default-directory)))
            (declare (special elisp:default-directory))
            (unless (elisp:file-directory-p elisp:default-directory)
              (error "Invalid working directory ~A" elisp:default-directory))
            (unless (eq error-output :output)
              (setq err (elisp:make-pipe-process :name "sxcl stderr" :noquery t
                         :coding coding :filter (pipe-filter errors errq) :sentinel #'elisp:ignore)))
            (setq proc (elisp:make-process :name (first args) :command args
                         :connection-type 'elisp:pipe :coding coding :noquery t :stderr err
                         :filter (pipe-filter out outq) :sentinel #'elisp:ignore))
            (unless (eq input :stream)
              (when (and data (plusp (length data))) (elisp:process-send-string proc data))
              (when (elisp:process-live-p proc) (elisp:process-send-eof proc)))
            (setq info
                  (make-instance 'process-info :child proc :stderr err :owned files
                    :input (when (eq input :stream)
                             (make-instance 'elisp:sxcl-pipe-output :direction :output
                                            :process proc))
                    :output (reader-pipe proc out outq)
                    :errors (reader-pipe err errors errq))))
        (unless info
          (dolist (p (list proc err))
            (when (and p (elisp:process-live-p p)) (elisp:delete-process p)))
          (dolist (s files) (close s :abort t)))))))

(defun slurp-input-stream (processor stream &key stripped count (at 0))
  (cond ((consp processor) (apply #'slurp-input-stream (car processor) stream (cdr processor)))
        ((functionp processor) (funcall processor stream))
        ((member processor '(:string string))
         (let ((text (drain-stream stream)))
           (if stripped (string-right-trim '(#\Newline #\Return) text) text)))
        ((member processor '(:lines :line :forms :form))
         (let ((lines (member processor '(:lines :line)))
               (single (member processor '(:line :form))) (end (gensym)) (items nil) (i 0))
           (loop while (or single (null count) (< i count)) do
             (let ((item (if lines (read-line stream nil end) (read stream nil end))))
               (when (eq item end) (return-from slurp-input-stream (unless single (nreverse items))))
               (when (and single (= i at)) (return-from slurp-input-stream item))
               (push item items) (incf i)))
           (unless single (nreverse items))))
        ((streamp processor) (write-string (drain-stream stream) processor) nil)
        ((null processor) nil)
        (t (error "Unsupported output processor ~S" processor))))

(defun run-program (command &key input output error-output directory ignore-error-status
                            (if-input-does-not-exist :error)
                            (if-output-exists :supersede) (if-error-output-exists :supersede)
                            (element-type 'character) (external-format :default)
                            (force-shell (stringp command)))
  (when (eq input :stream) (error "Use LAUNCH-PROGRAM for live input"))
  (flet ((destination (spec)
           (cond ((or (null spec) (eq spec t) (eq spec :output) (stringp spec)
                      (pathnamep spec) (streamp spec)) spec)
                 ((or (member spec '(:line :lines :string string :form :forms))
                      (functionp spec) (consp spec)) :stream)
                 (t (error "Unsupported subprocess output ~S" spec)))))
    (let ((info (launch-program command :directory directory :input input
                                :output (destination output) :error-output (destination error-output)
                                :element-type element-type :external-format external-format
                                :if-output-exists if-output-exists
                                :if-error-output-exists if-error-output-exists
                                :if-input-does-not-exist if-input-does-not-exist
                                :force-shell force-shell)))
      (unwind-protect
          (let* ((code (wait-process info))
                 (out (process-info-output info)) (err (process-info-error-output info)))
            (unless (or ignore-error-status (zerop code))
              (cerror "Use the output anyway" 'subprocess-error
                      :command command :process info :code code))
            (values (when out (slurp-input-stream output out))
                    (when err (slurp-input-stream error-output err)) code))
        (when (process-alive-p info) (terminate-process info :urgent t))
        (dolist (s (owned-files info)) (close s :abort t))
        (close-streams info)))))
