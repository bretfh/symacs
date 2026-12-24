;;;; files.lisp --- buffered character and octet files
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defclass file-stream (stream)
  ((path :initarg :path :reader sxcl--stream-path)
   (target :initarg :target :reader sxcl--stream-target)
   (binary :initarg :binary :initform nil :reader sxcl--binary-element)))

(defun sxcl--binary-file-p (stream) (if (sxcl--binary-element stream) t nil))

(defun sxcl--file-unit (stream)
  (let ((type (sxcl--binary-element stream)))
    (if type (ash (second type) -3) 1)))

(defun sxcl--file-elements (path name binary)
  (let ((text (sxcl--file-input name binary)))
    (when (and binary (not (zerop (mod (length text) (ash (second binary) -3)))))
      (sxcl--file-fail path "Partial binary element at end of file"))
    text))

;; File streams share a cursor and a working copy. DIRECTION controls
;; access. A read on :IO can see a pending write before it is published.
(defclass sxcl-file-buffer (file-stream sxcl-text-input)
  ((cursor :initform nil :accessor sxcl--file-cursor)))
(defclass sxcl-file-input (sxcl-file-buffer) ())
(defclass sxcl-file-output (sxcl-file-buffer sxcl-chunk-output)
  ((mode :initarg :mode :accessor sxcl--file-mode)
   (checkpoint :initform nil :accessor sxcl--file-checkpoint)
   (append-only :initform t :accessor sxcl--file-append-only)))

(define-condition file-error (error)
  ((path :initarg :pathname :reader file-error-pathname)
   (reason :initarg :reason :initform "File operation failed" :reader sxcl--file-reason))
  (:report (lambda (c s)
             (format s "~A: ~A" (sxcl--file-reason c) (namestring (file-error-pathname c))))))

(defun sxcl--file-target (merged)
  (let* ((p (if (pathname-host merged) (translate-logical-pathname merged) merged))
         (dir (directory-namestring p))
         (base (elisp:file-name-as-directory
                (elisp:expand-file-name (if (zerop (length dir)) "." dir)))))
    (sxcl--make-pathname-from-components
     nil nil (sxcl--unix-directory (pathname base))
     (pathname-name p) (pathname-type p) (pathname-version p))))

(defun sxcl--physical-path (path &optional (defaults *default-pathname-defaults*))
  (sxcl--file-target (merge-pathnames path defaults)))

(defun sxcl--file-fail (path reason)
  (error 'file-error :pathname path :reason reason))

(defun sxcl--single-file (path)
  ;; Reject patterns before translating a logical host or consulting the
  ;; filesystem. The condition identifies the caller's original pathname.
  (let ((p (merge-pathnames path)))
    (when (wild-pathname-p p)
      (sxcl--file-fail (pathname path) "Expected a single file"))
    (sxcl--file-target p)))

(defun probe-file (path)
  (let* ((full (sxcl--single-file path)) (file (namestring full)))
    (when (elisp:file-exists-p file)
      (pathname (elisp:file-truename file)))))

(defun truename (path)
  (or (probe-file path) (sxcl--file-fail (pathname path) "No such file")))

;; Follow Miser's src/pathnames/files.lisp for return values and errors.
;; Use the editor's filesystem operations so both languages see the same files.
(defun ensure-directories-exist (pathspec &key verbose)
  (let* ((path (sxcl--physical-path pathspec)) (dir (directory-namestring path)))
    (when (wild-pathname-p path :directory)
      (sxcl--file-fail path "Cannot create a wildcard directory"))
    (if (elisp:file-directory-p dir) (values pathspec nil)
      (handler-case
          (progn
            (elisp:make-directory dir t)
            (when verbose (format t "~&Created directory ~A~%" dir))
            (values pathspec t))
        (elisp:file-error (e) (sxcl--file-fail path (princ-to-string e)))))))

(defun rename-file (filespec new-name)
  (let* ((from (merge-pathnames filespec))
         (to (merge-pathnames new-name from))
         (source (sxcl--single-file from))
         (old (truename source))
         (new (sxcl--single-file to)))
    (handler-case
        (progn
          (elisp:rename-file (namestring source) (namestring new))
          (values to old (truename new)))
      (elisp:file-error (e) (sxcl--file-fail new (princ-to-string e))))))

(defun sxcl--universal-time (time)
  ;; Editor timestamps are a high word, a low 16-bit word and microseconds.
  (+ 2208988800 (ash (first time) 16) (second time)))

(defun get-universal-time ()
  (sxcl--universal-time (elisp:current-time)))

(defun sxcl--year-start (year)
  ;; Days since Monday, 1 January 1900. Count completed leap years.
  (let ((n (1- year)))
    (+ (* 365 (- year 1900)) (floor n 4) (- (floor n 100)) (floor n 400) -460)))

(defun sxcl--month-days (month year)
  (if (and (= month 2) (zerop (mod year 4))
           (or (not (zerop (mod year 100))) (zerop (mod year 400))))
      29
    (aref #(0 31 28 31 30 31 30 31 31 30 31 30 31) month)))

(defun sxcl--zone-seconds (zone)
  (unless (and (rationalp zone) (<= -24 zone 24) (integerp (* zone 3600)))
    (error "Expected a time zone in whole seconds, got %S" zone))
  (* zone 3600))

(defun encode-universal-time (second minute hour date month year &optional zone)
  (check-type second (integer 0 59))
  (check-type minute (integer 0 59))
  (check-type hour (integer 0 23))
  (check-type month (integer 1 12))
  (check-type year (or (integer 0 99) (integer 1900)))
  (when (< year 100)
    (let ((start (- (nth 5 (elisp:decode-time)) 50)))
      (setq year (+ start (mod (- year start) 100)))))
  (unless (and (integerp date) (<= 1 date (sxcl--month-days month year)))
    (error "Invalid day %S for month %S of %S" date month year))
  (if (null zone)
      (sxcl--universal-time (elisp:encode-time second minute hour date month year))
    (let ((days (+ (sxcl--year-start year) (1- date))))
      (do ((m 1 (1+ m))) ((= m month))
        (incf days (sxcl--month-days m year)))
      (+ (* days 86400) (* hour 3600) (* minute 60) second (sxcl--zone-seconds zone)))))

(defun decode-universal-time (time &optional zone)
  (check-type time (integer 0))
  (if (null zone)
      (multiple-value-bind (high low) (floor (- time 2208988800) 65536)
        (destructuring-bind (s m h d month year weekday dst east)
            (elisp:decode-time (list high low))
          (values s m h d month year (mod (1- weekday) 7) dst
                  (- (if dst 1 0) (/ east 3600)))))
    ;; A Gregorian 400-year cycle contains 146097 days. Correct the
    ;; average-year estimate at either end before walking the months.
    (multiple-value-bind (days seconds) (floor (- time (sxcl--zone-seconds zone)) 86400)
      (let ((year (+ 1900 (floor (* days 400) 146097))) (month 1) (day nil))
        (while (< days (sxcl--year-start year)) (decf year))
        (while (>= days (sxcl--year-start (1+ year))) (incf year))
        (setq day (- days (sxcl--year-start year)))
        (while (>= day (sxcl--month-days month year))
          (decf day (sxcl--month-days month year))
          (incf month))
        (values (mod seconds 60) (mod (floor seconds 60) 60) (floor seconds 3600)
                (1+ day) month year (mod days 7) nil zone)))))

(defun get-decoded-time ()
  (decode-universal-time (get-universal-time)))

(defun file-write-date (path)
  (let ((info (elisp:file-attributes (namestring (sxcl--single-file path)))))
    (when info (sxcl--universal-time (nth 5 info)))))

(defun directory (pathspec &key)
  "Match local Unix paths. A ** component visits zero or more directories."
  (let* ((pattern (sxcl--physical-path pathspec)) (dir (directory-namestring pattern))
         (name (pathname-name pattern)) (type (pathname-type pattern))
         (seen (make-hash-table :test 'equal)) (matched (make-hash-table :test 'equal))
         (result nil))
    (labels ((emit (file)
               (when (elisp:file-exists-p file)
                 (let* ((real (elisp:file-truename file))
                        (path (if (elisp:file-directory-p real)
                                  (elisp:file-name-as-directory real) real)))
                   (unless (gethash path matched)
                     (puthash path t matched)
                     (push (pathname path) result)))))
             (children (base)
               (remove-if (lambda (part) (member part '("." "..") :test #'string=))
                          (elisp:directory-files base)))
             (leaves (base)
               (cond ((null name) (emit base))
                     ((not (or (sxcl--wild-component-p name) (sxcl--wild-component-p type)))
                      (emit (concat base (file-namestring pattern))))
                     (t (dolist (item (children base))
                          (when (and (sxcl--component-match-p name (pathname-name item))
                                     (sxcl--component-match-p type (pathname-type item)))
                            (emit (concat base item)))))))
             (walk (base parts)
               ;; Visit the same directory at most once per pattern suffix,
               ;; even when a symbolic link leads back to an ancestor.
               (when (elisp:file-directory-p base)
                 (let ((key (cons (elisp:file-truename base) parts)) (part (car parts)))
                   (unless (gethash key seen)
                     (puthash key t seen)
                     (cond ((null parts) (leaves base))
                           ((sxcl--wild-component-p part)
                            (when (eq part :wild-inferiors) (walk base (cdr parts)))
                            (dolist (item (children base))
                              (when (or (eq part :wild-inferiors) (sxcl--component-match-p part item))
                                (walk (concat base item "/")
                                      (if (eq part :wild-inferiors) parts (cdr parts))))))
                           (t (walk (concat base part "/") (cdr parts)))))))))
      (handler-case
          (if (wild-pathname-p pattern :directory)
              (walk "/" (cdr (pathname-directory pattern)))
            (when (elisp:file-directory-p dir) (leaves dir)))
        (elisp:file-error (e) (sxcl--file-fail pattern (princ-to-string e))))
      (nreverse result))))

(defun delete-file (filespec)
  (let ((path (sxcl--single-file filespec)))
    (handler-case (progn (elisp:delete-file (namestring path)) t)
      (elisp:file-error (e) (sxcl--file-fail path (princ-to-string e))))))

;; The storage unit of a binary file is a whole number of octets.
;; Upgrade bounded integer types outward so every value round-trips.
(defun sxcl--file-binary-type (type)
  (let ((signed nil) (bits nil))
    (cond ((eq type 'bit) (setq bits 1))
          ((memq type '(signed-byte unsigned-byte))
           (setq signed (eq type 'signed-byte) bits 8))
          ((and (consp type) (memq (car type) '(signed-byte unsigned-byte))
                (consp (cdr type)) (null (cddr type)))
           (setq signed (eq (car type) 'signed-byte) bits (cadr type))
           (when (eq bits '*) (setq bits 8)))
          ((and (consp type) (eq (car type) 'or) (cdr type))
           ;; A mixed union needs a sign bit beyond the unsigned range.
           (let ((positive 0) (negative 0))
             (dolist (part (cdr type))
               (let ((unit (sxcl--file-binary-type part)))
                 (unless unit (return-from sxcl--file-binary-type nil))
                 (if (eq (first unit) 'signed-byte)
                     (setq negative (max negative (second unit)))
                   (setq positive (max positive (second unit))))))
             (setq signed (plusp negative)
                   bits (if signed (max negative (1+ positive)) positive))))
          ((and (consp type) (eq (car type) 'integer) (= (length type) 3))
           (let ((lo (second type)) (hi (third type)))
             (when (and (consp lo) (null (cdr lo)) (integerp (car lo))) (setq lo (1+ (car lo))))
             (when (and (consp hi) (null (cdr hi)) (integerp (car hi))) (setq hi (1- (car hi))))
             (when (and (integerp lo) (integerp hi) (<= lo hi))
               (setq signed (minusp lo)
                     bits (if signed (1+ (max (integer-length lo) (integer-length hi)))
                            (max 1 (integer-length hi))))))))
    (when (and (integerp bits) (plusp bits))
      (list (if signed 'signed-byte 'unsigned-byte) (* 8 (ceiling bits 8))))))

(defun open (filespec &key (direction :input) (element-type 'character)
                       (if-exists (if (and (memq direction '(:output :io))
                                           (eq (pathname-version filespec) :newest))
                                      :new-version :error))
                       (if-does-not-exist
                         (cond ((eq direction :probe) nil)
                               ((or (eq direction :input) (memq if-exists '(:append :overwrite)))
                                :error)
                               (t :create)))
                       (external-format :default))
  (let* ((requested (pathname filespec))
         (path (sxcl--single-file requested))
         (logical (and (pathname-host requested) requested))
         (name (namestring path))
         (binary (sxcl--file-binary-type element-type))
         (exists (elisp:file-exists-p name)))
    (unless (and (memq direction '(:input :output :io :probe))
                 (or binary (memq element-type '(character base-char standard-char :default)))
                 (memq external-format '(:default :utf-8))
                 (memq if-does-not-exist '(nil :error :create)))
      (sxcl--file-fail path "Unsupported file options or element type"))
    (when (and exists (not (elisp:file-regular-p name)))
      (sxcl--file-fail path "Expected a regular file"))
    (when (memq direction '(:output :io))
      (unless (memq if-exists '(nil :error :supersede :new-version :rename :rename-and-delete :append :overwrite))
        (sxcl--file-fail path "Unsupported existing file policy"))
      (when exists
        (unless if-exists (return-from open nil))
        (when (eq if-exists :error) (sxcl--file-fail path "File exists"))))
    (unless exists
      (case if-does-not-exist
        ((nil) (return-from open nil))
        (:error (sxcl--file-fail path "No such file"))))
    (handler-case
        (cond
         ((memq direction '(:output :io))
          (unless (elisp:file-writable-p name)
            (sxcl--file-fail path "Cannot write file"))
          (let* ((mode (if exists if-exists :create))
                 (text (if (memq mode '(:append :overwrite)) (sxcl--file-elements path name binary) ""))
                 (target (if exists (truename path) path))
                 (out (make-instance 'sxcl-file-output :path (or logical target) :target target
                                     :direction direction :mode mode :binary binary
                                     :text text :start 0 :end (length text))))
            (when (eq mode :append) (file-position out :end))
            out))
         (t
          (unless exists (sxcl--file-output name "" :create))
          (if (eq direction :probe)
              (let ((s (make-instance 'file-stream :path (or logical path) :target path :direction :probe :binary binary)))
                (close s) s)
            (let ((text (sxcl--file-elements path name binary)))
              (make-instance 'sxcl-file-input :path (or logical path) :target path :direction :input :binary binary
                             :text text :start 0 :end (length text))))))
      (elisp:file-error (e) (sxcl--file-fail path (princ-to-string e))))))

(defmacro with-open-file ((name path &rest options) &body body)
  (list* 'with-open-stream (list name (list* 'open path options)) body))

(defun sxcl--load-stream (stream verbose print)
  ;; READ resolves names in the current package. Evaluate each form before
  ;; reading the next, leaving the caller's stream open at its new position.
  (let* ((*package* *package*) (*readtable* *readtable*)
         (*load-pathname* (when (typep stream 'file-stream) (pathname stream)))
         (*load-truename* (when *load-pathname* (probe-file *load-pathname*)))
         (eof (gensym)))
    ;; On a cold start this module precedes the readtable definition.
    (declare (special *package* *readtable*))
    (when verbose (format t "~&; Loading ~A~%" stream))
    (loop for form = (read stream nil eof)
          until (eq form eof)
          do (let ((results (sxcl--top-level form nil :eval)))
               (when (and print results) (sxcl--report-form (car results)))))
    t))

(defvar *sxcl-transcript* nil)

;; Adapted from Miser src/kernel/tools.lisp. Include *TERMINAL-IO* so
;; stream designator T and the default prompt streams follow DRIBBLE.
(defun dribble (&optional pathname)
  "Append terminal and standard input and output to PATHNAME. Stop with no arguments."
  (when *sxcl-transcript*
    (destructuring-bind (file input output terminal) *sxcl-transcript*
      ;; Restore the session even when flushing a failed file signals.
      (setq *sxcl-transcript* nil *standard-input* input
            *standard-output* output *terminal-io* terminal)
      (close file)))
  (when pathname
    (let* ((input (sxcl--input *standard-input*))
           (output (sxcl--output *standard-output*))
           (terminal-in (sxcl--input *terminal-io*))
           (terminal-out (sxcl--output *terminal-io*))
           (file (open pathname :direction :output :if-exists :append
                                :if-does-not-exist :create))
           (echo (make-echo-stream input file))
           (broadcast (make-broadcast-stream output file))
           (terminal (make-two-way-stream
                      (if (eq input terminal-in) echo (make-echo-stream terminal-in file))
                      (if (eq output terminal-out) broadcast
                        (make-broadcast-stream terminal-out file)))))
      (setq *sxcl-transcript* (list file *standard-input* *standard-output* *terminal-io*)
            *standard-input* echo *standard-output* broadcast *terminal-io* terminal)))
  (values))

(defun sxcl--pending-count (stream)
  (let ((n 0))
    (dolist (chunk (sxcl--output-chunks stream) n) (incf n (length chunk)))))

(defun sxcl--file-snapshot (out)
  ;; Sequential output need not keep every flushed byte in the heap.
  ;; A later seek can turn it into random access.
  (or (sxcl--input-text out)
      (let ((path (sxcl--stream-target out)))
        (handler-case
            (let ((text (sxcl--file-input (namestring path) (sxcl--binary-file-p out))))
              (unless (= (length text) (sxcl--input-end out))
                (sxcl--file-fail path "File size changed since flush"))
              (setf (slot-value out 'text) text))
          (elisp:file-error (e) (sxcl--file-fail path (princ-to-string e)))))))

(defun sxcl--stage-file (out)
  ;; Make pending chunks visible to this stream only. CLEAR-OUTPUT can
  ;; still restore the last committed version after any number of seeks.
  (let ((chunks (sxcl--output-chunks out)))
    (when chunks
      (let* ((base (sxcl--file-snapshot out))
             (at (sxcl--input-position out))
             (text (mapconcat #'identity (reverse chunks) ""))
             (stop (+ at (length text)))
             (next (concat (substring base 0 at) text
                           (if (< stop (length base)) (substring base stop) ""))))
        (unless (sxcl--file-checkpoint out)
          (setf (sxcl--file-checkpoint out) (cons base at)))
        (when (< at (length base)) (setf (sxcl--file-append-only out) nil))
        (setf (slot-value out 'text) next (slot-value out 'end) (length next)
              (sxcl--input-position out) stop (sxcl--input-previous out) nil
              (sxcl--file-cursor out) nil (sxcl--output-chunks out) nil)))))

(defun sxcl--seek-column (out pos)
  (unless (sxcl--binary-file-p out)
    (setf (sxcl--stream-column out)
          (if (zerop pos) 0
            (sxcl--advance-column 0 (substring (sxcl--file-snapshot out) 0 pos))))))

(defun file-position (stream &optional (where nil supplied))
  (setq stream (sxcl--resolve-stream stream))
  (unless (and (streamp stream) (open-stream-p stream))
    (error 'stream-error :stream stream))
  (cond
   ((typep stream 'broadcast-stream)
    (let ((last (car (last (broadcast-stream-streams stream)))))
      (if last (if supplied (file-position last where) (file-position last)) 0)))
   ((sxcl--live-input-p stream) nil)
   ((typep stream 'sxcl-string-target)
    (unless supplied (length (sxcl--output-string stream))))
   ((typep stream 'sxcl-string-input)
    ;; The stream origin can be inside the string. WITH-INPUT-FROM-STRING's
    ;; :index still refers to the absolute position in that string.
    (let* ((base (sxcl--input-start stream)) (limit (- (sxcl--input-end stream) base)))
      (if (not supplied) (- (sxcl--input-position stream) base)
        (let ((offset (case where (:start 0) (:end limit) (otherwise where))))
          (sxcl--check-index offset (1+ limit))
          (setf (sxcl--input-position stream) (+ base offset) (sxcl--input-previous stream) nil)
          t))))
   ((typep stream 'sxcl-text-input)
    (let* ((unit (if (typep stream 'file-stream) (sxcl--file-unit stream) 1))
           (output (typep stream 'sxcl-file-output))
           (at (+ (sxcl--input-position stream) (if output (sxcl--pending-count stream) 0))))
      (if (not supplied) (if (= unit 1) at (values (truncate at unit)))
        (let* ((start (sxcl--input-start stream)) (end (max at (sxcl--input-end stream)))
               (pos (case where (:start start) (:end end) (otherwise (and (integerp where) (* unit where))))))
          (when (and (integerp pos) (<= start pos) (<= pos end))
            (when output
              (sxcl--stage-file stream)
              (sxcl--seek-column stream pos))
            (setf (sxcl--input-position stream) pos (sxcl--input-previous stream) nil)
            t)))))
   ((typep stream 'sxcl-string-output)
    (unless supplied (sxcl--pending-count stream)))))

(defun file-string-length (stream string)
  (setq stream (sxcl--resolve-stream stream))
  (if (typep stream 'broadcast-stream)
      (let ((last (car (last (broadcast-stream-streams stream)))))
        (if last (file-string-length last string) 1))
    (progn
      (check-type stream file-stream)
      (unless (sxcl--binary-file-p stream) (if (characterp string) 1 (length string))))))

(defun file-length (stream)
  (setq stream (sxcl--resolve-stream stream))
  (when (typep stream 'broadcast-stream)
    (let ((last (car (last (broadcast-stream-streams stream)))))
      (return-from file-length (if last (file-length last) 0))))
  (check-type stream file-stream)
  (unless (open-stream-p stream) (error 'stream-error :stream stream))
  (let ((size (truncate (sxcl--input-end stream) (sxcl--file-unit stream))))
    (if (typep stream 'sxcl-file-output) (max size (file-position stream)) size)))

(defun sxcl--publish-file (out)
  (let* ((path (sxcl--stream-target out)) (mode (sxcl--file-mode out))
         (chunks (sxcl--output-chunks out))
         (sequential (and (eq mode :append) (not (input-stream-p out))
                          (not (sxcl--file-checkpoint out))
                          (= (sxcl--input-position out) (sxcl--input-end out)))))
    ;; An untouched replacement still needs to publish the empty file.
    (when (or chunks (sxcl--file-checkpoint out) (not (memq mode '(:append :overwrite))))
      (unless sequential (sxcl--stage-file out))
      (let* ((checkpoint (sxcl--file-checkpoint out))
             (appendp (and (eq mode :append) (sxcl--file-append-only out)))
             (data (cond (sequential (mapconcat #'identity (reverse chunks) ""))
                         (appendp (substring (sxcl--input-text out) (length (car checkpoint))))
                         (t (sxcl--input-text out)))))
        (handler-case
            (sxcl--file-output (namestring path) data
                               (if (and (eq mode :append) (not appendp)) :overwrite mode)
                               (sxcl--binary-file-p out))
          (elisp:file-error (e) (sxcl--file-fail path (princ-to-string e))))
        (when sequential
          (incf (sxcl--input-position out) (length data))
          (setf (slot-value out 'end) (sxcl--input-position out)))
        (unless (input-stream-p out) (setf (slot-value out 'text) nil))
        (setf (sxcl--file-checkpoint out) nil (sxcl--output-chunks out) nil
              (sxcl--file-append-only out) t (sxcl--file-mode out) :append)))))

(defun finish-output (&optional stream)
  (let ((out (sxcl--output stream)))
    (when (typep out 'broadcast-stream)
      (dolist (target (broadcast-stream-streams out)) (finish-output target)))
    (when (typep out 'sxcl-pipe-output) (sxcl--flush-pipe out))
    (when (typep out 'sxcl-file-output) (sxcl--publish-file out)))
  nil)

(defun force-output (&optional stream) (finish-output stream))

(defun clear-output (&optional stream)
  (let ((out (sxcl--output stream)))
    (when (typep out 'broadcast-stream)
      (dolist (target (broadcast-stream-streams out)) (clear-output target)))
    (when (typep out 'sxcl-chunk-output)
      (setf (sxcl--output-chunks out) nil (sxcl--stream-column out) 0))
    (when (typep out 'sxcl-file-output)
      (let ((checkpoint (sxcl--file-checkpoint out)))
        (when checkpoint
          (setf (slot-value out 'text) (car checkpoint)
                (slot-value out 'end) (length (car checkpoint))
                (sxcl--input-position out) (cdr checkpoint)
                (sxcl--input-previous out) nil (sxcl--file-cursor out) nil
                (sxcl--file-checkpoint out) nil (sxcl--file-append-only out) t))
        (sxcl--seek-column out (sxcl--input-position out)))))
  nil)

;; Keep the module registry independent of Elisp's feature symbols.
(defvar *modules* nil)
(defvar sxcl--requiring nil)
(defvar *module-provider-functions* '(sxcl--provide-asdf))

(defun sxcl--provide-asdf (module)
  (when (member (string module) '("asdf" "uiop") :test #'string-equal)
    (let* ((root (elisp:file-name-directory (elisp:sxcl-library-generation)))
           (file (elisp:expand-file-name "asdf.sxclc" root)))
      (unless (elisp:file-readable-p file)
        (error "Missing ASDF bytecode at ~A" file))
      (sxcl-load-compiled-file file)
      t)))

(defun provide (module)
  (let ((name (string module)))
    (pushnew name *modules* :test #'string=)
    name))

(defun require (module &optional paths)
  (let ((name (string module)) (before *modules*))
    (unless (member name before :test #'string=)
      (when (member name sxcl--requiring :test #'string=)
        (error "Recursive REQUIRE for %S" name))
      (let ((sxcl--requiring (cons name sxcl--requiring)))
        (cond
          (paths (dolist (file (if (listp paths) paths (list paths))) (load file)))
          ((some (lambda (provider) (funcall provider module)) *module-provider-functions*))
          (t (let ((file (find-if #'elisp:file-exists-p
                           (list name (concat (downcase name) ".lisp") (concat (downcase name) ".sxcl")))))
               (unless file (error "Cannot locate module %S" name))
               (load file))))))
    (set-difference *modules* before :test #'string=)))

(defun lisp-implementation-type () "SXCL")
(defun lisp-implementation-version () elisp:emacs-version)
(defun machine-instance () (elisp:system-name))
(defun machine-type ()
  (let ((config elisp:system-configuration))
    (subseq config 0 (position #\- config))))
(defun software-type () (elisp:symbol-name elisp:system-type))

;; No installation-specific site or processor model is configured.
(defun short-site-name () nil)
(defun long-site-name () nil)
(defun machine-version () nil)
(defun software-version ()
  (handler-case
      (with-open-file (s "/proc/sys/kernel/osrelease" :if-does-not-exist nil)
        (and s (read-line s nil)))
    (file-error () nil)))

(defconstant internal-time-units-per-second 1000000)

(defun get-internal-real-time ()
  (values (floor (* internal-time-units-per-second (third (elisp:current-process-time))))))

(defun get-internal-run-time ()
  (let ((times (elisp:current-process-time)))
    (values (floor (* internal-time-units-per-second (+ (first times) (second times)))))))

(defun sleep (seconds)
  (check-type seconds (real 0 *))
  (elisp:sleep-for (float seconds))
  nil)

(defun sxcl--report-time (before after wall cpu)
  (format *trace-output* "~&~D us elapsed, ~D us CPU" wall cpu)
  (when (and before after)
    (format *trace-output* ", ~D bytes allocated, ~D collections"
            (logand most-positive-fixnum (- (car after) (car before)))
            (- (cdr after) (cdr before))))
  (terpri *trace-output*))

(defmacro time (expression)
  (let ((wall (gensym)) (cpu (gensym)) (start (gensym)))
    `(let ((,wall (get-internal-real-time)) (,cpu (get-internal-run-time))
           (,start (elisp:sxcl--allocation-counts)))
       (multiple-value-prog1 ,expression
         (sxcl--report-time ,start (elisp:sxcl--allocation-counts)
                            (- (get-internal-real-time) ,wall)
                            (- (get-internal-run-time) ,cpu))))))

(defun room (&optional (detail :default))
  "Collect and report storage on the shared Lisp heap. T lists each pool."
  (let* ((stats (sixth (elisp:garbage-collect)))
         (total 0) (pools nil))
    ;; The GC returns Elisp symbols. Pool sizes include spare capacity.
    (loop for (key bytes) on stats by #'cddr
          do (let* ((name (elisp:symbol-name key)) (end (- (length name) 8)))
               (when (and (plusp end) (string= name "-storage" :start1 end))
                 (incf total bytes)
                 (when (eq detail t) (push (cons (subseq name 0 end) bytes) pools)))))
    (if stats
        (format t "~&SXCL heap after GC, ~D bytes in reported pools~%" total)
      (format t "~&Heap pool statistics unavailable~%"))
    (when (and stats detail)
      (format t "~D closures, ~D instances, ~D compiled functions~%"
              (getf stats 'elisp:sxcl-closures-used 0)
              (getf stats 'elisp:sxcl-instances-used 0)
              (getf stats 'elisp:compiled-functions-used 0))
      (format t "~D conses, ~D symbols, ~D markers, ~D buffers~%"
              (getf stats 'elisp:conses-used 0) (getf stats 'elisp:symbols-used 0)
              (getf stats 'elisp:markers-used 0) (getf stats 'elisp:buffers-used 0)))
    (when (getf stats 'elisp:image-bytes)
      (format t "~D bytes in the saved image~%" (getf stats 'elisp:image-bytes))
      (when detail
        (format t "~D closures, ~D instances, ~D compiled functions in the image~%"
                (getf stats 'elisp:image-closures) (getf stats 'elisp:image-instances)
                (getf stats 'elisp:image-compiled-functions))))
    (when pools
      (format t "~%       Bytes  Pool~%")
      (dolist (pool (sort pools #'> :key #'cdr))
        (write-line (elisp:format "%12d  %s" (cdr pool) (car pool)))))
    (values)))

(defun file-author (path)
  (let ((attributes (elisp:file-attributes (namestring (sxcl--single-file path)))))
    (when attributes (elisp:user-login-name (third attributes)))))

(defun load-logical-pathname-translations (host)
  (unless (sxcl--logical-host-entry host)
    (let ((path (concat "SYS:SITE;" (string-upcase host) ".TRANSLATIONS")))
      (unless (and (sxcl--logical-host-entry "SYS") (probe-file (logical-pathname path)))
        (sxcl--file-fail (pathname path) "Missing logical pathname translations"))
      (with-open-file (stream path)
        (let ((*read-eval* nil))
          (setf (logical-pathname-translations host) (read stream))))
      t)))
