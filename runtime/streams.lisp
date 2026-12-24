;;;; streams.lisp --- Character and octet streams on the editor heap
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defclass stream ()
  ((open :initform t :accessor open-stream-p)
   (direction :initarg :direction :reader sxcl--stream-direction)
   (column :initform 0 :accessor sxcl--stream-column)))
(defmethod open-stream-p (object)
  (error 'type-error :datum object :expected-type 'stream))

(defclass broadcast-stream (stream)
  ((outputs :initarg :outputs :reader broadcast-stream-streams)))

(defclass synonym-stream (stream)
  ((name :initarg :name :reader synonym-stream-symbol)))
(defclass concatenated-stream (stream)
  ((inputs :initarg :inputs :accessor sxcl--remaining-inputs)))
(defclass sxcl-paired-stream (stream)
  ((input :initarg :input :reader sxcl--paired-input)
   (output :initarg :output :reader sxcl--paired-output)))
(defclass two-way-stream (sxcl-paired-stream) ())
(defclass echo-stream (sxcl-paired-stream)
  ((repeat :initform nil :accessor sxcl--echo-repeat)))

(defun make-synonym-stream (symbol)
  (check-type symbol symbol)
  (make-instance 'synonym-stream :direction :dynamic :name symbol))

(defun sxcl--resolve-stream (stream)
  ;; Follow dynamic bindings at each operation, including after rebinding.
  (let ((seen nil))
    (while (typep stream 'synonym-stream)
      (when (or (not (open-stream-p stream)) (memq stream seen))
        (error 'stream-error :stream stream))
      (push stream seen)
      (setq stream (symbol-value (synonym-stream-symbol stream))))
    stream))

(defun sxcl--component (stream direction)
  (unless (and (streamp stream)
               (if (eq direction :input) (input-stream-p stream) (output-stream-p stream)))
    (error 'type-error :datum stream :expected-type
           (if (eq direction :input) '(and stream (satisfies input-stream-p))
             '(and stream (satisfies output-stream-p)))))
  stream)

(defun make-two-way-stream (input output)
  (make-instance 'two-way-stream :direction :io
                 :input (sxcl--component input :input) :output (sxcl--component output :output)))
(defun make-echo-stream (input output)
  (make-instance 'echo-stream :direction :io
                 :input (sxcl--component input :input) :output (sxcl--component output :output)))

(defun two-way-stream-input-stream (stream) (check-type stream two-way-stream) (sxcl--paired-input stream))
(defun two-way-stream-output-stream (stream) (check-type stream two-way-stream) (sxcl--paired-output stream))
(defun echo-stream-input-stream (stream) (check-type stream echo-stream) (sxcl--paired-input stream))
(defun echo-stream-output-stream (stream) (check-type stream echo-stream) (sxcl--paired-output stream))

(defun make-concatenated-stream (&rest inputs)
  (dolist (in inputs) (sxcl--component in :input))
  (make-instance 'concatenated-stream :direction :input :inputs inputs))

(defun concatenated-stream-streams (stream) (copy-list (sxcl--remaining-inputs stream)))

(defun make-broadcast-stream (&rest outputs)
  (dolist (out outputs) (sxcl--component out :output))
  (make-instance 'broadcast-stream :direction :output :outputs outputs))

(defclass string-stream (stream) ())
(defclass sxcl-chunk-output (stream)
  ((chunks :initform nil :accessor sxcl--output-chunks)))
(defclass sxcl-string-output (sxcl-chunk-output string-stream)
  ((element :initarg :element :reader sxcl--string-element)))
(defclass sxcl-string-target (string-stream)
  ((string :initarg :string :reader sxcl--output-string)))
(defclass sxcl-text-input (stream)
  ((text :initarg :text :reader sxcl--input-text)
   (start :initarg :start :reader sxcl--input-start)
   (position :initarg :start :accessor sxcl--input-position)
   (end :initarg :end :reader sxcl--input-end)
   (previous :initform nil :accessor sxcl--input-previous)))
(defclass sxcl-string-input (sxcl-text-input string-stream) ())
(defclass sxcl-editor-output (stream)
  ((destination :initarg :destination :reader sxcl--output-destination)))

(defvar *standard-output* (make-instance 'sxcl-editor-output :direction :output :destination nil))
(defvar *error-output* (make-instance 'sxcl-editor-output :direction :output
                                     :destination #'elisp:external-debugging-output))
(defclass sxcl-pipe-output (sxcl-chunk-output)
  ((process :initarg :process :reader sxcl--output-process)))

(defun sxcl--flush-pipe (stream)
  (let ((chunks (sxcl--output-chunks stream)))
    (when chunks
      (elisp:process-send-string (sxcl--output-process stream)
                                (mapconcat #'identity (reverse chunks) ""))
      (setf (sxcl--output-chunks stream) nil))))

(defclass sxcl-editor-input (sxcl-text-input)
  ((refill :initarg :refill :initform nil :reader sxcl--input-refill)
   (carry :initform "" :accessor sxcl--terminal-carry)
   (eof :initform nil :accessor sxcl--terminal-eof)))

(defvar sxcl--terminal-input
  (make-instance 'sxcl-editor-input :direction :input :text "" :start 0 :end 0))
(defvar *standard-input* sxcl--terminal-input)
(defvar *trace-output* *standard-output*)
(defvar *terminal-io*
  (make-instance 'two-way-stream :direction :io :input sxcl--terminal-input
                 :output *standard-output*))
(defvar *query-io* (make-synonym-stream '*terminal-io*))
(defvar *debug-io* (make-synonym-stream '*terminal-io*))

(defun streamp (object) (typep object 'stream))
(defun input-stream-p (stream)
  (check-type stream stream)
  (and (memq (sxcl--stream-direction (sxcl--resolve-stream stream)) '(:input :io)) t))
(defun output-stream-p (stream)
  (check-type stream stream)
  (and (memq (sxcl--stream-direction (sxcl--resolve-stream stream)) '(:output :io)) t))
(defun interactive-stream-p (stream)
  (check-type stream stream)
  (let ((in (sxcl--resolve-stream stream)))
    (and (not elisp:noninteractive)
         (or (typep in 'sxcl-editor-output) (eq in sxcl--terminal-input)
             (and (typep in 'sxcl-paired-stream)
                  (interactive-stream-p (sxcl--paired-input in)))))))

(defun stream-element-type (stream)
  (check-type stream stream)
  (setq stream (sxcl--resolve-stream stream))
  (cond ((typep stream 'sxcl-string-output) (sxcl--string-element stream))
        ((typep stream 'broadcast-stream)
         (let ((last (car (last (broadcast-stream-streams stream)))))
           (if last (stream-element-type last) t)))
        ((typep stream 'concatenated-stream)
         (let ((next (car (sxcl--remaining-inputs stream))))
           (if next (stream-element-type next) t)))
        ((typep stream 'sxcl-paired-stream) (stream-element-type (sxcl--paired-input stream)))
        ((typep stream 'file-stream) (or (sxcl--binary-element stream) 'character))
        (t 'character)))

(defun stream-external-format (stream)
  (check-type stream stream)
  (setq stream (sxcl--resolve-stream stream))
  (cond ((typep stream 'broadcast-stream)
         (let ((last (car (last (broadcast-stream-streams stream)))))
           (if last (stream-external-format last) :default)))
        ((and (typep stream 'file-stream) (not (sxcl--binary-file-p stream))) :utf-8)
        (t :default)))

(defun close (stream &key abort)
  (when (open-stream-p stream)
    (unwind-protect
        (when (or (typep stream 'sxcl-pipe-output)
                  (and (typep stream 'file-stream) (output-stream-p stream)))
          (unless abort (finish-output stream))
          (setf (sxcl--output-chunks stream) nil)
          (when (and (typep stream 'sxcl-pipe-output)
                     (elisp:process-live-p (sxcl--output-process stream)))
            (elisp:process-send-eof (sxcl--output-process stream))))
      (setf (open-stream-p stream) nil)))
  t)

(defun sxcl--require-stream (stream direction)
  (setq stream (sxcl--resolve-stream stream))
  (unless (and (streamp stream) (open-stream-p stream)
               (memq (sxcl--stream-direction stream) (list direction :io)))
    (error 'stream-error :stream stream))
  (cond ((and (eq direction :output) (typep stream 'sxcl-paired-stream))
         (sxcl--require-stream (sxcl--paired-output stream) direction))
        ((typep stream 'two-way-stream)
         (sxcl--require-stream (sxcl--paired-input stream) direction))
        (t stream)))

(defmacro with-open-stream ((name expression) &body body)
  (multiple-value-bind (declarations forms) (sxcl--split-declarations body)
    (let ((finished (gensym)))
      `(let ((,name ,expression) (,finished nil))
         ,@declarations
         (unwind-protect
             (multiple-value-prog1 (progn ,@forms) (setq ,finished t))
           (when ,name (close ,name :abort (not ,finished))))))))

(defun sxcl--character-element-type-p (type)
  (or (member type '(nil character base-char standard-char))
      (subtypep type 'character)))

(defun make-string-output-stream (&key (element-type 'character))
  (unless (sxcl--character-element-type-p element-type)
    (error 'type-error :datum element-type :expected-type '(satisfies sxcl--character-element-type-p)))
  (make-instance 'sxcl-string-output :direction :output :element element-type))

(defun get-output-stream-string (stream)
  (check-type stream sxcl-string-output)
  (let ((chunks (sxcl--output-chunks stream)))
    (setf (sxcl--output-chunks stream) nil (sxcl--stream-column stream) 0)
    (if (sxcl--string-element stream)
        (mapconcat #'identity (nreverse chunks) "")
      (make-string 0 :element-type nil))))

(defun sxcl--string-target (string)
  (let ((out (make-instance 'sxcl-string-target :direction :output :string string)))
    (setf (sxcl--stream-column out) (sxcl--advance-column 0 (sxcl--sequence-value string)))
    out))

(defmacro with-output-to-string ((name &optional string &key (element-type ''character)) &body body)
  (if string
      (let ((target (gensym)))
        `(let ((,target ,string))
           ,element-type
           (unless (and (stringp ,target) (array-has-fill-pointer-p ,target))
             (error "Expected a string with a fill pointer"))
           (with-open-stream (,name (sxcl--string-target ,target))
             ,@body)))
    `(with-open-stream (,name (make-string-output-stream :element-type ,element-type))
       ,@body
       (get-output-stream-string ,name))))

(defun sxcl--output (stream)
  (check-type stream (or stream (member nil t)))
  (sxcl--require-stream (if (eq stream t) *terminal-io* (or stream *standard-output*)) :output))

(defun write-string (string &optional stream &key (start 0) end)
  (check-type string string)
  (let* ((out (sxcl--output stream))
         (limit (sxcl--sequence-end string start end)))
    (when (and (typep out 'file-stream) (sxcl--binary-file-p out))
      (error 'stream-error :stream out))
    (when (< start limit)
      ;; SUBSTRING copies the characters. A caller can immediately reuse
      ;; or mutate the source without changing previously written output.
      (let ((piece (subseq string start limit)))
        (when (and (typep out 'sxcl-string-output)
                   (not (member (sxcl--string-element out) '(character base-char))))
          (dotimes (i (length piece))
            (unless (typep (char piece i) (sxcl--string-element out))
              (error 'type-error :datum (char piece i) :expected-type (sxcl--string-element out)))))
        (cond ((typep out 'broadcast-stream)
               (dolist (target (broadcast-stream-streams out)) (write-string piece target)))
              ((typep out 'sxcl-chunk-output) (push piece (sxcl--output-chunks out)))
              ((typep out 'sxcl-string-target)
               (let ((target (sxcl--output-string out)))
                 (dotimes (i (length piece)) (vector-push-extend (aref piece i) target))))
              (t (elisp:princ piece (sxcl--output-destination out))))
        (setf (sxcl--stream-column out)
              (sxcl--advance-column (sxcl--stream-column out) piece)))))
  string)

(defun write-char (character &optional stream)
  (write-string (char-to-string character) stream)
  character)

(defun terpri (&optional stream) (write-char #\Newline stream) nil)

(defun stream-column (&optional stream)
  (let ((out (sxcl--output stream)))
    ;; A caller can adjust the target's fill pointer between writes.
    (if (typep out 'sxcl-string-target)
        (sxcl--advance-column 0 (sxcl--sequence-value (sxcl--output-string out)))
      (sxcl--stream-column out))))

(defun fresh-line (&optional stream)
  (unless (zerop (stream-column stream)) (terpri stream) t))

(defun write-line (string &optional stream &key (start 0) end)
  (write-string string stream :start start :end end)
  (terpri stream)
  string)

(defun make-string-input-stream (string &optional (start 0) end)
  (check-type string string)
  (make-instance 'sxcl-string-input :direction :input :text (sxcl--sequence-value string) :start start
                 :end (sxcl--sequence-end string start end)))

(defmacro with-input-from-string ((name string &key (start 0) end index) &body body)
  (multiple-value-bind (declarations forms) (sxcl--split-declarations body)
    `(with-open-stream (,name (make-string-input-stream ,string ,start ,end))
       ,@declarations
       (multiple-value-prog1 (progn ,@forms)
         ,@(when index (list `(setf ,index (sxcl--input-position ,name))))))))

(defun sxcl--input (stream)
  (check-type stream (or stream (member nil t)))
  (let ((in (sxcl--require-stream (if (eq stream t) *terminal-io* (or stream *standard-input*))
                                  :input)))
    (when (and (eq (sxcl--stream-direction in) :io) (typep in 'file-stream))
      (sxcl--stage-file in))
    in))

(defun sxcl--end-of-input (stream errorp value)
  (if errorp (error 'end-of-file :stream stream) value))

;; File snapshots use one editor character per octet. Encode whole
;; elements little endian, independently of the host integer layout.
(defun sxcl--pack-element (chunk at value type width)
  (unless (typep value type) (error 'type-error :datum value :expected-type type))
  (if (= 1 width)
      (setf (aref chunk at) (elisp:int-to-char (if (minusp value) (+ 256 value) value)))
    (dotimes (i width)
      (setf (aref chunk (+ at i)) (elisp:int-to-char (mod value 256)))
      (setq value (ash value -8)))))

(defun sxcl--unpack-element (text at type width)
  (let* ((index (+ at width -1))
         (high (elisp:char-to-int (aref text index)))
         (value (if (and (eq (car type) 'signed-byte) (>= high 128)) (- high 256) high)))
    (while (> index at)
      (decf index)
      (setq value (+ (* value 256) (elisp:char-to-int (aref text index)))))
    value))

(defun write-byte (byte stream)
  (check-type stream stream)
  (let ((out (sxcl--output stream)))
    (cond ((typep out 'broadcast-stream)
           (dolist (target (broadcast-stream-streams out)) (write-byte byte target)))
          ((and (typep out 'file-stream) (sxcl--binary-file-p out))
           (let* ((width (sxcl--file-unit out)) (chunk (elisp:make-string width #\Space)))
             (sxcl--pack-element chunk 0 byte (sxcl--binary-element out) width)
             (push chunk (sxcl--output-chunks out))))
          (t (error 'stream-error :stream out))))
  byte)

(defun sxcl--terminal-chunk (in nowait)
  ;; Decode complete characters only. A pipe can split a character at
  ;; any byte. T means temporarily unavailable and NIL means EOF.
  (when (sxcl--terminal-eof in) (return-from sxcl--terminal-chunk nil))
  (unless elisp:noninteractive
    (return-from sxcl--terminal-chunk
      (if nowait t (concat (elisp:read-string "SXCL input: ") #E"\n"))))
  (loop
    (let ((chunk (elisp:sxcl--stdin-chunk nowait)))
      (when (eq chunk t) (return t))
      (unless chunk (setf (sxcl--terminal-eof in) t))
      (let* ((bytes (concat (sxcl--terminal-carry in) (or chunk "")))
             (end (if chunk (sxcl--utf8-prefix bytes) (length bytes))))
        (setf (sxcl--terminal-carry in) (substring bytes end))
        (when (plusp end)
          (return (elisp:decode-coding-string (substring bytes 0 end) (sxcl--file-coding))))
        (unless chunk (return nil))))))

(defun sxcl--live-input-p (in)
  (typep in 'sxcl-editor-input))

(defun sxcl--refill-input (in nowait)
  (let* ((refill (sxcl--input-refill in))
         (piece (if refill (funcall refill nowait) (sxcl--terminal-chunk in nowait))))
    (when (stringp piece)
      (if (eq in elisp:sxcl--reader-stream)
          (progn
            (sxcl--extend-reader piece)
            (setf (slot-value in 'text) (concat (sxcl--input-text in) piece)))
        (setf (slot-value in 'text) piece (sxcl--input-position in) 0))
      (setf (slot-value in 'end) (length (sxcl--input-text in))
            (sxcl--input-previous in) nil))
    piece))

(defun sxcl--take-unit (in peek binary &optional nowait)
  ;; NIL is never a character or an octet. Only advance a concatenation
  ;; after an attempt to read past the last element of a component.
  (cond
   ((typep in 'concatenated-stream)
    (loop
      (let ((inputs (sxcl--remaining-inputs in)))
        (unless inputs (return nil))
        (let ((item (sxcl--take-unit (sxcl--input (car inputs)) peek binary nowait)))
          (when item (return item)))
        (setf (sxcl--remaining-inputs in) (cdr inputs)))))
   ((typep in 'echo-stream)
    (let ((item (sxcl--take-unit (sxcl--input (sxcl--paired-input in)) peek binary nowait)))
      (when (and item (not (eq item t)) (not peek))
        (cond ((sxcl--echo-repeat in) (setf (sxcl--echo-repeat in) nil))
              (binary (write-byte item (sxcl--paired-output in)))
              (t (write-char item (sxcl--paired-output in)))))
      item))
   (t
    (unless (eq binary (and (typep in 'file-stream) (sxcl--binary-file-p in)))
      (error 'stream-error :stream in))
    (when (and (= (sxcl--input-position in) (sxcl--input-end in))
               (sxcl--live-input-p in)
               (eq (sxcl--refill-input in nowait) t))
      (return-from sxcl--take-unit t))
    (let ((at (sxcl--input-position in)))
      (when (< at (sxcl--input-end in))
        (let* ((width (if binary (sxcl--file-unit in) 1))
               (text (sxcl--input-text in))
               (unit (if binary (sxcl--unpack-element text at (sxcl--binary-element in) width)
                       (aref text at))))
          (unless peek
            (setf (sxcl--input-position in) (+ at width) (sxcl--input-previous in) unit))
          unit))))))

(defun listen (&optional stream)
  (let ((in (sxcl--input stream)))
    (let ((item (sxcl--take-unit in t (consp (stream-element-type in)) t)))
      (and item (not (eq item t))))))

(defun read-byte (stream &optional (errorp t) value)
  (check-type stream stream)
  (let ((in (sxcl--input stream)))
    (or (sxcl--take-unit in nil t) (sxcl--end-of-input in errorp value))))

(defun read-char (&optional stream (errorp t) value recursive)
  (declare (ignore recursive))
  (let ((in (sxcl--input stream)))
    (or (sxcl--take-unit in nil nil) (sxcl--end-of-input in errorp value))))

(defun read-char-no-hang (&optional stream (errorp t) value recursive)
  (declare (ignore recursive))
  (let* ((in (sxcl--input stream)) (item (sxcl--take-unit in nil nil t)))
    (cond ((eq item t) nil) (item item) (t (sxcl--end-of-input in errorp value)))))

(defun clear-input (&optional stream)
  (let ((in (sxcl--input stream)))
    (when (sxcl--live-input-p in)
      (setf (sxcl--input-position in) (sxcl--input-end in)
            (sxcl--input-previous in) nil)))
  nil)

(defun unread-char (character &optional stream)
  (let ((in (sxcl--input stream)))
    (cond ((typep in 'echo-stream)
           (unread-char character (sxcl--paired-input in))
           (setf (sxcl--echo-repeat in) t))
          ((typep in 'concatenated-stream)
           (unless (sxcl--remaining-inputs in) (error 'stream-error :stream in))
           (unread-char character (car (sxcl--remaining-inputs in))))
          (t
           (unless (and (characterp character) (eql character (sxcl--input-previous in)))
             (error 'stream-error :stream in))
           (decf (sxcl--input-position in))
           (setf (sxcl--input-previous in) nil))))
  nil)

(defun peek-char (&optional peek-type stream (errorp t) value recursive)
  (declare (ignore recursive))
  (let ((in (sxcl--input stream)))
    (loop
      (let ((ch (sxcl--take-unit in t nil)))
        (cond ((null ch) (return (sxcl--end-of-input in errorp value)))
              ((or (null peek-type)
                   (if (eq peek-type t) (not (sxcl--reader-space-p ch)) (char= peek-type ch)))
               (return ch))
              (t (sxcl--take-unit in nil nil)))))))

(defun sxcl--character-input (stream)
  (let ((in (sxcl--input stream)))
    (when (consp (stream-element-type in))
      (error 'stream-error :stream in))
    in))

(defun read-line (&optional stream (errorp t) value recursive)
  (declare (ignore recursive))
  (let ((in (sxcl--character-input stream)))
    (when (sxcl--live-input-p in)
      ;; A single line can span many pipe reads. Keep all consumed
      ;; fragments until a newline or actual EOF, then join them once.
      (let ((pieces nil))
        (loop
          (when (and (= (sxcl--input-position in) (sxcl--input-end in))
                     (not (sxcl--refill-input in nil)))
            (return-from read-line
              (values (if pieces (mapconcat #'identity (nreverse pieces) "")
                        (sxcl--end-of-input in errorp value)) t)))
          (multiple-value-bind (line partial) (sxcl--read-text-line in errorp value)
            (unless partial
              (return-from read-line
                (values (if pieces (mapconcat #'identity (nreverse (cons line pieces)) "")
                          line) nil)))
            (push line pieces)))))
    (unless (typep in 'sxcl-text-input)
      (let ((chars nil))
        (loop
          (let ((ch (sxcl--take-unit in nil nil)))
            (when (or (null ch) (char= ch #\Newline))
              (return-from read-line
                (values (if (or ch chars) (coerce (nreverse chars) 'string)
                          (sxcl--end-of-input in errorp value))
                        (null ch))))
            (push ch chars)))))
    (sxcl--read-text-line in errorp value)))

(defun sxcl--query (long control arguments)
  (let ((prompt (if control (apply #'format nil control arguments) "")))
    (when (and (not elisp:noninteractive)
               (eq (sxcl--resolve-stream *query-io*) (sxcl--resolve-stream *terminal-io*))
               (eq (sxcl--input *query-io*) sxcl--terminal-input))
      (return-from sxcl--query
        (if long (elisp:yes-or-no-p prompt) (elisp:y-or-n-p prompt))))
    (loop
      (write-string prompt *query-io*)
      (write-string (if long " (yes or no) " " (y or n) ") *query-io*)
      (finish-output *query-io*)
      (let ((reply (string-trim '(#\Space #\Tab #\Return) (read-line *query-io*))))
        (cond ((or (string-equal reply "yes") (and (not long) (string-equal reply "y")))
               (return t))
              ((or (string-equal reply "no") (and (not long) (string-equal reply "n")))
               (return nil)))))))

(defun y-or-n-p (&optional control &rest arguments)
  (sxcl--query nil control arguments))

(defun yes-or-no-p (&optional control &rest arguments)
  (sxcl--query t control arguments))

(defun sxcl--read-text-line (in errorp value)
  (let* ((start (sxcl--input-position in))
         (end (sxcl--input-end in)) (text (sxcl--input-text in)))
    (cond
     ((= start end) (values (sxcl--end-of-input in errorp value) t))
     ((typep in 'sxcl-file-buffer)
      ;; Keep the byte cursor only for immutable snapshots. READ, READ-CHAR
      ;; or FILE-POSITION can move the logical cursor between line reads.
      (let* ((cursor (sxcl--file-cursor in))
             (hint (and cursor (= (car cursor) start) (cdr cursor)))
             (entry (sxcl--file-line text start hint))
             (next (if (cdr entry) (+ start (length (car entry)) 1) end)))
        (setf (sxcl--file-cursor in) (cons next (cdr entry))
              (sxcl--input-position in) next (sxcl--input-previous in) nil)
        (values (car entry) (null (cdr entry)))))
     (t
      (let* ((match (save-match-data (string-match #E"\n" text start)))
             (newline (and match (< match end) match)))
        (setf (sxcl--input-position in) (if newline (1+ newline) end)
              (sxcl--input-previous in) nil)
        (values (substring text start (or newline end)) (null newline)))))))

(defun sxcl--remaining-text (stream)
  (let ((in (sxcl--character-input stream)))
    (cond ((typep in 'echo-stream) (sxcl--remaining-text (sxcl--paired-input in)))
          ((typep in 'concatenated-stream)
           (mapconcat #'sxcl--remaining-text (sxcl--remaining-inputs in) ""))
          (t (subseq (sxcl--input-text in) (sxcl--input-position in) (sxcl--input-end in))))))

(defun sxcl--read-stream (stream errorp value preserve &optional recursive delimiter)
  ;; The native reader needs a contiguous snapshot. Commit only the
  ;; consumed prefix through the original streams so echo and subsequent
  ;; reads see the same cursor, even if a form spans several components.
  (let ((in (sxcl--character-input stream)))
    ;; A snapshot of a live terminal can end midway through a form.
    ;; Let the native reader refill it, then echo only the consumed span.
    ;; Nested reader macros already contribute to the outer span.
    (when (and (typep in 'echo-stream)
               (sxcl--live-input-p (sxcl--input (sxcl--paired-input in))))
      (let ((source (sxcl--input (sxcl--paired-input in))) (repeat (sxcl--echo-repeat in)))
        (unwind-protect
            (return-from sxcl--read-stream
              (sxcl--read-stream source errorp value preserve recursive delimiter))
          (let ((end (sxcl--input-position source)))
            (when (plusp end)
              (setf (sxcl--echo-repeat in) nil)
              (write-string (sxcl--input-text source) (sxcl--paired-output in)
                            :start (if repeat 1 0) :end end))))))
    ;; Discard the consumed prefix between top-level reads. During a
    ;; recursive read, positions still refer to the outer reader buffer.
    (when (and (sxcl--live-input-p in) (not (eq in elisp:sxcl--reader-stream))
               (plusp (sxcl--input-position in)))
      (setf (slot-value in 'text) (substring (sxcl--input-text in) (sxcl--input-position in))
            (slot-value in 'end) (length (sxcl--input-text in))
            (sxcl--input-position in) 0))
    (unless (typep in 'sxcl-text-input)
      (let ((view (make-string-input-stream (sxcl--remaining-text in))))
        (return-from sxcl--read-stream
          (unwind-protect
              (handler-case (sxcl--read-stream view errorp value preserve recursive delimiter)
                (end-of-file () (error 'end-of-file :stream in)))
            (dotimes (i (sxcl--input-position view)) (sxcl--take-unit in nil nil)))))))
  ;; A partial form always signals EOF. Replace the native reader's
  ;; temporary scratch buffer with the stream that the caller can use.
  (let* ((in (sxcl--input stream))
         (entry (handler-case
                    (sxcl--read-substring (sxcl--input-text in) errorp value
                                          (sxcl--input-position in) (sxcl--input-end in) preserve
                                          in recursive delimiter)
                  (elisp:invalid-read-syntax (failure)
                    (error 'reader-error :stream in :message (princ-to-string failure)))
                  (elisp:end-of-file ()
                    (setf (sxcl--input-position in) (sxcl--input-end in))
                    (error 'end-of-file :stream in)))))
    (setf (sxcl--input-position in) (cdr entry) (sxcl--input-previous in) nil)
    (car entry)))

(defun sxcl--cl-read-from-string (text &optional (eof-error-p t) eof-value
                                       &key (start 0) end preserve-whitespace)
  (with-open-stream (in (make-string-input-stream text start end))
    (values (sxcl--read-stream in eof-error-p eof-value preserve-whitespace)
            (sxcl--input-position in))))

(defun read (&optional stream (errorp t) value recursive)
  (sxcl--read-stream stream errorp value nil recursive))

(defun read-preserving-whitespace (&optional stream (errorp t) value recursive)
  (sxcl--read-stream stream errorp value t recursive))

(defun read-sequence (sequence stream &key (start 0) end)
  (let* ((in (sxcl--input stream))
         (stop (sxcl--sequence-end sequence start end)))
    (unless (and (typep in 'sxcl-text-input) (eq (stream-element-type in) 'character))
      (let ((binary (consp (stream-element-type in))))
        (while (< start stop)
          (let ((unit (sxcl--take-unit in nil binary)))
            (unless unit (return-from read-sequence start))
            (setf (elt sequence start) unit)
            (incf start)))
        (return-from read-sequence start)))
    ;; Copy a whole available span per refill. In particular a child
    ;; process can produce many pipe buffers while a reader is suspended.
    (loop while (< start stop) do
      (let ((at (sxcl--input-position in)))
        (if (= at (sxcl--input-end in))
            (unless (and (sxcl--live-input-p in) (sxcl--refill-input in nil)) (return))
          (let ((count (min (- stop start) (- (sxcl--input-end in) at))))
            (replace sequence (sxcl--input-text in) :start1 start :end1 (+ start count)
                     :start2 at :end2 (+ at count))
            (setf (sxcl--input-position in) (+ at count) (sxcl--input-previous in) nil)
            (incf start count)))))
    start))

(defun write-sequence (sequence stream &key (start 0) end)
  (let ((out (sxcl--output stream)) (stop (sxcl--sequence-end sequence start end)))
    (when (typep out 'broadcast-stream)
      (dolist (target (broadcast-stream-streams out))
        (write-sequence sequence target :start start :end stop))
      (return-from write-sequence sequence))
    (when (and (typep out 'file-stream) (sxcl--binary-file-p out))
      (let* ((width (sxcl--file-unit out)) (type (sxcl--binary-element out))
             (chunk (elisp:make-string (* width (- stop start)) #\Space))
             (tail (when (listp sequence) (nthcdr start sequence))))
        (dotimes (i (- stop start))
          (sxcl--pack-element chunk (* i width) (if tail (pop tail) (elt sequence (+ start i)))
                              type width))
        (when (< start stop) (push chunk (sxcl--output-chunks out))))
      (return-from write-sequence sequence))
    (if (stringp sequence)
        (write-string sequence out :start start :end stop)
      (let ((text (elisp:make-string (- stop start) #\Space))
            (tail (when (listp sequence) (nthcdr start sequence))))
        (dotimes (i (- stop start))
          (let ((ch (if tail (pop tail) (elt sequence (+ start i)))))
            (check-type ch character)
            (setf (aref text i) ch)))
        (write-string text out))))
  sequence)
