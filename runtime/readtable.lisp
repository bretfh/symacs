;;;; readtable.lisp --- Dynamic reader syntax on editor streams
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; The feature expression is read in the keyword package. Keep names
;; out of the package reading the client and out of Elisp's feature list.
;; Adapted from Miser src/reader/reader.lisp. See MISER-LICENSE.
(defvar *features* '(:sxcl :common-lisp :unix))
(defvar *read-suppress* nil)

(defun sxcl--feature-p (expression)
  (cond ((symbolp expression) (not (null (member expression *features*))))
        ((consp expression)
         (case (car expression)
           (:and (every #'sxcl--feature-p (cdr expression)))
           (:or (some #'sxcl--feature-p (cdr expression)))
           (:not (if (= (length expression) 2)
                     (not (sxcl--feature-p (cadr expression)))
                   (elisp:signal 'elisp:invalid-read-syntax '("NOT expects one feature"))))
           (otherwise
            (elisp:signal 'elisp:invalid-read-syntax '("Invalid feature operator")))))
        (t (elisp:signal 'elisp:invalid-read-syntax '("Invalid feature expression")))))

(defclass readtable ()
  ((entries :initform (make-hash-table :test 'eql) :reader sxcl--table-entries)))

(defun readtablep (x) (typep x 'readtable))

(defun sxcl--reader-space-p (char)
  (let ((entry (gethash char (sxcl--table-entries *readtable*))))
    (and (not (consp entry)) (sxcl--white-char-p (or entry char)))))

(defun readtable-case (table)
  (check-type table readtable)
  (or (gethash :case (sxcl--table-entries table)) :upcase))

(defun (setf readtable-case) (mode table)
  (check-type table readtable)
  (check-type mode (member :upcase :downcase :preserve :invert))
  (let ((entries (sxcl--table-entries table)))
    (if (eq mode :upcase) (remhash :case entries)
      (setf (gethash :case entries) mode)))
  mode)

(defun sxcl--copy-syntax (entry)
  (if (consp entry)
      (let ((fn (cdr entry)))
        (cons (car entry) (if (elisp:hash-table-p fn) (elisp:copy-hash-table fn) fn)))
    entry))

(defun set-syntax-from-char (to from &optional (target *readtable*) source)
  (check-type to character)
  (check-type from character)
  ;; A character entry names native syntax. A cons carries a Lisp
  ;; macro or a dispatch table. Copy the entry, never a live alias.
  (let ((entry (when source (gethash from (sxcl--table-entries source)))))
    (setf (gethash to (sxcl--table-entries target))
          (or (sxcl--copy-syntax entry) from)))
  t)

(defun copy-readtable (&optional (from *readtable*) to)
  ;; The native syntax is the empty overlay. Dispatch subtables are
  ;; independently mutable, but the functions inside them are shared.
  (let* ((out (or to (make-instance 'readtable)))
         (target (sxcl--table-entries out)))
    (unless (eq from out)
      (let ((source (when from (sxcl--table-entries from))))
        (clrhash target)
        (when source
          (elisp:maphash
           (lambda (ch entry)
             (setf (gethash ch target) (sxcl--copy-syntax entry)))
           source))))
    out))

(defvar *readtable*)

(defun sxcl--reader-designator (fn)
  (unless (or (functionp fn) (and (symbolp fn) (fboundp fn)))
    (error "Expected a reader function"))
  fn)

(defun set-macro-character (char function &optional non-terminating-p (table *readtable*))
  (check-type char character)
  (setf (gethash char (sxcl--table-entries table))
        (cons (if non-terminating-p t nil) (sxcl--reader-designator function)))
  t)

(defun make-dispatch-macro-character (char &optional non-terminating-p (table *readtable*))
  (check-type char character)
  (setf (gethash char (sxcl--table-entries table))
        (cons (if non-terminating-p t nil) (make-hash-table :test 'eql)))
  t)

(defun sxcl--dispatch-table (char table create)
  (check-type char character)
  (let ((entry (when table (gethash char (sxcl--table-entries table)))))
    (cond ((and (consp entry) (elisp:hash-table-p (cdr entry))) (cdr entry))
          ((or (and (null entry) (char= char #\#)) (eql entry #\#))
           (when create
             (make-dispatch-macro-character char t table)
             (cdr (gethash char (sxcl--table-entries table)))))
          (t (error "Expected a dispatching macro character")))))

(defun set-dispatch-macro-character (char subchar function &optional (table *readtable*))
  (check-type subchar character)
  (when (and (>= (char-to-int subchar) 48) (<= (char-to-int subchar) 57))
    (error "Digits are reserved for dispatch arguments"))
  (sxcl--reader-designator function)
  (setf (gethash (elisp:upcase subchar) (sxcl--dispatch-table char table t)) function)
  t)

(defun get-dispatch-macro-character (char subchar &optional (table *readtable*))
  (check-type subchar character)
  (let ((dispatch (sxcl--dispatch-table char table nil)))
    (when dispatch (values (gethash (elisp:upcase subchar) dispatch)))))

(defun read-delimited-list (delimiter &optional stream recursive)
  (check-type delimiter character)
  (sxcl--read-stream stream t nil t recursive delimiter))

(defun sxcl--read-quote (stream char)
  (declare (ignore char))
  (list 'quote (read stream t nil t)))

(defun sxcl--read-open (stream char)
  (declare (ignore char))
  (read-delimited-list #\) stream t))

(defun sxcl--read-close (stream char)
  (declare (ignore char))
  (error 'reader-error :stream stream :message "Unmatched closing delimiter"))

(defun sxcl--read-comment (stream char)
  (declare (ignore char))
  (read-line stream nil nil t)
  (values))

(defun sxcl--read-dispatch (stream char)
  (let ((arg nil) sub)
    (while (progn (setq sub (read-char stream t nil t))
                  (and (>= (char-to-int sub) 48) (<= (char-to-int sub) 57)))
      (setq arg (+ (* 10 (or arg 0)) (- (char-to-int sub) 48))))
    (let ((fn (get-dispatch-macro-character char sub)))
      (unless fn (error 'reader-error :stream stream :message "Undefined dispatch character"))
      (funcall fn stream sub arg))))

(defun sxcl--read-string-literal (stream delimiter)
  (with-output-to-string (out)
    (loop for ch = (read-char stream t nil t)
          until (char= ch delimiter)
          do (let ((entry (gethash ch (sxcl--table-entries *readtable*))))
               (write-char (if (eql (or entry ch) #\\) (read-char stream t nil t) ch) out)))))

(defun sxcl--read-backquote (stream char)
  (declare (ignore char))
  (list 'elisp:backquote (read stream t nil t)))

(defun sxcl--read-comma (stream char)
  (declare (ignore char))
  (error 'reader-error :stream stream :message "Comma outside backquote"))

(defun get-macro-character (char &optional (table *readtable*))
  (check-type char character)
  (let ((entry (when table (gethash char (sxcl--table-entries table)))))
    (cond ((characterp entry) (get-macro-character entry nil))
          (entry (values (if (elisp:hash-table-p (cdr entry)) #'sxcl--read-dispatch (cdr entry))
                         (car entry)))
          ((char= char #\#) (values #'sxcl--read-dispatch t))
          ((char= char #\') (values #'sxcl--read-quote nil))
          ((char= char #\() (values #'sxcl--read-open nil))
          ((char= char #\)) (values #'sxcl--read-close nil))
          ((char= char #\;) (values #'sxcl--read-comment nil))
          ((char= char #\") (values #'sxcl--read-string-literal nil))
          ((char= char #\`) (values #'sxcl--read-backquote nil))
          ((char= char #\,) (values #'sxcl--read-comma nil))
          (t (values nil nil)))))

(defun sxcl--reader-input ()
  (make-string-input-stream (elisp:buffer-substring-no-properties (point-min) (point-max))))

(defun sxcl--reader-call (stream position fn char prefix dispatch)
  (setf (sxcl--input-position stream) position (sxcl--input-previous stream) nil)
  (let ((result (multiple-value-list
                 (if dispatch (funcall fn stream char prefix)
                   (funcall fn stream char)))))
    (when (cdr result)
      (error 'reader-error :stream stream :message "Reader macro returned multiple values"))
    result))
