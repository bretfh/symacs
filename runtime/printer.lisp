;;;; printer.lisp --- Write CL objects to the caller's character stream
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar *print-base* 10)
(defvar *print-radix* nil)
(defvar *print-array* t)
(defvar *print-gensym* t)
;; Retain the editor's customary lowercase display outside standard I/O.
(defvar *print-case* :downcase)
(defvar *print-length* nil)
(defvar *print-level* nil)
(defvar *print-circle* nil)
(defvar *print-pretty* nil)
(defvar *print-right-margin* nil)
(defvar *print-miser-width* nil)
(defvar *print-lines* nil)
(defvar *print-pprint-dispatch* nil)
(defvar sxcl--print-path nil)
(defvar sxcl--pp-checked-object nil)
(defvar sxcl--print-stream nil)
(defvar sxcl--print-visits nil)
(defvar sxcl--scanning nil)
(defvar sxcl--print-label 0)

(defmacro with-standard-io-syntax (&body body)
  ;; CL standard syntax enables read-time evaluation inside this dynamic extent.
  `(let ((*package* (find-package :cl-user)) (*readtable* (copy-readtable nil))
         (*read-base* 10) (*read-eval* t) (*read-default-float-format* 'single-float)
         (*print-base* 10) (*print-radix* nil)
         (*print-case* :upcase) (*print-array* t) (*print-gensym* t)
         (*read-suppress* nil) (*print-escape* t) (*print-readably* t)
         (*print-pretty* nil) (*print-right-margin* nil) (*print-miser-width* nil)
         (*print-lines* nil) (*print-pprint-dispatch* sxcl--pp-standard-dispatch)
         (*print-circle* nil) (*print-level* nil) (*print-length* nil))
     ,@body))

(defun sxcl--unreadable (object stream show-type identity body)
  (when *print-readably*
    (error 'print-not-readable :object object))
  (let ((out (sxcl--output stream)))
    (write-string "#<" out)
    (when show-type
      (let ((type (type-of object)))
        (if (symbolp type) (sxcl--write-symbol type out)
          (write-string (sxcl--print-editor-object type) out)))
      (when (or body (not identity)) (write-char #\Space out)))
    (when body (funcall body))
    (when identity
      (write-char #\Space out)
      (write-string (elisp:format "%x" (elisp:sxhash-eq object)) out))
    (write-char #\> out))
  nil)

(defmacro print-unreadable-object ((object stream &key type identity) &body body)
  `(sxcl--unreadable ,object ,stream ,type ,identity
                     ,(when body `(lambda () ,@body))))

(defmethod print-object ((object random-state) stream)
  ;; Emit a literal copy of the editor generator, including its position
  ;; and additive table. Reading the result requires no evaluation.
  (if *print-readably*
      (let ((*print-array* t) (*print-base* 10) (*print-radix* nil))
        (write-string "#(elisp:cl-random-state-tag " stream)
        (loop for i from 1 to 3 do
          (unless (= i 1) (write-char #\Space stream))
          (sxcl--write-part (elisp:aref object i) stream))
        (write-char #\) stream))
    (print-unreadable-object (object stream :type t :identity t)))
  object)

(defmethod print-object ((object pathname) stream)
  (when *print-readably*
    ;; Namestrings can be ambiguous, e.g. NIL name and type "txt"
    ;; versus a dotfile named ".txt".
    (let ((parsed (pathname (namestring object))))
      (unless (every (lambda (reader) (equal (funcall reader object) (funcall reader parsed)))
                     (list #'pathname-host #'pathname-device #'pathname-directory
                           #'pathname-name #'pathname-type #'pathname-version))
        (error 'print-not-readable :object object))))
  (if (or *print-escape* *print-readably*)
      (progn
        (write-string "#P" stream)
        (print-object (namestring object) stream))
    (write-string (namestring object) stream))
  object)

(defmethod print-object ((object class) stream)
  (print-unreadable-object (object stream :type t)
    (write-string (sxcl--print-editor-object (class-name object)) stream))
  object)

(defmethod print-object ((object standard-object) stream)
  (print-unreadable-object (object stream :type t :identity t))
  object)

(defmethod print-object ((object structure-object) stream)
  (let ((name (type-of object)))
    (if (elisp:get name 'sxcl-keyword-constructor)
        (progn
          (write-string "#S(" stream)
          (sxcl--write-symbol name stream)
          (let ((count 0))
            (dolist (spec (sxcl--instance-slots object))
              (when (and *print-length* (>= count *print-length*))
                (write-string " ..." stream)
                (return))
              (write-string " :" stream)
              (sxcl--write-name (symbol-name (car spec)) stream)
              (write-char #\Space stream)
              (sxcl--write-part (slot-value object (car spec)) stream)
              (incf count)))
          (write-char #\) stream))
      (print-unreadable-object (object stream :type t :identity t))))
  object)

(defmethod print-object ((object complex) stream)
  (write-string "#C(" stream)
  (sxcl--write-part (realpart object) stream)
  (write-char #\Space stream)
  (sxcl--write-part (imagpart object) stream)
  (write-char #\) stream)
  object)

(defmethod print-object ((object condition) stream)
  (if *print-escape* (call-next-method)
    (write-string (sxcl--default-report object) stream))
  object)

(defun sxcl--print-cycle (object stream)
  (if *print-readably* (error 'print-not-readable :object object)
    (write-string "#<circular>" stream)))

(defun sxcl--visit (object)
  ;; During discovery stop at a repeated object. Assign the actual label
  ;; only on output, in order of first appearance in the printed text.
  (let ((state (gethash object sxcl--print-visits)))
    (if sxcl--scanning
        (progn
          (setf (gethash object sxcl--print-visits) (if state :shared :once))
          state)
      (unless (eq state :once) state))))

(defun sxcl--print-reference (object stream)
  (when (and sxcl--print-visits
             (not (or (numberp object) (characterp object)
                      (and (symbolp object) (symbol-package object)))))
    (let ((state (sxcl--visit object)))
      (cond (sxcl--scanning state)
            ((eq state :shared)
             (setf (gethash object sxcl--print-visits) (incf sxcl--print-label))
             (write-string (elisp:format "#%d=" sxcl--print-label) stream)
             nil)
            ((integerp state)
             (write-string (elisp:format "#%d#" state) stream)
             t)))))

(defun sxcl--print-body (object stream)
  (if *print-pretty* (sxcl--pretty-object object stream)
    (print-object object stream)))

(defun sxcl--write-part (object stream)
  (let ((nested (or (consp object) (sxcl--instance-class object)
                    (and (arrayp object) (not (stringp object))
                         (not (bit-vector-p object))))))
    (cond ((and (not *print-pretty*) sxcl--pp-checked-object
                (eq object sxcl--pp-checked-object) (eq object (car sxcl--print-path)))
           ;; A dispatch function may delegate this very object to the
           ;; plain printer. Descendants are still part of the same graph.
           (let ((sxcl--pp-checked-object nil)) (print-object object stream)))
          ((and nested *print-level* (>= (length sxcl--print-path) *print-level*))
           (write-char #\# stream))
          ((sxcl--print-reference object stream))
          ((memq object sxcl--print-path) (sxcl--print-cycle object stream))
          (nested
           (let ((sxcl--print-path (cons object sxcl--print-path)))
             (sxcl--print-body object stream)))
          (t (sxcl--print-body object stream))))
  object)

(defmethod print-object ((object cons) stream)
  (let ((tail object) (count 0) (seen (make-hash-table :test 'eq)))
    (write-char #\( stream)
    (while (consp tail)
      (cond ((and *print-length* (>= count *print-length*))
             (write-string (if (zerop count) "..." " ...") stream)
             (setq tail nil))
            ;; A label before the next element would name its CAR.
            ;; Dotted notation names the entire shared tail instead.
            ((and (plusp count) sxcl--print-visits (sxcl--visit tail))
             (unless sxcl--scanning
               (write-string " . " stream)
               (sxcl--write-part tail stream))
             (setq tail nil))
            ((gethash tail seen)
             (write-string " . " stream)
             (sxcl--print-cycle tail stream)
             (setq tail nil))
            (t
             (setf (gethash tail seen) t)
             (unless (zerop count) (write-char #\Space stream))
             (sxcl--write-part (car tail) stream)
             (setq tail (cdr tail))
             (incf count))))
    (when tail
      (write-string " . " stream)
      (sxcl--write-part tail stream))
    (write-char #\) stream))
  object)

(defmethod print-object ((object character) stream)
  (if *print-escape*
      (progn
        (write-string "#\\" stream)
        (write-string (if (or (not (graphic-char-p object))
                              (and *print-readably* (char= object #\Space)))
                          (or (char-name object) (string object))
                        (string object)) stream))
    (write-char object stream))
  object)

(defmethod print-object ((object string) stream)
  (let ((text (sxcl--sequence-value object))
        (elisp:print-escape-newlines nil)
        (elisp:print-string-length nil))
    (declare (special elisp:print-escape-newlines elisp:print-string-length))
    (write-string (if (or *print-escape* *print-readably*)
                      (elisp:prin1-to-string text) text) stream))
  object)

(defun sxcl--write-dimension (array stream dims start stride)
  (if (null dims)
      (sxcl--write-part (row-major-aref array start) stream)
    (let* ((width (car dims))
           (limit (if *print-length* (min width *print-length*) width))
           (step (if (zerop width) 0 (elisp:/ stride width))))
      (write-char #\( stream)
      (dotimes (i limit)
        (unless (zerop i) (write-char #\Space stream))
        ;; Each inner row counts as a list for *PRINT-LEVEL*. Only
        ;; real objects participate in circle detection.
        (let ((offset (+ start (* i step))))
          (cond ((null (cdr dims)) (sxcl--write-part (row-major-aref array offset) stream))
                ((and *print-level* (>= (length sxcl--print-path) *print-level*))
                 (write-char #\# stream))
                (t (let ((sxcl--print-path (cons array sxcl--print-path)))
                     (sxcl--write-dimension array stream (cdr dims) offset step))))))
      (when (< limit width)
        (write-string (if (zerop limit) "..." " ...") stream))
      (write-char #\) stream))))

(defmethod print-object ((object array) stream)
  (cond ((not (or *print-array* *print-readably*))
         (print-unreadable-object (object stream :type t :identity t)))
        ((bit-vector-p object)
         (write-string "#*" stream)
         (dotimes (i (length object))
           (write-char (if (zerop (bit object i)) #\0 #\1) stream)))
        ((vectorp object)
         (write-char #\# stream)
         (sxcl--write-dimension object stream (list (length object)) 0 (length object)))
        (t
         ;; #nA reconstructs a general array. An element specialization
         ;; or dimensions hidden by an empty axis would be lost.
         (when (and *print-readably*
                    (or (not (eq (array-element-type object) t))
                        (some #'plusp (member 0 (array-dimensions object)))))
           (error 'print-not-readable :object object))
         (write-string (elisp:format "#%dA" (array-rank object)) stream)
         (sxcl--write-dimension object stream (array-dimensions object) 0
                                (array-total-size object))))
  object)

(defun sxcl--capitalize-name (name mode)
  ;; Only change letters that the reader normally folds. A differing
  ;; case is significant even when PRINC omits escape characters.
  (let ((result (copy-seq name)) (initial t))
    (dotimes (i (length name) result)
      (let ((c (char name i)))
        (cond ((and (eq mode :upcase) (not initial))
               (setf (char result i) (char-downcase c)))
              ((and (eq mode :downcase) initial)
               (setf (char result i) (char-upcase c))))
        (setq initial (not (alphanumericp c)))))))

(defun sxcl--write-name (name stream)
  ;; Preserve exact spelling under the active readtable. Case inversion
  ;; applies only to names containing letters of a single case.
  (let* ((mode (readtable-case *readtable*))
         (upper (string= name (upcase name)))
         (lower (string= name (downcase name)))
         (text (cond ((eq mode :preserve) name)
                     ((eq mode :invert) (cond (upper (downcase name)) (lower (upcase name)) (t name)))
                     ((eq mode *print-case*) name)
                     ((eq *print-case* :capitalize) (sxcl--capitalize-name name mode))
                     ((eq *print-case* :downcase) (downcase name))
                     (t (upcase name)))))
    (if (and *print-escape*
             (or (zerop (length name))
                 ;; Readable output must also survive the standard
                 ;; upcasing reader, including package prefixes.
                 (and *print-readably* (not upper))
                 (and (eq mode :upcase) (not upper))
                 (and (eq mode :downcase) (not lower))
                 (elisp:string-match "\\`[+-]?[0-9.]\\|[^a-zA-Z0-9$%&*+./<=>?@^_{}~-]" name)
                 (and (/= *read-base* 10) (sxcl--radix-number name *read-base* t))
                 (and (/= *print-base* 10) (sxcl--radix-number name *print-base* t))))
        (progn
          (write-char #\| stream)
          (dotimes (i (length name))
            (let ((c (char name i)))
              (when (or (char= c #\|) (char= c #\\)) (write-char #\\ stream))
              (write-char c stream)))
          (write-char #\| stream))
      (write-string text stream))))

(defun sxcl--write-symbol (object stream)
  (let ((home (symbol-package object)) (key (elisp:symbol-name object)))
    (when *print-escape*
      (cond ((null home)
             (when (or *print-gensym* *print-readably*) (write-string "#:" stream)))
            ((keywordp object) (write-char #\: stream))
            ((not (eq object (car (sxcl--lookup-symbol key *package*))))
             (sxcl--write-name (package-name home) stream)
             (write-string (if (eq (cdr (sxcl--lookup-symbol key home)) :external) ":" "::")
                           stream))))
    (sxcl--write-name (symbol-name object) stream)))

(defun sxcl--write-rational (object stream)
  (let ((base *print-base*) (ratio (not (integerp object))))
    (when *print-radix*
      (write-string (case base (2 "#b") (8 "#o") (16 "#x")
                      (10 (if ratio "#10r" ""))
                      (otherwise (elisp:format "#%dr" base))) stream))
    (write-string (sxcl--radix-text (if ratio (numerator object) object) base) stream)
    (when ratio
      (write-char #\/ stream)
      (write-string (sxcl--radix-text (denominator object) base) stream))
    (when (and *print-radix* (= base 10) (not ratio)) (write-char #\. stream))))

(defun sxcl--write-float (value stream)
  ;; Use shortest round-tripping digits. Keep a format marker whenever
  ;; the reader would otherwise reconstruct a different kind of float.
  ;; All integers in the fixed notation range are exactly representable.
  ;; Avoid building a decimal rounding interval for these common values.
  (when (and (not (zerop value)) (< (abs value) 10000000)
             (= value (truncate value)) (typep value *read-default-float-format*))
    (write-string (sxcl--radix-text (truncate value) 10) stream)
    (write-string ".0" stream)
    (return-from sxcl--write-float value))
  (multiple-value-bind (digits point negative) (sxcl--shortest-digits value)
    (when negative (write-char #\- stream))
    (let* ((fixed (<= -2 point 7))
           (split (if fixed point 1))
           (exponent (- point split))
           (default (typep value *read-default-float-format*)))
      (write-string (sxcl--fmt-decimal digits split (max 1 (- (length digits) split))) stream)
      (unless (and default fixed)
        (write-char (cond (default #\e) ((elisp:sxcl--single-float-p value) #\f) (t #\d)) stream)
        (write-string (sxcl--radix-text exponent 10) stream)))))

(defmethod print-object (object stream)
  (when (and *print-readably* (not (or (numberp object) (symbolp object)
                                        (characterp object))))
    (error 'print-not-readable :object object))
  (cond ((symbolp object) (sxcl--write-symbol object stream))
        ((floatp object) (sxcl--write-float object stream))
        ((and (rationalp object) (or *print-radix* (/= *print-base* 10)))
         (sxcl--write-rational object stream))
        ((or *print-escape* (packagep object))
         (write-string (sxcl--print-editor-object object) stream))
        (t (write-string (elisp:format "%s" object) stream)))
  object)

(defun sxcl--write-graph (object stream &optional writer)
  ;; Visit through PRINT-OBJECT so extensions control which edges are
  ;; visible. A recursive write to the same stream shares this traversal.
  (let ((sxcl--print-visits (when *print-circle* (make-hash-table :test 'eq)))
        (sxcl--print-label 0) (sxcl--print-path nil)
        (sxcl--print-stream stream) (sxcl--scanning nil))
    (when *print-circle*
      (with-open-stream (probe (make-string-output-stream))
        (let ((sxcl--print-stream probe) (sxcl--scanning t))
          (if writer (funcall writer probe) (sxcl--write-part object probe)))))
    (if writer (funcall writer stream) (sxcl--write-part object stream))))

(defun write (object &key stream (escape *print-escape*) (readably *print-readably*)
                     (level *print-level*) (length *print-length*) (circle *print-circle*)
                     (base *print-base*) (radix *print-radix*) (case *print-case*)
                     (array *print-array*) (gensym *print-gensym*)
                     (pretty *print-pretty*) (right-margin *print-right-margin*)
                     (lines *print-lines*) (miser-width *print-miser-width*)
                     (pprint-dispatch *print-pprint-dispatch*))
  (check-type base (integer 2 36))
  (check-type case (member :upcase :downcase :capitalize))
  (let ((*print-base* base) (*print-radix* radix) (*print-case* case)
        (*print-array* array) (*print-gensym* gensym)
        (*print-pretty* pretty) (*print-right-margin* right-margin)
        (*print-lines* (unless readably lines)) (*print-miser-width* miser-width)
        (*print-pprint-dispatch* pprint-dispatch)
        (*print-readably* readably) (*print-escape* (or readably escape))
        (*print-circle* circle) (*print-level* (unless readably level))
        (*print-length* (unless readably length)) (out (sxcl--output stream)))
    (if (eq out sxcl--print-stream) (sxcl--write-part object out)
      (sxcl--write-graph object out))))

(defun write-to-string (object &rest options)
  (with-output-to-string (out) (apply #'write object :stream out options)))

(defun prin1 (object &optional stream)
  (write object :stream stream :escape t))

(defun princ (object &optional stream)
  (write object :stream stream :escape nil :readably nil))

(defun print (object &optional stream)
  (terpri stream)
  (prin1 object stream)
  (write-char #\Space stream)
  object)

(defun sxcl--printed-string (object)
  (with-output-to-string (out) (prin1 object out)))

(defun princ-to-string (object)
  (with-output-to-string (out) (princ object out)))
