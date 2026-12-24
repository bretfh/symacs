;;;; format.lisp --- CL control strings and compiled formatters
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Adapted from Miser bd780c8, src/format/format.lisp. See MISER-LICENSE.

;; A directive stores its character, parameters, colon and at-sign flags.
;; Its last field holds a user function name or nested segments, separators
;; and terminator. FORMATTER compiles literal fields and keeps the other
;; nodes as constants. FORMAT interprets dynamic strings without caching.

(defvar *sxcl-fmt-stream*)
(defvar *sxcl-fmt-arguments*)
(defvar *sxcl-fmt-control*)
(defvar *sxcl-fmt-position*)

(progn
  (defvar *sxcl-fmt-original*)
  (defvar *sxcl-fmt-argument-index*)
  (defvar *sxcl-fmt-escape*)
  (defvar *sxcl-fmt-iteration-exit* nil)
  (defvar *sxcl-fmt-sublist-iteration-p* nil)
  (defvar *sxcl-fmt-outer-arguments* nil)
  (defvar *sxcl-fmt-logical-state* nil)
  (defvar *sxcl-fmt-logical-base-index* 0))

;;;; Parsing

(defun sxcl--fmt-character ()
  (cond ((< *sxcl-fmt-position* (length *sxcl-fmt-control*)) (char *sxcl-fmt-control* *sxcl-fmt-position*))
        (t nil)))

(defun sxcl--fmt-advance ()
  (or (prog1 (sxcl--fmt-character) (incf *sxcl-fmt-position*))
      (error "Unterminated FORMAT directive in ~S." *sxcl-fmt-control*)))

(defun sxcl--fmt-space-p (character)
  (and character (find character '(#\Space #\Tab #\Newline #\Return #\Page))))

(defun sxcl--fmt-parameter ()
  (let ((character (sxcl--fmt-character)))
    (cond
      ((and character (or (digit-char-p character) (find character "+-")))
       (let ((start *sxcl-fmt-position*))
         (incf *sxcl-fmt-position*)
         (loop :while (and (sxcl--fmt-character) (digit-char-p (sxcl--fmt-character)))
               :do (incf *sxcl-fmt-position*))
         (values (parse-integer *sxcl-fmt-control* :start start :end *sxcl-fmt-position*) t)))
      ((eql character #\')
       (incf *sxcl-fmt-position*)
       (values (sxcl--fmt-advance) t))
      ((and character (char-equal character #\V))
       (incf *sxcl-fmt-position*)
       (values ':argument t))
      ((eql character #\#)
       (incf *sxcl-fmt-position*)
       (values ':remaining t))
      (t (values nil nil)))))

(defun sxcl--fmt-directive ()
  (let ((parameters '())
        (colon-p nil)
        (atsign-p nil))
    (loop
      (multiple-value-bind (parameter present-p) (sxcl--fmt-parameter)
        (cond (present-p (push parameter parameters))
              ((eql (sxcl--fmt-character) #\,) (push nil parameters))
              (t (return))))
      (unless (eql (sxcl--fmt-character) #\,) (return))
      (incf *sxcl-fmt-position*))
    (loop
      (case (sxcl--fmt-character)
        ((#\:)
         (when colon-p (error "Repeated colon in a FORMAT directive."))
         (setq colon-p t)
         (incf *sxcl-fmt-position*))
        ((#\@)
         (when atsign-p (error "Repeated at-sign in a FORMAT directive."))
         (setq atsign-p t)
         (incf *sxcl-fmt-position*))
        (otherwise (return))))
    (let ((character (char-upcase (sxcl--fmt-advance))))
      (when (and (char= character #\Newline) (not colon-p))
        (loop :while (sxcl--fmt-space-p (sxcl--fmt-character)) :do (incf *sxcl-fmt-position*)))
      (list character (nreverse parameters) colon-p atsign-p
            (when (char= character #\/)
              (let ((start *sxcl-fmt-position*))
                (loop :until (eql (sxcl--fmt-character) #\/) :do (sxcl--fmt-advance))
                (prog1 (subseq *sxcl-fmt-control* start *sxcl-fmt-position*) (incf *sxcl-fmt-position*))))))))

(defun sxcl--fmt-closing-character (character)
  (case character
    ((#\() #\))
    ((#\[) #\])
    ((#\{) #\})
    ((#\<) #\>)
    (otherwise nil)))

(defun sxcl--fmt-parse-sequence (&optional closing)
  (let ((nodes '()))
    (loop
      (unless (sxcl--fmt-character)
        (when closing (error "Missing ~C in FORMAT control ~S." closing *sxcl-fmt-control*))
        (return (values (nreverse nodes) nil)))
      (cond
        ((eql (sxcl--fmt-character) #\~)
         (incf *sxcl-fmt-position*)
         (let* ((node (sxcl--fmt-directive))
                (character (first node))
                (end (sxcl--fmt-closing-character character)))
           (cond
             ((and closing (or (char= character closing) (char= character #\;)))
              (return (values (nreverse nodes) node)))
             ((find character ")]}>;")
              (error "Unmatched FORMAT directive ~C in ~S." character *sxcl-fmt-control*))
             (end
              (let ((segments '()) (separators '()) (last nil))
                (loop
                  (multiple-value-bind (segment delimiter) (sxcl--fmt-parse-sequence end)
                    (push segment segments)
                    (cond ((char= (first delimiter) #\;)
                           (push delimiter separators))
                          (t (setq last delimiter) (return)))))
                (rplaca (nthcdr 4 node)
                        (list (nreverse segments) (nreverse separators) last)))
              (push node nodes))
             (t (push node nodes)))))
        (t
         (let ((start *sxcl-fmt-position*))
           (loop :while (and (sxcl--fmt-character) (not (eql (sxcl--fmt-character) #\~)))
                 :do (incf *sxcl-fmt-position*))
           (push (subseq *sxcl-fmt-control* start *sxcl-fmt-position*) nodes)))))))

(defun sxcl--fmt-parse (control)
  (let* ((*sxcl-fmt-control* control) (*sxcl-fmt-position* 0)
         (nodes (sxcl--fmt-parse-sequence)))
    (when (= (logand (sxcl--fmt-validate-sequence nodes nil) 3) 3)
      (error "A line-prefix justification cannot be mixed with pretty directives."))
    nodes))

(defun sxcl--fmt-parameter-types (character)
  (case character
    ((#\A #\S) '(integer (integer 1 *) integer character))
    ((#\D #\B #\O #\X) '(integer character character (integer 1 *)))
    ((#\F) '((integer 0 *) (integer 0 *) integer character character))
    ((#\% #\& #\| #\~) '((integer 0 *)))
    ((#\T) '((integer 0 *) (integer 0 *)))
    ((#\C #\Newline) nil)
    (otherwise
     (sxcl--fmt-extended-parameter-types character))))

(defun sxcl--fmt-extended-parameter-types (character)
  (case character
    ((#\R) '((integer 2 36) integer character character (integer 1 *)))
    ((#\E #\G) '((integer 0 *) (integer 0 *) (integer 0 *) integer
                character character character))
    ((#\$) '((integer 0 *) (integer 0 *) (integer 0 *) character))
    ((#\* #\{) '((integer 0 *)))
    ((#\;) '((integer 0 *) (integer 0 *)))
    ((#\<) '((integer 0 *) (integer 1 *) (integer 0 *) character))
    ((#\[) '(integer))
    ((#\^) '(t t t))
    ((#\I) '(real))
    ((#\P #\? #\( #\) #\] #\} #\> #\W #\_) nil)
    ((#\/) ':user)
    (otherwise (error "Unknown FORMAT directive: ~C." character))))

(defun sxcl--fmt-check-directive (node)
  (let* ((character (first node))
         (types (sxcl--fmt-parameter-types character)))
    (unless (or (eq types ':user) (<= (length (second node)) (length types)))
      (error "Too many parameters for FORMAT directive ~C." character)))
  node)

(defun sxcl--fmt-validate-sequence (nodes within-justification-p)
  (let ((features 0))
    (dolist (node nodes features)
      (unless (stringp node)
        (sxcl--fmt-check-directive node)
        (let* ((character (first node))
               (group-p (sxcl--fmt-closing-character character))
               (data (and group-p (fifth node)))
               (logical-p (and (char= character #\<) (third (third data))))
               (pretty-p (or (find character "W_I") logical-p
                             (and (char= character #\T) (third node))))
               (justify-p (and (char= character #\<) (not logical-p))))
          (when pretty-p
            (when within-justification-p
              (error "Pretty directives cannot be nested inside FORMAT justification."))
            (setq features (logior features 1)))
          (when (and justify-p (second data) (third (first (second data))))
            (setq features (logior features 2)))
          (when group-p
            (dolist (segment (first data))
              (setq features
                    (logior features
                            (sxcl--fmt-validate-sequence segment
                                                (or justify-p within-justification-p)))))))))))

;;;; Output and arguments

(defun sxcl--fmt-emit (string)
  (write-string string *sxcl-fmt-stream*))

(defun sxcl--fmt-repeat-character (character count)
  (when (plusp count)
    (sxcl--fmt-emit (make-string count :initial-element character))))

(defun sxcl--fmt-output-column (stream)
  (sxcl--stream-column (sxcl--output stream)))

(defun sxcl--fmt-block-consumed (state tail index)
  (setf (sxcl--pp-context-remaining state) tail
        (sxcl--pp-context-count state) index))

(defun sxcl--fmt-argument ()
  (when *sxcl-fmt-logical-state*
    (sxcl--pp-block-pop *sxcl-fmt-logical-state*))
  (when (endp *sxcl-fmt-arguments*)
    (error "Not enough arguments for FORMAT."))
  (prog1 (car *sxcl-fmt-arguments*)
    (setq *sxcl-fmt-arguments* (cdr *sxcl-fmt-arguments*))
    (incf *sxcl-fmt-argument-index*)))

(defun sxcl--fmt-move (index)
  (unless (and (integerp index) (not (minusp index)))
    (error "FORMAT argument position is out of range: ~S." index))
  (cond
    ((>= index *sxcl-fmt-argument-index*)
     (dotimes (i (- index *sxcl-fmt-argument-index*)) (sxcl--fmt-argument)))
    (t
     (let ((tail *sxcl-fmt-original*))
       (dotimes (i index)
         (unless (consp tail) (error "FORMAT argument position is out of range: ~S." index))
         (setq tail (cdr tail)))
       (setq *sxcl-fmt-arguments* tail *sxcl-fmt-argument-index* index)
       (when *sxcl-fmt-logical-state*
         (sxcl--fmt-block-consumed *sxcl-fmt-logical-state* tail (+ *sxcl-fmt-logical-base-index* index)))))))

(defun sxcl--fmt-parameters (node)
  (let ((parameters
          (mapcar (lambda (parameter)
                    (case parameter
                      ((:argument) (sxcl--fmt-argument))
                      ((:remaining) (length *sxcl-fmt-arguments*))
                      (otherwise parameter)))
                  (second node)))
        (types (sxcl--fmt-parameter-types (first node))))
    (unless (eq types ':user)
      (loop :for value :in parameters
            :for type :in types
            :do (unless (or (null value) (typep value type))
                  (error 'type-error :datum value :expected-type type))))
    parameters))

(defun sxcl--fmt-p (parameters index default)
  (let ((value (nth index parameters)))
    (if (null value) default value)))

(defun sxcl--fmt-call-with-arguments (arguments function &optional logical-state (logical-base-index 0))
  (let ((*sxcl-fmt-arguments* arguments)
        (*sxcl-fmt-original* arguments)
        (*sxcl-fmt-argument-index* 0)
        (*sxcl-fmt-escape* (list nil))
        (*sxcl-fmt-logical-state* logical-state)
        (*sxcl-fmt-logical-base-index* logical-base-index))
    (catch *sxcl-fmt-escape* (funcall function))
    (values *sxcl-fmt-arguments* *sxcl-fmt-argument-index*)))

(defun sxcl--fmt-consume-remaining (remaining)
  (let ((available (list-length *sxcl-fmt-arguments*))
        (unused (list-length remaining)))
    (unless (and available unused (<= unused available))
      (error "A FORMAT function returned an invalid unused-arguments list."))
    (sxcl--fmt-move (+ *sxcl-fmt-argument-index* (- available unused)))))

(defun sxcl--fmt-adopt-remaining (remaining consumed)
  (setq *sxcl-fmt-arguments* remaining)
  (incf *sxcl-fmt-argument-index* consumed)
  (when *sxcl-fmt-logical-state*
    (sxcl--fmt-block-consumed *sxcl-fmt-logical-state* remaining (+ *sxcl-fmt-logical-base-index* *sxcl-fmt-argument-index*))))

(defun sxcl--fmt-capture (nodes)
  (let* ((stream (make-string-output-stream))
         (*sxcl-fmt-stream* stream))
    (sxcl--fmt-execute nodes)
    (get-output-stream-string stream)))

(defun sxcl--fmt-field-padding (length mincol colinc minpad)
  (unless (and (integerp colinc) (plusp colinc))
    (error "FORMAT column increment must be positive: ~S." colinc))
  (setq minpad (max 0 minpad))
  (+ minpad (* colinc (max 0 (ceiling (- mincol length minpad) colinc)))))

(defun sxcl--fmt-field (text parameters atsign-p)
  (unless parameters
    (return-from sxcl--fmt-field (sxcl--fmt-emit text)))
  (let ((padding (sxcl--fmt-field-padding (length text) (sxcl--fmt-p parameters 0 0)
                                 (sxcl--fmt-p parameters 1 1) (sxcl--fmt-p parameters 2 0)))
        (padchar (sxcl--fmt-p parameters 3 #\Space)))
    (when atsign-p (sxcl--fmt-repeat-character padchar padding))
    (sxcl--fmt-emit text)
    (unless atsign-p (sxcl--fmt-repeat-character padchar padding))))

(defun sxcl--fmt-object-text (object escape-p colon-p)
  ;; ~A prints as PRINC does, binding *PRINT-READABLY* to false; ~S prints as
  ;; PRIN1 does, under the caller's *PRINT-READABLY*.
  (let ((*print-escape* escape-p)
        (*print-readably* (and escape-p *print-readably*)))
    (cond ((and colon-p (null object)) "()")
          (t (with-output-to-string (stream)
               (write object :stream stream))))))

;;;; Integers and English numbers

(defun sxcl--fmt-integer-text (object base colon-p atsign-p comma interval)
  (let ((*print-base* base) (*print-radix* nil)
        (*print-escape* nil) (*print-readably* nil))
    (cond
      ((not (integerp object)) (sxcl--fmt-object-text object nil nil))
      ((not (or (minusp object) atsign-p colon-p))
       (sxcl--unsigned-digits object base))
      (t
       (let* ((digits (sxcl--unsigned-digits (abs object) base))
              (length (length digits))
              (stream (make-string-output-stream)))
         (when (or (minusp object) atsign-p)
           (write-char (if (minusp object) #\- #\+) stream))
         (dotimes (index length)
           (write-char (char digits index) stream)
           (when (and colon-p (< index (1- length))
                      (zerop (mod (- length index 1) interval)))
             (write-char comma stream)))
         (get-output-stream-string stream))))))

(defun sxcl--fmt-integer (object base parameters colon-p atsign-p)
  (let ((text (sxcl--fmt-integer-text object base colon-p atsign-p
                             (sxcl--fmt-p parameters 2 #\,) (sxcl--fmt-p parameters 3 3))))
    (when parameters
      (sxcl--fmt-repeat-character (sxcl--fmt-p parameters 1 #\Space) (- (sxcl--fmt-p parameters 0 0) (length text))))
    (sxcl--fmt-emit text)))

(defun sxcl--fmt-small-english (number)
  (let ((ones '#("zero" "one" "two" "three" "four" "five" "six" "seven"
                 "eight" "nine" "ten" "eleven" "twelve" "thirteen" "fourteen"
                 "fifteen" "sixteen" "seventeen" "eighteen" "nineteen"))
        (tens '#("" "" "twenty" "thirty" "forty" "fifty" "sixty"
                 "seventy" "eighty" "ninety")))
    (cond
      ((< number 20) (aref ones number))
      ((< number 100)
       (multiple-value-bind (ten one) (floor number 10)
         (cond ((zerop one) (aref tens ten))
               (t (concatenate 'string (aref tens ten) "-" (aref ones one))))))
      (t
       (multiple-value-bind (hundred rest) (floor number 100)
         (concatenate 'string (aref ones hundred) " hundred"
                      (if (zerop rest) ""
                          (concatenate 'string " " (sxcl--fmt-small-english rest)))))))))

(defun sxcl--fmt-scale-name (index)
  (let ((names '#("" "thousand" "million" "billion" "trillion" "quadrillion"
                  "quintillion" "sextillion" "septillion" "octillion"
                  "nonillion" "decillion" "undecillion" "duodecillion"
                  "tredecillion" "quattuordecillion" "quindecillion"
                  "sexdecillion" "septendecillion" "octodecillion"
                  "novemdecillion" "vigintillion")))
    (cond ((< index (length names)) (aref names index))
          (t (concatenate 'string (sxcl--fmt-scale-name (- index (1- (length names))))
                          " " (aref names (1- (length names))))))))

(defun sxcl--fmt-english (number ordinal-p)
  (unless (integerp number)
    (error 'type-error :datum number :expected-type 'integer))
  (let ((negative-p (minusp number))
        (number (abs number))
        (pieces '())
        (index 0))
    (cond
      ((zerop number) (push "zero" pieces))
      (t
       (loop :until (zerop number)
             :do (multiple-value-bind (quotient part) (floor number 1000)
                   (unless (zerop part)
                     (push (concatenate 'string (sxcl--fmt-small-english part)
                                        (if (zerop index) ""
                                            (concatenate 'string " " (sxcl--fmt-scale-name index))))
                           pieces))
                   (setq number quotient)
                   (incf index)))))
    (let ((stream (make-string-output-stream)))
      (when negative-p (write-string "minus " stream))
      (loop :for tail :on pieces
            :do (write-string (car tail) stream)
                (when (cdr tail) (write-char #\Space stream)))
      (let ((text (get-output-stream-string stream)))
        (cond
          ((not ordinal-p) text)
          (t
           (let* ((start (1+ (or (position-if (lambda (c) (find c " -")) text
                                              :from-end t)
                                -1)))
                  (word (subseq text start))
                  (irregular (cdr (assoc word '(("zero" . "zeroth") ("one" . "first")
                                                ("two" . "second") ("three" . "third")
                                                ("five" . "fifth") ("eight" . "eighth")
                                                ("nine" . "ninth") ("twelve" . "twelfth"))
                                         :test 'string=)))
                  (ordinal (cond (irregular irregular)
                                 ((char= (char word (1- (length word))) #\y)
                                  (concatenate 'string (subseq word 0 (1- (length word)))
                                               "ieth"))
                                 (t (concatenate 'string word "th")))))
             (concatenate 'string (subseq text 0 start) ordinal))))))))

(defun sxcl--fmt-roman (number old-p)
  (unless (and (integerp number) (<= 1 number (if old-p 4999 3999)))
    (error "A Roman numeral is outside its supported positive range: ~S." number))
  (let ((stream (make-string-output-stream))
        (entries (if old-p
                     '((1000 . "M") (500 . "D") (100 . "C") (50 . "L")
                       (10 . "X") (5 . "V") (1 . "I"))
                     '((1000 . "M") (900 . "CM") (500 . "D") (400 . "CD")
                       (100 . "C") (90 . "XC") (50 . "L") (40 . "XL")
                       (10 . "X") (9 . "IX") (5 . "V") (4 . "IV") (1 . "I")))))
    (dolist (entry entries)
      (loop :while (>= number (car entry))
            :do (write-string (cdr entry) stream)
                (decf number (car entry))))
    (get-output-stream-string stream)))

;;;; Floating-point output

(defun sxcl--fmt-decimal (digits point places &optional (minimum-integer 1))
  (let ((stream (make-string-output-stream))
        (length (length digits)))
    (dotimes (i (max 0 (- minimum-integer (max point 0))))
      (write-char #\0 stream))
    (dotimes (i (max point 0))
      (write-char (if (< i length) (char digits i) #\0) stream))
    (write-char #\. stream)
    (dotimes (i places)
      (let ((index (+ point i)))
        (write-char (if (<= 0 index (1- length)) (char digits index) #\0) stream)))
    (get-output-stream-string stream)))

(defun sxcl--fmt-sign (number atsign-p)
  (cond ((sxcl--negative-p number) "-")
        (atsign-p "+")
        (t "")))

(defun sxcl--fmt-real (number)
  (cond ((floatp number) number)
        (t (float number 1.0f0))))

(defun sxcl--fmt-float-field (text width overflow padchar &optional forced-overflow-p)
  (cond
    ((and width overflow (or forced-overflow-p (> (length text) width)))
     (sxcl--fmt-repeat-character overflow width))
    (t
     (when width (sxcl--fmt-repeat-character padchar (max 0 (- width (length text)))))
     (sxcl--fmt-emit text))))

(defun sxcl--fmt-omit-leading-zero (text width)
  (let ((start (if (find (char text 0) "+-") 1 0)))
    (cond ((and width (> (length text) width)
                (< (1+ start) (length text))
                (char= (char text start) #\0) (char= (char text (1+ start)) #\.))
           (concatenate 'string (subseq text 0 start) (subseq text (1+ start))))
          (t text))))

(defun sxcl--fmt-fixed-text (number width places scale atsign-p)
  (let ((sign (sxcl--fmt-sign number atsign-p))
        (free-p (null places)))
    (flet ((text (digits point places)
             (let ((body (sxcl--fmt-decimal digits point places)))
               (when free-p
                 (setq body (string-right-trim "0" body))
                 (when (char= (char body (1- (length body))) #\.)
                   (setq body (concatenate 'string body "0"))))
               (when (and width (> (+ (length sign) (length body)) width)
                          (> (length body) 2)
                          (char= (char body 0) #\0)
                          (char= (char body 1) #\.))
                 (setq body (subseq body 1)))
               (concatenate 'string sign body))))
      (when places
        (return-from sxcl--fmt-fixed-text
          (multiple-value-bind (rounded point) (sxcl--fixed-digits number (+ places scale))
            (text rounded (+ point scale) places))))
      (multiple-value-bind (short point) (sxcl--shortest-digits (sxcl--fmt-real (abs number)))
        (let* ((point (+ point scale))
               (places (max 1 (- (length short) point)))
               (free (text short point places)))
          (when (or (null width) (<= (length free) width))
            (return-from sxcl--fmt-fixed-text free))
          (setq places (min places (max 0 (- width (length sign) (max 1 point) 1))))
          (loop
            (multiple-value-bind (rounded point) (sxcl--fixed-digits number (+ places scale))
              (let ((result (text rounded (+ point scale) places)))
                (when (or (zerop places) (<= (length result) width)) (return result))))
            (decf places)))))))

(defun sxcl--fmt-fixed (number parameters atsign-p)
  (cond
    ((not (realp number)) (sxcl--fmt-integer number 10 (list (first parameters)) nil atsign-p))
    (t
     (let* ((width (first parameters))
            (places (second parameters))
            (scale (sxcl--fmt-p parameters 2 0))
            (text (sxcl--fmt-fixed-text number width places scale atsign-p)))
       (sxcl--fmt-float-field text width (fourth parameters) (sxcl--fmt-p parameters 4 #\Space))))))

(defun sxcl--fmt-exponent-marker (number)
  (cond ((typep number *read-default-float-format*) #\e)
        ((typep number 'single-float) #\f)
        (t #\d)))

(defun sxcl--fmt-exponential-text (number places exponent-digits scale marker atsign-p)
  (let ((value (sxcl--fmt-real (abs number))))
    (multiple-value-bind (short point) (sxcl--shortest-digits value)
      (let* ((free-p (null places))
             (exponent (- point scale))
             (minimum (if (plusp scale) (1- scale) (1+ (- scale))))
             (bad-scale-p (and places (< places minimum)))
             (places (max minimum
                          (or places (if (plusp scale)
                                         (max scale (1- (length short)))
                                         (- (length short) scale)))))
             (fractional (if (plusp scale) (- places scale -1) places))
             (rounding-places (- fractional exponent)))
        (multiple-value-bind (rounded rounded-point)
            (cond (free-p (values short point))
                  (t (sxcl--fixed-digits number rounding-places)))
          (let ((mantissa-point (- rounded-point exponent)))
            (when (and (not (zerop value)) (> mantissa-point scale))
              (incf exponent)
              (setq rounding-places (1- rounding-places))
              (multiple-value-bind (new-digits new-point)
                  (sxcl--fixed-digits number rounding-places)
                (setq rounded new-digits mantissa-point (- new-point exponent))))
            (let* ((body (sxcl--fmt-decimal rounded mantissa-point fractional))
                   (exponent-text (sxcl--unsigned-digits (abs exponent) 10)))
              (values
               (concatenate 'string (sxcl--fmt-sign number atsign-p) body (string marker)
                            (if (minusp exponent) "-" "+")
                            (make-string (max 0 (- (or exponent-digits 0)
                                                   (length exponent-text)))
                                         :initial-element #\0)
                            exponent-text)
               (or bad-scale-p
                   (and exponent-digits (> (length exponent-text) exponent-digits)))))))))))

(defun sxcl--fmt-exponential (number parameters atsign-p)
  (cond
    ((not (realp number)) (sxcl--fmt-integer number 10 (list (first parameters)) nil atsign-p))
    (t
     (let* ((width (first parameters))
            (places (second parameters))
            (exponent-digits (third parameters))
            (scale (sxcl--fmt-p parameters 3 1))
            (marker (sxcl--fmt-p parameters 6 (sxcl--fmt-exponent-marker (sxcl--fmt-real number)))))
       (multiple-value-bind (text overflow-p)
           (sxcl--fmt-exponential-text number places exponent-digits scale marker atsign-p)
         (setq text (sxcl--fmt-omit-leading-zero text width))
         (when (and width (null places) (> (length text) width))
           (let ((reduction (- (length text) width)))
             (multiple-value-bind (short point) (sxcl--shortest-digits (sxcl--fmt-real (abs number)))
               (declare (ignore point))
               (multiple-value-bind (new-text new-overflow-p)
                   (sxcl--fmt-exponential-text number
                                      (max 0 (- (max 1 (1- (length short))) reduction))
                                      exponent-digits scale marker atsign-p)
                 (setq text (sxcl--fmt-omit-leading-zero new-text width) overflow-p new-overflow-p)))))
         (sxcl--fmt-float-field text width (fifth parameters) (sxcl--fmt-p parameters 5 #\Space) overflow-p))))))

(defun sxcl--fmt-general (number parameters atsign-p)
  (cond
    ((not (realp number)) (sxcl--fmt-integer number 10 (list (first parameters)) nil atsign-p))
    (t
     (multiple-value-bind (short point) (sxcl--shortest-digits (sxcl--fmt-real (abs number)))
       (let* ((places (sxcl--fmt-p parameters 1 (max (length short) (min point 7))))
              (fractional (- places point))
              (exponent-width (if (third parameters) (+ 2 (third parameters)) 4)))
         (cond
           ((<= 0 fractional places)
            (sxcl--fmt-fixed number (list (and (first parameters) (- (first parameters) exponent-width))
                                 fractional 0 (fifth parameters) (sxcl--fmt-p parameters 5 #\Space))
                    atsign-p)
            (sxcl--fmt-repeat-character #\Space exponent-width))
           (t (sxcl--fmt-exponential number parameters atsign-p))))))))

(defun sxcl--fmt-monetary (number parameters colon-p atsign-p)
  (cond
    ((not (realp number)) (sxcl--fmt-integer number 10 (list (third parameters)) nil atsign-p))
    (t
     (let ((places (sxcl--fmt-p parameters 0 2))
           (minimum (sxcl--fmt-p parameters 1 1))
           (width (sxcl--fmt-p parameters 2 0))
           (padchar (sxcl--fmt-p parameters 3 #\Space)))
       (multiple-value-bind (rounded point) (sxcl--fixed-digits number places)
         (let* ((body (sxcl--fmt-decimal rounded point places minimum))
                (sign (sxcl--fmt-sign number atsign-p))
                (padding (max 0 (- width (length body) (length sign)))))
           (when colon-p (sxcl--fmt-emit sign))
           (sxcl--fmt-repeat-character padchar padding)
           (unless colon-p (sxcl--fmt-emit sign))
           (sxcl--fmt-emit body)))))))

;;;; Recursive control

(defun sxcl--fmt-interpret (control)
  (cond ((stringp control) (sxcl--fmt-execute (sxcl--fmt-parse control)))
        ((functionp control)
         (sxcl--fmt-consume-remaining
          (apply control *sxcl-fmt-stream* *sxcl-fmt-arguments*)))
        (t (error 'type-error :datum control :expected-type '(or string function)))))

(defun sxcl--fmt-conditional (node parameters)
  (let* ((data (fifth node))
         (segments (first data))
         (separators (second data))
         (colon-p (third node))
         (atsign-p (fourth node)))
    (when (and colon-p atsign-p)
      (error "A FORMAT conditional cannot have both modifiers."))
    (cond
      (atsign-p
       (when (sxcl--fmt-argument)
         (sxcl--fmt-move (1- *sxcl-fmt-argument-index*))
         (sxcl--fmt-execute (first segments))))
      (colon-p (sxcl--fmt-execute (nth (if (sxcl--fmt-argument) 1 0) segments)))
      (t
       (let* ((index (or (first parameters) (sxcl--fmt-argument)))
              (default-p (and separators (third (car (last separators)))))
              (limit (if default-p (1- (length segments)) (length segments))))
         (cond ((and (integerp index) (<= 0 index) (< index limit))
                (sxcl--fmt-execute (nth index segments)))
               (default-p (sxcl--fmt-execute (car (last segments))))))))))

(defun sxcl--fmt-iteration (node parameters)
  (let* ((body (first (first (fifth node))))
         (control (and (null body) (sxcl--fmt-argument)))
         (atsign-p (fourth node))
         (colon-p (third node))
         (arguments (cond (atsign-p *sxcl-fmt-arguments*) (t (sxcl--fmt-argument))))
         (maximum (first parameters))
         (force-p (third (third (fifth node))))
         (*sxcl-fmt-iteration-exit* (list nil))
         (*sxcl-fmt-sublist-iteration-p* colon-p)
         (consumed 0)
         (remaining arguments))
    (let ((function
            (lambda ()
              (let ((count 0) (before nil))
                (catch *sxcl-fmt-iteration-exit*
                  (loop
                    (when (or (and maximum (>= count maximum))
                              (and (null *sxcl-fmt-arguments*) (not (and force-p (zerop count)))))
                      (return))
                    (setq before *sxcl-fmt-argument-index*)
                    (cond
                      (colon-p
                       (let* ((sublist (and *sxcl-fmt-arguments* (sxcl--fmt-argument)))
                              (*sxcl-fmt-outer-arguments* *sxcl-fmt-arguments*))
                         (sxcl--fmt-call-with-arguments
                          sublist (lambda () (cond (control (sxcl--fmt-interpret control))
                                                  (t (sxcl--fmt-execute body)))))))
                      (control (sxcl--fmt-interpret control))
                      (t (sxcl--fmt-execute body)))
                    (when (and (null maximum) *sxcl-fmt-arguments*
                               (<= *sxcl-fmt-argument-index* before))
                      (error "Unbounded FORMAT iteration consumed no arguments."))
                    (incf count)))))))
      (let ((*sxcl-fmt-arguments* arguments)
            (*sxcl-fmt-original* arguments)
            (*sxcl-fmt-argument-index* 0)
            (*sxcl-fmt-escape* *sxcl-fmt-iteration-exit*)
            (*sxcl-fmt-logical-state* (and atsign-p *sxcl-fmt-logical-state*))
            (*sxcl-fmt-logical-base-index* (if atsign-p (+ *sxcl-fmt-logical-base-index* *sxcl-fmt-argument-index*) 0)))
        (funcall function)
        (setq remaining *sxcl-fmt-arguments* consumed *sxcl-fmt-argument-index*)))
    (when atsign-p (sxcl--fmt-adopt-remaining remaining consumed))))

(defun sxcl--fmt-escape (parameters colon-p atsign-p)
  (when atsign-p (error "An at-sign is not valid on FORMAT escape-upward."))
  (when (and colon-p (not *sxcl-fmt-sublist-iteration-p*))
    (error "A colon escape-upward requires a sublist iteration."))
  (let ((exit-p
          (cond
            ((> (length parameters) 3) (error "Too many FORMAT escape-upward parameters."))
            ((third parameters) (<= (first parameters) (second parameters) (third parameters)))
            ((second parameters) (eql (first parameters) (second parameters)))
            ((first parameters) (eql (first parameters) 0))
            (t (null (if colon-p *sxcl-fmt-outer-arguments* *sxcl-fmt-arguments*))))))
    (when exit-p (throw (if colon-p *sxcl-fmt-iteration-exit* *sxcl-fmt-escape*) nil))))

(defun sxcl--fmt-case-conversion (node)
  (let* ((stream (make-string-output-stream))
         (destination *sxcl-fmt-stream*))
    (setf (sxcl--stream-column stream) (sxcl--fmt-output-column destination))
    (unwind-protect
         (let ((*sxcl-fmt-stream* stream))
           (sxcl--fmt-execute (first (first (fifth node)))))
      (let* ((text (get-output-stream-string stream))
             (text (cond ((and (third node) (fourth node)) (string-upcase text))
                         ((third node) (string-capitalize text))
                         (t (string-downcase text))))
             (*sxcl-fmt-stream* destination))
        (when (and (fourth node) (not (third node)))
          (let ((first (position-if 'alphanumericp text)))
            (when first
              (setf (char text first) (char-upcase (char text first))))))
        (sxcl--fmt-emit text)))))

;;;; Layout and logical blocks

(defun sxcl--fmt-justification (node parameters)
  (let* ((data (fifth node))
         (segments (first data))
         (separators (second data))
         (prefix-p (and separators (third (first separators))))
         (prefix "")
         (prefix-parameters nil)
         (pieces '())
         (*sxcl-fmt-escape* (list nil)))
    (catch *sxcl-fmt-escape*
      (loop :for segment :in segments
            :for index :from 0
            :do (let ((text (sxcl--fmt-capture segment)))
                  (cond ((and prefix-p (zerop index))
                         (setq prefix text prefix-parameters (sxcl--fmt-parameters (first separators))))
                        (t (push text pieces))))))
    (setq pieces (nreverse pieces))
    (let* ((left-p (or (third node) (and (= (length pieces) 1) (not (fourth node)))))
           (right-p (fourth node))
           (gaps (+ (max 0 (1- (length pieces))) (if (third node) 1 0) (if right-p 1 0)))
           (total (reduce '+ pieces :key 'length :initial-value 0))
           (mincol (sxcl--fmt-p parameters 0 0))
           (colinc (sxcl--fmt-p parameters 1 1))
           (required (+ total (* gaps (sxcl--fmt-p parameters 2 0))))
           (gaps (max 1 gaps))
           (width (+ mincol (* colinc (max 0 (ceiling (- required mincol) colinc)))))
           (padding (- width total))
           (padchar (sxcl--fmt-p parameters 3 #\Space))
           (column (sxcl--fmt-output-column *sxcl-fmt-stream*)))
      (when (and prefix-p (> (+ column width (sxcl--fmt-p prefix-parameters 0 0))
                                  (sxcl--fmt-p prefix-parameters 1
                                      (or *print-right-margin* 72))))
        (sxcl--fmt-emit prefix))
      (let ((gap 0))
        (flet ((pad ()
                 (incf gap)
                 (sxcl--fmt-repeat-character padchar (+ (floor padding gaps)
                                                (if (> gap (- gaps (mod padding gaps))) 1 0)))))
          (when left-p (pad))
          (loop :for tail :on pieces
                :do (sxcl--fmt-emit (car tail))
                    (when (cdr tail) (pad)))
          (when right-p (pad)))))))

(defun sxcl--fmt-literal-segment (nodes)
  (unless (every 'stringp nodes)
    (error "A FORMAT logical block's prefix and suffix must be literal text."))
  (apply 'concatenate 'string nodes))

(defun sxcl--fmt-fill-literals (nodes)
  (let ((result '()) (after-newline-p nil))
    (dolist (node nodes)
      (cond
        ((stringp node)
         (let ((start 0) (length (length node)))
           (dotimes (i length)
             (when (and (char= (char node i) #\Space)
                        (or (= i (1- length)) (char/= (char node (1+ i)) #\Space)))
               (push (subseq node start (1+ i)) result)
               (unless (and after-newline-p (zerop start)
                            (char= (char node 0) #\Space))
                 (push (list #\_ nil t nil nil) result))
               (setq start (1+ i))))
           (when (< start length) (push (subseq node start) result))
           (unless (zerop length) (setq after-newline-p nil))))
        (t
         ;; A nested logical block owns its own fill policy.
         (when (find (first node) "([{")
           (let ((copy (copy-list node))
                 (data (fifth node)))
             (setf (fifth copy) (cons (mapcar 'sxcl--fmt-fill-literals (first data)) (rest data)))
             (setq node copy)))
         (push node result)
         (setq after-newline-p (char= (first node) #\Newline)))))
    (nreverse result)))

(defun sxcl--fmt-logical-block (node)
  (let* ((data (fifth node))
         (segments (first data))
         (count (length segments))
         (colon-p (third node))
         (atsign-p (fourth node))
         (prefix (cond ((> count 1) (sxcl--fmt-literal-segment (first segments)))
                       (colon-p "(")
                       (t "")))
         (suffix (cond ((> count 2) (sxcl--fmt-literal-segment (third segments)))
                       (colon-p ")")
                       (t "")))
         (body (if (> count 1) (second segments) (first segments)))
         (per-line-p (and (second data) (fourth (first (second data)))))
         (object (cond (atsign-p *sxcl-fmt-arguments*) (t (sxcl--fmt-argument)))))
    (when (> count 3) (error "Too many segments in a FORMAT logical block."))
    (when (fourth (third data)) (setq body (sxcl--fmt-fill-literals body)))
    (sxcl--pp-call-with-logical-block
     *sxcl-fmt-stream* object
     (lambda (stream state)
       (let ((*sxcl-fmt-stream* stream))
         (sxcl--fmt-call-with-arguments object (lambda () (sxcl--fmt-execute body)) state)))
     :prefix prefix :suffix suffix :per-line-prefix-p per-line-p)
    (when atsign-p
      (loop :while *sxcl-fmt-arguments* :do (sxcl--fmt-argument)))))

(defun sxcl--fmt-tab (parameters colon-p atsign-p)
  (let ((column (sxcl--fmt-p parameters 0 1))
        (increment (sxcl--fmt-p parameters 1 1))
        (kind (cond (colon-p (if atsign-p ':section-relative ':section))
                    (atsign-p ':line-relative)
                    (t ':line))))
    (when (or colon-p (sxcl--pp-context-for *sxcl-fmt-stream*))
      (return-from sxcl--fmt-tab (pprint-tab kind column increment *sxcl-fmt-stream*)))
    (sxcl--fmt-repeat-character #\Space (sxcl--pp-tab-width kind column increment (sxcl--fmt-output-column *sxcl-fmt-stream*) 0))))

(defun sxcl--fmt-user-function (name)
  (let* ((name (string-upcase name))
         (colon (position #\: name))
         (package (if colon (find-package (subseq name 0 colon))
                      (find-package "COMMON-LISP-USER")))
         (start (cond ((null colon) 0)
                      ((and (< (1+ colon) (length name))
                            (char= (char name (1+ colon)) #\:)) (+ colon 2))
                      (t (1+ colon))))
         (symbol (and package (find-symbol (subseq name start) package))))
    (unless (and symbol (fboundp symbol))
      (error "Undefined FORMAT function ~S." name))
    symbol))

(defun sxcl--fmt-write-object (object colon-p atsign-p)
  (let ((*print-pretty* (or colon-p *print-pretty*))
        (*print-level* (if atsign-p nil *print-level*))
        (*print-length* (if atsign-p nil *print-length*)))
    (write object :stream *sxcl-fmt-stream*)))

;;;; Directive dispatch

(defun sxcl--fmt-object (object escape-p colon-p parameters atsign-p)
  (cond ((or parameters (and colon-p (null object)))
         (sxcl--fmt-field (sxcl--fmt-object-text object escape-p colon-p) parameters atsign-p))
        (escape-p (prin1 object *sxcl-fmt-stream*))
        (t (princ object *sxcl-fmt-stream*))))

(defun sxcl--fmt-execute-directive (node)
  (let* ((character (first node))
         (parameters (sxcl--fmt-parameters node))
         (colon-p (third node))
         (atsign-p (fourth node)))
    (case character
      ((#\A #\S)
       (sxcl--fmt-object (sxcl--fmt-argument) (char= character #\S) colon-p parameters atsign-p))
      ((#\D #\B #\O #\X)
       (sxcl--fmt-integer (sxcl--fmt-argument) (case character ((#\B) 2) ((#\O) 8) ((#\X) 16)
                                  (otherwise 10))
                 parameters colon-p atsign-p))
      ((#\C)
       (let ((character (sxcl--fmt-argument)))
         (cond ((and atsign-p (not colon-p))
                (sxcl--fmt-emit (let ((*print-escape* t) (*print-readably* nil))
                         (write-to-string character))))
               (colon-p
                (sxcl--fmt-emit (if (and (graphic-char-p character) (not (char= character #\Space)))
                           (string character)
                           (or (char-name character) (string character)))))
               (t (sxcl--fmt-emit (string character))))))
      ((#\F) (sxcl--fmt-fixed (sxcl--fmt-argument) parameters atsign-p))
      ((#\%) (sxcl--fmt-repeat-character #\Newline (sxcl--fmt-p parameters 0 1)))
      ((#\&)
       (let ((count (sxcl--fmt-p parameters 0 1)))
         (when (plusp count)
           (fresh-line *sxcl-fmt-stream*)
           (sxcl--fmt-repeat-character #\Newline (1- count)))))
      ((#\|) (sxcl--fmt-repeat-character #\Page (sxcl--fmt-p parameters 0 1)))
      ((#\~) (sxcl--fmt-repeat-character #\~ (sxcl--fmt-p parameters 0 1)))
      ((#\Newline) (when atsign-p (sxcl--fmt-emit (string #\Newline))))
      ((#\T) (sxcl--fmt-tab parameters colon-p atsign-p))
      (otherwise
       (sxcl--fmt-execute-extended-directive node parameters)))))

(defun sxcl--fmt-execute-extended-directive (node parameters)
  (let ((character (first node))
        (colon-p (third node))
        (atsign-p (fourth node)))
    (case character
      ((#\R)
       (let ((number (sxcl--fmt-argument)))
         (cond ((first parameters)
                (sxcl--fmt-integer number (first parameters) (cdr parameters) colon-p atsign-p))
               (atsign-p (sxcl--fmt-emit (sxcl--fmt-roman number colon-p)))
               (t (sxcl--fmt-emit (sxcl--fmt-english number colon-p))))))
      ((#\P)
       (when colon-p (sxcl--fmt-move (1- *sxcl-fmt-argument-index*)))
       (let ((one-p (eql (sxcl--fmt-argument) 1)))
         (sxcl--fmt-emit (cond (atsign-p (if one-p "y" "ies"))
                      (one-p "")
                      (t "s")))))
      ((#\E) (sxcl--fmt-exponential (sxcl--fmt-argument) parameters atsign-p))
      ((#\G) (sxcl--fmt-general (sxcl--fmt-argument) parameters atsign-p))
      ((#\$) (sxcl--fmt-monetary (sxcl--fmt-argument) parameters colon-p atsign-p))
      ((#\*)
       (sxcl--fmt-move (cond (atsign-p (sxcl--fmt-p parameters 0 0))
                    (colon-p (- *sxcl-fmt-argument-index* (sxcl--fmt-p parameters 0 1)))
                    (t (+ *sxcl-fmt-argument-index* (sxcl--fmt-p parameters 0 1))))))
      ((#\?)
       (let* ((control (sxcl--fmt-argument))
              (arguments (cond (atsign-p *sxcl-fmt-arguments*) (t (sxcl--fmt-argument)))))
         (multiple-value-bind (remaining consumed)
             (sxcl--fmt-call-with-arguments arguments (lambda () (sxcl--fmt-interpret control))
                                   (and atsign-p *sxcl-fmt-logical-state*)
                                   (if atsign-p (+ *sxcl-fmt-logical-base-index* *sxcl-fmt-argument-index*) 0))
           (when atsign-p (sxcl--fmt-adopt-remaining remaining consumed)))))
      ((#\() (sxcl--fmt-case-conversion node))
      ((#\[) (sxcl--fmt-conditional node parameters))
      ((#\{) (sxcl--fmt-iteration node parameters))
      ((#\<)
       (cond
             ((third (third (fifth node))) (sxcl--fmt-logical-block node))
             (t (sxcl--fmt-justification node parameters))))
      ((#\^) (sxcl--fmt-escape parameters colon-p atsign-p))
      ((#\/)
       (let ((function (sxcl--fmt-user-function (fifth node)))
             (argument (sxcl--fmt-argument)))
         (apply function *sxcl-fmt-stream* argument colon-p atsign-p parameters)))
      ((#\W) (sxcl--fmt-write-object (sxcl--fmt-argument) colon-p atsign-p))
      ((#\_)
       (pprint-newline (cond ((and colon-p atsign-p) ':mandatory)
                                (colon-p ':fill)
                                (atsign-p ':miser)
                                (t ':linear))
                          *sxcl-fmt-stream*))
      ((#\I) (pprint-indent (if colon-p ':current ':block) (sxcl--fmt-p parameters 0 0) *sxcl-fmt-stream*))
      (otherwise (error "Unknown FORMAT directive: ~C." character)))))

(defun sxcl--fmt-execute (nodes)
  (dolist (node nodes)
    (cond ((stringp node) (sxcl--fmt-emit node))
          (t (sxcl--fmt-execute-directive node)))))

(defun sxcl--fmt-call-with-format (stream arguments function)
  (let ((*sxcl-fmt-stream* stream))
    (let ((*sxcl-fmt-iteration-exit* nil)
          (*sxcl-fmt-sublist-iteration-p* nil)
          (*sxcl-fmt-outer-arguments* nil))
      (sxcl--fmt-call-with-arguments arguments function))))

(defun sxcl--fmt-format (stream control arguments &optional formatter-p)
  (cond (formatter-p (apply control stream arguments))
        (t (sxcl--fmt-call-with-format stream arguments (lambda () (sxcl--fmt-interpret control))))))

(defun sxcl--fmt-format-destination (destination control arguments &optional formatter-p)
  (cond
    ((null destination)
     (with-output-to-string (stream)
       (sxcl--fmt-format stream control arguments formatter-p)))
    ((stringp destination)
     (unless (array-has-fill-pointer-p destination)
       (error "A FORMAT string destination must have a fill pointer."))
     ;; The stream starts at the column where the string's contents end.
     (with-output-to-string (stream destination)
       (sxcl--fmt-format stream control arguments formatter-p))
     nil)
    (t
     (sxcl--fmt-format (if (eq destination t) *standard-output* destination)
              control arguments formatter-p)
     nil)))

(defun format (destination control &rest arguments)
  "Format CONTROL with ARGUMENTS, writing to DESTINATION as in CL:FORMAT.
NIL returns a new string, T writes to *STANDARD-OUTPUT*, a string with a
fill pointer is extended, and a stream is written directly."
  (sxcl--fmt-format-destination destination control arguments))

;; FORMATTER expansions in older compiled units call this entry with
;; (code width pad body) constants. Convert only when such a unit runs.
(defun sxcl--fmt-old-node (part)
  (if (stringp part) part
    (destructuring-bind (code width pad &optional body) part
      (let* ((ch (char-upcase (char code (1- (length code)))))
             (end (sxcl--fmt-closing-character ch))
             (params (cond ((find ch "FE") body)
                           ((find ch "DBOX") (list width pad))
                           ((and (eql ch #\T) (integerp pad)) (list width pad))
                           (width (list width))))
             (group
              (when end
                (let ((clauses (if (eql ch #\[) (cdr body) (list body))))
                  (list (mapcar (lambda (clause) (mapcar #'sxcl--fmt-old-node clause)) clauses)
                        (when (and (eql ch #\[) (car body)) (list (list #\; nil t)))
                        (list end))))))
        (list ch params (and (find #\: code) t) (and (find #\@ code) t) group)))))

(defun sxcl--format-parts (stream parts arguments)
  (values (sxcl--fmt-call-with-format stream arguments
            (lambda () (sxcl--fmt-execute (mapcar #'sxcl--fmt-old-node parts))))))

(defun sxcl--fmt-compiled-node (node)
  (cond
    ((stringp node) `(sxcl--fmt-emit ,node))
    ((find (first node) "ASDBOX")
     (let ((parameters (gensym))
           (character (first node))
           (colon-p (third node))
           (atsign-p (fourth node)))
       `(let ((,parameters ,(and (second node) `(sxcl--fmt-parameters ',node))))
          ,(cond
             ((find character "AS")
              `(sxcl--fmt-object (sxcl--fmt-argument) ,(char= character #\S) ,colon-p ,parameters ,atsign-p))
             (t `(sxcl--fmt-integer (sxcl--fmt-argument)
                           ,(case character ((#\B) 2) ((#\O) 8) ((#\X) 16)
                                  (otherwise 10))
                           ,parameters ,colon-p ,atsign-p))))))
    (t `(sxcl--fmt-execute-directive ',node))))

(defun sxcl--fmt-formatter (control)
  (unless (stringp control) (error "FORMATTER requires a literal control string."))
  (let ((forms (mapcar 'sxcl--fmt-compiled-node (sxcl--fmt-parse control))))
    `(lambda (stream &rest arguments)
       (values (sxcl--fmt-call-with-format stream arguments (lambda () ,@forms))))))

(defun sxcl--fmt-format-expansion (form arguments)
  (cond
    ((and (consp arguments) (consp (cdr arguments)) (stringp (second arguments)))
     (handler-case
         `(sxcl--fmt-format-destination ,(first arguments) ,(sxcl--fmt-formatter (second arguments))
                               (list ,@(cddr arguments)) t)
       (simple-error ()
         ;; Leave malformed controls to signal when FORMAT is executed.
         form)))
    (t form)))

(defmacro formatter (control)
  "Return a formatting function for the constant control string CONTROL."
  (sxcl--fmt-formatter control))

(define-compiler-macro format (&whole form &rest arguments)
  (sxcl--fmt-format-expansion form arguments))
