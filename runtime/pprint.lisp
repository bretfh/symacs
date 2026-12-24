;;;; pprint.lisp --- Logical blocks and dispatch on SXCL character streams
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Layout and standard printers adapted from Miser bd780c8,
;;;; src/pprint/{pprint,columns}.lisp. See MISER-LICENSE.
;;;;
;;;; Capture each logical block once. Measure its events at the final
;;;; output column, including suffixes of enclosing blocks. Nested writes
;;;; share the printer's object graph even while their text is buffered.

(defvar sxcl--pp-contexts nil)
(defvar sxcl--pp-checked-tail nil)

(defstruct (sxcl--pp-document (:constructor sxcl--pp-document (prefix suffix per-line-p events)))
  prefix suffix per-line-p events)

(defstruct (sxcl--pp-context (:constructor sxcl--pp-context (stream remaining escape)))
  stream remaining escape
  (count 0)
  (events '())
  (seen nil))

(defstruct (sxcl--pp-dispatch-table (:constructor sxcl--pp-dispatch-table (&optional entries)))
  (entries '()))

(defstruct (sxcl--pp-frame (:constructor sxcl--pp-frame (start prefix-start prefix suffix broken-p miser-p)))
  start prefix-start prefix suffix broken-p miser-p
  (indent 0)
  (section 0)
  (line 0))

(defun sxcl--pp-context-for (stream)
  (find stream sxcl--pp-contexts :key 'sxcl--pp-context-stream :test 'eq))

(defun sxcl--pp-flush-context (context)
  (let ((text (get-output-stream-string (sxcl--pp-context-stream context))))
    (unless (zerop (length text))
      (push text (sxcl--pp-context-events context)))))

(defun sxcl--pp-event (stream event)
  (when *print-pretty*
    (let ((context (sxcl--pp-context-for (sxcl--output stream))))
      (when context
        (sxcl--pp-flush-context context)
        (push event (sxcl--pp-context-events context)))))
  nil)

(defun sxcl--pp-tab-width (kind colnum colinc column section)
  "Return the number of spaces to the requested line or section tab stop."
  (let* ((origin (if (member kind '(:section :section-relative)) section 0))
         (relative (- column origin)))
    (cond
      ((member kind '(:line-relative :section-relative))
       (+ colnum (if (zerop colinc) 0 (mod (- (+ relative colnum)) colinc))))
      ((< relative colnum) (- colnum relative))
      ((zerop colinc) 0)
      (t (- colinc (mod (- relative colnum) colinc))))))

(defun pprint-newline (kind &optional stream)
  "Request a :LINEAR, :FILL, :MISER, or :MANDATORY newline on a pretty STREAM."
  (unless (member kind '(:linear :fill :miser :mandatory))
    (error 'type-error :datum kind :expected-type '(member :linear :fill :miser :mandatory)))
  (sxcl--pp-event stream (list :newline kind)))

(defun pprint-indent (relative-to n &optional stream)
  "Set indentation N ems from :BLOCK or :CURRENT in the innermost logical block."
  (unless (member relative-to '(:block :current))
    (error "Invalid pretty indentation origin: ~S." relative-to))
  (unless (realp n) (error 'type-error :datum n :expected-type 'real))
  (sxcl--pp-event stream (list :indent relative-to (round n))))

(defun pprint-tab (kind colnum colinc &optional stream)
  "Insert a :LINE, :SECTION, :LINE-RELATIVE, or :SECTION-RELATIVE tab."
  (unless (member kind '(:line :section :line-relative :section-relative))
    (error "Invalid pretty tab kind: ~S." kind))
  (dolist (number (list colnum colinc))
    (unless (and (integerp number) (not (minusp number)))
      (error 'type-error :datum number :expected-type '(integer 0 *))))
  (sxcl--pp-event stream (list :tab kind colnum colinc)))

(defun sxcl--pp-flat-column (events column section margin section-only-p &optional (end-padding 0))
  "Measure flat EVENTS up to MARGIN, or return NIL at an unavoidable break."
  (let ((pending 0))
    (dolist (event events (and (<= (+ column end-padding) margin) column))
      (cond
        ((stringp event)
         (when (find #\Newline event) (return nil))
         (setq column (sxcl--advance-column column event))
         (let ((last (position-if (lambda (c) (char/= c #\Space)) event :from-end t)))
           (setq pending (if last (- (length event) last 1) (+ pending (length event))))))
        ((sxcl--pp-document-p event)
         (incf column (length (sxcl--pp-document-prefix event)))
         (setq column (sxcl--pp-flat-column (sxcl--pp-document-events event) column column margin nil
                                    (length (sxcl--pp-document-suffix event))))
         (unless column (return nil))
         (incf column (length (sxcl--pp-document-suffix event)))
         (setq pending 0))
        (t
         (case (first event)
           ((:newline)
            (when (eq (second event) :mandatory) (return nil))
            (when section-only-p (return (values (and (<= column margin) column) t)))
            (setq section column))
           ((:tab)
            (let ((width (sxcl--pp-tab-width (second event) (third event) (fourth event)
                                    column section)))
              (incf column width)
              (incf pending width))))))
      (when (> (- column pending) margin) (return nil)))))

;;;; Rendering

(defvar sxcl--pp-render-stream)
(defvar sxcl--pp-render-column)
(defvar sxcl--pp-render-margin)
(defvar sxcl--pp-render-line)
(defvar sxcl--pp-pending-spaces)
(defvar sxcl--pp-frames)
(defvar sxcl--pp-render-exit)

(defun sxcl--pp-section-column (events column section suffix continuations whole-block-p)
  (multiple-value-bind (end boundary-p)
      (sxcl--pp-flat-column events column section sxcl--pp-render-margin (not whole-block-p))
    (unless end (return-from sxcl--pp-section-column nil))
    (when boundary-p (return-from sxcl--pp-section-column end))
    (incf end (length suffix))
    (when (> end sxcl--pp-render-margin) (return-from sxcl--pp-section-column nil))
    (dolist (continuation continuations (and (<= end sxcl--pp-render-margin) end))
      (multiple-value-bind (next boundary-p)
          (sxcl--pp-flat-column (first continuation) end (third continuation) sxcl--pp-render-margin t)
        (unless next (return-from sxcl--pp-section-column nil))
        (when boundary-p (return-from sxcl--pp-section-column next))
        (setq end (+ next (length (second continuation))))
        (when (> end sxcl--pp-render-margin) (return-from sxcl--pp-section-column nil))))))

(defun sxcl--pp-flush-spaces ()
  (when (plusp sxcl--pp-pending-spaces)
    (write-string (elisp:make-string sxcl--pp-pending-spaces #\Space) sxcl--pp-render-stream)
    (setq sxcl--pp-pending-spaces 0)))

(defun sxcl--pp-spaces-to (column)
  (let ((n (max 0 (- column sxcl--pp-render-column))))
    (incf sxcl--pp-pending-spaces n)
    (incf sxcl--pp-render-column n)))

(defun sxcl--pp-put-string (text)
  ;; Emit runs in one stream operation. Only trailing spaces are delayed
  ;; until we know whether a conditional break will discard them.
  (let ((end (length text)))
    (while (and (plusp end) (char= (char text (1- end)) #\Space)) (decf end))
    (when (plusp end)
      (sxcl--pp-flush-spaces)
      (write-string text sxcl--pp-render-stream :end end))
    (incf sxcl--pp-pending-spaces (- (length text) end))
    (setq sxcl--pp-render-column (sxcl--advance-column sxcl--pp-render-column text))))

(defun sxcl--pp-line-limit ()
  (when (and (not *print-readably*) *print-lines* (>= sxcl--pp-render-line *print-lines*))
    (setq sxcl--pp-pending-spaces 0)
    (write-string " .." sxcl--pp-render-stream)
    (dolist (frame sxcl--pp-frames)
      (write-string (sxcl--pp-frame-suffix frame) sxcl--pp-render-stream))
    (throw sxcl--pp-render-exit nil)))

(defun sxcl--pp-new-line (frame conditional-p)
  (sxcl--pp-line-limit)
  (cond (conditional-p (setq sxcl--pp-pending-spaces 0))
        (t (sxcl--pp-flush-spaces)))
  (write-char #\Newline sxcl--pp-render-stream)
  (incf sxcl--pp-render-line)
  (setq sxcl--pp-render-column 0)
  (dolist (outer (reverse sxcl--pp-frames))
    (when (sxcl--pp-frame-prefix outer)
      (sxcl--pp-spaces-to (sxcl--pp-frame-prefix-start outer))
      (sxcl--pp-put-string (sxcl--pp-frame-prefix outer))))
  (when conditional-p (sxcl--pp-spaces-to (sxcl--pp-frame-indent frame)))
  (setf (sxcl--pp-frame-section frame) sxcl--pp-render-column))

(defun sxcl--pp-render-text (text frame)
  (let ((start 0) (end nil))
    (while (setq end (position #\Newline text :start start))
      (sxcl--pp-put-string (subseq text start end))
      (sxcl--pp-new-line frame nil)
      (setq start (1+ end)))
    (sxcl--pp-put-string (if (zerop start) text (subseq text start)))))

(defun sxcl--pp-render-document (document &optional continuations)
  (let ((prefix-start sxcl--pp-render-column))
    (sxcl--pp-put-string (sxcl--pp-document-prefix document))
    (let* ((start sxcl--pp-render-column)
           (events (sxcl--pp-document-events document))
           (flat (sxcl--pp-section-column events start start (sxcl--pp-document-suffix document)
                                  continuations t))
           (frame (sxcl--pp-frame start prefix-start
                          (and (sxcl--pp-document-per-line-p document) (sxcl--pp-document-prefix document))
                          (sxcl--pp-document-suffix document)
                          (null flat)
                          (and *print-miser-width*
                               (<= (- sxcl--pp-render-margin start) *print-miser-width*))))
           (sxcl--pp-frames (cons frame sxcl--pp-frames)))
      (setf (sxcl--pp-frame-indent frame) start
            (sxcl--pp-frame-section frame) start
            (sxcl--pp-frame-line frame) sxcl--pp-render-line)
      (loop :for tail :on events
            :for event := (car tail)
            :do
               (cond
                 ((stringp event) (sxcl--pp-render-text event frame))
                 ((sxcl--pp-document-p event)
                  (sxcl--pp-render-document event
                                    (cons (list (cdr tail) (sxcl--pp-document-suffix document)
                                                (sxcl--pp-frame-section frame))
                                          continuations)))
                 (t
                  (case (first event)
                    ((:newline)
                     (let ((take-p
                             (case (second event)
                               ((:mandatory) t)
                               ((:linear) (sxcl--pp-frame-broken-p frame))
                               ((:miser) (and (sxcl--pp-frame-miser-p frame) (sxcl--pp-frame-broken-p frame)))
                               ((:fill)
                                (or (and (sxcl--pp-frame-miser-p frame) (sxcl--pp-frame-broken-p frame))
                                    (> sxcl--pp-render-line (sxcl--pp-frame-line frame))
                                    (null (sxcl--pp-section-column
                                           (cdr tail) sxcl--pp-render-column sxcl--pp-render-column
                                           (sxcl--pp-document-suffix document) continuations nil)))))))
                       (when take-p (sxcl--pp-new-line frame t))
                       (setf (sxcl--pp-frame-section frame) sxcl--pp-render-column
                             (sxcl--pp-frame-line frame) sxcl--pp-render-line)))
                    ((:indent)
                     (unless (sxcl--pp-frame-miser-p frame)
                       (setf (sxcl--pp-frame-indent frame)
                             (max 0 (+ (if (eq (second event) :block) start sxcl--pp-render-column)
                                       (third event))))))
                    ((:tab)
                     (let ((spaces (sxcl--pp-tab-width (second event) (third event) (fourth event)
                                              sxcl--pp-render-column (sxcl--pp-frame-section frame))))
                       (sxcl--pp-spaces-to (+ sxcl--pp-render-column spaces))))))))
      (sxcl--pp-put-string (sxcl--pp-document-suffix document)))))

(defun sxcl--pp-render (document stream)
  (let* ((sxcl--pp-render-stream stream)
         (sxcl--pp-render-column (sxcl--stream-column stream))
         (sxcl--pp-render-margin (or *print-right-margin* 72))
         (sxcl--pp-render-line 1)
         (sxcl--pp-pending-spaces 0)
         (sxcl--pp-frames '())
         (sxcl--pp-render-exit (list nil)))
    (catch sxcl--pp-render-exit (sxcl--pp-render-document document))
    (sxcl--pp-flush-spaces)))

(defun sxcl--pp-block-pop (state)
  (let ((tail (sxcl--pp-context-remaining state)) (out (sxcl--pp-context-stream state)))
    (cond ((and tail (atom tail))
           (write-string ". " out)
           (sxcl--write-part tail out)
           (throw (sxcl--pp-context-escape state) nil))
          ((and (not *print-readably*) *print-length*
                (>= (sxcl--pp-context-count state) *print-length*))
           (write-string "..." out)
           (throw (sxcl--pp-context-escape state) nil))
          ((and tail sxcl--print-visits (plusp (sxcl--pp-context-count state))
                (not (eq sxcl--pp-checked-tail tail)) (sxcl--visit tail))
           (unless sxcl--scanning
             (write-string ". " out)
             (sxcl--write-part tail out))
           (throw (sxcl--pp-context-escape state) nil))
          ((and tail (not sxcl--print-visits))
           (unless (sxcl--pp-context-seen state)
             (setf (sxcl--pp-context-seen state) (make-hash-table :test 'eq)))
           (when (gethash tail (sxcl--pp-context-seen state))
             (write-string ". " out)
             (sxcl--print-cycle tail out)
             (throw (sxcl--pp-context-escape state) nil))
           (setf (gethash tail (sxcl--pp-context-seen state)) t)))
    (when (eq sxcl--pp-checked-tail tail) (setq sxcl--pp-checked-tail nil))
    (setf (sxcl--pp-context-remaining state) (cdr tail))
    (incf (sxcl--pp-context-count state))
    (car tail)))

(defun sxcl--pp-block-exit (state)
  (when (null (sxcl--pp-context-remaining state))
    (throw (sxcl--pp-context-escape state) nil))
  nil)

(defun sxcl--pp-block (out object function prefix suffix per-line-p)
  (let ((checked (and object (eq object sxcl--pp-checked-object))))
    (cond ((and object (atom object))
           (if checked (print-object object out) (sxcl--write-part object out)))
          ((and object (not checked) (not *print-readably*) *print-level*
                (>= (length sxcl--print-path) *print-level*))
           (write-char #\# out))
          ((and object (not checked) (sxcl--print-reference object out)))
          (t
           (let* ((parent (sxcl--pp-context-for out))
                  (buffer (make-string-output-stream))
                  (state (sxcl--pp-context buffer object (list nil)))
                  (sxcl--pp-contexts (cons state sxcl--pp-contexts))
                  (sxcl--pp-checked-object nil)
                  (sxcl--print-stream buffer)
                  ;; Count the block for PRINT-LEVEL without treating
                  ;; a WRITE of the whole list in its body as a cycle.
                  (sxcl--print-path (if (and object (not checked))
                                        (cons state sxcl--print-path) sxcl--print-path)))
             (unwind-protect
                 (catch (sxcl--pp-context-escape state) (funcall function buffer state))
               (sxcl--pp-flush-context state)
               (let ((doc (sxcl--pp-document prefix suffix per-line-p (nreverse (sxcl--pp-context-events state)))))
                 (cond (parent (sxcl--pp-flush-context parent) (push doc (sxcl--pp-context-events parent)))
                       ((not sxcl--scanning) (sxcl--pp-render doc out))))))))))

(defun sxcl--pp-call-with-logical-block (stream object function &key (prefix "") (suffix "")
                                                        per-line-prefix-p)
  (check-type prefix string)
  (check-type suffix string)
  (let ((out (sxcl--output stream))
        (prefix (sxcl--sequence-value prefix))
        (suffix (sxcl--sequence-value suffix)))
    (if (eq out sxcl--print-stream)
        (sxcl--pp-block out object function prefix suffix per-line-prefix-p)
      (sxcl--write-graph object out
        (lambda (target) (sxcl--pp-block target object function prefix suffix per-line-prefix-p)))))
  nil)

(defmacro pprint-logical-block (spec &body body)
  "Group output into a logical block, with lexical pop and list-exhaustion macros."
  (destructuring-bind (stream object &rest options) spec
    (let ((prefix-p nil)
          (per-line-p nil)
          (prefix "")
          (suffix "")
          (state (gensym "BLOCK"))
          (buffer (gensym "STREAM"))
          (variable (case stream
                      ((nil) '*standard-output*)
                      ((t) '*terminal-io*)
                      (otherwise stream))))
      (unless (symbolp variable) (error "A pprint stream variable must be a symbol."))
      (loop :while options
            :do (let ((key (pop options)))
                  (unless options (error "Missing pprint logical block option value."))
                  (let ((value (pop options)))
                    (case key
                      ((:prefix) (setq prefix-p t prefix value))
                      ((:per-line-prefix) (setq per-line-p t prefix value))
                      ((:suffix) (setq suffix value))
                      (otherwise (error "Unknown pprint logical block option: ~S." key))))))
      (when (and prefix-p per-line-p) (error "Pprint block prefix options are exclusive."))
      `(sxcl--pp-call-with-logical-block
        ,variable ,object
        (lambda (,buffer ,state)
          (declare (ignorable ,state))
          (let ((,variable ,buffer))
            (declare (ignorable ,variable))
            (macrolet ((pprint-pop () '(sxcl--pp-block-pop ,state))
                       (pprint-exit-if-list-exhausted () '(sxcl--pp-block-exit ,state)))
              ,@body)))
        :prefix ,prefix :suffix ,suffix :per-line-prefix-p ,per-line-p))))

;;;; Dispatch and standard printers

(defun sxcl--pp-plain-write (stream object)
  (let ((*print-pretty* nil))
    (write object :stream stream)))

(defvar sxcl--pp-standard-dispatch (sxcl--pp-dispatch-table))

(defun sxcl--pp-table (table)
  (cond ((null table) sxcl--pp-standard-dispatch)
        ((sxcl--pp-dispatch-table-p table) table)
        (t (error 'type-error :datum table :expected-type 'sxcl--pp-dispatch-table))))

(defun copy-pprint-dispatch (&optional (table *print-pprint-dispatch*))
  "Copy TABLE, or the initial dispatch table when TABLE is NIL."
  (sxcl--pp-dispatch-table (mapcar 'copy-list (sxcl--pp-dispatch-table-entries (sxcl--pp-table table)))))

(defun sxcl--pp-set-pprint-dispatch (type-specifier function priority table)
  (setf (sxcl--pp-dispatch-table-entries table)
        (remove type-specifier (sxcl--pp-dispatch-table-entries table) :key 'first :test 'equal))
  (when function
    (push (list type-specifier function priority) (sxcl--pp-dispatch-table-entries table))))

(defun set-pprint-dispatch (type-specifier function &optional (priority 0)
                                                            (table *print-pprint-dispatch*))
  "Install FUNCTION for TYPE-SPECIFIER at PRIORITY, or remove it when FUNCTION is NIL.
The standard dispatch table cannot be changed."
  (unless (realp priority) (error 'type-error :datum priority :expected-type 'real))
  (when (null table) (error 'type-error :datum table :expected-type 'sxcl--pp-dispatch-table))
  (let ((table (sxcl--pp-table table)))
    (when (eq table sxcl--pp-standard-dispatch)
      (error "The standard pprint dispatch table cannot be changed."))
    (sxcl--pp-set-pprint-dispatch type-specifier function priority table))
  nil)

(defun pprint-dispatch (object &optional (table *print-pprint-dispatch*))
  "Return the highest-priority printer matching OBJECT, and whether an entry matched."
  (let ((best nil))
    (dolist (entry (sxcl--pp-dispatch-table-entries (sxcl--pp-table table)))
      (when (and (or (null best) (> (third entry) (third best)))
                 (typep object (first entry)))
        (setq best entry)))
    (if best
        (let ((fn (second best)))
          (values (if (symbolp fn) (fdefinition fn) fn) t))
      (values #'sxcl--pp-plain-write nil))))

(defun sxcl--pretty-object (object stream)
  (multiple-value-bind (printer found) (pprint-dispatch object)
    (if found
        (let ((sxcl--pp-checked-object object)) (funcall printer stream object))
      (print-object object stream))))

(defun sxcl--pp-list (stream object colon-p kind &optional tabsize)
  (sxcl--pp-call-with-logical-block
   stream object
   (lambda (stream state)
     (loop
       (sxcl--pp-block-exit state)
       (sxcl--write-part (sxcl--pp-block-pop state) stream)
       (sxcl--pp-block-exit state)
       (write-char #\Space stream)
       (when tabsize (pprint-tab :section-relative 0 tabsize stream))
       (pprint-newline kind stream)))
   :prefix (if colon-p "(" "") :suffix (if colon-p ")" "")))

(defun pprint-fill (stream object &optional (colon-p t) atsign-p)
  "Print OBJECT as a fill-style list, with parentheses when COLON-P is true."
  (declare (ignore atsign-p))
  (sxcl--pp-list stream object colon-p :fill))

(defun pprint-linear (stream object &optional (colon-p t) atsign-p)
  "Print OBJECT as a linear-style list, with parentheses when COLON-P is true."
  (declare (ignore atsign-p))
  (sxcl--pp-list stream object colon-p :linear))

(defun pprint-tabular (stream object &optional (colon-p t) atsign-p (tabsize 16))
  "Print OBJECT in fill-style tabular columns of TABSIZE ems."
  (declare (ignore atsign-p))
  (sxcl--pp-list stream object colon-p :fill (or tabsize 16)))

(defun sxcl--pp-quote (stream object)
  (let ((tail (cdr object))
        (visible (or *print-readably* (null *print-length*) (> *print-length* 1))))
    (if (and (consp tail) (null (cdr tail))
             (or (not visible) (not sxcl--print-visits) (not (sxcl--visit tail))))
        (let ((sxcl--pp-checked-tail (and visible tail)))
          (sxcl--pp-call-with-logical-block
           stream object
           (lambda (out state)
             (sxcl--pp-block-pop state)
             (sxcl--write-part (sxcl--pp-block-pop state) out))
           :prefix (if (eq (car object) 'quote) "'" "#'")))
      (pprint-fill stream object))))

(defun sxcl--pp-vector (stream object)
  (cond
    ((and (not *print-array*) (not *print-readably*)) (print-object object stream))
    ((not (eq (array-element-type object) t)) (print-object object stream))
    (t
     (sxcl--pp-call-with-logical-block
      stream nil
      (lambda (stream state)
        (dotimes (i (length object))
          (when (plusp i)
            (write-char #\Space stream)
            (pprint-newline :fill stream))
          (sxcl--pp-block-pop state)
          (sxcl--write-part (aref object i) stream)))
      :prefix "#(" :suffix ")"))))

(defun sxcl--pp-call (stream object)
  (sxcl--pp-call-with-logical-block
   stream object
   (lambda (stream state)
     (sxcl--write-part (sxcl--pp-block-pop state) stream)
     (sxcl--pp-block-exit state)
     (write-char #\Space stream)
     (pprint-indent :current 0 stream)
     (loop
       (sxcl--write-part (sxcl--pp-block-pop state) stream)
       (sxcl--pp-block-exit state)
       (write-char #\Space stream)
       (pprint-newline :fill stream)))
   :prefix "(" :suffix ")"))

(defun sxcl--pp-code (stream object)
  (let* ((operator (car object))
         (head-count (cond ((member operator '(defun defmacro defmethod deftype
                                               multiple-value-bind destructuring-bind do do*)) 3)
                           ((member operator '(let let* lambda when unless if
                                               case ecase ccase block catch prog prog*
                                               flet labels macrolet symbol-macrolet
                                               with-open-file with-open-stream
                                               unwind-protect dolist dotimes)) 2)
                           (t 1))))
    (sxcl--pp-call-with-logical-block
     stream object
     (lambda (stream state)
       (dotimes (i head-count)
         (sxcl--pp-block-exit state)
         (when (plusp i) (write-char #\Space stream))
         (sxcl--write-part (sxcl--pp-block-pop state) stream))
       (pprint-indent :block 1 stream)
       (loop
         (sxcl--pp-block-exit state)
         (write-char #\Space stream)
         (pprint-newline :linear stream)
         (sxcl--write-part (sxcl--pp-block-pop state) stream)))
     :prefix "(" :suffix ")")))

(sxcl--pp-set-pprint-dispatch 'cons 'pprint-fill -10 sxcl--pp-standard-dispatch)
(sxcl--pp-set-pprint-dispatch '(and vector (not string)) 'sxcl--pp-vector -10 sxcl--pp-standard-dispatch)
(sxcl--pp-set-pprint-dispatch '(cons symbol) 'sxcl--pp-call -9 sxcl--pp-standard-dispatch)
(sxcl--pp-set-pprint-dispatch '(cons (member quote function)) 'sxcl--pp-quote -5 sxcl--pp-standard-dispatch)
(sxcl--pp-set-pprint-dispatch
 '(cons (member defun defmacro defmethod defgeneric deftype defstruct defclass
                let let* lambda when unless if cond case ecase ccase block catch
                flet labels macrolet symbol-macrolet with-open-file with-open-stream
                unwind-protect dolist dotimes do do* loop tagbody progn prog1 prog2 prog prog*
                setq setf and or multiple-value-bind destructuring-bind))
 'sxcl--pp-code -5 sxcl--pp-standard-dispatch)

(unless *print-pprint-dispatch*
  (setq *print-pprint-dispatch* (copy-pprint-dispatch nil)))

(defun pprint (object &optional stream)
  (terpri stream)
  (write object :stream stream :pretty t :escape t)
  (values))
