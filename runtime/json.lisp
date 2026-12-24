;;;; json.lisp --- GNU Elisp JSON entry points on the editor heap
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(defpackage :sxcl/json (:use :cl :sxcl))
(in-package :sxcl/json)

(elisp:define-error 'elisp:json-error "JSON error")
(elisp:define-error 'elisp:json-parse-error "Invalid JSON" 'elisp:json-error)
(elisp:define-error 'elisp:json-end-of-file "Incomplete JSON" 'elisp:json-parse-error)
(elisp:define-error 'elisp:json-trailing-content "Trailing JSON content" 'elisp:json-parse-error)
(elisp:define-error 'elisp:json-escape-sequence-error "Invalid escape" 'elisp:json-parse-error)
(elisp:define-error 'elisp:json-invalid-surrogate-error "Invalid surrogate" 'elisp:json-error)
(elisp:define-error 'elisp:json-number-out-of-range-error "Number out of range" 'elisp:json-error)
(elisp:define-error 'elisp:json-object-too-deep "Excessive JSON nesting" 'elisp:json-error)

(defun fail (&optional kind)
  (elisp:signal (or kind (if (elisp:eobp) 'elisp:json-end-of-file 'elisp:json-parse-error))
                (list (point))))

(defun invalid (object)
  (elisp:signal 'elisp:wrong-type-argument (list 'elisp:json-value-p object)))

(defun options (args parsing)
  (let ((out (vector 'elisp:hash-table 'elisp:array :null :false)))
    ;; As with an Elisp plist, the first occurrence of a key wins.
    (loop for (key value) on args by #'cddr do
      (case key
        (:null-object nil) (:false-object nil)
        (:object-type (unless (and parsing (member value '(elisp:hash-table elisp:alist elisp:plist)))
                        (elisp:error "Invalid JSON object type %S" value)))
        (:array-type (unless (and parsing (member value '(elisp:array elisp:list)))
                       (elisp:error "Invalid JSON array type %S" value)))
        (otherwise (elisp:error "Unknown JSON option %S" key))))
    (when (oddp (length args)) (invalid args))
    (setf (aref out 0) (getf args :object-type 'elisp:hash-table)
          (aref out 1) (getf args :array-type 'elisp:array)
          (aref out 2) (getf args :null-object :null)
          (aref out 3) (getf args :false-object :false))
    out))

(defun space-skip () (elisp:skip-chars-forward #E" \t\n\r"))

(defun take (char)
  (when (eq (elisp:char-after) char) (elisp:forward-char 1) t))

(defun need (char)
  (unless (take char) (fail)))

(defun four-digits ()
  (let ((code 0))
    (dotimes (i 4 code)
      (let* ((c (elisp:char-after)) (n (and c (digit-char-p c 16))))
        (unless n (fail (and c 'elisp:json-escape-sequence-error)))
        (setq code (+ (* code 16) n))
        (elisp:forward-char 1)))))

(defun unicode-escape ()
  (let ((code (four-digits)))
    (when (<= #xd800 code #xdbff)
      (unless (and (take #\\) (take #\u)) (fail 'elisp:json-invalid-surrogate-error))
      (let ((low (four-digits)))
        (unless (<= #xdc00 low #xdfff) (fail 'elisp:json-invalid-surrogate-error))
        (setq code (+ #x10000 (* 1024 (- code #xd800)) (- low #xdc00)))))
    (when (<= #xdc00 code #xdfff) (fail 'elisp:json-invalid-surrogate-error))
    (code-char code)))

(defparameter *escapes*
  '((#\" . #\") (#\\ . #\\) (#\/ . #\/) (#\b . #\Backspace)
    (#\f . #\Page) (#\n . #\Newline) (#\r . #\Return) (#\t . #\Tab)))
(defparameter *special* (elisp:concat "[\"" "\\\\" (string (code-char 0)) "-" (string (code-char 31)) "]"))

(defun parse-text ()
  (need #\")
  (let ((parts nil))
    (loop
      (let ((start (point)))
        (unless (elisp:re-search-forward *special* nil t) (fail 'elisp:json-end-of-file))
        (let ((c (elisp:char-before))
              (text (elisp:buffer-substring-no-properties start (1- (point)))))
          (when (eq c #\")
            (return (if parts (elisp:mapconcat #'identity (nreverse (cons text parts)) "") text)))
          (unless (eq c #\\) (fail 'elisp:json-parse-error))
          (push text parts)
          (let ((escape (elisp:char-after)))
            (unless escape (fail))
            (elisp:forward-char 1)
            (push (string (if (eq escape #\u) (unicode-escape)
                            (or (cdr (assoc escape *escapes*)) (fail 'elisp:json-escape-sequence-error))))
                  parts)))))))

(defun digits ()
  (when (zerop (elisp:skip-chars-forward "0-9")) (fail)))

(defun parse-number ()
  (let ((start (point)))
    (take #\-)
    (unless (take #\0) (digits))
    (when (take #\.) (digits))
    (when (or (take #\e) (take #\E))
      (or (take #\-) (take #\+))
      (digits))
    (let ((number (elisp:string-to-number
                   (elisp:buffer-substring-no-properties start (point)))))
      (when (elisp:indefinitep number)
        (fail 'elisp:json-number-out-of-range-error))
      number)))

(defun literal (text value)
  (loop for c across text do (need c))
  value)

(defun parse-collection (object opts depth)
  (let* ((kind (aref opts 0)) (end (if object #\} #\]))
         (table (when (and object (eq kind 'elisp:hash-table))
                  (elisp:make-hash-table :test 'elisp:equal)))
         (items nil))
    (elisp:forward-char 1)
    (space-skip)
    (unless (take end)
      (loop
        (let ((key (when object
                     (prog1 (parse-text) (space-skip) (need #\:)))))
          (let ((v (parse-value opts (1+ depth))))
            (cond ((not object) (push v items))
                  (table (elisp:puthash key v table))
                  ((eq kind 'elisp:alist) (push (cons (elisp:intern key) v) items))
                  (t (push (elisp:intern (elisp:concat ":" key)) items)
                     (push v items)))))
        (space-skip)
        (when (take end) (return))
        (need #\,)
        (space-skip)))
    (cond (table table)
          ((or object (eq (aref opts 1) 'elisp:list)) (nreverse items))
          (t (elisp:vconcat (nreverse items))))))

(defun parse-value (opts depth)
  (when (> depth 256) (fail 'elisp:json-object-too-deep))
  (space-skip)
  (case (elisp:char-after)
    (#\{ (parse-collection t opts depth))
    (#\[ (parse-collection nil opts depth))
    (#\" (parse-text))
    (#\t (literal "true" t))
    (#\n (literal "null" (aref opts 2)))
    (#\f (literal "false" (aref opts 3)))
    (otherwise (parse-number))))

(defun elisp:json-parse-buffer (&rest args)
  "Read one JSON value at point. Leave point unchanged on failure."
  (let ((start (point)) (done nil))
    (unwind-protect
        (save-match-data
          (prog1 (parse-value (options args t) 0) (setq done t)))
      (unless done (goto-char start)))))

(defun elisp:json-parse-string (text &rest args)
  "Parse one complete JSON value, with optional object, array, null and false representations."
  (unless (elisp:stringp text) (invalid text))
  (save-match-data
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (prog1 (parse-value (options args t) 0)
        (space-skip)
        (unless (elisp:eobp) (fail 'elisp:json-trailing-content))))))

(defun emit-text (text)
  (insert "\"")
  (let ((start 0) pos)
    (loop while (setq pos (elisp:string-match *special* text start)) do
      (insert (elisp:substring-no-properties text start pos))
      (let* ((c (char text pos)) (short (car (rassoc c *escapes*))))
        (insert (if short (elisp:concat "\\" (string short))
                  (elisp:format "\\u%04x" (char-code c)))))
      (setq start (1+ pos)))
    (insert (elisp:substring-no-properties text start)))
  (insert "\""))

(defun emit-object (value opts path)
  (let ((first t) (seen (elisp:make-hash-table :test 'elisp:eq)))
    (flet ((entry (key child)
             (unless first (insert ","))
             (setq first nil)
             (emit-text key)
             (insert ":")
             (emit-value child opts path)))
      (insert "{")
      (if (hash-table-p value)
          (maphash (lambda (key child)
                     (unless (elisp:stringp key) (invalid key))
                     (entry key child)) value)
        (let ((alist (consp (car value))))
          (unless (handler-case (list-length value) (type-error () (invalid value)))
            (fail 'elisp:json-object-too-deep))
          (loop while value do
            (let* ((item (pop value))
                   (key (if alist (if (consp item) (car item) (invalid item)) item))
                   (child (if alist (cdr item) (if value (pop value) (invalid key)))))
              (unless (symbolp key) (invalid key))
              (unless (gethash key seen)
                (setf (gethash key seen) t)
                (let ((text (elisp:symbol-name key)))
                  (entry (if (and (not alist) (elisp:keywordp key)) (subseq text 1) text) child)))))))
      (insert "}"))))

(defun descend (value path)
  ;; Only ancestors form cycles. A shared subtree can be emitted twice.
  (when (or (member value path :test #'eq) (>= (length path) 256))
    (fail 'elisp:json-object-too-deep))
  (cons value path))

(defun emit-value (value opts path)
  (cond ((eq value (aref opts 2)) (insert "null"))
        ((eq value (aref opts 3)) (insert "false"))
        ((eq value t) (insert "true"))
        ((elisp:stringp value) (emit-text value))
        ((elisp:indefinitep value) (fail 'elisp:json-number-out-of-range-error))
        ((or (integerp value) (floatp value)) (insert (elisp:number-to-string value)))
        ((elisp:vectorp value)
         (insert "[")
         (let ((children (descend value path)))
           (dotimes (i (length value))
             (unless (zerop i) (insert ","))
             (emit-value (aref value i) opts children)))
         (insert "]"))
        ((or (listp value) (hash-table-p value)) (emit-object value opts (descend value path)))
        (t (invalid value))))

(defun elisp:json-serialize (object &rest args)
  "Return JSON text for OBJECT. Elisp lists represent objects and vectors represent arrays."
  (save-match-data
    (with-temp-buffer
      (emit-value object (options args nil) nil)
      (buffer-string))))

(defun elisp:json-insert (object &rest args)
  "Insert the JSON representation of OBJECT at point."
  (insert (apply #'elisp:json-serialize object args))
  nil)
