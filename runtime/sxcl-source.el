;;; sxcl-source.el --- Top-level evaluation and definition metadata
;; SPDX-License-Identifier: GPL-3.0-or-later

;; A weak key follows the lifetime of the callable, even if its name is
;; rebound. Storing the name's former function here would retain its captures.
(defvar sxcl--definitions (make-hash-table :test 'eq :weakness 'key))
(defvar sxcl--origin nil)
(defvar sxcl--class-source nil)

;; Adapted from Miser's kernel/character-names.lisp. Keep bootstrap
;; character syntax and CL:NAME-CHAR on a single table.
(defconst sxcl--character-names
  '((0 "Nul" "Null") (7 "Bell") (8 "Backspace" "Bs") (9 "Tab")
    (10 "Newline" "Linefeed" "Lf") (12 "Page" "Ff") (13 "Return" "Cr")
    (27 "Escape" "Esc") (32 "Space" "Sp") (127 "Rubout" "Delete" "Del")))

(defun sxcl--named-character (text)
  (let ((name (upcase text)) (case-fold-search nil))
    (if (string-match "\\`U[+]?[0-9A-F]+\\'" name)
        (let ((code (string-to-number (substring name (if (eq (aref name 1) ?+) 2 1)) 16)))
          (when (and (< code #x110000) (or (< code #xd800) (> code #xdfff)))
            (ucs-char code)))
      (catch 'found
        (dolist (row sxcl--character-names)
          (dolist (alias (cdr row))
            (when (string= (upcase alias) name)
              (throw 'found (ucs-char (car row))))))))))

(defun sxcl-definition (object)
  "Return (PARAMETERS MARKER FILE POSITION [CLASS]) for an SXCL definition.
For a symbol, prefer its callable definition to a class with the same name.
A generated accessor points at the DEFCLASS form that created it."
  (if (symbolp object)
      (or (gethash (or (get object 'sxcl-macro)
                       (and (fboundp object) (indirect-function object)))
                   sxcl--definitions)
          (gethash (get object 'sxcl-symbol-macro) sxcl--definitions)
          (gethash (get object 'sxcl-combiner) sxcl--definitions)
          (gethash (get object 'sxcl-class) sxcl--definitions))
    (gethash object sxcl--definitions)))

(defun sxcl--remember-definition (fn params)
  (puthash fn (cons params (if (and sxcl--origin sxcl--class-source)
                               (append sxcl--origin (list sxcl--class-source))
                             sxcl--origin))
           sxcl--definitions))

(defvar sxcl--observed-macros nil)
(defvar sxcl--provider-files nil)

(defun sxcl--observe-expander (name fn kind)
  ;; Record the callable that actually won lexical and package lookup.
  ;; File origins survive loading bytecode in a fresh editor.
  (when (and sxcl--observed-macros fn)
    (let* ((origin (sxcl-definition fn))
           (provider (gethash (nth 2 origin) sxcl--provider-files)))
      (when provider
        (let ((use (list provider kind (symbol-name name) (nth 3 origin))))
          (unless (member use (cdr sxcl--observed-macros))
            (push use (cdr sxcl--observed-macros)))))))
  fn)

(defun sxcl--top-level-body (sxcl-forms sxcl-scope sxcl-mode)
  ;; Install definitions before expanding the next sibling.
  (let ((sxcl-result '(nil)))
    (dolist (sxcl-item sxcl-forms)
      (setq sxcl-result (sxcl--top-level sxcl-item sxcl-scope sxcl-mode)))
    sxcl-result))

(defun sxcl--top-level (sxcl-form sxcl-scope sxcl-mode)
  "Process a resolved form in :eval, :bytecode, :file or :both mode."
  ;; DEFCLASS must be visible to later macro expanders. Keep the
  ;; compilation environment separate from the live class registry.
  (when (and (eq sxcl-mode :file)
             (eq (car-safe sxcl-form) (car (sxcl--exported sxcl--cl "defclass")))
             (symbolp (cadr sxcl-form)) sxcl--compile-classes)
    (let ((name (cadr sxcl-form)))
      (unless (gethash name sxcl--compile-classes)
        (puthash name
                 (or (get name 'sxcl-class)
                     (sxcl--allocate-class name
                       (get (car (sxcl--exported sxcl--cl "standard-class")) 'sxcl-class)
                       (list (vector nil nil nil))))
                 sxcl--compile-classes))))
  (let* ((sxcl--class-source (cond
                              ((eq (car-safe sxcl-form) (car (sxcl--exported sxcl--cl "defclass")))
                               (cadr sxcl-form))
                              ((eq (car-safe sxcl-form) (car (sxcl--exported sxcl--cl "defstruct")))
                               (let ((spec (cadr sxcl-form)))
                                 (if (consp spec) (car spec) spec)))
                              (t sxcl--class-source)))
         (sxcl-form (sxcl--expand sxcl-form sxcl-scope))
         (sxcl-head (car-safe sxcl-form)))
    (cond
     ((eq sxcl-head 'progn)
      (sxcl--top-level-body (cdr sxcl-form) sxcl-scope sxcl-mode))
     ((memq sxcl-head '(macrolet symbol-macrolet locally))
      (let ((local (sxcl--local-body sxcl-form sxcl-scope)))
        (sxcl--top-level-body (cdr local) (car local) sxcl-mode)))
     ((eq sxcl-head 'eval-when)
      (let ((sxcl-next (sxcl--eval-when-mode sxcl-form sxcl-mode)))
        (if sxcl-next
            (sxcl--top-level-body (cddr sxcl-form) sxcl-scope sxcl-next)
          '(nil))))
     (t
      (let* ((sxcl--compiling (not (eq sxcl-mode :eval)))
             (sxcl--evaluating (memq sxcl-mode '(:eval :bytecode)))
             (sxcl--retain-lambda-source (or sxcl--debug-build sxcl--evaluating))
             (sxcl-code (lexical--finish (sxcl--collect sxcl-form sxcl-scope))))
        (cond ((eq sxcl-mode :eval) (eval sxcl-code))
              ((eq sxcl-mode :bytecode) (funcall (sxcl--compile-lowered (list 'lambda nil sxcl-code))))
              (t (sxcl--compile-unit sxcl-form sxcl-code sxcl-mode))))))))

(defun sxcl-eval-values (sxcl-form &optional sxcl-compile sxcl--origin resolved-objects sxcl-history-p)
  "Resolve raw SXCL-FORM in *package* and return all values as a list.
With SXCL-COMPILE, run the byte compiler before executing the form.
SXCL-HISTORY-P marks a top-level editor submission. Loads, nested evaluation
and read-time evaluation must leave the workspace history alone."
  (let* ((sxcl--class-source nil)
         (seen (or resolved-objects (make-hash-table :test 'eq)))
         (resolved (sxcl--map-symbols sxcl-form 'sxcl--read-symbol seen))
         (sxcl--debug-sites (and sxcl--debug-build sxcl--read-positions
                                 (sxcl--resolve-sites seen sxcl-form sxcl--origin)))
         (sxcl--read-positions nil))
    (if sxcl-history-p
        (sxcl--workspace-form resolved (if sxcl-compile :bytecode :eval))
      (sxcl--top-level resolved nil (if sxcl-compile :bytecode :eval)))))

(defvar sxcl--graph-unit nil)
(defvar sxcl--array-read nil)
(defconst sxcl--structure-tag (make-symbol "sxcl-structure-literal"))
(defvar sxcl--structure-read nil)

(defun sxcl--reader-structure (contents)
  ;; The native reader shares the outer #n= scope. Defer construction
  ;; until its placeholders and the surrounding package are known.
  (setq sxcl--structure-read t)
  (record sxcl--structure-tag contents))

(defun sxcl--structure-form-p (object)
  (and (recordp object) (eq (aref object 0) sxcl--structure-tag)))

(defun sxcl--resolve-structure (object transform seen reuse)
  (let* ((data (aref object 1))
         (name (and (consp data) (symbolp (car data)) (funcall transform (car data))))
         (args (cdr-safe data)) (initargs nil))
    (unless (and name (get name 'sxcl-keyword-constructor))
      (signal 'invalid-read-syntax (list "Expected a structure with a keyword constructor" name)))
    (let ((instance (sxcl--blank-instance (get name 'sxcl-class)))
          (specs (get name 'sxcl-slots)))
      (puthash object instance seen)
      (while args
        (unless (and (consp args) (consp (cdr args)))
          (signal 'invalid-read-syntax (list "Malformed #S slot list" name)))
        (let* ((raw (pop args))
               (slot (if (symbolp raw) (funcall transform raw) raw))
               (text (cond ((symbolp slot) (sxcl--cl-symbol-name slot))
                           ((or (characterp slot) (sxcl--cl-stringp slot))
                            (sxcl--designator slot))
                           (t (signal 'invalid-read-syntax (list "Invalid #S slot" slot))))))
          (push (intern (concat ":" (sxcl--name-key text))) initargs)
          (push (sxcl--map-symbols (pop args) transform seen nil reuse) initargs)))
      ;; Use constructor keyword semantics, including leftmost duplicates.
      ;; Fill the preallocated instance so circular references keep identity.
      (setq initargs (nreverse initargs))
      (condition-case nil
          (sxcl--keywords initargs (mapcar (lambda (spec) (car (cadr spec))) specs) nil)
        (error (signal 'invalid-read-syntax (list "Unknown #S slot" name))))
      (sxcl--fill-slots instance t initargs))))

(defvar sxcl--labels nil)
(defvar sxcl--references nil)

(defun sxcl--label-start (number)
  (unless sxcl--labels (setq sxcl--labels (make-hash-table :test 'eql)))
  (when (gethash number sxcl--labels)
    (signal 'invalid-read-syntax (list "Duplicate reader label" number)))
  (let ((pending (make-symbol "pending")))
    (puthash number (cons pending pending) sxcl--labels)))

(defun sxcl--label-reference (number)
  (let ((entry (and sxcl--labels (gethash number sxcl--labels))))
    (unless entry (signal 'invalid-read-syntax (list "Undefined reader label" number)))
    (when (eq (car entry) (cdr entry))
      (unless sxcl--references (setq sxcl--references (make-hash-table :test 'eq)))
      (puthash (car entry) entry sxcl--references))
    (cdr entry)))

(defun sxcl--label-end (number object)
  (let ((entry (gethash number sxcl--labels)))
    (when (eq object (car entry))
      (signal 'invalid-read-syntax (list "Label must define an object" number)))
    (setcdr entry object)))

(defun sxcl--label-container (node)
  (when (sxcl--structure-form-p node) (setq node (aref node 1)))
  (if (sxcl--array-header node) (aref (sxcl--array-header node) 3) node))

(defun sxcl--finish-labels (root)
  (read--resolve-labels root sxcl--references #'sxcl--label-container))

(defun sxcl--reader-vector (size elements)
  ;; A numeric prefix requests a final length. Repetition is by identity,
  ;; including when the last element is a pending reader label.
  (unless *read-suppress*
    (let ((count (length elements)))
      (cond ((= size count) elements)
            ((or (zerop count) (> count size))
             (signal 'invalid-read-syntax (list "Invalid vector length" size count)))
            (t (let* ((last (aref elements (1- count)))
                      (result (if (bit-vector-p elements)
                                  (make-bit-vector size last)
                                (make-vector size last))))
                 (dotimes (i (1- count)) (aset result i (aref elements i)))
                 result))))))

(defun sxcl--reader-array (rank contents)
  (unless *read-suppress* (sxcl--build-reader-array rank contents)))

(defun sxcl--build-reader-array (rank contents)
  ;; Validate the complete rectangle before allocating storage. A ragged
  ;; first row must not determine the size of an untrusted allocation.
  (setq sxcl--array-read t)
  (unless (< rank 256)
    (signal 'invalid-read-syntax (list "Array rank too large" rank)))
  (let ((shape (make-vector rank nil)) (rows (list contents)) next)
    (dotimes (axis rank)
      (setq next nil)
      (dolist (row rows)
        ;; Respect fill pointers and displacement in rows returned by #.
        (when (and (sxcl--array-header row) (sxcl--cl-vectorp row))
          (setq row (sxcl--sequence-value row)))
        (unless (or (listp row) (arrayp row))
          (signal 'invalid-read-syntax (list "Expected an array row")))
        (let ((size (condition-case nil (length row)
                      (error (signal 'invalid-read-syntax (list "Improper array row"))))))
          (when (and (aref shape axis) (/= size (aref shape axis)))
            (signal 'invalid-read-syntax (list "Ragged array" axis)))
          (aset shape axis size)
          (mapc (lambda (cell) (push cell next)) row)))
      (when (null rows) (aset shape axis 0))
      (setq rows (nreverse next)))
    (let ((storage (vconcat rows)))
      (if (= rank 1) storage
        (record sxcl--array-tag
                (vector (append shape nil) (length storage) t storage 0 nil nil nil))))))

(defun sxcl--check-source-graph (root)
  ;; A back edge in data is fine. A back edge in a form's argument
  ;; spine can otherwise send macro expansion into an infinite loop.
  (let ((todo (list (cons :form root))) (seen (make-hash-table :test 'eq)))
    (while todo
      (let* ((work (pop todo)) (mode (car work)) (node (cdr work)))
        (when (consp node)
          (cond ((eq mode :leave) (puthash node :done seen))
                ((eq (gethash node seen) :active)
                 (signal 'invalid-read-syntax (list "Circular executable form")))
                ((and (eq mode :form) (symbolp (car node))
                      (member (downcase (symbol-name (car node))) '("quote" "cl:quote"))
                      (consp (cdr node)) (null (cddr node))))
                ((not (gethash node seen))
                 (puthash node :active seen)
                 (push (cons :leave node) todo)
                 (push (cons :tail (cdr node)) todo)
                 (push (cons :form (car node)) todo))))))))

(defvar *read-base* 10)
(put '*read-base* 'sxcl-special t)

;; The reader is active before the numeric library defines this special.
;; Bind the token format per read, including recursively invoked readers.
(defun sxcl--single-input-p ()
  (let ((variable (car (sxcl--exported sxcl--cl "*read-default-float-format*"))))
    (or (not (boundp variable))
        (memq (symbol-value variable)
              (list (car (sxcl--exported sxcl--cl "single-float"))
                    (car (sxcl--exported sxcl--cl "short-float")))))))

(defun sxcl--input-base ()
  (unless (and (integerp *read-base*) (<= 2 *read-base*) (<= *read-base* 36))
    (signal 'invalid-read-syntax (list "Invalid *read-base*" *read-base*)))
  *read-base*)

(defun sxcl--radix-number (text base &optional syntax-only)
  ;; Return nil for a constituent token. An explicit #nR requires a
  ;; number, while the ordinary token reader can still try a symbol.
  (let* ((size (length text)) (sign (and (> size 0) (aref text 0)))
         (i (if (memq sign '(?+ ?-)) 1 0)) (start i) (acc 0) numerator)
    (catch 'token
      (while (< i size)
        (let ((c (aref text i)))
          (if (and (eq c ?/) (not numerator) (> i start))
              (setq numerator acc acc 0 start (1+ i))
            (let ((d (cond ((and (>= c ?0) (<= c ?9)) (- c ?0))
                           ((and (>= c ?A) (<= c ?Z)) (+ 10 (- c ?A)))
                           ((and (>= c ?a) (<= c ?z)) (+ 10 (- c ?a)))
                           (t base))))
              (when (>= d base) (throw 'token nil))
              (unless syntax-only (setq acc (+ (* acc base) d))))))
        (setq i (1+ i)))
      (when (> i start)
        ;; The printer only needs to know whether to quote the token.
        ;; Even F/0 needs quoting in hexadecimal.
        (when syntax-only (throw 'token t))
        (when numerator
          (when (zerop acc) (signal 'invalid-read-syntax '("Zero denominator")))
          (let ((common-lisp-slash t)) (setq acc (/ numerator acc))))
        (if (eq sign ?-) (- acc) acc)))))

(defvar *readtable* nil)
(defvar sxcl--reader-stream nil)
(defvar sxcl--reader-start 0)
(defvar sxcl--read-resolved nil)

(defvar sxcl--scan-table nil)
(defvar sxcl--scan-stream nil)

(defun sxcl--active-macros ()
  ;; Cache the entries, including an empty hash. A top-level form may
  ;; populate the table in place, clear it or replace *READTABLE*.
  (when *readtable*
    (let ((entries
           (if (eq (car sxcl--scan-table) *readtable*) (cdr sxcl--scan-table)
             (let ((hash (sxcl--table-entries *readtable*)))
               (when sxcl--scan-table
                 (setq sxcl--scan-table (cons *readtable* hash)))
               hash))))
      (unless (zerop (hash-table-count entries)) entries))))

(defun sxcl--source-stream ()
  ;; Only allocate a stream if a macro actually needs one. Share the
  ;; snapshot across forms without copying the entire file per callback.
  (if (eq (car sxcl--scan-stream) (current-buffer))
      (or (cdr sxcl--scan-stream)
          (setcdr sxcl--scan-stream (sxcl--reader-input)))
    (sxcl--reader-input)))

(defun sxcl--invoke-reader (handler character)
  ;; A dispatch table overlays native # syntax. If the subcharacter is
  ;; unknown, leave the native cursor exactly where it was after the #.
  (let ((dispatch (hash-table-p handler)) (start (point)) prefix)
    (when dispatch
      (while (and (not (eobp)) (>= (char-after) ?0) (<= (char-after) ?9))
        (setq prefix (+ (* 10 (or prefix 0)) (- (char-after) ?0)))
        (forward-char))
      (when (eobp) (signal 'end-of-file nil))
      (let* ((sub (char-after)) (fn (gethash (upcase sub) handler)))
        (cond (fn (forward-char) (setq character sub handler fn))
              ((eq character ?#) (goto-char start) (setq handler nil))
              (t (signal 'invalid-read-syntax (list "Undefined dispatch" character sub))))))
    (if (not handler) t
      ;; Editor source has no CL stream until the first callback. For
      ;; READ on a string stream, pass the original stream, including any
      ;; starting offset, so character and recursive reads share position.
      (unless sxcl--reader-stream (setq sxcl--reader-stream (sxcl--source-stream)))
      (unwind-protect
          (let ((result
                 (save-current-buffer
                   (sxcl--reader-call sxcl--reader-stream
                                      (+ sxcl--reader-start (- (point) (point-min)))
                                      handler character prefix dispatch))))
            ;; The callback returns a Lisp object, not raw tokens. In
            ;; particular, it may return an existing list owned by a caller.
            (when (and result sxcl--read-resolved)
              (puthash (car result) (car result) sxcl--read-resolved))
            result)
        (goto-char (+ (point-min) (- (sxcl--input-position sxcl--reader-stream)
                                     sxcl--reader-start)))))))

(defun sxcl--next-item (&optional delimiter last-start)
  ;; A reader macro can return zero values even just before a closing
  ;; delimiter or the end of input. NIL as a value is a real item.
  (let ((position (point)) item items done)
    ;; For C-M-x, finish the form containing point. Never start a
    ;; later form, even after a reader macro returning zero values.
    (while (and (not done) (sxcl--skip-space)
                (or (not last-start) (<= (point) last-start)))
      (cond ((and delimiter (eq (char-after) delimiter))
             (forward-char)
             (setq done t))
            (t
             (unless delimiter (setq position (point)))
             (setq item (sxcl--read-item))
             (when item
               (if delimiter (push (car item) items) (setq done t))))))
    (cond (delimiter
           (unless done (signal 'end-of-file nil))
           (cons position (nreverse items)))
          (item (cons position (car item))))))

(defun sxcl--required-item ()
  (let ((entry (sxcl--next-item)))
    (unless entry (signal 'end-of-file nil))
    (cdr entry)))

(defvar *read-eval* nil)
(put '*read-eval* 'sxcl-special t)

(defun sxcl--reader-pathname (name)
  (unless *read-suppress*
    (unless (stringp name)
      (signal 'invalid-read-syntax '("Expected a namestring after #P")))
    (setq sxcl--graph-unit t)
    (funcall (car (sxcl--exported sxcl--cl "pathname")) name)))

(defun sxcl--read-evaluated ()
  ;; Only trusted callers opt in. A discarded feature branch must
  ;; consume exactly one object without running it.
  (unless (or *read-eval* *read-suppress*)
    (signal 'invalid-read-syntax '("Read-time evaluation is disabled")))
  (let ((form (sxcl--required-item)))
    (unless *read-suppress*
      ;; #. can also produce a non-printable constant such as a pathname.
      (setq sxcl--graph-unit t)
      (unless sxcl--read-resolved (setq sxcl--read-resolved (make-hash-table :test 'eq)))
      (let ((value (car (sxcl-eval-values form nil nil sxcl--read-resolved))))
        ;; A read-time result is already resolved. Copying a class vector
        ;; or a package would destroy its identity before compilation.
        (puthash value value sxcl--read-resolved)
        value))))

(defun sxcl--read-feature (sign)
  ;; Preserve the outer label scope on the chosen branch. Names and
  ;; labels from a discarded branch cannot affect the next object.
  (let* ((success (let ((*package* sxcl--keyword) sxcl--labels sxcl--references)
                    (let ((form (sxcl--required-item)))
                      (and (not *read-suppress*) (sxcl--feature-p (sxcl--resolve-form form))))))
         (take (if (eq sign ?+) success (not success))))
    (unless take
      (let ((*read-suppress* t) sxcl--labels sxcl--references)
        (sxcl--required-item)))
    take))

(defun sxcl--refill-reader ()
  ;; Keep point and all native reader state, including graph labels.
  (sxcl--refill-input sxcl--reader-stream nil))

(defun sxcl--extend-reader (text)
  (with-current-buffer sxcl--read-buffer
    (save-excursion
      (goto-char (point-max))
      (insert text))))

(defun sxcl--read-next (&optional data stream start delimiter last-start)
  "Read one (POSITION . FORM) from this buffer, or nil at a clean EOF."
  (let* ((sxcl--read-buffer (current-buffer))
         (sxcl--reader-macros (sxcl--active-macros))
         (sxcl--token-case (and sxcl--reader-macros (gethash :case sxcl--reader-macros)))
         (sxcl--single-input (sxcl--single-input-p))
         (sxcl--token-base (sxcl--input-base))
         (sxcl--reader-stream stream) (sxcl--reader-start (or start 0))
         (sxcl--read-refill (and stream (sxcl--live-input-p stream)
                                 'sxcl--refill-reader))
         sxcl--labels sxcl--references sxcl--array-read sxcl--structure-read
         (entry (sxcl--next-item delimiter last-start)) (object (cdr entry)))
    (when sxcl--references (sxcl--finish-labels object))
    (unless data
      ;; A macro can construct sharing or a back edge without reader labels.
      (when (or sxcl--references sxcl--reader-stream)
        (sxcl--check-source-graph object))
      (when (and (eq sxcl--read-buffer (car sxcl--scan-stream))
                 (or sxcl--labels sxcl--array-read sxcl--structure-read sxcl--reader-stream))
        (setq sxcl--graph-unit t)))
    entry))

(defun sxcl--read-substring (text errorp eof-value start end preserve stream recursive delimiter)
  "Read one SXCL object and return (OBJECT . NEXT-INDEX) to READ-FROM-STRING."
  (unless (and (stringp text) (natnump start) (natnump end)
               (<= start end) (<= end (length text)))
    (error "Invalid SXCL input string or bounds: %S %S %S" text start end))
  (let* ((table *readtable*) (package *package*)
         (nested (and recursive (eq stream sxcl--reader-stream) sxcl--read-buffer))
         (sxcl--read-resolved (or (and nested sxcl--read-resolved)
                                 (make-hash-table :test 'eq)))
         entry next)
    (if nested
        (with-current-buffer sxcl--read-buffer
          (let* ((sxcl--reader-macros (sxcl--active-macros))
                 (sxcl--token-case (and sxcl--reader-macros (gethash :case sxcl--reader-macros)))
                 (sxcl--single-input (sxcl--single-input-p))
                 (sxcl--token-base (sxcl--input-base)))
            (goto-char (+ (point-min) (- start sxcl--reader-start)))
            (setq entry (sxcl--next-item delimiter)
                  next (+ sxcl--reader-start (- (point) (point-min))))))
      (with-temp-buffer
        (insert (substring text start end))
        (goto-char (point-min))
        (set (make-local-variable '*package*) package)
        (set (make-local-variable '*readtable*) table)
        (setq entry (sxcl--read-next t stream start delimiter))
        (unless (or preserve (eobp) (> (char-after) 32)) (forward-char))
        (setq next (+ start (- (point) (point-min))))))
    (cons (cond ((and entry *read-suppress*) nil)
                (entry (sxcl--map-symbols (cdr entry) 'sxcl--read-symbol sxcl--read-resolved nil t))
                (errorp (signal 'end-of-file nil))
                (t eof-value))
          next)))

(defun sxcl--map-source (sxcl-text sxcl-visit &optional sxcl-source-name)
  "Read a snapshot one form at a time. Call SXCL-VISIT outside the reader
with each (POSITION . FORM) and return the last result. Each visit can
change the package or syntax used to read the next form."
  (let* ((sxcl-input (generate-new-buffer " *sxcl-input*"))
         (sxcl--scan-stream (list sxcl-input))
         (sxcl--scan-table (list nil))
         sxcl-answer sxcl-done)
    (unwind-protect
        (progn
          (with-current-buffer sxcl-input
            (buffer-disable-undo)
            (insert sxcl-text)
            (goto-char (point-min))
            (make-local-variable '*package*)
            (make-local-variable '*readtable*))
          (while (not sxcl-done)
            (let ((sxcl-package *package*) (sxcl-table *readtable*)
                  (sxcl--graph-unit nil)
                  (sxcl--read-positions (when sxcl--debug-build (make-hash-table :test 'eq)))
                  (sxcl--read-resolved (when (sxcl--active-macros) (make-hash-table :test 'eq)))
                  sxcl-entry)
              (with-current-buffer sxcl-input
                (setq *package* sxcl-package *readtable* sxcl-table)
                (condition-case err
                    (setq sxcl-entry (sxcl--read-next))
                  (error (sxcl--build-at sxcl-source-name (point) :read)
                         (error "SXCL reader%s, line %d: %s"
                                (if sxcl-source-name (concat " in " sxcl-source-name) "")
                                (line-number) (error-message-string err)))))
              (if sxcl-entry
                  (setq sxcl-answer (funcall sxcl-visit sxcl-entry))
                (setq sxcl-done t))))
          sxcl-answer)
      (kill-buffer sxcl-input))))

(defun sxcl--read-forms (text &optional positions)
  (let (forms)
    (sxcl--map-source text (lambda (entry) (push (if positions entry (cdr entry)) forms)))
    (nreverse forms)))

(defun sxcl--origin-at (source pos)
  (cond ((bufferp source)
         (save-excursion
           (set-buffer source)
           (list (copy-marker pos t) buffer-file-name pos)))
        ((stringp source) (list nil source pos))))

;; Future form boundaries are unknown until the preceding code has run.
;; Track edits to the live source so its newly discovered positions move
;; just like insertion-type-t markers. Nested evaluations share the hook.
(defvar sxcl--source-edits nil)

(defun sxcl--note-source-edit (start end old-length)
  (dolist (log sxcl--source-edits)
    (when (eq (car log) (current-buffer))
      (push (list start end old-length) (cdr log)))))

(defun sxcl--live-position (pos edits)
  (dolist (edit (reverse edits))
    (when (>= pos (car edit))
      (setq pos (+ (cadr edit) (max 0 (- pos (car edit) (nth 2 edit)))))))
  pos)

(defun sxcl-eval-string (sxcl-text &optional sxcl-compile sxcl-source sxcl-start sxcl-history-p)
  "Evaluate forms in SXCL-TEXT in order. Return the last list of values.
SXCL-SOURCE can be a filename or a live buffer starting at position SXCL-START."
  (let* ((sxcl-log (list sxcl-source))
         (sxcl-hook (and (bufferp sxcl-source) (buffer-live-p sxcl-source)
                         (not (assq sxcl-source sxcl--source-edits))))
         (sxcl--source-edits (cons sxcl-log sxcl--source-edits)))
    (when sxcl-hook
      (with-current-buffer sxcl-source
        (add-hook 'after-change-functions 'sxcl--note-source-edit nil t)))
    (unwind-protect
        (sxcl--map-source
         sxcl-text
         (lambda (entry)
           (let* ((pos (+ (1- (or sxcl-start 1)) (car entry)))
                  (origin (sxcl--origin-at sxcl-source (sxcl--live-position pos (cdr sxcl-log)))))
             (let ((results (sxcl-eval-values (cdr entry) sxcl-compile origin sxcl--read-resolved sxcl-history-p)))
               (when (and sxcl--load-report (stringp sxcl-source) results)
                 (sxcl--report-form (car results)))
               results)))
         (and (stringp sxcl-source) sxcl-source))
      (when (and sxcl-hook (buffer-live-p sxcl-source))
        (with-current-buffer sxcl-source
          (remove-hook 'after-change-functions 'sxcl--note-source-edit t))))))

;; File context is dynamic, including nested loads and unwinding. During
;; cold startup the earliest compiler modules precede the pathname class.
(defvar sxcl--load-report nil)
(defvar sxcl--compile-report nil)
(defvar *load-pathname* nil)
(defvar *load-truename* nil)
(defvar *compile-file-pathname* nil)
(defvar *compile-file-truename* nil)
(dolist (name '(*load-pathname* *load-truename* *compile-file-pathname* *compile-file-truename*))
  (put name 'sxcl-special t))

(defun sxcl--file-context (file)
  (let ((fn (car (sxcl--exported sxcl--cl "pathname"))))
    (when (fboundp fn)
      (funcall fn (expand-file-name file)))))

(defun sxcl-load-file (file &optional compilep)
  "Load SXCL source or a .sxclc file. A prefix compiles source in memory."
  (interactive "fLoad SXCL file: \nP")
  (let ((file (expand-file-name file)) (*package* *package*) (*readtable* *readtable*))
    (if (sxcl--compiled-file-p file)
        (sxcl-load-compiled-file file)
      (let ((*load-pathname* (sxcl--file-context file))
            (*load-truename* (sxcl--file-context (file-truename file))))
        (sxcl-eval-string
         (sxcl--file-input file)
         compilep file)))))

(defun sxcl--source-operator (form)
  ;; Inspect spelling before package resolution. Navigation must not
  ;; evaluate top-level forms or require every package in the file.
  (let ((op (car-safe form)))
    (when (symbolp op)
      (let ((name (downcase (symbol-name op))))
        (if (string-match "^cl:" name) (substring name 3) name)))))

(defun sxcl--select-source-package (position &optional enclosing)
  "Select the last literal IN-PACKAGE and return (END START . FORM) before POSITION.
With ENCLOSING, read through the end of the form containing POSITION.
An unfinished surrounding definition is normal when evaluating a subform."
  (when (memq major-mode '(sxcl-mode cl-ts-mode))
    (save-excursion
      (save-restriction
        (unless enclosing (narrow-to-region (point-min) position))
        (goto-char (point-min))
        (let ((sxcl--scan-table (list nil)) (sxcl--scan-stream (list (current-buffer)))
              (sxcl--graph-unit nil) entry last selected)
          (condition-case nil
              (while (and (or (not enclosing) (<= (point) position))
                          (setq entry (sxcl--read-next nil nil nil nil
                                                     (and enclosing position))))
                (setq last (cons (point) entry))
                (when (equal (sxcl--source-operator (cdr entry)) "in-package")
                  (setq selected (nth 2 entry))))
            (end-of-file
             (when enclosing (signal 'end-of-file nil))
             (setq last nil)))
          (when selected (setq *package* (sxcl--package selected)))
          last)))))

(defun sxcl--source-entry (raw end)
  (list (sxcl--origin-at (current-buffer) (car raw)) (cdr raw) end sxcl--read-resolved))

(defun sxcl--eval-entry (entry compilep)
  (sxcl-eval-values (cadr entry) compilep (car entry) (nth 3 entry) t))

(defun sxcl--read-nearby (definition)
  "Return (ORIGIN FORM END RESOLVED) using the extent consumed by READ."
  (save-excursion
    (when definition
      (if (memq major-mode '(sxcl-mode cl-ts-mode))
          (skip-chars-forward " \t")
        (unless (and (bolp) (looking-at "(")) (beginning-of-defun))))
    (let* ((sxcl--read-resolved (when (sxcl--active-macros) (make-hash-table :test 'eq)))
           (last (sxcl--select-source-package (point) definition)))
      (cond (last (sxcl--source-entry (cdr last) (car last)))
            ((and definition (memq major-mode '(sxcl-mode cl-ts-mode)))
             (error "No Common Lisp form at point"))
            (t
             (unless definition
               (forward-sexp -1)
               (when (and (looking-at "(") (eq (char-before) ?#)) (backward-char)))
             (let ((entry (sxcl--read-next)))
               (unless entry (error "No SXCL form at point"))
               (sxcl--source-entry entry (point))))))))

(defun sxcl--eval-nearby (definition compilep)
  (let* ((sxcl--read-positions (when sxcl--debug-build (make-hash-table :test 'eq)))
         (sxcl-entry (sxcl--read-nearby definition)))
    (sxcl--eval-entry sxcl-entry compilep)))

(defun sxcl--source-defines-p (raw name)
  ;; Never intern every private name or allocate setters while browsing.
  (let* ((setter (get name 'sxcl-accessor))
         (target (if setter (and (equal (sxcl--source-operator raw) "setf") (cadr raw)) raw)))
    (when (and target (symbolp target))
      (let* ((spelling (downcase (symbol-name target)))
             (colon (string-match ":" spelling))
             (package (if colon (sxcl-find-package (substring spelling 0 colon)) *package*))
             (key (if colon (substring spelling (+ colon (if (string-match "::" spelling) 2 1)))
                    spelling)))
        (and package (eq (or setter name) (car (sxcl--lookup-symbol key package))))))))

(defun sxcl--source-definitions (name)
  "Find positions defining NAME in the accessible top-level forms.
Descend only through forms whose bodies are processed at top level."
  (let (entry positions)
    ;; An incomplete form at the end of a live buffer is expected.
    (while (setq entry (condition-case nil (sxcl--read-next) (end-of-file nil)))
      (let* ((form (cdr entry)) (op (sxcl--source-operator form)))
        (cond
         ((equal op "in-package") (setq *package* (sxcl-find-package (cadr form))))
         ((member op '("progn" "locally" "macrolet" "symbol-macrolet" "eval-when"))
          (save-excursion
            (save-restriction
              (narrow-to-region (1+ (car entry)) (1- (point)))
              (goto-char (point-min))
              (sxcl--read-next)
              (unless (member op '("progn" "locally")) (sxcl--read-next))
              (setq positions (nconc (sxcl--source-definitions name) positions)))))
         ((and *package* (member op '("defun" "defmacro" "define-symbol-macro" "define-method-combination" "defclass" "defstruct" "define-condition" "deftype" "defgeneric" "defmethod")))
          (when (sxcl--source-defines-p
                 (if (and (equal op "defstruct") (consp (cadr form)))
                     (caadr form) (cadr form)) name)
            (push (car entry) positions))))))
    positions))

(defun sxcl--definition-position (name saved)
  "Prefer the recorded location, then the closest matching definition."
  (save-match-data
    (save-excursion
      (goto-char (point-min))
      (let ((*package* (if (eq (sxcl-symbol-package name) sxcl--elisp)
                           sxcl--runtime sxcl--user))
            best)
        (dolist (pos (sxcl--source-definitions name))
          (when (or (not best) (< (abs (- saved pos)) (abs (- saved best))))
            (setq best pos)))
        (or best (error "Definition of %s has changed" name))))))

(defun sxcl--read-definition ()
  (sxcl--select-source-package (point))
  (or (ignore-errors
        (save-excursion
          (skip-syntax-backward "w_")
          (let ((name (sxcl--read-symbol (read (current-buffer)))))
            (and (sxcl-definition name) name))))
      (ignore-errors
        (let ((name (sxcl--read-symbol (function-called-at-point))))
          (and name (sxcl-definition name) name)))
      (sxcl--read-symbol (intern (read-string "SXCL definition: ")))))

(provide 'sxcl-source)
