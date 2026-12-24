;;; lexical.el --- Lexical bindings for the SXEmacs evaluator and compiler
;; SPDX-License-Identifier: GPL-3.0-or-later

;; The two front ends share the layout of closures and the decision to
;; put a captured binding in a mutable cell.  Each walks its own syntax.

;; A lexical location is (FLAGS . PLACE). FLAGS is a shared pair recording
;; its use (nil, local or captured) and assignment. PLACE is a private symbol
;; or a reference into a closure's vector. Special variables have no location.
;; Lambda boundaries have the shape (nil ENV-PARAM . CAPTURES).
(defun lexical--lookup (name scope)
  (let ((entry (car scope)))
    (cond ((null entry) nil)
          ((eq name (car entry))
           (let ((flags (cadr entry)))
             (when (and flags (not (car flags))) (setcar flags 'local)))
           (cdr entry))
          ((car entry) (lexical--lookup name (cdr scope)))
          (t
           ;; Pass a free binding through every intervening lambda.
           (let ((outer (lexical--lookup name (cdr scope))))
             (when outer
               (setcar (car outer) 'captured)
               (let ((rest (cddr entry)) (index 0))
                 (while (and rest (not (eq name (caar rest))))
                   (setq rest (cdr rest) index (1+ index)))
                 (unless rest (nconc entry (list (cons name (cdr outer)))))
                 (cons (car outer) (list 'aref (cadr entry) index)))))))))

;; Delay reads, writes and initializers until the entire scope has been
;; walked. A later SETQ can change how an earlier lambda must read a value.
;; The tag is private so a call with the same printed name is harmless.
(defconst lexical--access (make-symbol "lexical-access"))
(defconst lexical--emitted (make-symbol "lexical-emitted"))
(defconst lexical--closed (make-symbol "lexical-closed"))
;; Distinguish lexical function literals from quoted data by identity.
;; Keep their list representation so equal lambdas still remove advice.
(defvar lexical--closed-functions (make-hash-table :test 'eq :weakness 'key))

(defun lexical--finish (form)
  (cond
   ((or (atom form) (eq (car form) 'quote)) form)
   ((eq (car form) lexical--closed)
    (let ((fn (lexical--finish (cadr form))))
      (puthash fn t lexical--closed-functions)
      (list 'function fn)))
   ((eq (car form) lexical--access)
    (let* ((location (cadr form))
           (flags (car location))
           (boxed (and (eq (car flags) 'captured) (cdr flags)))
           (place (cdr location))
           (value (lexical--finish (nth 2 form))))
      (cond ((eq (cdr flags) 'external)
             ;; An environment passed to eval owns the alist pair.
             (if (cddr form) (list 'setcdr place value) (list 'cdr place)))
            ((null place) (if boxed (list 'cons value nil) value))
            ((cddr form) (list (if boxed 'setcar 'setq) place value))
            (boxed (list 'car place))
            (t place))))
   (t (mapcar 'lexical--finish form))))

(defvar lexical-binding nil
  "Non-nil enables lexical binding for Elisp in this buffer or source file.")
(defvar macroexp--dynvars nil
  "Variables declared dynamic in the lexical scope being expanded.")
(defvar lexical--macros nil)
(defvar lexical--compiling-expression nil)
(defvar macroexpand-all-environment nil)
(defvar lexical--operators nil)
(defvar lexical--symbol-macros nil)
(defvar lexical--expanding-symbols nil)

(defun lexical--symbol-macrolet (form scope)
  ;; A symbol macro is attached to one binding, not every occurrence of
  ;; its name. A closer let or parameter hides it, even inside a lambda.
  (let ((lexical--symbol-macros lexical--symbol-macros))
    (dolist (binding (cadr form))
      (let ((entry (list (car binding))))
        (push entry scope)
        (push (cons entry (cadr binding)) lexical--symbol-macros)))
    (cons 'progn (lexical--body (cddr form) scope))))

(defun lexical--symbol-macro (name scope)
  (and lexical--symbol-macros
       (assq (assq name scope) lexical--symbol-macros)))

(defun lexical-register-emitter (name function)
  "Let FUNCTION lower calls to NAME in the surrounding lexical scope.
FUNCTION receives a source form and the current scope. It returns code
for the shared final pass, including pending reads and writes."
  (put name 'lexical-emitter function)
  ;; Stop macroexpand even when another macro expands into this call.
  (add-to-list 'lexical--operators (list name)))

(defun lexical--warning-scope (form scope)
  ;; Keep the literal warning specification out of value position and
  ;; retain the wrapper until the byte compiler sees the lowered body.
  (if (eq (car form) 'with-no-warnings)
      (cons (car form) (lexical--body (cdr form) scope))
    (cons (car form) (cons (cadr form) (lexical--body (cddr form) scope)))))

(lexical-register-emitter 'with-no-warnings 'lexical--warning-scope)
(lexical-register-emitter 'with-suppressed-warnings 'lexical--warning-scope)

(defun lexical--expand (form)
  (macroexpand form (append lexical--operators lexical--macros)))

(defun special-variable-p (name)
  "Return t for a variable declared dynamically scoped."
  (and (or (get name 'special-variable) (built-in-variable-type name)
           (variable-alias name)) t))

(defun lexical--shorthands (source)
  "Extract symbol prefixes from the Local Variables footer of SOURCE.
SOURCE is a buffer or its final text. Only read pairs of string
literals here. Loading Lisp must not run file-local variable hooks."
  (let ((tail (if (stringp source) source
                (with-current-buffer source
                  (save-restriction
                    (widen)
                    (buffer-substring (max (point-min) (- (point-max) 4096))
                                      (point-max))))))
        (case-fold-search nil)
        (read-symbol-shorthands nil))
    (save-match-data
      (when (and (string-match "^;+[ \t]*Local Variables:[ \t\r]*$" tail)
                 (string-match "^;+[ \t]*read-symbol-shorthands:[ \t]*("
                               tail (match-end 0)))
        (let ((i (match-end 0)) pairs)
          (while (and (string-match "[ \t\r\n;]*(\\(\"[^\"\n]*\"\\)[ \t]*\\.[ \t]*\\(\"[^\"\n]*\"\\)[ \t]*)" tail i)
                      (= (match-beginning 0) i))
            (setq i (match-end 0))
            (push (cons (read (match-string 1 tail)) (read (match-string 2 tail)))
                  pairs))
          (when (and (string-match "[ \t\r\n;]*)[ \t\r]*$" tail i)
                     (= (match-beginning 0) i)
                     (string-match "^;+[ \t]*End:[ \t\r]*$" tail (match-end 0)))
            ;; The file-local form resolves the longest prefix first.
            (sort (nreverse pairs)
                  (lambda (a b) (> (length (car a)) (length (car b)))))))))))

(defun lexical--header (line &optional default)
  "Read the lexical-binding cookie in LINE without evaluating local variables."
  (save-match-data
    (let ((case-fold-search nil))
      (if (and (string-match "^;+.*-\\*-\\(.*\\)-\\*-" line)
               (setq line (match-string 1 line))
               (string-match "\\(^\\|;\\)[ \t]*lexical-binding[ \t]*:[ \t]*\\(t\\|nil\\)[ \t]*\\(;\\|$\\)" line))
          (equal (match-string 2 line) "t")
        default))))

(defun lexical--buffer-p (buffer &optional file)
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (save-match-data (when (looking-at "#!") (forward-line 1)))
        (lexical--header (buffer-substring (point) (progn (end-of-line) (point)))
                         (and (not file) lexical-binding))))))

;; Use a stable private parameter name. Repeated evaluations of a
;; closed lambda must compare equal, e.g. for advice-remove. Dynamic
;; variable bindings and LET locations remain separate.
(defvar lexical--parameters (make-hash-table :test 'eq :weakness 'key))

(defun lexical--entry (name &optional parameter)
  (unless (symbolp name) (signal 'wrong-type-argument (list 'symbolp name)))
  (when (or (null name) (eq name t) (keywordp name))
    (signal 'setting-constant (list name)))
  ;; A parameter can shadow a special variable. A let of that name
  ;; binds the dynamic value.
  (if (and (not parameter) (or (memq name macroexp--dynvars) (special-variable-p name)))
      (list name)
    (cons name (cons (cons nil nil)
                     (if (not (eq parameter 'argument)) (make-symbol (symbol-name name))
                       (or (gethash name lexical--parameters)
                           (puthash name (make-symbol (symbol-name name)) lexical--parameters)))))))

(defun lexical--body (forms scope)
  (let ((macroexp--dynvars macroexp--dynvars) code)
    (dolist (form forms)
      (push (lexical--emit form scope) code))
    (nreverse code)))

;; Keyword and destructured arguments are still function parameters.
;; Their generated LET* must shadow specials just like required arguments.
(defmacro cl--parameter-let* (bindings &rest body)
  (cons 'let* (cons bindings body)))

(defun lexical--parameters (form scope)
  (lexical--let (cons 'let* (cdr form)) scope t))

(lexical-register-emitter 'cl--parameter-let* 'lexical--parameters)

(defun lexical--let (form scope &optional parameters)
  (let ((outer scope) bindings)
    (dolist (binding (cadr form))
      (when (symbolp binding) (setq binding (list binding)))
      (unless (and (consp binding) (listp (cdr binding)) (null (cddr binding)))
        (error "Invalid binding %S" binding))
      (let* ((name (car binding))
             (entry (lexical--entry name parameters))
             (value (lexical--emit (cadr binding)
                                   (if (eq (car form) 'let*) scope outer))))
        (when (cdr entry)
          (put (cddr entry) 'lexical--local (cadr entry)))
        (push entry scope)
        (push (if (cdr entry)
                  (list (cddr entry) (list lexical--access (list (cadr entry)) value))
                (list name value))
              bindings)))
    (cons (car form) (cons (nreverse bindings) (lexical--body (cddr form) scope)))))

(defun lexical--write (name value scope)
  "Store the lowered VALUE in the nearest binding of NAME."
  (let ((place (lexical--symbol-macro name scope)))
    (if place
        (lexical--emit (list 'setf (cdr place) (list lexical--emitted value)) scope)
      (let ((loc (lexical--lookup name scope)))
        (when (and loc (not (cdar loc))) (setcdr (car loc) t))
        (if loc (list lexical--access loc value) (list 'setq name value))))))

(defun lexical--assign (form scope)
  (let ((pairs (cdr form)) code)
    (while pairs
      (unless (cdr pairs) (error "Missing assignment in %S" form))
      (let* ((name (pop pairs))
             (value (lexical--emit (pop pairs) scope)))
        (push (if (eq (car form) 'setq)
                  (lexical--write name value scope)
                (list (car form) name value))
              code)))
    (cons 'progn (nreverse code))))

(defun lexical--lambda (args body scope &optional kind name properties)
  ;; Under macroexpand-all the enclosing lexical environment is still
  ;; unknown. Respect parameter shadowing, then leave capture analysis
  ;; to the pass that sees the whole function.
  (if (and lexical--expanding-symbols (null kind))
      (list 'function
            (cons 'lambda (cons args (lexical--body body (append (mapcar #'list args) scope)))))
    (lexical--lower-lambda args body scope kind name properties)))

(defun lexical--lower-lambda (args body scope kind name properties)
  ;; A closed function stays an ordinary lambda. Only a function which
  ;; needs its enclosing activation gets a vector and the two hidden args.
  (let* ((computed (and (eq (car-safe (car body)) :documentation) (pop body)))
         ;; The doc expression runs once in the enclosing scope, before
         ;; the parameters of this lambda exist.
         (doc-form (and computed (lexical--emit (cadr computed) scope)))
         (boundary (list nil (make-symbol "env")))
         (scope (cons boundary scope))
         (doc (and (cdr body) (stringp (car body)) (pop body)))
         (spec (and (eq (car-safe (car body)) 'interactive) (pop body)))
         (minimum 0) (maximum 0) optional rest params entries cells)
    (when (and lexical--compiling-expression (not kind)
               (eq (car-safe (car body)) 'declare))
      (byte-compile-warn "Stray declare in anonymous function: %S" (car body)))
    (when (cdr spec)
      (setq spec (list 'interactive (lexical--emit (cadr spec) scope))))
    (dolist (arg args)
      (cond ((eq arg '&optional) (setq optional t) (push arg params))
            ((eq arg '&rest) (setq rest t maximum nil) (push arg params))
            (t
             (unless rest
               (setq maximum (1+ maximum))
               (unless optional (setq minimum (1+ minimum))))
             (let ((entry (lexical--entry arg 'argument)))
               (push entry scope)
               (push entry entries)
               (push (or (cddr entry) arg) params)))))
    (setq params (nreverse params)
          body (lexical--body body scope))
    (dolist (entry entries)
      (when (and (eq (car-safe (cadr entry)) 'captured) (cdr (cadr entry)))
        (let ((var (cddr entry)))
          (push (list var (list 'cons var nil)) cells))))
    (when cells (setq body (list (cons 'let (cons cells body)))))
    (setq body (append (and doc (list doc)) (and spec (list spec)) body))
    (if (not (or computed properties (cddr boundary)))
        (if kind (cons kind (cons name (cons params body)))
          (list lexical--closed (cons 'lambda (cons params body))))
      (let* ((hidden (cons (cadr boundary) (cons (make-symbol "slot") params)))
             (code (list 'function (cons 'lambda (cons hidden body))))
             (closure (list 'sxcl--make-closure code
                            (cons 'vector (mapcar 'cdr (cddr boundary)))
                            (list 'quote (cons minimum maximum)))))
        (when (or computed properties)
          (setq closure (append closure (list properties doc-form))))
        (if kind
            (list 'progn (list 'defalias (list 'quote name)
                               (if (eq kind 'defmacro)
                                   (list 'cons ''macro closure) closure))
                  (list 'quote name))
          closure)))))

(defun lexical--condition-case (form scope)
  (let* ((var (cadr form)) (temp (and var (make-symbol "condition")))
         (protected (lexical--emit (nth 2 form) scope)) handlers)
    (dolist (handler (nthcdr 3 form))
      (push (cons (car handler)
                  (if var
                      (list (lexical--let
                             (cons 'let (cons (list (list var temp)) (cdr handler))) scope))
                    (lexical--body (cdr handler) scope)))
            handlers))
    (cons 'condition-case (cons temp (cons protected (nreverse handlers))))))

;; GNU Elisp exposes string elements as character codes. Keep the native
;; character objects used by dynamic SXEmacs libraries and the CL compiler
;; at their own entry points. Only lower the GNU Elisp sequence operations.
(defvar lexical--raw-characters nil)
(defvar lexical--raw-codes (make-hash-table :test 'eq))

(defun lexical--code (ch)
  (let ((code (char-int ch)))
    (if (< code 256) code (or (gethash ch lexical--raw-codes) code))))

(defun lexical--native-char (code)
  (if (and (integerp code) (>= code #x3fff7f) (<= code #x3fffff)
           lexical--raw-characters)
      (aref lexical--raw-characters (- code #x3fff7f)) code))

(defun lexical--string (&rest characters)
  (apply 'string (mapcar 'lexical--native-char characters)))

(defun lexical--char-to-string (code)
  (char-to-string (lexical--native-char code)))

(defun lexical--finish-octets (text)
  ;; A pure sequence of numeric byte escapes is a unibyte literal.
  ;; Only mixed literals need to retain distinct raw character codes.
  (let ((codes (mapcar 'lexical--code text)))
    (if (some (lambda (c) (and (> c 127) (< c #x3fff80))) codes) text
      (let ((bytes (concat (mapcar (lambda (c) (int-char (logand c 255))) codes))))
        (put bytes 'encoded-octets t)
        bytes))))

(defun unibyte-string (&rest bytes)
  "Return a string containing the octets BYTES."
  (let ((result (make-string (length bytes) 0)) (i 0))
    (dolist (byte bytes)
      (unless (and (integerp byte) (<= 0 byte) (<= byte 255))
        (signal 'args-out-of-range (list byte 0 255)))
      (aset result i (int-char byte))
      (setq i (1+ i)))
    (put result 'encoded-octets t)
    result))

(defun string-to-unibyte (text)
  "Convert ASCII and GNU raw byte characters in TEXT to octets."
  (unless (stringp text) (signal 'wrong-type-argument (list 'stringp text)))
  (if (not (multibyte-string-p text)) text
    (let ((result (lexical--finish-octets text)))
      (if (eq result text) (error "Cannot convert text to a unibyte string")
        result))))

(defun lexical--make-string (length character &optional multibyte)
  ;; Mark byte buffers before a writer stores the first high octet.
  (let ((result (make-string length (lexical--native-char character))))
    (when (and (not multibyte) (not (multibyte-string-p result)))
      (put result 'encoded-octets t))
    result))

(defun lexical--string-to-multibyte (text)
  (if (not (get text 'encoded-octets)) (string-to-multibyte text)
    (concat (mapcar (lambda (ch)
                      (or (and (< (char-int ch) 128) ch)
                          (lexical--native-char (+ #x3fff00 (char-int ch))))) text))))

(defun lexical--concat (&rest sequences)
  ;; Pure byte strings retain their octets. Joining one to multibyte
  ;; text promotes its high bytes to GNU raw character codes.
  (let ((pending sequences) bytes text)
    (while pending
      (let ((item (pop pending)))
        (when (stringp item)
          (cond ((get item 'encoded-octets) (setq bytes t))
                ((multibyte-string-p item) (setq text t))))))
    (cond ((not bytes) (apply 'concat sequences))
          (text
           (apply 'concat (mapcar (lambda (s)
                                    (if (stringp s) (lexical--string-to-multibyte s) s))
                                  sequences)))
          (t (let ((result (apply 'concat sequences)))
               (put result 'encoded-octets t)
               result)))))

(defun lexical--string-codes (sequence)
  (if (stringp sequence) (mapcar 'lexical--code sequence) sequence))

(defun lexical--mapcar (function sequence)
  (mapcar function (lexical--string-codes sequence)))

(defun lexical--mapc (function sequence)
  (mapc function (lexical--string-codes sequence))
  sequence)

(defun lexical--elt (sequence index)
  (let ((item (elt sequence index)))
    (if (stringp sequence) (lexical--code item) item)))

(defun lexical--append (&rest sequences)
  ;; The final argument is the shared tail and can be any Lisp object.
  (let ((items sequences) converted)
    (while (and (cdr items) (not (stringp (car items)))) (setq items (cdr items)))
    (if (not (cdr items)) (apply #'append sequences)
      (while (cdr sequences)
        (push (lexical--string-codes (pop sequences)) converted))
      (apply #'append (nconc (nreverse converted) sequences)))))

(defun lexical--vconcat (&rest sequences)
  (apply #'vconcat (mapcar #'lexical--string-codes sequences)))

(defun lexical--characterp (object)
  (or (characterp object)
      (and (integerp object) (<= 0 object) (<= object #x3fffff))))

(defun lexical--string-to-char (string)
  (if (zerop (length string)) 0 (lexical--code (aref string 0))))

(defun lexical--downcase (value)
  (if (stringp value) (downcase value)
    (lexical--code (downcase (lexical--native-char value)))))

(defun lexical--upcase (value)
  (if (stringp value) (upcase value)
    (lexical--code (upcase (lexical--native-char value)))))

(defun lexical--facep (object)
  (or (facep object) (and (symbolp object) (find-face object) t)))

(defun lexical--char-after (&optional position)
  (let ((ch (char-after position))) (and ch (char-int ch))))

(defun lexical--char-before (&optional position)
  (let ((ch (char-before position))) (and ch (char-int ch))))

(defun lexical--following-char () (char-int (following-char)))
(defun lexical--preceding-char () (char-int (preceding-char)))

(defun lexical--make-char-table (purpose &optional initial)
  ;; GNU libraries also name generic lookup tables after their purpose.
  (make-char-table (if (valid-char-table-type-p purpose) purpose 'generic) initial))

(defun lexical--aref-general (array index)
  ;; GNU exposes an interpreted closure's argument list, body and
  ;; lexical context. The native code has two hidden parameters.
  (if (and (eq (type-of array) 'sxcl-closure) (interpreted-function-p array))
      (let ((code (sxcl--function-code array)))
        (cond ((eq index 0) (cddr (cadr code)))
              ((eq index 1) (cddr code))
              ((eq index 2) (sxcl--closure-context array))
              (t (signal 'args-out-of-range (list array index)))))
    (let ((item (aref array index)))
      (while (and (null item) (char-table-p array) (setq array (char-table-parent array)))
        (setq item (aref array index)))
      (if (stringp array) (lexical--code item) item))))

(defun lexical--text-properties-at (position &optional object)
  ;; Extents report the oldest pair first. GNU puts newer pairs at the front.
  (let ((props (text-properties-at position object)) ordered)
    (while props
      (setq ordered (cons (car props) (cons (cadr props) ordered))
            props (cddr props)))
    ordered))

(defun lexical--key-sequence (keys)
  ;; GNU where-is returns strings for character-only key sequences.
  (if (not (vectorp keys)) keys
    (condition-case nil
        (events-to-keys (vconcat (mapcar #'character-to-event keys)))
      (error keys))))

(defun lexical--where-is-internal (command &optional maps first noindirect no-remap)
  (let ((keys (where-is-internal command maps first noindirect no-remap)))
    (if first (lexical--key-sequence keys)
      (mapcar #'lexical--key-sequence keys))))

(defun lexical--char-syntax (character &optional table)
  (char-int (char-syntax character table)))

(defun lexical--indirect-function (object &optional _noerror)
  ;; A forward reference has no definition yet. Still diagnose cycles.
  (condition-case nil (indirect-function object) (void-function nil)))

(defun lexical--regexp-quote (text)
  ;; A closing bracket is literal outside a bracket expression.
  (mapconcat 'regexp-quote (split-string text "]" nil) "]"))

(defun lexical--divide (number &rest divisors)
  ;; The host number tower extends division to infinities. GNU integer
  ;; division instead signals before a subsequent operation sees one.
  (when (and (integerp number) (memq 0 divisors) (every #'integerp divisors))
    (signal 'arith-error (cons '/ (cons number divisors))))
  (apply #'/ number divisors))

(defconst lexical--sequence-ops
  '((mapcar . lexical--mapcar) (mapc . lexical--mapc)
    (/ . lexical--divide) (indirect-function . lexical--indirect-function)
    (regexp-quote . lexical--regexp-quote)
    (concat . lexical--concat) (string . lexical--string) (char-to-string . lexical--char-to-string)
    (make-string . lexical--make-string) (string-to-multibyte . lexical--string-to-multibyte)
    (characterp . lexical--characterp) (string-to-char . lexical--string-to-char)
    (downcase . lexical--downcase) (upcase . lexical--upcase)
    (facep . lexical--facep)
    (char-after . lexical--char-after) (char-before . lexical--char-before)
    (following-char . lexical--following-char) (preceding-char . lexical--preceding-char)
    (where-is-internal . lexical--where-is-internal)
    (text-properties-at . lexical--text-properties-at)
    (make-char-table . lexical--make-char-table)
    (aref . lexical--aref) (char-syntax . lexical--char-syntax)
    (elt . lexical--elt) (append . lexical--append) (vconcat . lexical--vconcat)))

(defun lexical--emit (form scope)
  (let ((op (car-safe form)) (cl-not-toplevel t))
    (cond
     ((symbolp form)
      (let ((expansion (lexical--symbol-macro form scope)))
        (if expansion
            (lexical--emit (cdr expansion) scope)
          (let ((loc (and form (lexical--lookup form scope))))
            (if loc (list lexical--access loc) form)))))
     ((atom form) form)
     ;; An embedded language can supply an already lowered expression
     ;; as the value in an Elisp SETF. Keep its evaluation position.
     ((eq op lexical--emitted) (cadr form))
     ((eq op 'quote) form)
     ((eq op 'function)
      (let ((fn (cadr form)))
        (cond ((eq (car-safe fn) 'lambda)
               (lexical--lambda (cadr fn) (cddr fn) scope))
              ((assq fn lexical--sequence-ops)
               (list 'function (cdr (assq fn lexical--sequence-ops))))
              (t form))))
     ((eq op 'lambda) (lexical--lambda (cadr form) (cddr form) scope))
     ((eq (car-safe op) 'lambda)
      (cons 'funcall (cons (lexical--emit op scope) (lexical--body (cdr form) scope))))
     ((memq op '(defun defmacro))
      (let ((body (nthcdr 3 form)) metadata)
        ;; The expansion pass consumes DECLARE before the native
        ;; defmacro evaluator sees it. Retain its definition properties.
        (when (eq op 'defmacro)
          (when (stringp (car body)) (setq body (cdr body)))
          (while (eq (car-safe (car body)) 'declare)
            (dolist (spec (cdar body))
              (when (eq (car-safe spec) 'obsolete)
                (push (apply 'sxcl--declare-obsolete (cadr form) (nth 2 form) (cdr spec))
                      metadata))
              (let ((property (cdr (assq (car-safe spec)
                                         '((debug . edebug-form-spec) (indent . lisp-indent-function)
                                           (doc-string . doc-string-elt))))))
                (when property
                  (push (list 'put (list 'quote (cadr form)) (list 'quote property)
                              (list 'quote (cadr spec))) metadata))))
            (setq body (cdr body))))
        (let ((fn (lexical--lambda (nth 2 form) (nthcdr 3 form) scope op (cadr form))))
          (if metadata (cons 'prog1 (cons fn (nreverse metadata))) fn))))
     ((memq op '(let let*)) (lexical--let form scope))
     ((memq op '(setq setq-default)) (lexical--assign form scope))
     ((memq op '(defvar defconst defregexp))
      (push (cadr form) macroexp--dynvars)
      (if (cddr form)
          (cons op (cons (cadr form) (cons (lexical--emit (nth 2 form) scope)
                                          (nthcdr 3 form))))
        form))
     ((eq op 'custom-declare-variable)
      (when (eq (car-safe (cadr form)) 'quote)
        (push (cadr (cadr form)) macroexp--dynvars))
      (cons op (lexical--body (cdr form) scope)))
     ((and lexical--symbol-macros (memq op '(cl-letf cl-letf*)))
      (let (bindings)
        (dolist (binding (cadr form))
          (let ((place (lexical--symbol-macro (car binding) scope)))
            (push (if place (cons (cdr place) (cdr binding)) binding) bindings)))
        (lexical--emit (cons (if (eq op 'cl-letf) 'letf 'letf*)
                             (cons (nreverse bindings) (cddr form))) scope)))
     ((eq op 'condition-case) (lexical--condition-case form scope))
     ((eq op 'cond)
      (cons 'cond (mapcar (lambda (clause) (lexical--body clause scope)) (cdr form))))
     ((eq op 'interactive) form)
     ((assq op lexical--operators)
      (funcall (get op 'lexical-emitter) form scope))
     (t (let ((expanded (lexical--expand form)))
          (if (eq expanded form)
              (cons (or (cdr (assq op lexical--sequence-ops)) op)
                    (lexical--body (cdr form) scope))
            (lexical--emit expanded scope)))))))

(defun lexical--prepare-eval (form environment)
  (let ((macroexp--dynvars nil) (lexical--macros nil) (lexical-binding t) scope)
    (when (consp environment)
      (dolist (item environment)
        (cond ((symbolp item) (push item macroexp--dynvars))
              ((and (consp item) (symbolp (car item)))
               (push (cons (car item) (cons (cons 'captured 'external)
                                            (list 'quote item))) scope))
              (t (error "Invalid lexical binding %S" item)))))
    (lexical--finish (lexical--emit form (nreverse scope)))))

(defun lexical--top (lexical--form lexical--consumer)
  ;; Install a macro or require a library before expanding its next use.
  (setq lexical--form (lexical--expand lexical--form))
  (cond
   ;; defsubst expands to (prog1 (defun ...) (proclaim-inline ...)).
   ;; Run each top-level form through the declaration pass, preserving
   ;; the definition's result and making setters available immediately.
   ((and (eq (car-safe lexical--form) 'prog1)
         (eq (car-safe (cadr lexical--form)) 'defun))
    (prog1 (lexical--top (cadr lexical--form) lexical--consumer)
      (dolist (part (cddr lexical--form)) (lexical--top part lexical--consumer))))
   ((eq (car-safe lexical--form) 'defun)
    ;; A setter declaration belongs to the definition, not a call of
    ;; the function. Make it visible to subsequent forms in this file
    ;; as well as users loading the resulting bytecode.
    (let ((body (nthcdr 3 lexical--form)) declarations)
      (when (stringp (car body)) (setq body (cdr body)))
      (while (eq (car-safe (car body)) 'declare)
        (dolist (spec (cdar body))
          (let ((handler (cadr (assq (car spec) defun-declarations-alist))))
            (when handler
              (let ((code (apply handler (cadr lexical--form)
                                 (nth 2 lexical--form) (cdr spec))))
                (push (if (memq (car spec) '(gv-setter gv-expander))
                          (list 'eval-and-compile code) code)
                      declarations)))))
        (setq body (cdr body)))
      (prog1 (funcall lexical--consumer (lexical--finish (lexical--emit lexical--form nil)))
        (dolist (declaration (nreverse declarations))
          (lexical--top declaration lexical--consumer)))))
   ;; A warning wrapper does not delimit the scope of a file's
   ;; declarations. Keep the wrapper for compiler diagnostics.
   ((memq (car-safe lexical--form) '(with-no-warnings with-suppressed-warnings))
    (dolist (part (if (eq (car lexical--form) 'with-no-warnings)
                      (cdr lexical--form) (cddr lexical--form)))
      (when (eq (car-safe part) 'defvar) (push (cadr part) macroexp--dynvars)))
    (funcall lexical--consumer (lexical--finish (lexical--emit lexical--form nil))))
   ((eq (car-safe lexical--form) 'progn)
    (let (lexical--result)
      (dolist (lexical--part (cdr lexical--form))
        (setq lexical--result (lexical--top lexical--part lexical--consumer)))
      lexical--result))
   (t (funcall lexical--consumer (lexical--finish (lexical--emit lexical--form nil))))))

(defun lexical--eval-top (lexical--form)
  (let ((lexical--macros
         '((eval-and-compile . (lambda (&rest forms)
                                 (list 'quote (lexical--top (cons 'progn forms) 'eval)))))))
    (let ((macroexpand-all-environment lexical--macros))
      (lexical--top lexical--form 'eval))))

(defun byte-ir--lexical-name (form)
  (when (eq (car-safe form) lexical--access)
    (let ((place (cdr (cadr form))))
      (and (symbolp place) place))))


;; Both front ends supply resolved lexical locations. Arithmetic and
;; control nodes have a descriptor in the operator position:
;; [operation result-type original-operator stable-operands tag]. Keep the
;; original operator for operations that need the dialect's generic path.
;; Only the byte compiler consumes the descriptors. They are never printed
;; into an .elc, or installed in a function being interpreted.
;; Counts in frame initializers also select the slow arithmetic path.
;; The low bits hold the count, leaving bit 7 (integer) or 6 (float)
;; for Elisp. Old CL instructions have those bits clear.
(defvar byte-ir--elisp nil)
(defvar byte-ir--operators nil)
(defvar byte-ir--frame-locals nil)
(defvar byte-ir--fold-binding nil)
(defconst byte-ir--tag (make-symbol "numeric-ir"))
(defconst byte-ir--float-operations
  '((add . sxcl--op-fadd) (sub . sxcl--op-fsub)
    (mul . sxcl--op-fmul) (div . sxcl--op-fdiv)))

(defun byte-ir--node-p (form)
  (let ((op (car-safe form)))
    (and (vectorp op) (= (length op) 5) (eq (aref op 4) byte-ir--tag))))

(defun byte-ir--op (form)
  (and (byte-ir--node-p form) (aref (car form) 0)))

(defun byte-ir--type (form)
  (cond ((integerp form) 'integer)
        ((floatp form) (if (and (not byte-ir--elisp) (sxcl--single-float-p form))
                            'single 'double))
        ((byte-ir--node-p form) (aref (car form) 1))
        ((eq (car-safe form) lexical--access)
         (get (byte-ir--lexical-name form) 'byte-ir-type))))

(defun byte-ir--result (op args)
  (cond ((memq op '(inc dec)) (byte-ir--type (car args)))
        ((memq op '(lt ge gt le)) 'boolean)
        ((eq op 'while) 'null)
        ((eq op 'progn) (byte-ir--type (car (last args))))
        ((eq op 'if)
         (let ((a (byte-ir--type (cadr args))) (b (and (cddr args) (byte-ir--type (car (last args))))))
           (cond ((eq a b) a)
                 ((and (memq a '(single double float)) (memq b '(single double float))) 'float))))
        (t
         (let ((a (byte-ir--type (car args))) (b (byte-ir--type (cadr args))))
           (cond ((or (eq a 'double) (eq b 'double)) 'double)
                 ((or (eq a 'float) (eq b 'float)) 'float)
                 ((or (eq a 'single) (eq b 'single)) (if (and a b) 'single 'float))
                 ((and (eq a 'integer) (eq b 'integer) (not (eq op 'div))) 'integer))))))

(defun byte-ir--stable-p (form)
  (cond ((atom form) t)
        ((eq (car form) lexical--access) (null (cddr form)))
        ((byte-ir--node-p form) (aref (car form) 3))))

(defun byte-ir--binding (binding)
  (if (symbolp binding) binding
    (let* ((var (car binding)) (value (byte-ir--build (cadr binding)))
           (flags (and byte-ir--elisp (get var 'lexical--local))))
      ;; Flags are complete only after lexical closure conversion. A
      ;; captured location is never private, even if written much later.
      (when (and (eq (car-safe flags) 'local) (byte-ir--type value))
        (let ((kind (byte-ir--type value)))
          (when (memq kind '(integer single double float))
            (put var 'byte-ir-type kind)
            (push var (cdr byte-ir--frame-locals))
            (setq value (list lexical--access (list flags) value)))))
      (list var value))))

(defun byte-ir--build (form)
  (let ((head (car-safe form)))
    (cond
     ((and byte-ir--elisp (symbolp form) (memq form (cdr byte-ir--frame-locals)))
      (list lexical--access (cons (get form 'lexical--local) form)))
     ((or (atom form) (eq head 'quote)) form)
     ((or (not (symbolp head))
          (memq head '(function lambda catch unwind-protect condition-case
                       save-window-excursion)))
      (throw 'byte-ir--boxed nil))
     ((eq head lexical--access)
      (if (cddr form) (list head (cadr form) (byte-ir--build (nth 2 form))) form))
     ((memq head '(let let*))
      (let ((bindings (mapcar 'byte-ir--binding (cadr form))))
        (cons head (cons bindings (mapcar 'byte-ir--build (cddr form))))))
     ((and byte-ir--elisp (memq head '(setq setq-default)))
      (unless (= (length form) 3) (throw 'byte-ir--boxed nil))
      (let ((var (cadr form)) (rhs (byte-ir--build (nth 2 form))))
        (if (not (memq var (cdr byte-ir--frame-locals))) (list head var rhs)
          (unless (eq head 'setq) (throw 'byte-ir--boxed nil))
          (list lexical--access (cons (get var 'lexical--local) var) rhs))))
     ((and byte-ir--elisp (memq head '(cond defvar defconst defun defmacro interactive
                                           save-excursion save-restriction save-current-buffer)))
      (throw 'byte-ir--boxed nil))
     (t
      (let* ((args (mapcar 'byte-ir--build (cdr form)))
             (control (memq head '(if while progn)))
             (op (if control head (cdr (assq head byte-ir--operators)))))
        (if (or (null op) (and (not control)
                               (/= (length args) (if (memq op '(inc dec)) 1 2))))
            (cons head args)
          (cons (vector op (byte-ir--result op args) head
                        (and (not control) (byte-ir--stable-p (car args))
                             (byte-ir--stable-p (cadr args)))
                        byte-ir--tag)
                args)))))))

(defvar byte-ir--frame-arguments nil)
(defvar byte-ir--integer-slots nil)
(defvar byte-ir--float-slots nil)
(defvar byte-ir--float-count 0)

(defun byte-ir--float-slot ()
  (when (>= byte-ir--float-count 63) (throw 'byte-ir--boxed nil))
  (setq byte-ir--float-count (1+ byte-ir--float-count)))

(defun byte-ir--float-read (form)
  (and (eq (car-safe form) lexical--access) (null (cddr form))
       (cdr (assq (byte-ir--lexical-name form) byte-ir--float-slots))))

(defun byte-ir--float-operand (form delay)
  ;; (slot . code) with slot zero for an ordinary stack value. A nested
  ;; arithmetic operation writes its own slot before its parent executes.
  (let ((slot (byte-ir--float-read form)))
    (cond ((and slot delay) (cons slot nil))
          (slot
           (let ((tmp (byte-ir--float-slot)))
             (cons tmp (list 'sxcl--op-fcopy (+ tmp (lsh slot 6))))))
          ((and (assq (byte-ir--op form) byte-ir--float-operations)
                (memq (byte-ir--type form) '(single double float)))
           (let ((tmp (byte-ir--float-slot)))
             (cons tmp (byte-ir--float-store tmp form))))
          (t (cons 0 (byte-ir--frame-walk form nil))))))

(defun byte-ir--float-store (slot form)
  (let* ((kind (byte-ir--op form))
         (unit (memq kind '(inc dec)))
         (op (if unit (if (eq kind 'inc) 'sxcl--op-fadd 'sxcl--op-fsub)
               (cdr (assq kind byte-ir--float-operations))))
         (right (and op (if unit 1 (nth 2 form)))))
    (if (not op)
        (list 'sxcl--op-fset slot (byte-ir--frame-walk form nil))
      (let ((a (byte-ir--float-operand (cadr form) (byte-ir--stable-p right)))
            (b (byte-ir--float-operand right t)))
        (list op (+ slot (lsh (car a) 6) (lsh (car b) 12)) (cdr a) (cdr b))))))

(defun byte-ir--integer-read (form)
  (and (eq (car-safe form) lexical--access) (null (cddr form))
       (cdr (assq (byte-ir--lexical-name form) byte-ir--integer-slots))))

(defun byte-ir--integer-store (slot form)
  ;; Update in place only when the operands are simple local reads.
  ;; Any expression with side effects keeps its original evaluation order.
  (let* ((op (byte-ir--op form))
         (unit (memq op '(inc dec)))
         (source (and (or unit (memq op '(add sub)))
                      (eq slot (byte-ir--integer-read (cadr form)))
                      (if unit 0 (byte-ir--integer-read (nth 2 form))))))
    (if source
        (list (if (memq op '(inc add))
                  'sxcl--op-iadd 'sxcl--op-isub)
              (+ slot (lsh source 4)))
      (list 'sxcl--op-iset slot (byte-ir--frame-walk form nil)))))

(defun byte-ir--integer-test (form)
  (let ((op (cdr (assq (byte-ir--op form) '((lt . sxcl--op-ilt) (ge . sxcl--op-ige))))))
    (when (and op (= (length form) 3))
      (let ((a (byte-ir--integer-read (cadr form))) (b (byte-ir--integer-read (nth 2 form))))
        (and a b (list op (+ a (lsh b 4))))))))

(defun byte-ir--frame-body (forms discard)
  (let (result)
    (while forms
      (push (byte-ir--frame-walk (car forms) (or discard (cdr forms))) result)
      (setq forms (cdr forms)))
    (nreverse result)))

(defun byte-ir--frame-walk (form discard)
  (cond
   ((and (symbolp form) (cdr (assq form byte-ir--frame-arguments))))
   ((or (atom form) (eq (car form) 'quote)) form)
   ((byte-ir--node-p form)
    (or (byte-ir--integer-test form)
        (byte-ir--frame-walk (cons (aref (car form) 2) (cdr form)) discard)))
   ;; The editor compiles these into separate bytecode objects. A slot
   ;; cannot be shared across that boundary, even for a synchronous call.
   ((memq (car form) '(function lambda catch unwind-protect condition-case
                       save-window-excursion))
    (throw 'byte-ir--boxed nil))
   ((eq (car form) lexical--access)
    (let* ((name (byte-ir--lexical-name form))
           (integer (cdr (assq name byte-ir--integer-slots)))
           (slot (cdr (assq name byte-ir--float-slots))))
      (cond (integer
             (if (cddr form) (byte-ir--integer-store integer (nth 2 form))
               (list 'sxcl--op-iget integer)))
            ((and (not slot) (assq name byte-ir--frame-arguments))
             (if (cddr form) (throw 'byte-ir--boxed nil)
               (cdr (assq name byte-ir--frame-arguments))))
            ((not slot)
             (if (cddr form)
                 (list lexical--access (cadr form) (byte-ir--frame-walk (nth 2 form) nil))
               form))
            ((not (cddr form)) (list 'sxcl--op-fbox slot))
            (t (let ((store (byte-ir--float-store slot (nth 2 form))))
                 (if discard store (list 'progn store (list 'sxcl--op-fbox slot))))))))
   ((and (memq (car form) '(let let*))
         byte-ir--fold-binding (funcall byte-ir--fold-binding form)))
   ((memq (car form) '(let let*))
    (let ((body (byte-ir--frame-body (cddr form) discard))
          bindings stores)
      (dolist (binding (cadr form))
        (let* ((name (if (consp binding) (car binding) binding))
               (integer (cdr (assq name byte-ir--integer-slots)))
               (slot (cdr (assq name byte-ir--float-slots)))
               (init (and (consp binding) (cadr binding))))
          (if (or slot integer)
              (push (if slot (byte-ir--float-store slot (nth 2 init))
                      (byte-ir--integer-store integer (nth 2 init))) stores)
            ;; Run preceding slot initializers at this exact point.
            (setq init (byte-ir--frame-walk init nil))
            (when stores
              (setq init (cons 'progn (nreverse (cons init stores))) stores nil))
            (push (list name init) bindings))))
      (when stores
        (if (and bindings (eq (car form) 'let))
            ;; Parallel LET must evaluate every initializer before it
            ;; installs any dynamic binding. Keep the last ordinary value.
            (setcar (cdar bindings)
                    (cons 'prog1 (cons (cadar bindings) (nreverse stores))))
          (setq body (append (nreverse stores) body))))
      (if bindings (cons (car form) (cons (nreverse bindings) body))
        (cons 'progn body))))
   ((eq (car form) 'progn) (cons 'progn (byte-ir--frame-body (cdr form) discard)))
   ((eq (car form) 'while)
    (cons 'while (cons (byte-ir--frame-walk (cadr form) nil)
                       (byte-ir--frame-body (cddr form) t))))
   ((eq (car form) 'if)
    (cons 'if (cons (byte-ir--frame-walk (cadr form) nil)
                    (cons (byte-ir--frame-walk (nth 2 form) discard)
                          (byte-ir--frame-body (nthcdr 3 form) discard)))))
   (t (cons (car form) (mapcar (lambda (arg) (byte-ir--frame-walk arg nil)) (cdr form))))))

(defun byte-ir--lower-frame (original arguments)
  (or (catch 'byte-ir--boxed
        (let ((code original) (byte-ir--float-count 0) (integers 0)
              byte-ir--float-slots byte-ir--integer-slots byte-ir--frame-arguments inputs)
          ;; The private environment and value destination occupy the
          ;; first two argument positions. Nested code needs real bindings.
          (setq code (byte-ir--build code))
          (dolist (arg arguments)
            (push (list arg 'sxcl--op-arg (length byte-ir--frame-arguments))
                  byte-ir--frame-arguments))
          (dolist (var (append (car byte-ir--frame-locals) (cdr byte-ir--frame-locals)))
            (let ((argument (memq var (car byte-ir--frame-locals))))
              (cond ((eq (get var 'byte-ir-type) 'integer)
                     ;; Each pair of operands fits in one instruction byte.
                     ;; Excess bindings can still use the ordinary stack.
                     (when (< integers 15)
                       (setq integers (1+ integers))
                       (push (cons var integers) byte-ir--integer-slots)
                       (when argument (push (list 'sxcl--op-iset integers (byte-ir--frame-walk var nil)) inputs))))
                    ((featurep 'fpfloat)
                     (let ((slot (byte-ir--float-slot)))
                       (push (cons var slot) byte-ir--float-slots)
                       (when argument (push (list 'sxcl--op-fset slot (byte-ir--frame-walk var nil)) inputs)))))))
          (let ((body (byte-ir--frame-walk code nil)))
            (append (list 'progn)
                    (when (> integers 0) (list (list 'sxcl--op-iinit (+ integers (if byte-ir--elisp 128 0)))))
                    (when (> byte-ir--float-count 0)
                      (list (list 'sxcl--op-finit (+ byte-ir--float-count (if byte-ir--elisp 64 0)))))
                    inputs (list body)))))
      original))

(defun byte-ir--candidate-p (form)
  ;; Only a private symbol created for a lexical LET can be a candidate.
  ;; Ignore data and nested functions, which have their own frame.
  (and (consp form) (not (memq (car form) '(quote function lambda)))
       (let ((rest (cdr form)) found)
         (if (memq (car form) '(let let*))
             (let ((bindings (pop rest)))
               (while (and (consp bindings) (not found))
                 (let* ((item (pop bindings)) (var (car-safe item)))
                   (setq found (and (symbolp var) var
                                    (eq (car-safe (get var 'lexical--local)) 'local)))))))
         (while (and (consp rest) (not found))
           (setq found (byte-ir--candidate-p (pop rest))))
         found)))

(defun byte-ir--elisp-body (form)
  (if (not (byte-ir--candidate-p form)) form
    (let* ((byte-ir--elisp t) (byte-ir--frame-locals (cons nil nil))
           (byte-ir--fold-binding nil)
           (byte-ir--operators '((+ . add) (- . sub) (* . mul) (lexical--divide . div)
                                 (1+ . inc) (1- . dec) (< . lt) (>= . ge)))
           (code (byte-ir--lower-frame form nil)))
      (if (or (eq code form) (not (cdr byte-ir--frame-locals))) form
        (lexical--finish code)))))

(provide 'lexical)
;;; lexical.el ends here
