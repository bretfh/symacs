;;; sxcl.el --- Lexical functions and multiple values on the SXEmacs heap
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Give the bootstrap the same allocation budget as an interactive
;; session. Respect a threshold chosen by an embedding editor.
(defun sxcl--configure-gc ()
  ;; The C runtime initializes this variable again after restoring a dump.
  (when (= gc-cons-threshold 500000)
    (setq gc-cons-threshold (* 8 1024 1024))))
(sxcl--configure-gc)

(require 'lexical)
(defconst sxcl-directory (file-name-directory load-file-name))

(dolist (fn '(define-fringe-bitmap fringe-bitmap-p destroy-fringe-bitmap))
  (autoload fn (expand-file-name "sxcl-fringe" sxcl-directory)))
(load (expand-file-name "sxcl-packages.el" sxcl-directory) nil t)
(load (expand-file-name "sxcl-lambda.el" sxcl-directory) nil t)
(load (expand-file-name "sxcl-debug.el" sxcl-directory) nil t)

;; While bootstrapping CLOS the only available errors are editor errors.
;; Failed construction of a condition must not recursively construct another.
(defvar sxcl--condition-building nil)
(defun sxcl--cl-error (datum &rest arguments)
  (if (or sxcl--condition-building (not (fboundp 'sxcl--raise)))
      (apply 'error datum arguments)
    (sxcl--raise datum arguments)))

;; Rendering an editor diagnostic is incidental to signalling the error.
;; Even a broken :report must let a handler recover the original instance.
(defvar sxcl--reporting-error nil)
(defun sxcl--error-description (object)
  (if sxcl--reporting-error "Error in condition report"
    (let ((sxcl--reporting-error t))
      (condition-case nil (sxcl--condition-message object)
        (error "Error in condition report")))))

(defconst sxcl--complex-tag 'sxcl-complex)

(defun sxcl--complex-p (value)
  (and (recordp value) (eq (aref value 0) sxcl--complex-tag)))

(defun sxcl--cl-numberp (value)
  (or (numberp value) (sxcl--complex-p value)))

(defun sxcl--cl-equal (a b)
  ;; A displaced string or bit vector has a descriptor, but EQUAL
  ;; compares the active elements just as it does for a native vector.
  (cond ((eq a b) t)
        ((sxcl--cl-numberp a) (sxcl-eql a b))
        ((and (consp a) (consp b))
         (while (and (consp a) (consp b) (sxcl--cl-equal (car a) (car b)))
           (setq a (cdr a) b (cdr b)))
         (if (and (consp a) (consp b)) nil (sxcl--cl-equal a b)))
        ((and (sxcl--pathname-class-p (sxcl--instance-class a))
              (sxcl--pathname-class-p (sxcl--instance-class b)))
         (and (eq (sxcl--instance-class a) (sxcl--instance-class b))
              (equal (sxcl--path-text a) (sxcl--path-text b))
              (or (not (save-match-data (string-match "[*?]" (sxcl--path-text a))))
                  (sxcl--same-pattern-p a b))))
        ((or (sxcl--array-header a) (sxcl--array-header b))
         (and (or (and (sxcl--cl-stringp a) (sxcl--cl-stringp b))
                  (and (sxcl--bit-vector-p a) (sxcl--bit-vector-p b)))
              (sxcl--equal-vector-elements a b)))
        ;; General vectors and hash tables compare by identity in CL.
        ((or (vectorp a) (hash-table-p a)) nil)
        (t (equal a b))))

(defun sxcl--checked-complex-p (value)
  ;; Validate operands while choosing between native and complex arithmetic.
  (cond ((numberp value) nil)
        ((sxcl--complex-p value) t)
        (t (sxcl--cl-error (car (sxcl--exported sxcl--cl "type-error"))
                           :datum value :expected-type 'number))))

(defun sxcl--complex-operands-p (numbers &optional complex)
  (dolist (value numbers)
    (when (sxcl--checked-complex-p value) (setq complex t)))
  complex)

(defun sxcl--cl-multiply (&rest numbers)
  (if (sxcl--complex-operands-p numbers)
      (sxcl--complex-product numbers)
    (apply '* numbers)))

(defun sxcl--cl-zerop (value)
  (if (sxcl--checked-complex-p value)
      (and (zerop (aref value 1)) (zerop (aref value 2)))
    (zerop value)))

(defun sxcl--cl-numeric-equal (first &rest rest)
  (if (sxcl--complex-operands-p rest (sxcl--checked-complex-p first))
      (sxcl--complex-equal first rest)
    (apply '= first rest)))

(defun sxcl--cl-distinct (first &rest rest)
  ;; CL compares every pair. The editor compares adjacent values.
  (let ((complex (sxcl--complex-operands-p rest (sxcl--checked-complex-p first))))
    (catch 'duplicate
      (while rest
        (dolist (other rest)
          (when (if complex (sxcl--complex-equal first (list other)) (= first other))
            (throw 'duplicate nil)))
        (setq first (pop rest)))
      t)))

(defun sxcl--cl-abs (value)
  (if (sxcl--checked-complex-p value) (sxcl--magnitude value) (abs value)))

(defun sxcl--checked-real (value)
  (if (numberp value) value
    (sxcl--cl-error (car (sxcl--exported sxcl--cl "type-error"))
                    :datum value :expected-type (car (sxcl--exported sxcl--cl "real")))))

(defun sxcl--cl-plusp (value) (> (sxcl--checked-real value) 0))
(defun sxcl--cl-minusp (value) (< (sxcl--checked-real value) 0))

(defun sxcl--cl-min (first &rest rest)
  (dolist (x rest) (sxcl--checked-real x))
  (apply 'min (sxcl--checked-real first) rest))

(defun sxcl--cl-max (first &rest rest)
  (dolist (x rest) (sxcl--checked-real x))
  (apply 'max (sxcl--checked-real first) rest))

(defun sxcl--cl-increment (value)
  (if (numberp value) (1+ value) (sxcl--cl-add value 1)))

(defun sxcl--cl-decrement (value)
  (if (numberp value) (1- value) (sxcl--cl-subtract value 1)))

(defun sxcl--cl-add (&rest numbers)
  (if (sxcl--complex-operands-p numbers)
      (sxcl--complex-sum '+ numbers)
    (apply '+ numbers)))

(defun sxcl--cl-subtract (first &rest rest)
  (if (sxcl--complex-operands-p rest (sxcl--checked-complex-p first))
      (sxcl--complex-sum '- (cons first rest))
    (apply '- first rest)))

;; Ordinary rank-one arrays use the editor's native fast path.
;; Indirect arrays carry one replaceable descriptor in a tagged record.
(defvar sxcl--array-tag (make-symbol "sxcl-array"))

(defun sxcl--array-header (x)
  (and (recordp x) (eq (aref x 0) sxcl--array-tag) (aref x 1)))

(defun sxcl--cl-aref (array &rest indices)
  (let ((index (car indices)))
    (cond ((sxcl--array-header array) (sxcl--array-ref array indices))
          ;; Keep compiler vectors and editor records on the primitive
          ;; path. Invalid CL subscripts need a recoverable TYPE-ERROR.
          ((and (null (cdr indices)) (integerp index) (>= index 0)
                (or (recordp array) (and (arrayp array) (< index (length array)))))
           (aref array index))
          (t (sxcl--array-ref array indices)))))

(defun sxcl--require-sequence (seq)
  ;; SXEmacs also treats tables and internal package vectors as sequences.
  (unless (or (listp seq) (stringp seq) (bit-vector-p seq)
              (and (vectorp seq)
                   (or (not (fboundp 'sxcl--simple-vector-p))
                       (sxcl--simple-vector-p seq)))
              (and (sxcl--array-header seq) (= (sxcl--array-rank seq) 1)))
    (sxcl--cl-error (car (sxcl--exported sxcl--cl "type-error"))
                    :datum seq :expected-type 'sequence))
  seq)

(defun sxcl--cl-length (seq)
  (sxcl--require-sequence seq)
  (if (and (recordp seq) (sxcl--array-header seq))
      (sxcl--active-length seq)
    (length seq)))

(defun sxcl--cl-vectorp (x)
  (cond ((vectorp x) (sxcl--simple-vector-p x))
        ((arrayp x) t)
        ((sxcl--array-header x) (= (sxcl--array-rank x) 1))))

(defun sxcl--cl-stringp (x)
  (or (stringp x) (and (sxcl--array-header x) (sxcl--string-array-p x))))

(defun sxcl--proper-list (items)
  (unless (proper-list-p items)
    (sxcl--cl-error (car (sxcl--exported sxcl--cl "type-error"))
                    :datum items :expected-type
                    (list (car (sxcl--exported sxcl--cl "satisfies")) 'proper-list-p)))
  items)

(defun sxcl--cl-mapcar (fn items &rest others)
  (if (null others) (mapcar fn (sxcl--proper-list items))
    (apply 'mapcar* fn (sxcl--proper-list items)
           (mapcar 'sxcl--proper-list others))))

(defun sxcl--cl-mapc (fn items &rest others)
  (apply 'mapc fn (sxcl--proper-list items) (mapcar 'sxcl--proper-list others))
  items)

(defun sxcl--cl-nthcdr (index items)
  (unless (natnump index)
    (sxcl--cl-error (car (sxcl--exported sxcl--cl "type-error"))
                    :datum index :expected-type '(integer 0)))
  (nthcdr index items))

;; The bootstrap and compiled emitter both look up compound lexical keys.
(defun sxcl--assoc-equal (key entries) (assoc key entries))

(defun sxcl--program-error (message &rest args)
  (if (fboundp 'sxcl--raise)
      (sxcl--cl-error 'sxcl-argument-error :format-control (apply 'format message args))
    (apply 'error message args)))

(defun sxcl--variable (name)
  (unless (and (symbolp name) (not (memq name '(nil t)))
               (not (keywordp name)))
    (error "Expected a variable name: %S" name))
  name)

(defun sxcl--writable (name)
  (when (and (symbolp name) (get name 'sxcl-constant))
    (error "Cannot bind or assign constant %S" name))
  name)

(defun sxcl--cl-set (name value) (set (sxcl--writable name) value))
(defun sxcl--cl-makunbound (name) (makunbound (sxcl--writable name)))

(defun sxcl--dynamic-bindings (names values body)
  ;; Leave list and symbol validation to the primitive.
  (let ((tail names))
    (while (consp tail)
      (sxcl--writable (car tail))
      (setq tail (cdr tail))))
  (call-with-dynamic-bindings names values body))

(defun sxcl--define-constant (name value doc)
  (when (or (get name 'sxcl-special) (get name 'sxcl-symbol-macro)
            (and (boundp name)
                 (not (and (get name 'sxcl-constant) (sxcl-eql (symbol-value name) value)))))
    (error "Conflicting definition of constant %S" name))
  (sxcl--record-binding :constant name value)
  (set name value)
  (put name 'sxcl-constant t)
  (when doc (put name 'variable-documentation doc))
  name)

(defun sxcl--args (forms scope)
  (mapcar (lambda (arg) (sxcl--emit arg nil scope)) forms))

(defun sxcl--body (forms slot scope)
  (let (prefix)
    (while (cdr forms)
      (push (sxcl--emit (car forms) nil scope) prefix)
      (setq forms (cdr forms)))
    (let ((last (sxcl--emit (car forms) slot scope)))
      (if prefix (cons 'progn (nreverse (cons last prefix))) last))))

(defun sxcl--function-declarations (decl scope)
  (if (eq (car decl) 'ftype)
      (dolist (name (cddr decl) scope)
        (push (cons (cons 'sxcl-ftype (sxcl--function-name name)) (cadr decl)) scope))
    (dolist (name (cdr decl) scope)
      (push (cons (cons 'sxcl-inline (sxcl--function-name name)) (car decl)) scope))))

(defun sxcl--compiler-macro (name scope)
  (let ((fn (get name 'sxcl-compiler-macro)))
    (when (and fn (not (assoc (cons 'function name) scope))
               (not (eq (or (cdr (assoc (cons 'sxcl-inline name) scope))
                            (get name 'sxcl-inline-policy)) 'notinline)))
      (sxcl--observe-expander name fn :compiler-macro))))

(defvar sxcl--compiling nil)
(defvar sxcl--compilation-unit nil)
(defvar sxcl--compilation-caller nil)

;; Record only calls that survived lexical lookup and compiler expansion.
;; The unit has a definition set, first-use locations and source order.
(defun sxcl--note-reference (name scope)
  (unless (or (fboundp name) (get name 'sxcl-ftype) (get name 'sxcl-adapter)
              (assoc (cons 'sxcl-ftype name) scope)
              (gethash name (aref sxcl--compilation-unit 0))
              (gethash name (aref sxcl--compilation-unit 1)))
    (let* ((file (nth 1 sxcl--origin))
           (line (when (and file (car-safe sxcl--scan-stream))
                   (with-current-buffer (car sxcl--scan-stream)
                     (line-number (nth 2 sxcl--origin))))))
      (puthash name (list sxcl--compilation-caller file line (nth 2 sxcl--origin))
               (aref sxcl--compilation-unit 1))
      (push name (aref sxcl--compilation-unit 2)))))

(defun sxcl--note-definition (name)
  (puthash name t (aref sxcl--compilation-unit 0)))

;; The abbreviated declaration (type-name var ...) must name a type in
;; this package. A same-named private symbol is a different declaration.
(defun sxcl--declaration-type-p (kind)
  (and (symbolp kind)
       (or (get kind 'sxcl-class) (get kind 'sxcl-type-expander)
           (let ((name (symbol-name kind)))
             (and (member name '("boolean" "bit" "signed-byte" "unsigned-byte"
                                 "simple-array" "simple-vector" "simple-string"
                                 "simple-bit-vector"))
                  (eq kind (car (sxcl--exported sxcl--cl name))))))))

;; A declaration the compiler does not recognize may be an extension
;; understood by another implementation. Ignore well-formed hints.
(defun sxcl--declaration-hint-p (spec)
  (and (consp spec) (proper-list-p spec)
       (or (symbolp (car spec)) (eq (type-of (car spec)) 'sxcl-class))))

(defun sxcl--bind (bindings body slot scope sequential
                            &optional emitted-inits block-name formals)
  (let ((outer scope) specials policies seen emitted)
    ;; Collect SPECIAL declarations before deciding which bindings are lexical.
    (while (eq (car-safe (car body)) 'declare)
      (dolist (spec (cdar body))
        (cond ((eq (car-safe spec) 'special)
               (setq specials (append (cdr spec) specials)))
              ((memq (car-safe spec) '(inline notinline ftype))
               (push spec policies))
              ((sxcl--declaration-hint-p spec))
              (t (error "Unsupported declaration: %S" spec))))
      (setq body (cdr body)))
    (dolist (binding bindings)
      (when (symbolp binding) (setq binding (list binding)))
      (unless (memq (length binding) '(1 2))
        (error "Invalid binding: %S" binding))
      (let* ((name (sxcl--writable (sxcl--variable (car binding))))
             (init (if emitted-inits (cadr binding)
                     (sxcl--emit (cadr binding) nil (if sequential scope outer))))
             (var (unless (or (memq name specials) (get name 'sxcl-special))
                    (if (memq init formals) init (make-symbol (symbol-name name)))))
             (flags (and var (cons nil nil))))
        ;; A default or LET* initializer can itself pause or signal.
        (when (and sxcl--debug-body sequential (not emitted-inits) (consp init))
          (setq init (sxcl--debug-scope scope init)))
        (when (and (not sequential) (memq name seen))
          (error "Duplicate binding: %S" name))
        (push name seen)
        (push (cons name (and var (cons flags var))) scope)
        (push (list (or var name) flags init) emitted)))
    (dolist (policy (nreverse policies)) (setq scope (sxcl--function-declarations policy scope)))
    (dolist (name specials)
      ;; A free SPECIAL shadows an outer lexical reference in the body.
      ;; It neither establishes a new value nor changes initializer scope.
      (unless (memq name seen)
        (push (list (sxcl--variable name)) scope)))
    (let ((code (if block-name (sxcl--block block-name body slot scope)
                  (sxcl--body body slot scope)))
          lowered)
      (when sxcl--debug-body (setq code (sxcl--debug-scope scope code)))
      ;; An incoming argument already has a private binding. Rebind only
      ;; when its value has to become a shared cell. FLET initializers
      ;; produce closures, so unused method helpers can be omitted safely.
      (dolist (binding emitted)
        (let ((var (car binding)) (flags (cadr binding)) (init (nth 2 binding)))
          (cond ((not flags) (push (list var init) lowered))
                ((and (eq var init)
                      (not (and (eq (car flags) 'captured) (cdr flags)))))
                ((and (eq emitted-inits 'flet) (not (car flags))))
                ;; A discarded LET* binding still has to run its initializer
                ;; at this exact point (e.g. an arity check in a pattern).
                ((and sequential (not (car flags)))
                 (when lowered (setq code (list 'let* lowered code) lowered nil))
                 (setq code (list 'progn init code)))
                (t (push (list var (list lexical--access (list flags) init)) lowered)))))
      (if lowered (list (if sequential 'let* 'let) lowered code) code))))

(defvar sxcl--retain-lambda-source nil)

(defun sxcl--lambda-source (params body name)
  ;; Recompiling the returned lambda must preserve RETURN-FROM. Leave
  ;; declarations and interactive specifications outside the implicit block.
  (if (null name) (cons 'lambda (cons params body))
    (let (prefix)
      (when (and (cdr body) (stringp (car body))) (push (pop body) prefix))
      (when (eq (car-safe (car body)) 'interactive) (push (pop body) prefix))
      (while (eq (car-safe (car body)) 'declare) (push (pop body) prefix))
      (append (list 'lambda params) (nreverse prefix)
              (list (cons 'block (cons name body)))))))

(defun sxcl--lambda (params body scope &optional name global context)
  (let* ((source (and sxcl--retain-lambda-source (not context)
                      (sxcl--lambda-source params body name)))
         (doc (and (cdr body) (stringp (car body)) (pop body)))
         (spec (and (eq (car-safe (car body)) 'interactive) (pop body)))
         (env (make-symbol "sxcl-env"))
         (slot (make-symbol "sxcl-slot"))
         (boundary (list nil env))
         (parsed (sxcl--parameters params))
         (args (car parsed))
         (sxcl--debug-body sxcl--debug-build)
         (sxcl--compilation-caller (or global sxcl--compilation-caller))
         (code (sxcl--bind (append (cadr parsed) context) body slot (cons boundary scope) t nil name args)))
    (when sxcl--debug-body
      (setq code (sxcl--debug-wrap name global args slot code)))
    (when (and spec (or (cddr spec) (and (cdr spec) (not (stringp (cadr spec))))))
      (error "Expected (interactive) or a string argument spec"))
    (list 'sxcl--make-closure
          (list 'function
                (append (list 'lambda (cons env (cons slot args)))
                        (and doc (list doc)) (and spec (list spec)) (list code)))
          (cons 'vector (mapcar 'cdr (cddr boundary)))
          (nth 2 parsed)
          ;; Quoted metadata is shared by every instance of this lambda.
          ;; Slot zero is reserved for typed Elisp closures. Do not put
          ;; the environment, its values or any source markers here.
          (list 'quote (vector nil :sxcl-lambda
                               (if (and global (get global 'sxcl-accessor))
                                   (list 'setf name) name)
                               (and (or scope (cddr boundary)) t) source)))))

(defconst sxcl--symbol-expansion (make-symbol "sxcl-symbol-expansion"))

(defun sxcl--define-symbol-macro (name expansion)
  (sxcl--writable (sxcl--variable name))
  (when (get name 'sxcl-special)
    (error "Cannot define a symbol macro for special variable %S" name))
  ;; The wrapper gives NIL expansions an identity and carries the origin
  ;; of this particular definition through reload and rollback.
  (let ((binding (cons sxcl--symbol-expansion expansion)))
    (sxcl--record-binding :symbol-macro name binding)
    (sxcl--remember-definition binding nil)
    (put name 'sxcl-symbol-macro binding))
  name)

(defun sxcl--global-symbol-macro (name)
  (let ((binding (get name 'sxcl-symbol-macro)))
    (if (and binding sxcl--observed-macros)
        (sxcl--observe-expander name binding :symbol-macro)
      binding)))

(defun sxcl--check-special (name)
  (when (get name 'sxcl-symbol-macro)
    (error "Cannot proclaim symbol macro %S special" name))
  (sxcl--writable (sxcl--variable name)))

(defconst sxcl--funcall-symbol (car (sxcl--exported sxcl--cl "funcall")))
(defvar *macroexpand-hook* sxcl--funcall-symbol)
(put '*macroexpand-hook* 'sxcl-special t)

(defun sxcl--run-macro-hook (macro form scope)
  ;; Ordinary SETF and type expanders have their own calling protocols.
  (if (eq *macroexpand-hook* sxcl--funcall-symbol)
      (sxcl--apply-expander macro form scope)
    (let ((sxcl--expansion-scope scope))
      (funcall *macroexpand-hook* macro form scope))))

(defun sxcl--expand-symbol (binding form scope)
  (if (eq *macroexpand-hook* sxcl--funcall-symbol)
      (cdr binding)
    (sxcl--run-macro-hook (sxcl--symbol-expander (cdr binding)) form scope)))

;; The emitter needs macro lookup before it can compile CORE.
(defun sxcl--global-macro (op)
  ;; The bootstrap expander must work before CL:GET is available.
  (get op 'sxcl-macro))

(load (expand-file-name "expand.sxcl" sxcl-directory) nil t t)

(defun sxcl--setq (pairs scope)
  (let (steps)
    (while pairs
      (unless (cdr pairs) (error "Missing value in SETQ"))
      (let ((name (sxcl--writable (sxcl--variable (pop pairs)))) (form (pop pairs)))
        (if (sxcl--symbol-macro name scope)
            (push (sxcl--emit (list 'setf name form) nil scope) steps)
          ;; Elisp owns any surrounding symbol macro and its SETF method.
          ;; The value is SXCL code, including its arithmetic and packages.
          (push (lexical--write name (sxcl--emit form nil scope) scope) steps))))
    (cons 'progn (nreverse steps))))

(defvar sxcl--load-forms nil)

(defun sxcl--load-value (form)
  (unless (and (memq (length form) '(2 3)) (memq (nth 2 form) '(nil t)))
    (error "Invalid LOAD-TIME-VALUE: %S" form))
  ;; A private symbol keeps its identity through the bytecode printer.
  ;; Nested initializers must run before the initializer using them.
  (let ((cell (list 'quote (make-symbol "sxcl-load-value")))
        (init (sxcl--emit (cadr form) nil nil)))
    (push (list 'set cell init) sxcl--load-forms)
    (list 'symbol-value cell)))

(defun sxcl--prepend-load-forms (code)
  (if sxcl--load-forms
      (cons 'progn (nconc (nreverse sxcl--load-forms) (list code)))
    code))

(defun sxcl--collect (form scope)
  (let* ((sxcl--load-forms nil)
         (slot (make-symbol "sxcl-slot"))
         (body (sxcl--emit form slot scope)))
    (sxcl--prepend-load-forms
     (list 'sxcl--capture (list 'function (list 'lambda (list slot) body))))))

(defun sxcl--bind-values (names producer body slot scope)
  ;; The primary value is already the ordinary return. Subsequent parallel
  ;; initializers read the secondary vector directly, before binding names.
  (let* ((dest (and (cdr names) (make-symbol "sxcl-results")))
         (first (sxcl--emit producer dest scope))
         (extra (list 'cdr dest))
         (bindings (list (list (car names) first)))
         (index 0))
    (dolist (name (cdr names))
      (let ((present (if (= index 0) extra (list '> (list 'length extra) index))))
        (push (list name (list 'if present (list 'aref extra index) nil)) bindings))
      (setq index (1+ index)))
    (cond (dest
           (list 'let (list (list dest '(cons nil nil)))
                 (sxcl--bind (nreverse bindings) body slot scope nil t)))
          (names (sxcl--bind bindings body slot scope nil t))
          (t (list 'progn first (sxcl--body body slot scope))))))

;; Lexical function names and block names occupy separate namespaces.
;; Associate each with a private lexical variable. Capturing the variable
;; then works exactly as it does for any other lexical binding.
(defconst sxcl--named (make-symbol "sxcl-named-lambda"))

(defun sxcl--functions (defs body recursive slot scope)
  (let ((outer scope) bindings init seen)
    (dolist (def defs)
      (unless (and (consp def) (cdr def) (listp (cadr def)))
        (error "Expected a local function definition: %S" def))
      (let* ((name (car def))
             (block (if (symbolp name) name
                      (unless (and (eq (car-safe name) 'setf) (= (length name) 2)
                                   (symbolp (cadr name)))
                        (sxcl--program-error "Invalid local function name: %S" name))
                      (cadr name)))
             (var (make-symbol (symbol-name block))))
        (when (member name seen) (error "Duplicate local function: %S" name))
        (push name seen)
        (push (cons (cons 'function name) var) scope)
        (if recursive
            (progn
              (push (list var nil) bindings)
              (push (list 'setq var (cons sxcl--named (cons block (cdr def)))) init))
          (push (list var (sxcl--lambda (cadr def) (cddr def) outer block)) bindings))))
    ;; A free SPECIAL declaration in the body of LABELS does not
    ;; retroactively change the environment of its local definitions.
    (when (and recursive (eq (car-safe (car body)) 'declare))
      (setq body (list (cons 'locally body))))
    (sxcl--bind (nreverse bindings)
                (append (nreverse init) body) slot scope nil
                (if recursive t 'flet))))

(defun sxcl--block (name body slot scope)
  (unless (symbolp name) (error "Invalid block name: %S" name))
  (let* ((tag (make-symbol "sxcl-block"))
         (inner (cons (cons (cons 'block name) tag) scope))
         (loc (cons (cons nil nil) tag))
         (code (sxcl--body body slot (cons (cons tag loc) inner))))
    ;; A block needs a distinct live tag for each activation. Elide blocks
    ;; with no references, including the implicit block in most defuns.
    (if (get tag 'sxcl-used)
        (list 'let (list (list tag '(cons nil nil)))
              (list 'sxcl--catch tag slot (list 'function (list 'lambda nil code))))
      code)))

(defun sxcl--throw-form (tag value scope)
  (let ((dest (make-symbol "sxcl-exit")))
    (list 'let (list (list dest '(cons nil nil)))
          (list 'sxcl--throw (sxcl--emit tag nil scope)
                (sxcl--emit value dest scope) dest))))

(defun sxcl--return (name value scope)
  (let ((tag (cdr (assoc (cons 'block name) scope))))
    (unless tag (error "No enclosing block named %S" name))
    (put tag 'sxcl-used t)
    (sxcl--throw-form tag value scope)))

(defun sxcl--macro-lambda (form scope &optional compiler)
  ;; Every expander receives (form environment). Destructure the actual
  ;; argument spine, so &whole and dotted tails preserve source identity.
  (let ((remaining (sxcl--pattern-list (cadr form)))
        (call (make-symbol "sxcl-call")) (env (make-symbol "sxcl-env"))
        params context environment names)
    (when (eq (car remaining) '&whole)
      (pop remaining)
      (let ((whole (pop remaining)))
        (if (consp whole)
            (setq context (nreverse (sxcl--destructure whole call)))
          (push (list (sxcl--variable whole) call) context))))
    (while remaining
      (let ((p (pop remaining)))
        (if (eq p '&environment)
            (progn
              (when environment (error "Duplicate &environment"))
              (setq environment (sxcl--variable (pop remaining)))
              (push (list environment env) context))
          (when (eq p '&whole) (error "Misplaced &whole"))
          (push p params))))
    (setq names (mapcar 'car context))
    (when (memq (car names) (cdr names)) (error "Duplicate context variable"))
    (unless (symbolp (car form)) (error "Invalid macro name: %S" (car form)))
    (sxcl--lambda (list call env) (cddr form) scope (car form) nil
                  (append (nreverse context)
                          (sxcl--destructure (nreverse params)
                                             (list (if compiler 'sxcl--compiler-arguments 'cdr) call)
                                             (list names))))))

(defun sxcl--macrolet-scope (defs scope)
  (let ((outer scope))
    (dolist (def defs)
      ;; A local macro can use outer macros, but its expander cannot close
      ;; over runtime variables of the program it is expanding.
      (let ((env nil))
        (dolist (entry outer)
          (when (or (and (eq (car-safe (car entry)) 'function)
                         (not (symbolp (cdr entry))))
                    (and (eq (car-safe (cdr entry)) sxcl--symbol-expansion)
                         (eq entry (assq (car entry) outer))))
            (push entry env)))
        (push (cons (cons 'function (car def))
                    (eval (lexical--finish (sxcl--macro-lambda def (nreverse env)))))
              scope)))
    scope))

(defun sxcl--define-function (name function params &optional doc generic existing)
  ;; A generic has a stable function cell. Its methods may belong to
  ;; different projects, so only roll back the cell on creation failure.
  (if generic
      (when sxcl--generation-files
        (push (sxcl--binding-snapshot :function name) sxcl--generation-undo))
    (sxcl--record-binding :function name function))
  (put name 'sxcl-function-doc doc)
  (unless existing (sxcl--remember-definition function params))
  (put name 'sxcl-macro nil)
  (defalias name function)
  (when (assq name sxcl--traces) (sxcl--refresh-traces))
  (if (commandp function) (sxcl--publish-command name function)
    (sxcl--withdraw-command name))
  (if (get name 'sxcl-accessor) (list 'setf (get name 'sxcl-accessor)) name))

(defun sxcl--unbind-function (name)
  ;; A function snapshot includes the CL macro and documentation. Keep
  ;; the old closure callable for anyone who already holds it.
  (sxcl--record-binding :function name sxcl--absent)
  (when (get name 'sxcl-compiler-macro)
    (sxcl--record-binding :compiler-macro name nil)
    (put name 'sxcl-compiler-macro nil)
    (put name 'sxcl-compiler-macro-doc nil))
  (sxcl--withdraw-command name)
  (put name 'sxcl-macro nil)
  (put name 'sxcl-function-doc nil)
  (fmakunbound name)
  (when (assq name sxcl--traces) (sxcl--refresh-traces)))

(defun sxcl--define-macro (name function params &optional doc existing)
  (sxcl--record-binding :macro name function)
  (put name 'sxcl-function-doc doc)
  (unless existing (sxcl--remember-definition function params))
  (sxcl--withdraw-command name)
  (put name 'sxcl-macro function)
  (when (assq name sxcl--traces) (sxcl--refresh-traces))
  name)

(defun sxcl--defvar (form scope)
  (let ((name (sxcl--check-special (cadr form))))
    (when (or (> (length form) 4) (and (eq (car form) 'defparameter) (not (cddr form))))
      (error "Invalid variable definition: %S" form))
    (let ((quoted (list 'quote name)))
      (list 'progn (list 'put (list 'sxcl--check-special quoted) ''sxcl-special t)
            (when (nth 3 form)
              (list 'put quoted ''variable-documentation (nth 3 form)))
            (when (cddr form)
              (list 'if (and (eq (car form) 'defvar) (list 'boundp quoted))
                    nil (list 'set quoted (sxcl--emit (nth 2 form) nil scope))))
            quoted))))

;; A SETF name has its own function cell. The accessor symbol anchors it
;; across reloads without occupying an extra name in the editor obarray.
(defun sxcl--function-name (name)
  (if (symbolp name) name
    (unless (and (eq (car-safe name) 'setf) (consp (cdr name))
                 (symbolp (cadr name)) (null (cddr name)))
      (sxcl--cl-error (car (sxcl--exported sxcl--cl "type-error"))
                      :datum name
                      :expected-type
                      `(or symbol (cons (,(car (sxcl--exported sxcl--cl "eql")) setf)
                                       (cons symbol null)))))
    (let ((op (cadr name)))
      (or (get op 'sxcl-setter)
          (let ((setter (make-symbol (format "(setf %s)" op))))
            (put setter 'sxcl-accessor op)
            (put op 'sxcl-setter setter))))))

;; Interpreted editor functions have list representation. Recognize the
;; actual functions crossing the boundary, never arbitrary lambda data.
(defvar sxcl--host-functions (make-hash-table :test 'eq :weakness 'key))

(defun sxcl--cl-fdefinition (name)
  "Return the current global callable, including package and SETF bindings."
  (let* ((op (sxcl--function-name name))
         (fn (or (get op 'sxcl-macro)
                 (and (fboundp op) (indirect-function (or (get op 'sxcl-adapter) op)))
                 (let ((special (car (sxcl--exported sxcl--cl "special-operator-p"))))
                   (and (fboundp special) (funcall special op)
                        (list 'special-operator op))))))
    (unless fn (signal 'void-function (list op)))
    (when (and (consp fn) (functionp fn)) (puthash fn t sxcl--host-functions))
    fn))

(defun sxcl--cl-functionp (object)
  "A symbol designates a function but is not itself a CL function."
  (and (not (symbolp object))
       (if (consp object) (gethash object sxcl--host-functions)
         (and (functionp object) t))))

(defvar sxcl--expansion-scope nil)

(defun sxcl--local-body (form scope)
  "Return (SCOPE . BODY) for a local compilation environment.
Top-level and ordinary evaluation must see the same symbol macros."
  (let ((body (cdr form)) seen)
    (cond
     ((eq (car form) 'macrolet)
      (setq scope (sxcl--macrolet-scope (pop body) scope)))
     ((eq (car form) 'symbol-macrolet)
      (dolist (spec (pop body))
        (unless (and (consp spec) (= (length spec) 2))
          (error "Invalid symbol macro: %S" spec))
        (let ((name (sxcl--variable (car spec))))
          (when (or (memq name seen) (get name 'sxcl-special) (get name 'sxcl-constant))
            (sxcl--program-error "Invalid symbol macro binding: %S" name))
          (push name seen)
          (push (cons name (cons sxcl--symbol-expansion (cadr spec))) scope)))))
    (while (eq (car-safe (car body)) 'declare)
      (dolist (decl (cdr (pop body)))
        (cond ((eq (car-safe decl) 'special)
               (dolist (name (cdr decl))
                 (when (memq name seen) (sxcl--program-error "Special symbol macro: %S" name))
                 (push (list (sxcl--variable name)) scope)))
              ((memq (car-safe decl) '(inline notinline ftype))
               (setq scope (sxcl--function-declarations decl scope)))
              ((sxcl--declaration-hint-p decl))
              (t (error "Unsupported declaration: %S" decl)))))
    (cons scope body)))

(defun sxcl--eval-when-mode (form mode)
  "Choose the body mode, or nil to discard. See CLHS 3.2.3.1, figure 3-7."
  (unless (and (cdr form) (listp (cadr form))) (error "Expected EVAL-WHEN situations"))
  (let (compilep loadp execute)
    (dolist (situation (cadr form))
      (cond ((or (eq situation :compile-toplevel)
                 (eq situation (car (sxcl--exported sxcl--cl "compile")))) (setq compilep t))
            ((or (eq situation :load-toplevel)
                 (eq situation (car (sxcl--exported sxcl--cl "load")))) (setq loadp t))
            ((or (eq situation :execute)
                 (eq situation (car (sxcl--exported sxcl--cl "eval")))) (setq execute t))
            (t (error "Invalid EVAL-WHEN situation: %S" situation))))
    (if (memq mode '(:file :both))
        (let ((now (or compilep (and execute (eq mode :both)))))
          (cond (loadp (if now :both :file))
                (now :eval)))
      (and execute mode))))

;; First-class CL operations use the same return slot as compiled calls.
;; In particular, handing #'values to a higher-order function must not
;; accidentally hand it the editor's alias for LIST.
(defalias 'sxcl--cl-values
  (sxcl--make-closure
   (lambda (env slot &rest args) (apply 'sxcl--values slot args)) [] '(0)))
(defalias 'sxcl--cl-values-list
  (sxcl--make-closure
   (lambda (env slot items) (apply 'sxcl--values slot (sxcl--proper-list items))) [] 1))
(defalias 'sxcl--cl-funcall
  (sxcl--make-closure
   (lambda (env slot fn &rest args) (apply 'sxcl--invoke slot fn args)) [] '(1)))
(defalias 'sxcl--cl-apply
  (sxcl--make-closure
   (lambda (env slot fn items &rest args)
     (apply 'apply 'sxcl--invoke slot fn items args)) [] '(2)))

(defun sxcl--call (form slot scope)
  (let* ((op (car form))
         (local (cdr (assoc (cons 'function op) scope)))
         (args (sxcl--args (cdr form) scope)))
    (cond ((or local (eq (car-safe op) 'lambda))
           (push (sxcl--emit (or local op) nil scope) args)
           (setq op 'sxcl--cl-funcall))
          ((not (symbolp op)) (error "Invalid function name: %S" op))
          (t
           (when (and sxcl--compilation-unit sxcl--compiling)
             (when (and (eq op 'sxcl--ensure-generic) (eq (car-safe (cadr form)) 'quote))
               (sxcl--note-definition (cadr (cadr form))))
             (sxcl--note-reference op scope))
           (setq op (or (get op 'sxcl-adapter) op))))
    ;; Inline the slot protocol only after lexical and package lookup.
    (cond ((eq op 'sxcl--cl-values) (cons 'sxcl--values (cons slot args)))
          ((eq op 'sxcl--cl-values-list)
           (unless (= (length args) 1) (sxcl--program-error "Expected one list of values"))
           (list 'apply ''sxcl--values slot (list 'sxcl--proper-list (car args))))
          ((eq op 'sxcl--cl-funcall)
           (unless args (sxcl--program-error "FUNCALL needs a function"))
           (if slot (cons 'sxcl--invoke (cons slot args)) (cons 'funcall args)))
          ((eq op 'sxcl--cl-apply)
           (unless (cdr args) (sxcl--program-error "Expected a function and a final list"))
           (if slot (append (list 'apply ''sxcl--invoke slot) args) (cons 'apply args)))
          ((null slot) (cons op args))
          (t (append (list 'sxcl--invoke slot (list 'quote op)) args)))))

(defun sxcl--emit (form slot scope)
  ;; Stop only at original source lists. Lowered LETs, SETF temporaries
  ;; and other code introduced by expansion are not user stepping sites.
  (let ((site (and sxcl--debug-body sxcl--debug-sites (consp form)
                   (gethash form sxcl--debug-sites)))
        (code (sxcl--emit-form form slot scope)))
    (if site
        (list 'let* (list (list 'sxcl--debug-stack (list 'sxcl--at-site (list 'quote site)))
                          '(sxcl--active-sites (cons (car sxcl--debug-stack) sxcl--active-sites)))
              ;; An explicit BREAK will already stop here.
              (unless (and (symbolp (car form))
                           (eq (get (car form) 'sxcl-adapter) 'sxcl-break)
                           (not (assoc (cons 'function (car form)) scope)))
                '(sxcl--step-if-requested))
              code)
      code)))

;; Quoted APPLY in SXCL names the CL adapter. Generated code needs the
;; editor primitive to pass the slot through to SXCL--INVOKE.
(defconst sxcl--elisp-apply 'apply)

(defun sxcl--expand-backquote (form)
  ;; Backquote comes from the editor reader and uses its macro expander.
  (let ((bq-backquote-marker 'backquote)) (macroexpand form)))

(load (expand-file-name "emit.sxcl" sxcl-directory) nil t t)

(defun sxcl--embedded (form scope)
  ;; Share locations with the enclosing Elisp. Finishing here would
  ;; decide on cells before a later SETQ in the caller has been seen.
  (let ((*package* sxcl--user)
        (lexical--symbol-macros lexical--symbol-macros)
        bridged)
    ;; COUNT can be a private CL operator and an enclosing Elisp variable.
    ;; Introduce a second spelling for the same lexical location. Keep
    ;; every lambda boundary in place so captures still cross it normally.
    (dolist (entry scope)
      (push entry bridged)
      (let* ((name (car entry))
             (other (and name (symbolp name)
                         (eq name (intern-soft (symbol-name name)))
                         (car (sxcl--exported sxcl--cl (symbol-name name)))))
             (macro (and other (assq entry lexical--symbol-macros))))
        (when (and other (not (eq name other)) (or (cdr entry) macro))
          (let ((alias (cons other (cdr entry))))
            (push alias bridged)
            (when macro (push (cons alias (cdr macro)) lexical--symbol-macros))))))
    (setq scope (nreverse bridged))
    (let ((sxcl--load-forms nil))
      (sxcl--prepend-load-forms
       (if (eq (car form) 'sxcl)
           (sxcl--body (sxcl--resolve-form (cdr form)) nil scope)
         (sxcl--embedded-defun (sxcl--resolve-form (cons 'defun (cdr form))) scope))))))

(defun sxcl--embedded-defun (form scope)
  ;; The file compiler sees a closure constructor, not an Elisp DEFUN.
  ;; Declare exactly the symbol that the expansion will define.
  (let* ((name (cadr form))
         (code (sxcl--emit form nil scope)))
    (if (and (cl-compiling-file) (symbolp name))
        (list 'progn (list 'globally-declare-fboundp (list 'quote name)) code)
      code)))

(defmacro sxcl (&rest forms)
  "Run FORMS as CL-USER code with lexical bindings and CL-style values.
Use elisp:NAME for a function with a different SXEmacs calling convention."
  (lexical--finish (sxcl--embedded (cons 'sxcl forms) nil)))

(defmacro sxcl-defun (name args &rest body)
  "Define a lexical function callable from Elisp and sxcl."
  (lexical--finish (sxcl--embedded (cons 'sxcl-defun (cons name (cons args body))) nil)))

(lexical-register-emitter 'sxcl 'sxcl--embedded)
(lexical-register-emitter 'sxcl-defun 'sxcl--embedded)

(load (expand-file-name "sxcl-source.el" sxcl-directory) nil t)
(load (expand-file-name "sxcl-files.el" sxcl-directory) nil t)
(load (expand-file-name "sxcl-build.el" sxcl-directory) nil t)
(load (expand-file-name "sxcl-compile.el" sxcl-directory) nil t)
(sxcl-defun sxcl--apply-expander (expander form env)
  ;; Preserve all five results when called by GET-SETF-EXPANSION.
  (let ((sxcl--expansion-scope env))
    (declare (special sxcl--expansion-scope))
    (funcall expander form env)))

(sxcl-defun sxcl--symbol-expander (expansion)
  (lambda (form environment)
    (declare (ignore form environment))
    expansion))

(defvar sxcl--function-docs (make-hash-table :test 'eq :weakness 'key))

(sxcl-defun sxcl--cl-macro-function (name &optional env)
  (let ((expander (sxcl--macro-function name env)))
    (if expander
      (let ((fn (lambda (form scope) (sxcl--apply-expander expander form scope))))
        (if (eq expander (elisp:get name 'sxcl-macro))
          (elisp:puthash fn (elisp:get name 'sxcl-function-doc) sxcl--function-docs))
        fn))))

(sxcl-defun sxcl--cl-macroexpand-1 (form &optional env)
  (let ((result (sxcl--expand form env :once)))
    (values (car result) (cdr result))))

(sxcl-defun sxcl--cl-macroexpand (form &optional env)
  (let ((result (sxcl--expand form env :all)))
    (values (car result) (cdr result))))

(sxcl-defun sxcl-find-symbol (name &optional (package *package*))
  (let ((entry (sxcl--symbol-entry name package nil)))
    (values (car entry) (cdr entry))))

(sxcl-defun sxcl-intern (name &optional (package *package*))
  (let ((entry (sxcl--symbol-entry name package t)))
    (values (car entry) (cdr entry))))

(defvar sxcl--structural-tables (make-hash-table :test 'eq :weakness 'key))

(defun sxcl--cl-make-hash-table (&rest options)
  ;; The host accepts multiplicative growth only. Convert an additive
  ;; hint at the requested initial capacity, limiting the growth factor.
  (let ((growth (plist-get options :rehash-size))
        (threshold (plist-get options :rehash-threshold)))
    (when (and (integerp growth) (> growth 0))
      (setq options (plist-put (copy-sequence options) :rehash-size
                              (+ 1.0 (min 1.0 (/ (float growth)
                                                 (max 1 (or (plist-get options :size) 16))))))))
    (when (and (numberp threshold) (<= 0 threshold) (<= threshold 1))
      (setq options (plist-put (copy-sequence options) :rehash-threshold
                              (max 0.01 (min 0.99 (float threshold)))))))
  ;; Keep native tables so MAPHASH visits the original keys and values.
  (let ((test (plist-get options :test))
        (pred (car (sxcl--exported sxcl--cl "equalp"))))
    (cond ((eq test (symbol-function 'eq))
           (apply 'make-hash-table (plist-put (copy-sequence options) :test 'eq)))
          ((or (null test) (eq test (car (sxcl--exported sxcl--cl "eql")))
               (eq test 'sxcl-eql) (eq test (symbol-function 'sxcl-eql)))
           (apply 'make-hash-table (plist-put (copy-sequence options) :test 'sxcl-eql)))
          ((or (eq test pred) (and test (fboundp pred) (eq test (indirect-function pred))))
           (let ((table (apply 'make-hash-table (plist-put (copy-sequence options) :test 'eq))))
             (puthash table pred sxcl--structural-tables)
             table))
          ((or (eq test (car (sxcl--exported sxcl--cl "equal")))
               (eq test 'sxcl--cl-equal)
               (eq test (symbol-function 'sxcl--cl-equal)))
           (apply 'make-hash-table (plist-put (copy-sequence options) :test 'equal)))
          (t (apply 'make-hash-table options)))))

(defun sxcl--cl-hash-table-test (table)
  (or (gethash table sxcl--structural-tables)
      (let ((test (hash-table-test table)))
        (cond ((eq test 'equal) (car (sxcl--exported sxcl--cl "equal")))
              ((eq test 'sxcl-eql) (car (sxcl--exported sxcl--cl "eql")))
              (t test)))))

(defun sxcl--indirect-key-p (key)
  (catch 'indirect
    (while (consp key)
      (when (sxcl--indirect-key-p (car key)) (throw 'indirect t))
      (setq key (cdr key)))
    (or (sxcl--array-header key)
        (sxcl--pathname-class-p (sxcl--instance-class key)))))

(defun sxcl--hash-key (key table)
  ;; Native EQUAL sees the descriptor of a displaced string or bit
  ;; vector. Once a table sees one, resolve equivalent views by content
  ;; as for EQUALP. Keep ordinary EQUAL lookups on the native path.
  (let ((predicate (gethash table sxcl--structural-tables)))
    (when (and (not predicate) (eq (hash-table-test table) 'equal)
               (sxcl--indirect-key-p key))
      (setq predicate (car (sxcl--exported sxcl--cl "equal")))
      (puthash table predicate sxcl--structural-tables))
    (if (not predicate) key
      (catch 'sxcl--found
        (maphash (lambda (other value)
                   (when (or (eq other key) (funcall predicate other key))
                     (throw 'sxcl--found other))) table)
        key))))

(defun sxcl--cl-remhash (key table)
  (let ((actual (sxcl--hash-key key table)) (absent (list nil)))
    (unless (eq absent (gethash actual table absent))
      (remhash actual table)
      t)))

(sxcl-defun sxcl-gethash (key table &optional default)
  (let* ((absent (list nil)) (value (elisp:gethash (sxcl--hash-key key table) table absent)))
    (if (eq value absent) (values default nil) (values value t))))

(defun sxcl--advance-column (column text)
  ;; Match only controls so ordinary writes take constant Lisp work.
  (save-match-data
    (let ((start 0) pos)
      (while (setq pos (string-match "[\n\t\r\f]" text start))
        (setq column (if (= (aref text pos) ?\t)
                         (* 8 (1+ (/ (+ column (- pos start)) 8)))
                       0)
              start (1+ pos)))
      (+ column (- (length text) start)))))

(defconst sxcl-library
  '("core" "sequences" "places" "lambda" "expand" "emit" "control" "lists" "arithmetic" "recovery" "classes"
    "methods" "class-syntax" "types" "subtype" "arrays" "conversions" "conditions" "bits" "packages" "declarations" "numbers" "strings" "structures" "streams" "pathnames" "files" "readtable" "digits" "printer" "pprint" "format" "restarts" "systems" "uiop" "asdf" "json" "editor" "session" "workspace" "projects" "headings" "inspector" "debugger"))

(defun sxcl--library-file (name compiled)
  (if compiled
      (expand-file-name (concat name ".sxclc")
                        (or (getenv "SXCL_BUILD_ROOT")
                            (expand-file-name ".build" sxcl-directory)))
    (expand-file-name (concat name ".sxcl") sxcl-directory)))

(defun sxcl-harbor-generation ()
  (expand-file-name "library.inputs" (file-name-directory (sxcl--library-file "emit" t))))

(defun sxcl-compile-library ()
  "Compile the editor's SXCL library for the next run with --compiled."
  (interactive)
  (dolist (module sxcl-library)
    (sxcl-compile-file (sxcl--library-file module nil) (sxcl--library-file module t)))
  ;; Record the precise compiler inputs once. Starting the editor does
  ;; not need to read all the compiler sources to validate a UI cache.
  (sxcl--file-output (sxcl-harbor-generation) (sxcl--compiler-key) :supersede)
  (message "Compiled %d SXCL modules" (length sxcl-library))
  ;; A fresh build process can install the UI classes as it compiles.
  ;; Never replace the active editor's pane during an interactive build.
  (when (and noninteractive (not (boundp 'sxcl-harbor-pane)))
    (load (expand-file-name "harbor/library.el" sxcl-directory) nil t)
    (sxcl-harbor-build)))

(defun sxcl--library-current-p ()
  "Use a single generation of all modules, including macro dependencies."
  (let (oldest missing)
    (dolist (module sxcl-library)
      (let ((file (sxcl--library-file module t)))
        (cond ((not (file-readable-p file)) (setq missing t))
              ((or (null oldest) (file-newer-than-file-p oldest file))
               (setq oldest file)))))
    (unless missing
      (let ((inputs (append (mapcar (lambda (name) (sxcl--library-file name nil))
                                    sxcl-library)
                            (directory-files sxcl-directory t "^sxcl.*\\.el\\'")
                            (list (expand-file-name "../lisp/lexical.el" sxcl-directory)
                                  (expand-file-name "tty/src/sxemacs"
                                                    (getenv "SXCL_BUILD_ROOT"))))))
        (while (and inputs (not (file-newer-than-file-p (car inputs) oldest)))
          (setq inputs (cdr inputs)))
        (null inputs)))))

(defvar sxcl-compiled-library
  (let ((mode (getenv "SXCL_COMPILED_LIBRARY")))
    (or (equal mode "1") (and (equal mode "auto") (sxcl--library-current-p)))))
(dolist (module sxcl-library)
  (let ((path (sxcl--library-file module sxcl-compiled-library)))
    (when (and sxcl-compiled-library (not (file-readable-p path)))
      (error "Missing %s. Run cl-port/run -batch -f sxcl-compile-library" path))
    ;; A source boot compiles the emitter in memory. Interpreting every
    ;; arm of its COND on each recursive call exhausts the editor stack
    ;; during self-compilation. No bytecode file is needed for this step.
    (sxcl-load-file path (equal module "emit"))))
;; LOAD binds *READTABLE* dynamically. Install the initial table in the
;; caller once the library has defined its class and constructor.
(unless *readtable* (setq *readtable* (sxcl (copy-readtable nil))))
(defvar sxcl-restored-p nil
  "Non-nil when startup restored an already populated Common Lisp heap.")
(defvar glyphless-char-display (make-char-table 'generic nil))

(defun sxcl--startup-extensions ()
  (dolist (face '(header-line-highlight fixed-pitch))
    (unless (find-face face) (make-face face)))
  ;; REQUIRE must also work from init and --batch, before the first
  ;; interactive package command. Preserve the editor's own libraries.
  (let ((gnu (expand-file-name "gnu-editor" (file-name-directory (sxcl-harbor-generation)))))
    (when (file-directory-p gnu) (add-to-list 'load-path gnu t)))
  (autoload 'defadvice "advice" nil nil 'macro)
  (autoload 'define-inline "inline" nil nil 'macro)
  (autoload 'rx "rx" nil nil 'macro)
  (autoload 'rx-define "rx" nil nil 'macro)
  (autoload 'tool-bar-local-item "tool-bar")
  (autoload 'tool-bar-local-item-from-menu "tool-bar")
  (autoload 'header-line-indent-mode "display-line-numbers" nil t)
  (autoload 'tabulated-list-mode "tabulated-list" nil t)
  (autoload 'define-button-type "button")
  (autoload 'thing-at-point "thingatpt")
  (autoload 'bounds-of-thing-at-point "thingatpt")
  (autoload 'cl-prin1 (expand-file-name "sxcl-elisp-print" sxcl-directory))
  (autoload 'cl-prin1-to-string (expand-file-name "sxcl-elisp-print" sxcl-directory))
  (autoload 'cl-print-to-string-with-limit (expand-file-name "sxcl-elisp-print" sxcl-directory))
  (autoload 'ert "ert" nil t)
  (autoload 'ert-run-tests-interactively "ert" nil t)
  (load (expand-file-name "elisp-version.el" sxcl-directory) nil t)
  (load (expand-file-name "sxcl-dired.el" sxcl-directory) nil t)
  (when (getenv "SXCL_COMPLETION_DIR")
    (load (expand-file-name "sxcl-extensions.el" sxcl-directory) nil t)
    (when (sxcl--extension-override "SXCL_COMPLETION_DIR")
      (sxcl-enable-completion))))

(defun sxcl--resume ()
  ;; Process-specific setup must happen after the editor has recreated
  ;; its environment, command line, load paths and autoloads.
  (sxcl--configure-gc)
  (setq sxcl-restored-p t)
  (sxcl--startup-extensions))

(unless (bound-and-true-p sxcl--saving-image) (sxcl--startup-extensions))
(provide 'sxcl)
