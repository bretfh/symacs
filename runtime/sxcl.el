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
(defconst sxcl-library
  '("core" "sequences" "places" "lambda" "expand" "emit" "control" "lists" "arithmetic" "recovery" "classes"
    "methods" "class-syntax" "types" "subtype" "arrays" "conversions" "conditions" "bits" "packages" "declarations" "numbers" "strings" "structures" "streams" "pathnames" "files" "subprocess" "readtable" "digits" "printer" "pprint" "format" "restarts" "json" "session" "workspace" "compilation" "inspector" "debugger" "mop"))

(defun sxcl--library-file (name compiled)
  (if compiled
      (expand-file-name (concat name ".sxclc")
                        (or (getenv "SXCL_BUILD_ROOT")
                            (expand-file-name ".build" sxcl-directory)))
    (expand-file-name (concat name ".lisp") sxcl-directory)))

(defun sxcl-library-generation ()
  (expand-file-name "library.inputs" (file-name-directory (sxcl--library-file "emit" t))))

(defun sxcl--package-bytecode ()
  (expand-file-name "sxcl-packages.elc" (file-name-directory (sxcl-library-generation))))

(defun sxcl--primitive-bytecode ()
  (expand-file-name "sxcl-primitives.elc" (file-name-directory (sxcl-library-generation))))

(defun sxcl--library-current-p ()
  "Use a single generation of all modules, including macro dependencies."
  (let* ((oldest (sxcl--package-bytecode)) (missing (not (file-readable-p oldest))))
    (dolist (module (cons nil sxcl-library))
      (let ((file (if module (sxcl--library-file module t) (sxcl--primitive-bytecode))))
        (cond ((not (file-readable-p file)) (setq missing t))
              ((file-newer-than-file-p oldest file)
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
;; The CL bootstrap inlines these Elisp accessors. Define them with the
;; same argument checks in source and compiled starts.
;; Keep the token small enough to print in the editor. The registry maps
;; package names to tokens and tokens to their symbol tables.
(defstruct sxcl--namespace
  names table imports exports uses definition shadows local-names documentation)

(load (if sxcl-compiled-library (sxcl--package-bytecode)
        (expand-file-name "sxcl-packages.el" sxcl-directory)) nil t t)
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

(load (if sxcl-compiled-library (sxcl--primitive-bytecode)
        (expand-file-name "sxcl-primitives.el" sxcl-directory)) nil t t)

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

(defun sxcl--check-definition (name)
  ;; Check the resolved symbol at installation, including when loading
  ;; bytecode. A shadowing symbol has its own home even with the same
  ;; spelling. A SETF function belongs to the home of its accessor.
  (unless sxcl--loading-library
    (let* ((symbol (or (get name 'sxcl-accessor) name))
           (home (sxcl-symbol-package symbol)))
      (when (or (eq home sxcl--cl) (eq home sxcl--editor))
        (sxcl--package-failure home "Cannot redefine %s in %s"
                               (symbol-name symbol) (sxcl-package-name home)))))
  name)

(defun sxcl--define-constant (name value doc)
  (sxcl--check-definition name)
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

(defun sxcl--find-compiler-macro (name scope)
  (let ((fn (get name 'sxcl-compiler-macro)))
    (when (and fn (not (assoc (cons 'function name) scope)))
      (sxcl--observe-expander name fn :compiler-macro))))

(defun sxcl--compiler-macro (name scope)
  ;; NOTINLINE inhibits automatic expansion. It leaves the definition
  ;; visible to an explicit COMPILER-MACRO-FUNCTION query.
  (when (and (get name 'sxcl-compiler-macro)
             (not (eq (or (cdr (assoc (cons 'sxcl-inline name) scope))
                          (get name 'sxcl-inline-policy)) 'notinline)))
    (sxcl--find-compiler-macro name scope)))

(defvar sxcl--compiling nil)
(defvar sxcl--evaluating nil)

(defun sxcl--expand-expression (form scope)
  ;; EVAL lowers the whole expression before executing its first branch.
  ;; An invalid nested macro call must signal at its execution site, with
  ;; the branch's handlers active. Explicit MACROEXPAND, definitions and
  ;; file compilation still report failures directly to their caller.
  (if (and sxcl--evaluating (consp form))
      (condition-case err (sxcl--expand form scope)
        (error (list 'sxcl--program-error "During macroexpansion of %S: %s"
                     (list 'quote (car form)) (error-message-string err))))
    (sxcl--expand form scope)))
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
       (let ((kind (car spec)))
         (or (symbolp kind) (eq (type-of kind) 'sxcl-class)
             ;; In an abbreviated TYPE declaration the type specifier
             ;; can itself be a list, including the result of TYPE-OF.
             (and (consp kind) (proper-list-p kind) (symbolp (car kind)))))))

(defun sxcl--bind (bindings body slot scope sequential
                            &optional emitted-inits block-name formals)
  (let ((outer scope) specials policies numeric seen emitted)
    ;; Collect SPECIAL declarations before deciding which bindings are lexical.
    (while (eq (car-safe (car body)) 'declare)
      (dolist (spec (cdar body))
        (cond ((eq (car-safe spec) 'special)
               (setq specials (append (cdr spec) specials)))
              ((memq (car-safe spec) '(inline notinline ftype))
               (push spec policies))
              ((sxcl--declaration-hint-p spec)
               (when sxcl--compiling
                 (setq numeric (append (sxcl--numeric-declaration spec) numeric))))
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
        ;; Attach hints only to this binding's private compiler symbol.
        ;; LET initializers see the outer scope, LET* the previous facts.
        (when (and sxcl--compiling var)
          (let ((type (or (cdr (assq name numeric)) (sxcl--numeric-type init))))
            (when type (put var 'byte-ir-type type))))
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
                      (not (and (eq (car flags) 'captured) (cdr flags))))
                 (when (and sxcl--frame-locals (eq (car flags) 'local) (cdr flags)
                            (memq (get var 'byte-ir-type) '(integer single double float)))
                   (push var (car sxcl--frame-locals))))
                ((and (eq emitted-inits 'flet) (not (car flags))))
                ;; A discarded LET* binding still has to run its initializer
                ;; at this exact point (e.g. an arity check in a pattern).
                ((and sequential (not (car flags)))
                 (when lowered (setq code (list 'let* lowered code) lowered nil))
                 (setq code (list 'progn init code)))
                (t
                 (when (and sxcl--frame-locals (eq (car flags) 'local)
                            (let ((kind (get var 'byte-ir-type)))
                              (or (eq kind 'integer)
                                  (and (memq kind '(single double float))
                                       (or (cdr flags) (assq (car-safe init) sxcl--float-operations))))))
                   (push var (cdr sxcl--frame-locals)))
                 (push (list var (list lexical--access (list flags) init)) lowered)))))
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
  (let* ((sxcl--evaluating nil)
         (source (and sxcl--retain-lambda-source (not context)
                      (sxcl--lambda-source params body name)))
         (doc (and (cdr body) (stringp (car body)) (pop body)))
         (spec (and (eq (car-safe (car body)) 'interactive) (pop body)))
         (env (make-symbol "sxcl-env"))
         (slot (make-symbol "sxcl-slot"))
         (boundary (list nil env))
         (parsed (sxcl--parameters params))
         (args (car parsed))
         (sxcl--debug-body sxcl--debug-build)
         (sxcl--frame-locals (and sxcl--compiling (not sxcl--debug-body)
                                  (cons nil nil)))
         (sxcl--compilation-caller (or global sxcl--compilation-caller))
         (code (sxcl--bind (append (cadr parsed) context) body slot (cons boundary scope) t nil name args)))
    (when sxcl--frame-locals
      (let ((direct (and args (not context) (not (cddr boundary))
                         (not (memq '&rest args)) (< (length args) 254)
                         (cons env (cons slot args)))))
        (when (or direct (car sxcl--frame-locals) (cdr sxcl--frame-locals))
          (setq code (sxcl--lower-frame code direct)))))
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
  (sxcl--check-definition name)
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
  (sxcl--check-definition name)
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
                    (let ((sxcl--compiling nil) (sxcl--frame-locals nil))
                      (eval (lexical--finish (sxcl--macro-lambda def (nreverse env))))))
              scope)))
    scope))

(defun sxcl--define-function (name function params &optional doc generic existing)
  (sxcl--check-definition name)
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
  (sxcl--check-definition name)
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
  (sxcl--check-definition name)
  (sxcl--record-binding :macro name function)
  (put name 'sxcl-function-doc doc)
  (unless existing (sxcl--remember-definition function params))
  (sxcl--withdraw-command name)
  (put name 'sxcl-macro function)
  (when (assq name sxcl--traces) (sxcl--refresh-traces))
  name)

(defun sxcl--defvar (form scope)
  (let ((name (sxcl--variable (cadr form))))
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
      (let ((pair (car (sxcl--exported sxcl--cl "cons")))
            (same (car (sxcl--exported sxcl--cl "eql")))
            (empty (car (sxcl--exported sxcl--cl "null"))))
        (sxcl--cl-error (car (sxcl--exported sxcl--cl "type-error"))
                        :datum name
                        :expected-type
                        `(or symbol (,pair (,same setf) (,pair symbol ,empty))))))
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
    ;; The fixed-arity VM operations return exactly one value, including
    ;; when they fall back to the full CL implementation.
    (cond ((and sxcl--compiling (not sxcl--debug-body)
                (sxcl--primitive-call (car form) op args scope)))
          ((eq op 'sxcl--cl-values) (cons 'sxcl--values (cons slot args)))
          ((eq op 'sxcl--cl-values-list)
           (unless (= (length args) 1) (sxcl--program-error "Expected one list of values"))
           (list 'apply ''sxcl--values slot (list 'sxcl--proper-list (car args))))
          ((eq op 'sxcl--cl-funcall)
           (unless args (sxcl--program-error "FUNCALL needs a function"))
           (if slot (cons 'sxcl--invoke (cons slot args)) (cons 'funcall args)))
          ((eq op 'sxcl--cl-apply)
           (unless (cdr args) (sxcl--program-error "Expected a function and a final list"))
           (if slot (append (list 'apply ''sxcl--invoke slot) args) (cons 'apply args)))
          ;; A CL call to ELISP:SECOND must follow the live Elisp cell.
          ;; The host's compiler macro would turn it into CAR/CDR even
          ;; after a package has installed a different implementation.
          ((and (null slot) (not (get op 'cl-compiler-macro))) (cons op args))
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
(defconst sxcl--elisp-append 'append)
(defconst sxcl--elisp-cons 'cons)
(defconst sxcl--elisp-le '<=)
;; The Elisp seeds and the self-hosted compiler must generate the same
;; package-qualified argument accessors.
(defconst sxcl--car-symbol (car (sxcl--exported sxcl--cl "car")))
(defconst sxcl--cdr-symbol (car (sxcl--exported sxcl--cl "cdr")))

(defun sxcl--expand-backquote (form)
  ;; A lone splice can return an arbitrary Common Lisp form. Leave
  ;; its expansion to the CL compiler, even if Elisp has a namesake.
  (let ((bq-backquote-marker 'backquote))
    (apply (cdr (symbol-function (car form))) (cdr form))))

(defun sxcl--embedded (form scope)
  ;; Share locations with the enclosing Elisp. Finishing here would
  ;; decide on cells before a later SETQ in the caller has been seen.
  (let* ((*package* sxcl--user)
         (body (sxcl--resolve-form (cdr form)))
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
                         (car (sxcl--lookup-symbol (symbol-name name) *package*))))
             (macro (and other (assq entry lexical--symbol-macros))))
        (when (and other (not (eq name other)) (or (cdr entry) macro))
          (let ((alias (cons other (cdr entry))))
            (push alias bridged)
            (when macro (push (cons alias (cdr macro)) lexical--symbol-macros))))))
    (setq scope (nreverse bridged))
    (let ((sxcl--load-forms nil))
      (sxcl--prepend-load-forms
       (if (eq (car form) 'sxcl)
           (sxcl--body body nil scope)
         (sxcl--embedded-defun (cons 'defun body) scope))))))

(defun sxcl--embedded-defun (form scope)
  ;; SXCL-DEFUN is the explicit two-language definition. Plain DEFUN
  ;; never installs an unqualified Elisp alias.
  (let* ((name (cadr form))
         (public (intern (symbol-name name)))
         (code (sxcl--emit form nil scope)))
    (unless (eq (get name 'sxcl-home) sxcl--user)
      (error "Expected a CL-USER function name: %S" name))
    (list 'progn
          (when (cl-compiling-file)
            (list 'globally-declare-fboundp (list 'quote (list public name))))
          code
          (list 'defalias (list 'quote public) (list 'quote name))
          (list 'quote public))))

(defmacro sxcl (&rest forms)
  "Run FORMS as CL-USER code with lexical bindings and CL-style values.
Use elisp:NAME to refer to an Elisp global."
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
(defvar sxcl--function-docs (make-hash-table :test 'eq :weakness 'key))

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
    (cond ((or (eq test (car (sxcl--exported sxcl--cl "eq")))
               (eq test (symbol-function 'eq)))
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
           (apply 'make-hash-table (plist-put (copy-sequence options) :test 'sxcl-equal)))
          (t (apply 'make-hash-table options)))))

(defun sxcl--cl-hash-table-test (table)
  (or (gethash table sxcl--structural-tables)
      (let ((test (hash-table-test table)))
        (cond ((eq test 'eq) (car (sxcl--exported sxcl--cl "eq")))
              ((memq test '(sxcl-equal equal)) (car (sxcl--exported sxcl--cl "equal")))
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
    (when (and (not predicate) (memq (hash-table-test table) '(sxcl-equal equal))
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

(defun sxcl-compile-library ()
  "Compile the editor's SXCL library for the next run with --compiled."
  (interactive)
  (let ((*package* sxcl--runtime) (sxcl--loading-library t)
        (sxcl--generation-outputs nil)
        (inputs (sxcl--compiler-key))
        committed)
    (unwind-protect
        (progn
          ;; Publish the compiled host helpers and the CL library together.
          (require 'bytecomp)
          (dolist (output (list (sxcl--package-bytecode) (sxcl--primitive-bytecode)))
            (let ((staged (sxcl--stage-output output))
                  (source (expand-file-name (file-name-sans-extension
                                            (file-name-nondirectory output))
                                           sxcl-directory)))
              (flet ((byte-compile-dest-file (file) staged))
                (unless (byte-compile-file (concat source ".el"))
                  (error "Cannot compile %s" source)))))
          (dolist (module sxcl-library)
            (sxcl-compile-file (sxcl--library-file module nil)
                               (sxcl--stage-output (sxcl--library-file module t))))
          (unless (equal inputs (sxcl--compiler-key))
            (error "Compiler sources changed during compilation"))
          (sxcl--file-output (sxcl--stage-output (sxcl-library-generation)) inputs :supersede)
          (sxcl--publish-outputs)
          (setq committed t))
      (sxcl--finish-outputs committed)))
  (message "Compiled %d SXCL modules" (length sxcl-library))
  ;; A fresh build process can install the UI classes as it compiles.
  ;; Never replace the active editor's pane during an interactive build.
  (when (and noninteractive (not (boundp 'sxcl-lge-pane)))
    (load (expand-file-name "lge/library.el" sxcl-directory) nil t)
    (sxcl-lge-build)))

(let ((sxcl--loading-library t) (*package* sxcl--runtime))
  ;; Only a source boot needs the three Elisp seeds. A compiled editor
  ;; must start even when the compiler sources contain incomplete edits.
  (unless sxcl-compiled-library
    (dolist (module '("lambda" "expand" "emit"))
      (load (sxcl--library-file module nil) nil t t)))
  (dolist (module sxcl-library)
    (let ((path (sxcl--library-file module sxcl-compiled-library)))
      (when (and sxcl-compiled-library (not (file-readable-p path)))
        (error "Missing %s. Run tools/run -batch -f sxcl-compile-library" path))
      ;; The emitter has to run as bytecode even during a source boot.
      (sxcl-load-file path (equal module "emit")))))
;; LOAD binds *READTABLE* dynamically. Install the initial table in the
;; caller once the library has defined its class and constructor.
(unless *readtable* (setq *readtable* (sxcl (copy-readtable nil))))
(defvar sxcl-restored-p nil
  "Non-nil when startup restored an already populated Common Lisp heap.")
(defvar glyphless-char-display (make-char-table 'generic nil))

(defun sxcl-manual ()
  "Open the Symacs editor guide in Info."
  (interactive)
  (info "sxcl"))

(defun sxcl--startup-extensions ()
  (define-key help-map "S" 'sxcl-manual)
  (dolist (face '(header-line-highlight fixed-pitch))
    (unless (find-face face) (make-face face)))
  ;; REQUIRE must also work from init and --batch, before the first
  ;; interactive package command. Preserve the editor's own libraries.
  (let ((gnu (expand-file-name "gnu-editor" (file-name-directory (sxcl-library-generation)))))
    (when (file-directory-p gnu) (add-to-list 'load-path gnu t)))
  (unless (featurep 'treesit)
    (load (expand-file-name "sxcl-treesit.el" sxcl-directory) nil t t))
  (unless (fboundp 'cl-defstruct) (autoload 'cl-defstruct "cl-lib" nil nil 'macro))
  (autoload 'find-image "image")
  (autoload 'display-time-mode "time" nil t)
  ;; The native timeout queue handles missed intervals. GNU time.el's
  ;; catch-up path indexes fields of GNU's private timer vector.
  (eval-after-load 'time '(defalias 'display-time-event-handler 'display-time-update))
  (autoload 'savehist-mode "savehist" nil t)
  (autoload 'save-place-mode "saveplace" nil t)
  (autoload 'electric-pair-mode "elec-pair" nil t)
  (autoload 'defadvice "advice" nil nil 'macro)
  (autoload 'define-inline "inline" nil nil 'macro)
  (autoload 'rx "rx" nil nil 'macro)
  (autoload 'rx-define "rx" nil nil 'macro)
  (autoload 'tool-bar-local-item "tool-bar")
  (autoload 'tool-bar-local-item-from-menu "tool-bar")
  (autoload 'display-line-numbers-mode "display-line-numbers" nil t)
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
