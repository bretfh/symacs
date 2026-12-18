;;; sxcl.el --- Lexical functions and multiple values on the SXEmacs heap
;; SPDX-License-Identifier: GPL-3.0-or-later

(defconst sxcl-directory (file-name-directory load-file-name))
(load (expand-file-name "sxcl-packages.el" sxcl-directory) nil t)
(load (expand-file-name "sxcl-lambda.el" sxcl-directory) nil t)
(load (expand-file-name "sxcl-debug.el" sxcl-directory) nil t)

;; A lexical location is (FLAGS . PLACE). FLAGS is a shared pair recording
;; its use (nil, local or captured) and assignment. PLACE is a private symbol
;; or a reference into a closure's vector. Special variables have no location.
;; Lambda boundaries have the shape (nil ENV-PARAM . CAPTURES).
(defun sxcl--lookup (name scope)
  (let ((entry (car scope)))
    (cond ((null entry) nil)
          ((eq name (car entry))
           (let ((flags (cadr entry)))
             (when (and flags (not (car flags))) (setcar flags 'local)))
           (cdr entry))
          ((car entry) (sxcl--lookup name (cdr scope)))
          (t
           ;; Pass a free binding through every intervening lambda.
           (let ((outer (sxcl--lookup name (cdr scope))))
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
(defconst sxcl--access (make-symbol "sxcl-access"))

(defun sxcl--finish (form)
  (cond
   ((or (atom form) (eq (car form) 'quote)) form)
   ((eq (car form) sxcl--access)
    (let* ((location (cadr form))
           (flags (car location))
           (boxed (and (eq (car flags) 'captured) (cdr flags)))
           (place (cdr location))
           (value (sxcl--finish (nth 2 form))))
      (cond ((null place) (if boxed (list 'cons value nil) value))
            ((cddr form) (list (if boxed 'setcar 'setq) place value))
            (boxed (list 'car place))
            (t place))))
   (t (mapcar 'sxcl--finish form))))

(defun sxcl--variable (name)
  (unless (and (symbolp name) (not (memq name '(nil t)))
               (not (string-match "^[&:]" (symbol-name name))))
    (error "Expected a variable name: %S" name))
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

(defun sxcl--bind (bindings body slot scope sequential
                            &optional emitted-inits block-name formals)
  (let ((outer scope) specials seen emitted)
    ;; Support local SPECIAL declarations on the bindings of this form.
    (while (eq (car-safe (car body)) 'declare)
      (dolist (spec (cdar body))
        (cond ((eq (car-safe spec) 'special)
               (setq specials (append (cdr spec) specials)))
              ((memq (car-safe spec) '(ignore ignorable)))
              (t (error "Unsupported declaration: %S" spec))))
      (setq body (cdr body)))
    (dolist (binding bindings)
      (when (symbolp binding) (setq binding (list binding)))
      (unless (memq (length binding) '(1 2))
        (error "Invalid binding: %S" binding))
      (let* ((name (sxcl--variable (car binding)))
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
    (dolist (name specials)
      (unless (memq name seen) (error "SPECIAL needs a local binding: %S" name)))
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
                (t (push (list var (list sxcl--access (list flags) init)) lowered)))))
      (if lowered (list (if sequential 'let* 'let) lowered code) code))))

(defun sxcl--lambda (params body scope &optional name global context)
  (let* ((doc (and (cdr body) (stringp (car body)) (pop body)))
         (spec (and (eq (car-safe (car body)) 'interactive) (pop body)))
         (env (make-symbol "sxcl-env"))
         (slot (make-symbol "sxcl-slot"))
         (boundary (list nil env))
         (parsed (sxcl--parameters params))
         (args (car parsed))
         (sxcl--debug-body sxcl--debug-build)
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
          (nth 2 parsed))))

(defconst sxcl--symbol-expansion (make-symbol "sxcl-symbol-expansion"))

(defun sxcl--symbol-macro (name scope)
  ;; ASSQ stops at the nearest variable binding, including a lexical
  ;; binding that shadows an outer symbol macro. NIL is a valid expansion.
  (let ((binding (cdr (assq name scope))))
    (when (eq (car-safe binding) sxcl--symbol-expansion) binding)))

(defun sxcl--setq (pairs scope)
  (let (steps)
    (while pairs
      (unless (cdr pairs) (error "Missing value in SETQ"))
      (let ((name (sxcl--variable (pop pairs))) (form (pop pairs)))
        (if (sxcl--symbol-macro name scope)
            (push (sxcl--emit (list 'setf name form) nil scope) steps)
          (let ((loc (sxcl--lookup name scope))
                (value (sxcl--emit form nil scope)))
            (when loc (setcdr (car loc) t))
            (push (if loc (list sxcl--access loc value) (list 'setq name value)) steps)))))
    (cons 'progn (nreverse steps))))

(defun sxcl--collect (form scope)
  ;; This producer runs synchronously while the surrounding cells are bound.
  (let ((slot (make-symbol "sxcl-slot")))
    (list 'sxcl--capture
          (list 'function (list 'lambda (list slot) (sxcl--emit form slot scope))))))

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
      (let* ((name (sxcl--variable (car def)))
             (var (make-symbol (symbol-name name))))
        (when (memq name seen) (error "Duplicate local function: %S" name))
        (push name seen)
        (push (cons (cons 'function name) var) scope)
        (if recursive
            (progn
              (push (list var nil) bindings)
              (push (list 'setq var (cons sxcl--named def)) init))
          (push (list var (sxcl--lambda (cadr def) (cddr def) outer name)) bindings))))
    (sxcl--bind (nreverse bindings) (append (nreverse init) body) slot scope nil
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

;; Macro expanders are SXCL closures. Keep them off the Elisp function
;; cell so loading, for example, SXCL's WHEN does not change Elisp.
(defun sxcl--macro-function (op scope)
  (when (symbolp op)
    (let ((entry (assoc (cons 'function op) scope)))
      (if entry
          (unless (symbolp (cdr entry)) (cdr entry))
        (get op 'sxcl-macro)))))

(defun sxcl--macro-lambda (form scope)
  ;; Every expander receives (form environment). Destructure the actual
  ;; argument spine, so &whole and dotted tails preserve source identity.
  (let ((remaining (sxcl--pattern-list (cadr form)))
        (call (make-symbol "sxcl-call")) (env (make-symbol "sxcl-env"))
        params context environment names)
    (when (eq (car remaining) '&whole)
      (pop remaining)
      (push (list (sxcl--variable (pop remaining)) call) context))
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
    (sxcl--lambda (list call env) (cddr form) scope (sxcl--variable (car form)) nil
                  (append (nreverse context)
                          (sxcl--destructure (nreverse params) (list 'cdr call)
                                             (list names))))))

(defun sxcl--macrolet-scope (defs scope)
  (let ((outer scope))
    (dolist (def defs)
      ;; A local macro can use outer macros, but its expander cannot close
      ;; over runtime variables of the program it is expanding.
      (let ((env nil))
        (dolist (entry outer)
          (when (and (eq (car-safe (car entry)) 'function)
                     (not (symbolp (cdr entry))))
            (push entry env)))
        (push (cons (cons 'function (car def))
                    (eval (sxcl--finish (sxcl--macro-lambda def (nreverse env)))))
              scope)))
    scope))

(defun sxcl--define-function (name function params)
  (sxcl--remember-definition function params)
  (put name 'sxcl-macro nil)
  (defalias name function)
  (sxcl--publish-command name function)
  name)

(defun sxcl--define-macro (name function params)
  (sxcl--remember-definition function params)
  (put name 'sxcl-macro function)
  name)

(defun sxcl--defvar (form scope)
  (let ((name (sxcl--variable (cadr form))))
    (when (or (> (length form) 4) (and (eq (car form) 'defparameter) (not (cddr form))))
      (error "Invalid variable definition: %S" form))
    (let ((quoted (list 'quote name)))
      (list 'progn (list 'put quoted ''sxcl-special t)
            (when (nth 3 form)
              (list 'put quoted ''variable-documentation (nth 3 form)))
            (when (cddr form)
              (list 'if (and (eq (car form) 'defvar) (list 'boundp quoted))
                    nil (list 'set quoted (sxcl--emit (nth 2 form) nil scope))))
            quoted))))

;; A SETF name has its own function cell. The accessor symbol anchors it
;; across reloads without occupying an extra name in the editor obarray.
(defun sxcl--function-name (name)
  (if (symbolp name) (sxcl--variable name)
    (unless (and (eq (car-safe name) 'setf) (= (length name) 2))
      (error "Invalid function name: %S" name))
    (let ((op (sxcl--variable (cadr name))))
      (or (get op 'sxcl-setter)
          (let ((setter (make-symbol (format "(setf %s)" op))))
            (put setter 'sxcl-accessor op)
            (put op 'sxcl-setter setter))))))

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
          (when (or (memq name seen) (get name 'sxcl-special))
            (error "Duplicate or special symbol macro: %S" name))
          (push name seen)
          (push (cons name (cons sxcl--symbol-expansion (cadr spec))) scope)))))
    (while (eq (car-safe (car body)) 'declare)
      (dolist (decl (cdr (pop body)))
        (cond ((eq (car-safe decl) 'special)
               (dolist (name (cdr decl))
                 (when (memq name seen) (error "Special symbol macro: %S" name))
                 (push (list (sxcl--variable name)) scope)))
              ((memq (car-safe decl) '(ignore ignorable)))
              (t (error "Unsupported declaration: %S" decl)))))
    (cons scope body)))

(defun sxcl--expand (form scope &optional report)
  "Expand outer macros. With :once or :all, return (FORM . EXPANDED-P)."
  (let ((depth 0) macro expansion)
    (while (and (or (zerop depth) (not (eq report :once)))
                (or (setq expansion (and form (symbolp form) (sxcl--symbol-macro form scope)))
                    (setq macro (and (consp form) (sxcl--macro-function (car form) scope)))))
      (when (> (setq depth (1+ depth)) 100) (error "Recursive macro: %S" form))
      (setq form (if expansion (cdr expansion) (sxcl--apply-expander macro form scope))))
    (if report (cons form (> depth 0)) form)))

(defun sxcl--eval-when-mode (form mode)
  "Choose the body mode, or nil to discard. See CLHS 3.2.3.1, figure 3-7."
  (unless (and (cdr form) (listp (cadr form))) (error "Expected EVAL-WHEN situations"))
  (let (compilep loadp execute)
    (dolist (situation (cadr form))
      (cond ((eq situation :compile-toplevel) (setq compilep t))
            ((eq situation :load-toplevel) (setq loadp t))
            ((eq situation :execute) (setq execute t))
            (t (error "Invalid EVAL-WHEN situation: %S" situation))))
    (if (memq mode '(:file :both))
        (let ((now (or compilep (and execute (eq mode :both)))))
          (cond (loadp (if now :both :file))
                (now :eval)))
      (and execute mode))))

(defun sxcl--divide (&rest args)
  (let ((common-lisp-slash t)) (apply '/ args)))

;; First-class CL operations use the same return slot as compiled calls.
;; In particular, handing #'values to a higher-order function must not
;; accidentally hand it the editor's alias for LIST.
(defalias 'sxcl--cl-values
  (sxcl--make-closure
   (lambda (env slot &rest args) (apply 'sxcl--values slot args)) [] '(0)))
(defalias 'sxcl--cl-values-list
  (sxcl--make-closure
   (lambda (env slot items) (apply 'sxcl--values slot items)) [] 1))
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
          (t (setq op (or (get op 'sxcl-adapter) op))))
    ;; Inline the slot protocol only after lexical and package lookup.
    (cond ((eq op 'sxcl--cl-values) (cons 'sxcl--values (cons slot args)))
          ((eq op 'sxcl--cl-values-list)
           (unless (= (length args) 1) (error "Expected one list of values"))
           (list 'apply ''sxcl--values slot (car args)))
          ((eq op 'sxcl--cl-funcall)
           (if slot (cons 'sxcl--invoke (cons slot args)) (cons 'funcall args)))
          ((eq op 'sxcl--cl-apply)
           (unless (cdr args) (error "Expected a function and a final list"))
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

(defun sxcl--emit-form (form slot scope)
  (setq form (sxcl--expand form scope))
  (cond
   ((symbolp form)
    (let ((loc (and form (sxcl--lookup form scope))))
      (if loc (list sxcl--access loc) form)))
   ((atom form) form)
   ((eq (car form) 'quote) form)
   ((memq (car form) '(backquote bq-list*))
    (sxcl--emit (macroexpand form) slot scope))
   ((eq (car form) 'defpackage)
    (unless (cdr form) (error "Missing package name"))
    (list 'sxcl--defpackage (list 'quote (cadr form)) (list 'quote (cddr form))))
   ((eq (car form) 'in-package)
    (unless (= (length form) 2) (error "Expected a package name"))
    (list 'setq '*package* (list 'sxcl--package (list 'quote (cadr form)))))
   ((eq (car form) 'defun)
    (unless (cddr form) (error "Incomplete function definition"))
    (let ((name (sxcl--function-name (cadr form))))
      (list 'sxcl--define-function (list 'quote name)
            (sxcl--lambda (nth 2 form) (nthcdr 3 form) scope
                          (if (consp (cadr form)) (cadr (cadr form)) name) name)
            (list 'quote (nth 2 form)))))
   ((eq (car form) 'defmacro)
    (unless (cddr form) (error "Incomplete macro definition"))
    (list 'sxcl--define-macro (list 'quote (cadr form))
          (sxcl--macro-lambda (cdr form) scope)
          (list 'quote (nth 2 form))))
   ((eq (car form) 'sxcl--expander-lambda)
    (sxcl--macro-lambda (cdr form) scope))
   ((memq (car form) '(macrolet symbol-macrolet locally))
    (let ((local (sxcl--local-body form scope)))
      (let ((code (sxcl--body (cdr local) slot (car local))))
        (if sxcl--debug-body (sxcl--debug-scope (car local) code) code))))
   ((eq (car form) 'eval-when)
    (when (sxcl--eval-when-mode form :eval)
      (sxcl--body (cddr form) slot scope)))
   ((memq (car form) '(defvar defparameter)) (sxcl--defvar form scope))
   ((memq (car form) '(save-current-buffer save-excursion save-restriction save-window-excursion))
    ;; Let the editor own unwinding. Only the last body form receives
    ;; the caller's slot for secondary values.
    (list (car form) (sxcl--body (cdr form) slot scope)))
   ((eq (car form) 'while)
    (unless (cdr form) (error "Missing while predicate"))
    (cons 'while (sxcl--args (cdr form) scope)))
   ((eq (car form) 'multiple-value-call)
    (unless (cdr form) (error "Missing function for multiple-value-call"))
    (let ((fn (sxcl--emit (cadr form) nil scope))
          (args (mapcar (lambda (arg) (sxcl--collect arg scope)) (cddr form))))
      (list 'apply ''sxcl--invoke slot fn (cons 'append args))))
   ((eq (car form) 'multiple-value-prog1)
    (unless (cdr form) (error "Missing protected form"))
    (cons 'prog1 (cons (sxcl--emit (cadr form) slot scope)
                       (sxcl--args (cddr form) scope))))
   ((eq (car form) 'function)
    (unless (= (length form) 2) (error "Expected one function argument"))
    (let ((fn (cadr form)))
      (cond ((eq (car-safe fn) 'lambda) (sxcl--emit fn nil scope))
            ((consp fn) (list 'quote (sxcl--function-name fn)))
            ((not (symbolp fn)) (error "Invalid function: %S" fn))
            ((assoc (cons 'function fn) scope)
             (sxcl--emit (cdr (assoc (cons 'function fn) scope)) nil scope))
            ((get fn 'sxcl-adapter) (list 'function (get fn 'sxcl-adapter)))
            (t form))))
   ((eq (car form) sxcl--named)
    (sxcl--lambda (nth 2 form) (nthcdr 3 form) scope (cadr form)))
   ((memq (car form) '(flet labels))
    (sxcl--functions (cadr form) (cddr form) (eq (car form) 'labels) slot scope))
   ((eq (car form) 'handler-bind)
    (let (handlers)
      (dolist (pair (cadr form))
        (unless (and (= (length pair) 2) (symbolp (car pair)))
          (error "Expected a condition type and handler: %S" pair))
        (push (list 'cons (list 'quote (car pair))
                    (sxcl--emit (cadr pair) nil scope)) handlers))
      (list 'call-with-condition-handler
            (list 'sxcl--handlers (cons 'list (nreverse handlers)))
            (list 'function (list 'lambda nil (sxcl--body (cddr form) slot scope))))))
   ((eq (car form) 'catch)
    (unless (cdr form) (error "Missing catch tag"))
    (list 'sxcl--catch (sxcl--emit (cadr form) nil scope) slot
          (list 'function (list 'lambda nil (sxcl--body (cddr form) slot scope)))))
   ((eq (car form) 'throw)
    (unless (= (length form) 3) (error "Expected a tag and a value"))
    (sxcl--throw-form (cadr form) (nth 2 form) scope))
   ((eq (car form) 'unwind-protect)
    (unless (cdr form) (error "Missing protected form"))
    (cons 'unwind-protect (cons (sxcl--emit (cadr form) slot scope)
                                (sxcl--args (cddr form) scope))))
   ((eq (car form) 'block)
    (unless (cdr form) (error "Missing block name"))
    (sxcl--block (cadr form) (cddr form) slot scope))
   ((eq (car form) 'return-from)
    (unless (memq (length form) '(2 3)) (error "Malformed return-from"))
    (sxcl--return (cadr form) (nth 2 form) scope))
   ((eq (car form) 'return)
    (when (cddr form) (error "Too many return arguments"))
    (sxcl--return nil (cadr form) scope))
   ((eq (car form) 'lambda) (sxcl--lambda (cadr form) (cddr form) scope))
   ((memq (car form) '(let let*))
    (sxcl--bind (cadr form) (cddr form) slot scope (eq (car form) 'let*)))
   ((eq (car form) 'setq) (sxcl--setq (cdr form) scope))
   ((eq (car form) 'multiple-value-list)
    (unless (= (length form) 2) (error "Expected one value form"))
    (sxcl--collect (cadr form) scope))
   ((eq (car form) 'multiple-value-bind)
    (unless (and (>= (length form) 3) (listp (cadr form)))
      (error "Expected variables and a value form"))
    (sxcl--bind-values (cadr form) (nth 2 form) (nthcdr 3 form) slot scope))
   ((eq (car form) 'if)
    (unless (memq (length form) '(3 4)) (error "Expected two or three IF arguments"))
    (list 'if (sxcl--emit (nth 1 form) nil scope)
          (sxcl--emit (nth 2 form) slot scope)
          (sxcl--emit (nth 3 form) slot scope)))
   ((eq (car form) 'progn) (sxcl--body (cdr form) slot scope))
   (t (sxcl--call form slot scope))))

(defmacro sxcl (&rest forms)
  "Run FORMS as CL-USER code with lexical bindings and CL-style values.
Use elisp:NAME for a function with a different SXEmacs calling convention."
  (let ((*package* sxcl--user))
    (sxcl--finish (sxcl--body (sxcl--resolve-form forms) nil nil))))

(defmacro sxcl-defun (name args &rest body)
  "Define a lexical function callable from Elisp and sxcl."
  ;; The file compiler sees a closure constructor, not an Elisp DEFUN.
  ;; Declare exactly the symbol that the expansion will define.
  (let* ((*package* sxcl--user)
         (form (sxcl--resolve-form (cons 'defun (cons name (cons args body)))))
         (code (sxcl--finish (sxcl--emit form nil nil))))
    (if (and (cl-compiling-file) (symbolp (cadr form)))
        (list 'progn (list 'globally-declare-fboundp (list 'quote (cadr form))) code)
      code)))

(load (expand-file-name "sxcl-source.el" sxcl-directory) nil t)
(load (expand-file-name "sxcl-compile.el" sxcl-directory) nil t)
(sxcl-defun sxcl--apply-expander (expander form env)
  ;; Preserve all five results when called by GET-SETF-EXPANSION.
  (let ((sxcl--expansion-scope env))
    (declare (special sxcl--expansion-scope))
    (funcall expander form env)))

(sxcl-defun sxcl--cl-macro-function (name &optional env)
  (let ((expander (sxcl--macro-function name env)))
    (if expander
        (lambda (form scope) (sxcl--apply-expander expander form scope)))))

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

(sxcl-defun sxcl-gethash (key table &optional default)
  (let* ((absent (list nil)) (value (elisp:gethash key table absent)))
    (if (eq value absent) (values default nil) (values value t))))

(defconst sxcl-library
  '("core" "sequences" "places" "control" "recovery" "classes" "methods" "class-syntax"
    "editor" "workspace" "headings" "inspector" "debugger"))

(defun sxcl--library-file (name compiled)
  (expand-file-name (if compiled (concat ".build/" name ".sxclc")
                      (concat name ".sxcl")) sxcl-directory))

(defun sxcl-compile-library ()
  "Compile the editor's SXCL library for the next run with --compiled."
  (interactive)
  (dolist (module sxcl-library)
    (sxcl-compile-file (sxcl--library-file module nil) (sxcl--library-file module t)))
  (message "Compiled %d SXCL modules" (length sxcl-library)))

(defvar sxcl-compiled-library (equal (getenv "SXCL_COMPILED_LIBRARY") "1"))
(dolist (module sxcl-library)
  (let ((path (sxcl--library-file module sxcl-compiled-library)))
    (when (and sxcl-compiled-library (not (file-readable-p path)))
      (error "Missing %s. Run cl-port/run -batch -f sxcl-compile-library" path))
    (sxcl-load-file path)))
(provide 'sxcl)
