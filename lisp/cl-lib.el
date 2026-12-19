;;; cl-lib.el --- GNU Elisp entry points for the editor's CL extensions
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This is a subset.  Both the compiler and the interpreter must expand
;; these macros in the caller's Elisp environment.  No SXCL loader is needed.
;; cl.el, cl-extra.el and cl-seq.el are already part of the dumped editor.
(require 'cl)

;; GNU Elisp passes character codes to a predicate on a string.  Leave
;; lists and vectors alone, including the identity of their elements.
(defun cl-lib--input (sequence)
  (if (stringp sequence) (mapcar 'char-int sequence) sequence))

(defun cl-lib--item (item sequence)
  (if (and (stringp sequence) (characterp item)) (char-int item) item))

(defun cl-lib--result (sequence result)
  (if (stringp sequence) (concat (mapcar 'int-char result)) result))

(defun cl-lib--filtered (sequence result)
  ;; GNU cl-remove returns the same string on a miss, including all
  ;; text properties. Duplicate removal always constructs a new string.
  (if (and (stringp sequence) (= (length sequence) (length result)))
      sequence
    (cl-lib--result sequence result)))

(defun cl-reduce (function sequence &rest keys)
  "Combine elements of SEQUENCE with FUNCTION and the supplied KEYS."
  (apply 'reduce function (cl-lib--input sequence) keys))

(defun cl-position (cl-item cl-seq &rest cl-keys)
  "Return the index of ITEM in SEQ, or nil.  Accept :start, :end, :from-end, :key, :test and :test-not."
  (apply 'position (cl-lib--item cl-item cl-seq) (cl-lib--input cl-seq) cl-keys))

(defun cl-position-if (cl-pred cl-seq &rest cl-keys)
  "Return the index of an element of SEQ satisfying PRED."
  (apply 'position-if cl-pred (cl-lib--input cl-seq) cl-keys))

(defun cl-position-if-not (cl-pred cl-seq &rest cl-keys)
  "Return the index of an element of SEQ failing PRED."
  (apply 'position-if-not cl-pred (cl-lib--input cl-seq) cl-keys))

(defun cl-find (cl-item cl-seq &rest cl-keys)
  "Return the element of SEQ matching ITEM, or nil."
  (apply 'find (cl-lib--item cl-item cl-seq) (cl-lib--input cl-seq) cl-keys))

(defun cl-find-if (cl-pred cl-seq &rest cl-keys)
  "Return the element of SEQ satisfying PRED, or nil."
  (apply 'find-if cl-pred (cl-lib--input cl-seq) cl-keys))

(defun cl-find-if-not (cl-pred cl-seq &rest cl-keys)
  "Return the element of SEQ failing PRED, or nil."
  (apply 'find-if-not cl-pred (cl-lib--input cl-seq) cl-keys))

(defun cl-count (cl-item cl-seq &rest cl-keys)
  "Count occurrences of ITEM in SEQ."
  (apply 'count (cl-lib--item cl-item cl-seq) (cl-lib--input cl-seq) cl-keys))

(defun cl-count-if (cl-pred cl-seq &rest cl-keys)
  "Count elements of SEQ satisfying PRED."
  (apply 'count-if cl-pred (cl-lib--input cl-seq) cl-keys))

(defun cl-count-if-not (cl-pred cl-seq &rest cl-keys)
  "Count elements of SEQ failing PRED."
  (apply 'count-if-not cl-pred (cl-lib--input cl-seq) cl-keys))

(defun cl-remove (cl-item cl-seq &rest cl-keys)
  "Return SEQ without occurrences of ITEM, preserving the input."
  (cl-lib--filtered cl-seq
    (apply 'remove* (cl-lib--item cl-item cl-seq) (cl-lib--input cl-seq) cl-keys)))

(defun cl-remove-if (cl-pred cl-seq &rest cl-keys)
  "Return SEQ without elements satisfying PRED, preserving the input."
  (cl-lib--filtered cl-seq (apply 'remove-if cl-pred (cl-lib--input cl-seq) cl-keys)))

(defun cl-remove-if-not (cl-pred cl-seq &rest cl-keys)
  "Return elements of SEQ satisfying PRED, preserving the input."
  (cl-lib--filtered cl-seq (apply 'remove-if-not cl-pred (cl-lib--input cl-seq) cl-keys)))

(defun cl-delete (cl-item cl-seq &rest cl-keys)
  "Delete matches of ITEM, reusing list cells in SEQ where possible."
  (cl-lib--filtered cl-seq (apply 'delete* (cl-lib--item cl-item cl-seq)
                                  (cl-lib--input cl-seq) cl-keys)))

(defun cl-delete-if (cl-pred cl-seq &rest cl-keys)
  "Delete elements satisfying PRED.  Use the returned sequence."
  (cl-lib--filtered cl-seq (apply 'delete-if cl-pred (cl-lib--input cl-seq) cl-keys)))

(defun cl-delete-if-not (cl-pred cl-seq &rest cl-keys)
  "Keep elements satisfying PRED.  Use the returned sequence."
  (cl-lib--filtered cl-seq (apply 'delete-if-not cl-pred (cl-lib--input cl-seq) cl-keys)))

(defun cl-remove-duplicates (cl-seq &rest cl-keys)
  "Return SEQ without duplicates, preserving the input."
  (cl-lib--result cl-seq (apply 'remove-duplicates (cl-lib--input cl-seq) cl-keys)))

(defun cl-delete-duplicates (cl-seq &rest cl-keys)
  "Remove duplicates from SEQ, reusing its storage where possible."
  (cl-lib--result cl-seq (apply 'delete-duplicates (cl-lib--input cl-seq) cl-keys)))

(defun cl-member-if (cl-pred cl-list &rest cl-keys)
  "Return the tail of LIST starting at the first element satisfying PRED."
  (apply 'member-if cl-pred cl-list cl-keys))

(defun cl-member-if-not (cl-pred cl-list &rest cl-keys)
  "Return the tail of LIST starting at the first element failing PRED."
  (apply 'member-if-not cl-pred cl-list cl-keys))

;; In GNU Elisp these functions pass a single object through the normal
;; calling convention.  In particular, a list does not imply extra values.
(defun cl-values (&rest objects)
  "Return OBJECTS as one list."
  objects)

(defun cl-values-list (objects)
  "Return OBJECTS unchanged."
  objects)

(defun cl-multiple-value-list (expression)
  "Return the single Elisp result of EXPRESSION."
  expression)

(defmacro cl-multiple-value-bind (vars form &rest body)
  "Bind VARS to successive elements of FORM's result and evaluate BODY."
  (cons 'multiple-value-bind (cons vars (cons form body))))

(defmacro cl-multiple-value-setq (vars form)
  "Assign successive elements of FORM's result to VARS."
  (list 'multiple-value-setq vars form))

(defmacro cl-loop (&rest clauses)
  "Iterate using the editor's Elisp loop clauses."
  (cons 'loop clauses))

(defmacro cl-block (name &rest body)
  "Evaluate BODY with a named exit for cl-return-from."
  (cons 'block (cons name body)))

(defmacro cl-return-from (name &optional result)
  "Exit the enclosing block named NAME with RESULT."
  (list 'return-from name result))

(defmacro cl-return (&optional result)
  "Exit the enclosing unnamed block with RESULT."
  (list 'return result))

(defmacro cl-function (function)
  "Quote FUNCTION with the editor's extended lambda-list parser."
  (require 'cl-macs)
  (list 'function* function))

(defmacro cl-flet (bindings &rest body)
  "Bind names in function position in BODY, including #'NAME.
Each definition sees the outer scope.  A binding (NAME VARIABLE)
calls the function held in VARIABLE without evaluating it on entry."
  (require 'cl-macs)
  (let ((outer cl-macro-environment) vars env)
    (dolist (binding bindings)
      (let* ((name (car binding)) (args (cadr binding))
             (direct (and args (symbolp args) (null (cddr binding))))
             (var (if direct args (make-symbol (symbol-name name)))))
        (unless direct
          (push (list var (list 'cl-function (cons 'lambda (cdr binding)))) vars))
        ;; Use the same environment convention as labels for #'NAME.
        (push (list name 'lambda '(&rest cl-labels-args)
                    (list 'list* '(quote funcall) (list 'quote var) 'cl-labels-args))
              env)))
    (let* ((cl-macro-environment (append env outer))
           (code (cl-macroexpand-all (cons 'progn body) cl-macro-environment)))
      (if vars (list 'let (nreverse vars) code) code))))

(defmacro cl-defun (name args &rest body)
  "Define NAME with an extended argument list and an implicit named block."
  (cons 'defun* (cons name (cons args body))))

(defun cl-getf (plist property &optional default)
  "Read PROPERTY from PLIST or return DEFAULT for a missing key."
  (plist-get-default plist property default))

(define-setf-method cl-getf (place property &optional default)
  ;; The native GETF expander also writes a newly allocated list back
  ;; through the enclosing place, including structure accessors.
  (get-setf-method (list 'getf place property default) cl-macro-environment))

(defmacro cl-declaim (&rest declarations)
  "Process DECLARATIONS in the editor at compile time and load time."
  (cons 'declaim declarations))

(defmacro cl-defsubst (name args &rest body)
  "Define an inline Elisp function NAME with extended arguments."
  (require 'cl-macs)
  (cons 'defsubst* (cons name (cons args body))))

(defmacro cl-defmacro (name args &rest body)
  "Define an Elisp macro with a destructuring argument list."
  (cons 'defmacro* (cons name (cons args body))))

(defmacro cl-incf (place &optional delta)
  "Increment PLACE by DELTA, or one."
  (list 'incf place delta))

(defmacro cl-decf (place &optional delta)
  "Decrement PLACE by DELTA, or one."
  (list 'decf place delta))

(defmacro cl-pushnew (item place &rest keys)
  "Push ITEM onto PLACE unless it is already present."
  (cons 'pushnew (cons item (cons place keys))))

(defmacro cl-destructuring-bind (pattern form &rest body)
  "Bind PATTERN to the result of FORM and evaluate BODY."
  (cons 'destructuring-bind (cons pattern (cons form body))))

(defmacro cl-assert (form &optional show-args message &rest arguments)
  "Check FORM, evaluating message arguments only on failure."
  (cons 'assert (cons form (cons show-args (cons message arguments)))))

(defmacro cl-deftype (name args &rest body)
  "Define a type specifier NAME with parameters ARGS."
  (cons 'deftype (cons name (cons args body))))

(defmacro cl-defstruct (name &rest slots)
  "Define NAME and its SLOTS using the editor's structure machinery.
Use the generated constructor, predicate, copier and accessors to
work with structures.  The underlying representation is SXEmacs's."
  (require 'cl-macs)
  (cl--expand-struct name slots t))

;; Elisp and Common Lisp have different type hierarchies. In particular
;; an Elisp string is an array but not a vector, and t has type boolean.
;; Keep the ordered specializers used by GNU cl-generic on this side.
(defconst cl--builtin-precedence
  '((t) (atom t) (sequence t) (list sequence t) (cons list sequence t)
    (null boolean symbol atom list sequence t) (boolean symbol atom t)
    (symbol atom t) (number-or-marker atom t) (number number-or-marker atom t)
    (integer-or-marker number-or-marker atom t)
    (integer number integer-or-marker number-or-marker atom t)
    (fixnum integer number integer-or-marker number-or-marker atom t)
    (bignum integer number integer-or-marker number-or-marker atom t)
    (float number number-or-marker atom t) (marker integer-or-marker number-or-marker atom t)
    (array sequence atom t) (vector array sequence atom t)
    (string array sequence atom t) (bool-vector array sequence atom t)
    (char-table array sequence atom t) (function atom t) (subr atom t)
    (primitive-function subr compiled-function function atom t)
    (compiled-function function atom t) (closure function atom t)
    (interpreted-function closure function atom t)
    (byte-code-function compiled-function closure function atom t)
    (oclosure closure function atom t)
    (hash-table atom t) (buffer atom t) (frame atom t) (window atom t)
    (window-configuration atom t) (process atom t) (record atom t)
    (cl-structure-object record atom t)
    (cl--class cl-structure-object record atom t)))

(defun cl--metaclass (name)
  (cond ((memq name '(built-in-class cl-structure-class oclosure--class))
         'cl-structure-class)
        ((assq name cl--builtin-precedence) 'built-in-class)
        ((get name 'oclosure-layout) 'oclosure--class)
        ((and (get name 'cl-struct-test)
              (eq name (get (intern (format "cl-struct-%s" name)) 'cl--structure-name)))
         'cl-structure-class)))

(defun cl--find-class (name)
  "Find the Elisp class for NAME. Keep its identity across repeated lookups."
  (let ((kind (and (symbolp name) name (cl--metaclass name))))
    (when kind
      (let ((class (get name 'cl--descriptor)))
        (if (eq kind (type-of class)) class
          (put name 'cl--descriptor (cl--make-class-descriptor name kind)))))))

(defun cl--class-allparents (class)
  "Return the ordered specializers of CLASS, starting with its name."
  (let ((name (cl--class-name class)) path)
    (while (not (assq name cl--builtin-precedence))
      (when (memq name path) (error "Circular class ancestry: %S" name))
      (push name path)
      (setq name
            (cond ((memq name '(built-in-class cl-structure-class oclosure--class))
                   'cl--class)
                  ((get name 'oclosure-layout)
                   (or (car (get name 'oclosure-layout)) 'oclosure))
                  (t (or (get name 'cl-struct-include) 'cl-structure-object)))))
    (nconc (nreverse path) (copy-sequence (assq name cl--builtin-precedence)))))

(defun cl-type-of (object)
  "Return the Elisp type used to select generic methods for OBJECT."
  (cond ((null object) 'null) ((eq object t) 'boolean)
        ((or (characterp object) (integerp object))
         (if (eq (type-of object) 'bigz) 'bignum 'fixnum))
        ((subrp object) 'primitive-function)
        ((compiled-function-p object) 'byte-code-function)
        ((eq (type-of object) 'sxcl-closure)
         (if (sxcl--compiled-closure-p object)
             'byte-code-function 'interpreted-function))
        ((and (vectorp object) (> (length object) 0) (symbolp (aref object 0))
              (get (aref object 0) 'cl--structure-name))
         (let ((name (get (aref object 0) 'cl--structure-name)))
           (if (typep object name) name 'vector)))
        (t (type-of object))))

(defun cl-typep (object type)
  "Return non-nil when OBJECT satisfies TYPE."
  (cond ((memq type '(built-in-class cl-structure-class oclosure--class cl--class))
         (and (memq (type-of object) '(built-in-class cl-structure-class oclosure--class))
              (or (eq type 'cl--class) (eq (type-of object) type))))
        ((and (symbolp type) (get type 'oclosure-layout))
         (oclosure--is-a object type))
        (t (typep object type))))

(defmacro cl-callf2 (function first place &rest arguments)
  "Store (FUNCTION FIRST PLACE ARGUMENTS...) in PLACE."
  (cons 'callf2 (cons function (cons first (cons place arguments)))))

(defmacro cl-symbol-macrolet (bindings &rest body)
  "Expand references to the names in BINDINGS within BODY."
  (cons 'symbol-macrolet (cons bindings body)))

(lexical-register-emitter 'cl-symbol-macrolet 'lexical--symbol-macrolet)
(put 'cl-symbol-macrolet 'lisp-indent-function 1)
(put 'cl-defstruct 'lisp-indent-function 1)
(put 'cl-multiple-value-bind 'lisp-indent-function 2)
(put 'cl-destructuring-bind 'lisp-indent-function 2)
(put 'cl-block 'lisp-indent-function 1)
(put 'cl-defun 'lisp-indent-function 'defun)
(put 'cl-defsubst 'lisp-indent-function 'defun)
(put 'cl-defmacro 'lisp-indent-function 'defun)
(provide 'cl-lib)
;;; cl-lib.el ends here
