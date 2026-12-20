;;; cl-lib.el --- GNU Elisp entry points for the editor's CL extensions
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This is a subset.  Both the compiler and the interpreter must expand
;; these macros in the caller's Elisp environment.  No SXCL loader is needed.
;; cl.el, cl-extra.el and cl-seq.el are already part of the dumped editor.
(require 'cl)

(defun cl-gensym (&optional prefix)
  "Make an uninterned symbol with optional string or numeric PREFIX."
  (gensym prefix))

(defun cl-evenp (integer)
  "Return non-nil if INTEGER is even."
  (zerop (logand integer 1)))

(defun cl-oddp (integer)
  "Return non-nil if INTEGER is odd."
  (not (cl-evenp integer)))

(defun cl-mapcar (function sequence &rest sequences)
  "Map FUNCTION over corresponding elements up to the shortest sequence."
  (apply #'mapcar* function (mapcar #'cl-lib--input (cons sequence sequences))))

(defun cl-some (predicate sequence &rest sequences)
  "Return the first non-nil result of PREDICATE, stopping at the shortest sequence."
  (apply #'some predicate (mapcar #'cl-lib--input (cons sequence sequences))))

(defun cl-every (predicate sequence &rest sequences)
  "Return t if PREDICATE succeeds on every corresponding set of elements."
  (apply #'every predicate (mapcar #'cl-lib--input (cons sequence sequences))))

(defun cl-notany (predicate sequence &rest sequences)
  "Return t if PREDICATE never succeeds."
  (not (apply #'cl-some predicate sequence sequences)))

(defun cl-notevery (predicate sequence &rest sequences)
  "Return t if PREDICATE fails at least once."
  (not (apply #'cl-every predicate sequence sequences)))

(defun cl-mapcan (function sequence &rest sequences)
  "Map FUNCTION across SEQUENCE and SEQUENCES and concatenate the lists."
  (apply #'nconc (apply #'cl-mapcar function sequence sequences)))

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

(defun cl-assoc (item alist &rest keys)
  "Return the first pair matching ITEM using :test, :test-not or :key."
  (apply #'assoc* item alist keys))

(defun cl-subseq (sequence start &optional end)
  "Copy the range START to END of SEQUENCE."
  (subseq sequence start end))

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

(defun cl-nset-difference (list1 list2 &rest keys)
  "Return LIST1 without members of LIST2. The result may share LIST1."
  (apply 'cl-set-difference list1 list2 keys))

(defun cl-set-difference (list1 list2 &rest keys)
  "Return the elements of LIST1 absent from LIST2, in their original order.
KEYS may include :test, :test-not and :key."
  ;; The host collects matches in reverse order and shares LIST1 when
  ;; LIST2 is empty.  Never reverse cells belonging to the caller.
  (if list2 (nreverse (apply 'set-difference list1 list2 keys)) list1))

(defun cl-intersection (list1 list2 &rest keys)
  "Return the common elements of LIST1 and LIST2 according to KEYS."
  (apply 'intersection list1 list2 keys))

(defun cl-union (list1 list2 &rest keys)
  "Return a set containing elements of both LIST1 and LIST2."
  (apply 'union list1 list2 keys))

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

(defmacro cl-dolist (spec &rest body)
  "Iterate over SPEC with an implicit block for cl-return."
  (cons 'dolist (cons spec body)))

(defmacro cl-dotimes (spec &rest body)
  "Run BODY for SPEC iterations, allowing an early `cl-return'."
  ;; The editor's dotimes already establishes the unnamed block.
  (cons 'dotimes (cons spec body)))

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

(defmacro cl-letf (bindings &rest body)
  "Bind generalized places in parallel until BODY exits."
  (cons 'letf (cons bindings body)))

(defmacro cl-letf* (bindings &rest body)
  "Bind generalized places in order until BODY exits."
  (cons 'letf* (cons bindings body)))

(defmacro cl-eval-when (situations &rest body)
  (cons 'eval-when (cons situations body)))

(defmacro cl-flet* (bindings &rest body)
  (if bindings
      (list 'cl-flet (list (car bindings)) (cons 'cl-flet* (cons (cdr bindings) body)))
    (cons 'progn body)))

(defmacro cl-case (expr &rest clauses)
  (cons 'case (cons expr clauses)))

(defmacro cl-flet (bindings &rest body)
  "Bind names in function position in BODY, including #'NAME.
Each definition sees the outer scope.  A binding (NAME VARIABLE)
calls the function held in VARIABLE. A non-symbol expression in its
place is evaluated once when entering the binding."
  (require 'cl-macs)
  (let ((outer cl-macro-environment) vars env)
    (dolist (binding bindings)
      (let* ((name (car binding)) (args (cadr binding))
             (valuep (null (cddr binding)))
             (direct (and valuep (symbolp args)))
             (var (if direct args (make-symbol (symbol-name name)))))
        (unless direct
          (push (list var (if valuep args (list 'cl-function (cons 'lambda (cdr binding))))) vars))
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

(defun cl-plusp (number)
  "Return non-nil if NUMBER is positive."
  (> number 0))

(defun cl-minusp (number)
  "Return non-nil if NUMBER is negative."
  (< number 0))

(defmacro cl-remf (place property)
  "Remove PROPERTY from the plist in PLACE, returning whether it was present."
  (list 'remf place property))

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

(defmacro cl-check-type (place type &optional string)
  "Check the value of PLACE against TYPE using the native place expander."
  (list 'check-type place type string))

(defmacro cl-deftype (name args &rest body)
  "Define a type specifier NAME with parameters ARGS."
  (cons 'deftype (cons name (cons args body))))

(defmacro cl-defstruct (name &rest slots)
  "Define NAME and its SLOTS using the editor's structure machinery.
Use the generated constructor, predicate, copier and accessors to
work with structures.  The underlying representation is SXEmacs's."
  (require 'cl-macs)
  (cl--expand-struct name slots t))

(cl-defstruct (cl--class (:constructor nil) (:copier nil))
  "The common prefix of Elisp class descriptors."
  name docstring parents slots index-table)

(cl-defstruct (built-in-class (:include cl--class)
                              (:constructor cl--builtin-new (name parents))
                              (:copier nil)))
(cl-defstruct (oclosure--class (:include cl--class)
                                (:constructor cl--closure-new (name parents))
                                (:copier nil)))
(cl-defstruct (cl-structure-class (:include cl--class)
                                  (:conc-name cl--struct-class-)
                                  (:predicate cl--struct-class-p)
                                  (:constructor cl--struct-new (name))
                                  (:copier nil))
  tag type named print children-sym)
(cl-defstruct (cl-structure-object (:constructor nil) (:copier nil)))
(cl-defstruct (cl-slot-descriptor (:conc-name cl--slot-descriptor-)
                                  (:constructor nil)
                                  (:constructor cl--make-slot-descriptor
                                                (name &optional initform type props))
                                  (:copier cl--copy-slot-descriptor-1))
  name initform type props)

(defun cl--copy-slot-descriptor (slot)
  "Copy SLOT, keeping property edits local to the new descriptor."
  (let ((new (cl--copy-slot-descriptor-1 slot)))
    (setf (cl--slot-descriptor-props new)
          (copy-alist (cl--slot-descriptor-props slot)))
    new))

;; Elisp's direct parents differ from the CL graph on the same symbols.
;; Resolve these lazily so the descriptor classes can describe themselves.
(defconst cl--builtin-parents
  '((t) (atom t) (sequence t) (list sequence) (cons list)
    (null boolean list) (boolean symbol) (symbol atom)
    (number-or-marker atom) (integer-or-marker number-or-marker)
    (number number-or-marker) (integer number integer-or-marker)
    (fixnum integer) (bignum integer) (float number) (marker integer-or-marker)
    (array sequence atom) (vector array) (string array) (bool-vector array)
    (char-table array) (function atom) (subr compiled-function)
    (primitive-function subr) (compiled-function function) (closure function)
    (interpreted-function closure) (byte-code-function compiled-function closure)
    (oclosure closure) (hash-table atom) (buffer atom) (frame atom)
    (window atom) (window-configuration atom) (process atom) (record atom)))

(defun cl--describe-slot (spec)
  (let ((options (cddr spec)) (type t) props)
    (while options
      (let ((key (pop options)) (value (pop options)))
        (if (eq key :type) (setq type value)
          (push (cons key value) props))))
    (cl--make-slot-descriptor (car spec) (cadr spec) type (nreverse props))))

(defun cl--refresh-structure-class (name)
  "Refresh a structure layout in place so existing references stay valid."
  (require 'cl-macs)
  (let* ((class (or (get name 'cl--class) (cl--struct-new name)))
         (parent (or (get name 'cl-struct-include)
                     (if (eq name 'cl-structure-object) 'record 'cl-structure-object)))
         (parents (list (cl--find-class parent)))
         (slots (vconcat (mapcar #'cl--describe-slot (cdr (cl-struct-slot-info name))))))
    (setf (cl--class-parents class) parents
          (cl--class-docstring class) (get name 'structure-documentation)
          (cl--class-slots class) slots
          (cl--class-index-table class) (cl--struct-index-table name)
          (cl--struct-class-tag class) name
          (cl--struct-class-children-sym class) (intern (format "cl-struct-%s-tags" name)))
    (put name 'cl--class class)))

(defun cl--find-class (name)
  "Find the unique Elisp descriptor for NAME, or nil for an unknown type."
  (and (symbolp name) name
       (or (get name 'cl--class)
           (let ((builtin (assq name cl--builtin-parents))
                 (layout (get name 'oclosure-layout)))
             (cond (builtin
                    (put name 'cl--class
                         (cl--builtin-new name (mapcar #'cl--find-class (cdr builtin)))))
                   (layout
                    (put name 'cl--class
                         (cl--closure-new name (list (cl--find-class
                                                     (or (car layout) 'oclosure))))))
                   ((get name 'cl--record-layout) (cl--refresh-structure-class name)))))))

(defun cl--register-class (name class)
  (unless (or (null class) (cl--class-p class))
    (signal 'wrong-type-argument (list 'cl--class-p class)))
  (put name 'cl--class class))

(defsetf cl--find-class cl--register-class)

(defun cl-find-class (type)
  "Return the Elisp class named TYPE, or nil."
  (cl--find-class type))

(defun cl--merge-parents (rows)
  ;; Each row is fresh.  Pick a head which no other list requires later.
  (let (result)
    (while rows
      (let ((pending rows) head)
        (while (and pending (not head))
          (let ((candidate (caar pending)) (others rows))
            (while (and others (not (memq candidate (cdar others))))
              (setq others (cdr others)))
            (unless others (setq head candidate)))
          (setq pending (cdr pending)))
        (unless head (error "Inconsistent Elisp class precedence"))
        (push head result)
        (let ((tail rows))
          (while tail
            (when (eq head (caar tail)) (setcar tail (cdar tail)))
            (setq tail (cdr tail))))
        (setq rows (delq nil rows))))
    (nreverse result)))

(defun cl--class-allparents (class &optional path)
  "Return CLASS and its ordered ancestor names, resolving live parent slots."
  (when (memq class path) (error "Circular Elisp class ancestry: %S" (cl--class-name class)))
  (let (rows)
    (dolist (parent (cl--class-parents class))
      (push (cl--class-allparents parent (cons class path)) rows))
    (cons (cl--class-name class) (cl--merge-parents (nreverse rows)))))

(defun cl-struct-p (object)
  (and (recordp object) (symbolp (type-of object))
       (get (type-of object) 'cl--record-layout)))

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
        (t (type-of object))))

(defmacro cl-labels (bindings &rest body)
  "Bind local functions recursively within all definitions and BODY."
  (cons 'labels (cons bindings body)))
(defun cl-coerce (object type)
  "Convert OBJECT to TYPE using the native sequence conversions."
  (coerce object type))
(defun cl-substitute (new old sequence &rest keywords)
  "Return a copy of SEQUENCE with matching elements replaced by NEW."
  (apply #'substitute new old sequence keywords))

(defmacro cl-typecase (expression &rest clauses)
  "Evaluate EXPRESSION once and run the first matching type clause."
  (let ((value (make-symbol "value")))
    `(let ((,value ,expression))
       (cond ,@(mapcar
                (lambda (clause)
                  (cons (if (memq (car clause) '(otherwise t)) t
                          (list 'cl-typep value (list 'quote (car clause))))
                        (or (cdr clause) '(nil))))
                clauses)))))

(defmacro cl-etypecase (expression &rest clauses)
  "Like cl-typecase, signaling an error if no type matches."
  (let ((value (make-symbol "value")))
    `(let ((,value ,expression))
       (cl-typecase ,value ,@clauses
         (t (error "cl-etypecase failed: %S, %S" ,value ',(mapcar #'car clauses)))))))

(defun cl-typep (object type)
  "Return non-nil when OBJECT satisfies TYPE."
  (cond ((eq type 'record) (recordp object))
        ((eq type 'cl-structure-object) (cl-struct-p object))
        ((and (symbolp type) (get type 'oclosure-layout))
         (oclosure--is-a object type))
        (t (typep object type))))

(defmacro cl-callf (function place &rest arguments)
  "Store (FUNCTION PLACE ARGUMENTS...) in PLACE, evaluating it once."
  (lexical-let ((fn function) (args arguments))
    (gv-get place
            (lambda (reader writer)
              (funcall writer
                       (if (symbolp fn) (cons fn (cons reader args))
                         (list* 'funcall (list 'function fn) reader args)))))))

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
