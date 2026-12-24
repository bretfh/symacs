;;; cl-lib.el --- GNU Elisp entry points for the editor's CL extensions
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This is a subset.  Both the compiler and the interpreter must expand
;; these macros in the caller's Elisp environment.  No SXCL loader is needed.
;; cl.el, cl-extra.el and cl-seq.el are already part of the dumped editor.
(require 'cl)
(require 'gv)

;; Keep the editor's specific comparison condition and its arithmetic
;; ancestry. GNU code catches an invalid comparison by operand type.
(define-error 'relation-error (get 'relation-error 'error-message)
  '(arith-error wrong-type-argument))

(defvar cl--gensym-counter 0)

(defun cl-gensym (&optional prefix)
  "Make an uninterned symbol with optional string or numeric PREFIX."
  (if (integerp prefix) (gensym prefix)
    (prog1 (make-symbol (format "%s%d" (or prefix "G") cl--gensym-counter))
      (setq cl--gensym-counter (1+ cl--gensym-counter)))))

(defun cl-evenp (integer)
  "Return non-nil if INTEGER is even."
  (unless (integerp integer) (signal 'wrong-type-argument (list 'integerp integer)))
  (zerop (logand integer 1)))

(defun cl-oddp (integer)
  "Return non-nil if INTEGER is odd."
  (not (cl-evenp integer)))

(defun cl-floatp-safe (object)
  "Return non-nil if OBJECT is a floating-point number."
  (floatp object))

(defun cl-gcd (&rest numbers)
  "Return the greatest common divisor of NUMBERS, or zero for no arguments."
  (apply #'gcd numbers))

(defun cl-lcm (&rest numbers)
  "Return the least common multiple of NUMBERS, or one for no arguments."
  ;; The native lcm returns zero with no arguments.
  (if numbers (apply #'lcm numbers) 1))

(defun cl-isqrt (integer)
  "Return the integer part of the square root of INTEGER."
  (isqrt integer))

(defun cl-rem (x y)
  "Return the remainder of X divided by Y with the sign of X."
  (rem* x y))

(defun cl-signum (number)
  "Return -1, 0 or 1 according to the sign of NUMBER."
  (signum number))

(defun cl-svref (array index)
  "Return element INDEX of ARRAY."
  (aref array index))

(defsetf cl-svref aset)

(defun cl-multiple-value-call (function &rest arguments)
  "Call FUNCTION with leading arguments and the final list of values."
  (apply #'apply function arguments))

(defun cl-multiple-value-apply (function expression)
  "Apply FUNCTION to the list of values produced by EXPRESSION."
  (apply function expression))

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

(defun cl-subsetp (list1 list2 &rest keys)
  "Return non-nil if all elements of LIST1 occur in LIST2 using KEYS."
  (apply 'subsetp list1 list2 keys))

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

(defun cl-equalp (left right)
  "Compare LEFT and RIGHT recursively, ignoring string case and numeric type."
  (equalp left right))

(defun cl-functionp (object)
  "Recognize function objects, excluding symbols and quoted lambda lists."
  (and (not (symbolp object)) (functionp object)
       (or (not (consp object))
           (and (boundp 'lexical--closed-functions)
                (gethash object lexical--closed-functions)))))

(defun cl-random-state-p (object)
  "Return non-nil if OBJECT is a random state."
  (random-state-p object))

(defun cl-random (limit &optional state)
  "Draw a nonnegative number below LIMIT, advancing STATE."
  (random* limit state))

(defun cl-gentemp (&optional prefix)
  "Intern a fresh symbol starting with PREFIX, which defaults to T."
  (gentemp (or prefix "T")))

(defun cl-fresh-line (&optional stream)
  "Write a newline to STREAM unless already at the start of a line."
  (let ((dest (or stream standard-output)))
    (unless (cond ((bufferp dest) (with-current-buffer dest (bolp)))
                  ((markerp dest)
                   (with-current-buffer (marker-buffer dest)
                     (save-excursion (goto-char dest) (bolp)))))
      (terpri dest)
      t)))

(defun cl-compiler-macroexpand (form)
  "Expand compiler macros on FORM until the outermost form stops changing."
  (compiler-macroexpand form))

(defun cl-proclaim (spec)
  "Record the declaration SPEC globally."
  (proclaim spec))

(defmacro cl-declare (&rest specs)
  "Declare SPECS in the current compilation environment."
  (cons 'declare specs))

(defmacro cl-locally (&rest body)
  "Evaluate BODY in order with its local declarations."
  (cons 'locally body))

(defmacro cl-load-time-value (form &optional read-only)
  "Compute FORM when loading compiled code.  READ-ONLY is advisory."
  (if (and (cl-compiling-file) (fboundp 'byte-compile-queue-load-form))
      ;; Independent compiler processes can start with the same gentemp
      ;; counter. Keep their load cells separate when both files are loaded.
      (let* ((file (and (boundp 'byte-compile-current-file)
                        (symbol-value 'byte-compile-current-file)))
             (cell (cl-gentemp (format "--cl-load-time-%s-"
                                       (sxhash (if (stringp file) file ""))))))
        ;; Declare the cell to the compiler and reinitialize it on reload.
        (byte-compile-queue-load-form (list 'defconst cell form))
        (list 'symbol-value (list 'quote cell)))
    (list 'quote (eval form))))

(defmacro cl-with-gensyms (names &rest body)
  "Bind NAMES to distinct uninterned symbols for BODY."
  (list* 'let (mapcar (lambda (name) (list name (list 'cl-gensym (symbol-name name))))
                      names)
         body))

(defmacro cl-once-only (names &rest body)
  "Build a macro expansion which evaluates the inputs in NAMES exactly once.
Each entry is either a variable or a pair (VARIABLE FORM)."
  (let (temps bindings replacements)
    (dolist (spec names)
      (let ((name (if (consp spec) (car spec) spec))
            (form (if (consp spec) (cadr spec) spec))
            (temp (make-symbol "once")))
        (push (list temp '(cl-gensym)) temps)
        (push (list 'list temp form) bindings)
        (push (list name temp) replacements)))
    (list 'let (nreverse temps)
          (list 'list ''let (cons 'list (nreverse bindings))
                (list* 'let (nreverse replacements) body)))))

(defmacro cl-psetf (&rest pairs)
  "Evaluate place and value forms in order, then store all the values."
  (cons 'psetf pairs))

(defmacro cl-psetq (&rest pairs)
  "Assign the variables in PAIRS in parallel."
  (cons 'cl-psetf pairs))

(defmacro cl-do (steps end &rest body)
  "Iterate BODY until END succeeds, initializing and stepping in parallel."
  (list* 'do steps end body))

(defmacro cl-do* (steps end &rest body)
  "Like cl-do, but initialize and step the variables sequentially."
  (list* 'do* steps end body))

(defmacro cl-do-symbols (spec &rest body)
  "Evaluate BODY for symbols in the obarray specified by SPEC."
  (list* 'do-symbols spec body))

(defmacro cl-do-all-symbols (spec &rest body)
  "Evaluate BODY for symbols in the default obarray."
  (list* 'do-all-symbols spec body))

;; Resolve GO while expanding the body. Each jump names a lexical catch
;; variable, so a jump out of a nested body reaches the right invocation.
(defvar cl-lib--go-targets nil)

(defun cl-lib--expand-go (label)
  (let ((target (assq label cl-lib--go-targets)))
    (unless target (error "Unknown go label %S" label))
    (list 'throw (cadr target) (caddr target))))

(defmacro cl-tagbody (&rest statements)
  "Run STATEMENTS with lexical symbol and integer labels for (go LABEL)."
  (let ((tag (make-symbol "tag")) (pc (make-symbol "pc"))
        (cl-lib--go-targets cl-lib--go-targets)
        (index 0) labels blocks body clauses)
    (dolist (item statements)
      (if (consp item)
          (push item body)
        (unless (or (symbolp item) (integerp item))
          (error "Invalid tagbody label %S" item))
        (when (memq item labels) (error "Duplicate tagbody label %S" item))
        (push item labels)
        (push (nreverse body) blocks)
        (setq body nil index (1+ index))
        (push (list item tag index) cl-lib--go-targets)))
    (push (nreverse body) blocks)
    (while blocks
      (push (cons (list '= pc index)
                  (append (pop blocks) (list (and clauses (1+ index))))) clauses)
      (setq index (1- index)))
    (cl-macroexpand-all
     (list 'let (list (list tag '(make-symbol "tagbody")) (list pc 0))
           (list 'while pc
                 (list 'setq pc (list 'catch tag (cons 'cond clauses)))))
     (cons '(go lambda (label) (cl-lib--expand-go label)) cl-macro-environment))))

(defmacro cl-prog (bindings &rest body)
  "Run BODY as a tagbody with parallel BINDINGS and an unnamed exit."
  (list 'cl-block nil (list 'let bindings (cons 'cl-tagbody body))))

(defmacro cl-prog* (bindings &rest body)
  "Run BODY as a tagbody with sequential BINDINGS and an unnamed exit."
  (list 'cl-block nil (list 'let* bindings (cons 'cl-tagbody body))))

(defmacro cl-iter-defun (name args &rest body)
  "Define a generator with a CL argument list and a named block."
  (require 'generator)
  (require 'cl-macs)
  (let* ((lambda-body (cl-transform-lambda (cons args body) name))
         (definition (list* 'iter-defun name (cdr lambda-body))))
    (if (car lambda-body) (list 'progn (car lambda-body) definition) definition)))

(put 'cl-tagbody 'lisp-indent-function 0)
(dolist (name '(cl-with-gensyms cl-once-only cl-do-symbols cl-do-all-symbols
                cl-prog cl-prog*))
  (put name 'lisp-indent-function 1))
(put 'cl-do 'lisp-indent-function 2)
(put 'cl-do* 'lisp-indent-function 2)
(put 'cl-iter-defun 'lisp-indent-function 'defun)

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

(defmacro cl-macrolet (bindings &rest body)
  "Expand BODY with local macros defined by BINDINGS."
  (cons 'macrolet (cons bindings body)))

(defun cl--check-case-keys (clauses exhaustive)
  (while clauses
    (let ((key (car (pop clauses))))
      (cond ((memq key '(t otherwise))
             (when (or exhaustive clauses)
               (error "Misplaced t or `otherwise' clause")))
            ((null key) (message "Warning: Case nil will never match"))
            ((and (memq (car-safe key) '(quote function)) (cdr key) (null (cddr key)))
             (let ((prefix (if (eq (car key) 'quote) "'" "#'")))
               (message "Warning: Case %s%S will match `%s'.  If that's intended, write (%S %S) instead.  Otherwise, don't quote `%S'."
                        prefix (cadr key) (car key) (cadr key) (car key) (cadr key))))))))

(defun cl-list* (first &rest rest)
  "Build a list with the last argument as its tail."
  (apply #'list* first rest))

(defun cl-copy-seq (sequence)
  "Return a shallow copy of SEQUENCE."
  (copy-sequence sequence))

(defvar cl-progv-save nil)

(defmacro cl-progv (symbols values &rest body)
  (list* 'progv symbols values body))

(defmacro cl-define-compiler-macro (name args &rest body)
  (list* 'define-compiler-macro name args body))

(defmacro cl-ecase (expr &rest clauses)
  "Select a clause by the value of EXPR, signaling on a miss."
  (cl--check-case-keys clauses t)
  (cons 'ecase (cons expr clauses)))

(put 'cl-macrolet 'lisp-indent-function 1)
(put 'cl-ecase 'lisp-indent-function 1)

(defun cl-lib--chars (items)
  (mapcar (lambda (x) (if (integerp x) (int-char x) x)) items))

(defun cl-map (type function sequence &rest sequences)
  "Apply FUNCTION across SEQUENCES and collect results of TYPE."
  (if (null type)
      (progn (apply #'cl-mapc function sequence sequences) nil)
    (let ((items (apply #'cl-mapcar function sequence sequences)))
      (if (eq type 'string) (concat (cl-lib--chars items)) (coerce items type)))))

(defun cl-mapc (function sequence &rest sequences)
  "Call FUNCTION on corresponding elements and return SEQUENCE."
  (apply #'mapc function (mapcar #'cl-lib--input (cons sequence sequences)))
  sequence)

(defun cl-maplist (function list &rest lists)
  "Collect FUNCTION's results on successive tails of LIST and LISTS."
  (apply #'maplist function list lists))

(defun cl-mapl (function list &rest lists)
  "Call FUNCTION on successive tails and return LIST."
  (apply #'mapl function list lists))

(defun cl-mapcon (function list &rest lists)
  "Destructively concatenate FUNCTION's results on successive tails."
  (apply #'mapcon function list lists))

(defun cl-concatenate (type &rest sequences)
  "Join SEQUENCES, returning a fresh sequence of TYPE."
  (apply #'concatenate type
         (if (eq type 'string)
             (mapcar (lambda (s) (if (stringp s) s (cl-lib--chars s))) sequences)
           (mapcar #'cl-lib--input sequences))))

(defun cl-make-random-state (&optional state)
  "Copy STATE, or initialize a random state from a seed or the current time."
  ;; GNU copies the record, including the reference to its initialized
  ;; table. The native make-random-state deep-copies the table instead.
  (let ((source (or state *random-state*)))
    (if (random-state-p source) (copy-sequence source)
      (make-random-state source))))

(defun cl-search (pattern sequence &rest keys)
  "Find PATTERN in SEQUENCE, returning its start index or nil."
  (apply #'search (cl-lib--input pattern) (cl-lib--input sequence) keys))

(defun cl-fill (sequence item &rest keys)
  "Fill the selected range of SEQUENCE with ITEM."
  (apply #'fill sequence
         (if (and (stringp sequence) (integerp item)) (int-char item) item) keys))

(defun cl-replace (target source &rest keys)
  "Copy the selected portion of SOURCE into TARGET, allowing overlap."
  (apply #'replace target
         (cond ((eq (stringp target) (stringp source)) source)
               ((stringp source) (cl-lib--input source))
               (t (cl-lib--chars source)))
         keys))

(defun cl-nsubstitute (new old sequence &rest keys)
  "Replace OLD with NEW, reusing list and vector storage when possible."
  (cl-lib--result sequence
                  (apply #'nsubstitute (cl-lib--item new sequence)
                         (cl-lib--item old sequence) (cl-lib--input sequence) keys)))

(defun cl-sort (sequence predicate &rest keys)
  "Sort SEQUENCE by PREDICATE and optional :key.  Return a copy for strings."
  (cl-lib--result sequence (apply #'sort* (cl-lib--input sequence) predicate keys)))

(defun cl-stable-sort (sequence predicate &rest keys)
  "Sort SEQUENCE without reordering elements that compare equal."
  ;; The editor's list merge sort is stable. Only vectors need copy-back.
  (apply #'cl-sort sequence predicate keys))

(defun cl-merge (type left right predicate &rest keys)
  "Merge sorted LEFT and RIGHT into a sequence of TYPE, preferring LEFT on ties."
  (let ((result (apply #'merge (if (eq type 'string) 'list type)
                       (cl-lib--input left) (cl-lib--input right) predicate keys)))
    (if (eq type 'string) (concat (cl-lib--chars result)) result)))

(defun cl-nunion (left right &rest keys)
  "Return the union of LEFT and RIGHT, possibly reusing their storage."
  (apply #'nunion left right keys))

(defun cl-nintersection (left right &rest keys)
  "Return the intersection of LEFT and RIGHT, possibly reusing their storage."
  (apply #'nintersection left right keys))

(defun cl-set-exclusive-or (left right &rest keys)
  "Return items in exactly one of LEFT and RIGHT, retaining input order."
  (cond ((equal left right) nil)
        ((null left) right) ((null right) left)
        (t (nconc (apply #'cl-set-difference left right keys)
                  (apply #'cl-set-difference right left keys)))))

(defun cl-nset-exclusive-or (left right &rest keys)
  "Return the symmetric difference of LEFT and RIGHT, possibly sharing data."
  (apply #'cl-set-exclusive-or left right keys))

(defun cl-substitute-if (new predicate sequence &rest keys)
  "Replace elements satisfying PREDICATE without changing SEQUENCE."
  (apply #'cl-substitute new nil sequence :if predicate keys))

(defun cl-substitute-if-not (new predicate sequence &rest keys)
  "Replace elements failing PREDICATE without changing SEQUENCE."
  (apply #'cl-substitute new nil sequence :if-not predicate keys))

(defun cl-nsubstitute-if (new predicate sequence &rest keys)
  "Destructively replace elements satisfying PREDICATE in SEQUENCE."
  (apply #'cl-nsubstitute new nil sequence :if predicate keys))

(defun cl-nsubstitute-if-not (new predicate sequence &rest keys)
  "Destructively replace elements failing PREDICATE in SEQUENCE."
  (apply #'cl-nsubstitute new nil sequence :if-not predicate keys))

(defun cl-ldiff (list tail)
  "Copy LIST up to the sublist identical to TAIL."
  (ldiff list tail))

(defun cl-rassoc (item alist &rest keys)
  "Find the pair in ALIST whose cdr matches ITEM."
  (apply #'rassoc* item alist keys))

(defun cl-acons (key value alist)
  "Prepend a new (KEY . VALUE) entry to ALIST."
  (acons key value alist))

(defun cl-pairlis (keys values &optional alist)
  "Pair KEYS with VALUES in order, sharing the tail ALIST."
  (pairlis keys values alist))

(defun cl-assoc-if (predicate alist &rest keys)
  "Return the first pair whose key satisfies PREDICATE after :key."
  (apply #'assoc-if predicate alist keys))

(defun cl-assoc-if-not (predicate alist &rest keys)
  "Return the first pair whose key fails PREDICATE after :key."
  (apply #'assoc-if-not predicate alist keys))

(defun cl-rassoc-if (predicate alist &rest keys)
  "Return the first pair whose value satisfies PREDICATE after :key."
  (apply #'rassoc-if predicate alist keys))

(defun cl-rassoc-if-not (predicate alist &rest keys)
  "Return the first pair whose value fails PREDICATE after :key."
  (apply #'rassoc-if-not predicate alist keys))

(defun cl-copy-list (list)
  "Copy the spine of LIST, preserving its elements and any dotted tail."
  (copy-list list))

(defun cl-list-length (list)
  "Return the length of LIST, or nil for a circular list."
  (list-length list))

(defun cl-tailp (tail list)
  "Return non-nil when TAIL is a tail of LIST."
  (tailp tail list))

(defun cl-revappend (list tail)
  "Prepend a reversed copy of LIST to TAIL."
  (revappend list tail))

(defun cl-nreconc (list tail)
  "Destructively reverse LIST onto TAIL."
  (nreconc list tail))

(defun cl-tree-equal (left right &rest keys)
  "Compare the shape and leaves of LEFT and RIGHT using KEYS."
  (apply #'tree-equal left right keys))

(defun cl-sublis (alist tree &rest keys)
  "Substitute entries from ALIST into TREE, sharing unchanged branches."
  (apply #'sublis alist tree keys))

(defun cl-nsublis (alist tree &rest keys)
  "Destructively substitute entries from ALIST into TREE."
  (apply #'nsublis alist tree keys))

(defun cl-subst (new old tree &rest keys)
  "Replace occurrences of OLD with NEW without modifying TREE."
  (apply #'subst new old tree keys))

(defun cl-nsubst (new old tree &rest keys)
  "Destructively replace occurrences of OLD with NEW in TREE."
  (apply #'nsubst new old tree keys))

(defun cl-subst-if (new predicate tree &rest keys)
  "Substitute NEW for subtrees satisfying PREDICATE."
  (apply #'subst-if new predicate tree keys))

(defun cl-subst-if-not (new predicate tree &rest keys)
  "Substitute NEW for subtrees failing PREDICATE."
  (apply #'subst-if-not new predicate tree keys))

(defun cl-nsubst-if (new predicate tree &rest keys)
  "Destructively replace subtrees satisfying PREDICATE with NEW."
  (apply #'nsubst-if new predicate tree keys))

(defun cl-nsubst-if-not (new predicate tree &rest keys)
  "Destructively replace subtrees failing PREDICATE with NEW."
  (apply #'nsubst-if-not new predicate tree keys))

(defun cl-constantly (value)
  "Return a function returning VALUE regardless of its arguments."
  (apply-partially (lambda (saved &rest ignored) saved) value))

(defun cl-endp (list)
  "Return t for nil, nil for a cons, and signal for other objects."
  (unless (listp list) (signal 'wrong-type-argument (list 'listp list)))
  (null list))

(defun cl-nth-value (index values)
  "Select INDEX from the list returned by Elisp's cl-values."
  (nth index values))

(defmacro cl-the (type form)
  "Check the value of FORM against TYPE and return it."
  (let ((value (make-symbol "value")))
    (list 'let (list (list value form))
          (list 'cl-check-type value type) value)))

(defun cl-digit-char-p (character &optional radix)
  "Return the weight of CHARACTER in RADIX, or nil."
  (setq radix (or radix 10))
  (unless (<= 2 radix 36) (signal 'args-out-of-range (list radix 2 36)))
  (let* ((code (if (characterp character) (char-int character) character))
         (digit (cond ((<= 48 code 57) (- code 48))
                      ((<= 65 code 90) (- code 55))
                      ((<= 97 code 122) (- code 87)))))
    (and digit (< digit radix) digit)))

(defun cl-parse-integer (string &rest options)
  "Parse STRING with :start, :end, :radix and :junk-allowed."
  (let ((pos (or (plist-get options :start) 0))
        (end (or (plist-get options :end) (length string)))
        (radix (or (plist-get options :radix) 10))
        (sign 1) digit value)
    (unless (<= 0 pos end (length string))
      (signal 'args-out-of-range (list string pos end)))
    (unless (<= 2 radix 36) (signal 'args-out-of-range (list radix 2 36)))
    (while (and (< pos end) (memq (char-int (aref string pos)) '(9 10 11 12 13 32)))
      (setq pos (1+ pos)))
    (when (and (< pos end) (memq (char-int (aref string pos)) '(43 45)))
      (when (= (char-int (aref string pos)) 45) (setq sign -1))
      (setq pos (1+ pos)))
    (while (and (< pos end) (setq digit (cl-digit-char-p (aref string pos) radix)))
      (setq value (+ (* (or value 0) radix) digit) pos (1+ pos)))
    (unless (plist-get options :junk-allowed)
      (while (and (< pos end) (memq (char-int (aref string pos)) '(9 10 11 12 13 32)))
        (setq pos (1+ pos)))
      (unless (and value (= pos end)) (error "Invalid integer %S" string)))
    (and value (* sign value))))

(defun cl-lib--slot-index (struct slot object)
  (let ((name (cl--struct-defining-name struct)))
    (unless (cl-typep object name)
      (signal 'wrong-type-argument (list name object)))
    (cl-struct-slot-offset name slot)))

(defun cl-struct-slot-value (struct slot object)
  "Return SLOT in OBJECT, checked against STRUCT."
  (let ((index (cl-lib--slot-index struct slot object)))
    (if (listp object) (nth index object) (aref object index))))

(defun cl-lib--set-slot (struct slot object value)
  (let ((index (cl-lib--slot-index struct slot object)))
    (if (listp object) (setcar (nthcdr index object) value) (aset object index value))))

(defsetf cl-struct-slot-value cl-lib--set-slot)

;; GNU cl-lib prefixes the three- and four-step accessors.  Expand the
;; same path into a reader and a generalized place, with no runtime
;; traversal of the name or repeated evaluation of the argument.
(defmacro cl-lib--define-cxrs (&rest accessors)
  (let (forms)
    (dolist (accessor accessors)
      (let* ((path (symbol-name accessor))
             (name (intern (concat "cl-" path)))
             (parent (intern (concat "c" (substring path 2))))
             (setter (if (eq (aref path 1) ?a) 'setcar 'setcdr)))
        (push (list 'defun name '(x) (list accessor 'x)) forms)
        (push (list 'defsetf name '(x) '(store)
                    (list 'list (list 'quote setter)
                          (list 'list (list 'quote parent) 'x) 'store))
              forms)))
    (cons 'progn (nreverse forms))))

(cl-lib--define-cxrs
 caaar caadr cadar caddr cdaar cdadr cddar cdddr
 caaaar caaadr caadar caaddr cadaar cadadr caddar cadddr
 cdaaar cdaadr cdadar cdaddr cddaar cddadr cdddar cddddr)

(defun cl-first (list) (nth 0 list))
(defun cl-third (list) (nth 2 list))
(defun cl-fourth (list) (nth 3 list))
(defun cl-fifth (list) (nth 4 list))
(defun cl-sixth (list) (nth 5 list))
(defun cl-seventh (list) (nth 6 list))
(defun cl-eighth (list) (nth 7 list))
(defun cl-ninth (list) (nth 8 list))
(defun cl-tenth (list) (nth 9 list))

(defun cl-mismatch (left right &rest keys)
  "Return the first mismatch in LEFT, using GNU character codes."
  (apply #'mismatch (cl-lib--input left) (cl-lib--input right) keys))

(defun cl-remprop (symbol property)
  "Remove PROPERTY from SYMBOL and return non-nil if it was present."
  (remprop symbol property))

(defun cl-second (list)
  "Return the second element of LIST."
  (cadr list))

(defmacro cl-case (expr &rest clauses)
  (cl--check-case-keys clauses nil)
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

(put 'cl-defun 'edebug-form-spec '(&define name sexp def-body))

(defmacro cl-defun (name args &rest body)
  "Define NAME with an extended argument list and an implicit named block."
  (cons 'defun* (cons name (cons args body))))

(defun cl-plusp (number)
  "Return non-nil if NUMBER is positive."
  (and (not (eq number not-a-number)) (> number 0)))

(defun cl-minusp (number)
  "Return non-nil if NUMBER is negative."
  (and (not (eq number not-a-number)) (< number 0)))

(defmacro cl-remf (place property)
  "Remove PROPERTY from the plist in PLACE, returning whether it was present."
  (list 'remf place property))

(defun cl-get (symbol property &optional default)
  "Read PROPERTY from SYMBOL, distinguishing absence from an explicit nil."
  (cl-getf (symbol-plist symbol) property default))

(defun cl-getf (plist property &optional default)
  "Read PROPERTY from PLIST, ignoring any trailing key without a value."
  (let ((pair (plist-member plist property)))
    (if (cdr pair) (cadr pair) default)))

(defun cl-lib--putf (plist property value)
  (let ((pair (plist-member plist property)))
    (if (cdr pair)
        (progn (setcar (cdr pair) value) plist)
      (cons property (cons value plist)))))

(define-setf-method cl-getf (place property &optional default)
  ;; Keep the enclosing store form, including its once-only temporaries.
  (let* ((method (get-setf-method place cl-macro-environment))
         (key (make-symbol "key")) (fallback (make-symbol "default"))
         (value (make-symbol "value")) (read (nth 4 method)))
    (list (append (car method) (list key fallback))
          (append (nth 1 method) (list property default))
          (list value)
          (list 'let (list (list (car (nth 2 method))
                                 (list 'cl-lib--putf read key value)))
                (nth 3 method) value)
          (list 'cl-getf read key fallback))))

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

(defun cl-lib--number (value)
  (unless (number-or-marker-p value)
    (signal 'wrong-type-argument (list 'number-or-marker-p value)))
  value)

(defun cl-lib--add (value delta)
  (+ (cl-lib--number value) (cl-lib--number delta)))

(defun cl-lib--subtract (value delta)
  (- (cl-lib--number value) (cl-lib--number delta)))

(defmacro cl-rotatef (&rest places)
  "Rotate the values of PLACES to the left, evaluating each place once."
  (cons 'rotatef places))

(defmacro cl-shiftf (place &rest args)
  "Shift the values of PLACE and ARGS left and return the first value."
  (cons 'shiftf (cons place args)))

(defmacro cl-incf (place &optional delta)
  "Increment PLACE by DELTA, or one."
  (list 'cl-callf 'cl-lib--add place (or delta 1)))

(defmacro cl-decf (place &optional delta)
  "Decrement PLACE by DELTA, or one."
  (list 'cl-callf 'cl-lib--subtract place (or delta 1)))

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

(defvar cl--builtin-parents)

(defmacro cl-defstruct (name &rest slots)
  "Define NAME and its SLOTS using the editor's structure machinery.
Use the generated constructor, predicate, copier and accessors to
work with structures.  The underlying representation is SXEmacs's."
  (require 'cl-macs)
  (let ((type (if (consp name) (car name) name)))
    (when (and (boundp 'cl--builtin-parents) (assq type cl--builtin-parents))
      (signal 'wrong-type-argument (list 'cl-structure-class-p type))))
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
    (accessor oclosure) (oclosure closure) (hash-table atom) (buffer atom) (frame atom)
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

(defun cl-old-struct-compat-mode (&optional arg)
  "Enable recognition of tagged vectors from older cl-defstruct libraries."
  (interactive "P")
  (setq cl-old-struct-compat-mode
        (if (eq arg 'toggle) (not cl-old-struct-compat-mode)
          (> (prefix-numeric-value arg) 0))))

(defun cl--struct-get-class (name)
  "Resolve a structure name or a descriptor."
  (if (symbolp name)
      (or (cl--find-class name)
          (and (get name 'cl-struct-type) (cl--refresh-structure-class name))
          (error "Unknown structure %S" name))
    name))

(defun cl-struct-define (name doc parent type named slots children tag print)
  "Install the layout supplied by a GNU cl-defstruct expansion."
  (when (or (not (symbolp name)) (assq name cl--builtin-parents))
    (signal 'wrong-type-argument (list 'cl--struct-name-p name)))
  (let* ((legacy (null type))
         (record (eq type 'record))
         (data (if (and (or legacy record) (eq (caar slots) 'cl-tag-slot))
                   (cdr slots) slots))
         (class (or (get name 'cl--class) (cl--struct-new name)))
         (index (make-hash-table :test 'eq))
         (position (if (or record legacy) 1 0)))
    (dolist (slot data)
      (puthash (car slot) position index)
      (setq position (1+ position)))
    (setf (cl--class-docstring class) doc
          (cl--class-parents class)
          (list (cl--struct-get-class (or parent (if (eq type 'list) 'cons
                                                  (or type 'record)))))
          (cl--class-slots class) (vconcat (mapcar #'cl--describe-slot data))
          (cl--class-index-table class) index
          (cl--struct-class-tag class) tag
          (cl--struct-class-children-sym class) children
          (cl--struct-class-type class) (unless record type)
          (cl--struct-class-named class) named
          (cl--struct-class-print class) print)
    (if (boundp children) (add-to-list children tag) (set children (list tag)))
    (put name 'cl--class class)
    (put name 'cl-struct-type (list (if (eq type 'list) 'list 'vector) named))
    (put name 'cl-struct-include parent)
    (put name 'cl-struct-slots
         (if (or record legacy) (cons '(cl-tag-slot) data) data))
    (put name 'cl--struct-index-table index)
    (put name 'cl--record-layout record)
    (when legacy
      (set tag class)
      (fset tag :quick-object-witness-check)
      (cl-old-struct-compat-mode 1))
    class))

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

(defun cl-describe-type (type &optional buffer frame)
  "Show the documentation and class ancestry of TYPE in the help buffer."
  (interactive
   (list (intern (completing-read "Describe type: " obarray #'cl-find-class t))))
  (let ((descriptor (cl-find-class type)))
    (unless descriptor (user-error "Unknown type %S" type))
    (with-output-to-temp-buffer "*Help*"
      (princ (format "Type %S\n\n" type))
      (let ((doc (or (cl--class-docstring descriptor)
                     (get type 'structure-documentation)
                     (get type 'type-documentation))))
        (when doc (princ doc) (terpri) (terpri)))
      (princ "Class precedence\n")
      (dolist (parent (cl--class-allparents descriptor))
        (princ (format "  %S\n" parent)))
      (when (get type 'cl--record-layout)
        (princ "\nSlots\n")
        (dolist (slot (cl-struct-slot-info type))
          (princ (format "  %S\n" (car slot))))))
    (with-current-buffer "*Help*" (buffer-string))))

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

;; Optimize fixed-arity local functions only if every reference in the
;; definitions is an unambiguous tail call. Otherwise LABELS supplies
;; full recursion, dynamic extent and mutual references as usual.
(defun cl--tail-body (forms name args step)
  (append (butlast forms) (list (cl--tail-form (car (last forms)) name args step))))

(defun cl--tail-form (form name args step)
  (let ((op (car-safe form)))
    (cond
     ((atom form) form)
     ((and (eq op name) (= (length args) (length (cdr form))))
      ;; Evaluate all arguments against the old bindings, left to right.
      (setcar step t)
      (list 'setq (cadr step) (cons 'list (cdr form)) (caddr step) t))
     ((eq op 'if)
      (list* 'if (cadr form) (cl--tail-form (nth 2 form) name args step)
             (cl--tail-body (nthcdr 3 form) name args step)))
     ((memq op '(and or progn))
      (cons op (cl--tail-body (cdr form) name args step)))
     ((memq op '(let let*))
      (let ((safe t))
        (dolist (binding (nth 1 form))
          (let ((var (if (consp binding) (car binding) binding)))
            ;; A local DEFVAR can still be waiting for the enclosing
            ;; lexical pass. Don't cross a binding used outside this LET.
            (when (or (special-variable-p var) (memq var macroexp--dynvars)
                      (> (or (cl-expr-contains (nth 3 step) var) 0)
                         (or (cl-expr-contains form var) 0)))
              (setq safe nil))))
        (if safe (list* op (cadr form) (cl--tail-body (cddr form) name args step)) form)))
     ((eq op 'cond)
      (let ((clauses (cdr form)) result)
        (while clauses
          (let ((clause (pop clauses)))
            (push (cond ((cdr clause) (cons (car clause) (cl--tail-body (cdr clause) name args step)))
                        (clauses clause)
                        (t (list (cl--tail-form (car clause) name args step)))) result)))
        (cons 'cond (nreverse result))))
     ((and (eq op 'condition-case)
           (not (and (cadr form) (special-variable-p (cadr form)))))
      (let (handlers)
        (dolist (handler (nthcdr 3 form))
          (push (cons (car handler) (cl--tail-body (cdr handler) name args step)) handlers))
        (list* op (cadr form) (nth 2 form) (nreverse handlers))))
     (t form))))

(defun cl--local-reference-p (form names)
  ;; Function quotations and calls from nested lambdas need real labels.
  (and (consp form) (not (eq (car form) 'quote))
       (or (memq (car form) names)
           (and (eq (car form) 'function) (memq (cadr form) names))
           (cl--local-reference-p (car form) names)
           (let ((tail (cdr form)) found)
             (while (and (not found) (consp tail))
               (setq found (cl--local-reference-p (car tail) names) tail (cdr tail)))
             found))))

(defun cl--local-function (binding names)
  (let* ((name (car binding)) (args (cadr binding))
         (next (make-symbol "arguments")) (again (make-symbol "again"))
         (result (make-symbol "result")) (step (list nil next again (cddr binding))))
    (unless (and (proper-list-p args) (cdr (cdr binding))
                 (every (lambda (arg) (and (symbolp arg) (not (special-variable-p arg))
                                           (not (memq arg lambda-list-keywords))))
                        args))
      (throw 'cl--recursive nil))
    (let ((forms (cl--tail-body (cddr binding) name args step)))
      (when (cl--local-reference-p (cons 'progn forms) names) (throw 'cl--recursive nil))
      (if (not (car step)) binding
        (let ((index 0) locals)
          (dolist (arg args)
            (push (list arg (list 'nth index next)) locals)
            (setq index (1+ index)))
          ;; Each iteration creates fresh cells for closures that escape.
          `(,name ,args
             (let ((,next (list ,@args)) (,again t) ,result)
               (while ,again
                 (setq ,again nil
                       ,result (let ,(nreverse locals) ,@forms)))
               ,result)))))))

(defmacro cl-labels (bindings &rest body)
  "Bind local functions recursively within all definitions and BODY."
  (let ((simple
         (when (and lexical-binding bindings)
           (catch 'cl--recursive
             (let ((names (mapcar #'car bindings)) defs)
               (dolist (binding bindings)
                 (push (cl--local-function binding names) defs))
               (nreverse defs))))))
    (cond ((null simple) (cons 'labels (cons bindings body)))
          ((and (null (cdr simple)) (equal body (list (list 'function (caar simple)))))
           (list 'function (cons 'lambda (cdar simple))))
          (t (let ((expanded (macroexpand (list* 'cl-flet simple body))))
               (if (and (null (cdr simple)) (eq (car expanded) 'let))
                   (cons 'let* (cdr expanded)) expanded))))))
(defun cl-coerce (object type)
  "Convert OBJECT to TYPE using the native sequence conversions."
  (coerce object type))
(defun cl-substitute (new old sequence &rest keywords)
  "Return a copy of SEQUENCE with matching elements replaced by NEW."
  (cl-lib--result sequence
                  (apply #'substitute (cl-lib--item new sequence)
                         (cl-lib--item old sequence) (cl-lib--input sequence) keywords)))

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
        ((eq type 'oclosure) (and (oclosure-type object) t))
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
  ;; Code walkers need the expanded body now, including SETF places.
  ;; The surrounding lexical pass will convert the lambdas afterwards.
  (if lexical-binding
      (let ((lexical--expanding-symbols t))
        (lexical--finish
         (lexical--symbol-macrolet (cons 'cl-symbol-macrolet (cons bindings body)) nil)))
    (cons 'symbol-macrolet (cons bindings body))))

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
