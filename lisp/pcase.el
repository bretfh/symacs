;;; pcase.el --- Compile Elisp patterns into ordinary bindings and tests
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Each pending match pairs a pattern with a variable holding its input.
;; Bind a component only after checking its parent.  This keeps a guard
;; inside the scope of preceding bindings and evaluates each app once.

;;;###autoload
(defun macroexp-progn (forms)
  "Return one expression evaluating FORMS in order."
  (if (cdr forms) (cons 'progn forms) (car forms)))

(defun pcase--template (template)
  (cond ((eq (car-safe template) '\,) (cadr template))
        ((eq (car-safe template) '\,@) (error "Unsupported splice in pcase pattern"))
        ((vectorp template)
         (cons 'pcase--vector (mapcar #'pcase--template template)))
        ((consp template)
         (list 'pcase--cons (pcase--template (car template))
               (pcase--template (cdr template))))
        (t (list 'quote template))))

;;;###autoload
(defmacro pcase-defmacro (name args &rest body)
  "Define a pattern (NAME ...) whose expansion is itself a pcase pattern."
  (let ((expander (intern (format "%s--pcase-macroexpander" name))))
    `(eval-and-compile
       (defun ,expander ,args ,@(delq (assq 'declare body) (copy-sequence body)))
       (put ',name 'pcase-macroexpander #',expander))))

(defmacro pcase--flip (function second first)
  "Call FUNCTION with the matched value first, as in older map patterns."
  (list function first second))

(defun pcase--call (function input)
  (cond ((symbolp function) (list function input))
        ((eq (car-safe function) 'not)
         (unless (= (length function) 2) (error "Bad negated predicate: %S" function))
         (list 'not (pcase--call (cadr function) input)))
        ((memq (car-safe function) '(lambda function))
         (list 'funcall function input))
        ((memq '_ (cdr function))
         (cons (car function)
               (mapcar (lambda (arg) (if (eq arg '_) input arg)) (cdr function))))
        (t (append function (list input)))))

(defconst pcase--predicate-kinds
  '((functionp symbol cons compiled subr closure)
    (compiled-function-p compiled) (subrp subr) (consp cons)
    (listp cons nil) (null nil) (symbolp symbol nil) (keywordp symbol)
    (symbol-with-pos-p symbol) (stringp string) (vectorp vector)
    (integerp integer) (floatp float) (numberp integer float other-number)))

(defun pcase--mutually-exclusive-p (a b)
  "Return t only when A and B are known to accept disjoint inputs."
  (let ((left (cdr (assq a pcase--predicate-kinds)))
        (right (cdr (assq b pcase--predicate-kinds))))
    (when (and left right)
      (while (and left (not (memq (car left) right))) (setq left (cdr left)))
      (null left))))

(defun pcase--literal (pattern)
  ;; Wrap a literal so nil remains distinguishable from a nonliteral pattern.
  (cond ((eq (car-safe pattern) 'quote) (list (cadr pattern)))
        ((or (null pattern) (keywordp pattern) (numberp pattern)
             (characterp pattern) (stringp pattern)) (list pattern))))

(defun pcase--literal-set (pattern)
  (if (not (eq (car-safe pattern) 'or)) (pcase--literal pattern)
    (let ((parts (cdr pattern)) literal values)
      (while (and parts (setq literal (pcase--literal (car parts))))
        (push (car literal) values)
        (setq parts (cdr parts)))
      (unless parts (nreverse values)))))

(defun pcase--literal-test (values input)
  ;; GNU characters are integers. Normalize native characters on both
  ;; sides when a literal could match one.
  (let ((op 'memq) constants codes)
    (dolist (value values)
      (when (characterp value) (setq value (char-int value)))
      (when (integerp value) (setq codes t))
      (cond ((numberp value) (when (eq op 'memq) (setq op 'memql)))
            ((not (symbolp value)) (setq op 'member)))
      (push value constants))
    (when codes
      (setq input (list 'if (list 'and (list 'not (list 'integerp input))
                                  (list 'characterp input))
                        (list 'char-int input) input)))
    (if (cdr constants)
        (list op input (list 'quote (nreverse constants)))
      (list 'equal input (list 'quote (car constants))))))

(defvar pcase--targets nil)

(defun pcase--record-target (name)
  (when (and pcase--targets (not (memq name (cdr pcase--targets))))
    (setcdr pcase--targets (cons name (cdr pcase--targets)))))

(defun pcase--alternatives (patterns input rest names success)
  ;; A later guard may reject one alternative. Bind the other alternatives'
  ;; variables to nil only on success, leaving outer bindings visible to
  ;; the predicates. The same union is the set of stores for pcase-setq.
  (let* ((done (make-symbol "alternative"))
         (matched (list 'throw (list 'quote done) success))
         branches exits targets)
    (dolist (part patterns)
      (let ((pcase--targets (list 'list)) (exit (list 'let nil matched)))
        (push (pcase--compile (cons (cons part input) rest) names exit t) branches)
        (push (cons exit (cdr pcase--targets)) exits)
        (dolist (name (cdr pcase--targets))
          (unless (memq name targets) (push name targets)))))
    (dolist (name targets)
      (pcase--record-target name)
      (dolist (exit exits)
        (unless (memq name (cdr exit))
          (setcar (cdar exit) (cons name (cadar exit))))))
    (cons 'catch (cons (list 'quote done) (nreverse branches)))))

(defun pcase--compile (pending names success check)
  (if (null pending) success
    (let* ((pattern (caar pending))
           (input (cdar pending))
           (op (car-safe pattern))
           (rest (cdr pending))
           bindings test literal)
      (cond
       ((memq pattern '(_ t)))
       ((setq literal (pcase--literal pattern))
        (setq test (pcase--literal-test literal input)))
       ((symbolp pattern)
        (if (memq pattern names)
            (setq test (list 'equal pattern input))
          (pcase--record-target pattern)
          (push pattern names)
          (push (list pattern input) bindings)))
       ((memq op '(backquote \`))
        (push (cons (pcase--template (cadr pattern)) input) rest))
       ((eq op 'bq-list*)
        ;; The editor's backquote expander can lower a dotted pattern
        ;; before a surrounding macro hands it to pcase.
        (let* ((parts (reverse (cdr pattern))) (tail (pop parts)))
          (dolist (part parts) (setq tail (list 'pcase--cons part tail)))
          (push (cons tail input) rest)))
       ((eq op 'list)
        (let ((tail '(quote nil)))
          (dolist (element (reverse (cdr pattern)))
            (setq tail (list 'pcase--cons element tail)))
          (push (cons tail input) rest)))
       ((eq op 'pcase--vector)
        (let ((i (length (cdr pattern))))
          (setq test (list 'and (list 'vectorp input)
                           (list '= (list 'length input) i)))
          (dolist (part (reverse (cdr pattern)))
            (setq i (1- i))
            (unless (memq part '(_ t))
              (let ((slot (make-symbol "element")))
                (push (list slot (list 'aref input i)) bindings)
                (push (cons part slot) rest))))))
       ((eq op 'pcase--cons)
        (let ((head (make-symbol "head")) (tail (make-symbol "tail")))
          (setq test (list 'consp input))
          (unless (or (memq (nth 2 pattern) '(_ t))
                      (and (not check) (eq (car-safe (nth 2 pattern)) 'quote)))
            (push (list tail (list (if check 'cdr 'cdr-safe) input)) bindings)
            (push (cons (nth 2 pattern) tail) rest))
          (unless (or (memq (cadr pattern) '(_ t))
                      (and (not check) (eq (car-safe (cadr pattern)) 'quote)))
            (push (list head (list (if check 'car 'car-safe) input)) bindings)
            (push (cons (cadr pattern) head) rest))))
       ((eq op 'and)
        (let (previous)
          (dolist (part (reverse (cdr pattern)))
            (let ((pred (and (eq (car-safe part) 'pred) (cadr part))))
              (when (and check (pcase--mutually-exclusive-p pred previous))
                (setq rest nil success nil))
              (push (cons part input) rest)
              (setq previous pred)))))
       ((eq op 'or)
        (let ((constants (pcase--literal-set pattern)))
          (if constants
              (setq test (pcase--literal-test constants input))
            (setq success (pcase--alternatives (cdr pattern) input rest names success)
                  rest nil))))
       ((eq op 'guard) (setq test (or (cadr pattern) ''nil)))
       ((eq op 'let)
        ;; Unlike app, the expression is independent of the input. Earlier
        ;; pattern bindings are in scope and it must run only once.
        (unless (= (length pattern) 3) (error "Invalid pcase let: %S" pattern))
        (let ((value (make-symbol "value")))
          (push (list value (nth 2 pattern)) bindings)
          (push (cons (cadr pattern) value) rest)))
       ((eq op 'cl-type)
        (unless (= (length pattern) 2) (error "Invalid cl-type pattern %S" pattern))
        (setq test (list 'cl-typep input (list 'quote (cadr pattern)))))
       ((eq op 'pred) (setq test (pcase--call (cadr pattern) input)))
       ((eq op 'app)
        (let ((result (make-symbol "result")))
          (push (list result (pcase--call (cadr pattern) input)) bindings)
          (push (cons (nth 2 pattern) result) rest)))
       ((and (symbolp op) (get op 'pcase-macroexpander))
        (push (cons (apply (get op 'pcase-macroexpander) (cdr pattern)) input) rest))
       (t (error "Unsupported pcase pattern %S" pattern)))
      (let ((next (pcase--compile rest names success check)))
        (when bindings (setq next (list 'let bindings next)))
        (if (and check test) (list 'if test next) next)))))

;;;###autoload
(defmacro pcase (expression &rest cases)
  "Evaluate EXPRESSION once and run the first matching clause in CASES.
Supports literals, bindings, backquoted conses and vectors, and, or, guard, let, pred and app."
  (let ((input (make-symbol "input")) (done (make-symbol "matched"))
        clauses covered all-cons)
    (while cases
      (let* ((clause (pop cases)) (pattern (car clause))
             (constants (pcase--literal-set pattern))
             (body (list 'throw (list 'quote done) (macroexp-progn (cdr clause)))))
        (cond
         (constants
          (let (remaining)
            (dolist (value constants)
              (unless (or (member value covered) (and all-cons (consp value)))
                (push value remaining)
                (push value covered)))
            (when remaining
              (push (list 'if (pcase--literal-test (nreverse remaining) input) body)
                    clauses))))
         (t
          (when (memq (car-safe pattern) '(backquote \`))
            (setq pattern (pcase--template (cadr pattern))))
          (push (pcase--compile (list (cons pattern input)) nil body t) clauses)
          (cond ((symbolp pattern) (setq cases nil))
                ((or (equal pattern '(pred consp))
                     (equal pattern '(pcase--cons _ _))) (setq all-cons t))
                ;; An arbitrary predicate could modify a mutable value.
                (t (setq covered nil)))))))
    (list 'let (list (list input expression))
          (cons 'catch (cons (list 'quote done) (nreverse clauses))))))

;;;###autoload
(defmacro pcase-exhaustive (expression &rest cases)
  "Like pcase, signaling an error when none of CASES matches."
  (cons 'pcase (cons expression
                     (append cases '((_ (error "No matching pcase clause")))))))

;;;###autoload
(defmacro pcase-let (bindings &rest body)
  "Bind patterns in parallel, assuming their inputs match, then run BODY."
  (let (inputs pending)
    (dolist (binding bindings)
      (let ((input (make-symbol "input")))
        (push (list input (cadr binding)) inputs)
        (push (cons (car binding) input) pending)))
    (list 'let (nreverse inputs)
          (pcase--compile (nreverse pending) nil (macroexp-progn body) nil))))

(defun pcase--assignment (pattern expression)
  ;; Destructure using the same lowering as pcase-let. Save the values
  ;; before leaving its scope so the writes reach the original bindings.
  (let* ((input (make-symbol "input")) (values (make-symbol "values"))
         (pcase--targets (list 'list))
         (match (pcase--compile (list (cons pattern input)) nil pcase--targets nil))
         stores)
    (dolist (name (cdr pcase--targets))
      (push (list 'setq name (list 'pop values)) stores))
    (cons 'let* (cons (list (list input expression) (list values match))
                      (nconc (nreverse stores) (list input))))))

;;;###autoload
(defmacro pcase-setq (&rest pairs)
  "Destructure and assign each PATTERN EXPRESSION pair in order."
  (if (not (zerop (logand (length pairs) 1)))
      (list 'signal ''wrong-number-of-arguments (list 'list ''pcase-setq (length pairs)))
    (let (assignments)
      (while pairs
        (push (pcase--assignment (car pairs) (cadr pairs)) assignments)
        (setq pairs (cddr pairs)))
      (macroexp-progn (nreverse assignments)))))

;;;###autoload
(defmacro pcase-let* (bindings &rest body)
  "Bind patterns sequentially, assuming their inputs match, then run BODY."
  (let ((code (macroexp-progn body)))
    (dolist (binding (reverse bindings))
      (setq code (list 'pcase-let (list binding) code)))
    code))

;;;###autoload
(defmacro pcase-dolist (spec &rest body)
  "For each element of LIST in (PATTERN LIST), bind PATTERN and run BODY.
The list expression is evaluated once.  Each iteration destructures a
fresh element as in `pcase-let'."
  (let ((item (make-symbol "element")))
    (list 'dolist (cons item (cdr spec))
          (cons 'pcase-let (cons (list (list (car spec) item)) body)))))

;;;###autoload
(defmacro pcase-lambda (arguments &rest body)
  "Make a function whose ARGUMENTS may include destructuring patterns."
  (let (params bindings)
    (dolist (arg arguments)
      (if (symbolp arg)
          (push arg params)
        (let ((input (make-symbol "arg")))
          (push input params)
          (push (list arg input) bindings))))
    (list 'function
          (list 'lambda (nreverse params)
                (cons 'pcase-let* (cons (nreverse bindings) body))))))

(put 'pcase 'lisp-indent-function 1)
(put 'pcase-defmacro 'lisp-indent-function 2)
(put 'pcase-let 'lisp-indent-function 1)
(put 'pcase-let* 'lisp-indent-function 1)
(put 'pcase-dolist 'lisp-indent-function 1)
(put 'pcase-lambda 'lisp-indent-function 'defun)
(provide 'pcase)
;;; pcase.el ends here
