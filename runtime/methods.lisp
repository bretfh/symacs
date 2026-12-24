;;;; methods.lisp --- Generic functions and method combination
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; A method carries its qualifiers, specializers, callable and key policy. Order
;; applicable methods by the first differing specializer in the
;; generic function's argument precedence order (normally left to right).
(defun sxcl--rank (spec arg)
  (if (consp spec)
      (when (eql (cadr spec) arg) -1)
    (let* ((name (sxcl--class-key (class-of arg))) (order (elisp:get name 'sxcl-cpl)) (index 0))
      (when elisp:sxcl--build-watch (sxcl--note-class-use name))
      (while order
        (when (eq (car order) spec) (return-from sxcl--rank index))
        (incf index)
        (setq order (cdr order)))
      nil)))

(defun sxcl--more-specific (a b)
  (let ((left (car a)) (right (car b)))
    (while left
      (unless (= (car left) (car right))
        (return-from sxcl--more-specific (< (car left) (car right))))
      (setq left (cdr left) right (cdr right)))
    nil))

(defun sxcl--applicable (name args)
  (let ((matches nil) (order (elisp:get name 'sxcl-precedence)))
    (dolist (method (elisp:get name 'sxcl-methods))
      (let ((ranks (mapcar #'sxcl--rank (aref (sxcl--method-data method) 1) args)))
        (unless (memq nil ranks)
          ;; Only comparisons are reordered. A method always sees the
          ;; original arguments, including its unspecialized tail.
          (when order
            (setq ranks (mapcar (lambda (index) (nth index ranks)) order)))
          (push (cons ranks method) matches))))
    (mapcar #'cdr (elisp:sort* matches #'sxcl--more-specific))))

;; Most readers, writers and initialization methods depend on just
;; one argument. Key those lookups by the *actual precedence list*.
;; Installing a class publishes a new list for every affected subclass.
;; A weak key never keeps a retired hierarchy or an argument alive.
(defun sxcl--dispatch-cache (name)
  (let ((axis nil))
    (dolist (method (elisp:get name 'sxcl-methods))
      (let ((index 0))
        (dolist (spec (aref (sxcl--method-data method) 1))
          (unless (eq spec t)
            (when (or (consp spec) (and axis (/= index axis)))
              (return-from sxcl--dispatch-cache :general))
            (setq axis index))
          (incf index))))
    (if axis (cons axis (make-hash-table :test 'eq :weakness 'key))
      ;; With no specializers there is nothing to rank after the first call.
      (cons nil nil))))

(defun sxcl--dispatch-methods (name args)
  ;; Expansion must still record every class consulted, even on a hit.
  (when elisp:sxcl--build-watch (return-from sxcl--dispatch-methods (sxcl--applicable name args)))
  (let ((cache (or (elisp:get name 'sxcl-dispatch-cache)
                   (put name 'sxcl-dispatch-cache (sxcl--dispatch-cache name)))))
    (cond ((eq cache :general) (sxcl--applicable name args))
          ((null (car cache))
           (or (cdr cache) (setcdr cache (sxcl--applicable name args))))
          (t
           (let* ((arg (nth (car cache) args))
                  (key (elisp:get (sxcl--class-key (class-of arg)) 'sxcl-cpl)))
             (or (elisp:gethash key (cdr cache))
                 (elisp:puthash key (sxcl--applicable name args) (cdr cache))))))))

(defun sxcl--qualified (methods qualifier)
  (let ((group nil))
    (dolist (method methods (nreverse group))
      (let ((keys (aref (sxcl--method-data method) 0)))
        (when (and (eq (car keys) qualifier) (null (cdr keys)))
          (push method group))))))

;; NIL denotes no &key section. (ALLOW . KEYS) represents an explicit
;; &key even when the set is empty. Each method keeps its own policy.
(defun sxcl--check-method-keys (name generic method)
  (when (and generic method (not (car method)))
    (dolist (key (cdr generic))
      (unless (memq key (cdr method))
        (error "Method of %S does not accept %S" name key)))))

(defun sxcl--validate-keys (args keys allow)
  ;; Dispatch checks names without binding values. The ordinary lambda
  ;; list parser handles errors and leftmost :allow-other-keys semantics.
  (let ((tail args))
    (while tail
      (unless (and (consp tail) (consp (cdr tail)) (symbolp (car tail))
                   (or allow (memq (car tail) keys)))
        (return-from sxcl--validate-keys (sxcl--keywords args keys allow)))
      (setq tail (cddr tail)))))

(defun sxcl--check-keywords (name args methods)
  (let ((shape (elisp:get name 'sxcl-method-shape)))
    (when (caddr shape)
      (let ((tail (nthcdr (+ (car shape) (cadr shape)) args))
            (policy (elisp:get name 'sxcl-generic-keys)))
        (when tail
          (unless (car policy)
            (dolist (method methods)
              (let ((more (aref (sxcl--method-data method) 3)))
                (when more
                  (setq policy (cons (car more) (append (cdr more) (cdr policy))))
                  (when (car policy) (return))))))
          (when policy (sxcl--validate-keys tail (cdr policy) (car policy))))))))

(defun sxcl--method-params (params policy)
  ;; Check names once at dispatch. Let each method bind just its keys
  ;; without adding anything to the original &rest list.
  (if (or (not policy) (car policy)) params
    (let ((prefix nil))
      (while (and params (not (eq (car params) '&aux)))
        (push (pop params) prefix))
      (append (nreverse prefix) (cons '&allow-other-keys params)))))

(defvar sxcl--next-methods nil)

(defun sxcl--run-chain (name all chain args fallback)
  (if chain
      (let ((next (when (or (cdr chain) fallback)
                    (lambda (replacement)
                      (unless (eq args replacement)
                        (sxcl--check-call name replacement)
                        (sxcl--check-keywords name replacement all)
                        (unless (equal all (sxcl--applicable name replacement))
                          (error "Changed applicable methods for %S" name)))
                      (sxcl--run-chain name all (cdr chain) replacement fallback)))))
        (let ((sxcl--next-methods (cdr chain)))
          (funcall (aref (sxcl--method-data (car chain)) 2) next args (elisp:get name 'sxcl-generic) (car chain))))
    (funcall fallback args)))

(defun sxcl--check-call (name args)
  (let* ((shape (elisp:get name 'sxcl-method-shape))
         ;; A generic created without a lambda list learns it from
         ;; the first method. Before then it has no applicable methods.
         (extra (and shape (- (length args) (car shape)))))
    (when (and shape (or (< extra 0) (and (not (caddr shape)) (> extra (cadr shape)))))
      (error 'sxcl-argument-error :format-control "Wrong argument count for %S"
             :format-arguments (list name)))))

;; Long form. The builder runs with actual method objects and returns a
;; form. Only its resulting function runs on the generic's argument list.
(defvar sxcl--combining nil)
(defvar sxcl--effective-methods nil)

(defun sxcl--install-combiner (name info)
  (sxcl--check-definition name)
  (sxcl--record-binding :combination name info)
  (sxcl--remember-definition info nil)
  (put name 'sxcl-combiner info)
  name)

(defun sxcl--long-combination-p (option)
  (and option (eq (car (elisp:get (car option) 'sxcl-combiner)) :long)))

(defun method-combination-error (control &rest args)
  (error "Method combination for %S: %s" sxcl--combining (apply #'format nil control args)))

(defun invalid-method-error (method control &rest args)
  (method-combination-error "Invalid method ~S ~S: ~A"
                            (aref (sxcl--method-data method) 0) (aref (sxcl--method-data method) 1) (apply #'format nil control args)))

(defun sxcl--qualifiers-match (pattern keys)
  (cond ((eq pattern '*) t)
        ((null pattern) (null keys))
        ((atom pattern) (funcall pattern keys))
        (t (while (and keys (consp pattern))
             (unless (or (eq (car pattern) '*) (equal (car pattern) (car keys)))
               (return-from sxcl--qualifiers-match nil))
             (pop pattern)
             (pop keys))
           (or (eq pattern '*) (and (null keys) (null pattern))))))

(defun sxcl--partition-methods (methods groups)
  ;; Assign a method to the first matching group. Keep the applicable
  ;; list intact for CALL-NEXT-METHOD's replacement argument check.
  (let ((buckets (make-list (length groups))))
    (dolist (method methods)
      (let ((slot buckets))
        (dolist (group groups)
          (when (some (lambda (pattern) (sxcl--qualifiers-match pattern (aref (sxcl--method-data method) 0)))
                      (second group))
            (push method (car slot))
            (return))
          (setq slot (cdr slot)))
        (unless slot (invalid-method-error method "No matching method group"))))
    (let ((slot buckets))
      (dolist (group groups)
        (destructuring-bind (var patterns order required description) group
          (declare (ignore patterns))
          (when (and required (null (car slot)))
            (method-combination-error "Missing required group ~A" (or description var)))
          (case order
            (:most-specific-first (setf (car slot) (nreverse (car slot))))
            (:most-specific-last nil)
            (otherwise (method-combination-error "Invalid order ~S for ~S" order var))))
        (setq slot (cdr slot))))
    buckets))

(defun sxcl--group-form (spec)
  (let ((name (sxcl--variable (pop spec))) (patterns nil)
        (order :most-specific-first) (required nil) (description nil) (seen nil))
    (if (and spec (symbolp (car spec)) (not (memq (car spec) '(nil *))))
        (push (pop spec) patterns)
      (while (and spec (or (listp (car spec)) (eq (car spec) '*)))
        (let ((tail (car spec)))
          (while (consp tail) (setq tail (cdr tail)))
          (unless (or (null tail) (eq tail '*)) (error "Bad qualifier pattern %S" (car spec))))
        (push (pop spec) patterns)))
    (unless patterns (error "Missing qualifier pattern for %S" name))
    (while spec
      (let ((key (pop spec)))
        (when (or (null spec) (memq key seen)) (error "Invalid group option %S" key))
        (push key seen)
        (case key
          (:order (setq order (pop spec)))
          (:required (setq required (pop spec)))
          (:description (setq description (pop spec))
                        (unless (stringp description) (error "Expected a group description")))
          (otherwise (error "Unknown group option %S" key)))))
    `(list ',name ',(nreverse patterns) ,order ,required ,description)))

;; The required, optional and rest sections of :ARGUMENTS correspond
;; separately to those of the generic, even when their lengths differ.
(defun sxcl--positional-arguments (args shape required optional)
  (let* ((n (car shape)) (m (cadr shape)) (rest (nthcdr n args)))
    (append (subseq args 0 (min n required))
            (make-list (max 0 (- required n)))
            (subseq rest 0 (min m optional (length rest))))))

(defun sxcl--argument-plan (params)
  (let ((whole nil) (names nil) (required 0) (optional 0) (mode :required))
    (when (eq (car params) '&whole)
      (pop params)
      (setq whole (sxcl--variable (pop params))))
    (setq params (sxcl--method-params params (nth 3 (sxcl--parameters params))))
    (dolist (item params)
      (case item
        (&optional (setq mode :optional))
        ((&rest &key) (setq mode :tail))
        (&aux (setq mode :aux))
        (&allow-other-keys nil)
        (otherwise
         (case mode (:required (incf required)) (:optional (incf optional)))
         (let ((var (if (consp item) (car item) item)))
           (push (if (consp var) (cadr var) var) names))
         (when (and (consp item) (cddr item)) (push (third item) names)))))
    (let ((split (+ required (if (eq (nth required params) '&optional) (1+ optional) 0))))
      (list whole (nreverse names) (subseq params 0 split) required optional (nthcdr split params)))))

;; :ARGUMENTS observes an already validated generic call. A rest-only
;; generic can receive arbitrary data, even if the combination requests
;; keyword bindings. Preserve the original rest list for the method body.
(defun sxcl--combination-keys (args)
  (let ((pairs nil))
    (while (cdr args)
      (when (symbolp (car args))
        (push (car args) pairs)
        (push (cadr args) pairs))
      (setq args (cddr args)))
    (nreverse pairs)))

(defun sxcl--bind-effective-arguments (plan ids args form)
  (if (null plan) form
    (destructuring-bind (whole names params required optional tail) plan
      (declare (ignore whole))
      ;; An excess optional parameter must never consume the first key.
      (let* ((shape (elisp:get sxcl--combining 'sxcl-method-shape))
             (offset (+ (first shape) (second shape)))
             (input `(sxcl--positional-arguments ,args ',shape ,required ,optional))
             (bindings (append (sxcl--destructure params input)
                               (when tail
                                 (let ((rest `(nthcdr ,offset ,args)))
                                   (if (memq '&key tail)
                                       (append (when (eq (car tail) '&rest)
                                                 (list (list (cadr tail) rest)))
                                               (sxcl--destructure (memq '&key tail)
                                                 `(sxcl--combination-keys ,rest)))
                                     (sxcl--destructure tail
                                       (unless (eq (car tail) '&aux) rest))))))))
        `(multiple-value-bind ,ids (let* ,bindings (values ,@names)) ,form)))))

(defun sxcl--long-form (name options)
  (unless (cdr options) (error "Missing method groups for %S" name))
  (let* ((params (pop options)) (groups (pop options))
         (arg-plan (when (eq (car-safe (car options)) :arguments)
                     (sxcl--argument-plan (cdr (pop options)))))
         (gf (if (eq (car-safe (car options)) :generic-function)
                 (let ((spec (pop options)))
                   (unless (= 2 (length spec)) (error "Bad :generic-function clause"))
                   (sxcl--variable (second spec)))
               (gensym)))
         (methods (gensym)) (args (gensym)) (extra (gensym))
         (ids (mapcar (lambda (x) (declare (ignore x)) (gensym)) (second arg-plan)))
         (doc nil) (decls nil))
    (while (and options (or (eq (car-safe (car options)) 'declare)
                            (and (null doc) (cdr options) (stringp (car options)))))
      (if (stringp (car options)) (setq doc (pop options)) (push (pop options) decls)))
    `(sxcl--install-combiner ',name
       (list :long
         (lambda (,gf ,methods ,args ,extra)
           (apply (lambda ,params
                    ,@(nreverse decls)
                    (destructuring-bind ,(mapcar #'car groups)
                        (sxcl--partition-methods ,methods (list ,@(mapcar #'sxcl--group-form groups)))
                      (let (,@(when (car arg-plan) (list (list (car arg-plan) args)))
                            ,@(mapcar (lambda (var id) (list var (list 'quote id)))
                                      (second arg-plan) ids))
                        (sxcl--bind-effective-arguments
                         ',arg-plan ',ids ,args (block ,name ,@options)))))
                  ,extra))
         ,doc))))

;; CALL-METHOD is local to the generated function. Refer to actual
;; methods by position so the byte compiler never has to copy an editor
;; object, a closure, or the contents of an EQL specializer.
(defun sxcl--method-reference (item methods args)
  (if (and (consp item) (eq (car item) 'make-method) (= (length item) 2))
      (let ((next (gensym)) (gf (gensym)) (self (gensym)))
        `(sxcl--make-method (find-class 'standard-method)
           (sxcl--new-storage 'standard-method)
           (vector nil nil (lambda (,next ,args ,gf ,self)
                             (declare (ignore ,next ,gf ,self))
                             ,(second item)) nil nil nil)))
    (let ((index (position item sxcl--effective-methods :test #'eq)))
      (unless index (method-combination-error "Expected an applicable method, got ~S" item))
      `(nth ,index ,methods))))

(defun sxcl--method-call-form (method next methods args)
  (let ((items (mapcar (lambda (item) (sxcl--method-reference item methods args))
                       (cons method next))))
    `(sxcl--run-chain ',sxcl--combining ,methods (list ,@items) ,args nil)))

(defun sxcl--compile-effective (name combination all info)
  (let* ((sxcl--combining name) (sxcl--effective-methods all)
         (methods (gensym)) (args (gensym))
         (body (if (eq (car info) :long)
                   (funcall (second info) (elisp:get name 'sxcl-generic) all args (cdr combination))
                 ;; A short-form macro or special operator must receive
                 ;; calls as syntax so it can choose which ones to run.
                 (cons (car info) (mapcar (lambda (m) (list 'call-method m)) all)))))
    (compile nil
      `(lambda (,methods ,args)
         (macrolet ((call-method (method &optional next)
                      (sxcl--method-call-form method next ',methods ',args)))
           ,body)))))

(defun sxcl--run-effective (name combination all args)
  ;; Bound retention to the last dispatch. Identity matters for EQL
  ;; methods and freshly evaluated definitions with identical bodies.
  (let* ((info (elisp:get (car combination) 'sxcl-combiner))
         (operator (elisp:get (car info) 'sxcl-macro))
         (entry (elisp:get name 'sxcl-effective)))
    (unless (and (eq info (car entry)) (eq operator (fourth entry))
                 (= (length all) (length (second entry)))
                 (every #'eq all (second entry)))
      (let ((fn (sxcl--compile-effective name combination all info)))
        (setq entry (list info all fn operator))
        (put name 'sxcl-effective entry)))
    (funcall (third entry) all args)))

;; A registered short combination describes the operator on *calls*,
;; not on a precomputed list of results. AND and OR may skip later
;; methods. The final expression can return multiple values.
(dolist (op '(+ and append list max min nconc or progn))
  (put op 'sxcl-combiner (list op (not (memq op '(append list))))))

(defmacro define-method-combination (name &rest options)
  (sxcl--variable name)
  (let ((operator name) (identity nil) (doc nil) (seen nil))
    (when (memq name '(standard + and append list max min nconc or progn))
      (error "Cannot replace built-in method combination %S" name))
    (when (and options (listp (car options)))
      (return-from define-method-combination (sxcl--long-form name options)))
    (while options
      (let ((key (pop options)))
        (unless (and options (keywordp key) (not (memq key seen)))
          (error "Expected short method combination options for %S" name))
        (push key seen)
        (case key
          (:operator (setq operator (sxcl--variable (pop options))))
          (:identity-with-one-argument (setq identity (if (pop options) t nil)))
          (:documentation
           (setq doc (pop options))
           (unless (stringp doc) (error "Expected documentation string")))
          (otherwise (error "Invalid method combination option %S" key)))))
    `(sxcl--install-combiner ',name (list ',operator ,identity ,doc))))

(defun sxcl--check-combination (option)
  (when option
    (let ((name (car option)) (args (cdr option)))
      (cond ((eq name 'standard)
             (when args (error "STANDARD takes no combination options"))
             nil)
            ((and (symbolp name) (sxcl--long-combination-p option)) option)
            ((and (symbolp name) (elisp:get name 'sxcl-combiner))
             (unless (or (null args)
                         (and (not (cdr args))
                              (memq (car args) '(:most-specific-first :most-specific-last))))
               (error "Invalid primary method order %S" args))
             (list name (or (car args) :most-specific-first)))
            (t (error "Unknown method combination %S" name))))))

(defun sxcl--check-qualifier (name combination keys)
  ;; Long combinations classify applicable methods at dispatch, with
  ;; access to the generic's options and the predicate definitions.
  (unless (cond ((null combination)
                 (or (null keys) (and (null (cdr keys)) (memq (car keys) '(:around :before :after)))))
                ((sxcl--long-combination-p combination) t)
                (t (and (null (cdr keys))
                        (or (eq (car keys) :around) (eq (car keys) (car combination))))))
    (error "Method qualifiers %S are invalid for %S" keys name)))

(defun sxcl--combined-call (method generic args)
  (funcall (aref (sxcl--method-data method) 2) nil args generic method))

(defun sxcl--combine-primary (combination primary generic args)
  (let* ((info (elisp:get (car combination) 'sxcl-combiner))
         (op (car info))
         (chain (if (eq (cadr combination) :most-specific-last)
                    (reverse primary) primary)))
    (cond ((and (not (cdr chain)) (cadr info))
           (sxcl--combined-call (car chain) generic args))
          ((memq op '(and or progn))
           (while (cdr chain)
             (let ((value (sxcl--combined-call (pop chain) generic args)))
               (when (or (and (eq op 'and) (not value))
                         (and (eq op 'or) value))
                 (return-from sxcl--combine-primary value))))
           (sxcl--combined-call (car chain) generic args))
          ((or (elisp:get op 'sxcl-macro) (special-operator-p op))
           (sxcl--run-effective (sxcl--generic-name generic) combination chain args))
          (t
           (let ((results nil))
             (dolist (method chain)
               (push (sxcl--combined-call method generic args) results))
             (apply (fdefinition op) (nreverse results)))))))

(defun sxcl--dispatch (name args)
  (let ((discriminator (elisp:get name 'sxcl-discriminator)))
    (when discriminator (return-from sxcl--dispatch (apply discriminator args))))
  (sxcl--check-call name args)
  (let* ((all (sxcl--dispatch-methods name args))
         (combination (elisp:get name 'sxcl-combination))
         (generic (elisp:get name 'sxcl-generic)))
    (sxcl--check-keywords name args all)
    (unless all (return-from sxcl--dispatch (apply #'no-applicable-method generic args)))
    ;; A lone primary has no continuation or qualifier groups to build.
    (when (and (not combination) (not (cdr all)) (not (aref (sxcl--method-data (car all)) 0)))
      (return-from sxcl--dispatch (funcall (aref (sxcl--method-data (car all)) 2) nil args generic (car all))))
    (when combination
      (let ((info (elisp:get (car combination) 'sxcl-combiner)))
        (unless info (error "Undefined method combination %S" (car combination)))
        (when elisp:sxcl--observed-macros
          (sxcl--observe-expander (car combination) info :combination))))
    (when (sxcl--long-combination-p combination)
      (return-from sxcl--dispatch (sxcl--run-effective name combination all args)))
    ;; A short combination can reject a method only when it participates.
    (when combination
      (dolist (method all)
        (sxcl--check-qualifier name combination (aref (sxcl--method-data method) 0))))
    (let ((primary (sxcl--qualified all (car combination)))
          (around (sxcl--qualified all :around))
          (before (unless combination (sxcl--qualified all :before)))
          (after (unless combination (reverse (sxcl--qualified all :after)))))
      (unless primary (error "No applicable primary method for %S" name))
      (sxcl--run-chain
       name all around args
       (lambda (actual)
         (if combination (sxcl--combine-primary combination primary generic actual)
           (progn
             (dolist (method before) (sxcl--combined-call method generic actual))
             (multiple-value-prog1
                 (sxcl--run-chain name all primary actual nil)
               (dolist (method after) (sxcl--combined-call method generic actual))))))))))

(defun sxcl--check-generic (name shape &optional redefine)
  (let ((prior (elisp:get name 'sxcl-generic)))
    (cond
     ((and prior (fboundp name) (eq prior (elisp:symbol-function name)))
      (unless (or (null shape) (null (elisp:get name 'sxcl-method-shape))
                  (and redefine
                       (or (not (elisp:get name 'sxcl-methods))
                           (and (eq redefine t)
                                (every (lambda (method)
                                         (memq method (elisp:get name 'sxcl-inline-methods)))
                                       (elisp:get name 'sxcl-methods)))))
                  (equal shape (elisp:get name 'sxcl-method-shape)))
        (elisp:sxcl--program-error "Incongruent parameters for %S" name))
      prior)
     ((fboundp name) (elisp:sxcl--program-error "Ordinary function already defined for %S" name)))))

(defun sxcl--meta-class-key (class base)
  (let ((key (sxcl--class-key (if (symbolp class) (find-class class) class))))
    (unless (memq base (elisp:get key 'sxcl-cpl))
      (error "Expected a subclass of %S, got %S" base class))
    key))

(defun sxcl--ensure-generic (name shape params fn explicit policy &optional option generic-class method-class)
  (let* ((prior (sxcl--check-generic name shape explicit))
         (learn (and prior shape (not (elisp:get name 'sxcl-method-shape))))
         (combination (if option (sxcl--check-combination option)
                        (and prior (elisp:get name 'sxcl-combination)))))
    (when (or explicit (not prior)) (sxcl--check-definition name))
    (when generic-class
      (setq generic-class (sxcl--meta-class-key generic-class 'standard-generic-function)))
    (when method-class
      (setq method-class (sxcl--meta-class-key method-class 'standard-method)))
    (when (and prior explicit)
      ;; Previous inline methods will be removed by this DEFGENERIC.
      (dolist (method (elisp:get name 'sxcl-methods))
        (unless (and (eq explicit t) (memq method (elisp:get name 'sxcl-inline-methods)))
          (unless (equal combination (elisp:get name 'sxcl-combination))
            (sxcl--check-qualifier name combination (aref (sxcl--method-data method) 0)))
          (sxcl--check-method-keys name policy (aref (sxcl--method-data method) 3)))))
    (when (and elisp:sxcl--generation-files (or explicit learn (not prior)))
      (sxcl--touch-clos :name name)
      (when explicit (sxcl--index-definition :generic (sxcl--build-label name))))
    (when (and prior (or explicit learn))
      (if (eq explicit :ensure)
          (elisp:puthash prior (cons params (cdr (sxcl-definition prior))) sxcl--definitions)
        (sxcl--remember-definition prior params)))
    ;; Install native instance state on the callable itself. The standard
    ;; root has no user slots and bootstraps INITIALIZE-INSTANCE.
    (unless prior
      (unless generic-class (setq generic-class 'standard-generic-function))
      (sxcl--initialize-generic fn (find-class generic-class) (sxcl--new-storage generic-class))
      (unless (eq generic-class 'standard-generic-function)
        (apply #'initialize-instance fn
               (sxcl--default-initargs generic-class (list :name name :lambda-list params))))
      (sxcl--define-function name fn params nil t)
      (put name 'sxcl-methods nil)
      (put name 'sxcl-precedence nil)
      (put name 'sxcl-inline-methods nil)
      (put name 'sxcl-generic fn)
      (elisp:puthash fn name sxcl--generic-names))
    (when (and prior generic-class (not (eq (class-of prior) (find-class generic-class))))
      (sxcl--change-class prior (find-class generic-class) nil))
    (when (or method-class (not prior))
      (put name 'sxcl-method-class (or method-class 'standard-method)))
    (when (and explicit elisp:sxcl--generation-files)
      (sxcl--watch-clos :generic name (or prior fn)))
    (when (or explicit learn (not prior))
      (put name 'sxcl-method-shape shape)
      (put name 'sxcl-dispatch-cache nil)
      (put name 'sxcl-effective nil)
      (put name 'sxcl-combination combination)
      ;; An implicit generic inherits &key, never the first method's keys.
      (put name 'sxcl-generic-keys (if explicit policy (and policy (list nil)))))
    (when (and sxcl--mop-ready (or explicit (not prior)))
      (sxcl--refresh-generic name)
      (when prior (sxcl--notify-dependents prior :lambda-list params)))
    (or prior fn)))

(defun sxcl--same-specializers (left right)
  ;; Distinct strings and conses can be EQUAL without being EQL.
  (while (and left right)
    (let ((a (pop left)) (b (pop right)))
      (unless (or (eq a b) (and (consp a) (consp b) (eql (cadr a) (cadr b))))
        (return-from sxcl--same-specializers nil))))
  (and (null left) (null right)))

;; A generic is the callable installed in the function cell. The weak
;; index lets the inspector and CLOS operations recover its dispatch table.
(defun sxcl--generic-name (generic)
  (let ((name (elisp:gethash generic sxcl--generic-names)))
    (unless (and name (eq generic (elisp:get name 'sxcl-generic)))
      (error "Expected a live generic function"))
    name))

(defun sxcl--detach-method (name method)
  (when (eq name (aref (sxcl--method-data method) 5))
    (when elisp:sxcl--generation-files
      (sxcl--touch-clos :name name)
      (sxcl--touch-clos :method method))
    (put name 'sxcl-dispatch-cache nil)
    (put name 'sxcl-effective nil)
    (put name 'sxcl-methods (delq method (elisp:get name 'sxcl-methods)))
    (setf (aref (sxcl--method-data method) 5) nil)
    (when sxcl--mop-ready
      (sxcl--link-specializers method #'mop:remove-direct-method)
      (sxcl--refresh-generic name)
      (sxcl--notify-dependents (elisp:get name 'sxcl-generic) 'remove-method method))))

(defun sxcl--attach-method (name method &optional definition)
  ;; Validate before detaching the old definition. A replaced method
  ;; remains a valid, independent object, possibly held by a debugger.
  (when (aref (sxcl--method-data method) 5) (error "Method already belongs to %S" (aref (sxcl--method-data method) 5)))
  (unless (or (null (elisp:get name 'sxcl-method-shape))
              (equal (aref (sxcl--method-data method) 4) (elisp:get name 'sxcl-method-shape)))
    (error "Incongruent method for %S" name))
  (unless (elisp:get name 'sxcl-combination)
    (sxcl--check-qualifier name nil (aref (sxcl--method-data method) 0)))
  (sxcl--check-method-keys name (elisp:get name 'sxcl-generic-keys) (aref (sxcl--method-data method) 3))
  (let ((prior (dolist (old (elisp:get name 'sxcl-methods))
                 (when (and (equal (aref (sxcl--method-data old) 0) (aref (sxcl--method-data method) 0))
                            (sxcl--same-specializers (aref (sxcl--method-data old) 1) (aref (sxcl--method-data method) 1)))
                   (return old)))))
    (when elisp:sxcl--generation-files
      (sxcl--touch-clos :name name)
      (sxcl--touch-clos :method method)
      (when definition (sxcl--record-method name method prior)))
    (when prior
      (when (and definition (not elisp:sxcl--generation-files) elisp:sxcl--origin)
        (sxcl--replace-installed-method name method prior))
      (sxcl--detach-method name prior)))
  (put name 'sxcl-dispatch-cache nil)
  (put name 'sxcl-effective nil)
  (unless (elisp:get name 'sxcl-method-shape)
    (put name 'sxcl-method-shape (aref (sxcl--method-data method) 4)))
  (setf (aref (sxcl--method-data method) 5) name)
  (put name 'sxcl-methods (cons method (elisp:get name 'sxcl-methods)))
  (when sxcl--mop-ready
    (sxcl--link-specializers method #'mop:add-direct-method)
    (sxcl--refresh-generic name)
    (sxcl--notify-dependents (elisp:get name 'sxcl-generic) 'add-method method))
  method)

(defun sxcl--register-method (name qualifier specs policy fn &optional doc parameters public-fn initargs)
  (setq specs (mapcar (lambda (spec)
                        (if (consp spec) spec (sxcl--class-key (find-class spec))))
                      specs))
  ;; Older units pass one symbol, with :PRIMARY for an empty list.
  (let* ((keys (cond ((listp qualifier) qualifier)
                     ((eq qualifier :primary) nil)
                     (t (list qualifier))))
         (accessor (when (and sxcl--mop-ready sxcl--accessor-owner)
                     (sxcl--accessor-spec name sxcl--accessor-owner (length specs))))
         (key (or (car accessor) (elisp:get name 'sxcl-method-class)))
         (method (sxcl--make-method (find-class key) (sxcl--new-storage key)
                   (vector keys specs (if public-fn (sxcl--adapt-method-function public-fn) fn)
                           policy (elisp:get name 'sxcl-method-shape) nil parameters public-fn))))
    (unless (eq key 'standard-method)
      (apply #'initialize-instance method
             (sxcl--default-initargs key
               (append initargs (when accessor (list :slot-definition (cdr accessor)))
                       (list :qualifiers keys :specializers (mapcar (lambda (spec)
                      (if sxcl--mop-ready (sxcl--specializer-object spec)
                        (if (consp spec) spec (find-class spec)))) specs) :lambda-list parameters :function (or public-fn fn))))))
    (when doc (elisp:puthash method doc sxcl--function-docs))
    (sxcl--remember-definition method nil)
    (sxcl--attach-method name method t)))

;; The live generic's shape controls argument checking and method congruence.
(defun sxcl--generic-shape (vars tail genericp)
  "Count required and optional arguments and record whether a tail is allowed."
  (let ((optional 0))
    (when (eq (car tail) '&optional)
      (pop tail)
      (while (and tail (not (sxcl--method-keyword (car tail))))
        (let ((var (pop tail)))
          ;; Only methods may supply initforms or supplied-p parameters.
          (when genericp (sxcl--variable var)))
        (incf optional)))
    (when (and tail (not (memq (car tail) '(&rest &key &aux))))
      (error "Unexpected generic parameter %S" (car tail)))
    (list (length vars) optional (if (memq (car tail) '(&rest &key)) t nil))))

(defun sxcl--generic-policy (vars tail genericp)
  ;; Reuse the ordinary lambda-list parser for keyword aliases, duplicate
  ;; names and grammar. Generic lambda lists cannot prescribe defaults.
  (let ((policy (nth 3 (sxcl--parameters (append vars tail)))))
    (when genericp
      (when (memq '&aux tail) (error "Unexpected &aux in generic lambda list"))
      (dolist (spec (cdr (memq '&key tail)))
        (when (and (consp spec) (or (cdr spec) (not (consp (car spec)))))
          (error "Invalid generic keyword parameter %S" spec))))
    policy))

(defun sxcl--generic-form (name vars tail doc genericp policy &optional combination generic-class method-class)
  ;; Keep the entry point stable when an empty generic changes arity.
  ;; Dispatch checks the current shape before selecting any methods.
  (let ((args (gensym)) (shape (sxcl--generic-shape vars tail genericp)))
    `(sxcl--ensure-generic ',name ',shape ',(append vars tail)
       (lambda (&rest ,args) ,@(if doc (list doc) nil) (sxcl--dispatch ',name ,args))
       ,genericp ',policy ',combination ',generic-class ',method-class)))

(defun sxcl--method-keyword (name)
  (and (symbolp name) (string-match "^&" (symbol-name name))))

(defun sxcl--inline-methods (name methods)
  ;; Discard the previous inline methods by identity. Independently
  ;; replaced methods have their own records and remain installed.
  (dolist (old (elisp:get name 'sxcl-inline-methods))
    (sxcl--detach-method name old))
  (put name 'sxcl-inline-methods methods)
  (elisp:get name 'sxcl-generic))

(defun sxcl--argument-precedence (vars order)
  "Check a permutation of required arguments and lower it to positions."
  (let ((remaining (copy-sequence vars)) (indices nil))
    (dolist (var order)
      (unless (memq var remaining)
        (elisp:sxcl--program-error "Duplicate or unknown generic argument %S" var))
      (push (- (length vars) (length (memq var vars))) indices)
      (setq remaining (delq var remaining)))
    (when remaining (elisp:sxcl--program-error "Missing generic arguments %S" remaining))
    (unless (equal order vars) (nreverse indices))))

(defun sxcl--generic-declarations (specs)
  (dolist (spec specs)
    (unless (and (consp spec) (eq (car spec) 'optimize))
      (error "Unsupported generic function declaration %S" spec))))

(defun ensure-generic-function (function &rest args)
  (if sxcl--mop-ready
      (apply #'mop:ensure-generic-function-using-class
             (elisp:get (sxcl--function-name function) 'sxcl-generic) function args)
    (apply #'sxcl--ensure-named-generic function args)))

(defun sxcl--ensure-named-generic (function &key (lambda-list nil supplied)
                                 (argument-precedence-order nil orderp)
                                 (documentation nil docp) (declare nil declarations-p) environment
                                 (method-class nil methodp)
                                 (generic-function-class nil classp)
                                 (method-combination nil combinationp))
  "Create or update a generic, retaining its identity and installed methods."
  (declare (ignore environment))
  (when (and methodp (null method-class)) (error "Missing method class"))
  (when (and classp (null generic-function-class)) (error "Missing generic function class"))
  (sxcl--generic-declarations declare)
  (when (and documentation (not (stringp documentation)))
    (error "Expected generic function documentation"))
  (let* ((name (sxcl--function-name function))
         (prior (sxcl--check-generic name nil))
         (params (if supplied lambda-list (and prior (car (sxcl-definition prior)))))
         (tail params) (vars nil)
         (option (when combinationp
                   (unless (typep method-combination 'method-combination)
                     (error "Expected a method combination object"))
                   (slot-value method-combination 'sxcl--options))))
    (when (and prior (not (or supplied orderp docp declarations-p combinationp classp methodp)))
      (return-from sxcl--ensure-named-generic prior))
    (while (and tail (not (sxcl--method-keyword (car tail))))
      (push (sxcl--variable (pop tail)) vars))
    (setq vars (nreverse vars))
    (let* ((shape (if supplied (sxcl--generic-shape vars tail t)
                    (and prior (elisp:get name 'sxcl-method-shape))))
           (policy (if supplied (sxcl--generic-policy vars tail t)
                     (and prior (elisp:get name 'sxcl-generic-keys))))
           (order (if orderp (sxcl--argument-precedence vars argument-precedence-order)
                    (and prior (not supplied) (elisp:get name 'sxcl-precedence))))
           (gf (sxcl--ensure-generic name shape params
                 (or prior (lambda (&rest args) (sxcl--dispatch name args)))
                 :ensure policy option generic-function-class method-class)))
      (put name 'sxcl-precedence order)
      (when docp (put name 'sxcl-function-doc documentation))
      (when declarations-p (put name 'sxcl-generic-declarations declare))
      gf)))

(defmacro defgeneric (function params &rest options)
  (let ((name (sxcl--function-name function)) (vars nil) (doc nil) (methods nil)
        (order nil) (combination nil) (generic-class nil) (method-class nil) (declarations nil))
    (while (and params (not (sxcl--method-keyword (car params))))
      (push (sxcl--variable (pop params)) vars))
    (setq vars (nreverse vars))
    (dolist (option options)
      (cond ((eq (car option) :documentation)
             (unless (and (not doc) (= (length option) 2) (stringp (second option)))
               (elisp:sxcl--program-error "Invalid or repeated documentation for %S" name))
             (setq doc (second option)))
            ((eq (car option) 'declare)
             ;; Only OPTIMIZE is portable on the generic itself. Keep the
             ;; hints local rather than proclaiming a global policy.
             (sxcl--generic-declarations (cdr option))
             (setq declarations (append declarations (cdr option))))
            ((eq (car option) :method-class)
             (unless (and (= (length option) 2) (second option) (not method-class))
               (elisp:sxcl--program-error "Invalid or repeated method class for %S" name))
             (setq method-class (second option)))
            ((eq (car option) :generic-function-class)
             (unless (and (= (length option) 2) (second option) (not generic-class))
               (elisp:sxcl--program-error "Invalid or repeated generic function class for %S" name))
             (setq generic-class (second option)))
            ((eq (car option) :argument-precedence-order)
             (when order (elisp:sxcl--program-error "Duplicate :argument-precedence-order for %S" name))
             (setq order option))
            ((eq (car option) :method-combination)
             (when (or combination (not (cdr option)))
               (elisp:sxcl--program-error "Invalid or repeated method combination for %S" name))
             (setq combination (cdr option)))
            ((eq (car option) :method)
             (push `(defmethod ,function ,@(cdr option)) methods))
            (t (elisp:sxcl--program-error "Unsupported generic function option %S" option))))
    `(progn
       ,(sxcl--generic-form name vars params doc t (sxcl--generic-policy vars params t) combination generic-class method-class)
       (put ',name 'sxcl-function-doc ,doc)
       (put ',name 'sxcl-generic-declarations ',declarations)
       ;; An explicit defgeneric resets an omitted order to left-to-right.
       ;; Later defmethod forms must keep the order chosen here.
       (put ',name 'sxcl-precedence ',(when order (sxcl--argument-precedence vars (cdr order))))
       (sxcl--inline-methods ',name (list ,@(nreverse methods))))))

(defmacro defmethod (function &rest forms &environment environment)
  (let* ((name (sxcl--function-name function))
         (block-name (if (consp function) (cadr function) function))
         (qualifiers nil) (params nil)
         (vars nil) (specs nil) (declarations nil) (doc nil) (policy nil)
         (next (gensym)) (args (gensym)) (new (gensym))
         (gf (gensym)) (self (gensym)))
    (while (and forms (not (listp (car forms)))) (push (pop forms) qualifiers))
    (unless forms (error "Missing method parameters for %S" name))
    (setq params (pop forms))
    (while (and params (not (sxcl--method-keyword (car params))))
      (let* ((arg (pop params))
             (spec (if (consp arg) (cadr arg) t)))
        (when (and (consp arg) (/= (length arg) 2)) (error "Invalid parameter %S" arg))
        (push (sxcl--variable (if (consp arg) (car arg) arg)) vars)
        (cond ((symbolp spec) (push (list 'quote spec) specs))
              ((and (eq (car spec) 'eql) (= (length spec) 2))
               (push `(list 'eql ,(cadr spec)) specs))
              (t (error "Bad specializer %S" spec)))))
    (while (or (and (consp (car forms)) (eq (caar forms) 'declare))
               (and (not doc) (cdr forms) (stringp (car forms))))
      (if (stringp (car forms)) (setq doc (pop forms))
        (push (pop forms) declarations)))
    (setq vars (nreverse vars) policy (sxcl--generic-policy vars params nil))
    (let ((generic (and sxcl--mop-ready (elisp:get name 'sxcl-generic))))
      (when (and generic
                 (or (not (eq (class-of generic) (find-class 'standard-generic-function)))
                     (not (eq (elisp:get name 'sxcl-method-class) 'standard-method))))
        (multiple-value-bind (form initargs)
            (mop:make-method-lambda
             generic (mop:class-prototype (mop:generic-function-method-class generic))
             (list* 'lambda (copy-tree (sxcl--method-params (append vars params) policy))
                    (append (reverse declarations) forms)) environment)
          (return-from defmethod
            `(progn
               ,(sxcl--generic-form name vars params nil nil policy)
               (sxcl--register-method ',name ',(nreverse qualifiers) (list ,@(nreverse specs))
                                      ',policy nil ,doc ',(append vars params) ,form ',initargs))))))
    `(progn
       ,(sxcl--generic-form name vars params nil nil policy)
       (sxcl--register-method ',name ',(nreverse qualifiers) (list ,@(nreverse specs)) ',policy
         (lambda (,next ,args ,gf ,self)
           (flet ((next-method-p () (if ,next t nil))
                  (call-next-method (&rest ,new)
                    (if ,next (funcall ,next (or ,new ,args))
                      (apply #'no-next-method ,gf ,self ,new))))
             (apply (lambda ,(sxcl--method-params (append vars params) policy)
                      ,@(nreverse declarations)
                      (block ,block-name ,@forms)) ,args)))
         ,doc ',(append vars params)))))

;; Initargs are local to an operation. A keyword on an applicable
;; INITIALIZE-INSTANCE method does not license it on REINITIALIZE-INSTANCE.
(defun sxcl--check-initargs (object args names calls)
  (when args
    (let ((keys (aref (car (sxcl--current-storage object)) 2)) (allow nil))
      (when (sxcl--class-symbol object)
        (setq keys (list* :name :direct-superclasses :direct-slots :direct-default-initargs :documentation keys)))
      (dolist (call (cons (list 'shared-initialize object names) calls))
        (dolist (method (sxcl--dispatch-methods (car call) (cdr call)))
          (let ((policy (aref (sxcl--method-data method) 3)))
            (when (car policy) (setq allow t))
            (when (cdr policy) (setq keys (append (cdr policy) keys))))))
      (sxcl--validate-keys args keys allow))))

(defgeneric shared-initialize (object names &rest args &key &allow-other-keys))
(defmethod shared-initialize ((object standard-object) names &rest args)
  (sxcl--fill-slots object names args))

(defgeneric initialize-instance (object &rest initargs &key &allow-other-keys))
(defmethod initialize-instance ((object standard-object) &rest initargs)
  (apply #'shared-initialize object t initargs))

(defgeneric reinitialize-instance (object &rest initargs &key &allow-other-keys))
(defmethod reinitialize-instance ((object standard-object) &rest initargs)
  (sxcl--check-initargs object initargs nil (list (list 'reinitialize-instance object)))
  (apply #'shared-initialize object nil initargs))

(defgeneric update-instance-for-redefined-class (object added discarded properties &rest args &key &allow-other-keys))
(defmethod update-instance-for-redefined-class
    ((object standard-object) added discarded properties &rest args)
  (sxcl--check-initargs object args added
    (list (list 'update-instance-for-redefined-class object added discarded properties)))
  (apply #'shared-initialize object added args))

(defgeneric allocate-instance (class &rest args &key &allow-other-keys))
(defmethod allocate-instance ((class standard-class) &rest args)
  (sxcl--blank-instance class args))

(defmethod allocate-instance ((class structure-class) &rest args)
  (sxcl--blank-instance class args))

(defgeneric make-instance (class &rest initargs &key &allow-other-keys))
(defmethod make-instance ((name symbol) &rest initargs)
  (apply #'make-instance (find-class name) initargs))
(defmethod make-instance ((class standard-class) &rest initargs)
  (when (and sxcl--mop-ready (not sxcl--installing-class)
             (memq 'standard-class (elisp:get (sxcl--class-key class) 'sxcl-cpl)))
    (let* ((name (getf initargs :name)) (key (or name (gensym "ANONYMOUS-CLASS-")))
           (options (copy-list initargs)))
      (remf options :name)
      (let ((object (apply #'mop:ensure-class key :metaclass class options)))
        (unless name
          (setf (class-name object) nil)
          (setf (find-class key) nil))
        (return-from make-instance object))))
  (when (and sxcl--mop-ready (memq 'standard-method (elisp:get (sxcl--class-key class) 'sxcl-cpl)))
    (return-from make-instance (sxcl--make-method-instance class initargs)))
  (when (elisp:get (sxcl--class-key class) 'sxcl-incomplete)
    (error "Cannot instantiate incomplete class %S" (sxcl--class-key class)))
  (let* ((args (sxcl--default-initargs (sxcl--class-key class) initargs))
         (object (apply #'allocate-instance class args)))
    (sxcl--check-initargs object args t
      (list (list 'allocate-instance class) (list 'initialize-instance object)))
    (apply #'initialize-instance object args)
    object))

(defgeneric update-instance-for-different-class (previous current &rest initargs &key &allow-other-keys))
(defmethod update-instance-for-different-class
    ((previous standard-object) (current standard-object) &rest initargs)
  (let ((added (sxcl--new-local-slots previous current)))
    (sxcl--check-initargs current initargs added
      (list (list 'update-instance-for-different-class previous current)))
    (apply #'shared-initialize current added initargs)))

(defgeneric change-class (instance new-class &rest initargs &key &allow-other-keys))
(defmethod change-class (object (name symbol) &rest initargs)
  (apply #'change-class object (find-class name) initargs))
(defmethod change-class ((object standard-object) (class standard-class) &rest initargs)
  (sxcl--change-class object class initargs))

(defgeneric slot-missing (class object name operation &optional new-value))
(defmethod slot-missing (class object name operation &optional new-value)
  (error "No slot %S in %S" name object))

(defgeneric slot-unbound (class object name))
(defmethod slot-unbound (class object name)
  (restart-case (error 'unbound-slot :instance object :name name)
    (use-value (value) :report "Use a value once" :interactive sxcl--replacement-arguments value)
    (store-value (value) :report "Store a value in the slot" :interactive sxcl--replacement-arguments
                 (setf (slot-value object name) value))))

(defgeneric no-applicable-method (generic &rest args))
(defmethod no-applicable-method (generic &rest args)
  (error "No applicable method for %S" (sxcl--generic-name generic)))

(defgeneric no-next-method (generic method &rest args))
(defmethod no-next-method ((generic standard-generic-function) (method standard-method) &rest args)
  (error "No next method for %S" (sxcl--generic-name generic)))

;; Registry keys and layout identities stay stable across (SETF CLASS-NAME).
(defgeneric class-name (class))
(defmethod class-name ((class class))
  (sxcl--public-class-name class))
(defgeneric (setf class-name) (name class))
(defmethod make-instances-obsolete ((name symbol))
  (make-instances-obsolete (find-class name))
  name)

(defmethod make-instances-obsolete ((class standard-class))
  (sxcl--invalidate-instances class))

(defmethod (setf class-name) ((name symbol) (class class))
  (setf (gethash class sxcl--class-names) name))

(defgeneric method-qualifiers (method))
(defmethod method-qualifiers ((method standard-method))
  (copy-list (aref (sxcl--method-data method) 0)))

(defgeneric function-keywords (method))
(defmethod function-keywords ((method standard-method))
  (let ((policy (aref (sxcl--method-data method) 3)))
    (values (reverse (cdr policy)) (car policy))))

(defgeneric compute-applicable-methods (generic args))
(defmethod compute-applicable-methods ((generic standard-generic-function) args)
  (let ((name (sxcl--generic-name generic)))
    (sxcl--check-call name args)
    (sxcl--applicable name args)))

(defun sxcl--specializer-name (spec)
  (if (and sxcl--mop-ready (typep spec 'mop:eql-specializer))
      (list 'eql (mop:eql-specializer-object spec))
    (if (and (consp spec) (eq (car spec) 'eql) (= (length spec) 2))
      spec
    (sxcl--class-key (if (symbolp spec) (find-class spec) spec)))))

(defgeneric find-method (generic qualifiers specializers &optional errorp))
(defmethod find-method ((generic standard-generic-function) qualifiers specializers
                        &optional (errorp t))
  (let* ((name (sxcl--generic-name generic))
         (specs (mapcar #'sxcl--specializer-name specializers)))
    (unless (= (length specs) (car (elisp:get name 'sxcl-method-shape)))
      (error "Wrong specializer count for %S" name))
    (dolist (method (elisp:get name 'sxcl-methods))
      (when (and (equal qualifiers (method-qualifiers method))
                 (sxcl--same-specializers specs (aref (sxcl--method-data method) 1)))
        (return-from find-method method)))
    (when errorp (error "No matching method for %S" name))))

(defgeneric remove-method (generic method))
(defmethod remove-method ((generic standard-generic-function) (method standard-method))
  (sxcl--detach-method (sxcl--generic-name generic) method)
  generic)

(defgeneric add-method (generic method))
(defmethod add-method ((generic standard-generic-function) (method standard-method))
  (sxcl--attach-method (sxcl--generic-name generic) method)
  generic)
