;;;; control.lisp --- Conditional forms and iteration
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defmacro psetq (&rest pairs)
  (let ((tail pairs))
    (while tail
      (sxcl--variable (car tail))
      (unless (cdr tail) (error "Missing PSETQ value"))
      (setq tail (cddr tail))))
  (cons 'psetf pairs))

(defmacro nth-value (index form)
  `(nth ,index (multiple-value-list ,form)))

(defmacro multiple-value-setq (names form)
  ;; Symbol macros can denote places with address forms. SETF evaluates
  ;; all those addresses before FORM. Return only the primary value.
  (dolist (name names) (sxcl--variable name))
  (if names `(values (setf (values ,@names) ,form)) `(values ,form)))

(defmacro prog (bindings &body forms)
  (multiple-value-bind (decls body) (sxcl--split-declarations forms)
    `(block nil (let ,bindings ,@decls (tagbody ,@body)))))

(defmacro prog* (bindings &body forms)
  (multiple-value-bind (decls body) (sxcl--split-declarations forms)
    `(block nil (let* ,bindings ,@decls (tagbody ,@body)))))

(defun sxcl--do-form (bindings end forms sequential)
  (unless (consp end) (error "Missing DO termination test"))
  (let ((starts nil) (steps nil))
    (dolist (spec bindings)
      (when (symbolp spec) (setq spec (list spec)))
      (unless (and (consp spec) (<= (length spec) 3))
        (error "Invalid DO binding: %S" spec))
      (push (list (car spec) (cadr spec)) starts)
      (when (cddr spec)
        (push (car spec) steps)
        (push (caddr spec) steps)))
    (multiple-value-bind (decls body) (sxcl--split-declarations forms)
      `(block nil
         (,(if sequential 'let* 'let) ,(nreverse starts)
           ,@decls
           (while (not ,(car end))
             (tagbody ,@body)
             (,(if sequential 'setq 'psetq) ,@(nreverse steps)))
           ,@(cdr end))))))

(defmacro do (bindings end &body forms)
  (sxcl--do-form bindings end forms nil))

(defmacro do* (bindings end &body forms)
  (sxcl--do-form bindings end forms t))

(defmacro prog1 (first &body forms)
  (let ((value (gensym)))
    `(let ((,value ,first)) ,@forms ,value)))

(defmacro prog2 (first second &body forms)
  `(progn ,first (prog1 ,second ,@forms)))

(defun sxcl--case-expected (clauses types)
  (if types (cons 'or (mapcar #'car clauses))
    (let ((keys nil))
      (dolist (clause clauses (cons 'member (nreverse keys)))
        (let ((items (car clause)))
          (if (listp items)
              (dolist (key items) (push key keys))
            (push items keys)))))))

(defun sxcl--case-failure (key clauses types)
  `(error 'type-error :datum ,key :expected-type ',(sxcl--case-expected clauses types)))

(defun sxcl--case-form (value clauses exhaustive &optional retry)
  (let ((item (gensym)) (choices nil))
    (when (and exhaustive (not retry)) (setq retry (sxcl--case-failure item clauses nil)))
    (while clauses
      (destructuring-bind (keys &body forms) (pop clauses)
        (let ((test
               (cond ((and (not exhaustive) (or (eq keys t) (eq keys 'otherwise)))
                      (when clauses (error "CASE default must be last"))
                      t)
                     ((listp keys)
                      `(or ,@(mapcar (lambda (key) `(eql ,item ',key)) keys)))
                     (t `(eql ,item ',keys)))))
          (push `(,test (progn ,@forms)) choices))))
    (when exhaustive
      (push `(t ,retry) choices))
    `(let ((,item ,value)) (cond ,@(nreverse choices)))))

(defmacro case (value &body clauses)
  (sxcl--case-form value clauses nil))

(defmacro ecase (value &body clauses)
  (sxcl--case-form value clauses t))

(defun sxcl--loop-key (token)
  ;; LOOP grammar words are recognized by spelling in any package.
  (when (symbolp token)
    (if (keywordp token) token (intern (symbol-name token) :keyword))))

(defun sxcl--loop-zero (type)
  ;; As in Miser's LOOP, choose an initial value without converting
  ;; subsequent user values to the declared type. See MISER-LICENSE.
  (cond ((or (eq type t) (null type)) nil)
        ((subtypep type 'double-float) 0d0)
        ((subtypep type 'float) 0f0)
        ((subtypep type 'number) 0)))

(defun sxcl--loop-pattern (pattern source &optional type defaultp)
  ;; In LOOP, NIL skips a slot. Short lists supply NIL and extra elements
  ;; are ignored, so this differs from DESTRUCTURING-BIND.
  (cond ((null pattern) nil)
        ((symbolp pattern)
         (list (list pattern (if defaultp (sxcl--loop-zero type) source))))
        ((consp pattern)
         (append (sxcl--loop-pattern (car pattern) `(car ,source)
                                     (if (consp type) (car type) type) defaultp)
                 (sxcl--loop-pattern (cdr pattern) `(cdr ,source)
                                     (if (consp type) (cdr type) type) defaultp)))
        (t (error "Invalid LOOP variable %S" pattern))))

(defun sxcl--loop-form (clauses)
  ;; DONE is the normal termination target. RETURN and the value clauses
  ;; leave the enclosing block directly, without executing FINALLY.
  (let ((start nil) (body nil) (before nil) (after nil) (done (gensym))
        (first nil) (name nil) (implicit (gensym)) (results nil)
        (names nil) (pending nil) (limits nil) (guard nil)
        (entry nil) (advance nil) (check-step nil))
    (labels
        ((initial () (or first (setq first (gensym))))
         (take ()
           (unless clauses (error "Missing LOOP operand"))
           (pop clauses))
         (peek () (sxcl--loop-key (car clauses)))
         (accept (key)
           (when (eq key (peek)) (take) t))
         (type-hint ()
           (cond ((accept :of-type) (take))
                 ((and clauses (memq (peek) '(:fixnum :float :t :nil))) (take))
                 (t t)))
         (forms ()
           (let ((result nil))
             (while (consp (car clauses)) (push (pop clauses) result))
             (unless result (error "Missing LOOP body"))
             (nreverse result)))
         (bind (var value)
           (sxcl--variable var)
           (when (memq var names) (error 'program-error))
           (push var names)
           (push (list var value) start)
           var)
         (temp (value) (bind (gensym) value))
         (emit (form) (push form body))
         ;; Consecutive FORs step in sequence. FOR ... AND ... reads every
         ;; old value before committing the new bindings as one group.
         (stop-if (test) (emit `(when ,test (return-from ,done))))
         (assign (target value)
           (let ((source (temp nil)))
             (emit `(setq ,source ,value))
             (dolist (pair (sxcl--loop-pattern target source))
               (destructuring-bind (var init) pair
                 (bind var nil)
                 (push `(setq ,var ,init) pending)))))
         (with-group ()
           ;; Hoist all initializers in a WITH group outside its bindings.
           (let ((bindings nil) (more t))
             (while more
               (let* ((var (take)) (type (type-hint)) (given (accept :=)))
                 (push (sxcl--loop-pattern var (when given (temp (take))) type (not given))
                       bindings))
               (setq more (accept :and)))
             (dolist (group (nreverse bindings))
               (dolist (pair group) (bind (car pair) (cadr pair))))))
         (numeric (target way type)
           ;; FROM, BY and the limit can occur in any order. Capture
           ;; their forms in source order before binding the counter.
           (let ((from nil) (limit nil) (step nil) (value nil) (end nil)
                 (down nil) (counter nil) (next nil))
             (while way
               (case way
                 ((:from :upfrom :downfrom)
                  (when from (error 'program-error))
                  (setq from way value (temp (take))))
                 (:by
                  (when step (error 'program-error))
                  (setq step (temp (take))))
                 (otherwise
                  (when limit (error 'program-error))
                  (setq limit way end (temp (take)))))
               (setq way (when (memq (peek) '(:from :upfrom :downfrom :by
                                               :to :upto :below :downto :above))
                           (sxcl--loop-key (take)))))
             (setq down (or (eq from :downfrom) (memq limit '(:downto :above))))
             (when (or (and down (memq limit '(:below :upto)))
                       (and down (eq from :upfrom)))
               (error 'program-error))
             (setq counter (bind (or target (gensym)) (or value (sxcl--loop-zero type) 0))
                   step (or step 1))
             (let* ((test (case limit (:below '>=) (:above '<=) (t (if down '< '>))))
                    (add `(,(if down '- '+) ,counter ,step))
                    (check (unless (eq step 1)
                             `(unless (plusp ,step) (error "Nonpositive LOOP step")))))
               (if (and limit (null body) (null guard) (null first)
                        (null limits) (null pending) (not (eq (peek) :and)))
                   ;; A single leading counter already has its initial
                   ;; value. Validate BY once after INITIALLY. Test each
                   ;; subsequent value before making it visible to FINALLY.
                   (let ((candidate (gensym)))
                     (setq guard t check-step check entry `(,test ,counter ,end)
                           advance `(let ((,candidate ,add))
                                      (unless (,test ,candidate ,end)
                                        (setq ,counter ,candidate)
                                        t))))
                 (progn
                   (setq next (temp nil))
                   (when check (emit `(when ,(initial) ,check)))
                   (emit `(setq ,next (if ,(initial) ,counter ,add)))
                   (push `(setq ,counter ,next) pending)
                   (when limit (push `(,test ,next ,end) limits)))))))
         (hash-driver (target kind)
           (unless (or (accept :of) (accept :in)) (error 'program-error))
           (let* ((keys (memq kind '(:hash-key :hash-keys)))
                  (iterator (temp `(sxcl--hash-iterator ,(take))))
                  (more (temp nil)) (key (temp nil)) (value (temp nil))
                  (using (when (accept :using) (take))))
             (when (and using
                        (not (and (consp using) (consp (cdr using)) (null (cddr using))
                                  (eq (sxcl--loop-key (car using))
                                      (if keys :hash-value :hash-key)))))
               (error 'program-error))
             (emit `(multiple-value-setq (,more ,key ,value) (funcall ,iterator)))
             (stop-if `(not ,more))
             (assign target (if keys key value))
             (when using (assign (cadr using) (if keys value key)))))
         (being (target)
           (unless (or (accept :each) (accept :the)) (error 'program-error))
           (let ((kind (sxcl--loop-key (take))))
             (if (memq kind '(:hash-key :hash-keys :hash-value :hash-values))
                 (hash-driver target kind)
               (let* ((kinds (case kind
                               ((:symbol :symbols) '(:internal :external :inherited))
                               ((:present-symbol :present-symbols) '(:internal :external))
                               ((:external-symbol :external-symbols) '(:external))
                               (t (error "Unsupported LOOP path %S" kind))))
                      (pkg (if (or (accept :in) (accept :of)) (take) '*package*))
                      (entries (temp `(sxcl--package-entries (sxcl--require-package ,pkg) ',kinds))))
                 (stop-if `(null ,entries))
                 (assign target `(car (pop ,entries)))))))
         (driver ()
           (let* ((target (take)) (type (type-hint)))
             (let ((way (sxcl--loop-key (take))))
               (case way
                 ((:in :on)
                  (let ((tail (temp (take)))
                        (step (when (accept :by) (temp (take)))))
                    (emit `(unless ,(initial) (setq ,tail ,(if step `(funcall ,step ,tail) `(cdr ,tail)))))
                    (stop-if `(,(if (eq way :on) 'atom 'endp) ,tail))
                    (assign target (if (eq way :on) tail `(car ,tail)))))
                 (:being (being target))
                 (:across
                  (let* ((seq (temp (take))) (i (temp 0))
                         (end (temp `(progn (check-type ,seq vector) (length ,seq)))))
                    (stop-if `(>= ,i ,end))
                    (assign target `(aref ,seq ,i))
                    (emit `(incf ,i))))
                 (:= (let ((value (take)))
                       (assign target (if (accept :then)
                                          `(if ,(initial) ,value ,(take)) value))))
                 ((:from :upfrom :downfrom :to :upto :below :downto :above :by)
                  (numeric target way type))
                 (t (error "Unsupported LOOP iteration %S" way))))))
         (driver-group ()
           (let ((leading (and (null body) (null guard))))
             (driver)
             (while (accept :and) (driver))
             ;; A leading arithmetic bound is the WHILE predicate. Test
             ;; the candidate before committing it, so FINALLY and escaped
             ;; closures see the last valid value. Later drivers still
             ;; need the normal termination block to exit mid-iteration.
             (if (and leading limits)
                 (setq guard `(progn ,@(nreverse body) (not (or ,@(nreverse limits))))
                       body nil)
               (dolist (test (nreverse limits)) (stop-if test))))
           (dolist (write (nreverse pending)) (emit write))
           (setq pending nil limits nil))
         ;; A result entry holds its variable, aggregation kind, and an
         ;; optional private cursor. INTO variables stay visible in order
         ;; during the loop, including in FINALLY.
         (result (var kind &optional type)
           (let ((entry (assq var results)))
             (when (and entry (not (eq kind (cadr entry))))
               (error 'program-error))
             (unless entry
               (bind var (case kind ((:number :extreme) (or (sxcl--loop-zero type) 0))
                               (:boolean t)))
               (setq entry (list var kind (when (memq kind '(:list :extreme)) (temp nil))))
               (push entry results))
             entry))
         (accumulate (word item)
           (let* ((var (if (accept :into) (take) implicit))
                  (kind (case word
                          ((:sum :summing :count :counting) :number)
                          ((:maximize :maximizing :minimize :minimizing) :extreme)
                          (t :list)))
                  (type (unless (eq kind :list) (type-hint)))
                  (cursor (caddr (result var kind type)))
                  (value (gensym)))
             (case word
               ((:sum :summing) `(incf ,var ,item))
               ((:count :counting) `(when ,item (incf ,var)))
               ((:maximize :maximizing :minimize :minimizing)
                (let ((op (if (memq word '(:maximize :maximizing)) 'max 'min)))
                  `(let ((,value ,item))
                     (setq ,var (if ,cursor (,op ,var ,value) ,value)
                           ,cursor t))))
               (t
                (let ((chunk (case word
                               ((:collect :collecting) `(list ,item))
                               ((:append :appending) `(copy-list ,item))
                               (t item))))
                  `(let ((,value ,chunk))
                     (when ,value
                       (if ,cursor (setf (cdr ,cursor) ,value) (setq ,var ,value))
                       (setq ,cursor ,value)
                       (while (consp (cdr ,cursor)) (setq ,cursor (cdr ,cursor))))))))))
         (operand (it)
           (if (and it (accept :it)) it (take)))
         (branch (it)
           (let ((actions (list (action (sxcl--loop-key (take)) it))))
             (while (accept :and)
               (push (action (sxcl--loop-key (take)) nil) actions))
             (cons 'progn (nreverse actions))))
         (conditional (word)
           (let* ((test (take)) (it (gensym))
                  (yes (branch it))
                  (no (when (accept :else) (branch nil))))
             (accept :end)
             `(let ((,it ,test))
                (if ,(if (eq word :unless) `(not ,it) it) ,yes ,no))))
         (action (word it)
           (case word
             ((:do :doing) (cons 'progn (forms)))
             ((:if :when :unless) (conditional word))
             ((:collect :collecting :append :appending :nconc :nconcing
               :sum :summing :count :counting :maximize :maximizing :minimize :minimizing)
              (accumulate word (operand it)))
             (:return `(return-from ,name ,(operand it)))
             (:thereis (result implicit :thereis)
                       (let ((x (gensym)))
                         `(let ((,x ,(take))) (when ,x (return-from ,name ,x)))))
             (:always (result implicit :boolean) `(unless ,(take) (return-from ,name nil)))
             (:never (result implicit :boolean) `(when ,(take) (return-from ,name nil)))
             (t (error "Unsupported LOOP clause %S" word)))))
      (when (accept :named)
        (setq name (take))
        (unless (symbolp name) (error "Invalid LOOP name %S" name)))
      (while clauses
        (let ((word (sxcl--loop-key (take))))
          (case word
            (:with (with-group))
            ((:for :as) (driver-group))
            (:repeat (let ((left (temp (take)))) (stop-if `(<= ,left 0)) (emit `(decf ,left))))
            (:while (stop-if `(not ,(take))))
            (:until (stop-if (take)))
            (:initially (setq before (append before (forms))))
            (:finally (setq after (append after (forms))))
            (t (emit (action word nil))))))
      `(block ,name
         (let* (,@(when first (list (list first t))) ,@(nreverse start))
           ,@before
           (block ,done
             (macrolet ((loop-finish () '(return-from ,done)))
               ,(let ((forms (append (nreverse body) (when first (list (list 'setq first nil))))))
                  (if advance
                      `(progn ,check-step
                         (unless ,entry (while (progn ,@forms ,advance))))
                    `(while ,(or guard t) ,@forms)))))
           ,@after
           ,(when (assq implicit results) implicit))))))

(defmacro loop (&rest clauses)
  (if (or (null clauses) (consp (car clauses)))
      `(block nil (while t ,@clauses))
    (sxcl--loop-form clauses)))
