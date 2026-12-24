;;;; places.lisp --- Generalized assignment on SXEmacs objects
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; The five-value protocol and the separation of address, read and store
;;;; follow Miser's src/kernel/setf.lisp. See MISER-LICENSE.

;; An expander receives argument forms. Optional defaults in its
;; lambda list belong to the caller, so defer their evaluation too.
(defun sxcl--quoted-defaults (params)
  (let ((section nil) (out nil))
    (dolist (item params (nreverse out))
      (cond ((memq item '(&optional &key &rest &body &allow-other-keys &aux))
             (setq section item))
            ((and (memq section '(&optional &key)) (consp item) (cdr item))
             (setq item (cons (car item) (cons (list 'quote (cadr item)) (cddr item))))))
      (push item out))))

(defun sxcl--long-setf (place count expander)
  ;; Keywords select parameters at expansion time. Each other argument
  ;; gets exactly one binding in the order written at the call site.
  (let ((vars nil) (inputs nil) (stores nil) (args nil))
    (dolist (arg (cdr place))
      (if (keywordp arg) (push arg args)
        (let ((temp (gensym)))
          (push temp vars) (push arg inputs) (push temp args))))
    (dotimes (i count) (push (gensym) stores))
    (setq args (nreverse args))
    (values (nreverse vars) (nreverse inputs) stores
            (apply expander (append stores args)) (cons (car place) args))))

(defmacro defsetf (access params &rest body)
  (cond ((and params (symbolp params))
         (unless (or (null body) (and (null (cdr body)) (stringp (car body))))
           (error "Unexpected DEFSETF arguments"))
         `(eval-when (:compile-toplevel :load-toplevel :execute)
            (sxcl--check-definition ',access)
            (put ',access 'sxcl-setf-doc ,(car body))
            (put ',access 'sxcl-expander nil)
            (put ',access 'sxcl-updater ',params)
            ',access))
        (t
         (let ((stores (pop body)) (place (gensym)) (env (gensym))
               (rest (gensym)) (args nil))
           (while params
             (let ((item (pop params)))
               (if (eq item '&environment)
                   (setq env (sxcl--variable (pop params)))
                 (push item args))))
           (when (and (stringp (car body)) (cdr body)) (pop body))
           (multiple-value-bind (decls forms) (sxcl--split-declarations body)
             `(define-setf-expander ,access (&whole ,place &environment ,env &rest ,rest)
                (sxcl--long-setf ,place ,(length stores)
                 (lambda (,@stores ,@(sxcl--quoted-defaults (nreverse args)))
                   ,@decls (block ,access ,@forms)))))))))

(defmacro define-setf-expander (name params &body forms)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (sxcl--check-definition ',name)
     (put ',name 'sxcl-setf-doc ,(when (and (stringp (car forms)) (cdr forms)) (car forms)))
     (put ',name 'sxcl-updater nil)
     (put ',name 'sxcl-expander (sxcl--expander-lambda ,name ,params ,@forms))
     ',name))

(defun sxcl--values-place (places env)
  (let ((temps nil) (inputs nil) (stores nil) (writers nil) (readers nil))
    (dolist (place places)
      (multiple-value-bind (vars forms new write read) (get-setf-expansion place env)
        ;; VALUES distributes one value per subplace. Keep any secondary
        ;; stores local to that subplace and initialize them to nil. An
        ;; empty VALUES place consumes its position without writing it.
        (setq temps (append temps vars (cdr new))
              inputs (append inputs forms (mapcar (lambda (store) nil) (cdr new)))
              stores (cons (or (car new) (gensym)) stores)
              writers (cons write writers)
              readers (cons read readers))))
    (values temps inputs (nreverse stores)
            (cons 'values (nreverse writers))
            (cons 'values (nreverse readers)))))

(defun get-setf-expansion (place &optional (env sxcl--expansion-scope))
  "Return temporaries, inputs, store variables, the writer and the reader."
  (let ((store (gensym)))
    (cond
     ((symbolp place)
      (sxcl--variable place)
      (multiple-value-bind (expansion changed) (macroexpand place env)
        (if changed (get-setf-expansion expansion env)
          (values nil nil (list store) (list 'setq place store) place))))
     ((or (not (consp place)) (not (symbolp (car place))))
      (error "Invalid place %S" place))
     ((eq (car place) 'values) (sxcl--values-place (cdr place) env))
     ((elisp:get (car place) 'sxcl-expander)
      (sxcl--apply-expander (elisp:get (car place) 'sxcl-expander) place env))
     ((and (not (elisp:get (car place) 'sxcl-updater))
           (sxcl--macro-function (car place) env))
      (get-setf-expansion (sxcl--expand place env) env))
     ;; Structure accessors already know the layout, tag checks and
     ;; read-only slots. Their Elisp method returns the five parts in
     ;; one list. Keep the original address forms in the caller's scope.
     ((and (elisp:get (car place) 'cl-struct-accessor)
           (not (elisp:get (car place) 'sxcl-updater))
           (not (elisp:get (car place) 'sxcl-setter)))
      (values-list (elisp:get-setf-method place)))
     (t
      (let* ((op (car place))
             (args (cdr place))
             (vars (mapcar (lambda (item) (gensym)) args))
             (updater (elisp:get op 'sxcl-updater)))
        (values vars args (list store)
                (if updater
                    `(,updater ,@vars ,store)
                  `(funcall (function (setf ,op)) ,store ,@vars))
                (cons op vars)))))))

(defun sxcl--place-bindings (vars inputs)
  (unless (= (length vars) (length inputs))
    (error "Mismatched SETF temporaries and inputs"))
  (mapcar #'list vars inputs))

(defun sxcl--assign (pairs parallel writes)
  (if (null pairs)
      (if parallel `(progn ,@(reverse writes) nil) nil)
    (progn
      (unless (cdr pairs) (error "Missing SETF value"))
      (multiple-value-bind (vars inputs stores write) (get-setf-expansion (car pairs))
        (let* ((rest (cddr pairs))
               (bindings (sxcl--place-bindings vars inputs))
               (body (if parallel
                         (sxcl--assign rest t (cons write writes))
                       write))
               ;; A direct AREF writer takes its arguments once in exactly
               ;; SETF order. PSETF still needs to postpone the write.
               (store (if (and (not parallel) (= (length stores) 1)
                               (consp write) (eq (car write) 'sxcl--store-aref)
                               (equal (cdr write) (append vars stores)))
                          `(sxcl--store-aref ,@inputs ,(cadr pairs))
                        `(let* ,bindings
                           (multiple-value-bind ,stores ,(cadr pairs) ,body)))))
          (if (and rest (not parallel))
              `(progn ,store ,(sxcl--assign rest nil nil))
            store))))))

(defmacro setf (&rest pairs) (sxcl--assign pairs nil nil))
(defmacro psetf (&rest pairs) (sxcl--assign pairs t nil))

;; All address subforms run once, left to right. The explicit increment
;; runs before the old value is fetched, even if it changes the same place.
(defun sxcl--modify-place (place op argument)
  (multiple-value-bind (vars inputs stores write read) (get-setf-expansion place)
    (unless (= (length stores) 1) (error "Expected one store variable"))
    (let ((delta (gensym)) (old (gensym)) (new (car stores))
          (bindings (sxcl--place-bindings vars inputs)))
      (cond
       ;; A plain variable needs no store temporary. Preserve delta
       ;; evaluation before the old value is read, even if it assigns it.
       ((and (memq op '(+ -)) (symbolp read) (null vars)
             (equal write (list 'setq read new)))
        (if (numberp argument)
            `(setq ,read (,op ,read ,argument))
          `(let ((,delta ,argument)) (setq ,read (,op ,read ,delta)))))
       ((eq op 'push)
        `(let* ((,delta ,argument) ,@bindings (,new (cons ,delta ,read))) ,write))
       ((eq op 'pop)
        `(let* (,@bindings (,old ,read) (,new (cdr ,old))) ,write (car ,old)))
       (t
        `(let* (,@bindings (,delta ,argument) (,new (,op ,read ,delta))) ,write))))))

(defmacro incf (place &optional (delta 1)) (sxcl--modify-place place '+ delta))
(defmacro decf (place &optional (delta 1)) (sxcl--modify-place place '- delta))
(defmacro push (item place) (sxcl--modify-place place 'push item))
(defmacro pushnew (item place &rest keys)
  (multiple-value-bind (vars inputs stores write read) (get-setf-expansion place)
    (unless (= (length stores) 1) (error "Expected one store variable"))
    (let ((value (gensym)) (store (car stores)))
      `(let* ((,value ,item) ,@(sxcl--place-bindings vars inputs)
              (,store (adjoin ,value ,read ,@keys)))
         ,write
         ,store))))

(defmacro pop (place) (sxcl--modify-place place 'pop nil))

(defun sxcl--rotate (places shifting last-value)
  (let ((bindings nil) (stores nil) (reads nil) (writes nil))
    (dolist (place places)
      (multiple-value-bind (vars inputs new write read) (get-setf-expansion place)
        (setq bindings (append bindings (sxcl--place-bindings vars inputs)))
        (push new stores)
        (push write writes)
        (push read reads)))
    ;; Lists are reversed. Build the innermost binding first so each
    ;; reader runs in source order, with every write after all the reads.
    (let ((first (car (last reads))) (body `(progn ,@(reverse writes) nil)))
      (when (and (not shifting) (null (cdr places)))
        (return-from sxcl--rotate `(let* ,bindings nil)))
      (let ((last-stores (pop stores)))
        (when shifting
          (setq body `(multiple-value-bind ,last-stores ,last-value ,body)))
        (dolist (new stores)
          (setq body `(multiple-value-bind ,new ,(pop reads) ,body)))
        `(let* ,bindings
           ,(if shifting
                `(multiple-value-prog1 ,first ,body)
              `(multiple-value-bind ,last-stores ,first ,body)))))))

(defmacro rotatef (&rest places)
  (when places (sxcl--rotate places nil nil)))

(defmacro shiftf (&rest args)
  (unless (cdr args) (error "SHIFTF needs a place and a value"))
  (sxcl--rotate (butlast args) t (car (last args))))

(defun sxcl--write-nth (index sequence new)
  (unless (and (integerp index) (>= index 0)) (error "Bad list index %S" index))
  (setcar (nthcdr index sequence) new))

(defun sxcl--write-elt (sequence index new)
  (if (listp sequence) (sxcl--write-nth index sequence new)
    (progn
      (when (sxcl--array-header sequence) (sxcl--check-index index (length sequence)))
      (sxcl--store-aref sequence index new))))

(defun sxcl--write-hash (key table &rest args)
  ;; The optional default is evaluated, even when only storing.
  (unless (memq (length args) '(1 2)) (error "Invalid GETHASH place"))
  (puthash (sxcl--hash-key key table) (car (last args)) table))

(defun sxcl--write-property (symbol key &rest args)
  (unless (memq (length args) '(1 2)) (error "Invalid GET place"))
  (let ((value (car (last args))))
    (elisp:put symbol 'sxcl-user-plist
               (sxcl--update-plist (symbol-plist symbol) key value nil))
    value))

(defsetf car setcar)
(defsetf first setcar)
(defsetf cdr setcdr)
(defsetf rest setcdr)
(defsetf nth sxcl--write-nth)
(defsetf aref sxcl--store-aref)
(defsetf elisp:aref aset)
(defsetf elt sxcl--write-elt)
(defsetf subseq sxcl--write-subseq)
(defsetf gethash sxcl--write-hash)
(defsetf symbol-value set)
(defsetf elisp:gethash sxcl--write-hash)
(defsetf get sxcl--write-property)
