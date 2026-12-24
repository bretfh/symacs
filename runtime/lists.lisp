;;;; lists.lisp --- CL lists sharing native editor conses
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Adapted from Robert Smith's Miser src/kernel/lists.lisp, bd780c8.
;;;; See MISER-LICENSE. Keep the editor's mapping and allocation primitives.

(defun rplaca (pair value) (elisp:setcar pair value) pair)
(defun rplacd (pair value) (elisp:setcdr pair value) pair)

(defun cdar (list) "(cdr (car list))" (cdr (car list)))

(defun caaar (list) "(car (car (car list)))" (car (car (car list))))
(defun caadr (list) "(car (car (cdr list)))" (car (car (cdr list))))
(defun cadar (list) "(car (cdr (car list)))" (car (cdr (car list))))
(defun cdaar (list) "(cdr (car (car list)))" (cdr (car (car list))))
(defun cdadr (list) "(cdr (car (cdr list)))" (cdr (car (cdr list))))
(defun cddar (list) "(cdr (cdr (car list)))" (cdr (cdr (car list))))
(defun cdddr (list) "(cdr (cdr (cdr list)))" (cdr (cdr (cdr list))))
(defun caaaar (list) "(car (car (car (car list))))" (car (car (car (car list)))))
(defun caaadr (list) "(car (car (car (cdr list))))" (car (car (car (cdr list)))))
(defun caadar (list) "(car (car (cdr (car list))))" (car (car (cdr (car list)))))
(defun caaddr (list) "(car (car (cdr (cdr list))))" (car (car (cdr (cdr list)))))
(defun cadaar (list) "(car (cdr (car (car list))))" (car (cdr (car (car list)))))
(defun cadadr (list) "(car (cdr (car (cdr list))))" (car (cdr (car (cdr list)))))
(defun caddar (list) "(car (cdr (cdr (car list))))" (car (cdr (cdr (car list)))))
(defun cadddr (list) "(car (cdr (cdr (cdr list))))" (car (cdr (cdr (cdr list)))))
(defun cdaaar (list) "(cdr (car (car (car list))))" (cdr (car (car (car list)))))
(defun cdaadr (list) "(cdr (car (car (cdr list))))" (cdr (car (car (cdr list)))))
(defun cdadar (list) "(cdr (car (cdr (car list))))" (cdr (car (cdr (car list)))))
(defun cdaddr (list) "(cdr (car (cdr (cdr list))))" (cdr (car (cdr (cdr list)))))
(defun cddaar (list) "(cdr (cdr (car (car list))))" (cdr (cdr (car (car list)))))
(defun cddadr (list) "(cdr (cdr (car (cdr list))))" (cdr (cdr (car (cdr list)))))
(defun cdddar (list) "(cdr (cdr (cdr (car list))))" (cdr (cdr (cdr (car list)))))
(defun cddddr (list) "(cdr (cdr (cdr (cdr list))))" (cdr (cdr (cdr (cdr list)))))

(defun fifth (list) "Return the fifth element of LIST." (nth 4 list))
(defun sixth (list) "Return the sixth element of LIST." (nth 5 list))
(defun seventh (list) "Return the seventh element of LIST." (nth 6 list))
(defun eighth (list) "Return the eighth element of LIST." (nth 7 list))
(defun ninth (list) "Return the ninth element of LIST." (nth 8 list))
(defun tenth (list) "Return the tenth element of LIST." (nth 9 list))

(defun endp (list)
  "True if LIST, which must be a list, is empty."
  (cond ((consp list) nil)
        ((null list) t)
        (t (error 'type-error :datum list :expected-type 'list))))

(defun sxcl--list-check-list-end (object)
  "Signal a TYPE-ERROR unless OBJECT, the end of a list, is NIL."
  (when object
    (error 'type-error :datum object :expected-type 'list)))

(defmacro sxcl--list-dolist ((var list &optional result) &body body)
  "Like DOLIST, but signal a TYPE-ERROR if LIST does not end in NIL."
  (let ((tail (gensym)))
    `(do ((,tail ,list (cdr ,tail)))
         ((atom ,tail) (sxcl--list-check-list-end ,tail) ,result)
       (let ((,var (car ,tail)))
         ,@body))))

(defun list-length (list)
  "Return the length of LIST, or NIL if it is circular."
  (do ((n 0 (+ n 2))
       (fast list (cdr (cdr fast)))
       (slow list (cdr slow)))
      (nil)
    (when (endp fast)
      (return n))
    (when (endp (cdr fast))
      (return (+ n 1)))
    (when (and (eq fast slow) (> n 0))
      (return nil))))

(defun sxcl--list-check-count (count)
  "Signal a TYPE-ERROR unless COUNT is a non-negative integer."
  (unless (and (integerp count) (>= count 0))
    (error 'type-error :datum count :expected-type '(integer 0))))

(defun make-list (size &key initial-element)
  "Return a list of SIZE elements, each INITIAL-ELEMENT."
  (sxcl--list-check-count size)
  (let ((list '()))
    (dotimes (i size list)
      (setq list (cons initial-element list)))))

(defun last (list &optional (n 1))
  "Return the last N conses of LIST."
  (sxcl--list-check-count n)
  (let ((tail list))
    (dotimes (i n)
      (when (atom tail)
        (return-from last list))
      (setq tail (cdr tail)))
    (loop
      (when (atom tail)
        (return list))
      (setq list (cdr list)
            tail (cdr tail)))))

(defun copy-list (list)
  "Return a copy of the conses of LIST."
  (cond ((atom list) list)
        (t (let* ((result (cons (car list) nil))
                  (tail result))
             (setq list (cdr list))
             (loop
               (when (atom list)
                 (rplacd tail list)
                 (return result))
               (let ((cons (cons (car list) nil)))
                 (rplacd tail cons)
                 (setq tail cons
                       list (cdr list))))))))

(defun revappend (list tail)
  "Return the elements of LIST in reverse order followed by TAIL."
  (sxcl--list-dolist (element list tail)
    (setq tail (cons element tail))))

(defun nreconc (list tail)
  "Return the elements of LIST, destructively reversed, followed by TAIL."
  (loop
    (when (atom list)
      (sxcl--list-check-list-end list)
      (return tail))
    (let ((next (cdr list)))
      (rplacd list tail)
      (setq tail list
            list next))))

(defun sxcl--list-dotted-length (list)
  "Return the number of conses of LIST, which may be a dotted list."
  (unless (listp list)
    (error 'type-error :datum list :expected-type 'list))
  (do ((n 0 (+ n 1))
       (tail list (cdr tail)))
      ((atom tail) n)))

(defun butlast (list &optional (n 1))
  "Return a copy of LIST without its last N conses."
  (sxcl--list-check-count n)
  (let ((length (sxcl--list-dotted-length list)))
    (cond ((= n 0) (copy-list list))
          ((<= length n) '())
          (t (let ((result '()))
               (dotimes (i (- length n) (nreconc result nil))
                 (push (car list) result)
                 (setq list (cdr list))))))))

(defun nbutlast (list &optional (n 1))
  "Return LIST without its last N conses, destructively."
  (sxcl--list-check-count n)
  (let ((length (sxcl--list-dotted-length list)))
    (cond ((= n 0) list)
          ((<= length n) '())
          (t (rplacd (nthcdr (- length n 1) list) nil)
             list))))

(defun ldiff (list object)
  "Return a copy of LIST up to the tail OBJECT."
  (unless (listp list)
    (error 'type-error :datum list :expected-type 'list))
  (let ((result '()))
    (loop
      (when (or (eq list object) (atom list))
        (return (nreconc result (cond ((eql list object) nil) (t list)))))
      (push (car list) result)
      (setq list (cdr list)))))

(defun tailp (object list)
  "True if OBJECT is a tail of LIST."
  (loop
    (when (eql object list)
      (return t))
    (when (atom list)
      (return nil))
    (setq list (cdr list))))

(defun copy-alist (alist)
  "Return a copy of ALIST and of its conses."
  (mapcar (lambda (entry) (cond ((consp entry) (cons (car entry) (cdr entry))) (t entry)))
          alist))

(defun copy-tree (tree)
  "Return a copy of the conses of TREE."
  (cond ((atom tree) tree)
        (t (cons (copy-tree (car tree)) (copy-tree (cdr tree))))))

(defun sxcl--list-test (item element key test test-not)
  "True if ITEM and ELEMENT, after KEY if it is not NIL, satisfy TEST or do not
satisfy TEST-NOT, or are EQL if both are NIL."
  (let ((element (cond (key (funcall key element)) (t element))))
    (cond (test (funcall test item element))
          (test-not (not (funcall test-not item element)))
          (t (eql item element)))))

(defun sxcl--list-key (key element)
  (cond (key (funcall key element))
        (t element)))

(defun member (item list &key key test test-not)
  "Return the tail of LIST whose first element satisfies the test with ITEM."
  (cond ((or key test test-not)
         (do ((tail list (cdr tail)))
             ((endp tail) nil)
           (when (sxcl--list-test item (car tail) key test test-not)
             (return tail))))
        (t (do ((tail list (cdr tail)))
               ((endp tail) nil)
             (when (eql item (car tail))
               (return tail))))))

(defun adjoin (item list &key key test test-not)
  (if (member (sxcl--list-key key item) list :key key :test test :test-not test-not)
      list (cons item list)))

;; The editor accepts arbitrary sequences here. CL requires list arguments
;; even when another list would have terminated the traversal immediately.
(defun mapcan (function first &rest lists)
  (unless (listp first) (error 'type-error :datum first :expected-type 'list))
  (dolist (tail lists)
    (unless (listp tail) (error 'type-error :datum tail :expected-type 'list)))
  (apply #'elisp:mapcan function first lists))

(defun mapcon (function first &rest lists)
  (unless (listp first) (error 'type-error :datum first :expected-type 'list))
  (dolist (tail lists)
    (unless (listp tail) (error 'type-error :datum tail :expected-type 'list)))
  (apply #'elisp:mapcon function first lists))

(defun member-if (predicate list &key key)
  "Return the tail of LIST whose first element satisfies PREDICATE."
  (do ((tail list (cdr tail)))
      ((endp tail) nil)
    (when (funcall predicate (sxcl--list-key key (car tail)))
      (return tail))))

(defun member-if-not (predicate list &key key)
  "Return the tail of LIST whose first element does not satisfy PREDICATE."
  (do ((tail list (cdr tail)))
      ((endp tail) nil)
    (unless (funcall predicate (sxcl--list-key key (car tail)))
      (return tail))))

(defun assoc (item alist &key key test test-not)
  "Return the first entry of ALIST whose car satisfies the test with ITEM."
  (sxcl--list-dolist (entry alist nil)
    (when (and entry (sxcl--list-test item (car entry) key test test-not))
      (return entry))))

(defun assoc-if (predicate alist &key key)
  "Return the first entry of ALIST whose car satisfies PREDICATE."
  (sxcl--list-dolist (entry alist nil)
    (when (and entry (funcall predicate (sxcl--list-key key (car entry))))
      (return entry))))

(defun assoc-if-not (predicate alist &key key)
  "Return the first entry of ALIST whose car does not satisfy PREDICATE."
  (sxcl--list-dolist (entry alist nil)
    (when (and entry (not (funcall predicate (sxcl--list-key key (car entry)))))
      (return entry))))

(defun rassoc (item alist &key key test test-not)
  "Return the first entry of ALIST whose cdr satisfies the test with ITEM."
  (sxcl--list-dolist (entry alist nil)
    (when (and entry (sxcl--list-test item (cdr entry) key test test-not))
      (return entry))))

(defun rassoc-if (predicate alist &key key)
  "Return the first entry of ALIST whose cdr satisfies PREDICATE."
  (sxcl--list-dolist (entry alist nil)
    (when (and entry (funcall predicate (sxcl--list-key key (cdr entry))))
      (return entry))))

(defun rassoc-if-not (predicate alist &key key)
  "Return the first entry of ALIST whose cdr does not satisfy PREDICATE."
  (sxcl--list-dolist (entry alist nil)
    (when (and entry (not (funcall predicate (sxcl--list-key key (cdr entry)))))
      (return entry))))

(defun acons (key datum alist)
  "Return ALIST with the entry (KEY . DATUM) added in front."
  (cons (cons key datum) alist))

(defun pairlis (keys data &optional alist)
  "Return ALIST with entries pairing KEYS and DATA added in front."
  (loop
    (when (or (endp keys) (endp data))
      (return alist))
    (push (cons (car keys) (car data)) alist)
    (setq keys (cdr keys)
          data (cdr data))))

(defun sxcl--list-member-p (item list key test test-not)
  (do ((tail list (cdr tail)))
      ((endp tail) nil)
    (when (sxcl--list-test (sxcl--list-key key item) (car tail) key test test-not)
      (return t))))

(defun union (list-1 list-2 &key key test test-not)
  "Return the elements of either list."
  (let ((result list-2))
    (sxcl--list-dolist (element list-1 result)
      (unless (sxcl--list-member-p element list-2 key test test-not)
        (push element result)))))

(defun nunion (list-1 list-2 &key key test test-not)
  "Return the elements of either list, possibly destructively."
  (union list-1 list-2 :key key :test test :test-not test-not))

(defun intersection (list-1 list-2 &key key test test-not)
  "Return the elements of LIST-1 that are in LIST-2."
  (let ((result '()))
    (sxcl--list-dolist (element list-1 (nreconc result nil))
      (when (sxcl--list-member-p element list-2 key test test-not)
        (push element result)))))

(defun nintersection (list-1 list-2 &key key test test-not)
  "Return the elements of LIST-1 that are in LIST-2, possibly destructively."
  (intersection list-1 list-2 :key key :test test :test-not test-not))

(defun set-difference (list-1 list-2 &key key test test-not)
  "Return the elements of LIST-1 that are not in LIST-2."
  (let ((result '()))
    (sxcl--list-dolist (element list-1 (nreconc result nil))
      (unless (sxcl--list-member-p element list-2 key test test-not)
        (push element result)))))

(defun nset-difference (list-1 list-2 &key key test test-not)
  "Return the elements of LIST-1 that are not in LIST-2, possibly destructively."
  (set-difference list-1 list-2 :key key :test test :test-not test-not))

(defun set-exclusive-or (list-1 list-2 &key key test test-not)
  "Return the elements that are in exactly one of the lists."
  (append (set-difference list-1 list-2 :key key :test test :test-not test-not)
          (let ((result '()))
            (sxcl--list-dolist (element list-2 (nreconc result nil))
              (unless (do ((tail list-1 (cdr tail)))
                          ((endp tail) nil)
                        (when (sxcl--list-test (sxcl--list-key key (car tail)) element key test test-not)
                          (return t)))
                (push element result))))))

(defun nset-exclusive-or (list-1 list-2 &key key test test-not)
  "Return the elements that are in exactly one of the lists, possibly destructively."
  (set-exclusive-or list-1 list-2 :key key :test test :test-not test-not))

(defun subsetp (list-1 list-2 &key key test test-not)
  "True if every element of LIST-1 is in LIST-2."
  (sxcl--list-dolist (element list-1 t)
    (unless (sxcl--list-member-p element list-2 key test test-not)
      (return nil))))

;;;; Trees

(defun tree-equal (tree-1 tree-2 &key test test-not)
  "True if the trees have the same shape and their leaves satisfy the test."
  (cond ((and (consp tree-1) (consp tree-2))
         (and (tree-equal (car tree-1) (car tree-2) :test test :test-not test-not)
              (tree-equal (cdr tree-1) (cdr tree-2) :test test :test-not test-not)))
        ((or (consp tree-1) (consp tree-2)) nil)
        (t (values (sxcl--list-test tree-1 tree-2 nil test test-not)))))

(defun sxcl--list-subst (new predicate tree key)
  (cond ((funcall predicate (sxcl--list-key key tree)) new)
        ((atom tree) tree)
        (t (let ((car (sxcl--list-subst new predicate (car tree) key))
                 (cdr (sxcl--list-subst new predicate (cdr tree) key)))
             (cond ((and (eq car (car tree)) (eq cdr (cdr tree))) tree)
                   (t (cons car cdr)))))))

(defun subst (new old tree &key key test test-not)
  "Return TREE with the subtrees that satisfy the test with OLD replaced by NEW."
  (sxcl--list-subst new (lambda (subtree) (sxcl--list-test old subtree nil test test-not)) tree key))

(defun subst-if (new predicate tree &key key)
  "Return TREE with the subtrees that satisfy PREDICATE replaced by NEW."
  (sxcl--list-subst new predicate tree key))

(defun subst-if-not (new predicate tree &key key)
  "Return TREE with the subtrees that do not satisfy PREDICATE replaced by NEW."
  (sxcl--list-subst new (lambda (subtree) (not (funcall predicate subtree))) tree key))

(defun sxcl--list-nsubst (new predicate tree key)
  "Replace the subtrees of TREE that satisfy PREDICATE with NEW in place, and
return TREE, or NEW if TREE itself satisfies it. Callers may hold conses of
TREE, as SUBST's result would not let them see the replacements."
  (cond ((funcall predicate (sxcl--list-key key tree)) new)
        ((atom tree) tree)
        (t (let ((cons tree))
             (loop
               (let ((car (sxcl--list-nsubst new predicate (car cons) key)))
                 (unless (eq car (car cons))
                   (setf (car cons) car)))
               (let ((cdr (cdr cons)))
                 (cond ((funcall predicate (sxcl--list-key key cdr))
                        (setf (cdr cons) new)
                        (return))
                       ((atom cdr) (return))
                       (t (setq cons cdr))))))
           tree)))

(defun nsubst (new old tree &key key test test-not)
  "Like SUBST, but replace the subtrees of TREE in place."
  (sxcl--list-nsubst new (lambda (subtree) (sxcl--list-test old subtree nil test test-not)) tree key))

(defun nsubst-if (new predicate tree &key key)
  "Like SUBST-IF, but replace the subtrees of TREE in place."
  (sxcl--list-nsubst new predicate tree key))

(defun nsubst-if-not (new predicate tree &key key)
  "Like SUBST-IF-NOT, but replace the subtrees of TREE in place."
  (sxcl--list-nsubst new (lambda (subtree) (not (funcall predicate subtree))) tree key))

(defun sublis (alist tree &key key test test-not)
  "Return TREE with the subtrees that are keys of ALIST replaced by their data."
  (labels ((walk (subtree)
             (let ((entry (assoc (sxcl--list-key key subtree) alist :test test :test-not test-not)))
               (cond (entry (cdr entry))
                     ((atom subtree) subtree)
                     (t (let ((car (walk (car subtree)))
                              (cdr (walk (cdr subtree))))
                          (cond ((and (eq car (car subtree)) (eq cdr (cdr subtree))) subtree)
                                (t (cons car cdr)))))))))
    (walk tree)))

(defun nsublis (alist tree &key key test test-not)
  "Like SUBLIS, but replace the subtrees of TREE in place."
  (labels ((entry (subtree)
             (assoc (sxcl--list-key key subtree) alist :test test :test-not test-not))
           (walk (subtree)
             (let ((entry (entry subtree)))
               (cond (entry (cdr entry))
                     ((atom subtree) subtree)
                     (t (let ((cons subtree))
                          (loop
                            (let ((car (walk (car cons))))
                              (unless (eq car (car cons))
                                (setf (car cons) car)))
                            (let* ((cdr (cdr cons))
                                   (entry (entry cdr)))
                              (cond (entry
                                     (setf (cdr cons) (cdr entry))
                                     (return))
                                    ((atom cdr) (return))
                                    (t (setq cons cdr))))))
                        subtree)))))
    (walk tree)))



(defun get-properties (plist indicators)
  "Return the first property of PLIST whose indicator is in INDICATORS: its
indicator, its value, and the tail of PLIST that starts with it."
  (loop
    (cond ((atom plist) (sxcl--list-check-list-end plist) (return (values nil nil nil)))
          ((member (car plist) indicators :test 'eq)
           (return (values (car plist) (car (cdr plist)) plist)))
          (t (setq plist (cdr (cdr plist)))))))

;; Positional and composed list accessors use the existing cons cells.
(defmacro sxcl--list-writers ()
  (let ((forms nil) (index 1))
    (dolist (name '(second third fourth fifth sixth seventh eighth ninth tenth))
      (push `(defun (setf ,name) (value items)
               (sxcl--write-nth ,index items value)) forms)
      (incf index))
    (dolist (name '(caar cadr cdar cddr caaar caadr cadar caddr cdaar cdadr cddar cdddr
                    caaaar caaadr caadar caaddr cadaar cadadr caddar cadddr
                    cdaaar cdaadr cdadar cdaddr cddaar cddadr cdddar cddddr))
      (let* ((text (elisp:symbol-name name))
             (setter (if (char= (aref text 1) #\a) 'setcar 'setcdr))
             (target (intern (upcase (concat "c" (substring text 2))) :cl)))
        (push `(defun (setf ,name) (value items)
                 (,setter (,target items) value)) forms)))
    (cons 'progn forms)))

(sxcl--list-writers)

;; Generalized places and modifying macros, adapted from Miser
;; src/kernel/setf.lisp. See MISER-LICENSE.
(defun sxcl--modify-call (place env function args)
  (multiple-value-bind (vars inputs stores write read) (get-setf-expansion place env)
    (unless (= (length stores) 1) (error "Expected one store variable"))
    (let ((temps (mapcar (lambda (arg) (gensym)) args)) (store (car stores)))
      `(let* (,@(sxcl--place-bindings vars inputs)
              ,@(sxcl--place-bindings temps args)
              (,store (,function ,read ,@temps)))
         ,write ,store))))

(defmacro define-modify-macro (name params function &optional doc)
  (let ((place (gensym)) (env (gensym)) (args nil) (rest nil) (tail params))
    (while tail
      (let ((item (pop tail)))
        (cond ((eq item '&optional))
              ((memq item '(&rest &body)) (setq rest (pop tail)))
              ((memq item '(&key &aux)) (error "Unsupported modifier argument %S" item))
              (t (push (if (consp item) (car item) item) args)))))
    `(defmacro ,name (,place &environment ,env ,@(sxcl--quoted-defaults params))
       ,@(when doc (list doc))
       (sxcl--modify-call ,place ,env ',function (list* ,@(nreverse args) ,rest)))))

(defun sxcl--update-plist (plist key value remove)
  (let ((head (cons nil plist)))
    (do ((tail head (cddr tail))) ((null (cdr tail)))
      (unless (consp (cddr tail)) (error "Malformed property list"))
      (when (eq key (cadr tail))
        (if remove (setcdr tail (cdr (cddr tail)))
          (setcar (cddr tail) value))
        (return-from sxcl--update-plist (values (cdr head) t))))
    (values (if remove plist (cons key (cons value plist))) nil)))

(defmacro remf (place indicator &environment env)
  (multiple-value-bind (vars inputs stores write read) (get-setf-expansion place env)
    (let ((key (gensym)) (removed (gensym)))
      `(let* (,@(sxcl--place-bindings vars inputs) (,key ,indicator))
         (multiple-value-bind (,(car stores) ,removed)
             (sxcl--update-plist ,read ,key nil t)
           ,write ,removed)))))

(define-setf-expander getf (place indicator &optional default &environment env)
  (multiple-value-bind (vars inputs stores write read) (get-setf-expansion place env)
    (let ((key (gensym)) (fallback (gensym)) (value (gensym)))
      (values (append vars (list key fallback)) (append inputs (list indicator default))
              (list value)
              `(let ((,(car stores) (sxcl--update-plist ,read ,key ,value nil)))
                 ,write ,value)
              `(getf ,read ,key ,fallback)))))

(define-setf-expander apply (fn &rest args)
  (unless (and args (eq (car-safe fn) 'function) (symbolp (cadr fn)))
    (error "Expected a function name and arguments in APPLY place"))
  (let* ((temps (mapcar (lambda (arg) (gensym)) args))
         (store (gensym)) (op (cadr fn)) (updater (elisp:get op 'sxcl-updater)))
    (values temps args (list store)
            (if updater
                `(apply (function ,updater) ,@(butlast temps)
                        (append ,(car (last temps)) (list ,store)))
              `(apply (function (setf ,op)) ,store ,@temps))
            `(apply ,fn ,@temps))))
