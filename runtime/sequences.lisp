;;;; sequences.lisp --- Common Lisp operations on native editor sequences
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl--store-aref (array &rest tail)
  (let ((index (first tail)))
    (if (and (not (sxcl--array-header array)) (cdr tail) (null (cddr tail))
             (integerp index) (>= index 0)
             (or (elisp:recordp array) (and (elisp:arrayp array) (< index (elisp:length array)))))
        (elisp:aset array index (second tail))
      (sxcl--array-access array (sxcl--row-index array (butlast tail) t) t (car (last tail))))))

(defun sxcl--cl-elt (sequence index)
  (unless (and (integerp index) (>= index 0))
    (error 'type-error :datum index :expected-type '(integer 0)))
  (if (listp sequence)
      (let ((tail (nthcdr index sequence)))
        (unless (consp tail) (sxcl--check-index index (length sequence)))
        (car tail))
    (aref sequence (sxcl--check-index index (length sequence)))))

(defun sxcl--cl-copy-seq (seq)
  (sxcl--require-sequence seq)
  (if (or (sxcl--array-header seq) (elisp:bit-vector-p seq)) (subseq seq 0)
    (elisp:copy-seq seq)))

(defun sxcl--cl-string-equal (x y &key (start1 0) (start2 0) end1 end2)
  (let ((a (if (elisp:stringp x) x (sxcl--sequence-value (string x))))
        (b (if (elisp:stringp y) y (sxcl--sequence-value (string y)))))
    (elisp:string= (if (and (= start1 0) (not end1)) a (subseq a start1 end1))
                   (if (and (= start2 0) (not end2)) b (subseq b start2 end2)))))

(defun sxcl--cl-fill (seq item &key (start 0) end)
  (let ((limit (sxcl--sequence-end seq start end)))
    (if (sxcl--array-header seq)
        (while (< start limit) (sxcl--store-aref seq start item) (incf start))
      (elisp:fill seq item :start start :end limit)))
  seq)

(defun sxcl--cl-nreverse (seq)
  (sxcl--require-sequence seq)
  (if (or (listp seq)
          (and (not (sxcl--array-header seq)) (not (elisp:stringp seq))))
      (elisp:nreverse seq)
    (let ((left 0) (right (1- (length seq))))
      (while (< left right)
        (let ((saved (aref seq left)))
          (sxcl--store-aref seq left (aref seq right))
          (sxcl--store-aref seq right saved))
        (setq left (1+ left) right (1- right)))
      seq)))

(defun sxcl--cl-reverse (seq)
  (sxcl--require-sequence seq)
  (if (sxcl--array-header seq) (nreverse (copy-seq seq))
    (elisp:reverse seq)))

(defun sxcl--sequence-value (seq)
  (sxcl--require-sequence seq)
  (if (sxcl--array-header seq)
      (let ((copy (sxcl--allocate-elements (array-element-type seq) (length seq)
                                           (cond ((eq (array-element-type seq) 'bit) 0)
                                                 ((eq (array-element-type seq) 'character) #\Space)))))
        (dotimes (i (length seq) copy) (elisp:aset copy i (aref seq i))))
    seq))

(defun sxcl--sequence-end (seq start end)
  ;; SXEmacs permits negative offsets from the end. Check both ranges
  ;; before a destructive operation starts writing the first element.
  (let* ((size (length seq)) (limit (or end size)))
    (unless (and (integerp start) (<= 0 start) (<= start size))
      (error 'type-error :datum start :expected-type (list 'integer 0 size)))
    (unless (integerp limit)
      (error 'type-error :datum limit :expected-type '(integer 0)))
    (unless (and (<= start limit) (<= limit size))
      (error 'type-error :datum limit :expected-type (list 'integer start size)))
    limit))

(defun sxcl--cl-subseq (seq start &optional end)
  (let ((limit (sxcl--sequence-end seq start end)))
    (if (or (sxcl--array-header seq) (elisp:bit-vector-p seq))
        (let ((result (make-array (- limit start) :element-type (array-element-type seq))))
          (dotimes (i (- limit start) result)
            (sxcl--store-aref result i (aref seq (+ start i)))))
      (elisp:subseq seq start limit))))

(defun sxcl--cl-replace (dest source &key (start1 0) end1 (start2 0) end2)
  (let ((stop1 (sxcl--sequence-end dest start1 end1))
        (stop2 (sxcl--sequence-end source start2 end2)))
    (if (or (sxcl--array-header dest) (sxcl--array-header source)
            (elisp:bit-vector-p dest) (elisp:bit-vector-p source))
        (let* ((n (min (- stop1 start1) (- stop2 start2)))
               (copy (subseq source start2 (+ start2 n))))
          (dotimes (i n)
            (sxcl--write-elt dest (+ start1 i) (elt copy i))))
      (elisp:replace dest source :start1 start1 :end1 stop1 :start2 start2 :end2 stop2))
    dest))

(defun sxcl--write-subseq (seq start &rest args)
  (destructuring-bind (first &optional (second nil end-given)) args
    (let ((new (if end-given second first)))
      (replace seq new :start1 start :end1 (when end-given first))
      new)))

(defun sxcl--cl-map-into (dest function &rest sequences)
  ;; An output fill pointer limits reads, but MAP-INTO can use all
  ;; allocated cells. Publish the new active length after traversal.
  (sxcl--require-sequence dest)
  (let* ((fp (and (vectorp dest) (array-has-fill-pointer-p dest)))
         (limit (if fp (array-total-size dest) (length dest)))
         (tails (copy-sequence sequences))
         (tail (when (listp dest) dest)))
    (dolist (seq sequences) (setq limit (min limit (length seq))))
    (dotimes (index limit)
      (let ((cursor tails) (args nil))
        (while cursor
          (if (consp (car cursor))
              (progn (push (caar cursor) args) (setcar cursor (cdar cursor)))
            (push (aref (car cursor) index) args))
          (setq cursor (cdr cursor)))
        (let ((value (apply function (nreverse args))))
          (if tail
              (progn (setcar tail value) (setq tail (cdr tail)))
            (sxcl--store-aref dest index value)))))
    (when fp (sxcl--store-fill-pointer dest limit))
    dest))

;; The editor's sequence operators accept native strings and vectors.
;; Materialize only an indirect vector's active prefix at that boundary.
(defun sxcl--sequence-keys (args accepted)
  ;; Elisp's CL library recognizes extra options, rejects :allow-other-keys
  ;; itself and searches values as if they were keys. Forward only the
  ;; leftmost occurrence of each supported keyword.
  (when args
    (let ((result nil))
      (dolist (pair (sxcl--keywords args accepted nil) result)
        (when (memq (car pair) accepted)
          (push (cdr pair) result)
          (push (car pair) result))))))

(defmacro sxcl--sequence-readers (&rest entries)
  (cons 'progn
        (mapcar (lambda (entry)
                  `(defun ,(car entry) (item sequence &rest keys)
                     (apply #',(cadr entry) item (sxcl--sequence-value sequence)
                            (sxcl--sequence-keys keys '(:from-end :start :end :key ,@(cddr entry))))))
                entries)))

(sxcl--sequence-readers
 (reduce elisp:reduce :initial-value) (find elisp:find :test :test-not) (find-if elisp:find-if)
 (find-if-not elisp:find-if-not) (position elisp:position :test :test-not)
 (position-if elisp:position-if) (position-if-not elisp:position-if-not))

(defun sxcl--like-sequence (seq result)
  (if (sxcl--array-header seq)
      (make-array (length result) :element-type (array-element-type seq)
                  :initial-contents result)
    result))

(defun remove (item seq &rest keys)
  (sxcl--like-sequence seq (apply #'elisp:remove* item (sxcl--sequence-value seq)
                                 (sxcl--sequence-keys keys '(:from-end :start :end :count :key :test :test-not)))))

(defun remove-if (predicate seq &rest keys)
  (sxcl--like-sequence seq (apply #'elisp:remove-if predicate (sxcl--sequence-value seq)
                                 (sxcl--sequence-keys keys '(:from-end :start :end :count :key)))))

(defun remove-if-not (predicate seq &rest keys)
  (sxcl--like-sequence seq (apply #'elisp:remove-if-not predicate (sxcl--sequence-value seq)
                                 (sxcl--sequence-keys keys '(:from-end :start :end :count :key)))))

(defun sxcl--comparison-keys (keys)
  (sxcl--sequence-keys keys '(:test :test-not :key :from-end :start1 :end1 :start2 :end2)))

(defun search (a b &rest keys)
  (apply #'elisp:search (sxcl--sequence-value a) (sxcl--sequence-value b)
         (sxcl--comparison-keys keys)))

(defun mismatch (a b &rest keys)
  ;; The host reports the differing element in both directions. CL
  ;; reports the boundary after that element when scanning backwards.
  (let* ((options (sxcl--comparison-keys keys))
         (index (apply #'elisp:mismatch (sxcl--sequence-value a) (sxcl--sequence-value b) options)))
    (if (and index (getf options :from-end)) (1+ index) index)))

(defun sxcl--native-sequences (sequences)
  (mapcar #'sxcl--sequence-value sequences))

(defun sxcl--host-sequence-type (type)
  ;; The host dispatches on its own type symbols, even for a native vector.
  (cond ((eq type 'list) 'elisp:list)
        ((eq type 'vector) 'elisp:vector)
        ((memq type '(string simple-string)) 'elisp:string)))

(defun map (type function first &rest others)
  (dolist (seq (cons first others))
    (when (listp seq) (unless (list-length seq) (error "Circular sequence"))))
  (if (memq type '(nil list vector string))
      (apply #'elisp:map (sxcl--host-sequence-type type) function (sxcl--sequence-value first)
             (sxcl--native-sequences others))
    (let* ((sources (cons first others))
           (size (apply #'min (mapcar #'length sources))))
      (apply #'map-into (make-sequence type size) function sources))))

(defun concatenate (type &rest sequences)
  (if (memq type '(list vector string simple-string))
      (apply #'elisp:concatenate (sxcl--host-sequence-type type)
             (sxcl--native-sequences sequences))
    (let ((out (make-sequence type (apply #'+ (mapcar #'length sequences)))) (start 0))
      (dolist (seq sequences out)
        (replace out seq :start1 start)
        (incf start (length seq))))))

(defun sxcl--check-predicate-sequences (predicate first others)
  ;; Validate even when a preceding empty sequence prevents all calls.
  (unless (or (functionp predicate) (symbolp predicate))
    (error 'type-error :datum predicate :expected-type '(or function symbol)))
  (dolist (seq (cons first others))
    (unless (or (listp seq) (vectorp seq))
      (error 'type-error :datum seq :expected-type 'sequence))))

(defun some (predicate first &rest others)
  (sxcl--check-predicate-sequences predicate first others)
  (apply #'elisp:some predicate (sxcl--sequence-value first) (sxcl--native-sequences others)))

(defun every (predicate first &rest others)
  (sxcl--check-predicate-sequences predicate first others)
  (apply #'elisp:every predicate (sxcl--sequence-value first) (sxcl--native-sequences others)))

(defun notany (predicate first &rest others)
  (not (apply #'some predicate first others)))

(defun notevery (predicate first &rest others)
  (not (apply #'every predicate first others)))

(defun sxcl--update-sequence (operation seq predicate keys)
  (let ((result (apply operation (sxcl--sequence-value seq) predicate
                       (sxcl--sequence-keys keys '(:key)))))
    (if (sxcl--array-header seq) (replace seq result) result)))

(defun sort (seq predicate &rest keys)
  (sxcl--update-sequence #'elisp:sort* seq predicate keys))

(defun stable-sort (seq predicate &rest keys)
  (sxcl--update-sequence #'elisp:stable-sort seq predicate keys))

(defun sxcl--delete-elements (operation item seq keys)
  (let ((result (apply operation item (sxcl--sequence-value seq)
                       (sxcl--sequence-keys keys
                         (if (eq operation #'elisp:delete*)
                             '(:from-end :start :end :count :key :test :test-not)
                           '(:from-end :start :end :count :key))))))
    (if (and (sxcl--array-header seq) (array-has-fill-pointer-p seq))
        (progn
          (replace seq result)
          (sxcl--store-fill-pointer seq (length result))
          seq)
      (sxcl--like-sequence seq result))))

(defun delete (item seq &rest keys)
  (sxcl--delete-elements #'elisp:delete* item seq keys))

(defun delete-if (predicate seq &rest keys)
  (sxcl--delete-elements #'elisp:delete-if predicate seq keys))

(defun delete-if-not (predicate seq &rest keys)
  (sxcl--delete-elements #'elisp:delete-if-not predicate seq keys))

(defun list* (first &rest others)
  ;; Allocate the spine and keep the caller's final argument as the tail.
  (let ((spine nil) (tail first))
    (dolist (item others)
      (push tail spine)
      (setq tail item))
    (dolist (item spine tail)
      (push item tail))))
