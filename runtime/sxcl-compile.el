;;; sxcl-compile.el --- SXEmacs bytecode with package identity
;; SPDX-License-Identifier: GPL-3.0-or-later

;; A file contains a header and one record per top-level form. SXEmacs
;; already writes bytecode and labels gensyms with #n= and #n#. Its printer
;; treats everything outside the global obarray as a gensym. Record which
;; of those labels denote package symbols or SETF names, leaving real
;; gensyms (including lexical cells) private to their original code.
;; Version 2 expanders take the whole form and its lexical environment.
;; Version 3 links CLOS operations through the CL package.
;; Older files call the Elisp cells that EIEIO is allowed to replace.
;; Version 4 carries the keyword policy in generated generic and method calls.
;; Version 5 binds CL conditions and dynamic handler clusters.
;; Version 6 routes array access through CL rather than Elisp record slots.
;; Versions 7 and 8 added graph and structure literals.
;; Version 9 uses UTF-8 for all units and CL bindings for list operations.
;; Text constants use scalar values independently of Mule storage.
;; Version 10 separates CL strings and declaration bindings from Elisp.
;; Version 11 links CL character conversions and numeric operations.
;; Version 12 gives CL string comparisons and MAKE-STRING their own cells.
;; Version 13 separates CL property and function access from editor metadata.
;; Version 14 links CL FBOUNDP and records closure names and lexical context.
;; Version 15 records the runtime ABI independently of the Git build label.
;; Bump the format for incompatible VM instructions or closure conventions.
;; Version 16 adds compiled creation and initialization forms and references
;; to literals defined by earlier records of this file.
;; Version 17 distinguishes the CL FLOAT symbol from the editor primitive.
;; Version 18 relocates CL-USER symbols. Older bytecode irreversibly
;; merged them with Elisp globals, even for variable and function writes.
;; Version 19 links private CL operators previously saved as Elisp names.
;; Version 20 relocates ordinary CL functions independently of Elisp.
;; Version 22 adds guarded CL numeric and vector bytecodes.
;; Version 23 adds native floating-point slots in bytecode frames.
;; Version 24 adds native integer slots and immediate operands.
(defconst sxcl--file-version 24)
(defconst sxcl--vm-abi
  (vector 'sxcl-vm emacs-major-version emacs-minor-version emacs-patch-level
          emacs-beta-version most-positive-fixnum
          (featurep 'mule) (featurep 'bignum) (featurep 'ratio)
          (featurep 'bigfloat) (featurep 'fpfloat)))

(defun sxcl--pathname-class-p (class)
  (and class (or (eq (sxcl--class-symbol class) (car (sxcl--exported sxcl--cl "pathname")))
                 (eq (sxcl--class-symbol class) (car (sxcl--exported sxcl--cl "logical-pathname"))))))

;; Compiler keys are object identities, loader keys are file-local numbers.
;; Nested COMPILE-FILE and LOAD calls bind their own table.
(defvar sxcl--file-objects nil)

(defun sxcl--note-literal (value)
  ;; CL VECTORP also includes strings. Sharing of ordinary strings by
  ;; the bootstrap compiler is incidental and must not alter the file.
  (when (or (consp value) (vectorp value) (hash-table-p value)
            (recordp value) (sxcl--instance-class value))
    (setq sxcl--graph-unit :check)))

(defun sxcl--literal-code (form)
  (let* ((sxcl--load-forms nil) (sxcl--compiling t)
         (code (sxcl--emit form nil nil)))
    (sxcl--compile-lowered
     (list 'lambda nil (lexical--finish (sxcl--prepend-load-forms code))))))

(defun sxcl--literal-plan (object)
  (let ((id (gethash object sxcl--file-objects)))
    (if id (list :load-ref id)
      (let ((forms (sxcl--literal-forms object))
            (number (hash-table-count sxcl--file-objects)))
        (puthash object number sxcl--file-objects)
        (list :load-form
              (vector number (sxcl--literal-code (aref forms 0))
                      (and (aref forms 1) (sxcl--literal-code (aref forms 1)))))))))

(defun sxcl--split-constants (fn)
  ;; The host bytecode printer already labels uninterned symbols. Give
  ;; each repeated container and each indirect array such a name.
  (let ((work (list fn)) (seen (make-hash-table :test 'eq))
        (names (make-hash-table :test 'eq))
        (plans (make-hash-table :test 'eq))
        (required (eq sxcl--graph-unit t)) nodes bindings)
    (while work
      (let ((item (pop work)))
        (cond ((compiled-function-p item)
               (push (compiled-function-constants item) work))
              ((or (consp item) (arrayp item) (hash-table-p item) (sxcl--complex-p item)
                   (sxcl--array-header item) (sxcl--instance-class item))
               (let* ((old (gethash item seen)) (header (sxcl--array-header item))
                      (class (sxcl--instance-class item))
                      (custom (or (hash-table-p item) (sxcl-package-p item) (sxcl--class-symbol item)
                                  (and class (or (not (sxcl--pathname-class-p class))
                                                 (sxcl--path-components item))))))
                 (when (or header class custom (sxcl--complex-p item))
                   (setq required t))
                 (when (and (or old header class custom (sxcl--complex-p item))
                            (not (gethash item names)))
                   (puthash item (make-symbol "literal") names)
                   (push item nodes))
                 (unless old
                   (puthash item t seen)
                   (cond (custom
                          ;; Follow only the constants in the specified forms.
                          ;; An omitted slot can even hold an open editor buffer.
                          (let ((plan (sxcl--literal-plan item)))
                            (puthash item plan plans)
                            (when (eq (car plan) :load-form)
                              (push (aref (cadr plan) 1) work)
                              (push (aref (cadr plan) 2) work))))
                         (class nil)
                         (header (push (aref header 3) work))
                         ((consp item) (push (cdr item) work) (push (car item) work))
                         ((vectorp item)
                          (dotimes (i (length item)) (push (aref item i) work))))))))))
    (unless required (setq nodes nil))
    (dolist (node nodes)
      (let* ((header (sxcl--array-header node))
             (class (sxcl--instance-class node))
             (plan (gethash node plans))
             (fields (cond (plan (cadr plan))
                           ((sxcl--pathname-class-p class) (sxcl--path-text node))
                           (header header)
                           ((sxcl--complex-p node) (vector (aref node 1) (aref node 2)))
                           ((consp node) (vector (car node) (cdr node)))
                           (t (copy-sequence node)))))
        (push (list (gethash node names)
                    (cond (plan (car plan)) ((sxcl--pathname-class-p class) :pathname)
                          (header :array) ((sxcl--complex-p node) :complex)
                          ((consp node) :cons) (t :sequence))
                    (sxcl--map-symbols fields 'identity names 'sxcl--link-code))
              bindings)))
    (cons (if nodes (sxcl--link-code fn 'identity names) fn) bindings)))

(defun sxcl--write-unit (pos class fn)
  ;; A user's display rounding must never alter constants saved in bytecode.
  (let ((sxcl--bytecode-io t) (print-readably t) (float-output-format nil) (print-gensym '(t)) (print-gensym-alist nil)
        (print-escape-newlines t) (print-level nil) (print-length nil)
        (payload (if sxcl--graph-unit (sxcl--split-constants fn) (list fn)))
        bindings)
    (insert "(")
    (prin1 (cons pos (cons class payload)) (current-buffer))
    (dolist (entry print-gensym-alist)
      (let* ((label (car entry))
             (accessor (get label 'sxcl-accessor))
             (sym (or accessor label))
             (home (get sym 'sxcl-home)))
        (when (or home accessor)
          (push (list label (and home (sxcl-package-name home))
                      (symbol-name sym) (and accessor t)) bindings))))
    (insert " ")
    (prin1 bindings (current-buffer))
    (insert ")\n")))

;; A nested COMPILE-FILE has its own output and record count.
(defvar sxcl--file-output nil)
(defvar sxcl--unit-count 0)

(defun sxcl--compile-lowered (code)
  ;; SXCL has resolved lexical cells and dynamic bindings already. A
  ;; lexical Elisp caller must not send these forms through a second
  ;; source pass. Only change the binding around the backend invocation.
  ;; Load the option's global default before dynamically binding it.
  (unless (boundp 'byte-compile-delete-errors) (require 'bytecomp))
  ;; A discarded result can still signal a condition. Effect-only
  ;; expressions must run inside their enclosing CL handlers.
  (let ((lexical-binding nil) (byte-compile-delete-errors nil))
    (if (eq (type-of code) 'sxcl-closure)
        (sxcl--compile-closure code)
      (byte-compile code))))

(defun sxcl--compile-unit (sxcl-form sxcl-code sxcl-mode)
  (when (eq (car-safe sxcl-form) 'sxcl--primitive)
    (setq sxcl-form (cdr sxcl-form)))
  (let ((sxcl-head (car-safe sxcl-form)))
    ;; Tell the Elisp compiler about specials without assigning a value
    ;; to the variable in the compiling editor.
    (when (memq sxcl-head '(defvar defparameter))
      (put (sxcl--check-special (cadr sxcl-form)) 'sxcl-special t)
      (push (cadr sxcl-form) current-load-list))
    (let ((sxcl-fn (sxcl--compile-lowered (list 'lambda nil sxcl-code))))
      (with-current-buffer sxcl--file-output
        (sxcl--write-unit (nth 2 sxcl--origin) sxcl--class-source sxcl-fn))
      (setq sxcl--unit-count (1+ sxcl--unit-count))
      (when (or (eq sxcl-mode :both) (memq sxcl-head '(defpackage in-package defmacro)))
        (funcall sxcl-fn)))))

(defun sxcl--compiled-path (file &optional output)
  (expand-file-name
   (or output (if (string-match "\\.\\(lisp\\|sxcl\\)\\'" file)
                  (concat (file-name-sans-extension file) ".sxclc")
                (concat file ".sxclc")))))

(defun sxcl-compile-file (file &optional output)
  "Compile trusted SXCL source FILE to OUTPUT, defaulting to a .sxclc file.
Compilation runs package declarations, macro definitions and helpers
selected by EVAL-WHEN. Ordinary effects run at load time."
  (interactive "fCompile SXCL file: ")
  (if (interactive-p)
      (sxcl--compile-for-editor file output)
    (sxcl--compile-file-1 file output)))

(defvar sxcl--compile-classes nil
  "Class identities visible to macros in the current compilation unit.")

(defun sxcl--compile-file-1 (file output &optional source)
  "Compile FILE or a selected SOURCE snapshot with FILE's original offsets."
  (let* ((file (expand-file-name file))
         (output (sxcl--compiled-path file output))
         (*package* *package*) (*readtable* *readtable*)
         (*compile-file-pathname* (sxcl--file-context file))
         (*compile-file-truename* (sxcl--file-context (file-truename file)))
         (sxcl--debug-build nil)
         (current-load-list (list file))
         (sxcl--compile-classes (make-hash-table :test 'eq))
         (sxcl--file-objects (make-hash-table :test 'eq))
         (sxcl--unit-count 0)
         (sxcl--file-output (generate-new-buffer " *sxcl-compile*")))
    (unwind-protect
        (progn
          (when (or (equal (file-truename file) (file-truename output))
                    (and (file-exists-p output)
                         (equal (nthcdr 10 (file-attributes file))
                                (nthcdr 10 (file-attributes output)))))
            (error "Refusing to overwrite SXCL source %s" file))
          (sxcl--map-source
           (or source (sxcl--file-input file))
           (lambda (entry)
             (let ((sxcl--origin (list nil file (car entry))) (sxcl--class-source nil))
               (sxcl--build-at file (car entry) :compile)
               (let ((form (sxcl--resolve-form (cdr entry) sxcl--read-resolved)))
                 (when sxcl--compile-report (sxcl--report-form form))
                 (sxcl--top-level form nil :file))))
           file)
          (with-current-buffer sxcl--file-output
            (goto-char (point-min))
            (let ((print-length nil) (print-level nil) (print-readably t)
                  (print-escape-newlines t))
              (prin1 (list 'sxcl-bytecode sxcl--file-version sxcl--vm-abi file sxcl--unit-count)
                     (current-buffer)))
            (insert "\n")
            (let ((coding-system-for-write (sxcl--file-coding)))
              (write-region (point-min) (point-max) output nil 'silent)))
          output)
      (kill-buffer sxcl--file-output))))

(defun sxcl--link-code (fn transform seen)
  ;; Reconstruct nested functions before execution. Supplying an explicit
  ;; nil interactive spec is different from omitting it altogether.
  (let ((spec (compiled-function-interactive fn)))
    (apply 'make-byte-code
           (sxcl--map-symbols (compiled-function-arglist fn) transform seen 'sxcl--link-code)
           (compiled-function-instructions fn)
           (sxcl--map-symbols (compiled-function-constants fn) transform seen 'sxcl--link-code)
           (compiled-function-stack-depth fn)
           (compiled-function-doc-string fn)
           (cdr spec))))

(defconst sxcl--creating-literal (make-symbol "creating-literal"))
(defconst sxcl--missing-literal (make-symbol "missing-literal"))

(defun sxcl--link-literal-fields (fields links pending)
  (sxcl--map-symbols fields
                     (lambda (name) (sxcl--resolve-literal name links pending))
                     (make-hash-table :test 'eq) 'sxcl--link-code))

(defvar sxcl--literal-waiters nil)
(defvar sxcl--linking-initializer nil)

(defun sxcl--initialize-literal (init links pending)
  ;; A creation dependency may itself need the object being created.
  ;; Only an initialization form can wait. Retry linking its code when
  ;; that identity becomes available, without running user code twice.
  (let ((code (let ((sxcl--linking-initializer t))
                (catch 'sxcl--literal-blocked
                  (sxcl--link-literal-fields init links pending)))))
    (if (symbolp code)
        (puthash code (cons init (gethash code sxcl--literal-waiters))
                 sxcl--literal-waiters)
      (funcall code))))

(defun sxcl--resolve-literal (label links pending)
  ;; Materialize dependencies before executing a creation form. Ordinary
  ;; containers have identities already and can refer back to themselves.
  (let ((entry (gethash label pending)) (value (gethash label links label)))
    (cond ((eq entry sxcl--creating-literal)
           (if sxcl--linking-initializer
               (throw 'sxcl--literal-blocked label)
             (error "Circular dependency between MAKE-LOAD-FORM creation forms")))
          ((null entry) value)
          ((eq (cadr entry) :load-form)
           (puthash label sxcl--creating-literal pending)
           (let* ((plan (nth 2 entry))
                  (create (unwind-protect
                              (sxcl--link-literal-fields (aref plan 1) links pending)
                            (puthash label entry pending)))
                  (instance (funcall create))
                  (init (aref plan 2)))
             (puthash (aref plan 0) instance sxcl--file-objects)
             (puthash label instance links)
             (remhash label pending)
             (when init (sxcl--initialize-literal init links pending))
             (let ((waiting (gethash label sxcl--literal-waiters)))
               (remhash label sxcl--literal-waiters)
               (dolist (form waiting)
                 (sxcl--initialize-literal form links pending)))
             instance))
          (t
           (remhash label pending)
           (let ((fields (unwind-protect
                             (sxcl--link-literal-fields (nth 2 entry) links pending)
                           (puthash label entry pending))))
             (remhash label pending)
             (case (cadr entry)
               (:structure
                ;; Original slot records in format 14 and 15.
                (let ((slots (cdr (sxcl--instance-storage value))) (items (aref fields 2)) (i 0))
                  (unless (and (equal (aref fields 1) (mapcar 'car slots))
                               (= (length slots) (length items)))
                    (error "Recompile after changing structure %S" (aref fields 0)))
                  (dolist (slot slots)
                    (setcdr slot (aref items i))
                    (setq i (1+ i)))))
               (:array (aset value 1 fields))
               (:cons (setcar value (aref fields 0)) (setcdr value (aref fields 1)))
               (:sequence (when (vectorp value)
                            (dotimes (i (length value)) (aset value i (aref fields i)))))))
           value))))

(defun sxcl--join-constants (nodes links)
  (let ((pending (make-hash-table :test 'eq))
        (sxcl--literal-waiters (make-hash-table :test 'eq))
        (sxcl--linking-initializer nil))
    (dolist (entry nodes)
      (let ((label (car entry)) (fields (nth 2 entry)))
        (puthash label entry pending)
        (puthash label
                 (case (cadr entry)
                   (:load-form nil)
                   (:load-ref
                    (let ((item (gethash fields sxcl--file-objects sxcl--missing-literal)))
                      (when (eq item sxcl--missing-literal)
                        (error "Unknown SXCL file literal %d" fields))
                      item))
                   (:pathname (funcall (car (sxcl--exported sxcl--cl "pathname")) fields))
                   (:structure
                    (let* ((symbol (aref fields 0))
                           (name (gethash symbol links symbol)))
                      (unless (get name 'sxcl-structure)
                        (error "Missing structure definition %S" name))
                      (sxcl--blank-instance (get name 'sxcl-class))))
                   (:array (record sxcl--array-tag nil))
                   (:complex (record sxcl--complex-tag (aref fields 0) (aref fields 1)))
                   (:cons (cons nil nil))
                   (:sequence fields)
                   (t (error "Unknown SXCL constant kind")))
                 links)))
    (dolist (entry nodes)
      (sxcl--resolve-literal (car entry) links pending))
    (unless (zerop (hash-table-count sxcl--literal-waiters))
      (error "Unresolved MAKE-LOAD-FORM initialization dependency"))))

(defun sxcl--link-symbol (home name setter)
  (let ((symbol (if home
                    (car (sxcl--intern-entry name (sxcl--global-package home)))
                  (intern name))))
    (if setter (sxcl--function-name (list 'setf symbol)) symbol)))

(defun sxcl--read-package-link (link)
  (unless (and (vectorp link) (= (length link) 3)
               (or (stringp (aref link 0))
                   (and (null (aref link 0)) (eq (aref link 2) t)))
               (stringp (aref link 1)) (memq (aref link 2) '(nil t)))
    (signal 'invalid-read-syntax (list "Invalid package symbol link")))
  (sxcl--link-symbol (aref link 0) (aref link 1) (aref link 2)))

(defun sxcl--print-package-link (object stream level)
  ;; An .elc prints each top-level form separately. Gensym labels cannot
  ;; preserve a package symbol shared between functions or with later loads.
  (when (symbolp object)
    (let* ((reader (get object 'sxcl-accessor))
           (symbol (or reader object))
           (home (get symbol 'sxcl-home)))
      (when (or reader home)
        (let ((custom-object-printer nil))
          (prin1 (record 'sxcl-package-symbol 'data
                         (vector (and home (sxcl-package-name home))
                                 (symbol-name symbol) (and reader t))) stream))
        t))))

(defvar byte-compile-print-functions nil)
(add-to-list 'byte-compile-print-functions 'sxcl--print-package-link)

(defun sxcl--link-unit (unit)
  (if (and (null (cadr unit)) (null (cdddr (car unit)))) (car unit)
    (let ((links (make-hash-table :test 'eq)))
      (dolist (entry (cadr unit))
        (puthash (car entry)
                 (sxcl--link-symbol (cadr entry) (nth 2 entry) (nth 3 entry))
                 links))
      (when (cdddr (car unit))
        (sxcl--join-constants (cdddr (car unit)) links))
      (sxcl--relocate-code (list (caar unit) (nth 1 (car unit)) (nth 2 (car unit))) links))))

(defun sxcl--compiled-file-p (file)
  ;; :OUTPUT-FILE may have any suffix. Check the ASCII header first.
  (or (string-match "\\.sxclc\\'" file)
      (with-temp-buffer
        (let ((magic "(sxcl-bytecode "))
          (insert-file-contents-literally file nil 0 (length magic))
          (equal (buffer-string) magic)))))

(defun sxcl--valid-node-p (entry)
  (and (listp entry) (= (length entry) 3) (symbolp (car entry))
       (let ((fields (nth 2 entry)))
         (case (cadr entry)
           (:load-form (and (vectorp fields) (= (length fields) 3)
                            (natnump (aref fields 0)) (compiled-function-p (aref fields 1))
                            (or (null (aref fields 2)) (compiled-function-p (aref fields 2)))))
           (:load-ref (natnump fields))
           (:pathname (stringp fields))
           (:complex (and (vectorp fields) (= (length fields) 2)
                          (numberp (aref fields 0)) (numberp (aref fields 1))))
           (:structure (and (vectorp fields) (= (length fields) 3)
                            (symbolp (aref fields 0)) (listp (aref fields 1))
                            (vectorp (aref fields 2))))
           (:cons (and (vectorp fields) (= (length fields) 2)))
           (:sequence (arrayp fields))
           (:array (and (vectorp fields) (= (length fields) 8)))))))

(defun sxcl--read-compiled (file)
  ;; Read every record before the first side effect. Linking must wait
  ;; until preceding DEFPACKAGE forms have established their namespaces.
  (with-temp-buffer
    (let ((coding-system-for-read (sxcl--file-coding))) (insert-file-contents file))
    (goto-char (point-min))
    (let* ((header (read (current-buffer))) (sxcl--bytecode-io t) (literal-count 0) units)
      (unless (and (eq (car-safe header) 'sxcl-bytecode)
                   (integerp (cadr header)) (stringp (nth 3 header))
                   (natnump (nth 4 header)))
        (error "Invalid SXCL bytecode header in %s" file))
      (unless (and (= (cadr header) sxcl--file-version)
                   (equal (nth 2 header) sxcl--vm-abi))
        (error "Recompile %s from source for SXCL format %d and this VM"
               file sxcl--file-version))
      (dotimes (i (nth 4 header))
        (let* ((unit (read (current-buffer))) (body (car-safe unit)))
          (unless (and (consp body) (natnump (car body)) (symbolp (cadr body))
                       (compiled-function-p (nth 2 body)) (listp (cadr unit))
                       (or (null (cdddr body))
                           (every 'sxcl--valid-node-p (cdddr body))))
            (error "Bad SXCL bytecode record %d in %s" (1+ i) file))
          ;; References are file-local and may only name a previous
          ;; record. Check the numbering before executing any code.
          (when (cdddr body)
            (let ((ids (make-hash-table :test 'eql))
                  (labels (make-hash-table :test 'eq)))
              (dolist (node (cdddr body))
                (when (gethash (car node) labels)
                  (error "Repeated SXCL literal label in %s" file))
                (puthash (car node) t labels)
                (case (cadr node)
                  (:load-ref
                   (unless (< (nth 2 node) literal-count)
                     (error "Invalid SXCL literal reference in %s" file)))
                  (:load-form
                   (let ((id (aref (nth 2 node) 0)))
                     (when (gethash id ids)
                       (error "Invalid SXCL literal definition in %s" file))
                     (puthash id t ids)))))
              (dotimes (j (hash-table-count ids))
                (unless (gethash (+ literal-count j) ids)
                  (error "Missing SXCL literal definition in %s" file)))
              (setq literal-count (+ literal-count (hash-table-count ids)))))
          (push unit units)))
      (skip-chars-forward " \t\r\n")
      (unless (eobp) (error "Trailing data in %s" file))
      (cons (nth 3 header) (nreverse units)))))

(defun sxcl-load-compiled-file (file &optional logical-file)
  "Load trusted SXCL bytecode FILE. Return the last form's values.
A staged build uses LOGICAL-FILE for the public load pathname."
  (interactive "fLoad compiled SXCL file: ")
  (let* ((sxcl-file-data (sxcl--read-compiled file))
         (sxcl--file-objects (make-hash-table :test 'eql))
         (file (or logical-file file))
         (*load-pathname* (sxcl--file-context file))
         (*load-truename* (sxcl--file-context (file-truename file)))
         (*package* *package*) (*readtable* *readtable*) sxcl-results)
    (dolist (sxcl-unit (cdr sxcl-file-data))
      (let* ((sxcl--origin (list nil (car sxcl-file-data) (caar sxcl-unit)))
             (sxcl--class-source nil))
        (sxcl--build-at (car sxcl-file-data) (caar sxcl-unit) :load)
        (let ((linked (sxcl--link-unit sxcl-unit)))
          (setq sxcl--class-source (cadr linked)
                sxcl-results (funcall (nth 2 linked))))
        (when (and sxcl--load-report sxcl-results)
          (sxcl--report-form (car sxcl-results)))))
    sxcl-results))

(provide 'sxcl-compile)
