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
(defconst sxcl--file-version 15)
(defconst sxcl--vm-abi
  (vector 'sxcl-vm emacs-major-version emacs-minor-version emacs-patch-level
          emacs-beta-version most-positive-fixnum
          (featurep 'mule) (featurep 'bignum) (featurep 'ratio)
          (featurep 'bigfloat) (featurep 'fpfloat)))

(defun sxcl--pathname-class-p (class)
  (and class (eq (aref class 1) (car (sxcl--exported sxcl--cl "pathname")))))

(defun sxcl--split-constants (fn)
  ;; The host bytecode printer already labels uninterned symbols. Give
  ;; each repeated container and each indirect array such a name.
  (let ((work (list fn)) (seen (make-hash-table :test 'eq))
        (names (make-hash-table :test 'eq)) nodes bindings)
    (while work
      (let ((item (pop work)))
        (cond ((compiled-function-p item)
               (push (compiled-function-constants item) work))
              ((or (consp item) (arrayp item) (sxcl--complex-p item)
                   (sxcl--array-header item) (sxcl--instance-class item))
               (let ((old (gethash item seen)) (header (sxcl--array-header item))
                     (class (sxcl--instance-class item)))
                 (when (and class (not (sxcl--pathname-class-p class))
                            (not (get (aref class 1) 'sxcl-structure)))
                   (error "Cannot save literal instance of %S" (aref class 1)))
                 (when (and (or old header class (sxcl--complex-p item)) (not (gethash item names)))
                   (puthash item (make-symbol "literal") names)
                   (push item nodes))
                 (unless old
                   (puthash item t seen)
                   (cond (class
                          (dolist (pair (cdr (sxcl--instance-storage item)))
                            (push (cdr pair) work)))
                         (header (push (aref header 3) work))
                         ((consp item) (push (cdr item) work) (push (car item) work))
                         ((vectorp item)
                          (dotimes (i (length item)) (push (aref item i) work))))))))))
    (dolist (node nodes)
      (let* ((header (sxcl--array-header node))
             (class (sxcl--instance-class node))
             (fields (cond ((sxcl--pathname-class-p class) (sxcl--path-text node))
                           (class
                            (let ((slots (cdr (sxcl--instance-storage node))))
                              (vector (aref class 1) (mapcar 'car slots)
                                      (vconcat (mapcar 'cdr slots)))))
                           (header header)
                           ((sxcl--complex-p node) (vector (aref node 1) (aref node 2)))
                           ((consp node) (vector (car node) (cdr node)))
                           (t (copy-sequence node)))))
        (push (list (gethash node names)
                    (cond ((sxcl--pathname-class-p class) :pathname)
                          (class :structure) (header :array) ((sxcl--complex-p node) :complex)
                          ((consp node) :cons) (t :sequence))
                    (sxcl--map-symbols fields 'identity names 'sxcl--link-code))
              bindings)))
    (cons (if nodes (sxcl--link-code fn 'identity names) fn) bindings)))

(defun sxcl--write-unit (pos class fn)
  ;; A user's display rounding must never alter constants saved in bytecode.
  (let ((print-readably t) (float-output-format nil) (print-gensym '(t)) (print-gensym-alist nil)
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
  (let ((lexical-binding nil))
    (if (eq (type-of code) 'sxcl-closure)
        (sxcl--compile-closure code)
      (byte-compile code))))

(defun sxcl--compile-unit (sxcl-form sxcl-code sxcl-mode)
  (let ((sxcl-head (car-safe sxcl-form)))
    ;; Tell the Elisp compiler about specials without assigning a value
    ;; to the variable in the compiling editor.
    (when (memq sxcl-head '(defvar defparameter))
      (put (cadr sxcl-form) 'sxcl-special t)
      (push (cadr sxcl-form) current-load-list))
    (let ((sxcl-fn (sxcl--compile-lowered (list 'lambda nil sxcl-code))))
      (with-current-buffer sxcl--file-output
        (sxcl--write-unit (nth 2 sxcl--origin) sxcl--class-source sxcl-fn))
      (setq sxcl--unit-count (1+ sxcl--unit-count))
      (when (or (eq sxcl-mode :both) (memq sxcl-head '(defpackage in-package defmacro)))
        (funcall sxcl-fn)))))

(defun sxcl--compiled-path (file &optional output)
  (expand-file-name
   (or output (if (string-match "\\.sxcl\\'" file)
                  (concat file "c") (concat file ".sxclc")))))

(defun sxcl-compile-file (file &optional output)
  "Compile trusted SXCL source FILE to OUTPUT, defaulting to a .sxclc file.
Compilation runs package declarations, macro definitions and helpers
selected by EVAL-WHEN. Ordinary effects run at load time."
  (interactive "fCompile SXCL file: ")
  (if (interactive-p)
      (sxcl--compile-for-editor file output)
    (sxcl--compile-file-1 file output)))

(defun sxcl--compile-file-1 (file output)
  (let* ((file (expand-file-name file))
         (output (sxcl--compiled-path file output))
         (*package* *package*) (*readtable* *readtable*)
         (*compile-file-pathname* (sxcl--file-context file))
         (*compile-file-truename* (sxcl--file-context (file-truename file)))
         (sxcl--debug-build nil)
         (current-load-list (list file))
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
           (sxcl--file-input file)
           (lambda (entry)
             (let ((sxcl--origin (list nil file (car entry))) (sxcl--class-source nil))
               (sxcl--build-at file (car entry) :compile)
               (let ((form (sxcl--resolve-form (cdr entry) sxcl--read-resolved)))
                 (when sxcl--compile-report (sxcl--report-form form))
                 (sxcl--top-level form nil :file))))
           file)
          (with-current-buffer sxcl--file-output
            (goto-char (point-min))
            (prin1 (list 'sxcl-bytecode sxcl--file-version sxcl--vm-abi file sxcl--unit-count)
                   (current-buffer))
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

(defun sxcl--join-constants (nodes links)
  ;; Allocate every identity before resolving any edges, including
  ;; mutual references and references from nested functions.
  (dolist (entry nodes)
    (puthash (car entry)
             (case (cadr entry)
               (:pathname (funcall (car (sxcl--exported sxcl--cl "pathname")) (nth 2 entry)))
               (:structure
                (let* ((symbol (aref (nth 2 entry) 0))
                       (name (gethash symbol links symbol)))
                  (unless (get name 'sxcl-structure)
                    (error "Missing structure definition %S" name))
                  (sxcl--blank-instance (get name 'sxcl-class))))
               (:array (record sxcl--array-tag nil))
               (:complex (record sxcl--complex-tag (aref (nth 2 entry) 0) (aref (nth 2 entry) 1)))
               (:cons (cons nil nil))
               (:sequence (nth 2 entry))
               (t (error "Unknown SXCL constant kind")))
             links))
  (let ((seen (make-hash-table :test 'eq)))
    (dolist (entry nodes)
      (let* ((value (gethash (car entry) links))
             (fields (sxcl--map-symbols (nth 2 entry)
                                        (lambda (s) (gethash s links s))
                                        seen 'sxcl--link-code)))
        (case (cadr entry)
          (:structure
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
                       (dotimes (i (length value)) (aset value i (aref fields i))))))))))

(defun sxcl--link-unit (unit)
  (if (and (null (cadr unit)) (null (cdddr (car unit)))) (car unit)
    (let ((links (make-hash-table :test 'eq)))
      (dolist (entry (cadr unit))
        (let* ((home (cadr entry)) (name (nth 2 entry))
               (sym (if home (car (sxcl--intern-entry name (sxcl--global-package home)))
                      (intern name))))
          (puthash (car entry)
                   (if (nth 3 entry) (sxcl--function-name (list 'setf sym)) sym)
                   links)))
      (when (cdddr (car unit))
        (sxcl--join-constants (cdddr (car unit)) links))
      (sxcl--map-symbols (list (caar unit) (nth 1 (car unit)) (nth 2 (car unit)))
                         (lambda (s) (gethash s links s))
                         (make-hash-table :test 'eq) 'sxcl--link-code))))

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
    (let ((header (read (current-buffer))) units)
      (unless (and (eq (car-safe header) 'sxcl-bytecode)
                   (integerp (cadr header)) (stringp (nth 3 header))
                   (natnump (nth 4 header)))
        (error "Invalid SXCL bytecode header in %s" file))
      ;; Format 14 has the same records, but lacks information about the
      ;; VM. Keep its original exact build check when loading old libraries.
      (unless (or (and (= (cadr header) sxcl--file-version)
                       (equal (nth 2 header) sxcl--vm-abi))
                  (and (= (cadr header) 14) (equal (nth 2 header) emacs-version)))
        (error "Recompile %s from source for SXCL format %d and this VM"
               file sxcl--file-version))
      (dotimes (i (nth 4 header))
        (let* ((unit (read (current-buffer))) (body (car-safe unit)))
          (unless (and (consp body) (natnump (car body)) (symbolp (cadr body))
                       (compiled-function-p (nth 2 body)) (listp (cadr unit))
                       (or (null (cdddr body))
                           (every 'sxcl--valid-node-p (cdddr body))))
            (error "Bad SXCL bytecode record %d in %s" (1+ i) file))
          (push unit units)))
      (skip-chars-forward " \t\r\n")
      (unless (eobp) (error "Trailing data in %s" file))
      (cons (nth 3 header) (nreverse units)))))

(defun sxcl-load-compiled-file (file &optional logical-file)
  "Load trusted SXCL bytecode FILE. Return the last form's values.
A staged build uses LOGICAL-FILE for the public load pathname."
  (interactive "fLoad compiled SXCL file: ")
  (let* ((sxcl-file-data (sxcl--read-compiled file))
         (file (or logical-file file))
         (*load-pathname* (sxcl--file-context file))
         (*load-truename* (sxcl--file-context (file-truename file)))
         (*package* *package*) (*readtable* *readtable*) sxcl-results)
    (dolist (sxcl-unit (cdr sxcl-file-data))
      (let* ((sxcl-linked (sxcl--link-unit sxcl-unit))
             (sxcl--origin (list nil (car sxcl-file-data) (car sxcl-linked)))
             (sxcl--class-source (cadr sxcl-linked)))
        (sxcl--build-at (car sxcl-file-data) (car sxcl-linked) :load)
        (setq sxcl-results (funcall (nth 2 sxcl-linked)))
        (when (and sxcl--load-report sxcl-results)
          (sxcl--report-form (car sxcl-results)))))
    sxcl-results))

(provide 'sxcl-compile)
