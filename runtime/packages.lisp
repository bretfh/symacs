;;;; packages.lisp --- Live namespaces and command visibility
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-condition package-error (error)
  ((package :initarg :package :reader package-error-package)
   (detail :initarg :detail :initform "Package error" :reader sxcl--package-detail))
  (:report (lambda (condition stream)
             (write-string (sxcl--package-detail condition) stream))))

(defun sxcl--package-failure (package text &rest args)
  (error 'package-error :package package :detail (apply #'elisp:format text args)))

(defun sxcl--package-conflict (package detail recovery)
  (cerror recovery (make-condition 'package-error :package package :detail detail)))

(defun sxcl--missing-import (package name)
  (sxcl--package-conflict package (concat "No accessible symbol named " name)
                          "Intern the missing symbol in the source package.")
  (cons (intern name package) :internal))

(defun sxcl--require-package (name)
  (let ((pkg (find-package name)))
    (unless (and pkg (package-name pkg))
      (sxcl--package-failure name "Unknown package %S" name))
    pkg))

(defun sxcl--mutable-package (name &optional identity-change)
  (let ((package (sxcl--require-package name)))
    ;; The shared editor obarray and the compiler's own imports are fixed.
    (when (and (or identity-change (not (eq package sxcl--user)))
               (eq (sxcl--namespace-definition (sxcl--namespace package)) 'builtin))
      (sxcl--package-failure package "Cannot modify built-in package %S" name))
    package))

(defun list-all-packages ()
  (let ((result nil))
    (elisp:maphash (lambda (package ns) (when (sxcl--namespace-names ns) (push package result)))
                   sxcl--namespaces)
    result))

(defun package-nicknames (name)
  (copy-seq (cdr (sxcl--namespace-names (sxcl--namespace (sxcl--require-package name))))))

(defun package-use-list (name)
  (let ((package (sxcl--require-package name)))
    (copy-list (sxcl--namespace-uses (sxcl--namespace package)))))

(defun package-used-by-list (name)
  (let ((package (sxcl--require-package name)) (result nil))
    (elisp:maphash
     (lambda (other ns)
       (when (and (sxcl--namespace-names ns)
                  (memq package (sxcl--namespace-uses ns)))
         (push other result)))
     sxcl--namespaces)
    result))

(defun package-shadowing-symbols (name)
  (copy-seq (sxcl--namespace-shadows (sxcl--namespace (sxcl--require-package name)))))

(defun sxcl--package-items (items)
  (if (listp items) items (list items)))

(defun sxcl--check-visible (package name entry present)
  (when (and present (not (eq (car entry) (car present)))
             (not (and package (memq (car present) (package-shadowing-symbols package)))))
    (sxcl--package-failure package "Conflicting symbols named %s in %s"
                           name (if package (package-name package) "new package"))))

(defun sxcl--checked-uses (package uses)
  ;; Track pending imports as well. Two sources in the same USE-PACKAGE
  ;; call can disagree even when the destination starts empty.
  (let ((pending (elisp:make-hash-table :test 'elisp:equal))
        (result (if package (package-use-list package) nil)))
    (dolist (source (sxcl--package-items uses))
      (let ((other (sxcl--require-package source)))
        (when (memq other (list sxcl--keyword sxcl--elisp))
          (sxcl--package-failure other "Cannot inherit from %S" source))
        (unless (or (eq package other) (memq other result))
          (elisp:maphash
           (lambda (name entry)
             (let ((present (or (elisp:gethash name pending)
                                (and package (sxcl--lookup-symbol name package)))))
               (sxcl--check-visible package name entry present)
               (elisp:puthash name (or present entry) pending)))
           (sxcl--namespace-exports (sxcl--namespace other)))
          (push other result))))
    result))

(defun make-package (name &key nicknames (use '(:cl)))
  (let ((names (mapcar #'sxcl--name (cons name nicknames))))
    (dolist (alias names)
      (let ((existing (find-package alias)))
        (when existing
          (sxcl--package-conflict existing (concat "Package name in use: " alias)
                                  "Return the existing package.")
          (return-from make-package existing))))
    (sxcl--register (sxcl--new-package names (sxcl--checked-uses nil use) :dynamic))))

(defun use-package (packages &optional (target *package*))
  (let ((package (sxcl--mutable-package target)))
    (sxcl--set-uses package (sxcl--checked-uses package packages))
    t))

(defun unuse-package (packages &optional (target *package*))
  (let ((package (sxcl--mutable-package target))
        (remove (mapcar #'sxcl--require-package (sxcl--package-items packages))))
    (sxcl--set-uses package (remove-if (lambda (other) (memq other remove))
                                       (package-use-list package)))
    t))

(defun shadow (names &optional (target *package*))
  (let ((package (sxcl--mutable-package target)))
    (dolist (name (sxcl--package-items names))
      (sxcl--shadow-name package (sxcl--name-key (string name))))
    t))

(defun sxcl--change-symbols (operation symbols target)
  (let* ((package (sxcl--mutable-package target))
         (users (when (eq operation :export) (package-used-by-list package)))
         (pending nil))
    ;; Validate the entire request before publishing any symbols to the
    ;; reader, dependent packages or the editor command table.
    (dolist (sym (sxcl--package-items symbols))
      (let* ((name (sxcl--name-key (symbol-name sym)))
             (entry (sxcl--lookup-symbol name package))
             (previous (elisp:assoc name pending)))
        (cond
          ((and (eq operation :import) entry (not (eq sym (car entry))))
           (sxcl--package-conflict package (concat "Conflicting import: " (symbol-name sym))
                                   "Skip the conflicting import."))
          (t
           (unless (and (if entry (eq sym (car entry)) (eq operation :import))
                        (or (null previous) (eq sym (cdr previous))))
             (sxcl--package-failure package "Cannot %s %S in %s" operation sym (package-name package)))
           (when (eq operation :export)
             (dolist (user users)
               (sxcl--check-visible user name (cons sym :external)
                                    (sxcl--lookup-symbol name user)))
             (sxcl--check-command-export package sym))
           (unless previous (push (cons name sym) pending))))))
    (dolist (pair (nreverse pending))
      (sxcl--update-symbol operation package (car pair) (cdr pair)))
    t))

(defun import (symbols &optional (package *package*))
  (sxcl--change-symbols :import symbols package))

(defun export (symbols &optional (package *package*))
  (sxcl--change-symbols :export symbols package))

(defun unexport (symbols &optional (package *package*))
  (sxcl--change-symbols :unexport symbols package))

;; Keep private runtime metadata on the editor plist. A CL program may
;; replace its entire property list without disowning a live symbol.
(defun symbol-plist (symbol)
  (unless (symbolp symbol) (error 'type-error :datum symbol :expected-type 'symbol))
  (elisp:get symbol 'sxcl-user-plist))

(defun (setf symbol-plist) (properties symbol)
  (unless (symbolp symbol) (error 'type-error :datum symbol :expected-type 'symbol))
  (elisp:put symbol 'sxcl-user-plist properties))

(defun get (symbol key &optional default)
  (getf (symbol-plist symbol) key default))

(defun remprop (symbol key)
  (remf (symbol-plist symbol) key))

(defun fmakunbound (name)
  (sxcl--unbind-function (sxcl--function-name name))
  name)

(defun (setf fdefinition) (function name)
  (unless (functionp function) (error 'type-error :datum function :expected-type 'function))
  (sxcl--define-function (sxcl--function-name name) function nil nil nil t)
  function)

(defun (setf macro-function) (function symbol &optional environment)
  (when environment (error "Expected a null environment"))
  (unless (symbolp symbol) (error 'type-error :datum symbol :expected-type 'symbol))
  (unless (functionp function) (error 'type-error :datum function :expected-type 'function))
  (sxcl--define-macro symbol function nil nil t)
  function)

(defun symbol-function (symbol)
  (unless (symbolp symbol) (error 'type-error :datum symbol :expected-type 'symbol))
  (fdefinition symbol))

(defun (setf symbol-function) (function symbol)
  (unless (symbolp symbol) (error 'type-error :datum symbol :expected-type 'symbol))
  (setf (fdefinition symbol) function))

(defun copy-symbol (symbol &optional copy-properties)
  (let ((copy (make-symbol (symbol-name symbol))))
    (when copy-properties
      (when (boundp symbol) (set copy (symbol-value symbol)))
      (when (elisp:fboundp symbol) (elisp:fset copy (elisp:symbol-function symbol)))
      (when (elisp:get symbol 'sxcl-macro)
        (elisp:put copy 'sxcl-macro (elisp:get symbol 'sxcl-macro)))
      (setf (symbol-plist copy) (copy-list (symbol-plist symbol))))
    copy))

(defun unintern (symbol &optional (target *package*))
  (let* ((package (sxcl--mutable-package target))
         (name (sxcl--name-key (symbol-name symbol)))
         (entry (sxcl--lookup-symbol name package)))
    (when (and (memq (cdr entry) '(:external :internal)) (eq (car entry) symbol))
      (when (memq symbol (package-shadowing-symbols package))
        (let ((seen nil))
          (dolist (other (package-use-list package))
            (let ((export (sxcl--exported other name)))
              (when export
                (when (and seen (not (eq (car export) (car seen))))
                  (sxcl--package-failure package "Removing %s exposes conflicting symbols" name))
                (setq seen export))))))
      (sxcl--detach-symbol package name symbol)
      t)))

(defun shadowing-import (symbols &optional (target *package*))
  (let ((package (sxcl--mutable-package target)) (items (sxcl--package-items symbols)))
    (dolist (sym items)
      (unless (symbolp sym) (error 'type-error :datum sym :expected-type 'symbol)))
    (dolist (sym items) (sxcl--install-shadow package sym))
    t))

(defun rename-package (target new-name &optional new-nicknames)
  (let* ((pkg (sxcl--mutable-package target t))
         (names (mapcar #'sxcl--name (cons new-name new-nicknames)))
         (prefix (concat (downcase (car names)) ":"))
         (commands nil))
    (dolist (alias names)
      (let ((other (sxcl--global-package alias)))
        (when (and other (not (eq other pkg)))
          (sxcl--package-failure pkg "Package name in use: %s" alias))))
    ;; Reserve all new M-x names before withdrawing even one old command.
    (elisp:maphash
     (lambda (key entry)
       (let ((symbol (car entry)))
         (when (and (eq pkg (symbol-package symbol)) (elisp:commandp symbol))
           (let ((alias (elisp:intern-soft (concat prefix (sxcl--command-key key)))))
             (when (and alias (elisp:fboundp alias) (not (eq (elisp:symbol-function alias) symbol)))
               (sxcl--package-failure pkg "Command name in use: %s" alias))
             (push (cons symbol (sxcl--command-key key)) commands)))))
     (sxcl--namespace-exports (sxcl--namespace pkg)))
    (sxcl--rename-namespace pkg names commands)
    pkg))

(defun delete-package (target)
  (let ((package (find-package target)))
    (unless package
      (sxcl--package-conflict target "No such package" "Ignore the missing package.")
      (return-from delete-package nil))
    (when (package-name package)
      (sxcl--mutable-package package t)
      (let ((users (package-used-by-list package)))
        (when users
          (sxcl--package-conflict package "Package is in use"
                                  "Remove the package from each use list and delete it.")
          (dolist (user users) (unuse-package package user))))
      (sxcl--forget-namespace package)
      t)))

(defun sxcl--package-entries (pkg kinds)
  ;; Snapshot before running user code. A re-export can appear in several
  ;; tables. Return each accessible symbol once per requested package.
  (let* ((ns (sxcl--namespace pkg)) (seen (make-hash-table :test 'eq)) (out nil))
    (labels ((add (symbol kind)
               (unless (gethash symbol seen)
                 (puthash symbol t seen)
                 (when (memq kind kinds) (push (list symbol kind pkg) out))))
             (external (key entry) (declare (ignore key)) (add (car entry) :external))
             (internal (symbol) (add symbol :internal)))
      (elisp:maphash #'external (sxcl--namespace-exports ns))
      (cond
        ((memq pkg (list sxcl--elisp sxcl--keyword))
         (elisp:mapatoms
          (lambda (symbol)
            ;; The editor obarray can contain several spellings of a
            ;; CL name. Enumerate only bindings the reader can resolve
            ;; in this namespace, with the same access as FIND-SYMBOL.
            (when (or (eq pkg sxcl--elisp) (keywordp symbol))
              (multiple-value-bind (found access) (find-symbol (symbol-name symbol) pkg)
                (when (and (eq found symbol) (memq access '(:internal :external)))
                  (add symbol access)))))))
        (t
         (elisp:mapatoms #'internal (sxcl--namespace-table ns))
         (elisp:maphash (lambda (key entry) (declare (ignore key)) (internal (car entry)))
                        (sxcl--namespace-imports ns))))
      (when (memq :inherited kinds)
        (dolist (source (package-use-list pkg))
          (elisp:maphash
           (lambda (key entry)
             (unless (memq (car entry) (sxcl--namespace-shadows ns))
               (when (eq (cdr (sxcl--lookup-symbol key pkg)) :inherited)
                 (add (car entry) :inherited))))
           (sxcl--namespace-exports (sxcl--namespace source)))))
      out)))

(defun sxcl--package-iterator (packages kinds)
  (let ((todo (mapcar #'sxcl--require-package (sxcl--package-items packages)))
        (entries nil))
    (lambda ()
      (while (and todo (null entries))
        (setq entries (sxcl--package-entries (pop todo) kinds)))
      (if entries (values-list (cons t (pop entries))) nil))))

(defmacro with-package-iterator ((name packages &rest kinds) &body body)
  (unless (and kinds (every (lambda (kind) (memq kind '(:internal :external :inherited))) kinds))
    (error 'program-error))
  (let ((iterator (gensym)))
    `(let ((,iterator (sxcl--package-iterator ,packages ',kinds)))
       (macrolet ((,name () '(funcall ,iterator))) ,@body))))

(defun sxcl--do-package (var packages kinds result forms)
  (multiple-value-bind (decls body) (sxcl--split-declarations forms)
    (let ((next (gensym)) (more (gensym)))
      `(block nil
         (let ((,next (sxcl--package-iterator ,packages ',kinds)))
           (loop
             (multiple-value-bind (,more ,var) (funcall ,next)
               ,@decls
               (unless ,more (return-from nil ,result))
               (tagbody ,@body))))))))

(defmacro do-symbols ((var &optional (package '*package*) result) &body body)
  (sxcl--do-package var package '(:external :internal :inherited) result body))

(defmacro do-external-symbols ((var &optional (package '*package*) result) &body body)
  (sxcl--do-package var package '(:external) result body))

(defmacro do-all-symbols ((var &optional result) &body body)
  (sxcl--do-package var '(list-all-packages) '(:external :internal) result body))

(defun find-all-symbols (designator)
  (let ((results nil) (name (string designator)))
    (dolist (pkg (list-all-packages) results)
      (multiple-value-bind (symbol status) (find-symbol name pkg)
        (when (and status (not (eq status :inherited)) (string= (symbol-name symbol) name))
          (pushnew symbol results :test #'eq))))))

(defvar sxcl--gentemp-index 0)

(defun gentemp (&optional (prefix "T") (package *package*))
  (check-type prefix string)
  (loop
    (let ((name (concat prefix (elisp:number-to-string (incf sxcl--gentemp-index)))))
      (unless (nth-value 1 (find-symbol name package))
        (return (values (intern name package)))))))

(defun apropos-list (designator &optional package)
  (let ((needle (upcase (sxcl--sequence-value (string designator)))) (results nil)
        (seen (make-hash-table :test 'eq)))
    (labels ((visit (sym)
               (unless (gethash sym seen)
                 (setf (gethash sym seen) t)
                 (when (search needle (upcase (symbol-name sym))) (push sym results)))))
      (if package (do-symbols (sym package) (visit sym))
        (do-all-symbols (sym) (visit sym))))
    results))

(defun apropos (designator &optional package)
  (dolist (sym (apropos-list designator package))
    (format t "~&~S" sym)
    (when (fboundp sym) (write-string "  function"))
    (when (boundp sym) (write-string "  variable"))
    (terpri))
  (values))

(defun sxcl--hash-iterator (table)
  ;; Snapshot keys only. A client may change a value or remove the
  ;; current key without disturbing the next iteration.
  (let ((keys nil))
    (maphash (lambda (key value) (declare (ignore value)) (push key keys)) table)
    (lambda ()
      (block next
        (while keys
          (let ((key (pop keys)))
            (multiple-value-bind (value present) (gethash key table)
              (when present (return-from next (values t key value))))))
        nil))))

(defmacro with-hash-table-iterator ((name table) &body body)
  (let ((iterator (gensym)))
    `(let ((,iterator (sxcl--hash-iterator ,table)))
       (macrolet ((,name () '(funcall ,iterator))) ,@body))))
