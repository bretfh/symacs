;;; sxcl-packages.el --- Resolve source names on the shared SXEmacs heap
;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar sxcl--packages (make-hash-table :test 'equal))
;; Registered names retain live packages. A deleted package can still be
;; held by a caller, but the private namespace registry must not pin it.
(defvar sxcl--namespaces (make-hash-table :test 'eq :weakness 'key))

(defun sxcl--string-designator-p (x)
  (or (symbolp x) (characterp x) (sxcl--cl-stringp x)))

(defun sxcl--designator (x)
  (cond ((stringp x) x)
        ((characterp x) (char-to-string x))
        ((keywordp x) (substring (symbol-name x) 1))
        ((symbolp x) (symbol-name x))
        ((sxcl--cl-stringp x) (sxcl--sequence-value x))
        (t (signal 'wrong-type-argument (list 'sxcl--string-designator-p x)))))

(defun sxcl--name (x) (upcase (sxcl--designator x)))

(defun sxcl--global-package (name)
  (if (gethash name sxcl--namespaces) name
    (gethash (sxcl--name name) sxcl--packages)))

(defun sxcl-find-package (name)
  ;; Local nicknames belong to the referencing package. Bytecode and
  ;; package registration always use the canonical, global name.
  (if (gethash name sxcl--namespaces) name
    (let ((ns (and (boundp '*package*) (gethash *package* sxcl--namespaces))))
      (or (and ns (cdr (assoc (sxcl--name name) (sxcl--namespace-local-names ns))))
          (sxcl--global-package name)))))

(defun sxcl--package (name)
  (or (sxcl-find-package name)
      (if (fboundp 'sxcl--package-failure)
          (sxcl--package-failure name "No package named %S" name)
        (error "No package named %S" name))))

(defun sxcl--namespace (package)
  (or (gethash package sxcl--namespaces)
      (error "Expected a package: %S" package)))

(defun sxcl--new-package (names uses definition)
  (let ((token (vector 'sxcl-package (car names))))
    (puthash token
             (make-sxcl--namespace
              :names names :table (make-vector 151 0) :uses uses :definition definition
              :documentation (and (listp definition) (cadr (assq :documentation definition)))
              :imports (make-hash-table :test 'equal)
              :exports (make-hash-table :test 'equal))
             sxcl--namespaces)
    token))

(defun sxcl--set-package-documentation (package text)
  (setf (sxcl--namespace-documentation (sxcl--namespace package)) text))

(defun sxcl--register (package)
  (dolist (name (sxcl--namespace-names (sxcl--namespace package)))
    (puthash name package sxcl--packages))
  package)

(defun sxcl--builtin-package (&rest names)
  (or (sxcl-find-package (car names))
      (sxcl--register (sxcl--new-package names nil 'builtin))))

(defconst sxcl--cl (sxcl--builtin-package "COMMON-LISP" "CL"))
(defconst sxcl--user (sxcl--builtin-package "COMMON-LISP-USER" "CL-USER"))
(defconst sxcl--keyword (sxcl--builtin-package "KEYWORD"))
(defconst sxcl--elisp (sxcl--builtin-package "ELISP"))
(defconst sxcl--editor (sxcl--builtin-package "SXCL" "EDITOR"))
;; The compiler and the editor adapters implement host functions. Compile
;; those modules in their own package, with the same names as the Elisp seeds.
(defconst sxcl--runtime (sxcl--builtin-package "SXCL-RUNTIME"))
(dolist (pkg (list sxcl--user sxcl--runtime))
  (setf (sxcl--namespace-uses (sxcl--namespace pkg)) (list sxcl--cl sxcl--editor)))
(defvar *package* sxcl--user)
(dolist (name '(*package* *random-state*)) (put name 'sxcl-special t))

(defun sxcl--exported (package name)
  (gethash name (sxcl--namespace-exports (sxcl--namespace package))))

(defun sxcl--export-as (package name sym)
  ;; Wrap the symbol so that NIL is distinguishable from no entry.
  (puthash name (cons sym :external)
           (sxcl--namespace-exports (sxcl--namespace package))))

(defun sxcl--own-symbol (package name)
  (let ((sym (intern name (sxcl--namespace-table (sxcl--namespace package)))))
    (put sym 'sxcl-home package)
    sym))

;; This is the current language surface. Additional SXEmacs functions are
;; always accessible as elisp:name without importing the global obarray.
(dolist (sym '(nil t &optional &rest &key &allow-other-keys &aux &body &whole &environment
               *package* *readtable* *read-base* *features* *read-suppress* *read-eval* *macroexpand-hook*
               inline notinline ftype type optimize dynamic-extent declaration variable
               speed safety debug space compilation-speed
               *load-pathname* *load-truename* *compile-file-pathname* *compile-file-truename*
               defpackage in-package defun defvar defparameter defmacro
               lambda function quote let let* flet labels macrolet symbol-macrolet locally declare special ignore ignorable
               if progn eval-when load-time-value when unless cond and or
               the block return return-from catch throw unwind-protect progv setq psetq tagbody go
               handler-bind handler-case restart-case
               multiple-value-bind multiple-value-list multiple-value-setq nth-value
               multiple-value-call multiple-value-prog1
               push pop incf decf dotimes dolist destructuring-bind
               do do* prog prog* prog1 prog2 case ecase otherwise
               standard-object
               number real integer ratio float sequence array
               symbol hash-table
               setf psetf rotatef shiftf defsetf define-setf-expander
               *random-state*))
  (sxcl--export-as sxcl--cl (symbol-name sym) sym))
(dolist (sym '(sxcl-inspection-fields interactive while buffer marker extent with-current-buffer current-buffer buffer-name
               save-current-buffer save-excursion save-restriction save-window-excursion
               save-match-data with-temp-buffer widen narrow-to-region buffer-substring
               make-local-variable local-variable-p add-hook remove-hook copy-marker set-marker
               buffer-string buffer-live-p point point-min point-max point-marker
               marker-buffer marker-position goto-char insert delete-region
               message search-forward forward-line beginning-of-line end-of-line
               *invoke-debugger-hook* *module-provider-functions* *script-args* stream-column switch-to-buffer set-buffer))
  (sxcl--export-as sxcl--editor (symbol-name sym) sym))

;; EIEIO installs definitions and compatibility aliases in the global
;; Elisp obarray.  CLOS functions and macros need independent function
;; cells, including the SETF names linked into compiled files.
;; The same rule applies to the inspector, restarts and place expansion.
(dolist (name '("loop" "loop-finish"
                "inspect" "restart-name" "compute-restarts" "invoke-restart" "find-restart"
                "get-setf-expansion" "*gensym-counter*" "gensym" "eval" "compile" "compiled-function" "compiled-function-p" "compile-file-pathname"
                "expt" "random" "random-state" "digit-char-p" "parse-integer"
                "string-trim" "string-left-trim" "string-right-trim"
                "char-code-limit" "char-int" "char-name" "name-char" "digit-char"
                "upper-case-p" "lower-case-p" "both-case-p" "alpha-char-p" "alphanumericp" "graphic-char-p"
                "char=" "char/=" "char<=" "char>=" "char-not-equal" "char-lessp" "char-greaterp"
                "char-not-greaterp" "char-not-lessp" "make-string"
                "string/=" "string<" "string>" "string<=" "string>=" "string-equal" "string-not-equal"
                "string-lessp" "string-greaterp" "string-not-greaterp" "string-not-lessp"
                "string-upcase" "string-downcase" "string-capitalize"
                "nstring-upcase" "nstring-downcase" "nstring-capitalize"
                "char-equal" "constantly" "base-string" "simple-base-string" "base-char" "extended-char"
                "*read-default-float-format*" "most-positive-short-float" "most-positive-single-float"
                "most-positive-double-float" "most-positive-long-float" "most-negative-short-float"
                "most-negative-single-float" "most-negative-double-float" "most-negative-long-float"
                "broadcast-stream" "make-broadcast-stream" "broadcast-stream-streams"
                "two-way-stream" "make-two-way-stream" "two-way-stream-input-stream" "two-way-stream-output-stream"
                "echo-stream" "make-echo-stream" "echo-stream-input-stream" "echo-stream-output-stream"
                "concatenated-stream" "make-concatenated-stream" "concatenated-stream-streams"
                "synonym-stream" "make-synonym-stream" "synonym-stream-symbol"
                "read-byte" "write-byte" "read-char-no-hang" "clear-input" "interactive-stream-p"
                "stream-external-format" "file-string-length" "delete-file"
                "declaim" "proclaim" "define-compiler-macro" "compiler-macro-function"
                "compiler-macro" "with-compilation-unit"
                "**" "***" "++" "+++" "//" "///" "ed"
                "*query-io*" "*debug-io*" "y-or-n-p" "yes-or-no-p"
                "with-standard-io-syntax" "short-float" "long-float"
                "array-dimension-limit" "array-total-size-limit"
                "documentation" "most-positive-fixnum" "most-negative-fixnum"
                "lambda-list-keywords" "special-operator-p" "rplaca" "rplacd" "cdar" "caaar" "caadr" "cadar" "cdaar"
                "cdadr" "cddar" "cdddr" "caaaar" "caaadr" "caadar" "caaddr" "cadaar" "cadadr"
                "caddar" "cadddr" "cdaaar" "cdaadr" "cdadar" "cdaddr" "cddaar" "cddadr" "cdddar"
                "cddddr" "fifth" "sixth" "seventh" "eighth" "ninth" "tenth" "endp" "list-length"
                "make-list" "last" "copy-list" "revappend" "nreconc" "butlast" "nbutlast" "ldiff"
                "adjoin" "mapcan" "mapcon" "tailp" "copy-alist" "copy-tree" "member" "member-if" "member-if-not" "assoc"
                "assoc-if" "assoc-if-not" "rassoc" "rassoc-if" "rassoc-if-not" "acons" "pairlis"
                "union" "nunion" "intersection" "nintersection" "set-difference" "nset-difference"
                "set-exclusive-or" "nset-exclusive-or" "subsetp" "tree-equal" "subst" "subst-if"
                "subst-if-not" "nsubst" "nsubst-if" "nsubst-if-not" "sublis" "nsublis"
                "get" "remprop" "symbol-plist" "symbol-function" "copy-symbol" "fboundp" "fmakunbound" "function-lambda-expression"
                "trace" "untrace" "disassemble" "step"
                "*debugger-hook*" "*break-on-signals*" "invoke-debugger"
                "get-properties"
                "remf" "define-modify-macro" "fixnum" "pushnew" "list*" "defstruct" "copy-structure" "structure" "structure-object" "structure-class"
                "defconstant" "define-symbol-macro" "constantp" "defclass" "defgeneric" "defmethod" "define-method-combination" "method-combination"
                "call-method" "make-method" "method-combination-error" "invalid-method-error" "standard" "with-slots" "with-accessors"
                "restart" "restart-bind" "with-simple-restart" "abort" "continue" "cerror"
                "warn" "muffle-warning" "assert" "control-error" "style-warning"
                "ash" "lognot" "logcount" "boole-clr" "boole-set" "boole-1" "boole-2" "boole-c1"
                "boole-c2" "boole-and" "boole-ior" "boole-xor" "boole-eqv" "boole-nand"
                "boole-nor" "boole-andc1" "boole-andc2" "boole-orc1" "boole-orc2" "logand"
                "logior" "logxor" "logeqv" "lognand" "lognor" "logandc1" "logandc2" "logorc1"
                "logorc2" "logtest" "logbitp" "boole" "byte" "byte-size" "byte-position" "ldb"
                "ldb-test" "mask-field" "dpb" "deposit-field"
                "mod" "rem" "ffloor" "fceiling" "fround" "ftruncate"
                "string" "coerce" "make-sequence" "merge" "equalp" "sxhash" "char-code" "code-char"
                "char<" "char>" "char-upcase" "char-downcase" "standard-char" "standard-char-p"
                "float-radix" "float-digits" "float-precision" "float-sign"
                "decode-float" "integer-decode-float" "scale-float"
                "least-positive-double-float" "least-negative-double-float"
                "least-positive-normalized-double-float" "least-negative-normalized-double-float"
                "double-float-epsilon" "double-float-negative-epsilon"
                "least-positive-short-float" "least-negative-short-float"
                "least-positive-normalized-short-float" "least-negative-normalized-short-float"
                "short-float-epsilon" "short-float-negative-epsilon"
                "least-positive-single-float" "least-negative-single-float"
                "least-positive-normalized-single-float" "least-negative-normalized-single-float"
                "single-float-epsilon" "single-float-negative-epsilon"
                "least-positive-long-float" "least-negative-long-float"
                "least-positive-normalized-long-float" "least-negative-normalized-long-float"
                "long-float-epsilon" "long-float-negative-epsilon"
                "rationalp" "numerator" "denominator" "isqrt" "gcd" "lcm" "signum" "conjugate"
                "rational" "rationalize" "bignum" "keyword" "log" "exp" "asin" "acos"
                "asinh" "acosh" "atanh" "pi" "phase" "cis" "sin" "cos" "tan" "sinh" "cosh" "tanh" "atan"
                "complement" "realp" "single-float" "double-float" "complex" "complexp" "realpart" "imagpart"
                "remove-duplicates" "delete-duplicates" "substitute" "substitute-if"
                "substitute-if-not" "nsubstitute" "nsubstitute-if" "nsubstitute-if-not"
                "map" "reduce" "some" "every" "notany" "notevery" "find" "find-if"
                "find-if-not" "position" "position-if" "position-if-not" "count" "count-if"
                "count-if-not" "remove" "remove-if" "remove-if-not" "delete" "delete-if"
                "delete-if-not" "search" "mismatch" "concatenate" "sort" "stable-sort"
                "array-rank-limit" "make-array" "adjust-array" "adjustable-array-p" "arrayp"
                "array-element-type" "upgraded-array-element-type" "array-dimension"
                "array-dimensions" "array-rank" "array-total-size" "array-in-bounds-p"
                "array-displacement" "array-row-major-index" "row-major-aref"
                "array-has-fill-pointer-p" "fill-pointer" "vector-push" "vector-pop"
                "vector-push-extend" "simple-array" "simple-vector-p" "simple-string-p"
                "bit-vector" "simple-bit-vector" "bit-vector-p" "simple-bit-vector-p"
                "svref" "char" "schar" "sbit"
                "bit-and" "bit-ior" "bit-xor" "bit-eqv" "bit-nand" "bit-nor"
                "bit-andc1" "bit-andc2" "bit-orc1" "bit-orc2" "bit-not"
                "pathname" "pathnamep" "namestring" "file-namestring" "directory-namestring"
                "pathname-name" "pathname-type" "pathname-directory" "*default-pathname-defaults*"
                "parse-namestring" "make-pathname" "enough-namestring" "host-namestring"
                "pathname-host" "pathname-device" "pathname-version" "user-homedir-pathname"
                "logical-pathname" "logical-pathname-translations" "load-logical-pathname-translations"
                "translate-logical-pathname" "translate-pathname" "wild-pathname-p" "pathname-match-p" "get-universal-time" "file-write-date" "file-author"
                "gentemp" "find-all-symbols" "apropos" "apropos-list" "with-hash-table-iterator"
                "*compile-print*" "*compile-verbose*" "*load-print*" "*load-verbose*"
                "*modules*" "provide" "require" "lisp-implementation-type" "lisp-implementation-version"
                "machine-instance" "machine-type" "machine-version" "software-type" "software-version"
                "short-site-name" "long-site-name" "dribble"
                "call-arguments-limit" "lambda-parameters-limit" "multiple-values-limit" "get-internal-real-time"
                "get-internal-run-time" "internal-time-units-per-second" "sleep" "time" "room" "*trace-output*"
                "encode-universal-time" "decode-universal-time" "get-decoded-time"
                "ensure-directories-exist" "directory" "rename-file"
                "merge-pathnames" "probe-file" "truename" "open" "file-stream"
                "with-open-file" "file-error" "file-error-pathname" "file-length" "file-position"
                "read-sequence" "write-sequence" "finish-output" "force-output" "clear-output"
                "stream" "string-stream" "stream-error" "stream-error-stream" "end-of-file" "parse-error" "reader-error"
                "streamp" "input-stream-p" "output-stream-p" "open-stream-p" "stream-element-type"
                "make-string-input-stream" "make-string-output-stream" "get-output-stream-string"
                "close" "with-open-stream" "with-output-to-string" "with-input-from-string"
                "*standard-output*" "*standard-input*" "*error-output*" "write-string"
                "write-char" "write-line" "terpri" "fresh-line" "princ" "princ-to-string" "prin1"
                "print-object" "print-unreadable-object" "print-not-readable" "print-not-readable-object"
                "*print-base*" "*print-radix*" "*print-case*" "*print-array*" "*print-gensym*"
                "write" "write-to-string" "print" "*print-escape*" "*print-readably*"
                "*print-level*" "*print-length*" "*print-circle*" "*terminal-io*"
                "*print-pretty*" "*print-right-margin*" "*print-miser-width*" "*print-lines*"
                "*print-pprint-dispatch*" "pprint" "pprint-dispatch" "copy-pprint-dispatch"
                "set-pprint-dispatch" "pprint-logical-block" "pprint-pop" "pprint-exit-if-list-exhausted"
                "pprint-newline" "pprint-indent" "pprint-tab" "pprint-linear" "pprint-fill" "pprint-tabular"
                "listen" "read" "read-char" "unread-char" "peek-char" "read-line"
                "read-preserving-whitespace" "read-delimited-list" "format" "formatter"
                "describe" "describe-object"
                "readtable" "readtablep" "copy-readtable" "readtable-case" "set-syntax-from-char"
                "set-macro-character" "get-macro-character" "make-dispatch-macro-character"
                "get-dispatch-macro-character" "set-dispatch-macro-character"
                "condition" "serious-condition" "warning" "simple-condition" "simple-warning"
                "simple-error" "simple-condition-format-control" "simple-condition-format-arguments"
                "type-error" "simple-type-error" "type-error-datum" "type-error-expected-type"
                "cell-error" "cell-error-name" "unbound-slot" "unbound-slot-instance"
                "unbound-variable" "undefined-function" "program-error" "arithmetic-error"
                "storage-condition" "floating-point-inexact" "floating-point-invalid-operation"
                "floating-point-overflow" "floating-point-underflow" "upgraded-complex-part-type"
                "arithmetic-error-operation" "arithmetic-error-operands" "division-by-zero"
                "define-condition" "make-condition" "signal" "ignore-errors" "check-type"
                "invoke-restart-interactively" "with-condition-restarts"
                "use-value" "store-value" "ctypecase" "ccase"
                "deftype" "subtypep" "typecase" "etypecase" "integer-length" "boolean" "bit"
                "signed-byte" "unsigned-byte" "satisfies" "simple-string" "simple-vector"
                "method" "standard-method" "ensure-generic-function" "generic-function" "standard-generic-function"
                "method-qualifiers" "function-keywords" "find-method" "add-method" "remove-method"
                "compute-applicable-methods" "no-applicable-method" "no-next-method"
                "package" "make-package" "list-all-packages" "package-nicknames"
                "package-use-list" "package-used-by-list" "package-shadowing-symbols"
                "use-package" "unuse-package" "shadow" "import" "export" "unexport"
                "rename-package" "delete-package" "unintern" "shadowing-import"
                "do-symbols" "do-external-symbols" "do-all-symbols" "with-package-iterator"
                "package-error" "package-error-package" "class" "standard-class" "built-in-class" "allocate-instance"
                "make-load-form" "make-load-form-saving-slots"
                "change-class" "update-instance-for-different-class"
                "make-instance" "initialize-instance" "shared-initialize"
                "reinitialize-instance" "update-instance-for-redefined-class"
                "make-instances-obsolete" "class-of" "class-name" "find-class"
                "slot-missing" "slot-unbound" "slot-value" "slot-boundp" "slot-exists-p" "slot-makunbound"
                "next-method-p" "call-next-method"))
  (sxcl--export-as sxcl--cl name (sxcl--own-symbol sxcl--cl name)))

;; Only syntax and data names above use host symbols. Ordinary functions
;; get their own cells even when the two languages share an implementation.
;; Resolve aliases (FIRST -> CAR, for example) once at bootstrap.
(require 'bytecomp)
(dolist (host '(evenp oddp not null eq atom identity
                maphash clrhash hash-table-count hash-table-size hash-table-p
                hash-table-rehash-size hash-table-rehash-threshold
                random-state-p mapl maplist getf
                list listp cons consp car cdr caar cadr caddr cddr
                first second third fourth rest nth append nconc
                symbolp symbol-value boundp keywordp integerp characterp floatp
                vector < > <= >=))
  (let* ((name (symbol-name host)) (sym (sxcl--own-symbol sxcl--cl name)))
    (fset sym (indirect-function host))
    ;; Native instructions are shared. Elisp compiler macros and advice
    ;; must never follow a CL call into generated bytecode.
    (when (get host 'byte-opcode)
      (put sym 'byte-opcode (get host 'byte-opcode))
      (put sym 'byte-compile (get host 'byte-compile)))
    (sxcl--export-as sxcl--cl name sym)))

;; Adapt CL functions whose Elisp counterparts have different contracts.
;; A separate symbol preserves direct access to elisp:intern and friends.
(dolist (binding '((/ . sxcl--divide)
                   (numberp . sxcl--cl-numberp)
                   (eql . sxcl-eql)
                   (equal . sxcl--cl-equal)
                   (* . sxcl--cl-multiply)
                   (= . sxcl--cl-numeric-equal)
                   (/= . sxcl--cl-distinct)
                   (zerop . sxcl--cl-zerop)
                   (abs . sxcl--cl-abs)
                   (sqrt . sxcl--cl-sqrt)
                   (float . sxcl--cl-float)
                   (plusp . sxcl--cl-plusp)
                   (minusp . sxcl--cl-minusp)
                   (min . sxcl--cl-min)
                   (max . sxcl--cl-max)
                   (make-random-state . sxcl--cl-make-random-state)
                   (1+ . sxcl--cl-increment)
                   (1- . sxcl--cl-decrement)
                   (+ . sxcl--cl-add)
                   (- . sxcl--cl-subtract)
                   (make-hash-table . sxcl--cl-make-hash-table)
                   (hash-table-test . sxcl--cl-hash-table-test)
                   (remhash . sxcl--cl-remhash)
                   (make-symbol . sxcl--cl-make-symbol)
                   (symbol-name . sxcl--cl-symbol-name)
                   (character . sxcl--cl-character)
                   (nthcdr . sxcl--cl-nthcdr)
                   (set . sxcl--cl-set)
                   (makunbound . sxcl--cl-makunbound)
                   (round . sxcl--cl-round)
                   (floor . sxcl--cl-floor)
                   (ceiling . sxcl--cl-ceiling)
                   (truncate . sxcl--cl-truncate)
                   (mapcar . sxcl--cl-mapcar)
                   (mapc . sxcl--cl-mapc)
                   (map-into . sxcl--cl-map-into)
                   (length . sxcl--cl-length)
                   (aref . sxcl--cl-aref)
                   (vectorp . sxcl--cl-vectorp)
                   (stringp . sxcl--cl-stringp)
                   (string= . sxcl--cl-string-equal)
                   (elt . sxcl--cl-elt)
                   (copy-seq . sxcl--cl-copy-seq)
                   (fill . sxcl--cl-fill)
                   (subseq . sxcl--cl-subseq)
                   (replace . sxcl--cl-replace)
                   (reverse . sxcl--cl-reverse)
                   (nreverse . sxcl--cl-nreverse)
                   (read-from-string . sxcl--cl-read-from-string)
                   (prin1-to-string . sxcl-prin1-to-string)
                   (values . sxcl--cl-values)
                   (values-list . sxcl--cl-values-list)
                   (fdefinition . sxcl--cl-fdefinition)
                   (functionp . sxcl--cl-functionp)
                   (funcall . sxcl--cl-funcall)
                   (apply . sxcl--cl-apply)
                   (macro-function . sxcl--cl-macro-function)
                   (macroexpand-1 . sxcl--cl-macroexpand-1)
                   (macroexpand . sxcl--cl-macroexpand)
                   (compile-file . sxcl--cl-compile-file)
                   (load . sxcl--cl-load)
                   (find-package . sxcl-find-package)
                   (package-name . sxcl-package-name)
                   (packagep . sxcl-package-p)
                   (find-symbol . sxcl-find-symbol)
                   (intern . sxcl-intern)
                   (break . sxcl-break)
                   (error . sxcl--cl-error)
                   (gethash . sxcl-gethash)
                   (typep . sxcl-typep)
                   (type-of . sxcl-type-of)
                   (symbol-package . sxcl-symbol-package)))
  (let* ((name (symbol-name (car binding))) (sym (sxcl--own-symbol sxcl--cl name)))
    ;; Keep the interned implementation name for bytecode saved to disk.
    (put sym 'sxcl-adapter (cdr binding))
    (fset sym (cdr binding))
    (sxcl--export-as sxcl--cl name sym)))

(defun sxcl-package-p (object) (and (gethash object sxcl--namespaces) t))

(defun sxcl-package-name (package)
  (car (sxcl--namespace-names (sxcl--namespace (sxcl--package package)))))

(defun sxcl-symbol-package (sym)
  (unless (symbolp sym) (signal 'wrong-type-argument (list 'symbolp sym)))
  (cond ((get sym 'sxcl-home))
        ((not (eq sym (intern-soft (symbol-name sym)))) nil)
        ((keywordp sym) sxcl--keyword)
        ((eq sym (car (sxcl--exported sxcl--cl (symbol-name sym)))) sxcl--cl)
        ((sxcl--exported sxcl--cl (symbol-name sym)) sxcl--elisp)
        ((sxcl--exported sxcl--editor (symbol-name sym)) sxcl--editor)
        (t sxcl--elisp)))

;; Ordinary uppercase CL names share their lowercase editor spelling.
;; Give exact-case names a separate, reversible key in the same obarray.
;; An escaped colon is part of a name, never a package separator.
(defun sxcl--name-key (text)
  (unless (stringp text)
    (unless (sxcl--cl-stringp text)
      (signal 'wrong-type-argument (list 'sxcl--cl-stringp text)))
    (setq text (sxcl--sequence-value text)))
  (if (and (> (length text) 0) (equal text (upcase text))
           (not (string-match "[:\037]" text)))
      (downcase text)
    (concat "\037" text)))

(defun sxcl--key-name (key)
  (if (and (> (length key) 0) (eq (aref key 0) (int-to-char 31)))
      (substring key 1) (upcase key)))

(defun sxcl--source-token (name)
  ;; Preserve the spelling until package resolution, including for tools
  ;; reading source without evaluating its IN-PACKAGE forms.
  (if (and (> (length name) 0) (eq (aref name 0) ?:))
      (intern (downcase name))
    (let ((token (make-symbol name)))
      (put token 'sxcl-source-token t)
      token)))

(defun sxcl--reader-token (text uninterned)
  ;; Called only for escapes, #: or a non-default readtable case.
  ;; Record the locations of unescaped colons before removing escapes.
  (let ((i 0) (n 0) letters escaped quoted colons upper lower)
    (while (< i (length text))
      (let ((c (aref text i)) (literal quoted))
        (setq i (1+ i))
        (cond ((eq c ?|) (setq quoted (not quoted)))
              (t
               (when (eq c ?\\)
                 (setq literal t c (aref text i) i (1+ i)))
               (unless literal
                 (cond ((eq c ?:) (push n colons))
                       ((not (eq (upcase c) c)) (setq lower t))
                       ((not (eq (downcase c) c)) (setq upper t))))
               (push c letters)
               (push literal escaped)
               (setq n (1+ n))))))
    (let* ((mode (if (eq sxcl--token-case :invert)
                     (cond ((and upper lower) :preserve) (upper :downcase) (t :upcase))
                   sxcl--token-case))
           (name (make-string n ?\s)))
      (while letters
        (let ((c (pop letters)))
          (setq n (1- n))
          (aset name n (cond ((or (pop escaped) (eq mode :preserve)) c)
                             ((eq mode :downcase) (downcase c))
                             (t (upcase c))))))
      (when (and uninterned colons)
        (signal 'invalid-read-syntax (list "Package marker after #:" name)))
      (let ((symbol (make-symbol name)))
        (unless uninterned (put symbol 'sxcl-token (cons name (nreverse colons))))
        symbol))))

(defun sxcl--resolve-token (token)
  (let* ((text (car token)) (marks (cdr token)) (start (car marks))
         (end (when marks (1+ (car (last marks)))))
         (key (sxcl--name-key (if end (substring text end) text))))
    (cond ((null marks) (car (sxcl--intern-entry key *package*)))
          ((or (cddr marks) (and (cdr marks) (or (zerop start) (/= end (+ start 2)))))
           (error "Invalid package markers in %s" text))
          ((zerop start) (intern (concat ":" key)))
          (t (let ((pkg (sxcl--package (substring text 0 start))))
               (if (or (cdr marks) (eq pkg sxcl--elisp))
                   (car (sxcl--intern-entry key pkg))
                 (let ((entry (sxcl--lookup-symbol key pkg)))
                   (unless (eq (cdr entry) :external)
                     (error "No external symbol %s" text))
                   (car entry))))))))

(defun sxcl--cl-make-symbol (name)
  ;; The compiler also needs MAKE-SYMBOL before the array library loads.
  (make-symbol (if (and (not (stringp name)) (sxcl--cl-stringp name))
                   (sxcl--sequence-value name)
                 name)))

(defun sxcl--cl-symbol-name (symbol)
  ;; The shared obarray and M-x use the editor spelling. Expose the CL
  ;; spelling to Lisp, without changing arbitrary MAKE-SYMBOL prefixes.
  (let ((name (symbol-name symbol)))
    (cond ((get symbol 'sxcl-original-name))
          ((null (sxcl-symbol-package symbol)) name)
          ((keywordp symbol) (sxcl--key-name (substring name 1)))
          (t (sxcl--key-name name)))))

(defun sxcl--global-entry (name status)
  (let ((sym (intern-soft name)))
    (when (or sym (equal name "nil")) (cons sym status))))

(defun sxcl--lookup-symbol (name package)
  "Return (SYMBOL . STATUS) or nil. NAME is a normalized name."
  (let* ((ns (sxcl--namespace package))
         (own (intern-soft name (sxcl--namespace-table ns)))
         (uses (sxcl--namespace-uses ns))
         inherited)
    (or (sxcl--exported package name)
        (cond
         ((eq package sxcl--elisp) (sxcl--global-entry name :external))
         ((eq package sxcl--keyword)
          (sxcl--global-entry (concat ":" name) :external))
         (own (cons own :internal))
         ((gethash name (sxcl--namespace-imports ns)))
         (t
          (dolist (source uses)
            (let ((entry (sxcl--exported source name)))
              (when entry
                (when (and inherited (not (eq (car entry) (car inherited))))
                  (error "Conflicting inherited symbols named %s" name))
                (setq inherited (cons (car entry) :inherited)))))
          inherited)))))

(defun sxcl--intern-entry (name package)
  (or (sxcl--lookup-symbol name package)
      (cons (cond ((eq package sxcl--keyword) (intern (concat ":" name)))
                  ((eq package sxcl--elisp) (intern name))
                  ((eq package sxcl--runtime)
                   (let ((sym (intern name)))
                     (puthash name (cons sym :internal)
                              (sxcl--namespace-imports (sxcl--namespace package)))
                     sym))
                  ((memq package (list sxcl--cl sxcl--editor))
                   (error "Unknown built-in symbol %s" name))
                  (t (sxcl--own-symbol package name)))
            nil)))

(defun sxcl--symbol-entry (name package create)
  (funcall (if create 'sxcl--intern-entry 'sxcl--lookup-symbol)
           (sxcl--name-key name) (sxcl--package package)))

(defun sxcl--set-uses (package uses)
  (setf (sxcl--namespace-uses (sxcl--namespace package)) uses))

(defun sxcl--shadow-name (package name)
  (let* ((ns (sxcl--namespace package))
         (entry (sxcl--lookup-symbol name package))
         (sym (if (memq (cdr entry) '(:internal :external))
                  (car entry) (sxcl--own-symbol package name))))
    (unless (memq sym (sxcl--namespace-shadows ns))
      (push sym (sxcl--namespace-shadows ns)))))

(defun sxcl--command-key (key)
  (if (and (> (length key) 0) (eq (aref key 0) (int-to-char 31)))
      (substring key 1) key))

(defun sxcl--command-alias (package name)
  (concat (downcase (sxcl-package-name package)) ":" (sxcl--command-key (symbol-name name))))

(defun sxcl--check-command-export (package name)
  (when (and (eq package (get name 'sxcl-home)) (commandp name))
    (let ((alias (intern-soft (sxcl--command-alias package name))))
      (when (and alias (fboundp alias) (not (eq (symbol-function alias) name)))
        (error "Command name in use: %S" alias)))))

(defun sxcl--update-symbol (op package name sym)
  (let* ((ns (sxcl--namespace package))
         (entry (sxcl--lookup-symbol name package)))
    ;; Exporting an inherited symbol also imports it. It must remain
    ;; present even after UNEXPORT followed by UNUSE-PACKAGE.
    (when (and (not (eq op :unexport))
               (or (null entry) (eq (cdr entry) :inherited)))
      (unless (sxcl-symbol-package sym)
        (put sym 'sxcl-original-name (sxcl--cl-symbol-name sym))
        (put sym 'sxcl-home package))
      (puthash name (cons sym :internal) (sxcl--namespace-imports ns)))
    (cond ((eq op :export)
           (sxcl--export-as package name sym)
           (when (and (eq package (get sym 'sxcl-home)) (commandp sym))
             (sxcl--publish-command sym (symbol-function sym))))
          ((and (eq op :unexport) (eq (cdr entry) :external))
           (remhash name (sxcl--namespace-exports ns))
           (let ((alias (intern-soft (sxcl--command-alias package sym))))
             (when (and alias (fboundp alias) (eq (symbol-function alias) sym))
               (fmakunbound alias)))))))

(defun sxcl--detach-symbol (package name sym)
  ;; Only remove an editor alias if it still points to this definition.
  (let ((ns (sxcl--namespace package)))
    (when (eq package (get sym 'sxcl-home))
      (when (sxcl--exported package name)
        (sxcl--update-symbol :unexport package name sym))
      (put sym 'sxcl-original-name (sxcl--cl-symbol-name sym))
      (remprop sym 'sxcl-home))
    (remhash name (sxcl--namespace-exports ns))
    (remhash name (sxcl--namespace-imports ns))
    (unintern sym (sxcl--namespace-table ns))
    (setf (sxcl--namespace-shadows ns) (delq sym (sxcl--namespace-shadows ns)))))

(defun sxcl--install-shadow (package sym)
  (let* ((ns (sxcl--namespace package))
         (key (sxcl--name-key (sxcl--cl-symbol-name sym)))
         (own (intern-soft key (sxcl--namespace-table ns)))
         (entry (or (sxcl--exported package key) (and own (cons own :internal))
                    (gethash key (sxcl--namespace-imports ns)))))
    (when (and (memq (cdr entry) '(:internal :external)) (not (eq sym (car entry))))
      (sxcl--detach-symbol package key (car entry)))
    ;; Do not re-run inherited lookup between removing a shadow and
    ;; installing its replacement. Two sources may disagree at that point.
    (unless (and (memq (cdr entry) '(:internal :external)) (eq (car entry) sym))
      (unless (sxcl-symbol-package sym)
        (put sym 'sxcl-original-name (sxcl--cl-symbol-name sym))
        (put sym 'sxcl-home package))
      (puthash key (cons sym :internal) (sxcl--namespace-imports ns)))
    (unless (memq sym (sxcl--namespace-shadows ns))
      (push sym (sxcl--namespace-shadows ns)))))

(defun sxcl--rename-namespace (pkg names commands)
  (let ((ns (sxcl--namespace pkg)))
    (dolist (pair commands)
      (let ((old (intern-soft (sxcl--command-alias pkg (car pair)))))
        (when (and old (fboundp old) (eq (symbol-function old) (car pair)))
          (fmakunbound old))))
    (dolist (alias (sxcl--namespace-names ns)) (remhash alias sxcl--packages))
    (setf (sxcl--namespace-names ns) names)
    (aset pkg 1 (car names))
    (when names
      (sxcl--register pkg)
      (dolist (pair commands)
        (sxcl--publish-command (car pair) (symbol-function (car pair)))))))

(defun sxcl--forget-namespace (pkg)
  (let ((ns (sxcl--namespace pkg)) entries)
    (mapatoms (lambda (sym) (push (cons (symbol-name sym) sym) entries))
              (sxcl--namespace-table ns))
    (maphash (lambda (key entry) (push (cons key (car entry)) entries))
             (sxcl--namespace-imports ns))
    (dolist (pair entries) (sxcl--detach-symbol pkg (car pair) (cdr pair)))
    (sxcl--rename-namespace pkg nil nil)
    (setf (sxcl--namespace-uses ns) nil
          (sxcl--namespace-local-names ns) nil)
    (maphash (lambda (_ other)
               (setf (sxcl--namespace-local-names other)
                     (remove-if (lambda (pair) (eq (cdr pair) pkg))
                                (sxcl--namespace-local-names other))))
             sxcl--namespaces)))

(defun sxcl--exact-designator (x)
  (if (symbolp x) (sxcl--cl-symbol-name x) (sxcl--designator x)))

(defun sxcl--defpackage (name options)
  (let* ((primary (sxcl--name name)) (names (list primary))
         (spec (mapcar (lambda (option)
                         (case (car option)
                           ((:documentation :size) option)
                           ((:export :shadow :intern)
                            (cons (car option) (mapcar 'sxcl--exact-designator (cdr option))))
                           ((:import-from :shadowing-import-from)
                            (cons (car option)
                                  (cons (sxcl--name (cadr option))
                                        (mapcar 'sxcl--exact-designator (cddr option)))))
                           (:local-nicknames
                            (cons :local-nicknames
                                  (mapcar (lambda (pair) (mapcar 'sxcl--name pair))
                                          (cdr option))))
                           (t (cons (car option) (mapcar 'sxcl--name (cdr option))))))
                       options))
         (existing (sxcl--global-package primary)) uses exports interns shadows imports shadow-imports locals)
    (if existing
        (if (and (equal (sxcl-package-name existing) primary)
                 (equal spec (sxcl--namespace-definition (sxcl--namespace existing))))
            existing
          (error "Package %s already has a different definition" primary))
      (dolist (single '(:documentation :size))
        (when (> (count single spec :key 'car) 1)
          (sxcl--program-error "Repeated package option: %S" single)))
      (dolist (item spec)
        (cond ((eq (car item) :use) (setq uses (append uses (cdr item))))
              ((eq (car item) :documentation)
               (unless (and (= (length item) 2) (stringp (cadr item)))
                 (error "Invalid package documentation")))
              ((eq (car item) :local-nicknames)
               (dolist (pair (cdr item))
                 (unless (and (= (length pair) 2) (not (assoc (car pair) locals)))
                   (error "Invalid or repeated local nickname %S" pair))
                 (push (cons (car pair) (sxcl--package (cadr pair))) locals)))
              ((eq (car item) :nicknames) (setq names (append names (cdr item))))
              ((eq (car item) :size)
               ;; The host's package tables grow dynamically.
               (unless (and (= (length item) 2) (natnump (cadr item)))
                 (error "Invalid package size: %S" item)))
              ((eq (car item) :intern) (setq interns (append interns (cdr item))))
              ((eq (car item) :export) (setq exports (append exports (cdr item))))
              ((eq (car item) :shadow) (setq shadows (append shadows (cdr item))))
              ((eq (car item) :shadowing-import-from) (push (cdr item) shadow-imports))
              ((eq (car item) :import-from) (push (cdr item) imports))
              (t (error "Unsupported package option: %S" (car item)))))
      ;; Check disjoint option sets before registering or importing anything.
      (let ((seen (make-hash-table :test 'equal)))
        (dolist (item spec)
          (let ((kind (car item)))
            (when (memq kind '(:intern :shadow :shadowing-import-from :import-from))
              (dolist (key (if (memq kind '(:intern :shadow)) (cdr item) (cddr item)))
                (let ((prior (gethash key seen)))
                  (when (and prior (not (eq prior kind)))
                    (sxcl--program-error "Conflicting package options for %s" key))
                  (puthash key kind seen))))))
        (dolist (key exports)
          (when (eq (gethash key seen) :intern)
            (sxcl--program-error "Cannot both intern and export %s" key))))
      (dolist (alias names)
        (when (sxcl--global-package alias)
          (sxcl--package-failure alias "Package name in use: %s" alias)))
      (unless (assq :use spec) (setq uses '("CL")))
      (setq uses (mapcar 'sxcl--package uses))
      (when (memq sxcl--elisp uses)
        (error "Use elisp:name or :import-from for editor primitives"))
      (let* ((pkg (sxcl--new-package names uses spec))
             (ns (sxcl--namespace pkg))
             (table (sxcl--namespace-imports ns)) registered)
        (unwind-protect
            (progn
              (setf (sxcl--namespace-local-names ns) locals)
              (dolist (s shadows)
                (push (sxcl--own-symbol pkg (sxcl--name-key s)) (sxcl--namespace-shadows ns)))
              (dolist (item shadow-imports)
                (let ((source (sxcl--package (car item))))
                  (dolist (key (cdr item))
                    (let ((entry (sxcl--lookup-symbol (sxcl--name-key key) source)))
                      (unless entry (setq entry (sxcl--missing-import source key)))
                      (when (or (member key shadows) (gethash (sxcl--name-key key) table))
                        (error "Conflicting shadowing import: %s" key))
                      (sxcl--install-shadow pkg (car entry))))))
              (dolist (item imports)
                (let ((source (sxcl--package (car item))))
                  (dolist (key (cdr item))
                    (let* ((s (sxcl--name-key key)) (entry (sxcl--lookup-symbol s source)))
                      (unless entry (setq entry (sxcl--missing-import source key)))
                      (when (or (member key shadows)
                                (and (gethash s table)
                                     (not (eq (car (gethash s table)) (car entry)))))
                        (error "Conflicting import: %s" s))
                      (puthash s (cons (car entry) :internal) table)))))
              ;; Check the complete inherited set before publishing the package.
              (dolist (source uses)
                (maphash (lambda (key entry)
                           (let ((present (sxcl--lookup-symbol key pkg)))
                             (unless (or (eq (car entry) (car present))
                                         (memq (car present) (sxcl--namespace-shadows ns)))
                               (error "Conflicting inherited symbol: %s" key))))
                         (sxcl--namespace-exports (sxcl--namespace source))))
              (dolist (key interns)
                (sxcl--intern-entry (sxcl--name-key key) pkg))
              (dolist (key exports)
                (let ((s (sxcl--name-key key)))
                  (sxcl--update-symbol :export pkg s (car (sxcl--intern-entry s pkg)))))
              (setq registered (sxcl--register pkg)))
          (unless registered (remhash pkg sxcl--namespaces)))))))

(defun sxcl--read-symbol (sym)
  (let* ((spelling (symbol-name sym)) (name (downcase spelling))
         (colon (string-match ":" name)))
    (cond
     ((get sym 'sxcl-token) (sxcl--resolve-token (get sym 'sxcl-token)))
     ;; Preserve the reader's identity for #:foo, as well as compiler gensyms.
     ((not (or (get sym 'sxcl-source-token) (eq sym (intern-soft spelling)))) sym)
     ((memq sym '(backquote \, \,@ \,.)) sym)
     ((null colon) (car (sxcl--intern-entry name *package*)))
     ((= colon 0)
      (when (string-match ":" name 1) (error "Invalid keyword: %s" name))
      (intern name))
     (t
      (let* ((pkg (sxcl--package (substring name 0 colon)))
             (private (and (< (1+ colon) (length name)) (eq (aref name (1+ colon)) ?:)))
             (key (substring name (+ colon (if private 2 1)))))
        (when (or (equal key "") (string-match ":" key))
          (error "Invalid qualified name: %s" name))
        (if (or private (eq pkg sxcl--elisp))
            (car (sxcl--intern-entry key pkg))
          (let ((entry (sxcl--lookup-symbol key pkg)))
            (unless (eq (cdr entry) :external)
              (error "%s is not exported by %s" key (sxcl-package-name pkg)))
            (car entry))))))))

(defun sxcl--map-symbols (object transform seen &optional code reuse)
  ;; REUSE is only for new input from READ. Recursive reader macros can
  ;; already hold those cells when a later label refers back to them.
  ;; Quoted data needs the same names as code. Preserve reader sharing,
  ;; dotted tails, and cycles. Walk long list spines without recursing.
  (cond ((null object) nil)
        ((symbolp object) (funcall transform object))
        ((gethash object seen))
        ;; A package token is opaque. A vector copy loses its registry entry.
        ((sxcl-package-p object) object)
        ((sxcl--structure-form-p object)
         (sxcl--resolve-structure object transform seen reuse))
        ((sxcl--array-header object)
         ;; Literal #nA storage can itself refer to the enclosing array.
         (let* ((header (if reuse (sxcl--array-header object)
                          (copy-sequence (sxcl--array-header object))))
                (copy (if reuse object (record sxcl--array-tag header))))
           (puthash object copy seen)
           (aset header 3 (sxcl--map-symbols (aref header 3) transform seen code reuse))
           copy))
        ((and code (compiled-function-p object))
         (puthash object (funcall code object transform seen) seen))
        ((consp object)
         (let* ((head (if reuse object (cons nil nil))) (tail head))
           (while (and (consp object) (not (gethash object seen)))
             (puthash object tail seen)
             (setcar tail (sxcl--map-symbols (car object) transform seen code reuse))
             (setq object (cdr object))
             (when (and (consp object) (not (gethash object seen)))
               (unless reuse (setcdr tail (cons nil nil)))
               (setq tail (cdr tail))))
           (setcdr tail (sxcl--map-symbols object transform seen code reuse))
           head))
        ((vectorp object)
         (let ((copy (if reuse object (make-vector (length object) nil))))
           (puthash object copy seen)
           (dotimes (i (length object))
             (aset copy i (sxcl--map-symbols (aref object i) transform seen code reuse)))
           copy))
        (t object)))

(defun sxcl--resolve-form (form &optional resolved-objects)
  (sxcl--map-symbols form 'sxcl--read-symbol (or resolved-objects (make-hash-table :test 'eq))))

(defun sxcl--print-symbol (sym)
  (let* ((pkg (sxcl-symbol-package sym))
         (name (symbol-name sym)))
    (cond ((null pkg) sym)
          ((or (eq pkg sxcl--keyword)
               (eq sym (car (sxcl--lookup-symbol name *package*))))
           (intern name))
          (t
           (let ((entry (sxcl--lookup-symbol name pkg)))
             (intern (concat (downcase (sxcl-package-name pkg))
                             (if (eq (cdr entry) :external) ":" "::") name)))))))

(defun sxcl-prin1-to-string (object)
  (if (fboundp 'sxcl--printed-string) (sxcl--printed-string object)
    (sxcl--print-editor-object object)))

(defun sxcl--print-editor-object (object)
  (if (sxcl-package-p object)
      (format "#<package %s>" (sxcl-package-name object))
    (let ((print-circle t) (print-gensym t))
      (prin1-to-string
       (sxcl--map-symbols object 'sxcl--print-symbol (make-hash-table :test 'eq))))))

(defun sxcl--withdraw-command (name)
  ;; Do not remove a command that another package has taken over.
  (let* ((pkg (get name 'sxcl-home))
         (alias (and pkg (intern-soft (sxcl--command-alias pkg name)))))
    (when (and alias (fboundp alias) (eq (symbol-function alias) name))
      (sxcl--record-binding :alias alias sxcl--absent)
      (fmakunbound alias))))

(defun sxcl--publish-command (name function)
  ;; M-x completes in the ordinary obarray. Give an exported command a
  ;; qualified alias while keeping the definition on its real symbol.
  (let ((pkg (get name 'sxcl-home)))
    (when (and pkg (commandp function)
               (eq name (car (sxcl--exported pkg (symbol-name name)))))
      (let ((alias (intern (sxcl--command-alias pkg name))))
        (when (and (fboundp alias) (not (eq (symbol-function alias) name)))
          (error "Command name in use: %S" alias))
        (sxcl--record-binding :alias alias name)
        (defalias alias name)))))

(provide 'sxcl-packages)
