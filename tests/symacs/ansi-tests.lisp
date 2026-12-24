;;;; Run the upstream ANSI-TEST regression tester and complete test files.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; Run from a trusted suite checkout. Its fixtures use read-time evaluation.
;; Load the common sources in gclload1 order, without INIT's file cleanup.
;; Run with standard CL symbol printing. The interactive editor defaults
;; to lowercase for the benefit of buffers containing both dialects.
(setq *print-case* :upcase *read-eval* t elisp:max-lisp-eval-depth 6000 elisp:max-specpdl-size 16000)
(defun cl-user::ansi-load (name)
  (load (concatenate 'string (elisp:getenv "SXCL_ANSI_SOURCE") name)))
(cl-user::ansi-load "rt-package.lsp")
(cl-user::ansi-load "rt.lsp")
;; Upstream auxiliaries request other helpers by basename. Keep all
;; loads source-only so a run never writes objects into the checkout.
(defun compile-and-load (name &key force)
  (declare (ignore force))
  (load (merge-pathnames name *load-pathname*)))
(defun compile-and-load* (name &key force)
  (declare (ignore force))
  (cl-user::ansi-load (concatenate 'string "auxiliary/" name)))
(cl-user::ansi-load "cl-test-package.lsp")
(in-package :cl-test)
(cl-user::ansi-load "auxiliary/ansi-aux-macros.lsp")
(cl-user::ansi-load "universe.lsp")
(cl-user::ansi-load "auxiliary/random-aux.lsp")
(cl-user::ansi-load "auxiliary/ansi-aux.lsp")
(cl-user::ansi-load "cl-symbol-names.lsp")
(cl-user::ansi-load "notes.lsp")
(cl-user::ansi-load "auxiliary/cons-aux.lsp")
(cl-user::ansi-load "auxiliary/types-aux.lsp")

(let ((group (elisp:getenv "SXCL_ANSI_GROUP")))
  (flet ((files (dir &rest names)
           (dolist (name names)
             (cl-user::ansi-load (concatenate 'string dir "/" name ".lsp")))))
    (cond
      ((string= group "objects")
       (files "auxiliary" "defclass-aux")
       (files "objects"
              "class-of" "find-class" "class-name" "allocate-instance"
              "slot-boundp" "slot-exists-p" "slot-value" "slot-makunbound"
              "with-slots" "with-accessors" "method-qualifiers"
              "next-method-p" "call-next-method"))
      ((string= group "conditions")
       (files "auxiliary" "define-condition-aux")
       (files "conditions"
              "condition" "cell-error-name" "error" "invoke-debugger" "handler-bind"
              "handler-case" "ignore-errors" "make-condition" "restart-bind"
              "restart-case" "with-simple-restart" "compute-restarts"))
      ((string= group "restarts")
       (files "auxiliary" "define-condition-aux")
       (files "conditions"
              "abort" "assert" "cerror" "check-type" "continue"
              "define-condition" "muffle-warning" "store-value" "use-value"
              "warn" "with-condition-restarts"))
      ((string= group "streams")
       (files "streams"
              "make-string-input-stream" "make-string-output-stream"
              "get-output-stream-string" "with-input-from-string"
              "with-output-to-string" "read-char" "read-char-no-hang"
              "unread-char" "peek-char" "read-line" "write-char" "write-line"
              "write-string" "terpri" "fresh-line" "with-open-stream"))
      ((string= group "pathnames")
       (files "auxiliary" "pathnames-aux")
       (files "pathnames"
              "pathnamep" "pathname" "make-pathname" "pathname-host"
              "pathname-device" "pathname-directory" "pathname-name"
              "pathname-type" "pathname-version" "namestring"
              "file-namestring" "directory-namestring" "host-namestring"
              "wild-pathname-p"))
      ((string= group "floats")
       (files "auxiliary" "numbers-aux")
       (files "numbers"
              "floatp" "float" "epsilons" "realp" "numberp" "integerp"
              "rationalp" "complexp" "plusp" "minusp" "zerop" "abs" "signum"
              "realpart" "imagpart" "conjugate" "complex" "expt"
              "sqrt"))
      ((string= group "reader")
       (files "auxiliary" "reader-aux")
       (files "reader"
              "readtablep" "copy-readtable" "readtable-case"
              "set-macro-character" "get-macro-character" "set-syntax-from-char"
              "read-from-string" "read-delimited-list" "read-preserving-whitespace"
              "with-standard-io-syntax"))
      ((string= group "dispatch")
       (files "auxiliary" "defclass-aux")
       (files "objects"
              "defgeneric" "defmethod" "ensure-generic-function" "find-method"
              "compute-applicable-methods" "add-method" "remove-method"
              "no-applicable-method" "no-next-method"))
      ((string= group "custom")
       (files "auxiliary" "defclass-aux")
       (files "objects"
              "define-method-combination" "define-method-combination-long-form"))
      ((string= group "combinations")
       (files "auxiliary" "defclass-aux")
       (files "objects"
              "defgeneric-method-combination-and" "defgeneric-method-combination-append"
              "defgeneric-method-combination-list" "defgeneric-method-combination-max"
              "defgeneric-method-combination-min" "defgeneric-method-combination-nconc"
              "defgeneric-method-combination-or" "defgeneric-method-combination-plus"
              "defgeneric-method-combination-progn"))
      ((string= group "lifecycle")
       (files "auxiliary" "defclass-aux")
       (files "objects"
              "defclass" "defclass-01" "defclass-02" "defclass-03" "defclass-errors"
              "defclass-forward-reference" "make-instance" "reinitialize-instance"
              "shared-initialize" "slot-missing" "slot-unbound" "unbound-slot"
              "change-class" "update-instance-for-different-class"
              "make-instances-obsolete" "make-load-form" "make-load-form-order"
              "make-load-form-saving-slots"))
      ((string= group "streamops")
       (files "streams"
              "make-broadcast-stream" "broadcast-stream-streams"
              "make-concatenated-stream" "concatenated-stream-streams"
              "make-two-way-stream" "two-way-stream-input-stream"
              "two-way-stream-output-stream" "make-echo-stream"
              "echo-stream-input-stream" "echo-stream-output-stream"
              "input-stream-p" "output-stream-p" "interactive-stream-p"
              "open-stream-p" "streamp" "stream-error-stream"))
      ((string= group "io")
       (files "streams"
              "listen" "clear-input" "finish-output" "force-output"
              "clear-output" "make-synonym-stream" "synonym-stream-symbol"
              "stream-external-format" "stream-element-type"))
      ((string= group "fileio")
       (files "streams"
              "read-byte" "read-sequence" "write-sequence" "file-length"
              "file-position" "file-string-length" "open" "with-open-file"))
      ((string= group "arrays")
       (files "auxiliary" "array-aux" "bit-aux")
       (files "arrays"
              "aref" "array" "array-t" "array-as-class" "simple-array"
              "simple-array-t" "bit-vector" "simple-bit-vector" "make-array"
              "adjust-array" "adjustable-array-p" "array-displacement"
              "array-dimension" "array-dimensions" "array-element-type"
              "array-has-fill-pointer-p" "array-in-bounds-p" "array-misc"
              "array-rank" "array-row-major-index" "array-total-size"
              "arrayp"))
      ((string= group "vectors")
       (files "auxiliary" "array-aux" "bit-aux")
       (files "arrays"
              "fill-pointer" "row-major-aref" "simple-vector-p" "svref"
              "upgraded-array-element-type" "vector" "vector-pop"
              "vector-push" "vector-push-extend" "vectorp"))
      ((string= group "bitops")
       (files "auxiliary" "array-aux" "bit-aux")
       (files "arrays"
              "bit" "sbit" "bit-and" "bit-andc1" "bit-andc2" "bit-eqv"
              "bit-ior" "bit-nand" "bit-nor" "bit-orc1" "bit-orc2" "bit-xor"
              "bit-not" "bit-vector-p" "simple-bit-vector-p"))
      ((string= group "hashes")
       (files "auxiliary" "hash-table-aux")
       (files "hash-tables"
              "hash-table" "make-hash-table" "hash-table-p" "hash-table-count"
              "hash-table-size" "hash-table-rehash-size" "hash-table-rehash-threshold"
              "hash-table-test" "gethash" "remhash" "clrhash" "maphash"
              "with-hash-table-iterator" "sxhash"))
      ((string= group "trees")
       (files "cons"
              "sublis" "nsublis" "subst" "subst-if" "subst-if-not" "nsubst"
              "nsubst-if" "nsubst-if-not" "tree-equal"))
      ((string= group "sets")
       (files "cons"
              "adjoin" "intersection" "nintersection" "union" "nunion"
              "set-difference" "nset-difference" "set-exclusive-or"
              "nset-exclusive-or" "subsetp"))
      ((string= group "pairs")
       (files "cons"
              "list-length" "make-list" "endp" "nconc" "append" "butlast"
              "nbutlast" "last" "ldiff" "tailp" "member" "member-if"
              "member-if-not" "mapcan" "mapcon" "assoc" "assoc-if"
              "assoc-if-not" "rassoc" "rassoc-if" "rassoc-if-not"
              "cons-test-01" "cons-test-03" "cons-test-05"))
      ((string= group "structures")
       (files "structures"
              "structure-00" "structures-01" "structures-02" "structures-03"
              "structures-04"))
      ((string= group "symbols")
       (files "auxiliary" "cl-symbols-aux")
       (files "symbols"
              "cl-symbols" "symbolp" "keywordp" "make-symbol" "copy-symbol"
              "gensym" "gentemp" "symbol-function" "symbol-name" "boundp"
              "special-operator-p" "makunbound" "set" "remprop"
              "get"))
      ((string= group "packages")
       (files "auxiliary"
              "packages00-aux" "package-aux")
       (files "packages"
              "find-symbol" "find-all-symbols" "find-package"
              "list-all-packages" "package-name" "package-nicknames" "intern"
              "export" "rename-package" "shadow" "shadowing-import"
              "delete-package" "make-package" "with-package-iterator"
              "unexport" "unintern" "in-package" "unuse-package" "use-package"
              "defpackage" "do-symbols" "do-external-symbols" "do-all-symbols"
              "packagep" "package-error" "package-error-package" "keyword"
              "package-shadowing-symbols" "package-use-list"
              "package-used-by-list" "import"))
      ((string= group "evaluation")
       (files "eval-and-compile"
              "eval" "eval-and-compile" "compile" "compiler-macros"
              "constantp" "lambda" "eval-when" "define-compiler-macro"
              "define-symbol-macro" "defmacro" "the" "symbol-macrolet"
              "proclaim" "declaim" "locally" "ignore" "ignorable"
              "dynamic-extent" "optimize" "special" "macroexpand"
              "macroexpand-1" "declaration" "type" "macro-function"))
      ((string= group "files")
       (files "files"
              "directory" "probe-file" "ensure-directories-exist" "truename"
              "file-author" "file-write-date" "rename-file" "delete-file"
              "file-error"))
      ((string= group "types")
       (files "types-and-classes"
              "types-and-class" "types-and-class-2" "coerce" "deftype"
              "standard-generic-function" "type-of" "typep"
              "class-precedence-lists"))
      ((string= group "subtypes")
       (files "types-and-classes"
              "subtypep" "subtypep-integer" "subtypep-float"
              "subtypep-rational" "subtypep-real" "subtypep-member"
              "subtypep-eql" "subtypep-array" "subtypep-function"
              "subtypep-complex"))
      ((string= group "names")
       (files "auxiliary" "pathnames-aux")
       (files "pathnames"
              "pathnames" "load-logical-pathname-translations"
              "logical-pathname" "logical-pathname-translations"
              "translate-logical-pathname" "enough-namestring"
              "merge-pathnames" "pathname-match-p" "parse-namestring"))
      ((string= group "rounding")
       (files "auxiliary" "numbers-aux" "floor-aux" "ffloor-aux" "ceiling-aux"
              "fceiling-aux" "truncate-aux" "ftruncate-aux"
              "round-aux" "fround-aux")
       (files "numbers"
              "floor" "ffloor" "ceiling" "fceiling" "truncate" "ftruncate"
              "round" "fround"))
      ((string= group "trig")
       (files "auxiliary" "numbers-aux" "exp-aux")
       (files "numbers"
              "sin" "cos" "tan" "asin" "acos" "atan" "sinh" "cosh" "tanh"
              "asinh" "acosh" "atanh" "exp" "log" "cis" "phase"))
      ((string= group "math")
       (files "auxiliary" "numbers-aux" "times-aux" "division-aux"
              "gcd-aux")
       (files "numbers"
              "number-comparison" "max" "min" "times" "plus" "minus"
              "divide" "oneplus" "oneminus" "gcd" "incf" "decf" "lcm"
              "isqrt" "random" "random-state-p" "make-random-state"
              "numerator-denominator" "parse-integer" "rational"
              "rationalize" "real" "upgraded-complex-part-type"
              "arithmetic-error"))
      ((string= group "fields")
       (files "auxiliary" "numbers-aux")
       (files "numbers"
              "deposit-field" "dpb" "ldb" "mask-field"))
      ((string= group "readforms")
       (files "auxiliary" "reader-aux")
       (files "reader"
              "reader-test" "read" "dispatch-macro-characters"))
      ((string= group "suppress")
       (files "auxiliary" "reader-aux")
       (files "reader"
              "read-suppress"))
      ((string= group "tokens")
       (files "auxiliary" "reader-aux")
       (files "reader"
              "syntax-tokens"))
      ((string= group "syntax")
       (files "auxiliary" "reader-aux")
       (files "reader"
              "syntax"))
      ((string= group "flow")
       (files "data-and-control-flow"
              "and" "or" "if" "cond" "when" "unless" "not-and-null" "prog1" "prog2"
              "progn" "values" "values-list" "multiple-value-bind"
              "multiple-value-call" "multiple-value-list" "multiple-value-prog1"
              "multiple-value-setq" "nth-value" "block" "return" "return-from"
              "catch" "unwind-protect" "tagbody" "prog" "progv" "let" "letstar"
              "flet" "labels" "function" "funcall" "apply" "complement" "constantly"
              "identity" "eql" "equal" "equalp" "case" "ecase" "typecase"
              "etypecase"))
      ((string= group "places")
       (files "data-and-control-flow"
              "places" "psetf" "psetq" "shiftf" "rotatef" "define-modify-macro"
              "defsetf" "define-setf-expander" "get-setf-expansion"
              "destructuring-bind" "lambda-parameters-limit" "lambda-list-keywords"
              "call-arguments-limit" "macrolet" "functionp" "every" "some"
              "notevery" "notany"))
      ((string= group "definitions")
       (files "data-and-control-flow"
              "data-and-control-flow" "compiled-function-p" "defconstant"
              "defparameter" "defun" "defvar" "fboundp" "fdefinition" "fmakunbound"
              "function-lambda-expression" "nil" "t" "ccase" "ctypecase"))
      ((string= group "iteration")
       (files "iteration"
              "do" "dostar" "dolist" "dotimes" "loop" "loop1" "loop2" "loop3"
              "loop4" "loop5" "loop6" "loop7" "loop8" "loop9" "loop10" "loop11"
              "loop12" "loop13" "loop14" "loop15" "loop16" "loop17"))
      ((string= group "lists")
       (files "cons"
              "cons" "consp" "atom" "list" "listp" "copy-list" "copy-alist"
              "copy-tree" "cxr" "rplaca" "rplacd" "getf" "get-properties" "remf"
              "acons" "pairlis" "nth" "nthcdr" "rest" "push" "pop" "pushnew"
              "revappend" "nreconc" "mapc" "mapcar" "maplist" "mapl"))
      ((string= group "bits")
       (files "numbers"
              "ash" "boole" "byte" "evenp" "oddp" "integer-length" "logand"
              "logandc1" "logandc2" "logbitp" "logcount" "logeqv" "logior" "lognand"
              "lognor" "lognot" "logorc1" "logorc2" "logtest" "logxor"))
      ((string= group "characters")
       (files "auxiliary" "char-aux")
       (files "characters" "character" "char-compare" "name-char"))
      ((string= group "strings")
       (files "auxiliary" "string-aux")
       (files "strings"
              "char-schar" "string" "base-string" "simple-string" "simple-base-string"
              "simple-string-p" "stringp" "string-upcase" "string-downcase"
              "string-capitalize" "nstring-upcase" "nstring-downcase" "nstring-capitalize"
              "string-trim" "string-left-trim" "string-right-trim" "string-comparisons"
              "make-string"))
      ((string= group "sequences")
       (files "auxiliary" "search-aux" "subseq-aux" "remove-aux" "remove-duplicates-aux")
       (files "sequences"
              "copy-seq" "elt" "fill" "fill-strings" "make-sequence" "map" "map-into"
              "reduce" "count" "count-if" "count-if-not" "reverse" "nreverse" "sort"
              "stable-sort" "length" "find" "find-if" "find-if-not" "position"
              "position-if" "position-if-not" "search-list" "search-vector"
              "search-bitvector" "search-string" "mismatch" "replace" "subseq"
              "substitute" "substitute-if" "substitute-if-not" "nsubstitute"
              "nsubstitute-if" "nsubstitute-if-not" "concatenate" "merge" "remove"
              "remove-duplicates"))
      ((string= group "construction")
       (files "system-construction"
              "compile-file" "load-file" "with-compilation-unit" "features" "modules"))
      ((string= group "environment")
       (files "environment"
              "apropos" "apropos-list" "describe" "disassemble" "environment-functions"
              "room" "time" "trace" "user-homedir-pathname" "decode-universal-time"
              "encode-universal-time" "get-universal-time" "sleep" "get-internal-time"
              "documentation" "inspect" "dribble" "ed"))
      ((string= group "printchars")
       (files "auxiliary" "printer-aux")
       (files "printer" "print-characters"))
      ((string= group "printsymbols")
       (files "auxiliary" "printer-aux")
       (files "printer" "print-symbols"))
      ((string= group "printstrings")
       (files "auxiliary" "printer-aux")
       (files "printer" "print-strings"))
      ((string= group "printlimits")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer" "print-lines" "print-level" "print-length"))
      ((string= group "printapi")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer" "write" "print" "prin1" "princ"
              "write-to-string" "prin1-to-string" "princ-to-string"))
      ((string= group "pretty")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer"
              "pprint-dispatch" "pprint-fill" "pprint-linear" "pprint-tabular"
              "pprint-indent" "pprint-logical-block" "pprint-exit-if-list-exhausted"
              "pprint-newline" "pprint-tab" "print-unreadable-object"))
      ((string= group "printnumbers")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer" "print-integers" "print-ratios"))
      ((string= group "printreal")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer" "print-floats" "print-complex"))
      ((string= group "printlists")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer" "print-cons" "print-backquote"))
      ((string= group "printarrays")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer" "print-bit-vector" "print-vector" "print-array"))
      ((string= group "printobjects")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer" "print-random-state" "print-pathname" "print-structure" "printer-control-vars" "pprint" "copy-pprint-dispatch"))
      ((string= group "formatchars")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer/format" "format-c" "formatter-c" "format-percent" "format-ampersand" "format-page" "format-tilde"))
      ((string= group "formatintegers")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer/format" "format-r" "format-d"))
      ((string= group "formatbinary")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer/format" "format-b"))
      ((string= group "formatoctal")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer/format" "format-o"))
      ((string= group "formathex")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer/format" "format-x"))
      ((string= group "formatreal")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer/format" "format-f"))
      ((string= group "formatexponential")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer/format" "format-e"))
      ((string= group "formatobjects")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer/format" "format-a" "format-s"))
      ((string= group "misc")
       (files "misc" "misc" "misc-cmucl-type-prop"))
      ((string= group "directives")
       (files "auxiliary" "printer-aux" "backquote-aux")
       (files "printer/format"
              "format-underscore" "format-logical-block" "format-i" "format-slash"
              "format-t" "format-justify" "format-goto" "format-conditional"
              "format-brace" "format-question" "format-paren" "format-p"
              "format-circumflex" "format-newline"))
      (t (error "Unknown ANSI-TEST group ~A" group)))))

;; Run after LOAD unwinds. The construction tests inspect the initial
;; values of *LOAD-PATHNAME* and *LOAD-TRUENAME*.
(defun ansi-run ()
  (let ((group (elisp:getenv "SXCL_ANSI_GROUP"))
        (count (length (rt:pending-tests))))
    (when (zerop count) (error "No tests registered for ~A" group))
    (rt:do-tests :compile (equal (elisp:getenv "SXCL_ANSI_COMPILE") "1"))
    (let ((passed (length rt:*passed-tests*)) (failed (length rt:*failed-tests*)))
      (unless (= count (+ passed failed)) (error "Incomplete ANSI-TEST run"))
      ;; Use RT's recorded successes for the checklist. Ordinary progress
      ;; output can contain case names in compiler warnings and diagnostics.
      (when (elisp:getenv "SXCL_ANSI_REPORT_PASSES")
        (dolist (test rt:*passed-tests*)
          (format t "~&SXCL-PASS ~A~%" test)))
      (format t "~&ANSI-TEST ~A ~D passed ~D failed ~D total~%" group passed failed count))))
