;;; subr.el --- basic lisp subroutines for SXEmacs

;; Copyright (C) 1985, 86, 92, 94, 95, 99, 2000, 2001, 2002, 2003
;;   Free Software Foundation, Inc.
;; Copyright (C) 1995 Tinker Systems and INS Engineering Corp.
;; Copyright (C) 1995 Sun Microsystems.
;; Copyright (C) 2000, 2001, 2002, 2003 Ben Wing.

;; Maintainer: SXEmacs Development Team
;; Keywords: extensions, dumped, internal

;; This file is part of SXEmacs.

;; SXEmacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; SXEmacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Synched up with: FSF 19.34.  Some things synched up with later versions.

;;; Commentary:

;; This file is dumped with SXEmacs.

;; There's not a whole lot in common now with the FSF version,
;; be wary when applying differences.  I've left in a number of lines
;; of commentary just to give diff(1) something to synch itself with to
;; provide useful context diffs. -sb

;; BEGIN SYNCHED WITH FSF 21.2

;;; Code:
(defvar custom-declare-variable-list nil
  "Record `defcustom' calls made before `custom.el' is loaded to handle them.
Each element of this list holds the arguments to one call to `defcustom'.")

;; Use this, rather than defcustom, in subr.el and other files loaded
;; before custom.el.  See dumped-lisp.el.
(defun custom-declare-variable-early (&rest arguments)
  (setq custom-declare-variable-list
	(cons arguments custom-declare-variable-list)))


(defun macro-declaration-function (macro decl)
  "Process a declaration found in a macro definition.
This is set as the value of the variable `macro-declaration-function'.
MACRO is the name of the macro being defined.
DECL is a list `(declare ...)' containing the declarations.
The return value of this function is not used."
  (dolist (d (cdr decl))
    (cond ((and (consp d) (eq (car d) 'indent))
	   (put macro 'lisp-indent-function (cadr d)))
	  ((and (consp d) (eq (car d) 'debug))
	   (put macro 'edebug-form-spec (cadr d)))
	  (t
	   (message "Unknown declaration %s" d)))))

(setq macro-declaration-function 'macro-declaration-function)


;;;; Lisp language features.

(defmacro lambda (&rest cdr)
  "Return a lambda expression.
A call of the form (lambda ARGS DOCSTRING INTERACTIVE BODY) is
self-quoting; the result of evaluating the lambda expression is the
expression itself.  The lambda expression may then be treated as a
function, i.e., stored as the function value of a symbol, passed to
funcall or mapcar, etc.

ARGS should take the same form as an argument list for a `defun'.
Optional DOCSTRING is a documentation string.
If present, it should describe how to call the function.  Docstrings are
rarely useful unless the lambda will be named, eg, using `fset'.
Optional INTERACTIVE should be a call to the function `interactive'.
BODY should be a list of lisp expressions.

The byte-compiler treats lambda expressions specially.  If the lambda
expression is syntactically a function to be called, it will be compiled
unless protected by `quote'.  Conversely, quoting a lambda expression with
`function' hints to the byte-compiler that it should compile the expression.
\(The byte-compiler may or may not actually compile it; for example it will
never compile lambdas nested in a data structure: `'(#'(lambda (x) x))').

The byte-compiler will warn about common problems such as the form
`(fset 'f '(lambda (x) x))' (the lambda cannot be byte-compiled; probably
the programmer intended `#'', although leaving the lambda unquoted will
normally suffice), but in general is it the programmer's responsibility to
quote lambda expressions appropriately."
  `(function (lambda ,@cdr)))

;; FSF 21.2 has various basic macros here.  We don't because they're either
;; in cl*.el (which we dump and hence is always available) or built-in.

;; More powerful versions in cl.el.
;(defmacro push (newelt listname)
;(defmacro pop (listname)

;; Built-in.
;(defmacro when (cond &rest body)
;(defmacro unless (cond &rest body)

;; More powerful versions in cl-macs.el.
;(defmacro dolist (spec &rest body)
;(defmacro dotimes (spec &rest body)

;; In cl.el.  Ours are defun, but cl arranges for them to be inlined anyway.
;(defsubst caar (x)
;(defsubst cadr (x)
;(defsubst cdar (x)
;(defsubst cddr (x)

;; Built-in.  Our `last' is more powerful in that it handles circularity.
;(defun last (x &optional n)
;(defun butlast (x &optional n)
;(defun nbutlast (x &optional n)

;; In cl-seq.el.
;(defun remove (elt seq)
;(defun remq (elt list)

(defmacro defun-when-void (&rest args)
  "Define a function, just like `defun', unless it's already defined.
Used for compatibility among different emacs variants."
  `(if (fboundp ',(car args))
       nil
     (defun ,@args)))

(defmacro define-function-when-void (&rest args)
  "Define a function, just like `define-function', unless it's already defined.
Used for compatibility among different emacs variants."
  `(if (fboundp ,(car args))
       nil
     (define-function ,@args)))


(defun flatten-tree (tree)
  "Return the non-nil leaves of TREE in order, including dotted tails."
  (let ((pending (list tree)) leaves)
    (while pending
      (let ((node (car pending)))
        (setq pending (cdr pending))
        (cond ((consp node)
               (setq pending (cons (car node) (cons (cdr node) pending))))
              (node (setq leaves (cons node leaves))))))
    (nreverse leaves)))

(defun alist-get--cell (key alist testfn)
  (if (or (null testfn) (eq testfn 'eq))
      (assq key alist)
    (assoc key alist testfn)))

(defun alist-get (key alist &optional default remove testfn)
  "Return the first value for KEY in ALIST, or DEFAULT when absent.
Compare keys with TESTFN, which defaults to `eq'.  As a `setf' place,
update the first matching pair or prepend a new one.  A non-nil REMOVE
in a place removes the pair when the new value is `eql' to DEFAULT."
  (let ((pair (alist-get--cell key alist testfn)))
    (if pair (cdr pair) default)))

(defun assoc-default (key alist &optional test default)
  "Find object KEY in a pseudo-alist ALIST.
ALIST is a list of conses or objects.  Each element (or the element's car,
if it is a cons) is compared with KEY by evaluating (TEST (car elt) KEY).
If that is non-nil, the element matches;
then `assoc-default' returns the element's cdr, if it is a cons,
or DEFAULT if the element is not a cons.

If no element matches, the value is nil.
If TEST is omitted or nil, `equal' is used."
  (let (found (tail alist) value)
    (while (and tail (not found))
      (let ((elt (car tail)))
	(when (funcall (or test 'equal) (if (consp elt) (car elt) elt) key)
	  (setq found t value (if (consp elt) (cdr elt) default))))
      (setq tail (cdr tail)))
    value))

(defun assoc-ignore-case (key alist)
  "Like `assoc', but ignores differences in case and text representation.
KEY must be a string.  Upper-case and lower-case letters are treated as equal."
  (let (element)
    (while (and alist (not element))
      (if (string= (downcase key) (downcase (car (car alist))))
	  (setq element (car alist)))
      (setq alist (cdr alist)))
    element))

(defun assoc-ignore-representation (key alist)
  "Like `assoc', but ignores differences in text representation.
KEY must be a string."
  (let (element)
    (while (and alist (not element))
      (if (string= key (car (car alist)))
	  (setq element (car alist)))
      (setq alist (cdr alist)))
    element))

(defun member-ignore-case (elt list)
  "Like `member', but ignores differences in case and text representation.
ELT must be a string.  Upper-case and lower-case letters are treated as equal."
  (while (and list (not (string= (downcase elt) (downcase (car list)))))
    (setq list (cdr list)))
  list)


;;;; Keymap support.
;; XEmacs: removed to keymap.el

;;;; The global keymap tree.

;;; global-map, esc-map, and ctl-x-map have their values set up in
;;; keymap.c; we just give them docstrings here.

;;;; Event manipulation functions.

;; XEmacs: This stuff is done in C Code.

;;;; Obsolescent names for functions generally appear elsewhere, in
;;;; obsolete.el or in the files they are related do.  Many very old
;;;; obsolete stuff has been removed entirely (e.g. anything with `dot' in
;;;; place of `point').

; alternate names (not obsolete)
(if (not (fboundp 'mod)) (define-function 'mod '%))
(define-function 'move-marker 'set-marker)
(define-function 'beep 'ding)		; preserve lingual purity
(define-function 'indent-to-column 'indent-to)
(define-function 'backward-delete-char 'delete-backward-char)
(define-function 'search-forward-regexp (symbol-function 're-search-forward))
(define-function 'search-backward-regexp (symbol-function 're-search-backward))
(define-function 'remove-directory 'delete-directory)
(define-function 'set-match-data 'store-match-data)
(define-function 'send-string-to-terminal 'external-debugging-output)

;; XEmacs:
(defun local-variable-if-set-p (sym buffer)
  "Return t if SYM would be local to BUFFER after it is set.
A nil value for BUFFER is *not* the same as (current-buffer), but
can be used to determine whether `make-variable-buffer-local' has been
called on SYM."
  (local-variable-p sym buffer t))


;;;; Hook manipulation functions.

;; (defconst run-hooks 'run-hooks ...)

(defun make-local-hook (hook)
  "Make the hook HOOK local to the current buffer.
The return value is HOOK.

You never need to call this function now that `add-hook' does it for you
if its LOCAL argument is non-nil.

When a hook is local, its local and global values
work in concert: running the hook actually runs all the hook
functions listed in *either* the local value *or* the global value
of the hook variable.

This function works by making `t' a member of the buffer-local value,
which acts as a flag to run the hook functions in the default value as
well.  This works for all normal hooks, but does not work for most
non-normal hooks yet.  We will be changing the callers of non-normal
hooks so that they can handle localness; this has to be done one by
one.

This function does nothing if HOOK is already local in the current
buffer.

Do not use `make-local-variable' to make a hook variable buffer-local."
  (if (local-variable-p hook (current-buffer)) ; XEmacs
      nil
    (or (boundp hook) (set hook nil))
    (make-local-variable hook)
    (set hook (list t)))
  hook)

(defun add-hook (hook function &optional append local)
  "Add to the value of HOOK the function FUNCTION.
FUNCTION is not added if already present.
FUNCTION is added (if necessary) at the beginning of the hook list
unless the optional argument APPEND is non-nil, in which case
FUNCTION is added at the end.

The optional fourth argument, LOCAL, if non-nil, says to modify
the hook's buffer-local value rather than its default value.
This makes the hook buffer-local if needed.
To make a hook variable buffer-local, always use
`make-local-hook', not `make-local-variable'.

HOOK should be a symbol, and FUNCTION may be any valid function.  If
HOOK is void, it is first set to nil.  If HOOK's value is a single
function, it is changed to a list of functions.

You can remove this hook yourself using `remove-hook'.

See also `add-one-shot-hook'."
  (or (boundp hook) (set hook nil))
  (or (default-boundp hook) (set-default hook nil))
  (if local (unless (local-variable-if-set-p hook (current-buffer)) ; XEmacs
	      (make-local-hook hook))
    ;; Detect the case where make-local-variable was used on a hook
    ;; and do what we used to do.
    (unless (and (consp (symbol-value hook)) (memq t (symbol-value hook)))
      (setq local t)))
  (let ((hook-value (if local (symbol-value hook) (default-value hook))))
    ;; If the hook value is a single function, turn it into a list.
    (when (or (not (listp hook-value)) (eq (car hook-value) 'lambda))
      (setq hook-value (list hook-value)))
    ;; Do the actual addition if necessary
    (unless (member function hook-value)
      (setq hook-value
	    (if append
		(append hook-value (list function))
	      (cons function hook-value))))
    ;; Set the actual variable
    (if local (set hook hook-value) (set-default hook hook-value))))

(defun remove-hook (hook function &optional local)
  "Remove from the value of HOOK the function FUNCTION.
HOOK should be a symbol, and FUNCTION may be any valid function.  If
FUNCTION isn't the value of HOOK, or, if FUNCTION doesn't appear in the
list of hooks to run in HOOK, then nothing is done.  See `add-hook'.

The optional third argument, LOCAL, if non-nil, says to modify
the hook's buffer-local value rather than its default value.
This makes the hook buffer-local if needed.
To make a hook variable buffer-local, always use
`make-local-hook', not `make-local-variable'."
  (or (boundp hook) (set hook nil))
  (or (default-boundp hook) (set-default hook nil))
  (if local (unless (local-variable-if-set-p hook (current-buffer)) ; XEmacs
	      (make-local-hook hook))
    ;; Detect the case where make-local-variable was used on a hook
    ;; and do what we used to do.
    (unless (and (consp (symbol-value hook)) (memq t (symbol-value hook)))
      (setq local t)))
  (let ((hook-value (if local (symbol-value hook) (default-value hook))))
    ;; Remove the function, for both the list and the non-list cases.
    ;; XEmacs: add hook-test, for handling one-shot hooks.
    (flet ((hook-test
	     (fn hel)
	     (or (equal fn hel)
		 (and (symbolp hel)
		      (equal fn
			     (get hel 'one-shot-hook-fun))))))
      (if (or (not (listp hook-value)) (eq (car hook-value) 'lambda))
	  (if (equal hook-value function) (setq hook-value nil))
	(setq hook-value (delete* function (copy-sequence hook-value)
				  :test 'hook-test)))
      ;; If the function is on the global hook, we need to shadow it locally
      ;;(when (and local (member* function (default-value hook)
      ;;                          :test 'hook-test)
      ;;	       (not (member* (cons 'not function) hook-value
      ;;                             :test 'hook-test)))
      ;;  (push (cons 'not function) hook-value))
      ;; Set the actual variable
      (if local (set hook hook-value) (set-default hook hook-value)))))

;; XEmacs addition
;; #### we need a coherent scheme for indicating compatibility info,
;; so that it can be programmatically retrieved.
(defun obarray-make (&optional size)
  "Make an empty symbol table for approximately SIZE symbols."
  (make-vector (max 1 (or size 151)) 0))

(defun run-hook-wrapped (hook wrapper &rest args)
  "Call WRAPPER with each HOOK function and ARGS until it returns non-nil."
  (let ((functions (and (boundp hook) (symbol-value hook)))
        (global (and (boundp hook) (default-value hook))))
    (when (functionp functions) (setq functions (list functions)))
    (when (functionp global) (setq global (list global)))
    (catch 'result
      (dolist (fn functions)
        (dolist (f (if (eq fn t) global (list fn)))
          (unless (eq f t)
            (let ((value (apply wrapper f args)))
              (when value (throw 'result value)))))))))

(defun add-local-hook (hook function &optional append)
  "Add to the local value of HOOK the function FUNCTION.
You don't need this any more.  It's equivalent to specifying the LOCAL
argument to `add-hook'."
  (add-hook hook function append t))

;; XEmacs addition
(defun remove-local-hook (hook function)
  "Remove from the local value of HOOK the function FUNCTION.
You don't need this any more.  It's equivalent to specifying the LOCAL
argument to `remove-hook'."
  (remove-hook hook function t))

(defun add-one-shot-hook (hook function &optional append local)
  "Add to the value of HOOK the one-shot function FUNCTION.
FUNCTION will automatically be removed from the hook the first time
after it runs (whether to completion or to an error).
FUNCTION is not added if already present.
FUNCTION is added (if necessary) at the beginning of the hook list
unless the optional argument APPEND is non-nil, in which case
FUNCTION is added at the end.

HOOK should be a symbol, and FUNCTION may be any valid function.  If
HOOK is void, it is first set to nil.  If HOOK's value is a single
function, it is changed to a list of functions.

You can remove this hook yourself using `remove-hook'.

See also `add-hook'."
  (let ((sym (gensym)))
    (fset sym `(lambda (&rest args)
		 (unwind-protect
		     (apply ',function args)
		   (remove-hook ',hook ',sym ',local))))
    (put sym 'one-shot-hook-fun function)
    (add-hook hook sym append local)))

(defun add-local-one-shot-hook (hook function &optional append)
  "Add to the local value of HOOK the one-shot function FUNCTION.
You don't need this any more.  It's equivalent to specifying the LOCAL
argument to `add-one-shot-hook'."
  (add-one-shot-hook hook function append t))


(defun add-hook-list (function  hook-list &optional append &optional local)
  "FUNCTION is not added if already present.
FUNCTION is added (if necessary) at the beginning of the hook list
unless the optional argument APPEND is non-nil, in which case
FUNCTION is added at the end.

The optional fourth argument, LOCAL, if non-nil, says to modify
the hook's buffer-local value rather than its default value.
This makes the hook buffer-local if needed.
To make a hook variable buffer-local, always use
`make-local-hook', not `make-local-variable'.

HOOK-LIST should be a list of symbols, and FUNCTION may be any valid
function.  If HOOK is void, it is first set to nil.  If HOOK's value
is a single function, it is changed to a list of functions.

You can remove this hook yourself using `remove-hook-list'.

See also `add-hook`, `remove-hook` and `add-one-shot-hook'."
  (mapc (lambda (hook)
	  (add-hook hook function append local))
	hook-list))

(defun remove-hook-list (function  hook-list &optional local)
  "Remove from the value of all members of HOOK-LIST the function FUNCTION.
HOOK-LIST should be a list of symbols, and FUNCTION may be any valid
function.  If FUNCTION isn't the value of the member of HOOK-LIST, or,
if FUNCTION doesn't appear in the list of hooks to run in HOOK, then
nothing is done.  See `add-hook-list` and `add-hook'.

The optional third argument, LOCAL, if non-nil, says to modify
the hook's buffer-local value rather than its default value.
This makes the hook buffer-local if needed.
To make a hook variable buffer-local, always use
`make-local-hook', not `make-local-variable'."
  (mapc (lambda (hook)
	  (remove-hook hook function local))
	hook-list))


(defun add-to-list (list-var element &optional append)
  "Add to the value of LIST-VAR the element ELEMENT if it isn't there yet.
The test for presence of ELEMENT is done with `equal'.
If ELEMENT is added, it is added at the beginning of the list,
unless the optional argument APPEND is non-nil, in which case
ELEMENT is added at the end.

If you want to use `add-to-list' on a variable that is not defined
until a certain package is loaded, you should put the call to `add-to-list'
into a hook function that will be run only after loading the package.
`eval-after-load' provides one way to do this.  In some cases
other hooks, such as major mode hooks, can do the job."
  (if (member element (symbol-value list-var))
      (symbol-value list-var)
    (set list-var
	 (if append
	     (append (symbol-value list-var) (list element))
	   (cons element (symbol-value list-var))))))

;; END SYNCHED WITH FSF 21.2

;; XEmacs additions

(defun add-to-list* (list-var element &optional append)
    "Add to the value of LIST-VAR the element ELEMENT if it isn't there yet.
The test for presence of ELEMENT is done with `equal'.
If ELEMENT is added, it is added at the beginning of the list,
unless the optional argument APPEND is non-nil, in which case
ELEMENT is added at the end.

If LIST-VAR is not defined as a variable yet, it will set it to a list
of just the element.

If you want to use `add-to-list*' on a variable that is not defined
until a certain package is loaded, you should put the call to `add-to-list*'
into a hook function that will be run only after loading the package.
`eval-after-load' provides one way to do this.  In some cases
other hooks, such as major mode hooks, can do the job."
    (if (boundp list-var)
	(add-to-list list-var element append)
      (set list-var (list element))))

;; called by Fkill_buffer()
(defvar kill-buffer-hook nil
  "Function or functions to be called when a buffer is killed.
The value of this variable may be buffer-local.
The buffer about to be killed is current when this hook is run.")

;; in C in FSFmacs
(defvar kill-emacs-hook nil
  "Function or functions to be called when `kill-emacs' is called,
just before emacs is actually killed.")

;; not obsolete.
;; #### These are a bad idea, because the CL RPLACA and RPLACD
;; return the cons cell, not the new CAR/CDR.         -hniksic
;; The proper definition would be:
;; (defun rplaca (conscell newcar)
;;   (setcar conscell newcar)
;;   conscell)
;; ...and analogously for RPLACD.
(define-function 'rplaca 'setcar)
(define-function 'rplacd 'setcdr)

(defun copy-symbol (symbol &optional copy-properties)
  "Return a new uninterned symbol with the same name as SYMBOL.
If COPY-PROPERTIES is non-nil, the new symbol will have a copy of
SYMBOL's value, function, and property lists."
  (let ((new (make-symbol (symbol-name symbol))))
    (when copy-properties
      ;; This will not copy SYMBOL's chain of forwarding objects, but
      ;; I think that's OK.  Callers should not expect such magic to
      ;; keep working in the copy in the first place.
      (and (boundp symbol)
	   (set new (symbol-value symbol)))
      (and (fboundp symbol)
	   (fset new (symbol-function symbol)))
      (setplist new (copy-list (symbol-plist symbol))))
    new))

(defmacro letrec (bindings &rest body)
  "Bind all variables to nil before evaluating their initializers in order."
  (let (vars forms)
    (dolist (binding bindings)
      (push (if (consp binding) (car binding) binding) vars)
      (when (cdr-safe binding)
        (push (list 'setq (car binding) (cadr binding)) forms)))
    (cons 'let (cons (nreverse vars) (append (nreverse forms) body)))))
(put 'letrec 'lisp-indent-function 1)

(defvar load-suffixes '(".elc" ".el")
  "Suffixes of loadable Lisp files, in order of preference.")

(defun sxcl--suffixed-library (file nosuffix)
  "Find a suffixed library or an explicitly named file for MUST-SUFFIX."
  (if (or (file-name-directory file)
          (string-match "\\.elc?\\'" file))
      file
    (and (not nosuffix)
         (locate-file file load-path (if load-ignore-elc-files '(".el") load-suffixes)))))

(defun assoc-string (key list &optional ignore-case)
  "Find KEY in LIST of strings, symbols, or entries keyed by them."
  (when (symbolp key) (setq key (symbol-name key)))
  (when ignore-case (setq key (downcase key)))
  (catch 'match
    (dolist (entry list)
      (let ((name (if (consp entry) (car entry) entry)))
        (when (symbolp name) (setq name (symbol-name name)))
        (when (and (stringp name)
                   (string= key (if ignore-case (downcase name) name)))
          (throw 'match entry))))))

(defun buffer-chars-modified-tick (&optional buffer)
  "Return BUFFER's text modification counter.
SXCL stores display properties on extents outside the text."
  (buffer-modified-tick buffer))

(defun number-sequence (from &optional to inc)
  "Return numbers from FROM through TO, stepping by INC (default one)."
  (cond ((or (null to) (= from to)) (list from))
        ((and inc (= inc 0)) (error "Zero increment in number-sequence"))
        (t
         (let ((step (or inc 1)) (i 0) (n from) result)
           (while (if (> step 0) (<= n to) (>= n to))
             (push n result)
             (setq i (1+ i) n (+ from (* i step))))
           (nreverse result)))))

(defun string-search (needle haystack &optional start)
  "Find the first literal NEEDLE in HAYSTACK at or after START."
  (save-match-data
    (let ((case-fold-search nil))
      (string-match (regexp-quote needle) haystack (or start 0)))))

(defun def-edebug-elem-spec (name spec)
  "Store a named element for use in Edebug specifications."
  (when (or (string-match "\\`[&:]" (symbol-name name)) (not (consp spec)))
    (error "Invalid Edebug element %S: %S" name spec))
  (put name 'edebug-elem-spec spec))

(defun buffer-local-value (variable buffer)
  "Return VARIABLE's value in BUFFER, signaling if it is void."
  (with-current-buffer buffer (symbol-value variable)))

(defun memql (item list)
  "Return the tail of LIST beginning with the first element eql to ITEM."
  (if (numberp item)
      (while (and list (not (eql item (car list))))
        (setq list (cdr list)))
    (setq list (memq item list)))
  list)

(defun set-symbol-value-in-buffer (sym val buffer)
  "Set the value of SYM to VAL in BUFFER.  Useful with buffer-local variables.
If SYM has a buffer-local value in BUFFER, or will have one if set, this
function allows you to set the local value.

NOTE: At some point, this will be moved into C and will be very fast."
  (with-current-buffer buffer
    (set sym val)))


;; BEGIN SYNCHED WITH FSF 21.2

;; #### #### #### AAaargh!  Must be in C, because it is used insanely
;; early in the bootstrap process.
;(defun split-path (path)
;  "Explode a search path into a list of strings.
;The path components are separated with the characters specified
;with `path-separator'."
;  (while (or (not stringp path-separator)
;	     (/= (length path-separator) 1))
;    (setq path-separator (signal 'error (list "\
;`path-separator' should be set to a single-character string"
;					      path-separator))))
;  (split-string-by-char path (aref separator 0)))

(defmacro with-current-buffer (buffer &rest body)
  "Temporarily make BUFFER the current buffer and execute the forms in BODY.
The value returned is the value of the last form in BODY.
See also `with-temp-buffer'."
  `(save-current-buffer
    (set-buffer ,buffer)
    ,@body))

(defmacro with-temp-file (filename &rest forms)
  "Create a new buffer, evaluate FORMS there, and write the buffer to FILENAME.
The value of the last form in FORMS is returned, like `progn'.
See also `with-temp-buffer'."
  (let ((temp-file (make-symbol "temp-file"))
	(temp-buffer (make-symbol "temp-buffer")))
    `(let ((,temp-file ,filename)
	   (,temp-buffer
	    (get-buffer-create (generate-new-buffer-name " *temp file*"))))
       (unwind-protect
	   (prog1
	       (with-current-buffer ,temp-buffer
		 ,@forms)
	     (with-current-buffer ,temp-buffer
	       (widen)
	       (write-region (point-min) (point-max) ,temp-file nil 0)))
	 (and (buffer-name ,temp-buffer)
	      (kill-buffer ,temp-buffer))))))

;; FSF compatibility
(defmacro with-temp-message (message &rest body)
  "Display MESSAGE temporarily while BODY is evaluated.
The original message is restored to the echo area after BODY has finished.
The value returned is the value of the last form in BODY.
If MESSAGE is nil, the echo area and message log buffer are unchanged.
Use a MESSAGE of \"\" to temporarily clear the echo area.

Note that this function exists for FSF compatibility purposes.  A better way
under XEmacs is to give the message a particular label (see `display-message');
then, the old message is automatically restored when you clear your message
with `clear-message'."
;; FSF additional doc string from 21.2:
;; MESSAGE is written to the message log buffer if `message-log-max' is non-nil.
  (let ((current-message (make-symbol "current-message"))
	(temp-message (make-symbol "with-temp-message")))
    `(let ((,temp-message ,message)
	   (,current-message))
       (unwind-protect
	   (progn
	     (when ,temp-message
	       (setq ,current-message (current-message))
	       (message "%s" ,temp-message))
	     ,@body)
	 (and ,temp-message ,current-message
	      (message "%s" ,current-message))))))

(defmacro with-temp-buffer (&rest forms)
  "Create a temporary buffer, and evaluate FORMS there like `progn'.
See also `with-temp-file' and `with-output-to-string'."
  (let ((temp-buffer (make-symbol "temp-buffer")))
    `(let ((,temp-buffer
	    (get-buffer-create (generate-new-buffer-name " *temp*"))))
       (unwind-protect
	   (with-current-buffer ,temp-buffer
	     ,@forms)
	 (and (buffer-name ,temp-buffer)
	      (kill-buffer ,temp-buffer))))))

(defmacro with-output-to-string (&rest body)
  "Execute BODY, return the text it sent to `standard-output', as a string."
  `(let ((standard-output
	  (get-buffer-create (generate-new-buffer-name " *string-output*"))))
     (let ((standard-output standard-output))
       ,@body)
     (with-current-buffer standard-output
       (prog1
	   (buffer-string)
	 (kill-buffer nil)))))

(defmacro with-local-quit (&rest body)
  "Execute BODY with `inhibit-quit' temporarily bound to nil."
  `(condition-case nil
       (let ((inhibit-quit nil))
	 ,@body)
     (quit (setq quit-flag t))))

;; FSF 21.3.

; (defmacro combine-after-change-calls (&rest body)
;   "Execute BODY, but don't call the after-change functions till the end.
; If BODY makes changes in the buffer, they are recorded
; and the functions on `after-change-functions' are called several times
; when BODY is finished.
; The return value is the value of the last form in BODY.

; If `before-change-functions' is non-nil, then calls to the after-change
; functions can't be deferred, so in that case this macro has no effect.

; Do not alter `after-change-functions' or `before-change-functions'
; in BODY."
;   (declare (indent 0) (debug t))
;   `(unwind-protect
;        (let ((combine-after-change-calls t))
;	 . ,body)
;      (combine-after-change-execute)))


(defvar delay-mode-hooks nil
  "If non-nil, `run-mode-hooks' should delay running the hooks.")
(defvar delayed-mode-hooks nil
  "List of delayed mode hooks waiting to be run.")
(make-variable-buffer-local 'delayed-mode-hooks)
(defvar delayed-after-hook-functions nil
  "Functions to run after all the hooks of a derived mode.")
(make-variable-buffer-local 'delayed-after-hook-functions)
(put 'delay-mode-hooks 'permanent-local t)

(defun run-mode-hooks (&rest hooks)
  "Run mode hooks `delayed-mode-hooks' and HOOKS, or delay HOOKS.
Execution is delayed if `delay-mode-hooks' is non-nil.
Major mode functions should use this."
  (if delay-mode-hooks
      ;; Delaying case.
      (dolist (hook hooks)
	(push hook delayed-mode-hooks))
    ;; Normal case, just run the hook as before plus any delayed hooks.
    (setq hooks (nconc (nreverse delayed-mode-hooks) hooks))
    (setq delayed-mode-hooks nil)
    (let ((after (nreverse delayed-after-hook-functions)))
      (setq delayed-after-hook-functions nil)
      (apply 'run-hooks hooks)
      (mapc 'funcall after))))

(defmacro delay-mode-hooks (&rest body)
  "Execute BODY, but delay any `run-mode-hooks'.
Only affects hooks run in the current buffer."
  `(progn
     (make-local-variable 'delay-mode-hooks)
     (let ((delay-mode-hooks t))
       ,@body)))

(defmacro with-syntax-table (table &rest body)
  "Evaluate BODY with syntax table of current buffer set to a copy of TABLE.
The syntax table of the current buffer is saved, BODY is evaluated, and the
saved table is restored, even in case of an abnormal exit.
Value is what BODY returns."
  (let ((old-table (make-symbol "table"))
	(old-buffer (make-symbol "buffer")))
    `(let ((,old-table (syntax-table))
	   (,old-buffer (current-buffer)))
       (unwind-protect
	   (progn
	     (set-syntax-table (copy-syntax-table ,table))
	     ,@body)
	 (save-current-buffer
	   (set-buffer ,old-buffer)
	   (set-syntax-table ,old-table))))))

(put 'with-syntax-table 'lisp-indent-function 1)
(put 'with-syntax-table 'edebug-form-spec '(form body))


;; Moved from mule-coding.el.
(defmacro with-string-as-buffer-contents (str &rest body)
  "With the contents of the current buffer being STR, run BODY.
Returns the new contents of the buffer, as modified by BODY.
The original current buffer is restored afterwards."
  `(with-temp-buffer
     (insert ,str)
     ,@body
     (buffer-string)))


(defmacro save-match-data (&rest body)
  "Execute BODY forms, restoring the global value of the match data."
  (let ((original (make-symbol "match-data")))
    (list 'let (list (list original '(match-data)))
	  (list 'unwind-protect
		(cons 'progn body)
		(list 'store-match-data original)))))


(defun match-string (num &optional string)
  "Return string of text matched by last search.
NUM specifies which parenthesized expression in the last regexp.
 Value is nil if NUMth pair didn't match, or there were less than NUM pairs.
Zero means the entire text matched by the whole regexp or whole string.
STRING should be given if the last search was by `string-match' on STRING."
  (if (match-beginning num)
      (if string
	  (substring string (match-beginning num) (match-end num))
	(buffer-substring (match-beginning num) (match-end num)))))

(defun match-string-no-properties (num &optional string)
  "Return string of text matched by last search, without text properties.
NUM specifies which parenthesized expression in the last regexp.
 Value is nil if NUMth pair didn't match, or there were less than NUM pairs.
Zero means the entire text matched by the whole regexp or whole string.
STRING should be given if the last search was by `string-match' on STRING."
  (if (match-beginning num)
      (if string
	  (let ((result
		 (substring string (match-beginning num) (match-end num))))
	    (set-text-properties 0 (length result) nil result)
	    result)
	(buffer-substring-no-properties (match-beginning num)
					(match-end num)))))

(defconst split-string-default-separators "[ \f\t\n\r\v]+"
  "The default value of separators for `split-string'.

A regexp matching strings of whitespace.  May be locale-dependent
\(as yet unimplemented).  Should not match non-breaking spaces.

Warning: binding this to a different value and using it as default is
likely to have undesired semantics.")

;; specification for `split-string' agreed with rms 2003-04-23
;; xemacs design <87vfx5vor0.fsf@tleepslib.sk.tsukuba.ac.jp>

;; The specification says that if both SEPARATORS and OMIT-NULLS are
;; defaulted, OMIT-NULLS should be treated as t.  Simplifying the logical
;; expression leads to the equivalent implementation that if SEPARATORS
;; is defaulted, OMIT-NULLS is treated as t.

(defun split-string (string &optional separators omit-nulls)
  "Splits STRING into substrings bounded by matches for SEPARATORS.

The beginning and end of STRING, and each match for SEPARATORS, are
splitting points.  The substrings matching SEPARATORS are removed, and
the substrings between the splitting points are collected as a list,
which is returned.

If SEPARATORS is non-`nil', it should be a regular expression matching text
which separates, but is not part of, the substrings.  If `nil' it defaults to
`split-string-default-separators', normally \"[ \\f\\t\\n\\r\\v]+\", and
OMIT-NULLS is forced to `t'.

If OMIT-NULLS is `t', zero-length substrings are omitted from the list \(so
that for the default value of SEPARATORS leading and trailing whitespace
are effectively trimmed).  If `nil', all zero-length substrings are retained,
which correctly parses CSV format, for example.

Note that the effect of `(split-string STRING)' is the same as
`(split-string STRING split-string-default-separators t)').  In the rare
case that you wish to retain zero-length substrings when splitting on
whitespace, use `(split-string STRING split-string-default-separators nil)'.

Modifies the match data when successful; use `save-match-data' if necessary."

  (let ((keep-nulls (not (if separators omit-nulls t)))
	(rexp (or separators split-string-default-separators))
	(start 0)
	notfirst
	(list nil))
    (while (and (string-match rexp string
			      (if (and notfirst
				       (= start (match-beginning 0))
				       (< start (length string)))
				  (1+ start) start))
		(< start (length string)))
      (setq notfirst t)
      (if (or keep-nulls (< start (match-beginning 0)))
	  (setq list
		(cons (substring string start (match-beginning 0))
		      list)))
      (setq start (match-end 0)))
    (if (or keep-nulls (< start (length string)))
	(setq list
	      (cons (substring string start)
		    list)))
    (nreverse list)))

(defun subst-char-in-string (fromchar tochar string &optional inplace)
  "Replace FROMCHAR with TOCHAR in STRING each time it occurs.
Unless optional argument INPLACE is non-nil, return a new string."
  (let ((i (length string))
	(newstr (if inplace string (copy-sequence string))))
    (while (> i 0)
      (setq i (1- i))
      (if (eq (aref newstr i) fromchar)
	  (aset newstr i tochar)))
    newstr))


;; XEmacs addition:
(defun replace-in-string (str regexp newtext &optional literal)
  "Replace all matches in STR for REGEXP with NEWTEXT string,
 and returns the new string.
Optional LITERAL non-nil means do a literal replacement.
Otherwise treat `\\' in NEWTEXT as special:
  `\\&' in NEWTEXT means substitute original matched text.
  `\\N' means substitute what matched the Nth `\\(...\\)'.
       If Nth parens didn't match, substitute nothing.
  `\\\\' means insert one `\\'.
  `\\u' means upcase the next character.
  `\\l' means downcase the next character.
  `\\U' means begin upcasing all following characters.
  `\\L' means begin downcasing all following characters.
  `\\E' means terminate the effect of any `\\U' or `\\L'."
  (check-argument-type 'stringp str)
  (check-argument-type 'stringp newtext)
  (if (> (length str) 50)
      (let ((cfs case-fold-search))
	(with-temp-buffer
	  (setq case-fold-search cfs)
	  (insert str)
	  (goto-char 1)
	  (while (re-search-forward regexp nil t)
	    (replace-match newtext t literal))
	  (buffer-string)))
    (let ((start 0) newstr)
      (while (string-match regexp str start)
	(setq newstr (replace-match newtext t literal str)
	      start (+ (match-end 0) (- (length newstr) (length str)))
	      str newstr))
      str)))

(defun remove-list-of-text-properties (start end properties &optional object)
  "Remove each property in PROPERTIES from START to END in OBJECT.
Return non-nil if any character changed.  OBJECT defaults to this buffer."
  (let (plist)
    (while properties
      (setq plist (cons (car properties) (cons nil plist))
            properties (cdr properties)))
    (remove-text-properties start end plist object)))

(defun string-prefix-p (prefix string &optional ignore-case)
  "Return t when STRING starts with PREFIX, optionally ignoring case."
  (and (<= (length prefix) (length string))
       (let ((head (substring string 0 (length prefix))))
         (if ignore-case (equal (downcase prefix) (downcase head))
           (equal prefix head)))))

(defun string-suffix-p (suffix string &optional ignore-case)
  "Return t when STRING ends with SUFFIX, optionally ignoring case."
  (and (<= (length suffix) (length string))
       (let ((tail (substring string (- (length string) (length suffix)))))
         (if ignore-case (equal (downcase suffix) (downcase tail))
           (equal suffix tail)))))

(defun string-trim-left (string &optional regexp)
  "Remove one leading match of REGEXP from STRING, defaulting to whitespace."
  (save-match-data
    (if (string-match (concat "\\`\\(?:" (or regexp "[ \t\n\r]+") "\\)") string)
        (substring string (match-end 0))
      string)))

(defun string-trim-right (string &optional regexp)
  "Remove one trailing match of REGEXP from STRING, defaulting to whitespace."
  (save-match-data
    (if (string-match (concat "\\(?:" (or regexp "[ \t\n\r]+") "\\)\\'") string)
        (substring string 0 (match-beginning 0))
      string)))

(defun string-trim (string &optional left right)
  "Trim STRING using the independent regular expressions LEFT and RIGHT."
  (string-trim-right (string-trim-left string left) right))

(defun string-empty-p (string)
  "Return non-nil for the empty string."
  (equal string ""))

(defun string-match-p (regexp string &optional start)
  "Like `string-match', preserving match data."
  (save-match-data (string-match regexp string start)))

(defun ensure-list (object)
  "Return OBJECT if a list, otherwise a one-element list containing it."
  (if (listp object) object (list object)))

(defun read--resolve-labels (root references &optional unwrap)
  ;; The native reader has finished building the containers. Only replace
  ;; references into already-open definitions. No global symbol is special.
  (let ((todo (list root)) (seen (make-hash-table :test 'eq)) node edge)
    (while todo
      (setq node (pop todo))
      (when unwrap (setq node (funcall unwrap node)))
      (unless (gethash node seen)
        (cond ((consp node)
               (puthash node t seen)
               (if (setq edge (gethash (car node) references))
                   (setcar node (cdr edge)) (push (car node) todo))
               (if (setq edge (gethash (cdr node) references))
                   (setcdr node (cdr edge)) (push (cdr node) todo)))
              ((vectorp node)
               (puthash node t seen)
               (dotimes (index (length node))
                 (if (setq edge (gethash (aref node index) references))
                     (aset node index (cdr edge)) (push (aref node index) todo)))))))
    root))

(defun read--finish-circle (root marker)
  (let ((references (make-hash-table :test 'eq)))
    (puthash marker (cons nil root) references)
    (read--resolve-labels root references)))

(defun function-alias-p (function &optional noerror)
  "Return the successive symbol targets of FUNCTION, or nil."
  (let (chain)
    (while (and (symbolp function) (fboundp function)
                (setq function (symbol-function function))
                (symbolp function))
      (when (memq function chain)
        (signal 'cyclic-function-indirection (list function)))
      (push function chain))
    (nreverse chain)))

(defvar print-circle nil "Enable shared object labels in the Elisp pretty printer.")
(defvar print-gensym nil "Print uninterned symbols with a prefix.")

(defvar debugger-stack-frame-as-list nil
  "Whether the Elisp debugger prints a frame as a list.")


(defun always (&rest arguments)
  "Return t for any arguments."
  t)

(defun xor (a b)
  "Return the sole non-nil argument, or nil."
  (if a (and (not b) a) b))

(defun value< (a b)
  "Compare two values of the same basic type in standard order."
  (cond ((eq a b) nil)
        ((and (numberp a) (numberp b)) (< a b))
        ((and (listp a) (listp b))
         (while (and (consp a) (consp b) (equal (car a) (car b)))
           (setq a (cdr a) b (cdr b)))
         (cond ((eq a b) nil) ((null a) t) ((null b) nil)
               ((and (consp a) (consp b)) (value< (car a) (car b)))))
        ((and (or (symbolp a) (stringp a)) (or (symbolp b) (stringp b)))
         (string-lessp a b))
        ((and (or (vectorp a) (bit-vector-p a) (recordp a))
              (eq (type-of a) (type-of b)))
         (let ((i 0) (limit (min (length a) (length b))))
           (while (and (< i limit) (equal (aref a i) (aref b i))) (setq i (1+ i)))
           (if (= i limit) (< (length a) (length b))
             (value< (aref a i) (aref b i)))))
        ((and (bufferp a) (bufferp b)) (string-lessp (buffer-name a) (buffer-name b)))
        ((and (processp a) (processp b)) (string-lessp (process-name a) (process-name b)))
        ((and (markerp a) (markerp b))
         (if (eq (marker-buffer a) (marker-buffer b))
             (value< (marker-position a) (marker-position b))
           (value< (marker-buffer a) (marker-buffer b))))))

(defun sort--reverse-lessp (predicate left right)
  (funcall predicate right left))

(defun sort--sequence (seq options)
  ;; Called by the primitive for vector and keyword calls. Reverse the
  ;; comparator so equal elements retain their original relative order.
  (unless (or (listp seq) (vectorp seq))
    (signal 'wrong-type-argument (list 'sequencep seq)))
  (when (and options (null (cdr options)) (not (keywordp (car options))))
    (setq options (list :in-place t :lessp (car options))))
  (let ((tail options))
    (while tail
      (unless (and (cdr tail) (memq (car tail) '(:key :lessp :reverse :in-place)))
        (error "Invalid sort options %S" tail))
      (setq tail (cddr tail))))
  (let ((predicate (or (plist-get options :lessp) #'value<)))
    (stable-sort (if (plist-get options :in-place) seq (copy-sequence seq))
                 (if (plist-get options :reverse)
                     (apply-partially #'sort--reverse-lessp predicate)
                   predicate)
                 :key (plist-get options :key))))

(defun proper-list-p (object)
  "Return the length of a proper list, nil for dotted or circular lists."
  (let ((slow object) (size 0))
    (while (consp object)
      (setq object (cdr object) size (1+ size))
      (when (zerop (logand size 1))
        (setq slow (cdr slow))
        (when (eq object slow) (setq object 'cycle))))
    (and (null object) size)))

(defun apply-partially (function &rest args)
  "Return a closure applying FUNCTION to ARGS followed by later arguments."
  (sxcl--make-closure
   (function (lambda (env _slot &rest tail)
               (apply (aref env 0) (append (aref env 1) tail))))
   (vector function args) '(0)))

(defun replace-regexp-in-string (regexp rep string &optional
					fixedcase literal subexp start)
  "Replace all matches for REGEXP with REP in STRING.

Return a new string containing the replacements.

Optional arguments FIXEDCASE, LITERAL and SUBEXP are like the
arguments with the same names of function `replace-match'.  If START
is non-nil, start replacements at that index in STRING.

REP is either a string used as the NEWTEXT arg of `replace-match' or a
function.  If it is a function it is applied to each match to generate
the replacement passed to `replace-match'; the match-data at this
point are such that match 0 is the function's argument.

To replace only the first match (if any), make REGEXP match up to \\'
and replace a sub-expression, e.g.
  (replace-regexp-in-string \"\\(foo\\).*\\'\" \"bar\" \" foo foo\" nil nil 1)
    => \" bar foo\"
"

  ;; To avoid excessive consing from multiple matches in long strings,
  ;; don't just call `replace-match' continually.  Walk down the
  ;; string looking for matches of REGEXP and building up a (reversed)
  ;; list MATCHES.  This comprises segments of STRING which weren't
  ;; matched interspersed with replacements for segments that were.
  ;; [For a `large' number of replacments it's more efficient to
  ;; operate in a temporary buffer; we can't tell from the function's
  ;; args whether to choose the buffer-based implementation, though it
  ;; might be reasonable to do so for long enough STRING.]
  (let ((l (length string))
	(start (or start 0))
	matches str mb me)
    (save-match-data
      (while (and (< start l) (string-match regexp string start))
	(setq mb (match-beginning 0)
	      me (match-end 0))
	;; If we matched the empty string, make sure we advance by one char
	(when (= me mb) (setq me (min l (1+ mb))))
	;; Generate a replacement for the matched substring.
	;; Operate only on the substring to minimize string consing.
	;; Set up match data for the substring for replacement;
	;; presumably this is likely to be faster than munging the
	;; match data directly in Lisp.
	(string-match regexp (setq str (substring string mb me)))
	(setq matches
	      (cons (replace-match (if (stringp rep)
				       rep
				     (funcall rep (match-string 0 str)))
				   fixedcase literal str subexp)
		    (cons (substring string start mb) ; unmatched prefix
			  matches)))
	(setq start me))
      ;; Reconstruct a string from the pieces.
      (setq matches (cons (substring string start l) matches)) ; leftover
      (apply #'concat (nreverse matches)))))

;; END SYNCHED WITH FSF 21.2


;; BEGIN SYNCHED WITH FSF 21.3

(defun add-to-invisibility-spec (arg)
  "Add elements to `buffer-invisibility-spec'.
See documentation for `buffer-invisibility-spec' for the kind of elements
that can be added."
  (if (eq buffer-invisibility-spec t)
      (setq buffer-invisibility-spec (list t)))
  (setq buffer-invisibility-spec
	(cons arg buffer-invisibility-spec)))

(defun remove-from-invisibility-spec (arg)
  "Remove elements from `buffer-invisibility-spec'."
  (if (consp buffer-invisibility-spec)
    (setq buffer-invisibility-spec (delete arg buffer-invisibility-spec))))

;; END SYNCHED WITH FSF 21.3


;;; Basic string functions

;; XEmacs
(defun string-equal-ignore-case (str1 str2)
  "Return t if two strings have identical contents, ignoring case differences.
Case is not significant.  Text properties and extents are ignored.
Symbols are also allowed; their print names are used instead.

See also `equalp'."
  (if (symbolp str1)
      (setq str1 (symbol-name str1)))
  (if (symbolp str2)
      (setq str2 (symbol-name str2)))
  (string= (downcase str1) (downcase str2)))

(defun insert-face (string face)
  "Insert STRING and highlight with FACE.  Return the extent created."
  (let ((p (point)) ext)
    (insert string)
    (setq ext (make-extent p (point)))
    (set-extent-face ext face)
    ext))

;; not obsolete.
(define-function 'string= 'string-equal)
(define-function 'string< 'string-lessp)
(define-function 'int-to-string 'number-to-string)
(define-function 'string-to-int 'string-to-number)

;; These two names are a bit awkward, as they conflict with the normal
;; foo-to-bar naming scheme, but CLtL2 has them, so they stay.
(define-function 'char-int 'char-to-int)
(define-function 'int-char 'int-to-char)

;; XEmacs addition.
(defun integer-to-bit-vector (integer &optional minlength)
  "Return INTEGER converted to a bit vector.
Optional argument MINLENGTH gives a minimum length for the returned vector.
If MINLENGTH is not given, zero high-order bits will be ignored."
  (check-argument-type #'integerp integer)
  (setq minlength (or minlength 0))
  (check-nonnegative-number minlength)
  (let* ((tmp (format "%&0.*b" minlength integer)))
    (aset tmp 1 ?*)
    (read tmp)))

;; XEmacs addition.
(defun bit-vector-to-integer (bit-vector)
  "Return BIT-VECTOR converted to an integer.
If bignum support is available, BIT-VECTOR's length is unlimited.
Otherwise the limit is the number of value bits in an Lisp integer. "
  (check-argument-type #'bit-vector-p bit-vector)
  (setq bit-vector (prin1-to-string bit-vector))
  (aset bit-vector 1 ?b)
  (read bit-vector))

(defun string-width (string &optional from to)
  "Return the number of display columns in STRING from FROM up to TO.
Indices default to the entire string.  Measure a slice without copying it."
  (let* ((size (length string))
         (i (or from 0))
         (end (or to size))
         (columns 0))
    (unless (and (<= 0 i) (<= i end) (<= end size))
      (signal 'args-out-of-range (list string i end)))
    (if (featurep 'mule)
        (with-fboundp '(charset-width char-charset)
          (while (< i end)
            (setq columns (+ columns (charset-width (char-charset (aref string i))))
                  i (1+ i)))
          columns)
      (- end i))))

(defun char-width (character)
  "Return number of columns a CHARACTER occupies when displayed."
  (if (featurep 'mule)
      (with-fboundp '(charset-width char-charset)
	(charset-width (char-charset character)))
    1))

;; The following several functions are useful in GNU Emacs 20 because
;; of the multibyte "characters" the internal representation of which
;; leaks into Lisp.  In XEmacs/Mule they are trivial and unnecessary.
;; We provide them for compatibility reasons solely.

(defun unibyte-char-to-multibyte (byte)
  "Return the GNU Elisp character code corresponding to BYTE.
Non-ASCII bytes map to the raw-byte interval at the top of the GNU
character range.  Preserve ASCII characters from strings so that eq
and assq can match the corresponding literal characters."
  (if (and (characterp byte) (< byte 128)) byte
    (when (characterp byte) (setq byte (char-int byte)))
    (unless (and (integerp byte) (>= byte 0) (< byte #x400000))
      (signal 'wrong-type-argument (list 'characterp byte)))
    (cond ((< byte 128) byte)
          ((< byte 256) (+ #x3fff00 byte))
          (t (error "Not a unibyte character: %s" byte)))))

(defun string-to-sequence (string type)
  "Convert STRING to a sequence of TYPE which contains characters in STRING.
TYPE should be `list' or `vector'."
  (ecase type
    (list
     (mapcar #'identity string))
    (vector
     (mapvector #'identity string))))

(defun string-to-list (string)
  "Return a list of characters in STRING."
  (mapcar #'identity string))

(defun string-to-vector (string)
  "Return a vector of characters in STRING."
  (mapvector #'identity string))

(defun store-substring (string idx obj)
  "Embed OBJ (string or character) at index IDX of STRING."
  (let* ((str (cond ((stringp obj) obj)
		    ((characterp obj) (char-to-string obj))
		    (t (error
			"Invalid argument (should be string or character): %s"
			obj))))
	 (string-len (length string))
	 (len (length str)))
    (when (< idx string-len)
      (sxcl--replace-string string idx str 0 (min len (- string-len idx))))
    string))

(defun split-string-and-unquote (string &optional separator)
  "Split STRING at SEPARATOR, reading double-quoted parts as Lisp strings."
  (let ((sep (or separator "\\s-+")) (start 0) quote pieces)
    (save-match-data
      (while (setq quote (string-match "\"" string start))
        (dolist (item (split-string (substring string start quote) sep t))
          (push item pieces))
        (let ((quoted (read-from-string string quote)))
          (push (car quoted) pieces)
          (setq start (cdr quoted))))
      (nconc (nreverse pieces) (split-string (substring string start) sep t)))))

(defun combine-and-quote-strings (strings &optional separator)
  "Join STRINGS, double-quoting separators, backslashes and quotes.
This format is for Lisp readers. Use shell-quote-argument for shell input."
  (let ((sep (or separator " ")))
    (save-match-data
      (mapconcat (lambda (text)
                   (if (or (string-match "[\"\\\\]" text)
                           (string-match (regexp-quote sep) text))
                       (let ((print-escape-newlines nil)) (prin1-to-string text))
                     text))
                 strings sep))))

;; From FSF 21.1; ELLIPSES is XEmacs addition.

(defun truncate-string-to-width (str end-column &optional start-column padding
				 ellipses)
  "Truncate string STR to end at column END-COLUMN.
The optional 3rd arg START-COLUMN, if non-nil, specifies
the starting column; that means to return the characters occupying
columns START-COLUMN ... END-COLUMN of STR.

The optional 4th arg PADDING, if non-nil, specifies a padding character
to add at the end of the result if STR doesn't reach column END-COLUMN,
or if END-COLUMN comes in the middle of a character in STR.
PADDING is also added at the beginning of the result
if column START-COLUMN appears in the middle of a character in STR.

If PADDING is nil, no padding is added in these cases, so
the resulting string may be narrower than END-COLUMN.

BUG: Currently assumes that the padding character is of width one.  You
will get weird results if not.

If ELLIPSES is non-nil, add ellipses (specified by ELLIPSES if a string,
else `...') if STR extends past END-COLUMN.  The ellipses will be added in
such a way that the total string occupies no more than END-COLUMN columns
-- i.e. if the string goes past END-COLUMN, it will be truncated somewhere
short of END-COLUMN so that, with the ellipses added (and padding, if the
proper place to truncate the string would be in the middle of a character),
the string occupies exactly END-COLUMN columns."
  (or start-column
      (setq start-column 0))
  (let ((len (length str))
	(idx 0)
	(column 0)
	(head-padding "") (tail-padding "")
	ch last-column last-idx from-idx)

    ;; find the index of START-COLUMN; bail out if end of string reached.
    (condition-case nil
	(while (< column start-column)
	  (setq ch (aref str idx)
		column (+ column (char-width ch))
		idx (1+ idx)))
      (args-out-of-range (setq idx len)))
    (if (< column start-column)
	;; if string ends before START-COLUMN, return either a blank string
	;; or a string entirely padded.
	(if padding (make-string (- end-column start-column) padding) "")
      (if (and padding (> column start-column))
	  (setq head-padding (make-string (- column start-column) padding)))
      (setq from-idx idx)
      ;; If END-COLUMN is before START-COLUMN, then bail out.
      (if (< end-column column)
	  (setq idx from-idx ellipses "")

	;; handle ELLIPSES
	(cond ((null ellipses) (setq ellipses ""))
	      ((if (<= (string-width str) end-column)
		   ;; string fits, no ellipses
		   (setq ellipses "")))
	      (t
	       ;; else, insert default value and ...
	       (or (stringp ellipses) (setq ellipses "..."))
	       ;; ... take away the width of the ellipses from the
	       ;; destination.  do all computations with new, shorter
	       ;; width.  the padding computed will get us exactly up to
	       ;; the shorted width, which is right -- it just gets added
	       ;; to the right of the ellipses.
	       (setq end-column (- end-column (string-width ellipses)))))

	;; find the index of END-COLUMN; bail out if end of string reached.
	(condition-case nil
	    (while (< column end-column)
	      (setq last-column column
		    last-idx idx
		    ch (aref str idx)
		    column (+ column (char-width ch))
		    idx (1+ idx)))
	  (args-out-of-range (setq idx len)))
	;; if we went too far (stopped in middle of character), back up.
	(if (> column end-column)
	    (setq column last-column idx last-idx))
	;; compute remaining padding
	(if (and padding (< column end-column))
	    (setq tail-padding (make-string (- end-column column) padding))))
      ;; get substring ...
      (setq str (substring str from-idx idx))
      ;; and construct result
      (if padding
	  (concat head-padding str tail-padding ellipses)
	(concat str ellipses)))))


;; alist/plist functions
(defun plist-to-alist (plist)
  "Convert property list PLIST into the equivalent association-list form.
The alist is returned.  This converts from

\(a 1 b 2 c 3)

into

\((a . 1) (b . 2) (c . 3))

The original plist is not modified.  See also `destructive-plist-to-alist'."
  (let (alist)
    (while plist
      (setq alist (cons (cons (car plist) (cadr plist)) alist))
      (setq plist (cddr plist)))
    (nreverse alist)))

(defun map-plist (_mp_fun _mp_plist)
  "Map _MP_FUN (a function of two args) over each key/value pair in _MP_PLIST.
Return a list of the results."
  (let (_mp_result)
    (while _mp_plist
      (push (funcall _mp_fun (car _mp_plist) (cadr _mp_plist)) _mp_result)
      (setq _mp_plist (cddr _mp_plist)))
    (nreverse _mp_result)))

(defun destructive-plist-to-alist (plist)
  "Convert property list PLIST into the equivalent association-list form.
The alist is returned.  This converts from

\(a 1 b 2 c 3)

into

\((a . 1) (b . 2) (c . 3))

The original plist is destroyed in the process of constructing the alist.
See also `plist-to-alist'."
  (let ((head plist)
	next)
    (while plist
      ;; remember the next plist pair.
      (setq next (cddr plist))
      ;; make the cons holding the property value into the alist element.
      (setcdr (cdr plist) (cadr plist))
      (setcar (cdr plist) (car plist))
      ;; reattach into alist form.
      (setcar plist (cdr plist))
      (setcdr plist next)
      (setq plist next))
    head))

(defun alist-to-plist (alist)
  "Convert association list ALIST into the equivalent property-list form.
The plist is returned.  This converts from

\((a . 1) (b . 2) (c . 3))

into

\(a 1 b 2 c 3)

The original alist is not modified.  See also `destructive-alist-to-plist'."
  (let (plist)
    (while alist
      (let ((el (car alist)))
	(setq plist (cons (cdr el) (cons (car el) plist))))
      (setq alist (cdr alist)))
    (nreverse plist)))

;; getf, remf in cl*.el.

(defmacro putf (plist property value)
  "Add property PROPERTY to plist PLIST with value VALUE.
Analogous to (setq PLIST (plist-put PLIST PROPERTY VALUE))."
  `(setq ,plist (plist-put ,plist ,property ,value)))

(defmacro laxputf (lax-plist property value)
  "Add property PROPERTY to lax plist LAX-PLIST with value VALUE.
Analogous to (setq LAX-PLIST (lax-plist-put LAX-PLIST PROPERTY VALUE))."
  `(setq ,lax-plist (lax-plist-put ,lax-plist ,property ,value)))

(defmacro laxremf (lax-plist property)
  "Remove property PROPERTY from lax plist LAX-PLIST.
Analogous to (setq LAX-PLIST (lax-plist-remprop LAX-PLIST PROPERTY))."
  `(setq ,lax-plist (lax-plist-remprop ,lax-plist ,property)))

;;; Error functions

(defun error (datum &rest args)
  "Signal a non-continuable error.
DATUM should normally be an error symbol, i.e. a symbol defined using
`define-error'.  ARGS will be made into a list, and DATUM and ARGS passed
as the two arguments to `signal', the most basic error handling function.

This error is not continuable: you cannot continue execution after the
error using the debugger `r' command.  See also `cerror'.

The correct semantics of ARGS varies from error to error, but for most
errors that need to be generated in Lisp code, the first argument
should be a string describing the *context* of the error (i.e. the
exact operation being performed and what went wrong), and the remaining
arguments or \"frobs\" (most often, there is one) specify the
offending object(s) and/or provide additional details such as the exact
error when a file error occurred, e.g.:

-- the buffer in which an editing error occurred.
-- an invalid value that was encountered. (In such cases, the string
   should describe the purpose or \"semantics\" of the value [e.g. if the
   value is an argument to a function, the name of the argument; if the value
   is the value corresponding to a keyword, the name of the keyword; if the
   value is supposed to be a list length, say this and say what the purpose
   of the list is; etc.] as well as specifying why the value is invalid, if
   that's not self-evident.)
-- the file in which an error occurred. (In such cases, there should be a
   second frob, probably a string, specifying the exact error that occurred.
   This does not occur in the string that precedes the first frob, because
   that frob describes the exact operation that was happening.

For historical compatibility, DATUM can also be a string.  In this case,
DATUM and ARGS are passed together as the arguments to `format', and then
an error is signalled using the error symbol `error' and formatted string.
Although this usage of `error' is very common, it is deprecated because it
totally defeats the purpose of having structured errors.  There is now
a rich set of defined errors you can use:

quit

error
  invalid-argument
    syntax-error
      invalid-read-syntax
      invalid-regexp
      scan-error
      structure-formation-error
	list-formation-error
	  malformed-list
	    malformed-property-list
	  circular-list
	    circular-property-list
    invalid-function
    no-catch
    undefined-keystroke-sequence
    invalid-constant
    wrong-type-argument
    args-out-of-range
    wrong-number-of-arguments

  invalid-state
    void-function
    cyclic-function-indirection
    void-variable
    cyclic-variable-indirection
    invalid-byte-code
    stack-overflow
    out-of-memory
    invalid-key-binding
    internal-error

  invalid-operation
    invalid-change
      setting-constant
      protected-field
    editing-error
      beginning-of-buffer
      end-of-buffer
      buffer-read-only
    io-error
      file-error
	file-already-exists
	file-locked
	file-supersession
	end-of-file
      process-error
      network-error
      gui-error
	dialog-box-error
      sound-error
      conversion-error
	text-conversion-error
	image-conversion-error
	base64-conversion-error
	selection-conversion-error
    arith-error
      range-error
      domain-error
      singularity-error
      overflow-error
      underflow-error
    search-failed
    printing-unreadable-object
    unimplemented

Note the semantic differences between some of the more common errors:

-- `invalid-argument' is for all cases where a bad value is encountered.
-- `invalid-constant' is for arguments where only a specific set of values
   is allowed.
-- `syntax-error' is when complex structures (parsed strings, lists,
   and the like) are badly formed.  If the problem is just a single bad
   value inside the structure, you should probably be using something else,
   e.g. `invalid-constant', `wrong-type-argument', or `invalid-argument'.
-- `invalid-state' means that some settings have been changed in such a way
   that their current state is unallowable.  More and more, code is being
   written more carefully, and catches the error when the settings are being
   changed, rather than afterwards.  This leads us to the next error:
-- `invalid-change' means that an attempt is being made to change some settings
   into an invalid state.  `invalid-change' is a type of `invalid-operation'.
-- `invalid-operation' refers to all cases where code is trying to do something
   that's disallowed, or when an error occurred during an operation. (These
   two concepts are merged because there's no clear distinction between them.)
-- `io-error' refers to errors involving interaction with any external
   components (files, other programs, the operating system, etc).

See also `cerror', `signal', and `signal-error'."
  (while t (apply
	    'cerror datum args)))

(defun cerror (datum &rest args)
  "Like `error' but signals a continuable error."
  (cond ((stringp datum)
	 (signal 'error (list (apply 'format datum args))))
	((defined-error-p datum)
	 (signal datum args))
	(t
	 (error 'invalid-argument "datum not string or error symbol" datum))))

(defmacro check-argument-type (predicate argument)
  "Check that ARGUMENT satisfies PREDICATE.
This is a macro, and ARGUMENT is not evaluated.  If ARGUMENT is an lvalue,
this function signals a continuable `wrong-type-argument' error until the
returned value satisfies PREDICATE, and assigns the returned value
to ARGUMENT.  Otherwise, this function signals a non-continuable
`wrong-type-argument' error if the returned value does not satisfy PREDICATE."
  (if (symbolp argument)
      `(if (not (,(eval predicate) ,argument))
	   (setq ,argument
		 (wrong-type-argument ,predicate ,argument)))
    `(if (not (,(eval predicate) ,argument))
	 (signal-error 'wrong-type-argument (list ,predicate ,argument)))))

(defun args-out-of-range (value min max)
  "Signal an error until the correct in-range value is given by the user.
This function loops, signalling a continuable `args-out-of-range' error
with VALUE, MIN and MAX as the data associated with the error and then
checking the returned value to make sure it's not outside the given
boundaries \(nil for either means no boundary on that side).  At that
point, the gotten value is returned."
  (loop
    for newval = (signal 'args-out-of-range (list value min max))
    do (setq value newval)
    finally return value
    while (not (argument-in-range-p value min max))))

(defun argument-in-range-p (argument min max)
  "Return true if ARGUMENT is within the range of [MIN, MAX].
This includes boundaries.  nil for either value means no limit on that side."
  (and (or (not min) (<= min argument))
       (or (not max) (<= argument max))))

(defmacro check-argument-range (argument min max)
  "Check that ARGUMENT is within the range [MIN, MAX].
This is a macro, and ARGUMENT is not evaluated.  If ARGUMENT is an lvalue,
this function signals a continuable `args-out-of-range' error until the
returned value is within range, and assigns the returned value
to ARGUMENT.  Otherwise, this function signals a non-continuable
`args-out-of-range' error if the returned value is out of range."
  (if (symbolp argument)
      `(if (not (argument-in-range-p ,argument ,min ,max))
	   (setq ,argument
		 (args-out-of-range ,argument ,min ,max)))
    (let ((newsym (gensym)))
      `(let ((,newsym ,argument))
	 (if (not (argument-in-range-p ,newsym ,min ,max))
	     (signal-error 'args-out-of-range (list ,newsym ,min ,max)))))))

(defun signal-error (error-symbol data)
  "Signal a non-continuable error.  Args are ERROR-SYMBOL, and associated DATA.
An error symbol is a symbol defined using `define-error'.
DATA should be a list.  Its elements are printed as part of the error message.
If the signal is handled, DATA is made available to the handler.
See also `signal', and the functions to handle errors: `condition-case'
and `call-with-condition-handler'."
  (while t
    (signal error-symbol data)))

(defun define-symbol-prop (symbol prop value)
  "Declare PROP on SYMBOL with VALUE, recording the defining library."
  (when load-in-progress
    (push (list 'define-symbol-prop symbol prop) current-load-list))
  (put symbol prop value))

(defun internal--format-docstring-line (line &rest args)
  "Format LINE with ARGS and wrap it for a generated documentation string."
  (save-match-data
    (when (string-match "\n" line)
      (error "Expected a single documentation line"))
    (let ((text (apply 'format line args))
          (width (max 1 fill-column)) (start 0) (out ""))
      (while (<= (+ start width) (length text))
        (let ((end (+ start width)))
          (while (and (> end start)
                      (or (= end (length text)) (not (eq (aref text end) ?\ ))))
            (setq end (1- end)))
          (if (= end start)
              (setq out (concat out (substring text start (+ start width)))
                    start (+ start width))
            (setq out (concat out (substring text start end) "\n")
                  start (1+ end)))))
      (concat out (substring text start)))))

(defmacro and-let* (bindings &rest body)
  "Stop on a nil binding, otherwise return BODY or the last binding."
  (if body (cons 'when-let* (cons bindings body))
    (if (null bindings) t
      (let* ((last (car (last bindings)))
             (value (cond ((symbolp last) last)
                          ((cdr last) (cadr last))
                          (t (car last)))))
        (list 'when-let* (butlast bindings) value)))))

(defun take (n list)
  "Return a list of the first N elements of LIST."
  (let (head)
    (while (and (> n 0) list)
      (push (car list) head)
      (setq n (1- n) list (cdr list)))
    (nreverse head)))

(defun ensure-empty-lines (&optional lines)
  "Leave LINES blank lines immediately before point, by default one."
  (interactive "p")
  (unless (bolp) (insert "\n"))
  (let* ((end (point))
         (count (save-excursion
                  (skip-chars-backward "\n")
                  (- end (point) (if (bobp) 0 1))))
         (delta (- (or lines 1) count)))
    (cond ((> delta 0) (insert (make-string delta ?\n)))
          ((< delta 0) (delete-region (+ end delta) end)))))

(defun string-lines (string &optional omit-nulls keep-newlines)
  "Split STRING at newlines, optionally dropping empty lines or retaining delimiters."
  (let ((start 0) (size (length string)) end lines)
    (when (and (zerop size) (not omit-nulls)) (push "" lines))
    (while (< start size)
      (setq end (or (string-search "\n" string start) size))
      (unless (and omit-nulls (= start end))
        (push (substring string start (if (and keep-newlines (< end size)) (1+ end) end))
              lines))
      (setq start (1+ end)))
    (nreverse lines)))

(defmacro if-let* (bindings then &rest else)
  "Evaluate BINDINGS in order, skipping initializers after the first nil.
Run THEN on success or ELSE with the remaining bindings set to nil."
  (let ((ok t) forms)
    (while bindings
      (let* ((spec (car bindings))
             (named (and (consp spec) (cdr spec)))
             (name (cond (named (car spec)) ((symbolp spec) spec)
                         (t (make-symbol "test"))))
             (form (cond (named (cadr spec)) ((symbolp spec) spec) (t (car spec)))))
        (when (and (consp spec) (cddr spec))
          (error "Invalid conditional binding %S" spec))
        (setq forms (cons (list name (list 'and ok form)) forms)
              ok name bindings (cdr bindings))))
    (list 'let* (nreverse forms) (cons 'if (cons ok (cons then else))))))

(defmacro if-let (bindings then &rest else)
  "Like if-let*, also accepting a single (NAME FORM) pair."
  (cons 'if-let* (cons (if (and bindings (symbolp (car bindings)))
                           (list bindings) bindings)
                       (cons then else))))

(defmacro when-let* (bindings &rest body)
  "Run BODY when all BINDINGS yield non-nil values."
  (list 'if-let* bindings (if (cdr body) (cons 'progn body) (car body))))

(defmacro while-let (bindings &rest body)
  "Run BODY repeatedly while every binding in BINDINGS succeeds."
  (list 'while
        (list 'if-let* bindings (cons 'progn (append body (list t))))))

(put 'while-let 'lisp-indent-function 1)

(defmacro when-let (bindings &rest body)
  "Like when-let*, also accepting a single (NAME FORM) pair."
  (list 'if-let bindings (cons 'progn body)))

(defun make-finalizer (function)
  "Return an object that runs FUNCTION once after becoming unreachable."
  (sxcl--register-finalizer (record 'finalizer) function))

(defun define-error (error-sym doc-string &optional inherits-from)
  "Define a new error, denoted by ERROR-SYM.
DOC-STRING is an informative message explaining the error, and will be
printed out when an unhandled error occurs.
INHERITS-FROM is a parent error or a list of parents.  It defaults to `error'.

\[`define-error' internally works by putting on ERROR-SYM an `error-message'
property whose value is DOC-STRING, and an `error-conditions' property
that is a list of ERROR-SYM followed by each of its super-errors, up
to and including `error'.  You will sometimes see code that sets this up
directly rather than calling `define-error', but you should *not* do this
yourself.]"
  (check-argument-type 'symbolp error-sym)
  (check-argument-type 'stringp doc-string)
  (let ((parents (if (consp inherits-from) inherits-from
                   (list (or inherits-from 'error))))
        (conditions (list error-sym)))
    ;; Preserve declaration order.  Parents can share ancestors and
    ;; their error-conditions lists belong to the parent symbols.
    (while parents
      (let* ((parent (car parents))
             (ancestry (if (eq parent error-sym) (list parent)
                         (get parent 'error-conditions))))
        (unless ancestry
          (signal-error 'error (list "Not an error symbol" parent)))
        (setq conditions (append conditions ancestry)
              parents (cdr parents))))
    (put error-sym 'error-message doc-string)
    (put error-sym 'error-conditions (delete-dups (copy-sequence conditions)))))

(defun defined-error-p (sym)
  "Returns non-nil if SYM names a currently-defined error."
  (and (symbolp sym) (not (null (get sym 'error-conditions)))))

(defvar eval-buffer-list nil
  "Buffers currently being evaluated, innermost first.")

(defun handler-bind--dispatch (handlers condition)
  (let ((types (get (car condition) 'error-conditions)))
    (while handlers
      (let ((names (car handlers)))
        (while (and names (not (or (eq (car names) t)
                                   (memq (car names) types))))
          (setq names (cdr names)))
        (when names (funcall (cadr handlers) condition)))
      (setq handlers (cddr handlers)))))

(defun handler-bind-1 (body &rest handlers)
  "Call BODY with alternating condition lists and handler functions.
A handler sees the signaling stack and can return to continue the search."
  (let ((tail handlers))
    (while tail
      (unless (and (consp (cdr tail)) (listp (car tail)))
        (error "Invalid condition handlers %S" tail))
      (setq tail (cddr tail))))
  (call-with-condition-handler
   (apply-partially #'handler-bind--dispatch handlers) body))

(defmacro handler-bind (handlers &rest body)
  "Call each matching handler at the signal site while evaluating BODY.
Each clause is (CONDITIONS HANDLER), where CONDITIONS is a symbol or
list of symbols and HANDLER evaluates to a function of one argument."
  (let (args)
    (dolist (entry handlers)
      (let ((names (car entry)))
        (push (list 'quote (if (listp names) names (list names))) args)
        (push (cadr entry) args)))
    (cons 'handler-bind-1
          (cons (list 'function (cons 'lambda (cons nil body))) (nreverse args)))))

(defun backtrace-in-condition-handler-eliminating-handler (handler-arg-name)
  "Return a backtrace inside of a condition handler, eliminating the handler.
This is for use in the condition handler inside of call-with-condition-handler,
when written like this:

\(call-with-condition-handler
    #'(lambda (__some_weird_arg__)
	do the handling ...)
    #'(lambda ()
	do the stuff that might cause an error))

Pass in the name (a symbol) of the argument used in the lambda function
that specifies the handler, and make sure the argument name is unique, and
this function generates a backtrace and strips off the part above where the
error occurred (i.e. the handler itself)."
  (let* ((bt (with-output-to-string (backtrace nil t)))
	 (bt (save-match-data
	       ;; Try to eliminate the part of the backtrace
	       ;; above where the error occurred.
	       (if (string-match
		    (concat "bind (\\(?:.* \\)?" (symbol-name handler-arg-name)
			    "\\(?:.* \\)?)[ \t\n]*\\(?:(lambda \\|#<compiled-function \\)("
			    (symbol-name handler-arg-name)
			    ").*\n\\(\\(?:.\\|\n\\)*\\)$")
		    bt) (match-string 1 bt) bt))))
    bt))

(put 'with-trapping-errors 'lisp-indent-function 0)
(defmacro with-trapping-errors (&rest keys-body)
  "Trap errors in BODY, outputting a warning and a backtrace.
Usage looks like

\(with-trapping-errors
    [:operation OPERATION]
    [:error-form ERROR-FORM]
    [:no-backtrace NO-BACKTRACE]
    [:class CLASS]
    [:level LEVEL]
    [:resignal RESIGNAL]
    BODY)

Return value without error is whatever BODY returns.  With error, return
result of ERROR-FORM (which will be evaluated only when the error actually
occurs), which defaults to nil.  OPERATION is given in the warning message.
CLASS and LEVEL are the warning class and level (default to class
`general', level `warning').  If NO-BACKTRACE is given, no backtrace is
displayed.  If RESIGNAL is given, the error is resignaled after the warning
is displayed and the ERROR-FORM is executed."
  (let ((operation "unknown")
	(error-form nil)
	(no-backtrace nil)
	(class ''general)
	(level ''warning)
	(resignal nil))
    (let* ((keys '(operation error-form no-backtrace class level resignal))
	   (keys-with-colon
	    (mapcar #'(lambda (sym)
			(intern (concat ":" (symbol-name sym)))) keys)))
      (while (memq (car keys-body) keys-with-colon)
	(let* ((key-with-colon (pop keys-body))
	       (key (intern (substring (symbol-name key-with-colon) 1))))
	  (set key (pop keys-body)))))
    `(condition-case ,(if resignal '__cte_cc_var__ nil)
	 (call-with-condition-handler
	     #'(lambda (__call_trapping_errors_arg__)
		 (let ((errstr (error-message-string
				__call_trapping_errors_arg__)))
		   ,(if no-backtrace
			`(lwarn ,class ,level
			   (if (warning-level-<
				,level
				display-warning-minimum-level)
			       "Error in %s: %s"
			     "Error in %s:\n%s\n")
			   ,operation errstr)
		      `(lwarn ,class ,level
			 "Error in %s: %s\n\nBacktrace follows:\n\n%s"
			 ,operation errstr
			 (backtrace-in-condition-handler-eliminating-handler
			  '__call_trapping_errors_arg__)))))
	     #'(lambda ()
		 (progn ,@keys-body)))
       (error
	,error-form
	,@(if resignal '((signal (car __cte_cc_var__) (cdr __cte_cc_var__)))))
       )))

;;;; Miscellanea.

;; This is now in C.
;(defun buffer-substring-no-properties (start end)
;  "Return the text from START to END, without text properties, as a string."
;  (let ((string (buffer-substring start end)))
;    (set-text-properties 0 (length string) nil string)
;    string))

(defun get-buffer-window-list (&optional buffer minibuf frame)
  "Return windows currently displaying BUFFER, or nil if none.
BUFFER defaults to the current buffer.
See `walk-windows' for the meaning of MINIBUF and FRAME."
  (cond ((null buffer)
	 (setq buffer (current-buffer)))
	((not (bufferp buffer))
	 (setq buffer (get-buffer buffer))))
  (let (windows)
    (walk-windows (lambda (window)
		    (if (eq (window-buffer window) buffer)
			(push window windows)))
		  minibuf frame)
    windows))

(defun ignore (&rest ignore)
  "Do nothing and return nil.
This function accepts any number of arguments, but ignores them."
  (interactive)
  nil)

;; defined in lisp/bindings.el in GNU Emacs.
(defmacro bound-and-true-p (var)
  "Return the value of symbol VAR if it is bound, else nil."
  `(and (boundp (quote ,var)) ,var))

(defvar definition-prefixes (make-hash-table :test 'equal)
  "Map a definition name prefix to the libraries advertising that prefix.")

(defun register-definition-prefixes (file prefixes)
  "Add FILE to the lookup list for each name prefix in PREFIXES."
  (dolist (name prefixes)
    (let ((libraries (gethash name definition-prefixes)))
      (puthash name (cons file libraries) definition-prefixes))))

(defun bidi-string-mark-left-to-right (string)
  "Append a left-to-right mark when STRING contains right-to-left text."
  (if (and (fboundp 'string-strong-rtl-p) (string-strong-rtl-p string))
      (concat string (char-to-string (ucs-char #x200e)))
    string))

(defvar char-table--parents (make-hash-table :test 'eq :weakness 'key))

(defun char-table-parent (table)
  "Return the table inherited by TABLE, or nil."
  (unless (char-table-p table) (signal 'wrong-type-argument (list 'char-table-p table)))
  (gethash table char-table--parents))

(defun set-char-table-parent (table parent)
  "Inherit nil entries of TABLE from PARENT in GNU Elisp character lookups."
  (unless (char-table-p table) (signal 'wrong-type-argument (list 'char-table-p table)))
  (let ((cursor parent))
    (while cursor
      (when (eq table cursor) (error "Circular char-table inheritance"))
      (setq cursor (char-table-parent cursor))))
  (if parent (puthash table parent char-table--parents)
    (remhash table char-table--parents))
  parent)

(defun set-char-table-range (table range value)
  "Set TABLE entries in RANGE to VALUE and return VALUE.
RANGE can be t for all characters, a single character or an inclusive
pair of native character codes. Mule codes can have gaps."
  (cond ((eq range t) (put-char-table t value table))
        ((consp range)
         (let ((lo (car range)) (hi (cdr range)))
           (when (characterp lo) (setq lo (char-int lo)))
           (when (characterp hi) (setq hi (char-int hi)))
           (unless (and (integerp lo) (integerp hi) (<= 0 lo) (<= lo hi)
                        (int-char lo) (int-char hi))
             (signal 'args-out-of-range (list table range)))
           (while (<= lo hi)
             (when (int-char lo) (aset table lo value))
             (setq lo (1+ lo)))))
        (t (aset table range value)))
  value)

(defun executable-find (command &optional remote)
  "Find an executable COMMAND along `exec-path', returning its absolute name.
Remote hosts are unsupported. Do not report a local match for a remote search."
  (unless (and remote (file-remote-p default-directory))
    (locate-file command exec-path nil 'executable)))

(defun function-put (function property value)
  "Record PROPERTY with VALUE on the symbol naming FUNCTION."
  (put function property value))

(defvar advertised-signature-table (make-hash-table :test 'eq :weakness 'key)
  "Documented argument lists keyed by the underlying function.")

(defun set-advertised-calling-convention (function signature when)
  "Advertise SIGNATURE for FUNCTION starting with version WHEN.
The function can still accept older calling conventions."
  (puthash (indirect-function function) signature advertised-signature-table))

(defun get-advertised-calling-convention (function)
  "Return FUNCTION's advertised argument list, or t if unspecified."
  (gethash function advertised-signature-table t))

(defun sxcl--declare-convention (name _args signature since)
  (list 'set-advertised-calling-convention (list 'quote name)
        (list 'quote signature) since))

(defun sxcl--declare-obsolete (name _args replacement since)
  (list 'make-obsolete (list 'quote name) (list 'quote replacement) since))

(defun sxcl--declare-indent (name _args indent)
  (list 'put (list 'quote name) ''lisp-indent-function (list 'quote indent)))

(defvar defun-declarations-alist
  '((indent sxcl--declare-indent)
    (advertised-calling-convention sxcl--declare-convention)
    (obsolete sxcl--declare-obsolete)
    (gv-expander gv--expander-defun-declaration)
    (gv-setter gv--setter-defun-declaration))
  "Declaration handlers shared by lexical defun and cl-defgeneric.
Each handler takes the function name, lambda list and declaration arguments
and returns a form to run after installing the function.")

(defun autoloadp (object)
  "Return t when OBJECT is an autoload definition."
  (eq (car-safe object) 'autoload))

(defun macrop (object)
  "Return non-nil for a macro or macro autoload, including aliases."
  (when (symbolp object)
    (setq object (and (fboundp object) (indirect-function object))))
  (or (eq (car-safe object) 'macro)
      (and (autoloadp object) (memq (nth 4 object) '(macro t)))))

(defun function-get (function property &optional autoload)
  "Find PROPERTY on FUNCTION or its aliases.
When AUTOLOAD is non-nil, load missing definitions to find metadata.
The value `macro' limits loading to macro definitions."
  (let (seen value)
    (while (and function (symbolp function) (not (memq function seen)) (not value))
      (push function seen)
      (setq value (get function property))
      (unless value
        (let ((def (and (fboundp function) (symbol-function function))))
          (when (and autoload (autoloadp def))
            (setq def (autoload-do-load def function autoload)
                  value (get function property)))
          (setq function def))))
    value))

(defmacro declare-function (name file &rest arguments)
  "Tell the compiler that NAME is defined in FILE.
The optional argument list specifies the call signature.  Omit it or
use t for unknown arity.  An explicit nil means no arguments.
FILE and the optional file-only flag are for source checking.
Interpreting the declaration does not load FILE or bind NAME."
  ;; The compiler supplies a separate expander in its macro environment.
  nil)

(defmacro defvar-local (name value &optional doc)
  "Define NAME with default VALUE and make assignments local to each buffer."
  (list 'progn (list 'defvar name value doc)
        (list 'make-variable-buffer-local (list 'quote name))))

(defmacro setq-local (&rest pairs)
  "Make each variable in PAIRS local here and assign its value in order."
  (let (forms)
    (while pairs
      (unless (and (symbolp (car pairs)) (cdr pairs))
        (error "Expected a variable and value in setq-local"))
      (push (list 'set (list 'make-local-variable (list 'quote (car pairs)))
                  (cadr pairs)) forms)
      (setq pairs (cddr pairs)))
    (cons 'progn (nreverse forms))))

;; `propertize' is a builtin in GNU Emacs 21.
(defun propertize (string &rest properties)
  "Return a copy of STRING with text properties added.
First argument is the string to copy.
Remaining arguments form a sequence of PROPERTY VALUE pairs for text
properties to add to the result."
  (let ((str (copy-sequence string)))
    (add-text-properties 0 (length str)
			 properties
			 str)
    str))

(defvar filter-buffer-substring-function #'filter-buffer-substring--default
  "Function used to extract text for copying or deletion.")

(defun filter-buffer-substring--default (start end delete)
  (if delete (delete-and-extract-region start end) (buffer-substring start end)))

(defun filter-buffer-substring (start end &optional delete)
  "Return the filtered text between START and END, optionally deleting it."
  (funcall filter-buffer-substring-function start end delete))

;; `delete-and-extract-region' is a builtin in GNU Emacs 21.
(defun delete-and-extract-region (start end)
  "Delete the text between START and END and return it."
  (let ((region (buffer-substring start end)))
    (delete-region start end)
    region))

(define-function 'eval-in-buffer 'with-current-buffer)
(make-obsolete 'eval-in-buffer 'with-current-buffer)

;;; The real defn is in abbrev.el but some early callers
;;;  (eg lisp-mode-abbrev-table) want this before abbrev.el is loaded...

(if (not (fboundp 'define-abbrev-table))
    (progn
      (setq abbrev-table-name-list '())
      (fset 'define-abbrev-table (function (lambda (name defs)
				   ;; These are fixed-up when abbrev.el loads.
				   (setq abbrev-table-name-list
					 (cons (cons name defs)
					       abbrev-table-name-list)))))))

(defun booleanp (object)
  "Return t if OBJECT is nil or t."
  (or (null object) (eq object t)))

;;; `functionp' has been moved into C.

;;(defun functionp (object)
;;  "Non-nil if OBJECT can be called as a function."
;;  (or (and (symbolp object) (fboundp object))
;;      (subrp object)
;;      (compiled-function-p object)
;;      (eq (car-safe object) 'lambda)))



(defun function-interactive (function)
  "Return the interactive specification of FUNCTION.
FUNCTION can be any funcallable object.
The specification will be returned as the list of the symbol `interactive'
 and the specs.
If FUNCTION is not interactive, nil will be returned."
  (setq function (indirect-function function))
  (cond ((compiled-function-p function)
	 (compiled-function-interactive function))
	((subrp function)
	 (subr-interactive function))
	((eq (car-safe function) 'lambda)
	 (let ((spec (if (stringp (nth 2 function))
			 (nth 3 function)
		       (nth 2 function))))
	   (and (eq (car-safe spec) 'interactive)
		spec)))
	(t
	 (error "Non-funcallable object: %s" function))))

(defun func-arity (function)
  "Return (MIN . MAX) for FUNCTION, using many for a variable maximum."
  (cons (function-min-args function) (or (function-max-args function) 'many)))

(defun function-allows-args (function n)
  "Return whether FUNCTION can be called with N arguments."
  (and (<= (function-min-args function) n)
       (or (null (function-max-args function))
	   (<= n (function-max-args function)))))

;; This function used to be an alias to `buffer-substring', except
;; that FSF Emacs 20.4 added a BUFFER argument in an incompatible way.
;; The new FSF's semantics makes more sense, but we try to support
;; both for backward compatibility.
(defun buffer-string (&optional buffer old-end old-buffer)
  "Return the contents of the current buffer as a string.
If narrowing is in effect, this function returns only the visible part
of the buffer.

If BUFFER is specified, the contents of that buffer are returned.

The arguments OLD-END and OLD-BUFFER are supported for backward
compatibility with pre-21.2 XEmacsen times when arguments to this
function were (buffer-string &optional START END BUFFER)."
  (cond
   ((or (stringp buffer) (bufferp buffer))
    ;; Most definitely the new way.
    (buffer-substring nil nil buffer))
   ((or (stringp old-buffer) (bufferp old-buffer)
	(natnump buffer) (natnump old-end))
    ;; Definitely the old way.
    (buffer-substring buffer old-end old-buffer))
   (t
    ;; Probably the old way.
    (buffer-substring buffer old-end old-buffer))))

;; BEGIN SYNC WITH FSF 21.2

;; This was not present before.  I think Jamie had some objections
;; to this, so I'm leaving this undefined for now. --ben

;;; The objection is this: there is more than one way to load the same file.
;;; "foo", "foo.elc", "foo.el", and "/some/path/foo.elc" are all different
;;; ways to load the exact same code.  `eval-after-load' is too stupid to
;;; deal with this sort of thing.  If this sort of feature is desired, then
;;; it should work off of a hook on `provide'.  Features are unique and
;;; the arguments to (load) are not.  --Stig

;; We provide this for FSFmacs compatibility, at least until we devise
;; something better.

;;;; Specifying things to do after certain files are loaded.

(defun eval-after-load (file form)
  "Arrange that, if FILE is ever loaded, FORM will be run at that time.
This makes or adds to an entry on `after-load-alist'.
If FILE is already loaded, evaluate FORM right now.
It does nothing if FORM is already on the list for FILE.
FILE must match exactly.  Normally FILE is the name of a library,
with no directory or extension specified, since that is how `load'
is normally called.
For compatibility with FSF, FILE can also be a feature, i.e, a symbol.

Please be aware that if FILE is a lib that is dumped then you are not
gaining anything by using this, you may as well simply call FORM directly
without `eval-after-load'."
  ;; A symbol denotes a feature. Its provider may have another name.
  (when (functionp form)
    (setq form (list 'funcall (list 'quote form))))
  ;; Make sure there is an element for FILE.
  (or (assoc file after-load-alist)
      (setq after-load-alist (cons (list file) after-load-alist)))
  ;; Add FORM to the element if it isn't there.
  (let ((elt (assoc file after-load-alist)))
    (or (member form (cdr elt))
	(progn
	  (nconc elt (list form))
	  ;; If the file has been loaded already, run FORM right away.
	  (and (or (and (symbolp file) (featurep file))
		   (assoc file load-history)
		   (member file preloaded-file-list))
	       (eval form)))))
  form)
(make-compatible 'eval-after-load "")

(defmacro with-eval-after-load (file &rest body)
  "Run BODY when FILE loads, capturing lexical bindings at registration."
  (list 'eval-after-load file
        (list 'function (cons 'lambda (cons nil body)))))
(put 'with-eval-after-load 'lisp-indent-function 1)

(defun eval-next-after-load (file)
  "Read the following input sexp, and run it whenever FILE is loaded.
This makes or adds to an entry on `after-load-alist'.
FILE should be the name of a library, with no directory name."
  (eval-after-load file (read)))
(make-compatible 'eval-next-after-load "")

;; END SYNC WITH FSF 21.2

;; BEGIN SYNC WITH FSF 22.0.50.1 (CVS)
(defun delete-consecutive-dups (list &optional circular)
  "Destructively collapse runs of equal elements in LIST.
If CIRCULAR is non-nil, also compare the first and last elements."
  (let ((tail list) before)
    (while (cdr tail)
      (if (equal (car tail) (cadr tail))
          (setcdr tail (cddr tail))
        (setq before tail tail (cdr tail))))
    (when (and circular before (equal (car tail) (car list)))
      (setcdr before nil)))
  list)

(defun delete-dups (list)
  "Destructively remove `equal' duplicates from LIST.
Store the result in LIST and return it.  LIST must be a proper list.
Of several `equal' occurrences of an element in LIST, the first
one is kept."
  (let ((tail list))
    (while tail
      (setcdr tail (delete (car tail) (cdr tail)))
      (setq tail (cdr tail))))
  list)

;; END SYNC WITH FSF 22.0.50.1 (CVS)

;; (defun shell-quote-argument (argument) in process.el.

;; (defun make-syntax-table (&optional oldtable) in syntax.el.

;; (defun syntax-after (pos) #### doesn't exist.

;; global-set-key, local-set-key, global-unset-key, local-unset-key in
;; keymap.el.

;; frame-configuration-p is in frame.el.

;; functionp is built-in.

;; interactive-form in obsolete.el.

;; assq-del-all in obsolete.el.

(defun make-temp-file (prefix &optional dir-flag suffix text)
  "Create a private temporary file and return its absolute name.
Resolve PREFIX under 'temporary-file-directory', and append SUFFIX.
With DIR-FLAG create a directory.  Otherwise initialize the file with TEXT."
  (let ((base (expand-file-name prefix temporary-file-directory))
        name)
    (when (and suffix (string-match "[/\000]" suffix))
      (error "Invalid temporary file suffix"))
    (while (not (sxcl--create-temporary
                 (setq name (concat (make-temp-name base) suffix))
                 dir-flag text)))
    name))

;; add-minor-mode in modeline.el.

;; text-clone stuff #### doesn't exist; should go in text-props.el and
;; requires changes to extents.c (modification hooks).

;; play-sound is built-in.

;; define-mail-user-agent is in simple.el.

;; XEmacs; added.
(defun skip-chars-quote (string)
  "Return a string that means all characters in STRING will be skipped,
if passed to `skip-chars-forward' or `skip-chars-backward'.

Ranges and carets are not treated specially.  This implementation is
in Lisp; do not use it in performance-critical code."
  (let ((list (delete-duplicates (string-to-list string) :test #'=)))
    (when (equal list '((?- ?\[) (?\[ ?\-)))
      (error 'invalid-argument
	     "Cannot create `skip-chars-forward' arg from string"
	     string))
    (when (memq ?\] list)
      (setq list (cons ?\] (delq ?\] list))))
    (when (eq ?^ (car list))
      (setq list (nconc (cdr list) '(?^))))
    (when (memq ?- list)
      (setq list (delq ?- list)
	    list (nconc list (list (second list) ?- (second list) ?-))))
    (apply #'string list)))

(defmacro ignore-error (condition &rest body)
  "Evaluate BODY, returning nil when CONDITION is signaled."
  (list 'condition-case nil (cons 'progn body) (list condition nil)))

(defconst regexp-unmatchable "\\`a\\`"
  "Regexp that cannot match any input.")

(provide 'subr)
;;; subr.el ends here
