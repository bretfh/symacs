;; keymap.el --- Keymap functions for SXEmacs.

;; Copyright (C) 1993-4, 1997 Free Software Foundation, Inc.
;; Copyright (C) 1995 Tinker Systems and INS Engineering Corp.

;; Maintainer: SXEmacs Development Team
;; Keywords: internals, dumped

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

;;; Synched up with: FSF 19.28.

;;; Commentary:

;; This file is dumped with SXEmacs.

;;; Note: FSF does not have a file keymap.el.  This stuff is
;;; in keymap.c.

;Prevent the \{...} documentation construct
;from mentioning keys that run this command.

;;; Code:

(put 'undefined 'suppress-keymap t)

(defun undefined ()
  (interactive)
  (ding))

(defun kbd-parse-word (word)
  "Return the key descriptors for one word of a keyboard macro."
  (let (mods mod key)
    (while (and (> (length word) 2) (eq (aref word 1) ?-)
                (setq mod (assq (aref word 0)
                                '((?C . control) (?M . meta) (?S . shift)
                                  (?H . hyper) (?s . super) (?A . alt)))))
      (push (cdr mod) mods)
      (setq word (substring word 2)))
    (setq key
          (cond ((= (length word) 1) (aref word 0))
                ((and (> (length word) 2) (eq (aref word 0) ?<)
                      (eq (aref word (1- (length word))) ?>))
                 (intern (substring word 1 -1)))
                ((cdr (assoc word '(("RET" . return) ("TAB" . tab)
                                    ("SPC" . space) ("ESC" . escape)
                                    ("LFD" . linefeed) ("DEL" . 127)
                                    ("NUL" . 0)))))))
    ;; Native printable key events carry the shifted character.
    (when (and (characterp key) (memq 'shift mods) (<= ?a (downcase key)) (<= (downcase key) ?z))
      (setq key (upcase key) mods (delq 'shift mods)))
    (cond ((and key mods) (list (nreverse (cons key mods))))
          (key (list key))
          (mods (error "Expected a single modified key, got %s" word))
          (t (append word nil)))))

(defun read-kbd-macro (keys &optional need-vector)
  "Read a key description into a native key sequence.
Separate keys with whitespace.  Use C-, M-, S-, s-, H- or A- for
modifiers, <name> for function keys and RET, TAB, SPC, ESC, LFD,
DEL or NUL for special characters.  A plain word inserts its letters.
Return a vector even for character keys if NEED-VECTOR is non-nil."
  (if (vectorp keys) keys
    (save-match-data
      (let (events)
        (dolist (word (split-string keys "[ \t\n]+"))
          (dolist (key (kbd-parse-word word))
            (push key events)))
        (setq events (nreverse events))
        ;; Mouse buttons are valid key descriptors but cannot be
        ;; converted to keystrokes in a saved keyboard macro.
        (if (string-match "<\\([^>]*mouse-[0-9]+\\|button[0-9]+\\(up\\)?\\)>" keys)
            (vconcat events)
          (let ((result (events-to-keys
                         (vconcat (mapcar #'character-to-event events)))))
            (if need-vector (vconcat result) result)))))))

(defmacro kbd (keys)
  "Convert KEYS to the internal Emacs key representation.
KEYS should be a string in the format used for saving keyboard macros
\(see `insert-kbd-macro')."
  (if (or (stringp keys)
	  (vectorp keys))
      (read-kbd-macro keys)
    `(read-kbd-macro ,keys)))

(defun key-valid-p (keys)
  "Return t for a space-separated sequence of key descriptions.
Modifiers must appear in A-C-H-M-S-s order."
  (let ((case-fold-search nil))
    (save-match-data
      (and (stringp keys)
           (string-match "\\`[^ ]+\\( [^ ]+\\)*\\'" keys)
           (catch 'invalid
             (dolist (word (split-string keys " "))
               (dolist (mod '("A-" "C-" "H-" "M-" "S-" "s-"))
                 (when (and (>= (length word) 2)
                            (string= mod (substring word 0 2)))
                   (setq word (substring word 2))))
               (unless (or (and (= (length word) 1)
                                (>= (char-int (aref word 0)) 32))
                           (member word '("SPC" "RET" "TAB" "ESC" "NUL" "LFD" "DEL"))
                           (and (string-match "\\`<[-_A-Za-z0-9]+>\\'" word)
                                (not (string-match "\\`<[ACHMSs]-" word))))
                 (throw 'invalid nil)))
             t)))))

(defun keymap--parse (keys)
  (unless (key-valid-p keys) (error "Invalid key description %S" keys))
  (read-kbd-macro keys))

(defun keymap-set (map key definition)
  "Bind KEY in MAP.  A string DEFINITION describes another key sequence."
  (define-key map (keymap--parse key)
    (if (stringp definition) (keymap--parse definition) definition)))

(defun keymap-global-set (key command)
  "Bind KEY to COMMAND in the current global map."
  (keymap-set (current-global-map) key command))

(defun bindings--define-key (map key item)
  "Install menu ITEM in MAP, preserving mutable submaps."
  (define-key map key item))

(defconst menu-bar-separator '("--")
  "A separator in a menu keymap, with a label and no command.")

(defun define-key-after (keymap key definition &optional after)
  "Bind KEY in KEYMAP to DEFINITION immediately after the event AFTER.
If AFTER is nil, t or absent from the local map, append the binding.
A multi-event KEY addresses an existing prefix.  As with `define-key',
a nil definition removes the local binding."
  (unless (keymapp keymap)
    (signal 'wrong-type-argument (list 'keymapp keymap)))
  (let ((last (1- (length key))))
    (when (> last 0)
      (setq keymap (lookup-key keymap (subseq key 0 last))))
    (when (keymapp keymap)
      (keymap--define-after keymap (aref key last) definition (or after t)))))

(defun keymap-set-after (map key definition &optional after)
  "Like `keymap-set', placing KEY immediately after event AFTER in MAP."
  (define-key-after map (keymap--parse key)
    (if (stringp definition) (keymap--parse definition) definition)
    ;; GNU parses a string into a sequence, which never matches a
    ;; single event in the map.  Validate it before appending.
    (if (stringp after) (progn (keymap--parse after) t) after)))

(defun define-keymap (&rest definitions)
  "Create a native keymap from options followed by key and binding pairs.
Options are :parent, :full, :suppress, :prefix, :name and :keymap.
With :keymap, modify that map.  With :prefix, return the prefix symbol.
A :menu binding supplies an Easy Menu definition."
  (let (full parent suppress prefix name existing map)
    (while (and (keywordp (car definitions)) (not (eq (car definitions) :menu)))
      (let ((option (pop definitions)))
        (unless definitions (error "Missing value for %s" option))
        (let ((value (pop definitions)))
          (cond ((eq option :parent) (setq parent value))
                ((eq option :full) (setq full value))
                ((eq option :suppress) (setq suppress value))
                ((eq option :name) (setq name value))
                ((eq option :prefix) (setq prefix value))
                ((eq option :keymap) (setq existing value))
                (t (error "Unknown keymap option %s" option))))))
    (when (or (and prefix (or parent full suppress existing))
              (and full existing))
      (error "Conflicting keymap options"))
    (setq map (cond (existing existing)
                    (prefix (define-prefix-command prefix))
                    (full (make-keymap name))
                    (t (make-sparse-keymap name))))
    (when (and name (not existing)) (set-keymap-prompt map name))
    (when suppress (suppress-keymap map (eq suppress 'nodigits)))
    (when parent (set-keymap-parents map (list parent)))
    (while definitions
      (let ((key (pop definitions)))
        (unless definitions (error "Missing binding for %s" key))
        (if (eq key :menu)
            (easy-menu-define nil map "" (pop definitions))
          (keymap-set map key (pop definitions)))))
    map))

(defmacro defvar-keymap (name &rest definitions)
  "Declare NAME using `define-keymap', with optional :doc and :repeat.
The :repeat option accepts t or a plist of :enter, :exit and :hints."
  (let (options doc repeat seen properties)
    (while (and (keywordp (car definitions)) (not (eq (car definitions) :menu)))
      (let ((option (pop definitions)))
        (unless definitions (error "Missing value for %s" option))
        (cond ((eq option :doc) (setq doc (pop definitions)))
              ((eq option :repeat) (setq repeat (pop definitions)))
              (t (push option options) (push (pop definitions) options)))))
    (dolist (command (plist-get repeat :enter))
      (push `(put ',command 'repeat-map ',name) properties))
    (let ((pairs definitions))
      (while pairs
        (let ((key (pop pairs)))
          (unless pairs (error "Missing binding for %s" key))
          (let ((binding (pop pairs)))
            (unless (eq key :menu)
              (when (member key seen) (error "Duplicate key %s in %s" key name))
              (push key seen)
              (when (and repeat (memq (car-safe binding) '(function quote))
                         (symbolp (cadr binding))
                         (not (memq (cadr binding) (plist-get repeat :exit))))
                (push `(put ,binding 'repeat-map ',name) properties)))))))
    (dolist (hint (plist-get repeat :hints))
      (push `(put ',(car hint) 'repeat-hint ',(cdr hint)) properties))
    (let ((form `(defvar ,name (define-keymap ,@(nreverse options) ,@definitions)
                   ,@(and doc (list doc)))))
      (if properties `(progn ,form ,@(nreverse properties)) form))))

(defun suppress-keymap (map &optional nodigits)
  "Make MAP override all normally self-inserting keys to be undefined.
Normally, as an exception, digits and minus-sign are set to make prefix args,
but optional second arg NODIGITS non-nil treats them like other chars."
  (substitute-key-definition 'self-insert-command 'undefined map global-map)
  (or nodigits
      (let ((string (make-string 1 ?0)))
	(define-key map "-" 'negative-argument)
	;; Make plain numbers do numeric args.
	(while (<= (aref string 0) ?9)
	  (define-key map string 'digit-argument)
	  (incf (aref string 0))))))

(defun substitute-key-definition (olddef newdef keymap &optional oldmap prefix)
  "Replace OLDDEF with NEWDEF for any keys in KEYMAP now defined as OLDDEF.
In other words, OLDDEF is replaced with NEWDEF wherever it appears.
Prefix keymaps are checked recursively.  If optional fourth argument OLDMAP
is specified, we redefine in KEYMAP as NEWDEF those chars which are defined
as OLDDEF in OLDMAP, unless that keybinding is already present in KEYMAP.
If optional fifth argument PREFIX is non-nil, then only those occurrences of
OLDDEF found in keymaps accessible through the keymap bound to PREFIX in
KEYMAP are redefined.  See also `accessible-keymaps'."
  (let ((maps (accessible-keymaps (or oldmap keymap) prefix))
	(shadowing (not (null oldmap)))
	prefix map)
    (while maps
      (setq prefix (car (car maps))
	    map (cdr (car maps))
	    maps (cdr maps))
      ;; Substitute in this keymap
      (map-keymap #'(lambda (key binding)
		      (if (eq binding olddef)
			  ;; The new bindings always go in KEYMAP even if we
			  ;; found them in OLDMAP or one of its children.
			  ;; If KEYMAP will be shadowing OLDMAP, then do not
			  ;; redefine the key if there is another binding
			  ;; in KEYMAP that will shadow OLDDEF.
			  (or (and shadowing
				   (lookup-key keymap key))
			      ;; define-key will give an error if a prefix
			      ;; of the key is already defined.  Otherwise
			      ;; it will define the key in the map.
			      ;; #### - Perhaps this should be protected?
			      (define-key
				keymap
				(vconcat prefix (list key))
				newdef))))
		  map)
      )))


;; This used to wrap forms into an interactive lambda.  It is unclear
;; to me why this is needed in this function.  Anyway,
;; `key-or-menu-binding' doesn't do it, so this function no longer
;; does it, either.
(defun insert-key-binding (key)         ; modeled after describe-key
  "Insert the command bound to KEY."
  (interactive "kInsert command bound to key: ")
  (let ((defn (key-or-menu-binding key)))
    (if (or (null defn) (integerp defn))
	(error "%s is undefined" (key-description key))
      (if (or (stringp defn) (vectorp defn))
	  (setq defn (key-binding defn))) ;; a keyboard macro
      (insert (format "%s" defn)))))

(defun read-command-or-command-sexp (prompt)
  "Read a command symbol or command sexp.
A command sexp is wrapped in an interactive lambda if needed.
Prompts with PROMPT."
  ;; Todo: it would be better if we could reject symbols that are not
  ;; commandp (as does 'read-command') but that is not easy to do
  ;; because we must supply arg4 = require-match = nil for sexp case.
  (let ((result (car (read-from-string
		      (completing-read prompt obarray 'commandp)))))
    (if (and (consp result)
	     (not (eq (car result) 'lambda)))
	`(lambda ()
	   (interactive)
	   ,result)
      result)))

(defun local-key-binding (keys &optional accept-defaults)
  "Return the binding for command KEYS in current local keymap only.
KEYS is a string, a vector of events, or a vector of key-description lists
as described in the documentation for the `define-key' function.
The binding is probably a symbol with a function definition; see
the documentation for `lookup-key' for more information."
  (let ((map (current-local-map)))
    (if map
	(lookup-key map keys accept-defaults)
	nil)))

(defun global-key-binding (keys &optional accept-defaults)
  "Return the binding for command KEYS in current global keymap only.
KEYS is a string or vector of events, a sequence of keystrokes.
The binding is probably a symbol with a function definition; see
the documentation for `lookup-key' for more information."
  (lookup-key (current-global-map) keys accept-defaults))

(defun global-set-key (key command)
  "Give KEY a global binding as COMMAND.
COMMAND is a symbol naming an interactively-callable function.
KEY is a string, a vector of events, or a vector of key-description lists
as described in the documentation for the `define-key' function.
Note that if KEY has a local binding in the current buffer
that local binding will continue to shadow any global binding."
  ;;(interactive "KSet key globally: \nCSet key %s to command: ")
  (interactive (list (setq key (read-key-sequence "Set key globally: "))
		     ;; Command sexps are allowed here so that this arg
		     ;; may be supplied interactively via insert-key-binding.
		     (read-command-or-command-sexp
		       (format "Set key %s to command: "
			       (key-description key)))))
  (define-key (current-global-map) key command)
  nil)

(defun local-set-key (key command)
  "Give KEY a local binding as COMMAND.
COMMAND is a symbol naming an interactively-callable function.
KEY is a string, a vector of events, or a vector of key-description lists
as described in the documentation for the `define-key' function.
The binding goes in the current buffer's local map,
which is shared with other buffers in the same major mode."
  ;;(interactive "KSet key locally: \nCSet key %s locally to command: ")
  (interactive (list (setq key (read-key-sequence "Set key locally: "))
		     ;; Command sexps are allowed here so that this arg
		     ;; may be supplied interactively via insert-key-binding.
		     (read-command-or-command-sexp
		       (format "Set key %s locally to command: "
			       (key-description key)))))
  (if (null (current-local-map))
      (use-local-map (make-sparse-keymap)))
  (define-key (current-local-map) key command)
  nil)

(defun global-unset-key (key)
  "Remove global binding of KEY.
KEY is a string, a vector of events, or a vector of key-description lists
as described in the documentation for the `define-key' function."
  (interactive "kUnset key globally: ")
  (global-set-key key nil))

(defun local-unset-key (key)
  "Remove local binding of KEY.
KEY is a string, a vector of events, or a vector of key-description lists
as described in the documentation for the `define-key' function."
  (interactive "kUnset key locally: ")
  (if (current-local-map)
      (define-key (current-local-map) key nil)))


(defvar emulation-mode-map-alists nil
  "Lists of minor-mode maps taking precedence over ordinary minor modes.
Each element may also name a variable holding one of these lists.")

(defvar menu-bar-final-items '(help-menu)
  "Keys for menu bar entries placed after mode-specific groups.")

(defun current-active-maps (&optional olp position)
  "Return active keymaps, in binding lookup order.
With OLP include overriding maps.  POSITION defaults to point."
  (let ((overriding-local-map (and olp overriding-local-map))
        (overriding-terminal-local-map (and olp overriding-terminal-local-map)))
    (let ((maps (current-keymaps))
          (map (and (not overriding-local-map) (not overriding-terminal-local-map)
                    (get-char-property (or position (point)) 'keymap))))
      (if (keymapp map) (cons map maps) maps))))

(defun command-remapping (command &optional position keymaps)
  "Return the first remapping for COMMAND in KEYMAPS or the active maps."
  (when command
    (let ((keys (vector 'remap command)))
      (catch 'remapped
        (dolist (map (or keymaps (current-active-maps t position)))
          (let ((binding (lookup-key map keys)))
            (when (and binding (not (integerp binding)))
              (throw 'remapped binding))))))))

;; Preserve the original map (or nil) at the end of the list. The
;; command loop walks the stack in order, without copying any map.
(defun internal-push-keymap (map symbol)
  "Temporarily give MAP priority over the previous maps in SYMBOL."
  (let ((old (symbol-value symbol)))
    (unless (keymapp map) (signal 'wrong-type-argument (list 'keymapp map)))
    (unless (and (consp old) (memq map old))
      (set symbol (cons map (if (consp old) old (list old)))))))

(defun internal-pop-keymap (map symbol)
  "Remove a temporary MAP from SYMBOL and restore its original value."
  (let ((old (symbol-value symbol)))
    (when (and (consp old) (memq map old))
      (let ((maps (remq map old)))
        (set symbol (if (cdr maps) maps (car maps)))))))

(defun map-keymap-internal (function map)
  "Call FUNCTION on direct bindings in MAP and return its parents."
  (map-keymap function map)
  (keymap-parents map))

(defun minor-mode-key-binding (key &optional accept-default)
  "Find the visible minor mode bindings of KEY.
Return an alist of pairs (MODENAME . BINDING), where MODENAME is
the symbol which names the minor mode binding KEY, and BINDING is
KEY's definition in that mode.  In particular, if KEY has no
minor-mode bindings, return nil.  If the first binding is a
non-prefix, all subsequent bindings will be omitted, since they would
be ignored.  Similarly, the list doesn't include non-prefix bindings
that come after prefix bindings.

If optional argument ACCEPT-DEFAULT is non-nil, recognize default
bindings; see the description of `lookup-key' for more details about this."
  (let ((tail minor-mode-map-alist)
	a s v)
    (while tail
      (setq a (car tail)
	    tail (cdr tail))
      (and (consp a)
	   (symbolp (setq s (car a)))
	   (boundp s)
	   (symbol-value s)
	   ;; indirect-function deals with autoloadable keymaps
	   (setq v (indirect-function (cdr a)))
	   (setq v (lookup-key v key accept-default))
	   ;; Terminate loop, with v set to non-nil value
	   (setq tail nil)))
    v))


(defun current-minor-mode-maps ()
  "Return a list of keymaps for the minor modes of the current buffer."
  (let ((l '())
	(tail minor-mode-map-alist)
	a s v)
    (while tail
      (setq a (car tail)
	    tail (cdr tail))
      (and (consp a)
	   (symbolp (setq s (car a)))
	   (boundp s)
	   (symbol-value s)
	   ;; indirect-function deals with autoloadable keymaps
	   (setq v (indirect-function (cdr a)))
	   (setq l (cons v l))))
    (nreverse l)))


;;#### What a crock
(defun define-prefix-command (name &optional mapvar)
  "Define COMMAND as a prefix command.
A new sparse keymap is stored as COMMAND's function definition.
If second optional argument MAPVAR is not specified,
 COMMAND's value (as well as its function definition) is set to the keymap.
If a second optional argument MAPVAR is given and is not `t',
  the map is stored as its value.
Regardless of MAPVAR, COMMAND's function-value is always set to the keymap."
  (let ((map (make-sparse-keymap name)))
    (fset name map)
    (cond ((not mapvar)
	   (set name map))
	  ((eq mapvar 't)
	   )
	  (t
	   (set mapvar map)))
    name))


;;; Converting vectors of events to a read-equivalent form.
;;; This is used both by call-interactively (for the command history)
;;; and by macros.el (for saving keyboard macros to a file).

;; #### why does (events-to-keys [backspace]) return "\C-h"?
;; BTW, this function is a mess, and macros.el does *not* use it, in
;; spite of the above comment.  `format-kbd-macro' is used to save
;; keyboard macros to a file.
(defun events-to-keys (events &optional no-mice)
 "Given a vector of event objects, returns a vector of key descriptors,
or a string (if they all fit in the ASCII range).
Optional arg NO-MICE means that button events are not allowed."
 (if (and events (symbolp events)) (setq events (vector events)))
 (cond ((stringp events)
	events)
       ((not (vectorp events))
	(signal 'wrong-type-argument (list 'vectorp events)))
       ((let* ((length (length events))
	       (string (make-string length 0))
	       c ce
	       (i 0))
	  (while (< i length)
	    (setq ce (aref events i))
	    (or (eventp ce) (setq ce (character-to-event ce)))
	    ;; Normalize `c' to `?c' and `(control k)' to `?\C-k'
	    ;; By passing t for the `allow-meta' arg we could get kbd macros
	    ;; with meta in them to translate to the string form instead of
	    ;; the list/symbol form; but I expect that would cause confusion,
	    ;; so let's use the list/symbol form whenever there's
	    ;; any ambiguity.
	    (setq c (event-to-character ce))
	    ;; An ASCII character cannot preserve Shift on a named key.
	    ;; In particular, S-TAB must not overwrite TAB in a mode map.
	    (when (and c (key-press-event-p ce) (symbolp (event-key ce))
		       (memq 'shift (event-modifiers ce)))
	      (setq c nil))
	    (if (and c
		     character-set-property
		     (key-press-event-p ce))
		(cond ((symbolp (event-key ce))
		       (if (get (event-key ce) character-set-property)
			   ;; Don't use a string for `backspace' and `tab' to
			   ;;  avoid that unpleasant little ambiguity.
			   (setq c nil)))
		      ((and (= (event-modifier-bits ce) 1) ;control
			    (integerp (event-key ce)))
		       (let* ((te (character-to-event c)))
			 (if (and (symbolp (event-key te))
				  (get (event-key te) character-set-property))
			     ;; Don't "normalize" (control i) to tab
			     ;;  to avoid the ambiguity in the other direction
			     (setq c nil))
			 (deallocate-event te)))))
	    (if c
		(aset string i c)
		(setq i length string nil))
	    (setq i (1+ i)))
	  string))
       (t
	(let* ((length (length events))
	       (new (copy-sequence events))
	       event mods key
	       (i 0))
	  (while (< i length)
	    (setq event (aref events i))
	    (cond ((key-press-event-p event)
		   (setq mods (event-modifiers event)
			 key (event-key event))
		   (if (numberp key)
		       (setq key (intern (make-string 1 key))))
		   (aset new i (if mods
				   (nconc mods (cons key nil))
				   key)))
		  ((misc-user-event-p event)
		   (aset new i (list 'menu-selection
				     (event-function event)
				     (event-object event))))
		  ((or (button-press-event-p event)
		       (button-release-event-p event))
		   (if no-mice
		       (error
			 "Mouse events can't be saved in keyboard macros."))
		   (setq mods (event-modifiers event)
			 key (intern (format "button%d%s"
					     (event-button event)
					     (if (button-release-event-p event)
						 "up" ""))))
		   (aset new i (if mods
				   (nconc mods (cons key nil))
				   key)))
		  ((or (and event (symbolp event))
		       (and (consp event) (symbolp (car event))))
		   (aset new i event))
		  (t
		   (signal 'wrong-type-argument (list 'eventp event))))
	    (setq i (1+ i)))
	  new))))


(defun next-key-event ()
  "Return the next available keyboard event."
  (let (event)
    (while (not (key-press-event-p (setq event (next-command-event))))
      (dispatch-event event))
    event))

(defun key-sequence-list-description (keys)
  "Convert a key sequence KEYS to the full [(modifiers... key)...] form.
Argument KEYS can be in any form accepted by `define-key' function."
  (let ((vec
	  (cond ((vectorp keys)
		 keys)
		((stringp keys)
		 (vconcat keys))
		(t
		 (vector keys))))
	 (event-to-list
	  #'(lambda (ev)
	    (append (event-modifiers ev) (list (event-key ev))))))
    (mapvector
     #'(lambda (key)
       (cond ((key-press-event-p key)
	      (funcall event-to-list key))
	     ((characterp key)
	      (funcall event-to-list (character-to-event key)))
	     ((listp key)
	      key)
	     (t
	      (list key))))
     vec)))


;;; Support keyboard commands to turn on various modifiers.

;;; These functions -- which are not commands -- each add one modifier
;;; to the following event.

(defun event-apply-alt-modifier (ignore-prompt)
  (event-apply-modifier 'alt))
(defun event-apply-super-modifier (ignore-prompt)
  (event-apply-modifier 'super))
(defun event-apply-hyper-modifier (ignore-prompt)
  (event-apply-modifier 'hyper))
(defun event-apply-shift-modifier (ignore-prompt)
  (event-apply-modifier 'shift))
(defun event-apply-control-modifier (ignore-prompt)
  (event-apply-modifier 'control))
(defun event-apply-meta-modifier (ignore-prompt)
  (event-apply-modifier 'meta))

;;; #### `key-translate-map' is ignored for now.
(defun event-apply-modifier (symbol)
  "Return the next key event, with a modifier flag applied.
SYMBOL is the name of this modifier, as a symbol.
`function-key-map' is scanned for prefix bindings."
  (let (events binding)
    ;; read keystrokes scanning `function-key-map'
    (while (keymapp
	    (setq binding
		  (lookup-key
		   function-key-map
		   (vconcat
		    (setq events
			  (append events (list (next-key-event)))))))))
    (if binding				; found a binding
	(progn
	  ;; allow for several modifiers
	  (if (and (symbolp binding) (fboundp binding))
	      (setq binding (funcall binding nil)))
	  (setq events (append binding nil))
	  ;; put remaining keystrokes back into input queue
	  (setq unread-command-events
		(mapcar 'character-to-event (cdr events))))
      (setq unread-command-events (cdr events)))
    ;; add a modifier SYMBOL to the first keystroke or event
    (vector
     (append (list symbol)
	     (delq symbol
		   (aref (key-sequence-list-description (car events)) 0))))))

(defun synthesize-keysym (ignore-prompt)
  "Read a sequence of keys, and returned the corresponding key symbol.
The characters must be from the [-_a-zA-Z0-9].  Reading is terminated
 by RET (which is discarded)."
  (let ((continuep t)
	event char list)
    (while continuep
      (setq event (next-key-event))
      (cond ((and (setq char (event-to-character event))
		  (or (memq char '(?- ?_))
		      (eq ?w (char-syntax char (standard-syntax-table)))))
	     ;; Advance a character.
	     (push char list))
	    ((or (memq char '(?\r ?\n))
		 (memq (event-key event) '(return newline)))
	     ;; Legal termination.
	     (setq continuep nil))
	    (char
	     ;; Illegal character.
	     (error "Illegal character in keysym: %c" char))
	    (t
	     ;; Illegal event.
	     (error "Event has no character equivalent: %s" event))))
    (vector (intern (concat "" (nreverse list))))))

;; This looks dirty.  The following code should maybe go to another
;; file, and `create-console-hook' should maybe default to nil.
(add-hook
 'create-console-hook
 #'(lambda (console)
   (letf (((selected-console) console))
     (define-key function-key-map [?\C-x ?@ ?h] 'event-apply-hyper-modifier)
     (define-key function-key-map [?\C-x ?@ ?s] 'event-apply-super-modifier)
     (define-key function-key-map [?\C-x ?@ ?m] 'event-apply-meta-modifier)
     (define-key function-key-map [?\C-x ?@ ?S] 'event-apply-shift-modifier)
     (define-key function-key-map [?\C-x ?@ ?c] 'event-apply-control-modifier)
     (define-key function-key-map [?\C-x ?@ ?a] 'event-apply-alt-modifier)
     (define-key function-key-map [?\C-x ?@ ?k] 'synthesize-keysym))))

(defun this-single-command-keys ()
  "Return the current key sequence as a vector, excluding prefix arguments."
  (vconcat (events-to-keys (this-command-keys t))))

(defun listify-key-sequence (keys)
  "Return a list of the events in string or vector KEYS."
  (append keys nil))

(defun make-mode-line-mouse-map (mouse function)
  "Return a mode line keymap binding MOUSE to FUNCTION."
  (let ((map (make-sparse-keymap)))
    (define-key map (vector 'mode-line mouse) function)
    map))

(provide 'keymap)

;;; keymap.el ends here
