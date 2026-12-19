;; mule-misc.el --- Miscellaneous Mule functions.

;; Copyright (C) 1995,1999 Electrotechnical Laboratory, JAPAN.
;; Licensed to the Free Software Foundation.
;; Copyright (C) 1992,93,94,95 Free Software Foundation, Inc.
;; Copyright (C) 1995 Amdahl Corporation.
;; Copyright (C) 1995 Sun Microsystems.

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

;;;
;;;  protect specified local variables from kill-all-local-variables
;;;

(defvar self-insert-after-hook nil
  "Hook to run when extended self insertion command exits.  Should take
two arguments START and END corresponding to character position.")

(make-variable-buffer-local 'self-insert-after-hook)

(eval-when-compile (defvar display-direction))

(defun toggle-display-direction ()
  (interactive)
  (setq display-direction (not display-direction))
  (if (interactive-p) (redraw-display)))

;;;
;;; Utility functions for Mule
;;;

;(defun string-to-char-list (str)
;  (let ((len (length str))
;	(idx 0)
;	c l)
;    (while (< idx len)
;      (setq c (sref str idx))
;      (setq idx (+ idx (charset-dimension (char-charset c))))
;      (setq l (cons c l)))
;    (nreverse l)))

(defun string-to-char-list (str)
  (mapcar 'identity str))

(defun string-width (string)
  "Return number of columns STRING occupies when displayed.
Uses the charset-columns attribute of the characters in STRING,
which may not accurately represent the actual display width when
using a window system."
  (let ((col 0)
	(len (length string))
	(i 0))
    (while (< i len)
      (setq col (+ col (charset-width (char-charset (aref string i)))))
      (setq i (1+ i)))
    col))

(defalias 'string-columns 'string-width)
(make-obsolete 'string-columns 'string-width)

(defun delete-text-in-column (from to)
  "Delete the text between column FROM and TO (exclusive) of the current line.
Nil of FORM or TO means the current column.

If there's a character across the borders, the character is replaced
with the same width of spaces before deleting."
  (save-excursion
    (let (p1 p2)
      (if from
	  (progn
	    (setq p1 (move-to-column from))
	    (if (> p1 from)
		(progn
		  (delete-char -1)
		  (insert-char ?  (- p1 (current-column)))
		  (forward-char (- from p1))))))
      (setq p1 (point))
      (if to
	  (progn
	    (setq p2 (move-to-column to))
	    (if (> p2 to)
		(progn
		  (delete-char -1)
		  (insert-char ?  (- p2 (current-column)))
		  (forward-char (- to p2))))))
      (setq p2 (point))
      (delete-region p1 p2))))

;; #### Someone translate this!!

(defun mc-normal-form-string (str)
  "文字列 STR の漢字標準形文字列を返す．"
  (let ((i 0))
    (while (setq i (string-match "\n" str i))
      (if (and (<= 1 i) (< i (1- (length str)))
	       (< (aref str (1- i)) 128)
	       (< (aref str (1+ i)) 128))
	  (aset str i ? ))
      (setq i (1+ i)))
    (if (string-match "\n" str 0)
	(let ((c 0) (i 0) new)
	  (while (setq i (string-match "\n" str i))
	    (setq i (1+ i))
	    (setq c (1+ c)))
	  (setq new (make-string (- (length str) c) 0))
	  (setq i 0 c 0)
	  (while (< i (length str))
	    (cond((not (= (aref str i) ?\n ))
		  (aset new c (aref str i))
		  (setq c (1+ c))))

	    (setq i (1+ i))
	    )
	  new)
      str)))


(defun string-memq (str list)
  "Returns non-nil if STR is an element of LIST.  Comparison done with string=.
The value is actually the tail of LIST whose car is STR.
If each element of LIST is not a string, it is converted to string
 before comparison."
  (let (find elm)
    (while (and (not find) list)
      (setq elm (car list))
      (if (numberp elm) (setq elm (char-to-string elm)))
      (if (string= str elm)
	  (setq find list)
	(setq list (cdr list))))
    find))

(defun cancel-undo-boundary ()
  "Cancel undo boundary."
  (if (and (consp buffer-undo-list)
	   ;; if car is nil.
	   (null (car buffer-undo-list)) )
      (setq buffer-undo-list (cdr buffer-undo-list)) ))


;;; Common API emulation functions for GNU Emacs-merged Mule.
;;; As suggested by MORIOKA Tomohiko

;; Following definition were imported from Emacs/mule-delta.

;; Function `truncate-string-to-width' was moved to mule-util.el.

;; end of imported definition


(defalias 'sref 'aref)
(defalias 'map-char-concat 'mapcar)
(defun char-bytes (character)
  "Return number of bytes a CHARACTER occupies in a string or buffer.
It always returns 1 in XEmacs.  It is for compatibility with MULE 2.3."
  1)
(defalias 'char-length 'char-bytes)

(defun char-width (character)
  "Return number of columns a CHARACTER occupies when displayed."
  (charset-width (char-charset character)))

(defalias 'char-columns 'char-width)
(make-obsolete 'char-columns 'char-width)

(defalias 'find-charset-string 'charsets-in-string)
(defalias 'find-charset-region 'charsets-in-region)

(defun find-non-ascii-charset-string (string)
  "Return a list of charsets in the STRING except ascii.
It might be available for compatibility with Mule 2.3,
because its `find-charset-string' ignores ASCII charset."
  (delq 'ascii (charsets-in-string string)))

(defun find-non-ascii-charset-region (start end)
  "Return a list of charsets except ascii in the region between START and END.
It might be available for compatibility with Mule 2.3,
because its `find-charset-string' ignores ASCII charset."
  (delq 'ascii (charsets-in-region start end)))

;(defun split-char (char)
;  "Return list of charset and one or two position-codes of CHAR."
;  (let ((charset (char-charset char)))
;    (if (eq charset 'ascii)
;	(list charset (char-int char))
;      (let ((i 0)
;	    (len (charset-dimension charset))
;	    (code (if (integerp char)
;		      char
;		    (char-int char)))
;	    dest)
;	(while (< i len)
;	  (setq dest (cons (logand code 127) dest)
;		code (lsh code -7)
;		i (1+ i)))
;	(cons charset dest)
;	))))

;(defun split-char-or-char-int (char)
;  "Return list of charset and one or two position-codes of CHAR.
;CHAR must be character or integer."
;  (if (characterp char)
;      (split-char char)
;    (let ((c (int-char char)))
;      (if c
;	  (split-char c)
;	(list 'ascii c)
;	))))


;;; Language environments

;; (defvar current-language-environment nil)

;; (defvar language-environment-list nil)

;; (defun current-language-environment ()
;;   "Return the current language environment as a symbol.
;; Returns nil if `set-language-environment' has not been called."
;;   current-language-environment)

;; (defun language-environment-list ()
;;   "Return a list of all currently defined language environments."
;;   language-environment-list)

;; (defun language-environment-p (sym)
;;   "True if SYM names a defined language environment."
;;   (memq sym (language-environment-list)))

;; (defun set-language-environment (env)
;;   "Set the current language environment to ENV."
;;   (interactive
;;    (list (intern (completing-read "Language environment: "
;;                                   obarray 'language-environment-p
;;                                   'require-match))))
;;   (when (not (string= (charset-registry 'ascii) "iso8859-1"))
;;     (set-charset-registry 'ascii "iso8859-1"))
;;   (let ((func (get env 'set-lang-environ)))
;;     (if (not (null func))
;;         (funcall func)))
;;   (setq current-language-environment env)
;;   (if (featurep 'egg)
;;       (egg-lang-switch-callback))
;; ;;  (if (featurep 'quail)
;; ;;      (quail-lang-switch-callback))
;; )

;; (defun define-language-environment (env-sym doc-string enable-function)
;;   "Define a new language environment, named by ENV-SYM.
;; DOC-STRING should be a string describing the environment.
;; ENABLE-FUNCTION should be a function of no arguments that will be called
;; when the language environment is made current."
;;   (put env-sym 'lang-environ-doc-string doc-string)
;;   (put env-sym 'set-lang-environ enable-function)
;;   (setq language-environment-list (cons env-sym language-environment-list)))

(defun define-egg-environment (env-sym doc-string enable-function)
  "Define a new language environment for egg, named by ENV-SYM.
DOC-STRING should be a string describing the environment.
ENABLE-FUNCTION should be a function of no arguments that will be called
when the language environment is made current."
  (put env-sym 'egg-environ-doc-string doc-string)
  (put env-sym 'set-egg-environ enable-function))

;; (defun define-quail-environment (env-sym doc-string enable-function)
;;   "Define a new language environment for quail, named by ENV-SYM.
;; DOC-STRING should be a string describing the environment.
;; ENABLE-FUNCTION should be a function of no arguments that will be called
;; when the language environment is made current."
;;   (put env-sym 'quail-environ-doc-string doc-string)
;;   (put env-sym 'set-quail-environ enable-function))


;;; @ coding-system category
;;;

(defconst coding-system--mime-names
  '(utf-8 utf-16 utf-16le utf-16be
    iso-8859-1 iso-8859-2 iso-8859-3 iso-8859-4 iso-8859-5 iso-8859-6
    iso-8859-7 iso-8859-8 iso-8859-9 iso-8859-15
    iso-2022-jp iso-2022-jp-2 iso-2022-kr euc-jp euc-kr shift_jis
    big5 hz-gb-2312 koi8-r windows-1251 viscii)
  "Native coding names which are also their MIME charset names.")

(defun coding-system--property-name (prop)
  (if (keywordp prop) (intern (substring (symbol-name prop) 1)) prop))

(defun coding-system-get (coding-system prop)
  "Get PROP of CODING-SYSTEM. Accept both :keyword and symbol spelling.
Aliases and EOL variants share metadata on the canonical base. Native
properties such as eol-type still describe the individual coding."
  (let* ((base (coding-system-base coding-system))
         (key (coding-system--property-name prop))
         (properties (get base 'coding-system-property)))
    (cond ((plist-member properties key) (plist-get properties key))
          ((eq key 'mime-charset)
           (cond ((memq base coding-system--mime-names) base)
                 ((eq base 'cn-gb-2312) 'gb2312)
                 ((eq base 'ctext) 'x-ctext)))
          ((eq key 'name) base)
          (t (condition-case nil
                 (coding-system-property coding-system key)
               (error nil))))))

(defun coding-system-put (coding-system prop value)
  "Set PROP on the base of CODING-SYSTEM to VALUE."
  (let ((base (coding-system-base coding-system)))
    (put base 'coding-system-property
         (plist-put (get base 'coding-system-property)
                    (coding-system--property-name prop) value)))
  value)

(defun coding-system-category (coding-system)
  "Return the coding category of CODING-SYSTEM."
  (or (coding-system-get coding-system 'category)
      (let ((type (coding-system-type coding-system)))
	(cond ((eq type 'no-conversion)
	       'no-conversion)
	      ((eq type 'shift-jis)
	       'shift-jis)
	      ((eq type 'ucs-4)
	       'ucs-4)
	      ((eq type 'utf-8)
	       'utf-8)
	      ((eq type 'big5)
	       'big5)
	      ((eq type 'iso2022)
	       (cond ((coding-system-lock-shift coding-system)
		      'iso-lock-shift)
		     ((coding-system-seven coding-system)
		      'iso-7)
		     (t
		      (let ((dim 0)
			    ccs
			    (i 0))
			(while (< i 4)
			  (setq ccs (coding-system-charset coding-system i))
			  (if (and ccs
				   (> (charset-dimension ccs) dim))
			      (setq dim (charset-dimension ccs))
			    )
			  (setq i (1+ i)))
			(cond ((= dim 1) 'iso-8-1)
			      ((= dim 2) 'iso-8-2)
			      (t 'iso-8-designate))
			))))))))

(defun coding-system-priority-list (&optional highestp)
  "Return the active coding systems in native detection order.
When HIGHESTP is non-nil, return only the highest priority name."
  (let (systems)
    (dolist (category (coding-priority-list))
      (let ((system (coding-category-system category)))
        (when system
          (let ((base (coding-system-base system)))
            (unless (memq base systems) (push base systems))))))
    (setq systems (nreverse systems))
    (if highestp (car systems) systems)))

(defvar sort-coding-systems-predicate nil
  "If non-nil, compare coding names using this two-argument predicate.")

(defun coding-system--preference (name priorities language)
  ;; Order first by the active preference, then MIME suitability,
  ;; language, category membership and ISO designation requirements.
  (let* ((base (coding-system-base name))
         (mime (coding-system-get base :mime-charset))
         (category (coding-system-category base)))
    (+ (if (eq base (car priorities)) 128 0)
       (cond ((not mime) 0)
             ((string-match "utf-16" (symbol-name mime)) 64)
             ((string-match "^x-" (symbol-name mime)) 32)
             (t 96))
       (if (memq base language) 16 0)
       (if (memq base priorities) 8 0)
       (if (string-match "-with-esc$" (symbol-name base)) 0 4)
       (cond ((not (eq (coding-system-type base) 'iso2022)) 1)
             ((memq category '(iso-8-1 iso-8-2)) 2)
             ((eq category 'iso-7) 1)
             (t 0)))))

(defun sort-coding-systems (codings)
  "Sort CODINGS by editor and language preferences, preserving ties.
Use `sort-coding-systems-predicate' when set."
  (if sort-coding-systems-predicate
      (sort codings sort-coding-systems-predicate)
    (save-match-data
      (let ((priorities (coding-system-priority-list))
            (language (get-language-info current-language-environment 'coding-system))
            (rank (make-hash-table :test 'eq)))
        (dolist (name codings)
          (puthash name (coding-system--preference name priorities language) rank))
        (sort codings (lambda (a b) (> (gethash a rank) (gethash b rank))))))))

;;; mule-misc.el ends here
