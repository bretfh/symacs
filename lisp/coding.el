;;; coding.el --- Coding-system functions for XEmacs.

;; Copyright (C) 1995 Electrotechnical Laboratory, JAPAN.
;; Licensed to the Free Software Foundation.
;; Copyright (C) 1995 Amdahl Corporation.
;; Copyright (C) 1995 Sun Microsystems.
;; Copyright (C) 1997 MORIOKA Tomohiko

;; This file is part of SXEmacs.

;; This file is very similar to mule-coding.el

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

;;; Commentary:

;;; split off of mule.el.

;;; Code:

(defalias 'check-coding-system 'get-coding-system)

(defconst modeline-multibyte-status '("%C")
  "Modeline control for showing multibyte extension status.")

;; override the default value defined in loaddefs.el.
(setq-default modeline-format
	      (cons ""
		    (cons 'modeline-multibyte-status
			  (cdr modeline-format))))

(defun modify-coding-system-alist (target-type regexp coding-system)
  "Modify one of look up tables for finding a coding system on I/O operation.
There are three of such tables, `file-coding-system-alist',
`process-coding-system-alist', and `network-coding-system-alist'.

TARGET-TYPE specifies which of them to modify.
If it is `file', it affects `file-coding-system-alist' (which see).
If it is `process', it affects `process-coding-system-alist' (which see).
If it is `network', it affects `network-coding-system-alist' (which see).

REGEXP is a regular expression matching a target of I/O operation.
The target is a file name if TARGET-TYPE is `file', a program name if
TARGET-TYPE is `process', or a network service name or a port number
to connect to if TARGET-TYPE is `network'.

CODING-SYSTEM is a coding system to perform code conversion on the I/O
operation, or a cons cell (DECODING . ENCODING) specifying the coding systems
for decoding and encoding respectively,
or a function symbol which, when called, returns such a cons cell."
  (or (memq target-type '(file process network))
      (error "Invalid target type: %s" target-type))
  (or (stringp regexp)
      (and (eq target-type 'network) (integerp regexp))
      (error "Invalid regular expression: %s" regexp))
  (if (symbolp coding-system)
      (if (not (fboundp coding-system))
	  (progn
	    (check-coding-system coding-system)
	    (setq coding-system (cons coding-system coding-system))))
    (check-coding-system (car coding-system))
    (check-coding-system (cdr coding-system)))
  (cond ((eq target-type 'file)
	 (let ((slot (assoc regexp file-coding-system-alist)))
	   (if slot
	       (setcdr slot coding-system)
	     (setq file-coding-system-alist
		   (cons (cons regexp coding-system)
			 file-coding-system-alist)))))
	((eq target-type 'process)
	 (let ((slot (assoc regexp process-coding-system-alist)))
	   (if slot
	       (setcdr slot coding-system)
	     (setq process-coding-system-alist
		   (cons (cons regexp coding-system)
			 process-coding-system-alist)))))
	(t
	 (let ((slot (assoc regexp network-coding-system-alist)))
	   (if slot
	       (setcdr slot coding-system)
	     (setq network-coding-system-alist
		   (cons (cons regexp coding-system)
			 network-coding-system-alist)))))))

(defsubst keyboard-coding-system ()
  "Return coding-system of what is sent from terminal keyboard."
  keyboard-coding-system)

(defun set-keyboard-coding-system (coding-system)
  "Set the coding system used for TTY keyboard input. Currently broken."
  (interactive "zkeyboard-coding-system: ")
  (get-coding-system coding-system) ; correctness check
  (setq keyboard-coding-system coding-system)
  (if (eq (device-type) 'tty)
      (set-console-tty-input-coding-system
       (device-console) keyboard-coding-system))
  (redraw-modeline t))

(defsubst terminal-coding-system ()
  "Return coding-system of your terminal."
  terminal-coding-system)

(defun set-terminal-coding-system (coding-system)
  "Set the coding system used for TTY display output. Currently broken."
  (interactive "zterminal-coding-system: ")
  (get-coding-system coding-system) ; correctness check
  (setq terminal-coding-system coding-system)
  ; #### should this affect all current tty consoles ?
  (if (eq (device-type) 'tty)
      (set-console-tty-output-coding-system
       (device-console) terminal-coding-system))
  (redraw-modeline t))

(defun set-pathname-coding-system (coding-system)
  "Set the coding system used for file system path names."
  (interactive "zPathname-coding-system: ")
  (get-coding-system coding-system) ; correctness check
  (setq file-name-coding-system coding-system))

(defun what-coding-system (start end &optional arg)
  "Show the encoding of text in the region.
This function is meant to be called interactively;
from a Lisp program, use `detect-coding-region' instead."
  (interactive "r\nP")
  (princ (detect-coding-region start end)))

(defun coding--utf16-unit (unit little)
  (let ((lo (logand unit 255)) (hi (ash unit -8)))
    (insert-char (if little lo hi) 1)
    (insert-char (if little hi lo) 1)))

(defun coding--encode-utf16 (str coding)
  (let ((little (eq coding 'utf-16le)))
    (with-temp-buffer
      (when (eq coding 'utf-16) (coding--utf16-unit #xfeff nil))
      (mapc (lambda (char)
              (let ((code (or (char-ucs char) #xfffd)))
                (if (< code #x10000)
                    (coding--utf16-unit code little)
                  (setq code (- code #x10000))
                  (coding--utf16-unit (+ #xd800 (ash code -10)) little)
                  (coding--utf16-unit (+ #xdc00 (logand code #x3ff)) little))))
            str)
      (buffer-string))))

(defun coding--decode-utf16 (str coding)
  (let ((little (eq coding 'utf-16le)) (index 0) (size (length str)) high)
    (when (and (eq coding 'utf-16) (>= size 2))
      (let ((prefix (substring str 0 2)))
        (cond ((equal prefix "\376\377") (setq index 2))
              ((equal prefix "\377\376") (setq index 2 little t)))))
    (with-temp-buffer
      (while (< (1+ index) size)
        (let* ((a (char-int (aref str index)))
               (b (char-int (aref str (1+ index))))
               (code (if little (+ (ash b 8) a) (+ (ash a 8) b))))
          (when high
            (if (<= #xdc00 code #xdfff)
                (setq code (+ #x10000 (ash (- high #xd800) 10) (- code #xdc00)))
              (insert (ucs-char #xfffd)))
            (setq high nil))
          (cond ((<= #xd800 code #xdbff) (setq high code))
                ((<= #xdc00 code #xdfff) (insert (ucs-char #xfffd)))
                (t (insert (or (ucs-char code) (ucs-char #xfffd))))))
        (setq index (+ index 2)))
      (when high (insert (ucs-char #xfffd)))
      (when (< index size) (insert (ucs-char #xfffd)))
      (buffer-string))))

(defun decode-coding-string (str coding-system)
  "Decode the octets of STR according to CODING-SYSTEM."
  (cond ((memq coding-system '(utf-16 utf-16le utf-16be))
         (coding--decode-utf16 str coding-system))
        ((eq coding-system 'utf-8-with-signature)
         (decode-coding-string (if (and (>= (length str) 3)
                                        (equal (substring str 0 3) "\357\273\277"))
                                   (substring str 3) str) 'utf-8))
        (t (with-string-as-buffer-contents
            str (decode-coding-region (point-min) (point-max) coding-system)))))

(defun encode-coding-string (str coding-system)
  "Encode STR as an octet string according to CODING-SYSTEM."
  (let ((bytes
         (cond ((memq coding-system '(utf-16 utf-16le utf-16be))
                (coding--encode-utf16 str coding-system))
               ((eq coding-system 'utf-8-with-signature)
                (concat "\357\273\277" (encode-coding-string str 'utf-8)))
               (t (with-string-as-buffer-contents
                   str (encode-coding-region (point-min) (point-max) coding-system))))))
    ;; Mule stores a non-ASCII byte as a character. Preserve the distinction
    ;; between a sequence of encoded octets and the corresponding text.
    (when (multibyte-string-p bytes) (put bytes 'encoded-octets t))
    bytes))

(defun string-to-multibyte (string)
  "Return STRING as text, preserving each octet's character value."
  (unless (stringp string) (signal 'wrong-type-argument (list 'stringp string)))
  (if (get string 'encoded-octets) (substring string 0) string))


;;;; Coding system accessors

(defun coding-system-mnemonic (coding-system)
  "Return the 'mnemonic property of CODING-SYSTEM."
  (coding-system-property coding-system 'mnemonic))

(defalias 'coding-system-docstring 'coding-system-doc-string)

(defun coding-system-eol-type (coding-system)
  "Return the 'eol-type property of CODING-SYSTEM."
  (coding-system-property coding-system 'eol-type))

(defun coding-system-eol-lf (coding-system)
  "Return the 'eol-lf property of CODING-SYSTEM."
  (coding-system-property coding-system 'eol-lf))

(defun coding-system-eol-crlf (coding-system)
  "Return the 'eol-crlf property of CODING-SYSTEM."
  (coding-system-property coding-system 'eol-crlf))

(defun coding-system-eol-cr (coding-system)
  "Return the 'eol-cr property of CODING-SYSTEM."
  (coding-system-property coding-system 'eol-cr))

(defun coding-system-post-read-conversion (coding-system)
  "Return the 'post-read-conversion property of CODING-SYSTEM."
  (coding-system-property coding-system 'post-read-conversion))

(defun coding-system-pre-write-conversion (coding-system)
  "Return the 'pre-write-conversion property of CODING-SYSTEM."
  (coding-system-property coding-system 'pre-write-conversion))

(defun coding-system-base (coding-system)
  "Return the canonical base name of CODING-SYSTEM, following aliases."
  (let* ((system (get-coding-system coding-system))
         (name (coding-system-name system))
         (text (symbol-name name))
         (end (and (coding-system-eol-type system)
                   (save-match-data
                     (string-match #r"-\(unix\|dos\|mac\)\'" text))))
         (prefix (and end (intern-soft (substring text 0 end))))
         (base (and prefix (find-coding-system prefix))))
    ;; A fixed-EOL coding can stand on its own. Only strip the suffix
    ;; when there is an actual parent with a link to this variant.
    (if (and base (or (eq system (coding-system-eol-lf base))
                      (eq system (coding-system-eol-crlf base))
                      (eq system (coding-system-eol-cr base))))
        (coding-system-name base)
      name)))

(defun coding-system-list (&optional base-only)
  "List coding systems, omitting subsidiary names for line endings.
With BASE-ONLY, omit aliases too. For completion including all line
endings use coding-system-names."
  (let (result)
    (dolist (name (coding-system-names))
      (when (eq (if base-only name (coding-system-name name))
                (coding-system-base name))
        (push name result)))
    (sort result #'string-lessp)))

;;;; Definitions of predefined coding systems

(make-coding-system
 'undecided 'undecided
 "Automatic conversion."
 '(mnemonic "Auto"))

;;; Make certain variables equivalent to coding-system aliases
(defun dontusethis-set-value-file-name-coding-system-handler (sym args fun harg handlers)
  (define-coding-system-alias 'file-name (or (car args) 'binary)))

(dontusethis-set-symbol-value-handler
 'file-name-coding-system
 'set-value
 'dontusethis-set-value-file-name-coding-system-handler)

(defun dontusethis-set-value-terminal-coding-system-handler (sym args fun harg handlers)
  (define-coding-system-alias 'terminal (or (car args) 'binary)))

(dontusethis-set-symbol-value-handler
 'terminal-coding-system
 'set-value
 'dontusethis-set-value-terminal-coding-system-handler)

(defun dontusethis-set-value-keyboard-coding-system-handler (sym args fun harg handlers)
  (define-coding-system-alias 'keyboard (or (car args) 'binary)))

(dontusethis-set-symbol-value-handler
 'keyboard-coding-system
 'set-value
 'dontusethis-set-value-keyboard-coding-system-handler)

(unless (boundp 'file-name-coding-system)
  (setq file-name-coding-system nil))

(when (not (featurep 'mule))
  ;; these are so that gnus and friends work when not mule
  (copy-coding-system 'undecided 'iso-8859-1)
  (copy-coding-system 'undecided 'iso-8859-2)
  (copy-coding-system 'undecided 'iso-8859-15)
  (copy-coding-system 'undecided 'emacs-internal)
  (define-coding-system-alias 'ctext 'binary))


;; compatibility for old XEmacsen (don't use it)
(copy-coding-system 'undecided 'automatic-conversion)

(make-compatible-variable 'enable-multibyte-characters "Unimplemented")

(define-obsolete-variable-alias
  'pathname-coding-system 'file-name-coding-system)

;;; coding.el ends here
