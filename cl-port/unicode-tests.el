;;; unicode-tests.el --- Supplementary characters in live editor storage
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-check-unicode (ok description)
  (unless ok (error "Unicode check failed %S" description)))

;; One fallback per keymap. Keep modified keys free and let modes
;; suppress or override either the whole class or individual characters.
(dolist (code '(339 #x4e2d #x1f642))
  (let* ((char (ucs-char code))
         (key (vector (character-to-event (list char))))
         (map (make-sparse-keymap)))
    (sxcl-check-unicode (eq (key-binding key) 'self-insert-command) code)
    (define-key map 'unicode-character 'ignore)
    (sxcl-check-unicode (eq (lookup-key map key) 'ignore) 'fallback)
    (sxcl-check-unicode (null (lookup-key map (vector (list 'meta char)))) 'meta)
    (define-key map key 'forward-char)
    (sxcl-check-unicode (eq (lookup-key map key) 'forward-char) 'override)
    (let ((suppressed (make-sparse-keymap)))
      (suppress-keymap suppressed)
      (sxcl-check-unicode (eq (lookup-key suppressed key) 'undefined) 'suppressed))))

;; Check the first and last position of every bank, including transitions
;; at 64 columns and 4096 characters. Several codes share the low 18 bits.
(let* ((codes '(#x10000 #x1003f #x10040 #x10fff #x11000 #x1f642
                #x4ffff #x50000 #x8ffff #x90000 #xcffff #xd0000 #x10ffff))
       (chars (mapcar 'ucs-char codes))
       (text (apply 'string chars))
       (table (make-char-table 'generic)))
  (let ((mixed (concat "a" text "bc")))
    (sxcl-check-unicode
     (equal (reverse mixed) (concat "cb" (apply 'string (reverse chars)) "a")) 'reverse)
    (sxcl-check-unicode (equal (nreverse (reverse mixed)) mixed) 'nreverse))
  (dolist (ch chars)
    (sxcl-check-unicode (eq ch (apply 'make-char (split-char ch))) (split-char ch))
    (put-char-table ch (char-ucs ch) table))
  (let ((copy (copy-char-table table)) (seen nil))
    (put-char-table (car chars) 'changed table)
    (garbage-collect)
    (map-char-table (lambda (key value)
                      (when (integerp value)
                        (sxcl-check-unicode (= value (char-ucs key)) key)
                        (push value seen))
                      nil) copy)
    (sxcl-check-unicode (equal codes (sort seen '<)) 'map)
    (sxcl-check-unicode (equal codes (mapcar (lambda (ch) (get-char-table ch copy)) chars))
                        'copy))
  (require 'ccl)
  (register-ccl-program
   'sxcl-unicode-identity
   (ccl-compile '(1 ((loop (read-multibyte-character r0 r1)
                           (write-multibyte-character r0 r1) (repeat))))))
  (sxcl-check-unicode
   (equal text (ccl-execute-on-string 'sxcl-unicode-identity (make-vector 9 0) text))
   'ccl-identity)
  (with-temp-buffer
    (insert "a" text "z")
    (goto-char 2)
    (dolist (ch chars)
      (sxcl-check-unicode (eq (char-after) ch) (point))
      (forward-char 1))
    (backward-char (length chars))
    (sxcl-check-unicode (= 2 (point)) 'backward)
    (sxcl-check-unicode (search-forward text nil t) 'literal-search)
    (goto-char 1)
    (sxcl-check-unicode (re-search-forward (concat "[" (string (car (last chars))) "]") nil t)
                        'regex-search)
    (goto-char 1)
    (sxcl-check-unicode
     (and (re-search-forward (concat "[" (string (ucs-char #x4ffff)) "-"
                                     (string (ucs-char #x90000)) "]+") nil t)
          (equal (match-string 0) (apply 'string (subseq chars 6 10))))
     'regex-bank-boundaries)
    (delete-region 2 (+ 2 (length chars)))
    (sxcl-check-unicode (equal (buffer-string) "az") 'edit))
  (let ((syntax (copy-syntax-table)))
    (modify-syntax-entry (cons (ucs-char #x4ffbf) (ucs-char #x50040)) "w" syntax)
    (modify-syntax-entry (ucs-char #x50000) "." syntax)
    (dolist (code '(#x4ffbf #x4ffc0 #x4ffff #x50001 #x5003f #x50040))
      (sxcl-check-unicode (eq ?w (char-syntax (ucs-char code) syntax)) code))
    (sxcl-check-unicode (eq ?. (char-syntax (ucs-char #x50000) syntax)) 'singleton))
  (sxcl-check-unicode
   (equal (mapcar 'char-to-int (encode-coding-string
                                (string (ucs-char #x10000) (ucs-char #x10ffff)) 'utf-8-unix))
          '(240 144 128 128 244 143 191 191)) 'utf8-endpoints))

;; Retain more than the former 8192 distinct characters at once. Misalign
;; the four-byte characters with the stream buffer boundary on purpose.
(let ((text (make-string 16384 (ucs-char #x10000))))
  (dotimes (i (length text))
    (aset text i (ucs-char (+ #x10000 i))))
  (setq text (concat "x" text "z"))
  (garbage-collect)
  (sxcl-check-unicode (equal text (decode-coding-string
                                  (encode-coding-string text 'utf-8-unix) 'utf-8-unix))
                      'stream-boundaries))
(let* ((combining (make-string 48 (ucs-char #x301)))
       (joined (string (ucs-char #x1f469) (ucs-char #x200d) (ucs-char #x1f4bb)))
       (text (concat "a" combining joined "z")))
  (sxcl-check-unicode (= 49 (string-grapheme-end text 0)) 'long-cluster)
  (sxcl-check-unicode (= 52 (string-grapheme-end text 49)) 'joined-emoji)
  (sxcl-check-unicode (equal (substring text 49 52) joined) 'joined-offset)
  (dolist (coding '(utf-16 utf-16be utf-16le utf-8-with-signature))
    (let ((encoded (encode-coding-string text coding)))
      (sxcl-check-unicode (not (multibyte-string-p encoded)) (list coding 'octets))
      (sxcl-check-unicode (equal text (decode-coding-string encoded coding)) coding)))
  (sxcl-check-unicode (equal (decode-coding-string "\377\376a\000" 'utf-16) "a")
                      'little-endian-signature)
  (sxcl-check-unicode (string-match "[[:blank:]]" (string (ucs-char #x2003)))
                      'em-space)
  (with-temp-buffer
    (insert "abc")
    (narrow-to-region 2 3)
    (sxcl-check-unicode (equal (buffer-hash) "a9993e364706816aba3e25717850c26c9cd0d89d")
                        'hash-widened)
    (widen)
    (insert (make-string 5000 ?x) text)
    (let ((before (buffer-hash)))
      (goto-char 2)
      (insert joined)
      (sxcl-check-unicode (not (equal before (buffer-hash))) 'changed)
      (delete-region 2 5)
      (sxcl-check-unicode (equal before (buffer-hash)) 'hash-gap))))

(princ "Supplementary character tables, syntax, buffer edits and UTF-8 passed\n")
