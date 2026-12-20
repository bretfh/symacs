;;; UTF-8 in the SXCL editor. GPL-3.0-or-later

;; Use the same character objects for files, clipboard and keyboard input.
;; Respect a preinstalled Mule Unicode implementation when present.
(unless (find-coding-system 'utf-8)
  (unless (fboundp 'install-ucs-fallback)
    (error "Rebuild the editor with cl-port/build --wayland for Unicode support"))
  (let ((pages (make-vector 8 nil)))
    (dotimes (i 8)
      (aset pages i
            (make-charset (intern (format "sxcl-ucs-%d" i)) "SXCL Unicode"
                          (list 'dimension 2 'columns 1 'chars 96 'final (+ 48 i)))))
    (install-ucs-fallback pages))
  (dotimes (code 256)
    (let ((c (int-to-char code)))
      (set-ucs-char code c)
      (set-char-ucs c code)))
  (make-coding-system 'utf-8 'utf-8 "Unicode (UTF-8)" '(mnemonic "UTF8"))
  (set-coding-category-system 'utf-8 'utf-8)
  (set-coding-priority-list '(iso-7 utf-8))
  (when (eq (default-value 'buffer-file-coding-system) 'iso-2022-8)
    (setq-default buffer-file-coding-system 'utf-8-unix)))

;; GNU Elisp reserves 128 non-Unicode codes for raw bytes. Give
;; them distinct Mule characters, even in a string containing Latin-1.
;; Index zero is the final non-byte code, used for regexp range bounds.
(unless lexical--raw-characters
  (let ((table (make-vector 129 nil)))
    (dotimes (page 2)
      (let* ((name (intern (format "sxcl-octets-%d" page)))
             (cs (or (find-charset name)
                     (make-charset name "SXCL raw octets"
                                   (list 'dimension 1 'columns 1 'chars 96 'final (+ 56 page))))))
        (dotimes (column (if (zerop page) 96 33))
          (let ((index (+ column (* page 96))) (ch (make-char cs (+ 32 column))))
            (aset table index ch)
            (puthash ch (+ #x3fff7f index) lexical--raw-codes)))))
    (setq lexical--raw-characters table)))

;; Include Unicode space separators in POSIX blank and space classes.
(setq regexp-horizontal-space
      (vconcat (mapcar #'ucs-char
                       '(#xa0 #x1680 #x2000 #x2001 #x2002 #x2003 #x2004 #x2005
                         #x2006 #x2007 #x2008 #x2009 #x200a #x202f #x205f #x3000))))

(defun find-composition-internal (position &optional limit string detail)
  "Find a composition at POSITION or toward LIMIT in STRING or the buffer.
Honor explicit composition properties before Unicode grapheme boundaries."
  (let* ((base (if string 0 (point-min)))
         (text (or string (buffer-substring (point-min) (point-max))))
         (at (- position base))
         (end (length text))
         (bound (if limit (- limit base) (1+ at)))
         (backward (< bound at))
         (start (if backward (max 0 bound) at))
         (stop (min end (if backward (1+ at) bound)))
         match)
    (unless (<= 0 at end)
      (signal 'args-out-of-range (list position base (+ base end))))
    (while (and (< start stop) (or backward (not match)))
      (let* ((prop (get-text-property start 'composition text))
             (left (if prop
                       (or (previous-single-property-change
                            (1+ start) 'composition text) 0)
                     start))
             (right (cond (prop (or (next-single-property-change
                                     start 'composition text) end))
                          ((fboundp 'string-grapheme-end)
                           (string-grapheme-end text start))
                          (t (1+ start)))))
        (when (or prop (> right (1+ start)))
          (setq match (list (+ base left) (+ base right) prop))
          (when detail
            (setq match (append match
                                (list (substring text left right) nil nil
                                      (string-width (substring text left right)))))))
        (setq start right)))
    match))

;; Read translated prompt strings only after the UTF-8 decoder exists.
(load (expand-file-name "mule-prompts.el" (file-name-directory load-file-name)) nil t)

;; The bidirectional formatting controls used in GNU's HTML renderer.
;; Other character names need a Unicode name database.  Allow a richer
;; implementation to supply char-from-name when available.
(unless (fboundp 'char-from-name)
  (defun char-from-name (name &optional ignore-case)
    "Return the character for a Unicode directional control NAME."
    (let ((code (cdr (assoc (if ignore-case (upcase name) name)
                            '(("LEFT-TO-RIGHT MARK" . #x200e)
                              ("RIGHT-TO-LEFT MARK" . #x200f)
                              ("ARABIC LETTER MARK" . #x061c)
                              ("LEFT-TO-RIGHT EMBEDDING" . #x202a)
                              ("RIGHT-TO-LEFT EMBEDDING" . #x202b)
                              ("POP DIRECTIONAL FORMATTING" . #x202c)
                              ("LEFT-TO-RIGHT OVERRIDE" . #x202d)
                              ("RIGHT-TO-LEFT OVERRIDE" . #x202e)
                              ("LEFT-TO-RIGHT ISOLATE" . #x2066)
                              ("RIGHT-TO-LEFT ISOLATE" . #x2067)
                              ("FIRST STRONG ISOLATE" . #x2068)
                              ("POP DIRECTIONAL ISOLATE" . #x2069))))))
      (and code (ucs-char code)))))
