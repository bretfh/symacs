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
