;; SXCL   /   How does a buffer acquire a method?
;; C-c C-e evaluates the form before point.
;; C-u C-c C-e compiles it first. C-M-x installs an edit.

(defmethod tower-name ((b buffer))
  (values (buffer-name b) b))

(tower-name (current-buffer))

;; Elisp calls the same generic and gets the primary result.
(elisp:funcall #'tower-name (current-buffer))

;; The macro itself lives in methods.lisp.
(macroexpand-1
 '(defmethod tower-name ((b buffer))
    (values (buffer-name b) b)))

;; The editor still lowers a call through the Elisp bootstrap.
(elisp:lexical--finish
 (elisp:sxcl--collect '(tower-name (current-buffer)) nil))

;; A record created by Elisp carries a tag and shares its fields with SXCL.
;; Evaluate the method first. The next form returns tower-note, 42 and T.
(defmethod tower-name ((note elisp:record))
  (incf (aref note 1))
  (values (elisp:type-of note) (aref note 1) (elisp:recordp note)))

(tower-name (elisp:record 'tower-note 41))
