;; SXCL    /    One buffer, two Lisps
;;
;; 1   Change 6 to 8. Put point after the last ) and
;;     type C-c C-e. Try C-u C-c C-e for bytecode.

(let ((n 6))
  (values (* n 7) (/ n 4) (current-buffer)))

;; C-x o picks the results. Press g to read the edited
;; form again. RET on row 3 inspects this very buffer.
;; Back here, C-c C-e works after each example below.

;; 2   A marker survives two edits and a collection.
;;     The temporary buffer goes away when we return.

(with-temp-buffer
  (insert "abc")
  (let ((m (point-marker)))
    (goto-char (point-min))
    (insert "XY")
    (elisp:garbage-collect)
    (values (buffer-string) (marker-position m)
            (eq (marker-buffer m) (current-buffer)))))

;; 3   The Elisp caller takes the first value.
;;     SXCL gets both. They call the same closure.

(let ((n 39))
  (let ((tick (lambda () (values (incf n) (/ n 2)))))
    (values (elisp:funcall tick)
            (multiple-value-list (funcall tick))
            n)))

;; 4   Read what the compiler gets. Compare the hidden
;;     result slot here with nil in the Elisp macro.
;;     These two forms use private compiler functions.

(elisp:lexical--finish
 (elisp:sxcl--collect '(values 42 3/2) nil))

(elisp:macroexpand '(sxcl (values 42 3/2)))

;; 5   C-M-x inside the definition installs a command.
;;     M-x tour-here, then change its text and repeat.

(defun tour-here ()
  (interactive)
  (message "Point is %d in %s" (point) (buffer-name)))

;; Source to visit with C-x C-f in runtime/
;; sxcl-source.el    sxcl--top-level
;; sxcl.el           sxcl--collect and sxcl--emit-form
;; ../src/eval.c     funcall_sxcl_closure
;; native.el         sxcl-values-render
