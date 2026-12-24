;;;; workspace.lisp --- Live evaluation in an SXEmacs buffer
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; History lives in the CL value cells. The arithmetic function cells
;; stay callable even when the previous value was a live editor object.
(defvar - nil)
(defvar + nil)
(defvar ++ nil)
(defvar +++ nil)
(defvar * nil)
(defvar ** nil)
(defvar *** nil)
(defvar / nil)
(defvar // nil)
(defvar /// nil)

(defun sxcl--workspace-form (form mode)
  "Evaluate one resolved editor input. Commit history only on return."
  (let* ((- form)
         (results (sxcl--top-level form nil mode)))
    (setq +++ ++ ++ + + form
          *** ** ** * * (car results)
          /// // // / / results)
    results))

(defun sxcl--display-string (object)
  (let ((*print-length* 12) (*print-level* 5) (print-escape-newlines t))
    (declare (special print-escape-newlines))
    (sxcl-prin1-to-string object)))

(defun sxcl-format-values (results)
  (let ((print-escape-newlines t))
    (declare (special print-escape-newlines))
    (if results
        (mapconcat (if noninteractive #'sxcl-prin1-to-string #'sxcl--display-string)
                   results "  ")
      "(no values)")))

(defun sxcl-eval-expression (text)
  "Read SXCL forms in the minibuffer and display the last values."
  (interactive "sSXCL> ")
  (handler-bind ((error #'sxcl--workspace-error))
    (message "%s" (sxcl-format-values (sxcl-eval-string text nil nil nil t)))))

(defun sxcl-eval-last-sexp (&optional compilep)
  "Evaluate the preceding form. With a prefix argument, byte-compile it."
  (interactive "P")
  (handler-bind ((error #'sxcl--debug-error))
    (message "%s" (sxcl-format-values
                   (sxcl--eval-nearby nil compilep)))))

(defun sxcl-macroexpand-last-sexp (&optional once)
  "Show the preceding form's outer macro expansion. A prefix takes one step."
  (interactive "P")
  (let ((form (sxcl--resolve-form (cadr (sxcl--read-nearby nil)))))
    (multiple-value-bind (result expanded)
        (if once (macroexpand-1 form) (macroexpand form))
      (message "%s" (if expanded (sxcl-prin1-to-string result) "No outer macro"))
      (values result expanded))))

(defun sxcl-eval-print-last-sexp ()
  "Evaluate the preceding form and insert its values as a comment."
  (interactive)
  (let* ((where (point-marker))
         (text (handler-bind ((error #'sxcl--debug-error))
                 (sxcl-format-values (sxcl--eval-nearby nil nil)))))
    (when (marker-buffer where)
      (with-current-buffer (marker-buffer where)
        (goto-char where)
        (insert #E"\n;; => " text #E"\n")))))

(defun sxcl-eval-defun (&optional compilep)
  "Evaluate the enclosing definition. A prefix argument compiles it."
  (interactive "P")
  (message "%s" (sxcl-format-values
                 (sxcl--eval-nearby t compilep))))

(defun sxcl-eval-buffer (&optional compilep)
  "Evaluate the current buffer sequentially. A prefix compiles each form."
  (interactive "P")
  (message "%s" (sxcl-format-values (sxcl-eval-string (buffer-string) compilep (current-buffer) (point-min) t))))

(defun sxcl-eval-region (start end)
  "Evaluate all SXCL forms in the region."
  (interactive "r")
  (message "%s" (sxcl-format-values
                 (sxcl-eval-string (buffer-substring start end) nil (current-buffer) start t))))

(defvar sxcl-definition-history nil "Locations visited by sxcl-find-definition.")

(defun sxcl-find-definition (&optional name object)
  "Visit an SXCL definition, using the name at point when possible."
  (interactive)
  (let* ((sym (or name (sxcl--read-definition)))
         (info (sxcl-definition (or object sym)))
         (source-name (or (nth 4 info) sym))
         (marker (nth 1 info))
         (file (nth 2 info))
         (where (point-marker))
         (target (if (and marker (marker-buffer marker))
                     (marker-buffer marker)
                   (when file (find-file-noselect file)))))
    (unless target (error "No live SXCL source for %s" sym))
    (let ((pos (if (and marker (marker-buffer marker))
                   (marker-position marker)
                 (nth 3 info))))
      (with-current-buffer target
        (setq pos (sxcl--definition-position source-name pos)))
      (push where sxcl-definition-history)
      (switch-to-buffer target)
      (goto-char pos))))

(defun sxcl-pop-definition ()
  "Return to the previous live SXCL source location."
  (interactive)
  (while sxcl-definition-history
    (let ((where (car sxcl-definition-history)))
      (setq sxcl-definition-history (cdr sxcl-definition-history))
      (when (marker-buffer where)
        (switch-to-buffer (marker-buffer where))
        (goto-char where)
        (when (eq major-mode 'sxcl-inspector-mode)
          (sxcl-inspector-refresh))
        (return-from sxcl-pop-definition (point)))))
  (error "No earlier SXCL source location"))

(defvar sxcl-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-name map 'sxcl-mode-map)
    (set-keymap-parents map (list emacs-lisp-mode-map))
    (define-key map #E"\C-j" 'sxcl-eval-print-last-sexp)
    (define-key map #E"\C-x\C-e" 'sxcl-eval-last-sexp)
    (define-key map #E"\e\C-x" 'sxcl-eval-defun)
    (define-key map #E"\C-c\C-k" 'sxcl-eval-buffer)
    (define-key map #E"\C-c\C-r" 'sxcl-eval-region)
    (define-key map #E"\C-c\C-d" 'sxcl-debug-defun)
    (define-key map #E"\C-c\C-b" 'sxcl-debug-buffer)
    (define-key map #E"\C-c\C-i" 'sxcl-inspect-last-sexp)
    (define-key map #E"\C-c\C-m" 'sxcl-macroexpand-last-sexp)
    (define-key map #E"\e." 'sxcl-find-definition)
    (define-key map #E"\e," 'sxcl-pop-definition)
    (define-key map #E"\e:" 'sxcl-eval-expression)
    map))

(defun sxcl-mode ()
  "Edit Common Lisp source. C-j prints values and C-x C-e echoes them."
  (interactive)
  (kill-all-local-variables)
  ;; Read the inherited values in this buffer before installing local
  ;; bindings. A preceding debugger frame may have used another package.
  (let ((home *package*) (table (copy-readtable)))
    (set (make-local-variable '*package*) home)
    (set (make-local-variable '*readtable*) table))
  (use-local-map sxcl-mode-map)
  (setq major-mode 'sxcl-mode mode-name "Common Lisp")
  (set-syntax-table emacs-lisp-mode-syntax-table)
  (lisp-mode-variables nil)
  (run-hooks 'sxcl-mode-hook))

(dolist (pattern '("\\.lisp\\'" "\\.sxcl\\'"))
  (push (cons pattern 'sxcl-mode) auto-mode-alist))

(defun sxcl-scratch ()
  "Open a Lisp scratch buffer without evaluating or replacing its contents."
  (interactive)
  (switch-to-buffer (get-buffer-create "*SXCL*"))
  (unless (eq major-mode 'sxcl-mode) (sxcl-mode)))

(defun ed (&optional target)
  "Open scratch, a file, or the live definition of a function name."
  (cond ((null target) (sxcl-scratch))
        ((or (stringp target) (pathnamep target))
         (switch-to-buffer (find-file-noselect (namestring target))))
        (t (sxcl-find-definition (sxcl--function-name target))))
  (values))
