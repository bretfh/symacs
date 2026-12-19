;;; sxcl-source.el --- Top-level evaluation and definition metadata
;; SPDX-License-Identifier: GPL-3.0-or-later

;; A weak key follows the lifetime of the callable, even if its name is
;; rebound. Storing the name's former function here would retain its captures.
(defvar sxcl--definitions (make-hash-table :test 'eq :weakness 'key))
(defvar sxcl--origin nil)
(defvar sxcl--class-source nil)

(defun sxcl-definition (object)
  "Return (PARAMETERS MARKER FILE POSITION [CLASS]) for an SXCL definition.
For a symbol, prefer its callable definition to a class with the same name.
A generated accessor points at the DEFCLASS form that created it."
  (if (symbolp object)
      (or (gethash (or (get object 'sxcl-macro)
                       (and (fboundp object) (indirect-function object)))
                   sxcl--definitions)
          (gethash (get object 'sxcl-class) sxcl--definitions))
    (gethash object sxcl--definitions)))

(defun sxcl--remember-definition (fn params)
  (puthash fn (cons params (if (and sxcl--origin sxcl--class-source)
                               (append sxcl--origin (list sxcl--class-source))
                             sxcl--origin))
           sxcl--definitions))

(defun sxcl--top-level-body (sxcl-forms sxcl-scope sxcl-mode)
  ;; Install definitions before expanding the next sibling.
  (let ((sxcl-result '(nil)))
    (dolist (sxcl-item sxcl-forms)
      (setq sxcl-result (sxcl--top-level sxcl-item sxcl-scope sxcl-mode)))
    sxcl-result))

(defun sxcl--top-level (sxcl-form sxcl-scope sxcl-mode)
  "Process a resolved form in :eval, :bytecode, :file or :both mode."
  (let* ((sxcl--class-source (if (eq (car-safe sxcl-form)
                                    (car (sxcl--exported sxcl--cl "defclass")))
                                 (cadr sxcl-form) sxcl--class-source))
         (sxcl-form (sxcl--expand sxcl-form sxcl-scope))
         (sxcl-head (car-safe sxcl-form)))
    (cond
     ((eq sxcl-head 'progn)
      (sxcl--top-level-body (cdr sxcl-form) sxcl-scope sxcl-mode))
     ((memq sxcl-head '(macrolet symbol-macrolet locally))
      (let ((local (sxcl--local-body sxcl-form sxcl-scope)))
        (sxcl--top-level-body (cdr local) (car local) sxcl-mode)))
     ((eq sxcl-head 'eval-when)
      (let ((sxcl-next (sxcl--eval-when-mode sxcl-form sxcl-mode)))
        (if sxcl-next
            (sxcl--top-level-body (cddr sxcl-form) sxcl-scope sxcl-next)
          '(nil))))
     (t
      (let ((sxcl-code (lexical--finish (sxcl--collect sxcl-form sxcl-scope))))
        (cond ((eq sxcl-mode :eval) (eval sxcl-code))
              ((eq sxcl-mode :bytecode) (funcall (byte-compile (list 'lambda nil sxcl-code))))
              (t (sxcl--compile-unit sxcl-form sxcl-code sxcl-mode))))))))

(defun sxcl-eval-values (sxcl-form &optional sxcl-compile sxcl--origin)
  "Resolve raw SXCL-FORM in *package* and return all values as a list.
With SXCL-COMPILE, run the byte compiler before executing the form."
  (let* ((sxcl--class-source nil)
         (seen (make-hash-table :test 'eq))
         (resolved (sxcl--map-symbols sxcl-form 'sxcl--read-symbol seen))
         (sxcl--debug-sites (and sxcl--debug-build sxcl--read-positions
                                 (sxcl--resolve-sites seen sxcl-form sxcl--origin)))
         (sxcl--read-positions nil))
    (sxcl--top-level resolved nil (if sxcl-compile :bytecode :eval))))

(defun sxcl--read-next ()
  "Read one (POSITION . FORM) from this buffer, or nil at a clean EOF."
  (let ((sxcl--read-buffer (current-buffer)))
    (when (sxcl--skip-space)
      (cons (point) (read (current-buffer))))))

(defun sxcl--read-substring (text errorp eof-value start end preserve)
  "Read one SXCL object and return (OBJECT . NEXT-INDEX) to READ-FROM-STRING."
  (unless (and (stringp text) (natnump start) (natnump end)
               (<= start end) (<= end (length text)))
    (error "Invalid SXCL input string or bounds: %S %S %S" text start end))
  (let (entry next)
    (with-temp-buffer
      (insert (substring text start end))
      (goto-char (point-min))
      (setq entry (sxcl--read-next))
      (unless (or preserve (eobp) (> (char-after) 32)) (forward-char))
      (setq next (+ start (- (point) (point-min)))))
    ;; Resolve in the caller's package, which may be buffer-local.
    (cons (cond (entry (sxcl--resolve-form (cdr entry)))
                (errorp (signal 'end-of-file nil))
                (t eof-value))
          next)))

(defun sxcl--read-forms (text &optional positions)
  ;; Read a snapshot before any code can edit the source or change buffers.
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let (entry forms)
      (condition-case err
          (while (setq entry (sxcl--read-next))
            (push (if positions entry (cdr entry)) forms))
        (error (error "SXCL reader, line %d: %s" (line-number)
                      (error-message-string err))))
      (nreverse forms))))

(defun sxcl--origin-at (source pos)
  (cond ((bufferp source)
         (save-excursion
           (set-buffer source)
           (list (copy-marker pos t) buffer-file-name pos)))
        ((stringp source) (list nil source pos))))

(defun sxcl-eval-string (sxcl-text &optional sxcl-compile sxcl-source sxcl-start)
  "Evaluate forms in SXCL-TEXT in order. Return the last list of values.
SXCL-SOURCE can be a filename or a live buffer starting at position SXCL-START."
  (let* ((sxcl--read-positions (when sxcl--debug-build (make-hash-table :test 'eq)))
         (sxcl-forms (sxcl--read-forms sxcl-text t)) sxcl-results)
    ;; Anchor locations before executing code that might edit the source.
    (dolist (entry sxcl-forms)
      (setcar entry (sxcl--origin-at sxcl-source (+ (1- (or sxcl-start 1)) (car entry)))))
    (while sxcl-forms
      (let ((sxcl-entry (pop sxcl-forms)))
        (setq sxcl-results (sxcl-eval-values (cdr sxcl-entry) sxcl-compile (car sxcl-entry)))))
    sxcl-results))

(defun sxcl-load-file (file &optional compilep)
  "Load SXCL source or a .sxclc file. A prefix compiles source in memory."
  (interactive "fLoad SXCL file: \nP")
  (let ((file (expand-file-name file)) (*package* *package*))
    (if (sxcl--compiled-file-p file)
        (sxcl-load-compiled-file file)
      (sxcl-eval-string
       (with-temp-buffer (insert-file-contents file) (buffer-string))
       compilep file))))

(defun sxcl--source-operator (form)
  ;; Inspect spelling before package resolution. Navigation must not
  ;; evaluate top-level forms or require every package in the file.
  (let ((op (car-safe form)))
    (when (symbolp op)
      (let ((name (downcase (symbol-name op))))
        (if (string-match "^cl:" name) (substring name 3) name)))))

(defun sxcl--select-source-package (position)
  "Select the last literal IN-PACKAGE before POSITION and return the last form.
An unfinished surrounding definition is normal when evaluating a subform."
  (when (eq major-mode 'sxcl-mode)
    (save-excursion
      (save-restriction
        (narrow-to-region (point-min) position)
        (goto-char (point-min))
        (let (entry last selected)
          (condition-case nil
              (while (setq entry (sxcl--read-next))
                (setq last entry)
                (when (equal (sxcl--source-operator (cdr entry)) "in-package")
                  (setq selected (nth 2 entry))))
            (end-of-file (setq last nil)))
          (when selected (setq *package* (sxcl--package selected)))
          last)))))

(defun sxcl--read-nearby (definition)
  (save-excursion
    (when definition
      (unless (and (bolp) (looking-at "(")) (beginning-of-defun)))
    (let ((last (sxcl--select-source-package (point))))
      (unless (or definition last)
        (forward-sexp -1)
        (when (and (looking-at "(") (eq (char-before) ?#)) (backward-char)))
      (let ((entry (if (and last (not definition)) last (sxcl--read-next))))
        (unless entry (error "No SXCL form at point"))
        (cons (sxcl--origin-at (current-buffer) (car entry)) (cdr entry))))))

(defun sxcl--eval-nearby (definition compilep)
  (let* ((sxcl--read-positions (when sxcl--debug-build (make-hash-table :test 'eq)))
         (sxcl-entry (sxcl--read-nearby definition)))
    (sxcl-eval-values (cdr sxcl-entry) compilep (car sxcl-entry))))

(defun sxcl--source-defines-p (raw name)
  ;; Never intern every private name or allocate setters while browsing.
  (let* ((setter (get name 'sxcl-accessor))
         (target (if setter (and (equal (sxcl--source-operator raw) "setf") (cadr raw)) raw)))
    (when (and target (symbolp target))
      (let* ((spelling (downcase (symbol-name target)))
             (colon (string-match ":" spelling))
             (package (if colon (sxcl-find-package (substring spelling 0 colon)) *package*))
             (key (if colon (substring spelling (+ colon (if (string-match "::" spelling) 2 1)))
                    spelling)))
        (and package (eq (or setter name) (car (sxcl--lookup-symbol key package))))))))

(defun sxcl--source-definitions (name)
  "Find positions defining NAME in the accessible top-level forms.
Descend only through forms whose bodies are processed at top level."
  (let (entry positions)
    ;; An incomplete form at the end of a live buffer is expected.
    (while (setq entry (condition-case nil (sxcl--read-next) (end-of-file nil)))
      (let* ((form (cdr entry)) (op (sxcl--source-operator form)))
        (cond
         ((equal op "in-package") (setq *package* (sxcl-find-package (cadr form))))
         ((member op '("progn" "locally" "macrolet" "symbol-macrolet" "eval-when"))
          (save-excursion
            (save-restriction
              (narrow-to-region (1+ (car entry)) (1- (point)))
              (goto-char (point-min))
              (sxcl--read-next)
              (unless (member op '("progn" "locally")) (sxcl--read-next))
              (setq positions (nconc (sxcl--source-definitions name) positions)))))
         ((and *package* (member op '("defun" "defmacro" "defclass" "define-condition" "deftype" "defgeneric" "defmethod")))
          (when (sxcl--source-defines-p (cadr form) name)
            (push (car entry) positions))))))
    positions))

(defun sxcl--definition-position (name saved)
  "Prefer the recorded location, then the closest matching definition."
  (save-match-data
    (save-excursion
      (goto-char (point-min))
      (let ((*package* sxcl--user) best)
        (dolist (pos (sxcl--source-definitions name))
          (when (or (not best) (< (abs (- saved pos)) (abs (- saved best))))
            (setq best pos)))
        (or best (error "Definition of %s has changed" name))))))

(defun sxcl--read-definition ()
  (sxcl--select-source-package (point))
  (or (ignore-errors
        (save-excursion
          (skip-syntax-backward "w_")
          (let ((name (sxcl--read-symbol (read (current-buffer)))))
            (and (sxcl-definition name) name))))
      (ignore-errors
        (let ((name (sxcl--read-symbol (function-called-at-point))))
          (and name (sxcl-definition name) name)))
      (sxcl--read-symbol (intern (read-string "SXCL definition: ")))))

(provide 'sxcl-source)
