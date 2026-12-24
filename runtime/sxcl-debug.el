;;; sxcl-debug.el --- Opt-in lexical debugging for SXCL
;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar sxcl--debug-build nil)
(defvar sxcl--debug-body nil)
(defvar sxcl--debug-stack nil)
(defvar sxcl--debug-sites nil)
(defvar sxcl--step-state nil)
(defvar sxcl--active-sites nil)

(defun sxcl--resolve-sites (seen raw origin)
  ;; The package resolver copies the graph. Match by identity using the
  ;; resolver's own table, never by a textual search for the form.
  (let ((base (gethash raw sxcl--read-positions))
        (marker (car origin)) (file (nth 1 origin))
        (sites (make-hash-table :test 'eq))
        (print-level 3) (print-length 6) (print-escape-newlines t))
    (when base
      (maphash
       (lambda (source resolved)
         (let ((pos (gethash source sxcl--read-positions)))
           (when pos
             (let* ((offset (- pos base))
                    (location
                     (cond ((and marker (marker-buffer marker))
                            (sxcl--origin-at (marker-buffer marker)
                                             (+ (marker-position marker) offset)))
                           (file (sxcl--origin-at file (+ (nth 2 origin) offset))))))
               (puthash resolved (cons (prin1-to-string source) location) sites)))))
       seen))
    sites))

(defun sxcl--step-sites (form sites)
  ;; Only source expressions are stepping sites. Avoid cycles in quoted
  ;; data and shared reader structures.
  (when (and (consp form) (not (gethash form sites)))
    (puthash form (cons (prin1-to-string form) nil) sites)
    (unless (eq (car form) 'quote)
      (dolist (part form)
        (when (consp part) (sxcl--step-sites part sites))))))

(defun sxcl--emit-step (form slot scope)
  ;; Lower the form in its original lexical environment. A fresh frame
  ;; lets the UI inspect captures even when the caller was built normally.
  (let ((sxcl--debug-build t)
        (sxcl--debug-sites (if sxcl--debug-sites (copy-hash-table sxcl--debug-sites)
                             (make-hash-table :test 'eq)))
        (print-circle t) (print-level 3) (print-length 6))
    (sxcl--step-sites form sxcl--debug-sites)
    (list 'let '((sxcl--step-state
                  (list (and (or sxcl--debug-driver (not noninteractive)) '(:into)))))
          (sxcl--emit (list (list 'lambda nil form)) slot scope))))

(defun sxcl--at-site (site)
  (let ((frame (copy-sequence (car sxcl--debug-stack))))
    (aset frame 7 site)
    (cons frame (cdr sxcl--debug-stack))))

(defun sxcl--step-if-requested ()
  ;; Compare live activations, not printed names or source positions. In
  ;; a loop the next visit to the same form must count as a new stop.
  (let ((request (car sxcl--step-state)))
    (when (and request (not sxcl--debug-frames)
               (cond ((eq (car request) :over)
                      (not (memq (cdr request) sxcl--active-sites)))
                     ((eq (car request) :out)
                      (let ((frames sxcl--debug-stack))
                        (while (and frames (not (eq (cdr request) (aref (car frames) 4))))
                          (setq frames (cdr frames)))
                        (null frames)))
                     (t t)))
      (setcar sxcl--step-state nil)
      (sxcl-break "Step"))))

;; Emit references to the very same cells used by lexical reads and
;; writes. Capture decisions have to precede sxcl--bind's lowering pass.
(defun sxcl--debug-scope (scope code)
  (let (seen functions syntax private bindings)
    ;; Keep the nearest lexical definitions in each namespace. FLET and
    ;; LABELS point at private cells. MACROLET has a ready expander.
    (dolist (entry scope)
      (let ((name (car entry)))
        (cond
         ((eq (car-safe name) 'function)
          (unless (memq (cdr name) functions)
            (push (cdr name) functions)
            (push entry syntax)
            (when (symbolp (cdr entry)) (push (cdr entry) private))))
         ((and name (symbolp name) (not (memq name seen)))
          (push name seen)
          (when (eq (car-safe (cdr entry)) sxcl--symbol-expansion)
            (push entry syntax)
            ;; A WITH-SLOTS expansion may refer to the private variable
            ;; that holds its instance. Don't evaluate the place here.
            (sxcl--map-symbols
             (cddr entry) (lambda (sym) (when (and sym (not (sxcl-symbol-package sym)))
                                        (push sym private)) sym)
             (make-hash-table :test 'eq)))))))
    (dolist (name seen)
      (when (and (or (memq name private) (sxcl-symbol-package name))
                 (not (sxcl--symbol-macro name scope)))
        (let ((loc (lexical--lookup name scope)))
          (when loc
            (setcar (car loc) 'captured)
            (setcdr (car loc) t)
            (push (list 'cons (list 'quote name) (cdr loc)) bindings)))))
    (list 'let (list (list 'sxcl--debug-stack
                           (list 'sxcl--with-locals (cons 'list bindings)
                                 (list 'quote syntax))))
          code)))

(defun sxcl--debug-wrap (name global args slot code)
  ;; Save supplied arguments before optional/keyword defaults and lexical
  ;; boxing. Retrying never re-evaluates the caller's argument expressions.
  (let (required)
    (while (and args (not (eq (car args) '&rest)))
      (push (pop args) required))
    (let ((actual (cons 'list (nreverse required))))
      (when args (setq actual (list 'append actual (list 'copy-sequence (cadr args)))))
      (list 'sxcl--debug-call (list 'quote name) (list 'quote global)
            (list 'quote *package*) actual slot
            (list 'function (list 'lambda nil code))))))

;; Frame = [display-name global-name package arguments exit-tag locals syntax site].
;; Each LET dynamically replaces the top view until its body exits.
(defun sxcl--with-locals (bindings syntax)
  (let ((frame (copy-sequence (car sxcl--debug-stack))))
    (aset frame 5 bindings)
    (aset frame 6 syntax)
    (cons frame (cdr sxcl--debug-stack))))

;; Keep debugger internals out of user special variables. SXEmacs Elisp
;; has dynamic scope, so even the formal arguments of these helpers matter.
(defvar sxcl--retry-target nil)

(defun sxcl--debug-call (sxcl-name sxcl-global sxcl-package sxcl-args sxcl-slot sxcl-thunk)
  (let* ((sxcl--step-state (or sxcl--step-state (list nil)))
         (sxcl-tag (make-symbol "sxcl-frame"))
         (sxcl-exit (if (and sxcl-global (eq sxcl-global (car sxcl--retry-target)))
                        (cdr sxcl--retry-target) sxcl-tag))
         (sxcl-frame (vector sxcl-name sxcl-global sxcl-package sxcl-args sxcl-exit nil nil nil))
         (sxcl-answer
          (catch sxcl-tag
            (let ((sxcl--debug-stack (cons sxcl-frame sxcl--debug-stack))
                  (sxcl--retry-target nil))
              (cons :normal (funcall sxcl-thunk))))))
    ;; Retry in a loop. A second failure in the replacement call transfers
    ;; here again, so repeatedly fixing a definition won't grow the stack.
    (while (eq (car sxcl-answer) :retry)
      (sxcl--values sxcl-slot nil)
      (setq sxcl-answer
            (catch sxcl-tag
              (let ((sxcl--retry-target (cons sxcl-global sxcl-tag)))
                (cons :normal (apply 'sxcl--invoke sxcl-slot sxcl-global sxcl-args))))))
    (if (eq (car sxcl-answer) :return)
        (apply 'sxcl--values sxcl-slot (cdr sxcl-answer))
      (cdr sxcl-answer))))

(defun sxcl--eval-in-frame (sxcl-frame sxcl-text sxcl-buffer)
  "Evaluate SXCL-TEXT with the selected frame's package and live cells."
  (unless (buffer-live-p sxcl-buffer) (error "The signalling buffer was killed"))
  (save-excursion
    (set-buffer sxcl-buffer)
    (let ((*package* (aref sxcl-frame 2)) (*readtable* *readtable*) (sxcl--debug-build nil)
          ;; A breakpoint can interrupt byte compilation. Reader callbacks
          ;; defined by an evaluated expression must stay interpretable.
          (sxcl--compiling nil) (sxcl--frame-locals nil)
          (sxcl--origin nil) (sxcl--class-source nil)
          (sxcl-scope (aref sxcl-frame 6)))
      (dolist (sxcl-binding (aref sxcl-frame 5))
        (push (cons (car sxcl-binding)
                    (cons (cons 'captured t) (list 'quote (cdr sxcl-binding)))) sxcl-scope))
      (sxcl--map-source
       sxcl-text
       (lambda (entry)
         (eval (lexical--finish
                (sxcl--collect (sxcl--resolve-form (cdr entry) sxcl--read-resolved)
                               sxcl-scope))))))))

(defun sxcl--debug-session ()
  ;; Recursive editing, source visits and the inspector can all switch
  ;; buffers. Restore the caller's windows on every transfer, even a retry.
  ;; A suspended inspector can hold restart closures and all their
  ;; captured cells. Keep it separate from a user's existing inspection.
  (let ((sxcl-inspector-buffer nil)
        (max-lisp-eval-depth (+ max-lisp-eval-depth 500))
        (max-specpdl-size (+ max-specpdl-size 1000)))
    (save-window-excursion
      (unwind-protect
          (progn
            (switch-to-buffer sxcl--debug-buffer)
            (setq major-mode 'sxcl-debugger-mode mode-name "SXCL Debugger")
            (use-local-map sxcl-debugger-map)
            (buffer-disable-undo)
            (setq buffer-read-only t)
            (sxcl-debug-refresh)
            (if sxcl--debug-driver (funcall sxcl--debug-driver) (recursive-edit)))
        (when (buffer-live-p sxcl-inspector-buffer)
          (kill-buffer sxcl-inspector-buffer))
        (when (buffer-live-p sxcl--debug-buffer)
          (kill-buffer sxcl--debug-buffer))))))

(defvar sxcl--traces nil)
(defvar sxcl--trace-depth 0)

(defun sxcl--refresh-traces ()
  ;; Index the active definitions without wrapping function cells. A saved
  ;; closure ceases to be traced when its name is rebound to a replacement.
  (setq sxcl--trace-table
        (when sxcl--traces
          (let ((index (make-hash-table :test 'eq)))
            (dolist (entry sxcl--traces)
              (let ((op (car entry)))
                (when (and (fboundp op) (not (get op 'sxcl-macro)))
                  (puthash (indirect-function op) (cdr entry) index))))
            index))))

(defun sxcl--set-traces (names enable)
  (if (and enable (null names))
      (mapcar 'cdr sxcl--traces)
    (let ((updated (and (or enable names) sxcl--traces)))
      (dolist (name names)
        (let* ((op (sxcl--function-name name)) (old (assq op updated)))
          (cond (enable
                 (unless (and (fboundp op) (not (get op 'sxcl-macro))
                              (eq (type-of (indirect-function op)) 'sxcl-closure))
                   (error "TRACE expects an SXCL function: %S" name))
                 (unless old (push (cons op name) updated)))
                (old (setq updated (remq old updated))))))
      (setq sxcl--traces updated)
      (sxcl--refresh-traces)
      names)))

(defvar sxcl--values-trace nil)

(defun sxcl--trace-buffer ()
  (or (get-buffer "*SXCL Trace*")
      (with-current-buffer (get-buffer-create "*SXCL Trace*")
        (buffer-disable-undo)
        (use-local-map (make-sparse-keymap))
        (local-set-key "q" 'quit-window)
        (setq major-mode 'sxcl-trace-mode mode-name "SXCL Trace" buffer-read-only t)
        (when (boundp 'sxcl-modeline-format)
          (setq modeline-format sxcl-modeline-format))
        (current-buffer))))

(defun sxcl--display-trace (buffer)
  (let ((window (or (get-buffer-window buffer) (display-buffer buffer t))))
    (when window (set-window-point window (1+ (buffer-size buffer))))))

(defun sxcl--append-trace (line outer-call)
  ;; C-c C-e owns the results window. Remember the first new line so it
  ;; can show this evaluation's trace alongside the values.
  (let* ((buffer (sxcl--trace-buffer))
         (window (get-buffer-window buffer)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (follow (and window (= (window-point window) (point-max)))))
        (save-excursion
          (goto-char (point-max))
          (when (eq sxcl--values-trace t)
            (setq sxcl--values-trace (point-marker)))
          (insert line))
        (set-buffer-modified-p nil)
        (when follow (set-window-point window (point-max)))))
    (when (and outer-call (not window) (not sxcl--values-trace))
      (sxcl--display-trace buffer))))

(defun sxcl--trace-report (depth name event items)
  ;; A printer can itself be traced or fail while formatting an object.
  (let ((sxcl--trace-table nil))
    (condition-case nil
        (sxcl--write-trace depth name event items)
      (error nil))))

(defun sxcl--trace-call (sxcl-name sxcl-code sxcl-env sxcl-slot &rest sxcl-args)
  (let ((sxcl-trace-depth sxcl--trace-depth)
        (sxcl--trace-depth (1+ sxcl--trace-depth))
        (sxcl-trace-result-slot (or sxcl-slot (cons nil nil)))
        sxcl-trace-normal)
    (sxcl--trace-report sxcl-trace-depth sxcl-name :call sxcl-args)
    (unwind-protect
        (let ((sxcl-trace-primary (apply sxcl-code sxcl-env sxcl-trace-result-slot sxcl-args)))
          (setq sxcl-trace-normal t)
          (sxcl--trace-report
           sxcl-trace-depth sxcl-name :return
           (unless (car sxcl-trace-result-slot)
             (cons sxcl-trace-primary (append (cdr sxcl-trace-result-slot) nil))))
          sxcl-trace-primary)
      (unless sxcl-trace-normal (sxcl--trace-report sxcl-trace-depth sxcl-name :exit nil)))))

(defun sxcl--disassembly (code)
  (require 'disass)
  (with-temp-buffer
    (let ((print-circle t) (print-length 12) (print-level 5))
      (disassemble code (current-buffer)))
    (buffer-string)))

(provide 'sxcl-debug)
