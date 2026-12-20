;;; native.el --- SXCL in SXEmacs windows  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Load after sxcl.el.  M-x sxcl-native-workspace starts the example
;; buffer and evaluates its final form in a second window.  C-c C-e
;; updates that window from any SXCL buffer.  Use C-x o to go there,
;; RET to inspect a value, g to evaluate again, d to go to source,
;; and q to close the results.  C-u C-c C-e compiles before evaluating.

(require 'sxcl)
(require 'font-lock)
(load (expand-file-name "unicode.el" sxcl-directory) nil t)
(load (expand-file-name "elisp-version.el" sxcl-directory) nil t)

;; Keep the editor's Lisp syntax table, comment and string parser, and
;; rules for Lisp definitions. Extend the keyword list only in SXCL.
(defvar sxcl-font-lock-keywords
  (append
   `(("(\\(defpackage\\|in-package\\)\\>[ \t]+\\([^ \t\n()]+\\)"
      (1 font-lock-keyword-face) (2 font-lock-type-face))
     (,(concat "(\\(values\\|values-list\\|multiple-value-\\(bind\\|list\\|call\\|prog1\\)"
               "\\|setf\\|psetf\\|setq\\|incf\\|decf\\|rotatef\\|shiftf\\|handler-bind"
               "\\|handler-case\\|restart-case\\|restart-bind\\|with-slots\\|with-accessors\\|interactive"
               "\\|with-condition-restarts\\|with-simple-restart\\|with-open-stream"
               "\\|with-input-from-string\\|with-output-to-string\\|check-type\\|[ce]?typecase"
               "\\|declare\\|destructuring-bind\\|macrolet\\|symbol-macrolet\\)\\>")
      (1 font-lock-keyword-face))
     ("\\<\\(&\\(key\\|body\\|aux\\|allow-other-keys\\|environment\\)\\)\\>"
      (1 font-lock-type-face)))
   lisp-font-lock-keywords-2))

(put 'sxcl-mode 'font-lock-lisp-like t)
(put 'sxcl-mode 'font-lock-defaults
     (append '(sxcl-font-lock-keywords nil t) (nthcdr 3 (get 'lisp-mode 'font-lock-defaults))))

(defun sxcl-compile-defun ()
  "Compile the definition at point into the running editor."
  (interactive)
  (sxcl-eval-defun t))

(defun sxcl-compile-buffer ()
  "Compile and evaluate this buffer, including unsaved changes."
  (interactive)
  (sxcl-eval-buffer t))

(defvar sxcl-native-menu
  '("%_SXCL"
    ["Evaluate into %_Values Window" sxcl-eval-other-window]
    ["Evaluate %_Last Form" sxcl-eval-last-sexp]
    ["Evaluate and %_Insert Values" sxcl-eval-print-last-sexp]
    ["Evaluate %_Definition" sxcl-eval-defun]
    ["Evaluate %_Region" sxcl-eval-region :active (region-exists-p)]
    ["Evaluate %_Buffer" sxcl-eval-buffer]
    ["Evaluate %_Expression..." sxcl-eval-expression]
    ["Evaluation Menu..." sxcl-dispatch]
    ["Compiler Index" sxcl-compiler-index]
    "---"
    ["Open Project..." sxcl-open-project]
    ["Project Status" sxcl-project-status :active sxcl-current-project]
    ["Build Project" sxcl-rebuild-project :active sxcl-current-project]
    ["Save and Build Project" sxcl-save-and-rebuild-project :active sxcl-current-project]
    ["Reload Last Build" sxcl-reload-project :active sxcl-current-project]
    ["Search Project..." sxcl-project-search :active sxcl-current-project]
    ["Project Definition..." sxcl-project-find-definition :active sxcl-current-project]
    ["Run Project Command..." sxcl-project-run-command :active sxcl-current-project]
    ["Visit Build Error" sxcl-project-error :active sxcl--last-build-error]
    "---"
    ["Compile Definition" sxcl-compile-defun]
    ["Compile Buffer" sxcl-compile-buffer]
    ["Compile File..." sxcl-compile-file]
    ["Load File..." sxcl-load-file]
    "---"
    ["Expand %_Macro" sxcl-macroexpand-last-sexp]
    ["Pretty Print Last Form" sxcl-pprint-last-sexp]
    ["Inspect Last Form" sxcl-inspect-last-sexp]
    ["Inspect Dispatch..." sxcl-inspect-dispatch]
    ["Inspect Buffer" sxcl-inspect-buffer]
    ["Inspect Heap" sxcl-room]
    ["Debug Definition" sxcl-debug-defun]
    ["Debug Buffer" sxcl-debug-buffer]
    "---"
    ["%_Find Definition" sxcl-find-definition]
    ["Return to Source" sxcl-pop-definition :active sxcl-definition-history]
    ["Counter Example" sxcl-example]
    ["Open Scratch" sxcl-scratch]))

(defvar sxcl-modeline-format
  '("%*%+  %b  L%l C%c  %p  %[(" mode-name minor-mode-alist "%n)%] %-")
  "Compact modeline for source and live values in adjacent SXCL windows.")

(defun sxcl-native-setup ()
  (setq modeline-format sxcl-modeline-format)
  (when (and (featurep 'menubar) current-menubar)
    (set-buffer-menubar current-menubar)
    (add-submenu nil sxcl-native-menu))
  (font-lock-set-defaults))

(add-hook 'sxcl-mode-hook 'sxcl-native-setup)

(defvar sxcl-values-buffer nil)
(defvar sxcl-values-source nil)
(defvar sxcl-values-objects nil)
(defvar sxcl-values-compiled nil)
(defvar sxcl-values-map
  (let ((map (make-sparse-keymap)))
    (define-key map "\r" 'sxcl-values-inspect)
    (define-key map [button2] 'sxcl-values-inspect-mouse)
    (define-key map "d" 'sxcl-values-visit)
    (define-key map "p" 'sxcl-values-pprint)
    (define-key map "g" 'sxcl-values-repeat)
    (define-key map "q" 'sxcl-values-close)
    map))

(defun sxcl-values-mode ()
  "View live values returned by an SXCL expression."
  (kill-all-local-variables)
  (use-local-map sxcl-values-map)
  (setq major-mode 'sxcl-values-mode mode-name "SXCL Values"
        modeline-format sxcl-modeline-format
        buffer-read-only t)
  (buffer-disable-undo)
  (dolist (name '(sxcl-values-source sxcl-values-objects sxcl-values-compiled *package*))
    (make-local-variable name)))

(defun sxcl-value-at-point ()
  (let ((slot (get-text-property (point) 'sxcl-value-index)))
    (unless slot (error "Choose a value first"))
    (nth slot sxcl-values-objects)))

(defun sxcl-values-inspect ()
  "Inspect the live object on this row without evaluating again."
  (interactive)
  (inspect (sxcl-value-at-point)))

(defun sxcl-values-pprint ()
  "Pretty-print this value without evaluating its source again."
  (interactive)
  (sxcl--show-pretty (list (sxcl-value-at-point))))

(defun sxcl-values-inspect-mouse (event)
  "Inspect the live value under the mouse."
  (interactive "e")
  (when (event-point event)
    (select-window (event-window event))
    (goto-char (event-point event))
    (sxcl-values-inspect)))

(defun sxcl-values-location ()
  (unless (and sxcl-values-source (marker-buffer sxcl-values-source))
    (error "The SXCL source buffer is gone"))
  sxcl-values-source)

(defun sxcl-values-visit ()
  "Visit the source of this set of values."
  (interactive)
  (let ((where (sxcl-values-location)))
    (pop-to-buffer (marker-buffer where))
    (goto-char where)))

(defun sxcl-values-close ()
  "Release the values and close their window."
  (interactive)
  (unless (eq major-mode 'sxcl-values-mode)
    (error "Not in an SXCL values buffer"))
  (let ((buffer (current-buffer)))
    (when (and (eq buffer (window-buffer)) (not (one-window-p)))
      (delete-window))
    (kill-buffer buffer)))

(defun sxcl-values-display (buffer start)
  ;; Stream devices in batch mode have no interactive frame to split.
  (unless (noninteractive)
    (let ((window
           (or (get-buffer-window buffer)
               (when (and (one-window-p)
                          (>= (window-width) (max 100 (+ 4 (* 2 window-min-width)))))
                 (let* ((width (window-width))
                        (left (min (- width window-min-width) (/ (* 3 width) 5)))
                        (other (split-window-horizontally left)))
                   (set-window-buffer other buffer)
                   other))
               (display-buffer buffer))))
      (set-window-start window 1)
      (set-window-point window start))))

(defun sxcl-values-description (object)
  ;; A bad printer should leave the original object available for RET.
  (save-excursion
    (condition-case failure
        (if (or (consp object) (sxcl--instance-class object))
            (sxcl--display-string object)
          (sxcl--preview object))
      (error (format "#<printer failed: %s>" (error-message-string failure))))))

(defun sxcl-values-render (source name line text package compiled results &optional trace)
  (unless (and (buffer-live-p sxcl-values-buffer)
               (eq (symbol-value-in-buffer 'major-mode sxcl-values-buffer) 'sxcl-values-mode))
    (setq sxcl-values-buffer (generate-new-buffer "*SXCL Values*"))
    (with-current-buffer sxcl-values-buffer (sxcl-values-mode)))
  ;; Run extension methods in the source context, before making the
  ;; results buffer writable or discarding its previous contents.
  (let* ((*package* package)
         (lines (mapcar 'sxcl-values-description results))
         start)
    (with-current-buffer sxcl-values-buffer
      (setq *package* package sxcl-values-source source
            sxcl-values-objects results sxcl-values-compiled compiled)
      (let ((inhibit-read-only t) (index 0)
            (print-length 12) (print-level 5) (print-escape-newlines t))
        (erase-buffer)
        (insert (propertize (format "%s  /  line %d" name line)
                            'face 'font-lock-function-name-face)
                (if compiled "  /  compiled\n\n" "  /  interpreted\n\n")
                text (if (markerp trace) "\n" "\n\n"))
        (setq start (point))
        (unless results (insert "(no values)\n"))
        (dolist (line lines)
          (let ((beg (point)))
            (insert (propertize (format "%2d   " (1+ index)) 'face 'font-lock-keyword-face)
                    line "\n")
            (put-text-property beg (point) 'sxcl-value-index index)
            (put-text-property beg (point) 'mouse-face 'highlight)
            (setq index (1+ index))))
        (when (and (markerp trace) (marker-buffer trace))
          (insert (propertize "Trace\n" 'face 'font-lock-keyword-face)
                  (with-current-buffer (marker-buffer trace)
                    (save-excursion
                      (goto-char trace)
                      (forward-line 16)
                      (concat (buffer-substring-no-properties trace (point))
                              (if (eobp) "" "… M-x sxcl-show-trace for the full trace\n"))))))
        (insert "\nC-c C-e in source updates this window\n"
                "RET inspect  p print  g repeat  d source  q close\n")
        (goto-char start)
        (set-buffer-modified-p nil)))
    (sxcl-values-display sxcl-values-buffer start)
    sxcl-values-buffer))

(defun sxcl-values-run (entry compilep)
  ;; Snapshot the source first. The form itself may change buffers or
  ;; edit the text from which we read it.
  (let* ((source (caar entry))
         (name (buffer-name))
         (line (line-number source))
         (text (buffer-substring-no-properties source (nth 2 entry)))
         (package *package*)
         (sxcl--values-trace t)
         (result (sxcl--eval-entry entry compilep)))
    (sxcl-values-render source name line text package compilep result sxcl--values-trace)))

(defun sxcl-eval-other-window (&optional compilep)
  "Show the preceding form's live values and trace. With a prefix, compile first."
  (interactive "P")
  (sxcl-values-run (sxcl--read-nearby nil) compilep))

(defun sxcl-values-repeat ()
  "Read and evaluate the source form again, including intervening edits."
  (interactive)
  (let ((where (sxcl-values-location)) (compiled sxcl-values-compiled))
    (with-current-buffer (marker-buffer where)
      (save-excursion
        (goto-char where)
        (sxcl--select-source-package (point))
        (let* ((sxcl--read-resolved (when (sxcl--active-macros) (make-hash-table :test 'eq)))
               (raw (sxcl--read-next)))
          (unless (eq (car raw) (marker-position where))
            (error "No SXCL form at the saved position"))
          (sxcl-values-run (sxcl--source-entry raw (point)) compiled))))))

(define-key sxcl-mode-map "\C-c\C-e" 'sxcl-eval-other-window)

(defun sxcl-native-workspace ()
  "Open the example buffer and show the example's live values on first use."
  (interactive)
  ;; Never automatically run code in an existing user-edited scratch buffer.
  (let ((new (not (get-buffer "*SXCL Example*"))))
    (sxcl-example)
    (when new (sxcl-eval-other-window))))

(unless (featurep 'sxcl-extensions)
  (load (expand-file-name "sxcl-extensions.el" sxcl-directory) nil t))
(when (sxcl--extension-override "SXCL_EVIL_DIR")
  (sxcl-enable-evil))

(provide 'sxcl-native)
;;; native.el ends here
