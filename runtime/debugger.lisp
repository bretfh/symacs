;;;; debugger.lisp --- Work on live SXCL calls in a recursive edit
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar sxcl--debug-frames nil)
(defvar sxcl--debug-index 0)
(defvar sxcl--debug-paused nil)
(defvar sxcl--debug-condition nil)
(defvar sxcl--debug-buffer nil)
(defvar sxcl--signalling-buffer nil)
(defvar sxcl--debug-result nil)
(defvar sxcl--debug-driver nil "Optional callback for noninteractive debugger tests.")

(defun sxcl--selected-frame ()
  (or (nth sxcl--debug-index sxcl--debug-frames) (error "No suspended SXCL call")))

(defun sxcl--frame-name (frame)
  (if (aref frame 0) (sxcl-prin1-to-string (aref frame 0)) "<lambda>"))

(defun sxcl--debug-excerpt (site)
  "Show the live source around SITE without opening a file or moving point."
  (let* ((marker (second site))
         (buffer (when marker (marker-buffer marker))))
    (when (and buffer (not (eq buffer sxcl--debug-buffer)))
      (with-current-buffer buffer
        (save-excursion
          (save-restriction
            (widen)
            (goto-char marker)
            (let* ((line (line-number)) (column (current-column))
                   (header (elisp:format "%s    line %d, column %d" (buffer-name) line (1+ column)))
                   (rows nil))
              (forward-line -2)
              (loop for number from (line-number) to (+ line 2)
                    until (eobp)
                    do (let ((start (point)))
                         (end-of-line)
                         (push (elisp:format "%s %5d   %s" (if (= number line) ">" " ") number
                                       (buffer-substring-no-properties start (min (point) (+ start 160))))
                               rows)
                         (when (and (= number line) (< column 160))
                           (push (concat (elisp:make-string (+ column 10) #\Space) "^") rows))
                         (forward-line 1)))
              (concat header #E"\n" (mapconcat #'identity (nreverse rows) #E"\n")))))))))

(defun sxcl-debug-refresh ()
  "Show the suspended calls and the selected frame's live cells."
  (interactive)
  (let* ((selected (sxcl--selected-frame))
         (inhibit-read-only t)
         (index 0))
    (declare (special inhibit-read-only))
    (unless (eq (current-buffer) sxcl--debug-buffer) (error "Not in the SXCL debugger"))
    (erase-buffer)
    (insert (elisp:format #E"SXCL    %s\n" (sxcl--condition-message sxcl--debug-condition)))
    (insert #E"n/p frame  e eval  i inspect  I condition  d source  . site\n"
            (if sxcl--debug-paused "s step  o over  u out  c continue  " "")
            #E"r retry   v return   R restart   q quit\n")
    (dolist (frame sxcl--debug-frames)
      (insert (elisp:format "%s %d  %s" (if (eq frame selected) ">" " ") index
                      (sxcl--frame-name frame)))
      (dolist (arg (aref frame 3)) (insert "  " (sxcl--preview arg)))
      (insert #E"\n")
      (incf index))
    (when (typep sxcl--debug-condition 'condition)
      (insert #E"\nCondition   " (sxcl-prin1-to-string (type-of sxcl--debug-condition)) #E"\n")
      (dolist (entry (compute-restarts sxcl--debug-condition))
        (insert "  " (sxcl--restart-label entry) #E"\n")))
    (let* ((site (aref selected 7)) (excerpt (when site (sxcl--debug-excerpt site))))
      (when site (insert #E"\nExpression    " (car site) #E"\n"))
      (when excerpt (insert #E"\n" excerpt #E"\n")))
    (insert (elisp:format #E"\nBindings    %s    %s\n" (sxcl--frame-name selected)
                    (package-name (aref selected 2))))
    (dolist (pair (aref selected 5))
      (when (symbol-package (car pair))
        (insert (elisp:format #E"  %-20s  %s\n" (elisp:symbol-name (car pair)) (sxcl--preview (cadr pair))))))
    (dolist (entry (aref selected 6))
      (let ((name (car entry)))
        (if (consp name)
            (insert (elisp:format #E"  %-20s  %s\n" (elisp:symbol-name (cdr name))
                            (if (symbolp (cdr entry)) "<function>" "<macro>")))
          (insert (elisp:format #E"  %-20s  <symbol macro>\n" (elisp:symbol-name name))))))
    (when sxcl--debug-result (insert #E"\n=> " sxcl--debug-result #E"\n"))
    (goto-char (point-min))
    (forward-line (+ 3 sxcl--debug-index))
    (set-buffer-modified-p nil)))

(defun sxcl-debug-older ()
  "Select the caller."
  (interactive)
  (when (< (1+ sxcl--debug-index) (length sxcl--debug-frames))
    (incf sxcl--debug-index)
    (setq sxcl--debug-result nil)
    (sxcl-debug-refresh)))

(defun sxcl-debug-newer ()
  "Select the younger call."
  (interactive)
  (when (> sxcl--debug-index 0)
    (decf sxcl--debug-index)
    (setq sxcl--debug-result nil)
    (sxcl-debug-refresh)))

(defun sxcl--debug-values (text)
  (sxcl--eval-in-frame (sxcl--selected-frame) text sxcl--signalling-buffer))

(defun sxcl-debug-eval (text)
  "Evaluate SXCL in the selected frame. Assignment changes live bindings."
  (interactive "sEval in frame: ")
  (let ((results (sxcl--debug-values text)))
    (setq sxcl--debug-result (sxcl-format-values results))
    (with-current-buffer sxcl--debug-buffer (sxcl-debug-refresh))
    (message "%s" sxcl--debug-result)))

(defun sxcl-debug-inspect (text)
  "Inspect an expression in this frame."
  (interactive "sInspect in frame: ")
  (inspect (car (sxcl--debug-values text))))

(defun sxcl-debug-inspect-condition ()
  "Inspect the suspended condition, its slots and applicable restarts."
  (interactive)
  (unless (typep sxcl--debug-condition 'condition)
    (error "No suspended condition"))
  (inspect sxcl--debug-condition))

(defun sxcl--replacement-arguments ()
  (let* ((prompt "Replacement value (SXCL): ")
         (text (if (and (not elisp:noninteractive)
                        (eq (sxcl--input *debug-io*) sxcl--terminal-input))
                   (elisp:read-string prompt)
                 (progn (write-string prompt *debug-io*)
                        (finish-output *debug-io*)
                        (read-line *debug-io*)))))
    (list (car (if sxcl--debug-frames (sxcl--debug-values text) (sxcl-eval-string text))))))

(defun sxcl-debug-source ()
  "Visit the current definition. C-c C-d reinstalls it and M-, returns."
  (interactive)
  (let ((op (aref (sxcl--selected-frame) 1)))
    (unless op (error "This call has no global definition"))
    (sxcl-find-definition op)))

(defun sxcl-debug-expression ()
  "Visit the current source expression. Use M-, to return."
  (interactive)
  (let* ((site (aref (sxcl--selected-frame) 7))
         (marker (second site))
         (file (third site))
         (live (when marker (marker-buffer marker)))
         (target (or live (when file (find-file-noselect file))))
         (pos (if live (marker-position marker) (fourth site))))
    (unless target (error "This expression has no live source"))
    (with-current-buffer target
      (unless (and (<= (point-min) pos) (<= pos (point-max)))
        (error "Expression outside the accessible source")))
    (push (point-marker) sxcl-definition-history)
    (switch-to-buffer target)
    (goto-char pos)))

(defun sxcl--request-step (mode target)
  (unless sxcl--debug-paused (error "Stepping requires a paused call"))
  (unless (zerop sxcl--debug-index) (error "Select the innermost frame to step"))
  (setf (car sxcl--step-state) (cons mode target))
  (unless sxcl--debug-driver (exit-recursive-edit)))

(defun sxcl-debug-step ()
  "Resume to the next source expression in this instrumented call tree."
  (interactive)
  (sxcl--request-step :into nil))

(defun sxcl-debug-over ()
  "Finish the current expression and stop at the next one."
  (interactive)
  (sxcl--request-step :over (car sxcl--active-sites)))

(defun sxcl-debug-out ()
  "Finish the current call and stop at the next expression in its caller."
  (interactive)
  (sxcl--request-step :out (aref (sxcl--selected-frame) 4)))

(defun sxcl-debug-retry ()
  "Unwind the selected call and invoke its current definition with the saved arguments."
  (interactive)
  (let ((frame (sxcl--selected-frame)))
    (unless (aref frame 1) (error "Retry requires a global definition"))
    (throw (aref frame 4) (list :retry))))

(defun sxcl-debug-return (text)
  "Return the values of TEXT from the selected call."
  (interactive "sReturn values of: ")
  (let ((frame (sxcl--selected-frame)))
    (throw (aref frame 4) (cons :return (sxcl--debug-values text)))))

(defun sxcl-debug-restart ()
  "Choose an active restart and prompt for its arguments if needed."
  (interactive)
  (sxcl-choose-restart sxcl--debug-condition))

(defun sxcl-debug-continue ()
  "Resume after a deliberate BREAK with the current lexical bindings."
  (interactive)
  (unless sxcl--debug-paused (error "Use retry, return or a restart after an error"))
  (exit-recursive-edit))

(defun sxcl-debug-quit ()
  "Leave the debugger and propagate the original condition."
  (interactive)
  (unless sxcl--debug-frames (error "No suspended SXCL call"))
  (if sxcl--debug-paused (abort-recursive-edit) (exit-recursive-edit)))

(defvar sxcl-debugger-map
  (let ((map (make-sparse-keymap)))
    (define-key map "n" 'sxcl-debug-older)
    (define-key map "p" 'sxcl-debug-newer)
    (define-key map "e" 'sxcl-debug-eval)
    (define-key map "i" 'sxcl-debug-inspect)
    (define-key map "I" 'sxcl-debug-inspect-condition)
    (define-key map "d" 'sxcl-debug-source)
    (define-key map "." 'sxcl-debug-expression)
    (define-key map "s" 'sxcl-debug-step)
    (define-key map "o" 'sxcl-debug-over)
    (define-key map "u" 'sxcl-debug-out)
    (define-key map "r" 'sxcl-debug-retry)
    (define-key map "v" 'sxcl-debug-return)
    (define-key map "R" 'sxcl-debug-restart)
    (define-key map "g" 'sxcl-debug-refresh)
    (define-key map "c" 'sxcl-debug-continue)
    (define-key map "q" 'sxcl-debug-quit)
    map))

(defun sxcl--debug-stop (condition paused)
  ;; Only run at explicit workspace boundaries. User handlers inside the
  ;; computation get first refusal. A debugging command must not re-enter.
  (when (and sxcl--debug-stack (not sxcl--debug-frames)
             (or sxcl--debug-driver (not noninteractive)))
    (let* ((sxcl--debug-frames sxcl--debug-stack)
           (sxcl--debug-stack nil)
           (sxcl--debug-build nil)
           (sxcl--debug-index 0)
           (sxcl--debug-result nil)
           (sxcl--debug-paused paused)
           (sxcl--debug-condition condition)
           (sxcl--signalling-buffer (current-buffer))
           (sxcl-definition-history nil)
           (sxcl--debug-buffer (generate-new-buffer "*SXCL Debugger*")))
      (declare (special sxcl--debug-stack sxcl--debug-build))
      (setf (car sxcl--step-state) nil)
      (sxcl--debug-session))))

(defun sxcl--debug-error (condition)
  (sxcl--debug-stop condition nil))

(defvar *invoke-debugger-hook* nil
  "Hook called on explicit debugger entry, including BREAK and *BREAK-ON-SIGNALS*.")

(defun sxcl--enter-debugger (condition paused)
  (when *invoke-debugger-hook*
    (let ((hook *invoke-debugger-hook*) (*invoke-debugger-hook* nil))
      (funcall hook condition hook)))
  (when (and paused (or sxcl--debug-frames (and noninteractive (not sxcl--debug-driver))))
    (error "BREAK needs an interactive SXCL session"))
  ;; Direct calls outside instrumented code still have the signalling
  ;; buffer, package, condition and restarts, but no captured locals.
  (if sxcl--debug-stack (sxcl--debug-stop condition paused)
    (sxcl--debug-call (if paused 'break 'invoke-debugger) nil *package* nil nil
                      (lambda () (sxcl--debug-stop condition paused)))))

(defun invoke-debugger (condition)
  (check-type condition condition)
  (sxcl--call-debugger-hook condition)
  (let ((*debugger-hook* nil) (*break-on-signals* nil))
    (sxcl--enter-debugger condition nil)
    (elisp:error "%s" (sxcl--condition-message condition))))

(defun sxcl--pause-condition (condition)
  (let ((*debugger-hook* nil) (*break-on-signals* nil))
    (restart-case (sxcl--enter-debugger condition t)
      (continue () :report "Continue execution" nil)))
  nil)

(defun sxcl-break (&optional (control "Paused in SXCL") &rest arguments)
  "Stop before unwinding and let the debugger resume this call."
  (sxcl--pause-condition
   (make-condition 'simple-condition :format-control control :format-arguments arguments)))

(defmacro step (form)
  `(sxcl--step ,form))

(defun sxcl--workspace-error (condition)
  (if sxcl--debug-stack (sxcl--debug-error condition) (sxcl-choose-restart condition)))

(defun sxcl-debug-defun (&optional compilep)
  "Install the enclosing definition with live lexical frames. Prefix compiles it."
  (interactive "P")
  (let ((sxcl--debug-build t))
    (declare (special sxcl--debug-build))
    (sxcl-eval-defun compilep)))

(defun sxcl-debug-buffer (&optional compilep)
  "Evaluate this buffer with live lexical frames. Prefix compiles each form."
  (interactive "P")
  (let ((sxcl--debug-build t))
    (declare (special sxcl--debug-build))
    (handler-bind ((error #'sxcl--debug-error))
      (sxcl-eval-buffer compilep))))

(defun sxcl-debug-command (command)
  "Run an interactive command with the SXCL debugger available."
  (interactive "CCommand to debug: ")
  (handler-bind ((error #'sxcl--debug-error)) (call-interactively command)))

(defmacro trace (&rest names)
  `(sxcl--set-traces ',names t))

(defmacro untrace (&rest names)
  `(sxcl--set-traces ',names nil))

(defun sxcl--trace-line (out depth name event items)
  (write-string (elisp:make-string (* 2 depth) #\Space) out)
  (case event
    (:call (prin1 (cons name items) out))
    (:return
     (prin1 name out)
     (write-string " =>" out)
     (if items
         (dolist (value items) (write-char #\Space out) (prin1 value out))
       (write-string " (no values)" out)))
    (:exit (prin1 name out) (write-string " exited nonlocally" out)))
  (terpri out))

(defvar sxcl--initial-trace-output *trace-output*)

(defun sxcl--write-trace (depth name event items)
  (let ((*print-readably* nil) (*print-circle* t) (*print-level* 4) (*print-length* 12))
    (if (or noninteractive (not (eq *trace-output* sxcl--initial-trace-output)))
        (sxcl--trace-line *trace-output* depth name event items)
      ;; Print before switching buffers so e.g. a buffer-local printer
      ;; observes the same context as the function being traced.
      (let* ((*print-pretty* t)
             (line (with-output-to-string (out) (sxcl--trace-line out depth name event items))))
        (sxcl--append-trace line (and (zerop depth) (eq event :call)))))))

(defun sxcl-show-trace ()
  "Show the trace history without changing the selected window."
  (interactive)
  (sxcl--display-trace (sxcl--trace-buffer)))

(defun sxcl-trace-function (text)
  "Trace an SXCL function, including calls from Elisp, in *SXCL Trace*."
  (interactive "sTrace SXCL function: ")
  (let ((*read-eval* nil))
    (sxcl--set-traces (list (read-from-string text)) t))
  (sxcl-show-trace))

(defun sxcl-untrace-function (text)
  "Stop tracing a function. An empty name stops all traces."
  (interactive "sUntrace SXCL function (empty for all): ")
  (let ((*read-eval* nil))
    (sxcl--set-traces (unless (zerop (length text)) (list (read-from-string text))) nil)))

(defun disassemble (designator)
  "Print the VM instructions without installing or executing a new definition."
  (let* ((fn (cond ((functionp designator) designator)
                   ((and (consp designator) (eq (car designator) 'lambda))
                    (compile nil designator))
                   (t (fdefinition designator))))
         (generic (elisp:gethash fn sxcl--generic-names))
         (code (sxcl--function-code fn)))
    (multiple-value-bind (lambda-form lexical name) (function-lambda-expression fn)
      (declare (ignore lexical))
      (format t "~&SXCL ~S~%" (or generic name (if (functionp designator) :anonymous designator)))
      (when lambda-form (format t "Lambda list ~S~%" (second lambda-form)))
      (if (elisp:subrp code)
          (format t "Native primitive ~S~%" code)
        (write-string (sxcl--disassembly code))))
    (when generic
      (dolist (method (elisp:get generic 'sxcl-methods))
        (format t "~&Method ~S ~S ~S~%" generic (method-qualifiers method) (aref (sxcl--method-data method) 1))
        (write-string (sxcl--disassembly (sxcl--function-code (aref (sxcl--method-data method) 2))))))
    nil))

(defun sxcl-disassemble (text)
  "Show the bytecode of a named SXCL function in a separate buffer."
  (interactive "sDisassemble SXCL function: ")
  (let* ((*read-eval* nil)
         (name (read-from-string text))
         (listing (with-output-to-string (*standard-output*) (disassemble name)))
         (buffer (get-buffer-create "*SXCL Disassembly*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (declare (special inhibit-read-only))
        (erase-buffer)
        (insert listing)
        (goto-char (point-min))
        (setq buffer-read-only t)
        (set-buffer-modified-p nil)))
    (display-buffer buffer)))
