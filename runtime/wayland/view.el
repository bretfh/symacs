;;; LGE views of live SXEmacs frames. GPL-3.0-or-later
(require 'timer)

(load (expand-file-name "lge/import.el" sxcl-directory) nil t)
(let ((source (expand-file-name "wayland/paint.el" sxcl-directory))
      (compiled (expand-file-name "wayland/paint.elc"
                                  (or (getenv "SXCL_BUILD_ROOT")
                                      (expand-file-name ".build" sxcl-directory)))))
  (load (if (and (file-readable-p compiled) (not (file-newer-than-file-p source compiled)))
            compiled source) nil t t))
(load (expand-file-name "wayland/menu.el" sxcl-directory) nil t)

(defvar sxcl-view-timer nil)
(defvar sxcl-view-wakeup nil)
(defvar sxcl-view-idle-gc nil)
(defvar sxcl-view-running nil)
(defvar sxcl-view-pending nil)

(defun sxcl-view-collect ()
  ;; A key repeat deadline is input too. Collect at most once per pause
  ;; and leave quiet frames alone when there is ample allocation space.
  (when (and sxcl-view-timer (not sxcl-view-running) (not sxcl-view-pending)
             (not (sxview-wakeup-ms)) (not (input-pending-p))
             (> (consing-since-gc) (/ gc-cons-threshold 2)))
    (let ((gc-message nil)) (garbage-collect))))
(defvar sxcl-view-watch nil)
(defvar sxcl-view-stamp nil)
(defvar sxcl-view-size nil)
(defvar sxcl-view-decoration nil
  "Negotiated Wayland decoration mode, or nil when unsupported.")
(defvar sxcl-view-exit-query nil
  "Minibuffer depth before a standalone close request, or nil when idle.")
(defvar sxcl-view-main nil)
(defvar sxcl-view-title nil)
(defconst sxcl-view-keys
  [nil return backspace tab escape left right up down home end delete prior next f10 insert])

(defun sxcl-view-cut (string new)
  (unless (sxview-copy string)
    (message "Text retained in the kill ring only")))

(defun sxcl-view-paste ()
  (let ((text (sxview-paste)))
    (and text (not (equal text (car kill-ring))) text)))

(defun sxcl-view-clipboard (enable)
  ;; Leave user-supplied functions and explicitly disabled hooks alone.
  (when (eq interprogram-cut-function (if enable 'own-clipboard 'sxcl-view-cut))
    (setq interprogram-cut-function (if enable 'sxcl-view-cut 'own-clipboard)))
  (when (eq interprogram-paste-function (if enable 'get-clipboard-foreign 'sxcl-view-paste))
    (setq interprogram-paste-function (if enable 'sxcl-view-paste 'get-clipboard-foreign))))

(defun sxcl-view-event (n mods)
  ;; The backend supplies an event-time keysym, with Shift already applied
  ;; to printable characters. Leave prefix state entirely to SXEmacs.
  ;; A physical Escape in the graphical minibuffer cancels like C-g.
  ;; Keep the terminal ESC prefix and modified Escape events intact.
  (when (and (= n -4) (zerop mods)
             (or sxcl-view-exit-query (> (minibuffer-depth) 0)))
    (setq n (char-int ?g) mods 1))
  ;; Shift-Insert and C-S-v follow the same local bindings as C-y.
  (when (or (and (= n -15) (= mods 8))
            (and (= mods 9) (memq n (list (char-int ?v) (char-int ?V)))))
    (setq n (char-int ?y) mods 1))
  (let ((key (cond ((and (<= -50 n) (<= n -16))
                    (intern (format "f%d" (- -15 n))))
                   ((< n 0) (aref sxcl-view-keys (- n)))
                   ((and (= n 32) (zerop mods)) 'space)
                   (t (ucs-char n))))
        flags)
    (when (/= 0 (logand mods 1)) (push 'control flags))
    (when (/= 0 (logand mods 2)) (push 'meta flags))
    (when (/= 0 (logand mods 4)) (push 'super flags))
    (when (/= 0 (logand mods 8)) (push 'shift flags))
    (when key (character-to-event (append flags (list key))))))

(defun sxcl-lge-close ()
  "Close the graphical window. A standalone frame asks to save first."
  (interactive)
  (if (memq initial-window-system '(wayland sdl))
      (sxcl-lge-request-close)
    (sxcl-view-detach)))

(defun sxcl-view-detach ()
  (remove-hook 'pre-command-hook 'sxcl-view-check-arrow)
  (remove-hook 'after-idle-redisplay-hook 'sxcl-view-present)
  (remove-hook 'create-frame-hook 'sxcl-view-register)
  (dolist (entry sxcl-view-frames) (sxcl-view-release entry))
  (setq sxcl-view-current nil sxcl-view-frame nil sxcl-view-frames nil)
  (when sxcl-view-idle-gc
    (cancel-timer sxcl-view-idle-gc)
    (setq sxcl-view-idle-gc nil))
  (when sxcl-view-wakeup (disable-timeout sxcl-view-wakeup))
  (setq sxcl-view-wakeup nil)
  (when sxcl-view-watch
    (delete-process sxcl-view-watch)
    (setq sxcl-view-watch nil))
  (when sxcl-view-timer (disable-timeout sxcl-view-timer))
  (setq sxcl-view-timer nil sxcl-view-pending nil sxcl-view-size nil sxcl-view-decoration nil sxcl-view-main nil
        sxcl-view-field nil sxcl-view-preedit nil
        sxcl-view-stamp nil sxcl-view-hits nil sxcl-lge-pane nil
        sxcl-view-extent nil sxcl-view-layout nil sxcl-view-cell nil
        sxcl-view-x-edges nil sxcl-view-y-edges nil)
  (sxcl-control-reset)
  (sxcl-view-clipboard nil)
  (when (fboundp 'sxview-close) (sxview-close)))

(defun sxcl-lge-request-close ()
  "Close one native frame, prompting to save on exit from the last frame."
  (interactive)
  (if (not (or (memq initial-window-system '(wayland sdl))
               (equal (getenv "SXCL_EXIT_ON_CLOSE") "1")))
      (sxcl-lge-close)
    (if (and (memq initial-window-system '(wayland sdl))
             (find-if (lambda (entry) (and (frame-live-p (cadr entry))
                                           (not (eq (selected-frame) (cadr entry)))))
                      sxcl-view-frames))
        (delete-frame)
      (unless sxcl-view-exit-query
        (sxcl-control-reset)
        (let ((sxcl-view-exit-query (minibuffer-depth))
              (enable-recursive-minibuffers t))
          ;; Run as a command, never inside the Wayland input filter.
          ;; The active view must still dispatch keys and paint prompts.
          (save-buffers-kill-emacs))))))

(defun sxcl-view-prompt-text ()
  "Honor display strings on the prompt, separate from editable input."
  (let ((text (sxview-prompt)) (end (point-min)))
    (when (> end 1)
      (save-restriction
        (widen)
        (let ((pos 1) prefix)
          (dolist (ov (sort (overlays-in 1 end)
                            (lambda (a b) (< (overlay-start a) (overlay-start b)))))
            (let ((replacement (overlay-get ov 'display))
                  (start (overlay-start ov)) (stop (overlay-end ov)))
              (when (and (stringp replacement) (<= pos start) (< start stop)
                         (<= stop end) (<= (1- stop) (length text)))
                (setq prefix (concat prefix (substring text (1- pos) (1- start))
                                     replacement)
                      pos stop))))
          (when prefix (setq text (concat prefix (substring text (1- pos))))))))
    text))

(defvar sxcl-view-field nil)
(defvar sxcl-view-target 0)

(defvar sxcl-view-frames nil "Entries of the form (surface-id frame . state).")
(defvar sxcl-view-current nil)
(defconst sxcl-view-locals
  '(sxcl-lge-pane sxcl-view-size sxcl-view-decoration sxcl-view-main sxcl-view-title
    sxcl-view-stamp sxcl-view-extent sxcl-view-layout sxcl-view-x-edges sxcl-view-y-edges
    sxcl-view-hits sxcl-view-drag sxcl-view-selection sxcl-view-echo-height
    sxcl-view-field sxcl-view-target sxcl-view-preedit
    sxcl-menu-open sxcl-menu-stack sxcl-menu-source sxcl-menu-maps sxcl-menu-groups
    sxcl-menu-titles sxcl-menu-revision sxcl-menu-index sxcl-menu-items sxcl-menu-rows
    sxcl-menu-layouts sxcl-menu-left sxcl-menu-width sxcl-menu-bar sxcl-tool-bar
    sxcl-control-hover sxcl-control-down))
(defvar sxcl-view-defaults nil)

(defun sxcl-view-use (entry)
  ;; The common single-frame path never copies or rebinds any state.
  (unless (eq entry sxcl-view-current)
    (let ((old (and sxcl-view-current (cddr sxcl-view-current)))
          (new (cddr entry)) (i 0))
      (sxview-frame (cadr entry))
      (dolist (var sxcl-view-locals)
        (when old (aset old i (symbol-value var)))
        (set var (aref new i))
        (setq i (1+ i)))
      (setq sxcl-view-current entry sxcl-view-frame (cadr entry)))))

(defun sxcl-view-release (entry)
  ;; The current frame keeps its live state in the dynamic bindings.
  (sxcl-lge-release (if (eq entry sxcl-view-current) sxcl-lge-pane
                      (aref (cddr entry) 0))))

(defun sxcl-view-register (frame)
  (let ((id (sxview-frame frame)))
    (when id
      (let* ((values (copy-sequence sxcl-view-defaults))
             (entry (cons id (cons frame values))))
        (aset values 0 (sxcl-lge-new (window-buffer (selected-window frame))))
        (push entry sxcl-view-frames)
        (if (and sxcl-view-current (frame-live-p sxcl-view-frame))
            (sxview-frame sxcl-view-frame)
          (sxcl-view-use entry))))))

(defun sxcl-view-selected ()
  (if (and (eq sxcl-view-frame (selected-frame)) sxcl-view-current)
      sxcl-view-current
    (find-if (lambda (entry) (eq (cadr entry) (selected-frame))) sxcl-view-frames)))

(defun sxcl-view-restore ()
  (let ((entry (sxcl-view-selected)))
    (when entry (sxcl-view-use entry))))

(defun sxcl-view-text-field ()
  (let ((window (selected-window sxcl-view-frame)))
    (and (not sxcl-menu-open) (not sxcl-view-exit-query)
         (not (buffer-local-value 'buffer-read-only (window-buffer window)))
         (list window (window-buffer window) (minibuffer-depth)))))

(defun sxcl-view-composition (event)
  ;; Run as an editor command. A commit is literal text, even when it
  ;; contains a newline or something bound to a shortcut in this map.
  (when (and sxcl-view-field (= (cadr event) sxcl-view-target)
             (equal sxcl-view-field (sxcl-view-text-field)))
    (setq sxcl-view-preedit nil)
    (when (nth 2 event)
      (with-current-buffer (window-buffer (selected-window))
        (insert (nth 2 event))))
    (when (nth 3 event)
      (setq sxcl-view-preedit (nthcdr 3 event)))))

(defun sxcl-view-draw ()
  (let* ((active (selected-window sxcl-view-frame))
         (foreground (eq sxcl-view-frame (selected-frame)))
         (mini (and foreground (eq active (minibuffer-window))))
         (field (sxcl-view-text-field))
         (sxcl-view-caret nil)
         (sxcl-view-prompt-start nil)
         (sxcl-view-prompt
          ;; Hide a preexisting prompt while asking to save in the echo
          ;; area. A new minibuffer, e.g. exit confirmation, takes priority.
          (when (and mini (not (eq sxcl-view-exit-query (minibuffer-depth))))
            (with-current-buffer (window-buffer active)
              (setq sxcl-view-prompt-start
                    (concat (sxcl-view-prompt-text) (buffer-substring (point-min) (point))))
              (concat sxcl-view-prompt-start "|"
                      (buffer-substring (point) (point-max))))))
         (sxcl-view-echo (or (and sxcl-view-exit-query (current-message))
                             (and sxcl-menu-open "RET  Choose     Arrows  Navigate     ESC  Cancel")
                             (nth 3 (assoc sxcl-control-hover sxcl-tool-specs))
                             (let ((msg (and foreground (current-message))))
                               (unless (and msg (string-match "^Loading " msg)) msg))))
         (sxcl-view-mini
          (when sxcl-view-prompt
            (with-current-buffer (window-buffer active)
              (sxcl-view-mini-overlay-text
               (max 0 (/ (- (cadr sxcl-view-size) 98) (* 2 sxcl-view-line-pitch)))))))
         (height (+ 30 (* (length (nth 2 sxcl-view-mini)) sxcl-view-line-pitch)))
         (windows (progn
                    (unless (= height sxcl-view-echo-height)
                      (setq sxcl-view-echo-height height
                            sxcl-view-extent
                            (sxcl-lge-resize-echo sxcl-lge-pane height)))
                    (sxcl-view-fit-frame)
                    (sxcl-view-snapshots)))
         (buffer (if (and mini (buffer-live-p sxcl-view-main))
                     sxcl-view-main (window-buffer active))))
    (unless (equal field sxcl-view-field)
      (setq sxcl-view-field field sxcl-view-preedit nil
            sxcl-view-target (1+ sxcl-view-target)))
    (setq sxcl-view-main buffer)
    (with-current-buffer buffer
      (unless (equal sxcl-view-title (buffer-name))
        (setq sxcl-view-title (buffer-name))
        (sxview-title (concat "SXCL — " sxcl-view-title)))
      (unless mini (sxcl-menu-sync))
      (let ((stamp (list sxcl-view-size active windows
                         sxcl-view-prompt sxcl-view-echo sxcl-menu-open
                         sxcl-menu-index sxcl-control-down sxcl-control-hover
                         sxcl-view-mini sxcl-menu-titles sxcl-menu-revision
                         sxcl-view-target sxcl-view-preedit foreground custom-theme-revision)))
        (when (and (not (equal sxcl-view-stamp stamp)) (sxview-begin))
          (unwind-protect
              (progn (sxcl-lge-paint sxcl-lge-pane buffer windows)
                     (if (and field sxcl-view-caret)
                         (apply 'sxview-caret sxcl-view-target sxcl-view-caret)
                       (sxview-caret 0 0 0 0 0))
                     (setq sxcl-view-stamp stamp))
            (sxview-end)))))))

(defun sxcl-view-present ()
  ;; Wait for the native redisplay to update its rows and cursor together.
  (when (and sxcl-view-frames (not sxcl-view-running))
    (let ((sxcl-view-running t))
      (unwind-protect
          (dolist (entry sxcl-view-frames)
            ;; A delete hook can still veto deletion. Forget a frame only
            ;; after the native frame has actually been destroyed.
            (if (not (frame-live-p (cadr entry)))
                (progn (sxcl-view-release entry)
                       (setq sxcl-view-frames (delq entry sxcl-view-frames)))
              (condition-case problem
                  (save-match-data
                    (sxcl-view-use entry)
                    (when sxcl-view-size (sxcl-view-draw)))
                (error (message "LGE redisplay: %s" (error-message-string problem))))))
        (sxcl-view-restore)))))

(defun sxcl-view-wake (unused)
  (setq sxcl-view-wakeup nil)
  (sxcl-view-pump nil))

(defun sxcl-view-arm-input ()
  ;; Key releases and focus changes can cancel the old deadline. The
  ;; native monotonic clock owns the repeat phase, even on late wakeups.
  (let ((ms (if sxcl-view-pending 1 (sxview-wakeup-ms))))
    (when sxcl-view-wakeup (disable-timeout sxcl-view-wakeup))
    (setq sxcl-view-wakeup
          (and ms (add-timeout (/ ms 1000.0) 'sxcl-view-wake nil)))))

(defun sxcl-view-control-event (packet)
  ;; Perform focus changes on the command loop, never in the fd filter.
  (let ((entry (assq (car packet) sxcl-view-frames)) (event (cdr packet)))
    (when (and entry (frame-live-p (cadr entry)))
      (cond
       ((eq (car event) 'request-close)
        (if (eq (selected-frame) (cadr entry))
            (sxcl-lge-request-close)
          (delete-frame (cadr entry))))
       ((or (eq (selected-frame) (cadr entry)) (zerop (minibuffer-depth)))
        (unless (eq (selected-frame) (cadr entry))
          (sxcl-control-reset)
          (select-frame (cadr entry)))
        (sxcl-view-use entry)
        (cond ((eq (car event) 'focus) nil)
              ((eq (car event) 'composition) (sxcl-view-composition event))
              ((eq (car event) 'key) (apply 'sxcl-menu-key (cdr event)))
              (t (sxcl-control-pointer event))))))))

(defun sxcl-view-next ()
  (let (packet entry)
    (while (and (setq packet (or sxcl-view-pending (sxview-event)))
                (progn
                  (setq sxcl-view-pending nil entry (assq (car packet) sxcl-view-frames))
                  (not (or (eq (cadr packet) 'close)
                           (and entry (frame-live-p (cadr entry))))))))
    (when (and packet entry) (sxcl-view-use entry))
    packet))

(defun sxcl-view-readable (process unused)
  ;; FILTER-DOES-READ. Return zero to stop after this dispatch.
  (when (eq process sxcl-view-watch) (sxcl-view-pump nil))
  0)

(defun sxcl-view-pump (unused)
  ;; Both callbacks run on the command loop. Never enter a second event
  ;; loop or interpret a key inside a native callback.
  (when (and sxcl-lge-pane (not sxcl-view-running))
    (let ((sxcl-view-running t) (budget 128) packet event input)
      (condition-case problem
          (progn
            (while (and sxcl-lge-pane (> budget 0)
                        (setq packet (sxcl-view-next)))
              (setq event (cdr packet))
              (setq budget (1- budget))
              (cond ((eq (car event) 'close)
                     ;; The compositor has gone away. A standalone session
                     ;; has no other input. kill-emacs performs auto-save.
                     (sxcl-view-detach)
                     (when (memq initial-window-system '(wayland sdl))
                       (kill-emacs 1)))
                    ((and sxcl-view-exit-query (not (memq (car event) '(key size decoration))))
                     nil)
                    ((and (eq (car event) 'focus) (eq sxcl-view-frame (selected-frame))) nil)
                    ((and (eq (car event) 'key) (not sxcl-view-exit-query)
                          (zerop (minibuffer-depth))
                          (not (eq sxcl-view-frame (selected-frame))))
                     ;; A compositor can decline a focus-frame request.
                     ;; Reconcile selection at a command boundary, then
                     ;; translate the physical key in its own frame.
                     (setq sxcl-view-pending packet budget 0)
                     (push (make-event 'misc-user
                                       (list 'function 'sxcl-view-control-event
                                             'object (list (car packet) 'focus)))
                           input))
                    ((eq (car event) 'decoration)
                     (setq sxcl-view-decoration (if (= (cadr event) 1) 'server 'client)))
                    ((eq (car event) 'size)
                     (sxcl-control-reset)
                     (setq sxcl-view-stamp nil sxcl-view-hits nil)
                     (unless (equal (cdr event) sxcl-view-size)
                       (setq sxcl-view-size (cdr event))
                       (setq sxcl-view-extent
                             (sxcl-lge-resize sxcl-lge-pane (car sxcl-view-size)
                                                 (cadr sxcl-view-size) sxcl-view-echo-height))))
                    ((and (eq (car event) 'motion) (not sxcl-view-drag)
                          (not sxcl-view-selection))
                     (apply 'sxcl-control-move (cdr event)))
                    ((or (memq (car event) '(focus composition request-close press release middle motion wheel-down wheel-up
                                              wheel-left wheel-right))
                         (and (eq (car event) 'key) (not sxcl-view-exit-query)
                              (zerop (minibuffer-depth))
                              (or sxcl-menu-open (= (cadr event) -14))))
                     ;; The next key may belong to a newly opened menu or
                     ;; minibuffer. Let this event run before translating it.
                     (setq budget 0)
                     (push (make-event 'misc-user
                                       (list 'function 'sxcl-view-control-event
                                             'object packet)) input))
                    ((and input (eq (car event) 'key) (= (cadr event) -4))
                     ;; An earlier key in this batch might open or close
                     ;; the minibuffer. Resolve Escape after it runs.
                     (setq sxcl-view-pending packet budget 0))
                    ((eq (car event) 'key)
                     (let ((key (apply 'sxcl-view-event (cdr event))))
                       (when key (push key input))))))
            (sxcl-view-restore)
            (when input
              (mapc #'enqueue-command-event (nreverse input)))
            (when sxcl-lge-pane (sxcl-view-arm-input)))
        (error (sxcl-view-restore)
               (unless (memq initial-window-system '(wayland sdl))
                 (sxcl-view-detach))
               (message "LGE view: %s" (error-message-string problem)))))))

;; Keep launchers built before the LGE switch working.
(defalias 'sxcl-harbor-open 'sxcl-lge-open)
(defalias 'sxcl-harbor-close 'sxcl-lge-close)
(defalias 'sxcl-harbor-inspect 'sxcl-lge-inspect)

(defun sxcl-lge-open ()
  "Open the LGE editor view."
  (interactive)
  (unless sxcl-view-timer
    (unless (featurep 'sxview)
      (load-module-file
       (expand-file-name "wayland/sxview.so"
                         (or (getenv "SXCL_BUILD_ROOT")
                             (expand-file-name ".build" sxcl-directory)))))
    (unless (sxview-open) (error "Cannot open the graphical view"))
    (condition-case problem
        (progn
          (unless sxcl-view-defaults
            (setq sxcl-view-defaults (vconcat (mapcar 'symbol-value sxcl-view-locals))))
          (sxcl-view-register (selected-frame))
          (when (memq initial-window-system '(wayland sdl))
            (dolist (frame (frame-list))
              (unless (eq frame (selected-frame)) (sxcl-view-register frame)))
            (add-hook 'create-frame-hook 'sxcl-view-register))
          (setq sxcl-view-cell (and (memq (frame-type) '(wayland sdl))
                                    (sxview-cell-width sxcl-view-font-size))
                sxcl-view-stamp nil)
          (let ((fd (sxview-watch-fd)))
            (when fd
              (setq sxcl-view-watch (connect-file-descriptor "sxcl-wayland" nil fd fd))
              (set-process-filter sxcl-view-watch 'sxcl-view-readable t)
              (process-kill-without-query sxcl-view-watch)))
          ;; The fallback services clipboard transfers and changes
          ;; made outside the command loop, even on a quiet seat.
          (let ((interval (cond (sxcl-view-watch 0.05) ((eq initial-window-system 'sdl) 0.008) (t 0.02))))
            (setq sxcl-view-timer (add-timeout interval 'sxcl-view-pump nil interval)))
          (add-hook 'pre-command-hook 'sxcl-view-check-arrow)
          (add-hook 'after-idle-redisplay-hook 'sxcl-view-present)
          (when (memq initial-window-system '(wayland sdl))
            (setq sxcl-view-idle-gc (run-with-idle-timer 0.35 t 'sxcl-view-collect)))
          (sxcl-view-clipboard t)
          (add-hook 'kill-emacs-hook 'sxcl-view-detach))
      (error (sxcl-view-detach) (signal (car problem) (cdr problem))))))
