;;; Live Harbor view of the selected SXEmacs frame. GPL-3.0-or-later
(load (expand-file-name "harbor/import.el" sxcl-directory) nil t)
(load (expand-file-name "paint.el" sxcl-harbor-dir) nil t)
(load (expand-file-name "menu.el" sxcl-harbor-dir) nil t)
(sxcl-load-file (expand-file-name "pane.sxcl" sxcl-harbor-dir))

(defvar sxcl-view-timer nil)
(defvar sxcl-view-stamp nil)
(defvar sxcl-view-size nil)
(defvar sxcl-view-decoration nil
  "Negotiated Wayland decoration mode, or nil when unsupported.")
(defvar sxcl-view-running nil)
(defvar sxcl-view-main nil)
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
  ;; Shift-Insert and C-S-v follow the same local bindings as C-y.
  (when (or (and (= n -15) (= mods 8))
            (and (= mods 9) (memq n (list (char-int ?v) (char-int ?V)))))
    (setq n (char-int ?y) mods 1))
  (let ((key (cond ((< n 0) (aref sxcl-view-keys (- n)))
                   ((and (= n 32) (zerop mods)) 'space)
                   (t (ucs-char n))))
        flags)
    (when (/= 0 (logand mods 1)) (push 'control flags))
    (when (/= 0 (logand mods 2)) (push 'meta flags))
    (when (/= 0 (logand mods 4)) (push 'super flags))
    (when (/= 0 (logand mods 8)) (push 'shift flags))
    (when key (character-to-event (append flags (list key))))))

(defun sxcl-harbor-close ()
  "Close the optional view, leaving the editor and buffers running."
  (interactive)
  (when sxcl-view-timer (disable-timeout sxcl-view-timer))
  (setq sxcl-view-timer nil sxcl-view-size nil sxcl-view-decoration nil sxcl-view-main nil
        sxcl-view-stamp nil sxcl-view-hits nil sxcl-harbor-pane nil)
  (sxcl-control-reset)
  (sxcl-view-clipboard nil)
  (when (fboundp 'sxview-close) (sxview-close)))

(defun sxcl-view-draw ()
  (let* ((active (selected-window))
         (mini (eq active (minibuffer-window)))
         (sxcl-view-prompt
          (when mini
            (with-current-buffer (window-buffer active)
              (concat (sxview-prompt) (buffer-string) "|"))))
         (sxcl-view-echo (or (and sxcl-menu-open "RET  Choose     Arrows  Navigate     ESC  Cancel")
                             (nth 3 (assoc sxcl-control-hover sxcl-tool-specs))
                             (let ((msg (current-message)))
                               (unless (and msg (string-match "^Loading " msg)) msg))))
         (windows (sxcl-view-snapshots))
         (buffer (if (and mini (buffer-live-p sxcl-view-main))
                     sxcl-view-main (window-buffer active))))
    (setq sxcl-view-main buffer)
    (with-current-buffer buffer
      (let ((stamp (list sxcl-view-size active windows
                         sxcl-view-prompt sxcl-view-echo sxcl-menu-open
                         sxcl-menu-index sxcl-control-down sxcl-control-hover)))
        (when (and (not (equal sxcl-view-stamp stamp)) (sxview-begin))
          (unwind-protect
              (progn (sxcl-harbor-paint sxcl-harbor-pane buffer windows)
                     (setq sxcl-view-stamp stamp))
            (sxview-end)))))))

(defun sxcl-view-control-event (event)
  (if (eq (car event) 'key)
      (apply 'sxcl-menu-key (cdr event))
    (sxcl-control-pointer event)))

(defun sxcl-view-pump (unused)
  ;; Timer callbacks run on the command loop. Never enter a second event
  ;; loop or interpret a key inside a native callback.
  (when (and sxcl-harbor-pane (not sxcl-view-running))
    (let ((sxcl-view-running t) (budget 128) event input)
      (condition-case problem
          (progn
            (while (and sxcl-harbor-pane (> budget 0) (setq event (sxview-event)))
              (setq budget (1- budget))
              (cond ((eq (car event) 'close) (sxcl-harbor-close))
                    ((eq (car event) 'decoration)
                     (setq sxcl-view-decoration (if (= (cadr event) 1) 'server 'client)))
                    ((eq (car event) 'size)
                     (sxcl-control-reset)
                     (setq sxcl-view-stamp nil sxcl-view-hits nil)
                     (unless (equal (cdr event) sxcl-view-size)
                       (setq sxcl-view-size (cdr event))
                       (apply 'sxcl-harbor-resize sxcl-harbor-pane sxcl-view-size)))
                    ((and (eq (car event) 'motion) (not sxcl-view-drag)
                          (not sxcl-view-selection))
                     (apply 'sxcl-control-move (cdr event)))
                    ((or (memq (car event) '(press release motion wheel-down wheel-up
                                              wheel-left wheel-right))
                         (and (eq (car event) 'key) (zerop (minibuffer-depth))
                              (or sxcl-menu-open (= (cadr event) -14))))
                     ;; The next key may belong to a newly opened menu or
                     ;; minibuffer. Let this event run before translating it.
                     (setq budget 0)
                     (push (make-event 'misc-user
                                       (list 'function 'sxcl-view-control-event
                                             'object event)) input))
                    ((eq (car event) 'key)
                     (let ((key (apply 'sxcl-view-event (cdr event))))
                       (when key (push key input))))))
            (when input
              (setq unread-command-events (append unread-command-events (nreverse input))))
            (when sxcl-view-size (save-match-data (sxcl-view-draw))))
        (error (sxcl-harbor-close)
               (message "Harbor view: %s" (error-message-string problem)))))))

(defun sxcl-harbor-open ()
  "Show a Harbor view of this session. The terminal remains usable."
  (interactive)
  (unless sxcl-view-timer
    (unless (featurep 'sxview)
      (load-module-file
       (expand-file-name "harbor/wayland/sxview.so"
                         (or (getenv "SXCL_BUILD_ROOT")
                             (expand-file-name ".build" sxcl-directory)))))
    (unless (sxview-open) (error "Cannot open the graphical view"))
    (condition-case problem
        (progn
          (setq sxcl-harbor-pane (sxcl-harbor-new (current-buffer))
                sxcl-view-timer (add-timeout 0.02 'sxcl-view-pump nil 0.02))
          (sxcl-view-clipboard t)
          (add-hook 'kill-emacs-hook 'sxcl-harbor-close))
      (error (sxcl-harbor-close) (signal (car problem) (cdr problem))))))
