;;; Keys, colors and display rows shared by all graphical devices. GPL-3.0-or-later
(defvar sxcl-view-exit-query nil
  "Minibuffer depth before a standalone close request, or nil when idle.")
(defconst sxcl-view-keys
  [nil return backspace tab escape left right up down home end delete prior next f10 insert])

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

(let ((source (expand-file-name "display-rows.el" sxcl-directory))
      (compiled (expand-file-name "wayland/display-rows.elc"
                  (or (getenv "SXCL_BUILD_ROOT") (expand-file-name ".build" sxcl-directory)))))
  (load (if (and (file-readable-p compiled) (not (file-newer-than-file-p source compiled)))
            compiled source) nil t t))
