;;; Lucid-style controls for the Harbor pane. GPL-3.0-or-later

;; Each strip is a Harbor row. Nil allocates the remaining width.
(defvar sxcl-menu-specs
  '(("File" 40 ["%_Open File..." find-file] ["Open %_Directory..." dired]
     ["%_Recent File..." sxcl-recent-file] ["Resume Last File" sxcl-resume]
     "---" ["%_Save" save-buffer] ["Save %_As..." write-file]
     ["Save Some Buffers" save-some-buffers] "---" ["%_Kill Buffer..." kill-buffer]
     ["Close Window" sxcl-harbor-request-close])
    ("Edit" 41 ["%_Undo" undo] "---" ["Cu%_t" kill-region :active (region-exists-p)]
     ["%_Copy" copy-region-as-kill :active (region-exists-p)]
     ["%_Paste" yank :active (or kill-ring (sxview-clipboard-p))]
     ["Select %_All" mark-whole-buffer] "---" ["%_Search..." isearch-forward]
     ["%_Replace..." query-replace])
    ("View" 47 ["%_Other Window" other-window] ["Split %_Vertically" split-window-vertically]
     ["Split %_Horizontally" split-window-horizontally] ["%_Delete Other Windows" delete-other-windows]
     "---" ["%_Inspect Harbor Pane" sxcl-harbor-inspect])
    ("Cmds" 52 ["%_Execute Command..." execute-extended-command]
     ["Go to %_Line..." goto-line] ["%_Evaluate Expression..." eval-expression]
     ["%_Shell Command..." shell-command])
    ("Tools" 51 ["%_Compile Definition" sxcl-compile-defun] ["%_Debug Definition" sxcl-debug-defun]
     ["%_Inspect Buffer" sxcl-inspect-buffer] ["Inspect %_Harbor" sxcl-harbor-inspect])
    ("Options" 69 ["%_Read Only" toggle-read-only] ["%_Font Lock" font-lock-mode]
     ["%_Truncate Lines" toggle-truncate-lines] ["%_Customize..." customize])
    ("Buffers" 64 ["%_Switch to Buffer..." switch-to-buffer] ["%_List Buffers" list-buffers]
     ["%_Kill Buffer..." kill-buffer] ["Open S%_cratch" sxcl-scratch])
    ("SXCL" 49) nil
    ("Help" 50 ["%_Describe Mode" describe-mode] ["Describe %_Key..." describe-key]
     ["Describe %_Function..." describe-function] ["%_Info" info])))

(defvar sxcl-tool-specs
  '(("file" 32 find-file "Open file") ("folder" 32 dired "Open directory")
    ("disk" 32 save-buffer "Save buffer") ("cut" 32 kill-region "Cut region")
    ("copy" 32 copy-region-as-kill "Copy region") ("paste" 32 yank "Paste")
    ("undo" 32 undo "Undo") ("replace" 32 query-replace "Query replace")
    ("compile" 32 sxcl-compile-defun "Compile definition")
    ("debug" 32 sxcl-debug-defun "Debug definition") nil
    ("info-def" 32 info "Info")))

(defvar sxcl-menu-open nil)
(defvar sxcl-menu-accelerating nil)
(defvar sxcl-menu-index nil)
(defvar sxcl-menu-items nil)
(defvar sxcl-menu-rows nil)
(defvar sxcl-menu-layouts nil)
(defvar sxcl-menu-left 0)
(defvar sxcl-menu-width 0)
(defvar sxcl-menu-bar nil)
(defvar sxcl-tool-bar nil)
(defvar sxcl-control-hover nil)
(defvar sxcl-control-down nil)

(defun sxcl-menu-close ()
  (setq sxcl-menu-accelerating nil sxcl-menu-open nil sxcl-menu-index nil sxcl-menu-rows nil sxcl-menu-items nil))

(defun sxcl-control-reset ()
  (sxcl-menu-close)
  (setq sxcl-view-drag nil sxcl-view-selection nil sxcl-control-down nil
        sxcl-control-hover nil sxcl-menu-bar nil sxcl-tool-bar nil sxcl-menu-layouts nil))

(defun sxcl-menu-shortcut (key)
  (let ((text (key-description key)))
    (or (cdr (assoc text '(("linefeed" . "C-j") ("C-c return" . "C-c RET")
                           ("C-c tab" . "C-c TAB"))))
        text)))

(defun sxcl-menu-item (entry)
  ;; Keep the original SXCL menu vectors, including their :active predicates.
  (when (vectorp entry)
    (let* ((raw (aref entry 0)) (cmd (aref entry 1))
           (at (string-match "%_" raw))
           (name (if at (concat (substring raw 0 at) (substring raw (+ at 2))) raw))
           (enabled (and (commandp cmd)
                         (or (< (length entry) 4) (eval (aref entry 3)))))
           (key (where-is-internal cmd nil t)))
      (list name (and enabled cmd) (or at 0) (and key (sxcl-menu-shortcut key))))))

(defun sxcl-menu-show (name)
  (when (equal (current-message) "Quit") (clear-message))
  (let* ((entries (if (equal name "SXCL") (cdr sxcl-native-menu)
                    (cddr (assoc name sxcl-menu-specs))))
         (items (mapcar 'sxcl-menu-item entries))
         (width (min 294 (car sxcl-view-size)))
         (x (min (- (car sxcl-view-size) width) (cadr (assoc name sxcl-menu-bar))))
         (height (max 15 (min 26 (/ (- (cadr sxcl-view-size) 40)
                                    (max 1 (count-if 'identity items))))))
         ;; Keep one layout per title. Recheck predicates and key bindings
         ;; on every open. Harbor's buttons call back by current row index.
         (key (list items x width height))
         (prior (assoc name sxcl-menu-layouts))
         (rows (if (and prior (equal key (cadr prior))) (nth 2 prior)
                 (let ((new (sxcl-harbor-popup
                             (mapcar (lambda (item)
                                       (if item (cons (car item) (cadr item)) :separator))
                                     items) (+ x 2) 30 (- width 4) height)))
                   (setq sxcl-menu-layouts (cons (list name key new)
                                                 (delq prior sxcl-menu-layouts)))
                   new))))
    (setq sxcl-menu-accelerating nil sxcl-menu-items items sxcl-menu-open name sxcl-menu-left x
          sxcl-menu-width width sxcl-menu-rows rows
          sxcl-menu-index (position-if 'cadr items))))

(defun sxcl-menu-command (command)
  (sxcl-menu-close)
  (setq this-command command)
  (command-execute command))

(defun sxcl-menu-choose (index)
  (let ((command (cadr (nth index sxcl-menu-items))))
    (when command (sxcl-menu-command command))))

(defun sxcl-control-activate (kind spec)
  (if (eq kind :menu)
      (if (equal sxcl-menu-open (car spec)) (sxcl-menu-close)
        (sxcl-menu-show (car spec)))
    (sxcl-menu-command (nth 2 spec))))

(defun sxcl-strip-hit (x strip)
  (find-if (lambda (item) (and (>= x (cadr item)) (< x (nth 2 item)))) strip))

(defun sxcl-control-hit (x y)
  (cond ((or (< x 0) (< y 0)) nil)
        ((and sxcl-menu-open (>= y 29)
              (<= sxcl-menu-left x) (< x (+ sxcl-menu-left sxcl-menu-width))
              (< y (+ 2 (cadr (car (last sxcl-menu-rows))))))
         (let ((i (position-if (lambda (row) (and (<= (car row) y) (< y (cadr row))))
                               sxcl-menu-rows)))
           (if (and i (cadr (nth i sxcl-menu-items))) i 'disabled)))
        ((< y 31) (car (sxcl-strip-hit x sxcl-menu-bar)))
        ((and (< y 67) (not sxcl-menu-open)) (car (sxcl-strip-hit x sxcl-tool-bar)))))

(defun sxcl-control-move (x y)
  (let ((hit (sxcl-control-hit x y)))
    (setq sxcl-control-hover hit)
    (when sxcl-menu-open
      (cond ((integerp hit) (setq sxcl-menu-index hit))
            ((and (stringp hit) (not (equal hit sxcl-menu-open))) (sxcl-menu-show hit))))))

(defun sxcl-menu-invoke (index)
  (when (cadr (nth index sxcl-menu-items))
    (sxcl-harbor-activate (nth 2 (nth index sxcl-menu-rows)))))

(defun sxcl-control-pointer (event)
  (let* ((type (car event)) (x (cadr event)) (y (nth 2 event))
         (hit (sxcl-control-hit x y)))
    (cond
     ((eq type 'motion)
      (cond (sxcl-view-selection (sxcl-view-select-to x y))
            (sxcl-view-drag (sxcl-view-drag-to x y))))
     ((eq type 'release)
      (when sxcl-view-selection
        (sxcl-view-select-to x y)
        ;; Publish only a completed, nonempty drag. No kill-ring entry.
        (when (and sxcl-view-selection (region-exists-p)
                   (/= (point) (cdr sxcl-view-selection)))
          (sxview-copy (buffer-substring-no-properties (region-beginning) (region-end)) t))
        (setq sxcl-view-selection nil))
      (setq sxcl-view-drag nil)
      (when sxcl-menu-open (setq zmacs-region-stays t))
      (let ((down sxcl-control-down))
        (setq sxcl-control-down nil)
        (cond ((and down (integerp hit)) (sxcl-menu-invoke hit))
              ((and (stringp hit) (equal hit down) (assoc hit sxcl-tool-bar))
               (sxcl-harbor-activate (nth 3 (assoc hit sxcl-tool-bar)))))))
     ((> (minibuffer-depth) 0) nil)
     ((eq type 'middle)
      (unless (or hit sxcl-menu-open sxcl-view-drag sxcl-view-selection)
        (sxcl-view-paste-primary x y)))
     ((eq type 'press)
      (setq sxcl-control-down hit)
      (when hit (setq zmacs-region-stays t))
      (cond ((and (stringp hit) (assoc hit sxcl-menu-bar))
             (sxcl-harbor-activate (nth 3 (assoc hit sxcl-menu-bar))))
            (hit nil)
            (sxcl-menu-open (sxcl-menu-close))
            (t (sxcl-view-click x y))))
     ((not sxcl-menu-open)
      (sxcl-view-wheel x y (if (memq type '(wheel-down wheel-right)) 3 -3)
                       (memq type '(wheel-left wheel-right)))))))

(defun sxcl-menu-label (x baseline text color at size)
  (sxview-label x baseline text color size)
  (when at
    (let ((left (sxview-label -1024 -50 (substring text 0 at) color size))
          (width (sxview-label -1024 -50 (substring text at (1+ at)) color size)))
      (sxview-fill (+ x left) (1+ baseline) width 1 color))))

(defun sxcl-paint-strip (kind width buttons)
  (if (eq kind :menu)
      (progn
        (setq sxcl-menu-bar buttons)
        (sxcl-view-relief 0 0 width 31 'cyan 'gleam 'deep)
        (dolist (entry buttons)
          (let* ((name (car entry)) (x (cadr entry))
                 (active (equal name sxcl-menu-open)))
            (when (or active (equal name sxcl-control-hover))
              (sxcl-view-relief x 2 (- (nth 2 entry) x) 26 'cyan 'gleam 'deep))
            (sxcl-menu-label (+ x 7) 20 name (if active #xb00000 #x002633) 0 14))))
    (setq sxcl-tool-bar buttons)
    (sxcl-view-relief 0 31 width 36 'button 'rim 'shade)
    (dolist (entry buttons)
      (let* ((name (car entry)) (x (cadr entry))
             (down (equal name sxcl-control-down))
             (offset (if down 1 0)))
        (sxcl-view-relief x 31 32 36 (if (equal name sxcl-control-hover) 'silver 'button)
                          (if down 'shade 'rim) (if down 'rim 'shade))
        (sxview-icon (+ x 16 offset) (+ 49 offset) name)))))

(defun sxcl-menu-paint ()
  (when sxcl-menu-open
    (let* ((x sxcl-menu-left) (w sxcl-menu-width) (i 0)
           (bottom (cadr (car (last sxcl-menu-rows)))))
      (sxcl-view-relief x 28 w (- bottom 26) 'cyan 'gleam 'deep)
      (dolist (row sxcl-menu-rows)
        (let* ((entry (nth i sxcl-menu-items)) (y (car row)) (h (- (cadr row) y))
               (active (eq i sxcl-menu-index))
               (color (cond (active #xb00000) ((cadr entry) #x002633) (t #x17838b)))
               (baseline (+ y (/ h 2) 5)))
          (if entry
              (progn
                (when active (sxcl-view-relief (+ x 2) y (- w 4) h 'cyan 'gleam 'deep))
                (sxcl-menu-label (+ x 9) baseline (car entry) color (nth 2 entry) 14)
                (when (nth 3 entry)
                  (sxview-label (+ x w -68) baseline (nth 3 entry) color 13)))
            (sxcl-view-box (+ x 2) y (- w 4) 1 'deep)
            (sxcl-view-box (+ x 2) (1+ y) (- w 4) 1 'gleam)))
        (setq i (1+ i))))))

(defun sxcl-menu-next (delta)
  (let ((i (or sxcl-menu-index 0)) (n (length sxcl-menu-items)))
    (catch 'enabled
      (dotimes (step n)
        (setq i (mod (+ i delta) n))
        (when (cadr (nth i sxcl-menu-items))
          (throw 'enabled (setq sxcl-menu-index i)))))))

(defun sxcl-menu-key (code mods)
  (cond ((or (= code -4) (and (= mods 1) (memq code '(103 71)))) (sxcl-menu-close))
        ((= code -14)
         (if sxcl-menu-open (sxcl-menu-close)
           (sxcl-menu-show "File")
           (setq sxcl-menu-accelerating t)))
        ((= code -1) (when sxcl-menu-index (sxcl-menu-invoke sxcl-menu-index)))
        ((memq code '(-7 -8)) (sxcl-menu-next (if (= code -7) -1 1)))
        ((memq code '(-5 -6))
         (let* ((names (mapcar 'car sxcl-menu-bar))
                (index (position sxcl-menu-open names :test 'equal)))
           (sxcl-menu-show (nth (mod (+ index (if (= code -5) -1 1)) (length names)) names))))
        ((and (> code 0) (< code 128))
         (let* ((key (downcase (int-to-char code)))
                (title (find-if (lambda (s) (eq key (downcase (aref (car s) 0)))) sxcl-menu-bar))
                (i (position-if (lambda (item)
                                  (and (cadr item)
                                       (eq key (downcase (aref (car item) (nth 2 item))))))
                                sxcl-menu-items)))
           (cond ((and title sxcl-menu-accelerating) (sxcl-menu-show (car title)))
                 (i (sxcl-menu-invoke i))
                 (title (sxcl-menu-show (car title))))))))
