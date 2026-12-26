;;; Lucid-style controls for the LGE pane. GPL-3.0-or-later

;; Each strip is a LGE row. Nil allocates the remaining width.
(defvar sxcl-menu-specs
  '(("File" 40 ["%_Open File..." find-file] ["Open %_Directory..." dired]
     ["%_Recent File..." sxcl-recent-file] ["Resume Last File" sxcl-resume]
     "---" ["%_Save" save-buffer] ["Save %_As..." write-file]
     ["Save Some Buffers" save-some-buffers] "---" ["%_Kill Buffer..." kill-buffer]
     ["Close Window" sxcl-lge-request-close])
    ("Edit" 41 ["%_Undo" undo] "---" ["Cu%_t" kill-region :active (region-exists-p)]
     ["%_Copy" copy-region-as-kill :active (region-exists-p)]
     ["%_Paste" yank :active (or kill-ring (eq initial-window-system 'client) (sxview-clipboard-p))]
     ["Select %_All" mark-whole-buffer] "---" ["%_Search..." isearch-forward]
     ["%_Replace..." query-replace])
    ("View" 47 ["%_Other Window" other-window] ["Split %_Vertically" split-window-vertically]
     ["Split %_Horizontally" split-window-horizontally] ["%_Delete Other Windows" delete-other-windows]
     "---" ["New %_Frame" make-frame :active (memq (frame-type) '(wayland sdl))]
     ["%_Next Frame" other-frame :active (cdr (frame-list))]
     ["%_Inspect LGE Pane" sxcl-lge-inspect :active (fboundp 'sxcl-lge-inspect)])
    ("Cmds" 52 ["%_Execute Command..." execute-extended-command]
     ["Go to %_Line..." goto-line] ["%_Evaluate Expression..." eval-expression]
     ["%_Shell Command..." shell-command])
    ("Tools" 51 ["%_Compile Definition" sxcl-compile-defun] ["%_Debug Definition" sxcl-debug-defun]
     ["%_Inspect Buffer" sxcl-inspect-buffer] ["Inspect %_LGE" sxcl-lge-inspect :active (fboundp 'sxcl-lge-inspect)])
    ("Options" 69 ["%_Read Only" toggle-read-only] ["%_Font Lock" font-lock-mode]
     ["%_Truncate Lines" toggle-truncate-lines] ["%_Customize..." customize])
    ("Buffers" 64 ["%_Switch to Buffer..." switch-to-buffer] ["%_List Buffers" list-buffers]
     ["%_Kill Buffer..." kill-buffer] ["Open S%_cratch" sxcl-scratch])
    ("SXCL" 49) nil
    ("Help" 50 ["%_Describe Mode" describe-mode] ["Describe %_Key..." describe-key]
     ["Describe %_Function..." describe-function] ["%_Info" info]
     ["%_Symacs Manual" sxcl-manual] ["What's %_New in Symacs" view-emacs-news])))

(defvar sxcl-tool-specs
  '(("file" 32 find-file "Open file") ("folder" 32 dired "Open directory")
    ("disk" 32 save-buffer "Save buffer") ("cut" 32 kill-region "Cut region")
    ("copy" 32 copy-region-as-kill "Copy region") ("paste" 32 yank "Paste")
    ("undo" 32 undo "Undo") ("replace" 32 query-replace "Query replace")
    ("compile" 32 sxcl-compile-defun "Compile definition")
    ("debug" 32 sxcl-debug-defun "Debug definition") nil
    ("info-def" 32 info "Info")))

(defvar sxcl-menu-open nil)
(defvar sxcl-menu-stack nil)
(defvar sxcl-menu-source nil)
(defvar sxcl-menu-maps nil)
(defvar sxcl-menu-groups nil)
(defvar sxcl-menu-titles nil)
(defvar sxcl-menu-revision 0)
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
  (setq sxcl-menu-source nil sxcl-menu-stack nil sxcl-menu-accelerating nil sxcl-menu-open nil sxcl-menu-index nil sxcl-menu-rows nil sxcl-menu-items nil))

(defun sxcl-control-reset ()
  (sxcl-lge-cancel-input sxcl-lge-pane)
  (sxcl-menu-close)
  (setq sxcl-view-drag nil sxcl-view-selection nil sxcl-control-down nil
        sxcl-control-hover nil sxcl-menu-maps nil sxcl-menu-titles nil sxcl-menu-bar nil sxcl-tool-bar nil sxcl-menu-layouts nil))

(defun sxcl-menu-shortcut (key)
  (let ((text (key-description key)))
    (or (cdr (assoc text '(("linefeed" . "C-j") ("C-c return" . "C-c RET")
                           ("C-c tab" . "C-c TAB"))))
        text)))

(defun sxcl-menu-binding (binding)
  "Convert a keymap binding to a menu vector without running its command."
  (cond ((eq (car-safe binding) 'menu-item)
         (vconcat (cdr binding)))
        ((stringp (car-safe binding)) (vector (car binding) (cdr binding)))
        ((keymapp binding)
         (let ((title (keymap-prompt binding)))
           (when title (vector title binding))))))

(defun sxcl-menu-entries (map)
  (let (rows)
    (map-keymap (lambda (key binding)
                  (let ((row (sxcl-menu-binding binding)))
                    (when row (push row rows)))) map)
    (nreverse rows)))

(defun sxcl-menu-value (form)
  ;; One package's unavailable predicate must not disable the menubar.
  (condition-case nil (eval form) (error nil)))

(defun sxcl-menu-mode-groups (maps)
  (let (seen groups)
    (while maps
      (let ((map (pop maps)))
        (when (and (keymapp map) (not (memq map seen)))
          (push map seen)
          (setq maps (append (keymap-parents map) maps))
          (let ((bar (lookup-key map [menu-bar])))
            (when (keymapp bar)
              (dolist (entry (sxcl-menu-entries bar))
                (let ((title (aref entry 0)) (sub (aref entry 1)))
                  (when (and (stringp title) (> (length title) 0) (keymapp sub)
                             (not (assoc title groups)))
                    (push (cons title sub) groups)))))))))
    (nreverse groups)))

(defun sxcl-menu-sync ()
  ;; Native keymaps change in place. Inspect the active maps on a change,
  ;; and only re-lay the LGE strip if the actual titles have changed.
  (let* ((width (car sxcl-view-size))
         (maps (current-keymaps))
         (signature (list width keymap-tick maps)))
    (unless (equal signature sxcl-menu-maps)
      (let ((groups (sxcl-menu-mode-groups maps))
            (space (- width 50)) titles overflow)
        (dolist (spec (append (butlast sxcl-menu-specs 2)
                              (delq nil
                                    (mapcar (lambda (group)
                                              (unless (assoc (car group) sxcl-menu-specs)
                                                (list (car group)
                                                      (+ 19 (* 9 (string-width (car group)))))))
                                            groups))))
          (if (and (not overflow) (<= (cadr spec) space))
              (progn (push (list (car spec) (cadr spec)) titles)
                     (setq space (- space (cadr spec))))
            (push spec overflow)))
        (when overflow
          (while (and titles (< space 61))
            (let ((spec (pop titles)))
              (setq space (+ space (cadr spec)))
              (push spec overflow)))
          (push '("More" 61) titles)
          (push (cons "More"
                      (mapcar (lambda (row) (vector (car row) (cons :group (car row))))
                              (nreverse overflow))) groups))
        (setq titles (append (nreverse titles) '(nil ("Help" 50))))
        (unless (equal titles sxcl-menu-titles)
          (sxcl-menu-close)
          (unless (eq initial-window-system 'client)
            (sxcl-lge-set-menus sxcl-lge-pane titles width))
          (setq sxcl-menu-titles titles sxcl-menu-layouts nil))
        (setq sxcl-menu-maps signature sxcl-menu-groups groups)))))

(defun sxcl-menu-group (name)
  (let* ((group (cdr (assoc name sxcl-menu-groups)))
         (base (if (equal name "SXCL") (cdr sxcl-native-menu)
                 (cddr (assoc name sxcl-menu-specs))))
         (extra (if (keymapp group) (sxcl-menu-entries group) group)))
    (append base (and base extra '("---")) extra)))

(defun sxcl-menu-item (entry)
  "Resolve one native menu vector in the selected buffer."
  (cond
   ((stringp entry) nil)
   ((and (vectorp entry) (>= (length entry) 2))
    (let* ((raw (aref entry 0)) (cmd (aref entry 1))
           (props (nthcdr 2 (append entry nil)))
           (show (or (not (plist-member props :visible))
                     (sxcl-menu-value (plist-get props :visible))))
           (filter (plist-get props :filter))
           (button (plist-get props :button))
           (style (or (car-safe button) (plist-get props :style)))
           (enabled (cond ((and props (not (keywordp (car props))))
                           (sxcl-menu-value (car props)))
                          ((plist-member props :enable)
                           (sxcl-menu-value (plist-get props :enable)))
                          ((plist-member props :active)
                           (sxcl-menu-value (plist-get props :active)))
                          (t t))))
      (unless (stringp raw) (setq raw (sxcl-menu-value raw)))
      (when (and show filter)
        (setq cmd (condition-case nil (funcall filter cmd) (error nil)))
        (unless cmd (setq show nil)))
      (cond
       ((not (and show (stringp raw) (> (length raw) 0))) :hidden)
       ((string-match "\\`--" raw) nil)
       (t
        (let* ((at (string-match "%_" raw))
               (name (if at (concat (substring raw 0 at) (substring raw (+ at 2))) raw))
               (prefix (if (memq style '(toggle radio))
                           (if (sxcl-menu-value (or (cdr-safe button) (plist-get props :selected)))
                               "[x] " "[ ] ") ""))
               (submenu (or (keymapp cmd) (eq (car-safe cmd) :group)))
               (key (or (plist-get props :keys)
                        (and (not submenu) (commandp cmd) (where-is-internal cmd nil t)))))
          (list (concat prefix name)
                (and enabled (or submenu (commandp cmd) (consp cmd)) cmd)
                (+ (length prefix) (or at 0))
                (cond (submenu ">")
                      ((stringp key) key)
                      ((vectorp key) (sxcl-menu-shortcut key)))))))))
   (t :hidden)))

(defun sxcl-menu-show (name)
  (when (equal (current-message) "Quit") (clear-message))
  (setq sxcl-menu-stack nil sxcl-menu-open name)
  (sxcl-menu-page (delq :hidden (mapcar 'sxcl-menu-item (sxcl-menu-group name)))))

(defun sxcl-menu-page (items &optional selected)
  (let* ((name sxcl-menu-open)
         (width (min 318 (car sxcl-view-size)))
         (x (min (- (car sxcl-view-size) width) (cadr (assoc name sxcl-menu-bar))))
         (space (- (cadr sxcl-view-size) 36))
         (limit (max 2 (- (/ space 17) (if sxcl-menu-stack 1 0))))
         (visible (if (> (length items) limit)
                      (append (subseq items 0 (1- limit))
                              (list (list "More..." (cons :page (nthcdr (1- limit) items)) 0 ">")))
                    items))
         (visible (append (or visible '(("Empty" nil 0))) (and sxcl-menu-stack '(("Back" :back 0 "<")))))
         (lines (count-if 'identity visible))
         (height (max 15 (min 26 (/ (- space (* 2 (- (length visible) lines))) (max 1 lines)))))
         ;; Buttons dispatch by row number. Reuse geometry across different
         ;; menus with the same separators and enabled rows.
         (key (list (mapcar (lambda (item) (and item (if (cadr item) t :disabled))) visible)
                    x width height))
         (prior (assoc key sxcl-menu-layouts))
         (rows (cond ((eq initial-window-system 'client)
                      ;; The external client owns the widgets. Only retain
                      ;; row bounds here for menu paging and navigation.
                      (let ((y 30))
                        (mapcar (lambda (item)
                                  (list y (setq y (+ y (if item height 2)))))
                                visible)))
                     (prior (cdr prior))
                     (t
                       (let ((new (sxcl-lge-popup
                                   (mapcar (lambda (item)
                                             (if item (cons (car item) (and (cadr item) t)) :separator))
                                           visible) (+ x 2) 30 (- width 4) height)))
                         (push (cons key new) sxcl-menu-layouts)
                         (when (> (length sxcl-menu-layouts) 24)
                           (setcdr (nthcdr 23 sxcl-menu-layouts) nil))
                         new)))))
    (setq sxcl-menu-source items sxcl-menu-accelerating nil sxcl-menu-items visible sxcl-menu-left x
          sxcl-menu-width width sxcl-menu-rows rows
          sxcl-menu-index (or selected (position-if 'cadr visible))
          sxcl-menu-revision (1+ sxcl-menu-revision))))

(defun sxcl-menu-parent ()
  (let ((previous (pop sxcl-menu-stack)))
    (if previous (sxcl-menu-page (car previous) (cdr previous))
      (sxcl-menu-close))))

(defun sxcl-menu-command (command)
  (sxcl-menu-close)
  (setq this-command command)
  (command-execute command))

(defun sxcl-menu-choose (index)
  (let ((command (cadr (nth index sxcl-menu-items))))
    (cond ((eq command :back) (sxcl-menu-parent))
          ((or (keymapp command) (memq (car-safe command) '(:page :group)))
           (push (cons sxcl-menu-source sxcl-menu-index) sxcl-menu-stack)
           (sxcl-menu-page
            (if (eq (car-safe command) :page) (cdr command)
              (delq :hidden (mapcar 'sxcl-menu-item
                                    (if (keymapp command) (sxcl-menu-entries command)
                                      (sxcl-menu-group (cdr command))))))))
          ((commandp command) (sxcl-menu-command command))
          ((consp command) (sxcl-menu-close) (eval command)))))

(defun sxcl-control-activate (kind spec)
  (if (eq kind :menu)
      (if (equal sxcl-menu-open (car spec)) (sxcl-menu-close)
        (sxcl-menu-show (car spec)))
    (sxcl-menu-command (nth 2 spec))))

(defun sxcl-control-hit (x y)
  (cond ((or (< x 0) (< y 0)) nil)
        ((and sxcl-menu-open (>= y 29)
              (<= sxcl-menu-left x) (< x (+ sxcl-menu-left sxcl-menu-width))
              (< y (+ 2 (cadr (car (last sxcl-menu-rows))))))
         (let ((i (position-if (lambda (row) (and (<= (car row) y) (< y (cadr row))))
                               sxcl-menu-rows)))
           (if (and i (cadr (nth i sxcl-menu-items))) i 'disabled)))
        ((and sxcl-lge-pane (or (< y 31) (and (< y 67) (not sxcl-menu-open))))
         (sxcl-lge-hit sxcl-lge-pane x y))))

(defun sxcl-control-move (x y)
  (let ((hit (sxcl-control-hit x y)))
    (setq sxcl-control-hover hit)
    (when sxcl-menu-open
      (cond ((integerp hit) (setq sxcl-menu-index hit))
            ((and (stringp hit) (not (equal hit sxcl-menu-open))) (sxcl-menu-show hit))))))

(defun sxcl-menu-invoke (index)
  (when (cadr (nth index sxcl-menu-items))
    (if (eq initial-window-system 'client)
        (sxcl-menu-choose index)
      (sxcl-lge-activate (nth 2 (nth index sxcl-menu-rows))))))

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
                   (/= (point) (mark)))
          (sxview-copy (buffer-substring-no-properties (region-beginning) (region-end)) t))
        (setq sxcl-view-selection nil))
      (setq sxcl-view-drag nil)
      (when sxcl-menu-open (setq zmacs-region-stays t))
      (let ((down sxcl-control-down))
        (setq sxcl-control-down nil)
        (cond ((and down (integerp hit)) (sxcl-menu-invoke hit))
              ((and (stringp down) (assoc down sxcl-tool-bar))
               (sxcl-lge-tool-event sxcl-lge-pane :up x y)))))
     ((> (minibuffer-depth) 0) nil)
     ((eq type 'middle)
      (unless (or hit sxcl-menu-open sxcl-view-drag sxcl-view-selection)
        (sxcl-view-paste-primary x y)))
     ((eq type 'press)
      (setq sxcl-control-down hit)
      (when hit (setq zmacs-region-stays t))
      (cond ((and (stringp hit) (assoc hit sxcl-menu-bar))
             (sxcl-lge-activate (nth 3 (assoc hit sxcl-menu-bar))))
            ((and (stringp hit) (assoc hit sxcl-tool-bar))
             (sxcl-lge-tool-event sxcl-lge-pane :down x y))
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
  (cond ((and sxcl-menu-stack (memq code '(-4 -5))) (sxcl-menu-parent))
        ((and (= code -6) sxcl-menu-index
              (equal (nth 3 (nth sxcl-menu-index sxcl-menu-items)) ">"))
         (sxcl-menu-invoke sxcl-menu-index))
        ((or (= code -4) (and (= mods 1) (memq code '(103 71)))) (sxcl-menu-close))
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
