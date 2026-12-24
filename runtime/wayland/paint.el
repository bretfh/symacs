;;; LGE drawing for SXEmacs display lines. GPL-3.0-or-later

;; A frame snapshot is a list of SXEmacs leaf windows in reading order.
;; No split ratios, scroll positions or cursors are owned by this view.
(defstruct sxcl-leaf window buffer edges point start end hscroll modeline stamp rows)
(defstruct sxcl-hit leaf left top width height pitch cell skip rows vertical horizontal fringe maps)
(defvar sxcl-left-fringe-width 0)
(defvar sxcl-left-fringe-action nil)
(defstruct sxcl-bar horizontal extent thumb travel range)
(defstruct sxcl-drag leaf bar grab origin)
(defvar sxcl-view-drag nil "Scrollbar grab until release or a change of window geometry.")
(defvar sxcl-view-selection nil "Text hit and starting display cell during a left-button drag.")
(defvar sxcl-view-hits nil "Text rectangles of the last painted frame.")
(defvar sxcl-view-echo nil)
(defvar sxcl-view-prompt nil)
(defvar sxcl-view-mini nil "Count, inline suffix and styled rows from minibuffer overlays.")
(defvar sxcl-view-echo-height 30)

(defvar sxcl-view-scheme
  '((paper . #x020405) (silver . #xd9d9d9) (ink . #x171717) (cyan . #x28e4e5)
    (gleam . #x60fcfd) (deep . #x158487)
    (text . #xefefed) (cursor . #xff6161)
    (name . #x36eeee) (major . #x770000) (minor . #x085828)
    (raised . #xffffff) (shadow . #x828282) (button . #xcccccc)
    (rim . #xf5f5f5) (shade . #x7a7a7a) (trough . #xa9a9a9)
    (selection . #x214d79) (match . #xffcf55) (annotation . #xa6b4bb)
    (zmacs-region . #x214d79) (highlight . #x154655) (isearch . #xffcc33)
    (font-lock-comment-face . #x45c6ca) (font-lock-doc-string-face . #xa7e8a1)
    (font-lock-string-face . #xa7e8a1) (font-lock-function-name-face . #xffcf55)
    (font-lock-variable-name-face . #x88d8ff) (font-lock-keyword-face . #xff95dd)
    (font-lock-builtin-face . #xdab4ff) (font-lock-constant-face . #xffa985)
    (magit-section-heading . #xffcf55) (magit-section-heading-selection . #xffcf55)
    (magit-branch-local . #x36eeee) (magit-hash . #xa6b4bb)
    (magit-diff-file-heading . #x88d8ff) (magit-diff-file-heading-highlight . #x88d8ff)
    (magit-diff-hunk-heading . #xdab4ff) (magit-diff-hunk-heading-highlight . #xdab4ff)
    (magit-diff-added . #xa7e8a1) (magit-diff-added-highlight . #xa7e8a1)
    (magit-diff-removed . #xff8585) (magit-diff-removed-highlight . #xff8585)
    (font-lock-type-face . #x72d9ff) (font-lock-reference-face . #x72d9ff)))

(defvar sxcl-view-theme-colors (make-hash-table :test 'eq))
(defvar sxcl-view-theme-revision -1)

(defun sxcl-view-theme-color (key)
  ;; This runs once per style span (or cell for shaped text).
  (when custom-enabled-themes
    (unless (eq sxcl-view-theme-revision custom-theme-revision)
      (clrhash sxcl-view-theme-colors)
      (setq sxcl-view-theme-revision custom-theme-revision))
    (let ((color (gethash key sxcl-view-theme-colors 'missing)))
      (when (eq color 'missing)
        (let* ((face (cond ((memq key '(text paper nil)) 'default)
                           ((memq key '(selection zmacs-region)) 'region)
                           (t key)))
               (attr (if (memq key '(selection zmacs-region highlight isearch paper cursor))
                         :background :foreground))
               (rgb (custom-enabled-face-attribute face attr t)))
          (setq color (and (stringp rgb) (= (length rgb) 7) (= (aref rgb 0) ?#)
                           (string-to-number (substring rgb 1) 16)))
          (puthash key color sxcl-view-theme-colors)))
      color)))

(defun sxcl-view-face (face)
  "Choose a named foreground, respecting relative faces and old face names."
  (when (consp face)
    (let ((layers face))
      (while (and custom-enabled-themes (cdr-safe layers)
                  (not (sxcl-view-theme-color (car layers))))
        (setq layers (cdr layers)))
      (setq face (car layers))))
  (when (facep face) (setq face (face-name face)))
  (when (symbolp face)
    (let ((specs (and (boundp 'face-remapping-alist)
                      (cdr (assq face face-remapping-alist)))))
      (while (consp specs)
        (let ((spec (car specs)))
          (when (consp spec) (setq spec (car spec)))
          (if (assq spec sxcl-view-scheme)
              (setq face spec specs nil)
            (setq specs (cdr specs))))))
    ;; Follow the unconditional defface fallback until it names a color
    ;; known by the current scheme. Avoid loops in user-defined faces.
    (let (seen parent)
      (while (and face (symbolp face) (not (sxcl-view-theme-color face))
                  (not (assq face sxcl-view-scheme))
                  (not (memq face seen))
                  (setq parent (or (get face 'face-alias)
                                   (let ((attrs (cdr (assq t (get face 'face-defface-spec)))))
                                     (plist-get (if (consp (car attrs)) (car attrs) attrs)
                                                :inherit)))))
        (push face seen)
        (setq face (if (consp parent) (car parent) parent)))
      (if (eq face 'region) 'zmacs-region face))))

(defun sxcl-view-color (key)
  (or (sxcl-view-theme-color key) (cdr (assq key sxcl-view-scheme))
      (sxcl-view-theme-color 'text) (cdr (assq 'text sxcl-view-scheme))))
(defun sxcl-view-box (x y w h color)
  (sxview-fill x y w h (sxcl-view-color color)))
(defun sxcl-view-write (x y text color &optional size)
  (sxview-text x y text (sxcl-view-color color) (or size 16)))

(defun sxcl-view-mini-row (string start end)
  "Snapshot a line and its face runs.  Face changes must invalidate the frame
even if the characters have not changed."
  (let ((pos start) runs selected)
    (while (< pos end)
      (let* ((next (next-single-property-change pos 'face string end))
             (face (get-text-property pos 'face string))
             (faces (if (listp face) face (list face)))
             (color 'text))
        (dolist (name faces)
          (when (facep name) (setq name (face-name name)))
          (cond ((memq name '(vertico-current highlight region)) (setq selected t))
                ((memq name '(shadow completions-annotations marginalia-documentation))
                 (setq color 'annotation))
                ((memq name '(orderless-match-face-0 orderless-match-face-1
                              orderless-match-face-2 orderless-match-face-3
                              completions-common-part match))
                 (setq color 'match))
                ((memq name '(completions-first-difference font-lock-function-name-face))
                 (setq color 'cyan))))
        (push (cons color (substring-no-properties string pos next)) runs)
        (setq pos next)))
    (cons selected (nreverse runs))))

(defun sxcl-view-mini-overlay-text (limit)
  "Read display strings at the prompt boundaries without modifying input.
An empty prompt can have both a count and a candidate overlay at point."
  (let ((first (point-min)) (last (point-max)) prefix suffix rows)
    (dolist (ov (overlays-in first last))
      (when (or (= (overlay-start ov) first) (= (overlay-end ov) last))
        (dolist (prop '(before-string after-string))
          (let ((s (overlay-get ov prop)))
            (when (and (stringp s) (> (length s) 0))
              (let ((nl (string-match "\n" s)))
                (cond (nl
                       ;; The character before the newline can be a cursor
                       ;; placeholder.  The prompt already draws point.
                       (unless (get-text-property 0 'cursor s)
                         (setq suffix (concat suffix (substring s 0 nl))))
                       (let ((p (1+ nl)) (n (length s)))
                         (while (< p n)
                           (setq nl (or (string-match "\n" s p) n))
                           (push (sxcl-view-mini-row s p nl) rows)
                           (setq p (1+ nl)))))
                      ((get-text-property 0 'cursor s) nil)
                      ((and (eq prop 'before-string) (= (overlay-start ov) first))
                       (setq prefix (concat prefix s)))
                      (t (setq suffix (concat suffix s))))))))))
    (when (or prefix suffix rows)
      (setq rows (nreverse rows))
      (when (> (length rows) limit)
        ;; On a short surface keep the selected row in the visible slice.
        (let* ((index (or (position-if #'car rows) 0))
               (skip (min (- (length rows) limit) (max 0 (- index (/ limit 2))))))
          (setq rows (subseq rows skip (+ skip limit)))))
      (list prefix suffix rows))))

(defvar sxcl-view-caret nil)
(defvar sxcl-view-preedit nil)
(defvar sxcl-view-prompt-start nil)

(defun sxcl-view-compose-at (x y cell size right)
  ;; Preedit is display state. Keep it out of the buffer, undo history,
  ;; clipboard, and the text seen by minibuffer completion functions.
  (let* ((text (car sxcl-view-preedit))
         (width (if text (sxcl-view-write -40 -40 text 'text size) cell))
         (left (if text (min x (max 0 (- right width 2))) x))
         (height (+ size 3)) (cursor left))
    (when text
      (let* ((a (cadr sxcl-view-preedit)) (b (nth 2 sxcl-view-preedit))
             (end (if (< b 0) left
                    (+ left (sxcl-view-write -40 -40 (substring text 0 b) 'text size)))))
        (when (>= a 0)
          (setq cursor (+ left (sxcl-view-write -40 -40 (substring text 0 a) 'text size))))
        (sxcl-view-box left y (+ width 2) height 'paper)
        (when (and (>= a 0) (>= b 0) (/= a b))
          (sxcl-view-box (min cursor end) y (abs (- end cursor)) height 'selection))
        (sxcl-view-write left (+ y size) text 'text size)
        (sxcl-view-box left (+ y height -1) width 1 'cyan)
        (when (>= a 0) (sxcl-view-box cursor y 2 height 'cursor))))
    (setq sxcl-view-caret (list cursor y cell height))
    (+ left width 2)))

(defun sxcl-view-message (width top hint)
  (let* ((s (or sxcl-view-prompt sxcl-view-echo))
         (prefix (car sxcl-view-mini))
         (height sxcl-view-echo-height)
         (y (+ top 28)))
    (sxview-clip 0 top width height)
    (sxcl-view-box 0 top width height 'paper)
    (let ((x (if prefix (+ 8 (sxcl-view-write 8 (+ top 20) prefix 'cyan 14)) 8)))
      (when sxcl-view-prompt-start
        (setq x (+ x (sxcl-view-write x (+ top 20) sxcl-view-prompt-start 'text 14))
              s (substring s (length sxcl-view-prompt-start)))
        (if sxcl-view-preedit
            (setq x (sxcl-view-compose-at x (+ top 6) 2 14 width)
                  s (substring s 1))
          (setq sxcl-view-caret (list x (+ top 6) 2 17))))
      (sxcl-view-write x (+ top 20) (concat (or s hint) (cadr sxcl-view-mini))
                       (if s 'text 'silver) 14))
    (dolist (row (nth 2 sxcl-view-mini))
      (when (car row)
        (sxcl-view-box 3 y (- width 6) sxcl-view-line-pitch 'selection)
        (sxcl-view-box 3 y 3 sxcl-view-line-pitch 'cyan))
      (let ((x 10))
        (dolist (run (cdr row))
          (when (< x width)
            (setq x (+ x (sxcl-view-write x (+ y 15) (cdr run) (car run) 15))))))
      (setq y (+ y sxcl-view-line-pitch)))
    (sxview-clip 0 0 width (+ top height))))

(defun sxcl-view-snapshot (window)
  (with-current-buffer (window-buffer window)
    (let* ((start (window-start window))
           (rows (sxview-display-lines window)))
      (make-sxcl-leaf
       :window window :buffer (current-buffer) :edges (window-pixel-edges window)
       :point (window-point window) :start start :end (window-end window)
       :hscroll (window-hscroll window)
       ;; A buffer can appear at different positions in two windows.
       ;; Before the first redisplay copy the buffer-local string, which
       ;; SXEmacs updates in place.
       :modeline (or (sxview-display-modeline window)
                     (copy-sequence generated-modeline-string))
       :stamp (list (buffer-modified-tick) (point-min) (point-max) (buffer-name)
                    mode-name (buffer-modified-p) buffer-read-only (mark) (window-margins window)
                    (bound-and-true-p treesit--font-lock-tick))
       :rows (and rows (equal (aref (car rows) 0) start) rows)))))

(defvar sxcl-view-frame nil)

(defun sxcl-view-leaves ()
  ;; Traverse the frame being painted without selecting it. Selecting
  ;; background frames during redisplay changes point and buffer order.
  (let* ((first (selected-window sxcl-view-frame))
         (window first) leaves)
    (while window
      (unless (window-minibuffer-p window) (push window leaves))
      (setq window (next-window window t sxcl-view-frame))
      (when (eq window first) (setq window nil)))
    leaves))

(defun sxcl-view-snapshots ()
  (sort (mapcar 'sxcl-view-snapshot (sxcl-view-leaves))
        (lambda (a b)
          (let ((l (sxcl-leaf-edges a)) (r (sxcl-leaf-edges b)))
            (if (= (cadr l) (cadr r)) (< (car l) (car r)) (< (cadr l) (cadr r)))))))

(defun sxcl-view-fallback (leaf count)
  ;; No CURRENT_DISP yet, e.g. while changing buffers. Do not interpret
  ;; the previous buffer's display lines as positions in the new one.
  (save-excursion
    (goto-char (max (point-min) (min (point-max) (sxcl-leaf-start leaf))))
    (let ((target (sxcl-leaf-point leaf)) result done)
      (while (and (> count 0) (not done))
        (let* ((start (point)) (end (progn (end-of-line) (point)))
               (cursor (and (<= start target) (<= target end) (- target start))))
          (push (vector start (buffer-substring-no-properties start (min end (+ start 8192)))
                        cursor nil) result)
          (if (eobp) (setq done t) (forward-char 1))
          (setq count (1- count))))
      (nreverse result))))

(defun sxcl-view-fringe-at (pos)
  "Find a left-fringe bitmap specified before the text at POS."
  (let ((overlays (and (<= (point-min) pos) (< pos (point-max)) (overlays-at pos)))
        bitmap)
    (while (and overlays (not bitmap))
      (let* ((ov (pop overlays))
             (before (and (= pos (overlay-start ov)) (overlay-get ov 'before-string)))
             (spec (and (stringp before) (> (length before) 0)
                        (get-text-property 0 'display before))))
        (when (and (eq (car-safe spec) 'left-fringe) (symbolp (cadr spec)))
          (setq bitmap (get (cadr spec) 'sxcl-fringe)))))
    bitmap))

(defun sxcl-view-fringe (pos left top width pitch)
  (let ((bitmap (sxcl-view-fringe-at pos)))
    (when bitmap
      (let* ((rows (aref bitmap 0)) (height (aref bitmap 1)) (w (aref bitmap 2))
             (alignment (aref bitmap 3)) (repeat (aref bitmap 4))
             (x (+ left (max 0 (/ (- width w) 2))))
             (dy (cond ((or repeat (eq alignment 'top)) 0)
                       ((eq alignment 'bottom) (- pitch height))
                       (t (/ (- pitch height) 2)))))
        (when (> height 0)
          (dotimes (y pitch)
            (let* ((i (if repeat (% y height) (- y dy)))
                   (row (and (>= i 0) (< i height) (< i (length rows)) (aref rows i))))
              (when row
                (dotimes (col (min width w))
                  (unless (zerop (logand row (ash 1 (- w col 1))))
                    (sxcl-view-box (+ x col) (+ top y) 1 1 'annotation)))))))))))

(defun sxcl-view-row (row x y cell size skip selected right)
  ;; Each discontinuity maps a displayed column back to a buffer
  ;; position. Tabs and invisible text need not have a 1:1 mapping.
  (let* ((text (aref row 1)) (cursor (aref row 2)) (changes (aref row 3))
         (index skip) (offset (aref row 0)) (baseline (+ y size))
         (compose (and selected cursor sxcl-view-preedit)))
    (while (< index (length text))
      (when (and compose (= cursor index))
        (setq x (sxcl-view-compose-at x y cell size right)))
      (while (and changes (<= (caar changes) index))
        (setq offset (- (cdar changes) (caar changes)) changes (cdr changes)))
      (let* ((pos (+ offset index))
             (limit (if changes (min (length text) (caar changes)) (length text)))
             (valid (and (<= (point-min) pos) (< pos (point-max))))
             (face (and valid (or (get-char-property pos 'face)
                                  (get-char-property pos 'font-lock-face))))
             (boundary (min (point-max) (+ offset limit)))
             (end (if valid
                      (- (min (next-single-property-change pos 'face nil boundary)
                              (next-single-property-change pos 'font-lock-face nil boundary))
                         offset)
                    limit)))
        (when (and compose (< index cursor) (< cursor end)) (setq end cursor))
        (when face (setq face (sxcl-view-face face)))
        (when (memq face '(highlight zmacs-region isearch))
          (sxcl-view-box x y (* cell (- end index)) (+ size 3) face)
          (setq face (if (eq face 'isearch) 'ink 'text)))
        (sxcl-view-write x baseline (substring text index end) face size)
        (setq x (+ x (* cell (- end index))) index end)))
    (when (and cursor (>= cursor skip) (or selected cursor-in-non-selected-windows))
      (let ((cx (+ x (* cell (- cursor index))))
            (block (or selected (eq cursor-in-non-selected-windows 'box))))
        (if compose
            (when (>= cursor index) (sxcl-view-compose-at cx y cell size right))
          (sxcl-view-box cx y (if block cell 2) (+ size 3) 'cursor)
          (when (and block (< cursor (length text)))
            (sxcl-view-write cx baseline (substring text cursor (1+ cursor)) 'paper size))
          (when selected (setq sxcl-view-caret (list cx y cell (+ size 3)))))))))

(defun sxcl-view-row-point (row column)
  "Translate COLUMN in a redisplay ROW to its buffer position."
  (setq column (max 0 (min column (length (aref row 1)))))
  (let ((offset (aref row 0)))
    (dolist (change (aref row 3))
      (when (<= (car change) column)
        (setq offset (- (cdr change) (car change)))))
    (+ column offset)))

(defun sxcl-view-visual-column (map index)
  "Find the first cell of the grapheme containing logical INDEX."
  (if (or (null map) (>= index (length map))) index
    (let ((best -1) (column 0))
      (dotimes (i (length map))
        (let ((start (aref map i)))
          (when (and (<= start index) (> start best))
            (setq best start column i))))
      column)))

(defun sxcl-view-visual-point (row map column)
  (sxcl-view-row-point row (if (and map (< column (length map)))
                               (aref map column) column)))

(defun sxcl-view-visual-style (row index)
  (let ((pos (sxcl-view-row-point row index)))
    (when (and (<= (point-min) pos) (< pos (point-max)))
      (sxcl-view-face (or (get-char-property pos 'face)
                          (get-char-property pos 'font-lock-face))))))

(defun sxcl-view-shaped-row (row map left top cell size skip selected right height)
  ;; Clip the intact shaped line to each visual style span. Re-shaping
  ;; substrings would reorder RTL runs or detach an accent at the cursor.
  (let* ((text (aref row 1)) (cursor (aref row 2))
         (at (and cursor (sxcl-view-visual-column map cursor)))
         (block (or selected (eq cursor-in-non-selected-windows 'box)))
         (origin (- left (* skip cell))) (i skip))
    (while (and (< i (length map)) (< (+ origin (* i cell)) right))
      (let* ((index (aref map i)) (face (sxcl-view-visual-style row index))
             (box (and block (eq i at))) (end (1+ i))
             (x (+ origin (* i cell))))
        (while (and (< end (length map))
                    (or (= index (aref map end))
                        (and (not box) (not (eq end at))
                             (eq face (sxcl-view-visual-style row (aref map end))))))
          (setq end (1+ end)))
        (let ((width (min (- right x) (* cell (- end i)))))
          (sxview-clip x top width height)
          (cond (box
                 (sxcl-view-box x top width (+ size 3) 'cursor)
                 (setq face 'paper))
                ((memq face '(highlight zmacs-region isearch))
                 (sxcl-view-box x top width (+ size 3) face)
                 (setq face (if (eq face 'isearch) 'ink 'text))))
          (sxcl-view-write origin (+ top size) text face size))
        (setq i end)))
    (sxview-clip left top (max 0 (- right left)) height)
    (when (and at (>= at skip) (or selected cursor-in-non-selected-windows))
      (let ((cx (+ origin (* at cell))))
        (when (or (not block) (= at (length map)))
          (sxcl-view-box cx top (if block cell 2) (+ size 3) 'cursor))
        (when selected (setq sxcl-view-caret (list cx top cell (+ size 3))))))))

(defun sxcl-view-hit-live-p (leaf &optional scrolling)
  (let ((window (sxcl-leaf-window leaf)) (buffer (sxcl-leaf-buffer leaf)))
    (and (window-live-p window) (eq (window-frame window) (selected-frame))
         (eq buffer (window-buffer window)) (buffer-live-p buffer)
         (equal (sxcl-leaf-edges leaf) (window-pixel-edges window))
         (or scrolling
             (and (equal (sxcl-leaf-start leaf) (window-start window))
                  (equal (sxcl-leaf-hscroll leaf) (window-hscroll window))))
         (with-current-buffer buffer
           (let ((stamp (sxcl-leaf-stamp leaf)))
             (and (= (car stamp) (buffer-modified-tick))
                  (= (cadr stamp) (point-min)) (= (caddr stamp) (point-max))))))))

(defconst sxcl-view-border 3
  "Inset in pixels on every side of every editor window.")
(defconst sxcl-view-scroll-width 16)
(defconst sxcl-view-arrow-height 14)
(defconst sxcl-view-modeline-height 28)
(defconst sxcl-view-text-inset 5)
(defconst sxcl-view-font-size 16)
(defconst sxcl-view-line-pitch 20)
(defvar sxcl-view-cell nil
  "Measured cell advance for the standalone frame, nil for terminal mirrors.")
(defvar sxcl-view-extent nil "LGE viewport width and height after layout.")
(defvar sxcl-view-layout nil "Last fitted native leaf edges and viewport.")
(defvar sxcl-view-x-edges nil)
(defvar sxcl-view-y-edges nil)

(defun sxcl-view-axis (edges axis)
  "Count the most window borders crossed up to each edge along AXIS.
Each leaf needs room for one set of controls. Two stacks side by side
can have different split points, so counting distinct edges overstates
the required room. Use the longest chain of non-overlapping spans."
  (let* ((end (+ axis 2))
         (sorted (sort (copy-sequence edges)
                       (lambda (a b) (< (nth end a) (nth end b)))))
         (steps (list (cons 0 0))))
    (dolist (edge sorted)
      (let* ((first (nth axis edge)) (last (nth end edge))
             (count (max (cdar steps)
                         (1+ (cdr (find-if (lambda (s) (<= (car s) first)) steps))))))
        (if (= last (caar steps))
            (setcdr (car steps) count)
          (push (cons last count) steps))))
    steps))

(defun sxcl-view-fit-axis (edges axis pixels step extra minimum)
  "Fit the editor grid in PIXELS, allowing EXTRA pixels for each leaf.
Keep enough cells for existing splits. SXEmacs can otherwise delete a
small child when resizing its parent."
  (let* ((steps (sxcl-view-axis edges axis))
         (current (caar steps))
         (target (/ (- pixels (* (cdar steps) extra)) step)))
    (dolist (edge edges)
      (let ((span (max 1 (- (nth (+ axis 2) edge) (nth axis edge)))))
        (when (< span current)
          (setq target (max target (min current (/ (+ (* current minimum) span -1)
                                                   span)))))))
    (max target minimum)))

(defun sxcl-view-place-axis (edges axis pixels extra)
  "Map the editor's boundaries to pixels, sharing all rounding at splits."
  (let* ((steps (sxcl-view-axis edges axis))
         (span (max 1 (caar steps)))
         (available (- pixels (* (cdar steps) extra))))
    (when (< available span)
      (setq available pixels extra 0))
    (mapcar (lambda (s) (cons (car s) (+ (* extra (cdr s))
                                        (/ (* available (car s)) span))))
            steps)))

(defun sxcl-view-window-edges ()
  (mapcar 'window-pixel-edges (sxcl-view-leaves)))

(defun sxcl-view-fit-frame ()
  "Make standalone redisplay wrap, page and split on the graphical grid."
  (when (and sxcl-view-cell sxcl-view-extent)
    (let ((edges (sxcl-view-window-edges)))
      (unless (or (null edges) (equal sxcl-view-layout (cons sxcl-view-extent edges)))
        (let* ((width (car sxcl-view-extent)) (height (cadr sxcl-view-extent))
               (chrome (+ (* 2 sxcl-view-border) sxcl-view-scroll-width))
               (x-extra (+ chrome sxcl-view-text-inset))
               ;; The text frame already counts one row for each modeline.
               (y-extra (+ chrome sxcl-view-modeline-height (- sxcl-view-line-pitch)))
               (cols (sxcl-view-fit-axis edges 0 width sxcl-view-cell
                                         x-extra window-min-width))
               ;; The viewport already excludes the echo pane. A completion
               ;; client can enlarge the native minibuffer above one row.
               (rows (+ (max 1 (window-height (minibuffer-window sxcl-view-frame)))
                        (sxcl-view-fit-axis edges 1 height sxcl-view-line-pitch
                                            y-extra window-min-height))))
          (unless (and (= cols (frame-width sxcl-view-frame)) (= rows (frame-height sxcl-view-frame)))
            (set-frame-size sxcl-view-frame cols rows)
            (setq edges (sxcl-view-window-edges)))
          (setq sxcl-view-x-edges (sxcl-view-place-axis edges 0 width x-extra)
                sxcl-view-y-edges (sxcl-view-place-axis edges 1 height y-extra)
                sxcl-view-layout (cons sxcl-view-extent edges)
                sxcl-view-hits nil sxcl-view-drag nil sxcl-view-selection nil))))))

(defun sxcl-view-arrow-target (delta)
  "Return the adjacent visual grapheme on the current display row."
  (catch 'target
    (dolist (hit sxcl-view-hits)
      (let ((leaf (sxcl-hit-leaf hit)))
        (when (and (sxcl-hit-maps hit)
                   (eq (selected-window) (sxcl-leaf-window leaf))
                   (eq (current-buffer) (sxcl-leaf-buffer leaf))
                   (sxcl-view-hit-live-p leaf))
          (dolist (entry (sxcl-hit-maps hit))
            (let* ((row (car entry)) (map (cdr entry)) (n (length map))
                   ;; A second key can arrive before the first repaint.
                   (index (if (aref row 3) (aref row 2) (- (point) (aref row 0)))))
              (when (and index (<= 0 index) (<= index n)
                         (= (point) (sxcl-view-row-point row index)))
                (let* ((column (sxcl-view-visual-column map index))
                       (next (+ column delta)))
                  (while (and (>= next 0) (< next n) (< column n)
                              (= (aref map next) (aref map column)))
                    (setq next (+ next delta)))
                  (when (and (>= next 0) (<= next n))
                    (throw 'target (sxcl-view-visual-point row map next))))))))))
    nil))

(defun sxcl-view-visual-step ()
  "Move to the next displayed grapheme for an unmodified arrow."
  (interactive "_")
  (setq this-command this-original-command)
  (let ((target (sxcl-view-arrow-target (if (eq this-command 'forward-char-command) 1 -1))))
    (if (and target (<= (point-min) target) (<= target (point-max)))
        (progn (goto-char target) (setq zmacs-region-stays t))
      (funcall this-command 1))))

(defun sxcl-view-check-arrow ()
  ;; Leave remapped keys, C-f/C-b and programmatic character motion alone.
  (when (and (memq this-command '(forward-char-command backward-char-command))
             (null prefix-arg) (zerop (minibuffer-depth))
             (key-press-event-p last-command-event)
             (memq (event-key last-command-event) '(left right))
             (some 'sxcl-hit-maps sxcl-view-hits))
    (setq this-command 'sxcl-view-visual-step)))

(defun sxcl-view-hit-at (x y &optional scrolling)
  (when (zerop (minibuffer-depth))
    (find-if (lambda (hit)
               (and (<= (sxcl-hit-left hit) x)
                    (< x (+ (sxcl-hit-left hit) (sxcl-hit-width hit)))
                    (<= (sxcl-hit-top hit) y)
                    (< y (+ (sxcl-hit-top hit) (sxcl-hit-height hit)))
                    (sxcl-view-hit-live-p (sxcl-hit-leaf hit) scrolling)))
             sxcl-view-hits)))

(defun sxcl-view-scroll (hit amount)
  ;; Keep keyboard focus where it was. Let SXEmacs move the window's
  ;; point when needed, including in a second view of the same buffer.
  (with-selected-window (sxcl-leaf-window (sxcl-hit-leaf hit))
    (condition-case nil
        (cond ((eq amount 'previous) (scroll-down))
              ((eq amount 'next) (scroll-up))
              (t (scroll-up amount)))
      ((beginning-of-buffer end-of-buffer) nil))))

(defun sxcl-view-pan (hit amount)
  (let ((window (sxcl-leaf-window (sxcl-hit-leaf hit)))
        (bar (sxcl-hit-horizontal hit)))
    (when bar
      (let ((step (max 1 (- (window-width window) 2))))
        (set-window-hscroll
         window (max 0 (min (sxcl-bar-range bar)
                            (+ (window-hscroll window)
                               (cond ((eq amount 'previous) (- step))
                                     ((eq amount 'next) step)
                                     (t amount))))))))))

(defun sxcl-view-wheel (x y delta &optional horizontal)
  "Scroll the window under the pointer, preserving keyboard focus."
  (let ((hit (sxcl-view-hit-at x y t)))
    (when (and hit (/= delta 0))
      (if (or horizontal (and (sxcl-hit-horizontal hit)
                              (>= y (+ (sxcl-hit-top hit) (sxcl-hit-height hit)
                                       (- sxcl-view-scroll-width)))))
          (sxcl-view-pan hit delta)
        (sxcl-view-scroll hit delta)))))

(defun sxcl-view-bar-press (hit bar position origin)
  (let* ((thumb (sxcl-bar-thumb bar))
         (amount (cond ((< position sxcl-view-arrow-height) -1)
                       ((>= position (- (sxcl-bar-extent bar) sxcl-view-arrow-height)) 1)
                       ((< position (car thumb)) 'previous)
                       ((>= position (cdr thumb)) 'next))))
    (cond (amount (if (sxcl-bar-horizontal bar) (sxcl-view-pan hit amount)
                    (sxcl-view-scroll hit amount)))
          ((> (sxcl-bar-travel bar) 0)
           ;; Hold the original thumb metrics even if redisplay moves it.
           (setq sxcl-view-drag
                 (make-sxcl-drag :leaf (sxcl-hit-leaf hit) :bar bar
                                 :origin origin :grab (- position (car thumb))))))))

(defun sxcl-view-drag-to (x y)
  (let* ((drag sxcl-view-drag) (leaf (sxcl-drag-leaf drag))
         (bar (sxcl-drag-bar drag)) (horizontal (sxcl-bar-horizontal bar))
         (at (- (if horizontal x y) (sxcl-drag-origin drag) (sxcl-drag-grab drag)
                sxcl-view-arrow-height))
         (travel (sxcl-bar-travel bar))
         (value (/ (+ (* (sxcl-bar-range bar) (max 0 (min travel at))) (/ travel 2)) travel)))
    (if (or (> (minibuffer-depth) 0) (not (sxcl-view-hit-live-p leaf t)))
        (setq sxcl-view-drag nil)
      (let ((window (sxcl-leaf-window leaf)))
        (if horizontal
            (set-window-hscroll window value)
          (with-selected-window window
            (let ((start (save-excursion
                           (goto-char (+ (point-min) value))
                           (vertical-motion 0)
                           (point))))
              (set-window-start window start))))))))

(defun sxcl-view-text-cell (hit x y)
  (let* ((dx (max 0 (- x (sxcl-hit-left hit) sxcl-view-text-inset (or (sxcl-hit-fringe hit) 0))))
         (dy (max 0 (- y (sxcl-hit-top hit))))
         (body (- (sxcl-hit-height hit)
                  (if (sxcl-hit-horizontal hit) sxcl-view-scroll-width 0)))
         (pitch (sxcl-hit-pitch hit))
         (last-line (max 0 (1- (/ body pitch))))
         (row (nth (min last-line (/ dy pitch)) (sxcl-hit-rows hit)))
         (col (+ (sxcl-hit-skip hit) (/ dx (sxcl-hit-cell hit)))))
    (cons row (if row (min col (length (aref row 1))) 0))))

(defun sxcl-view-cell-position (hit cell)
  ;; A drag below a full window stops at its last visible line.
  (let ((row (car cell)))
    (if row (sxcl-view-visual-point row (cdr (assq row (sxcl-hit-maps hit))) (cdr cell))
      (min (point-max) (sxcl-leaf-end (sxcl-hit-leaf hit))))))

(defun sxcl-view-drag-range (row map from to)
  ;; A block cursor addresses a character, but a drag spans the cells
  ;; between its two edges. Find the smallest contiguous buffer region
  ;; containing those graphemes, even when their order is reversed.
  (let* ((first (min from to)) (end (max from to))
         (lo (aref map first)) (hi lo) (after (length map))
         (backwards (< (aref map (1- end)) (aref map first))))
    (while (< first end)
      (setq lo (min lo (aref map first))
            hi (max hi (aref map first))
            first (1+ first)))
    (dotimes (i (length map))
      (when (and (> (aref map i) hi) (< (aref map i) after))
        (setq after (aref map i))))
    (let ((a (sxcl-view-row-point row lo))
          (b (sxcl-view-row-point row after)))
      (if (eq backwards (> from to)) (cons a b) (cons b a)))))

(defun sxcl-view-select-to (x y)
  ;; Keep using the pressed window's display rows. A split or edit
  ;; during the gesture invalidates the mapping to buffer positions.
  (let* ((hit (car sxcl-view-selection)) (start (cdr sxcl-view-selection))
         (leaf (sxcl-hit-leaf hit)))
    (if (or (> (minibuffer-depth) 0)
            (not (eq (selected-window) (sxcl-leaf-window leaf)))
            (not (sxcl-view-hit-live-p leaf)))
        (setq sxcl-view-selection nil)
      (let* ((end (sxcl-view-text-cell hit x y))
             (row (car start))
             (map (and (eq row (car end)) (cdr (assq row (sxcl-hit-maps hit)))))
             (range (and map (/= (cdr start) (cdr end))
                         (sxcl-view-drag-range row map (cdr start) (cdr end))))
             (anchor (if range (car range) (sxcl-view-cell-position hit start))))
        (goto-char (if range (cdr range) (sxcl-view-cell-position hit end)))
        (cond ((= (point) anchor) (zmacs-deactivate-region))
              ((or (not (region-exists-p)) (not (eq (mark) anchor)))
               (push-mark anchor t)
               (zmacs-activate-region))
              (t (setq zmacs-region-stays t)))))))

(defun sxcl-view-paste-primary (x y)
  "Insert the Wayland primary selection at the text position under X,Y."
  (let ((hit (sxcl-view-hit-at x y)))
    (when (and hit
               (>= x (+ (sxcl-hit-left hit) (or (sxcl-hit-fringe hit) 0)))
               (< x (+ (sxcl-hit-left hit) (sxcl-hit-width hit)
                       (if (sxcl-hit-vertical hit) (- sxcl-view-scroll-width) 0)))
               (< y (+ (sxcl-hit-top hit) (sxcl-hit-height hit)
                       (if (sxcl-hit-horizontal hit) (- sxcl-view-scroll-width) 0))))
      (let ((text (sxview-paste t)))
        (when (and text (> (length text) 0))
          (select-window (sxcl-leaf-window (sxcl-hit-leaf hit)))
          (barf-if-buffer-read-only)
          (zmacs-deactivate-region)
          (goto-char (sxcl-view-cell-position hit (sxcl-view-text-cell hit x y)))
          (push-mark (point) t)
          (insert text))))))

(defun sxcl-view-click (x y)
  "Place point in editor text or operate the scrollbar under X,Y."
  (let ((hit (sxcl-view-hit-at x y)))
    (when hit
      (let ((dx (- x (sxcl-hit-left hit))) (dy (- y (sxcl-hit-top hit)))
            (v (sxcl-hit-vertical hit)) (h (sxcl-hit-horizontal hit)))
        (cond ((and v (>= dx (- (sxcl-hit-width hit) sxcl-view-scroll-width)))
               (when (< dy (sxcl-bar-extent v))
                 (sxcl-view-bar-press hit v dy (sxcl-hit-top hit))))
              ((and h (>= dy (- (sxcl-hit-height hit) sxcl-view-scroll-width)))
               (sxcl-view-bar-press hit h dx (sxcl-hit-left hit)))
              (t
               (select-window (sxcl-leaf-window (sxcl-hit-leaf hit)))
               (zmacs-deactivate-region)
               (let ((cell (sxcl-view-text-cell hit x y)))
                 (goto-char (sxcl-view-cell-position hit cell))
                 (if (and (< dx (or (sxcl-hit-fringe hit) 0))
                          sxcl-left-fringe-action (sxcl-view-fringe-at (point)))
                     (call-interactively sxcl-left-fringe-action)
                   (setq sxcl-view-selection (cons hit cell))))))))))

(defun sxcl-view-relief (x y width height face light dark)
  (sxcl-view-box x y width height face)
  (sxcl-view-box x y width 2 light)
  (sxcl-view-box x y 2 height light)
  (sxcl-view-box x (+ y height -2) width 2 dark)
  (sxcl-view-box (+ x width -2) y 2 height dark))

(defun sxcl-view-arrow (x y forward horizontal)
  (dotimes (i 5)
    (let ((left (- 7 i)) (row (if forward (- 8 i) (+ 3 i))))
      (if horizontal
          (progn (sxcl-view-box (+ x row) (+ y left) 1 (+ 2 (* i 2)) 'button)
                 (sxcl-view-box (+ x row) (+ y left) 1 2 'rim)
                 (sxcl-view-box (+ x row) (+ y left (* i 2)) 1 2 'shade))
        (sxcl-view-box (+ x left) (+ y row) (+ 2 (* i 2)) 1 'button)
        (sxcl-view-box (+ x left) (+ y row) 2 1 'rim)
        (sxcl-view-box (+ x left (* i 2)) (+ y row) 2 1 'shade))))
  (let ((base (if forward 3 8)) (color (if forward 'rim 'shade)))
    (if horizontal (sxcl-view-box (+ x base) (+ y 3) 1 10 color)
      (sxcl-view-box (+ x 3) (+ y base) 10 1 color))))

(defun sxcl-view-longest-line (rows)
  ;; Include text past the truncation glyph. Measure a wrapped logical
  ;; line once, using the buffer's tab stops, on repaint only.
  (save-excursion
    (let ((end (1- (point-min))) (columns 0))
      (dolist (row rows)
        (let ((start (aref row 0)))
          (when (and (> start end) (<= start (point-max)))
            (goto-char start)
            (end-of-line)
            (setq end (point) columns (max columns (current-column))))))
      columns)))

(defun sxcl-view-bar-metrics (horizontal extent first span total)
  (let* ((track (- extent (* 2 sxcl-view-arrow-height)))
         (range (max 0 (- total span)))
         (length (min track (max 12 (/ (* track span) (max 1 total)))))
         (travel (- track length))
         (offset (if (zerop range) 0 (/ (+ (* travel (min range first)) (/ range 2)) range)))
         (start (+ sxcl-view-arrow-height offset)))
    (make-sxcl-bar :horizontal horizontal :extent extent :range range :travel travel
                   :thumb (cons start (+ start length)))))

(defun sxcl-view-scrollbar (bar x y)
  (let* ((extent (sxcl-bar-extent bar)) (width sxcl-view-scroll-width)
         (horizontal (sxcl-bar-horizontal bar))
         (end (- extent sxcl-view-arrow-height))
         (thumb (sxcl-bar-thumb bar)) (start (car thumb)) (length (- (cdr thumb) start)))
    (sxcl-view-relief x y (if horizontal extent width) (if horizontal width extent)
                      'trough 'shade 'rim)
    (sxcl-view-arrow (+ x (if horizontal 2 0)) (+ y (if horizontal 0 2)) nil horizontal)
    (sxcl-view-arrow (+ x (if horizontal end 0)) (+ y (if horizontal 0 end)) t horizontal)
    (sxcl-view-relief (+ x (if horizontal start 2)) (+ y (if horizontal 2 start))
                      (if horizontal length (- width 4)) (if horizontal (- width 4) length)
                      'button 'rim 'shade)
    bar))

(defun sxcl-view-horizontal-bar (leaf rows width)
  (let* ((span (max 1 (1- (window-width (sxcl-leaf-window leaf)))))
         (first (sxcl-leaf-hscroll leaf))
         (longest (sxcl-view-longest-line rows))
         ;; Reserve the end and truncation cells as in scrollbar.c.
         (range (min 32767 (max first (if (< longest span) 0 (- (+ longest 2) span))))))
    (sxcl-view-bar-metrics t width first span (+ span range))))

(defun sxcl-view-vertical-bar (leaf height)
  (let* ((total (max 1 (- (point-max) (point-min))))
         (first (max 0 (- (sxcl-leaf-start leaf) (point-min))))
         (last (min total (- (sxcl-leaf-end leaf) (point-min)))))
    (sxcl-view-bar-metrics nil height first (max 1 (- last first)) total)))

(defun sxcl-view-modeline (leaf x y width size cell)
  ;; Decorate the generated string, preserving each window's position,
  ;; narrowing indicator, minor modes and any user-supplied text.
  (let* ((text (sxcl-leaf-modeline leaf))
         (name (buffer-name))
         (start (string-match (regexp-quote name) text))
         (end (and start (+ start (length name))))
         (mode (and end (stringp mode-name)
                    (string-match (concat "(" (regexp-quote mode-name)) text end)))
         (base (+ y 21)))
    (sxcl-view-relief x y width sxcl-view-modeline-height 'silver 'raised 'shadow)
    (setq x (+ x 2))
    (sxview-clip x (+ y 2) (max 0 (- width 4)) 24)
    ;; Paint each span once. Overprinting the colored spans on top of
    ;; black text leaves a shadow around antialiased glyphs.
    (let ((at 0))
      (when start
        (when (and (>= start 2) (string-match "^[-%*][-%*]" text))
          (sxcl-view-write x base (substring text 0 2) 'major size)
          (setq at 2))
        (sxcl-view-write (+ x (* cell at)) base (substring text at start) 'ink size)
        (sxcl-view-box (+ x (* cell start)) (+ y 2) (* cell (length name)) 24 'paper)
        (sxcl-view-write (+ x (* cell start)) base name 'name size)
        (setq at end))
      (when mode
        (let* ((major-start (1+ mode)) (minor-start (+ major-start (length mode-name)))
               (close (string-match ")" text minor-start)))
          (sxcl-view-write (+ x (* cell at)) base (substring text at major-start) 'ink size)
          (sxcl-view-write (+ x (* cell major-start)) base mode-name 'major size)
          (when close
            (sxcl-view-write (+ x (* cell minor-start)) base
                             (substring text minor-start close) 'minor size))
          (setq at (or close minor-start))))
      (sxcl-view-write (+ x (* cell at)) base (substring text at) 'ink size))))

(defun sxcl-view-paint-leaf (leaf left top width height)
  ;; The bevel belongs to the whole leaf. Scrollbars, modeline and hit
  ;; testing share the same inset, even at a nested split or frame edge.
  (let ((b sxcl-view-border))
    (sxview-clip left top width height)
    (sxcl-view-relief left top width height 'button 'rim 'shade)
    (when (and (> width (* 2 b)) (> height (* 2 b)))
      (sxcl-view-paint-interior leaf (+ left b) (+ top b)
                                (- width (* 2 b)) (- height (* 2 b))))))

(defun sxcl-view-paint-interior (leaf left top width height)
  (let* ((window (sxcl-leaf-window leaf))
         (selected (eq window (selected-window)))
         (area (max 0 (- height sxcl-view-modeline-height)))
         (scroll (and (>= area 56) (>= width 64)))
         (body (- area (if scroll sxcl-view-scroll-width 0)))
         (content (max 0 (- width (if scroll sxcl-view-scroll-width 0))))
         (rows (or (sxcl-leaf-rows leaf)
                   (sxcl-view-fallback leaf (max 1 (/ body 14)))))
         ;; Display lines run out near point-max. Keep the grid tied to
         ;; the window, reserving one terminal line for the modeline.
         (lines (max 1 (1- (window-height window))))
         (pitch (if sxcl-view-cell sxcl-view-line-pitch (max 14 (min 24 (/ body lines)))))
         (size (if sxcl-view-cell sxcl-view-font-size (max 11 (min 16 (- pitch 4)))))
         (cell (or sxcl-view-cell (max 1 (sxcl-view-write -40 -40 "M" 'text size))))
         (fringe (max 0 (min sxcl-left-fringe-width (- content cell))))
         (margins (window-margins window))
         (columns (max 1 (window-width window)))
         (visible (max 1 (/ body pitch)))
         (y top) (i 0) (cursor-row 0) (skip 0) maps)
    ;; Fit the editor's columns before resorting to cursor tracking.
    (while (and (not sxcl-view-cell) (> size 11)
                (> (* cell columns) (- content sxcl-view-text-inset fringe)))
      (setq size (1- size) cell (max 1 (sxcl-view-write -40 -40 "M" 'text size))))
    ;; The text origin is shared with mouse hit testing. Keep the scrollbar
    ;; at the window edge when reserving a right margin.
    (setq fringe (max 0 (min (- content cell) (+ fringe (* cell (or (car margins) 0)))))
          columns (max 1 (- (/ (- content sxcl-view-text-inset fringe) cell)
                            (or (cdr margins) 0))))
    (dolist (row rows)
      (let ((map (unless (and selected (aref row 2) sxcl-view-preedit)
                   (sxview-text-map (aref row 1) size))))
        (when map (push (cons row map) maps))
        (when (aref row 2)
          (setq cursor-row i
                skip (max 0 (- (1+ (sxcl-view-visual-column map (aref row 2))) columns)))))
      (setq i (1+ i)))
    (setq rows (nthcdr (max 0 (- (1+ cursor-row) visible)) rows))
    (sxview-clip left top width height)
    (sxcl-view-box left top width height 'paper)
    (push (make-sxcl-hit :leaf leaf :left left :top top :width width
                         :height area
                         :vertical (and scroll (sxcl-view-scrollbar
                                                (sxcl-view-vertical-bar leaf body)
                                                (+ left content) top))
                         :horizontal (and scroll (sxcl-view-scrollbar
                                                  (sxcl-view-horizontal-bar leaf rows content)
                                                  left (+ top body)))
                         :pitch pitch :cell cell :skip skip :rows rows :fringe fringe :maps maps)
          sxcl-view-hits)
    (when scroll
      (sxcl-view-relief (+ left content) (+ top body) sxcl-view-scroll-width
                        sxcl-view-scroll-width 'button 'rim 'shade))
    (sxview-clip left top (max 0 (- content (* cell (or (cdr margins) 0)))) body)
    (while (and rows (> visible 0))
      (when (> fringe 0)
        (sxcl-view-fringe (aref (car rows) 0) left y fringe pitch))
      (let* ((row (pop rows)) (map (cdr (assq row maps)))
             (x (+ left fringe sxcl-view-text-inset)))
        (if map
            (progn
              (sxcl-view-shaped-row row map x y cell size skip selected
                                    (- (+ left content) (* cell (or (cdr margins) 0)))
                                    (min pitch (- (+ top body) y)))
              (sxview-clip left top (max 0 (- content (* cell (or (cdr margins) 0)))) body))
          (sxcl-view-row row x y cell size skip selected (+ left content))))
      (setq y (+ y pitch) visible (1- visible)))
    (sxview-clip left top width height)
    (when (and (>= width 12) (>= height sxcl-view-modeline-height))
      (sxcl-view-modeline leaf left (+ top area) width size cell))))

(defun sxcl-view-boundary (value positions pixels total)
  (or (cdr (assq value positions)) (/ (* pixels value) total)))

(defun sxcl-view-lines (leaves width top height)
  ;; Scale shared boundaries once in frame coordinates. Even with nested
  ;; splits the adjacent rectangles abut after integer rounding.
  (let ((right 1) (bottom 1))
    (setq sxcl-view-hits nil)
    (dolist (leaf leaves)
      (let ((edges (sxcl-leaf-edges leaf)))
        (setq right (max right (nth 2 edges)) bottom (max bottom (nth 3 edges)))))
    (dolist (leaf leaves)
      (let* ((edges (sxcl-leaf-edges leaf))
             (x (sxcl-view-boundary (car edges) sxcl-view-x-edges width right))
             (y (sxcl-view-boundary (cadr edges) sxcl-view-y-edges height bottom)))
        (with-current-buffer (sxcl-leaf-buffer leaf)
          (sxcl-view-paint-leaf leaf x (+ top y)
                                (- (sxcl-view-boundary (nth 2 edges) sxcl-view-x-edges width right) x)
                                (- (sxcl-view-boundary (nth 3 edges) sxcl-view-y-edges height bottom) y)))))
    (sxview-clip 0 0 width (+ top height 30))))
