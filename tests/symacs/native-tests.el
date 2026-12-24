;;; native-tests.el --- Native editing and live values  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Run in a fresh editor with tools/run -batch -l runtime/native-tests.el.
(unless (noninteractive) (error "Run native-tests.el in batch mode"))
(load (expand-file-name "native.el" sxcl-directory) nil t)

(defun sxcl-native-check (ok test)
  (unless ok (error "Native SXCL check failed %S" test)))

(save-window-excursion
  (let ((window-min-width 3))
    (sxcl-native-check (windowp (split-window-horizontally)) 'batch-horizontal-split)))

(save-window-excursion
  (call-interactively 'sxcl-room)
  (sxcl-native-check (and buffer-read-only (eq (key-binding "g") 'sxcl-room)
                          (eq (key-binding "q") 'quit-window)
                          (looking-at "SXCL heap after GC, [1-9][0-9]+ bytes")
                          (search-forward "sxcl-closure" nil t)) 'heap-report)
  (call-interactively 'sxcl-room)
  (sxcl-native-check (and (= (point) (point-min)) (not (buffer-modified-p))) 'heap-refresh))
(dolist (compiled '(nil t))
  (sxcl-native-check
   (equal (sxcl-eval-string
           "(let ((*trace-output* (make-string-output-stream))
                  (before (elisp:sxcl--allocation-counts)))
              (let ((result (multiple-value-list
                             (time (progn (make-list 512) (elisp:garbage-collect)
                                          (values 42 :ok)))))
                    (after (elisp:sxcl--allocation-counts))
                    (text (get-output-stream-string *trace-output*)))
                (values result (> (- (car after) (car before)) 512)
                        (> (cdr after) (cdr before))
                        (and (search \"bytes allocated\" text) (search \"collections\" text) t))))"
           compiled)
          '((42 :ok) t t t)) 'time-across-gc))

(when sxcl-compiled-library
  (dolist (fn '(sxcl--cl-add sxcl--cl-multiply sxcl--real-operation
                sxcl--float-step sxcl--array-header sxcl--cl-aref))
    (sxcl-native-check (compiled-function-p (symbol-function fn)) fn)))

(let ((sum (car (sxcl-eval-string
                 "(lambda (n)
                    (let ((x 0d0))
                      (dotimes (i n x) (incf x 0.5d0))))" t))))
  (garbage-collect)
  (let* ((gc-cons-threshold 262144)
         (before gcs-done)
         (value (funcall sum 100000)))
    (sxcl-native-check (and (= 50000.0 value) (= gcs-done before))
                       'float-accumulator-without-gc)))

(let* ((fn (car (sxcl-eval-string
                 "(lambda (n)
                    (let ((x 1d0))
                      (dotimes (i n x)
                        (setq x (+ x (progn (setq x 3d0) 1d0))))))" t)))
       (listing (sxcl--disassembly (sxcl--function-code fn))))
  (sxcl-native-check (string-match "\tcl-fcopy" listing) 'float-snapshot)
  (garbage-collect)
  (let* ((gc-cons-threshold 262144)
         (before gcs-done)
         (value (funcall fn 100000)))
    (sxcl-native-check (and (= 100001.0 value) (= gcs-done before))
                       'unboxed-operand-before-assignment)))

;; Storing into the vector forces a fresh box for each iteration. The
;; VM must collect even when the loop contains no function call.
(let ((fn (car (sxcl-eval-string
                "(lambda (n v)
                   (let ((start elisp:gcs-done) (x 0d0))
                     (dotimes (i n) (setf (aref v 0) (incf x 0.5d0)))
                     (list x (- elisp:gcs-done start))))" t))))
  (garbage-collect)
  (let* ((gc-cons-threshold 262144)
         (v (vector nil))
         (result (funcall fn 100000 v)))
    (sxcl-native-check (and (= 50000.0 (car result)) (> (cadr result) 1)
                            (eq (aref v 0) (car result)))
                       (list 'bytecode-loop-collections result))))

;; All three input paths use the same UCS table, including after GC.
(let* ((codes '(0 10 65 233 955 8212 20013 65535 128512 1114111))
       (text (apply 'string (mapcar 'ucs-char codes)))
       (bytes (encode-coding-string text 'utf-8-unix)))
  (garbage-collect)
  (sxcl-native-check (equal codes (mapcar 'char-ucs text)) 'ucs-mapping)
  (sxcl-native-check (equal text (decode-coding-string bytes 'utf-8-unix)) 'utf8-roundtrip)
  (sxcl-native-check (not (or (ucs-char #xd800) (ucs-char #x110000))) 'unicode-range))

(with-temp-buffer
  (insert ";;; test.el --- -*- lexical-binding:t; coding:utf-8 -*-\n")
  (sxcl-native-check (eq (find-coding-system-magic-cookie) 'utf-8) 'compact-cookie))
(sxcl-native-check (equal (mapcar 'char-ucs (list ?\x0100 ?\u03bb ?\U0001f600 ?\N{U+D7FF}))
                          '(256 955 128512 55295))
                   'unicode-literals)
(let ((lexical-binding t))
  (dolist (bad '("?\\u123" "?\\x" "?\\U00110000" "?\\ud800" "?\\N{U+41"))
    (sxcl-native-check (condition-case nil (progn (read-from-string bad) nil)
                         (invalid-read-syntax t)) 'invalid-literal)))

(sxcl-native-workspace)
(let ((source (current-buffer)) (results sxcl-values-buffer))
  (sxcl-native-check (and (eq major-mode 'sxcl-mode)
                          (eq (key-binding "\C-c\C-e") 'sxcl-eval-other-window))
                     'source-selected)
  (dolist (item (cdr sxcl-native-menu))
    (when (vectorp item)
      (sxcl-native-check (commandp (aref item 1)) item)))
  ;; Batch mode suppresses automatic fontification. Use the same parser
  ;; and keyword rules as the window redisplay code.
  (font-lock-reset-defaults)
  (font-lock-set-defaults-1 t)
  (font-lock-fontify-region (point-min) (point-max))
  (save-excursion
    (goto-char (point-min))
    (dolist (pair '(("defvar" . font-lock-keyword-face)
                    ("*count*" . font-lock-variable-name-face)
                    ("defun" . font-lock-keyword-face)
                    ("count-up" . font-lock-function-name-face)
                    ("interactive" . font-lock-keyword-face)
                    ("incf" . font-lock-keyword-face)
                    ("values" . font-lock-keyword-face)))
      (search-forward (car pair))
      (sxcl-native-check (eq (get-text-property (1- (point)) 'face) (cdr pair)) pair)))
  (with-current-buffer results
    (sxcl-native-check (and buffer-read-only
                            (equal sxcl-values-objects (list 42 3/2 source))
                            (eq (key-binding "g") 'sxcl-values-repeat)
                            (eq (key-binding "\r") 'sxcl-values-inspect))
                       'initial-results))
  (goto-char (point-max))
  (insert "\n(values nil 17 (list 1 2))")
  (let ((current-prefix-arg '(4)))
    (call-interactively 'sxcl-eval-other-window))
  (sxcl-native-check (eq results sxcl-values-buffer) 'reuse-buffer)
  (save-excursion
    (goto-char (point-min))
    (insert ";; Move all source markers.\n")
    (search-forward "17")
    (replace-match "23"))
  (garbage-collect)
  (with-current-buffer results
    (sxcl-native-check (and sxcl-values-compiled
                            (equal sxcl-values-objects '(nil 17 (1 2)))
                            (eq (get-text-property (point) 'sxcl-value-index) 0))
                       'compiled-values)
    (sxcl-values-repeat)
    (sxcl-native-check (equal sxcl-values-objects '(nil 23 (1 2))) 'repeat-after-edit))
  (switch-to-buffer results)
  (forward-line 2)
  (let ((expected (nth 2 sxcl-values-objects)))
    (command-execute (key-binding "\r"))
    (sxcl-native-check (and (eq major-mode 'sxcl-inspector-mode)
                            (eq expected (sxcl-inspected-object sxcl-inspection-state)))
                       'inspect-original-list)
    (sxcl-inspector-close))
  (switch-to-buffer source)
  (goto-char (point-max))
  (insert "\n(values)")
  (sxcl-eval-other-window)
  (with-current-buffer results
    (sxcl-native-check (and (null sxcl-values-objects)
                            (string-match "(no values)" (buffer-string))) 'zero-values))
  (sxcl-eval-string
   "(defclass native-note () ())
    (defclass native-bad-note () ())
    (defmethod print-object ((note native-note) stream)
      (format stream \"note in ~A\" (buffer-name)) note)
    (defmethod print-object ((note native-bad-note) stream)
      (error \"broken printer\"))")
  (let ((name (buffer-name)))
    (insert "\n(values (make-instance 'native-note) (make-instance 'native-bad-note) 42)")
    (sxcl-eval-other-window)
    (with-current-buffer results
      (sxcl-native-check (search-forward (concat "note in " name) nil t) 'live-printer)
      (sxcl-native-check (search-forward "#<printer failed: broken printer>" nil t) 'printer-error)
      (sxcl-native-check (eq (get-text-property (point) 'sxcl-value-index) 1) 'inspectable-error)
      (sxcl-native-check (search-forward "42" nil t) 'printers-continue)))
  ;; A reader macro can consume several ordinary sexps. The values
  ;; buffer must show the entire source, and replay in the same readtable.
  (with-temp-buffer
    (sxcl-mode)
    (insert "(set-macro-character #\\@ (lambda (in ch)
                (list '+ (read in t nil t) (read in t nil t))))")
    (sxcl--eval-nearby nil t)
    (insert "\n@ 19 23  ;; ignored\n")
    (sxcl-eval-other-window t)
    (with-current-buffer results
      (sxcl-native-check (equal sxcl-values-objects '(42)) 'custom-reader-values)
      (goto-char (point-min))
      (sxcl-native-check (search-forward "@ 19 23\n" nil t) 'custom-reader-span))
    (goto-char (point-min))
    (search-forward "19 23")
    (replace-match "20 23")
    (garbage-collect)
    (with-current-buffer results
      (sxcl-values-repeat)
      (sxcl-native-check (equal sxcl-values-objects '(43)) 'custom-reader-repeat))
    ;; A reader may hand back an existing object. Re-resolving its
    ;; contents as tokens would lose its identity and package.
    (sxcl-eval-string
     "(defparameter *reader-token* (list :token))
      (set-macro-character #\\@ (lambda (s c) (list 'quote *reader-token*)))")
    (erase-buffer)
    (insert "(eq @ *reader-token*)")
    (sxcl-eval-other-window nil)
    (with-current-buffer results
      (sxcl-native-check (equal sxcl-values-objects '(t)) 'reader-object)
      (sxcl-values-repeat)
      (sxcl-native-check (equal sxcl-values-objects '(t)) 'reader-object-repeat))
    (with-temp-buffer
      (sxcl-mode)
      (sxcl-native-check (equal (sxcl-eval-string "(get-macro-character #\\@)") '(nil nil))
                         'buffer-readtable-isolated)))
  (insert "\n(error \"unexpected auto-evaluation\")")
  (sxcl-native-workspace)
  (sxcl-native-check (eq source (current-buffer)) 'reopen-existing)
  (with-temp-buffer
    (emacs-lisp-mode)
    (sxcl-native-check (not (eq (key-binding "\C-c\C-e") 'sxcl-eval-other-window))
                       'local-bindings))
  (with-temp-buffer
    (sxcl-mode)
    (insert "(defun sxcl-native-increment (n) (1+ n))")
    (sxcl-compile-defun)
    (sxcl-native-check (= 42 (sxcl (sxcl-native-increment 41))) 'compiled-command)
    (insert "\n(sxcl-native-increment 5)")
    (sxcl-eval-other-window))
  (with-current-buffer results
    (sxcl-native-check (condition-case nil (progn (sxcl-values-repeat) nil) (error t))
                       'dead-source)
    (sxcl-values-close))
  (sxcl-native-check (not (buffer-live-p results)) 'release-results))
;; Exercise the same hit map in batch without opening a display. Columns
;; 1 through 3 expand a tab and two hidden characters precede the c.
(load (expand-file-name "wayland/paint.el" sxcl-directory) nil t)
;; Combine an expanded tab, a two-cell grapheme, a reversed run and a
;; hidden span. The visual indices address the row before its offsets
;; are applied. Both drag directions must include the entire grapheme.
(let ((row [10 "a  éאבג!" nil ((2 . 11) (8 . 19))])
      (map [0 1 2 3 3 7 6 5 8]))
  (sxcl-native-check
   (equal (mapcar (lambda (i) (sxcl-view-visual-point row map i))
                  '(0 1 2 3 4 5 6 7 8 9))
          '(10 11 11 12 12 16 15 14 19 20)) 'visual-display-columns)
  (sxcl-native-check
   (equal (mapcar (lambda (i) (sxcl-view-visual-column map i)) '(3 4 5 6 7 9))
          '(3 3 7 6 5 9)) 'visual-cursor)
  (sxcl-native-check
   (and (equal (sxcl-view-drag-range row map 3 4) '(12 . 14))
        (equal (sxcl-view-drag-range row map 5 3) '(14 . 12))
        (equal (sxcl-view-drag-range row map 5 8) '(19 . 14))
        (equal (sxcl-view-drag-range row map 8 5) '(14 . 19)))
   'visual-drag))
(let* ((row [1 "a   bc" nil ((2 . 2) (3 . 2) (5 . 6))])
       (window (selected-window))
       (leaf (make-sxcl-leaf
              :window window :buffer (current-buffer)
              :edges (window-pixel-edges window) :start (window-start window)
              :hscroll (window-hscroll window)
              :stamp (list (buffer-modified-tick) (point-min) (point-max))))
       (sxcl-view-hits
        (list (make-sxcl-hit :leaf leaf :left 0 :top 32 :width 100 :height 20
                             :pitch 20 :cell 10 :skip 0 :rows (list row)))))
  (sxcl-native-check
   (equal (mapcar (lambda (col) (sxcl-view-row-point row col)) '(0 1 2 3 4 5 30))
          '(1 2 2 2 3 6 7)) 'display-columns)
  ;; The border is outside the client rectangle on all four sides.
  (dolist (coords '((-1 42) (100 42) (55 31) (55 52)))
    (sxcl-native-check (null (apply 'sxcl-view-hit-at coords)) 'outside-window))
  (sxcl-view-click 55 42)
  (sxcl-native-check (= (point) 6) 'display-click)
  (insert "x")
  (sxcl-view-click 5 42)
  (sxcl-native-check (= (point) 7) 'stale-click))
(let* ((window (selected-window))
       (old (window-hscroll window))
       (page (max 1 (- (window-width window) 2)))
       (leaf (make-sxcl-leaf :window window))
       (bar (sxcl-view-bar-metrics t 228 0 page (* page 4)))
       (hit (make-sxcl-hit :leaf leaf :horizontal bar)))
  (sxcl-native-check (equal (sxcl-bar-thumb bar) '(14 . 64)) 'horizontal-thumb)
  (sxcl-native-check (= (sxcl-bar-travel (sxcl-view-bar-metrics t 228 0 80 80)) 0)
                     'no-horizontal-overflow)
  (unwind-protect
      (progn
        (set-window-hscroll window 0)
        (sxcl-view-bar-press hit bar 100 0)
        (sxcl-native-check (= (window-hscroll window) page) 'page-right)
        (sxcl-view-pan hit 9999)
        (sxcl-native-check (= (window-hscroll window) (* 3 page)) 'right-limit)
        (sxcl-view-pan hit -9999)
        (sxcl-native-check (zerop (window-hscroll window)) 'left-limit))
    (set-window-hscroll window old)))
(with-temp-buffer
  (setq tab-width 8)
  (insert "a\tb\nshort")
  (sxcl-native-check (= (sxcl-view-longest-line '([1] [3] [5])) 9) 'tabbed-width))
(save-window-excursion
  (sxcl-scratch)
  (erase-buffer)
  (insert "(defvar *pretty-calls* 0)\n(values (list (incf *pretty-calls*) 2 3) :done)")
  (sxcl-eval-buffer)
  (sxcl-pprint-last-sexp)
  (with-current-buffer "*SXCL Pretty Print*"
    (sxcl-native-check (and buffer-read-only (eq (key-binding "q") 'quit-window)
                            (equal (buffer-string) "(2 2 3)\n:done\n"))
                       'pretty-multiple-values))
  (sxcl-eval-other-window)
  (with-current-buffer sxcl-values-buffer
    (setcar (car sxcl-values-objects) 42)
    (funcall (key-binding "p")))
  (with-current-buffer "*SXCL Pretty Print*"
    (sxcl-native-check (equal (buffer-string) "(42 2 3)\n") 'pretty-live-value))
  (sxcl-native-check (equal (sxcl-eval-string "*pretty-calls*") '(3)) 'pretty-no-replay)
  (funcall (sxcl #'inspect) (list 4 5 6))
  (funcall (key-binding "p"))
  (with-current-buffer "*SXCL Pretty Print*"
    (sxcl-native-check (equal (buffer-string) "(4 5 6)\n") 'pretty-inspector)))
(princ "Native SXCL font lock, commands, values, replay, inspector and display clicks passed\n")
