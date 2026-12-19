;;; debugger-tests.el --- Suspended lexical frames and recovery
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-test-debug (source compiled expression driver expected)
  (let ((sxcl--debug-build t)) (sxcl-eval-string source compiled))
  (let ((sxcl--debug-driver driver) (home (current-buffer))
        result)
    (setq result (sxcl-eval-string
                  (concat "(handler-bind ((error #'sxcl--debug-error)) " expression ")")
                  compiled))
    (sxcl-check (equal result expected) (list expression compiled result))
    (sxcl-check (and (null sxcl--debug-stack) (null sxcl--debug-frames)
                     (eq home (current-buffer))
                     (not (get-buffer "*SXCL Debugger*")))
                'debugger-unwound)))

(defun sxcl-test-debug-key (key)
  (command-execute (key-binding key)))

(dolist (compiled '(nil t))
  (let ((actions '("s" "o" "s" "u" "o")) visited)
    (sxcl-test-debug
     "(defun sxcl-stepped-call (n) (incf n) (* 2 n))
      (defun sxcl-stepped-parent (x)
        (break)
        (sxcl-stepped-call x)
        (sxcl-stepped-call x)
        (values x (1+ x)))"
     compiled "(sxcl-stepped-parent 41)"
     (lambda ()
       (push (car (aref (sxcl--selected-frame) 7)) visited)
       (sxcl-test-debug-key (pop actions)))
     '(41 42))
    (sxcl-check (and (not actions) (not sxcl--active-sites)
                     (equal (nreverse visited)
                            '("(break)" "(sxcl-stepped-call x)" "(sxcl-stepped-call x)"
                              "(incf n)" "(values x (1+ x))"))) 'step-over-and-out))
  (let ((pauses 0))
    (sxcl-test-debug
     "(defun sxcl-two-breaks () (break) (break) 11)"
     compiled "(sxcl-two-breaks)"
     (lambda () (setq pauses (1+ pauses)) (sxcl-test-debug-key "s")) '(11))
    (sxcl-check (= pauses 2) 'step-explicit-break))

  ;; A lexical variable shadows the parameter. The edited cell is shared
  ;; with the closure created before the stop, even after collection.
  (sxcl-test-debug
   "(defun sxcl-dbg-pause (x &optional (bonus 1))
      (let* ((x (+ x bonus)) (get-x (lambda () x)))
        (break \"pause\")
        (values x (funcall get-x) bonus)))"
   compiled "(sxcl-dbg-pause 20)"
   (lambda ()
     (sxcl-check (eq major-mode 'sxcl-debugger-mode) 'debug-mode)
     (sxcl-check (and sxcl--debug-paused (eq (key-binding "c") 'sxcl-debug-continue))
                 'paused)
     (sxcl-check (equal (sxcl--debug-values "(values x bonus)") '(21 1)) 'lexical-default)
     (sxcl-check
      (equal (sxcl--debug-values
              "(setq *readtable* (copy-readtable nil))
               (set-macro-character #\\@ (lambda (s ch) (list '* 2 (read s t nil t))))
               @x") '(42))
      'debugger-local-readtable)
     (sxcl-check (equal (sxcl--debug-values "(get-macro-character #\\@)") '(nil nil))
                 'debugger-readtable-restored)
     (sxcl-debug-eval "(incf x 21)")
     (garbage-collect)
     (sxcl-check (equal (sxcl--debug-values "(funcall get-x)") '(42)) 'live-cell))
   '(42 42 1))

  ;; Stop inside a scope with both namespaces in play. The recursion
  ;; cell for WALK and the hidden instance in WITH-SLOTS survive a GC.
  (sxcl-eval-string "(defclass sxcl-dbg-box () ((amount :initform 3)))" compiled)
  (sxcl-test-debug
   "(defun sxcl-dbg-local (value)
      (let ((obj (make-instance 'sxcl-dbg-box)))
        (with-slots ((amount amount)) obj
          (labels ((walk (n) (if (zerop n) value (walk (1- n)))))
            (macrolet ((bump (n) (list 'incf 'amount n)))
              (flet ((value (n) (+ n value)))
                (break)
                (values amount (value 1) (walk 2))))))))"
   compiled "(sxcl-dbg-local 6)"
   (lambda ()
     (garbage-collect)
     (sxcl-check (and (string-match "<function>" (buffer-string))
                      (string-match "<macro>" (buffer-string))
                      (string-match "<symbol macro>" (buffer-string)))
                 'debug-namespaces)
     (sxcl-check (equal (sxcl--debug-values "(values (walk 3) (funcall #'value 1) amount)")
                        '(6 7 3)) 'local-function-lookup)
     (sxcl-check (equal (sxcl--debug-values "(setq value 20) (bump (value 19))") '(42))
                 'debug-symbol-place))
   '(42 21 20))
  (sxcl-test-debug
   "(defun sxcl-dbg-shadow (x)
      (macrolet ((step (n) (list '+ n 100)))
        (flet ((step (n) (+ x n)))
          (symbol-macrolet ((place x))
            (let ((place 9)) (break) (values x place))))))"
   compiled "(sxcl-dbg-shadow 7)"
   (lambda ()
     (sxcl-check (equal (sxcl--debug-values "(setq place (step 1))") '(8))
                 'debug-shadow))
   '(7 8))

  ;; Update a caller, evaluate in its original buffer, visit its marker
  ;; via the existing inspector, then supply two values for the callee.
  (sxcl-test-debug
   "(defun sxcl-dbg-inner (x) (let ((v (* x 2))) (error \"stop\")))
    (defun sxcl-dbg-outer (x)
      (let ((here (point-marker)))
        (multiple-value-bind (a b) (sxcl-dbg-inner (1+ x))
          (values x a b))))"
   compiled "(sxcl-dbg-outer 4)"
   (lambda ()
     (sxcl-check (equal (sxcl--debug-values "(values x v)") '(5 10)) 'inner-lexicals)
     (sxcl-test-debug-key "n")
     (sxcl-check (equal (sxcl--debug-values "(eq (current-buffer) (marker-buffer here))")
                        '(t)) 'frame-current-buffer)
     (sxcl-debug-eval "(setq x 20)")
     (sxcl-debug-inspect "here")
     (sxcl-check (markerp (sxcl-inspected-object sxcl-inspection-state)) 'inspect-local)
     (sxcl-test-debug-key "q")
     (sxcl-check (eq (current-buffer) sxcl--debug-buffer) 'back-to-debugger)
     (sxcl-test-debug-key "p")
     (sxcl-debug-return "(values v (+ x v))"))
   '(20 10 15))

  ;; Retries invoke the newly installed global, preserve the complete
  ;; argument list and unwind only the selected activation.
  (sxcl-test-debug
   "(defparameter *debug-events* nil)
    (defun sxcl-dbg-broken (n &key (factor 2))
      (unwind-protect (error \"replace me\") (push 'cleanup *debug-events*)))
    (defun sxcl-dbg-caller ()
      (push 'called *debug-events*)
      (multiple-value-bind (a b)
          (sxcl-dbg-broken (progn (push 'argument *debug-events*) 7) :factor 6)
        (values a b (reverse *debug-events*))))"
   compiled "(sxcl-dbg-caller)"
   (lambda ()
     (sxcl-eval-string
      "(defun sxcl-dbg-broken (n &key (factor 1)) (values (* n factor) factor))"
      compiled)
     (sxcl-test-debug-key "r"))
   '(42 6 (called argument cleanup)))

  (sxcl-test-debug
   "(defun sxcl-dbg-abort () (error \"stop\"))
    (defun sxcl-dbg-call () (1+ (sxcl-dbg-abort)))"
   compiled "(sxcl-dbg-call)"
   (lambda () (sxcl-test-debug-key "n") (sxcl-debug-return "(values)"))
   nil)

  ;; The inspector must preserve the restart's identity, use the
  ;; selected frame's lexical cells and release the suspended inspection.
  (let ((original (symbol-function 'read-string)) inspection)
    (unwind-protect
        (progn
          (fset 'read-string (lambda (&rest args) "(* scale 6)"))
          (sxcl-test-debug
           "(defun sxcl-dbg-correct (x scale)
              (check-type x integer) (values x scale))"
           compiled "(sxcl-dbg-correct :bad 7)"
           (lambda ()
             (sxcl-check (string-match "Store a new value" (buffer-string)) 'restart-report)
             (sxcl-test-debug-key "I")
             (setq inspection (current-buffer))
             (sxcl-check (eq (sxcl-inspected-object sxcl-inspection-state)
                             sxcl--debug-condition) 'inspect-same-condition)
             (sxcl-check (string-match "datum +:bad" (buffer-string)) 'type-datum)
             (sxcl-test-debug-key "\r")
             (garbage-collect)
             (sxcl-check (string-match "Active +t" (buffer-string)) 'live-restart)
             (sxcl-test-debug-key "R"))
           '(42 7))
          (sxcl-check (not (buffer-live-p inspection)) 'inspection-unwound))
      (fset 'read-string original)))

  ;; A restart can still take explicit arguments from frame evaluation.
  (sxcl-test-debug
   "(defun sxcl-dbg-restart (x)
      (restart-case (error \"recover\") (supply (v) (values v x))))"
   compiled "(sxcl-dbg-restart 6)"
   (lambda () (sxcl--debug-values "(invoke-restart 'supply (* x 7))"))
   '(42 6))

  (sxcl-test-debug
   "(defun sxcl-dbg-handled ()
      (handler-case (error \"caught\") (error (e) :handled)))"
   compiled "(sxcl-dbg-handled)"
   (lambda () (error "Debugger preempted a handler")) '(:handled))

  ;; Do not shadow the user's dynamically bound names with helper formals.
  (let ((name 4) (args 8) (tag 16) (text 32) (scope 64))
    (sxcl-test-debug
     "(defun sxcl-dbg-specials ()
        (break) (mapcar #'symbol-value '(name args tag text scope)))"
     compiled "(sxcl-dbg-specials)"
     (lambda ()
       (sxcl-check (equal (sxcl--debug-values "(list name args tag text scope)")
                          '((4 8 16 32 64))) 'debug-specials))
     '((4 8 16 32 64))))

  ;; Visible bindings during a sequential initializer include the
  ;; earlier siblings. The later bindings don't exist yet.
  (sxcl-test-debug
   "(defun sxcl-dbg-sequential (x)
      (let* ((x (1+ x)) (z (progn (break) (* 2 x)))) z))"
   compiled "(sxcl-dbg-sequential 6)"
   (lambda ()
     (sxcl-check (equal (sxcl--debug-values "(incf x 14)") '(21)) 'sequential-scope))
   '(42))

  (let ((retries 0))
    (sxcl-test-debug
     "(defun sxcl-dbg-again (x) (error \"again\"))"
     compiled "(sxcl-dbg-again 42)"
     (lambda ()
       (setq retries (1+ retries))
       (sxcl-check (= (length sxcl--debug-frames) 1) 'one-retry-frame)
       (if (< retries 12) (sxcl-debug-retry) (sxcl-debug-return "x")))
     '(42))
    (sxcl-check (= retries 12) 'retried))

  ;; Read expressions in the defining package even when called from CL-USER.
  (sxcl-test-debug
   "(defpackage :debug-demo (:use :cl) (:export :compute))
    (in-package :debug-demo)
    (defun compute (private) (let ((extra 2)) (error \"private\")))
    (in-package :cl-user)"
   compiled "(debug-demo:compute 40)"
   (lambda () (sxcl-debug-return "(+ private extra)")) '(42)))

;; Drive the source loop with the same commands as the interactive user.
(save-window-excursion
  (let ((source (generate-new-buffer " *sxcl-debug-source*")))
    (unwind-protect
        (progn
          (switch-to-buffer source)
          (sxcl-mode)
          (insert "(defun sxcl-dbg-leaf (x) (error \"edit me\"))\n"
                  "(defun sxcl-dbg-root (x) (1+ (sxcl-dbg-leaf x)))\n")
          (sxcl-test-debug-key "\C-c\C-b")
          (let ((sxcl--debug-driver
                 (lambda ()
                   (sxcl-test-debug-key "d")
                   (sxcl-check (and (eq (current-buffer) source)
                                    (looking-at "(defun sxcl-dbg-leaf")) 'debug-source)
                   (delete-region (point) (progn (end-of-line) (point)))
                   (insert "(defun sxcl-dbg-leaf (x) (1+ (* 2 x)))")
                   (sxcl-test-debug-key "\C-c\C-d")
                   (sxcl-test-debug-key "\e,")
                   (sxcl-check (eq major-mode 'sxcl-debugger-mode) 'return-to-debugger)
                   (sxcl-test-debug-key "r"))))
            (sxcl-check (equal (sxcl-eval-string
                                "(handler-bind ((error #'sxcl--workspace-error))
                                   (sxcl-dbg-root 20))") '(42)) 'debug-fix-retry))
          (sxcl-check (eq (current-buffer) source) 'debug-source-restored)
          (goto-char (point-min))
          (sxcl-test-debug-key "\e\C-x")
          (sxcl-check (equal (sxcl-dbg-leaf 3) 7) 'plain-definition))
      (when (buffer-live-p source) (kill-buffer source)))))

;; Steps follow executed source forms. Identical sibling forms have
;; different markers, and a callback can edit the buffer between stops.
(dolist (compiled '(nil t))
  (save-window-excursion
    (let ((source (generate-new-buffer " *sxcl-step-source*")) stops)
      (unwind-protect
          (progn
            (switch-to-buffer source)
            (sxcl-mode)
            (insert ";; header\n(defun sxcl-dbg-step (x)\n"
                    "  (break)\n  (incf x)\n  #| (incf x) |#\n  (incf x)\n"
                    "  (if t (values x (1+ x)) (error \"never\")))\n")
            (goto-char (point-min))
            (forward-line 1)
            (sxcl-debug-defun compiled)
            (goto-char (point-min))
            (insert ";; moved\n")
            (let ((sxcl--debug-driver
                   (lambda ()
                     (let ((x (car (sxcl--debug-values "x"))))
                       (sxcl-test-debug-key ".")
                       (sxcl-check (eq (current-buffer) source) 'step-source)
                       (push (list (line-number) x (char-after)) stops)
                       (sxcl-test-debug-key "\e,")
                       (garbage-collect)
                       (sxcl-test-debug-key "s")))))
              (sxcl-check (equal (sxcl-eval-string "(sxcl-dbg-step 40)" compiled)
                                 '(42 43)) 'step-values))
            (sxcl-check (equal (nreverse stops)
                               '((4 40 ?\() (5 40 ?\() (7 41 ?\() (8 42 ?\() (8 42 ?\() (8 42 ?\()))
                        'step-identity)
            (sxcl-check (and (null sxcl--step-state) (null sxcl--debug-stack)
                             (eq (current-buffer) source)) 'step-unwind))
        (when (buffer-live-p source) (kill-buffer source))))))

;; Instrumented interactive commands can use the same handler boundary.
(let ((sxcl--debug-build t))
  (sxcl-eval-string
   "(defun sxcl-dbg-command () (interactive) (let ((n 6)) (error \"command\")))" t))
(let ((sxcl--debug-driver (lambda () (sxcl-debug-return "(* n 7)"))))
  (sxcl-check (= 42 (sxcl-debug-command 'sxcl-dbg-command)) 'debug-command))
(let ((sxcl--debug-driver (lambda () nil)))
  (sxcl-check (condition-case err (progn (sxcl-debug-command 'sxcl-dbg-command) nil)
                (error (equal (cadr err) "command"))) 'original-error)
  (sxcl-check (not (get-buffer "*SXCL Debugger*")) 'error-cleanup))

(princ "SXCL lexical debugger and restart checks passed\n")
