;;; lexical-tests.el --- Elisp binding comparison  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'cl-lib)

;; GNU sets the source reader's switch for .el, and clears it while
;; loading .elc. The compiled code already has its binding rules.
(defvar sxcl-lex-mode-ok
  (if (string-match "\\.elc\\'" load-file-name) (not lexical-binding) lexical-binding))
(defvar sxcl-lex-special 11)
(defvar sxcl-lex-file-only)

(defun sxcl-lex-cell (cell)
  "Read the cell."
  (declare (gv-setter sxcl-lex-store))
  (car cell))
(defun sxcl-lex-store (cell value) (setcar cell value))

(defsubst sxcl-lex-score (entry)
  (declare (gv-setter sxcl-lex-set-score))
  (cdr entry))
(defun sxcl-lex-set-score (entry value) (setcdr entry value))

(defun sxcl-lex-read-special () sxcl-lex-special)
(defun sxcl-lex-parameter (sxcl-lex-special)
  (list sxcl-lex-special (sxcl-lex-read-special)))
(defun sxcl-lex-read-file () sxcl-lex-file-only)
(defun sxcl-lex-read-free () (symbol-value 'sxcl-lex-free))

(defmacro sxcl-lex-delay (&rest forms)
  (list 'function (cons 'lambda (cons nil forms))))

(progn
  (defmacro sxcl-lex-in-progn (form) (list 'lambda nil form))
  (defun sxcl-lex-in-progn-reader (x) (sxcl-lex-in-progn x)))

(defun sxcl-lex-counter (n)
  "A reader and writer over the same parameter."
  (list (sxcl-lex-delay n)
        (lambda (&optional step &rest more)
          (setq n (+ n (or step 1) (length more))))))

(defun sxcl-lex-capture ()
  (let* ((n 1)
         (old (lambda () n))
         (n (1+ n))
         (inc (lambda () (setq n (1+ n)))))
    (list old inc (lambda () (lambda () n)))))

(defun sxcl-lex-trap ()
  (condition-case err
      (error "stopped")
    (error (lambda () (car err)))))

(defun sxcl-lex-command (start)
  (lambda ()
    "Count invocations."
    (interactive)
    (cl-incf start)))

(defun sxcl-lex-prompt (start)
  (lambda (value)
    (interactive (list (cl-incf start)))
    (+ start value)))

(defun sxcl-test-lexical ()
  (let ((entry (cons 'rank 1)) (reads 0))
    (prin1 (list (setf (sxcl-lex-score (progn (cl-incf reads) entry)) 42)
                 (sxcl-lex-score entry) reads))
    (terpri))
  (let* ((sxcl-lex-free 'hidden)
         (pair (sxcl-lex-counter 10))
         (other (sxcl-lex-counter 90))
         (cells (sxcl-lex-capture))
         (inner (funcall (nth 2 cells)))
         (trap (sxcl-lex-trap))
         (cmd (sxcl-lex-command 4))
         (prompt (sxcl-lex-prompt 20))
         (env (list (cons 'sxcl-lex-x 10)))
         (add (eval '(lambda () (setq sxcl-lex-x (1+ sxcl-lex-x))) env))
         (n 99))
    (garbage-collect)
    (dolist
        (answer
         (list
          (list 'functions (not (null (cl-functionp (lambda (x) x))))
                (not (null (cl-functionp (lambda () n))))
                (cl-functionp '(lambda (x) x)))
          (list 'file sxcl-lex-mode-ok (special-variable-p 'sxcl-lex-special))
          (let ((cell (list 10)) (calls 0))
            (setf (sxcl-lex-cell (progn (setq calls (1+ calls)) cell)) 42)
            (list 'setter calls cell (sxcl-lex-cell cell)))
          (list 'progn (funcall (sxcl-lex-in-progn-reader 23)))
          (list 'counter (funcall (car pair)) (funcall (cadr pair))
                (funcall (cadr pair) 5 'x 'y) (funcall (car pair))
                (funcall (car other)) n)
          (list 'shadow (funcall (car cells)) (funcall inner)
                (funcall (cadr cells)) (funcall inner) (funcall (car cells)))
          (list 'visibility sxcl-lex-free
                (condition-case nil (sxcl-lex-read-free) (void-variable 'void)))
          (list 'parallel (let ((n 1) (x n)) (list n x))
                (let* ((n 1) (x n)) (list n x)))
          (list 'dynamic (let ((sxcl-lex-special 12)) (sxcl-lex-read-special))
                (sxcl-lex-read-special) (sxcl-lex-parameter 22)
                (let ((sxcl-lex-file-only 13)) (sxcl-lex-read-file)))
          (list 'handler (funcall trap))
          (list 'command (and (commandp cmd) t) (call-interactively cmd) (funcall cmd))
          (list 'arguments (call-interactively prompt)
                (call-interactively prompt) (funcall prompt 1))
          (list 'eval (funcall add) (cdar env)
                (eval '(let ((n 7)) ((lambda (x) (+ n x)) 4)) t)
                (funcall (eval '(let ((x 42)) (lambda () x)) t)))
          (list 'iteration (cl-loop for i in '(1 3 5) collect (+ i n))
                (mapcar (lambda (x) (+ n x)) '(1 3 5)))
          (list 'templates (let ((xs 42)) (car (list `(,xs) nil)))
                (let ((xs '(`(a b) more))) (cadr xs)))
          (let ((x 0))
            (list 'unwind
                  (catch 'done (unwind-protect (throw 'done 20) (setq x 42))) x))
          (let ((xs nil))
            (dolist (item '(1 2 3))
              (push (lambda () (setq item (1+ item))) xs))
            (list 'callbacks (mapcar #'funcall xs)))
          (let ((xs nil))
            (dotimes (i 3)
              (push (lambda () i) xs))
            (list 'indices (mapcar #'funcall xs)))
          (let ((lexical-binding t))
            (list 'compile
                  (funcall (funcall (byte-compile '(lambda (q) (lambda () q))) 31))))
          (let* ((outer 30)
                 (reader (lambda () outer)))
            (setq outer 32)
            (list 'late-write (funcall reader)))
          (let* ((x 5) (f (lambda () (setq x (1+ x))))
                 (y (funcall f)))
            (list 'initializer y (funcall f) x))
          (list 'external (eval '(setq sxcl-lex-x 15) env) (funcall add)
                (cdar env))
          (with-temp-buffer
            (let ((marker (point-marker)) (events 0))
              (add-hook 'after-change-functions
                        (lambda (&rest _ignored) (setq events (1+ events))) nil t)
              (garbage-collect)
              (insert "xy")
              (list 'hook events (eq (marker-buffer marker) (current-buffer)))))))
      (prin1 answer)
      (terpri))))
