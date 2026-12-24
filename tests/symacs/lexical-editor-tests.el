;;; lexical-editor-tests.el --- Elisp loading, evaluation and interop
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file deliberately has no mode cookie.  A lexical source load
;; must not leak its file-local declarations into the caller.
(load (expand-file-name "../tests/symacs/shared-counter.el" sxcl-directory) nil t)
(sxcl-check (equal (sxcl-shared-counter-demo) '(40 40 (41 41/2) 100 101 101))
            'shared-lexical-cell)
(let ((env (list (cons 'sxcl-lex-shared 8))))
  (sxcl-check (and (= 9 (eval '(sxcl (incf sxcl-lex-shared)) env))
                   (= 9 (cdar env)))
              'sxcl-environment-write))
(sxcl-check (equal
             (eval '(let* ((x 1) (read-it (sxcl (lambda () x))))
                      (setq x 10)
                      (list (funcall read-it) (sxcl (let ((x 22)) x)))) t)
             '(10 22)) 'late-elisp-write)

(require 'cl-lib)
;; An imported CL function and an Elisp lexical may have the same name.
(sxcl-check
 (equal (eval '(let ((count 3) (length 8))
                 (let ((add (sxcl (lambda () (incf count (count length '(8 8 9)))))))
                   (setq count 7)
                   (list (funcall add) count (sxcl (let ((count 1)) count))
                         (sxcl (length '(1 2)))))) t)
        '(9 9 1 2))
 'cl-function-elisp-location)
(sxcl-check
 (equal (eval '(let ((values-cell (list 4)))
                 (cl-symbol-macrolet ((position (car values-cell)))
                   (sxcl (incf position))
                   (list (car values-cell) (sxcl (position 6 '(5 6)))))) t)
        '(5 1))
 'cl-function-elisp-symbol-macro)
(sxcl-check
 (equal (eval '(let ((xs (list 0)) (count 0))
                 (cl-symbol-macrolet ((item (car (progn (cl-incf count) xs))))
                   (let ((read-it (sxcl (lambda () item))))
                     (sxcl (setq item (/ (+ 4 count) 2)))
                     (list (car xs) (funcall read-it) count
                           (sxcl (let ((item 7)) item)))))) t)
        '(5/2 5/2 2 7))
 'elisp-place-sxcl-value)

(let* ((file (expand-file-name "../tests/symacs/lexical-tests.el" sxcl-directory))
       (lexical-binding nil) saved)
  (load file nil t)
  (setq saved (sxcl-lex-counter 40))
  (funcall (cadr saved))
  (load file nil t)
  (garbage-collect)
  (sxcl-check (and (not lexical-binding)
                   (not (special-variable-p 'sxcl-lex-file-only))
                   (= 42 (funcall (cadr saved)))
                   (= 42 (funcall (car saved)))
                   (= 40 (funcall (car (sxcl-lex-counter 40)))))
              'lexical-reload)
  (sxcl-check (= (sxcl (funcall (car elisp:saved))) 42) 'lexical-sxcl-call))

;; The first expansion allocates a fresh form. The autoload of its head
;; collects before the second expansion sees the argument.
(autoload 'sxcl-lex-autoloaded
    (expand-file-name "../tests/symacs/lexical-autoload.el" sxcl-directory) nil nil 'macro)
(defmacro sxcl-lex-outer (value)
  (list 'sxcl-lex-autoloaded (list '1+ value)))
(sxcl-check (equal (macroexpand '(sxcl-lex-outer 19)) '(+ (1+ 19) 22))
            'macro-autoload-gc)

;; Evaluating the same source in each editor entry point should yield
;; a closure even when the region excludes the cookie.
(defvar sxcl-lex-evaluated nil)
(with-temp-buffer
  (insert ";;; editor test -*- mode: emacs-lisp; lexical-binding: t; -*-\n")
  (let ((start (point)))
    (insert "(setq sxcl-lex-evaluated (let ((x 9)) (lambda () (setq x (1+ x)))))\n")
    (emacs-lisp-mode)
    (sxcl-check lexical-binding 'lexical-mode)
    (eval-buffer)
    (sxcl-check (= 10 (funcall sxcl-lex-evaluated)) 'lexical-buffer)
    (setq sxcl-lex-evaluated nil)
    (eval-region start (point-max))
    (sxcl-check (= 10 (funcall sxcl-lex-evaluated)) 'lexical-region)
    (sxcl-check (= 11 (funcall (eval-interactive '(let ((x 11)) (lambda () x)))))
                'lexical-interactive)
    (sxcl-check (equal '(4 3 2)
                       (eval '(let (calls)
                                (dolist (n '(1 2 3))
                                  (push (lambda () (setq n (1+ n))) calls))
                                (mapcar #'funcall calls)) t))
                'lexical-eval-loop)))

(let ((lexical-binding t))
  (with-temp-buffer
    (insert ";; -*- lexical-binding: nil; -*-\n"
            "(setq sxcl-lex-evaluated (let ((x 7)) (lambda () x)))")
    (eval-buffer)
    (let ((x 23))
      (sxcl-check (= 23 (funcall sxcl-lex-evaluated)) 'dynamic-cookie)))
  (sxcl-check lexical-binding 'restore-lexical-binding))

;; Defining macros and using them in one top-level progn requires
;; expansion in source order.
(with-temp-buffer
  (insert ";; -*- lexical-binding: t -*-\n"
          "(progn (defmacro sxcl-lex-save (arg) (list 'lambda nil arg))\n"
          "       (setq sxcl-lex-evaluated (let ((x 37)) (sxcl-lex-save x))))")
  (eval-buffer)
  (sxcl-check (= 37 (funcall sxcl-lex-evaluated)) 'lexical-macro-order))

(with-temp-buffer
  (insert "#!/usr/bin/env emacs\n;; -*- lexical-binding: t -*-\n"
          "(let ((x 42)) (defmacro sxcl-lex-constant () x))\n"
          "(setq sxcl-lex-evaluated (sxcl-lex-constant))")
  (eval-buffer)
  (sxcl-check (= 42 sxcl-lex-evaluated) 'lexical-macro-environment))

;; The file's own cookie wins over the mode in the caller. Declarations
;; introduced by this eval do not escape, even if evaluation unwinds.
(let ((lexical-binding nil))
  (with-temp-buffer
    (insert ";; -*- lexical-binding: t -*-\n"
            "(defvar sxcl-lex-fleeting)\n(error \"test unwind\")")
    (sxcl-check (condition-case nil (eval-buffer) (error t)) 'lexical-error)
    (sxcl-check (and (not lexical-binding)
                     (not (special-variable-p 'sxcl-lex-fleeting)))
                'lexical-unwind)))

(let ((sxcl-lex-evaluated nil))
  (with-temp-buffer
    (insert ";; -*- lexical-binding: t; -*-\n"
            "(setq sxcl-lex-evaluated (let ((x 40)) (lambda () (+ x 2))))")
    (let ((source (current-buffer)))
      (with-temp-buffer
        (eval-buffer source)
        (sxcl-check (= 42 (funcall sxcl-lex-evaluated)) 'other-lexical-buffer)))))
(princ "Lexical Elisp buffer, reload, command and SXCL checks passed\n")
