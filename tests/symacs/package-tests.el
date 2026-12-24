;;; package-tests.el --- Source reader and package checks
;; SPDX-License-Identifier: GPL-3.0-or-later
(defun sxcl-source-error (text)
  (sxcl-check (condition-case nil (progn (sxcl-eval-string text) nil)
                (error t))
              (list 'reader-must-reject text)))

(dolist (compilep '(nil t))
  (sxcl-check
   (equal (sxcl-eval-string
           "(declaim (boolean *flag*) (fixnum *count*))
            (let ((s \"abc\")) (declare (simple-string s)) (length s))" compilep)
          '(3)) 'abbreviated-declarations)
  (sxcl-check
   (equal (sxcl-eval-string
           "(let ((s \"a\") (n 4))
              (declare ((simple-array character (1)) s))
              (locally (declare ((integer 0 5) n)) (values s n)))" compilep)
          '("a" 4)) 'compound-declarations)
  (dolist (entry '((*flag* . boolean) (*count* . fixnum)))
    (sxcl-check (eq (get (sxcl--read-symbol (car entry)) 'sxcl-declared-type)
                    (sxcl--read-symbol (cdr entry))) 'declared-type-identity)))
(dolist (compilep '(nil t))
  (sxcl-check
   (equal (sxcl-eval-string
           "(defun sxcl-reflect (x) (declare (ignorable x)) (return-from sxcl-reflect (1+ x)))
            (multiple-value-bind (form lexical name) (function-lambda-expression #'sxcl-reflect)
              (values (car form) lexical name (funcall (compile nil form) 41)
                      (equal form (second (assoc \"Lambda\" (sxcl-inspection-fields #'sxcl-reflect)
                                                 :test #'equal)))))" compilep)
          (sxcl '(lambda nil sxcl-reflect 42 t))) 'lambda-reflection)
  (sxcl-check
   (equal (sxcl-eval-string
           "(let* ((x 40) (old (lambda () (incf x))) (new (compile nil old)))
              (multiple-value-bind (form lexical name) (function-lambda-expression new)
                (values (equal form '(lambda () (incf x))) lexical name
                        (funcall old) (funcall new))))" compilep)
          '(t t nil 41 42)) 'captured-lambda-reflection))
(sxcl-source-error "(declaim (#:boolean *flag*))")
(sxcl-source-error "'..")
(sxcl-eval-string "(define-symbol-macro sxcl-empty nil)
                   (defvar *sxcl-special-cell*)
                   (defconstant +sxcl-static-cell+ 42)")
(dolist (form '("(defvar sxcl-empty)" "(defparameter sxcl-empty nil)"
                "(declaim (special sxcl-empty))" "(defconstant sxcl-empty 42)"
                "(define-symbol-macro *sxcl-special-cell* 1)"
                "(define-symbol-macro +sxcl-static-cell+ 2)"))
  (sxcl-source-error form))

(sxcl-eval-string
 "(defpackage :loc-a (:use :cl) (:export :f))
  (defpackage :loc-b (:use :cl) (:export :f))
  (defpackage :client-a (:use :cl) (:local-nicknames (:local :loc-a)))
  (defpackage :client-b (:use :cl) (:local-nicknames (:local :loc-b)))")
(sxcl-check
 (equal (sxcl-eval-string
         "(in-package :client-a)
          (defun use-a () 'local:f)
          (in-package :client-b)
          (defun use-b () 'local:f)
          (in-package :cl-user)
          (values (eq (client-a::use-a) 'loc-a:f)
                  (eq (client-b::use-b) 'loc-b:f)
                  (find-package :local))")
        '(t t nil)) 'package-local-nicknames)
(sxcl-source-error "(defpackage :bad-client (:local-nicknames (:one :nonexistent)))")

(sxcl-eval-string "(defconstant +sxcl-test+ 42)")
(sxcl-eval-string "(defconstant +sxcl-test+ 42)")
(dolist (form '("(setq +sxcl-test+ 3)" "(let ((+sxcl-test+ 9)) +sxcl-test+)"
                "(set '+sxcl-test+ 4)" "(makunbound '+sxcl-test+)"
                "(setf (symbol-value '+sxcl-test+) 5)" "(defconstant +sxcl-test+ 1)"
                "(progv '(+sxcl-test+) '(1) +sxcl-test+)"))
  (sxcl-source-error form))
(sxcl-check (equal (sxcl-eval-string "+sxcl-test+") '(42)) 'constant-still-bound)

(sxcl-eval-string
 "(defpackage :live (:use :cl :editor))
  (defun live::visit () (interactive) (current-buffer))
  (export 'live::visit :live)")
(sxcl-check (and (commandp 'live:visit)
                 (eq (command-execute 'live:visit) (current-buffer))) 'late-command)
(let ((saved (sxcl-eval-string "(fdefinition 'live:visit)")))
  (sxcl-eval-string "(setf (fdefinition 'live:visit) (lambda () 11))")
  (sxcl-check (not (fboundp 'live:visit)) 'ordinary-replacement)
  (sxcl-eval-string "(defun live:visit () (interactive) (current-buffer))
                     (fmakunbound 'live:visit)")
  (sxcl-check (and (not (fboundp 'live:visit))
                   (eq (funcall (car saved)) (current-buffer))) 'detached-command)
  (sxcl-eval-string "(defun live:visit () (interactive) (current-buffer))"))
(sxcl-eval-string "(unexport 'live:visit :live)")
(sxcl-check (not (fboundp 'live:visit)) 'withdraw-command)
(sxcl-source-error "live:visit")
(sxcl-check (equal (sxcl-eval-string "(live::visit)") (list (current-buffer))) 'still-private)

;; The CL plist never exposes the compiler's own metadata. The command
;; must keep both its home package and the buffer it closed over.
(let ((fn (car (sxcl-eval-string
                "(defpackage :before-cmd (:use :cl :editor) (:export :jump))
                 (let ((buf (current-buffer)))
                   (defun before-cmd:jump () (interactive) buf))
                 (setf (symbol-plist 'before-cmd:jump) '(:label 42))
                 (symbol-function 'before-cmd:jump)"))))
  (sxcl-check (and (commandp 'before-cmd:jump)
                   (equal '(42) (sxcl-eval-string "(get 'before-cmd:jump :label)")))
              'private-cl-plist)
  (fset 'taken-cmd:jump 'ignore)
  (unwind-protect
      (progn
        (sxcl-source-error "(rename-package :before-cmd :taken-cmd)")
        (sxcl-check (and (commandp 'before-cmd:jump) (eq 'ignore (symbol-function 'taken-cmd:jump)))
                    'no-partial-rename))
    (fmakunbound 'taken-cmd:jump))
  (sxcl-eval-string "(rename-package :before-cmd :after-cmd)")
  (garbage-collect)
  (sxcl-check (and (not (fboundp 'before-cmd:jump))
                   (member "after-cmd:jump" (all-completions "after-cmd:" obarray 'commandp))
                   (eq fn (indirect-function 'after-cmd:jump))
                   (eq (current-buffer) (command-execute 'after-cmd:jump)))
              'renamed-command)
  (sxcl-eval-string "(delete-package :after-cmd)")
  (sxcl-check (and (not (fboundp 'after-cmd:jump)) (eq (current-buffer) (funcall fn)))
              'retired-command))
(sxcl-check
 (equal (sxcl-eval-string
         "(defpackage :source-a (:use :cl) (:export :same))
          (defpackage :source-b (:use :cl) (:export :same))
          (defpackage :import-client (:use :source-a :source-b)
            (:shadowing-import-from :source-a :same))
          (eq 'source-a:same 'import-client::same)") '(t))
 'shadowing-import-from)

(dolist (compiled '(nil t))
  (let ((*package* sxcl--user))
    (sxcl-eval-string
     "(defpackage #:one (:use :cl :editor) (:nicknames :uno)
         (:export :answer :jump))
      (in-package #:one)
      (defun hidden (x) (+ x 1))
      (defun answer () (hidden 6))
      (defun jump () (interactive) (current-buffer))
      (in-package :cl-user)
      (defpackage :two (:use :cl) (:export :answer))
      (in-package :two)
      (defun hidden (x) (* x 2))
      (defun answer () (hidden 6))
      (in-package :cl-user)" compiled)
    (sxcl-check
     (equal (sxcl-eval-string
             "(values (one:answer) (TWO:ANSWER) (uno::hidden 1)
                      (eq 'one::hidden 'two::hidden)
                      (eq 'one:answer 'uno:answer)
                      (package-name (symbol-package 'one:answer)))" compiled)
            '(7 12 2 nil t "ONE")) 'separate-symbols)
    (sxcl-check (not (fboundp 'one::hidden)) 'no-private-alias)
    (sxcl-check (and (commandp 'one:jump)
                     (eq (command-execute 'one:jump) (current-buffer))) 'exported-command)
    (sxcl-check
     (equal (sxcl-eval-string
             "(defpackage :client (:use :cl :one)
                (:import-from :two :hidden))
              (in-package :client)
              (values (answer) (hidden 5)
                      (multiple-value-list (find-symbol \"ANSWER\"))
                      (multiple-value-list (find-symbol \"HIDDEN\"))
                      (multiple-value-list (find-symbol \"absent\")))" compiled)
            (list 7 10 (list (car (sxcl-eval-string "'one:answer")) :inherited)
                  (list (car (sxcl-eval-string "'two::hidden")) :internal) '(nil nil)))
     'import-and-inherit)
    (sxcl-check
     (equal (sxcl-eval-string
             "(defpackage :shadow (:use :cl :one :two) (:shadow :answer))
              (in-package :shadow)
              (defun answer () 99)
              (values (answer) (one:answer) (two:answer))" compiled) '(99 7 12))
     'explicit-shadow)
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((tag (gensym)))
                (eq tag (elisp:intern (symbol-name tag))))" compiled) '(nil))
     'explicit-elisp)
    (sxcl-check (eq (car (sxcl-eval-string "(elisp:current-buffer)" compiled))
                    (current-buffer)) 'same-editor)
    (sxcl-check (equal (sxcl-prin1-to-string
                        (car (sxcl-eval-string "'(one:answer one::hidden)")))
                       "(one:answer one::hidden)") 'qualified-printer)
    (sxcl-source-error "one:hidden")
    (sxcl-source-error "unknown:thing")
    (sxcl-source-error "one:::thing")
    (sxcl-source-error "(defpackage :conflict (:use :one :two))")
    (sxcl-check (not (sxcl-find-package :conflict)) 'no-partial-package)))
(let ((*package* sxcl--user))
  (sxcl-check
   (equal (sxcl-eval-string
           "(defpackage :fresh (:use :cl))
            (in-package :fresh)
            (list (cdr (multiple-value-list (intern \"hello\")))
                  (cdr (multiple-value-list (intern \"hello\")))
                  (multiple-value-list (find-symbol \"NIL\"))
                  (package-name (symbol-package :a))
                  (symbol-package '#:other))")
          '(((nil) (:internal) (nil :inherited) "KEYWORD" nil)))
   'intern-status))
(with-temp-buffer
  (sxcl-mode)
  (insert "(in-package :one)\n(defun answer () 55)\n")
  (goto-char (point-min))
  (forward-line 1)
  (sxcl-eval-defun t)
  (sxcl-check (equal (sxcl-eval-string "(values (answer) (two:answer))") '(55 12))
              'buffer-definition))
(sxcl-check (eq *package* sxcl--user) 'local-package)
(with-temp-buffer
  (sxcl-mode)
  (insert "#| (in-package :two) (defun answer () 0) |#\n"
          "(in-package :one)\n(defun answer () 1)\n"
          "(in-package :two)\n'(defun answer () 2)\n"
          "(eval-when (:execute)\n  (locally\n    (CL:DEFUN ANSWER () 3)))\n"
          "(defun unfinished (")
  (let ((original (point))
        (pos (sxcl--definition-position (sxcl--read-symbol 'two:answer) 1)))
    (sxcl-check (and (= original (point)) (eq *package* sxcl--user)) 'lookup-preserves-context)
    (goto-char pos)
    (sxcl-check (looking-at "(CL:DEFUN ANSWER") 'definition-in-package)))
(dolist (compilep '(nil t))
  (sxcl-load-file (expand-file-name "../tests/symacs/fixtures/headings.lisp" sxcl-directory) compilep)
  (sxcl-check (eq *package* sxcl--user) 'file-package-restored)
  (with-temp-buffer
    (insert "* A\nbody\n** B\n* C\n")
    (goto-char 1)
    (sxcl-check (equal (sxcl-eval-string "(headings:next 2)" compilep) '(15 1))
                'heading-multiple-values)
    (command-execute 'headings:previous)
    (sxcl-check (= (point) 10) 'heading-previous)
    (sxcl-check (condition-case nil (progn (headings:next 2) nil)
                  (error (= (point) 10))) 'heading-restore)
    (sxcl-check (not (fboundp 'headings:move)) 'heading-private))
  (with-temp-buffer
    (insert "* A\n** X\n**** Deep\n** X\n* B\n** X\n")
    (goto-char 1)
    (let* ((indexer (sxcl--read-symbol 'headings:index))
           (at (re-search-forward "Deep")) (data (match-data))
           (entries (funcall indexer))
           (reader (symbol-function 'completing-read)))
      (sxcl-check (and (= at (point)) (equal data (match-data))) 'heading-index-restores)
      (sxcl-check (equal (mapcar 'car entries)
                         '("A  [line 1]" "A / X  [line 2]" "A / X / Deep  [line 3]"
                           "A / X  [line 4]" "B  [line 5]" "B / X  [line 6]"))
                  'heading-paths)
      (sxcl-check (= (length (sxcl (headings:index 1))) 2) 'heading-depth)
      (unwind-protect
          (progn
            (fset 'completing-read
                  (lambda (prompt choices &rest args)
                    (sxcl-check (= (length choices) 5) 'heading-prefix)
                    (save-excursion (goto-char 1) (insert "intro\n"))
                    (copy-sequence (car (nth 2 choices)))))
            (let ((current-prefix-arg 2)) (call-interactively 'headings:jump))
            (sxcl-check (and (= (line-number) 5) (looking-at "\\*\\* X")
                             (= (point) (marker-position (cdr (nth 3 entries)))))
                        'heading-live-completion))
        (fset 'completing-read reader)))))
(princ "SXCL package isolation and editor bridge checks passed\n")
