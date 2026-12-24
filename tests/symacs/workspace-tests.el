;;; workspace-tests.el --- End-to-end checks. SPDX-License-Identifier: GPL-3.0-or-later
(dolist (compiled '(nil t))
  (sxcl-check
   (equal (sxcl-eval-string
           ";; expand raw forms before evaluating arguments
            (defmacro sxcl-pair-up (x &body body)
              `(let ((n ,x)) (values n (progn ,@body))))
            (sxcl-pair-up 7 (+ n 8))" compiled)
          '(7 15)) 'source-macro)
  (sxcl-check
   (equal (sxcl-eval-string
           "(defun sxcl-live (x) (values x 1))
            (defun sxcl-client (x) (sxcl-live x))
            (defun sxcl-live (x) (values x 2))
            (sxcl-client 9)" compiled)
          '(9 2)) 'source-redefinition)
  (sxcl-check
   (equal (sxcl-eval-string
           "(defparameter *sxcl-colour* 3)
            (defun sxcl-read-colour () *sxcl-colour*)
            (let ((*sxcl-colour* 8)) (sxcl-read-colour))" compiled) '(8))
   'source-special)
  (sxcl-check (= (sxcl (sxcl-read-colour)) 3) 'source-special-restore)
  (sxcl-check
   (equal (sxcl-eval-string
           "(macrolet ((increment (x) `(1+ ,x)))
              (flet ((increment (x) (+ x 2))) (increment 4)))" compiled) '(6))
   'shadow-macro)
  (sxcl-check
   (equal (sxcl-eval-string
           "(let ((v nil)) (dotimes (i 4) (push i v)) (values v (or nil 3)))"
           compiled) '((3 2 1 0) 3)) 'source-loops))

(dolist (compilep '(nil t))
  (let ((previous (current-buffer)))
    (let ((result (sxcl-eval-string
                   "(let ((n 40))
                      (with-temp-buffer
                        (insert \"abc\")
                        (save-restriction
                          (narrow-to-region 2 3)
                          (save-excursion
                            (save-match-data
                              (values (+ n (point-min)) (buffer-string) (point-marker)))))))"
                   compilep)))
      (sxcl-check (and (eq previous (current-buffer)) (= (car result) 42)
                       (equal (cadr result) "b") (markerp (nth 2 result))
                       (not (marker-buffer (nth 2 result)))) 'editor-unwind-values))))

(sxcl-check (equal (sxcl-format-values nil) "(no values)") 'no-values)
(sxcl-check (equal (sxcl-format-values '(nil)) "nil") 'one-nil)
(with-temp-buffer
  (sxcl-mode)
  (insert "(defun sxcl-complete () 1)\n(defun sxcl-truncated (")
  (sxcl-check (condition-case err
                  (progn (sxcl-eval-string (buffer-string) nil (current-buffer)) nil)
                (error (and (string-match "line 2" (error-message-string err))
                            (= (sxcl (sxcl-complete)) 1) (not (fboundp (sxcl 'sxcl-truncated)))
                            (not (memq 'sxcl--note-source-edit after-change-functions)))))
              'stop-at-incomplete-form))
(sxcl-check (equal (sxcl-eval-string " ; just comments\n  ") nil) 'no-forms)

(dolist (compiled '(nil t))
  (sxcl-eval-string "(* 6 7) (values 2 3) (values)" compiled nil nil t)
  (sxcl-check
   (equal (sxcl-eval-string
           "(values * ** *** / // /// (equal + '(values))
                    (equal ++ '(values 2 3)) (equal +++ '(* 6 7))
                    (+ ** ***) (/ *** **) (- *** **) (* ** **))" compiled)
          '(nil 2 42 nil (2 3) (42) t t t 44 21 40 4)) 'workspace-history)
  (sxcl-check (equal (sxcl-eval-string "(eq (car -) 'eq)" compiled nil nil t) '(t))
              'workspace-current-form)
  (condition-case nil
      (sxcl-eval-string "(values :live 2) (error \"stop here\")" compiled nil nil t)
    (error nil))
  (sxcl-check (equal (sxcl-eval-string "(values * / ** (equal + '(values :live 2)))")
                     '(:live (:live 2) t t)) 'workspace-abort)
  (with-temp-buffer
    (sxcl-mode)
    (insert "(values (current-buffer) (point-marker))")
    (sxcl--eval-nearby nil compiled)
    (goto-char (point-min))
    (insert ";; edit\n")
    (garbage-collect)
    (sxcl-check (equal (sxcl-eval-string
                        "(values (eq * (current-buffer)) (marker-position (second /)))")
                       (list t (point-max))) 'workspace-live-values)))

;; SXCL can compile closures with a nonempty lexical environment.
;; SBCL's interpreter rejects this case, so exercise it here separately.
(sxcl-check
 (equal (sxcl-eval-string
         "(let* ((n 0) (counter (lambda (&optional (step 1)) (incf n step)))
                 (compiled (compile nil counter)))
            (elisp:garbage-collect)
            (values (compiled-function-p counter) (compiled-function-p compiled)
                    (funcall counter) (funcall compiled 41) (funcall counter)))")
        '(nil t 1 42 43)) 'compile-shared-capture)
(sxcl-check
 (equal (sxcl-eval-string
         "(let* ((n 0) (inc (lambda () (values (incf n 42) n)))
                 (fn (compile nil inc)))
            (multiple-value-call #'values (funcall fn) (values (eql n 42))))")
        '(42 42 t)) 'compile-captured-multiple-values)

(with-temp-buffer
  (sxcl-mode)
  (insert "(defun sxcl-live-compiled (n) \"Add one.\" (interactive \"p\") (1+ n))")
  (sxcl-eval-buffer)
  (let ((origin (sxcl-definition (sxcl 'sxcl-live-compiled))))
    (sxcl-check (and (not (sxcl--compiled-closure-p (symbol-function (sxcl 'sxcl-live-compiled))))
                     (equal (sxcl-eval-string "(compile 'sxcl-live-compiled)")
                            (sxcl '(sxcl-live-compiled nil nil)))
                     (sxcl--compiled-closure-p (symbol-function (sxcl 'sxcl-live-compiled)))
                     (equal origin (sxcl-definition (sxcl 'sxcl-live-compiled)))
                     (eq (marker-buffer (nth 1 origin)) (current-buffer))
                     (commandp (sxcl 'sxcl-live-compiled))
                     (= (funcall (sxcl 'sxcl-live-compiled) 41) 42)
                     (equal (sxcl-eval-string "(documentation 'sxcl-live-compiled 'function)")
                            '("Add one.")))
                'compile-live-command))
  (sxcl-check
   (equal (sxcl-eval-string
           "(defmacro sxcl-plus-one (x) (list '1+ x))
            (compile 'sxcl-plus-one)
            (sxcl-plus-one 41)") '(42)) 'compile-existing-macro)
  (sxcl-check
   (equal (sxcl-eval-string
           "(list (file-namestring (compile-file-pathname \"unit.sxcl\"))
                  (file-namestring (compile-file-pathname \"unit.lisp\"))
                  (file-namestring (compile-file-pathname \"unit.lisp\" :output-file \"custom\")))")
          '(("unit.sxclc" "unit.sxclc" "custom"))) 'compile-file-pathname))

(save-window-excursion
  (let ((before (key-binding "\C-x\C-e")))
    (sxcl-scratch)
    (sxcl-check (zerop (buffer-size)) 'empty-scratch)
    (insert "unfinished")
    (sxcl-scratch)
    (sxcl-check (equal (buffer-string) "unfinished") 'scratch-preserved)
    (sxcl-example)
    (sxcl-check (eq major-mode 'sxcl-mode) 'workspace-mode)
    (sxcl-check (eq (key-binding "\C-j") 'sxcl-eval-print-last-sexp) 'workspace-keys)
    (command-execute (key-binding "\C-j"))
    (sxcl-check (string-match ";; => 42  3/2  #<buffer" (buffer-string)) 'workspace-print)
    (command-execute (key-binding "\C-c\C-k"))
    (sxcl-check (commandp (sxcl 'count-up)) 'workspace-command)
    (command-execute (sxcl 'count-up))
    (let ((current-prefix-arg 4)) (call-interactively (sxcl 'count-up)))
    (sxcl-check (= (symbol-value (sxcl '*count*)) 5) 'workspace-prefix)
    (goto-char (point-min))
    (search-forward "(defun count-up")
    (sxcl-eval-defun t)
    (command-execute (sxcl 'count-up))
    (sxcl-check (= (symbol-value (sxcl '*count*)) 6) 'recompiled-command)
    (with-temp-buffer
      (emacs-lisp-mode)
      (sxcl-check (eq (key-binding "\C-x\C-e") before) 'elisp-keys))))

;; Show a package-local expansion without executing the generated edit.
(let ((*package* sxcl--user))
  (sxcl-eval-string
   "(defpackage :preview (:use :cl :editor)) (in-package :preview)
    (defmacro stage (x) (list 'finish x))
    (defmacro finish (x) (list 'insert x))"))
(with-temp-buffer
  (sxcl-mode)
  (insert "(in-package :preview)\n(stage \"untouched\")")
  (let ((command (key-binding "\C-c\C-m")) (before (buffer-string)) (pos (point)))
    (sxcl-check (eq command 'sxcl-macroexpand-last-sexp) 'expansion-key)
    (sxcl-check (equal (command-execute command) '(insert "untouched")) 'full-expansion)
    (let ((current-prefix-arg '(4)))
      (sxcl-check (eq (car (call-interactively command)) (sxcl--read-symbol 'preview::finish))
                  'one-expansion))
    (sxcl-check (and (= pos (point)) (equal before (buffer-string))) 'no-expansion-edit)))

;; A command written entirely in SXCL stores live markers inside a closure.
;; Check truncation, point restoration, buffer death, edits, and handoff
;; between interpreted and compiled commands.
(dolist (compiled '(nil t))
  (when compiled
    (let ((*package* sxcl--runtime))
      (sxcl-load-file (expand-file-name "../tests/symacs/fixtures/editor.lisp" sxcl-directory) t)))
  (save-window-excursion
    (let ((target (generate-new-buffer " *sxcl-lines*"))
          (other (current-buffer))
          (sxcl-next-match-function nil))
      (unwind-protect
          (progn
            (switch-to-buffer target)
            (insert "red red\nblue\nred\nred")
            (goto-char 5)
            (switch-to-buffer other)
            (let ((result (sxcl (multiple-value-list
                                 (elisp:sxcl-line-matches "red" :limit 2 :buffer elisp:target)))))
              (sxcl-check (and (cadr result)
                               (equal (mapcar 'marker-position (car result)) '(1 14)))
                          'line-limit))
            (sxcl-check (eq (current-buffer) other) 'buffer-restored)
            (switch-to-buffer target)
            (sxcl-check (= (point) 5) 'point-restored)
            (sxcl-find-lines "red")
            (sxcl-check (= (point) 1) 'first-match)
            (insert "new\n")
            (switch-to-buffer other)
            (garbage-collect)
            (command-execute 'sxcl-next-line-match)
            (sxcl-check (and (eq (current-buffer) target) (= (point) 18)) 'next-match))
        (kill-buffer target))
      (sxcl-check (condition-case err (sxcl-next-line-match)
                    (error (equal (cadr err) "Search buffer is gone")))
                  'dead-search-buffer))))
;; Source records follow the closure rather than its name. A marker moves
;; with unsaved edits. Calling fset must not leave stale help information.
(save-window-excursion
  (let ((sxcl-definition-history nil))
    (switch-to-buffer "*SXCL Example*")
    (let ((original (current-buffer)) (start (point)))
      (sxcl-find-definition 'sxcl-find-lines)
      (sxcl-check (and (eq major-mode 'sxcl-mode)
                       (looking-at "(defun sxcl-find-lines ")) 'source-file)
      (sxcl-pop-definition)
      (sxcl-check (and (eq (current-buffer) original) (= start (point))) 'source-return)
      (goto-char (point-min))
      (insert ";; This edit should move the definition.\n")
      (garbage-collect)
      (sxcl-check (null (sxcl-eval-string "(ed 'count-up)")) 'ed-no-values)
      (sxcl-check (looking-at "(defun count-up ") 'source-marker)
      (let ((old (symbol-function (sxcl 'count-up))))
        (sxcl-eval-string "(defun count-up (a b) (+ a b))")
        ;; STEP is inherited from COMMON-LISP even when used as a parameter.
        (sxcl-check (equal (car (sxcl-definition old))
                           (sxcl--resolve-form '(&optional (step 1))))
                    'old-info)
        (sxcl-check (equal (function-arglist (sxcl 'count-up)) "(count-up a b)") 'new-info)
        (fset (sxcl 'count-up) (lambda (x) x))
        (sxcl-check (null (sxcl-definition (sxcl 'count-up))) 'elisp-replaced)
        (fset (sxcl 'count-up) old)))))
(with-temp-buffer
  (let ((standard-output (current-buffer)))
    (describe-function-1 'sxcl-find-lines))
  (sxcl-check (search-backward "editor.lisp" nil t) 'help-source)
  (sxcl-check (equal (function-arglist 'sxcl-find-lines)
                     "(sxcl-find-lines text &optional (limit 100))") 'help-args))
(princ "SXCL source, scratch and live command checks passed\n")
