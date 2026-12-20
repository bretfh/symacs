;;; alexandria-tests.el --- Compile a real command against an external CL library
;; SPDX-License-Identifier: GPL-3.0-or-later

(load (expand-file-name "alexandria-system.el" (file-name-directory load-file-name)) nil t t)

(let* ((mode (getenv "SXCL_ALEXANDRIA_MODE"))
       (out (getenv "SXCL_ALEXANDRIA_OUTPUT")))
  (if (equal mode "load")
      (unless (= 23 (length (sxcl-load-system out))) (error "Incomplete compiled system"))
    (let* ((files (sxcl-test-alexandria-units (getenv "ALEXANDRIA_SOURCE")))
           (units (append files
                          (list (list* "trail-demo"
                                       (expand-file-name "trail-demo.lisp" (file-name-directory load-file-name))
                                       (mapcar 'car files)))))
           (*read-eval* t)
           (built (sxcl-build-system units out :mode (if (equal mode "source") :source :build)
                                     :force (equal mode "build"))))
      (unless (= (length built) (if (equal mode "build") 23 0))
        (error "Unexpected rebuild in %s: %S" mode built))
      (princ (format "Alexandria %s loaded %d units, rebuilt %d.\n"
                     mode (length units) (length built)))))
  (dolist (example
           '(("(alexandria:iota 4 :start 1 :step 2)" ((1 3 5 7)))
             ("(alexandria:factorial 10)" (3628800))
             ("(alexandria:positive-fixnum-p 12)" (t))
             ("(typep 12 'alexandria:positive-fixnum)" (t))
             ("(typep 3.0 'alexandria:positive-double-float)" (t))
             ("(alexandria:positive-double-float-p 2d0)" (t))
             ("(alexandria:mean '(1 2 3))" (2))
             ("(alexandria:flatten '(1 (2 3) 4))" ((1 2 3 4)))
             ("(alexandria:hash-table-alist (alexandria:alist-hash-table '((:x . 42))))" (((:x . 42))))
             ("(funcall (alexandria:compose #'1+ #'1+) 40)" (42))
             ;; Check identity in CL. Elisp :hello represents CL :HELLO.
             ("(let ((key (alexandria:make-keyword \"hello\")))
                 (values (eq key :|hello|) (eq key :hello) (symbol-name key)))"
              (t nil "hello"))
             ("(alexandria-2:line-up-first 6 (+ 1) (* 6))" (42))
             ("(alexandria-2:row-major-index '(3 5) 2 1)" (11))
             ("(alexandria-2:rmajor-to-indices '(3 5) 11)" ((2 1)))
             ("(alexandria-2:subseq* \"abcdef\" 2 10)" ("cdef"))
             ("(alexandria-2:delete-from-plist* (list :x 1 :y 2) :x)" ((:y 2) ((:x . 1))))
             ("(alexandria-2:if-let (x 1) x)" (1))
             ("(alexandria:emptyp \"\")" (t))
             ("(alexandria:featurep :sxcl)" (t))
             ("(alexandria:ensure-symbol :cons :cl)" (cons :external))))
    (let ((result (sxcl-eval-string (car example) (equal mode "load"))))
      (unless (equal (cadr example) result) (error "Alexandria %S returned %S" example result))))
  (unless (equal (sxcl-eval-string
                  "(let ((doc (documentation 'alexandria:destructuring-ecase 'function)))
                     (and (stringp doc) (equal doc (documentation 'alexandria:destructuring-case 'function))))")
                 '(t))
    (error "Missing generated macro documentation"))
  (dolist (name '("trail-demo:remember" "trail-demo:visit"))
    (unless (member name (all-completions name obarray 'commandp))
      (error "M-x cannot find %s" name)))
  (unless (eq (trail-demo:visit) :empty) (error "Unexpected previous state"))
  (switch-to-buffer "Alexandria trail")
  (insert "here")
  (let ((source (current-buffer)))
    (dotimes (i 5) (trail-demo:remember "end"))
    (goto-char (point-min))
    (insert "still ")
    (switch-to-buffer "Other buffer")
    ;; A partial edit must leave the last successful definition callable.
    ;; Reload the original command without resetting the DEFVAR state.
    (unless (condition-case nil
                (progn
                  (sxcl-eval-string
                   "(in-package :trail-demo)
                    (defun visit () (interactive) :changed)
                    (error \"incomplete edit\")
                    (defun visit () (interactive) :too-late)")
                  nil)
              (error (eq (trail-demo:visit) :changed)))
      (error "Failed edit lost the last command definition"))
    (sxcl-load-file
     (if (equal mode "source")
         (expand-file-name "trail-demo.lisp" (file-name-directory load-file-name))
       (expand-file-name "trail-demo.sxclc" out)))
    (garbage-collect)
    (call-interactively 'trail-demo:visit)
    (unless (and (eq source (current-buffer)) (= (point) (point-max))
                 (equal (buffer-string) "still here"))
      (error "Lost the live location across copy, edit or collection"))
    (dotimes (i 4)
      (unless (equal (trail-demo:visit) "end") (error "Lost trail entry")))
    (when (trail-demo:visit) (error "Expected empty trail")))
  (princ (format "Alexandria %s passed command lookup, live redefinition, vector growth, marker edits and GC.\n" mode)))
