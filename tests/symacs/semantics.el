;;; semantics.el --- Run after check.el. SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-check-error (form condition)
  (sxcl-check-form
   (list 'condition-case nil (list 'progn form nil) (list condition t))
   t))

(defun sxcl-check-rejected (form)
  (sxcl-check (condition-case nil (progn (macroexpand form) nil)
                (error t))
              (list 'should-have-rejected form)))

;; Optional arguments consume even nil. Defaults can close over earlier
;; bindings, and the presence flags are visible to later defaults.
(sxcl-defun sxcl-range (a &optional (b (+ a 1) bp) (c (if bp 9 b) cp))
  (list a b bp c cp))
(sxcl-check-form '(list (function-min-args 'sxcl-range)
                        (function-max-args 'sxcl-range)
                        (sxcl-range 2) (sxcl-range 1 nil)
                        (funcall 'sxcl-range 3 4 5))
                 '(1 3 (2 3 nil 3 nil) (1 nil t 9 nil) (3 4 t 5 t)))
(sxcl-check-error '(apply 'sxcl-range '()) 'wrong-number-of-arguments)
(sxcl-check-error '(apply 'sxcl-range '(1 2 3 4)) 'wrong-number-of-arguments)
(sxcl-check-form
 '(sxcl (funcall (funcall (lambda (a &optional (b (lambda () a)))
                            (setq a (1+ a)) b) 8))) 9)
(sxcl-check-form
 '(sxcl (let ((n 0))
          (list ((lambda (&optional (x (setq n (1+ n)))) x) nil)
                ((lambda (&optional (x (setq n (1+ n)))) x))
                n))) '(nil 1 1))
(sxcl-defun sxcl-options (a &rest args &key (b (1+ a) bp)
                            ((:external c) (if bp 42 b) cp) &aux (d (list b c)))
  (values (list a bp cp d) args))
(sxcl-check-form
 '(sxcl (list (elisp:function-min-args 'sxcl-options) (elisp:function-max-args 'sxcl-options)
              (multiple-value-list (sxcl-options 1))
              (multiple-value-list (apply 'sxcl-options 2 '(:external 4 :b nil :b 7)))
              (sxcl-options 3 :ignored t :allow-other-keys t)))
 '(1 nil ((1 nil nil (2 2)) nil)
         ((2 t t (nil 4)) (:external 4 :b nil :b 7)) (3 nil nil (4 4))))
(sxcl-check-form
 '(sxcl ((lambda (&rest r &key x &allow-other-keys) (list x r))
         :z 5 :x 3)) '(3 (:z 5 :x 3)))
(sxcl-check-form
 '(sxcl ((lambda (x &aux (y (1+ x)) (z (1+ y))) (list x y z)) 7)) '(7 8 9))
(sxcl-check-error '(sxcl-options 1 :a 3) 'error)
(sxcl-check-error '(sxcl-options 1 :b) 'error)
(sxcl-check-error '(sxcl-options 1 :extra t :allow-other-keys nil :allow-other-keys t) 'error)
(sxcl-check-error '(sxcl-options 1 2 3) 'error)
(dolist (bad '((x x) (x &rest) (&optional x &optional b) (x &key x)
               (&key (x 1) &rest xs) (&allow-other-keys) (&aux (x y z))
               (&rest x y) (&key ((:a b)) ((:a c))) (&optional (x nil nil))))
  (sxcl-check-rejected (list 'sxcl (list 'lambda bad nil))))

;; Lexical functions have a namespace distinct from variables. FLET
;; definitions see the outer function while LABELS sees all siblings.
(sxcl-check-form
 '(sxcl (let ((f 9))
          (flet ((f (x) (1+ x)))
            (flet ((f (x) (+ 10 (f x))))
              (list f (f 1) (funcall (function f) 3)))))) '(9 12 14))
(sxcl-check-form
 '(let ((fn (sxcl
             (let ((offset 20))
               (labels ((even-step (n) (if (= n 0) (values offset t) (odd-step (1- n))))
                        (odd-step (n) (if (= n 0) (values offset nil) (even-step (1- n)))))
                 (function even-step))))))
    (garbage-collect)
    (sxcl (list (multiple-value-list (funcall elisp:fn 4))
                (multiple-value-list (funcall elisp:fn 5))))) '((20 t) (20 nil)))
(sxcl-check-form
 '(sxcl (labels ((f (x &optional (acc 1))
                  (if (= x 0) (return-from f acc))
                  (f (1- x) (* x acc))))
          (f 6))) 720)
(sxcl-check-form
 '(sxcl (multiple-value-list
         (block outer
           (let ((exit (lambda () (return-from outer (values 1 2)))))
             (block outer (funcall exit))
             7)))) '(1 2))
(sxcl-check-form '(sxcl (block nil (return 3) 5)) 3)
(sxcl-check-rejected '(sxcl (return-from nowhere 42)))
(sxcl-check-error '(sxcl (funcall (block dead (lambda () (return-from dead 3))))) 'no-catch)
(sxcl-check-rejected '(sxcl (labels ((f () 1) (f () 2)) (f))))

;; Only :execute matters outside the file compiler. A discarded form must
;; not even expand its body, and a selected one can return several values.
(sxcl-check-form
 '(sxcl
   (macrolet ((fail () (error "Expanded a discarded form")))
     (list (multiple-value-list (eval-when (:load-toplevel :compile-toplevel) (fail)))
           (multiple-value-list (eval-when (:execute) (values 10 20)))
           (multiple-value-list (eval-when (:execute) (values)))
           (eval-when ()))))
 '((nil) (10 20) nil nil))

(dolist (bad '((eval-when) (eval-when :execute 1) (eval-when (:typo) 1)
               (defmacro m (x &whole all) x)
               (defmacro m (&environment) nil)
               (defmacro m (&environment e &environment f) nil)
               (defmacro m (&whole x &environment x) nil)
               (defmacro m (x &environment x) nil)))
  (sxcl-check-rejected (list 'sxcl bad)))

(dolist (compilep '(nil t))
  (let ((table *readtable*))
    (sxcl-load-file (expand-file-name "../tests/symacs/phase-tests.lisp" sxcl-directory) compilep)
    (sxcl-check (eq *readtable* table) 'source-readtable-restored))
  (sxcl-check (equal (sxcl-eval-string
                      "(values (phases:events) (phases:answer) (phases:reader-answer))" compilep)
                     '((4 5 6 7 14 15 16 17 44 45 46 47 50) 42 42)) 'source-trace)
  (sxcl-check
   (equal (sxcl-eval-string
           "(progn
              (defmacro sxcl-diagnose (&whole call form &environment env)
                (list 'quote
                      (list call (multiple-value-list (macroexpand-1 form env))
                                 (multiple-value-list (macroexpand form env)))))
              (macrolet ((stage (n) (list 'finish n)) (finish (n) (list '+ n 1)))
                (list (sxcl-diagnose (stage 41))
                      (flet ((stage (x) x)) (sxcl-diagnose (stage 41))))))" compilep)
          (sxcl--resolve-form '((((sxcl-diagnose (stage 41)) ((finish 41) t) ((+ 41 1) t))
             ((sxcl-diagnose (stage 41)) ((stage 41) nil) ((stage 41) nil))))))
   'macro-environment)
  (sxcl-check
   (equal (sxcl-eval-string
           "(defmacro sxcl-form (&whole w &body forms)
              (unless (eq forms (cdr w)) (error \"Copied macro argument spine\"))
              (list 'quote w))
            (funcall (macro-function 'sxcl-form) '(sxcl-form a b) nil)" compilep)
          (sxcl '((quote (sxcl-form a b))))) 'macro-function)
  (sxcl-check
   (equal (sxcl-eval-string
           "(define-setf-expander sxcl-alias (&whole w target &environment env)
              (unless (eq (car w) 'sxcl-alias) (error \"Wrong place\"))
              (get-setf-expansion target env))
            (let ((v (list 1 2)))
              (macrolet ((cell (x) (list 'car x))) (incf (sxcl-alias (cell v)) 41))
              v)" compilep)
          '((42 2))) 'place-environment))

;; Ordinary and nonlocal results cross dialects using the actual catch
;; stack. A later cleanup can supersede an earlier throw to the same tag.
(defun sxcl-elisp-throw () (throw 'exit 33))
(defun sxcl-elisp-catch (thunk) (catch 'exit (funcall thunk)))
(sxcl-check-form
 '(sxcl (multiple-value-list (catch 'exit (values 2 4)))) '(2 4))
(sxcl-check-form
 '(sxcl (multiple-value-list (catch 'exit (throw 'exit (values))))) nil)
(sxcl-check-form
 '(sxcl (multiple-value-list
         (catch 'exit (unwind-protect (throw 'exit (values 1 2))
                        (elisp:garbage-collect) (values 20 30))))) '(1 2))
(sxcl-check-form
 '(sxcl (multiple-value-list
         (catch 'exit (unwind-protect (throw 'exit (values 1 2))
                        (throw 'exit (values 5 6 7)))))) '(5 6 7))
(sxcl-check-form
 '(sxcl (multiple-value-list
         (catch 'elisp:exit (unwind-protect (values 1 2) (elisp:sxcl-elisp-throw))))) '(33))
(sxcl-check-form
 '(sxcl (multiple-value-list
         (catch 'elisp:exit (elisp:sxcl-elisp-catch (lambda () (throw 'elisp:exit (values 4 5))))))) '(4))
(sxcl-check-form
 '(sxcl (multiple-value-list
         (catch 'tag (catch 'tag (throw 'tag (values 1 2))) (values 3 4)))) '(3 4))
(sxcl-check-form
 '(sxcl (let* ((log nil) (answer
            (multiple-value-list
             (catch 'exit
               (let ((elisp:sxcl-test-dynamic 9))
                 (declare (special elisp:sxcl-test-dynamic))
                 (unwind-protect (throw 'exit (values 1 2))
                   (setq log (cons (elisp:sxcl-read-dynamic) log))))))))
          (list answer log (elisp:sxcl-read-dynamic)))) '((1 2) (9) 42))
(sxcl-check-form
 '(let ((orig (current-buffer)))
    (with-temp-buffer
      (let ((other (current-buffer)))
        (condition-case nil
            (sxcl (unwind-protect (progn (set-buffer elisp:orig) (error "abort"))
                    (set-buffer elisp:other)))
          (error (eq other (current-buffer))))))) t)
(sxcl-check-form
 '(sxcl (handler-case (car 23)
          (type-error (c) (list (type-error-datum c)
                                (typep nil (type-error-expected-type c))))))
 '(23 t))
(sxcl-check-form
 '(sxcl (handler-case (elisp:error "legacy")
          (error (c) (elisp:sxcl--condition-message c)))) "legacy")
(sxcl-check-form
 '(condition-case e (sxcl (error "Wrong ~S" 48))
    (error (list (car e) (error-message-string e))))
 '(error "Wrong 48"))
(sxcl-check-form
 '(sxcl
   (let ((original (make-condition 'type-error :datum 4 :expected-type 'string))
         (inner nil))
     (handler-case
         (handler-bind ((type-error (lambda (c) (setq inner c) (elisp:garbage-collect))))
           (error original))
       (type-error (caught) (list (eq inner caught) (eq original caught))))))
 '(t t))

;; Handlers run before unwind. A transfer removes the restart and runs
;; cleanup before invoking the clause. Retaining the object cannot revive it.
(sxcl-check-form
 '(sxcl
   (let ((log nil))
     (list (multiple-value-list
            (handler-bind
                ((error (lambda (c)
                          (push (typep c 'simple-error) log)
                          (invoke-restart 'recover 9))))
              (restart-case
                  (unwind-protect (error "bad") (push 'cleanup log))
                (recover (n)
                  (push 'recovery log)
                  (values n (find-restart 'recover))))))
           log)))
 (sxcl '((9 nil) (recovery cleanup t))))
(sxcl-check-form
 '(sxcl (handler-case
            (restart-case (error "fail") (retry () 1))
          (error (e) (list (typep e 'error) (find-restart 'retry)))))
 '(t nil))
(sxcl-check-form
 '(sxcl (restart-case
            (let ((r (find-restart 'retry)))
              (elisp:garbage-collect)
              (invoke-restart r 6))
          (retry (n) :report "Retry" (* n 7)))) 42)
(sxcl-check-error
 '(sxcl (let ((expired (restart-case (find-restart 'test) (test () 4))))
          (invoke-restart expired))) 'error)
(sxcl-check-form
 '(sxcl (handler-case (handler-case (error "first")
                        (error () (error "second")))
          (error (e) (simple-condition-format-control e)))) "second")
(princ "SXCL parameter, local function and control checks passed\n")
