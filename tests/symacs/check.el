;;; Tests for one SXEmacs runtime. SPDX-License-Identifier: GPL-3.0-or-later
(defun sxcl-check (ok label)
  (unless ok (error "SXCL check failed: %S" label)))

(defun sxcl-check-form (form expected)
  (sxcl-check (equal (eval form) expected) (list 'interpreted form))
  (sxcl-check (equal (funcall (byte-compile (list 'lambda nil form))) expected)
              (list 'compiled form)))

(sxcl-defun sxcl-check-pair (x)
  (if x (values x (1+ x)) (values)))
(sxcl-defun sxcl-check-forward (x)
  (progn (values 8 9) (sxcl-check-pair x)))

(sxcl-check-form '(sxcl (multiple-value-list (sxcl-check-forward 7))) '(7 8))
(sxcl-check-form '(sxcl (multiple-value-list (sxcl-check-forward nil))) nil)
(sxcl-check-form '(sxcl (multiple-value-list (progn (values 1 2) 9))) '(9))
(sxcl-check-form '(sxcl (multiple-value-bind (x) (values 1 2) x)) 1)
(sxcl-check-form '(sxcl (multiple-value-list
                         (multiple-value-bind (x y) (sxcl-check-pair 5)
                           (values y x)))) '(6 5))
(sxcl-check-form '(sxcl (multiple-value-list (list 1 2))) '((1 2)))
(sxcl-check-form '(sxcl (multiple-value-list (values nil))) '(nil))
(sxcl-check-form '(sxcl (multiple-value-list (values))) nil)
(sxcl-check-form '(sxcl (+ 10 (values 1 2))) 11)
(sxcl-check-form '(sxcl (multiple-value-list (values (values 1 2) 3))) '(1 3))
(sxcl-check-form '(sxcl (multiple-value-list (if t (values 1 2) (values 3)))) '(1 2))
(sxcl-check-form '(sxcl (multiple-value-bind (x y z) (values 1 2) (list x y z))) '(1 2 nil))
(sxcl-check-form '(sxcl (multiple-value-bind (a b c d) (values 1 2 3)
                          (list a b c d))) '(1 2 3 nil))
(sxcl-check-form '(sxcl (multiple-value-bind (a b) (values) (list a b))) '(nil nil))
(sxcl-check-form '(sxcl (multiple-value-bind (a b) (list 1 2) (list a b))) '((1 2) nil))
(sxcl-check-form '(sxcl (let ((n 0))
                          (multiple-value-bind () (setq n (1+ n)) n))) 1)
(sxcl-check-form '(sxcl (let ((n 0))
                          (multiple-value-bind (n y) (values (setq n (1+ n)) n)
                            (list n y)))) '(1 1))
(sxcl-check-form '(sxcl (multiple-value-bind (x y z) (values nil nil 8)
                          (elisp:garbage-collect) (list x y z))) '(nil nil 8))
(sxcl-check-form '(sxcl-check-pair 4) 4)
(sxcl-check-form '(values 4 5) '(4 5))

;; After a nonlocal exit, a fresh consumer cannot see the abandoned values.
(sxcl-check (eq (catch 'exit
                  (sxcl--capture (lambda (slot)
                                   (sxcl--values slot 1 2)
                                   (throw 'exit 'ok)))) 'ok) 'throw)
(sxcl-check-form '(sxcl (multiple-value-list 1)) '(1))

(with-temp-buffer
  (insert "abc")
  (let ((before (point-marker)))
    (sxcl-check (eq (sxcl-location) (current-buffer)) 'primary)
    (sxcl (multiple-value-bind (buf pos) (elisp:sxcl-location)
            (elisp:sxcl-check (eq buf (current-buffer)) 'buffer)
            (elisp:sxcl-check (eq (marker-buffer pos) buf) 'marker-buffer)
            (goto-char 1)
            (insert "xyz")
            (elisp:sxcl-check (= (marker-position pos) 7) 'marker-moved)))
    ;; Force collection while only the destination holds the secondary.
    (let ((got (sxcl--capture
                (lambda (slot)
                  (sxcl--values slot nil (point-marker) before)
                  (garbage-collect)
                  (current-buffer)))))
      (sxcl-check (eq (car got) (current-buffer)) 'gc-buffer)
      (sxcl-check (eq (marker-buffer (nth 1 got)) (car got)) 'gc-marker)
      (sxcl-check (eq (nth 2 got) before) 'gc-identity))))

;; Escaping closures share an assigned binding, but separate calls get
;; different bindings. Both the compiled and interpreted producers return.
(sxcl-check-form
 '(let* ((factory (sxcl (lambda (x)
                          (list (lambda () (setq x (1+ x))) (lambda () x)))))
         (a (funcall factory 3))
         (b (funcall factory 20)))
    (garbage-collect)
    (list (type-of factory) (functionp factory)
          (function-min-args factory) (function-max-args factory)
          (funcall (car a)) (funcall (car a)) (funcall (cadr a))
          (funcall (cadr b))
          (condition-case nil (funcall factory)
            (wrong-number-of-arguments 'wrong))))
 '(sxcl-closure t 1 1 4 5 5 20 wrong))
(sxcl-check-form
 '(sxcl (let* ((x 7) (f (lambda () (lambda () (setq x (+ 2 x)))))
               (g (funcall f)))
          (list (funcall g) (funcall g) x))) '(9 11 11))
(sxcl-check-form
 '(sxcl (let ((x 3))
          (list (let ((x 4) (y x)) (list x y))
                (let* ((x 4) (y x)) y)
                (let ((x 5)) (setq x (1+ x))) x))) '((4 3) 4 6 3))
(sxcl-check-form
 '(sxcl (let ((f (lambda (x y) (values y x))))
          (list (multiple-value-list (funcall f 2 3))
                (multiple-value-list (apply f '(4 5)))
                (apply f 6 '(7))))) '((3 2) (5 4) 7))
(sxcl-check-form
 '(sxcl (let ((list 10)) (mapcar (function (lambda (x) (list (+ list x)))) '(1 2))))
 '((11) (12)))
(sxcl-check-form
 '(let ((f (sxcl (multiple-value-bind (x y) (values 2 3)
                   (lambda () (values y x))))))
    (garbage-collect)
    (sxcl (multiple-value-list (funcall elisp:f)))) '(3 2))
(sxcl-check-form
 '(sxcl (let ((x 3))
          (let ((f (lambda () x))) (let ((x 12)) (list x (funcall f)))))) '(12 3))
(sxcl-check-form
 '(sxcl (let* ((x 3) (f (lambda () x)) (x 12)) (list (funcall f) x))) '(3 12))

(sxcl-check-form
 '(sxcl (let* ((x 1) (get-x (lambda () x)))
          (setq x 33)
          (funcall get-x))) 33)
(sxcl-check-form
 '(sxcl (let ((x 4)) (setq x (if (= x 4) nil 1)) x)) nil)
(sxcl-check-form
 '(sxcl (let ((x '(1 . 2)))
          (funcall (funcall (lambda () (lambda () x)))))) '(1 . 2))
(defvar sxcl-test-dynamic 42)
(defun sxcl-read-dynamic () sxcl-test-dynamic)
(sxcl-check-form
 '(sxcl (let ((elisp:sxcl-test-dynamic 7))
          (list elisp:sxcl-test-dynamic (elisp:sxcl-read-dynamic)))) '(7 42))
(sxcl-check-form
 '(sxcl (let ((elisp:sxcl-test-dynamic 7))
          (declare (special elisp:sxcl-test-dynamic))
          (list elisp:sxcl-test-dynamic (elisp:sxcl-read-dynamic)))) '(7 7))
(sxcl-check-form
 '(list (catch 'sxcl-out
          (sxcl (let ((elisp:sxcl-test-dynamic 9))
                  (declare (special elisp:sxcl-test-dynamic))
                  (throw 'elisp:sxcl-out (elisp:sxcl-read-dynamic)))))
        (sxcl-read-dynamic)) '(9 42))
(sxcl-check-form
 '(let ((f (sxcl (let ((elisp:sxcl-test-dynamic 2))
                   (declare (special elisp:sxcl-test-dynamic))
                   (lambda () elisp:sxcl-test-dynamic)))))
    (let ((sxcl-test-dynamic 5)) (funcall f))) 5)

;; The command dispatcher must retain the closure when reading the
;; interactive spec and docstring from its underlying code.
(sxcl-check-form
 '(let ((f (sxcl (let ((n 10))
                   (lambda (delta)
                     "Increment a private counter."
                     (interactive "p")
                     (setq n (+ n delta)))))))
    (list (if (commandp f) 'yes 'no) (documentation f)
          (let ((current-prefix-arg 3)) (call-interactively f))
          (command-execute f)))
 '(yes "Increment a private counter." 13 14))
(sxcl-check (not (commandp 'sxcl-location)) 'noninteractive)
(sxcl-check (commandp 'sxcl-describe-location) 'interactive)
(sxcl-check (equal (documentation 'sxcl-remember-location)
                   "Remember point across edits and buffer switches.") 'command-doc)

;; Exercise the commands across a switch, an edit, GC and buffer death.
(save-window-excursion
  (let ((sxcl-saved-location nil) (start (current-buffer))
        (target (generate-new-buffer " *sxcl-test*")))
    (unwind-protect
        (progn
          (switch-to-buffer target)
          (insert "abc")
          (command-execute 'sxcl-remember-location)
          (goto-char 1)
          (insert "xyz")
          (switch-to-buffer start)
          (garbage-collect)
          (sxcl-check (eq target (funcall sxcl-saved-location)) 'elisp-callback)
          (call-interactively 'sxcl-return-to-location)
          (sxcl-check (eq target (current-buffer)) 'jump-buffer)
          (sxcl-check (= (point) 7) 'jump-point))
      (kill-buffer target))
    (sxcl-check (condition-case err (sxcl-return-to-location)
                  (error (equal (cadr err) "Remembered buffer is gone")))
                'dead-buffer)))

(defalias 'sxcl-check-alias 'sxcl-check-pair)
(sxcl-check-form '(sxcl (multiple-value-list (elisp:sxcl-check-alias 8))) '(8 9))
;; Replace an opted-in function with an ordinary Elisp function.
(fset 'sxcl-check-pair (lambda (x) (list x)))
(sxcl-check-form '(sxcl (multiple-value-list (elisp:sxcl-check-pair 5))) '((5)))
(defvar sxcl-check-key-log nil)
(defun sxcl-check-prefix-command ()
  (interactive)
  (setq sxcl-check-key-log
        (list current-prefix-arg (this-single-command-keys)
              (length (this-command-keys))))
  (let ((record (length (recent-keys))))
    (clear-this-command-keys t)
    (sxcl-check (and (> record 0) (= record (length (recent-keys)))
                     (equal (this-single-command-keys) []))
                'clear-command-keep-recent)))

(save-window-excursion
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (use-local-map (make-sparse-keymap))
    (local-set-key "z" 'sxcl-check-prefix-command)
    (let ((sxcl-check-key-log nil))
      (execute-kbd-macro "\C-uz")
      (sxcl-check (equal sxcl-check-key-log '((4) [?z] 2)) 'single-command-keys)
      (clear-this-command-keys)
      (sxcl-check (equal (recent-keys) []) 'clear-command-and-recent))))

(princ "SXCL checks passed\n")
