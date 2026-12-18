;;; reader-tests.el --- Shared reader and pattern bindings
;; SPDX-License-Identifier: GPL-3.0-or-later

(dolist (compiled '(nil t))
  (sxcl-check
   (equal (sxcl-eval-string
           "#| ( #| ) |# \" |# (values (length #()) (aref #(#X2a #b10 #O7) 0)
              (char= #\\SpAcE #\\ ) (char= #\\Newline #\\Linefeed)
              (char= #\\a #\\A) (length #(#\\) #\\( #\\; #\\\" #\\\\ #\\# #|#| |#|#))
              \"#|inside|#\") #| last |#" compiled)
          '(0 42 t t nil 6 "#|inside|#")) 'dispatch)
  (sxcl-check
   (equal (sxcl-eval-string
           "(values (multiple-value-list (read-from-string \"!nil  z\" t nil :start 1))
                    (multiple-value-list (read-from-string \" (a)  \" t nil :preserve-whitespace t))
                    (multiple-value-list (read-from-string \" #|x|#z\" nil :end :end 6))
                    (eq (aref (read-from-string \"#(cl:car)\") 0) 'car))" compiled)
          '((nil 5) ((a) 4) (:end 6) t)) 'read-index)
  (sxcl-check
   (equal (sxcl-eval-string
           "(let ((count 0) (data '((2 . 3) nil :point (5 7) :point (0 0))))
              (destructuring-bind (&whole all (&whole pair a . b) &optional (x 1 xp)
                                   &rest tail &key ((:point (p q)) nil supplied)
                                   &aux (sum (+ a b p q)))
                  (progn (incf count) data)
                (values count (eq all data) (eq pair (car data)) (eq tail (cddr data))
                        x xp supplied sum)))" compiled)
          '(1 t t t nil t t 17)) 'nested-bindings)
  (sxcl-check
   (equal (sxcl-eval-string
           "(destructuring-bind ((a) &optional ((b &optional (c a)) (list a) supplied))
                '((21))
              (let ((add (lambda () (+ b c))))
                (setq c (1+ c)) (values (funcall add) supplied)))" compiled)
          '(43 nil)) 'destructured-defaults)
  (sxcl-check
   (equal (sxcl-eval-string
           "(macrolet ((pair (&whole call (&whole w x . y) &body body)
                         (list 'quote (list (eq w (cadr call)) x y body))))
              (pair (a . b) c d))" compiled)
          '((t a b (c d)))) 'destructured-macro)
  (sxcl-check
   (equal (sxcl-eval-string
           "(define-setf-expander sxcl-paired ((place) &environment env)
              (get-setf-expansion place env))
            (let ((x (list 1))) (incf (sxcl-paired ((car x))) 41) x)" compiled)
          '((42))) 'destructured-place)
  (dolist (source '("(destructuring-bind ((x y)) '((1)) x)"
                    "(destructuring-bind (x) '(1 2) x)"
                    "(destructuring-bind (()) '((1)) t)"
                    "(destructuring-bind (x (x)) '(1 (2)) x)"
                    "(destructuring-bind (x &environment e) '(1) x)"
                    "(defmacro invalid ((a) &environment a) a)"
                    "(defun invalid ((a b)) a)"
                    "(macrolet ((m ((x y)) x)) (m (1 2 3)))"
                    "(read-from-string \"(\" nil :end)"
                    "(read-from-string \"abc\" t nil :start 3 :end 1)"))
    (sxcl-check (condition-case nil (progn (sxcl-eval-string source compiled) nil)
                  (error t)) (list 'rejected source compiled))))

(dolist (source '("#| open" "#| #| open |#" "#\\" "#\\Unknown" "#(1" "#(1 . 2)"))
  (sxcl-check (condition-case nil
                  (progn (sxcl-eval-string (concat "(defvar *reader-leak* t) " source)) nil)
                (error (and (not (boundp '*reader-leak*)) (not sxcl--read-buffer))))
              (list 'incomplete-reader-input source)))
(dolist (source '("#(a)" "#\\Space" "#|comment|# 1" "#X2a"))
  (sxcl-check (condition-case nil (progn (read source) nil) (error t))
              (list 'elisp-reader-isolation source)))
(sxcl-check (equal (read "[?a #x2a]") [?a 42]) 'elisp-vector)
(sxcl-check (equal (sxcl--read-forms "#|abc|#  nil" t) '((10))) 'source-offset)
(with-temp-buffer
  (sxcl-mode)
  (insert "#|\n(in-package :missing)\n|#\n#(1 #\\) 3) #| ignored |#")
  (sxcl-check (equal (sxcl--eval-nearby nil t) (list [1 ?\) 3])) 'eval-vector)
  (insert "\n(defun sxcl-read-char () #\\))")
  (sxcl--eval-nearby t t)
  (sxcl-check (eq (sxcl-read-char) ?\)) 'eval-char))
(message "SXCL source reader and destructuring checks passed")
