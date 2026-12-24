;;; reader-tests.el --- Shared reader and pattern bindings
;; SPDX-License-Identifier: GPL-3.0-or-later

(sxcl-check
 (equal (sxcl-eval-string
         "(list #+sxcl 1 #-sxcl ignore:me
                #+(:and :common-lisp (:not :nope)) 2
                #+nope #S(missing :slot 3) #-sxcl :skip)") '((1 2)))
 'conditional-branches)
(sxcl-check
 (equal (sxcl-eval-string
         "(let ((*read-suppress* t)) (read-from-string \"absent:slot\"))") '(nil 11))
 'suppressed-package)
(sxcl-check
 (equal (sxcl-eval-string
         "(handler-case (read-from-string \"#+(not a b) 1\") (reader-error () :bad))") '(:bad))
 'malformed-feature)

(dolist (compiled '(nil t))
  (sxcl-check
   (equal (sxcl-eval-string
           "(values \"\\n\" #E\"\\n\" #e\"\\t\" \"\\123\" #E\"\\123\")" compiled)
          '("n" "\n" "\t" "123" "S"))
   'language-string-syntax)
  (sxcl-check
   (equal (sxcl-eval-string
           "(let ((*readtable* (copy-readtable nil)))
              (dolist (mode '(:upcase :downcase :invert :preserve) t)
                (setf (readtable-case *readtable*) mode)
                (dolist (sym (list (intern \"a\") (intern \"A\") (intern \"aB\" :keyword)))
                  (let ((text (write-to-string sym :readably t :case :capitalize)))
                    (unless (and (eq sym (read-from-string text))
                                 (let ((*readtable* (copy-readtable nil)))
                                   (eq sym (read-from-string text))))
                      (error \"Symbol changed for ~S under ~S\" text mode))))))" compiled)
          '(t))
   'readable-symbol-case)
  (let ((print-escape-newlines t) (print-string-length 2))
    (sxcl-check
     (equal (sxcl-eval-string
             "(let ((s #E\"hi\\nthere\"))
                (string= (read-from-string (prin1-to-string s)) s))" compiled)
            '(t))
     'reader-printer-bindings))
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
          (sxcl '((nil 5) ((a) 4) (:end 6) t))) 'read-index)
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
          (sxcl '((t a b (c d))))) 'destructured-macro)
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
                  (progn (sxcl-eval-string source) nil)
                (error (and (not sxcl--read-buffer))))
              (list 'incomplete-reader-input source)))
(dolist (source '("#(a)" "#\\Space" "#|comment|# 1" "#X2a"))
  (sxcl-check (condition-case nil (progn (read source) nil) (error t))
              (list 'elisp-reader-isolation source)))
(sxcl-check (equal (sxcl-eval-string "(list (symbol-name '???) (char-code #\\?))")
                   '(("???" 63))) 'cl-question-marks)
(sxcl-check (equal (read "[?a #x2a]") [?a 42]) 'elisp-vector)
(sxcl-check (equal (sxcl--read-forms "#|abc|#  nil" t) '((10))) 'source-offset)
(with-temp-buffer
  (sxcl-mode)
  (insert "#|\n(in-package :missing)\n|#\n#(1 #\\) 3) #| ignored |#")
  (sxcl-check (equal (sxcl--eval-nearby nil t) (list [1 ?\) 3])) 'eval-vector)
  (insert "\n(defun sxcl-read-char () #\\))")
  (sxcl--eval-nearby t t)
  (sxcl-check (eq (sxcl (sxcl-read-char)) ?\)) 'eval-char))
(dolist (compiled '(nil t))
  (with-temp-buffer
    (sxcl-mode)
    (insert "(error \"wrong form\")\n"
            "    (defun indented ()\n"
            "      (list #\\) \"(text)\" 42))\n"
            "    (defun unfinished (")
    (goto-char (point-min))
    (search-forward "text")
    (sxcl--eval-nearby t compiled)
    (sxcl-check (equal (sxcl (indented)) '(?\) "(text)" 42)) 'indented-definition)
    (forward-line 1)
    (sxcl-check (condition-case nil (progn (sxcl--read-nearby t) nil)
                  (end-of-file t)) 'unfinished-definition)))
(dolist (source '("#1=#1#" "#1=#2=#1#" "#2#" "(#1=nil #1=3)" "(#1# #1=a)"
                  "#2A((1) (2 3))" "#1A(1 . 2)" "#2A(1 2)" "#256A()"
                  "#9999999999999999999999="))
  (sxcl-check
   (equal (sxcl-eval-string
           (format "(handler-case (read-from-string %S nil :eof)
                      (reader-error () :syntax))" source)) '(:syntax))
   (list 'invalid-reader-dispatch source)))
(dolist (source '("#1=(progn . #1#)" "#1=(+ 42 #1#)" "#1=(quote . #1#)"
                  "'#1=first #1#" "(#1=1 #1=2)"))
  (sxcl-check (condition-case nil
                  (progn (sxcl-eval-string source) nil)
                (error (and (not sxcl--labels)
                            (not sxcl--references) (not sxcl--read-buffer))))
              (list 'isolated-labels source)))
(sxcl-check (equal (sxcl-eval-string
                    "(with-input-from-string (s \"#1=(1) #1=(2) #1#\")
                       (list (read s) (read s)
                             (handler-case (read s) (reader-error () :invalid))))")
                   '(((1) (2) :invalid))) 'stream-label-scope)
(sxcl-check (equal (sxcl-eval-string
                    "(let ((a (read-from-string \"#1=#0A#1#\")))
                       (elisp:garbage-collect)
                       (values (eq a (aref a)) (write-to-string a :circle t)))")
                   '(t "#1=#0A#1#")) 'scalar-self-reference)
(sxcl-check (equal (sxcl-eval-string
                    "(let ((x (list 2 3)))
                       (values (write-to-string (cons x x) :circle t)
                               (write-to-string x :circle t)
                               (prin1-to-string (cons x x))))")
                   '("(#1=(2 3) . #1#)" "(2 3)" "((2 3) 2 3)")) 'shared-tail)
(sxcl-check (equal (sxcl-eval-string
                    "(let ((a (make-array '(2 0 3))))
                       (handler-case (write-to-string a :readably t)
                         (print-not-readable (c) (eq a (print-not-readable-object c)))))")
                   '(t)) 'ambiguous-empty-shape)

(sxcl-eval-string
 "(defclass sxcl-print-link () ((edge :accessor sxcl-link-edge)))
  (defmethod print-object ((x sxcl-print-link) out)
    (print-unreadable-object (x out) (format out \"link ~S\" (sxcl-link-edge x))) x)")
(sxcl-check (equal (sxcl-eval-string
                    "(let ((x (make-instance 'sxcl-print-link)))
                       (setf (sxcl-link-edge x) x)
                       (write-to-string x :circle t))")
                   '("#1=#<link #1#>")) 'method-printer-cycle)

;; Both readers preserve sharing and cycles. Only SXCL accepts #nA.
(let ((pair (read "(#1=(a b) #1#)"))
      (cycle (read "#1=(1 . #1#)")))
  (sxcl-check (eq (car pair) (cadr pair)) 'host-labels)
  (sxcl-check (eq cycle (cdr cycle)) 'host-cycle))
(sxcl-check (condition-case nil (progn (read "#2A((1))") nil)
              (invalid-read-syntax t)) 'host-dispatch)
(let ((*readtable* (car (sxcl-eval-string "(copy-readtable nil)"))))
  (sxcl-eval-string
   "(set-macro-character #\\@ (lambda (s ch) (list '1+ (read s t nil t))))
    (set-macro-character #\\! (lambda (s ch) (values)))
    (set-dispatch-macro-character #\\# #\\q
      (lambda (s sub n) (elisp:garbage-collect) (list '* n (read s t nil t))))
    (make-dispatch-macro-character #\\%)")
  (dolist (compiled '(nil t))
    (sxcl-check (equal (sxcl-eval-string "! #2q@20" compiled) '(42)) 'macro-source)
    (sxcl-check (equal (sxcl-eval-string
                        "(values (aref (read-from-string \"#2A((#xA #2q3))\") 0 1)
                                 (read-from-string \"#| outer #| inner |# |# #x2a\"))"
                        compiled)
                       ;; Multiplication now has its own CL function cell.
                       (list (list (car (sxcl--exported sxcl--cl "*")) 2 3) 42))
                'custom-dispatch-keeps-native-syntax)
    (sxcl-check (equal (sxcl-eval-string
                        "(handler-case (read-from-string \"%invalid\")
                           (reader-error () :invalid))" compiled) '(:invalid))
                'unknown-dispatch)
    (sxcl-check (equal (sxcl-eval-string
                        "(let ((*readtable* (copy-readtable)))
                           (set-macro-character #\\~ (lambda (s c)
                             (let ((*readtable* (copy-readtable nil))) (read s t nil t))))
                           (read-from-string \"(~@x @4)\"))" compiled)
                       (list (list (sxcl '@x) (list (car (sxcl--exported sxcl--cl "1+")) 4)) 8)) 'dynamic-table))
  (sxcl-check (equal (sxcl--read-forms "!  @1" t) (list (list 4 (car (sxcl--exported sxcl--cl "1+")) 1))) 'reader-macro-offset)
  (sxcl-check (eq (read "@42") (intern "@42")) 'elisp-macro-isolation))
(dolist (compiled '(nil t))
  (let ((*readtable* (car (sxcl-eval-string "(copy-readtable nil)"))))
    (sxcl-check
     (equal (sxcl-eval-string
             "(defparameter *source-stream* nil)
              (defparameter *source-calls* 0)
              (set-macro-character #\\@
                (lambda (s ch)
                  (incf *source-calls*)
                  (when (and *source-stream* (not (eq s *source-stream*)))
                    (error \"Stream changed\"))
                  (setq *source-stream* s)
                  (list '1+ (read s t nil t))))
              @12
              (defparameter *earlier* @40)
              (setq *readtable* (copy-readtable))
              (defparameter *later* @*earlier*)
              (copy-readtable nil *readtable*)
              (values *later* *source-calls* (eq '@x (intern \"@X\")))" compiled)
            '(42 3 t)) 'sequential-reader)
    (sxcl-check
     (condition-case err
         (progn
           (sxcl-eval-string
            "(set-macro-character #\\@
               (lambda (s c) (let ((x (list 'progn))) (setf (cdr x) x) x)))\n@" compiled)
           nil)
       (error (string-match "Circular executable form" (error-message-string err))))
     'macro-created-cycle)
    (sxcl-check
     (condition-case err
         (progn
           (sxcl-eval-string
            "(setq *earlier* 17)\n(set-macro-character #\\@ (lambda (s ch) (error \"broken\")))\n@\n(setq *earlier* 99)"
            compiled) nil)
       (error (and (string-match "line 3:.*broken" (error-message-string err))
                   (equal (sxcl-eval-string "*earlier*") '(17))
                   (not sxcl--read-buffer) (not sxcl--scan-stream))))
     'reader-stops-on-error))
  (with-temp-buffer
    (sxcl-mode)
    (insert "prefix\n")
    (let ((start (point)))
      (insert "(elisp:goto-char 1)\n(elisp:insert \"more text\")\n"
              "(defun sxcl-moving-source () 42)\n(sxcl-moving-source)")
      (sxcl-check
       (and (equal (sxcl-eval-string (buffer-substring start (point-max)) compiled
                                     (current-buffer) start) '(42))
            (not (memq 'sxcl--note-source-edit after-change-functions))
            (progn (goto-char (cadr (sxcl-definition (sxcl 'sxcl-moving-source))))
                   (looking-at "(defun sxcl-moving-source")))
       'live-source-edits))))
(message "SXCL source reader and destructuring checks passed")
