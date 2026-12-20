;;; ert-tests.el --- Language and reader integration -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'ert)
(require 'cl-lib)
(require 'pcase)
(require 'let-alist)

(ert-deftest sxcl-dotted-elisp-names ()
  (dolist (mode '(nil t))
    (let ((lexical-binding mode))
      (should (equal (read "(.a ..b .child.key .5 (x . y))")
                     (list (intern ".a") (intern "..b") (intern ".child.key")
                           0.5 (cons 'x 'y))))
      (should (equal (eval (read "(let-alist '((child (key . 9))) .child.key)"))
                     9)))))

(ert-deftest sxcl-let-alist-nested ()
  (let ((calls 0))
    (should (equal (let-alist (progn (setq calls (1+ calls))
                                     '((name . parent) (child (name . child))))
                     (list .name .child.name
                           (let-alist .child (list ..name .name .missing))))
                   '(parent child (parent child nil))))
    (should (= calls 1))))

(ert-deftest sxcl-wide-integers ()
  (let ((n (ash 1 99)) (other (expt 2 99)))
    (should (eql n other))
    (should (memql n (list other)))
    (should (= (integer-length n) 100))
    (should (= (logcount (- n)) 99))
    (should (= -2 (ash (1- (- n)) -99)))
    (should (= -1 (ash -8 -128)))
    (should (= 0 (ash 8 -128)))
    (should (= n (logand n) (logior n) (logxor n)))
    (should (= (lognot (lognot n)) n))
    (should (pcase n ((or 1 633825300114114700748351602688) t)))
    (should (> (1+ (ash 1 53)) 9007199254740992.0))))

(ert-deftest sxcl-count-matches ()
  (with-temp-buffer
    (insert "aaa\n\nab")
    (goto-char 3)
    (should (= 2 (count-matches "a")))
    (should (= 1 (count-matches "aa" 4 1)))
    (should (= 1 (how-many "^$" 1)))
    (should (= 3 (count-matches "" 1 4)))
    (should (= 3 (point)))))

(ert-deftest sxcl-pcase-alternatives ()
  (let ((calls 0) (x 'outer))
    (should (equal (pcase (progn (setq calls (1+ calls)) ?a)
                     ((or 48 97 'b) 'matched))
                   'matched))
    (should (= calls 1))
    (should (equal (pcase '(1 2)
                     ((or (and (let x 3) (guard nil))
                          (and (guard (eq x 'outer)) (or (let y 4) (let z 5))))
                      (list x y z)))
                   '(nil 4 nil)))
    (should (eq x 'outer))
    (should-not (pcase "foo" ((and (pred stringp) (pred keywordp)) t)))))

(ert-deftest sxcl-ert-graph ()
  (let ((v (read "#1=[#2=(a . #1#) #2# #1#]")))
    (garbage-collect)
    (should (eq v (aref v 2)))
    (should (eq (aref v 0) (aref v 1)))
    (should (eq v (cdr (aref v 0)))))
  (let ((loop (read "#1=(a . #1#)")))
    (should (eq loop (cdr loop)))
    (should-not (proper-list-p loop)))
  (should-error (read "#1=#1#") :type 'invalid-read-syntax)
  (should-error (read "#1#") :type 'invalid-read-syntax))

(defun sxcl-ert--signal (object)
  (signal 'wrong-type-argument (list 'integerp object)))

(ert-deftest sxcl-ert-handler ()
  (let (frames observed)
    (condition-case err
        (handler-bind
            ((wrong-type-argument
              (lambda (reason)
                (setq observed reason)
                (mapbacktrace (lambda (evaluated fn args _flags)
                                (when (eq fn 'sxcl-ert--signal)
                                  (push (cons evaluated args) frames)))
                              'sxcl-ert--signal))))
          (sxcl-ert--signal 'wrong))
      (wrong-type-argument (should (equal observed err))))
    (should (equal frames '((t wrong))))))

(ert-deftest sxcl-ert-sequences ()
  (let ((x (list 1 2 3)))
    (should (equal (cl-map 'vector #'+ x "AB") [66 68]))
    (should (eq (cadr (cl-maplist #'identity x)) (cdr x)))
    (should (eq (cl-mapc #'ignore x) x)))
  (let ((plist (list 'a 2)))
    (should (eq (plist-put plist 'b 3 #'eq) plist))
    (should (equal plist '(a 2 b 3)))
    (should (= (cl-incf (cl-getf plist 'c 10) 2) 12))
    (should (equal plist '(c 12 a 2 b 3))))
  (should (= -255 (cl-parse-integer "  -ff!" :radix 16 :junk-allowed t))))

(ert-deftest sxcl-ert-pattern-assignment ()
  (let ((a 0) (b 0) (count 0))
    (pcase-setq (list b a) (progn (cl-incf count) '(1 2)))
    (should (equal (list a b count) '(2 1 1)))))

(defvar sxcl-ert--buffers nil)

(ert-deftest sxcl-ert-eval-stack ()
  (let ((sxcl-ert--buffers nil) (before eval-buffer-list))
    (with-temp-buffer
      (insert "(setq sxcl-ert--buffers eval-buffer-list)")
      (eval-buffer)
      (should (eq (car sxcl-ert--buffers) (current-buffer)))
      (should (eq (cdr sxcl-ert--buffers) before))
      (insert "\n(error \"unwind\")")
      (should-error (eval-region (point-min) (point-max)))
      (should (eq eval-buffer-list before)))))

(ert-deftest sxcl-ert-shared-buffer ()
  (with-temp-buffer
    (dolist (compiled '(nil t))
      (let ((values (sxcl-eval-string
                     "(values (elisp:current-buffer) (map 'list #'char-code \"ABC\"))"
                     compiled)))
        (should (eq (car values) (current-buffer)))
        (should (equal (cadr values) (seq-map #'identity "ABC")))))))

(ert-deftest sxcl-ert-expected-failure ()
  :expected-result :failed
  (should nil))

(ert-deftest sxcl-ert-skip ()
  (skip-unless nil))
