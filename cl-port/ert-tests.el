;;; ert-tests.el --- Language and reader integration -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'ert)
(require 'cl-lib)
(require 'pcase)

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
