;;; fundoc-tests.el --- Calling conventions in documentation  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-test-fundoc ()
  (let* ((calls 0)
         (factory (lambda (label)
                    (lambda (label)
                      (:documentation (progn (setq calls (1+ calls))
                                             (concat "Read " label ".")))
                      label)))
         (one (funcall factory "one"))
         (two (funcall factory "two")))
    (garbage-collect)
    (prin1 (list (documentation one t) (documentation two t)
                 (funcall one 42) (funcall two 5) calls))
    (terpri))
  (let ((print-escape-newlines t))
    (dolist (args '(nil t (item _ignored &optional (limit 3) &rest more)
                    (_ _name &key (base nil supplied)) ((arg integer) &context env)
                    "(source)" "(source A &optional B)" "missing end"))
      (prin1 (condition-case problem
                 (help-add-fundoc-usage nil args)
               (error (car problem))))
      (terpri))
    (dolist (doc '(nil "" "Explain." "Explain.\n" "Explain.\n\n"
                   "\n\n(fn)" "Done.\n\n(fn A &rest MORE)"
                   "Embedded.\n\n(fn X)\nTail" "Spurious.\n(fn X)"
                   "Long.\n\n(fn X\n Y)" "Trailing.\n\n(fn X)\n"))
      (let* ((added (help-add-fundoc-usage doc '(arg)))
             (split (help-split-fundoc added 'alias)))
        (prin1 (list added (eq added (help-add-fundoc-usage added '(other)))
                     split (help-split-fundoc doc nil)
                     (help-split-fundoc doc 'alias t)
                     (help-split-fundoc doc '(lambda ()) 'usage)
                     (help-split-fundoc doc 'alias 'doc)))
        (terpri)))
    ;; Preserve a generic function's argument list while extending its docs.
    (let* ((summary (help-add-fundoc-usage "Main." '(obj &optional (limit 10))))
           (parts (help-split-fundoc summary 'example))
           (combined (concat (cdr parts) "\nMethods.")))
      (prin1 (help-add-fundoc-usage combined (car parts)))
      (terpri))))
