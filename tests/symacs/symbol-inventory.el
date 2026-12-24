;;; symbol-inventory.el --- Snapshot the live Elisp namespace -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; The driver snapshots the obarray before reading this file in both editors.
;; Avoid interning lookup keys or forcing autoloads during inspection.
(defvar sxcl--inventory)
(let ((print-escape-newlines t) (print-length nil) (print-level nil)
      (case-fold-search nil))
  (princ (format "VERSION\t%s\n" emacs-version))
  (mapc
   (lambda (sym)
     (let* ((name (symbol-name sym))
            (fn (and (fboundp sym)
                     (condition-case nil (indirect-function sym) (error nil))))
            (kind (cond ((null fn) "-")
                        ((eq (car-safe fn) 'autoload)
                         (if (eq (nth 4 fn) 'macro) "lazy-macro" "lazy-function"))
                        ((eq (car-safe fn) 'macro) "macro")
                        ((and (fboundp 'special-form-p) (special-form-p sym)) "special")
                        (t "function"))))
       (princ (format "EL\t%s\t%s\t%s\t%s\t%s\t%s\n"
                      (if (string-match "[^ -~]" name)
                          (concat "#"
                                  (mapconcat
                                   (lambda (ch)
                                     (number-to-string
                                      (if (integerp ch) ch (char-to-int ch))))
                                   (append name nil) ","))
                        (prin1-to-string name))
                      kind
                      (cond ((keywordp sym) "keyword")
                            ((boundp sym) "variable")
                            ((get sym 'variable-documentation) "declared")
                            (t "-"))
                      (if (and fn (condition-case nil (commandp sym) (error nil)))
                          "command" "-")
                      (if (get sym 'error-conditions) "condition" "-")
                      ;; GNU native-compiled Lisp also satisfies subrp.
                      ;; Only the reference editor supplies origin tags.
                      (cond ((and fn (symbolp (symbol-function sym))) "alias")
                            ((and fn (subrp fn)
                                  (not (and (fboundp 'subr-native-elisp-p)
                                            (subr-native-elisp-p fn))))
                             "primitive")
                            (t "lisp"))))))
   sxcl--inventory))
