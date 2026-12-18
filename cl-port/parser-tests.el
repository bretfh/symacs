;;; parser-tests.el --- Compare the bootstrap and installed lambda-list parsers
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Each example has a result tag, lambda list, and optional input expression.
(defconst sxcl-parser-examples
  '((ok ())
    (ok (a b))
    (ok (a &optional (b a bp) (c b cp)))
    (ok (x &rest args &key (y x yp) ((:external z) y zp) &allow-other-keys &aux (d z)))
    (ok (&whole all (&whole pair a . b) &optional ((x y) a xp) &body body) data)
    (ok (&key ((:point (x y)) nil seen)) data)
    (error (a &rest))
    (error (x &optional (y nil x)))
    (error (&key x ((:x y))))
    (error (&key ((:alias a b))))
    (error (&optional (x nil xp extra)))
    (error (x (x)) data)
    (error (&unknown x))))

(defun sxcl-parser-result (example)
  ;; Preserve repeated references to each private cursor in the output.
  (let* ((print-gensym '(t)) (print-gensym-alist nil)
         (params (cadr example)) (input (cddr example))
         (result (condition-case err
                     (list 'ok (sxcl--parameters
                                (if input (sxcl--pattern-list params) params) input))
                   (error err))))
    (unless (eq (car example) (car result))
      (error "Unexpected parser result for %S: %S" example result))
    (prin1-to-string result)))

(defun sxcl-parser-check ()
  (let ((parser (symbol-function 'sxcl--parse-parameters)))
    (unless (eq (type-of parser) 'sxcl-closure)
      (error "The installed parser must be an SXCL closure"))
    (let ((actual (mapcar 'sxcl-parser-result sxcl-parser-examples)))
      (unwind-protect
          (progn
            (load (sxcl--library-file "lambda" nil) nil t t)
            (when (eq parser (symbol-function 'sxcl--parse-parameters))
              (error "The Elisp seed did not load"))
            (dolist (example sxcl-parser-examples)
              (unless (equal (pop actual) (sxcl-parser-result example))
                (error "Seed and SXCL disagree on %S" example))))
        (fset 'sxcl--parse-parameters parser))))
  ;; Exercise the installed parser through ordinary compilation and evaluation.
  (dolist (compiled '(nil t))
    (unless (equal
             (sxcl-eval-string
              "(flet ((f (x &optional (y x yp) &key ((:other z) y zp))
                        (destructuring-bind (a (b . tail)) x
                          (list a b tail y yp z zp))))
                 (f '(1 (2 3)) nil :other nil :other 42))" compiled)
             '((1 2 (3) nil t nil t)))
      (error "Wrong bindings after parser installation (compiled=%S)" compiled)))
  (message "%d lambda lists agree across Elisp and SXCL" (length sxcl-parser-examples)))

(defun sxcl-parser-bootstrap ()
  (sxcl-parser-check)
  (load (sxcl--library-file "lambda" nil) nil t t)
  (sxcl-compile-library))

(defun sxcl-parser-rebuild ()
  (sxcl-parser-check)
  ;; Keep the spelling of private symbols stable between self-builds.
  (let ((*gensym-counter* 0)
        (sxcl-parser-installed (symbol-function 'sxcl--parse-parameters))
        sxcl-parser-used)
    ;; Fail if the compiler ever bypasses the installed parser.
    (unwind-protect
        (progn
          (fset 'sxcl--parse-parameters
                (lambda (&rest args)
                  (setq sxcl-parser-used t)
                  (apply sxcl-parser-installed args)))
          (sxcl-compile-file (sxcl--library-file "lambda" nil)
                             (sxcl--library-file "lambda" t))
          (unless sxcl-parser-used (error "Rebuild bypassed the SXCL parser")))
      (fset 'sxcl--parse-parameters sxcl-parser-installed))))
