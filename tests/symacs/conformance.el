;;; conformance.el --- Verify value lists and every case ID under SXCL
;; SPDX-License-Identifier: GPL-3.0-or-later
(defvar sxcl-conformance-ids nil)
(defvar *sxcl-test-directory* (getenv "SXCL_FILE_CASES"))

(defun sxcl-record-result (id expected actual)
  (unless (and (keywordp id) (not (memq id sxcl-conformance-ids)))
    (error "Bad or repeated case ID %S" id))
  (unless (equal expected actual)
    (error "%S expected %S, got %S" id expected actual))
  (push id sxcl-conformance-ids))

;; SBCL defines both harness bindings in CL-USER. Import the Elisp
;; counterparts explicitly before reading the same portable cases.
(sxcl-eval-string
 "(import '(elisp:sxcl-record-result elisp:*sxcl-test-directory*) :cl-user)")

(let ((mode (getenv "SXCL_CONFORMANCE_MODE"))
      (source (expand-file-name "../tests/symacs/conformance-cases.lisp" sxcl-directory))
      (unit (expand-file-name "conformance-cases.sxclc" (getenv "SXCL_BUILD_ROOT"))))
  (cond ((equal mode "source") (sxcl-load-file source))
        ((equal mode "memory") (sxcl-load-file source t))
        ((equal mode "compile") (sxcl-compile-file source unit))
        ((equal mode "disk") (sxcl-load-compiled-file unit))
        (t (error "Unknown conformance mode %S" mode)))
  (unless (equal mode "compile")
    (unless sxcl-conformance-ids (error "Empty conformance corpus"))
    (with-temp-buffer
      (dolist (id (reverse sxcl-conformance-ids))
        (insert (substring (symbol-name id) 1) "\n"))
      (write-region (point-min) (point-max)
                    (expand-file-name (concat mode ".txt") (getenv "SXCL_BUILD_ROOT"))
                    nil 'silent))))
