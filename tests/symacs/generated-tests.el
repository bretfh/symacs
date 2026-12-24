;;; generated-tests.el --- Compare complete value lists with the SBCL oracle
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'bytecomp)
(defvar sxcl--trial-records nil)
(defun sxcl--trial (id actual)
  ;; The expected data comes from a separate file in the fresh editor.
  (let ((record (pop sxcl--trial-records)))
    (unless (and (equal id (car record)) (equal actual (nth 2 record)))
      (error "Disk trial %d: %S, got %S" id record actual))))

(let* ((gc-cons-threshold (if (getenv "SXCL_STRESS_GC") 65536 gc-cons-threshold))
       (input (getenv "SXCL_CASES"))
       (file (concat input ".lisp"))
       (sxcl--trial-records
        (sxcl--read-forms (with-temp-buffer (insert-file-contents input) (buffer-string))))
       ;; The generator deliberately varies which lexical variables it uses.
       (byte-compile-warnings (delq 'unused-vars (copy-sequence byte-compile-default-warnings))))
  (unless (= (length sxcl--trial-records) (string-to-number (getenv "SXCL_COUNT")))
    (error "Incomplete trials"))
  (if (getenv "SXCL_VERIFY_DISK")
      (progn
        (sxcl-load-compiled-file (concat input ".sxclc"))
        (when sxcl--trial-records (error "Missing disk trials")))
    (dolist (record sxcl--trial-records)
      (let ((id (car record)) (source (cadr record)) (expected (nth 2 record)))
        (condition-case err
            (progn
              (dolist (compiled '(nil t))
                (let ((actual (sxcl-eval-values source compiled)))
                  (unless (equal expected actual)
                    (error "%s expected %S, got %S" (if compiled "Bytecode" "Source")
                           expected actual))))
              ;; The instrumented path has additional cells and source
              ;; sites. Sample across all twenty families of expressions.
              (when (and (getenv "SXCL_DEBUG_TRIALS") (zerop (mod id 11)))
                (let* ((sxcl--debug-build t)
                       (input-text (concat "(funcall (lambda () " (prin1-to-string source) "))"))
                       (actual (sxcl-eval-string input-text (zerop (mod (/ id 11) 3)))))
                  (unless (and (equal expected actual) (not sxcl--debug-stack))
                    (error "Debug expected %S, got %S" expected actual)))))
          (error (error "Trial %d: %S: %s" id source (error-message-string err))))))
    (sxcl-compile-file file)))
