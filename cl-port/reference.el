;;; Read the same corpus through both SXCL execution paths.
;; SPDX-License-Identifier: GPL-3.0-or-later
(let ((forms (sxcl--read-forms
              (with-temp-buffer
                (insert-file-contents (expand-file-name "cases.sxcl" sxcl-directory))
                (buffer-string))))
      (out (getenv "SXCL_REFERENCE_OUTPUT")))
  ;; The byte compiler can write diagnostics and newlines to standard
  ;; output. Collect results separately and leave all diagnostics visible.
  (with-temp-buffer
    (dolist (form forms)
      (let ((interpreted (sxcl-eval-values form))
            (compiled (sxcl-eval-values form t)))
        (unless (equal interpreted compiled)
          (error "Compiled SXCL disagrees on %S: %S vs %S" form interpreted compiled))
        (insert (prin1-to-string (car interpreted)) "\n")))
    (if out (write-region (point-min) (point-max) out nil 'silent)
      (princ (buffer-string)))))
