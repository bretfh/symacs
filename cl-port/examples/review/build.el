;;; build.el --- Compile the CL side of the review extension
;; SPDX-License-Identifier: GPL-3.0-or-later
(let ((here (file-name-directory load-file-name)))
  (load (expand-file-name "../../alexandria-system.el" here) nil t t)
  (let* ((library (sxcl-test-alexandria-units (getenv "ALEXANDRIA_SOURCE")))
         (units (append library (list (list* "review" (expand-file-name "review.sxcl" here)
                                             (mapcar #'car library)))))
         (*read-eval* t)
         (built (sxcl-build-system units (getenv "REVIEW_OUTPUT"))))
    (princ (format "%d CL units built.\n" (length built)))))
