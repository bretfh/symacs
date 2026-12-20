;;; build.el --- Compile the CL side of the review extension
;; SPDX-License-Identifier: GPL-3.0-or-later
(let ((here (file-name-directory load-file-name)))
  (let* ((library (sxcl-asd-units (expand-file-name "alexandria.asd" (getenv "ALEXANDRIA_SOURCE"))))
         (units (append library (list (list* "review" (expand-file-name "review.sxcl" here)
                                             (mapcar #'car library)))))
         (*read-eval* t)
         (built (sxcl-build-system units (getenv "REVIEW_OUTPUT"))))
    (princ (format "%d CL units built.\n" (length built)))))
