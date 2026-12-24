;;; build.el --- Build a standalone installation of the review system
;; SPDX-License-Identifier: GPL-3.0-or-later
(let* ((*read-eval* t)
       (file (expand-file-name "review.asd" (file-name-directory load-file-name)))
       (built (sxcl-build-asd file (getenv "REVIEW_OUTPUT") (getenv "ALEXANDRIA_SOURCE"))))
  (princ (format "%d CL units built.\n" (length built))))
