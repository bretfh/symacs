;;; alexandria-system.el --- Shared upstream checks for the system reader
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-test-alexandria-units (root &optional client)
  (let* ((system (expand-file-name "alexandria.asd" root))
         (units (if client (sxcl-asd-units client system) (sxcl-asd-units system))))
    (unless (= (length units) (if client 24 22))
      (error "Unexpected upstream component list"))
    units))
