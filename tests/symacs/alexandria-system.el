;;; alexandria-system.el --- Shared upstream checks for the system reader
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-test-load-alexandria (mode)
  (let ((*read-eval* t))
    (sxcl-eval-string
     "(require :asdf)
      (asdf:load-asd (merge-pathnames \"alexandria.asd\"
                        (uiop:ensure-directory-pathname (elisp:getenv \"ALEXANDRIA_SOURCE\"))))")
    (sxcl-eval-string
     (cond ((equal mode "source") "(asdf:operate 'asdf:load-source-op :alexandria)")
           ((equal mode "build") "(asdf:load-system :alexandria :force t)")
           (t "(asdf:load-system :alexandria)")))))
