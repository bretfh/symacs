;;;; Run the same native application export as Studio's Export button.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(asdf:load-system :lisp-graphics/studio)
(let* ((project (lisp-graphics/studio:open-project
                 (merge-pathnames "editor/client/symacs-client.asd" (uiop:getcwd))))
       (job (lisp-graphics/studio:export project (merge-pathnames "export/" (uiop:getcwd)))))
  (lisp-graphics/provider:wait job)
  (unless (eq :finished (lisp-graphics/provider:status job))
    (error "Studio export failed~%~A"
           (uiop:read-file-string (lisp-graphics/studio:build-log job)))))
