;; SPDX-License-Identifier: GPL-3.0-or-later
(asdf:defsystem "symacs-client"
  :description "Symacs graphical client"
  :license "GPL-3.0-or-later"
  :depends-on ("lisp-graphics/ui" "lisp-graphics/app-sdl" "com.inuoe.jzon")
  :entry-point "symacs-client:start"
  :serial t
  :components ((:file "editor") (:file "serve") (:file "view")
               (:file "chrome") (:file "input") (:file "application"))
  :perform (asdf:test-op (op system)
             ;; The offscreen SDL driver must be selected before SDL starts.
             (uiop:run-program
              (list "env" (format nil "LGE_ROOT=~A" (asdf:system-source-directory "lisp-graphics"))
                    (namestring (asdf:system-relative-pathname system "../tools/client")) "--check")
              :output *standard-output* :error-output *error-output*)))
