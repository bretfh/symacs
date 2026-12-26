;;;; SPDX-License-Identifier: GPL-3.0-or-later
(require :asdf)
(asdf:load-system "lisp-graphics/studio")
;; Studio resolves the system beside this scene path. No scene file is required.
(lisp-graphics/studio/native:start
 :path (merge-pathnames "symacs-client.json" (uiop:pathname-directory-pathname *load-truename*)))
