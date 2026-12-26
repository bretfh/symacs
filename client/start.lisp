;;;; SPDX-License-Identifier: GPL-3.0-or-later
(require :asdf)
(asdf:load-system "symacs-client")
(symacs-client:run :arguments (uiop:command-line-arguments))
