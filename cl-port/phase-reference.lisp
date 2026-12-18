;;;; Compare the same top-level events with SBCL. SPDX-License-Identifier: GPL-3.0-or-later
(compile-file "cl-port/phase-tests.sxcl" :output-file "cl-port/.build/phase-tests.fasl"
              :verbose nil :print nil)
(write-line (prin1-to-string (phases:events)))
(load "cl-port/.build/phase-tests.fasl")
(write-line (prin1-to-string (list (phases:events) (phases:answer) (phases:reader-answer))))
(load "cl-port/phase-tests.sxcl")
(write-line (prin1-to-string (list (phases:events) (phases:answer) (phases:reader-answer))))
