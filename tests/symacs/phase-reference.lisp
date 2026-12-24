;;;; Compare the same top-level events with SBCL. SPDX-License-Identifier: GPL-3.0-or-later
(compile-file "tests/symacs/phase-tests.lisp" :output-file "runtime/.build/phase-tests.fasl"
              :verbose nil :print nil)
(write-line (prin1-to-string (phases:events)))
(load "runtime/.build/phase-tests.fasl")
(write-line (prin1-to-string (list (phases:events) (phases:answer) (phases:reader-answer))))
(load "tests/symacs/phase-tests.lisp")
(write-line (prin1-to-string (list (phases:events) (phases:answer) (phases:reader-answer))))
