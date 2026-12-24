;;; SPDX-License-Identifier: GPL-3.0-or-later
(let* ((root (file-name-directory (sxcl-library-generation)))
       (source (expand-file-name "asdf.lisp" root))
       (output (expand-file-name "asdf.sxclc" root))
       (*read-eval* t)
       (sxcl--generation-outputs nil)
       done)
  (unwind-protect
      (progn
        (sxcl-compile-file source (sxcl--stage-output output))
        (sxcl--publish-outputs)
        (setq done t))
    (sxcl--finish-outputs done)))
