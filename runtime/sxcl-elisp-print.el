;;; sxcl-elisp-print.el --- GNU pretty printing on the editor heap -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'cl-generic)
(require 'cl-print)

;; GNU closures expose their body and environment as vector slots.
;; The native printer understands SXCL's captured cells and bytecode.
(cl-defmethod cl-print-object :around ((object interpreted-function) stream)
  (if (and (eq (type-of object) 'sxcl-closure) (not (oclosure-type object)))
      (prin1 object stream)
    (cl-call-next-method)))

(cl-defmethod cl-print-object :around ((object byte-code-function) stream)
  (if (oclosure-type object) (cl-call-next-method) (prin1 object stream)))

(provide 'sxcl-elisp-print)
