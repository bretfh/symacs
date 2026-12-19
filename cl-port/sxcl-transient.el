;;; sxcl-transient.el --- Evaluate the current SXCL source -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(sxcl--prepare-extension)
;; The terminal and Harbor need an explicit indication of switch state
;; even when the active face is indistinguishable from the default.
(defvar transient-use-accessible-values t)
(require 'transient)

(defun sxcl-dispatch-compiled-p ()
  (and (member "--compile" (transient-args 'sxcl-dispatch)) t))

(defun sxcl-dispatch-values ()
  "Show the preceding form's values in another window."
  (interactive)
  (sxcl-eval-other-window (sxcl-dispatch-compiled-p)))

(defun sxcl-dispatch-defun ()
  "Evaluate the definition at point."
  (interactive)
  (sxcl-eval-defun (sxcl-dispatch-compiled-p)))

(defun sxcl-dispatch-buffer ()
  "Evaluate the current SXCL source buffer."
  (interactive)
  (sxcl-eval-buffer (sxcl-dispatch-compiled-p)))

(transient-define-prefix sxcl-dispatch ()
  "Choose how to evaluate the current SXCL source."
  ["SXCL"
   ("-c" "Compile before evaluating" "--compile")]
  ["Evaluate"
   ("e" "Show values" sxcl-dispatch-values)
   ("d" "Definition" sxcl-dispatch-defun)
   ("b" "Buffer" sxcl-dispatch-buffer)]
  ["Explore"
   ("t" "Compiler tower" sxcl-tower)
   ("i" "Compiler index" sxcl-compiler-index)
   ("q" "Quit" transient-quit-one)])

(provide 'sxcl-transient)
