;;; evil-tests.el --- Modal input in a real buffer -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'evil)

(defun sxcl-test-evil ()
  (switch-to-buffer "Evil fixture")
  (insert "alpha beta")
  (goto-char 1)
  ;; The macro sends a decoded Escape event without a terminal.
  (setq evil-intercept-esc nil)
  (evil-mode 1)
  (prin1 (list evil-state (key-binding "h") (key-binding "l")
               (key-binding "x") (key-binding "i")))
  (terpri)
  (execute-kbd-macro "llh")
  (prin1 (list evil-state (point)))
  (terpri)
  (execute-kbd-macro "iX")
  (execute-kbd-macro [escape])
  (prin1 (list evil-state (point) (buffer-string)))
  (terpri))
