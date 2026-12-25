;;; Verify a complete first frame without access to the user's desktop.
;; SPDX-License-Identifier: GPL-3.0-or-later
(defun symacs-check-sdl-frame (unused)
  (when (and (eq (frame-type) 'sdl) sxcl-lge-pane sxcl-view-stamp
             (car (sxview-pixel-size)) (> (car (sxview-pixel-size)) 0))
    (unless (equal (sxcl-eval-string "(+ 40 2)") '(42)) (kill-emacs 2))
    (princ (format "LGE SDL frame %S\n" (sxview-pixel-size)) 'external-debugging-output)
    (kill-emacs 0)))
(add-timeout 0.1 'symacs-check-sdl-frame nil 0.1)
(add-timeout 20 (lambda (unused) (kill-emacs 1)) nil)
