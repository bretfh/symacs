;;; face-tests.el --- Frame and global color lookup -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(defun sxcl-test-face ()
  (make-face 'sxcl-test-color)
  (make-face 'sxcl-test-ancestor)
  (set-face-foreground 'sxcl-test-color "red")
  (set-face-foreground 'sxcl-test-color "green" (selected-frame))
  (set-face-background 'sxcl-test-ancestor "blue")
  (dolist (value
           (list (face-attribute 'sxcl-test-color :foreground)
                 (face-attribute 'sxcl-test-color :foreground (selected-frame))
                 (face-attribute 'sxcl-test-color :foreground t)
                 (face-attribute 'sxcl-test-color :background)
                 (face-attribute 'sxcl-test-color :background nil 'sxcl-test-ancestor)
                 (face-attribute 'sxcl-test-color :foreground nil 'sxcl-test-ancestor)
                 (condition-case nil
                     (face-attribute 'sxcl-bogus-face :foreground)
                   (error 'missing))))
    (prin1 value)
    (terpri)))
