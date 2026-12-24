;;; Integration tests with cl-ts-mode and Readtable on load-path.
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'ert)
(require 'cl-ts-mode)
(require 'readtable-switch)

(ert-deftest symacs-tree-characters-and-edits ()
  (with-temp-buffer
    (insert "; " (ucs-char #x6771) (ucs-char #x4eac) "\n(defun foo (x) x)")
    (cl-ts-mode)
    (let* ((root (treesit-buffer-root-node))
           (form (treesit-node-child root -1 t)))
      (should (= (treesit-node-start form) 6))
      (should (= (treesit-node-end form) (point-max)))
      (font-lock-ensure)
      (should (memq 'cl-ts-function-name (get-text-property 13 'face)))
      (should (eq root (treesit-buffer-root-node)))
      (goto-char 1)
      (insert "; another line\n")
      (font-lock-ensure)
      (should-not (eq root (treesit-buffer-root-node)))
      (should (= 6 (treesit-node-start form)))
      (should (= 21 (treesit-node-start (treesit-node-child (treesit-buffer-root-node) -1 t)))))))

(ert-deftest symacs-tree-image-redefinition ()
  (with-temp-buffer
    (insert "(studio-new-head 42)")
    (cl-ts-mode)
    (should (eq (key-binding "\C-x\C-e") 'sxcl-eval-last-sexp))
    (font-lock-ensure)
    (should (eq (gethash "studio-new-head" cl-ts--image) 'none))
    (sxcl-eval-string "(defmacro studio-new-head (x) x)" nil nil nil t)
    (should-not (gethash "studio-new-head" cl-ts--image))
    (font-lock-ensure)
    (should (eq (get-text-property 2 'face) 'cl-ts-macro))))

(ert-deftest symacs-tree-image-packages ()
  (with-temp-buffer
    (insert "(in-package #:studio-a)\n(studio-item 1)\n"
            "(in-package :studio-b)\n(studio-item 2)")
    (cl-ts-mode)
    (sxcl-eval-string
     "(defpackage :studio-a (:use :cl)) (defpackage :studio-b (:use :cl))
      (in-package :studio-a) (defmacro studio-item (x) x)
      (in-package :studio-b) (defun studio-item (x) x)" nil nil nil t)
    (font-lock-ensure)
    (goto-char 1)
    (search-forward "(studio-item")
    (should (eq (get-text-property (1- (point)) 'face) 'cl-ts-macro))
    (search-forward "(studio-item")
    (should (eq (get-text-property (1- (point)) 'face) 'cl-ts-function-call))))

(ert-deftest symacs-tree-palettes ()
  (let ((custom-enabled-themes nil))
    (dolist (theme readtable-themes)
      (readtable-cycle)
      (should (equal custom-enabled-themes (list theme)))
      (should (equal (face-attribute 'default :background) (readtable-palette-hex theme 'bg)))
      (should (equal (face-attribute 'cl-ts-macro :foreground) (readtable-palette-hex theme 'violet))))
    (disable-theme (readtable-current))
    (should-not custom-enabled-themes)))

(ert-deftest symacs-escape-and-meta ()
  (let ((map (make-sparse-keymap)))
    (define-key map [escape] 'keyboard-escape-quit)
    (keymap-set map "M-o" 'other-window)
    (should (eq (lookup-key map [escape]) 'keyboard-escape-quit))
    (should (eq (lookup-key map (kbd "M-o")) 'other-window))))

(ert-deftest symacs-aligned-time ()
  (let ((timer (run-at-time t 60 #'ignore)))
    (unwind-protect
        (should (zerop (mod (time-convert (timer--time timer) 'integer) 60)))
      (cancel-timer timer))))
