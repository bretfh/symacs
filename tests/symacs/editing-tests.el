;;; editing-tests.el --- Compare concrete editor effects with GNU Emacs
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Each input is Elisp source in the common subset. Compare both local
;; SXCL paths with ordinary SXEmacs before comparing with GNU Emacs.
(defvar sxcl-edit-setting 'outside)
(defvar sxcl-edit-cases
  '((markers
     (with-temp-buffer
       (insert "abc")
       (goto-char 2)
       (let ((left (point-marker)) (right (copy-marker (point) t)))
         (insert "XY")
         (let ((positions (list (marker-position left) (marker-position right))))
           (delete-region 1 4)
           (list positions (marker-position left) (marker-position right)
                 (point) (buffer-string))))))
    (region
     (with-temp-buffer
       (insert "one\ntwo\nthree")
       (goto-char 6)
       (set-mark 9)
       (save-excursion (goto-char 1) (insert ">>"))
       (list (point) (mark t)
             (buffer-substring (point) (mark t)))))
    (narrow
     (with-temp-buffer
       (insert "abcde")
       (goto-char 3)
       (let ((inner (save-restriction
                      (narrow-to-region 2 5)
                      (goto-char (point-max))
                      (insert "!")
                      (list (point-min) (point-max) (buffer-string)))))
         (list inner (point-min) (point-max) (buffer-string)))))
    (undo
     (with-temp-buffer
       (buffer-enable-undo)
       (insert "abc")
       (undo-boundary)
       (insert "def")
       (undo-start)
       (undo-more 1)
       (list (point) (buffer-string))))
    (hooks
     (with-temp-buffer
       (let ((edits nil))
         (add-hook 'after-change-functions
                   (function (lambda (start end before)
                               (setq edits (cons (list start end before) edits))))
                   nil t)
         (insert "abc")
         (goto-char 2)
         (insert "Z")
         (delete-region 1 3)
         (list (reverse edits) (buffer-string)))))
    (locals
     (let ((previous (current-buffer)))
       (list (with-temp-buffer
               (make-local-variable 'sxcl-edit-setting)
               (set 'sxcl-edit-setting :inside)
               (list (symbol-value 'sxcl-edit-setting)
                     (local-variable-p 'sxcl-edit-setting (current-buffer))
                     (with-current-buffer previous (symbol-value 'sxcl-edit-setting))))
             (symbol-value 'sxcl-edit-setting))))
    (unwind
     (let ((previous (current-buffer)) (marker nil))
       (catch 'done
         (with-temp-buffer
           (insert "xyz")
           (setq marker (point-marker))
           (throw 'done 1)))
       (list (eq previous (current-buffer)) (marker-buffer marker))))))

(load (expand-file-name "edit-trials.el" (file-name-directory load-file-name)) nil t)
;; Keep the programs identical on both editors. Import the Elisp APIs
;; they actually use into the CL test package, including the hook and
;; the buffer-local variable whose identities must survive the crossing.
(let ((*package* (when (featurep 'sxcl)
                  (sxcl-eval-string
                   "(defpackage :editing-tests
                      (:use :cl :editor)
                      (:import-from :elisp :set-mark :mark :buffer-enable-undo
                       :undo-boundary :undo-start :undo-more
                       :after-change-functions :sxcl-edit-setting))")
                  (sxcl-find-package "EDITING-TESTS")))
      results)
  (dolist (entry sxcl-edit-cases)
    (message "Editing exercise %s" (car entry))
    (let* ((source (cadr entry)) (answer (eval source)))
      (when (featurep 'sxcl)
        (dolist (compilep '(nil t))
          (let ((actual (sxcl-eval-values source compilep)))
            (unless (equal (list answer) actual)
              (error "%s in SXCL (%S) returned %S, expected %S"
                     (car entry) compilep actual (list answer))))))
      (push (list (car entry) answer) results)))
  (with-temp-buffer
    (dolist (entry (nreverse results)) (insert (prin1-to-string entry) "\n"))
    (sxcl-edit-trials)
    (write-region (point-min) (point-max) (getenv "SXCL_EDIT_OUTPUT") nil 'silent)))
