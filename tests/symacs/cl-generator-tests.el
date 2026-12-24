;;; cl-generator-tests.el --- Resume an iterator over a live buffer -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'cl-lib)
(require 'generator)

(cl-iter-defun sxcl-test-lines (buffer &key (start 1) (limit 2))
  "Yield lines in BUFFER, resuming at the next line on each call."
  (let ((pos start) (count 0))
    (while (< pos (with-current-buffer buffer (point-max)))
      (when (= count limit) (cl-return-from sxcl-test-lines 'limit))
      (let ((text (with-current-buffer buffer
                    (save-excursion
                      (goto-char pos)
                      (prog1 (buffer-substring-no-properties pos (line-end-position))
                        (forward-line 1)
                        (setq pos (point)))))))
        (setq count (1+ count))
        (iter-yield text)))))

(defun sxcl-test-cl-generator ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (let ((lines (sxcl-test-lines (current-buffer) :start 5 :limit 1))
          (other (sxcl-test-lines (current-buffer))))
      (prin1 (list 'lines (iter-next lines) (iter-next other)
                   (progn (goto-char 5) (delete-char 3) (insert "TWO")
                          (iter-next other))
                   (condition-case err (iter-next lines)
                     (iter-end-of-sequence (cdr err)))))
      (terpri))))
