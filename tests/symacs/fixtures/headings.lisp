;;;; headings.lisp --- Jump between star headings in a text buffer
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :headings
  (:use :cl :editor)
  (:import-from :elisp :re-search-forward :re-search-backward)
  (:export :next :previous :index :jump))

(in-package :headings)

(defun move (steps)
  "Move STEPS headings and return both the new and original positions."
  (let ((start (point)) (done nil))
    (unwind-protect
        (progn
          (dotimes (i (abs steps))
            (if (> steps 0)
                (progn
                  (forward-line 1)
                  (unless (re-search-forward "^\\*+ " nil t)
                    (error "No later heading"))
                  (beginning-of-line))
              (progn
                (beginning-of-line)
                (unless (re-search-backward "^\\*+ " nil t)
                  (error "No earlier heading")))))
          (setq done t)
          (values (point) start))
      (unless done (goto-char start)))))

(defun next (&optional (n 1))
  "Move forward N star headings. Leave point alone if too few remain."
  (interactive "p")
  (move n))

(defun previous (&optional (n 1))
  "Move backward N star headings."
  (interactive "p")
  (move (- n)))

(defun index (&optional max-depth)
  "Return an alist of heading paths and live markers in the accessible text."
  (let ((parents nil) (entries nil))
    (save-match-data
      (save-excursion
        (goto-char (point-min))
        (loop while (re-search-forward "^\\(\\*+\\) \\(.*\\)$" nil t)
              do (let* ((level (length (elisp:match-string-no-properties 1)))
                        (title (elisp:match-string-no-properties 2))
                        (at (elisp:match-beginning 0)))
                   (when (or (null max-depth) (<= level max-depth))
                     (loop while (and parents (>= (caar parents) level))
                           do (pop parents))
                     (push (cons level title) parents)
                     (let* ((path (elisp:mapconcat #'cdr (reverse parents) " / "))
                            (label (elisp:format "%s  [line %d]" path (elisp:line-number))))
                       (push (cons label (elisp:copy-marker at t)) entries)))))
        (nreverse entries)))))

(defun jump (&optional prefix)
  "Complete a heading by path. A numeric prefix limits the heading depth."
  (interactive "P")
  (let* ((choices (index (when prefix (elisp:prefix-numeric-value prefix))))
         (start (point)))
    (unless choices (error "No headings in this buffer"))
    (let* ((label (elisp:completing-read "Heading: " choices nil t))
           (where (cdr (find label choices :test #'string= :key #'car))))
      (unless (and where (eq (marker-buffer where) (current-buffer)))
        (error "Heading is no longer available"))
      (goto-char where)
      (values (point) start))))
