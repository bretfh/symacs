;;; edit-trials.el --- Play deterministic editing sessions in both editors
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-edit-script (seed)
  ;; Small intermediates keep the generator identical on both editors.
  (let ((state (1+ (mod (* seed 48271) 2147483646))) result)
    (dotimes (i 32)
      (let (args)
        (dotimes (j 3)
          (setq state (mod (* state 48271) 2147483647))
          (push state args))
        (push (list (mod (car args) 8) (cadr args) (nth 2 args)) result)))
    result))

;; Keep every intermediate result. Comparing just the final text misses
;; discrepancies in cursor movement and marker relocation after deletion.
(defconst sxcl-edit-player
  '(lambda (script)
     (with-temp-buffer
       (insert "abcdefghi")
       (goto-char 5)
       (set-mark 3)
       (let ((before (point-marker)) (after (copy-marker (point) t))
             (changes nil) (trace nil))
         (add-hook 'after-change-functions
                   (function (lambda (start finish old)
                               (setq changes (cons (list start finish old) changes))))
                   nil t)
         (while script
           (let* ((op (car script)) (kind (car op))
                  (a (1+ (mod (cadr op) (point-max))))
                  (b (1+ (mod (nth 2 op) (point-max))))
                  (lo (min a b)) (hi (max a b)))
             (setq changes nil script (cdr script))
             (cond ((= kind 0) (goto-char a) (insert "X"))
                   ((= kind 1) (delete-region lo hi))
                   ((= kind 2) (goto-char a) (set-mark b))
                   ((= kind 3) (set-marker before a) (set-marker after a))
                   ((= kind 4) (save-excursion (goto-char a) (insert "xy")))
                   ((= kind 5) (save-restriction
                                 (narrow-to-region lo hi)
                                 (goto-char (point-max))
                                 (insert "Z")))
                   ((= kind 6) (goto-char (marker-position before)) (insert "p"))
                   (t (goto-char (marker-position after)) (insert "q")))
             (setq trace (cons (list (point) (mark t) (marker-position before)
                                     (marker-position after) (buffer-string) changes)
                               trace))))
         (reverse trace)))))

(defun sxcl-edit-trials ()
  (let ((first (string-to-number (or (getenv "SXCL_EDIT_FIRST") "0")))
        (count (string-to-number (or (getenv "SXCL_EDIT_COUNT") "64")))
        (players (when (featurep 'sxcl)
                   (list (car (sxcl-eval-values sxcl-edit-player nil))
                         (car (sxcl-eval-values sxcl-edit-player t))))))
    (dotimes (i count)
      (let* ((id (+ first i)) (script (sxcl-edit-script id))
             (expected (funcall sxcl-edit-player script)))
        (dolist (player players)
          (unless (equal (funcall player script) expected)
            (error "SXCL editing disagreement in script %d: %S" id script)))
        (let ((step 0))
          (dolist (state expected)
            (insert (prin1-to-string (list id step state)) "\n")
            (setq step (1+ step))))))
    (message "%d editing scripts, %d intermediate states" count (* count 32))))
