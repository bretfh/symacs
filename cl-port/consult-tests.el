;;; consult-tests.el --- Navigation on unmodified Consult -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-test-consult ()
  (with-temp-buffer
    (insert "same\nunique\nsame\n")
    (let* ((lines (consult--line-candidates t 1))
           (marker (consult--lookup-location (car (last lines)) lines)))
      (goto-char 1)
      (insert "new\n")
      (garbage-collect)
      (prin1 (list (mapcar #'consult--tofu-strip lines)
                   (mapcar #'consult--tofu-get lines)
                   (equal (car lines) (car (last lines)))
                   (marker-position marker) (eq (marker-buffer marker) (current-buffer))))
      (terpri)))
  (let ((a (get-buffer-create "SXCL first"))
        (b (get-buffer-create "SXCL second")))
    (unwind-protect
        (progn
          (prin1 (consult--buffer-query :buffer-list (list b a)
                                        :include '("first") :as #'buffer-name))
          (terpri))
      (kill-buffer a)
      (kill-buffer b)))
  ;; Consult owns the process, stderr buffer, output filter and sentinel.
  ;; Deliver both a partial line and a final line without a newline.
  (let* ((items nil) (done nil)
         (filter (consult--async-process
                  (lambda (_input) (list "sh" "-c" "printf 'al'; sleep 0.02; printf 'pha\\nbeta'"))))
         (process (funcall filter
                           (lambda (action)
                             (cond ((consp action) (setq items (append items action)))
                                   ((equal action [indicator finished]) (setq done t)))))))
    (unwind-protect
        (progn
          (funcall process "find")
          (garbage-collect)
          (let ((tries 100))
            (while (and (not done) (> tries 0))
              (accept-process-output nil 0.03)
              (setq tries (1- tries))))
          (unless (and done (equal items '("alpha" "beta")))
            (error "Search process returned %S %S" done items))
          (prin1 items)
          (terpri))
      (funcall process 'destroy))))

(defun sxcl-test-consult-session ()
  ;; Use SXCL's actual recursive edit, including preview cleanup at exit.
  (switch-to-buffer (get-buffer-create "Consult session"))
  (insert "same\nunique\nsame\n")
  (goto-char 1)
  (sxcl-enable-completion)
  (minibuffer-with-setup-hook
      (lambda ()
        (vertico--exhibit)
        (unless (and (eq vertico--total 2)
                     (overlay-get vertico--candidates-ov 'before-string))
          (error "Expected two rendered matching lines"))
        (vertico-next)
        (vertico-exit))
    (consult-line "same" t))
  (unless (and (= (point) 13) (equal (mark t) 1) (zerop (minibuffer-depth)))
    (error "Consult lost the destination, mark or minibuffer"))
  (recenter 1)
  (unless (= (window-start) 6) (error "Failed to recenter a stream window"))
  (move-to-window-line 0)
  (unless (= (point) 6) (error "Wrong stream window line"))
  (princ "Consult, Vertico and Orderless selected the second duplicate line.\n"))
