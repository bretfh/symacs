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

(defun sxcl-test-consult-choose (input)
  ;; Run from inside the recursive edit, after Consult has installed its
  ;; setup hooks. Keep processing asynchronous updates until the row arrives.
  (condition-case err
      (progn
        (when input (insert input))
        (run-hooks 'post-command-hook)
        (let ((tries 100))
          (while (and (> tries 0)
                      (progn (vertico--exhibit) (not (eq vertico--total 1))))
            (setq tries (1- tries))
            (accept-process-output nil 0.04))
          (unless (eq vertico--total 1)
            (error "Expected one candidate, got %S" vertico--candidates)))
        (unless (overlay-get vertico--candidates-ov 'before-string)
          (error "Consult left the candidates invisible"))
        ;; Preview buffers detach their file before the next command.
        (run-hooks 'pre-command-hook)
        (vertico-exit))
    (error (princ (format "Consult selection failed %S\n" err))
           (abort-recursive-edit))))

(defun sxcl-test-consult-project ()
  (let* ((dir (file-name-as-directory (getenv "SXCL_SEARCH_PROJECT")))
         (file (expand-file-name "target.txt" dir))
         (source (get-buffer-create "SXCL search"))
         (target (get-buffer-create "SXCL destination")))
    (switch-to-buffer target)
    (setq default-directory dir)
    (insert "one\nuniquezig\nthree\n")
    (goto-char 1)
    (switch-to-buffer source)
    (setq default-directory (expand-file-name "child/" dir))
    (unless (equal dir (consult--project-root))
      (error "Failed to locate repository from %s" default-directory))
    (dolist (command '(consult-buffer consult-line-multi
                       consult-find consult-ripgrep consult-git-grep))
      (switch-to-buffer source)
      (minibuffer-with-setup-hook
          (lambda ()
            (run-at-time 0.05 nil #'sxcl-test-consult-choose
                         (and (eq command 'consult-buffer) "destination")))
        (cond ((eq command 'consult-buffer) (consult-buffer))
              ((eq command 'consult-line-multi) (consult-line-multi t "uniquezig"))
              ((eq command 'consult-find) (consult-find nil "target"))
              (t (funcall command nil "uniquezig"))))
      (unless (and (zerop (minibuffer-depth))
                   (= (line-number-at-pos)
                      (if (memq command '(consult-buffer consult-find)) 1 2))
                   (if (memq command '(consult-buffer consult-line-multi))
                       (eq target (current-buffer))
                     (and (equal file buffer-file-name) (not buffer-read-only)
                          (equal (buffer-name) "target.txt"))))
        (error "Bad destination for %S at %S:%S" command (buffer-name) (point)))
      (when buffer-file-name (kill-buffer (current-buffer)))
      (princ (format "%s selected the expected destination.\n" command)))))
