;;; process-tests.el --- exercise real child processes -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-process-wait (proc)
  ;; A ready pipe can wake us hundreds of times before the child's
  ;; exit is reported. Bound elapsed time independently of event count.
  (let ((deadline (+ (float-time) 5)))
    (while (and (process-live-p proc) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (when (process-live-p proc) (error "Timed out waiting for %S" proc))))

(defun sxcl-process-test-child ()
  (let ((process-environment (copy-sequence process-environment))
        (errors (generate-new-buffer " *stderr*")) seen)
    (setenv "SXCL_A" "hello")
    (setenv "SXCL_B" "${SXCL_A}$$" t)
    (setenv "SXCL_A" nil)
    (let* ((proc (make-process
                  :name "child" :connection-type 'pipe
                  :command '("sh" "-c" "IFS= read -r line; printf %s \"$SXCL_B$line\"; printf ouch >&2; exit 7")
                  :noquery t :stderr errors :coding '(utf-8-unix . utf-8-unix)
                  :filter (lambda (p s)
                            (process-put p :text (concat (process-get p :text) s)))
                  :sentinel (lambda (p _)
                              (setq seen (list (eq (process-get p :self) p)
                                               (process-get p :text)
                                               (process-status p)
                                               (process-exit-status p))))))
           (stderr (get-buffer-process errors))
           (attrs (list :a 1)))
      (prin1 (list (process-type proc) (process-query-on-exit-flag proc)
                   (set-process-query-on-exit-flag proc t)
                   (process-query-on-exit-flag proc)
                   (set-process-query-on-exit-flag proc nil)
                   (eq attrs (set-process-plist proc attrs))
                   (eq attrs (process-put proc :b 2))
                   (process-put proc :a 3)
                   (getenv "SXCL_A")))
      (terpri)
      (process-put proc :self proc)
      (garbage-collect)
      (process-send-string proc "world\n")
      (sxcl-process-wait proc)
      (sxcl-process-wait stderr)
      (prin1 (list seen (with-current-buffer errors (buffer-string))))
      (terpri))
    (kill-buffer errors)))

(defun sxcl-process-test-pipe ()
  (with-temp-buffer
    (let* ((err (make-pipe-process
                 :name "stderr" :noquery t :plist '(:bytes 0)
                 :sentinel #'ignore
                 :filter (lambda (p s)
                           (process-put p :bytes (+ (process-get p :bytes) (length s))))))
           (job (make-process :name "bulk" :connection-type 'pipe :noquery t
                              :buffer (current-buffer) :stderr err :sentinel #'ignore
                              :command '("sh" "-c" "printf '%65536s' x >&2; printf done"))))
      ;; Stderr is read-only after the child takes over the write end.
      (unless (consp (process-coding-system err))
        (error "Lost the pipe coding systems"))
      (garbage-collect)
      (sxcl-process-wait job)
      (sxcl-process-wait err)
      (prin1 (list (process-type err) (process-id err) (process-status err)
                   (process-exit-status err) (process-get err :bytes)
                   (process-exit-status job) (buffer-string)))
      (terpri))))

(defun sxcl-process-test-arguments ()
  (with-temp-buffer
    (let* ((text "café 東 $*'")
           (args (list "printf" "%s|%s" text ""))
           (job (make-process :name "arguments" :command args
                              :buffer (current-buffer) :connection-type 'pipe
                              :noquery t :coding 'utf-8-unix :sentinel #'ignore)))
      (garbage-collect)
      (accept-process-output job 0.1)
      (sxcl-process-wait job)
      (unless (and (equal (cdr (process-command job)) (cdr args))
                   (equal (buffer-string) (concat text "|")))
        (error "Process arguments %S yielded %S, %S %S" args (buffer-string) (process-status job) (process-exit-status job)))
      (princ "Unicode, metacharacters and empty arguments passed\n"))))

(defun sxcl-check-process ()
  (sxcl-process-test-arguments)
  (sxcl-process-test-child)
  (sxcl-process-test-pipe))
