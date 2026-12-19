;;; timer.el --- Elisp timers on the editor event queue
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'cl-lib)

(cl-defstruct (timer (:constructor timer--create) (:conc-name timer--) (:predicate timerp))
  id function args repeat-delay)

(defvar timer-list nil "Timers currently scheduled on the command loop.")

(defun timer--dispatch (timer)
  ;; A queued event may outlive a cancellation. Retire a one-shot before
  ;; entering Lisp, since the callback can itself wait for input.
  (when (timer--id timer)
    (unless (timer--repeat-delay timer)
      (setf (timer--id timer) nil)
      (setq timer-list (delq timer timer-list)))
    (save-match-data
      (condition-case problem
          (apply (timer--function timer) (timer--args timer))
        (error (message "Error in timer %S: %S" (timer--function timer) problem))))))

;;;###autoload
(defun run-at-time (time repeat function &rest args)
  "Call FUNCTION with ARGS after TIME seconds, repeating every REPEAT seconds.
TIME may also be nil for the next event turn, or an absolute time as
returned by `current-time'.  A nil REPEAT schedules a single call.
The native queue has millisecond resolution."
  (when (and repeat (not (and (numberp repeat) (> repeat 0))))
    (error "Invalid timer repeat interval: %S" repeat))
  (let* ((delay
          (cond ((null time) 0)
                ((numberp time) time)
                ((and (consp time) (integerp (car time)) (integerp (cadr time)))
                 (let ((now (current-time)))
                   (+ (* 65536.0 (- (car time) (car now)))
                      (- (cadr time) (cadr now))
                      (/ (- (or (nth 2 time) 0) (or (nth 2 now) 0)) 1000000.0))))
                (t (error "Unsupported timer time: %S" time))))
         (timer (timer--create :function function :args args :repeat-delay repeat)))
    (setf (timer--id timer)
          (add-timeout (max 0.001 delay) #'timer--dispatch timer
                       (and repeat (max 0.001 repeat))))
    (push timer timer-list)
    timer))

;;;###autoload
(defun run-with-timer (seconds repeat function &rest args)
  "Call FUNCTION with ARGS after SECONDS, optionally repeating every REPEAT seconds."
  (apply #'run-at-time seconds repeat function args))

;;;###autoload
(defun cancel-timer (timer)
  "Cancel TIMER, including any pending repetitions."
  (when (timer--id timer)
    (disable-timeout (timer--id timer))
    (setf (timer--id timer) nil)
    (setq timer-list (delq timer timer-list)))
  nil)

;;;###autoload
(defun cancel-function-timers (function)
  "Cancel each scheduled timer whose function is FUNCTION."
  (dolist (timer (copy-sequence timer-list))
    (when (eq function (timer--function timer)) (cancel-timer timer))))

(provide 'timer)
;;; timer.el ends here
