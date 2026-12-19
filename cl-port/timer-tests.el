;;; timer-tests.el --- Run ordinary event callbacks  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'timer)

(defun sxcl-test-timer ()
  (let* ((total 0) (ticks 0) repeating
         (one (run-at-time (current-time) nil (lambda (x) (setq total (+ total x))) 41))
         (two (run-with-timer 0 nil (lambda () (setq total (1+ total)))))
         (bad (lambda () (setq total -1)))
         (cancelled (run-at-time 0.02 nil bad)))
    (cancel-timer cancelled)
    (cancel-timer cancelled)
    (run-with-timer 0.01 0.01 bad)
    (run-with-timer 0.01 nil bad)
    (cancel-function-timers bad)
    (setq repeating
          (run-with-timer 0.01 0.01
                          (lambda ()
                            (setq ticks (1+ ticks))
                            (when (= ticks 3) (cancel-timer repeating)))))
    (garbage-collect)
    (let ((tries 100))
      (while (and (> tries 0) (or (< ticks 3) (/= total 42)))
        (sleep-for 0.01)
        (setq tries (1- tries))))
    (sleep-for 0.04)
    (unless (and (= total 42) (= ticks 3)) (error "Timer failed: %S %S" total ticks))
    (prin1 (list total ticks (timerp one) (timerp cancelled)
                 (memq one timer-list) (memq two timer-list)
                 (memq repeating timer-list)))
    (terpri)))
