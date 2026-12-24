;;; timer.el --- Elisp timers on the editor event queue
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'cl-lib)

;;;###autoload (autoload 'timerp "timer")
(cl-defstruct (timer (:constructor timer--create) (:conc-name timer--) (:predicate timerp))
  event time function args repeat-delay)

(defvar timer-list nil "Timers currently scheduled on the command loop.")

;;;###autoload
(defun float-time (&optional time)
  "Convert TIME to seconds since the epoch, defaulting to the current time."
  (setq time (or time (current-time)))
  (cond ((numberp time) (float time))
        ((and (consp time) (integerp (cdr time)))
         (/ (float (car time)) (cdr time)))
        (t (+ (* 65536.0 (car time)) (cadr time)
              (/ (or (nth 2 time) 0) 1000000.0)
              (/ (or (nth 3 time) 0) 1000000000000.0)))))

(defvar current-time-list t
  "Use the four-element list form by default in `time-convert'.")

;;;###autoload
(defun time-convert (time &optional form)
  "Convert TIME to integer seconds, a list, or a (TICKS . HZ) pair.
FORM can be `integer', `list', t for a suitable frequency, or a
positive integer frequency.  Round down, including before the epoch."
  (setq time (or time (current-time)))
  (let (ticks hz)
    (cond
     ((integerp time) (setq ticks time hz 1))
     ((floatp time)
      ;; A binary float has an exact integer numerator at a power of two.
      (setq hz 1)
      (while (/= time (truncate time))
        (setq time (* time 2) hz (* hz 2)))
      (setq ticks (truncate time)))
     ((and (consp time) (integerp (car time))
           (integerp (cdr time)) (> (cdr time) 0))
      (setq ticks (car time) hz (cdr time)))
     ((and (consp time) (consp (cdr time)) (memq (length time) '(2 3 4)))
      (setq hz 1 ticks (+ (* 65536 (car time)) (cadr time)))
      (dolist (fraction (cddr time))
        (setq ticks (+ (* ticks 1000000) (or fraction 0))
              hz (* hz 1000000))))
     (t (error "Invalid time value %S" time)))
    (unless form (setq form (if current-time-list 'list t)))
    (cond
     ((eq form t) (cons ticks hz))
     ((eq form 'integer) (floor ticks hz))
     ((eq form 'list)
      (let* ((seconds (floor ticks hz))
             (ps (floor (* (mod ticks hz) 1000000000000) hz)))
        (list (floor seconds 65536) (mod seconds 65536)
              (floor ps 1000000) (mod ps 1000000))))
     ((and (integerp form) (> form 0)) (cons (floor (* ticks form) hz) form))
     (t (error "Invalid time form %S" form)))))

;;;###autoload
(defun time-subtract (a b)
  "Subtract time B from A at the editor's picosecond resolution."
  (time-convert (timer--combine-time a b -1)))

(autoload 'time-since "time-date")

(defun timer--combine-time (a b sign)
  ;; Two implicit current times refer to the same instant.
  (when (and (null a) (null b)) (setq a (current-time) b a))
  ;; Keep both operands exact until converting to the return format.
  (let ((x (time-convert a t)) (y (time-convert b t)))
    (cons (+ (* (car x) (cdr y)) (* sign (car y) (cdr x)))
          (* (cdr x) (cdr y)))))

;;;###autoload
(defun time-add (a b)
  "Return the sum of time values A and B."
  (time-convert (timer--combine-time a b 1)))

;;;###autoload
(defun time-less-p (a b)
  "Return non-nil when time A precedes B."
  (< (car (timer--combine-time a b -1)) 0))

;;;###autoload
(defun time-equal-p (a b)
  "Return non-nil when A and B denote the same time."
  (= (car (timer--combine-time a b -1)) 0))

;;;###autoload
(defun timer-relative-time (time secs &optional usecs psecs)
  "Add SECS seconds, USECS microseconds and PSECS picoseconds to TIME.
TIME defaults to the current time.  Return (HIGH LOW USECS PSECS)."
  ;; Keep the fractional fields separate from whole epoch seconds.
  (setq time (or time (current-time)))
  (when (or (numberp time) (integerp (cdr time)))
    (setq time (timer-relative-time '(0 0) (float-time time))))
  (let* ((whole (floor secs))
         (ps (+ (or (nth 3 time) 0) (or psecs 0)
                (round (* (- secs whole) 1000000000000.0))))
         (us (+ (or (nth 2 time) 0) (or usecs 0) (floor ps 1000000)))
         (low (+ (cadr time) whole (floor us 1000000))))
    (list (+ (car time) (floor low 65536)) (mod low 65536)
          (mod us 1000000) (mod ps 1000000))))

;;;###autoload
(defun timer-create ()
  "Return a fresh inactive timer."
  (timer--create))

;;;###autoload
(defun timer-set-function (timer function &optional args)
  "Set TIMER to call FUNCTION with ARGS when it fires."
  (setf (timer--function timer) function (timer--args timer) args)
  timer)

;;;###autoload
(defun timer-set-time (timer time &optional delta)
  "Set TIMER's absolute trigger TIME and optional repeat interval DELTA.
Use `timer-activate' to schedule it on the event queue."
  (setf (timer--time timer) (timer-relative-time time 0)
        (timer--repeat-delay timer) (and delta (> delta 0) delta))
  timer)

(defvar timer-idle-list nil "Timers waiting for a period without command input.")
(defvar timer--idle-command nil)
(defvar timer--idle-since nil)

(defun timer--call (timer)
  (save-match-data
    (condition-case problem
        (apply (timer--function timer) (timer--args timer))
      (error (message "Error in timer %S: %S" (timer--function timer) problem)))))

(defun timer--disarm (timer)
  (when (timer--event timer)
    (disable-timeout (cdr (timer--event timer)))
    (setf (timer--event timer) nil)))

;;;###autoload
(defun current-idle-time ()
  "Return the time spent awaiting input, or nil during a command."
  (when (and timer--idle-since (equal last-command-event-time timer--idle-command))
    (time-subtract nil timer--idle-since)))

(defun timer--idle-arm (timer)
  ;; Each timeout is one-shot, including for a repeating idle timer.
  ;; A fresh cons identifies this activation if a stale timeout is queued.
  (let* ((event (cons timer nil))
         (delay (- (float-time (timer--time timer)) (float-time (current-idle-time)))))
    (setcdr event (add-timeout (max 0.001 delay) #'timer--idle-dispatch event))
    (setf (timer--event timer) event)))

(defun timer--idle-begin ()
  ;; The command loop destructively updates LAST-COMMAND-EVENT-TIME.
  ;; Redisplay, a process filter or a timeout does not end an idle period.
  (unless (and timer--idle-since (equal timer--idle-command last-command-event-time))
    (setq timer--idle-command (copy-sequence last-command-event-time)
          timer--idle-since (current-time))
    (dolist (timer timer-idle-list)
      (timer--disarm timer)
      (timer--idle-arm timer))))

(add-hook 'pre-idle-hook #'timer--idle-begin)

(defun timer--idle-dispatch (event)
  (let ((timer (car event)))
    (when (eq event (timer--event timer))
      (setf (timer--event timer) nil)
      (let ((elapsed (current-idle-time)))
        (cond ((or (not elapsed) (input-pending-p))
               ;; A command is queued. Rearm when the editor waits again.
               (setq timer--idle-since nil))
              ((time-less-p elapsed (timer--time timer))
               (timer--idle-arm timer))
              (t
               (unless (timer--repeat-delay timer)
                 (setq timer-idle-list (delq timer timer-idle-list)))
               (timer--call timer)))))))

(defun timer--dispatch (event)
  ;; A timeout queued before cancellation must not fire a new callback
  ;; when the same timer is reused to debounce another input event.
  (let ((timer (car event)))
    (when (eq event (timer--event timer))
      (unless (timer--repeat-delay timer)
        ;; GNU inserts equal deadlines newest first. The native queue
        ;; can wake the oldest first instead. Give the remaining wakeup
        ;; to the displaced timer before calling Lisp, so even a throw
        ;; or cancellation inside the callback cannot drop a message.
        (let ((pending timer-list))
          (while (and pending (not (eq (car pending) timer)))
            (let ((other (pop pending)))
              (when (and (timer--event other)
                         (not (timer--repeat-delay other))
                         (equal (timer--time other) (timer--time timer)))
                (setf (timer--event timer) (timer--event other))
                (setcar (timer--event timer) timer)
                (setq timer other pending nil)))))
        (setf (timer--event timer) nil)
        (setq timer-list (delq timer timer-list)))
      (timer--call timer))))

;;;###autoload
(defun cancel-timer (timer)
  "Cancel TIMER, including any pending repetitions."
  (timer--disarm timer)
  (setq timer-list (delq timer timer-list)
        timer-idle-list (delq timer timer-idle-list))
  nil)

;;;###autoload
(defun timer-activate (timer &optional triggered-p reuse-cell)
  "Schedule TIMER, or just add it to `timer-list' if TRIGGERED-P.
Use REUSE-CELL for the list entry when provided."
  (unless (and (timer--function timer) (timer--time timer))
    (error "Timer needs a function and a time"))
  (cancel-timer timer)
  (unless triggered-p
    (let ((event (cons timer nil))
          (delay (- (float-time (timer--time timer)) (float-time)))
          (repeat (timer--repeat-delay timer)))
      (setcdr event (add-timeout (max 0.001 delay) #'timer--dispatch event
                                 (and repeat (max 0.001 repeat))))
      (setf (timer--event timer) event)))
  (if reuse-cell
      (progn
        (setcar reuse-cell timer)
        (setcdr reuse-cell timer-list)
        (setq timer-list reuse-cell))
    (push timer timer-list))
  nil)

;;;###autoload
(defun run-at-time (time repeat function &rest args)
  "Call FUNCTION with ARGS after TIME seconds, repeating every REPEAT seconds.
TIME may also be nil for the next event turn, or an absolute time as
returned by `current-time'. With TIME t schedule at the next multiple
of REPEAT since the epoch. A nil REPEAT schedules a single call.
The native queue has millisecond resolution."
  (when (and repeat (not (and (numberp repeat) (> repeat 0))))
    (error "Invalid timer repeat interval: %S" repeat))
  (let ((timer (timer-create)))
    (timer-set-function timer function args)
    (timer-set-time timer
                    (cond ((eq time t)
                           (unless repeat (error "Aligned timer needs a repeat interval"))
                           (time-convert (* repeat (1+ (floor (float-time) repeat))) 'list))
                          ((numberp time) (timer-relative-time nil time))
                          (t time))
                    repeat)
    (timer-activate timer)
    timer))

;;;###autoload
(defun timer-set-idle-time (timer seconds &optional repeat)
  "Set TIMER to run after SECONDS of idleness, once per idle period if REPEAT."
  (when (or (null seconds) (time-less-p seconds 0))
    (error "Invalid idle delay %S" seconds))
  (setf (timer--time timer) (time-convert seconds 'list)
        (timer--repeat-delay timer) repeat)
  timer)

;;;###autoload
(defun timer-activate-when-idle (timer &optional triggered-p reuse-cell)
  "Schedule TIMER for this idle period unless already TRIGGERED-P.
If REUSE-CELL is supplied use it for the timer list entry."
  (unless (and (timer--function timer) (timer--time timer))
    (error "Timer needs a function and a time"))
  (cancel-timer timer)
  (when (and (not triggered-p) (current-idle-time)) (timer--idle-arm timer))
  (if reuse-cell
      (progn
        (setcar reuse-cell timer)
        (setcdr reuse-cell timer-idle-list)
        (setq timer-idle-list reuse-cell))
    (push timer timer-idle-list))
  nil)

;;;###autoload
(defun run-with-idle-timer (seconds repeat function &rest args)
  "Call FUNCTION with ARGS after SECONDS of idleness.
A non-nil REPEAT requests one call per idle period, after new command input."
  (let ((timer (timer-create)))
    (timer-set-function timer function args)
    (timer-set-idle-time timer seconds repeat)
    (timer-activate-when-idle timer)
    timer))

;;;###autoload
(defun run-with-timer (seconds repeat function &rest args)
  "Call FUNCTION with ARGS after SECONDS, optionally repeating every REPEAT seconds."
  (apply #'run-at-time seconds repeat function args))

;;;###autoload
(defun cancel-function-timers (function)
  "Cancel each scheduled timer whose function is FUNCTION."
  (dolist (timer (append timer-list (copy-sequence timer-idle-list)))
    (when (eq function (timer--function timer)) (cancel-timer timer))))

(defvar with-timeout-timers nil
  "Timers for the active dynamic timeout scopes.")

;;;###autoload
(defun with-timeout-suspend ()
  "Pause pending timeouts and return their remaining durations."
  (let ((now (current-time)) paused)
    (dolist (timer with-timeout-timers)
      (when (memq timer timer-list)
        (push (cons timer (time-subtract (timer--time timer) now)) paused)
        (cancel-timer timer)))
    paused))

;;;###autoload
(defun with-timeout-unsuspend (paused)
  "Resume timers paused by with-timeout-suspend."
  (let ((now (current-time)))
    (dolist (item paused)
      (timer-set-time (car item) (time-add now (cdr item)))
      (timer-activate (car item)))))

;;;###autoload
(defmacro with-timeout (spec &rest body)
  "Run BODY for up to the seconds in SPEC, then evaluate its remaining forms."
  (let ((tag (make-symbol "timeout")) (timer (make-symbol "timer")))
    `(let* ((,timer (run-at-time ,(car spec) nil #'throw ',tag nil))
            (with-timeout-timers (cons ,timer with-timeout-timers)))
       (unwind-protect
           (let ((result (catch ',tag (list (progn ,@body)))))
             (if result (car result) ,@(cdr spec)))
         (cancel-timer ,timer)))))

(provide 'timer)
;;; timer.el ends here
