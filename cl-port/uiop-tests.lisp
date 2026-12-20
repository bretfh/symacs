;;;; Portable UTF-8 subprocess cases. SPDX-License-Identifier: GPL-3.0-or-later
(in-package :cl-user)
(defun sxcl-test-programs ()
  (assert (equal (multiple-value-list
                  (uiop:run-program '("printf" "%s/%s" "hé 東 $*'" "") :output :string))
                 '("hé 東 $*'/" nil 0)))
  (assert (equal (multiple-value-list
                  (uiop:run-program "printf good; printf bad >&2; exit 7"
                                    :ignore-error-status t :output :line :error-output :string))
                 '("good" "bad" 7)))
  (assert (equal (multiple-value-list
                  (uiop:run-program "printf one; printf two >&2"
                                    :output :string :error-output :output))
                 '("onetwo" nil 0)))
  (assert (= 13 (handler-case (uiop:run-program '("sh" "-c" "exit 13"))
                  (uiop:subprocess-error (c) (uiop:subprocess-error-code c)))))
  (assert (equal (uiop:run-program '("pwd") :directory #p"/tmp/" :output :line) "/tmp"))
  (assert (equal (uiop:run-program "printf 'a\\nb\\n'" :output :lines) '("a" "b")))
  (assert (equal (uiop:run-program "printf 'a\\nb\\n'" :output '(:line :at 1)) "b"))
  (assert (equal (uiop:run-program "printf '42\\n'" :output '(:string :stripped t)) "42"))
  (assert (equal (uiop:run-program '("printf" "1 nil (2 3)") :output :forms) '(1 nil (2 3))))
  (assert (= 42 (uiop:run-program '("printf" "41") :output (lambda (s) (1+ (read s))))))
  (assert (equal (uiop:run-program '("cat") :input (make-string-input-stream "alpha")
                                   :output :string) "alpha"))
  ;; Close the write side, drain both pipes, and wait twice. The reader
  ;; must be able to refill a form while the child is still alive.
  (let* ((p (uiop:launch-program '("cat") :input :stream :output :stream :error-output :stream))
         (in (uiop:process-info-input p)) (out (uiop:process-info-output p)))
    (unwind-protect
         (progn
           (assert (integerp (uiop:process-info-pid p)))
           (assert (uiop:process-alive-p p))
           (assert (not (listen out)))
           (write-line "(40 2)" in)
           (finish-output in)
           (assert (= 42 (apply #'+ (read out))))
           (write-line "last" in)
           (close in)
           (assert (equal "last" (read-line out)))
           (assert (eq :end (read-char out nil :end)))
           (assert (zerop (uiop:wait-process p)))
           (assert (zerop (uiop:wait-process p)))
           (assert (not (uiop:process-alive-p p))))
      (uiop:close-streams p)))
  ;; The first line exceeds a pipe buffer. The second has no newline.
  (let* ((p (uiop:launch-program '("sh" "-c" "printf '%131072s\\nlast' x") :output :stream))
         (out (uiop:process-info-output p)))
    (unwind-protect
         (progn
           (multiple-value-bind (line missing) (read-line out)
             (assert (and (= 131072 (length line)) (char= #\x (char line 131071))
                          (not missing))))
           (assert (equal (multiple-value-list (read-line out)) '("last" t)))
           (assert (eq :done (read-line out nil :done)))
           (assert (zerop (uiop:wait-process p))))
      (uiop:close-streams p)))
  ;; Backpressure on stderr while the parent is filling stdin.
  (let ((payload (make-string 131072 :initial-element #\x)))
    (multiple-value-bind (text errors code)
        (uiop:run-program '("sh" "-c" "printf '%131072s' x >&2; cat")
                          :input (make-string-input-stream payload)
                          :output :string :error-output :string)
      (assert (and (zerop code) (equal text payload) (= 131072 (length errors))))))
  t)
