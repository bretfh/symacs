;;; terminal-tests.el --- Real batch stdin and dynamic CL prompt streams
;; SPDX-License-Identifier: GPL-3.0-or-later

(let* ((log (make-temp-file (expand-file-name "file-test/transcript-" (getenv "SXCL_BUILD_ROOT"))))
       (process-environment (cons (concat "SXCL_TEST_TRANSCRIPT=" log) process-environment)))
  (sxcl-check
   (equal (sxcl-eval-string
           "(defvar *hits* 0)
            (let ((*read-eval* t) (log (elisp:getenv \"SXCL_TEST_TRANSCRIPT\")))
              (unwind-protect
                  (progn
                    (dribble log)
                    (let ((form (read)))
                      (values *hits* (first form) (char= (char (second form) 4077) #\\λ)
                              (read t) (multiple-value-list (read-line))
                              (listen) (read-char-no-hang nil nil :finished))))
                (dribble)))")
          '(1 1 t 42 ("last" t) nil :finished)) 'pipe-input)
  (sxcl-check
   (equal (sxcl-eval-string
           "(with-open-file (in (elisp:getenv \"SXCL_TEST_TRANSCRIPT\"))
              (let ((line (read-line in)))
                (values (length line) (position #\\λ line) (read-line in) (read-line in)
                        (read-line in nil :end))))")
          '(4098 4095 "42" "last" :end)) 'pipe-transcript))
(sxcl-check
 (equal (sxcl-eval-string
         "(let* ((out (make-string-output-stream))
                 (*debug-io* (make-two-way-stream
                              (make-string-input-stream \"(+ 40 2)\") out)))
            (values (elisp:sxcl--replacement-arguments)
                    (and (search \"Replacement value\" (get-output-stream-string out)) t)))")
        '((42) t)) 'replacement-input)
(sxcl-check
 (equal (sxcl-eval-string
         "(let* ((out (make-string-output-stream))
                 (*query-io* (make-two-way-stream
                              (make-string-input-stream (format nil \"~%n~%yes~%  N ~%\"))
                              out)))
            (values (yes-or-no-p \"Proceed?\") (y-or-n-p \"Again?\")
                    (handler-case (yes-or-no-p) (end-of-file () :done))))")
        '(t nil :done)) 'query-retry)
(princ "Terminal reader, prompt streams and debugger input passed.\n")
