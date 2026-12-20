;;; terminal-tests.el --- Real batch stdin and dynamic CL prompt streams
;; SPDX-License-Identifier: GPL-3.0-or-later

(sxcl-check
 (equal (sxcl-eval-string
         "(defvar *hits* 0)
          (let ((*read-eval* t))
            (let ((form (read)))
              (values *hits* (first form) (char= (char (second form) 4077) #\\λ)
                      (read t) (multiple-value-list (read-line))
                      (listen) (read-char-no-hang nil nil :finished))))")
        '(1 1 t 42 ("last" t) nil :finished)) 'pipe-input)
(sxcl-check
 (equal (sxcl-eval-string
         "(let* ((out (make-string-output-stream))
                 (*debug-io* (make-two-way-stream
                              (make-string-input-stream \"(+ 40 2)\") out)))
            (values (sxcl--replacement-arguments)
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
