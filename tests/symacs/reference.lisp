;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Read the same source as SXCL. Keep both SBCL evaluation modes visible.
(with-open-file (input "tests/symacs/cases.lisp")
  (let ((end (gensym)) (*print-case* :downcase))
    (loop for form = (read input nil end)
          until (eq form end)
          do (let ((value (eval form)))
               #+sbcl
               (let* ((sb-ext:*evaluator-mode* :interpret)
                      (interpreted (eval form)))
                 (unless (equal value interpreted)
                   (unless (and (equal form '(funcall ((lambda (a &optional (b (lambda () a)))
                                                       (setq a 23) b) 4)))
                                (eql value 4) (eql interpreted 23))
                     (error "New SBCL compiler/interpreter difference for ~S" form))
                   (format *error-output*
                           "SBCL optional capture differs: compiled ~S, interpreted ~S~%"
                           value interpreted))
                 (setq value interpreted))
               (prin1 value)
               (terpri)))))
