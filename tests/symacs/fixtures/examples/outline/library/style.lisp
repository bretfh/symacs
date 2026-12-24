(in-package :outline-tools)

(defconstant +prefix-limit+ 32)

(defun heading-prefix (level)
  (make-string level :initial-element #\*))
