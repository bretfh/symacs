(in-package :outline-tools)

(defun heading-level ()
  (save-excursion
    (beginning-of-line)
    (when (elisp:looking-at #E"^\\(\\*+\\)[ \t]")
      (- (elisp:match-end 1) (elisp:match-beginning 1)))))

(defmacro with-heading ((level) &body body)
  `(let ((,level (heading-level)))
     (unless ,level (error "Move to a heading first"))
     (save-excursion (beginning-of-line) ,@body)))

(define-compiler-macro heading-prefix (&whole call level)
  (if (and (integerp level) (<= 0 level +prefix-limit+))
      (heading-prefix level)
    call))
