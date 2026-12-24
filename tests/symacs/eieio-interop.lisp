;;;; An EIEIO object and an SXCL instance may even share a class name.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defclass elisp:sxcl-file ()
  ((peer :initarg :peer) (edits :initform 0)))

(defun elisp:sxcl-pair (file)
  (make-instance 'elisp:sxcl-file :peer file))

(defmethod elisp:sxcl-edit ((file elisp:record))
  ;; Let EIEIO enforce the slot's type and run its own dispatch.
  (elisp:eieio-oset file 'elisp:edits (1+ (elisp:slot-value file 'elisp:edits)))
  (elisp:sxcl-summary file))

(defmethod elisp:sxcl-edit ((file elisp:sxcl-file))
  (incf (slot-value file 'edits))
  (list (slot-value file 'edits) (elisp:sxcl-edit (slot-value file 'peer))))
