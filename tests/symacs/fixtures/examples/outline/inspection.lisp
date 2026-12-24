(in-package :outline-tools)

;; Keep the standard editable slots. Read the outline again on each
;; refresh without moving point in the original buffer.
(defmethod sxcl-inspection-fields ((item heading))
  (let* ((where (heading-location item))
         (source (and (elisp:markerp where) (marker-buffer where))))
    (append
     (if source
         (with-current-buffer source
           (save-excursion
             (save-restriction
               (widen)
               (goto-char where)
               (beginning-of-line)
               (let ((level (heading-level)))
                 (if level
                     (list (list "Heading" (buffer-substring (+ (point) level 1)
                                                            (progn (end-of-line) (point))))
                           (list "Current level" level))
                   (list (list "Heading" :removed)))))))
       (list (list "Heading" :detached)))
     (call-next-method))))
