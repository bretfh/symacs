;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package #:symacs-client)

(defun send (self op &rest args)
  (when (and (editor self) (not (closed self)))
    (let ((stream (uiop:process-info-input (editor self))))
      (format stream "~A~{ ~A~}~%" op args)
      (finish-output stream))))

(defun receive (self)
  (let* ((packet (json:parse (incoming self))) (kind (aref packet 1)) (body (aref packet 2)))
    (unless (eql 1 (aref packet 0)) (error "Unsupported Symacs display version"))
    (cond ((equal kind "copy") (setf (ui:clipboard self) body))
          ((equal kind "paste")
           (let ((text (or (ui:clipboard self) "")))
             (send self "paste" body (json:stringify (if (< (length text) 1048576) text "")))))
          ((and (integerp kind) (> kind (revision self)))
           (reconcile self (decode body))
           (setf (revision self) kind))
          (t (error "Unexpected display sequence ~S" kind)))))

(defun drain (self)
  ;; Never wait for a newline on the UI thread. Bound work on a large redisplay.
  (let ((stream (uiop:process-info-output (editor self))) (buf (incoming self)))
    (loop repeat 131072 for c = (read-char-no-hang stream nil :eof) while c do
      (cond ((eq c :eof) (setf (closed self) t) (ui:quit self) (return))
            ((char= c #\Newline) (receive self) (setf (fill-pointer buf) 0))
            ((>= (length buf) (* 16 1024 1024)) (error "Symacs display exceeded 16 MiB"))
            (t (vector-push-extend c buf))))))
