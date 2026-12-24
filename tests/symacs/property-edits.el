;;; property-edits.el --- Edit a GNU search result from SXCL  -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'sxcl)
(require 'cl-lib)
(require 'text-property-search)

(cl-defstruct sxcl-property-label (name 'draft :read-only t) score)

(defun sxcl-score-search (minimum)
  "Return a predicate that accepts scores at least MINIMUM."
  (sxcl (lambda (ignored score)
          (declare (ignore ignored))
          (and (numberp score) (>= score minimum)))))

(sxcl-defun sxcl-replace-match (match replacement)
  "Replace MATCH at point. Return the updated match and its old end."
  (let ((start (elisp:prop-match-beginning match))
        (old-end (elisp:prop-match-end match)))
    (goto-char start)
    (delete-region start old-end)
    (insert replacement)
    (setf (elisp:prop-match-end match) (point))
    (values match old-end)))

(defun sxcl-property-edit-demo ()
  "Pass a predicate to GNU Elisp and update its result in SXCL."
  (with-temp-buffer
    (insert "one two three")
    (put-text-property 1 4 'score 1)
    (put-text-property 5 8 'score 3)
    (goto-char (point-min))
    (let* ((accept (sxcl-score-search 2))
           (match (text-property-search-forward 'score nil accept))
           (tail (point-max-marker)))
      (buffer-enable-undo)
      (undo-boundary)
      (garbage-collect)
      (let* ((reply (sxcl (multiple-value-list (sxcl-replace-match match "second"))))
             (edited (list (eq match (car reply)) (cadr reply)
                           (prop-match-end match) (marker-position tail)
                           (buffer-substring-no-properties (point-min) (point-max)))))
        (undo-start)
        (undo-more 1)
        (goto-char (point-min))
        (list edited
              (prop-match-end (text-property-search-forward 'score nil accept))
              (buffer-substring-no-properties (point-min) (point-max)))))))

(defun sxcl-test-property-edit ()
  ;; Define and update an accessor in the same compilation unit. Both
  ;; the type check and the read-only decision belong to Elisp.
  (let ((label (make-sxcl-property-label)))
    (sxcl (setf (elisp:sxcl-property-label-score label) (/ 9 2)))
    (unless (and (equal (sxcl-property-label-score label) 9/2)
                 (condition-case nil
                     (progn (sxcl (setf (elisp:prop-match-end label) 9)) nil)
                   (wrong-type-argument t))
                 (condition-case nil
                     (progn
                       (eval '(sxcl (setf (elisp:sxcl-property-label-name label) :changed))
                             (list (cons 'label label))) nil)
                   (error t))
                 (eq (sxcl-property-label-name label) 'draft)
                 (equal (sxcl-property-label-score label) 9/2))
      (error "Unexpected update of label %S" label)))
  (let ((result (sxcl-property-edit-demo)))
    (unless (equal result '((t 8 11 17 "one second three") 8 "one two three"))
      (error "Unexpected property edit %S" result))
    (prin1 result)
    (terpri))
  ;; The address and the increment both have effects. The address has
  ;; to run just once and before the increment in both execution paths.
  (let ((m (make-prop-match :beginning 1 :end 4)) (order nil))
    (sxcl (incf (elisp:prop-match-end (progn (push :address order) m))
                (progn (push :delta order) 2))
          (rotatef (elisp:prop-match-beginning m) (elisp:prop-match-end m)))
    (unless (equal (list order (prop-match-beginning m) (prop-match-end m))
                   '((:delta :address) 6 1))
      (error "Bad structure update %S %S" order m))))
