;;;; strings.lisp --- CL character and string operations over editor storage
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Character comparison and naming adapted from Miser at bd780c8.
;;;; See MISER-LICENSE.

(defconstant char-code-limit #x110000)

(defun char-int (character) (char-code character))

(defun char-name (character)
  (let ((code (char-code character)))
    (or (second (assoc code sxcl--character-names))
        (when (or (< code 32) (<= 127 code 159))
          (elisp:format "U+%02X" code)))))

(defun name-char (name)
  (sxcl--named-character (sxcl--sequence-value (string name))))

(defun digit-char (weight &optional (radix 10))
  (check-type radix (integer 2 36))
  (check-type weight (integer 0))
  (and (< weight radix) (code-char (+ weight (if (< weight 10) 48 55)))))

(defun upper-case-p (char) (not (char= char (char-downcase char))))
(defun lower-case-p (char) (not (char= char (char-upcase char))))
(defun both-case-p (char) (or (upper-case-p char) (lower-case-p char)))
(defun alpha-char-p (char)
  (or (both-case-p char) (memq (char-code char) '(170 181 186 223 255))))
(defun alphanumericp (char) (or (alpha-char-p char) (and (digit-char-p char) t)))
(defun graphic-char-p (char)
  (let ((code (char-code char))) (or (<= 32 code 126) (> code 159))))

(defun sxcl--character-key (char fold)
  (char-code (if fold (char-upcase char) char)))

(defun sxcl--compare-chars (test first rest fold)
  (let* ((key (sxcl--character-key first fold)) (seen (list key)))
    (dolist (next rest t)
      (let ((code (sxcl--character-key next fold)))
        (if test
            (unless (funcall test key code) (return nil))
          (if (member code seen) (return nil) (push code seen)))
        (setq key code)))))

(defun char/= (first &rest rest) (sxcl--compare-chars nil first rest nil))
(defun char<= (first &rest rest) (sxcl--compare-chars #'<= first rest nil))
(defun char>= (first &rest rest) (sxcl--compare-chars #'>= first rest nil))
(defun char-not-equal (first &rest rest) (sxcl--compare-chars nil first rest t))
(defun char-lessp (first &rest rest) (sxcl--compare-chars #'< first rest t))
(defun char-greaterp (first &rest rest) (sxcl--compare-chars #'> first rest t))
(defun char-not-greaterp (first &rest rest) (sxcl--compare-chars #'<= first rest t))
(defun char-not-lessp (first &rest rest) (sxcl--compare-chars #'>= first rest t))

(defun make-string (size &key (initial-element #\Space supplied) (element-type 'character))
  (when (and (null element-type) (eql size 0) (not supplied))
    (return-from make-string (make-array 0 :element-type nil)))
  (check-type size (integer 0))
  (check-type initial-element character)
  (unless (and (subtypep element-type 'character) (typep initial-element element-type))
    (error 'type-error :datum initial-element :expected-type element-type))
  (elisp:make-string size initial-element))

;; The required index is in the first original string, even after a
;; nonzero START1. Work in character indices for displaced strings too.
(defun sxcl--string-order (test fold x y &key (start1 0) end1 (start2 0) end2)
  (let* ((a (string x)) (b (string y))
         (stop1 (sxcl--sequence-end a start1 end1))
         (stop2 (sxcl--sequence-end b start2 end2))
         (i start1) (j start2))
    (loop
      (let ((order (cond ((= i stop1) (if (= j stop2) 0 -1))
                         ((= j stop2) 1)
                         (t (- (sxcl--character-key (char a i) fold)
                               (sxcl--character-key (char b j) fold))))))
        (when (or (/= order 0) (= i stop1) (= j stop2))
          (return (and (funcall test order 0) i))))
      (incf i)
      (incf j))))

(defun string/= (x y &rest args) (apply #'sxcl--string-order #'/= nil x y args))
(defun string< (x y &rest args) (apply #'sxcl--string-order #'< nil x y args))
(defun string> (x y &rest args) (apply #'sxcl--string-order #'> nil x y args))
(defun string<= (x y &rest args) (apply #'sxcl--string-order #'<= nil x y args))
(defun string>= (x y &rest args) (apply #'sxcl--string-order #'>= nil x y args))
(defun string-equal (x y &rest args) (and (apply #'sxcl--string-order #'= t x y args) t))
(defun string-not-equal (x y &rest args) (apply #'sxcl--string-order #'/= t x y args))
(defun string-lessp (x y &rest args) (apply #'sxcl--string-order #'< t x y args))
(defun string-greaterp (x y &rest args) (apply #'sxcl--string-order #'> t x y args))
(defun string-not-greaterp (x y &rest args) (apply #'sxcl--string-order #'<= t x y args))
(defun string-not-lessp (x y &rest args) (apply #'sxcl--string-order #'>= t x y args))

(defun sxcl--string-case (kind source destructive start end)
  (when destructive (check-type source string))
  (let* ((text (if destructive source (copy-seq (string source))))
         (limit (sxcl--sequence-end text start end)) (inside nil))
    (while (< start limit)
      (let* ((ch (char text start))
             (next (case kind
                     (:up (char-upcase ch))
                     (:down (char-downcase ch))
                     (:capitalize (if inside (char-downcase ch) (char-upcase ch))))))
        (when (eq kind :capitalize) (setq inside (alphanumericp ch)))
        (unless (char= ch next) (setf (char text start) next)))
      (incf start))
    text))

(defun string-upcase (string &key (start 0) end) (sxcl--string-case :up string nil start end))
(defun string-downcase (string &key (start 0) end) (sxcl--string-case :down string nil start end))
(defun string-capitalize (string &key (start 0) end) (sxcl--string-case :capitalize string nil start end))
(defun nstring-upcase (string &key (start 0) end) (sxcl--string-case :up string t start end))
(defun nstring-downcase (string &key (start 0) end) (sxcl--string-case :down string t start end))
(defun nstring-capitalize (string &key (start 0) end) (sxcl--string-case :capitalize string t start end))
