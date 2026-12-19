;;; sxcl-fringe.el --- Named bitmaps for display specifications
;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar sxcl-fringe-next-id 1)
(defvar sxcl-left-fringe-width 0 "Pixels reserved for left-fringe overlays.")

(defun define-fringe-bitmap (bitmap bits &optional height width align)
  "Define BITMAP from integer rows in BITS, most significant pixel first."
  (unless (symbolp bitmap) (signal 'wrong-type-argument (list 'symbolp bitmap)))
  (unless (or (stringp bits) (vectorp bits)) (error "Expected bitmap rows"))
  (let ((width (or width 8))
        (height (or height (length bits)))
        (place (or (if (consp align) (car align) align) 'center)))
    (unless (and (integerp width) (<= 1 width) (<= width 16))
      (signal 'args-out-of-range (list width "Width must be from 1 to 16")))
    (unless (and (integerp height) (>= height 0)) (error "Bad bitmap height"))
    (unless (memq place '(top center bottom)) (error "Bad align argument"))
    (let ((rows (vconcat bits)))
      (dotimes (i (length rows))
        (let ((row (aref rows i)))
          (unless (or (integerp row) (characterp row)) (error "Bad bitmap row"))
          (aset rows i (if (integerp row) row (char-to-int row)))))
      (unless (get bitmap 'fringe)
        (put bitmap 'fringe sxcl-fringe-next-id)
        (setq sxcl-fringe-next-id (1+ sxcl-fringe-next-id)))
      (put bitmap 'sxcl-fringe (vector rows height width place (and (consp align) (cadr align)))))
    bitmap))

(defun fringe-bitmap-p (bitmap)
  "Return the number of the registered BITMAP, or nil."
  (and (symbolp bitmap) (get bitmap 'fringe)))

(defun destroy-fringe-bitmap (bitmap)
  "Remove the current definition of BITMAP."
  (remprop bitmap 'sxcl-fringe)
  (remprop bitmap 'fringe)
  nil)

(provide 'sxcl-fringe)
