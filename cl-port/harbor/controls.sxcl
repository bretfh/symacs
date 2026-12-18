;;;; Bridge the literal data passed by Harbor's MENU-ROWS to its widgets.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :harbor/ui)

;; The editor supplies strings and closures directly. No graph lookups.
(defun value (text) text)
(defun as-handler (callback) callback)

;; We draw the separator as two strokes, independent of the font.
(defun rule (&rest props)
  (apply #'make-instance 'rule :glyph "-" props))
