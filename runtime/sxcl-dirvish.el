;;; sxcl-dirvish.el --- Start with the supported single-pane layout
;; SPDX-License-Identifier: GPL-3.0-or-later

(sxcl--prepare-extension)
(require 'dirvish)
(setq dirvish-attributes nil
      dirvish-mode-line-format nil
      dirvish-header-line-format nil
      dirvish-preview-dispatchers nil
      dirvish-default-layout nil)

;; A direct Dirvish visit uses Dired internally. Limit its takeover to
;; this visit unless the user has already requested a global override.
(defun sxcl--dirvish-visit (visit &rest args)
  (if dirvish-override-dired-mode
      (apply visit args)
    (unwind-protect
        (progn (dirvish-override-dired-mode 1) (apply visit args))
      (dirvish-override-dired-mode -1))))

(advice-add 'dirvish--try-reuse :around #'sxcl--dirvish-visit)
(provide 'sxcl-dirvish)
