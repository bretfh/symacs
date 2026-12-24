;;; A disposable, editable copy of the examples. GPL-3.0-or-later
(switch-to-buffer (generate-new-buffer "*SXCL Tour*"))
(setq default-directory sxcl-directory)
(insert-file-contents (expand-file-name "tour.lisp" sxcl-directory))
(sxcl-mode)
(set-buffer-modified-p nil)
(goto-char (point-min))
(search-forward "(current-buffer)))")
(sxcl-eval-other-window)
