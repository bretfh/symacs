;;; Load the Harbor tree from a single generation. GPL-3.0-or-later
(load (expand-file-name "harbor/library.el" sxcl-directory) nil t)
(defvar sxcl-harbor-compiled nil)
(setq sxcl-harbor-compiled (sxcl-harbor-current-p))
(sxcl-harbor-load (if sxcl-harbor-compiled :bytecode :source))
