;;; Load the LGE scene and UI in one generation. GPL-3.0-or-later
(load (expand-file-name "lge/library.el" sxcl-directory) nil t)
(defvar sxcl-lge-compiled nil)
(setq sxcl-lge-compiled (sxcl-lge-current-p))
(sxcl-lge-load (if sxcl-lge-compiled :bytecode :source))
