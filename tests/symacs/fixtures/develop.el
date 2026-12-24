;;; SPDX-License-Identifier: GPL-3.0-or-later
(defvar sxcl--editor-generation nil)

(defun sxcl--editor-boot-files (directory)
  "Check the entire published editor before loading the first module.
The Common Lisp reader and compiler may themselves be broken on disk."
  (let* ((manifest (expand-file-name "system.units" directory))
         (data (read-from-string (sxcl--file-input manifest)))
         (records (cdar data))
         (entries records)
         paths)
    (unless (and (eq (caar data) :sxcl-system-2)
                 (= (length records) (length sxcl-library)))
      (error "Incomplete editor manifest %s" manifest))
    (dolist (module sxcl-library)
      (let* ((entry (pop entries))
             (name (concat module ".sxclc"))
             (target (expand-file-name name directory))
             (digest (plist-get entry :digest))
             (actual (and (plist-get entry :editor)
                          (equal module (plist-get entry :name))
                          (equal name (plist-get entry :artifact))
                          (stringp digest)
                          (sxcl--verified-unit target digest))))
        (unless actual
          (error "Invalid Symacs unit %s. Use --source and M-x symacs-develop to rebuild" target))
        (push (cons actual target) paths)))
    (setq sxcl--editor-generation (cons directory records))
    (nreverse paths)))

(defun sxcl--develop ()
  "Resume the published editor project, or build it on the first visit."
  (if sxcl--editor-generation
      (let ((project (file-truename (expand-file-name "symacs.sxcl-project" sxcl-directory))))
        (sxcl--project-activate project (car sxcl--editor-generation) nil t t
                                (cdr sxcl--editor-generation))
        (setq sxcl--editor-generation nil))
    (symacs-develop)))
