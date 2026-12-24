;;; Test-only sources for historical compiler and editing cases.
;; SPDX-License-Identifier: GPL-3.0-or-later
(let ((*package* sxcl--runtime) (base (file-name-directory load-file-name)))
  (load (expand-file-name "publication.el" base) nil t)
  (dolist (unit '("systems" "uiop" "asdf" "projects" "editor" "headings" "scratch"))
    (sxcl-load-file (expand-file-name (concat unit ".lisp") base)))
  (load (expand-file-name "exports.el" base) nil t)
  (load (expand-file-name "scratch.el" base) nil t))
