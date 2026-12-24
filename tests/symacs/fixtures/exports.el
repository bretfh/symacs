;;; SPDX-License-Identifier: GPL-3.0-or-later
(dolist (sym '(sxcl-asd-units sxcl-build-asd sxcl-load-asd sxcl-build-system sxcl-load-system sxcl-build-project sxcl-open-project sxcl-switch-project
               sxcl-rebuild-project sxcl-save-and-rebuild-project sxcl-reload-project sxcl-project-status
               sxcl-project-error sxcl-project-find-definition sxcl-project-run-command))
  (sxcl--export-as sxcl--editor (symbol-name sym) sym))
