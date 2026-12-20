;;; preload.el --- Build a populated heap before the first editor session
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This runs under -nd: only primitives are available until loadup.
(setq source-lisp (concat (getenv "SOURCE_TREE_ROOT") "/lisp/"))
(load (concat source-lisp "loadup.el"))
;; Startup installs autoloads later, on the other side of the dump.
(require 'cl-macs)
(require 'bytecomp)
(let ((sxcl--saving-image t))
  (load (expand-file-name "sxcl.el" (getenv "SXCL_LIBRARY")) nil t))
(unless sxcl-compiled-library (error "Expected a compiled SXCL runtime"))
(when (getenv "SXCL_PRELOAD_FILE")
  (sxcl-load-file (getenv "SXCL_PRELOAD_FILE") t))
(setq command-line-processed nil)
(dump-emacs nil (getenv "SXCL_WORLD"))
(kill-emacs)
