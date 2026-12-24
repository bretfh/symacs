;;; lexical-autoload.el --- Force collection during a macro autoload
;; SPDX-License-Identifier: GPL-3.0-or-later
(garbage-collect)
(defmacro sxcl-lex-autoloaded (value)
  (list '+ value 22))
