;;; edmacro.el --- Parse GNU key descriptions with the native keyboard reader
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun edmacro-parse-keys (string &optional _need-vector)
  "Return the keys described by STRING as a vector."
  (read-kbd-macro string t))

(provide 'edmacro)
