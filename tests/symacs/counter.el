;;; counter.el --- A command with private state. SPDX-License-Identifier: GPL-3.0-or-later
(require 'sxcl)

(defalias 'sxcl-counter
  (sxcl (let ((n 0))
          (lambda (delta)
            "Add the prefix argument to the running count."
            (interactive "p")
            (setq n (+ n delta))
            (message "Count is %d" n)
            n))))
