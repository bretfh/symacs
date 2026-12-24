;;; SPDX-License-Identifier: GPL-3.0-or-later
(defun sxcl-native-workspace ()
  "Open the example buffer and show the example's live values on first use."
  (interactive)
  ;; Never automatically run code in an existing user-edited scratch buffer.
  (let ((new (not (get-buffer "*SXCL Example*"))))
    (sxcl-example)
    (when new (sxcl-eval-other-window))))
