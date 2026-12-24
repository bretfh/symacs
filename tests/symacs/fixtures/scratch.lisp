;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defun elisp:sxcl-example ()
  "Open the editable counter example separately from scratch."
  (interactive)
  (switch-to-buffer (elisp:get-buffer-create "*SXCL Example*"))
  (unless (eq elisp:major-mode 'elisp:sxcl-mode) (elisp:sxcl-mode))
  (elisp:sxcl--insert-example))

(defun elisp:sxcl--insert-example ()
  (when (= (elisp:buffer-size) 0)
    (insert #E";; SXCL   |   C-j prints values   C-x C-e echoes   C-M-x defines\n"
            #E";; C-c C-k evaluates this buffer.  A prefix compiles each form.\n"
            #E";; C-c C-i inspects the preceding form.  M-. visits source.\n"
            #E";; C-c C-d debugs a definition. C-c C-b debugs this buffer.\n"
            #E";; Edit n below, then C-c C-e.  C-x o visits the values.\n\n"
            #E"(defvar *count* 0)\n\n"
            #E"(defun count-up (&optional (step 1))\n"
            #E"  \"Advance a buffer-independent counter by STEP.\"\n"
            #E"  (interactive \"p\")\n"
            #E"  (message \"Count is %d\" (incf *count* step)))\n\n"
            #E"(let ((n 6))\n"
            "  (values (* n 7) (/ n 4) (current-buffer)))")
    (elisp:set-buffer-modified-p nil)))
