;;; sxcl-files.el --- Local filesystem operations for SXCL streams
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl--file-coding ()
  ;; Batch and GUI readers must decode the same characters.
  (unless (find-coding-system 'utf-8)
    (load (expand-file-name "unicode.el" sxcl-directory) nil t))
  'utf-8-unix)

(defun sxcl--file-input (name &optional binary)
  (let ((coding-system-for-read (if binary 'binary (sxcl--file-coding))))
    (with-temp-buffer
      (insert-file-contents name)
      (buffer-substring-no-properties (point-min) (point-max)))))

(defun sxcl--file-output (name text mode &optional binary)
  ;; Stage replacements beside their destination. For a new file, link
  ;; without replacement so a competing creator wins even at close time.
  (let ((coding-system-for-write (if binary 'binary (sxcl--file-coding)))
        (write-region-annotate-functions nil))
    (with-temp-buffer
      (insert text)
      (if (eq mode :append)
          (write-region (point-min) (point-max) name t 'silent)
        (let ((temp (make-temp-file (expand-file-name ".sxcl-" (file-name-directory name)))))
          (unwind-protect
              (progn
                (write-region (point-min) (point-max) temp nil 'silent)
                (if (eq mode :create)
                    (add-name-to-file temp name)
                  (let ((modes (file-modes name)))
                    (when modes (set-file-modes temp (logand modes 511))))
                  (rename-file temp name t)
                  (setq temp nil)))
            (when temp (delete-file temp))))))))

(provide 'sxcl-files)
