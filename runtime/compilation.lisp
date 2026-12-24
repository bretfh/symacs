;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl--input-key (inputs)
  ;; A change detector for local build inputs. Only load trusted artifacts.
  (let ((elisp:print-length nil) (elisp:print-level nil))
    (declare (special elisp:print-length elisp:print-level))
    (elisp:md5 (elisp:prin1-to-string inputs) nil nil 'elisp:utf-8-unix)))

(defun sxcl--file-key (path)
  (elisp:md5 (sxcl--file-input path) nil nil 'elisp:utf-8-unix))

(defun sxcl--compiler-key (&optional (modules sxcl-library))
  (sxcl--input-key
   (list elisp:emacs-version sxcl--file-version sxcl--vm-abi *features* *read-eval*
         (mapcar (lambda (name) (sxcl--file-key (sxcl--library-file name nil))) modules)
         (mapcar #'sxcl--file-key
                 (elisp:directory-files sxcl-directory t "^sxcl.*\\.el\\'")))))

(defvar sxcl-compilation-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-name map 'sxcl-compilation-map)
    (define-key map #E"\r" 'sxcl-visit-diagnostic)
    (define-key map #(elisp:return) 'sxcl-visit-diagnostic)
    (define-key map "q" 'quit-window)
    (define-key map #E"\e," 'sxcl-pop-definition)
    map))

(defun sxcl--diagnostic-row (text source &optional position)
  (let ((start (point)))
    (insert text #E"\n")
    (elisp:put-text-property start (point) 'sxcl-source-location
                             (cons source position))))

(defun sxcl--finish-diagnostics ()
  (goto-char (point-min))
  (forward-line 3)
  (set-buffer-modified-p nil))

(defun sxcl--compile-for-editor (file output)
  "Compile a saved source file and make each CL warning visitable."
  (let ((warnings nil) (source (elisp:expand-file-name file)))
    (multiple-value-bind (path warned failure)
        (handler-bind
            ((warning
              (lambda (condition)
                ;; The reader buffer is gone by the time a unit reports
                ;; forward calls. Other warnings still have a live origin.
                (let ((location
                       (if (typep condition 'sxcl-undefined-function-warning)
                           (sxcl--warning-location condition)
                         (when (second elisp:sxcl--origin)
                           (cons (second elisp:sxcl--origin) (third elisp:sxcl--origin))))))
                  (push (list (princ-to-string condition) (or (car location) source)
                              (or (cdr location) 1)) warnings))
                (when (find-restart 'muffle-warning condition) (muffle-warning condition)))))
          (compile-file source :output-file output))
      (let ((summary (elisp:format "Compiled %s%s" (namestring path)
                                   (cond (failure " (warnings, failure-p true)")
                                         (warned " (style warnings)") (t ""))))
            (buffer "*SXCL Compilation*") (inhibit-read-only t))
        (declare (special inhibit-read-only))
        (when (or warnings (get-buffer buffer))
          (when warnings (switch-to-buffer buffer))
          (with-current-buffer buffer
            (use-local-map sxcl-compilation-map)
            (setq major-mode 'sxcl-compilation-mode mode-name "SXCL Compilation"
                  buffer-read-only t)
            (erase-buffer)
            (insert summary #E"\nRET source   q quit\n\n")
            (dolist (row (nreverse warnings)) (apply #'sxcl--diagnostic-row row))
            (sxcl--finish-diagnostics)))
        (message "%s" summary)
        (namestring path)))))

(defun sxcl--visit-source (source &optional position)
  ;; Unit visits keep point, including a place restored by find-file.
  ;; Search hits, definitions and diagnostics have an explicit position.
  (let ((where (point-marker)) (live (elisp:get-file-buffer source)))
    (push where sxcl-definition-history)
    (switch-to-buffer (or live (find-file-noselect source)))
    (unless (or live (eq major-mode 'sxcl-mode)) (sxcl-mode))
    (when position (goto-char position))))

(defun sxcl-visit-diagnostic ()
  "Visit the source of the compiler message at point."
  (interactive)
  (let ((location (elisp:get-text-property (point) 'sxcl-source-location)))
    (unless location (error "No source location here"))
    (sxcl--visit-source (car location) (cdr location))))
