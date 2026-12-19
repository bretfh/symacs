;;; sxcl-dired.el --- Directory visits through GNU Dired
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun window-display-table (&optional window)
  "Return the native display table selected for WINDOW."
  (specifier-instance current-display-table (or window (selected-window))))
(defvar standard-display-table nil)
(defvar buffer-display-table nil)
(make-variable-buffer-local 'buffer-display-table)

(defun next-read-file-uses-dialog-p ()
  "Report the dialog selection used by `read-file-name-1'."
  (should-use-dialog-box-p))

(defun format-message (format-string &rest arguments)
  "Format a message using SXEmacs's literal quotation marks."
  (apply 'format format-string arguments))

(defun time-equal-p (a b)
  "Compare times A and B, including subsecond parts of list timestamps."
  (if (and (consp a) (consp (cdr a)) (consp b) (consp (cdr b)))
      (and (= (car a) (car b)) (= (cadr a) (cadr b))
           (= (or (nth 2 a) 0) (or (nth 2 b) 0))
           (= (or (nth 3 a) 0) (or (nth 3 b) 0)))
    (= (float-time a) (float-time b))))

(defun make-progress-reporter (message &optional min max current min-change min-time)
  "Report a range of progress from MIN to MAX in the echo area."
  (let ((reporter (vector message min max (or min-change 1) min-time nil nil)))
    (progress-reporter-update reporter (or current min 0))
    reporter))

(defun progress-reporter-update (reporter &optional value suffix)
  "Report VALUE when the change and elapsed time warrant an update."
  (let* ((min (aref reporter 1))
         (max (aref reporter 2))
         (last (aref reporter 5))
         (now (float-time))
         (value (or value (1+ (or last 0)))))
    (when (or (not last)
              (and (>= (abs (- value last)) (aref reporter 3))
                   (>= (- now (aref reporter 6)) (or (aref reporter 4) 0.1))))
      (aset reporter 5 value)
      (aset reporter 6 now)
      (message "%s...%s%s" (aref reporter 0)
               (if (and min max (/= min max))
                   (format "%d%%" (/ (* 100 (- value min)) (- max min)))
                 "")
               (or suffix "")))))

(defun progress-reporter-done (reporter)
  "Report the completion of REPORTER."
  (message "%s...done" (aref reporter 0)))

(defun sxcl-dired--editable-extents ()
  ;; WDired annotates the character *after* each name with 'end-name.
  ;; SXEmacs text extents otherwise include insertions at their start,
  ;; causing an appended suffix to become part of this boundary.
  (with-silent-modifications
    (put-text-property (point-min) (point-max) 'start-open t)))

(add-hook 'wdired-mode-hook 'sxcl-dired--editable-extents)

(defconst sxcl-dired-directory
  (expand-file-name "gnu-dired" (or (getenv "SXCL_BUILD_ROOT")
                                   (expand-file-name ".build" sxcl-directory))))

(when (file-readable-p (expand-file-name "dired.el" sxcl-dired-directory))
  ;; Keep the host's own libraries first.  Only selected GNU source files
  ;; live here.  Never add the user's GNU bytecode tree to load-path.
  (add-to-list 'load-path sxcl-dired-directory t)
  (eval-after-load "cl-lib" '(require 'macroexp))
  (eval-after-load "rx" '(require 'macroexp))
  (autoload 'rx "rx" nil nil 'macro)
  (autoload 'rx-define "rx" nil nil 'macro)
  (autoload 'cl-defmethod "cl-generic" nil nil 'macro)
  (autoload 'add-function "nadvice" nil nil 'macro)
  (autoload 'remove-function "nadvice" nil nil 'macro)
  (autoload 'define-advice "nadvice" nil nil 'macro)
  (autoload 'advice-add "nadvice")
  (autoload 'advice-remove "nadvice")
  (autoload 'dired "dired" nil t)
  (autoload 'dired-noselect "dired")
  (autoload 'dired-other-window "dired" nil t)
  (autoload 'dired-jump "dired" nil t)
  (autoload 'dired-jump-other-window "dired" nil t)
  (autoload 'wdired-change-to-wdired-mode "wdired" nil t)
  (eval-after-load "dired"
    '(progn
       (require 'dired-aux)
       (sxcl-load-file (expand-file-name "directory.sxcl" sxcl-directory)
                       sxcl-compiled-library)
       ;; SXEmacs binds C-x C-q to toggle-read-only.  GNU Dired remaps
       ;; read-only-mode, so give that command its usual Dired binding.
       (define-key dired-mode-map "\C-x\C-q" 'dired-toggle-read-only)))
  (global-set-key "\C-xd" 'dired)
  (global-set-key "\C-x4d" 'dired-other-window)
  (global-set-key "\C-x\C-j" 'dired-jump))

(provide 'sxcl-dired)
