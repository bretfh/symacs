;;; Inspect the live editor with Studio's ui_inspect function.
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun studio-log (format-string &rest fields)
  (princ (concat (apply #'format format-string fields) "\n") 'external-debugging-output))

(defun studio-error (err &optional context cmd)
  (studio-log "FAIL %S %S" cmd err)
  (command-error-default-function err context cmd))
(setq command-error-function 'studio-error)

;; Studio's SDL host cannot own this Wayland surface. Run its inspector
;; in the editor's image, with the LGE channel UI package and plist output.
(with-temp-buffer
  (let ((*package* sxcl--runtime))
    (insert-file-contents (expand-file-name "native/application/tools.lisp" (getenv "STUDIO_ROOT")))
    (goto-char (point-min))
    (search-forward "(defun describe-ui ")
    (beginning-of-line)
    (let* ((start (point))
           (source (buffer-substring start (progn (search-forward "(defun pixels ") (line-beginning-position)))))
      (sxcl-eval-string
       (concat "(defparameter *scene-name* \"Symacs\") "
               (replace-regexp-in-string
                "(object " "(list "
                (replace-regexp-in-string "a:" "lisp-graphics/ui/runtime:" source t t) t t))
       nil))
  (sxcl-eval-string "(defun studio-inspect () (describe-ui (lisp-graphics/core:context sxcl-runtime::sxcl-lge-pane)))")))

(require 'cl-ts-mode)
(require 'readtable-switch)
(readtable-load 'readtable)
(sxcl-eval-string "(defmacro studio-when-ready (&body body) (cons 'progn body))")
(switch-to-buffer "Studio specimen")
(erase-buffer)
(insert "(studio-when-ready (print 1))\n\n")
(insert-file-contents (expand-file-name "specimen.lisp" (getenv "READTABLE_ROOT")))
(goto-char 1)
(cl-ts-mode)
(font-lock-ensure)
(unless (and (eq (car-safe (gethash "studio-when-ready" cl-ts--image)) 'macro)
             (eq (get-text-property 2 'face) 'cl-ts-macro))
  (error "Missing live macro face"))
(set-buffer-modified-p nil)
(local-set-key [f6] #'readtable-cycle)
(local-set-key [f7] #'readtable-toggle)
(local-set-key [f8] #'sxcl-eval-defun)
(local-set-key [f12] #'readtable-guide)
(defvar studio-pending 'opened)
(defvar studio-last nil)
(defun studio-command ()
  (when this-command (setq studio-pending this-command)))
(defun studio-presented ()
  (when (and studio-pending sxcl-lge-pane sxcl-view-stamp (= (car sxcl-view-size) 1280)
             (not (eq studio-last sxcl-view-stamp)))
    (setq studio-last sxcl-view-stamp)
    (condition-case err
        (progn
          (when (and (eq studio-pending 'readtable-guide)
                     (not (equal (buffer-name) "*readtable guide*")))
            (error "Guide did not open"))
          (when (eq studio-pending 'opened)
            (studio-log "SCENE %S" (studio-inspect)))
          (studio-log "FRAME %s %s %d %d %s %06x %06x %S %d" studio-pending
                      evil-state (point) (buffer-size) (readtable-current)
                      (sxcl-view-color 'paper) (sxcl-view-color 'cl-ts-macro)
                      (get-text-property 2 'face) (consing-since-gc)))
      (error (studio-log "FAIL %S" err)))
    (setq studio-pending nil)))
(add-hook 'post-command-hook #'studio-command t)
(add-hook 'after-idle-redisplay-hook #'studio-presented t)
(studio-log "LOADED %s %s" major-mode (cl-ts--connection))
