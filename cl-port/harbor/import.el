;;; Selected source forms from a trusted Harbor checkout. GPL-3.0-or-later
(defconst sxcl-harbor-dir (expand-file-name "harbor/" sxcl-directory))
(defvar sxcl-harbor-source
  (file-name-as-directory
   (expand-file-name (or (getenv "SXCL_HARBOR") "../../../cl/harbor") sxcl-directory)))

(defun sxcl-harbor-import (package file forms)
  "Read the requested top-level FORMS by name, preserving source locations.
A method selector includes its first specializer and optional qualifier."
  (let ((path (expand-file-name file sxcl-harbor-source))
        (*package* (sxcl--package package)))
    (with-temp-buffer
      (insert-file-contents path)
      (goto-char (point-min))
      (while (re-search-forward "^(\\(def[a-z]+\\)[ \t]+\\([^ \t\n()]+\\)" nil t)
        (let* ((start (match-beginning 0))
               (head (intern (match-string 1))) (name (intern (match-string 2))))
          (when (member (list head name) (mapcar (lambda (s) (list (car s) (cadr s))) forms))
            (goto-char start)
            (let* ((raw (cdr (sxcl--read-next)))
                   (qual (and (keywordp (nth 2 raw)) (nth 2 raw)))
                   (key (if (eq head 'defmethod)
                            (list head name (cadar (nth (if qual 3 2) raw)) qual)
                          (list head name))))
              (when (member key forms)
                (sxcl-eval-values raw nil (list nil path start))
                (setq forms (remove key forms)))))))
      (when forms (error "Missing Harbor forms in %s: %S" path forms)))))

(sxcl-load-file (expand-file-name "compat.sxcl" sxcl-harbor-dir))
(sxcl-harbor-import :harbor/wayland "src/wayland/pane.lisp"
                    '((defclass pane) (defun %sized)))
(sxcl-harbor-import :harbor/ui "src/ui/widget.lisp"
                    '((defclass widget) (defclass label) (defclass action) (defclass rule)
                      (defclass row) (defclass column)
                      (defgeneric width) (defgeneric height)
                      (defun %split) (defun %one) (defun %without)
                      (defun %shown) (defun %click) (defun button)
                      (defun row) (defun column) (defun label)))
(sxcl-harbor-import :harbor/ui "src/ui/layout.lisp"
                    '((defvar *styles*) (defvar *sizes*) (defclass medium)
                      (defmacro with-pass) (defun style-of) (defun %pad-x) (defun %pad-y)
                      (defun %margin) (defun %margin-x) (defun %margin-y)
                      (defun %min-w) (defun %min-h)
                      (defgeneric measure) (defmethod measure widget :around)
                      (defgeneric lay) (defvar *laid-root*) (defmethod lay widget :around)
                      (defun %inner) (defgeneric paint) (defun %stacked)
                      (defmethod measure column nil) (defmethod measure row nil)
                      (defun %lay) (defmethod lay column nil) (defmethod lay row nil)))
(sxcl-load-file (expand-file-name "controls.sxcl" sxcl-harbor-dir))
(sxcl-harbor-import :harbor/menu "src/menu/menu.lisp"
                    '((defun enabledp) (defun menu-rows)))
