;;; sxcl-treesit.el --- Native syntax snapshots and root fontifiers
;; SPDX-License-Identifier: GPL-3.0-or-later
(define-error 'treesit-error "Tree-sitter error")
(defvar treesit-extra-load-path nil)
(defvar-local treesit--parsers nil)
(defvar-local treesit--font-lock-tick 0)
(defvar-local treesit-font-lock-settings nil)
(defvar-local font-lock-extra-managed-props nil)
(defvar-local font-lock-extend-region-functions nil)

(defun treesit-available-p ()
  (or (featurep 'sxtreesit)
      (let ((file (expand-file-name "wayland/sxtreesit.so"
                                    (or (getenv "SXCL_BUILD_ROOT")
                                        (expand-file-name ".build" sxcl-directory)))))
        (when (file-readable-p file)
          (load-module-file file)
          (featurep 'sxtreesit)))))

(defun treesit--grammar (language)
  (let* ((name (symbol-name language))
         (path (append treesit-extra-load-path
                       (list (expand-file-name "tree-sitter" user-emacs-directory))))
         file)
    (while (and path (not file))
      (let ((candidate (expand-file-name (concat "libtree-sitter-" name ".so") (pop path))))
        (when (file-readable-p candidate) (setq file candidate))))
    (when (and file (treesit-available-p))
      (list file (concat "tree_sitter_" (subst-char-in-string ?- ?_ name))))))

(defun treesit-ready-p (language &optional quiet)
  (condition-case err
      (let ((grammar (treesit--grammar language)))
        (and grammar (apply #'sx-treesit-parse (append grammar '(nil)))))
    (error (unless quiet (message "%s" (error-message-string err))) nil)))

(defun treesit-parser-create (language &optional buffer)
  (with-current-buffer (or buffer (current-buffer))
    (or (assq language treesit--parsers)
        (let ((grammar (treesit--grammar language)))
          (unless grammar (signal 'treesit-error (list "No grammar" language)))
          (car (push (list language grammar (vector nil nil)) treesit--parsers))))))

(defun treesit-buffer-root-node (&optional language)
  (let* ((parser (if language (treesit-parser-create language) (car treesit--parsers)))
         (cache (nth 2 parser))
         (tick (buffer-chars-modified-tick)))
    (when cache
      (unless (equal tick (aref cache 0))
        (save-restriction
          (widen)
          (aset cache 1 (apply #'sx-treesit-parse
                               (append (nth 1 parser)
                                       (list (buffer-substring-no-properties (point-min) (point-max))))))
          (aset cache 0 tick)))
      (aref cache 1))))

(defun treesit-node-type (node) (and node (aref node 0)))
(defun treesit-node-start (node) (and node (aref node 1)))
(defun treesit-node-end (node) (and node (aref node 2)))
(defun treesit-node-eq (a b) (eq a b))
(defun treesit-node-parent (node) (and node (aref node 7)))
(defun treesit--skip (node named)
  (while (and node named (not (aref node 3))) (setq node (aref node 6)))
  node)
(defun treesit-node-next-sibling (node &optional named)
  (and node (treesit--skip (aref node 6) named)))
(defun treesit-node-children (node &optional named)
  (let ((child (and node (treesit--skip (aref node 5) named))) result)
    (while child
      (push child result)
      (setq child (treesit-node-next-sibling child named)))
    (nreverse result)))
(defun treesit-node-child (node index &optional named)
  (if (< index 0)
      (nth (1- (- index)) (nreverse (treesit-node-children node named)))
    (let ((child (and node (treesit--skip (aref node 5) named))))
      (while (and child (> index 0))
        (setq child (treesit-node-next-sibling child named) index (1- index)))
      child)))
(defun treesit-node-child-by-field-name (node field)
  (let ((child (treesit-node-child node 0)))
    (while (and child (not (equal (aref child 4) field)))
      (setq child (treesit-node-next-sibling child)))
    child))
(defun treesit-node-first-child-for-pos (node pos &optional named)
  (let ((child (treesit-node-child node 0 named)))
    (while (and child (<= (treesit-node-end child) pos))
      (setq child (treesit-node-next-sibling child named)))
    child))

(defun treesit-font-lock-rules (&rest args)
  "Register a root node capture whose function walks the tree."
  (let (language feature rules)
    (while args
      (let ((arg (pop args)))
        (cond ((eq arg :language) (setq language (pop args)))
              ((eq arg :feature) (setq feature (pop args)))
              ((and (consp arg) (consp (car arg)) (symbolp (caar arg)) (= 1 (length (car arg)))
                    (= (length arg) 2) (symbolp (cadr arg))
                    (= ?@ (aref (symbol-name (cadr arg)) 0)))
               (push (list language feature (symbol-name (caar arg))
                           (intern (substring (symbol-name (cadr arg)) 1))) rules))
              ;; Other modes may declare rules even when their grammar
              ;; is absent. Validate only when activating the mode.
              ((keywordp arg) (pop args))
              (t (push (list language feature nil arg) rules)))))
    (nreverse rules)))

(defvar font-lock-beg)
(defvar font-lock-end)
(defun treesit--fontify (beg end &optional loudly)
  (save-excursion
    (save-match-data
      (save-restriction
        (widen)
        (let ((font-lock-beg beg) (font-lock-end end))
          (run-hooks 'font-lock-extend-region-functions)
          (setq treesit--font-lock-tick (1+ treesit--font-lock-tick))
          (with-silent-modifications
            (dolist (prop (cons 'face font-lock-extra-managed-props))
              (remove-text-properties font-lock-beg font-lock-end (list prop nil)))
            (dolist (rule treesit-font-lock-settings)
              (let ((root (treesit-buffer-root-node (car rule))))
                (when (equal (nth 2 rule) (treesit-node-type root))
                  (funcall (nth 3 rule) root nil font-lock-beg font-lock-end))))))))))

(defun treesit-major-mode-setup ()
  (require 'font-lock)
  (setq-local font-lock-fontify-region-function #'treesit--fontify)
  (dolist (rule treesit-font-lock-settings)
    (unless (nth 2 rule)
      (signal 'treesit-error (list "Unsupported font-lock rule" (nth 3 rule)))))
  (if (noninteractive)
      (setq-local font-lock-mode t)
    (font-lock-mode 1)))

(provide 'treesit)

(eval-after-load 'cl-ts-mode
  '(load (expand-file-name "sxcl-cl-ts.el" sxcl-directory) nil t t))
