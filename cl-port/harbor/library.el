;;; Selected source forms from a trusted Harbor checkout. GPL-3.0-or-later
(defconst sxcl-harbor-dir (expand-file-name "harbor/" sxcl-directory))
(defvar sxcl-harbor-source
  (file-name-as-directory
   (expand-file-name (or (getenv "SXCL_HARBOR") "vendor/harbor") sxcl-directory)))

(defconst sxcl-harbor-modules
  '(("compat" nil "compat.sxcl")
    ("wayland" :harbor/wayland "src/wayland/pane.lisp"
     ((defclass pane) (defun %sized)))
    ("widget" :harbor/ui "src/ui/widget.lisp"
     ((defclass widget) (defclass label) (defclass action) (defclass rule)
       (defclass row) (defclass column)
       (defgeneric width) (defgeneric height)
       (defun %split) (defun %one) (defun %without)
       (defun %shown) (defun %click) (defun button)
       (defun row) (defun column) (defun label)))
    ("layout" :harbor/ui "src/ui/layout.lisp"
     ((defvar *styles*) (defvar *sizes*) (defclass medium)
       (defmacro with-pass) (defun style-of) (defun %pad-x) (defun %pad-y)
       (defun %margin) (defun %margin-x) (defun %margin-y)
       (defun %min-w) (defun %min-h)
       (defgeneric measure) (defmethod measure widget :around)
       (defgeneric lay) (defvar *laid-root*) (defmethod lay widget :around)
       (defun %inner) (defgeneric paint) (defun %stacked)
       (defmethod measure column nil) (defmethod measure row nil)
       (defun %lay) (defmethod lay column nil) (defmethod lay row nil)))
    ("controls" nil "controls.sxcl")
    ("menu" :harbor/menu "src/menu/menu.lisp"
     ((defun enabledp) (defun menu-rows)))
    ("pane" nil "pane.sxcl")))

(defun sxcl-harbor-select (path forms)
  "Select the requested top-level FORMS by name, preserving source locations.
A method selector includes its first specializer and optional qualifier."
  (let ((pos 1) parts)
    (with-temp-buffer
      (insert (sxcl--file-input path))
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
                ;; Keep positions in the original file for M-. and traces.
                (push (make-string (- start pos) 32) parts)
                (push (buffer-substring start (point)) parts)
                (setq pos (point) forms (remove key forms)))))))
      (when forms (error "Missing Harbor forms in %s: %S" path forms))
      (apply 'concat (nreverse parts)))))

(defun sxcl-harbor-path (entry)
  (expand-file-name (nth 2 entry) (if (cadr entry) sxcl-harbor-source sxcl-harbor-dir)))

(defun sxcl-harbor-artifact (name)
  (sxcl--library-file (concat "harbor/" name) t))

(defun sxcl-harbor-inputs ()
  ;; Check the sources, the form selection and the compiler generation.
  ;; Record paths literally so Guix can relocate them during grafting.
  (list sxcl-harbor-dir sxcl-harbor-source
        (sxcl--input-key
         (list sxcl--vm-abi sxcl--file-version
               (sxcl--file-key (expand-file-name "library.el" sxcl-harbor-dir))
               (sxcl--file-key (sxcl-harbor-generation))
               (mapcar (lambda (entry) (sxcl--file-key (sxcl-harbor-path entry)))
                       sxcl-harbor-modules)))))

(defun sxcl-harbor-unit-key (entry)
  ;; The header contains the absolute path used by source jumps. A graft
  ;; rewrites that path in the unit and in the manifest, leaving the
  ;; bytecode body untouched. Compare the header verbatim and hash the body.
  (let* ((text (sxcl--file-input (sxcl-harbor-artifact (car entry))))
         (end (string-match "\n" text)))
    (and end (list (substring text 0 end) (md5 text end nil 'utf-8-unix)))))

(defun sxcl-harbor-key ()
  (let ((print-length nil) (print-level nil) (print-escape-newlines t))
    (prin1-to-string (cons (sxcl-harbor-inputs)
                           (mapcar 'sxcl-harbor-unit-key sxcl-harbor-modules)))))

(defun sxcl-harbor-manifest ()
  (expand-file-name "inputs" (file-name-directory (sxcl-harbor-artifact "pane"))))

(defun sxcl-harbor-current-p ()
  (and sxcl-compiled-library
       (file-readable-p (sxcl-harbor-generation))
       (file-readable-p (sxcl-harbor-manifest))
       (every (lambda (entry) (file-readable-p (sxcl-harbor-artifact (car entry))))
              sxcl-harbor-modules)
       (equal (sxcl--file-input (sxcl-harbor-manifest)) (sxcl-harbor-key))))

(defun sxcl-harbor-load (mode)
  (dolist (entry sxcl-harbor-modules)
    (let* ((path (sxcl-harbor-path entry))
           (output (sxcl-harbor-artifact (car entry)))
           (*package* (if (cadr entry) (sxcl--package (cadr entry)) sxcl--user))
           (selected (and (not (eq mode :bytecode)) (nth 3 entry)
                          (sxcl-harbor-select path (nth 3 entry)))))
      (when (eq mode :build)
        (sxcl--compile-file-1 path output selected))
      (cond ((not (eq mode :source)) (sxcl-load-compiled-file output))
            (selected (sxcl-eval-string selected nil path))
            (t (sxcl-load-file path))))))

(defun sxcl-harbor-build ()
  "Compile the Harbor modules in a fresh editor, loading each prerequisite."
  (let ((manifest (sxcl-harbor-manifest))
        (inputs (sxcl-harbor-inputs)))
    (make-directory (file-name-directory manifest) t)
    (sxcl--file-output manifest "building" :supersede)
    (sxcl-harbor-load :build)
    (unless (equal inputs (sxcl-harbor-inputs))
      (error "Harbor sources changed during compilation"))
    (sxcl--file-output manifest (sxcl-harbor-key) :supersede)
    (message "Compiled %d Harbor modules" (length sxcl-harbor-modules))))
