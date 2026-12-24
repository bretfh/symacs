;;; Studio's LGE2 scene and UI runtime for the native editor. GPL-3.0-or-later
(defconst sxcl-lge-dir (expand-file-name "lge/" sxcl-directory))
(defvar sxcl-lge-source
  (file-name-as-directory
   (expand-file-name (or (getenv "SXCL_LGE") "vendor/lge2") sxcl-directory)))

;; Name, upstream source relative to SXCL_LGE, or editor adapter.
(defconst sxcl-lge-modules
  '(("data" nil "data.lisp")
    ("core" "src/core.lisp")
    ("fault" "src/run/fault.lisp")
    ("registry" "src/gl/registry.lisp")
    ("metrics" "src/ui/metrics.lisp")
    ("widget" "src/ui/widget.lisp")
    ("layout" "src/ui/layout.lisp")
    ("runtime" "src/ui/runtime.lisp")
    ("input" "src/ui/input.lisp")
    ("presentation" "src/ui/presentation.lisp")
    ("scene" nil "scene.lisp")
    ("controls" nil "controls.lisp")
    ("pane" nil "pane.lisp")))

(defun sxcl-lge-path (entry)
  (if (cadr entry) (expand-file-name (cadr entry) sxcl-lge-source)
    (expand-file-name (nth 2 entry) sxcl-lge-dir)))

(defun sxcl-lge-backtrace ()
  (let ((print-length 8) (print-level 4))
    (with-output-to-string (backtrace))))

(defun sxcl-lge-fault-source (file)
  ;; LGE asks SB-Debug for a stack trace. Keep source positions intact.
  (let* ((text (sxcl--file-input file))
         (old "(with-output-to-string (s) (sb-debug:print-backtrace :stream s :count 25))")
         (new "(elisp:sxcl-lge-backtrace)")
         (at (string-match (regexp-quote old) text)))
    (if (not at) text
      (concat (substring text 0 at) new (make-string (- (length old) (length new)) 32)
              (substring text (+ at (length old)))))))

(defun sxcl-lge-artifact (name)
  (sxcl--library-file (concat "lge/" name) t))

(defun sxcl-lge-inputs ()
  ;; Check the sources, the adapter and the compiler generation.
  ;; Record paths literally so Guix can relocate them during grafting.
  (list sxcl-lge-dir sxcl-lge-source
        (sxcl--input-key
         (list sxcl--vm-abi sxcl--file-version
               (sxcl--file-key (expand-file-name "library.el" sxcl-lge-dir))
               (sxcl--file-key (sxcl-library-generation))
               (mapcar (lambda (entry) (sxcl--file-key (sxcl-lge-path entry)))
                       sxcl-lge-modules)))))

(defun sxcl-lge-unit-key (entry)
  ;; The header contains the absolute path used by source jumps. A graft
  ;; rewrites that path in the unit and in the manifest, leaving the
  ;; bytecode body untouched. Compare the header verbatim and hash the body.
  (let* ((text (sxcl--file-input (sxcl-lge-artifact (car entry))))
         (end (string-match "\n" text)))
    (and end (list (substring text 0 end) (md5 text end nil 'utf-8-unix)))))

(defun sxcl-lge-key ()
  (let ((print-length nil) (print-level nil) (print-escape-newlines t))
    (prin1-to-string (cons (sxcl-lge-inputs)
                           (mapcar 'sxcl-lge-unit-key sxcl-lge-modules)))))

(defun sxcl-lge-manifest ()
  (expand-file-name "inputs" (file-name-directory (sxcl-lge-artifact "pane"))))

(defun sxcl-lge-current-p ()
  (and sxcl-compiled-library
       (file-readable-p (sxcl-library-generation))
       (file-readable-p (sxcl-lge-manifest))
       (every (lambda (entry) (file-readable-p (sxcl-lge-artifact (car entry))))
              sxcl-lge-modules)
       (equal (sxcl--file-input (sxcl-lge-manifest)) (sxcl-lge-key))))

(defun sxcl-lge-load (mode)
  (dolist (entry sxcl-lge-modules)
    (let* ((path (sxcl-lge-path entry))
           (output (sxcl-lge-artifact (car entry)))
           (*package* sxcl--user)
           (selected (and (not (eq mode :bytecode)) (equal (car entry) "fault")
                          (sxcl-lge-fault-source path))))
      (when (eq mode :build)
        (sxcl--compile-file-1 path output selected))
      (cond ((not (eq mode :source)) (sxcl-load-compiled-file output))
            (selected (sxcl-eval-string selected nil path))
            (t (sxcl-load-file path))))))

(defun sxcl-lge-build ()
  "Compile the LGE modules in a fresh editor, loading each prerequisite."
  (let ((manifest (sxcl-lge-manifest))
        (inputs (sxcl-lge-inputs)))
    (make-directory (file-name-directory manifest) t)
    (sxcl--file-output manifest "building" :supersede)
    (sxcl-lge-load :build)
    (unless (equal inputs (sxcl-lge-inputs))
      (error "LGE sources changed during compilation"))
    (sxcl--file-output manifest (sxcl-lge-key) :supersede)
    (message "Compiled %d LGE modules" (length sxcl-lge-modules))))
