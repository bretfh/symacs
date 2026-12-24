;;;; systems.lisp --- Load and incrementally build trusted groups of CL files.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl--unit-name-p (name)
  (and (stringp name)
       (elisp:string-match "\\`[a-zA-Z0-9_-][a-zA-Z0-9_.+@-]*\\'" name)))

(defun sxcl--system-order (units)
  ;; Validate the entire graph before executing the first top-level form.
  (let ((table (make-hash-table :test 'equal))
        (state (make-hash-table :test 'equal)) (order nil))
    (dolist (unit units)
      (let ((name (car unit)))
        (unless (and (sxcl--unit-name-p name)
                     (stringp (cadr unit)) (every #'stringp (cddr unit)))
          (error "Expected (name source &rest dependencies), got %S" unit))
        (when (gethash name table) (error "Duplicate unit %s" name))
        (puthash name unit table)))
    (labels ((visit (name)
               (case (gethash name state)
                 (:visiting (error "Circular dependency at %s" name))
                 (:done nil)
                 (otherwise
                  (let ((unit (gethash name table)))
                    (unless unit (error "Unknown unit %s" name))
                    (puthash name :visiting state)
                    (dolist (dependency (cddr unit)) (visit dependency))
                    (puthash name :done state)
                    (push unit order))))))
      (dolist (unit units) (visit (car unit))))
    (nreverse order)))

;;;; Read declarative systems as data. Resolve groups after collecting all
;;;; the files, so a module can depend on a sibling that comes later.
(defun sxcl--asd-name (value)
  (let ((name (cond ((stringp value) value)
                    ((and value (symbolp value)) (elisp:downcase (sxcl--designator value))))))
    (unless (and (sxcl--unit-name-p name) (not (position #\@ name)))
      (error "Unsupported system or component name %S" value))
    name))

(defun sxcl--asd-system-name (value)
  ;; Secondary system names have slash-separated, nonempty components.
  ;; Reject traversal before using a part as a registry or output path.
  (let ((name (cond ((stringp value) value)
                    ((and value (symbolp value)) (elisp:downcase (sxcl--designator value))))))
    (unless (and name (elisp:string-match
                       "\\`[a-zA-Z0-9_-][a-zA-Z0-9_.+-]*\\(?:/[a-zA-Z0-9_-][a-zA-Z0-9_.+-]*\\)*\\'"
                       name))
      (error "Unsupported system name %S" value))
    name))

(defun sxcl--asd-id (name)
  ;; Reserve @ in unit names so a secondary system has a flat, distinct
  ;; manifest and cannot collide with a module of the primary system.
  (elisp:subst-char-in-string #\/ #\@ name))

(defun sxcl--asd-test-op-p (spec)
  (and (consp spec) (symbolp (car spec))
       (member (elisp:symbol-name (car spec)) '("test-op" "asdf:test-op") :test #'equal)))

(defun sxcl--asd-options (kind options)
  (let ((tail options))
    (while tail
      (let ((key (pop tail)))
        (unless tail (error "Missing value for %S" key))
        (unless (or (memq key '(:depends-on :pathname))
                    (and (not (eq kind :system)) (eq key :if-feature))
                    (and (not (eq kind :file)) (memq key '(:serial :components)))
                    (and (eq kind :system)
                         (or (memq key '(:name :license :licence :author :maintainer
                                         :version :description :long-description :homepage
                                         :bug-tracker :source-control))
                             (and (eq key :perform) (sxcl--asd-test-op-p (car tail)))
                             (and (eq key :in-order-to)
                                  (every #'sxcl--asd-test-op-p (car tail))))))
          (error "Unsupported %S option %S" kind key))
        (pop tail)))))

(defun sxcl--asd-definitions (path)
  ;; Read data before package resolution. Ignore package setup and never
  ;; run trailing Lisp or test operations while discovering components.
  (let ((*read-eval* nil) (*readtable* (copy-readtable nil)) (entries nil))
    (with-temp-buffer
      (insert (sxcl--file-input path))
      (goto-char (point-min))
      (let ((entry nil))
        (while (setq entry (sxcl--read-next))
          (let* ((form (cdr entry))
                 (op (and (consp form) (symbolp (car form))
                          (elisp:downcase (elisp:symbol-name (car form))))))
            (cond ((member op '("defsystem" "asdf:defsystem") :test #'equal)
                   (let ((name (sxcl--asd-system-name (second form))))
                     (when (assoc name entries :test #'equal)
                       (error "Duplicate DEFSYSTEM %s in %s" name path))
                     (push (cons name form) entries)))
                  ((member op '("in-package" "defpackage" "cl:in-package" "cl:defpackage")
                           :test #'equal))
                  ((not entries) (error "Expected a declarative DEFSYSTEM in %s" path)))))))
    (unless entries (error "No DEFSYSTEM in %s" path))
    (nreverse entries)))

(defun sxcl--asd-definition (path &optional name)
  (let ((entries (sxcl--asd-definitions path)))
    (if name (cdr (assoc name entries :test #'equal)) (cdar entries))))

(defun sxcl--asd-path (base name options filep)
  ;; A pathname overrides the location, never the component's logical name.
  (let ((relative (getf options :pathname name)))
    (unless (and (stringp relative) (plusp (length relative))
                 (not (elisp:string-match "\\`[/~]\\|\\(?:\\`\\|/\\)\\.\\.\\(?:/\\|\\'\\)" relative)))
      (error "Expected a relative component path, got %S" relative))
    (let ((path (elisp:expand-file-name relative base)))
      (if (and filep (not (and (getf options :pathname) (elisp:file-name-extension relative))))
          (concat path ".lisp")
        path))))

(defun sxcl--asd-requirements (options)
  (let ((deps nil))
    (labels ((include (dep)
               (cond ((not (consp dep))
                      (push (cons (sxcl--asd-system-name dep) nil) deps))
                     ((and (eq (car dep) :feature) (= (length dep) 3))
                      (when (sxcl--feature-p (second dep)) (include (third dep))))
                     ((and (eq (car dep) :version) (= (length dep) 3) (stringp (third dep)))
                      (push (cons (sxcl--asd-system-name (second dep)) (third dep)) deps))
                     (t (error "Unsupported system dependency %S" dep)))))
      (mapc #'include (getf options :depends-on)))
    (nreverse deps)))

(defun sxcl--asd-dependencies (options)
  (remove "uiop" (mapcar #'car (sxcl--asd-requirements options)) :test #'equal))

(defun sxcl--asd-version (path form)
  (let ((version (getf (cddr form) :version)))
    (cond ((or (null version) (stringp version)) version)
          ((and (consp version) (eq (car version) :read-file-form) (= (length version) 2))
           (let* ((*read-eval* nil) (*readtable* (copy-readtable nil))
                  (file (sxcl--asd-path (elisp:file-name-directory path)
                                        (second version) nil nil))
                  (value (read-from-string (sxcl--file-input file))))
             (unless (stringp value) (error "Expected a version string in %s" file))
             value))
          (t (error "Unsupported system version %S" version)))))

(defun sxcl--asd-version-parts (text)
  (unless (and (stringp text) (elisp:string-match "\\`[0-9]+\\(?:\\.[0-9]+\\)*\\'" text))
    (error "Expected a numeric dotted version, got %S" text))
  (mapcar #'parse-integer (elisp:split-string text "\\.")))

(defun sxcl--asd-check-version (name version minimum)
  (let ((actual (sxcl--asd-version-parts version))
        (required (sxcl--asd-version-parts minimum)))
    (dolist (want required)
      (let ((have (or (pop actual) 0)))
        (when (> have want) (return))
        (when (< have want)
          (error "System %s requires version %s or later, found %s" name minimum version))))))

(defun sxcl--asd-expand (definitions)
  ;; Each entry pairs the absolute pathname with its unevaluated definition.
  (let ((groups (make-hash-table :test 'equal)) (units nil)
        (versions (make-hash-table :test 'equal)))
    (dolist (entry definitions)
      (puthash (sxcl--asd-system-name (second (cdr entry)))
               (sxcl--asd-version (car entry) (cdr entry)) versions))
    (labels
        ((collect (kind name path options inherited)
           (when (gethash name groups) (error "Duplicate component %s" name))
           (puthash name :pending groups)
           (sxcl--asd-options kind options)
           (if (eq kind :file)
               (progn
                 (push (list* name path inherited) units)
                 (puthash name (list name) groups))
             (let ((previous nil) (members nil) (prefix (concat name ".")))
               (dolist (child (getf options :components))
                 (unless (or (eq (car child) :static-file)
                             (not (sxcl--feature-p (getf (cddr child) :if-feature '(:and)))))
                   (unless (memq (car child) '(:module :file))
                     (error "Unsupported component %S" child))
                   (let* ((part (sxcl--asd-name (second child)))
                          (id (concat prefix part))
                          (needs (mapcar (lambda (dep) (concat prefix (sxcl--asd-name dep)))
                                         (getf (cddr child) :depends-on))))
                     (when (and previous (getf options :serial)) (push previous needs))
                     (collect (car child) id
                              (sxcl--asd-path path part (cddr child) (eq (car child) :file))
                              (cddr child) (append inherited needs))
                     (setq members (append members (gethash id groups)) previous id))))
               (unless members (error "Empty component group %s" name))
               (puthash name members groups))))
         (members-of (name)
           (copy-list (or (gethash name groups) (error "Missing dependency %s" name)))))
      (dolist (entry definitions)
        (let* ((form (cdr entry)) (options (cddr form))
               (dir (elisp:file-name-directory (car entry))))
          ;; Check every edge, including a second client's stricter minimum.
          (dolist (dep (sxcl--asd-requirements options))
            (when (cdr dep)
              (sxcl--asd-check-version (car dep) (gethash (car dep) versions) (cdr dep))))
          (collect :system (sxcl--asd-id (sxcl--asd-system-name (second form)))
                   (if (getf options :pathname) (sxcl--asd-path dir nil options nil) dir)
                   options (mapcar #'sxcl--asd-id (sxcl--asd-dependencies options)))))
      (values
       (sxcl--system-order
        (mapcar (lambda (unit)
                  (list* (car unit) (second unit)
                         (remove-duplicates (mapcan #'members-of (cddr unit)) :test #'equal)))
                (nreverse units)))
       groups versions))))

(defun sxcl-asd-units (&rest files)
  "Read the first declarative DEFSYSTEM in each trusted .asd file.
Supply dependencies explicitly in any order. Return SXCL-BUILD-SYSTEM units."
  (values (sxcl--asd-expand
           (mapcar (lambda (file)
                     (let ((path (elisp:expand-file-name (namestring file))))
                       (cons path (sxcl--asd-definition path))))
                   files))))

(defun sxcl--editor-compiler-key (order)
  ;; The final editor commands are clients of the compiler. An edit to
  ;; the inspector should not invalidate the reader and every macro.
  ;; Include the running seed as well as the checkout it is compiling.
  (let ((compiler (loop for unit in order until (equal (car unit) "editor")
                        collect unit)))
    (sxcl--input-key
     (list :editor-library (sxcl--compiler-key (mapcar #'car compiler))
           (mapcar (lambda (unit) (sxcl--file-key (cadr unit))) compiler)))))

(defun sxcl--system-data (path)
  (let* ((text (sxcl--file-input path)) (read (elisp:read-from-string text)))
    (when (elisp:string-match #E"[^ \t\r\n]" text (cdr read))
      (error "Extra data in %s" path))
    (car read)))

(defun sxcl--manifest-path (directory)
  (elisp:expand-file-name "system.units" directory))

(defun sxcl--system-records (directory)
  (let* ((path (sxcl--manifest-path directory)) (text (sxcl--file-input path)))
    (if (and (plusp (length text)) (char= (char text 0) #\())
        (let ((data (car (elisp:read-from-string text))))
          (unless (eq (car data) :sxcl-system-2) (error "Unknown system manifest %s" path))
          (cdr data))
      ;; Older manifests contain one local unit name per line.
      (mapcar (lambda (name)
                (unless (and (sxcl--unit-name-p name) (not (position #\@ name))) (error "Invalid unit in %s" path))
                (list :name name :artifact (concat name ".sxclc")))
              (elisp:split-string text #E"\n" t)))))

(defun sxcl-load-system (directory)
  "Load a trusted compiled system and its libraries in the recorded order."
  (interactive "DLoad compiled SXCL system from directory: ")
  (let ((records (sxcl--system-records directory)) (paths nil)
        (files (make-hash-table :test 'equal)) (dirs nil))
    ;; Check the entire set before installing even the first definition.
    (dolist (entry records)
      (let* ((path (elisp:expand-file-name (getf entry :artifact) directory))
             (actual (sxcl--verified-unit path (getf entry :digest))))
        (unless (and (sxcl--unit-name-p (getf entry :name)) actual)
          (error "Rebuild system before loading changed or missing unit %s" path))
        (when (getf entry :source)
          (let ((dir (elisp:directory-file-name (elisp:file-name-directory path))))
            (pushnew dir dirs :test #'equal)
            (puthash (getf entry :source) dir files)))
        (push (cons actual path) paths)))
    (sxcl--call-with-generation files dirs
      (lambda ()
        (dolist (pair (nreverse paths))
          (sxcl-load-compiled-file (car pair) (cdr pair))))
      (getf (car records) :editor))
    (mapcar (lambda (entry) (getf entry :name)) records)))

(defun sxcl--build-key (base needs uses keys)
  ;; A compiler macro that declined a call may accept it after an edit.
  (let ((names (copy-list needs)) (dependencies nil))
    (dolist (use uses)
      (pushnew (car use) names :test #'equal)
      ;; Recompute the provider set before loading the client. Adding
      ;; a method in a previously unrelated unit can change expansion.
      (when (memq (second use) '(:generic :method))
        (dolist (unit (sxcl--dispatch-providers (third use)))
          (when (gethash unit keys) (pushnew unit names :test #'equal)))))
    (dolist (name names)
      (let ((key (gethash name keys)))
        (unless key (return-from sxcl--build-key nil))
        (push (list name key) dependencies)))
    (sxcl--input-key (list base dependencies))))

(defun sxcl--build-unit (unit target compiler keys old &optional editor)
  (let* ((name (car unit)) (source (cadr unit)) (needs (cddr unit))
         (digest (sxcl--file-key source))
         (base (list compiler name source digest needs))
         (uses (getf old :uses))
         (key (sxcl--build-key base needs uses keys)))
    (if (and key (equal key (getf old :key))
             (elisp:file-readable-p target)
             (equal (getf old :digest) (sxcl--file-key target)))
        (progn (sxcl-load-compiled-file target) old)
      (let ((temp (sxcl--stage-output target)))
        (setq uses (remove name (sxcl--compile-observing source temp)
                           :key #'car :test #'equal))
        ;; Building the compiler itself starts with a complete running
        ;; compiler. Forward references such as CORE's use of FORMAT
        ;; come from that seed. Its inputs are in the editor compiler key.
        (let ((seed nil))
          (when editor
            (let ((loaded (lambda (use) (gethash (car use) keys))))
              (setq seed (remove-if loaded uses)
                    uses (remove-if-not loaded uses))))
          (setq key (sxcl--build-key base needs uses keys))
          (unless key
            (error "A compile-time provider for %s must load first, declare it as a prerequisite" name))
          (sxcl-load-compiled-file temp target)
          (append (list :name name :source source :needs needs :key key
                        :input digest :digest (sxcl--file-key temp) :uses uses
                        :definitions (sxcl--unit-definitions source))
                  (when editor (list :editor compiler :seed seed))))))))

(defun sxcl--stage-manifest (directory members records targets)
  (let ((entries nil) (elisp:print-length nil) (elisp:print-level nil))
    (declare (special elisp:print-length elisp:print-level))
    (dolist (unit members)
      (let* ((name (car unit)) (target (gethash name targets))
             (path (elisp:file-relative-name target (elisp:file-name-as-directory directory))))
        (let ((entry (copy-list (gethash name records))))
          (setf (getf entry :artifact) path)
          (push entry entries))))
    (let ((target (sxcl--manifest-path directory))
          (text (concat (elisp:prin1-to-string (cons :sxcl-system-2 (nreverse entries))) #E"\n")))
      (sxcl--build-at target 1 :manifest)
      (unless (and (elisp:file-regular-p target) (equal text (sxcl--file-input target)))
        (let ((temp (sxcl--stage-output target)) (modes (elisp:file-modes target)))
          (sxcl--file-output temp text :supersede)
          (when modes (elisp:set-file-modes temp (logand modes 511))))))))

(defun sxcl--prime-editor-compiler (order)
  ;; CORE and SEQUENCES are earlier than the compiler that emits them.
  ;; Install changed compiler definitions inside the same undo journal
  ;; before compiling even the first unit. The normal pass then emits
  ;; these definitions again with their own compiler.
  ;; PLACES and FORMAT supply macros to earlier units. Reinstall them
  ;; too, since retiring a generation restores the original host seed.
  (dolist (name '("lambda" "expand" "emit" "places" "format"))
    (let ((file (second (elisp:assoc name order))))
      (sxcl--build-at file 1 :bootstrap)
      (sxcl-load-file file t))))

(defun sxcl--build-graph (order outputs groups force &optional resident metadata editor)
  ;; GROUPS pairs each output directory with its complete load order.
  (let ((keys (make-hash-table :test 'equal)) (previous (make-hash-table :test 'equal))
        (records (make-hash-table :test 'equal)) (targets (make-hash-table :test 'equal))
        (sources (make-hash-table :test 'equal)) (destinations nil)
        (owners (make-hash-table :test 'equal))
        (elisp:sxcl--provider-files (make-hash-table :test 'equal))
        (compiler (if editor (sxcl--editor-compiler-key order) (sxcl--compiler-key)))
        (changed nil))
    (declare (special elisp:sxcl--provider-files))
    ;; An already loaded prerequisite supplies the exact keys of its live
    ;; definitions. Never retire or execute its top-level forms a second time.
    (dolist (entry resident)
      (puthash (getf entry :name) (getf entry :key) keys)
      (puthash (getf entry :name) entry records)
      (puthash (elisp:file-truename (getf entry :source)) (getf entry :name) sources))
    (dolist (unit order)
      (let* ((name (car unit)) (file (cadr unit)) (source (elisp:file-truename file))
             (target (elisp:expand-file-name (concat name ".sxclc") (gethash name outputs))))
        (when (gethash source sources) (error "Duplicate system source %s" source))
        (puthash source name sources)
        (puthash file (elisp:directory-file-name (gethash name outputs)) owners)
        (puthash file name elisp:sxcl--provider-files)
        (puthash name target targets)
        (push target destinations)))
    (dolist (group groups) (push (sxcl--manifest-path (car group)) destinations))
    (dolist (path destinations)
      (when (gethash (elisp:file-truename path) sources)
        (error "Refusing to overwrite source %s" path)))
    (dolist (group groups)
      (let ((dir (car group)))
        (elisp:make-directory dir t)
        (when (and (not force) (elisp:file-readable-p (sxcl--manifest-path dir)))
          (dolist (entry (sxcl--system-records dir))
            ;; Only the owning system's manifest can validate a cache hit.
            (let ((name (getf entry :name)))
              (when (and (getf entry :source) (equal dir (gethash name outputs)))
                (puthash name entry previous)))))))
    (sxcl--call-with-generation
     owners (mapcar (lambda (group) (elisp:directory-file-name (car group))) groups)
     (lambda ()
       (when (and editor
                  (not (equal compiler (getf (gethash "core" previous) :editor))))
         (sxcl--prime-editor-compiler order))
       (dolist (unit order)
         (sxcl--build-at (cadr unit) 1 :source)
         (let* ((name (car unit)) (old (gethash name previous))
                (extra (and metadata (gethash (gethash name outputs) metadata)))
                (entry (sxcl--build-unit unit (gethash name targets)
                                         (if extra (list compiler extra) compiler)
                                         keys old editor)))
           (unless (eq old entry) (push name changed))
           (puthash name (getf entry :key) keys)
           (puthash name entry records)))
       ;; Do not publish a mixture of revisions when another editor or
       ;; a build hook writes an earlier module during a self-build.
       (when editor
         (dolist (unit order)
           (sxcl--build-at (cadr unit) 1 :source)
           (unless (equal (getf (gethash (car unit) records) :input)
                          (sxcl--file-key (cadr unit)))
             (error "Editor source changed while building %s" (cadr unit)))))
       (dolist (group groups)
         (sxcl--stage-manifest (car group) (cdr group) records targets))
       (nreverse changed))
     editor)))

(defun sxcl--absolute-units (units base)
  (mapcar (lambda (unit)
            (list* (car unit) (elisp:expand-file-name (cadr unit) base) (cddr unit)))
          units))

(defun sxcl-build-system (units directory &key (mode :build) force)
  "Load trusted UNITS of (name source &rest dependencies) in dependency order.
Return the names recompiled. :SOURCE loads source alone. FORCE recompiles all."
  (let* ((order (sxcl--absolute-units (sxcl--system-order units) elisp:default-directory))
         (out (elisp:expand-file-name directory))
         (outputs (make-hash-table :test 'equal)))
    (ecase mode
      (:source (dolist (unit order) (sxcl-load-file (cadr unit))))
      (:build
       (dolist (unit order) (puthash (car unit) out outputs))
       (sxcl--build-graph order outputs (list (cons out order)) force)))))
