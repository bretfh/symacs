;;; export-map.el --- Export the live editor and the Org checklist as CSV
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Invoked by tests/symacs/check --symbols ... --csv PATH. The checker supplies
;; observations from clean processes so loading this file cannot alter them.

(defvar symacs-map-root (file-name-directory (directory-file-name sxcl-directory)))
(defvar symacs-map-output nil)
(defvar symacs-map-count 0)
(defvar symacs-map-locations (make-hash-table :test 'equal))
(defvar symacs-map-declarations (make-hash-table :test 'equal))
(defvar symacs-map-input (make-hash-table :test 'equal))
(defvar symacs-map-locals nil)
(defvar symacs-map-suites nil)
(defconst symacs-map-columns
  '(record language name status reference_roles symacs_roles binding origin
    kind command module source line position location_basis related_module
    relation suite tests limitation evidence org_file org_line section notes))

(defun symacs-map-cell (value)
  ;; The qualified name is always lossless. Quote operator spellings as
  ;; spreadsheet text if a cell would otherwise start with a formula.
  (let ((s (cond ((null value) "") ((stringp value) value) (t (format "%s" value)))))
    (when (string-match "\\`[=+@-]" s) (setq s (concat "'" s)))
    (if (string-match "[\",\r\n]" s)
        (concat "\"" (replace-in-string s "\"" "\"\"" t) "\"")
      s)))

(defun symacs-map-write (cells)
  (with-current-buffer symacs-map-output
    (insert (mapconcat 'symacs-map-cell cells ",") "\n")))

(defun symacs-map-row (type language name status &rest attributes)
  (let ((cells (list status name language type)))
    (dolist (column (nthcdr 4 symacs-map-columns))
      (push (plist-get attributes column) cells))
    (symacs-map-write (nreverse cells))
    (setq symacs-map-count (1+ symacs-map-count))))

(defun symacs-map-read-input ()
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents (getenv "SXCL_MAP_DATA")))
    (goto-char (point-min))
    (while (not (eobp))
      (let* ((row (read (current-buffer))) (id (nth 1 row)))
        (cond ((equal (car row) "symbol")
               (when (gethash id symacs-map-input) (error "Duplicate reference %s" id))
               (puthash id row symacs-map-input))
              ((equal (car row) "local") (push row symacs-map-locals))
              ((equal (car row) "suite") (push row symacs-map-suites))
              (t (error "Unknown probe record %S" row))))
      (forward-line 1))))

(defun symacs-map-path (file)
  (if (and file (string-prefix-p symacs-map-root file))
      (substring file (length symacs-map-root)) file))

(defun symacs-map-index-file (file pattern)
  ;; Static declarations are navigation hints, never proof of execution.
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (let ((case-fold-search nil) (line 1) (last 1))
      (while (re-search-forward pattern nil t)
        (let* ((name (match-string 1))
               (old (gethash name symacs-map-declarations)))
          (setq line (+ line (count-lines last (line-beginning-position)))
                last (line-beginning-position))
          ;; Avoid choosing between different declarations by accident.
          (puthash name (if old :ambiguous
                          (list (symacs-map-path file) line nil "declaration"))
                   symacs-map-declarations))))))

(defun symacs-map-index ()
  (dolist (file (directory-files-recursively (expand-file-name "src" symacs-map-root) "\\.c$"))
    (symacs-map-index-file file "^[ \t]*DEFUN[ \t]*(\"\\([^\"]+\\)\""))
  (dolist (file (append (directory-files-recursively (expand-file-name "lisp" symacs-map-root) "\\.el$")
                        (directory-files sxcl-directory t "^sxcl.*\\.el$")))
    (symacs-map-index-file file "^(\\(?:defun\\|defmacro\\|defsubst\\|defcustom\\|defvar\\|defconst\\) +\\([^ \t\n()]+\\)")))

(defun symacs-map-location (lang name)
  (let* ((sym (if (equal lang "CL")
                  (car (sxcl--exported sxcl--cl (downcase name)))
                (intern-soft name)))
         (fn (and sym (fboundp sym) (ignore-errors (indirect-function sym))))
         ;; A shared symbol can have a CL expander and an unrelated Elisp function.
         (info (if (equal lang "CL") (and sym (sxcl-definition sym))
                 (and fn (sxcl-definition fn))))
         (live (and (nth 2 info) (gethash (cons (nth 2 info) (nth 3 info)) symacs-map-locations)))
         (key (cond ((subrp fn) (subr-name fn))
                    ((and fn (symbolp (symbol-function sym)))
                     (symbol-name (symbol-function sym)))
                    (t name)))
         (decl (gethash key symacs-map-declarations)))
    (or live (and (listp decl) decl))))

(defun symacs-map-symbol (row state roles tags line)
  (let* ((id (nth 1 row)) (lang (if (string-prefix-p "CL:" id) "CL" "ELISP"))
         (binding (nth 3 row)) (actual (nth 4 row)) (group (nth 6 row))
         (where (when (> (length actual) 0)
                  (symacs-map-location lang (if (equal lang "CL")
                                                (downcase (substring id 3)) binding)))))
    (when (and roles (equal lang "CL"))
      (setq roles (replace-in-string roles "=[a-z]+" "")))
    (symacs-map-row (car row) lang id state
      'reference_roles roles 'symacs_roles actual 'binding binding 'origin (nth 5 row)
      'kind tags 'command (when (member "command" (split-string actual ", ")) "yes")
      'module (nth 4 where) 'source (car where) 'line (nth 1 where)
      'position (nth 2 where) 'location_basis (nth 3 where)
      'suite group 'tests (nth 7 row) 'limitation (nth 8 row)
      'evidence (if (and group (> (length group) 0))
                    (concat "live inventory + " (getenv "SXCL_MAP_EVIDENCE"))
                  "live inventory")
      'org_file (when line "SYMBOLS.org") 'org_line line
      'section (when line (if (equal lang "CL") "Common Lisp" "GNU Elisp")))))

(defun symacs-map-legend ()
  (save-excursion
    (while (re-search-forward "^- \\([A-Z]+\\) " nil t)
      (let ((name (match-string 1)) (start (match-beginning 1)))
        (forward-line 1)
        (while (looking-at "^  ") (forward-line 1))
        (symacs-map-row "legend" "" name "DOCUMENTED"
          'org_file "SYMBOLS.org" 'org_line (line-number-at-pos start)
          'notes (string-trim (buffer-substring start (point))))))))

(defun symacs-map-checklist ()
  (with-temp-buffer
    (insert-file-contents (expand-file-name "SYMBOLS.org" symacs-map-root))
    (goto-char (point-min))
    (let ((line 1) (case-fold-search nil) heading state tags item roles)
      (symacs-map-legend)
      (while (not (eobp))
        (when (looking-at "^\\*\\*\\* \\(.*\\)$")
          (setq heading (match-string 1) tags nil state nil)
          (when (string-match "^\\(DONE\\|PARTIAL\\|VERIFY\\|TODO\\) " heading)
            (setq state (match-string 1 heading) heading (substring heading (match-end 0))))
          (when (string-match "  :\\([a-z_:]+\\):$" heading)
            (setq tags (match-string 1 heading) heading (substring heading 0 (match-beginning 0))))
          (setq item (gethash heading symacs-map-input))
          (unless item (error "Unmatched Org symbol at line %d: %S" line heading))
          (remhash heading symacs-map-input)
          (setq roles (save-excursion
                        (forward-line 1)
                        (unless (looking-at "^\\*")
                          (car (split-string (buffer-substring (point) (line-end-position)) "  /  ")))))
          (symacs-map-symbol item (or state (nth 2 item)) roles tags line))
        (forward-line 1)
        (setq line (1+ line)))))
  (unless (zerop (hash-table-count symacs-map-input))
    (error "Unmatched live reference symbols"))
  (dolist (row (nreverse symacs-map-locals))
    (symacs-map-symbol row (nth 2 row) nil nil nil))
  (dolist (row (nreverse symacs-map-suites))
    (symacs-map-row "suite" (if (string-prefix-p "CL:" (nth 1 row)) "CL" "ELISP")
                    (nth 1 row) "CHECKED" 'tests (nth 2 row)
                    'evidence (getenv "SXCL_MAP_EVIDENCE")
                    'notes "Distinct passing cases or comparison labels in this evidence group.")))

(load (expand-file-name "fixtures/publication.el" (file-name-directory load-file-name)) nil t)

(defun symacs-map-observe ()
  (let ((*package* sxcl--runtime) (sxcl--loading-library t)
        (sxcl--provider-files (make-hash-table :test 'equal))
        (inputs (sxcl--compiler-key))
        (temp (make-temp-file "symacs-map-" nil ".sxclc"))
        seen records)
    (unwind-protect
        (progn
          (dolist (name sxcl-library)
            (puthash (sxcl--library-file name nil) name sxcl--provider-files))
          (sxcl--call-with-generation
           sxcl--provider-files sxcl-library
           (lambda ()
             (dolist (name '("lambda" "expand" "emit" "places" "format"))
               (sxcl-load-file (sxcl--library-file name nil) t))
             (dolist (name sxcl-library)
               (let* ((file (sxcl--library-file name nil))
                      (digest (sxcl--file-key file))
                      (edges (sxcl--compile-observing file temp))
                      uses seed)
                 (dolist (edge edges)
                   (unless (equal name (car edge))
                     (if (member (car edge) seen) (push edge uses) (push edge seed))))
                 (sxcl-load-compiled-file temp (sxcl--library-file name t))
                 (push (list :name name :source file :input digest
                             :definitions (sxcl--unit-definitions file)
                             :uses (nreverse uses) :seed (nreverse seed))
                       records)
                 (push name seen)))
             (unless (equal inputs (sxcl--compiler-key))
               (error "Sources changed during export")))
           t)
          (nreverse records))
      (delete-file temp))))

(defun symacs-map-library ()
  (let ((records (symacs-map-observe))
        (files (make-hash-table :test 'equal)))
    (dolist (r records)
      (let* ((module (plist-get r :name)) (file (plist-get r :source))
             (defs (plist-get r :definitions)) (path (symacs-map-path file)))
        (unless (equal (sxcl--file-key file) (plist-get r :input))
          (error "Observed source differs from disk: %s" file))
        (puthash module path files)
        (symacs-map-row "module" "CL" module "LOADED"
          'module module 'source path 'evidence "compiler observations"
          'notes (format "%d definitions, %d compiler uses, %d seed uses"
                         (length defs) (length (plist-get r :uses)) (length (plist-get r :seed))))
        (with-temp-buffer
          (insert (sxcl--file-input file))
          (dolist (def defs)
            (let* ((pos (nth 2 def)) (line (line-number-at-pos pos))
                   (kind (substring (symbol-name (car def)) 1)))
              (puthash (cons file pos) (list path line pos "compiler" module) symacs-map-locations)
              (symacs-map-row "definition" "CL" (nth 1 def) "LOADED"
                'kind kind 'command (if (nth 3 def) "yes" "no")
                'module module 'source path 'line line 'position pos
                'location_basis "compiler" 'evidence "compiler observations"))))))
    (dolist (r records)
      (dolist (key '(:seed :uses))
        (dolist (edge (plist-get r key))
          (let* ((provider (car edge)) (pos (nth 3 edge)) (path (gethash provider files))
                 (where (gethash (cons (expand-file-name path symacs-map-root) pos)
                                 symacs-map-locations)))
            (symacs-map-row "dependency" "CL" (nth 2 edge) "OBSERVED"
              'module (plist-get r :name) 'related_module provider
              'relation (if (eq key :seed) "bootstrap" "compile-time")
              'kind (substring (symbol-name (nth 1 edge)) 1)
              'source path 'line (nth 1 where) 'position pos 'location_basis "provider"
              'evidence "compiler observations"))))))
  (load (expand-file-name "lge/library.el" sxcl-directory) nil t)
  (dolist (entry sxcl-lge-modules)
    (symacs-map-row "ui_module" "CL" (concat "lge/" (car entry)) "CONFIGURED"
      'source (symacs-map-path (sxcl-lge-path entry))
      'evidence "runtime/lge/library.el"
      'notes (if (cadr entry) "LGE2" "Editor adapter"))))

(defun symacs-map-doc-body (title section line start end)
  (when title
    (let ((body (string-trim (buffer-substring-no-properties start end))))
      (symacs-map-row "section" "" title "DOCUMENTED" 'org_file "SXCL.org"
                      'org_line line 'section section 'notes body))))

;; Expose selected scope and testing caveats for filtering. The section
;; records retain all prose even when the wording of a caveat changes.
(defconst symacs-map-caveats
  (mapconcat 'identity
    '("still needs? \\(design\\|work\\|testing\\|interactive\\|separate\\|a separate\\|wider\\)"
      "remains? \\(open\\|unverified\\|incomplete\\|outside this subset\\)" "still open"
      "still lack this package" "cannot recover unnamed" "Partial completion is incomplete"
      "does not cover network" "need separate checks" "Only single inheritance"
      "still uses a single floating" "does not implement ASDF" "do not yet pack"
      "printer chapter has partial" "still differs between" "does not advertise surrounding")
    "\\|"))

(defun symacs-map-caveat (title section n)
  (save-excursion
    (let ((start (point)))
      (forward-line 1)
      (while (and (not (eobp)) (not (looking-at "^\\(?:[ \t]*$\\|[-*|#] \\|#\\+\\)")))
        (forward-line 1))
      (let ((text (replace-in-string (string-trim (buffer-substring start (point))) "[ \t\n]+" " ")))
        (when (string-match symacs-map-caveats text)
          (symacs-map-row "limitation" "" title "DOCUMENTED"
            'org_file "SXCL.org" 'org_line n 'section section
            'limitation text 'evidence "Guide excerpt"))))))

(defun symacs-map-guide ()
  (with-temp-buffer
    (insert (sxcl--file-input (expand-file-name "SXCL.org" symacs-map-root)))
    (goto-char (point-min))
    (let ((n 1) stack title section start line header block)
      (while (not (eobp))
        (cond
         ((looking-at "^#\\+begin_") (setq block t))
         ((looking-at "^#\\+end_") (setq block nil))
         (block)
         ((looking-at "^\\(\\*+\\) +\\(.+\\)$")
          (let ((level (length (match-string 1))) (heading (match-string 2)))
            (symacs-map-doc-body title section line start (point))
            (while (>= (length stack) level) (pop stack))
            (push heading stack)
            (setq title heading section (mapconcat 'identity (reverse stack) " / ")
                  line n start (line-end-position) header nil)))
         ((looking-at "^| ")
          (let ((fields (mapcar 'string-trim (split-string (buffer-substring (1+ (point))
                                                        (1- (line-end-position))) "|"))))
            (cond ((null header) (setq header (car fields)))
                  ((equal header "Stage")
                   (let ((stage (car fields)))
                     (when (string-match "\\]\\[\\([^]]+\\)\\]\\]" stage)
                       (setq stage (match-string 1 stage)))
                     (symacs-map-row "goal" "" stage "CRITERION"
                       'evidence (nth 1 fields) 'org_file "SXCL.org" 'org_line n
                       'section section 'notes (nth 2 fields))))
                  ((equal header "Keep running")
                   (symacs-map-row "architecture" "" (car fields) "KEEP"
                     'notes (concat "Change incrementally: " (nth 1 fields)
                                    ". Defer until a failing example: " (nth 2 fields))
                     'org_file "SXCL.org" 'org_line n 'section section))
                  ((equal header "Group")
                   (symacs-map-row "coverage" "CL" (car fields) "DOCUMENTED"
                     'tests (nth 1 fields) 'notes (nth 2 fields) 'org_file "SXCL.org"
                     'org_line n 'section section)))))
         ((not (looking-at "^|"))
          (setq header nil)
          (when (and title (not (looking-at "^[ \t]*$"))
                     (or (looking-at "^- ")
                         (save-excursion (forward-line -1) (looking-at "^[ \t]*$"))))
            (symacs-map-caveat title section n))))
        (forward-line 1)
        (setq n (1+ n)))
      (symacs-map-doc-body title section line start (point-max)))))

(defun symacs-map-export ()
  (let ((symacs-map-output (generate-new-buffer " *Symacs CSV*"))
        (target (getenv "SXCL_MAP_OUTPUT")))
    (unwind-protect
        (progn
          (with-current-buffer symacs-map-output (buffer-disable-undo))
          (symacs-map-write symacs-map-columns)
          (symacs-map-row "scope" "CL" "ANSI-TEST" "REFERENCE"
            'evidence (getenv "SXCL_MAP_ANSI")
            'notes "DONE covers named tests only. Context roles need a syntax or place check.")
          (symacs-map-row "scope" "ELISP" "GNU Emacs 30.2" "REFERENCE"
            'evidence (getenv "SXCL_MAP_LIBS")
            'notes "Clean batch sessions with the same libraries. Local names are outside the GNU reference.")
          (symacs-map-row "scope" "" "Symacs" "LIVE" 'evidence emacs-version
            'notes "One-based lines and character positions. Declaration locations are static hints. A dependency points from module to related_module.")
          (symacs-map-read-input)
          (symacs-map-guide)
          (symacs-map-library)
          (symacs-map-index)
          (symacs-map-checklist)
          (sxcl--file-output target (with-current-buffer symacs-map-output (buffer-string)) :supersede)
          (message "Symacs exported %d rows to %s" symacs-map-count target))
      (kill-buffer symacs-map-output))))

(symacs-map-export)
