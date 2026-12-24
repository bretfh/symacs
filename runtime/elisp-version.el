;;; elisp-version.el --- Package version comparisons for the editor
;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar version-separator "."
  "Literal separator between numeric components of an Elisp version.")

(defvar version-regexp-alist
  '(("^[-._+ ]?\\(snapshot\\|unknown\\|cvs\\|git\\|bzr\\|svn\\|hg\\|darcs\\)$" . -4)
    ("^[-._+]$" . -4)
    ("^[-._+ ]?alpha$" . -3)
    ("^[-._+ ]?beta$" . -2)
    ("^[-._+ ]?\\(pre\\|rc\\)$" . -1))
  "Ordered rules mapping version qualifiers to ranks below a release.")

(defun sxcl-version--rank (suffix last version)
  (let ((rules version-regexp-alist))
    (while (and rules (not (string-match (caar rules) suffix)))
      (setq rules (cdr rules)))
    (cond (rules (cdar rules))
          ;; A final letter denotes a patch, so 1.0b follows 1.0a.
          ((and last (string-match "^[-._+ ]?\\([a-z]\\)$" suffix))
           (1+ (- (char-int (downcase (aref suffix (match-beginning 1))))
                  (char-int ?a))))
          (t (error "Invalid version syntax: `%s'" version)))))

(defun version-to-list (version)
  "Parse VERSION into integers, preserving prerelease qualifiers.
For the editor's own SXEmacs banner use its release tag, without the
Git revision suffix.  The editor still reports its real identity."
  (unless (stringp version) (error "Version must be a string"))
  (save-match-data
    (when (and (equal version emacs-version)
               (string-match
                "\\`SXEmacs: v?\\([0-9]+\\(\\.[0-9]+\\)+\\)\\(-[0-9]+-g[0-9a-f]+\\|-no_git_version\\)?\\'"
                version))
      (setq version (match-string 1 version)))
    (let ((width (length version-separator))
          (case-fold-search t) (offset 0) result)
      (when (and (<= width (length version))
                 (string= version-separator (substring version 0 width)))
        (setq version (concat "0" version)))
      (unless (string-match "^[0-9]" version)
        (error "Invalid version syntax: `%s' (must start with a number)" version))
      ;; Each pass consumes one number and its entire following qualifier.
      (while (< offset (length version))
        (unless (eq offset (string-match "\\([0-9]+\\)\\([^0-9]*\\)" version offset))
          (error "Invalid version syntax: `%s'" version))
        (let ((digits (match-string 1 version)) (suffix (match-string 2 version)))
          (setq offset (match-end 0))
          (push (string-to-number digits) result)
          (unless (or (string= suffix "") (string= suffix version-separator))
            (push (sxcl-version--rank suffix (= offset (length version)) version) result))))
      (nreverse result))))

(defun version-list-not-zero (parts)
  "Return the first nonzero member of PARTS, or zero."
  (while (and parts (zerop (car parts))) (setq parts (cdr parts)))
  (or (car parts) 0))

(defun sxcl-version--compare (a b)
  ;; A missing component counts as zero, even before a negative suffix.
  (while (and a b (= (car a) (car b)))
    (setq a (cdr a) b (cdr b)))
  (cond ((null b) (version-list-not-zero a))
        ((null a) (- (version-list-not-zero b)))
        ((< (car a) (car b)) -1)
        (t 1)))

(defun version-list-< (a b)
  "Return t if version list A precedes B."
  (< (sxcl-version--compare a b) 0))

(defun version-list-<= (a b)
  "Return t if version list A precedes or equals B."
  (<= (sxcl-version--compare a b) 0))

(defun version-list-= (a b)
  "Return t if version lists A and B agree, ignoring trailing zeros."
  (zerop (sxcl-version--compare a b)))

(defun version< (a b)
  "Return t if version string A precedes B."
  (version-list-< (version-to-list a) (version-to-list b)))

(defun version<= (a b)
  "Return t if version string A precedes or equals B."
  (version-list-<= (version-to-list a) (version-to-list b)))

(defun version= (a b)
  "Return t if version strings A and B agree, ignoring trailing zeros."
  (version-list-= (version-to-list a) (version-to-list b)))
