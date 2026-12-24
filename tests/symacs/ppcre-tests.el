;;; ppcre-tests.el --- Run upstream CL-PPCRE on live editor text
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-ppcre-simple (system bmp)
  ;; The upstream simple-tests harness evaluates each form in Latin-1.
  ;; Use the editor reader in place of the harness's Flexi-streams input.
  (let ((dir (expand-file-name "test/" (file-name-directory system)))
        (count 0) (failed 0))
    (sxcl-load-file (expand-file-name "packages.lisp" dir))
    (when bmp
      (sxcl-eval-string "(setf ppcre:*regex-char-code-limit* 65536)"))
    (let ((*package* (sxcl-find-package "CL-PPCRE-TEST"))
          (coding-system-for-read 'iso-8859-1))
      (with-temp-buffer
        (insert-file-contents (expand-file-name "simple" dir))
        (dolist (form (sxcl--read-forms (buffer-string)))
          (setq count (1+ count))
          (condition-case exc
              (unless (car (sxcl-eval-values form))
                (error "Returned nil for %S" form))
            (error
             (setq failed (1+ failed))
             (princ (format "Test %d failed %S
" count exc)))))))
    (princ (format "CL-PPCRE simple (%s) %d/%d passed
"
                   (if bmp "BMP" "default") (- count failed) count))
    (unless (and (> count 0) (zerop failed)) (error "CL-PPCRE simple suite failed"))))

(let ((stage (getenv "SXCL_PPCRE_STAGE")) (*read-eval* t))
  (sxcl-eval-string
   "(require :asdf)
    (asdf:load-asd (elisp:getenv \"SXCL_PPCRE_SYSTEM\"))
    (asdf:load-system :cl-ppcre :force (equal (elisp:getenv \"SXCL_PPCRE_STAGE\") \"build\"))")
  (with-temp-buffer
    (insert "edit foo42")
    (sxcl-eval-string
     "(defparameter *rx* (ppcre:create-scanner \"([a-z]+)([0-9]+)\"))" t)
    (garbage-collect)
    (let ((results
           (sxcl-eval-string
            "(values (multiple-value-list (ppcre:scan *rx* (elisp:buffer-string)))
                     (ppcre:split \"[,:]+\" \"one,two::three\")
                     (multiple-value-list (ppcre:regex-replace-all \"[0-9]+\" \"ab12 cd345\" \"!\"))
                     (multiple-value-list (ppcre:scan-to-strings \"(foo|bar)([0-9]+)\" \"zz bar26\"))
                     (ppcre:all-matches \"(?i)todo\" \"Todo todo TODO\")
                     (ppcre:scan *rx* \"absent\")
                     (ppcre:all-matches-as-strings \"foo(?=[0-9])\" \"foo42 foo\"))" t)))
      (unless (equal results '((5 10 [5 8] [8 10]) ("one" "two" "three")
                               ("ab! cd!" t) ("bar26" ["bar" "26"])
                               (0 4 5 9 10 14) nil ("foo")))
        (error "Unexpected CL-PPCRE results %S" results))
      ;; CL offsets are zero-based. Editor positions start at point-min.
      (let ((beg (aref (nth 2 (car results)) 1))
            (end (aref (nth 3 (car results)) 1)))
        (delete-region (+ (point-min) beg) (+ (point-min) end))
        (goto-char (+ (point-min) beg))
        (insert "43"))
      (unless (equal (buffer-string) "edit foo43")
        (error "Edited the wrong capture"))))
  (with-temp-buffer
    ;; Capture offsets are character indices, even across four-byte text.
    (insert (ucs-char #x10000) (ucs-char #x50000) (ucs-char #x90000) (ucs-char #xd0000))
    (let ((offsets (sxcl-eval-string
                    "(ppcre:scan (string (code-char #x90000)) (elisp:buffer-string))" t)))
      (unless (equal offsets '(2 3 [] []))
        (error "Unexpected supplementary match %S" offsets))))
  (princ (format "CL-PPCRE %s passed matching and buffer edits\n" stage))
  (let ((suite (getenv "SXCL_PPCRE_SUITE")))
    (when (and (equal stage "reload") (member suite '("--simple" "--simple-bmp")))
      (sxcl-ppcre-simple (getenv "SXCL_PPCRE_SYSTEM") (equal suite "--simple-bmp")))))
