;;; ppcre-tests.el --- Run upstream CL-PPCRE on live editor text
;; SPDX-License-Identifier: GPL-3.0-or-later

(let ((stage (getenv "SXCL_PPCRE_STAGE")) (out (getenv "SXCL_PPCRE_OUTPUT")))
  (if (equal stage "build")
      (let ((*read-eval* t))
        (sxcl-build-asd (getenv "SXCL_PPCRE_SYSTEM") out))
    (sxcl-load-system out))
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
  (princ (format "CL-PPCRE %s passed matching and buffer edits\n" stage)))
