;;; versions-tests.el --- Print comparable GNU Elisp results for check-versions
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-test-versions ()
  (dolist (s '("0" ".5" "1." "1.02.3" "23.4.0.5" "1-42" "1_3" "1+4"
               "1snapshot" "1.CVS" "1-git" "1 bzr" "1_svn" "1+hg" "1darcs"
               "1-unknown" "1alpha" "1.Beta2" "1-pre12" "1RC4" "1a" "1.Z"
               "0.9 Alpha3" "12.0-rc1.0" "1.00000000000000000000000000002"
               "" nil 3 ".a!" "alpha3.2" "7.3prepre2" "1..0" "22.8X3"
               "1.0-beta.3" "v1.0" "SXEmacs: v3.5.2"))
    (prin1 (list s (condition-case problem (version-to-list s)
                     (error (car problem)))))
    (terpri))
  (let ((versions '(".5" "1snapshot" "1alpha" "1beta" "1pre" "1rc" "1rc2"
                    "1" "1.0" "1.0.0" "1a" "1.1" "2.0")))
    (dolist (a versions)
      (dolist (b versions)
        (let ((x (version-to-list a)) (y (version-to-list b)))
          (prin1 (list a b (version< a b) (version<= a b) (version= a b)
                       (version-list-< x y) (version-list-<= x y)
                       (version-list-= x y)))
          (terpri)))))
  (let ((version-separator "::")
        (version-regexp-alist '(("^milestone$" . -6)))
        (case-fold-search nil))
    (string-match "s\\(ave\\)" "save")
    (prin1 (list (version-to-list "::1::2MILESTONE3")
                 (match-string 1 "save") case-fold-search))
    (terpri))
  (prin1 (list (version-list-= nil '(0 0))
               (version-list-< '(1 0 -1) '(1))
               (version-list-<= '(1) '(1 0 1))
               (version-list-not-zero '(0 0 -3))
               (version-list-not-zero nil)))
  (terpri))
