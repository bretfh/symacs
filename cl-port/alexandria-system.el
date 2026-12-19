;;; alexandria-system.el --- Alexandria component graph for external checks
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun sxcl-test-alexandria-units (root)
  ;; Read the first DEFSYSTEM as data. This adapter knows Alexandria's
  ;; two modules and its file dependencies. No ASDF code is executed.
  (let ((system (car (read-from-string
                      (sxcl--file-input (expand-file-name "alexandria.asd" root)))))
        units)
    (unless (equal (cadr system) "alexandria") (error "Expected Alexandria"))
    (dolist (module (plist-get (cddr system) :components))
      (when (eq (car module) :module)
        (let ((prefix (concat (cadr module) ".")))
          (dolist (file (plist-get (cddr module) :components))
            (when (eq (car file) :file)
              (let ((deps (mapcar (lambda (dep) (concat prefix dep))
                                  (plist-get (cddr file) :depends-on))))
                (when (and (equal (cadr module) "alexandria-2")
                           (equal (cadr file) "package"))
                  (push "alexandria-1.package" deps))
                (push (list* (concat prefix (cadr file))
                             (expand-file-name (concat (cadr module) "/" (cadr file) ".lisp") root)
                             deps) units)))))))
    (unless (= (length units) 22) (error "Unexpected Alexandria component list"))
    (nreverse units)))
