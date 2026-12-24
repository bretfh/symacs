;;; bench.el --- Compiled editor workloads -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Compile this file separately in each editor. Keep the same bytecode loop
;; around both sets of SXEmacs callbacks. GNU uses lexical bytecode.
(defmacro bench-define (name args &rest body)
  (if (equal (getenv "SXCL_BENCH") "sxcl")
      `(sxcl-defun ,name ,args ,@body)
    `(defun ,name ,args ,@body)))

(bench-define bench-step (x) (1+ x))

(defmacro bench-setup ()
  (let ((mode (getenv "SXCL_BENCH")))
    `(progn
       (bench-define bench-counter ()
         (,(if (equal mode "sx") 'lexical-let 'let) ((n 0))
           (function (lambda () (setq n (1+ n))))))
       (bench-define bench-pair (x)
         (,(if (equal mode "sxcl") 'values 'cons) (+ x 3) 2)))))
(bench-setup)

(defmacro bench-unpack (x)
  (if (equal (getenv "SXCL_BENCH") "sxcl")
      `(sxcl (multiple-value-bind (a b) (bench-pair ,x) (- a b)))
    `(let ((pair (bench-pair ,x))) (- (car pair) (cdr pair)))))

(bench-define bench-edit (x m)
  (insert "x")
  (if (= (marker-position m) 3)
      (progn (delete-char -1) (1+ x))
    (error "Marker did not move")))

(defmacro bench-loop (name setup step)
  `(defun ,name (count)
     (let ((x 0) ,@setup)
       (while (> count 0)
         (setq x ,step count (1- count)))
       x)))

(bench-loop bench-named nil (bench-step x))
(bench-loop bench-captured ((fn (bench-counter))) (funcall fn))
(bench-loop bench-values nil (bench-unpack x))
(bench-loop bench-buffer ((m (copy-marker 2))) (bench-edit x m))

(defun bench-time (fn n)
  (let* ((start (current-time))
         (result (funcall fn n))
         (end (current-time)))
    (unless (= n result) (error "Bad result from %s: %s" fn result))
    (+ (* 1000000 (+ (* 65536 (- (car end) (car start)))
                     (- (nth 1 end) (nth 1 start))))
       (- (nth 2 end) (nth 2 start)))))

(defun bench-measure (label fn)
  (let ((n 1024))
    (while (and (< n 16777216) (< (bench-time fn n) 50000))
      (setq n (* 2 n)))
    (dotimes (_ 7)
      (princ (format "sample %s %d %d\n" label n (bench-time fn n))))))

(princ (format "# %s gc-cons-threshold=%d\n" emacs-version gc-cons-threshold))
(bench-measure "named" 'bench-named)
(bench-measure "captured" 'bench-captured)
(bench-measure "pair" 'bench-values)
(with-temp-buffer
  (buffer-disable-undo)
  (insert "a")
  (goto-char 1)
  (bench-measure "edit" 'bench-buffer)
  (unless (and (= (point) 1) (equal (buffer-string) "a"))
    (error "Edit left the buffer changed")))
