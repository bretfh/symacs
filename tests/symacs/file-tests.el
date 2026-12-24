;;; file-tests.el --- File publication, cleanup and reader integration
;; SPDX-License-Identifier: GPL-3.0-or-later

(sxcl-check
 (equal (sxcl-eval-string
         "(multiple-value-bind (path end)
              (parse-namestring \"!!src/file.lisp##\" nil *default-pathname-defaults*
                                :start 2 :end 15)
            (values (namestring path) end))")
        '("src/file.lisp" 15))
 'parse-absolute-end)

(let ((out (expand-file-name "file-test" (getenv "SXCL_BUILD_ROOT"))))
  (unless (file-directory-p out) (make-directory out))
  (dolist (compiled '(nil t))
    (let ((default-directory
           (file-name-as-directory (make-temp-file (expand-file-name "run-" out) t))))
      (sxcl-check
       (equal (sxcl-eval-string
               "(let ((s (make-string-input-stream
                           \"0 (defparameter *from-stream* 42)
                            (setq *readtable* (copy-readtable nil))
                            (in-package :cl)\"))
                      (table *readtable*) (pkg *package*))
                  (read s)
                  (values (load s) (open-stream-p s) (read s nil :done)
                          (symbol-value '*from-stream*)
                          (eq table *readtable*) (eq pkg *package*)))" compiled)
              '(t t :done 42 t t)) 'load-stream-position-and-bindings)
      (sxcl-check
       (equal (sxcl-eval-string
               "(flet ((missing (op)
                         (handler-case (funcall op \"absent.lisp\")
                           (file-error (e) (file-namestring (file-error-pathname e))))))
                  (values (missing #'compile-file) (missing #'load)
                          (load \"absent.lisp\" :if-does-not-exist nil)))" compiled)
              '("absent.lisp" "absent.lisp" nil)) 'load-missing-pathname)
      (sxcl--file-output "local.lisp"
        "(incf *module-load-count*) (provide :test-module) (+ 40 2)" :supersede)
      (sxcl-check
       (equal (sxcl-eval-string
               "(defparameter *module-load-count* 0)
                (let ((*modules* nil) (*load-verbose* t) (*compile-verbose* t)
                      (*load-print* t) (*compile-print* t))
                  (let ((log (with-output-to-string (*standard-output*)
                               (compile-file \"local.lisp\")
                               (require :test-module \"local.sxclc\")
                               (require :test-module \"local.lisp\"))))
                    (values *module-load-count* *modules*
                            (and (search \"Compiling\" log) (search \"Loading\" log)
                                 (search \"42\" log) t)
                            (stringp (file-author \"local.lisp\")))))" compiled)
              '(1 ("TEST-MODULE") t t)) 'compile-load-module)
      (sxcl-check
       (equal
        (sxcl-eval-string
         "(let ((path (pathname \"live.txt\")))
            (with-open-file (s path :direction :output :if-exists :supersede)
              (write-string \"original\" s))
            (catch 'quit
              (with-open-file (s path :direction :output :if-exists :supersede)
                (write-string \"incomplete\" s)
                (elisp:garbage-collect)
                (throw 'quit nil)))
            (with-open-file (s path) (read-line s)))" compiled)
        '("original" t))
       'aborted-replacement)
      (sxcl-check
       (equal
        (sxcl-eval-string
         "(let ((a (open \"collision.txt\" :direction :output :if-exists :error)))
            (write-string \"late\" a)
            (with-open-file (b \"collision.txt\" :direction :output :if-exists :error)
              (write-string \"first\" b))
            (values (handler-case (close a) (file-error () :exists))
                    (open-stream-p a)
                    (with-open-file (in \"collision.txt\") (read-line in))))" compiled)
        '(:exists nil "first"))
       'exclusive-create)
      (sxcl-check
       (equal
        (sxcl-eval-string
         "(let ((p (pathname \"data.txt\")) (*readtable* (copy-readtable)))
            (set-macro-character #\\@ (lambda (s ch) (1+ (read s t nil t))))
            (with-open-file (s p :direction :output)
              (write-line \"discard\" s)
              (clear-output s)
              (write-string \"@41 \" s)
              (force-output s)
              (write-string \"#1=(a . #1#)\" s))
            (with-open-file (s p)
              (let ((answer (read s)) (cycle (read s)))
                (values answer (eq cycle (cdr cycle)) (read s nil :done)))))" compiled)
        '(42 t :done))
       'file-reader)
      (sxcl-check
       (equal (sxcl-eval-string
               "(let ((p (pathname \"client.lisp\")) (unit (pathname \"client.sxclc\")))
                  (with-open-file (s p :direction :output)
                    (write-line \"(defun sxcl-file-client () 42)\" s))
                  (compile-file p :output-file unit)
                  (load unit)
                  (sxcl-file-client))" compiled)
              '(42)) 'pathname-compiler)
      (sxcl-check
       (equal (sxcl-eval-string
               "(let ((*sxcl-logical-hosts* nil))
                  (setf (logical-pathname-translations \"SYS\")
                        (list (list \"**;*.*.*\" (elisp:expand-file-name \"tree/**/*.*\"))))
                  (ensure-directories-exist \"SYS:SITE;LOCAL.TRANSLATIONS\")
                  (with-open-file (s \"SYS:SITE;LOCAL.TRANSLATIONS\" :direction :output)
                    (write '((\"**;*.*.*\" \"SYS:LIB;**;*.*.*\")) :stream s))
                  (load-logical-pathname-translations \"LOCAL\")
                  (ensure-directories-exist \"local:src;demo.lisp\")
                  (with-open-file (s \"LOCAL:SRC;DEMO.LISP\" :direction :output)
                    (write-line \"(defun sxcl-logical-demo () 42)\" s))
                  (compile-file \"LOCAL:SRC;DEMO.LISP\" :output-file \"LOCAL:DEMO.SXCLC\")
                  (load \"LOCAL:DEMO.SXCLC\")
                  (values (sxcl-logical-demo) (length (directory \"LOCAL:**;*.LISP\"))
                          (load-logical-pathname-translations \"LOCAL\")
                          (file-namestring (truename \"LOCAL:SRC;DEMO.LISP\"))))" compiled)
              '(42 1 nil "demo.lisp")) 'logical-files)
      (sxcl-check
       (equal (sxcl-eval-string
               "(setf (logical-pathname-translations \"CYCLE\") '((\"**;*.*.*\" \"CYCLE:**;*.*.*\")))
                (values (handler-case
                            (setf (logical-pathname-translations \"CYCLE\") '((\"bad name\" \"/tmp/\")))
                          (error () :invalid))
                        (handler-case (translate-logical-pathname \"CYCLE:X.LISP\")
                          (file-error (c) (namestring (file-error-pathname c)))))" compiled)
              '(:invalid "CYCLE:X.LISP")) 'logical-translation-errors)
      (sxcl-check
       (equal (sxcl-eval-string
               "(let* ((in (make-string-input-stream \"41 \")) (out (make-string-output-stream))
                       (*standard-input* in) (*standard-output* out)
                       (*terminal-io* (make-two-way-stream in out)))
                  (unwind-protect
                      (progn (dribble \"session.log\") (format t \"~D\" (1+ (read)))
                             (dribble \"session.log\") (write-char #\\! t))
                    (dribble))
                  (values (eq in *standard-input*) (eq out *standard-output*)
                          (get-output-stream-string out)
                          (with-open-file (s \"session.log\") (read-line s))))" compiled)
              '(t t "42!" "41 42!")) 'dribble-append)
      (let ((bytes (apply 'string (mapcar 'int-to-char '(99 97 102 195 169 32 206 187 10)))))
        (let ((coding-system-for-write 'binary))
          (with-temp-buffer
            (insert bytes)
            (write-region (point-min) (point-max) "unicode-in" nil 'silent)))
        (sxcl-check (equal (sxcl-eval-string
                            "(with-open-file (in \"unicode-in\")
                               (with-open-file (out \"unicode-out\" :direction :output)
                                 (write-line (read-line in) out))
                               (file-length in))" compiled)
                           '(7)) 'character-length)
        (sxcl-check (equal bytes (with-temp-buffer
                                   (insert-file-contents-literally "unicode-out")
                                   (buffer-string))) 'file-utf8))
      (sxcl-check
       (equal (sxcl-eval-string
               "(let ((line (with-open-file (in \"unicode-in\") (read-line in))))
                  (with-open-file (s \"seeks\" :direction :output)
                    (write-line line s) (write-line line s) (write-string \"last\" s))
                  (with-open-file (s \"seeks\")
                    (read-line s)
                    (elisp:garbage-collect)
                    (let ((second (read-line s)) (pos (file-position s)))
                      (file-position s 7)
                      (values (string= second line) pos (string= (read-line s) line)
                              (multiple-value-list (read-line s))))))" compiled)
              '(t 14 t ("last" t))) 'multibyte-cursor)
      ;; Keep the caller's directory separate from both modules.
      (make-directory "modules")
      (with-temp-buffer
        (insert "(defparameter *sibling* (file-namestring *load-truename*))")
        (write-region (point-min) (point-max) "modules/child.lisp" nil 'silent))
      (with-temp-buffer
        (insert "(eval-when (:compile-toplevel)\n"
                "  (unless (and (pathnamep *compile-file-pathname*)\n"
                "               (string= (file-namestring *compile-file-truename*) \"parent.lisp\"))\n"
                "    (error \"Missing compiler path\")))\n"
                "#-sxcl (error \"Wrong implementation\")\n"
                "(load (merge-pathnames \"child.lisp\" *load-truename*))\n"
                "(values *sibling* (file-namestring *load-pathname*))")
        (write-region (point-min) (point-max) "modules/parent.lisp" nil 'silent))
      (let ((before *load-pathname*) (compiler *compile-file-pathname*))
        (sxcl-check
         (equal (sxcl-load-file "modules/parent.lisp" compiled)
                '("child.lisp" "parent.lisp")) 'nested-source-load)
        (sxcl-check
         (equal (sxcl-load-file (sxcl-compile-file "modules/parent.lisp"))
                '("child.lisp" "parent.sxclc")) 'nested-bytecode-load)
        (sxcl-check (and (eq *load-pathname* before) (eq *compile-file-pathname* compiler))
                    'restore-load-context))
      (sxcl-check
       (equal
        (sxcl-eval-string
         "(let ((p \"cursor.txt\"))
            (with-open-file (s p :direction :io :if-exists :supersede)
              (write-string \"é2345\" s)
              (finish-output s)
              (file-position s 1)
              (write-string \"XX\" s)
              (file-position s 0)
              (let ((pending (read-line s)))
                (file-position s 4)
                (write-line \"gone\" s)
                (file-position s :end)
                (clear-output s)
                (values pending (file-length s) (file-position s)
                        (file-position s 99) (read-line s)
                        (with-open-file (other p) (read-line other))))))" compiled)
        '("éXX45" 5 1 nil "2345" "é2345"))
       'seek-clear-output)
      (sxcl-check
       (equal
        (sxcl-eval-string
         "(let ((p \"backup.txt\"))
            (with-open-file (s p :direction :output) (write-string \"old\" s))
            (with-open-file (s p :direction :io :if-exists :rename)
              (write-string \"new\" s)
              (finish-output s)
              (file-position s 1)
              (write-string \"EW\" s))
            (with-open-file (s p :direction :output :if-exists :rename)
              (write-string \"latest\" s))
            (values (with-open-file (s p) (read-line s))
                    (with-open-file (s \"backup.txt.bak.1\") (read-line s))
                    (with-open-file (s \"backup.txt.bak\") (read-line s))))" compiled)
        '("latest" "nEW" "old"))
       'exclusive-backup)
      (sxcl-check
       (equal
        (sxcl-eval-string
         "(let ((p \"duplex.txt\"))
            (with-open-file (s p :direction :output)
              (write-string \"a\" s) (finish-output s)
              (write-string \"b\" s) (finish-output s))
            (catch 'cancel
              (with-open-file (s p :direction :io :if-exists :append)
                (write-string \"c\" s)
                (file-position s :start)
                (read-line s)
                (finish-output s)
                (write-string \"def\" s)
                (file-position s :start)
                (throw 'cancel nil)))
            (with-open-file (s p) (read-line s)))" compiled)
        '("abc" t))
       'duplex-abort)
      (sxcl-check
       (equal
        (sxcl-eval-string
         "(let ((p \"binary.bin\"))
            (with-open-file (out p :direction :output :element-type '(signed-byte 24))
              (write-sequence '(-8388608 -1 8388607) out))
            (with-open-file (s p :direction :io :element-type '(signed-byte 24)
                                 :if-exists :overwrite)
              (file-position s 1)
              (write-byte -2 s)
              (finish-output s)
              (file-position s 0)
              (values (equal (stream-element-type s) '(signed-byte 24)) (file-length s)
                      (listen s) (read-byte s) (read-byte s) (read-byte s) (listen s)
                      (handler-case (write-byte 8388608 s) (type-error () :range))
                      (handler-case (read-line s) (stream-error () :binary))
                      (with-open-file (in p :element-type '(unsigned-byte 8))
                        (loop for n = (read-byte in nil) while n collect n))
                      (handler-case (open p :element-type '(unsigned-byte 16))
                        (file-error () :partial)))))" compiled)
        '(t 3 t -8388608 -2 8388607 nil :range :binary
          (0 0 128 254 255 255 255 255 127) :partial))
       'packed-integers)
      (sxcl-check (not (directory-files default-directory nil "\\.sxcl-")) 'no-staging-files))))
(message "SXCL file creation, abort, reader and bytecode checks passed")

(defun sxcl-test-timestamp (path stamp)
  ;; Fixed subsecond timestamps keep these checks independent of scheduler speed.
  (sxcl-check (eq 0 (call-process "touch" nil nil nil "-d" stamp path))
              'set-test-timestamp))

(save-window-excursion
  (let* ((root (make-temp-file (expand-file-name "save-" (getenv "SXCL_BUILD_ROOT")) t))
         (path (expand-file-name "note.txt" root))
         (other (expand-file-name "replacement" root))
         (make-backup-files nil)
         (original-ask (symbol-function 'yes-or-no-p))
         (original-rename (symbol-function 'rename-file))
         sxcl-prompted sxcl-staged sxcl-auto)
    (sxcl--file-output path "before\n" :supersede)
    (sxcl-test-timestamp path "@1720000000.1")
    (find-file path)
    (unwind-protect
        (progn
          (goto-char (point-max))
          (insert "mine\n")
          (sxcl-test-timestamp path "@1720000000.9")
          (sxcl-check (not (verify-visited-file-modtime (current-buffer))) 'subsecond-change)
          (set-visited-file-modtime)
          (sxcl-test-timestamp path "@1720000001.9")
          (sxcl-check (not (verify-visited-file-modtime (current-buffer))) 'one-second-change)
          (set-visited-file-modtime)
          ;; A different inode with the same timestamp and length is a conflict.
          (sxcl--file-output other "theirs\n" :supersede)
          (sxcl-test-timestamp other "@1720000001.9")
          (rename-file other path t)
          (fset 'yes-or-no-p (lambda (prompt) (setq sxcl-prompted t) nil))
          (sxcl-check (and (condition-case nil (progn (save-buffer) nil) (error t))
                           sxcl-prompted (buffer-modified-p)
                           (equal (sxcl--file-input path) "theirs\n"))
                      'decline-external-overwrite)
          (fset 'yes-or-no-p (lambda (prompt) t))
          (save-buffer)
          (sxcl-check (and (not (buffer-modified-p))
                           (verify-visited-file-modtime (current-buffer))
                           (equal (sxcl--file-input path) "before\nmine\n"))
                      'confirmed-save)
          ;; Force both saves to have the same timestamp, even across a second.
          (sxcl-test-timestamp path "@1720000002.1")
          (set-visited-file-modtime)
          (undo-boundary)
          (insert "second\n")
          (let ((file-precious-flag t))
            (fset 'rename-file
                  (lambda (from to &optional overwrite)
                    (setq sxcl-staged from)
                    (error "Simulated rename failure")))
            (sxcl-check (and (condition-case nil (progn (save-buffer) nil) (error t))
                             sxcl-staged (not (file-exists-p sxcl-staged))
                             (buffer-modified-p) (verify-visited-file-modtime (current-buffer))
                             (equal (sxcl--file-input path) "before\nmine\n"))
                        'failed-precious-save)
            (fset 'rename-file original-rename)
            (set-file-modes path #o640)
            (save-buffer)
            (sxcl-check (and (not (buffer-modified-p))
                             (verify-visited-file-modtime (current-buffer))
                             (= (file-modes path) #o640)
                             (equal (sxcl--file-input path) "before\nmine\nsecond\n"))
                        'retry-precious-save))
          (sxcl-test-timestamp path "@1720000002.1")
          (set-visited-file-modtime)
          (undo-boundary)
          (let ((last-command nil)) (undo))
          (sxcl-check (and (buffer-modified-p) (equal (buffer-string) "before\nmine\n"))
                      'undo-across-identical-save-times)
          (save-buffer)
          (undo-boundary)
          (insert "temporary\n")
          (undo-boundary)
          (let ((last-command nil)) (undo))
          (sxcl-check (not (buffer-modified-p)) 'undo-to-latest-save)
          (insert "live edit\n")
          (setq sxcl-auto (make-auto-save-file-name))
          (sxcl--file-output sxcl-auto "recovered\n" :supersede)
          (sxcl-test-timestamp path "@1720000003.1")
          (set-visited-file-modtime)
          (sxcl-test-timestamp sxcl-auto "@1720000003.9")
          (sxcl-check (and (file-newer-than-file-p sxcl-auto path)
                           (not (file-newer-than-file-p path sxcl-auto)))
                      'same-second-auto-save)
          (fset 'yes-or-no-p (lambda (prompt) (rename-file sxcl-auto other t) t))
          (let ((before (buffer-string)) (pos (point)))
            (sxcl-check (and (condition-case nil (progn (recover-file path) nil) (file-error t))
                             (equal before (buffer-string)) (= pos (point))
                             (buffer-modified-p))
                        'failed-recovery-preserves-live-edits))
          (rename-file other sxcl-auto)
          (fset 'yes-or-no-p (lambda (prompt) t))
          (recover-file path)
          (sxcl-check (and (equal (buffer-string) "recovered\n") (buffer-modified-p)
                           (equal (sxcl--file-input path) "before\nmine\n"))
                      'recover-before-saving)
          (save-buffer)
          (kill-buffer (current-buffer)))
      (fset 'rename-file original-rename)
      (fset 'yes-or-no-p original-ask))))
(message "SXCL save conflicts, undo and recovery checks passed")
