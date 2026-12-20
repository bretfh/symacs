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
      (sxcl--file-output "local.lisp"
        "(incf *module-load-count*) (provide :test-module) (+ 40 2)" :supersede)
      (sxcl-check
       (equal (sxcl-eval-string
               "(defparameter *module-load-count* 0)
                (let ((*modules* nil) (*load-verbose* t) (*compile-verbose* t)
                      (*load-print* t) (*compile-print* t))
                  (let ((log (with-output-to-string (*standard-output*)
                               (compile-file \"local.lisp\")
                               (require :test-module \"local.lisp.sxclc\")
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
               "(let ((p (pathname \"client.sxcl\")) (unit (pathname \"client.sxclc\")))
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
        (write-region (point-min) (point-max) "modules/child.sxcl" nil 'silent))
      (with-temp-buffer
        (insert "(eval-when (:compile-toplevel)\n"
                "  (unless (and (pathnamep *compile-file-pathname*)\n"
                "               (string= (file-namestring *compile-file-truename*) \"parent.sxcl\"))\n"
                "    (error \"Missing compiler path\")))\n"
                "#-sxcl (error \"Wrong implementation\")\n"
                "(load (merge-pathnames \"child.sxcl\" *load-truename*))\n"
                "(values *sibling* (file-namestring *load-pathname*))")
        (write-region (point-min) (point-max) "modules/parent.sxcl" nil 'silent))
      (let ((before *load-pathname*) (compiler *compile-file-pathname*))
        (sxcl-check
         (equal (sxcl-load-file "modules/parent.sxcl" compiled)
                '("child.sxcl" "parent.sxcl")) 'nested-source-load)
        (sxcl-check
         (equal (sxcl-load-file (sxcl-compile-file "modules/parent.sxcl"))
                '("child.sxcl" "parent.sxclc")) 'nested-bytecode-load)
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
            (values (handler-case
                        (with-open-file (s p :direction :output :if-exists :rename)
                          (write-string \"discard\" s))
                      (file-error () :protected))
                    (with-open-file (s p) (read-line s))
                    (with-open-file (s \"backup.txt.bak\") (read-line s))))" compiled)
        '(:protected "nEW" "old"))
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
