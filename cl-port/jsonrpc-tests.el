;;; jsonrpc-tests.el --- Exercise GNU jsonrpc over real process pipes -*- lexical-binding: t; coding: utf-8 -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'timer)
(require 'jsonrpc)

(defun sxcl-test-rpc ()
  (let* ((name "sxcl-rpc")
         (p (make-process :name name :command (list "python3" "-u" (getenv "SXCL_RPC_PEER"))
                          :noquery t :coding '(utf-8-unix . utf-8-unix)
                          :connection-type 'pipe
                          :stderr (get-buffer-create (format "*%s stderr*" name))))
         events
         (conn (make-instance 'jsonrpc-process-connection :name name :process p
                              :events-buffer-config '(:size 0)
                              :notification-dispatcher
                              (lambda (_conn method params)
                                (push (list method params) events))))
         (data (list :text "hé λ東😀" :flag :json-false :nums [1 2 nil])))
    (unwind-protect
        (let ((reply (jsonrpc-request conn 'echo data :timeout 4)))
          (unless (and (equal reply data)
                       (equal events '((progress [2]) (progress [1]))))
            (error "Incorrect response or event order %S %S" reply events))
          (prin1 events)
          (terpri)
          (jsonrpc-notify conn :note [7])
          (condition-case problem
              (error "Expected error, received %S"
                     (jsonrpc-request conn :failure nil :timeout 3))
            (jsonrpc-error
             (prin1 (list (cdr (assq 'jsonrpc-error-code (cdr problem)))
                          (cdr (assq 'jsonrpc-error-data (cdr problem)))))
             (terpri)))
          (let ((seen nil) (tries 150))
            (jsonrpc-async-request conn :later data :timeout 3
                                   :success-fn (lambda (x) (setq seen x)))
            (garbage-collect)
            (while (and (null seen) (> tries 0))
              (accept-process-output nil 0.02)
              (setq tries (1- tries)))
            (unless (equal seen data) (error "Missing async reply"))
            (princ "async\n"))
          (condition-case problem
              (error "Expected timeout, received %S"
                     (jsonrpc-request conn :ignore nil :timeout 0.04))
            (jsonrpc-error
             (prin1 (cdr (assq 'jsonrpc-error-message (cdr problem))))
             (terpri)))
          (unless (equal data (jsonrpc-request conn :later data :timeout 3))
            (error "Connection lost after timeout")))
      (set-process-sentinel p nil)
      (delete-process p))))

(defun sxcl-test-native-json ()
  (with-temp-buffer
    (insert "aλ東😀")
    (narrow-to-region 2 3)
    (prin1 (list (string-bytes "aλ東😀")
                 (mapcar #'byte-to-position (number-sequence 0 12))
                 (mapcar #'position-bytes (number-sequence 0 7))))
    (terpri))
  (dolist (text '("[]" "{}" "true" "-0.025e+2" "null" "[01]" "-02" "1." "1e"
                  "1E309" "true X" "" "[1" "[1,]" "{\"x\":1,\"x\":2}" "\"\\uDE01\""
                  "\"\\uD812x\"" "\"a\nb\"" "\"\\z\"" "\"\\u0xxx\"" "\"\\u" "12345678901234567890123456"))
    (prin1 (list (condition-case e (json-parse-string text :object-type 'plist)
                   (error (car e)))
                 (with-temp-buffer
                   (insert ">" text " ")
                   (goto-char 2)
                   (list (condition-case e (json-parse-buffer :object-type 'alist)
                           (error (car e))) (point)))))
    (terpri))
  (let ((text "{\"x\":[1,2,null,false],\"str\":\"\\uD83D\\uDE00\"}"))
    (let ((parsed (json-parse-string text :null-object 'none :false-object 'no
                                     :array-type 'list)))
      (prin1 (list (gethash "x" parsed) (equal "😀" (gethash "str" parsed))))
      (terpri))
    (with-temp-buffer
      (insert ">")
      (let ((obj (json-parse-string text :object-type 'plist)))
        (json-insert obj)
        (goto-char 2)
        (prin1 (list (equal obj (json-parse-buffer :object-type 'plist)) (eobp)))
        (terpri))))
  (dolist (obj '(nil t :false :null :bad (:x 1 :x 2) (:x 1 :y) (("bad" . 1))
                     ((a . 1) (b . 2)) [1 false] [true] [1 nil -0.5 "\n\t\b\f\r/"]))
    (prin1 (condition-case e (json-serialize obj) (error (car e))))
    (terpri))
  (let ((shared (vector 1)))
    (prin1 (json-serialize (vector shared shared)))
    (terpri)
    (aset shared 0 shared)
    (with-temp-buffer
      (insert "unchanged")
      (condition-case nil (json-insert shared) (error nil))
      (unless (equal (buffer-string) "unchanged") (error "Partial insertion"))))
  (prin1 (cl-destructuring-bind (&key _key value ((:_test explicit)))
             '(:key :value :value 42 :_test t)
           (list _key value explicit)))
  (terpri))
