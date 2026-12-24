;;; json-tests.el --- Shared text in two JSON implementations -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'json)

(defun sxcl-test-json ()
  (dolist (object-type '(alist plist hash-table))
    (let* ((json-object-type object-type)
           (obj (json-read-from-string
                 "{\"x\":[1,2,3],\"text\":\"a\\nb\",\"ok\":true,\"void\":null,\"off\":false}")))
      (prin1 (list object-type
                   (cond ((eq object-type 'hash-table) (gethash "x" obj))
                         ((eq object-type 'plist) (plist-get obj :x))
                         (t (cdr (assq 'x obj))))
                   (unless (eq object-type 'hash-table) (json-encode obj))))
      (terpri)))
  (prin1 (json-encode (json-read-from-string "[{},[],[1,2],-12,4.5,true,false,null]")))
  (terpri))

(defun sxcl-test-json-buffer ()
  (let ((*read-eval* t))
    (sxcl-eval-string "(require :asdf)
      (asdf:load-asd (elisp:getenv \"SXCL_JSON_SYSTEM\")) (asdf:load-system :st-json)"))
  (with-temp-buffer
    (sxcl-eval-string
     "(elisp:insert (st-json:write-json-to-string
         (st-json:jso \"name\" \"sxcl\" \"ok\" :true \"values\" (list 1 2 3))))" t)
    (goto-char (point-min))
    (let* ((json-object-type 'alist)
           (data (json-read)))
      (unless (and (equal (cdr (assq 'name data)) "sxcl")
                   (eq (cdr (assq 'ok data)) t) (eobp))
        (error "GNU json.el failed to read CL output %S" data))
      (aset (cdr (assq 'values data)) 1 42)
      (erase-buffer)
      (insert (json-encode data)))
    (garbage-collect)
    (unless (equal (sxcl-eval-string
                    "(let ((object (st-json:read-json-from-string (elisp:buffer-string))))
                       (values (st-json:getjso \"name\" object)
                               (st-json:getjso \"values\" object)
                               (st-json:getjso \"ok\" object)))" t)
                   '("sxcl" (1 42 3) :true))
      (error "CL failed to read Elisp output %s" (buffer-string))))
  (princ "ST-JSON and GNU json.el exchanged a live editor buffer.\n"))
