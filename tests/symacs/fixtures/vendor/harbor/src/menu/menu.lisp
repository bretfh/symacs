(defpackage #:harbor/menu
  (:use #:cl)
  (:local-nicknames (#:g #:harbor/graph) (#:ui #:harbor/ui) (#:mode #:harbor/mode)
                    (#:wm #:harbor/wm))
  (:export #:popup #:popup-close #:popup-open-p #:popup-items #:popup-index
           #:popup-next #:popup-previous #:popup-choose #:popup-choose-at
           #:menu-rows #:enabledp))
(in-package #:harbor/menu)

(defclass open-popup ()
  ((name     :initarg :name     :reader popup-name)
   (items    :initarg :items    :reader popup-items)
   (on-close :initarg :on-close :reader on-close :initform nil)
   (index    :initform (g:make-cell nil) :reader index)))

(defvar *open* (g:name-place 'popup (g:make-cell nil)))

(defun %now () (g:value *open*))

(defun enabledp (item) (and (consp item) (cdr item) t))

(defun popup-open-p (&optional name)
  (let ((it (%now)))
    (and it (or (null name) (string= (princ-to-string name) (popup-name it))) t)))

(defun popup-index ()
  (let ((it (%now))) (and it (g:value (index it)))))

(defun %enabled-positions (items)
  (loop :for item :in items :for i :from 0 :when (enabledp item) :collect i))

(defun menu-rows (items &key (index nil) (choose #'popup-choose-at))
  (apply #'ui:column :class "menu" :align :stretch
         (loop :for item :in items
               :for i :from 0
               :collect (let ((i i))
                          (cond ((eq item :separator)
                                 (ui:rule :class "menu-separator"))
                                ((enabledp item)
                                 (ui:button :class (list "menu-item" (when (eql i index) "on"))
                                            :on-click (lambda () (funcall choose i))
                                            (ui:label (car item) :class "menu-label")))
                                (t
                                 (ui:row :class "menu-item off"
                                         (ui:label (car item) :class "menu-label"))))))))

(defun %tree ()
  (let ((it (%now)))
    (if it
        (menu-rows (popup-items it) :index (g:value (index it)))
        (ui:label ""))))

(defun popup (name items &key (x 0) (y 0) on-close)
  (when (%now) (popup-close))
  (let ((it (make-instance 'open-popup :name (princ-to-string name) :items items
                                       :on-close on-close)))
    (setf (g:value *open*) it)
    (setf (mode:current-mode) 'popping)
    (ui:create-surface "popup" #'%tree :left x :top y :keyboard t :visible t)
    it))

(defun popup-close ()
  (let ((it (%now)))
    (when it
      (setf (g:value *open*) nil)
      (ui:forget-surface "popup")
      (mode:settle)
      (when (on-close it) (funcall (on-close it)))
      it)))

(defun %step (by)
  (let* ((it (%now))
         (all (and it (%enabled-positions (popup-items it)))))
    (when all
      (let* ((at (position (g:value (index it)) all))
             (next (cond (at (nth (mod (+ at by) (length all)) all))
                         ((plusp by) (first all))
                         (t (car (last all))))))
        (setf (g:value (index it)) next)))
    t))

(defun popup-next () (%step 1))
(defun popup-previous () (%step -1))

(defun popup-choose-at (i)
  (let* ((it (%now))
         (item (and it (nth i (popup-items it)))))
    (when (enabledp item)
      (popup-close)
      (funcall (g:as-handler (cdr item))))
    t))

(defun popup-choose ()
  (let ((at (popup-index)))
    (if at (popup-choose-at at) (popup-close))
    t))

(mode:define-mode popping (mode:mode))

(setf (mode:surface-mode "popup") 'popping)

(dolist (each '(("Escape" popup-close) ("C-g" popup-close)
                ("Down" popup-next) ("C-n" popup-next)
                ("Up" popup-previous) ("C-p" popup-previous)
                ("RET" popup-choose) ("space" popup-choose)))
  (destructuring-bind (chord does) each
    (mode:define-key 'popping chord (symbol-function does))))

(wm:add-hook wm:*interaction-hook*
             (lambda (what)
               (declare (ignore what))
               (when (%now) (popup-close))))
