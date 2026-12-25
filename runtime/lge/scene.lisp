;;;; The native display device owns the surface, LGE owns the scene.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :sxcl-runtime)

(defvar sxcl-lge-pane nil)
(defvar sxcl-menu-specs)
(defvar sxcl-tool-specs)

(defclass sxcl-editor-scene (lisp-graphics/ui/runtime:ui-scene)
  ((buffer :initarg :buffer :accessor sxcl-view-buffer)
   (windows :initform nil :accessor sxcl-view-windows)
   (menus :initarg :menus :accessor sxcl-lge-menus)
   (tools :initarg :tools :reader sxcl-lge-tools)
   (echo-height :initform 30 :accessor sxcl-lge-echo-height)
   (menu-buttons :initform nil :accessor sxcl-lge-menu-buttons)
   (tool-buttons :initform nil :accessor sxcl-lge-tool-buttons)))

;; A scene is the live object inspected in the editor. Its LGE host
;; retains the placed controls for hit testing between redisplays.
(defun sxcl-lge-new (buffer)
  (let* ((scene (make-instance 'sxcl-editor-scene :buffer buffer
                               :menus sxcl-menu-specs :tools sxcl-tool-specs))
         (app (lisp-graphics/ui/runtime:make-app :title "Symacs" :scene scene)))
    (lisp-graphics/core:mount scene app)
    scene))

(defun sxcl-lge-release (scene)
  (when scene
    (lisp-graphics/core:unmount scene)
    (setf (sxcl-view-buffer scene) nil (sxcl-view-windows scene) nil)))

(defun sxcl-lge-inspect ()
  "Inspect the current LGE scene and its live editor objects."
  (interactive)
  (inspect sxcl-lge-pane))
