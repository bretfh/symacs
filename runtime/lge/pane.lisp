;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :sxcl-runtime)

(lisp-graphics/ui/widget:defwidget sxcl-viewport)
(lisp-graphics/ui/widget:defwidget sxcl-echo)

(defmethod lisp-graphics/ui/runtime:view ((scene sxcl-editor-scene) (host lisp-graphics/ui/runtime:application))
  (lisp-graphics/ui/runtime:column
   (list (sxcl-lge-strip :menu 31 (sxcl-lge-menus scene))
         (sxcl-lge-strip :tools 36 (sxcl-lge-tools scene))
         (sxcl-viewport :id "buffer" :w :grow :h :grow)
         (sxcl-echo :id "echo" :w :grow :h (sxcl-lge-echo-height scene)))
   :w :grow :h :grow))

(defun sxcl-lge-layout (scene)
  ;; Compose once per geometry change. A cursor blink or buffer edit
  ;; reuses these placements, including LGE's clipped hit rectangles.
  (let ((app (lisp-graphics/core:context scene)) menu tools)
    (lisp-graphics/core:invalidate scene)
    (lisp-graphics/core:drive scene)
    (dolist (entry (lisp-graphics/ui/runtime:app-controls app))
      (let* ((node (lisp-graphics/ui/runtime:entry-node entry))
             (kind (lisp-graphics/ui/widget:widget-on node)))
        (when kind
          (let* ((bounds (lisp-graphics/ui/runtime:bounds entry))
                 (x (first bounds))
                 (button (list (first (lisp-graphics/ui/widget:widget-arg node))
                               x (+ x (third bounds)) node)))
            (if (eq kind :menu) (push button menu) (push button tools))))))
    (setf (sxcl-lge-menu-buttons scene) menu (sxcl-lge-tool-buttons scene) tools)
    (let ((view (lisp-graphics/ui/runtime:target app "buffer")))
      (if view (cddr (lisp-graphics/ui/runtime:bounds view)) (list (lisp-graphics/ui/runtime:app-width app) 1)))))

(defun sxcl-lge-resize (scene width height &optional (echo-height 30))
  (let ((app (lisp-graphics/core:context scene)))
    (setf (lisp-graphics/ui/runtime:app-width app) width (lisp-graphics/ui/runtime:app-height app) height
          (sxcl-lge-echo-height scene) echo-height))
  (sxcl-lge-layout scene))

(defun sxcl-lge-resize-echo (scene height)
  (setf (sxcl-lge-echo-height scene) height)
  (sxcl-lge-layout scene))

(defun sxcl-lge-set-menus (scene titles width)
  (if (equal titles (sxcl-lge-menus scene))
      nil
      (progn (setf (sxcl-lge-menus scene) titles
                   (lisp-graphics/ui/runtime:app-width (lisp-graphics/core:context scene)) width)
             (sxcl-lge-layout scene))))

;; Use the editor's native shaped display rows and existing face cache.
;; A backend specialized on the editor scene leaves LGE's headless
;; measurement pass free of any drawing or Wayland dependencies.
(defmethod lisp-graphics/ui/layout:paint ((node sxcl-viewport) (scene sxcl-editor-scene) placed bounds)
  (sxcl-view-lines (sxcl-view-windows scene) (third bounds) (second bounds) (fourth bounds)))

(defmethod lisp-graphics/ui/layout:paint ((node sxcl-echo) (scene sxcl-editor-scene) placed bounds)
  (let ((hint (case major-mode
                (sxcl-debugger-mode "e  Eval in frame    I  Condition    R  Restart    .  Expression    d  Definition    M-,  Back")
                (sxcl-inspector-mode
                 (if (typep (sxcl-inspected-object sxcl-inspection-state) '(or condition restart))
                     "RET  Follow    R  Restart    b  Back    d  Definition    q  Close"
                   "RET  Follow     b  Back     e  Edit     d  Definition     q  Close"))
                (sxcl-values-mode "RET  Inspect     g  Repeat     d  Source     q  Close")
                (sxcl-mode "C-c C-e  Values     C-c C-i  Inspect     C-c C-d  Debug")
                (otherwise "M-x  Command     C-x C-f  Open file     C-x C-s  Save"))))
    (sxcl-view-message (third bounds) (second bounds) hint)))

(defun sxcl-lge-paint (scene buffer windows)
  (setf (sxcl-view-buffer scene) buffer (sxcl-view-windows scene) windows)
  (let* ((app (lisp-graphics/core:context scene)) (width (lisp-graphics/ui/runtime:app-width app)))
    (sxcl-paint-strip :menu width (sxcl-lge-menu-buttons scene))
    (sxcl-paint-strip :tools width (sxcl-lge-tool-buttons scene))
    (dolist (id '("buffer" "echo"))
      (let ((entry (lisp-graphics/ui/runtime:target app id)))
        (when entry
          (lisp-graphics/ui/layout:paint (lisp-graphics/ui/runtime:entry-node entry) scene
                                (lisp-graphics/ui/runtime:entry-placed entry) (lisp-graphics/ui/runtime:bounds entry))))))
  (sxcl-menu-paint))
