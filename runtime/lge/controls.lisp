;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :sxcl-runtime)

(defun sxcl-lge-strip (kind height specs)
  (lisp-graphics/ui/runtime:row
   (loop for spec in specs
         collect (if spec
                     (lisp-graphics/ui/runtime:button (concatenate 'string (if (eq kind :menu) "menu/" "tool/")
                                                  (first spec))
                                     (first spec) kind :arg spec :w (second spec) :h height)
                     (lisp-graphics/ui/runtime:gap)))
   :h height :w :grow))

(defmethod lisp-graphics/ui/runtime:action ((scene sxcl-editor-scene) (app lisp-graphics/ui/runtime:application) kind spec)
  ;; Resolve the command in the active keymap at invocation time.
  (ecase kind
    ((:menu :tools) (sxcl-control-activate kind spec))
    (:choose (sxcl-menu-choose spec))))

(defun sxcl-lge-activate (button)
  (let ((verb (lisp-graphics/ui/widget:widget-on button)))
    (when verb
      (lisp-graphics/ui/runtime:action sxcl-lge-pane (lisp-graphics/core:context sxcl-lge-pane)
                      verb (lisp-graphics/ui/widget:widget-arg button)))))

(defun sxcl-lge-tool-event (scene kind x y)
  ;; The same LGE control must receive press and release. A release
  ;; outside the button clears capture without running the command.
  (lisp-graphics/ui/runtime:handle (lisp-graphics/core:context scene) (list kind x y)))

(defun sxcl-lge-cancel-input (scene)
  (when (and scene (lisp-graphics/core:context scene))
    (lisp-graphics/ui/runtime:handle (lisp-graphics/core:context scene) '(:blur))))

(defun sxcl-lge-hit (scene x y)
  (let ((entry (lisp-graphics/ui/runtime:inspect-at (lisp-graphics/core:context scene) x y)))
    (when (eq (lisp-graphics/ui/runtime:role entry) :button)
      (first (lisp-graphics/ui/widget:widget-arg (lisp-graphics/ui/runtime:entry-node entry))))))

(defun sxcl-lge-popup (items x y width line-height)
  ;; The editor can reuse rows across menus. Carry only a row index,
  ;; never a command from a previously selected buffer.
  (let* ((children
           (loop for item in items for i from 0
                 collect (if (eq item :separator)
                             (lisp-graphics/ui/widget:box :h 2)
                             (lisp-graphics/ui/runtime:button (format nil "row/~D" i) (car item)
                                             (and (cdr item) :choose)
                                             :arg i :disabled (null (cdr item)) :h line-height))))
         (placed (lisp-graphics/ui/layout:arrange (lisp-graphics/ui/runtime:column children :w :grow)
                                          :x x :y y :width width)))
    (loop for part in (lisp-graphics/ui/layout:placed-children placed)
          for top = (lisp-graphics/ui/layout:placed-y part)
          collect (list top (+ top (lisp-graphics/ui/layout:placed-h part))
                        (lisp-graphics/ui/layout:placed-node part)))))
