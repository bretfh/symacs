;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :sxcl-runtime)

(defun sxcl-lge-strip (kind height specs)
  (lge2/ui:row
   (loop for spec in specs
         collect (if spec
                     (lge2/ui:button (concatenate 'string (if (eq kind :menu) "menu/" "tool/")
                                                  (first spec))
                                     (first spec) kind :arg spec :w (second spec) :h height)
                     (lge2/ui:gap)))
   :h height :w :grow))

(defmethod lge2/ui:action ((scene sxcl-editor-scene) (app lge2/ui:application) kind spec)
  ;; Resolve the command in the active keymap at invocation time.
  (ecase kind
    ((:menu :tools) (sxcl-control-activate kind spec))
    (:choose (sxcl-menu-choose spec))))

(defun sxcl-lge-activate (button)
  (let ((verb (lge2/ui/widget:widget-on button)))
    (when verb
      (lge2/ui:action sxcl-lge-pane (lge2/core:context sxcl-lge-pane)
                      verb (lge2/ui/widget:widget-arg button)))))

(defun sxcl-lge-tool-event (scene kind x y)
  ;; The same LGE control must receive press and release. A release
  ;; outside the button clears capture without running the command.
  (lge2/ui:handle (lge2/core:context scene) (list kind x y)))

(defun sxcl-lge-cancel-input (scene)
  (when (and scene (lge2/core:context scene))
    (lge2/ui:handle (lge2/core:context scene) '(:blur))))

(defun sxcl-lge-hit (scene x y)
  (let ((entry (lge2/ui:inspect-at (lge2/core:context scene) x y)))
    (when (eq (lge2/ui:role entry) :button)
      (first (lge2/ui/widget:widget-arg (lge2/ui:entry-node entry))))))

(defun sxcl-lge-popup (items x y width line-height)
  ;; The editor can reuse rows across menus. Carry only a row index,
  ;; never a command from a previously selected buffer.
  (let* ((children
           (loop for item in items for i from 0
                 collect (if (eq item :separator)
                             (lge2/ui/widget:box :h 2)
                             (lge2/ui:button (format nil "row/~D" i) (car item)
                                             (and (cdr item) :choose)
                                             :arg i :disabled (null (cdr item)) :h line-height))))
         (placed (lge2/ui/layout:arrange (lge2/ui:column children :w :grow)
                                          :x x :y y :width width)))
    (loop for part in (lge2/ui/layout:placed-children placed)
          for top = (lge2/ui/layout:placed-y part)
          collect (list top (+ top (lge2/ui/layout:placed-h part))
                        (lge2/ui/layout:placed-node part)))))
