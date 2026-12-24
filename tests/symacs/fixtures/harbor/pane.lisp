;;;; A Harbor tree containing the SXEmacs frame. GPL-3.0-or-later
(defclass sxcl-viewport (harbor/ui:widget)
  ((buffer :accessor sxcl-view-buffer :initarg :buffer)
   (windows :accessor sxcl-view-windows :initform nil)))

(defclass sxcl-strip (harbor/ui:row)
  ((kind :initarg :kind :reader sxcl-strip-kind)
   (controls :initform nil :accessor sxcl-strip-controls)))

(defun sxcl-harbor-strip (kind height specs)
  (make-instance 'sxcl-strip :kind kind :spacing 0 :align :stretch
    :min-height height
    :parts (mapcar
             (lambda (spec)
               (if spec
                   (make-instance 'harbor/ui:action :min-width (second spec)
                     :hint (first spec)
                     :on-click (lambda () (sxcl-control-activate kind spec)))
                   (make-instance 'harbor/ui:widget :expand 1)))
             specs)))

;; Keep the editor's command symbols out of the drawing medium. The
;; closures call back into the current command map at activation time.
(defun sxcl-harbor-activate (button)
  (funcall (harbor/ui:on-click button)))

(defun sxcl-harbor-controls (strip)
  (loop :for button :in (harbor/ui:parts strip)
        :when (harbor/ui:hint button)
        :collect (list (harbor/ui:hint button) (harbor/ui:left button)
                       (harbor/ui:right button) button)))

(defun sxcl-harbor-popup (items x y width line-height)
  (let ((menu (harbor/menu:menu-rows items :choose #'sxcl-menu-choose)))
    (loop :for part :in (harbor/ui:parts menu)
          :for item :in items
          :do (setf (harbor/ui:min-height part)
                    (if (eq item :separator) 2 line-height)))
    (harbor/ui:with-pass
      (harbor/ui:lay menu sxcl-harbor-medium x y width 0))
    (loop :for part :in (harbor/ui:parts menu)
          :collect (list (harbor/ui:top part) (harbor/ui:bottom part) part))))
(defclass sxcl-echo (harbor/ui:label) ())

(defvar sxcl-harbor-pane nil)
(defvar sxcl-harbor-medium (make-instance 'harbor/ui:medium))

(defun sxcl-harbor-new (buffer)
  (let ((view (make-instance 'sxcl-viewport :buffer buffer :expand 1))
        (menu (sxcl-harbor-strip :menu 31 sxcl-menu-specs))
        (tools (sxcl-harbor-strip :tools 36 sxcl-tool-specs))
        (echo (make-instance 'sxcl-echo :text "C-c C-e  Values     C-c C-i  Inspect     C-c C-d  Debug"
                             :min-height 30)))
    (make-instance 'wayland:pane :name "SXCL" :shell nil
                   :tree (make-instance 'harbor/ui:column :align :stretch
                                        :parts (list menu tools view echo)))))

(defun sxcl-harbor-view (pane)
  (third (harbor/ui:parts (wayland:tree pane))))

(defun sxcl-harbor-set-menus (pane titles width)
  ;; Preserve the viewport, splits, toolbar and echo area on mode changes.
  (let* ((parts (harbor/ui:parts (wayland:tree pane)))
         (strip (sxcl-harbor-strip :menu 31 titles)))
    (harbor/ui:with-pass
      (harbor/ui:lay strip sxcl-harbor-medium 0 0 width 31))
    (setf (sxcl-strip-controls strip) (sxcl-harbor-controls strip)
          (car parts) strip)))

(defun sxcl-harbor-resize (pane width height &optional (echo-height 30))
  (setf (harbor/ui:min-height (car (last (harbor/ui:parts (wayland:tree pane)))))
        echo-height)
  (wayland:%sized pane width height)
  (harbor/ui:with-pass
    (harbor/ui:lay (wayland:tree pane) sxcl-harbor-medium
                   0 0 (wayland:width pane) (wayland:height pane)))
  ;; Button coordinates only change when the strips are laid out.
  (let ((parts (harbor/ui:parts (wayland:tree pane))))
    (dolist (strip (list (first parts) (second parts)))
      (setf (sxcl-strip-controls strip) (sxcl-harbor-controls strip))))
  (setf (wayland:dirty pane) t)
  (let ((view (sxcl-harbor-view pane)))
    (list (harbor/ui:width view) (harbor/ui:height view))))

(defun sxcl-harbor-resize-echo (pane height)
  ;; A change to the number of completion rows only moves the boundary
  ;; between the flexible viewport and the bottom-aligned echo area.
  (let* ((parts (harbor/ui:parts (wayland:tree pane)))
         (view (third parts)) (echo (fourth parts))
         (width (wayland:width pane)) (top (harbor/ui:top view))
         (span (max 1 (- (wayland:height pane) top height))))
    (setf (harbor/ui:min-height echo) height)
    (harbor/ui:with-pass
      (harbor/ui:lay view sxcl-harbor-medium 0 top width span)
      (harbor/ui:lay echo sxcl-harbor-medium 0 (+ top span) width height))
    (setf (wayland:dirty pane) t)
    (list width span)))

(defmethod harbor/ui:paint ((w sxcl-strip) medium)
  (sxcl-paint-strip (sxcl-strip-kind w) (harbor/ui:width w)
                    (sxcl-strip-controls w)))

(defmethod harbor/ui:paint ((w sxcl-viewport) medium)
  (sxcl-view-lines (sxcl-view-windows w) (harbor/ui:width w)
                   (harbor/ui:top w) (harbor/ui:height w)))

(defmethod harbor/ui:paint ((w sxcl-echo) medium)
  (let ((hint (case major-mode
                (sxcl-debugger-mode "e  Eval in frame    I  Condition    R  Restart    .  Expression    d  Definition    M-,  Back")
                (sxcl-inspector-mode
                 (if (typep (sxcl-inspected-object sxcl-inspection-state) '(or condition restart))
                     "RET  Follow    R  Restart    b  Back    d  Definition    q  Close"
                   "RET  Follow     b  Back     e  Edit     d  Definition     q  Close"))
                (sxcl-values-mode "RET  Inspect     g  Repeat     d  Source     q  Close")
                (sxcl-mode (harbor/ui:text w))
                (otherwise "M-x  Command     C-x C-f  Open file     C-x C-s  Save"))))
    (sxcl-view-message (harbor/ui:width w) (harbor/ui:top w) hint)))

(defun sxcl-harbor-paint (pane buffer windows)
  (let ((view (sxcl-harbor-view pane)))
    (setf (sxcl-view-buffer view) buffer
          (sxcl-view-windows view) windows))
  (harbor/ui:paint (wayland:tree pane) sxcl-harbor-medium)
  (sxcl-menu-paint)
  (setf (wayland:dirty pane) nil))

(defun sxcl-harbor-inspect ()
  "Inspect the live Harbor pane and its widget tree."
  (interactive)
  (inspect sxcl-harbor-pane))
