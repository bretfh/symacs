;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package #:symacs-client)

(defparameter *pane-styles*
  (ui:stylesheet
   '(".pane" :background-color "#cccccc" :padding 3)
   '(".modeline" :background-color "#d9d9d9" :color "#171717" :font-size 16
     :font-family "Monospace" :padding-left 2
     :border-top "2px solid #ffffff" :border-bottom "2px solid #828282")
   '(".track" :background-color "#a9a9a9")
   '(".thumb" :background-color "#cccccc" :border-top "1px solid #ffffff"
     :border-left "1px solid #ffffff" :border-bottom "1px solid #7a7a7a"
     :border-right "1px solid #7a7a7a")
   '(".track:hover" :background-color "#bfbfbf")
   '(".arrow" :color "#333333" :text-align "center" :font-size 12)
   '(".buffer" :background-color "theme(base)" :cursor "text")))

(defmethod ui:view ((self pane))
  (ui:column
   (list
    (ui:row (list
             (buffer-view :owner self :id (part-id self) :width :grow :height :grow :class "buffer")
             (scroll-track :id (part-id self "vertical") :class "track" :extent (track-of self :vertical) :width (bar-size self) :height :grow)) :height :grow)
    (ui:row (list (scroll-track :id (part-id self "horizontal") :class "track" :across t :extent (track-of self :horizontal) :height :grow :width :grow) (ui:box nil :width (bar-size self))) :height (bar-size self))
    (ui:box (list (ui:label (status-text self) :class "modeline" :width :grow :height :grow)) :id (part-id self "mode") :width :grow :height 28))
   :class "pane" :stylesheet *pane-styles* :width :grow :height :grow))

(ui:defwidget (buffer-view ui:control)
  "An editable window on the lines redisplayed by Symacs."
  (owner :help "The editor pane that receives text and pointer events."))
(defmethod ui:widget-role ((node buffer-view)) :editor)
(defmethod ui:accepts-text-p ((node buffer-view)) t)

(defun status-text (pane)
  (if (record-of pane) (leaf-status (record-of pane)) "Symacs"))

(defun bar-size (pane)
  (if (or (null (record-of pane)) (plusp (length (leaf-vertical (record-of pane))))) 16 0))

(defun track-of (pane direction)
  (let ((leaf (record-of pane)))
    (cond ((null leaf) #(14 48))
          ((eq direction :vertical) (leaf-vertical leaf))
          (t (leaf-horizontal leaf)))))

(ui:defwidget (scroll-track ui:control)
  "Scroll the editor's viewport. Symacs computes the thumb positions."
  (across :type boolean) (extent :help "The two ends of the thumb."))
(defmethod ui:widget-role ((node scroll-track)) :scrollbar)
(defmethod ui:contents ((node scroll-track) host)
  (declare (ignore host))
  (let ((along (scroll-track-across node)) (ends (scroll-track-extent node)))
    (when (plusp (length ends))
      (flet ((mark (text at)
               (ui:label text :class "arrow" :width 16 :height 16
                         :style (list :position "absolute" at 0))))
        (list (mark (if along "◀" "▲") (if along :left :top))
              (ui:box nil :class "thumb"
                      :style (list :position "absolute" (if along :left :top) (aref ends 0)
                                   (if along :width :height) (- (aref ends 1) (aref ends 0))
                                   (if along :height :width) 16))
              (mark (if along "▶" "▼") (if along :right :bottom)))))))

(defun draw-row (s frame line x y active composition)
  ;; Style and cursor offsets are character indices, including for UTF-8.
  (let* ((text (line-text line)) (face "Monospace") (size 16)
         (start 0) (ink (frame-ink frame)) (paper -1) (left x))
    (labels ((at (index) (+ x (paint:extent s (subseq text 0 index) size face)))
             (write-span (end)
               (when (< start end)
                 (when (>= paper 0) (paint:rect s left y (- (at end) left) 20 paper))
                 (paint:text s (subseq text start end) left y ink :face face :size size))))
      (loop for change across (line-styles line) for end = (aref change 0)
            do (write-span end)
               (setf start end left (at end) ink (aref change 1) paper (aref change 2)))
      (write-span (length text))
      (let ((caret (line-cursor line)))
        (when (and active (<= 0 caret (length text)))
          (let ((x (at caret)))
            (if (plusp (length composition))
                (paint:text s composition x y (frame-cursor frame) :face face :size size)
                (progn
                  (paint:rect s x y (paint:extent s "M" size face) 19 (frame-cursor frame))
                  (when (< caret (length text))
                    (paint:text s (subseq text caret (1+ caret)) x y (frame-paper frame)
                                :size size :face face))))))))))

(defmethod ui:paint-content ((node buffer-view) host surface placed visible)
  (declare (ignore host visible))
  (let* ((pane (buffer-view-owner node)) (leaf (record-of pane)) (self (core:parent pane)))
    (multiple-value-bind (x y w h) (ui:content-box placed)
      (when leaf
        (let ((frame (display self)))
          (paint:with-clip (surface x y w h)
            (paint:rect surface x y w h (frame-paper frame))
            (loop for line across (leaf-lines leaf) for top from y by 20
                  while (< top (+ y h))
                  do (draw-row surface frame line (+ x 5) top
                               (= 1 (leaf-active leaf)) (composition self)))))))))

(defun windows (self)
  (loop for child in (core:children self) for leaf = (record-of child)
        collect (if leaf
                    (let ((edges (leaf-edges leaf)))
                      (ui:styled (ui:embed child)
                                 :style (list :position "absolute"
                                              :left (aref edges 0) :top (aref edges 1)
                                              :width (- (aref edges 2) (aref edges 0))
                                              :height (- (aref edges 3) (aref edges 1)))))
                    (ui:embed child))))

(defmethod core:enter ((self main) host)
  (declare (ignore host))
  ;; Designer opens a normal, disconnected pane without launching an editor.
  (unless (or (editor self) (core:children self)) (ui:attach self (make-instance 'pane))))