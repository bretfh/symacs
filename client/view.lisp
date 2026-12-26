;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package #:symacs-client)

(defparameter *styles*
  (ui:stylesheet
   '(".window" :background-color "theme(base)")
   '(".menubar" :background-color "#28e4e5" :border-top "2px solid #60fcfd" :border-bottom "2px solid #158487")
   '(".menu" :background-color "#28e4e5" :color "#002633" :font-weight "bold" :font-size 14
     :border-radius 0 :padding 0 :text-align "center")
   '(".menu:hover" :background-color "#60fcfd")
   '(".menu:disabled" :color "#158487")
   '(".selected" :color "#b00000" :background-color "#60fcfd")
   '(".command" :text-align "left" :padding-left 7)
   '(".toolbar" :background-color "#cccccc")
   '(".tool" :border-top "2px solid #f5f5f5" :border-left "2px solid #f5f5f5"
     :border-right "2px solid #7a7a7a" :border-bottom "2px solid #7a7a7a"
     :background-color "#cccccc" :border-radius 0 :padding 0)
   '(".tool:hover" :background-color "#e5e5e5")
   '(".tool:active" :border-color "#7a7a7a")
   '(".echo" :font-family "Monospace" :font-size 14 :padding-left 8)))

(defmethod ui:view ((self main))
  (ui:column
   (list
    (ui:row (menu-buttons self) :class "menubar" :height 31)
    (ui:row (list
             (ui:button (icon "file") :id "tool-file" :accessible-name "Open file" :class "tool" :on-activate :tool :width 32 :height :grow)
             (ui:button (icon "folder") :id "tool-folder" :accessible-name "Open directory" :class "tool" :on-activate :tool :width 32 :height :grow)
             (ui:button (icon "disk") :id "tool-disk" :accessible-name "Save buffer" :class "tool" :on-activate :tool :width 32 :height :grow)
             (ui:button (icon "cut") :id "tool-cut" :accessible-name "Cut region" :class "tool" :on-activate :tool :width 32 :height :grow)
             (ui:button (icon "copy") :id "tool-copy" :accessible-name "Copy region" :class "tool" :on-activate :tool :width 32 :height :grow)
             (ui:button (icon "paste") :id "tool-paste" :accessible-name "Paste" :class "tool" :on-activate :tool :width 32 :height :grow)
             (ui:button (icon "undo") :id "tool-undo" :accessible-name "Undo" :class "tool" :on-activate :tool :width 32 :height :grow)
             (ui:button (icon "replace") :id "tool-replace" :accessible-name "Query replace" :class "tool" :on-activate :tool :width 32 :height :grow)
             (ui:button (icon "compile") :id "tool-compile" :accessible-name "Compile definition" :class "tool" :on-activate :tool :width 32 :height :grow)
             (ui:button (icon "debug") :id "tool-debug" :accessible-name "Debug definition" :class "tool" :on-activate :tool :width 32 :height :grow)
             (ui:gap)
             (ui:button (icon "info-def") :id "tool-info-def" :accessible-name "Info" :class "tool" :on-activate :tool :width 32 :height :grow)) :class "toolbar" :height 36)
    (ui:box (windows self) :id "windows" :width :grow :height :grow)
    (ui:box (list (ui:label (message-text self) :class "echo" :width :grow :height :grow)) :id "echo" :width :grow :height 30)
    (popup self))
   :class "window" :stylesheet *styles*
   :width :grow :height :grow))

;; Import the original single-character XPM artwork as UI:PICTURE data.
(defun artwork (name)
  (let* ((path (asdf:system-relative-pathname "symacs-client"
                 (format nil "../etc/toolbar/~A-up.xpm" name)))
         (rows (loop for raw in (uiop:read-file-lines path)
                     when (uiop:string-prefix-p "\"" raw)
                       collect (subseq raw 1 (position #\" raw :start 1))))
         (palette (make-hash-table)))
    (destructuring-bind (w h colors depth) (mapcar #'parse-integer (uiop:split-string (pop rows)))
      (assert (= depth 1))
      (dotimes (i colors)
        (let* ((spec (pop rows)) (name (third (remove "" (uiop:split-string spec) :test #'equal))))
          (unless (search "backgroundToolBarColor" spec)
            (setf (gethash (char spec 0) palette)
                  (cond ((string-equal name "white") #xffffff)
                        ((string-equal name "black") 0)
                        (t (* #x010101 (round (* 255 (parse-integer name :start 4)) 100))))))))
      (list w h (loop for row in rows for y from 0 append
                     (loop for x from 0 below w for color = (gethash (char row x) palette)
                           when color collect (list x y 1 1 color)))))))

(defparameter *icons*
  ;; Import once, while ASDF still has the source tree. Studio saves these
  ;; picture data in the application image along with the views.
  (loop for name in '("file" "folder" "disk" "cut" "copy" "paste" "undo"
                      "replace" "compile" "debug" "info-def")
        collect (cons name (artwork name))))

(defun icon (name)
  (apply #'ui:picture (cdr (assoc name *icons* :test #'equal))))

(defun message-text (self)
  (let ((frame (display self)))
    (if frame
        (let ((text (frame-message frame)) (i (frame-caret frame)) (id (hover self)))
          (cond ((>= i 0) (concatenate 'string (subseq text 0 i) (composition self) "|" (subseq text i)))
                ((and id (uiop:string-prefix-p "tool-" id))
                 (loop for tool across (menu-tools (frame-menu frame))
                       when (and (plusp (length tool)) (equal (subseq id 5) (aref tool 0)))
                         return (aref tool 2) finally (return text)))
                ((plusp (length text)) text)
                (t (frame-hint frame))))
        (if (editor self) "Starting Symacs…" "Symacs"))))

(defun menu-buttons (self)
  (let ((menu (current-menu self)))
    (when menu
      (loop for spec across (menu-titles menu) for index from 0
            collect (if (zerop (length spec)) (ui:gap)
                        (let ((name (aref spec 0)))
                          (ui:button name :id (format nil "menu-~D" index)
                                     :on-activate :menu :value index :width (aref spec 1) :height :grow
                                     :class (if (equal name (menu-open menu)) "menu selected" "menu"))))))))

(defun popup (self)
  (let ((menu (current-menu self)))
    (when (and menu (plusp (length (menu-items menu))))
      (ui:column
       (loop for item across (menu-items menu) for i from 0
             for title = (aref item 0) for h = (aref item 4)
             collect (if (zerop (length title)) (ui:box nil :height h :class "toolbar")
                         (ui:button
                          (ui:row (list (ui:label title :width :grow :height :grow)
                                        (ui:label (aref item 3) :width 78 :height :grow)) :height :grow)
                          :id (format nil "choice-~D" i) :accessible-name title :on-activate :choose
                          :subject (menu-revision menu) :value i :disabled (zerop (aref item 1))
                          :class (if (= i (menu-selected menu)) "menu command selected" "menu command")
                          :width :grow :height h)))
       :class "menubar" :width (menu-width menu)
       :height (+ 4 (loop for item across (menu-items menu) sum (aref item 4)))
       :style (list :position "absolute" :left (menu-left menu) :top 28)))))
