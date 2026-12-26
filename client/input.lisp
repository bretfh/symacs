;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package #:symacs-client)

(defmethod ui:handle-action ((self main) (verb (eql :menu)) event)
  (send self "menu" (ui:event-value event))
  (setf (restore-focus self) t))

(defmethod ui:handle-action ((self main) (verb (eql :tool)) event)
  (let ((menu (current-menu self)) (name (subseq (ui:event-id event) 5)))
    (when menu
      (loop for spec across (menu-tools menu) for i from 0
            when (and (plusp (length spec)) (equal (aref spec 0) name))
              return (send self "tool" i))))
  (setf (restore-focus self) t))

(defmethod ui:handle-action ((self main) (verb (eql :choose)) event)
  (send self "choose" (ui:event-value event) (ui:event-subject event))
  (setf (restore-focus self) t))

(defun editor-key (scan)
  (case scan
    ((40 88) -1) (42 -2) (43 -3) (41 -4) (80 -5) (79 -6) (82 -7) (81 -8)
    (74 -9) (77 -10) (76 -11) (75 -12) (78 -13) (67 -14) (73 -15)
    (otherwise (cond ((<= 58 scan 69) (- 42 scan)) ((<= 104 scan 115) (- 76 scan))))))

(defun special-key (scan code)
  ;; SDL sends the keymap's symbol and the physical position separately.
  ;; A remapped Return can be on an ordinary printable key.
  (case code
    (13 -1) (8 -2) (9 -3) (27 -4) (127 -11)
    (0 (editor-key scan))
    (otherwise (when (logbitp 30 code) (editor-key (logand code #x3fffffff))))))

(defun keyboard (self event)
  (case (first event)
    (:composition (setf (composition self) (second event)) (ui:invalidate self) t)
    (:text
     (setf (composition self) "")
     (loop for ch across (second event) do (send self "key" (char-code ch) 0))
     t)
    (:key
     (destructuring-bind (kind scan mods &optional (code 0) repeat) event
       (declare (ignore kind repeat))
       (let ((special (special-key scan code))
             (shift (logtest mods 3))
             (flags (+ (if (logtest mods #xc0) 1 0) (if (logtest mods #x300) 2 0)
                       (if (logtest mods #xc00) 4 0))))
         (cond (special (send self "key" special (+ flags (if shift 8 0))))
               ((and (plusp flags) (not (logtest mods #x4000)) (<= 32 code #x10ffff))
                (send self "key" (if (and shift (<= 97 code 122)) (- code 32) code)
                      (+ flags (if (and shift (= flags 1) (= code 118)) 8 0)))))
         t)))))

(defun mouse (node self event)
  (destructuring-bind (type x y amount) event
    (let ((x (floor x)) (y (floor y)))
      (case type
        (:down (when (= amount 1)
                 (send self "press" x y (revision self))
                 (setf (restore-focus self) t)))
        ((:up :move)
         (when (equal (ui:pressed self) (ui:widget-id node))
           (send self (if (eq type :move) "motion" "release") x y) t))
        (:wheel
         (multiple-value-bind (steps rest) (truncate (+ (wheel self) amount))
           (setf (wheel self) rest)
           (unless (zerop steps) (send self "wheel" x y (* -3 steps))))
         t)))))

(defmethod ui:deliver ((node buffer-view) (pane pane) placed event)
  (declare (ignore placed))
  (let ((self (core:parent pane)))
    (when self
      (if (member (first event) '(:down :up :move :wheel)) (mouse node self event)
          (keyboard self event)))))

(defmethod ui:deliver ((node scroll-track) (pane pane) placed event)
  (declare (ignore placed))
  (when (and (core:parent pane) (member (first event) '(:down :up :move :wheel)))
    (mouse node (core:parent pane) event)))

(defmethod ui:request-close ((self main))
  (if (editor self) (send self "close") (ui:quit self)))

(defmethod ui:blur ((self main))
  (setf (composition self) "" (hover self) nil (restore-focus self) t))

(defmethod ui:shortcut ((self main) event)
  (when (restore-focus self) (keyboard self event)))
