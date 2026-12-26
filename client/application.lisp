;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package #:symacs-client)

(defun update-focus (self)
  (when (restore-focus self)
    ;; When Symacs selects the minibuffer, no ordinary leaf is active.
    ;; Keep a text receiver mounted for SDL input and composition.
    (let ((pane (or (find-if (lambda (p) (= 1 (leaf-active (record-of p)))) (core:children self))
                    (first (core:children self)))))
      (when (and pane (ui:bounds self (part-id pane)))
        (ui:focus self (part-id pane))
        (setf (restore-focus self) nil)))))

(defun update-hover (self)
  (let* ((menu (current-menu self))
         (id (multiple-value-bind (x y) (ui:pointer self) (ui:control-at self x y))))
    (unless (equal id (hover self))
      (setf (hover self) id)
      (ui:invalidate self)
      (when (and id menu (plusp (length (menu-items menu))))
        (cond ((uiop:string-prefix-p "choice-" id)
               (let ((index (parse-integer id :start 7)))
                 (unless (= index (menu-selected menu))
                   (send self "hover" index (menu-revision menu)))))
              ((uiop:string-prefix-p "menu-" id)
               (let ((index (parse-integer id :start 5)))
                 (send self "switch" index (menu-revision menu)))))))))

(defmethod core:enter :after ((self main) host)
  (declare (ignore host))
  (when (editor self)
    (let ((s (paint:make 32 32)))
      (unwind-protect (setf (cell-width self) (max 1 (paint:extent s "M" 16 "Monospace")))
        (paint:dispose s)))))

(defmethod core:next-wakeup ((self main))
  (when (and (editor self) (not (closed self))) 1/100))

(defmethod core:advance ((self main) seconds)
  (declare (ignore seconds))
  (when (and (editor self) (not (closed self)))
    ;; Measure the designer's actual layout. The device uses this rectangle
    ;; for line wrapping and hit testing, even after a live change to the UI.
    (let* ((bounds (ui:bounds self "windows"))
           (size (append (multiple-value-list (ui:size self)) (list (cell-width self)) bounds)))
      (when (and bounds (not (equal size (geometry self))))
        (setf (geometry self) size)
        (apply #'send self "viewport" (mapcar #'round size))))
    (drain self)
    (when (display self)
      (update-focus self)
      (update-hover self))))

(defun editor-path ()
  (or (uiop:getenv "SYMACS_EDITOR")
      #-miser
      (let ((file (asdf:system-relative-pathname "symacs-client" "../symacs")))
        (when (probe-file file) (namestring file)))
      "symacs"))

(defun show-editor (self disposable)
  ;; The SDL application pump can return on a window-manager close before
  ;; routing :quit. Keep the editor and pipes alive for its save questions.
  (loop
    (app:run (lambda () self) :backend :sdl :title "Symacs" :width 960 :height 600)
    (when (or disposable (closed self) (not (uiop:process-alive-p (editor self)))) (return))
    (ui:request-close self)
    (loop repeat 15 unless (uiop:process-alive-p (editor self))
          do (return-from show-editor) do (sleep .01))
    (setf (restore-focus self) t (geometry self) nil)))

(defun run (&key (editor (editor-path)) arguments disposable)
  (let ((status nil)
        (child (uiop:launch-program (list* editor "--client-device" arguments)
                                  :directory (or (uiop:getenv "SYMACS_CWD") (uiop:getcwd))
                                  :input :stream :output :stream :error-output :interactive
                                  :external-format :utf-8)))
    (unwind-protect
         (show-editor (make-instance 'main :process child) disposable)
      (close (uiop:process-info-input child))
      (close (uiop:process-info-output child))
      (setf status (uiop:wait-process child)))
    status))

(defun start ()
  "Run a desktop session in the exported application or a private editor in Studio."
  #+miser
  (let ((args (uiop:command-line-arguments)))
    (if (equal args '("--self-test"))
        (run :arguments '("-Q") :disposable t)
        (let ((status (run :arguments args)))
          (unless (zerop status) (uiop:quit status)))))
  #-miser
  (run :arguments '("-Q") :disposable t))
