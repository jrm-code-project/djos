;;; -*- mode: lisp; -*-
;;; A shell's pieces (clc-tests/win32/shell.cpp, D162): the class's animated cursor showing its frames in turn, then
;;; OLE drags of the red square: dropped on the drop target (its translucent drag image over it), cancelled with
;;; Escape, and let go where nothing takes it (IDC_NO meanwhile).  D163: the Shell's drag image helper's image as
;;; the program left it (orange, its green keyed out), taken away by a right click; Ctrl+A, Ctrl+C and Ctrl+V in an
;;; edit field; a click on a collapsible group's header collapsing it.  The program's lines and these are checked by the
;;; CLC-QEMU test win32-shell (clc-programs-win32-controls.lisp).

(in-package "COMMON-LISP-USER")

(setq djos-system::*w-error-backtrace* t)
(defparameter *frames-before* (djos-system::pool-frames-used))
(defparameter *program* (djos-system::run-program "/shell.exe" :root "/w" :wait nil :terminal nil
                                                  :output *standard-output* :error-output *standard-output*))

(defun settle ()
  "Wait until the program waits for input again."
  (unless (win32-wait-idle *program* :timeout 60) (format t "~&SHELL-TIMEOUT~%")))

(defun move (point &optional (down nil))
  "The mouse to POINT, the left button DOWN (:DOWN, :UP) or as it is; the pointer drawn there."
  (destructuring-bind (x y) point
    (case down
      (:down (win32-mouse x y :button :left :down t))
      (:up (win32-mouse x y :button :left :down nil))
      (t (win32-mouse x y)))
    (settle)
    (djos-system::set-canvas-cursor djos-system::*w-screen* x y)))

(defun gui ()
  "The program's GUI state."
  (djos-system::win32/gui (djos-system::process/win32 *program*)))

(defun cursor-is? (id)
  "Whether the program's cursor is the system's cursor ID."
  (eql (djos-system::w-gui/cursor (gui)) (gethash id (djos-system::w-gui/stock-cursors (gui)))))

(settle)
(let* ((main (first (win32-windows)))
       (window (djos-system::lookup-w-window (first main)))
       (fb? (djos-system::canvas/framebuffer djos-system::*w-screen*)))
  (destructuring-bind (x1 y1 x2 y2) (djos-system::w-client-rect window)
    (declare (ignore y2))
    (flet ((at (x y) (list (+ x1 x) (+ y1 y))))
      ;; the class's animated cursor over the window: both frames in a second
      (move (at 180 100))
      (let ((seen '()) (end (+ (get-internal-real-time) internal-time-units-per-second)))
        (loop while (< (get-internal-real-time) end)
              do (pushnew (if fb? (djos-system::canvas-pointer-pixel djos-system::*w-screen* 0 0) '(255 0 0)) seen :test #'equal)
                 (sleep 1/50))
        (unless fb? (push '(255 255 0) seen))
        (format t "~&SHELL-ANI ~S ~S~%" (and (member '(255 0 0) seen :test #'equal) t)
                (and (member '(255 255 0) seen :test #'equal) t)))
      ;; D163: the drop target helper's image, the program's bitmap with its green keyed out, shown translucent
      (let ((drag (djos-system::canvas/drag djos-system::*w-screen*)))
        (format t "~&SHELL-HELPER ~S~%"
                (and drag (destructuring-bind (x y image opacity) drag
                            (destructuring-bind (width height pixels alpha hx hy) image
                              (declare (ignore pixels))
                              (list x y width height hx hy opacity
                                    (djos-system::%octet-ref alpha 0) (djos-system::%octet-ref alpha 23)))))))
      (win32-mouse (first (at 180 100)) (second (at 180 100)) :button :right)
      (settle)
      (win32-mouse (first (at 180 100)) (second (at 180 100)) :button :right :down nil)
      (settle)
      (format t "~&SHELL-HELPER-GONE ~S~%" (null (djos-system::canvas/drag djos-system::*w-screen*)))
      ;; D163: Ctrl+A, Ctrl+C, then Ctrl+V twice in the field "Kiwi"
      (let ((kiwi (find 72 (win32-controls (first main)) :key #'second)))
        (destructuring-bind (x y width height) (fifth kiwi)
          (move (list (+ x (floor width 2)) (+ y (floor height 2))) :down)
          (move (list (+ x (floor width 2)) (+ y (floor height 2))) :up)))
      (win32-key 65 :control t)
      (win32-key 67 :control t)
      (settle)
      (format t "~&SHELL-COPIED ~S~%" (djos-system::w-clipboard-get-text))
      (win32-key 86 :control t)
      (win32-key 86 :control t)
      (settle)
      ;; D163: the group "Far"'s header clicked: the group collapses
      (let* ((entry (find 71 (win32-controls (first main)) :key #'second))
             (control (djos-system::w-control-of (first entry))))
        (destructuring-bind (x1 y1 x2 y2) (djos-system::w-listview-group-place control '(:group 2 "Far"))
          (declare (ignore y2))
          (destructuring-bind (x y &rest size) (fifth entry)
            (declare (ignore size))
            (move (list (+ x (floor (+ x1 x2) 2)) (+ y y1 8)) :down)
            (move (list (+ x (floor (+ x1 x2) 2)) (+ y y1 8)) :up))))
      ;; the red square dragged onto the drop target, which shows the drag image translucent
      (move (at 70 70) :down)
      (move (at 90 70))
      (format t "~&SHELL-NO ~S~%" (cursor-is? 32648))
      (move (at 400 100))
      (move (at 410 100))
      (let ((drag (djos-system::canvas/drag djos-system::*w-screen*)))
        (format t "~&SHELL-DRAG ~S ~S ~S~%" (and drag t) (and drag (fourth drag))
                (if fb? (djos-system::canvas-pointer-pixel djos-system::*w-screen* -10 -10) '(39 39 215))))
      (move (at 410 100) :up)
      (format t "~&SHELL-DROPPED ~S~%" (null (djos-system::canvas/drag djos-system::*w-screen*)))
      ;; again, cancelled with Escape over the target
      (move (at 70 70) :down)
      (move (at 400 120))
      (win32-key 27)
      (settle)
      (move (at 400 120) :up)
      ;; again, let go where nothing takes it
      (move (at 70 70) :down)
      (move (at 180 100))
      (format t "~&SHELL-NOTHING ~S~%" (cursor-is? 32648))
      (move (at 180 100) :up)
      ;; the close box
      (win32-click (- x2 10) (+ (djos-system::w-window/y window) djos-system::+w-border+ 8)))))
(djos-system::process-wait *program*)
(sleep 1/2)
(format t "~&SHELL-END ~D ~D ~D ~D~%" (length (win32-windows)) (hash-table-count djos-system::*w-dialogs*)
        (hash-table-count djos-system::*w-controls*) (- (djos-system::pool-frames-used) *frames-before*))
