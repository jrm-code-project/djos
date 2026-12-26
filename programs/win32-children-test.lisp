;;; -*- mode: lisp; -*-
;;; Child windows of a registered class (clc-tests/win32/children.cpp, D157): panels inside a window and inside a
;;; panel, clicked and typed at; a button in one moves the other.  The program's lines and these are checked by the
;;; CLC-QEMU test win32-child-windows (clc-programs-win32-controls.lisp).

(in-package "COMMON-LISP-USER")

(defparameter *frames-before* (djos-system::pool-frames-used))
(defparameter *program* (djos-system::run-program "/children.exe" :root "/w" :wait nil :terminal nil
                                                  :output *standard-output* :error-output *standard-output*))

(defun settle ()
  "Wait until the program waits for input again."
  (unless (win32-wait-idle *program* :timeout 60) (format t "~&CHILDREN-TIMEOUT~%")))

(defun child (parent id)
  "The visible child window ID of the window PARENT: (handle id rectangle client-rectangle)."
  (find id (win32-child-windows parent) :key #'second))

(defun click-client (window dx dy)
  "Click the client point DX, DY of WINDOW (a WIN32-CHILD-WINDOWS entry); NIL: the middle."
  (destructuring-bind (x1 y1 x2 y2) (fourth window)
    (win32-click (+ x1 (or dx (floor (- x2 x1) 2))) (+ y1 (or dy (floor (- y2 y1) 2))))))

(settle)
(defparameter *main* (first (first (win32-windows))))
(format t "~&CHILDREN-SHOWN ~S ~S~%" (length (win32-windows)) (mapcar #'second (win32-child-windows *main*)))
(click-client (child (first (child *main* 21)) 23) nil nil)
(settle)
(win32-type "q")
(settle)
(click-client (child *main* 21) 100 80)
(settle)
(win32-click-control "Press" (first (child *main* 22)))
(settle)
(format t "~&CHILDREN-MOVED ~S~%"
        (let ((main-client (fourth (first (win32-windows)))) (left (child *main* 21)))
          (list (- (first (third left)) (first main-client)) (- (second (third left)) (second main-client)))))
(click-client (child (first (child *main* 21)) 23) 1 1)
(settle)
(win32-key 27)
(djos-system::process-wait *program*)
(format t "~&CHILDREN-EXIT ~S~%" (djos-system::process/exit-code *program*))
(sleep 1/2)
(format t "~&CHILDREN-END ~D ~D ~D ~D~%" (length (win32-windows)) (hash-table-count djos-system::*w-dialogs*)
        (hash-table-count djos-system::*w-controls*) (- (djos-system::pool-frames-used) *frames-before*))
