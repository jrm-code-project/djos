;;; -*- mode: lisp; -*-
;;; Two programs and the clipboard and OLE between them (clc-tests/win32/clip.cpp, D164): "clip target" (a clipboard
;;; viewer and drop target) and "clip source" (delayed rendering, the viewer before it, and a drag).  At start the
;;; source's delayed text is pasted by the target, so the source renders it (WM_RENDERFORMAT) while the target waits
;;; on it; a drag from the source onto the target carries text in an HGLOBAL and a stream (TYMED_ISTREAM) and the
;;; source's drag image, shown over the target; C takes the target out of the viewer chain; Q ends the source, which
;;; renders its other format then (WM_RENDERALLFORMATS); Q ends the target.  As clipdrive.cpp drives it on Windows.
;;; The programs' lines and these are checked by the CLC-QEMU test win32-clipboard (clc-programs-win32-ole.lisp).

(in-package "COMMON-LISP-USER")

(setq djos-system::*w-error-backtrace* t)
(defparameter *frames-before* (djos-system::pool-frames-used))

(defun start (role)
  "Run clip.exe as ROLE (\"target\" or \"source\"), its output on ours."
  (djos-system::run-program "/clip.exe" :arguments role :root "/w" :wait nil :terminal nil
                                         :output *standard-output* :error-output *standard-output*))

(defparameter *target* (start "target"))

(defun settle (&rest programs)
  "Wait until each of PROGRAMS waits for input again (or has ended)."
  (dolist (program programs)
    (unless (win32-wait-idle program :timeout 60) (format t "~&CLIP-TIMEOUT~%"))))

(settle *target*)
(defparameter *source* (start "source"))
(settle *source* *target*)
(sleep 1/2)
(settle *source* *target*)

(defun window-center (title)
  "The center of the client area of the window TITLE."
  (destructuring-bind (x1 y1 x2 y2) (fourth (find title (win32-windows) :key #'second :test #'string=))
    (list (floor (+ x1 x2) 2) (floor (+ y1 y2) 2))))

(defun move (point &optional down)
  "The mouse to POINT, the left button DOWN (:DOWN, :UP) or as it is; the pointer drawn there."
  (destructuring-bind (x y) point
    (case down
      (:down (win32-mouse x y :button :left :down t))
      (:up (win32-mouse x y :button :left :down nil))
      (t (win32-mouse x y)))
    (settle *source* *target*)
    (djos-system::set-canvas-cursor djos-system::*w-screen* x y)))

;; the drag, from the source's middle to the target's, in steps
(let ((from (window-center "Clip Source")) (to (window-center "Clip Target")))
  (move from :down)
  (dotimes (k 10)
    (move (list (+ (first from) (floor (* (- (first to) (first from)) (1+ k)) 10))
                (+ (second from) (floor (* (- (second to) (second from)) (1+ k)) 10)))))
  (let ((drag (djos-system::canvas/drag djos-system::*w-screen*)))
    ;; the source's image, 24 by 16, its hot spot (12, 8), shown over the target
    (format t "~&CLIP-DRAG ~S~%" (and drag (destructuring-bind (x y image opacity) drag
                                             (declare (ignore x y opacity))
                                             (destructuring-bind (width height pixels alpha hx hy) image
                                               (declare (ignore pixels alpha))
                                               (list width height hx hy))))))
  (move to :up)
  (format t "~&CLIP-DROPPED ~S~%" (null (djos-system::canvas/drag djos-system::*w-screen*))))
(settle *source* *target*)

;; the target leaves the viewer chain; the source ends, rendering what it left delayed
(win32-key 67 :process *target*)
(settle *source* *target*)
(win32-key 81 :process *source*)
(djos-system::process-wait *source*)
(let* ((fruit (car (rassoc "DJOS Fruit" djos-system::*w-atoms* :test #'string-equal)))
       (data (djos-system::call-with-w-clipboard (lambda () (djos-system::w-clipboard-data fruit)))))
  (format t "~&CLIP-FRUIT ~A ~S~%" (if (vectorp data) (djos-system::w-clipboard-text data 13) data)
          (djos-system::w-clipboard-get-text)))
(win32-key 81 :process *target*)
(djos-system::process-wait *target*)
(sleep 1/2)
(format t "~&CLIP-END ~D ~D~%" (length (win32-windows)) (- (djos-system::pool-frames-used) *frames-before*))
