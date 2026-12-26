;;; -*- mode: lisp; -*-
;;; GDI's pens, arcs and TrueType text (clc-tests/win32/drawing.cpp, D160): the program draws, reads its pixels
;;; back, prints what it found and closes; this script waits for it.  The CLC-QEMU test win32-drawing
;;; (clc-programs-win32-fonts.lisp) checks the lines.

(in-package "COMMON-LISP-USER")

(defparameter *frames-before* (djos-system::pool-frames-used))
(defparameter *program* (djos-system::run-program "/drawing.exe" :root "/w" :wait nil :terminal nil
                                                  :output *standard-output* :error-output *standard-output*))
(unless (win32-wait-idle *program* :timeout 120) (format t "~&SCRIPT-TIMEOUT~%"))
(djos-system::process-wait *program*)
(wait-for-cleanup *frames-before*)
(format t "~&DRAWING-END ~D ~D~%" (length (win32-windows)) (- (djos-system::pool-frames-used) *frames-before*))
