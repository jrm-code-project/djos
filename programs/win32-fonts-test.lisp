;;; -*- mode: lisp; -*-
;;; Fonts besides TrueType outlines and how GDI draws them (clc-tests/win32/fonts.cpp, D161): CFF outlines, hinting,
;;; the qualities, kerning pairs and a bitmap font.  The program draws, reads its pixels back, prints what it found
;;; and closes; this script waits for it.  The CLC-QEMU test win32-fonts
;;; (clc-programs-win32.lisp) checks the lines.

(in-package "COMMON-LISP-USER")

(defparameter *frames-before* (djos-system::pool-frames-used))
(defparameter *program* (djos-system::run-program "/fonts.exe" :root "/w" :wait nil :terminal nil
                                                  :output *standard-output* :error-output *standard-output*))
(unless (win32-wait-idle *program* :timeout 120) (format t "~&FONTS-TIMEOUT~%"))
(djos-system::process-wait *program*)
(sleep 1/2)
(format t "~&FONTS-END ~D ~D~%" (length (win32-windows)) (- (djos-system::pool-frames-used) *frames-before*))
