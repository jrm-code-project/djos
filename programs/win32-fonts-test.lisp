;;; -*- mode: lisp; -*-
;;; Fonts besides TrueType outlines and how GDI draws them (clc-tests/win32/fonts.cpp, D161): CFF outlines, hinting,
;;; the qualities, kerning pairs and a bitmap font.  The program draws, reads its pixels back, prints what it found
;;; and closes; this script waits for it.  The CLC-QEMU test win32-fonts
;;; (clc-programs-win32-fonts.lisp) checks the lines.

(in-package "COMMON-LISP-USER")

(defparameter *frames-before* (djos-system::pool-frames-used))
(defparameter *program* (djos-system::run-program "/fonts.exe" :root "/w" :wait nil :terminal nil
                                                  :output *standard-output* :error-output *standard-output*))
(unless (win32-wait-idle *program* :timeout 120) (format t "~&SCRIPT-TIMEOUT~%"))
(djos-system::process-wait *program*)
;; D164: each instance's x-height after MVAR, for the fonts that vary it
(dolist (name '("SourceCodeVF-Upright.otf" "SegUIVar.ttf"))
  (let* ((key (concatenate 'string "/w/" name)) (octets (djos-system::w-file-octets key)))
    (when octets
      (format t "~&MVAR ~A~{ ~D~}~%" name
              (mapcar #'djos-system::tt-face/x-height (djos-system::w-read-font-file key octets))))))
(wait-for-cleanup *frames-before*)
(format t "~&FONTS-END ~D ~D~%" (length (win32-windows)) (- (djos-system::pool-frames-used) *frames-before*))
