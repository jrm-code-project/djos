;;; -*- mode: lisp; -*-
;;; Controls that are windows (clc-tests/win32/controls.cpp, D156): an ordinary window whose child controls the
;;; program made with CreateWindowExW, its edit field subclassed, driven by clicks, keys and a mnemonic.  The
;;; program's lines and these are checked by the CLC-QEMU test win32-controls (clc-programs-win32-controls.lisp).

(in-package "COMMON-LISP-USER")

(defparameter *frames-before* (djos-system::pool-frames-used))
(defparameter *program* (djos-system::run-program "/controls.exe" :root "/w" :wait nil :terminal nil
                                                  :output *standard-output* :error-output *standard-output*))

(defun settle ()
  "Wait until the program waits for input again."
  (unless (win32-wait-idle *program* :timeout 60) (format t "~&CONTROLS-TIMEOUT~%")))

(defun shown ()
  "The topmost window's title and its visible controls' IDs, kinds, texts and values."
  (list (second (first (win32-windows)))
        (mapcar (lambda (c) (list (second c) (third c) (fourth c) (sixth c))) (win32-controls))))

(settle)
(format t "~&CONTROLS-SHOWN ~S~%" (shown))
(win32-type "ab!c")                     ; into the field, which has the focus; its subclass swallows the !
(settle)
(win32-key 9)                           ; Tab to Loud, Space checks it
(win32-key 32)
(settle)
(win32-click-control 10)
(win32-type "de")                       ; Loud: upper case
(settle)
(win32-choose 13 "green")
(settle)
(win32-key (char-code #\H) :alt t)      ; Hide list
(settle)
(format t "~&CONTROLS-STATE ~S~%" (shown))
(win32-click-control "Name:")
(win32-key 13)                          ; the default button, Go
(djos-system::process-wait *program*)
(format t "~&CONTROLS-EXIT ~S~%" (djos-system::process/exit-code *program*))
(sleep 1/2)
(format t "~&CONTROLS-END ~D ~D ~D ~D~%" (length (win32-windows)) (hash-table-count djos-system::*w-dialogs*)
        (hash-table-count djos-system::*w-controls*) (- (djos-system::pool-frames-used) *frames-before*))
