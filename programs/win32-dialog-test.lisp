;;; -*- mode: lisp; -*-
;;; A Windows program whose user interface is modal (clc-tests/win32/dialog.cpp, D154): a dialog from its
;;; resources, two message boxes and a dialog from a template in memory, clicked and typed at from Lisp.  The
;;; program's lines and these are checked by the CLC-QEMU test win32-dialogs (clc-programs-win32-controls.lisp).

(in-package "COMMON-LISP-USER")

(defparameter *frames-before* (djos-system::pool-frames-used))
(defparameter *program* (djos-system::run-program "/dialog.exe" :root "/w" :wait nil :terminal nil
                                                  :output *standard-output* :error-output *standard-output*))

(defun settle ()
  "Wait until the program waits for input again."
  (unless (win32-wait-idle *program* :timeout 60) (format t "~&DIALOG-TIMEOUT~%")))

(defun shown ()
  "The topmost dialog's title and its controls' kinds and texts."
  (list (second (first (win32-windows))) (mapcar (lambda (c) (list (third c) (fourth c))) (win32-controls))))

(settle)
(format t "~&FORM-SHOWN ~S~%" (shown))
(win32-click-control "Remember")
(win32-click-control "Red")
(win32-click-control 101)
(win32-type " DJOS")
(settle)
(format t "~&FORM-STATE ~S~%" (mapcar (lambda (c) (list (fourth c) (sixth c))) (win32-controls)))
(win32-click-control "OK")
(settle)
(format t "~&BOX-SHOWN ~S~%" (shown))
(win32-key 13)
(settle)
(format t "~&BOX-A-SHOWN ~S~%" (shown))
(win32-key 27)
(settle)
(format t "~&SMALL-SHOWN ~S~%" (shown))
(win32-key 13)
(settle)

;;; the second dialog: a list box, a combo box, a multi-line field, a progress bar, a trackbar, an up-down control
(defun values-shown ()
  "The topmost dialog's title and its controls' kinds, texts and values."
  (list (second (first (win32-windows)))
        (mapcar (lambda (c) (list (third c) (substitute #\/ #\Newline (substitute #\| #\Return (fourth c))) (sixth c)))
                (win32-controls))))

(defun control-rect (id)
  "The screen rectangle of the topmost dialog's control ID."
  (fifth (find id (win32-controls) :key #'second)))

(defparameter *more* (first (first (win32-windows))))
(format t "~&MORE-SHOWN ~S~%" (values-shown))
(win32-choose "Fruit:" "Apple")
(settle)
(win32-key (char-code #\S) :alt t)
(win32-key 40)
(settle)
(win32-choose "Size:" "Small")
(settle)
(win32-key (char-code #\N) :alt t)
(win32-key 13)
(win32-type "second")
(win32-click-control 205)
(win32-key 39)
(settle)
(destructuring-bind (x y width height) (control-rect 207)
  (win32-click (+ x (floor width 2)) (+ y 3))
  (win32-click (+ x (floor width 2)) (+ y 3))
  (win32-click (+ x (floor width 2)) (+ y height -3)))
(win32-key (char-code #\Q) :alt t)
(win32-key 38)
(win32-type "x")
(settle)
(format t "~&MORE-STATE ~S~%" (values-shown))
(win32-key (char-code #\A) :alt t)
(settle)
(format t "~&ASKING ~S ~S~%" (win32-window-enabled *more*) (second (first (win32-windows))))
(win32-click-control "Done" *more*)
(settle)
(win32-key 13)
(settle)
(format t "~&ASKED ~S~%" (win32-window-enabled *more*))
(win32-key (char-code #\D) :alt t)
(djos-system::process-wait *program*)
(format t "~&DIALOG-EXIT ~S~%" (djos-system::process/exit-code *program*))
(sleep 1/2)
(format t "~&DIALOG-END ~D ~D ~D ~D~%" (length (win32-windows)) (hash-table-count djos-system::*w-dialogs*)
        (hash-table-count djos-system::*w-controls*) (- (djos-system::pool-frames-used) *frames-before*))
