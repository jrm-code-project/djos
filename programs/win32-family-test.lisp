;;; -*- mode: lisp; -*-
;;; Clipping, colors, adoption and the dialog manager across child windows (clc-tests/win32/family.cpp, D158): the
;;; screen is read where the windows overlap, then the script tabs, types, adopts and opens a dialog.  The
;;; program's lines and these are checked by the CLC-QEMU test win32-family (clc-programs-win32-controls.lisp).

(in-package "COMMON-LISP-USER")

(defparameter *frames-before* (djos-system::pool-frames-used))
(defparameter *program* (djos-system::run-program "/family.exe" :root "/w" :wait nil :terminal nil
                                                  :output *standard-output* :error-output *standard-output*))

(defun settle ()
  "Wait until the program waits for input again."
  (unless (win32-wait-idle *program* :timeout 60) (format t "~&FAMILY-TIMEOUT~%")))

(defparameter *colors*
  '((:red 255 0 0) (:green 0 255 0) (:blue 0 0 255) (:yellow 255 255 0) (:magenta 255 0 255) (:cyan 0 255 255))
  "The colors the program paints with.")

(defun color-at (window x y)
  "The name of the color at the client point X, Y of WINDOW (a WIN32-WINDOWS or WIN32-CHILD-WINDOWS entry), or
the pixel."
  (destructuring-bind (x1 y1 x2 y2) (fourth window)
    (declare (ignore x2 y2))
    (let ((pixel (djos-system::canvas-pixel djos-system::*w-screen* (+ x1 x) (+ y1 y))))
      (or (car (find-if (lambda (c) (= pixel (djos-system::w-color (second c) (third c) (fourth c)))) *colors*))
          pixel))))

(defun count-color (window name x y width height)
  "How many pixels of the client rectangle X, Y, WIDTH, HEIGHT of WINDOW are the color NAME."
  (let ((n 0))
    (dotimes (dy height n)
      (dotimes (dx width)
        (when (eq (color-at window (+ x dx) (+ y dy)) name) (incf n))))))

(defun child (parent id)
  "The visible child window ID of the window PARENT."
  (find id (win32-child-windows parent) :key #'second))

(settle)
(defparameter *main* (first (win32-windows)))
(defparameter *a* (child (first *main*) 41))
(format t "~&FAMILY-SHOWN ~S~%" (mapcar #'second (win32-child-windows (first *main*))))
;; main: red; A: green; where B overlaps A: blue (A clips its siblings above); B: blue; A's label and check box on
;; yellow (WM_CTLCOLORSTATIC); "Hi" in blue on A
(format t "~&FAMILY-COLORS ~S~%"
        (list (color-at *main* 5 5) (color-at *main* 30 110) (color-at *main* 180 100) (color-at *main* 250 100)
              (color-at *a* 65 28) (color-at *a* 100 57)))
(format t "~&FAMILY-HI ~S ~S~%" (plusp (count-color *a* :blue 10 80 16 16)) (plusp (count-color *a* :green 10 80 16 16)))
;; the dialog manager: Tab from the field to the check box (inside A, WS_EX_CONTROLPARENT), Space checks it, Tab
;; to Adopt in the main window, Enter presses it
(win32-click-control 46 (first *a*))
(win32-type "x")
(settle)
(win32-key 9)
(win32-key 32)
(settle)
(win32-key 9)
(win32-key 13)
(settle)
(setq *main* (first (win32-windows)) *a* (child (first *main*) 41))
;; B inside A now, clipped to it: blue there, the main window's red where it was outside A
(format t "~&FAMILY-ADOPTED ~S ~S~%" (mapcar #'second (win32-child-windows (first *main*)))
        (list (color-at *main* 180 100) (color-at *main* 250 100) (color-at *main* 170 140)))
(win32-key (char-code #\O) :alt t)      ; the check box's mnemonic, inside A
(settle)
(win32-click-control "Dialog" (first *main*))
(settle)
(let* ((dialog (first (win32-windows))) (pane (child (first dialog) 51)))
  (format t "~&FAMILY-DIALOG ~S ~S ~S~%" (second dialog) (color-at dialog 2 2)
          (and pane (color-at pane 5 5)))
  (when pane
    (destructuring-bind (x1 y1 x2 y2) (fourth pane)
      (win32-click (+ x1 (floor (- x2 x1) 2)) (+ y1 (floor (- y2 y1) 2))))))
(settle)
(win32-key 13)                          ; OK, the dialog's default button
(settle)
(win32-key 27)                          ; IDCANCEL to the main window, which goes
(djos-system::process-wait *program*)
(format t "~&FAMILY-EXIT ~S~%" (djos-system::process/exit-code *program*))
(sleep 1/2)
(format t "~&FAMILY-END ~D ~D ~D ~D~%" (length (win32-windows)) (hash-table-count djos-system::*w-dialogs*)
        (hash-table-count djos-system::*w-controls*) (- (djos-system::pool-frames-used) *frames-before*))
