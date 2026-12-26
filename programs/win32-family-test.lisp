;;; -*- mode: lisp; -*-
;;; Clipping, colors, adoption and the dialog manager across child windows (clc-tests/win32/family.cpp, D158): the
;;; screen is read where the windows overlap, then the script tabs, types, adopts and opens a dialog.  The
;;; program's lines and these are checked by the CLC-QEMU test win32-family (clc-programs-win32-controls.lisp).

(in-package "COMMON-LISP-USER")

(defparameter *frames-before* (djos-system::pool-frames-used))
(defparameter *program* (djos-system::run-program "/family.exe" :root "/w" :wait nil :terminal nil
                                                  :output *standard-output* :error-output *standard-output*))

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
        (list (color-at-client *main* 5 5) (color-at-client *main* 30 110) (color-at-client *main* 180 100) (color-at-client *main* 250 100)
              (color-at-client *a* 65 28) (color-at-client *a* 100 57)))
(format t "~&FAMILY-HI ~S ~S~%" (plusp (count-color-client *a* :blue 10 80 16 16)) (plusp (count-color-client *a* :green 10 80 16 16)))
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
        (list (color-at-client *main* 180 100) (color-at-client *main* 250 100) (color-at-client *main* 170 140)))
(win32-key (char-code #\O) :alt t)      ; the check box's mnemonic, inside A
(settle)
(win32-click-control "Dialog" (first *main*))
(settle)
(let* ((dialog (first (win32-windows))) (pane (child (first dialog) 51)))
  (format t "~&FAMILY-DIALOG ~S ~S ~S~%" (second dialog) (color-at-client dialog 2 2)
          (and pane (color-at-client pane 5 5)))
  (when pane
    (destructuring-bind (x1 y1 x2 y2) (fourth pane)
      (win32-click (+ x1 (floor (- x2 x1) 2)) (+ y1 (floor (- y2 y1) 2))))))
(settle)
(win32-key 13)                          ; OK, the dialog's default button
(settle)
(win32-key 27)                          ; IDCANCEL to the main window, which goes
(djos-system::process-wait *program*)
(format t "~&FAMILY-EXIT ~S~%" (djos-system::process/exit-code *program*))
(wait-for-cleanup *frames-before*)
(format t "~&FAMILY-END ~D ~D ~D ~D~%" (length (win32-windows)) (hash-table-count djos-system::*w-dialogs*)
        (hash-table-count djos-system::*w-controls*) (- (djos-system::pool-frames-used) *frames-before*))
