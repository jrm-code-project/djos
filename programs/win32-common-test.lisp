;;; -*- mode: lisp; -*-
;;; comctl32's common controls, controls inside controls and GDI's shapes, fonts and regions
;;; (clc-tests/win32/common.cpp, D159): the screen is read, then the script hovers, clicks, double-clicks and types
;;; through a tab control's pages, a list view, a tree view and two tooltips.  The program's lines and these are
;;; checked by the CLC-QEMU test win32-common-controls (clc-programs-win32-controls.lisp).

(in-package "COMMON-LISP-USER")

(defparameter *frames-before* (djos-system::pool-frames-used))
(defparameter *program* (djos-system::run-program "/common.exe" :root "/w" :wait nil :terminal nil
                                                  :output *standard-output* :error-output *standard-output*))

(defun settle ()
  "Wait until the program waits for input again."
  (unless (win32-wait-idle *program* :timeout 60) (format t "~&COMMON-TIMEOUT~%")))

(defparameter *colors*
  '((:red 255 0 0) (:green 0 255 0) (:blue 0 0 255) (:yellow 255 255 0) (:magenta 255 0 255) (:cyan 0 255 255)
    (:white 255 255 255) (:navy 0 0 128))
  "The colors the program and the controls paint with.")

(defun color-at (x y)
  "The name of the color at the screen point X, Y, or the pixel."
  (let ((pixel (djos-system::canvas-pixel djos-system::*w-screen* x y)))
    (or (car (find-if (lambda (c) (= pixel (djos-system::w-color (second c) (third c) (fourth c)))) *colors*)) pixel)))

(defun count-color (name x y width height)
  "How many pixels of the screen rectangle X, Y, WIDTH, HEIGHT are the color NAME."
  (let ((n 0))
    (dotimes (dy height n)
      (dotimes (dx width)
        (when (eq (color-at (+ x dx) (+ y dy)) name) (incf n))))))

(defparameter *main* nil)
(defparameter *origin* nil)

(defun main-point (x y)
  "The screen point of X, Y in the main window's client area."
  (list (+ (first *origin*) x) (+ (second *origin*) y)))

(defun control (id)
  "The WIN32-CONTROLS entry of the main window's control ID."
  (find id (win32-controls (first *main*)) :key #'second))

(defun middle (entry)
  "The screen point in the middle of a WIN32-CONTROLS entry."
  (destructuring-bind (x y width height) (fifth entry) (list (+ x (floor width 2)) (+ y (floor height 2)))))

(defun click (point) (win32-click (first point) (second point)) (settle))
;; a tip shows after its initial delay (500 ms, D160)
(defun hover (point) (win32-mouse (first point) (second point)) (settle) (sleep 0.7) (settle))
(defun focus-id ()
  "The ID of the control with the program's focus, or NIL."
  (let ((c (djos-system::w-control-of (djos-system::w-focus-handle (djos-system::w-window/gui (djos-system::lookup-w-window (first *main*)))))))
    (and c (djos-system::w-control/id c))))

(settle)
(setq *main* (first (win32-windows)) *origin* (fourth *main*))
(format t "~&COMMON-SHOWN ~S~%" (mapcar (lambda (c) (list (second c) (third c))) (win32-controls (first *main*))))
;; GDI: the ellipse, the triangle, the thick line, the fill through the clip rectangle, outside it, the large text
(format t "~&COMMON-GDI ~S ~S~%"
        (mapcar (lambda (p) (apply #'color-at (main-point (first p) (second p)))) '((60 270) (180 285) (290 270) (420 250) (450 280) (11 241)))
        (let ((at (main-point 340 240))) (> (count-color :magenta (first at) (second at) 48 32) 40)))
;; the lower panel's frame may not draw where the upper one is
(let* ((children (win32-child-windows (first *main*)))
       (p1 (djos-system::lookup-w-window (first (find 70 children :key #'second))))
       (p2 (djos-system::lookup-w-window (first (find 71 children :key #'second))))
       (pieces (djos-system::w-frame-pieces p1)))
  (flet ((in? (x y) (some (lambda (r) (and (<= (first r) x) (< x (third r)) (<= (second r) y) (< y (fourth r)))) pieces)))
    (format t "~&COMMON-FRAME ~S ~S~%" (and (in? (djos-system::w-window/x p1) (djos-system::w-window/y p1)) t)
            (not (in? (+ (djos-system::w-window/x p2) 5) (+ (djos-system::w-window/y p2) 5))))))
;; tooltips: the Inner button's, then the tree view's, asked for; none over nothing
(hover (middle (control 61)))
(format t "~&COMMON-TIP ~S~%" (first (win32-tooltip)))
(click (middle (control 61)))
(hover (middle (control 63)))
(format t "~&COMMON-TIP ~S~%" (first (win32-tooltip)))
(hover (main-point 450 360))
(format t "~&COMMON-TIP ~S~%" (win32-tooltip))
;; the tree view: Fruits' button, Pear, Left twice, a double click on Veg
(let* ((tree (first (control 63))) (fruits (win32-common-row tree 0)))
  (click (list (- (first fruits) 17) (second fruits)))
  (click (win32-common-row tree 2))
  (win32-key 37) (settle)
  (win32-key 37) (settle)
  (let ((veg (win32-common-row tree 1)))
    (win32-click (first veg) (second veg))
    (win32-click (first veg) (second veg))
    (settle))
  (format t "~&COMMON-TREE ~S~%" (win32-common-state tree)))
;; Shift+Tab back through the tab stops, then Right turns the tab control's page
(win32-key 9 :shift t) (settle)
(format t "~&COMMON-FOCUS ~S~%" (focus-id))
(win32-key 9 :shift t) (settle)
(format t "~&COMMON-FOCUS ~S~%" (focus-id))
(win32-key 39) (settle)
(format t "~&COMMON-TABS ~S ~S~%" (win32-common-state (first (control 60))) (and (control 61) t))
;; the list view inside the tab control: a click, a double click, the header, Up
(let ((list (first (control 62))))
  (click (win32-common-row list 1))
  (let ((gamma (win32-common-row list 2)))
    (win32-click (first gamma) (second gamma))
    (win32-click (first gamma) (second gamma))
    (settle))
  (destructuring-bind (x y width height) (fifth (control 62))
    (declare (ignore width height))
    (click (list (+ x 2 120 40) (+ y 10))))
  (win32-key 38) (settle)
  (let ((beta (win32-common-row list 1)))
    (format t "~&COMMON-LIST ~S ~S~%" (win32-common-state list) (color-at (+ (first beta) 140) (second beta)))))
(win32-key 27)                          ; IDCANCEL to the main window, which goes
(djos-system::process-wait *program*)
(format t "~&COMMON-EXIT ~S~%" (djos-system::process/exit-code *program*))
(sleep 1/2)
(format t "~&COMMON-END ~D ~D ~D ~D~%" (length (win32-windows)) (hash-table-count djos-system::*w-dialogs*)
        (hash-table-count djos-system::*w-controls*) (- (djos-system::pool-frames-used) *frames-before*))
