;;; -*- mode: lisp; -*-
;;; What the scripts win32-*-test.lisp share: WIN32-SCRIPT (clc-programs-win32.lisp) puts this file before each of
;;; them.  The script sets *PROGRAM* to the program it drives and *MAIN* to its main window.

(in-package "COMMON-LISP-USER")

(defvar *program* nil "The program the script drives.")
(defvar *main* nil "The WIN32-WINDOWS entry of the program's main window, or in some scripts its handle.")

(defun settle (&rest programs)
  "Wait until each of PROGRAMS, by default *PROGRAM*, waits for input again (or has ended)."
  (dolist (program (or programs (list *program*)))
    (unless (win32-wait-idle program :timeout 60) (format t "~&SCRIPT-TIMEOUT~%"))))

(defun wait-for-cleanup (frames)
  "Wait until what ended programs leave behind is gone: their windows, dialogs and controls, and page frames over FRAMES."
  (wait-until (lambda ()
                (and (null (win32-windows)) (zerop (hash-table-count djos-system::*w-dialogs*))
                     (zerop (hash-table-count djos-system::*w-controls*)) (= frames (djos-system::pool-frames-used))))))

;;; ---- the main window's controls

(defun control (id)
  "The WIN32-CONTROLS entry of the main window's control ID."
  (find id (win32-controls (first *main*)) :key #'second))

(defun corner (id)
  "The screen point of control ID's top left corner."
  (subseq (fifth (control id)) 0 2))

(defun middle (entry)
  "The screen point in the middle of a WIN32-CONTROLS entry."
  (destructuring-bind (x y width height) (fifth entry) (list (+ x (floor width 2)) (+ y (floor height 2)))))

(defun click (point)
  "Click the screen point POINT, a list of X and Y."
  (win32-click (first point) (second point)) (settle))

(defun key (vk)
  "Press and release the key with the virtual-key code VK."
  (win32-key vk) (settle))

(defun type-text (text)
  "Type TEXT."
  (win32-type text) (settle))

;;; ---- the colors on the screen

(defparameter *colors*
  '((:red 255 0 0) (:green 0 255 0) (:blue 0 0 255) (:yellow 255 255 0) (:magenta 255 0 255) (:cyan 0 255 255)
    (:white 255 255 255) (:navy 0 0 128) (:gray 128 128 128))
  "The colors the programs and the controls paint with.")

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

(defun color-at-client (window x y)
  "COLOR-AT the client point X, Y of WINDOW, a WIN32-WINDOWS or WIN32-CHILD-WINDOWS entry."
  (destructuring-bind (left top &rest corner) (fourth window)
    (declare (ignore corner))
    (color-at (+ left x) (+ top y))))

(defun count-color-client (window name x y width height)
  "COUNT-COLOR of the client rectangle X, Y, WIDTH, HEIGHT of WINDOW."
  (destructuring-bind (left top &rest corner) (fourth window)
    (declare (ignore corner))
    (count-color name (+ left x) (+ top y) width height)))
