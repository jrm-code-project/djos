;;; -*- mode: lisp; -*-
;;; A little explorer (clc-tests/win32/explorer.cpp, D161): the pointer as the program's cursor resource draws it,
;;; a thing dragged from the grouped list view onto a place in the tree view (LVN_BEGINDRAG, the drag image, the
;;; drop highlight), a tree item dragged (TVN_BEGINDRAG), a tooltip's link clicked (TTN_LINKCLICK) and a SysLink
;;; control's link (NM_CLICK).  The program's lines and these are checked by the CLC-QEMU test win32-explorer
;;; (clc-programs-win32-controls.lisp).

(in-package "COMMON-LISP-USER")

(setq djos-system::*w-error-backtrace* t)
(defparameter *frames-before* (djos-system::pool-frames-used))
(defparameter *program* (djos-system::run-program "/explorer.exe" :root "/w" :wait nil :terminal nil
                                                  :output *standard-output* :error-output *standard-output*))

(defun settle ()
  "Wait until the program waits for input again."
  (unless (win32-wait-idle *program* :timeout 60) (format t "~&EXPLORER-TIMEOUT~%")))

(defparameter *main* nil)

(defun control (id)
  "The WIN32-CONTROLS entry of the main window's control ID."
  (find id (win32-controls (first *main*)) :key #'second))

(defun corner (id)
  "The screen point of control ID's top left corner."
  (subseq (fifth (control id)) 0 2))

(defun middle (entry)
  "The screen point in the middle of a WIN32-CONTROLS entry."
  (destructuring-bind (x y width height) (fifth entry) (list (+ x (floor width 2)) (+ y (floor height 2)))))

(defun row (id k)
  "The screen point in the middle of row K of the list or tree view ID."
  (win32-common-row (first (control id)) k))

(defun move (point &optional (down nil))
  "The mouse to POINT, the left button DOWN (:DOWN, :UP) or as it is."
  (destructuring-bind (x y) point
    (case down
      (:down (win32-mouse x y :button :left :down t))
      (:up (win32-mouse x y :button :left :down nil))
      (t (win32-mouse x y))))
  (settle))

(defun navy-pixels (x y width)
  "How many pixels of the screen row Y from X, WIDTH wide, are the selection's navy."
  (let ((navy (djos-system::w-color 0 0 128)) (n 0))
    (dotimes (dx width n)
      (when (= (djos-system::canvas-pixel djos-system::*w-screen* (+ x dx) y) navy) (incf n)))))

(settle)
(setq *main* (first (win32-windows)))
(let* ((tree (corner 82)) (origin (list (- (first tree) 10) (- (second tree) 10)))
       (empty (list (+ (first origin) 400) (+ (second origin) 410))))
  ;; the pointer over the window: its class's cursor (WM_SETCURSOR), magenta at the hotspot, black 4 pixels out
  (move empty)
  (djos-system::set-canvas-cursor djos-system::*w-screen* (first empty) (second empty))
  (let ((fb? (djos-system::canvas/framebuffer djos-system::*w-screen*)))
    (format t "~&EXPLORER-POINTER ~S ~S~%"
            (if fb? (djos-system::canvas-pointer-pixel djos-system::*w-screen* 0 0) '(255 0 255))
            (if fb? (djos-system::canvas-pointer-pixel djos-system::*w-screen* -4 -4) '(0 0 0))))
  ;; Apple (the grouped list's row 1, under the Fruit header) dragged onto the tree's Tool shed (row 2)
  (let ((apple (row 80 1)) (shed (row 82 2)))
    (move apple :down)
    (move (list (+ (first apple) 10) (second apple)))
    (move shed)
    (format t "~&EXPLORER-DRAG ~S ~S~%"
            (and (djos-system::canvas/drag djos-system::*w-screen*) t)
            (> (navy-pixels (+ (first tree) 40) (second shed) 60) 20))
    (move shed :up)
    (format t "~&EXPLORER-DROPPED ~S~%" (null (djos-system::canvas/drag djos-system::*w-screen*))))
  ;; a tree item dragged: Fruit bin
  (let ((bin (row 82 1)))
    (move (list (+ (first bin) 20) (second bin)) :down)
    (move (list (+ (first bin) 40) (second bin)))
    (move (list (+ (first bin) 40) (second bin)) :up))
  ;; the Help button's tip, after its initial delay, and its link
  (move (middle (control 91)))
  (sleep 0.7) (settle)
  (let ((tip (win32-tooltip)))
    (format t "~&EXPLORER-TIP ~S~%" (first tip))
    (when tip
      (destructuring-bind (text x y) tip
        (declare (ignore text))
        (let ((link (list (+ x 4 (* 8 5) 4) (+ y 2 8))))      ; "Read " then "the manual"
          (move link)
          (move link :down)
          (move link :up)))))
  (format t "~&EXPLORER-TIP-GONE ~S~%" (null (win32-tooltip)))
  ;; the SysLink control's second link: "See example or two"
  (let ((link (corner 92)))
    (move (list (+ (first link) 2 (* 8 15) 4) (+ (second link) 8)) :down)
    (move (list (+ (first link) 2 (* 8 15) 4) (+ (second link) 8)) :up))
  ;; the close box
  (let ((window (djos-system::lookup-w-window (first *main*))))
    (destructuring-bind (x1 y1 x2 y2) (djos-system::w-client-rect window)
      (declare (ignore x1 y1 y2))
      (win32-click (- x2 10) (+ (djos-system::w-window/y window) djos-system::+w-border+ 8)))))
(djos-system::process-wait *program*)
(sleep 1/2)
(format t "~&EXPLORER-END ~D ~D ~D ~D~%" (length (win32-windows)) (hash-table-count djos-system::*w-dialogs*)
        (hash-table-count djos-system::*w-controls*) (- (djos-system::pool-frames-used) *frames-before*))
