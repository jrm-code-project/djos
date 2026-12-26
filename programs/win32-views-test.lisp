;;; -*- mode: lisp; -*-
;;; comctl32's views (clc-tests/win32/views.cpp, D160): image lists, a list view's checkboxes, label editing and
;;; four views, a virtual owner-drawn list view, a tree view's lines, checkbox and label editing, an owner-drawn tab
;;; control and a balloon tooltip.  The script reads the screen, clicks and types; the program's lines and these are
;;; checked by the CLC-QEMU test win32-views (clc-programs-win32-controls.lisp).

(in-package "COMMON-LISP-USER")

(setq djos-system::*w-error-backtrace* t)
(defparameter *frames-before* (djos-system::pool-frames-used))
(defparameter *program* (djos-system::run-program "/views.exe" :root "/w" :wait nil :terminal nil
                                                  :output *standard-output* :error-output *standard-output*))

(defun row-y (id k)
  "The screen y of the middle of row K of the list or tree view ID."
  (second (win32-common-row (first (control id)) k)))

(settle)
(setq *main* (first (win32-windows)))
(let ((list-x (first (corner 80))) (tree (corner 82)))
  ;; the list view's images, item 1's text colored by custom drawing, the owner-drawn tab, the tree view's lines
  (format t "~&VIEWS-PAINT ~S ~S ~S ~S~%"
          (mapcar (lambda (k) (color-at (+ list-x 30) (row-y 80 k))) '(0 1 2))
          (> (count-color :red (+ list-x 42) (- (row-y 80 1) 8) 48 16) 3)
          (apply #'color-at (win32-common-row (first (control 83)) 0))
          (> (count-color :gray (+ (first tree) 2) (+ (second tree) 2 48) 16 16) 3))
  ;; a checkbox, then item 1's label edited: F2, "zed", Enter; again, Escape
  (click (list (+ list-x 11) (row-y 80 0)))
  (click (list (+ list-x 60) (row-y 80 1)))
  (key 113) (type-text "zed") (key 13)
  (key 113) (type-text "q") (key 27)
  (format t "~&VIEWS-LIST ~{~S~^ ~}~%" (win32-common-state (first (control 80))))
  ;; the four views: icons, small icons, list, report
  (let ((button (middle (control 90))) (list (first (control 80))))
    (click button)
    (format t "~&VIEWS-ICON ~S~%" (mapcar (lambda (k) (apply #'color-at (win32-common-row list k))) '(0 1 2)))
    (click button)
    (format t "~&VIEWS-SMALL ~{~D~^ ~}~%" (mapcar #'- (win32-common-row list 1) (win32-common-row list 0)))
    (click button)
    (format t "~&VIEWS-LIST-VIEW ~{~D~^ ~}~%" (mapcar #'- (win32-common-row list 1) (win32-common-row list 0)))
    (click button))
  ;; the virtual list: row 2, then End
  (click (win32-common-row (first (control 81)) 2))
  (format t "~&VIEWS-OWNER ~S~%" (color-at (+ (first (corner 81)) 150) (row-y 81 2)))
  (key 35)
  ;; the tree view: Cat's label, its checkbox by Space, then F2, "Dog", Enter
  (click (list (+ (first tree) 80) (row-y 82 1)))
  (key 32)
  (key 113) (type-text "Dog") (key 13)
  (format t "~&VIEWS-TREE ~S~%" (win32-common-state (first (control 82))))
  ;; the balloon tip: after its initial delay, a title and several lines
  (win32-mouse (first (middle (control 90))) (second (middle (control 90))))
  (settle)
  (let ((shape (wait-until (lambda ()
                             (some (lambda (c) (and (eq (third c) :tooltip) (win32-tooltip-shape (first c))))
                                   (win32-controls (first *main*)))))))
    (format t "~&VIEWS-TIP ~S ~S ~S~%" (and shape (> (length (first shape)) 1)) (second shape) (third shape))))
(win32-key 27)                          ; IDCANCEL to the main window, which goes
(djos-system::process-wait *program*)
(wait-for-cleanup *frames-before*)
(format t "~&VIEWS-END ~D ~D ~D ~D~%" (length (win32-windows)) (hash-table-count djos-system::*w-dialogs*)
        (hash-table-count djos-system::*w-controls*) (- (djos-system::pool-frames-used) *frames-before*))
