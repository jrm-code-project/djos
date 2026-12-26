;;; -*- mode: lisp; -*-
;;; A Windows DLL linked for the GUI subsystem (clc-tests/win32/guilib.cpp) called through CFFI: it runs in ring 3
;;; in a Win32 process of its own (D153), registers a window class, opens a window on DJOS's screen and pumps its
;;; messages.  Each line printed is checked by the CLC-QEMU test win32-gui-library (clc-programs-win32-libraries.lisp); the
;;; lines are those a driver calling the same DLL printed on Windows.

(in-package "COMMON-LISP-USER")

(defparameter *frames-before* (djos-system::pool-frames-used))
(cffi:define-foreign-library guilib (:djos "/w/guilib.dll"))
(cffi:use-foreign-library guilib)
(format t "~&GUI SUBSYSTEM ~D~%" (cffi:foreign-funcall "subsystem" :int))
(defparameter *window* (cffi:foreign-funcall "open_window" :string "Gui library" :pointer))
(format t "~&GUI WINDOW ~D ~D~%" (if (cffi:null-pointer-p *window*) 0 1) (cffi:foreign-funcall "created_count" :int))
(format t "~&GUI SCREEN ~S~%" (mapcar #'second (djos-system::win32-windows)))
(format t "~&GUI SEND ~D~%" (cffi:foreign-funcall "send_value" :pointer *window* :int 20 :int 2 :long-long))
(let ((pumped (cffi:foreign-funcall "pump" :pointer *window* :int)))
  (format t "~&GUI PUMP ~D ~D~%" pumped (if (plusp (cffi:foreign-funcall "painted_count" :int)) 1 0)))
(format t "~&GUI TICK ~D~%" (cffi:foreign-funcall "tick" :pointer *window* :int))
(let ((colors (cffi:foreign-funcall "draw" :unsigned-long-long)))
  (format t "~&GUI DRAW ~(~X ~X~)~%" (ldb (byte 32 32) colors) (ldb (byte 32 0) colors)))
;; EnumWindows calls a Lisp callback for every top-level window
(defparameter *seen* 0)
(cffi:defcallback each-window :int ((window :pointer) (context :long-long))
  (declare (ignore context))
  (when (= (cffi:pointer-address window) (cffi:pointer-address *window*)) (incf *seen*))
  1)
(let ((all (cffi:foreign-funcall "each_window" :pointer (cffi:callback each-window) :long-long 0 :int)))
  (format t "~&GUI ENUM ~D ~D ~A~%" all *seen* (cffi:foreign-funcall "title_of" :pointer *window* :string)))
(format t "~&GUI FIND ~D ~D~%"
        (if (= (cffi:pointer-address (cffi:foreign-funcall "find" :string "gui LIBRARY" :pointer)) (cffi:pointer-address *window*)) 1 0)
        (if (cffi:null-pointer-p (cffi:foreign-funcall "find" :string "nothing" :pointer)) 1 0))
;; MessageBox from a GUI DLL is a real dialog on the screen (a console one's answers at once): another Lisp thread
;; waits for it and clicks Yes
(let ((clicker (djos-system::make-thread
                (lambda ()
                  (dotimes (i 600 :timeout)
                    (when (find "Library asks" (djos-system::win32-windows) :key #'second :test #'equal)
                      (sleep 1/5)
                      (return (list (mapcar #'third (djos-system::win32-controls))
                                    (djos-system::win32-click-control "Yes"))))
                    (sleep 1/20))))))
  (let ((answer (cffi:foreign-funcall "ask" :pointer *window* :string "Go on?" :int)))
    (destructuring-bind (&optional controls clicked) (let ((r (djos-system::join-thread clicker))) (if (listp r) r (list r)))
      (format t "~&GUI ASK ~D ~S ~S~%" answer (and clicked t) controls))))
(cffi:with-foreign-pointer (out 20)
  (cffi:foreign-funcall "close_window" :pointer *window* :pointer out :void)
  (format t "~&GUI CLOSE~{ ~D~}~%" (loop for k below 5 collect (cffi:mem-ref out :int (* 4 k)))))
(format t "~&GUI GONE ~S~%" (mapcar #'second (djos-system::win32-windows)))
(cffi:close-foreign-library 'guilib)
(format t "~&GUI END ~D~%" (- (djos-system::pool-frames-used) *frames-before*))
