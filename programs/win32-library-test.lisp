;;; -*- mode: lisp; -*-
;;; A Windows DLL (clc-tests/win32/library.cpp) called through CFFI: it runs in ring 3 in a Win32 process of its
;;; own (D153).  Each line printed is checked by the CLC-QEMU test win32-library (clc-programs-win32-libraries.lisp).

(in-package "COMMON-LISP-USER")

(defparameter *frames-before* (djos-system::pool-frames-used))
(cffi:define-foreign-library library (:djos "/w/library.dll"))
(cffi:use-foreign-library library)
(cffi:defcfun ("add" dll-add) :int (a :int) (b :int))
(format t "~&DLL ADD ~D ~D~%" (dll-add 2 3) (dll-add -7 2))
(format t "~&DLL SUM8 ~D~%" (cffi:foreign-funcall "sum8" :long-long 1 :long-long 2 :long-long 3 :long-long 4
                                                  :long-long 5 :long-long 6 :long-long 7 :long-long 8 :long-long))
(format t "~&DLL FLOAT ~S ~S ~S~%"
        (cffi:foreign-funcall "scale" :double 2.5d0 :int 4 :double)
        (cffi:foreign-funcall "mix" :int 1 :double 2d0 :float 0.5 :double 3d0 :double 4d0 :double)
        (cffi:foreign-funcall "half" :float 3.0 :float))
(format t "~&DLL STRING ~D ~A~%" (cffi:foreign-funcall "length" :string (format nil "h~Cllo" (code-char 233)) :size)
        (cffi:foreign-funcall "greeting" :string))
(let ((p (cffi:foreign-funcall "repeat" :string "ab" :int 3 :pointer)))
  (format t "~&DLL HEAP ~A~%" (cffi:foreign-string-to-lisp p))
  (cffi:foreign-funcall "release" :pointer p :void))
(cffi:with-foreign-pointer (p 16)
  (format t "~&DLL BUFFER ~D ~D~%" (cffi:foreign-funcall "fill" :pointer p :int 16 :int) (cffi:mem-ref p :uint8 5)))
(let ((v (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
  (cffi:with-shared-foreign-buffer (p v)
    (cffi:foreign-funcall "fill" :pointer p :int 4 :int))
  (format t "~&DLL SHARED ~S~%" (coerce v 'list)))
(format t "~&DLL EXCEPTIONS ~D ~D~%" (cffi:foreign-funcall "caught" :int 3 :int) (cffi:foreign-funcall "seh" :int))
(format t "~&DLL THREAD ~D~%" (cffi:foreign-funcall "threaded" :int 9 :int))
(format t "~&DLL FILE ~S~%" (= (cffi:foreign-funcall "file_size" :string "C:\\w\\library.dll" :long-long)
                               (length (djos-system::w-file-octets "/w/library.dll"))))
(format t "~&DLL TLS ~D ~D~%" (cffi:foreign-funcall "counter" :int) (cffi:foreign-funcall "counter" :int))
;; another Lisp thread calls on a thread of the DLL's of its own, at the same time as this one
(let* ((ids '())
       (start (get-internal-real-time))
       (peer (djos-system::make-thread
              (lambda ()
                (cffi:foreign-funcall "pause" :int 1000 :void)
                (list (cffi:foreign-funcall "counter" :int) (cffi:foreign-funcall "thread_id" :unsigned-int))))))
  (cffi:foreign-funcall "pause" :int 1000 :void)
  (push (cffi:foreign-funcall "thread_id" :unsigned-int) ids)
  (let ((other (djos-system::join-thread peer)))
    (format t "~&DLL CONCURRENT ~D ~S ~S~%" (first other) (/= (second other) (first ids))
            (< (- (get-internal-real-time) start) (* 1.8 internal-time-units-per-second)))))
(format t "~&DLL ATTACHED ~D~%" (cffi:foreign-funcall "attached" :int))
;; callbacks: the DLL calls Lisp functions, which may call the DLL again
(cffi:defcallback square :int ((x :int)) (* x x))
(cffi:defcallback hundred-more :int ((x :int)) (dll-add x 100))
(cffi:defcallback mix5 :double ((a :double) (b :int) (c :double) (d :int) (e :double)) (+ a b c d e))
(defparameter *words* '())
(cffi:defcallback note :void ((word :string)) (push word *words*))
(format t "~&DLL CALLBACK ~D ~D ~S~%"
        (cffi:foreign-funcall "apply_twice" :pointer (cffi:callback square) :int 3 :int)
        (cffi:foreign-funcall "apply_twice" :pointer (cffi:callback hundred-more) :int 1 :int)
        (cffi:foreign-funcall "combine" :pointer (cffi:callback mix5) :double))
(cffi:foreign-funcall "each_word" :pointer (cffi:callback note) :void)
(format t "~&DLL CALLBACK-WORDS ~S~%" (reverse *words*))
(format t "~&DLL CALLBACK-THREAD ~D~%" (cffi:foreign-funcall "on_thread" :pointer (cffi:callback square) :int 7 :int))
(cffi:defcallback refuse :int ((x :int)) (error "refused ~D" x))
(format t "~&DLL CALLBACK-ERROR ~A~%"
        (handler-case (cffi:foreign-funcall "apply_twice" :pointer (cffi:callback refuse) :int 5 :int)
          (error (e) (princ-to-string e))))
(format t "~&DLL CALLBACK-RECOVERED ~D~%"
        (handler-bind ((error (lambda (c) (declare (ignore c)) (invoke-restart 'cffi:recycle-cage))))
          (or (cffi:foreign-funcall "add" :int 1 :int 2 :int) (dll-add 1 2))))
(format t "~&DLL FAULT ~S~%"
        (handler-case (progn (cffi:foreign-funcall "crash" :int) nil)
          (cffi:cffi-access-violation (c) (cffi:fault-vector c))))
(format t "~&DLL RECYCLED ~S ~D~%"
        ;; a faulted library refuses calls until it is recycled
        (handler-bind ((error (lambda (c) (declare (ignore c)) (invoke-restart 'cffi:recycle-cage))))
          (cffi:foreign-funcall "crash" :int))
        (dll-add 20 22))
(format t "~&DLL MISSING ~S~%" (handler-case (progn (cffi:foreign-funcall "no_such_function" :int) nil) (error () t)))
(cffi:close-foreign-library 'library)
(format t "~&DLL END ~D~%" (- (djos-system::pool-frames-used) *frames-before*))
