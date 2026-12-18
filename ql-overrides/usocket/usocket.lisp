(defpackage "USOCKET"
  (:use "COMMON-LISP")
  (:export "SOCKET-CONNECT" "SOCKET-STREAM" "SOCKET-OPTION" "SOCKET-CLOSE"))
(in-package "USOCKET")

(defun socket-connect (host port &key timeout (element-type '(unsigned-byte 8)))
  "Open a binary TCP client connection with a connection deadline in seconds."
  (unless (equal element-type '(unsigned-byte 8))
    (error "DJOS TCP streams require octets"))
  (djos-system::open-tcp-stream host port :connect-timeout (or timeout 10)))

(defun socket-stream (socket)
  "A DJOS TCP client socket is already a buffered binary stream."
  socket)

(defun socket-close (socket)
  (close socket))

(defun socket-option (socket option)
  (unless (eq option :receive-timeout) (error "Unsupported socket option ~S" option))
  (djos-system::tcp-stream/timeout socket))

(defun (setf socket-option) (value socket option)
  (unless (eq option :receive-timeout) (error "Unsupported socket option ~S" option))
  (setf (djos-system::tcp-stream/timeout socket) value))
