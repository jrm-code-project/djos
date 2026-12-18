(defpackage "TRIVIAL-GRAY-STREAMS"
  (:use "COMMON-LISP")
  (:export "FUNDAMENTAL-STREAM" "FUNDAMENTAL-INPUT-STREAM" "FUNDAMENTAL-OUTPUT-STREAM"
           "FUNDAMENTAL-BINARY-INPUT-STREAM" "FUNDAMENTAL-BINARY-OUTPUT-STREAM"
           "FUNDAMENTAL-CHARACTER-INPUT-STREAM" "FUNDAMENTAL-CHARACTER-OUTPUT-STREAM"
           "TRIVIAL-GRAY-STREAM-MIXIN" "STREAM-ELEMENT-TYPE" "OPEN-STREAM-P" "CLOSE"
           "INPUT-STREAM-P" "OUTPUT-STREAM-P" "STREAM-READ-BYTE" "STREAM-WRITE-BYTE"
           "STREAM-READ-CHAR" "STREAM-UNREAD-CHAR" "STREAM-WRITE-CHAR" "STREAM-FILE-POSITION"
           "STREAM-READ-SEQUENCE" "STREAM-WRITE-SEQUENCE" "STREAM-LISTEN" "STREAM-CLEAR-INPUT"
           "STREAM-CLEAR-OUTPUT" "STREAM-FINISH-OUTPUT" "STREAM-FORCE-OUTPUT"))
(in-package "TRIVIAL-GRAY-STREAMS")

(defclass trivial-gray-stream-mixin () ())
(defclass fundamental-stream () ())
(defclass fundamental-input-stream (fundamental-stream) ())
(defclass fundamental-output-stream (fundamental-stream) ())
(defclass fundamental-binary-input-stream (fundamental-input-stream) ())
(defclass fundamental-binary-output-stream (fundamental-output-stream) ())
(defclass fundamental-character-input-stream (fundamental-input-stream) ())
(defclass fundamental-character-output-stream (fundamental-output-stream) ())

(defgeneric stream-read-byte (stream))
(defgeneric stream-write-byte (stream byte))
(defgeneric stream-read-char (stream))
(defgeneric stream-unread-char (stream char))
(defgeneric stream-write-char (stream char))
(defgeneric stream-read-sequence (stream sequence start end &key))
(defgeneric stream-write-sequence (stream sequence start end &key))
(defgeneric stream-file-position (stream))
(defgeneric stream-listen (stream))
(defgeneric stream-clear-input (stream))
(defgeneric stream-clear-output (stream))
(defgeneric stream-finish-output (stream))
(defgeneric stream-force-output (stream))

(defvar *native-close* (symbol-function 'close))
(defvar *native-open* (symbol-function 'open-stream-p))
(defvar *native-input* (symbol-function 'input-stream-p))
(defvar *native-output* (symbol-function 'output-stream-p))
(defvar *native-type* (symbol-function 'stream-element-type))
(defgeneric close (stream &key abort)
  (:method (stream &key abort) (funcall *native-close* stream :abort abort)))
(defgeneric open-stream-p (stream)
  (:method (stream) (funcall *native-open* stream)))
(defgeneric input-stream-p (stream)
  (:method (stream) (funcall *native-input* stream))
  (:method ((stream fundamental-input-stream)) t))
(defgeneric output-stream-p (stream)
  (:method (stream) (funcall *native-output* stream))
  (:method ((stream fundamental-output-stream)) t))
(defgeneric stream-element-type (stream)
  (:method (stream) (funcall *native-type* stream)))
