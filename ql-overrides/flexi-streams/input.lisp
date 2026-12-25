;;; -*- mode: lisp; -*-
(defpackage "FLEXI-STREAMS"
  (:nicknames "FLEX")
  (:use "COMMON-LISP")
  (:export "OCTET" "MAKE-FLEXI-STREAM" "MAKE-IN-MEMORY-INPUT-STREAM" "WITH-INPUT-FROM-SEQUENCE"
           "EXTERNAL-FORMAT" "MAKE-EXTERNAL-FORMAT" "EXTERNAL-FORMAT-NAME"
           "EXTERNAL-FORMAT-EOL-STYLE" "OCTETS-TO-STRING" "STRING-TO-OCTETS"))
(in-package "FLEXI-STREAMS")

(deftype octet () '(unsigned-byte 8))

(defstruct (external-format (:constructor new-external-format (name)))
  (name nil :read-only t)
  (eol-style :lf :read-only t))

(defparameter *utf-8* (new-external-format :utf-8))
(defparameter *latin-1* (new-external-format :iso-8859-1))

(defun make-external-format (name &key (eol-style :lf))
  "Resolve a UTF-8 or Latin-1 charset name, preserving LF line endings."
  (unless (eq eol-style :lf) (error "Unsupported EOL style ~S" eol-style))
  (cond ((external-format-p name) name)
        ((member name '(:utf-8 :utf8) :test #'string-equal) *utf-8*)
        ((member name '(:latin-1 :latin1 :iso-8859-1 :iso8859-1) :test #'string-equal) *latin-1*)
        (t (error "Unsupported external format ~S" name))))

(defmethod make-load-form ((format external-format) &optional environment)
  (declare (ignore environment))
  `(make-external-format ,(external-format-name format)))

(defun resolve-format (designator)
  "Accept a format object, a charset name, or a name followed by options."
  (if (consp designator)
      (apply #'make-external-format designator)
      (make-external-format designator)))

(defun make-flexi-stream (input &key (external-format :utf-8))
  "Decode a binary input stream as UTF-8 or Latin-1, preserving LF line endings."
  (let ((latin-1 (eq (external-format-name (resolve-format external-format)) :iso-8859-1))
        (stream (djos-system::make-callback-stream))
        (bytes (make-array 4 :element-type '(unsigned-byte 8))))
    (setf (djos-system::stream/etype stream) 'character
          (djos-system::stream/listen-fn stream) (lambda () (listen input))
          (djos-system::stream/close-fn stream) (lambda () (close input))
          (djos-system::stream/abort-fn stream) (lambda () (close input :abort t))
          (djos-system::stream/in stream)
          (lambda ()
            (let ((b (read-byte input nil)))
              (when b
                (if (or latin-1 (< b 128))
                    (code-char b)
                    (let ((n (cond ((<= #xc2 b #xdf) 2) ((<= #xe0 b #xef) 3)
                                   ((<= #xf0 b #xf4) 4) (t (error "Invalid UTF-8 byte ~D" b)))))
                      (setf (aref bytes 0) b)
                      (unless (= (read-sequence bytes input :start 1 :end n) n)
                        (error "Incomplete UTF-8 character"))
                      (multiple-value-bind (char count) (djos-system::utf-8-decode-at bytes 0 n)
                        (unless (and (= count n) char
                                     (<= (case n (2 #x80) (3 #x800) (4 #x10000))
                                         (char-code char) #x10ffff)
                                     (not (<= #xd800 (char-code char) #xdfff)))
                          (error "Invalid UTF-8 sequence"))
                        char)))))))
    stream))

(defun make-in-memory-input-stream (octets &key (start 0) end transformer)
  "Read the selected range of a list or vector, optionally transforming each element."
  (let* ((size (length octets))
         (limit (or end size))
         (stream (djos-system::make-callback-stream)))
    (unless (<= 0 start limit size)
      (error "Invalid octet range ~D to ~D" start limit))
    (setf (djos-system::stream/etype stream) '(unsigned-byte 8)
          (djos-system::stream/listen-fn stream) (lambda () (< start limit))
          (djos-system::stream/in stream)
          (let ((tail (and (listp octets) (nthcdr start octets))))
            (lambda ()
              (when (< start limit)
                (let ((item (if tail (pop tail) (aref octets start))))
                  (incf start)
                  (if transformer (funcall transformer item) item))))))
    stream))

(defmacro with-input-from-sequence ((var sequence &rest options) &body body)
  "Bind VAR to a binary input stream over SEQUENCE for the duration of BODY."
  `(with-open-stream (,var (make-in-memory-input-stream ,sequence ,@options))
     ,@body))

(defun octets-to-string (octets &key (external-format :utf-8) (start 0) end)
  "Decode the selected byte range using MAKE-FLEXI-STREAM."
  (let ((limit (or end (length octets))))
    (with-open-stream (in (make-flexi-stream (make-in-memory-input-stream octets :start start :end limit)
                                            :external-format external-format))
      (let* ((text (make-string (- limit start)))
             (count (read-sequence text in)))
        (if (= count (length text)) text (subseq text 0 count))))))

(defun string-to-octets (string &key (external-format :utf-8) (start 0) end)
  "Encode the selected characters without truncating characters outside Latin-1."
  (let ((text (if (and (zerop start) (null end)) string (subseq string start end))))
    (ecase (external-format-name (resolve-format external-format))
      (:utf-8 (djos-system::utf-8-octets text))
      (:iso-8859-1
       (map '(vector (unsigned-byte 8))
            (lambda (c)
              (unless (< (char-code c) 256) (error "~S is not a Latin-1 character" c))
              (char-code c))
            text)))))
