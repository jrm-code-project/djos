;;; -*- mode: lisp; -*-
;;; The model disk (DATA-DISK.md 2.6): a GGUF file as a disk, without partitions or a file system, so that DJOS can map it.

(in-package "DJOS-DISK-IMAGE")

(defun starts-with? (pathname offset text)
  "Whether the file PATHNAME has the ASCII characters of TEXT at byte OFFSET."
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (and (<= (+ offset (length text)) (file-length stream))
         (let ((octets (make-octets (length text))))
           (file-position stream offset)
           (read-sequence octets stream)
           (every (lambda (octet char) (= octet (char-code char))) octets text)))))

(defun model-disk? (pathname)
  "Whether the file PATHNAME is a model disk: a VHDX as WRITE-VHDX makes it whose first block begins a GGUF file."
  (and (starts-with? pathname 0 "vhdxfile") (starts-with? pathname +vhdx-payload+ "GGUF")))

(defun write-model-disk (pathname gguf)
  "Writes the GGUF file GGUF, from sector 0 on, as the dynamic VHDX PATHNAME; returns PATHNAME and the bytes of the model.
A model disk that is there already is replaced, once the new one is complete; any other file is not."
  (let ((new (make-pathname :type "partial" :defaults pathname)))
    (unless (starts-with? gguf 0 "GGUF") (error "~A is not a GGUF file." (uiop:native-namestring gguf)))
    (when (and (probe-file pathname) (not (model-disk? pathname)))
      (error "~A is no model disk; it is left as it is." (uiop:native-namestring pathname)))
    (unwind-protect
         (progn (write-vhdx new gguf)
                (uiop:rename-file-overwriting-target new pathname))
      (uiop:delete-file-if-exists new))
    (values pathname (with-open-file (stream gguf :element-type '(unsigned-byte 8)) (file-length stream)))))
