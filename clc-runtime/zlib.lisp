;;; -*- mode: lisp; -*-
;;; One-shot zlib streams through the Linux CFFI worker (D141).

(in-package "DJOS-SYSTEM")

(define-foreign-library libz (:djos "libz.so.1"))

(defun zlib-library ()
  "Use an explicitly opened libz or start the bundled worker without changing the default DSO."
  (or (find-foreign-cage 'libz)
      (let ((*foreign-library* nil))
        (use-foreign-library libz :linux-root "/zlib"))))

(defun version ()
  "The version string of the loaded zlib."
  (let ((*foreign-library* (zlib-library)))
    (foreign-funcall "zlibVersion" :string)))

(define-condition zlib-error (error)
  ((operation :initarg :operation :reader get-operation)
   (status :initarg :status :reader get-status))
  (:report (lambda (condition stream)
             (format stream "zlib ~A failed with status ~D"
                     (get-operation condition) (get-status condition))))
  (:documentation "Signaled when a zlib operation fails with a status."))

(defun %zlib-transform (operation octets capacity)
  "With *FOREIGN-LIBRARY* bound to libz, call compress or uncompress with an in/out uLongf."
  (unless (and (integerp capacity) (<= 0 capacity +cage-window-size+))
    (error "Invalid zlib output capacity: ~S" capacity))
  (with-shared-foreign-buffer (source octets)
    (let* ((output (make-array capacity :element-type '(unsigned-byte 8)))
           (written
             (with-shared-foreign-buffer (dest output)
               (with-foreign-pointer (size (foreign-type-size :unsigned-long))
                 (setf (mem-ref size :unsigned-long) capacity)
                 (let ((status (foreign-funcall operation :pointer dest :pointer size
                                 :pointer source :unsigned-long (length octets) :int)))
                   (unless (zerop status)
                     (error 'zlib-error :operation operation :status status)))
                 (mem-ref size :unsigned-long)))))
      (unless (<= written capacity) (error "Invalid zlib output length: ~D" written))
      (if (= written capacity) output (subseq output 0 written)))))

(defun compress (octets)
  "Return a zlib stream for the non-displaced octet vector OCTETS."
  (let ((*foreign-library* (zlib-library)))
    (%zlib-transform "compress" octets
                     (foreign-funcall "compressBound" :unsigned-long (length octets) :unsigned-long))))

(defun decompress (octets max-size)
  "Decode a zlib stream into at most MAX-SIZE octets. Signal ZLIB-ERROR on failure."
  (let ((*foreign-library* (zlib-library)))
    (%zlib-transform "uncompress" octets max-size)))

(defun uncompress (octets max-size)
  "The zlib spelling of DECOMPRESS."
  (decompress octets max-size))

(let ((package (or (find-package "DJOS-ZLIB") (make-package "DJOS-ZLIB" :use nil)))
      (symbols '(libz version compress decompress uncompress zlib-error get-status)))
  (import symbols package)
  (export symbols package))
(import '(compress decompress) "COMMON-LISP-USER")
