;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; Usage: sbcl --dynamic-space-size 4096 --non-interactive --load make-image-disk.lisp
;;;          [--eval '(defparameter cl-user::*image* "path")'] (before --load)
;;; Writes an image-only disk (M8), build/image/djos-image.img and .vhdx: a FAT32 EFI System
;;; Partition holding one file, \EFI\BOOT\BOOTX64.EFI, the executable image: the kernel the image
;;; carries, with the image as a section of its own (D100).  The kernel boots the image in itself;
;;; there is no initrd.
;;; The image is cl-user::*image*: a file, or by default \djos.core on the data disk
;;; data/djos-data.vhdx, where (save-lisp-and-die "/data/djos.core") writes it.  The image must be
;;; of version 3 (saved under a listener kernel, which every listener disk has).
;;; RUN-QEMU.PS1 -Image boots the result.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

(defparameter cl-user::*djos-directory*
  (make-pathname :name nil :type nil :version nil :defaults *load-truename*))

(dolist (dir (list (merge-pathnames "../lap/" cl-user::*djos-directory*) cl-user::*djos-directory*))
  (pushnew (truename dir) asdf:*central-registry* :test #'equal))

(ql:quickload "djos-clc/test" :silent t)

(defvar cl-user::*image* nil)

(flet ((octets (path)
         (with-open-file (in path :element-type '(unsigned-byte 8))
           (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8))))
             (read-sequence b in)
             b))))
  (let ((image (if cl-user::*image*
                   (octets (merge-pathnames cl-user::*image*))
                   (let ((data (merge-pathnames "data/djos-data.vhdx" cl-user::*djos-directory*)))
                     (or (funcall (find-symbol "READ-DISK-FILE" "DJOS-DISK-IMAGE")
                                  (funcall (find-symbol "READ-VHDX" "DJOS-DISK-IMAGE") (octets data))
                                  "djos.core")
                         (error "~A holds no djos.core; save one with (save-lisp-and-die \"/data/djos.core\")."
                                (namestring data)))))))
    (multiple-value-bind (raw vhdx)
        (funcall (find-symbol "BUILD-IMAGE-DISK!" "DJOS-CLC-TEST") image
                 (merge-pathnames "build/image/" cl-user::*djos-directory*))
      (format t "~&Built ~A~%      ~A~%" (namestring raw) (namestring vhdx)))))
