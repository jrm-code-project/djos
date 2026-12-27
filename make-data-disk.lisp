;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; Usage: sbcl --non-interactive --load make-data-disk.lisp [--eval '(defparameter cl-user::*data-disk* "path")']
;;; Writes a DJOS data disk (DATA-DISK.md 2): a 1 GiB dynamic VHDX with one FAT32 partition
;;; named DJOS-DATA, by default data/djos-data.vhdx, empty; the listener mounts it at /data/.  An
;;; existing file is never overwritten.
;;; RUN-QEMU.PS1, RUN-QEMU.SH and RUN-HYPERV.PS1 run this when the disk is missing.

(load (merge-pathnames "script-setup.lisp" *load-truename*))

(ql:quickload "djos-disk" :silent t)

(defvar cl-user::*data-disk* (merge-pathnames "data/djos-data.vhdx" cl-user::*djos-directory*))

(let ((path (merge-pathnames cl-user::*data-disk*)))
  (if (probe-file path)
      (format t "~&~A already exists; left as it is~%" (namestring path))
      (progn (funcall (find-symbol "WRITE-DATA-DISK" "DJOS-DISK-IMAGE") path)
             (format t "~&Created ~A~%" (namestring path)))))
