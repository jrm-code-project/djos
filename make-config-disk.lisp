;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; Usage: sbcl --no-userinit --non-interactive --load make-config-disk.lisp --end-toplevel-options DIRECTORY IMAGE
;;; Writes the files below DIRECTORY to the raw disk IMAGE, whose FAT32 volume CONFIG the listener mounts at /config/.
;;; run-qemu.ps1 makes a new one for each boot.  Empty directories, git checkouts and __pycache__ are left out.

(load (merge-pathnames "script-setup.lisp" *load-truename*))

(ql:quickload "djos-disk" :silent t)

(in-package "DJOS-DISK-IMAGE")

(destructuring-bind (directory image) (last sb-ext:*posix-argv* 2)
  (let* ((files (loop for (path . octets) in (tree-files (uiop:parse-native-namestring directory :ensure-directory t) "")
                      collect (cons (string-left-trim "/" path) octets)))
         (bytes (loop for (nil . octets) in files sum (length octets))))
    (write-disk-image (uiop:parse-native-namestring image) files
                      :label "CONFIG" :size-mib (max 64 (* 2 (ceiling bytes +block-bytes+))))
    (format t "~&/config/: ~D files of ~A, read-only~%" (length files) directory)))
