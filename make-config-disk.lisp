;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; Usage: sbcl --no-userinit --non-interactive --load make-config-disk.lisp --end-toplevel-options DIRECTORY IMAGE
;;; Writes the files below DIRECTORY to the disk IMAGE, a VHDX if it is named so and else raw, whose FAT32 volume CONFIG
;;; the listener mounts at /config/.  run-qemu.ps1 and run-hyperv.ps1 make a new one for each boot.  Empty directories, git
;;; checkouts and __pycache__ are left out.

(load (merge-pathnames "script-setup.lisp" *load-truename*))

(ql:quickload "djos-disk" :silent t)

(in-package "DJOS-DISK-IMAGE")

(destructuring-bind (directory image) (last sb-ext:*posix-argv* 2)
  (let* ((files (loop for (path . octets) in (tree-files (uiop:parse-native-namestring directory :ensure-directory t) "")
                      collect (cons (string-left-trim "/" path) octets)))
         (bytes (loop for (nil . octets) in files sum (length octets)))
         (size-mib (max 64 (* 2 (ceiling bytes +block-bytes+))))
         (disk (make-disk-image files :label "CONFIG" :size-mib size-mib))
         (volume (* +sector-bytes+ (getf (esp-geometry (* size-mib 2048)) :first-lba)))
         (path (uiop:parse-native-namestring image)))
    ;; Hyper-V cannot attach a disk read-only.  DJOS never writes to a volume that says only one of its FATs is
    ;; active: BPB_ExtFlags bit 7, in the boot sector and in its backup.
    (dolist (sector '(0 6))
      (put-integer disk (+ volume (* sector +sector-bytes+) 40) #x80 2))
    (if (string-equal (pathname-type path) "vhdx") (write-vhdx path disk) (write-octets path disk))
    (format t "~&/config/: ~D files of ~A, read-only~%" (length files) directory)))
