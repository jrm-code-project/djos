;;; Usage: sbcl --non-interactive --load make-data-disk.lisp [--eval '(defparameter cl-user::*data-disk* "path")']
;;; Writes a DJOS data disk (DATA-DISK.md 2): a 1 GiB dynamic VHDX with one FAT32 partition
;;; named DJOS-DATA, by default data/djos-data.vhdx, holding lib.fasl, the library compiled from lib/
;;; (COLD.md 6.7; (load-fasl "lib.fasl") at the REPL).  An existing file is never overwritten.
;;; RUN-QEMU.PS1, RUN-QEMU.SH and RUN-HYPERV.PS1 run this when the disk is missing.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

(defparameter cl-user::*djos-directory*
  (make-pathname :name nil :type nil :version nil :defaults *load-truename*))

(dolist (dir (list (merge-pathnames "../lap/" cl-user::*djos-directory*) cl-user::*djos-directory*))
  (pushnew (truename dir) asdf:*central-registry* :test #'equal))

(ql:quickload "djos-os" :silent t)

(defvar cl-user::*data-disk* (merge-pathnames "data/djos-data.vhdx" cl-user::*djos-directory*))

(let ((path (merge-pathnames cl-user::*data-disk*)))
  (if (probe-file path)
      (format t "~&~A already exists; left as it is~%" (namestring path))
      (progn (funcall (find-symbol "WRITE-DATA-DISK" "DJOS-DISK-IMAGE") path
                      :files (list (cons "lib.fasl" (funcall (find-symbol "BUILD-LIBRARY" "DJOS-COLD")))))
             (format t "~&Created ~A~%" (namestring path)))))
