;;; -*- mode: lisp; -*-
;;; sbcl --dynamic-space-size 4096 --non-interactive --load make-linux-library-disk.lisp
;;; Build an optional, separate Linux library volume. Never replace existing user data.
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(dolist (dir '("../lap/" "./"))
  (pushnew (truename (merge-pathnames dir (uiop:pathname-directory-pathname *load-truename*)))
           asdf:*central-registry* :test #'equal))
(ql:quickload "djos-clc/test" :silent t)
(in-package "DJOS-CLC-TEST")

(let ((path (djos-build-file "data/djos-linux.vhdx")))
  (if (probe-file path)
      (format t "~&~A already exists; left as it is~%" path)
      (let ((disk (djos-disk-image:make-disk-image (linux-library-files) :label "LINUX" :size-mib 128)))
        (ensure-directories-exist path)
        (djos-disk-image:write-vhdx path disk)
        (format t "~&Created ~A~%" path))))
