;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; Usage: sbcl --non-interactive [--eval '(defparameter cl-user::*memory-disk* "path")'] --load make-memory-disk.lisp
;;; Writes the memory disk (DATA-DISK.md 2.5): a dynamic VHDX with one FAT32 partition named DJOS-MEMORY, by default
;;; data/djos-memory.vhdx, holding this user's chatbot memory: ~/.chatbot/data/vectors/, ~/.chatbot/data/minions/ and
;;; ~/.Personas/.  The listener mounts it at /memory/.  DJOS writes to the disk, so an existing file is never
;;; overwritten: delete it to take a new copy.

(defvar cl-user::*memory-disk* (merge-pathnames "data/djos-memory.vhdx" *load-truename*))

;; The files and the disk are built in memory, which SBCL's default heap may be too small for.
(let ((mib 4096)
      (path (namestring (merge-pathnames cl-user::*memory-disk*))))
  (when (and (< (sb-ext:dynamic-space-size) (* mib 1024 1024))
             (not (sb-ext:posix-getenv "DJOS_MEMORY_DISK_HEAP")))
    (let ((child (sb-ext:run-program sb-ext:*runtime-pathname*
                                     (list "--dynamic-space-size" (princ-to-string mib) "--noinform"
                                           "--no-userinit" "--non-interactive"
                                           "--eval" (format nil "(defparameter cl-user::*memory-disk* ~S)" path)
                                           "--load" (namestring *load-truename*))
                                     :input nil :output t :error t
                                     :environment (cons "DJOS_MEMORY_DISK_HEAP=1" (sb-ext:posix-environ)))))
      (sb-ext:exit :code (sb-ext:process-exit-code child) :abort t))))

(load (merge-pathnames "script-setup.lisp" *load-truename*))

(ql:quickload "djos-disk" :silent t)

(let ((path (merge-pathnames cl-user::*memory-disk*)))
  (if (probe-file path)
      (format t "~&~A already exists; left as it is~%" (namestring path))
      (flet ((home (directory) (merge-pathnames directory (user-homedir-pathname))))
        (multiple-value-bind (path count)
            (funcall (find-symbol "WRITE-MEMORY-DISK" "DJOS-DISK-IMAGE") path
                     :vectors (home ".chatbot/data/vectors/")
                     :minions (home ".chatbot/data/minions/")
                     :personas (home ".Personas/"))
          (format t "~&Created ~A with ~D files~%" (namestring path) count)))))
