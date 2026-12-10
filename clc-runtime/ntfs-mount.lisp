;;; -*- mode: lisp; -*-
;;; NTFS volumes on block devices (DECISIONS.md D69): a partition's sectors through BLOCK-READ
;;; (block.lisp) under ntfs.lisp's reader, and a mount handler with the operations of fat.lisp's
;;; (D50), so CL's file functions read NTFS files as they read FAT32 ones.  The volume is read-only:
;;; every operation that would change it is a FILE-ERROR.  MOUNT, MOUNT-DISKS and UNMOUNT (fat.lisp)
;;; hand NTFS partitions to %NTFS-MOUNT and %NTFS-UNMOUNT.

(in-package "DJOS-SYSTEM")

(defstruct (%ntfs-mount (:constructor %make-ntfs-mount (fs partition point)) (:copier nil))
  fs partition point
  (mutex (make-mutex :name "NTFS volume")))

(defvar %*ntfs-mounts* '() "The mounted NTFS volumes.")

(defun %ntfs-mounted-p (d first)
  (find-if (lambda (m) (let ((p (%ntfs-mount-partition m)))
                         (and (eq (partition-device p) d) (= (partition-first p) first))))
           %*ntfs-mounts*))

(defun %ntfs-handler (m)
  (let ((fs (%ntfs-mount-fs m)))
    (lambda (operation rest &rest arguments)
      (call-with-mutex (%ntfs-mount-mutex m)
        (lambda ()
          (handler-case
              (ecase operation
                (:entry (ntfs-file fs rest))
                (:date (ntfs-file-date fs rest))
                (:directory-p (ntfs-directory-p fs rest))
                (:files (ntfs-files fs rest (first arguments)))
                ((:store :delete :delete-directory :rename :make-directory)
                 (%file-error rest "~A: the NTFS volume at ~A is read-only" rest (%ntfs-mount-point m))))
            (ntfs-error (e) (%file-error rest "~A: ~A" rest e))))))))

(defun %ntfs-mount (d p at)
  "Mounts the NTFS volume of partition P of device D, read-only (MOUNT calls this); the mount point."
  (when (%ntfs-mounted-p d (partition-first p)) (error "~A is mounted already" p))
  (let* ((first (partition-first p))
         (fs (ntfs-open (lambda (sector count) (block-read d (+ first sector) count)) (partition-sectors p)))
         (point (if at
                    (let ((s (namestring (pathname at))))
                      (if (char= (char s (- (length s) 1)) #\/) s (concatenate 'string s "/")))
                    (%mount-point-for (ntfs-volume-label fs))))
         (m (%make-ntfs-mount fs p point)))
    (push m %*ntfs-mounts*)
    (setq %*mounts* (sort (cons (cons point (%ntfs-handler m)) %*mounts*) #'> :key (lambda (x) (length (car x)))))
    (format t "~&DJOS: mounted ~A (NTFS ~A ~S, ~D MiB) at ~A, read-only~:[~;; the volume is dirty: run chkdsk on it~]~%"
            (block-device-name d) (ntfs-volume-version fs) (ntfs-volume-label fs)
            (floor (ntfs-volume-bytes fs) (* 1024 1024)) point (ntfs-volume-dirty-p fs))
    point))

(defun %ntfs-unmount (mount-point)
  "Unmounts the NTFS volume at MOUNT-POINT, or every one when it is NIL; true if one was found."
  (let ((found nil))
    (dolist (m (if mount-point
                   (remove-if-not (lambda (m) (string-equal (%ntfs-mount-point m) mount-point)) %*ntfs-mounts*)
                   %*ntfs-mounts*))
      (call-with-mutex (%ntfs-mount-mutex m) (lambda () nil))   ; any read in progress ends first
      (setq %*ntfs-mounts* (remove m %*ntfs-mounts*)
            %*mounts* (remove (%ntfs-mount-point m) %*mounts* :key #'car :test #'string=)
            found t)
      (format t "~&DJOS: unmounted ~A~%" (%ntfs-mount-point m)))
    found))
