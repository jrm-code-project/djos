;;; -*- mode: lisp; -*-
;;; NTFS volumes on block devices (DECISIONS.md D69, D71): a partition's sectors through BLOCK-READ
;;; and BLOCK-WRITE (block.lisp) under ntfs.lisp's reader and ntfs-write.lisp's writer, and a mount
;;; handler with the operations of fat-files.lisp's (D50), so CL's file functions read and write NTFS files
;;; as they do FAT32 ones.  A volume Windows did not leave clean mounts read-only, and says why.
;;; MOUNT, MOUNT-DISKS and UNMOUNT (mounts.lisp) hand NTFS partitions to MOUNT-NTFS-VOLUME and NTFS-UNMOUNT;
;;; unmounting ends the session of changes (the dirty flag cleared).

(in-package "DJOS-SYSTEM")

(defstruct (ntfs-mount (:conc-name ntfs-mount/) (:predicate ntfs-mount?)
                       (:constructor make-ntfs-mount (fs partition point read-only)) (:copier nil))
  "An NTFS session bound to a partition and mount point, with a volume mutex. READ-ONLY is
the reason writes are disabled, or NIL if permitted."
  (fs nil :read-only t) (partition nil :read-only t) (point nil :read-only t)
  (read-only nil :read-only t)                             ; why the volume cannot be changed, a string, or NIL
  (mutex (make-mutex :name "NTFS volume") :read-only t))

(defvar *ntfs-mounts* '() "The mounted NTFS volumes.")

(defun ntfs-mounted? (d first)
  "Return the NTFS mount beginning at sector FIRST on device D, or NIL."
  (find-mount *ntfs-mounts* d first #'ntfs-mount/partition))

(defun ntfs-handler (m)
  "Return a pathname handler that locks M, enforces its read-only status and translates NTFS errors
into file errors."
  (let ((fs (ntfs-mount/fs m)))
    (lambda (operation rest &rest arguments)
      (call-with-io-mutex (ntfs-mount/mutex m)
        (lambda ()
          (handler-case
              (ecase operation
                (:entry (ntfs-file fs rest))
                (:date (ntfs-file-date fs rest))
                (:directory-p (ntfs-directory? fs rest))
                (:files (ntfs-files fs rest (first arguments)))
                (:operations '(:set-date :store-changed))   ; files by range through pathnames.lisp (D90)
                ((:store :store-changed :delete :delete-directory :rename :make-directory :set-date)
                 (when (ntfs-mount/read-only m)
                   (signal-file-error rest "~A: the NTFS volume at ~A is read-only: ~A" rest (ntfs-mount/point m)
                                (ntfs-mount/read-only m)))
                 (ecase operation
                   (:store (ntfs-store fs rest (contents-octets (first arguments))))
                   (:store-changed (ntfs-store fs rest (first arguments) (second arguments) (third arguments)))
                   (:delete (ntfs-delete fs rest))
                   (:delete-directory (ntfs-delete-directory fs rest))
                   (:rename (ntfs-rename fs rest (first arguments)))
                   (:make-directory (ntfs-make-directory fs rest))
                   (:set-date (ntfs-set-date fs rest (first arguments))))))
            (ntfs-error (e) (signal-file-error rest "~A: ~A" rest e))))))))

(defun mount-ntfs-volume (d p at &optional read-only)
  "Mounts the NTFS volume of partition P of device D (MOUNT calls this), read-only when READ-ONLY
or when it cannot be changed; the mount point."
  (when (ntfs-mounted? d (partition/first p)) (error "~A is mounted already" p))
  (let* ((first (partition/first p))
         (fs (ntfs-open (lambda (sector count) (block-read d (+ first sector) count)) (partition/sectors p)
                        :write (lambda (sector octets) (block-write d (+ first sector) octets))
                        :flush (lambda () (block-flush d))))
         (why (cond (read-only "asked")
                    ((block-device/read-only d) "the device is read-only")
                    ((partition/backup p) "the GPT was read from its backup")
                    (t (ntfs-write-problem fs))))
         (point (if at
                    (let ((s (namestring (pathname at))))
                      (if (char= (char s (- (length s) 1)) #\/) s (concatenate 'string s "/")))
                    (mount-point-for (ntfs-volume-label fs))))
         (m (make-ntfs-mount fs p point why)))
    (when why (setf (ntfs-volume/write fs) nil))
    (push m *ntfs-mounts*)
    (setq *mounts* (sort (cons (cons point (ntfs-handler m)) *mounts*) #'> :key (lambda (x) (length (car x)))))
    (format t "~&DJOS: mounted ~A (NTFS ~A ~S, ~D MiB) at ~A~@[, read-only: ~A~]~%"
            (block-device/name d) (ntfs-volume-version fs) (ntfs-volume-label fs)
            (floor (ntfs-volume-bytes fs) (* 1024 1024)) point why)
    point))

(defun ntfs-unmount (mount-point)
  "Unmounts the NTFS volume at MOUNT-POINT, or every one when it is NIL; true if one was found."
  (let ((found nil))
    (dolist (m (if mount-point
                   (remove-if-not (lambda (m) (string-equal (ntfs-mount/point m) mount-point)) *ntfs-mounts*)
                   *ntfs-mounts*))
      ;; any operation in progress ends first; then the session's last writes, the dirty flag cleared
      (call-with-io-mutex (ntfs-mount/mutex m)
        (lambda () (handler-case (ntfs-close (ntfs-mount/fs m))
                     (error (e) (format t "~&DJOS: ~A was not closed cleanly: ~A~%" (ntfs-mount/point m) e)))))
      (setq *ntfs-mounts* (remove m *ntfs-mounts*)
            *mounts* (remove (ntfs-mount/point m) *mounts* :key #'car :test #'string=)
            found t)
      (format t "~&DJOS: unmounted ~A~%" (ntfs-mount/point m)))
    found))
