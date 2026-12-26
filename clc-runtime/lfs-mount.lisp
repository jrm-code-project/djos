;;; -*- mode: lisp; -*-
;;; LFS volumes on block devices (docs/LFS.md 6; DECISIONS.md D55): a partition's 4 KiB blocks
;;; through BLOCK-READ, BLOCK-WRITE and BLOCK-FLUSH (block.lisp), and a mount handler with the
;;; operations of fat-files.lisp's (D50), so CL's file functions reach LFS files as they reach FAT32 ones.
;;; MOUNT, MOUNT-DISKS and UNMOUNT (mounts.lisp) hand LFS partitions to MOUNT-LFS-VOLUME and LFS-UNMOUNT.

(in-package "DJOS-SYSTEM")

(defparameter +lfs-partition-type+ "536D5247-8B45-4E2C-B20B-184B013C5A4A"
  "The GPT partition type of an LFS volume.")

(defstruct (lfs-mount (:conc-name lfs-mount/) (:predicate lfs-mount?)
                      (:constructor make-lfs-mount (fs partition point)) (:copier nil))
  "An open LFS volume bound to a partition and pathname prefix, with a mutex for volume operations."
  (fs nil :read-only t) (partition nil :read-only t) (point nil :read-only t)
  (mutex (make-mutex :name "LFS volume") :read-only t))

(defvar *lfs-mounts* '() "The mounted LFS volumes.")

(defun lfs-device-functions (p)
  "The READ, WRITE and FLUSH functions and the block count of the partition P."
  (let ((d (partition/device p)) (first (partition/first p)))
    (values (lambda (block count) (block-read d (+ first (* 8 block)) (* 8 count)))
            (lambda (block octets) (block-write d (+ first (* 8 block)) octets))
            (lambda () (block-flush d))
            (floor (partition/sectors p) 8))))

(defun lfs-mounted? (d first)
  "Return the LFS mount beginning at sector FIRST on device D, or NIL."
  (find-mount *lfs-mounts* d first #'lfs-mount/partition))

(defun format-lfs (device &key partition (label "lfs"))
  "Writes an empty LFS volume (docs/LFS.md) on PARTITION (an index into DISK-PARTITIONS, or a
PARTITION) of DEVICE, by default on the whole device; returns the volume's blocks.  Whatever was
there is lost."
  (let* ((d (resolve-block-device device))
         (p (cond ((null partition) (make-partition d 0 0 (block-device/sectors d) nil :whole-disk nil))
                  ((integerp partition) (or (find partition (disk-partitions d) :key #'partition/index)
                                            (error "~A has no partition ~D" (block-device/name d) partition)))
                  (t partition))))
    (when (block-device/read-only d) (error "~A is read-only" (block-device/name d)))
    (when (lfs-mounted? d (partition/first p)) (error "~A is mounted" p))
    (multiple-value-bind (read write flush blocks) (lfs-device-functions p)
      (lfs-volume/blocks (lfs-format read write flush blocks :label label)))))


(defun lfs-handler (m)
  "Return a pathname handler that serializes operations on M and translates LFS errors into file
errors."
  (let ((fs (lfs-mount/fs m)))
    (lambda (operation rest &rest arguments)
      (call-with-io-mutex (lfs-mount/mutex m)
        (lambda ()
          (handler-case
              (ecase operation
                (:entry (lfs-file fs rest))
                (:date (lfs-file-date fs rest))
                (:store (lfs-store fs rest (contents-octets (first arguments))))
                (:store-changed (lfs-store fs rest (first arguments) (second arguments) (third arguments)))
                (:delete (lfs-delete fs rest))
                (:delete-directory (lfs-delete fs (string-right-trim "/" rest) t))
                (:rename (lfs-rename fs (string-right-trim "/" rest) (string-right-trim "/" (first arguments))))
                (:directory-p (lfs-directory? fs rest))
                (:make-directory (lfs-make-directory fs rest))
                (:files (lfs-files fs rest (first arguments)))
                (:set-date (lfs-set-date fs rest (first arguments)))
                (:operations '(:set-date :store-changed)))   ; files by range through pathnames.lisp (D90)
            (lfs-error (e) (signal-file-error rest "~A: ~A" rest e))))))))

(defun mount-lfs-volume (d p at read-only)
  "Mounts the LFS volume of partition P of device D (MOUNT calls this); the mount point."
  (when (lfs-mounted? d (partition/first p)) (error "~A is mounted already" p))
  (multiple-value-bind (read write flush blocks) (lfs-device-functions p)
    (let* ((fs (lfs-open read write flush blocks
                         :read-only (cond (read-only "asked")
                                          ((block-device/read-only d) "the device is read-only")
                                          ((partition/backup p) "the GPT was read from its backup"))))
           (point (if at
                      (let ((s (namestring (pathname at))))
                        (if (char= (char s (- (length s) 1)) #\/) s (concatenate 'string s "/")))
                      (mount-point-for (lfs-volume/label fs))))
           (m (make-lfs-mount fs p point)))
      (push m *lfs-mounts*)
      (setq *mounts* (sort (cons (cons point (lfs-handler m)) *mounts*) #'> :key (lambda (x) (length (car x)))))
      (format t "~&DJOS: mounted ~A (LFS ~S, ~D MiB, commit ~D) at ~A~@[, read-only: ~A~]~%"
              (block-device/name d) (lfs-volume/label fs) (floor (lfs-volume/blocks fs) 256) (lfs-volume/sequence fs) point
              (lfs-volume/read-only fs))
      point)))

(defun lfs-unmount (mount-point)
  "Unmounts the LFS volume at MOUNT-POINT, or every one when it is NIL; true if one was found.
Nothing is written: every commit is complete."
  (let ((found nil))
    (dolist (m (if mount-point
                   (remove-if-not (lambda (m) (string-equal (lfs-mount/point m) mount-point)) *lfs-mounts*)
                   *lfs-mounts*))
      (call-with-io-mutex (lfs-mount/mutex m) (lambda () nil))   ; any change in progress ends first
      (setq *lfs-mounts* (remove m *lfs-mounts*)
            *mounts* (remove (lfs-mount/point m) *mounts* :key #'car :test #'string=)
            found t)
      (format t "~&DJOS: unmounted ~A~%" (lfs-mount/point m)))
    found))

(defun lfs-check (mount-point)
  "Reads every object of the LFS volume at MOUNT-POINT and checks every CRC and its free map:
(:files N :directories N :live-blocks N ...), or an error naming the damage."
  (let ((m (or (find (namestring (pathname mount-point)) *lfs-mounts* :key #'lfs-mount/point :test #'string-equal)
               (error "No LFS volume is mounted at ~A" mount-point))))
    (call-with-io-mutex (lfs-mount/mutex m)
      (lambda ()
        (multiple-value-bind (files directories live) (lfs-verify (lfs-mount/fs m))
          (list* :files files :directories directories :live-blocks live (lfs-statistics (lfs-mount/fs m))))))))

(import '(format-lfs lfs-check) "COMMON-LISP-USER")
