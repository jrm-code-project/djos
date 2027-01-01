;;; -*- mode: lisp; -*-
;;; Mounting (DECISIONS.md D50): MOUNT, UNMOUNT and MOUNT-DISKS for FAT32 volumes, and for LFS and
;;; NTFS ones, which they hand to lfs-mount.lisp and ntfs-mount.lisp; DELETE-DIRECTORY and DISKS.

(in-package "DJOS-SYSTEM")

;;; ---- mounting

(defvar *volumes* '() "The mounted FAT32 volumes, separate from the LFS and NTFS mount lists.")

(defun mount-point-for (label)
  "Choose an unused mount point from the lowercase LABEL, using volume for an absent or blank label
or NO NAME, and numeric suffixes for collisions."
  (let* ((base (string-downcase (string-trim " " (or label ""))))
         (base (if (or (string= base "") (string= base "no name")) "volume" base)))
    (let next ((n 1))
      (let ((point (if (= n 1) (format nil "/~A/" base) (format nil "/~A-~D/" base n))))
        (if (find point *mounts* :key #'car :test #'string-equal)
            (next (+ n 1))
            point)))))

(defun set-dirty (v dirty)
  "Marks the volume dirty (mounted) or clean, in FAT entry 1 and the boot sector (DATA-DISK.md
6.6), and writes the FSInfo next-free hint when it is marked clean."
  (let ((entry (fat-ref v 1)))
    (fat-set v 1 (if dirty (logand entry (lognot #x08000000)) (logior entry #x08000000)))
    (fat-write v))
  (dolist (s '(0 6))
    (let ((boot (vread v s 1)))
      (setf (aref boot #x41) (if dirty (logior (aref boot #x41) 1) (logand (aref boot #x41) #xFE)))
      (vwrite v s boot)))
  (let ((fsinfo (vread v (fat-volume/fsinfo v) 1)))
    (put-u32 fsinfo 488 #xFFFFFFFF)
    (put-u32 fsinfo 492 (fat-volume/next-free v))
    (vwrite v (fat-volume/fsinfo v) fsinfo))
  (vflush v))

(defun find-mount (mounts device first partition)
  "The one of MOUNTS whose partition, which the function PARTITION gives, begins at sector FIRST of DEVICE, or NIL."
  (find-if (lambda (mount)
             (let ((p (funcall partition mount)))
               (and (eq (partition/device p) device) (= (partition/first p) first))))
           mounts))

(defun fat-mounted? (device first)
  "The mounted FAT volume that begins at sector FIRST of DEVICE, or NIL."
  (find-if (lambda (v) (and (eq (fat-volume/device v) device) (= (fat-volume/first v) first))) *volumes*))

(defun volume-mounted? (device first)
  "The mount point of the volume from sector FIRST of DEVICE, whatever its file system, and whether it is mounted
read-only; NIL when it is not mounted."
  (let ((fat (fat-mounted? device first)) (lfs (lfs-mounted? device first)) (ntfs (ntfs-mounted? device first)))
    (cond (fat (values (fat-volume/mount-point fat) (fat-volume/read-only fat)))
          (lfs (values (lfs-mount/point lfs) (lfs-volume/read-only (lfs-mount/fs lfs))))
          (ntfs (values (ntfs-mount/point ntfs) (ntfs-mount/read-only ntfs))))))

(defun mount-directory (at label)
  "The mount point of a volume LABEL: AT, a pathname designator, as a directory's namestring, or without it a free one."
  (if at
      (let ((s (namestring (pathname at))))
        (if (char= (char s (- (length s) 1)) #\/) s (concatenate 'string s "/")))
      (mount-point-for label)))

(defun add-mount (point handler)
  "Serve the files under POINT through HANDLER; the longest mount points stay first, as MOUNT-OF needs."
  (setq *mounts* (sort (cons (cons point handler) *mounts*) #'> :key (lambda (m) (length (car m))))))

(defun mount (device &key partition at read-only)
  "Mounts the FAT32, LFS or NTFS volume of PARTITION (an index into DISK-PARTITIONS; by default the
first that holds one) of DEVICE (a block device or its index) at the directory AT (by default
/LABEL/, the volume label in lower case); returns the mount point.  LFS volumes go to
lfs-mount.lisp, NTFS volumes to ntfs-mount.lisp."
  (let* ((d (resolve-block-device device))
         (partitions (disk-partitions d))
         (p (cond ((integerp partition)
                   (or (find partition partitions :key #'partition/index)
                       (error "~A has no partition ~D" (block-device/name d) partition)))
                  (partition partition)
                  (t (or (find-if #'volume-kind partitions)
                         (error "~A holds no FAT32, LFS or NTFS volume" (block-device/name d))))))
         (boot (block-read d (partition/first p) 1)))
    (when (eq (volume-kind p) :lfs)
      (return-from mount (funcall 'mount-lfs-volume d p at read-only)))
    (when (eq (volume-kind p) :ntfs)
      (return-from mount (funcall 'mount-ntfs-volume d p at read-only)))
    (when (fat-mounted? d (partition/first p))
      (error "~A is mounted already" p))
    (unless (and (fat32-boot-sector? boot) (= (u16 boot 11) +block-sector-bytes+) (= (u16 boot 22) 0) (= (u16 boot 17) 0)
                 (plusp (little-endian-u32 boot 36)) (member (aref boot 16) '(1 2)) (= (u16 boot 42) 0)
                 (member (aref boot 13) '(1 2 4 8 16 32 64)))
      (error "~A does not hold a FAT32 volume DJOS can mount (512-byte sectors only)" p))
    (let* ((spc (aref boot 13)) (reserved (u16 boot 14)) (fats (aref boot 16)) (fat-sectors (little-endian-u32 boot 36))
           (total (if (zerop (u16 boot 19)) (little-endian-u32 boot 32) (u16 boot 19)))
           (data (+ reserved (* fats fat-sectors)))
           (clusters (floor (- total data) spc))
           (v (make-volume :partition p :device d :first (partition/first p)
                            :label (string-right-trim " " (map 'string #'code-char (subseq boot 71 82)))
                            :sectors-per-cluster spc :reserved reserved :fats fats :fat-sectors fat-sectors
                            :root (little-endian-u32 boot 44) :clusters clusters :data-sector data :fsinfo (u16 boot 48))))
      (when (< clusters #.djos-constants:+fat32-minimum-clusters+) (error "~A is FAT12 or FAT16, not FAT32" p))
      (let ((fsinfo (vread v (fat-volume/fsinfo v) 1)))
        (when (and (= (little-endian-u32 fsinfo 0) #x41615252) (= (little-endian-u32 fsinfo 484) #x61417272))
          (setf (fat-volume/next-free v) (little-endian-u32 fsinfo 492))))
      (let ((why (cond (read-only "asked")
                       ((block-device/read-only d) "the device is read-only")
                       ((partition/backup p) "the GPT was read from its backup")
                       ((logtest (u16 boot 40) #x80) "only one FAT is active")
                       ((or (not (logtest (fat-ref v 1) #x08000000)) (logtest (aref boot #x41) 1))
                        "the volume is dirty: run chkdsk on it"))))
        (setf (fat-volume/read-only v) (and why t)
              (fat-volume/mount-point v) (mount-directory at (fat-volume/label v)))
        (unless (fat-volume/read-only v) (set-dirty v t))
        (push v *volumes*)
        (add-mount (fat-volume/mount-point v) (volume-handler v))
        (format t "~&DJOS: mounted ~A (~S, ~D MiB) at ~A~@[, read-only: ~A~]~%"
                (block-device/name d) (fat-volume/label v) (floor (* clusters spc) 2048) (fat-volume/mount-point v) why)
        (fat-volume/mount-point v)))))

(defun unmount (&optional mount-point)
  "Unmounts the volume at MOUNT-POINT (by default every volume), marking a FAT32 volume clean; T."
  (let* ((point (and mount-point (namestring (pathname mount-point))))
         (lfs (and (fboundp 'lfs-unmount) (funcall 'lfs-unmount point)))
         (ntfs (and (fboundp 'ntfs-unmount) (funcall 'ntfs-unmount point))))
    (when (and (or lfs ntfs) mount-point) (return-from unmount t)))
  (dolist (v (if mount-point
                 (list (or (find (namestring (pathname mount-point)) *volumes* :key #'fat-volume/mount-point :test #'string-equal)
                           (error "Nothing is mounted at ~A" mount-point)))
                 *volumes*))
    (call-with-io-mutex (fat-volume/mutex v)
      (lambda () (unless (fat-volume/read-only v) (set-dirty v nil))))
    (setq *volumes* (remove v *volumes*)
          *mounts* (remove (fat-volume/mount-point v) *mounts* :key #'car :test #'string=))
    (format t "~&DJOS: unmounted ~A~%" (fat-volume/mount-point v)))
  t)

(defun discover-partitions (device)
  "Keep enumerating other devices on I/O failure. An empty disk is not an error."
  (handler-case (disk-partitions device)
    (error (condition)
      (format t "~&DJOS: ~A: reading partition table: ~A~%" (block-device/name device) condition)
      nil)))

(defun discover-volume-kind (partition)
  "Report a failed probe with its location without skipping later partitions."
  (handler-case (volume-kind partition)
    (error (condition)
      (format t "~&DJOS: ~A: partition ~D at sector ~D: ~A~%"
              (block-device/name (partition/device partition))
              (partition/index partition) (partition/first partition) condition)
      nil)))

(defparameter *named-mount-points* '(("DJOS-DATA" . "/data/") ("DJOS-MEMORY" . "/memory/"))
  "Where MOUNT-DISKS mounts the volumes of partitions with these names (DATA-DISK.md 2.3, 2.5).")

(defun mount-disks ()
  "Mounts the first FAT32, LFS or NTFS volume of each block device that has one, at its place in
*NAMED-MOUNT-POINTS* unless something is mounted there; the mount points.  A model disk, which has no volume, becomes
*ACTIVE-MODEL* (D241)."
  (prog1 (mapcan
          (lambda (d)
            (let ((p (find-if #'discover-volume-kind (discover-partitions d))))
              (when (and p (not (volume-mounted? d (partition/first p))))
                (let ((point (cdr (assoc (partition/name p) *named-mount-points* :test #'equal))))
                  (list (mount d :partition p
                                 :at (and (not (assoc point *mounts* :test #'equalp)) point)))))))
          (block-devices))
    (boot-step "the model disk" 'discover-model-disk)))

(defun delete-directory (pathspec)
  "Deletes the empty directory PATHSPEC, on a mounted volume or on the volume in memory; T."
  (let* ((key (namestring (merge-pathnames pathspec))) (mount (mount-of key)))
    (unless (if mount
                (mount-call mount :delete-directory key)
                ;; in memory: a directory made, and no file or directory under it
                (and (gethash key *directories*)
                     (not (block under
                            (flet ((check (k v)
                                     (declare (ignore v))
                                     (when (and (> (length k) (length key)) (string= key k :end2 (length key)))
                                       (return-from under t))))
                              (maphash #'check *files*)
                              (maphash #'check *directories*))
                            nil))
                     (remhash key *directories*)))
      (error 'simple-file-error :pathname pathspec :format-control "Cannot delete the directory ~A"
                                :format-arguments (list pathspec)))
    t))

(defun disks ()
  "Prints the block devices, their partitions and what is mounted; returns the number of devices."
  (let ((devices (block-devices)))
    (dolist (d devices (length devices))
      (format t "~&~A: ~D sectors (~D MiB)~:[~;, read-only~]~%" (block-device/name d) (block-device/sectors d)
              (floor (block-device/sectors d) 2048) (block-device/read-only d))
      (dolist (p (discover-partitions d))
        (multiple-value-bind (point read-only) (volume-mounted? d (partition/first p))
          (format t "~&  ~D: sectors ~D-~D~@[ ~S~]~@[, mounted at ~A~]~:[~;, read-only~]~%" (partition/index p)
                  (partition/first p) (+ (partition/first p) (partition/sectors p) -1) (partition/name p)
                  point read-only))))))
