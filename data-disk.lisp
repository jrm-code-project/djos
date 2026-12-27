;;; -*- mode: lisp; -*-
;;; The data disk (DATA-DISK.md 2): a GPT disk with one basic-data partition named DJOS-DATA,
;;; 1 MiB aligned, formatted FAT32 with the label DJOSDATA.  DJOS reads and writes it (virtio-blk
;;; under QEMU, StorVSC under Hyper-V) and Windows mounts it with Mount-VHD.
;;;
;;; The disk is built as a SPARSE-DISK, a table of the 1 MiB blocks that are not all zeros, so a
;;; 1 GiB disk needs only the few MiB its GPT, FATs and root directory touch: WRITE-VHDX turns it
;;; into a dynamic VHDX, WRITE-SPARSE-RAW into a raw image.  Like the boot image the result is a pure
;;; function of its arguments (fixed GUIDs, serial number and timestamps).

(in-package "DJOS-DISK-IMAGE")

(defstruct (sparse-disk (:conc-name sparse-disk/)
                        (:predicate sparse-disk?) (:constructor make-sparse-disk (size)))
  "A disk of SIZE bytes, of which only the blocks written so far exist: BLOCKS maps a block's number to its
octets."
  (size 0 :type integer :read-only t)
  (blocks (make-hash-table) :type hash-table :read-only t))

(defconstant +block-bytes+ (* 1024 1024) "The size of a SPARSE-DISK's blocks.")

(defun sparse-block (disk b)
  "The octets of DISK's block number B, made zero when nothing was written there yet."
  (or (gethash b (sparse-disk/blocks disk))
      (setf (gethash b (sparse-disk/blocks disk))
            (make-octets +block-bytes+))))

(defun sparse-put-octets (disk offset octets)
  "Write OCTETS at OFFSET of DISK."
  (do ((start 0))
      ((>= start (length octets)))
    (multiple-value-bind (b o) (floor (+ offset start) +block-bytes+)
      (replace (sparse-block disk b) octets :start1 o :start2 start)
      (incf start (- +block-bytes+ o)))))

(defun sparse-put-integer (disk offset value bytes)
  "Write VALUE little-endian in BYTES octets at OFFSET of DISK."
  (let ((v (make-array bytes :element-type '(unsigned-byte 8))))
    (put-integer v 0 value bytes)
    (sparse-put-octets disk offset v)))

(defun sparse-octets (disk)
  "The whole disk as one octet vector (for small disks and the tests)."
  (let ((v (make-octets (sparse-disk/size disk))))
    (maphash (lambda (b octets) (replace v octets :start1 (* b +block-bytes+))) (sparse-disk/blocks disk))
    v))

(defun write-sparse-raw (pathname disk)
  "Writes DISK as a raw image of its full size; returns PATHNAME."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (let ((zeros (make-octets +block-bytes+)))
      (dotimes (b (ceiling (sparse-disk/size disk) +block-bytes+))
        (write-sequence (or (gethash b (sparse-disk/blocks disk)) zeros) stream))))
  pathname)

(defparameter *basic-data-type-guid* "EBD0A0A2-B9E5-4433-87C0-68B6B72699C7")
(defparameter *data-disk-guid* "5D4A4F53-0000-4000-8000-444A4F530006")
(defparameter *data-partition-guid* "5D4A4F53-0000-4000-8000-444A4F530007")
(defparameter *data-volume-serial* #x444A4F54
  "The data disk's FAT32 volume serial number: DJOT.")

(defun data-geometry (total-sectors cluster-bytes)
  "Plist for the FAT32 data partition of a disk of TOTAL-SECTORS: :first-lba :sectors
:sectors-per-cluster :reserved :fat-sectors :clusters :last-usable.  The reserved region is grown
so the data region starts on a 1 MiB boundary of the disk (DATA-DISK.md 2.1)."
  (let* ((last-usable (- total-sectors 1 1 +gpt-entry-sectors+))
         (first-lba 2048)
         (sectors (* 2048 (floor (1+ (- last-usable first-lba)) 2048)))
         (spc (floor cluster-bytes +sector-bytes+))
         ;; Microsoft FAT specification, FAT32 FATSz
         (fat-sectors (ceiling (- sectors +fat-reserved-sectors+) (/ (+ (* 256 spc) +fat-count+) 2)))
         (reserved (- (* 2048 (ceiling (+ +fat-reserved-sectors+ (* +fat-count+ fat-sectors)) 2048)) (* +fat-count+ fat-sectors)))
         (clusters (floor (- sectors reserved (* +fat-count+ fat-sectors)) spc)))
    (unless (and (<= 1 spc 128) (= cluster-bytes (* spc +sector-bytes+)) (= spc (expt 2 (1- (integer-length spc)))))
      (error "~D bytes is not a valid cluster size." cluster-bytes))
    (when (< clusters +fat32-minimum-clusters+)
      (error "A ~D-sector disk with ~D-byte clusters is too small for FAT32 (~D clusters)."
             total-sectors cluster-bytes clusters))
    (list :first-lba first-lba :sectors sectors :sectors-per-cluster spc :reserved reserved
          :fat-sectors fat-sectors :clusters clusters :last-usable last-usable)))

(defun make-data-disk (&key (size-mib 1024) (cluster-bytes 4096) (label "DJOSDATA") files)
  "A SPARSE-DISK holding an empty DJOS data volume (see the file header) of SIZE-MIB MiB, or one
with FILES, a list of (\"name\" . octets), in its root directory (for the tests).  A name that is
not an upper-case 8.3 name is stored as a long name with an 8.3 alias.  The volume is clean (DATA-DISK.md 6.6)."
  (let* ((total (* size-mib 2048))
         (g (data-geometry total cluster-bytes))
         (disk (make-sparse-disk (* total +sector-bytes+)))
         (base (* (getf g :first-lba) +sector-bytes+))
         (reserved (getf g :reserved))
         (fat-sectors (getf g :fat-sectors))
         (clusters (getf g :clusters))
         (fat (list #x0FFFFFF8 +fat32-eoc+ +fat32-eoc+))   ; media, clean and no-error bits, root
         (next 3)
         (root (make-octets cluster-bytes)))
    (flet ((cluster-offset (c) (+ base (* (+ reserved (* +fat-count+ fat-sectors)) +sector-bytes+)
                                  (* (- c 2) cluster-bytes)))
           (put (offset octets) (sparse-put-octets disk offset octets)))
      (put-dirent root 0 (format nil "~11A" label) #x08 0 0)
      (let ((offset +fat-dirent-bytes+) (aliases 0))
        (dolist (file files)
          (let* ((name (car file))
                 (octets (cdr file))
                 (count (ceiling (length octets) cluster-bytes))
                 (name11 (if (short-name? name) (short-name name) (alias-short-name name (incf aliases))))
                 (long (unless (short-name? name) (lfn-entries name name11))))
            (when (> (+ offset (* +fat-dirent-bytes+ (1+ (length long)))) cluster-bytes)
              (error "Too many files for one root cluster."))
            (dolist (e long) (put-octets root offset e) (incf offset +fat-dirent-bytes+))
            (put-dirent root offset name11 #x20 (if (plusp count) next 0) (length octets))
            (incf offset +fat-dirent-bytes+)
            (when (plusp count)
              (sparse-put-octets disk (cluster-offset next) octets)
              ;; the file's cluster chain: each cluster links to the next, the last ends it
              (let ((links '()))
                (do ((c next (1+ c))) ((>= c (+ next count)))
                  (push (if (= c (+ next count -1)) +fat32-eoc+ (1+ c)) links))
                (setf fat (append fat (nreverse links))))
              (incf next count)))))
      (sparse-put-octets disk (cluster-offset 2) root)
      (dotimes (copy +fat-count+)
        (do ((tail fat (cdr tail))
             (i 0 (1+ i)))
            ((endp tail))
          (sparse-put-integer disk (+ base (* (+ reserved (* copy fat-sectors)) +sector-bytes+) (* 4 i))
                              (car tail) 4)))
      (put-volume-sectors #'put g :oem "MSWIN4.1" :serial *data-volume-serial* :label label
                          :free (- (+ clusters 2) next) :next next)
      (put-gpt #'put total
               (list (list *basic-data-type-guid* *data-partition-guid* (getf g :first-lba)
                           (+ (getf g :first-lba) (getf g :sectors) -1) "DJOS-DATA"))
               *data-disk-guid*))
    disk))

(defun write-data-disk (pathname &rest options &key size-mib cluster-bytes label files)
  "Writes MAKE-DATA-DISK as a dynamic VHDX (a .vhdx PATHNAME) or a raw image; returns PATHNAME."
  (declare (ignore size-mib cluster-bytes label files))
  (let ((disk (apply #'make-data-disk options)))
    (if (equalp (pathname-type pathname) "vhdx")
        (write-vhdx pathname disk)
        (write-sparse-raw pathname disk))))
