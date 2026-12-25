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

(defconstant +block-bytes+ (* 1024 1024))

(defun sparse-block (disk b)
  "The octets of DISK's block number B, made zero when nothing was written there yet."
  (or (gethash b (sparse-disk/blocks disk))
      (setf (gethash b (sparse-disk/blocks disk))
            (make-array +block-bytes+ :element-type '(unsigned-byte 8) :initial-element 0))))

(defun sparse-put-octets (disk offset octets)
  "Write OCTETS at OFFSET of DISK."
  (dotimes (i (length octets))
    (let ((o (+ offset i)))
      (setf (aref (sparse-block disk (floor o +block-bytes+)) (mod o +block-bytes+)) (aref octets i)))))

(defun sparse-put-integer (disk offset value bytes)
  "Write VALUE little-endian in BYTES octets at OFFSET of DISK."
  (let ((v (make-array bytes :element-type '(unsigned-byte 8))))
    (put-integer v 0 value bytes)
    (sparse-put-octets disk offset v)))

(defun sparse-octets (disk)
  "The whole disk as one octet vector (for small disks and the tests)."
  (let ((v (make-array (sparse-disk/size disk) :element-type '(unsigned-byte 8) :initial-element 0)))
    (maphash (lambda (b octets) (replace v octets :start1 (* b +block-bytes+))) (sparse-disk/blocks disk))
    v))

(defun write-sparse-raw (pathname disk)
  "Writes DISK as a raw image of its full size; returns PATHNAME."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (let ((zeros (make-array +block-bytes+ :element-type '(unsigned-byte 8) :initial-element 0)))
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

(defun put-gpt (disk total partitions disk-guid)
  "A protective MBR and both GPTs on the sparse DISK of TOTAL sectors, for PARTITIONS, a list of
(type-guid partition-guid first-lba last-lba name)."
  (let ((mbr (make-array +sector-bytes+ :element-type '(unsigned-byte 8) :initial-element 0))
        (entries (make-array (* +gpt-entries+ +gpt-entry-bytes+) :element-type '(unsigned-byte 8)
                                                                 :initial-element 0)))
    (put-octets mbr 446 #(#x00 #x00 #x02 #x00 #xEE #xFF #xFF #xFF))
    (put-integer mbr 454 1 4)
    (put-integer mbr 458 (min (1- total) #xFFFFFFFF) 4)
    (put-octets mbr 510 #(#x55 #xAA))
    (sparse-put-octets disk 0 mbr)
    (do ((tail partitions (cdr tail))
         (e 0 (+ e +gpt-entry-bytes+)))
        ((endp tail))
      (destructuring-bind (type guid first last name) (car tail)
        (put-octets entries e (guid-octets type))
        (put-octets entries (+ e 16) (guid-octets guid))
        (put-integer entries (+ e 32) first 8)
        (put-integer entries (+ e 40) last 8)
        (dotimes (i (length name))
          (put-integer entries (+ e 56 (* 2 i)) (char-code (char name i)) 2))))
    (let ((entries-crc (crc32 entries)))
      (sparse-put-octets disk (* 2 +sector-bytes+) entries)
      (sparse-put-octets disk (* (- total 1 +gpt-entry-sectors+) +sector-bytes+) entries)
      (flet ((header (my-lba alternate-lba entries-lba)
               (let ((h (make-array 92 :element-type '(unsigned-byte 8) :initial-element 0)))
                 (put-ascii h 0 "EFI PART")
                 (put-integer h 8 #x00010000 4)
                 (put-integer h 12 92 4)
                 (put-integer h 24 my-lba 8)
                 (put-integer h 32 alternate-lba 8)
                 (put-integer h 40 (+ 2 +gpt-entry-sectors+) 8)
                 (put-integer h 48 (- total 2 +gpt-entry-sectors+) 8)
                 (put-octets h 56 (guid-octets disk-guid))
                 (put-integer h 72 entries-lba 8)
                 (put-integer h 80 +gpt-entries+ 4)
                 (put-integer h 84 +gpt-entry-bytes+ 4)
                 (put-integer h 88 entries-crc 4)
                 (put-integer h 16 (crc32 h) 4)
                 (sparse-put-octets disk (* my-lba +sector-bytes+) h))))
        (header 1 (1- total) 2)
        (header (1- total) 1 (- total 1 +gpt-entry-sectors+))))))

;;; Long names (DATA-DISK.md 6.3): SHORT-NAME?, ALIAS-SHORT-NAME and LFN-ENTRIES are in DISK-IMAGE.LISP.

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
         (root (make-array cluster-bytes :element-type '(unsigned-byte 8) :initial-element 0)))
    (flet ((cluster-offset (c) (+ base (* (+ reserved (* +fat-count+ fat-sectors)) +sector-bytes+)
                                  (* (- c 2) cluster-bytes)))
           (entry (offset name attributes cluster size)
             (put-ascii root offset name)
             (setf (aref root (+ offset +fat-attr-offset+)) attributes)
             (destructuring-bind (year month day hour minute second) *timestamp*
               (dolist (field '(14 22)) (put-integer root (+ offset field) (fat-time hour minute second) 2))
               (dolist (field '(16 18 24)) (put-integer root (+ offset field) (fat-date year month day) 2)))
             (put-integer root (+ offset 20) (ldb (byte 16 16) cluster) 2)
             (put-integer root (+ offset 26) (ldb (byte 16 0) cluster) 2)
             (put-integer root (+ offset 28) size 4)))
      (entry 0 (format nil "~11A" label) #x08 0 0)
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
            (entry offset name11 #x20 (if (plusp count) next 0) (length octets))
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
                              (car tail) 4))))
    ;; boot sector and FSInfo, each with its backup at sector 6 / 7
    (dolist (sector '(0 6))
      (let ((b (make-array +sector-bytes+ :element-type '(unsigned-byte 8) :initial-element 0)))
        (put-octets b 0 #(#xEB #x58 #x90))
        (put-ascii b 3 "MSWIN4.1")
        (put-integer b 11 +sector-bytes+ 2)
        (setf (aref b 13) (getf g :sectors-per-cluster))
        (put-integer b 14 reserved 2)
        (setf (aref b 16) +fat-count+)
        (setf (aref b 21) #xF8)
        (put-integer b 24 63 2)
        (put-integer b 26 255 2)
        (put-integer b 28 (getf g :first-lba) 4)
        (put-integer b 32 (getf g :sectors) 4)
        (put-integer b 36 fat-sectors 4)
        (put-integer b 44 2 4)                          ; root directory cluster
        (put-integer b 48 1 2)                          ; FSInfo sector
        (put-integer b 50 6 2)                          ; backup boot sector
        (setf (aref b 64) #x80 (aref b 66) #x29)
        (put-integer b 67 *data-volume-serial* 4)
        (put-ascii b 71 (format nil "~11A" label))
        (put-ascii b 82 "FAT32   ")
        (put-octets b 90 #(#xFA #xF4 #xEB #xFD))
        (put-octets b 510 #(#x55 #xAA))
        (sparse-put-octets disk (+ base (* sector +sector-bytes+)) b)))
    (let ((used (+ 1 (fold-left (lambda (sum file) (+ sum (ceiling (length (cdr file)) cluster-bytes)))
                                   0 files))))
      (dolist (sector '(1 7))
        (let ((f (make-array +sector-bytes+ :element-type '(unsigned-byte 8) :initial-element 0)))
          (put-integer f 0 #x41615252 4)
          (put-integer f 484 #x61417272 4)
          (put-integer f 488 (- clusters used) 4)
          (put-integer f 492 (+ 2 used) 4)
          (put-integer f 508 #xAA550000 4)
          (sparse-put-octets disk (+ base (* sector +sector-bytes+)) f))))
    (put-gpt disk total
             (list (list *basic-data-type-guid* *data-partition-guid* (getf g :first-lba)
                         (+ (getf g :first-lba) (getf g :sectors) -1) "DJOS-DATA"))
             *data-disk-guid*)
    disk))

(defun write-data-disk (pathname &rest options &key size-mib cluster-bytes label files)
  "Writes MAKE-DATA-DISK as a dynamic VHDX (a .vhdx PATHNAME) or a raw image; returns PATHNAME."
  (declare (ignore size-mib cluster-bytes label files))
  (let ((disk (apply #'make-data-disk options)))
    (if (equalp (pathname-type pathname) "vhdx")
        (write-vhdx pathname disk)
        (write-sparse-raw pathname disk))))
