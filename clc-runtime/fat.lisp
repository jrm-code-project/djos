;;; -*- mode: lisp; -*-
;;; FAT32 (DATA-DISK.md 6; DECISIONS.md D50; M6): read-write volumes mounted into the
;;; pathname name space: a volume mounted at "/djos/" holds the files "/djos/...", which OPEN, LOAD,
;;; COMPILE-FILE, PROBE-FILE, DIRECTORY, DELETE-FILE, RENAME-FILE and ENSURE-DIRECTORIES-EXIST reach
;;; through the mount table of pathnames.lisp.  This file has the volume, its FAT and cluster chains, and FAT times;
;;; partitions.lisp comes before it, and after it, in this order:
;;;   fat-directories  directories, long and short names
;;;   fat-files        the operations of a mounted volume
;;;   mounts           mounting and unmounting volumes, LFS and NTFS ones too, and DISKS
;;;   boot-volume      the runtime's later modules and the console's font from the boot volume
;;;   boot-disks       writing a boot disk; the last module of a listener disk's initrd (*INITRD-LAST-MODULE*)
;;;
;;; As DATA-DISK.md 6 specifies: long names (LFN entries checked against their short entry's
;;; checksum) and the NTRes case bits when reading; when writing, a single-case 8.3 name gets a short
;;; entry with case bits and any other name LFN entries and a numeric-tail alias; both FATs are
;;; written; the FSInfo free count is set to "unknown" and its next-free hint kept; the volume is
;;; marked dirty while mounted read-write and clean at unmount; and the writes of each operation are
;;; ordered with a device flush between steps (6.5), so a crash leaves at worst lost clusters.  A
;;; dirty volume, one whose GPT was read from its backup, or one with a single active FAT is mounted
;;; read-only, as is a chain error's volume from then on.

(in-package "DJOS-SYSTEM")

;;; ---- volumes

(defstruct (fat-volume (:conc-name fat-volume/) (:predicate fat-volume?) (:constructor make-volume))
  "FAT32 geometry and mount state for one partition. The sector cache tracks pending FAT
writes; a change to the FAT invalidates the cached cluster chains."
  (partition nil :read-only t) (device nil :read-only t) (first nil :read-only t)
  (label nil :read-only t) read-only
  (sectors-per-cluster nil :read-only t) (reserved nil :read-only t) (fats nil :read-only t)
  (fat-sectors nil :read-only t) (root nil :read-only t) (clusters nil :read-only t)
  (data-sector nil :read-only t) (fsinfo nil :read-only t)
  (fat-cache (make-hash-table) :read-only t)         ; FAT sector (from the first FAT) -> its 512 bytes
  (fat-dirty '())                       ; FAT sectors changed and not yet written
  (next-free 2)
  (chains (make-hash-table) :read-only t)            ; first cluster -> its chain, a simple vector (D90); emptied
                                        ; whenever the FAT changes
  (directories (make-hash-table) :read-only t)       ; first cluster -> directory snapshot under the volume mutex
  mount-point
  (mutex (make-mutex :name "volume") :read-only t))

(defmethod print-object ((v fat-volume) stream)
  "Print the FAT32 label and mount point, indicating when the volume is read-only."
  (print-unreadable-object (v stream :type t)
    (format stream "~S at ~A~:[~; read-only~]" (fat-volume/label v) (fat-volume/mount-point v) (fat-volume/read-only v))))

(defun cluster-bytes (v)
  "Return the size in bytes of one cluster on V."
  (* +block-sector-bytes+ (fat-volume/sectors-per-cluster v)))
(defun cluster-sector (v c)
  "Return the volume-relative first sector of data cluster C, numbered from 2."
  (+ (fat-volume/data-sector v) (* (- c 2) (fat-volume/sectors-per-cluster v))))
(defun vread (v sector count)
  "Read COUNT sectors starting at volume-relative SECTOR on V into an octet vector."
  (block-read (fat-volume/device v) (+ (fat-volume/first v) sector) count))
(defun vwrite (v sector octets)
  "Write OCTETS at volume-relative SECTOR on V and return the sector count."
  (block-write (fat-volume/device v) (+ (fat-volume/first v) sector) octets))
(defun vflush (v)
  "Flush pending writes on the block device backing V."
  (block-flush (fat-volume/device v)))

(defun volume-error (v format &rest arguments)
  "Signal a SIMPLE-FILE-ERROR naming V's mount point and formatting the supplied message."
  (error 'simple-file-error :pathname (fat-volume/mount-point v)
                            :format-control "~A: ~?" :format-arguments (list (fat-volume/mount-point v) format arguments)))

(defun check-writable (v)
  "Signal a file error if V is mounted read-only."
  (when (fat-volume/read-only v) (volume-error v "the volume is read-only")))

;;; The FAT, through a cache of its sectors; changes are written to every FAT by FAT-WRITE.

(defun fat-sector (v s)
  "Return sector S of V's first FAT, caching the mutable octets on first read."
  (or (gethash s (fat-volume/fat-cache v))
      (setf (gethash s (fat-volume/fat-cache v)) (vread v (+ (fat-volume/reserved v) s) 1))))

(defun fat-ref (v c)
  "Read the low 28 bits of cluster C's cached FAT entry on V."
  (logand (little-endian-u32 (fat-sector v (floor (* c 4) +block-sector-bytes+)) (mod (* c 4) +block-sector-bytes+)) #.djos-constants:+fat32-mask+))

(defun fat-set (v c value)
  "Set C's cached FAT entry to VALUE, preserving the reserved bits. Invalidate cached chains and
mark the FAT sector for writeback."
  (let* ((s (floor (* c 4) +block-sector-bytes+)) (sector (fat-sector v s)) (o (mod (* c 4) +block-sector-bytes+)))
    (put-u32 sector o (logior (logand (little-endian-u32 sector o) #xF0000000) (logand value #.djos-constants:+fat32-mask+)))
    (when (plusp (hash-table-count (fat-volume/chains v))) (clrhash (fat-volume/chains v)))
    (setf (fat-volume/fat-dirty v) (adjoin s (fat-volume/fat-dirty v)))))

(defun fat-write (v)
  "Writes the changed FAT sectors to every FAT."
  (dolist (s (sort (fat-volume/fat-dirty v) #'<))
    (dotimes (k (fat-volume/fats v))
      (vwrite v (+ (fat-volume/reserved v) (* k (fat-volume/fat-sectors v)) s) (fat-sector v s))))
  (setf (fat-volume/fat-dirty v) '()))

(defun fat-cluster-chain (v first)
  "The clusters of the chain starting at FIRST (NIL for 0); a broken chain makes the volume
read-only and is an error."
  (if (zerop first)
      '()
      (let ((chain '()) (c first) (n 0))
        (do () (nil)
          (when (or (< c 2) (>= c (+ (fat-volume/clusters v) 2)) (> (incf n) (fat-volume/clusters v)))
            (setf (fat-volume/read-only v) t)
            (volume-error v "broken cluster chain from ~D" first))
          (push c chain)
          (let ((next (fat-ref v c)))
            (cond ((>= next #.djos-constants:+fat32-eoc-min+) (return (nreverse chain)))
                  ((or (= next 0) (= next #x0FFFFFF7))
                   (setf (fat-volume/read-only v) t)
                   (volume-error v "broken cluster chain from ~D" first))
                  (t (setq c next))))))))

(defun allocate-fat-clusters (v n)
  "N free clusters, searched from the next-free hint (not yet marked in the FAT)."
  (let ((found '()) (count 0) (total (fat-volume/clusters v)) (c (fat-volume/next-free v)))
    (when (or (< c 2) (>= c (+ total 2))) (setq c 2))
    (dotimes (k total)
      (when (= count n) (return))
      (when (zerop (fat-ref v c)) (push c found) (incf count))
      (setq c (if (>= (+ c 1) (+ total 2)) 2 (+ c 1))))
    (when (< count n) (volume-error v "the volume is full"))
    (setf (fat-volume/next-free v) c)
    (nreverse found)))

(defun link-chain (v chain)
  "Link the clusters in CHAIN in order in V's cached FAT and mark the last as end of chain."
  (do ((cs chain (cdr cs))) ((null cs)) (fat-set v (car cs) (or (cadr cs) #.djos-constants:+fat32-eoc+))))

(defun free-chain (v chain)
  "Mark every cluster of CHAIN free in V's cached FAT."
  (dolist (c chain) (fat-set v c 0)))

(defun runs (chain limit)
  "CHAIN split into runs of consecutive clusters, at most LIMIT long: a list of (first . count)."
  (let ((runs '()))
    (do () ((null chain))
      (let ((first (pop chain)) (n 1))
        (do () ((not (and chain (= (car chain) (+ first n)) (< n limit)))) (pop chain) (incf n))
        (push (cons first n) runs)))
    (nreverse runs)))

(defun read-chain (v chain size)
  "The first SIZE bytes of the clusters of CHAIN."
  (let ((out (zero-octets size)) (position 0) (spc (fat-volume/sectors-per-cluster v)))
    (dolist (run (runs chain (max 1 (floor 4096 spc))) out)
      (when (>= position size) (return out))
      (let* ((bytes (vread v (cluster-sector v (car run)) (* (cdr run) spc)))
             (take (min (length bytes) (- size position))))
        (replace out bytes :start1 position :end2 take)
        (incf position take)))))

(defun write-chain (v chain octets)
  "Writes OCTETS over the clusters of CHAIN, the last one padded with zeros."
  (let ((position 0) (spc (fat-volume/sectors-per-cluster v)) (cb (cluster-bytes v)))
    (dolist (run (runs chain (max 1 (floor 4096 spc))))
      (let ((buffer (zero-octets (* (cdr run) cb))))
        (replace buffer octets :start2 position :end2 (min (length octets) (+ position (length buffer))))
        (vwrite v (cluster-sector v (car run)) buffer)
        (incf position (length buffer))))))

;;; ---- times (FAT dates and times; the RTC, taken as UTC)

(defun fat-date-time (universal)
  "The FAT date and time of the universal time UNIVERSAL (UTC, to the 2 seconds below): two values."
  (multiple-value-bind (second minute hour day month year) (decode-universal-time universal 0)
    (values (logior (ash (max 0 (- year 1980)) 9) (ash month 5) day)
            (logior (ash hour 11) (ash minute 5) (floor second 2)))))

(defun fat-now ()
  "The FAT date and time of now: two values.  A broken clock must not keep a file from being written: it is 2026 then."
  (fat-date-time (or (reporting-errors "reading the clock" (get-universal-time)) 3976214400)))

(defun fat-universal-time (date time)
  "Decode the packed FAT DATE and TIME as UTC, treating zero month or day as one and returning zero
on conversion failure."
  (or (ignore-errors
       (encode-universal-time (* 2 (logand time 31)) (logand (ash time -5) 63) (ash time -11)
                              (max 1 (logand date 31)) (max 1 (logand (ash date -5) 15)) (+ 1980 (ash date -9)) 0))
      0))
