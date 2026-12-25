;;; -*- mode: lisp; -*-
;;; Partitions and FAT32 (DATA-DISK.md 4, 6; DECISIONS.md D50; M6): GPT (or an MBR, or a whole-disk
;;; volume) over the block devices of block.lisp, and read-write FAT32 volumes mounted into the
;;; pathname name space: a volume mounted at "/djos/" holds the files "/djos/...", which OPEN, LOAD,
;;; COMPILE-FILE, PROBE-FILE, DIRECTORY, DELETE-FILE, RENAME-FILE and ENSURE-DIRECTORIES-EXIST reach
;;; through the mount table of pathnames.lisp.  Files are read and written whole.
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

(define-condition simple-file-error (simple-condition file-error) ()
  (:documentation "A FILE-ERROR with a format control and arguments, as SBCL has."))

;;; ---- octets, CRC-32 and UTF-8 (fields: bytes.lisp)

(defun zero-octets (n)
  "Return a fresh vector of N zero octets."
  (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun utf-8-octets (string)
  "STRING encoded in UTF-8, an octet vector."
  (let ((n 0))
    (map nil (lambda (c)
               (let ((code (char-code c)))
                 (incf n (cond ((< code #x80) 1) ((< code #x800) 2) ((< code #x10000) 3) (t 4)))))
         string)
    (let ((out (zero-octets n)) (i 0))
      (flet ((put (b) (setf (aref out i) b) (incf i)))
        (map nil (lambda (c)
                   (let ((code (char-code c)))
                     (cond ((< code #x80) (put code))
                           ((< code #x800) (put (logior #xC0 (ash code -6))) (put (logior #x80 (logand code #x3F))))
                           ((< code #x10000) (put (logior #xE0 (ash code -12)))
                            (put (logior #x80 (logand (ash code -6) #x3F))) (put (logior #x80 (logand code #x3F))))
                           (t (put (logior #xF0 (ash code -18))) (put (logior #x80 (logand (ash code -12) #x3F)))
                              (put (logior #x80 (logand (ash code -6) #x3F))) (put (logior #x80 (logand code #x3F)))))))
             string))
      out)))

;;; ---- partitions

(defstruct (partition (:conc-name partition/) (:predicate partition?)
                      (:constructor make-partition (device index first sectors name type backup))
                      (:copier nil))
  "A GPT or MBR partition, or a whole disk treated as one. FIRST and SECTORS give its start
and length in 512-byte sectors; BACKUP records recovery from the secondary GPT header."
  (device nil :read-only t) (index nil :read-only t)
  (first nil :read-only t) (sectors nil :read-only t)                         ; in 512-byte sectors of the device
  (name nil :read-only t)                                  ; the GPT partition name, or NIL
  (type nil :read-only t)                                  ; the GPT type GUID as a string, :MBR-FAT32, or :WHOLE-DISK
  (backup nil :read-only t))                               ; true when the GPT was read from its backup header

(defmethod print-object ((p partition) stream)
  "Print the disk name, partition index, inclusive sector range and optional GPT name."
  (print-unreadable-object (p stream :type t)
    (format stream "~A ~D: sectors ~D-~D~@[ ~S~]" (block-device/name (partition/device p)) (partition/index p)
            (partition/first p) (+ (partition/first p) (partition/sectors p) -1) (partition/name p))))

(defun guid-string (v i)
  "Format the 16 bytes at offset I in V as a GUID, decoding GPT's mixed byte order."
  (format nil "~8,'0X-~4,'0X-~4,'0X-~{~2,'0X~}-~{~2,'0X~}" (little-endian-u32 v i) (u16 v (+ i 4)) (u16 v (+ i 6))
          (mapcar (lambda (k) (aref v (+ i k))) '(8 9))
          (mapcar (lambda (k) (aref v (+ i k))) '(10 11 12 13 14 15))))

(defun gpt-header (d lba)
  "The GPT header at LBA of D if its signature and CRC hold, else NIL."
  (let ((h (block-read d lba 1)))
    (when (and (equal (map 'string #'code-char (subseq h 0 8)) "EFI PART")
               (<= 92 (little-endian-u32 h 12) +block-sector-bytes+))
      (let* ((size (little-endian-u32 h 12)) (copy (subseq h 0 size)))
        (put-u32 copy 16 0)
        (and (= (crc32 copy) (little-endian-u32 h 16)) h)))))

(defun gpt-partitions (d header backup)
  "Read the occupied GPT entries on D in table order, tagging each with BACKUP. Return NIL for
invalid entry sizes, an oversized table or a bad array CRC."
  (let* ((entries-lba (u64 header 72)) (count (little-endian-u32 header 80)) (size (little-endian-u32 header 84))
         (bytes (* count size)))
    (when (or (< size 128) (> bytes (* 1024 1024))) (return-from gpt-partitions nil))
    (let ((entries (block-read d entries-lba (ceiling bytes +block-sector-bytes+))))
      (unless (= (crc32 entries 0 bytes) (little-endian-u32 header 88)) (return-from gpt-partitions nil))
      (let ((partitions '()))
        (dotimes (k count (nreverse partitions))
          (let ((o (* k size)))
            (when (find-if #'plusp entries :start o :end (+ o 16))        ; an entry in use
              (push (let ((first (u64 entries (+ o 32))) (last (u64 entries (+ o 40))))
                      (make-partition d k first (+ (- last first) 1)
                                       (let next ((j 56) (units '()))     ; the name, to its first 0
                                         (let ((u (if (< j 128) (u16 entries (+ o j)) 0)))
                                           (if (zerop u)
                                               (map 'string #'code-char (nreverse units))
                                               (next (+ j 2) (cons u units)))))
                                       (guid-string entries o) backup))
                    partitions))))))))

(defun fat32-boot-sector? (sector)
  "Test SECTOR for both the boot signature and the FAT32 type string."
  (and (= (aref sector 510) #x55) (= (aref sector 511) #xAA)
       (equal (map 'string #'code-char (subseq sector 82 90)) "FAT32   ")))

(defun lfs-at? (d first)
  "True if an LFS superblock's magic is in either slot (blocks 0 and 1, sectors FIRST and FIRST + 8)
of device D: a commit may have left the other slot empty or torn (docs/LFS.md 2).  lfs.lisp, a
later module, knows the magic."
  (and (fboundp 'lfs-magic?)
       (<= (+ first 16) (block-device/sectors d))
       (or (funcall 'lfs-magic? (block-read d first 1))
           (funcall 'lfs-magic? (block-read d (+ first 8) 1)))))

(defun looks-like-ntfs? (sector)
  "True if SECTOR is an NTFS boot sector (ntfs.lisp, a later module, reads the volume)."
  (and (= (aref sector 510) #x55) (= (aref sector 511) #xAA)
       (equal (map 'string #'code-char (subseq sector 3 11)) "NTFS    ")))

(defun volume-kind (p)
  "What the partition P holds: :FAT32, :LFS, :NTFS or NIL."
  (let* ((d (partition/device p)) (first (partition/first p)) (boot (block-read d first 1)))
    (cond ((fat32-boot-sector? boot) :fat32)
          ((looks-like-ntfs? boot) :ntfs)
          ((lfs-at? d first) :lfs))))

(defun disk-partitions (device)
  "The partitions of DEVICE (a block device or its index): the GPT's, else the MBR's FAT32 and NTFS
ones, else the whole disk when it holds a FAT32, an NTFS or an LFS volume."
  (let* ((d (resolve-block-device device))
         (primary (gpt-header d 1))
         (backup (and (not primary) (gpt-header d (- (block-device/sectors d) 1)))))
    (or (and primary (gpt-partitions d primary nil))
        (and backup (gpt-partitions d backup t))
        (let ((mbr (block-read d 0 1)))
          (cond ((or (fat32-boot-sector? mbr) (looks-like-ntfs? mbr) (lfs-at? d 0))
                 (list (make-partition d 0 0 (block-device/sectors d) nil :whole-disk nil)))
                ((and (= (aref mbr 510) #x55) (= (aref mbr 511) #xAA))
                 (let ((partitions '()))
                   (dotimes (k 4 (nreverse partitions))
                     (let ((o (+ 446 (* 16 k))))
                       (when (member (aref mbr (+ o 4)) '(#x0B #x0C #x07))
                         (push (make-partition d k (little-endian-u32 mbr (+ o 8)) (little-endian-u32 mbr (+ o 12)) nil
                                                (if (= (aref mbr (+ o 4)) #x07) :mbr-ntfs :mbr-fat32) nil)
                               partitions)))))))))))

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
  "The FAT date and time of now: two values."
  (fat-date-time (or (ignore-errors (get-universal-time)) 3976214400)))

(defun fat-universal-time (date time)
  "Decode the packed FAT DATE and TIME as UTC, treating zero month or day as one and returning zero
on conversion failure."
  (or (ignore-errors
       (encode-universal-time (* 2 (logand time 31)) (logand (ash time -5) 63) (ash time -11)
                              (max 1 (logand date 31)) (max 1 (logand (ash date -5) 15)) (+ 1980 (ash date -9)) 0))
      0))

;;; ---- directories

(defstruct (dirent (:conc-name dirent/) (:predicate dirent?)
                   (:constructor make-dirent (name short attr cluster size date time offset first-offset)))
  "A decoded FAT directory entry with its 8.3 alias and optional long name. FIRST-OFFSET and
OFFSET locate the first and last 32-byte slots of the entry in the directory, in bytes."
  (name nil :read-only t)                                  ; the long name, or the short one with its case bits
  (short nil :read-only t)                                 ; the 11 bytes of the short name, a string
  (attr nil :read-only t) (cluster nil :read-only t) (size nil :read-only t)
  (date nil :read-only t) (time nil :read-only t)
  (offset nil :read-only t)                                ; of the short entry in the directory
  (first-offset nil :read-only t))                         ; of its first long-name entry (or the short entry)

(defun dirent-directory? (e)
  "Test the directory attribute bit in FAT entry E."
  (logtest (dirent/attr e) #x10))

(defun lfn-checksum (bytes o)
  "Compute the VFAT long-name checksum of the eleven short-name bytes at offset O in BYTES."
  (let ((sum 0))
    (dotimes (k #.djos-constants:+fat-name-bytes+ sum)
      (setq sum (logand (+ (ash (logand sum 1) 7) (ash sum -1) (aref bytes (+ o k))) 255)))))

(defparameter *lfn-positions* '(1 3 5 7 9 14 16 18 20 22 24 28 30)
  "Byte offsets of the thirteen UTF-16 code units in a VFAT long-name entry, in name order.")

(defun short-display-name (bytes o)
  "Decode the padded 8.3 entry at offset O in BYTES, restoring an escaped first byte and applying
the base and extension case bits."
  (let* ((raw (map 'string #'code-char (subseq bytes o (+ o #.djos-constants:+fat-name-bytes+))))
         (base (string-right-trim " " (subseq raw 0 8)))
         (ext (string-right-trim " " (subseq raw 8 #.djos-constants:+fat-name-bytes+)))
         (case-bits (aref bytes (+ o 12))))
    (when (and (plusp (length base)) (char= (char base 0) (code-char 5)))
      (setf (char base 0) (code-char #.djos-constants:+fat-deleted+)))
    (when (logtest case-bits 8) (setq base (string-downcase base)))
    (when (logtest case-bits 16) (setq ext (string-downcase ext)))
    (if (plusp (length ext)) (concatenate 'string base "." ext) base)))

(defun parse-directory (bytes)
  "The entries of the directory BYTES (no volume label, . or ..): a list of DIRENT."
  (let ((entries '()) (parts nil) (count 0) (sum 0) (start 0))
    (do ((o 0 (+ o #.djos-constants:+fat-dirent-bytes+))) ((>= o (length bytes)))
      (let ((b0 (aref bytes o)) (attr (aref bytes (+ o #.djos-constants:+fat-attr-offset+))))
        (cond ((zerop b0) (return))
              ((= b0 #.djos-constants:+fat-deleted+) (setq parts nil))
              ((= (logand attr #x3F) #.djos-constants:+lfn-attr+)
               (let ((ordinal (logand b0 #x3F)))
                 (when (logtest b0 #x40)
                   (setq count ordinal parts (make-array (max ordinal 1) :initial-element nil)
                         sum (aref bytes (+ o #.djos-constants:+lfn-checksum-offset+)) start o))
                 (if (and parts (<= 1 ordinal count) (= sum (aref bytes (+ o #.djos-constants:+lfn-checksum-offset+))))
                     (setf (aref parts (- ordinal 1))
                           (mapcar (lambda (p) (u16 bytes (+ o p))) *lfn-positions*))
                     (setq parts nil))))
              ((logtest attr 8) (setq parts nil))            ; the volume label
              (t
               (let* ((short (map 'string #'code-char (subseq bytes o (+ o #.djos-constants:+fat-name-bytes+))))
                      (long (and parts (= sum (lfn-checksum bytes o)) (every #'identity parts)
                                 (let ((name '()))                ; each part's units, to a 0 or #xFFFF
                                   (map nil (lambda (units)
                                              (dolist (u units)
                                                (when (or (= u 0) (= u #xFFFF)) (return))
                                                (push u name)))
                                        parts)
                                   (map 'string #'code-char (nreverse name))))))
                 (unless (or (string= short ".          ") (string= short "..         "))
                   (push (make-dirent (or long (short-display-name bytes o)) short attr
                                       (logior (ash (u16 bytes (+ o 20)) 16) (u16 bytes (+ o 26)))
                                       (little-endian-u32 bytes (+ o 28)) (u16 bytes (+ o 24)) (u16 bytes (+ o 22))
                                       o (if long start o))
                         entries))
                 (setq parts nil))))))
    (nreverse entries)))

(defun read-directory (v cluster)
  "The bytes of the directory at CLUSTER and its chain: two values."
  (let ((chain (fat-cluster-chain v cluster)))
    (values (read-chain v chain (* (length chain) (cluster-bytes v))) chain)))

(defun write-directory-range (v bytes chain start end)
  "Write the sectors of directory BYTES on CHAIN that overlap bytes START through END exclusive."
  (remhash (first chain) (fat-volume/directories v))
  (let ((cb (cluster-bytes v)) (last (floor (- end 1) +block-sector-bytes+)))
    (do ((k (floor start +block-sector-bytes+) (+ k 1))) ((> k last))
      (let ((cluster (nth (floor (* k +block-sector-bytes+) cb) chain)))
        (vwrite v (+ (cluster-sector v cluster) (floor (mod (* k +block-sector-bytes+) cb) +block-sector-bytes+))
                 (subseq bytes (* k +block-sector-bytes+) (* (+ k 1) +block-sector-bytes+)))))))

(defun split-rest (rest)
  "The components of REST (\"a/b/c.txt\"), without empty ones."
  (let ((parts '()))
    (let next ((start 0))
      (let ((slash (position #\/ rest :start start)))
        (let ((part (subseq rest start (or slash (length rest)))))
          (when (plusp (length part)) (push part parts)))
        (if slash (next (+ slash 1)) (nreverse parts))))))

(defun directory-for-lookup (v cluster)
  "Cache directory bytes, chain, a case-insensitive index of both FAT names and entries.
Keep the first entry for each spelling, as a linear scan in disk order would."
  (let* ((cache (fat-volume/directories v))
         (cached (gethash cluster cache)))
    (if cached
        (values-list cached)
        (multiple-value-bind (bytes chain) (read-directory v cluster)
          (let ((index (make-hash-table :test 'equalp)) (entries (parse-directory bytes)))
            (dolist (e entries)
              (let ((name (dirent/name e)) (offset (dirent/offset e)))
                (unless (gethash name index) (setf (gethash name index) e))
                (when (/= offset (dirent/first-offset e))
                  (let ((alias (short-display-name bytes offset)))
                    (unless (gethash alias index) (setf (gethash alias index) e))))))
            (when (>= (hash-table-count cache) 64) (clrhash cache))
            (setf (gethash cluster cache) (list bytes chain index entries))
            (values bytes chain index entries))))))

(defun find-dirent (v cluster name)
  "The entry named NAME (without regard to case) in the directory at CLUSTER, or NIL; then the
directory's bytes and chain."
  (multiple-value-bind (bytes chain index) (directory-for-lookup v cluster)
    (values (gethash name index) bytes chain)))

(defun resolve-directory (v parts)
  "The cluster of the directory named by the components PARTS, or NIL."
  (let ((cluster (fat-volume/root v)))
    (dolist (part parts cluster)
      (let ((e (find-dirent v cluster part)))
        (unless (and e (dirent-directory? e)) (return nil))
        (setq cluster (if (zerop (dirent/cluster e)) (fat-volume/root v) (dirent/cluster e)))))))

(defun resolve-fat-entry (v rest)
  "For the file REST: its directory's cluster (NIL when it does not exist), its name, and its entry
or NIL, the directory's bytes and chain."
  (let* ((parts (split-rest rest))
         (directory (and parts (resolve-directory v (butlast parts))))
         (name (car (last parts))))
    (if directory
        (multiple-value-bind (e bytes chain) (find-dirent v directory name)
          (values directory name e bytes chain))
        (values nil name nil nil nil))))

;;; ---- names written (DATA-DISK.md 6.3)

(defun valid-long-name? (name)
  "Test whether NAME meets the FAT writer's length, character and trailing-dot or space
restrictions and is not a dot entry."
  (and (<= 1 (length name) 255)
       (not (member name '("." "..") :test #'string=))
       (every (lambda (c) (and (>= (char-code c) 32) (< (char-code c) #x10000) (not (find c "\"*/:<>?\\|")))) name)
       (not (find (char name (- (length name) 1)) " ."))))

(defun short-char? (c)
  "Test whether C is accepted in the base or extension of an 8.3 name."
  (or (char<= #\A (char-upcase c) #\Z) (digit-char-p c) (find c "$%'-_@~`!(){}^#&")))

(defun single-case-8.3 (name)
  "For a name that is a valid 8.3 name with each part in one case: its 11-byte short name and its
NTRes case bits; else NIL."
  (let* ((dot (position #\. name))
         (base (subseq name 0 (or dot (length name))))
         (ext (if dot (subseq name (+ dot 1)) "")))
    (flet ((one-case (s) (or (string= s (string-upcase s)) (string= s (string-downcase s))))
           (lower (s) (and (some #'alpha-char-p s) (string= s (string-downcase s)))))
      (when (and (<= 1 (length base) 8) (<= (length ext) 3)
                 (or (null dot) (plusp (length ext)))
                 (every #'short-char? base) (every #'short-char? ext)
                 (one-case base) (one-case ext))
        (values (format nil "~8A~3A" (string-upcase base) (string-upcase ext))
                (logior (if (lower base) 8 0) (if (lower ext) 16 0)))))))

(defun alias-short-name (name taken)
  "The numeric-tail alias BASIS~N of NAME, unique among the short names TAKEN."
  (flet ((clean (s limit)
           (let ((kept (map 'string (lambda (c) (if (short-char? c) (char-upcase c) #\_))
                            (remove-if (lambda (c) (or (char= c #\Space) (char= c #\.))) s))))
             (subseq kept 0 (min limit (length kept))))))
    (let* ((dot (position #\. name :from-end t))
           (basis (clean (subseq name 0 (or dot (length name))) 8))
           (ext (if dot (clean (subseq name (+ dot 1)) 3) "")))
      (when (string= basis "") (setq basis "F"))
      (let next ((n 1))
        (let* ((tail (format nil "~~~D" n))
               (short (format nil "~8A~3A"
                              (concatenate 'string (subseq basis 0 (min (length basis) (- 8 (length tail)))) tail)
                              ext)))
          (if (member short taken :test #'string=) (next (+ n 1)) short))))))

(defun name-entries (name taken attr cluster size)
  "The 32-byte entries for a new entry NAME (LFN entries, then the short entry): a list of octet
vectors."
  (unless (valid-long-name? name) (error 'simple-file-error :pathname name :format-control "~S is not a valid FAT name" :format-arguments (list name)))
  (multiple-value-bind (direct case-bits) (single-case-8.3 name)
    (when (and direct (member direct taken :test #'string=)) (setq direct nil))
    (let* ((short (or direct (alias-short-name name taken)))
           (entry (zero-octets #.djos-constants:+fat-dirent-bytes+)))
      (multiple-value-bind (date time) (fat-now)
        (dotimes (k #.djos-constants:+fat-name-bytes+) (setf (aref entry k) (char-code (char short k))))
        (setf (aref entry #.djos-constants:+fat-attr-offset+) attr (aref entry 12) (if direct case-bits 0))
        (put-u16 entry 14 time) (put-u16 entry 16 date) (put-u16 entry 18 date)
        (put-u16 entry 20 (ash cluster -16)) (put-u16 entry 22 time) (put-u16 entry 24 date)
        (put-u16 entry 26 (logand cluster #xFFFF)) (put-u32 entry 28 size))
      (if direct
          (list entry)
          (let* ((count (ceiling (length name) #.djos-constants:+lfn-units+))
                 (units (append (map 'list #'char-code name)
                                (when (plusp (mod (length name) #.djos-constants:+lfn-units+)) (list 0))
                                (make-list (* #.djos-constants:+lfn-units+ count) :initial-element #xFFFF)))
                 (sum (lfn-checksum entry 0)))
            ;; the LFN entries from the last ordinal down to 1, then the short entry
            (let ((lfns '()))
              (dotimes (k count (append lfns (list entry)))
                (let ((ordinal (+ k 1)) (e (zero-octets #.djos-constants:+fat-dirent-bytes+)))
                  (setf (aref e 0) (if (= ordinal count) (logior ordinal #x40) ordinal)
                        (aref e #.djos-constants:+fat-attr-offset+) #.djos-constants:+lfn-attr+
                        (aref e #.djos-constants:+lfn-checksum-offset+) sum)
                  (mapc (lambda (p u) (put-u16 e p u)) *lfn-positions* (nthcdr (* #.djos-constants:+lfn-units+ (- ordinal 1)) units))
                  (push e lfns)))))))))

(defun insert-entries (v directory entries)
  "Writes ENTRIES (32-byte vectors) into free slots of the directory at DIRECTORY, growing it by a
zeroed cluster when there is no room; the offset of the last one."
  (multiple-value-bind (bytes chain) (read-directory v directory)
    (let* ((k (length entries))
           (slot (let ((run 0))               ; the first K free entries in a row
                   (do ((o 0 (+ o #.djos-constants:+fat-dirent-bytes+))) ((>= o (length bytes)) nil)
                     (if (member (aref bytes o) '(0 #.djos-constants:+fat-deleted+)) (incf run) (setq run 0))
                     (when (= run k) (return (- o (* #.djos-constants:+fat-dirent-bytes+ (- k 1)))))))))
      (unless slot
        ;; one more cluster: zeroed and flushed before the FAT links it
        (remhash directory (fat-volume/directories v))
        (let ((new (first (allocate-fat-clusters v 1))))
          (write-chain v (list new) (zero-octets 0))
          (vflush v)
          (fat-set v new #.djos-constants:+fat32-eoc+)
          (fat-set v (car (last chain)) new)
          (fat-write v)
          (vflush v)
          (return-from insert-entries (insert-entries v directory entries))))
      (let ((o slot)) (dolist (e entries) (replace bytes e :start1 o) (incf o #.djos-constants:+fat-dirent-bytes+)))
      (write-directory-range v bytes chain slot (+ slot (* #.djos-constants:+fat-dirent-bytes+ k)))
      (+ slot (* #.djos-constants:+fat-dirent-bytes+ (- k 1))))))

(defun mark-deleted (v directory e)
  "Marks the entries of E in the directory at DIRECTORY deleted."
  (multiple-value-bind (bytes chain) (read-directory v directory)
    (do ((o (dirent/first-offset e) (+ o #.djos-constants:+fat-dirent-bytes+))) ((> o (dirent/offset e)))
      (setf (aref bytes o) #.djos-constants:+fat-deleted+))
    (write-directory-range v bytes chain (dirent/first-offset e) (+ (dirent/offset e) #.djos-constants:+fat-dirent-bytes+))))

(defun taken-short-names (v directory)
  "List the raw, space-padded short names in DIRECTORY on V for alias collision checks."
  (multiple-value-bind (bytes) (read-directory v directory)
    (let ((names '()))
      (do ((o 0 (+ o #.djos-constants:+fat-dirent-bytes+))) ((or (>= o (length bytes)) (zerop (aref bytes o))) (nreverse names))
        (unless (or (= (aref bytes o) #.djos-constants:+fat-deleted+)
                    (= (logand (aref bytes (+ o #.djos-constants:+fat-attr-offset+)) #x3F) #.djos-constants:+lfn-attr+))
          (push (map 'string #'code-char (subseq bytes o (+ o #.djos-constants:+fat-name-bytes+))) names))))))

;;; ---- the operations of a mounted volume (pathnames.lisp's mount table)

(defun signal-file-error (rest format &rest arguments)
  "Signal a SIMPLE-FILE-ERROR for pathname REST using FORMAT and ARGUMENTS."
  (error 'simple-file-error :pathname rest :format-control format :format-arguments arguments))

(defun vol-entry (v rest)
  "Return (octets . write-date) for file REST on V, or NIL for a directory or missing file."
  (multiple-value-bind (directory name e) (resolve-fat-entry v rest)
    (declare (ignore name))
    (and directory e (not (dirent-directory? e))
         (cons (read-chain v (fat-cluster-chain v (dirent/cluster e)) (dirent/size e))
               (fat-universal-time (dirent/date e) (dirent/time e))))))

(defun vol-date (v rest)
  "Return file REST's universal write time from its directory entry without reading file data, or
NIL if no file matches."
  ;; the write date of the file REST, from its directory entry; NIL if there is no such file
  (multiple-value-bind (directory name e) (resolve-fat-entry v rest)
    (declare (ignore name))
    (and directory e (not (dirent-directory? e))
         (fat-universal-time (dirent/date e) (dirent/time e)))))

(defun contents-octets (contents)
  "Encode strings as UTF-8, reuse octet arrays and copy other vectors, replacing characters with
their codes."
  (cond ((stringp contents) (utf-8-octets contents))
        ((%octet-data contents) contents)     ; bytes already (stored at once, so not copied)
        (t (let ((out (zero-octets (length contents))))
             (dotimes (i (length contents) out)
               (let ((x (aref contents i)))
                 (setf (aref out i) (if (characterp x) (char-code x) x))))))))

(defun write-chain-chunks (v chain size producer)
  "Stream sector-aligned chunks into a fresh chain, splitting only at fragmented runs."
  (let ((clusters (coerce chain 'vector)) (offset 0) (device (fat-volume/device v)))
    (call-with-block-output device producer
      (lambda (buffer count)
        (declare (ignore buffer))
        (unless (and (<= (+ offset count) size)
                     (or (zerop (mod count 512)) (= size (+ offset count))))
          (error "Invalid file chunk"))
        (clusters-span v clusters offset (+ offset (round-up count 512))
          (lambda (sector a b at)
            (declare (ignore at))
            (%block-write-buffer! device (+ (fat-volume/first v) sector) (- a offset) (- b a))))
        (incf offset count)))
    (unless (= offset size) (error "Incomplete file"))
    (let ((end (round-up size (cluster-bytes v))) (start (round-up size 512)))
      (when (< start end)
        (clusters-span v clusters start end
          (lambda (sector a b at)
            (declare (ignore at))
            (vwrite v sector (zero-octets (- b a)))))))))

(defun vol-store (v rest contents &optional producer)
  "Creates or replaces the file REST (DATA-DISK.md 6.5): data, flush; FAT, flush; entry, flush; the
old chain freed, flush."
  (check-writable v)
  (let* ((octets (unless producer (contents-octets contents)))
         (size (if producer contents (length octets))))
    (multiple-value-bind (directory name e bytes chain) (resolve-fat-entry v rest)
      (unless directory (signal-file-error rest "no directory for ~A" rest))
      (when (and e (dirent-directory? e)) (signal-file-error rest "~A is a directory" rest))
      (let* ((n (ceiling size (cluster-bytes v)))
             (new (allocate-fat-clusters v n))
             (old (and e (fat-cluster-chain v (dirent/cluster e))))
             (cluster (if new (first new) 0)))
        (if producer (write-chain-chunks v new size producer) (write-chain v new octets))
        (vflush v)
        (link-chain v new)
        (fat-write v)
        (vflush v)
        (if e
            (multiple-value-bind (date time) (fat-now)
              (let ((o (dirent/offset e)))
                (put-u16 bytes (+ o 20) (ash cluster -16)) (put-u16 bytes (+ o 26) (logand cluster #xFFFF))
                (put-u32 bytes (+ o 28) size)
                (put-u16 bytes (+ o 22) time) (put-u16 bytes (+ o 24) date)
                (write-directory-range v bytes chain o (+ o #.djos-constants:+fat-dirent-bytes+))))
            (insert-entries v directory (name-entries name (taken-short-names v directory) #x20 cluster size)))
        (vflush v)
        (when old
          (free-chain v old)
          (fat-write v)
          (vflush v))
        t))))

(defun vol-delete (v rest &optional directory-wanted)
  "Delete file REST or, with DIRECTORY-WANTED, an empty directory. Flush the deletion before
freeing its chain; return NIL if the entry is missing or of the wrong kind."
  (check-writable v)
  (multiple-value-bind (directory name e) (resolve-fat-entry v (string-right-trim "/" rest))
    (declare (ignore name))
    (when (and directory e (eq (and (dirent-directory? e) t) (and directory-wanted t)))
      (when (and directory-wanted (parse-directory (read-directory v (dirent/cluster e))))
        (signal-file-error rest "the directory ~A is not empty" rest))
      (let ((chain (fat-cluster-chain v (dirent/cluster e))))
        (when directory-wanted (remhash (dirent/cluster e) (fat-volume/directories v)))
        (mark-deleted v directory e)
        (vflush v)
        (free-chain v chain)
        (fat-write v)
        (vflush v)
        t))))

(defun vol-directory? (v rest)
  "Return true if REST resolves to a directory on V."
  (let ((parts (split-rest rest)))
    (and (resolve-directory v parts) t)))

(defun vol-make-directory (v rest)
  "Makes the directory REST (\"a/b/\") in its existing parent: its cluster with . and .., flush;
FAT, flush; the entry, flush."
  (check-writable v)
  (let* ((parts (split-rest rest))
         (parent (resolve-directory v (butlast parts)))
         (name (car (last parts))))
    (unless (and parent name) (signal-file-error rest "no directory for ~A" rest))
    (unless (find-dirent v parent name)
      (let* ((cluster (first (allocate-fat-clusters v 1)))
             (dots (zero-octets 64)))
        (multiple-value-bind (date time) (fat-now)
          (mapc (lambda (o c dot)
                  (dotimes (k #.djos-constants:+fat-name-bytes+) (setf (aref dots (+ o k)) (char-code (char dot k))))
                  (setf (aref dots (+ o #.djos-constants:+fat-attr-offset+)) #x10)
                  (put-u16 dots (+ o 14) time) (put-u16 dots (+ o 16) date)
                  (put-u16 dots (+ o 22) time) (put-u16 dots (+ o 24) date)
                  (put-u16 dots (+ o 20) (ash c -16)) (put-u16 dots (+ o 26) (logand c #xFFFF)))
                '(0 #.djos-constants:+fat-dirent-bytes+) (list cluster (if (= parent (fat-volume/root v)) 0 parent))
                '(".          " "..         ")))
        (write-chain v (list cluster) dots)
        (vflush v)
        (fat-set v cluster #.djos-constants:+fat32-eoc+)
        (fat-write v)
        (vflush v)
        (insert-entries v parent (name-entries name (taken-short-names v parent) #x10 cluster 0))
        (vflush v)))
    t))

(defun vol-rename (v rest new-rest)
  "Moves the file or directory REST to NEW-REST (replacing a file there): the new entry, flush; the
old one deleted, flush."
  (check-writable v)
  (multiple-value-bind (directory name e) (resolve-fat-entry v (string-right-trim "/" rest))
    (declare (ignore name))
    (unless (and directory e) (signal-file-error rest "no file ~A" rest))
    (multiple-value-bind (to new-name target) (resolve-fat-entry v (string-right-trim "/" new-rest))
      (unless to (signal-file-error new-rest "no directory for ~A" new-rest))
      (when (and target (not (eq (dirent/offset target) (dirent/offset e))))
        (if (dirent-directory? target)
            (signal-file-error new-rest "~A is a directory" new-rest)
            (vol-delete v (string-right-trim "/" new-rest))))
      (multiple-value-bind (bytes) (read-directory v directory)
        (let* ((o (dirent/offset e))
               (entries (name-entries new-name (taken-short-names v to) (dirent/attr e)
                                       (dirent/cluster e) (dirent/size e)))
               (short (car (last entries))))
          ;; the new short entry keeps the old one's attributes, times and first cluster
          (replace short bytes :start1 13 :start2 (+ o 13) :end2 (+ o #.djos-constants:+fat-dirent-bytes+))
          ;; E's offsets stay valid: insertions only take free slots or grow the directory
          (insert-entries v to entries)
          (vflush v)
          (mark-deleted v directory e)
          (vflush v)
          ;; a directory moved elsewhere: its .. names the new parent
          (when (and (dirent-directory? e) (/= to directory))
            (remhash (dirent/cluster e) (fat-volume/directories v))
            (let ((dots (read-chain v (list (dirent/cluster e)) (cluster-bytes v)))
                  (c (if (= to (fat-volume/root v)) 0 to)))
              (put-u16 dots (+ #.djos-constants:+fat-dirent-bytes+ 20) (ash c -16))
              (put-u16 dots (+ #.djos-constants:+fat-dirent-bytes+ 26) (logand c #xFFFF))
              (write-chain v (list (dirent/cluster e)) dots)
              (vflush v)))
          t)))))

(defun vol-files (v rest recursive &optional include-directories)
  "List mount-relative files below REST. Optionally include directory names ending in slash."
  (let ((cluster (resolve-directory v (split-rest rest)))
        (prefix (if (or (string= rest "") (char= (char rest (- (length rest) 1)) #\/)) rest (concatenate 'string rest "/"))))
    (when cluster
      ;; every list spliced is fresh: VOL-FILES's result, or a LIST
      (mapcan (lambda (e)
                (if (dirent-directory? e)
                    (let ((child (concatenate 'string prefix (dirent/name e) "/")))
                      (cond (recursive (vol-files v child t))
                            (include-directories (list child))))
                    (list (concatenate 'string prefix (dirent/name e)))))
              (nth-value 3 (directory-for-lookup v cluster))))))

;;; Files by range (D90): reads of the clusters that hold the range, writes in place, new clusters
;;; linked to the tail, then the directory entry

(defun file-clusters (v first)
  "The chain from cluster FIRST as a vector with a fill pointer (empty for 0), cached until the FAT
changes; a write that makes the file longer pushes its new clusters onto it."
  (or (and (plusp first) (gethash first (fat-volume/chains v)))
      (let* ((chain (fat-cluster-chain v first))
             (clusters (make-array (length chain) :adjustable t :fill-pointer (length chain))))
        ;; by index: :INITIAL-CONTENTS copies a long list through more memory than the heap has
        (do ((k 0 (+ k 1)) (c chain (cdr c))) ((null c)) (setf (aref clusters k) (car c)))
        (when (plusp first) (setf (gethash first (fat-volume/chains v)) clusters))
        clusters)))

(defun vol-file (v rest)
  "The directory entry of the file REST, or NIL; then its directory's bytes and chain."
  (multiple-value-bind (directory name e bytes chain) (resolve-fat-entry v rest)
    (declare (ignore name))
    (if (and directory e (not (dirent-directory? e)))
        (values e bytes chain)
        nil)))

(defun vol-size (v rest)
  "Return the byte size of file REST on V, or NIL when no file matches."
  (let ((e (vol-file v rest))) (and e (dirent/size e))))

(defun clusters-span (v clusters start end function)
  "Calls FUNCTION for each run of consecutive clusters of CLUSTERS that holds bytes of [START, END)
of the file: with the run's first sector, the run's part of the range, as a first and an end byte
of the file, and the file byte at that first sector."
  (let* ((cb (cluster-bytes v)) (last (floor (- end 1) cb)) (k (floor start cb)))
    (when (>= last (length clusters))
      (setf (fat-volume/read-only v) t)
      (volume-error v "a cluster chain from ~D is shorter than its file"
                     (if (plusp (length clusters)) (aref clusters 0) 0)))
    (do () ((> k last))
      (let ((n 1))
        (do () ((not (and (<= (+ k n) last) (= (aref clusters (+ k n)) (+ (aref clusters k) n)))))
          (incf n))
        (let* ((run-start (* k cb))
               (a (max start run-start)) (b (min end (* (+ k n) cb)))
               (s0 (floor (- a run-start) +block-sector-bytes+)))
          (funcall function (+ (cluster-sector v (aref clusters k)) s0) a b (+ run-start (* +block-sector-bytes+ s0))))
        (incf k n)))))

(defun vol-read-range (v rest offset count)
  "The COUNT bytes of the file REST from OFFSET (fewer at its end), read from the clusters that hold
them; NIL when there is no such file."
  (let ((e (vol-file v rest)))
    (when e
      (let* ((size (dirent/size e))
             (start (min offset size)) (end (min size (+ offset (max count 0))))
             (out (zero-octets (max 0 (- end start)))))
        (when (< start end)
          (clusters-span v (file-clusters v (dirent/cluster e)) start end
                          (lambda (sector a b at)
                            (let ((bytes (vread v sector (ceiling (- b at) +block-sector-bytes+))))
                              (replace out bytes :start1 (- a start) :start2 (- a at) :end2 (- b at))))))
        out))))

(defun vol-patch-dirent (v bytes chain e cluster size)
  "Writes E's first CLUSTER, SIZE and the time now into its directory (BYTES on CHAIN), then flushes."
  (multiple-value-bind (date time) (fat-now)
    (let ((o (dirent/offset e)))
      (put-u16 bytes (+ o 20) (ash cluster -16)) (put-u16 bytes (+ o 26) (logand cluster #xFFFF))
      (put-u32 bytes (+ o 28) size)
      (put-u16 bytes (+ o 22) time) (put-u16 bytes (+ o 24) date)
      (write-directory-range v bytes chain o (+ o #.djos-constants:+fat-dirent-bytes+))))
  (vflush v))

(defun vol-set-date (v rest date)
  "Give the file REST the write date DATE (a universal time) in its directory entry, then flush: T, or NIL when
there is no such file."
  (check-writable v)
  (multiple-value-bind (directory name e bytes chain) (resolve-fat-entry v rest)
    (declare (ignore name))
    (when (and directory e (not (dirent-directory? e)))
      (multiple-value-bind (fat-date fat-time) (fat-date-time date)
        (let ((o (dirent/offset e)))
          (put-u16 bytes (+ o 22) fat-time) (put-u16 bytes (+ o 24) fat-date)
          (write-directory-range v bytes chain o (+ o #.djos-constants:+fat-dirent-bytes+))))
      (vflush v)
      t)))

(defun vol-write-range (v rest offset octets)
  "Writes OCTETS into the file REST at OFFSET (D90), creating it when there is none: the bytes in
place, and in new clusters (zeros in a gap), flush; the new clusters linked to the tail, flush; the
directory entry's size, flush."
  (check-writable v)
  (unless (vol-file v rest)
    (multiple-value-bind (directory name e) (resolve-fat-entry v rest)
      (declare (ignore name))
      (unless directory (signal-file-error rest "no directory for ~A" rest))
      (when e (signal-file-error rest "~A is a directory" rest)))
    (vol-store v rest (zero-octets 0)))
  (multiple-value-bind (e bytes chain) (vol-file v rest)
    (let* ((size (dirent/size e))
           (end (+ offset (length octets))) (new-size (max size end))
           (from (min offset size))
           (clusters (file-clusters v (dirent/cluster e)))
           (old-count (length clusters))
           (needed (ceiling new-size (cluster-bytes v)))
           (new '())
           (linked nil))
      (when (> new-size #xFFFFFFFF) (signal-file-error rest "~A: a FAT32 file holds less than 4 GiB" rest))
      (when (> needed old-count) (setq new (allocate-fat-clusters v (- needed old-count))))
      ;; the new clusters on the cached chain, taken off again unless they are linked
      (dolist (c new) (vector-push-extend c clusters))
      (unwind-protect
           (progn
             (when (< from end)
               (clusters-span v clusters from end
                               (lambda (sector a b at)
                                 ;; whole sectors; a partial first or last one with old bytes is read first
                                 (let* ((count (ceiling (- b at) +block-sector-bytes+)) (buffer (zero-octets (* +block-sector-bytes+ count))))
                                   (when (and (/= a at) (< at size))
                                     (replace buffer (vread v sector 1)))
                                   (when (and (/= 0 (mod (- b at) +block-sector-bytes+)) (< b size) (or (> count 1) (= a at)))
                                     (replace buffer (vread v (+ sector count -1) 1) :start1 (* +block-sector-bytes+ (- count 1))))
                                   ;; zeros from the old end to OFFSET, then the octets
                                   (when (< (max a size) (min b offset))
                                     (fill buffer 0 :start (- (max a size) at) :end (- (min b offset) at)))
                                   (when (< (max a offset) b)
                                     (replace buffer octets :start1 (- (max a offset) at)
                                                            :start2 (- (max a offset) offset) :end2 (- b offset)))
                                   (vwrite v sector buffer)))))
             (vflush v)
             (when new
               (link-chain v new)
               (when (plusp old-count) (fat-set v (aref clusters (- old-count 1)) (first new)))
               (fat-write v)
               (vflush v)
               (setf (gethash (aref clusters 0) (fat-volume/chains v)) clusters))
             (setq linked t))
        (unless linked (setf (fill-pointer clusters) old-count)))
      (vol-patch-dirent v bytes chain e (if (plusp (length clusters)) (aref clusters 0) 0) new-size)
      t)))

(defun vol-truncate (v rest size)
  "Makes the file REST SIZE bytes long (D90): zeros written past its end, or the directory entry's
size, flush, then the clusters past SIZE freed, flush.  NIL when there is no such file."
  (check-writable v)
  (multiple-value-bind (e bytes chain) (vol-file v rest)
    (cond ((null e) nil)
          ((> size (dirent/size e))
           (do ((at (dirent/size e) (+ at 1048576))) ((>= at size) t)
             (vol-write-range v rest at (zero-octets (min 1048576 (- size at))))))
          (t (let* ((clusters (file-clusters v (dirent/cluster e)))
                    (keep (ceiling size (cluster-bytes v))))
               (vol-patch-dirent v bytes chain e (if (plusp keep) (aref clusters 0) 0) size)
               (when (< keep (length clusters))
                 (when (plusp keep) (fat-set v (aref clusters (- keep 1)) #.djos-constants:+fat32-eoc+))
                 (do ((k keep (+ k 1))) ((>= k (length clusters))) (fat-set v (aref clusters k) 0))
                 (fat-write v)
                 (vflush v))
               t)))))

(defun volume-handler (v)
  "Return a mount handler that serializes pathname operations, including range I/O, under V's
mutex."
  (lambda (operation rest &rest arguments)
    (call-with-io-mutex (fat-volume/mutex v)
      (lambda ()
        (ecase operation
          (:entry (vol-entry v rest))
          (:date (vol-date v rest))
          (:store (vol-store v rest (first arguments)))
          (:store-chunks (vol-store v rest (first arguments) (second arguments)))
          (:delete (vol-delete v rest))
          (:delete-directory (vol-delete v rest t))
          (:rename (vol-rename v rest (first arguments)))
          (:directory-p (vol-directory? v rest))
          (:make-directory (vol-make-directory v rest))
          (:files (vol-files v rest (first arguments)))
          (:directory-entries (vol-files v rest nil t))
          (:operations '(:size :read-range :write-range :truncate :flush :store-chunks :directory-entries :set-date))
          (:set-date (vol-set-date v rest (first arguments)))
          (:flush (vflush v))
          (:size (vol-size v rest))
          (:read-range (vol-read-range v rest (first arguments) (second arguments)))
          (:write-range (vol-write-range v rest (first arguments) (second arguments)))
          (:truncate (vol-truncate v rest (first arguments))))))))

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
              (fat-volume/mount-point v) (if at
                                          (let ((s (namestring (pathname at))))
                                            (if (char= (char s (- (length s) 1)) #\/) s (concatenate 'string s "/")))
                                          (mount-point-for (fat-volume/label v))))
        (unless (fat-volume/read-only v) (set-dirty v t))
        (push v *volumes*)
        (setq *mounts* (sort (cons (cons (fat-volume/mount-point v) (volume-handler v)) *mounts*) #'>
                              :key (lambda (m) (length (car m)))))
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

(defun mount-disks ()
  "Mounts the first FAT32, LFS or NTFS volume of each block device that has one, the data volume (the
partition named DJOS-DATA, DATA-DISK.md 2.3) at /data/; the mount points."
  (let ((points '()))
    (dolist (d (block-devices) (nreverse points))
      (let ((p (find-if #'discover-volume-kind (discover-partitions d))))
        (when (and p (not (fat-mounted? d (partition/first p)))
                   (not (and (fboundp 'lfs-mounted?) (funcall 'lfs-mounted? d (partition/first p))))
                   (not (and (fboundp 'ntfs-mounted?) (funcall 'ntfs-mounted? d (partition/first p)))))
          (push (mount d :partition p
                         :at (and (equal (partition/name p) "DJOS-DATA")
                                  (not (find "/data/" *volumes* :key #'fat-volume/mount-point :test #'string-equal))
                                  "/data/"))
                points))))))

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
        (let ((v (fat-mounted? d (partition/first p))))
          (format t "~&  ~D: sectors ~D-~D~@[ ~S~]~@[, mounted at ~A~]~:[~;, read-only~]~%" (partition/index p)
                  (partition/first p) (+ (partition/first p) (partition/sectors p) -1) (partition/name p)
                  (and v (fat-volume/mount-point v)) (and v (fat-volume/read-only v))))))))

;;; ---- the runtime's later modules from the boot volume (D98)

(defun boot-volume-matches? (point file)
  "True when the volume mounted at POINT holds FILE, (name length crc), as the initrd expects it."
  (destructuring-bind (name length crc) file
    (let ((key (concatenate 'string (string-right-trim "/" point) name)))
      (and (eql (ignore-errors (file-size key)) length)
           (let ((bytes (file-read-range key 0 length)))
             (and bytes (= (length bytes) length) (= (crc32 bytes) crc)))))))

(defun boot-volume-find (file)
  "Mounts, read-only at /boot-volume/, the FAT32 volume that holds FILE as the initrd expects it (the
boot volume); its mount point, or NIL.  Volumes that do not hold it are unmounted again."
  (dolist (d (block-devices) nil)
    (dolist (p (discover-partitions d))
      (when (eq (discover-volume-kind p) :fat32)
        (let ((point (handler-case (mount d :partition p :read-only t :at "/boot-volume/")
                       (error (e) (format t "~&DJOS: boot volume: ~A: ~A~%" (block-device/name d) e) nil))))
          (when point
            (if (boot-volume-matches? point file)
                (return-from boot-volume-find point)
                (unmount point))))))))

(defun boot-volume-load (files)
  "Loads the runtime's later modules from the boot volume (D98): FILES are the native FASLs that a
listener disk keeps beside its initrd, ((name length crc) ...) in load order, NAME as the initrd
would name it (/boot/lfs.fasl).  Finds the volume holding the first one (BOOT-VOLUME-FIND), then
reads each, checks it and links and runs it as genesis does an initrd module (its code and object in
the DMA pool, recorded in the unit table).  Returns the number of modules loaded; when the volume or
a file is missing or damaged it says so and loads no more."
  (%mem-set64 #.(djos-constants:boot-stamp-address :initrd-modules) (read-tsc))
  (let* ((point (and files (boot-volume-find (first files))))
         (loaded 0))
    (%mem-set64 #.(djos-constants:boot-stamp-address :find-boot-volume) (read-tsc))
    (cond ((null files) 0)
          ((null point)
           (format t "~&DJOS: boot volume: not found (no FAT32 volume holds ~A); ~D modules not loaded~%"
                   (first (first files)) (length files))
           0)
          (t (format t "~&DJOS: boot volume at ~A~%" point)
             (dolist (file files)
               (destructuring-bind (name length crc) file
                 (let* ((key (concatenate 'string (string-right-trim "/" point) name))
                        (bytes (ignore-errors (file-read-range key 0 length))))
                   (unless (and bytes (= (length bytes) length) (= (crc32 bytes) crc))
                     (format t "~&DJOS: boot volume: ~A is missing or damaged; ~D modules not loaded~%"
                             key (- (length files) loaded))
                     (return loaded))
                   (let* ((words (ceiling length 4))
                          (data (%dma-allocate (* 4 words)))
                          (scratch (%dma-allocate 16)))
                     (when (or (zerop data) (zerop scratch)) (error "The DMA pool is exhausted."))
                     (%octets-to-memory (or (%octet-data bytes) bytes) 0 data words)
                     (setq bytes nil)
                     (genesis-load-module data length scratch))
                   (format t "~&DJOS: fasloaded ~A, ~D bytes~%" key length)
                   (setq loaded (+ loaded 1)))))
             (%mem-set64 #.(djos-constants:boot-stamp-address :volume-modules) (read-tsc))
             loaded))))

;;; ---- the console's font from the boot volume (D188)

(defun console-font-octets (bytes)
  "The octet vector of BYTES, a console.font file, after checking its magic, length and CRC-32."
  (let ((data (or (%octet-data bytes) bytes)))
    (unless (and (> (length bytes) 528)
                 (every (lambda (c i) (= (char-code c) (aref bytes i))) "DJOSFNT1" '(0 1 2 3 4 5 6 7))
                 (= (little-endian-u32 bytes 8) (length bytes))
                 (= (little-endian-u32 bytes 12) (crc32 bytes 16)))
      (error "it is damaged or not a font"))
    data))

(defun console-font-load (&optional (key "/boot-volume/boot/console.font"))
  "Give the console the glyphs of the font file KEY, unless it has some already or there is no such file.
True if it has them.  A font that cannot be used is reported, and the console keeps the kernel's."
  (unless *console-font*
    (handler-case
        (let ((size (file-size key)))
          (when size (setq *console-font* (console-font-octets (file-read-range key 0 size)))))
      (error (e) (format t "~&DJOS: console font ~A: ~A~%" key e))))
  (and *console-font* t))

;;; ---- boot disks (D99): a GPT with one EFI System Partition holding an empty FAT32 volume, and
;;; the image-only disk written on it

(defparameter *esp-type-guid* "C12A7328-F81F-11D2-BA4B-00A0C93EC93B"
  "GPT partition type GUID used to identify an EFI System Partition.")

(defun guid-octets (string)
  "The 16 octets of the GUID STRING as GPT stores it (its first three fields little-endian)."
  (let ((hex (remove #\- string)) (out (zero-octets 16)))
    (dotimes (i 16) (setf (aref out i) (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))
    (rotatef (aref out 0) (aref out 3))
    (rotatef (aref out 1) (aref out 2))
    (rotatef (aref out 4) (aref out 5))
    (rotatef (aref out 6) (aref out 7))
    out))

(defun random-guid-octets (state)
  "A random (version 4) GUID's 16 octets as GPT stores it."
  (let ((out (zero-octets 16)))
    (dotimes (i 16) (setf (aref out i) (random 256 state)))
    (setf (aref out 7) (logior #x40 (logand (aref out 7) #x0F))
          (aref out 8) (logior #x80 (logand (aref out 8) #x3F)))
    out))

(defun gpt-header-octets (my alternate first-usable last-usable disk-guid entries-lba entries-crc)
  "Build a GPT header sector at logical address MY for 128 entries of 128 bytes, including the
supplied array CRC and a fresh header CRC."
  (let ((h (zero-octets +block-sector-bytes+)))
    (dotimes (i 8) (setf (aref h i) (char-code (char "EFI PART" i))))
    (put-u32 h 8 #x00010000)
    (put-u32 h 12 92)
    (put-u64 h 24 my)
    (put-u64 h 32 alternate)
    (put-u64 h 40 first-usable)
    (put-u64 h 48 last-usable)
    (replace h disk-guid :start1 56)
    (put-u64 h 72 entries-lba)
    (put-u32 h 80 128)
    (put-u32 h 84 128)
    (put-u32 h 88 entries-crc)
    (put-u32 h 16 (crc32 h 0 92))
    h))

(defun fat32-geometry (sectors)
  "Sectors per cluster, sectors per FAT and the cluster count of a FAT32 volume of SECTORS with 32
reserved sectors and two FATs: the largest clusters Microsoft's table allows (4 KiB up to 8 GiB) that
still leave the volume FAT32 (65525 clusters, with a margin), and FATSz by its formula."
  (let next ((spc (cond ((<= sectors (* 8 1024 1024 2)) 8)
                        ((<= sectors (* 16 1024 1024 2)) 16)
                        ((<= sectors (* 32 1024 1024 2)) 32)
                        (t 64))))
    (let* ((fat-sectors (ceiling (- sectors #.djos-constants:+fat-reserved-sectors+) (+ (* 128 spc) 1)))
           (clusters (floor (- sectors #.djos-constants:+fat-reserved-sectors+ (* #.djos-constants:+fat-count+ fat-sectors)) spc)))
      (cond ((>= clusters 65600) (values spc fat-sectors clusters))
            ((> spc 1) (next (floor spc 2)))
            (t (error "~D sectors are too few for a FAT32 volume (about 34 MiB at least)" sectors))))))

(defun write-zeros (d first count)
  "Zero COUNT sectors of D starting at FIRST in writes of at most 128 sectors."
  (let ((chunk (zero-octets (* +block-sector-bytes+ 128))))
    (do ((done 0 (+ done 128))) ((>= done count))
      (block-write d (+ first done) (if (<= (- count done) 128) (subseq chunk 0 (* +block-sector-bytes+ (- count done))) chunk)))))

(defun format-fat32 (d first sectors label serial)
  "Writes an empty FAT32 volume of SECTORS on device D from sector FIRST, labelled LABEL."
  (multiple-value-bind (spc fat-sectors clusters) (fat32-geometry sectors)
    (let ((boot (zero-octets +block-sector-bytes+)) (fsinfo (zero-octets +block-sector-bytes+))
          (fat (zero-octets +block-sector-bytes+)) (root (zero-octets (* +block-sector-bytes+ spc)))
          (label11 (let ((s (make-string #.djos-constants:+fat-name-bytes+ :initial-element #\Space)) (name (string-upcase label)))
                     (replace s name :end2 (min #.djos-constants:+fat-name-bytes+ (length name)))))
          (data (+ #.djos-constants:+fat-reserved-sectors+ (* #.djos-constants:+fat-count+ fat-sectors))))
      ;; the boot sector (DATA-DISK.md 6.1; the fields MOUNT checks)
      (replace boot '(#xEB #x58 #x90))
      (dotimes (i 8) (setf (aref boot (+ 3 i)) (char-code (char "DJOS    " i))))
      (put-u16 boot 11 +block-sector-bytes+)
      (setf (aref boot 13) spc)
      (put-u16 boot 14 #.djos-constants:+fat-reserved-sectors+)
      (setf (aref boot 16) #.djos-constants:+fat-count+ (aref boot 21) #xF8)
      (put-u16 boot 24 63)
      (put-u16 boot 26 255)
      (put-u32 boot 28 first)
      (put-u32 boot 32 sectors)
      (put-u32 boot 36 fat-sectors)
      (put-u32 boot 44 2)                ; the root directory's cluster
      (put-u16 boot 48 1)                ; FSInfo
      (put-u16 boot 50 6)                ; the backup boot sector
      (setf (aref boot 64) #x80 (aref boot 66) #x29)
      (put-u32 boot 67 serial)
      (dotimes (i #.djos-constants:+fat-name-bytes+) (setf (aref boot (+ 71 i)) (char-code (char label11 i))))
      (dotimes (i 8) (setf (aref boot (+ 82 i)) (char-code (char "FAT32   " i))))
      (setf (aref boot 510) #x55 (aref boot 511) #xAA)
      (put-u32 fsinfo 0 #x41615252)
      (put-u32 fsinfo 484 #x61417272)
      (put-u32 fsinfo 488 (- clusters 1))
      (put-u32 fsinfo 492 3)
      (put-u32 fsinfo 508 #xAA550000)
      ;; FAT entries 0 (the media byte), 1 (clean, no error: bits 27 and 26) and 2 (the root, one cluster)
      (put-u32 fat 0 #x0FFFFFF8)
      (put-u32 fat 4 #.djos-constants:+fat32-eoc+)
      (put-u32 fat 8 #.djos-constants:+fat32-eoc+)
      ;; the root directory: the volume label's entry
      (dotimes (i #.djos-constants:+fat-name-bytes+) (setf (aref root i) (char-code (char label11 i))))
      (setf (aref root #.djos-constants:+fat-attr-offset+) #x08)
      ;; zeros over the reserved sectors, the FATs and the root, then their contents
      (write-zeros d first (+ data spc))
      (dotimes (k #.djos-constants:+fat-count+) (block-write d (+ first #.djos-constants:+fat-reserved-sectors+ (* k fat-sectors)) fat))
      (block-write d (+ first data) root)
      (block-write d (+ first 1) fsinfo)
      (block-write d (+ first 7) fsinfo)
      (block-write d (+ first 6) boot)
      (block-flush d)
      (block-write d first boot)
      (block-flush d)
      clusters)))

(defun format-boot-disk (device &key (label "DJOS"))
  "Makes DEVICE (a block device or its index) a boot disk: a GPT (protective MBR, both headers and
entry arrays) with one EFI System Partition from sector 2048 to the end, holding an empty FAT32
volume labelled LABEL, which the firmware can boot from once it has \\EFI\\BOOT\\BOOTX64.EFI.
Whatever the device held is lost.  Returns the partition."
  (let* ((d (resolve-block-device device))
         (total (block-device/sectors d))
         (first 2048)
         (last-usable (- total 34))
         (sectors (+ (- last-usable first) 1))
         (state (make-random-state t))
         (disk-guid (random-guid-octets state))
         (entries (zero-octets (* 128 128)))
         (mbr (zero-octets +block-sector-bytes+)))
    (when (block-device/read-only d) (error "~A is read-only" (block-device/name d)))
    (dolist (p (disk-partitions d))
      (when (or (fat-mounted? d (partition/first p))
                (and (fboundp 'lfs-mounted?) (funcall 'lfs-mounted? d (partition/first p)))
                (and (fboundp 'ntfs-mounted?) (funcall 'ntfs-mounted? d (partition/first p))))
        (error "~A is mounted; unmount it first" p)))
    (fat32-geometry sectors)           ; too small: an error before anything is written
    (format-fat32 d first sectors label (random #x100000000 state))
    ;; the partition entry: the ESP type, a GUID of its own, its sectors, its name
    (replace entries (guid-octets *esp-type-guid*))
    (replace entries (random-guid-octets state) :start1 16)
    (put-u64 entries 32 first)
    (put-u64 entries 40 last-usable)
    (let ((name "EFI system partition"))
      (dotimes (i (length name)) (put-u16 entries (+ 56 (* 2 i)) (char-code (char name i)))))
    (let ((crc (crc32 entries)))
      (block-write d 2 entries)
      (block-write d (- total 33) entries)
      (block-write d (- total 1) (gpt-header-octets (- total 1) 1 34 last-usable disk-guid (- total 33) crc))
      (block-write d 1 (gpt-header-octets 1 (- total 1) 34 last-usable disk-guid 2 crc)))
    ;; the protective MBR: one partition of type EEh over the disk
    (replace mbr '(0 0 2 0 #xEE #xFF #xFF #xFF) :start1 446)
    (put-u32 mbr 454 1)
    (put-u32 mbr 458 (min (- total 1) #xFFFFFFFF))
    (setf (aref mbr 510) #x55 (aref mbr 511) #xAA)
    (block-write d 0 mbr)
    (block-flush d)
    (or (find first (disk-partitions d) :key #'partition/first)
        (error "~A: the GPT just written does not read back" (block-device/name d)))))

(defun save-image-disk (device &key (toplevel #'listener) (label "DJOS"))
  "Makes DEVICE a boot disk of this system and halts (D99, D100): FORMAT-BOOT-DISK, then the
executable image SAVE-LISP-AND-DIE writes (with TOPLEVEL), the kernel's PE file with the image as a
section of its own, as \\EFI\\BOOT\\BOOTX64.EFI, the disk's only file.  Booted, that kernel finds
the image in itself.  Needs a kernel that read its own file at boot (a listener kernel)."
  (let ((info (boot-info-address)))
    (when (or (< (%memory-word (+ info 8)) 3) (zerop (%memory-word (+ info 88))))
      (error "This kernel did not read its own EFI file at boot (a listener kernel does): the disk would have no kernel.")))
  (let* ((p (format-boot-disk device :label label))
         (point (mount (partition/device p) :partition p :at "/image-disk/"))
         (file (concatenate 'string point "EFI/BOOT/BOOTX64.EFI")))
    (ensure-directories-exist file)
    (save-lisp-and-die file :toplevel toplevel :executable t)))

(import '(partition partition? disk-partitions partition/index partition/first partition/sectors partition/name
          mount unmount mount-disks delete-directory disks format-boot-disk save-image-disk)
        "COMMON-LISP-USER")
