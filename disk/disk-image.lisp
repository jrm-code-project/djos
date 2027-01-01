;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; Bootable disk images (STRATEGY.md 6, "image builder"; BOOT.md 2): a GPT disk whose only partition
;;; is an EFI System Partition formatted FAT32, holding the boot kernel at the removable-media path
;;; \EFI\BOOT\BOOTX64.EFI that UEFI firmware boots without any configuration.  Written with no
;;; external tools, so the image is a pure function of its files: the GUIDs, volume serial number and
;;; timestamps are fixed.  The image can be given to QEMU as a raw drive or written to a USB stick.
;;;
;;; READ-DISK-FILE is the matching reader, used by the tests to check the image independently of the
;;; writer's bookkeeping (it follows the on-disk structures only).

(defpackage "DJOS-DISK-IMAGE"
  (:use "COMMON-LISP")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT")
  (:import-from "DJOS-CONSTANTS"
                "+FAT-RESERVED-SECTORS+" "+FAT-COUNT+"
                "+SECTOR-BYTES+" "+FAT32-MINIMUM-CLUSTERS+" "+FAT32-MASK+" "+FAT32-EOC-MIN+" "+FAT32-EOC+"
                "+FAT-DIRENT-BYTES+" "+FAT-NAME-BYTES+" "+FAT-ATTR-OFFSET+" "+FAT-DELETED+"
                "+LFN-UNITS+" "+LFN-ATTR+" "+LFN-CHECKSUM-OFFSET+")
  (:export "MAKE-DISK-IMAGE" "WRITE-DISK-IMAGE" "READ-DISK-FILE" "GPT-VALID?" "ESP-GEOMETRY"
           "+SECTOR-BYTES+" "+ESP-FIRST-LBA+"
           "MAKE-VHDX" "WRITE-VHDX" "READ-VHDX" "CRC32C" "+VHDX-BLOCK-BYTES+"
           "MAKE-VHDX-FROM-BLOCKS" "MAKE-DATA-DISK" "WRITE-DATA-DISK" "WRITE-MEMORY-DISK" "WRITE-MODEL-DISK" "SPARSE-OCTETS" "WRITE-SPARSE-RAW"
           "DATA-GEOMETRY"))

(in-package "DJOS-DISK-IMAGE")

(defconstant +esp-first-lba+ 2048 "1 MiB-aligned start of the ESP.")
(defconstant +gpt-entries+ 128)
(defconstant +gpt-entry-bytes+ 128)
(defconstant +gpt-entry-sectors+ (/ (* +gpt-entries+ +gpt-entry-bytes+) +sector-bytes+))

(defparameter *esp-type-guid* "C12A7328-F81F-11D2-BA4B-00A0C93EC93B")
(defparameter *disk-guid* "5D4A4F53-0000-4000-8000-444A4F530001")
(defparameter *partition-guid* "5D4A4F53-0000-4000-8000-444A4F530002")
(defparameter *volume-serial* #x444A4F53
  "The FAT32 volume serial number of the images written here: DJOS.")
(defparameter *timestamp* '(2026 1 1 0 0 0)
  "Fixed modification time of every file, so builds are reproducible.")

;;; Octet vectors and their little-endian fields

(defun make-octets (n)
  "A vector of N zero octets."
  (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun put-integer (vector offset value bytes)
  "Write VALUE little-endian in BYTES octets at OFFSET of VECTOR."
  (dotimes (i bytes) (setf (aref vector (+ offset i)) (ldb (byte 8 (* 8 i)) value))))

(defun get-integer (vector offset bytes)
  "The little-endian integer of BYTES octets at OFFSET of VECTOR."
  (let ((sum 0))
    (dotimes (i bytes sum) (incf sum (ash (aref vector (+ offset i)) (* 8 i))))))

(defun put-ascii (vector offset string)
  "Write STRING's character codes at OFFSET of VECTOR."
  (dotimes (i (length string)) (setf (aref vector (+ offset i)) (char-code (char string i)))))

(defun put-utf16 (vector offset string)
  "Write STRING's characters at OFFSET of VECTOR as UTF-16 (below U+10000 only)."
  (dotimes (i (length string)) (put-integer vector (+ offset (* 2 i)) (char-code (char string i)) 2)))

(defun put-octets (vector offset octets)
  "Write OCTETS at OFFSET of VECTOR."
  (replace vector octets :start1 offset))

(defun split-path (path)
  "The components of PATH, separated by slashes (portable: the target builds disks too, D48)."
  (do ((start 0 (1+ slash))
       (slash (position #\/ path) (position #\/ path :start (1+ slash)))
       (parts '() (cons (subseq path start slash) parts)))
      ((null slash) (nreverse (cons (subseq path start) parts)))))

(defun guid-octets (string)
  "The 16-byte mixed-endian encoding of a GUID written as 8-4-4-4-12 hex digits."
  (let* ((hex (remove #\- string))
         (field (lambda (start end) (parse-integer hex :start start :end end :radix 16)))
         (octets (make-array 16 :element-type '(unsigned-byte 8))))
    (put-integer octets 0 (funcall field 0 8) 4)
    (put-integer octets 4 (funcall field 8 12) 2)
    (put-integer octets 6 (funcall field 12 16) 2)
    (dotimes (i 8)
      (setf (aref octets (+ 8 i)) (funcall field (+ 16 (* 2 i)) (+ 18 (* 2 i)))))
    octets))

(defun crc-table (polynomial)
  "The remainders of the 256 octets for the reflected CRC-32 POLYNOMIAL."
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (n 256 table)
      (let ((c n))
        (dotimes (k 8) (setf c (if (logtest c 1) (logxor (ash c -1) polynomial) (ash c -1))))
        (setf (aref table n) c)))))

(defun table-crc (table vector start end)
  "The CRC-32 of VECTOR from START to END, with the CRC-TABLE of its polynomial."
  (let ((crc #xFFFFFFFF))
    (do ((i start (1+ i))) ((>= i end) (logxor crc #xFFFFFFFF))
      (setf crc (logxor (aref table (logand (logxor crc (aref vector i)) #xFF)) (ash crc -8))))))

(defparameter *crc32-table* (crc-table #xEDB88320)
  "The CRC-TABLE of CRC-32.")

(defun crc32 (vector &optional (start 0) (end (length vector)))
  "CRC-32 (reflected, polynomial #xEDB88320), as GPT requires."
  (table-crc *crc32-table* vector start end))

;;; FAT names, dates and the file tree

(defun short-name (name)
  "The 11-byte 8.3 directory name of NAME, which must already be a valid upper-case short name."
  (let* ((dot (position #\. name))
         (base (subseq name 0 (or dot (length name))))
         (extension (if dot (subseq name (1+ dot)) "")))
    (unless (and (<= 1 (length base) 8) (<= (length extension) 3)
                 (every (lambda (c) (or (upper-case-p c) (digit-char-p c) (find c "_-~!#$%&'()@^{}")))
                        (concatenate 'string base extension)))
      (error "~S is not an upper-case 8.3 file name." name))
    (format nil "~8A~3A" base extension)))

;;; Long names (DATA-DISK.md 6.3): a file name that is not an upper-case 8.3 name, such as lib.fasl or
;;; warm.bundle, gets VFAT long-name entries before an 8.3 alias of the form BASE~N.EXT, as Windows
;;; writes them.  The ESP writer and the data disk writer both use them.
(defun short-name? (name)
  "Whether NAME is an upper-case 8.3 name, which needs no long-name entries."
  (handler-case (progn (short-name name) t) (error () nil)))

(defun alias-short-name (name index)
  "The 11-byte 8.3 alias for the long NAME, unique by INDEX among a directory's long names."
  (flet ((clean (s limit)
           (let ((kept (remove-if-not (lambda (c) (or (alphanumericp c) (find c "_-!#$%&'()@^{}")))
                                      (string-upcase s))))
             (subseq kept 0 (min limit (length kept))))))
    (let* ((dot (position #\. name :from-end t))
           (tail (format nil "~~~D" index))
           (base (clean (subseq name 0 (or dot (length name))) (- 8 (length tail))))
           (extension (if dot (clean (subseq name (1+ dot)) 3) "")))
      (short-name (format nil "~A~A~:[~;.~A~]" (if (string= base "") "F" base) tail
                          (plusp (length extension)) extension)))))

(defun lfn-checksum (name11)
  "The checksum of the 11-character short name NAME11 that each of its long-name entries carries."
  (fold-left (lambda (sum c) (ldb (byte 8 0) (+ (ash (logand sum 1) 7) (ash sum -1) (char-code c))))
             0 (coerce name11 'list)))

(defparameter *lfn-positions* '(1 3 5 7 9 14 16 18 20 22 24 28 30)
  "The offsets of a long-name entry's +LFN-UNITS+ characters.")

(defun lfn-entries (name name11)
  "The 32-byte long-name entries for NAME, in the order they precede the 8.3 entry NAME11 on disk."
  (let* ((count (ceiling (length name) +lfn-units+))
         (units (append (map 'list #'char-code name)
                        (when (plusp (mod (length name) +lfn-units+)) (list 0))
                        (make-list (* +lfn-units+ count) :initial-element #xFFFF)))
         (sum (lfn-checksum name11)))
    (let ((entries '()))
      (do ((ordinal count (1- ordinal))) ((< ordinal 1) (nreverse entries))
        (let ((e (make-octets +fat-dirent-bytes+)))
          (setf (aref e 0) (if (= ordinal count) (logior ordinal #x40) ordinal)
                (aref e +fat-attr-offset+) +lfn-attr+
                (aref e +lfn-checksum-offset+) sum)
          (mapc (lambda (position unit) (put-integer e position unit 2))
                *lfn-positions*
                (nthcdr (* +lfn-units+ (1- ordinal)) units))
          (push e entries))))))

(defun fat-date (year month day)
  "A date as a FAT directory entry holds it."
  (logior (ash (- year 1980) 9) (ash month 5) day))

(defun fat-time (hour minute second)
  "A time of day as a FAT directory entry holds it, in steps of two seconds."
  (logior (ash hour 11) (ash minute 5) (floor second 2)))

(defstruct (node (:conc-name node/)
                 (:predicate node?) (:constructor make-node (name &optional directory? contents)))
  "A file or directory of the volume being written."
  (name "" :read-only t)
  (directory? nil :read-only t)
  (contents nil :read-only t)            ; octets of a file
  (children '())                         ; of a directory, in insertion order
  (cluster 0))

(defun build-tree (files)
  "The root directory node for FILES, a list of (\"DIR/SUB/NAME.EXT\" . octets)."
  (let ((root (make-node "" t)))
    (dolist (file files)
      (let* ((path (car file))
             (contents (cdr file))
             (parts (split-path path))
             (directory root))
        (do ((tail parts (cdr tail))) ((endp tail))
          (let ((part (car tail)) (more (cdr tail)))
            (if more
                (setf directory
                      (or (find part (node/children directory) :key #'node/name :test #'string=)
                          (let ((new (make-node part t)))
                            (setf (node/children directory)
                                  (append (node/children directory) (list new)))
                            new)))
                (progn
                  (when (find part (node/children directory) :key #'node/name :test #'string=)
                    (error "~S appears twice." path))
                  (setf (node/children directory)
                        (append (node/children directory)
                                (list (make-node part nil (coerce contents '(vector (unsigned-byte 8)))))))))))))
    root))

(defun child-names (node)
  "For each child of directory NODE, in order, (NAME11 . LONG-ENTRIES): its 8.3 name and the long-name
entries that precede it, NIL for an upper-case 8.3 name.  Long names that differ only in case are
rejected, as FAT compares names without case."
  (let ((aliases 0) (seen '()) (names '()))
    (dolist (child (node/children node) (nreverse names))
      (let ((name (node/name child)))
        (when (member name seen :test #'string-equal) (error "~S appears twice." name))
        (push name seen)
        (push (if (short-name? name)
                  (list (short-name name))
                  (let ((name11 (alias-short-name name (incf aliases))))
                    (cons name11 (lfn-entries name name11))))
              names)))))

(defun directory-entries (node root?)
  "Number of 32-byte entries in directory NODE: its children with their long-name entries, plus the
volume label in the root or the . and .. entries elsewhere."
  (+ (fold-left (lambda (sum names) (+ sum 1 (length (cdr names)))) 0 (child-names node))
     (if root? 1 2)))

;;; Geometry

(defun esp-geometry (total-sectors)
  "Plist describing the FAT32 ESP of a disk of TOTAL-SECTORS: :first-lba :sectors :sectors-per-cluster :reserved
:fat-sectors :data-sector (relative to the partition) :clusters :last-usable."
  (let* ((last-usable (- total-sectors 1 1 +gpt-entry-sectors+))
         (sectors (1+ (- last-usable +esp-first-lba+)))
         ;; Microsoft FAT specification, FAT32 FATSz computation with one sector per cluster
         (divisor (/ (+ (* 256 1) +fat-count+) 2))
         (fat-sectors (ceiling (- sectors +fat-reserved-sectors+) divisor))
         (data-sector (+ +fat-reserved-sectors+ (* +fat-count+ fat-sectors)))
         (clusters (- sectors data-sector)))
    (when (< clusters +fat32-minimum-clusters+)
      (error "A ~D-sector disk is too small for FAT32 (~D clusters)." total-sectors clusters))
    (list :first-lba +esp-first-lba+ :sectors sectors :sectors-per-cluster 1 :reserved +fat-reserved-sectors+
          :fat-sectors fat-sectors
          :data-sector data-sector :clusters clusters :last-usable last-usable)))

;;; The structures of a disk, which the data disk (data-disk.lisp) shares.  A writer PUT takes an offset on the disk and
;;; octets.

(defun put-dirent (vector offset name11 attributes cluster size)
  "Write the directory entry of a file or directory, with the 11-byte NAME11, at OFFSET of VECTOR."
  (put-ascii vector offset name11)
  (setf (aref vector (+ offset +fat-attr-offset+)) attributes)
  (destructuring-bind (year month day hour minute second) *timestamp*
    (dolist (field '(14 22)) (put-integer vector (+ offset field) (fat-time hour minute second) 2))
    (dolist (field '(16 18 24)) (put-integer vector (+ offset field) (fat-date year month day) 2)))
  (put-integer vector (+ offset 20) (ldb (byte 16 16) cluster) 2)
  (put-integer vector (+ offset 26) (ldb (byte 16 0) cluster) 2)
  (put-integer vector (+ offset 28) size 4))

(defun boot-sector (geometry oem serial label)
  "The FAT32 boot sector of the partition GEOMETRY describes, with the volume's SERIAL number and LABEL."
  (let ((b (make-octets +sector-bytes+)))
    (put-octets b 0 #(#xEB #x58 #x90))
    (put-ascii b 3 (format nil "~8A" oem))
    (put-integer b 11 +sector-bytes+ 2)
    (setf (aref b 13) (getf geometry :sectors-per-cluster))
    (put-integer b 14 (getf geometry :reserved) 2)
    (setf (aref b 16) +fat-count+)
    (setf (aref b 21) #xF8)                          ; fixed disk
    (put-integer b 24 63 2)
    (put-integer b 26 255 2)
    (put-integer b 28 (getf geometry :first-lba) 4)  ; hidden sectors
    (put-integer b 32 (getf geometry :sectors) 4)
    (put-integer b 36 (getf geometry :fat-sectors) 4)
    (put-integer b 44 2 4)                           ; root directory cluster
    (put-integer b 48 1 2)                           ; FSInfo sector
    (put-integer b 50 6 2)                           ; backup boot sector
    (setf (aref b 64) #x80 (aref b 66) #x29)
    (put-integer b 67 serial 4)
    (put-ascii b 71 (format nil "~11A" label))
    (put-ascii b 82 "FAT32   ")
    (put-octets b 90 #(#xFA #xF4 #xEB #xFD))         ; not BIOS-bootable: cli; hlt; jmp $-1
    (put-octets b 510 #(#x55 #xAA))
    b))

(defun fsinfo-sector (free next)
  "The FSInfo sector of a volume with FREE free clusters, the first of them NEXT."
  (let ((f (make-octets +sector-bytes+)))
    (put-integer f 0 #x41615252 4)
    (put-integer f 484 #x61417272 4)
    (put-integer f 488 free 4)
    (put-integer f 492 next 4)
    (put-integer f 508 #xAA550000 4)
    f))

(defun put-volume-sectors (put geometry &key oem serial label free next)
  "Write with PUT the BOOT-SECTOR and FSINFO-SECTOR of the partition GEOMETRY describes, each with its backup six
sectors on."
  (let ((boot (boot-sector geometry oem serial label)) (info (fsinfo-sector free next)))
    (dolist (sector '(0 6))
      (let ((lba (+ (getf geometry :first-lba) sector)))
        (funcall put (* lba +sector-bytes+) boot)
        (funcall put (* (1+ lba) +sector-bytes+) info)))))

(defun put-gpt (put total partitions disk-guid)
  "Write with PUT a protective MBR and both GPTs of a disk of TOTAL sectors, for PARTITIONS, a list of
(type-guid partition-guid first-lba last-lba name)."
  (let ((mbr (make-octets +sector-bytes+))
        (entries (make-octets (* +gpt-entries+ +gpt-entry-bytes+)))
        (backup-entries-lba (- total 1 +gpt-entry-sectors+)))
    (put-octets mbr 446 #(#x00 #x00 #x02 #x00 #xEE #xFF #xFF #xFF))
    (put-integer mbr 454 1 4)
    (put-integer mbr 458 (min (1- total) #xFFFFFFFF) 4)
    (put-octets mbr 510 #(#x55 #xAA))
    (funcall put 0 mbr)
    (do ((tail partitions (cdr tail))
         (e 0 (+ e +gpt-entry-bytes+)))
        ((endp tail))
      (destructuring-bind (type guid first last name) (car tail)
        (put-octets entries e (guid-octets type))
        (put-octets entries (+ e 16) (guid-octets guid))
        (put-integer entries (+ e 32) first 8)
        (put-integer entries (+ e 40) last 8)
        (put-utf16 entries (+ e 56) name)))
    (let ((entries-crc (crc32 entries)))
      ;; the partition array: after the primary header, before the backup
      (flet ((header (my-lba alternate-lba entries-lba)
               (let ((h (make-octets 92)))
                 (put-ascii h 0 "EFI PART")
                 (put-integer h 8 #x00010000 4)
                 (put-integer h 12 92 4)
                 (put-integer h 24 my-lba 8)
                 (put-integer h 32 alternate-lba 8)
                 (put-integer h 40 (+ 2 +gpt-entry-sectors+) 8)
                 (put-integer h 48 (1- backup-entries-lba) 8)
                 (put-octets h 56 (guid-octets disk-guid))
                 (put-integer h 72 entries-lba 8)
                 (put-integer h 80 +gpt-entries+ 4)
                 (put-integer h 84 +gpt-entry-bytes+ 4)
                 (put-integer h 88 entries-crc 4)
                 (put-integer h 16 (crc32 h) 4)
                 (funcall put (* entries-lba +sector-bytes+) entries)
                 (funcall put (* my-lba +sector-bytes+) h))))
        (header 1 (1- total) 2)
        (header (1- total) 1 backup-entries-lba)))))

;;; The writer

(defun put-tree (put root geometry label)
  "Write with PUT the directory node ROOT with all below it, and both FATs, into the volume GEOMETRY describes; LABEL
goes into the root directory.  Returns the first cluster left free."
  (let* ((cluster-bytes (* (getf geometry :sectors-per-cluster) +sector-bytes+))
         (fat-start (* (+ (getf geometry :first-lba) (getf geometry :reserved)) +sector-bytes+))
         (fat-bytes (* (getf geometry :fat-sectors) +sector-bytes+))
         (data-start (+ fat-start (* +fat-count+ fat-bytes)))
         (limit (+ (getf geometry :clusters) 2))
         (next 2)
         (fat (make-octets (* 4 limit))))
    (labels ((directory-bytes (node root?)
               (* +fat-dirent-bytes+ (directory-entries node root?)))
             (allocate (node bytes)
               ;; an empty file has no cluster
               (let ((end (+ next (ceiling bytes cluster-bytes))))
                 (when (> end limit) (error "The files do not fit in a volume of ~D clusters." (- limit 2)))
                 (when (< next end)
                   (setf (node/cluster node) next)
                   (do ((c next (1+ c))) ((>= c end))
                     (put-integer fat (* 4 c) (if (= c (1- end)) +fat32-eoc+ (1+ c)) 4))
                   (setf next end))))
             (allocate-tree (node root?)
               ;; a directory's clusters, then its files', then its subdirectories
               (allocate node (directory-bytes node root?))
               (dolist (child (node/children node))
                 (unless (node/directory? child)
                   (allocate child (length (node/contents child)))))
               (dolist (child (node/children node))
                 (when (node/directory? child) (allocate-tree child nil))))
             (cluster-offset (cluster) (+ data-start (* (- cluster 2) cluster-bytes)))
             (write-tree (node parent-cluster root?)
               (let ((entries (make-octets (directory-bytes node root?)))
                     (offset 0))
                 (flet ((entry (name11 attributes cluster size)
                          (put-dirent entries offset name11 attributes cluster size)
                          (incf offset +fat-dirent-bytes+)))
                   (if root?
                       (entry (format nil "~11A" label) #x08 0 0)
                       (progn (entry ".          " #x10 (node/cluster node) 0)
                              (entry "..         " #x10 parent-cluster 0)))
                   (do ((children (node/children node) (cdr children))
                        (names (child-names node) (cdr names)))
                       ((endp children))
                     (let ((child (car children)) (name11 (car (car names))))
                       (dolist (long (cdr (car names)))
                         (put-octets entries offset long)
                         (incf offset +fat-dirent-bytes+))
                       (if (node/directory? child)
                           (entry name11 #x10 (node/cluster child) 0)
                           (progn (entry name11 #x20 (node/cluster child) (length (node/contents child)))
                                  (when (plusp (node/cluster child))
                                    (funcall put (cluster-offset (node/cluster child)) (node/contents child))))))))
                 (funcall put (cluster-offset (node/cluster node)) entries)
                 (dolist (child (node/children node))
                   (when (node/directory? child)
                     ;; ".." of a directory in the root names cluster 0
                     (write-tree child (if root? 0 (node/cluster node)) nil))))))
      (allocate-tree root t)
      (write-tree root 0 t)
      ;; the media byte, and the clean and no-error bits
      (put-integer fat 0 #x0FFFFFF8 4)
      (put-integer fat 4 +fat32-eoc+ 4)
      (let ((used (subseq fat 0 (* 4 next))))
        (dotimes (copy +fat-count+) (funcall put (+ fat-start (* copy fat-bytes)) used)))
      next)))

(defun put-volume (put files geometry &key oem serial label)
  "Write with PUT the FAT32 volume GEOMETRY describes, holding FILES, a list of (\"PATH/NAME.EXT\" . octets)."
  (let ((next (put-tree put (build-tree files) geometry label)))
    (put-volume-sectors put geometry :oem oem :serial serial :label label
                        :free (- (+ (getf geometry :clusters) 2) next) :next next)))

(defun make-disk-image (files &key (size-mib 64) (label "DJOS"))
  "An octet vector holding a GPT disk of SIZE-MIB MiB with one FAT32 EFI System Partition that
contains FILES, a list of (\"PATH/NAME.EXT\" . octets).  A name that is not an upper-case 8.3
name, such as warm.bundle, is stored as a long name with an 8.3 alias (BASE~N.EXT)."
  (let* ((total (* size-mib 2048))
         (geometry (esp-geometry total))
         (first-lba (getf geometry :first-lba))
         (disk (make-octets (* total +sector-bytes+))))
    (flet ((put (offset octets) (put-octets disk offset octets)))
      (put-volume #'put files geometry :oem "DJOS" :serial *volume-serial* :label label)
      (put-gpt #'put total
               (list (list *esp-type-guid* *partition-guid* first-lba (+ first-lba (getf geometry :sectors) -1)
                           "EFI System Partition"))
               *disk-guid*))
    disk))

(defun write-octets (pathname octets)
  "Writes OCTETS as the file PATHNAME, in a directory made if it is missing; returns PATHNAME."
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (write-sequence octets stream))
  pathname)

(defun write-disk-image (pathname files &rest options &key size-mib label)
  "Writes MAKE-DISK-IMAGE of FILES to PATHNAME; returns PATHNAME."
  (declare (ignore size-mib label))
  (write-octets pathname (apply #'make-disk-image files options)))

;;; The reader

(defun gpt-valid? (disk)
  "True when the protective MBR and both GPT headers are well formed and every CRC matches."
  (flet ((header-ok? (lba)
           (let ((o (* lba +sector-bytes+)))
             (and (equal (map 'string #'code-char (subseq disk o (+ o 8))) "EFI PART")
                  (let ((h (copy-seq (subseq disk o (+ o 92)))))
                    (put-integer h 16 0 4)
                    (= (crc32 h) (get-integer disk (+ o 16) 4)))
                  (let* ((entries-lba (get-integer disk (+ o 72) 8))
                         (start (* entries-lba +sector-bytes+)))
                    (= (crc32 disk start (+ start (* +gpt-entries+ +gpt-entry-bytes+)))
                       (get-integer disk (+ o 88) 4)))))))
    (let ((total (floor (length disk) +sector-bytes+)))
      (and (= (aref disk 450) #xEE) (= (aref disk 510) #x55) (= (aref disk 511) #xAA)
           (header-ok? 1)
           (header-ok? (get-integer disk (+ +sector-bytes+ 32) 8))
           (= (get-integer disk (+ +sector-bytes+ 32) 8) (1- total))))))

(defun read-disk-file (disk path)
  "The octets of PATH (\"DIR/NAME.EXT\", each part an 8.3 name or a long name) in the FAT32 file system of the first GPT partition of
DISK, or NIL if it is absent."
  (let* ((entries-lba (get-integer disk (+ +sector-bytes+ 72) 8))
         (first-lba (get-integer disk (+ (* entries-lba +sector-bytes+) 32) 8))
         (base (* first-lba +sector-bytes+))
         (bytes-per-sector (get-integer disk (+ base 11) 2))
         (sectors-per-cluster (aref disk (+ base 13)))
         (reserved (get-integer disk (+ base 14) 2))
         (fats (aref disk (+ base 16)))
         (fat-sectors (get-integer disk (+ base 36) 4))
         (fat-start (+ base (* reserved bytes-per-sector)))
         (data-start (+ base (* (+ reserved (* fats fat-sectors)) bytes-per-sector)))
         (cluster-bytes (* bytes-per-sector sectors-per-cluster)))
    (labels ((chain (cluster)
               (let ((clusters '()))
                 (do () ((not (< 1 cluster +fat32-eoc-min+)) (nreverse clusters))
                   (push cluster clusters)
                   (setf cluster (logand (get-integer disk (+ fat-start (* 4 cluster)) 4) +fat32-mask+)))))
             (contents (cluster)
               (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
                 (dolist (c (chain cluster) out)
                   (let ((o (+ data-start (* (- c 2) cluster-bytes))))
                     (do ((i o (1+ i))) ((>= i (+ o cluster-bytes)))
                       (vector-push-extend (aref disk i) out))))))
             (long-name-part (directory o)
               ;; the 13 characters of long-name entry O, up to a terminating NUL
               (let ((units (mapcar (lambda (p) (get-integer directory (+ o p) 2)) *lfn-positions*)))
                 (map 'string #'code-char (subseq units 0 (or (position 0 units) +lfn-units+)))))
             (find-entry (directory name)
               ;; NAME is an 8.3 name compared with the stored one, or a long name compared without
               ;; case with the long-name entries before an entry
               (let ((long ""))
                 (do ((o 0 (+ o +fat-dirent-bytes+)))
                     ((or (>= o (length directory)) (zerop (aref directory o))) nil)
                   (cond ((and (/= (aref directory o) +fat-deleted+) (= (aref directory (+ o +fat-attr-offset+)) +lfn-attr+))
                          (setf long (concatenate 'string (long-name-part directory o)
                                                  (if (logtest (aref directory o) #x40) "" long))))
                         ((and (/= (aref directory o) +fat-deleted+)
                               (not (logtest (aref directory (+ o +fat-attr-offset+)) #x08))
                               ;; without regard to case, as FAT matches names (DATA-DISK.md 6.2)
                               (or (string= (if (short-name? (string-upcase name)) (short-name (string-upcase name)) "")
                                            (map 'string #'code-char (subseq directory o (+ o +fat-name-bytes+))))
                                   (and (plusp (length long)) (string-equal name long))))
                          (return (values (logior (ash (get-integer directory (+ o 20) 2) 16)
                                                  (get-integer directory (+ o 26) 2))
                                          (get-integer directory (+ o 28) 4)
                                          (logtest (aref directory (+ o +fat-attr-offset+)) #x10))))
                         (t (setf long "")))))))
      (let ((directory (contents (get-integer disk (+ base 44) 4)))
            (parts (split-path path)))
        (do ((tail parts (cdr tail))) ((endp tail))
          (let ((part (car tail)) (more (cdr tail)))
            (multiple-value-bind (cluster size directory?) (find-entry directory part)
              (cond ((null cluster) (return nil))
                    (more (unless directory? (return nil))
                          (setf directory (contents cluster)))
                    (t (return (subseq (contents cluster) 0 size)))))))))))
