;;; -*- mode: lisp; -*-
;;; VHDX (Microsoft [MS-VHDX] 2.0), the virtual disk format a Hyper-V generation 2 VM boots from.
;;; MAKE-VHDX wraps a raw disk (MAKE-DISK-IMAGE's octets) as a dynamic VHDX with 1 MiB payload
;;; blocks.  Blocks that are all zeros are left out (BAT state PAYLOAD_BLOCK_NOT_PRESENT, which reads
;;; as zeros), so the file holds only the few blocks that the GPT and FAT32 structures and the files
;;; touch.  Like the raw image, the file is a pure function of the disk: its GUIDs are fixed.
;;;
;;; Layout (every region 1 MiB aligned, as the format requires):
;;;
;;;   0       file type identifier ("vhdxfile", creator)     192 KiB region table 1
;;;   64 KiB  header 1 (sequence 1)                           256 KiB region table 2
;;;   128 KiB header 2 (sequence 2, current)                  1 MiB   log (empty: LogGuid is zero)
;;;   2 MiB   metadata region                                 3 MiB   BAT
;;;   4 MiB   payload blocks, in disk order
;;;
;;; READ-VHDX is the matching reader (identifier, current header, region table and metadata checked,
;;; BAT followed), used by the tests; QEMU's vhdx driver is the independent check.

(in-package "DJOS-DISK-IMAGE")

(defconstant +vhdx-block-bytes+ (* 1024 1024))
(defconstant +vhdx-physical-sector-bytes+ 4096)

(defparameter *vhdx-bat-guid* "2DC27766-F623-4200-9D64-115E9BFD4A08")
(defparameter *vhdx-metadata-guid* "8B7CA206-4790-4B9A-B8FE-575F050F886E")
(defparameter *vhdx-file-parameters-guid* "CAA16737-FA36-4D43-B3B6-33F0AA44E76B")
(defparameter *vhdx-disk-size-guid* "2FA54224-CD1B-4876-B211-5DBED83BF4B8")
(defparameter *vhdx-disk-id-guid* "BECA12AB-B2E6-4523-93EF-C309E000C746")
(defparameter *vhdx-logical-sector-guid* "8141BF1D-A96F-4709-BA47-F233A8FAAB5F")
(defparameter *vhdx-physical-sector-guid* "CDA348C7-445D-4471-9CC9-E9885251C556")
(defparameter *vhdx-disk-id* "5D4A4F53-0000-4000-8000-444A4F530003")
(defparameter *vhdx-file-write-guid* "5D4A4F53-0000-4000-8000-444A4F530004")
(defparameter *vhdx-data-write-guid* "5D4A4F53-0000-4000-8000-444A4F530005")

(defconstant +mib+ (* 1024 1024))
(defconstant +vhdx-header-1+ (* 64 1024))
(defconstant +vhdx-header-2+ (* 128 1024))
(defconstant +vhdx-region-table-1+ (* 192 1024))
(defconstant +vhdx-region-table-2+ (* 256 1024))
(defconstant +vhdx-log+ (* 1 +mib+))
(defconstant +vhdx-metadata+ (* 2 +mib+))
(defconstant +vhdx-bat+ (* 3 +mib+))
(defconstant +vhdx-payload+ (* 4 +mib+))

(defparameter *crc32c-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (n 256 table)
      (let ((c n))
        (dotimes (k 8) (setf c (if (logtest c 1) (logxor (ash c -1) #x82F63B78) (ash c -1))))
        (setf (aref table n) c))))
  "The CRC-32C (Castagnoli) remainders of the 256 octets.")

(defun crc32c (vector &optional (start 0) (end (length vector)))
  "CRC-32C (Castagnoli, reflected polynomial #x82F63B78), the checksum of VHDX headers and tables."
  (let ((crc #xFFFFFFFF) (table *crc32c-table*))
    (do ((i start (1+ i))) ((>= i end))
      (setf crc (logxor (aref table (logand (logxor crc (aref vector i)) #xFF)) (ash crc -8))))
    (logxor crc #xFFFFFFFF)))

(defun vhdx-checksum (file start length)
  "The CRC-32C of FILE[START, START+LENGTH) with the checksum field at START+4 taken as zero."
  (let ((copy (subseq file start (+ start length))))
    (put-integer copy 4 0 4)
    (crc32c copy)))

(defun vhdx-chunk-ratio (logical-sector-bytes block-bytes)
  "Payload blocks per sector-bitmap block: the BAT holds a bitmap entry after every this many."
  (/ (* (expt 2 23) logical-sector-bytes) block-bytes))

(defun vhdx-bat-index (block chunk-ratio)
  "The block allocation table's entry of payload BLOCK: a sector bitmap entry follows every CHUNK-RATIO
blocks."
  (+ block (floor block chunk-ratio)))

(defun make-vhdx (disk)
  "The octets of a dynamic VHDX whose virtual disk is DISK (a whole number of 1 MiB blocks)."
  (let ((size (length disk)))
    (unless (and (plusp size) (zerop (mod size +vhdx-block-bytes+)))
      (error "A ~D-byte disk is not a whole number of ~D-byte blocks." size +vhdx-block-bytes+))
    (make-vhdx-from-blocks
     size
     (lambda (b)
       (let ((start (* b +vhdx-block-bytes+)))
         (and (position-if #'plusp disk :start start :end (+ start +vhdx-block-bytes+))
              (subseq disk start (+ start +vhdx-block-bytes+))))))))

(defun make-vhdx-from-blocks (size block)
  "The octets of a dynamic VHDX of a SIZE-byte virtual disk (a whole number of 1 MiB blocks) whose
block B holds (FUNCALL BLOCK B): its 1 MiB of octets, or NIL for a block of zeros.  The disk itself
need not exist as one vector, so this also writes disks larger than the Lisp heap."
  (progn
    (unless (and (plusp size) (zerop (mod size +vhdx-block-bytes+)))
      (error "A ~D-byte disk is not a whole number of ~D-byte blocks." size +vhdx-block-bytes+))
    (let* ((blocks (/ size +vhdx-block-bytes+))
           (contents (let ((collected '()))
                       (dotimes (b blocks (nreverse collected)) (push (funcall block b) collected))))
           (present (mapcar (lambda (c) (and c t)) contents))
           (chunk-ratio (vhdx-chunk-ratio +sector-bytes+ +vhdx-block-bytes+))
           (file (make-array (+ +vhdx-payload+ (* +vhdx-block-bytes+ (count t present)))
                             :element-type '(unsigned-byte 8) :initial-element 0)))
      (when (> (* 8 (vhdx-bat-index blocks chunk-ratio)) +mib+)
        (error "A ~D-byte disk needs a BAT larger than 1 MiB." size))
      ;; file type identifier: signature and a UTF-16 creator string
      (put-ascii file 0 "vhdxfile")
      (let ((creator "DJOS disk-image"))
        (dotimes (i (length creator))
          (put-integer file (+ 8 (* 2 i)) (char-code (char creator i)) 2)))
      ;; two headers, identical but for the sequence number; the higher one is current
      (dolist (header `((,+vhdx-header-1+ 1) (,+vhdx-header-2+ 2)))
        (destructuring-bind (offset sequence) header
          (put-ascii file offset "head")
          (put-integer file (+ offset 8) sequence 8)
          (put-octets file (+ offset 16) (guid-octets *vhdx-file-write-guid*))
          (put-octets file (+ offset 32) (guid-octets *vhdx-data-write-guid*))
          ;; LogGuid (offset 48) zero: no log entries to replay
          (put-integer file (+ offset 64) 0 2)             ; LogVersion
          (put-integer file (+ offset 66) 1 2)             ; Version
          (put-integer file (+ offset 68) +mib+ 4)         ; LogLength
          (put-integer file (+ offset 72) +vhdx-log+ 8)    ; LogOffset
          (put-integer file (+ offset 4) (vhdx-checksum file offset 4096) 4)))
      ;; two identical region tables: the BAT and the metadata region, both required
      (dolist (offset (list +vhdx-region-table-1+ +vhdx-region-table-2+))
        (put-ascii file offset "regi")
        (put-integer file (+ offset 8) 2 4)
        (do ((regions `((,*vhdx-bat-guid* ,+vhdx-bat+) (,*vhdx-metadata-guid* ,+vhdx-metadata+))
                      (cdr regions))
             (entry (+ offset 16) (+ entry 32)))
            ((endp regions))
          (destructuring-bind (guid region) (car regions)
            (put-octets file entry (guid-octets guid))
            (put-integer file (+ entry 16) region 8)
            (put-integer file (+ entry 24) +mib+ 4)
            (put-integer file (+ entry 28) 1 4)))         ; Required
        (put-integer file (+ offset 4) (vhdx-checksum file offset (* 64 1024)) 4))
      ;; metadata: the table at the start of the region, the items from 64 KiB on
      (let ((items `((,*vhdx-file-parameters-guid* 8 #b100 ,+vhdx-block-bytes+ 4) ; flags word stays 0
                     (,*vhdx-disk-size-guid* 8 #b110 ,size 8)
                     (,*vhdx-disk-id-guid* 16 #b110 ,(guid-octets *vhdx-disk-id*) 16)
                     (,*vhdx-logical-sector-guid* 4 #b110 ,+sector-bytes+ 4)
                     (,*vhdx-physical-sector-guid* 4 #b110 ,+vhdx-physical-sector-bytes+ 4))))
        (put-ascii file +vhdx-metadata+ "metadata")
        (put-integer file (+ +vhdx-metadata+ 10) (length items) 2)
        (do ((tail items (cdr tail))
             (entry (+ +vhdx-metadata+ 32) (+ entry 32))
             (item (* 64 1024) (+ item 64)))
            ((endp tail))
          (destructuring-bind (guid length flags value value-bytes) (car tail)
            (put-octets file entry (guid-octets guid))
            (put-integer file (+ entry 16) item 4)
            (put-integer file (+ entry 20) length 4)
            (put-integer file (+ entry 24) flags 4)        ; IsUser 1, IsVirtualDisk 2, IsRequired 4
            (if (integerp value)
                (put-integer file (+ +vhdx-metadata+ item) value value-bytes)
                (put-octets file (+ +vhdx-metadata+ item) value)))))
      ;; BAT and payload; sector-bitmap entries (only in differencing disks) stay NOT_PRESENT
      (let ((next +vhdx-payload+))
        (do ((b 0 (1+ b))
             (tail contents (cdr tail)))
            ((or (>= b blocks) (endp tail)))
          (let ((octets (car tail)))
            (when octets
              (replace file octets :start1 next)
              (put-integer file (+ +vhdx-bat+ (* 8 (vhdx-bat-index b chunk-ratio)))
                           (logior 6 (ash (/ next +mib+) 20)) 8) ; PAYLOAD_BLOCK_FULLY_PRESENT
              (incf next +vhdx-block-bytes+)))))
      file)))

(defun write-vhdx (pathname disk)
  "Writes MAKE-VHDX of the raw DISK octets to PATHNAME; returns PATHNAME.  DISK may also be a
SPARSE-DISK (DATA-DISK.LISP's MAKE-DATA-DISK)."
  (let ((file (if (sparse-disk? disk)
                  (make-vhdx-from-blocks (sparse-disk/size disk)
                                         (lambda (b) (gethash b (sparse-disk/blocks disk))))
                  (make-vhdx disk))))
    (ensure-directories-exist pathname)
    (with-open-file (stream pathname :direction :output :if-exists :supersede
                                     :element-type '(unsigned-byte 8))
      (write-sequence file stream))
    pathname))

(defun read-vhdx (file)
  "The raw virtual disk held by the dynamic VHDX octets FILE.  Signals an error if the identifier,
the current header, the region table or the metadata is malformed or fails its checksum."
  (labels ((ascii (offset length) (map 'string #'code-char (subseq file offset (+ offset length))))
           (checked (offset length signature)
             (unless (string= signature (ascii offset (length signature)))
               (error "No ~S at ~D." signature offset))
             (unless (= (vhdx-checksum file offset length) (get-integer file (+ offset 4) 4))
               (error "Bad checksum of ~S at ~D." signature offset)))
           (guid-at (offset) (subseq file offset (+ offset 16)))
           (guid= (offset string) (equalp (guid-at offset) (guid-octets string))))
    (unless (string= "vhdxfile" (ascii 0 8)) (error "Not a VHDX file."))
    (let ((header (if (> (get-integer file (+ +vhdx-header-2+ 8) 8) (get-integer file (+ +vhdx-header-1+ 8) 8))
                      +vhdx-header-2+ +vhdx-header-1+)))
      (checked header 4096 "head")
      (unless (every #'zerop (guid-at (+ header 48))) (error "The log must be replayed first.")))
    (checked +vhdx-region-table-1+ (* 64 1024) "regi")
    (let (bat metadata)
      (dotimes (i (get-integer file (+ +vhdx-region-table-1+ 8) 4))
        (let ((entry (+ +vhdx-region-table-1+ 16 (* 32 i))))
          (cond ((guid= entry *vhdx-bat-guid*) (setf bat (get-integer file (+ entry 16) 8)))
                ((guid= entry *vhdx-metadata-guid*) (setf metadata (get-integer file (+ entry 16) 8))))))
      (unless (and bat metadata) (error "The region table lacks the BAT or the metadata."))
      (unless (string= "metadata" (ascii metadata 8)) (error "No metadata table."))
      (flet ((item (guid bytes)
               (dotimes (i (get-integer file (+ metadata 10) 2) (error "Metadata item ~A missing." guid))
                 (let ((entry (+ metadata 32 (* 32 i))))
                   (when (guid= entry guid)
                     (return (get-integer file (+ metadata (get-integer file (+ entry 16) 4)) bytes)))))))
        (let* ((block-bytes (item *vhdx-file-parameters-guid* 4))
               (size (item *vhdx-disk-size-guid* 8))
               (chunk-ratio (vhdx-chunk-ratio (item *vhdx-logical-sector-guid* 4) block-bytes))
               (disk (make-array size :element-type '(unsigned-byte 8) :initial-element 0)))
          (dotimes (b (ceiling size block-bytes) disk)
            (let* ((entry (get-integer file (+ bat (* 8 (vhdx-bat-index b chunk-ratio))) 8))
                   (start (* b block-bytes)))
              (case (logand entry 7)
                ((0 1 2 3) nil)         ; not present, undefined, zero, unmapped: reads as zeros
                (6 (replace disk file :start1 start :end1 (min size (+ start block-bytes))
                                      :start2 (* (ash entry -20) +mib+)))
                (t (error "Payload block ~D has state ~D." b (logand entry 7)))))))))))
