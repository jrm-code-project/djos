;;; -*- mode: lisp; -*-
;;; Partitions (DATA-DISK.md 4; DECISIONS.md D50; split from fat.lisp): GPT (or an MBR, or a whole-disk volume) over
;;; the block devices of block.lisp, and which file system a partition holds; with SIMPLE-FILE-ERROR and
;;; UTF-8, which the file systems share.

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
      (remove nil
              (map-range
               0 count
               (lambda (k)
                 (let ((o (* k size)))
                   (when (find-if #'plusp entries :start o :end (+ o 16)) ; an entry in use
                     (let ((first (u64 entries (+ o 32))) (last (u64 entries (+ o 40))))
                       (make-partition d k first (+ (- last first) 1)
                                       (let next ((j 56) (units '()))     ; the name, to its first 0
                                         (let ((u (if (< j 128) (u16 entries (+ o j)) 0)))
                                           (if (zerop u)
                                               (map 'string #'code-char (nreverse units))
                                               (next (+ j 2) (cons u units)))))
                                       (guid-string entries o) backup))))))))))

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
                 (remove nil
                         (map-range
                          0 4
                          (lambda (k)
                            (let* ((o (+ 446 (* 16 k))) (type (aref mbr (+ o 4))))
                              (when (member type '(#x0B #x0C #x07))
                                (make-partition d k (little-endian-u32 mbr (+ o 8)) (little-endian-u32 mbr (+ o 12)) nil
                                                (if (= type #x07) :mbr-ntfs :mbr-fat32) nil))))))))))))
