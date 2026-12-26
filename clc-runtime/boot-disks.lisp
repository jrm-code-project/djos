;;; -*- mode: lisp; -*-
;;; Writing boot disks (D99; split from fat.lisp): FORMAT-BOOT-DISK and SAVE-IMAGE-DISK; and the import of the disk
;;; functions' names into COMMON-LISP-USER.  A listener disk's initrd ends with this module (*INITRD-LAST-MODULE*).

(in-package "DJOS-SYSTEM")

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
