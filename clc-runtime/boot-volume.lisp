;;; -*- mode: lisp; -*-
;;; What a listener disk keeps beside its initrd: the runtime's later modules (D98) and the
;;; console's font (D188), read from the boot volume.

(in-package "DJOS-SYSTEM")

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

;;; ---- the initrd, when the boot did not stage it (D238)

(defvar *volume-bundle* nil "The address and length of the initrd VOLUME-BUNDLE has read, a cons, or NIL.")

(defun read-bundle (key length)
  "Copy the file KEY of LENGTH bytes to the DMA pool, where it stays until the next boot, and return its address."
  (let ((address (dma-allocate (round-up length 8))) (chunk (ash 1 20)))
    (do ((offset 0 (+ offset chunk))) ((>= offset length) address)
      (let* ((count (min chunk (- length offset))) (bytes (file-read-range key offset count)))
        (unless (and bytes (= (length bytes) count)) (error "~A ends before its ~D bytes." key length))
        (%octets-to-memory (or (%octet-data bytes) bytes) 0 (+ address offset) (ceiling count 4))))))

(defun volume-bundle ()
  "The address and length of the initrd on the mounted FAT32 volume that holds one, read once a boot, or NIL."
  (unless *volume-bundle*
    (dolist (v *volumes*)
      (let* ((key (concatenate 'string (fat-volume/mount-point v) "warm.bundle")) (length (file-size key)))
        (when length
          (setq *volume-bundle* (cons (read-bundle key length) length))
          (return)))))
  (values (car *volume-bundle*) (cdr *volume-bundle*)))

;;; ---- the console's font from the boot volume (D188)

(defun console-font-octets (bytes &optional (magic "DJOSFNT2"))
  "The octet vector of BYTES, a font file (tools/mkfont.py), after checking its MAGIC, length and CRC-32."
  (let ((data (or (%octet-data bytes) bytes)))
    (unless (and (> (length bytes) 528)
                 (every (lambda (c i) (= (char-code c) (aref bytes i))) magic '(0 1 2 3 4 5 6 7))
                 (= (little-endian-u32 bytes 8) (length bytes))
                 (= (little-endian-u32 bytes 12) (crc32 bytes 16)))
      (error "it is damaged or not a font"))
    data))

(defun read-font (name magic)
  "The octets of the font file NAME, whose magic is MAGIC, on the boot volume, or NIL if there is no such file.  A font that
cannot be used is reported, and is NIL too: the kernel's few glyphs are drawn then."
  (let ((key (concatenate 'string "/boot-volume/boot/" name)))
    (handler-case
        (let ((size (file-size key)))
          (and size (console-font-octets (file-read-range key 0 size) magic)))
      (error (e) (format t "~&DJOS: font ~A: ~A~%" key e) nil))))

(defun console-font-load ()
  "Give the console the glyphs of console.font, unless it has them already."
  (unless *console-font* (setq *console-font* (read-font "console.font" "DJOSFNT2"))))

(defun window-font-load ()
  "Give Win32 windows the glyphs of window.font, unless they have them already."
  (unless *window-font* (setq *window-font* (read-font "window.font" "DJOSFNT1"))))
