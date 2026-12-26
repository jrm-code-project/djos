;;; -*- mode: lisp; -*-
;;; The self-host disk (split from clc-genesis.lisp): it runs with no input, and the target writes the same disk.

(in-package "DJOS-CLC-TEST")

(in-suite clc-selfhost)

;;; ---- the self-host disk: no input at all

(defun boot-disk-unattended (image &key (timeout 3600) (memory 16384) (expect "DJOS: compiled code returned"))
  "Boots the raw disk IMAGE in QEMU with nothing attached but the disk and the serial port, written to
a file; returns the serial output once EXPECT (or a fatal message) shows up or TIMEOUT seconds pass."
  (let* ((serial (merge-pathnames (format nil "djos-unattended-~D.txt" (get-universal-time)) (uiop:temporary-directory)))
         (process (start-qemu memory
                              (list "-drive" (format nil "file=~A,format=raw" (namestring image))
                                    "-serial" (format nil "file:~A" (namestring serial))))))
    (unwind-protect
         (dotimes (poll (* 4 timeout))
           (when (let ((s (read-file-string serial)))
                   (or (search expect s)
                       ;; a genesis failure; "initrd of" is the line every boot prints
                       (let ((p (search "DJOS: genesis: " s :from-end t)))
                         (and p (not (eql (search "initrd of " s :start2 p) (+ p 15)))))
                       (search "Unhandled " s)
                       (search "arena exhausted" s) (search "halted" s) (search "CLC error" s)))
             (return))
           (unless (sb-ext:process-alive-p process)
             (return))
           (sleep 0.25))
      (stop-qemu process))
    (sleep 0.3)
    (prog1 (remove #\Return (read-file-string serial))
      (ignore-errors (delete-file serial)))))

(defparameter *selfhost-disk-check-script*
  "(cold-boot)
(load-warm-modules)
(compile-file \"/src/compiler.lisp\" :output-file \"/tmp/c1.fasl\")
(let* ((f (find \"/warm/compiler.fasl\" (djos-system::initrd-files) :key #'first :test #'string=))
       (booted (djos-system::%memory-bytes (second f) (third f)))
       (m (mismatch booted (djos-system::file-bytes \"/tmp/c1.fasl\"))))
  (format t \"~&STAGE 1 ~:[EQUALS~;DIFFERS FROM~] THE HOST'S COMPILER FASL ~S~%\" m m))
(fasload \"/tmp/c1.fasl\")
(compile-file \"/src/compiler.lisp\" :output-file \"/tmp/c2.fasl\")
(assert (fasl-binary-equal \"/tmp/c1.fasl\" \"/tmp/c2.fasl\"))
(format t \"~%*** DJOS IS FULLY SELF-HOSTING ***~%\")
"
  "*FIXED-POINT-SCRIPT* with one more check: stage 1, compiled on the target, is the FASL of the
compiler the host built (D48), which the disk booted from.")

(test genesis-disk-fixed-point
  "The self-host disk, once written, needs nothing from the host: booted with no input, genesis loads
the runtime and the compiler from the disk; the target compiles the compiler to the bytes of the
host's FASL (D48), loads it and compiles it again to the same bytes."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))
                                     :name "djos-genesis-selfhost" :selfhost *selfhost-disk-check-script*))
         (output (boot-disk-unattended image :timeout 5400)))
    (is (search "DJOS: fasloaded /warm/compiler.fasl" output))
    (is (search "STAGE 1 EQUALS THE HOST'S COMPILER FASL" output) "~A" (subseq output (max 0 (- (length output) 3000))))
    (is (search "*** DJOS IS FULLY SELF-HOSTING ***" output) "~A" (subseq output (max 0 (- (length output) 3000))))))

;;; ---- the bootstrap fixpoint (M7, D48): the target writes the disk it booted from

(defun disk-chunk-crcs (disk)
  "The CRC-32 of each MiB of DISK, the digest DISK-FIXED-POINT compares."
  (do ((start 0 (+ start (* 1024 1024)))
       (crcs '() (cons (djos-disk-image::crc32 disk start (min (length disk) (+ start (* 1024 1024)))) crcs)))
      ((>= start (length disk)) (nreverse crcs))))

(defparameter *disk-fixed-point-mib* 128
  "The self-host disk's size in MiB, on both sides of DISK-FIXED-POINT (64 until its files outgrew it).")

(defparameter *disk-build-script*
  (format nil "(cold-boot)
(load-warm-modules)
(defun booted-file (name)
  (let ((f (find name (djos-system::initrd-files) :key #'first :test #'string=)))
    (djos-system::%memory-bytes (second f) (third f))))
(dolist (file '~S)
  (format t \"~~&DISK-BUILD compiling ~~A~~%\" file)
  (let ((out (format nil \"/tmp/~~A.fasl\" (pathname-name file))))
    (compile-file (format nil \"/src/kernel/~~A\" file) :output-file out)
    (fasload out)
    (delete-file out)))
(format t \"~~&DISK-BUILD assembling the kernel~~%\")
(defvar *kernel*
  (djos-clc::asm-pe-bytes
   (djos-kernel::kernel-program :bundle (djos-clc::fasl-bundle (list (booted-file \"/src/genesis.obj\")))
                                :warm :esp :dma-pool-bytes ~D)
   :entry :efi-main :subsystem :efi-application))
(format t \"~~&DISK-BUILD kernel ~~D bytes~~%DISK-BUILD writing the initrd~~%\" (length *kernel*))
(defvar *initrd*
  (multiple-value-bind (base length) (djos-system::staged-bundle)
    (declare (ignore base))
    (multiple-value-bind (out put) (djos-clc::octet-writer length)
      (djos-clc::write-initrd
       (mapcar (lambda (file)
                 (let ((address (second file)) (size (third file)))
                   (cons (first file) (lambda () (djos-system::%memory-bytes address size)))))
               (djos-system::initrd-files))
       put)
      out)))
(format t \"~~&DISK-BUILD initrd ~~D bytes~~%DISK-BUILD compiling disk-image.lisp~~%\" (length *initrd*))
(compile-file \"/src/disk-image.lisp\" :output-file \"/tmp/disk-image.fasl\")
(fasload \"/tmp/disk-image.fasl\")
(format t \"~~&DISK-BUILD writing the disk~~%\")
(let ((disk (djos-disk-image:make-disk-image (list (cons \"EFI/BOOT/BOOTX64.EFI\" *kernel*)
                                                   (cons \"warm.bundle\" *initrd*))
                                             :size-mib ~D)))
  (format t \"~~&DISK-BUILD disk ~~D bytes~~%\" (length disk))
  (do ((start 0 (+ start (* 1024 1024)))
       (index 0 (1+ index)))
      ((>= start (length disk)))
    ;; the runtime's CRC-32 (the kernel's routine, native on an octet vector), the same function as
    ;; disk-image.lisp's portable one, which the host's side uses
    (format t \"~~&DISK-BUILD crc ~~D ~~D~~%\" index
            (djos-system::crc32 disk start (min (length disk) (+ start (* 1024 1024)))))))
(format t \"~~&DISK-BUILD DONE~~%\")
" *kernel-source-files* *genesis-dma-pool-bytes* *disk-fixed-point-mib*)
  "Builds, on the target, the self-host disk it booted from: the kernel compiled and assembled there,
the initrd written again from its files, and the GPT/FAT32 image by disk-image.lisp; prints the
CRC-32 of each MiB.")

(test disk-fixed-point
  "Check the bootstrap fixed point (M7, D48).  The unattended guest compiles
the kernel and disk writer and rebuilds its boot disk in memory.  Compare
the length and CRC-32 of each MiB with the host disk as it was before boot."
  (flet ((source (file)
           "Read a system-relative source FILE for the initrd, removing carriage returns."
           (remove #\Return (uiop:read-file-string (asdf:system-relative-pathname "djos-clc" file)))))
    (let* ((image (build-genesis-disk!
                   (merge-pathnames "djos-disk-fixed-point/" (uiop:temporary-directory))
                   :name "djos-disk-fixed-point" :image-mib *disk-fixed-point-mib* :selfhost *disk-build-script*
                   :extra-files (list* (cons "/src/genesis.obj" (split-runtime))
                                       (cons "/src/disk-image.lisp" (source "disk-image.lisp"))
                                       (mapcar (lambda (file) (cons (format nil "/src/kernel/~A" file) (source file)))
                                               *kernel-source-files*))))
           (disk (with-open-file (in image :element-type '(unsigned-byte 8))
                   (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
                     (read-sequence bytes in)
                     bytes)))
           (output (boot-disk-unattended image :timeout 5400 :expect "DISK-BUILD DONE")))
      (is (search (format nil "DISK-BUILD disk ~D bytes" (length disk)) output)
          "~A" (subseq output (max 0 (- (length output) 3000))))
      (let ((differing (let next ((crcs (disk-chunk-crcs disk)) (index 0) (differing '()))
                         (cond ((null crcs) (nreverse differing))
                               ((search (format nil "DISK-BUILD crc ~D ~D~%" index (first crcs)) output)
                                (next (rest crcs) (1+ index) differing))
                               (t (next (rest crcs) (1+ index) (cons index differing)))))))
        (is (null differing) "The MiBs ~S differ." differing)))))
