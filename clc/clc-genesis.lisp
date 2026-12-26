;;; -*- mode: lisp; -*-
;;; The genesis disk (COLD.md 6.9, DECISIONS.md D43): a boot disk that needs nothing from the host
;;; once it is written.  Its ESP holds the kernel, which carries only the genesis unit, and
;;; \warm.bundle, an initrd of the warm runtime modules, the compiler's source, the stage-0 compiler
;;; and a last unit that starts the listener.  At boot genesis links the runtime and the compiler
;;; from the initrd and the listener reads forms typed on COM1, or on the keyboard: the listener disk's
;;; kernel has the console (framebuffer, PS/2, and the Hyper-V synthetic keyboard the listener opens,
;;; DRIVERS.md 7a).  djos-genesis.img (raw) and djos-genesis.vhdx (Hyper-V generation 2) are the same disk.
;;;
;;; This file writes the disks.  What types at them and checks them is in clc-genesis-NAME.lisp, loaded in this order:
;;;   session      LISTENER-SESSION, screens and QEMU's monitor
;;;   shell        shells and job control on the listener's console
;;;   checkpoints  the single-level store's checkpoints
;;;   debugger     the disassembler, the stepper, the debugger and the inspector
;;;   listener     the listener disk, its console and keyboards
;;;   images       images on disks, and M8's exit
;;;   selfhost     the self-host disk and the disk's fixed point (CLC-SELFHOST)

(in-package "DJOS-CLC-TEST")

(defparameter *genesis-dma-pool-bytes* djos-kernel::+dma-pool-bytes+
  "The DMA pool of a genesis kernel that also loads the compiler: the runtime's and the compiler's
code, and room for code loaded at run time.")

(defparameter *listener-forms* '((djos-system::listener))
  "Final forms for a normal genesis disk.  Enter the interactive listener
after loading the runtime and compiler, using the console and COM1.")

(defparameter *selfhost-forms* '((in-package "DJOS-CL-USER") (djos-system::run-initrd-script "/src/selfhost.lisp"))
  "Final forms for an unattended disk.  Run /src/selfhost.lisp from the
initrd in the target user package; BUILD-GENESIS-DISK! supplies either the
default fixed-point script or the caller's script at that path.")

(defparameter *image-file* "\\djos.core"
  "Root-relative UEFI path checked on each volume by the listener kernel.
A valid saved image takes precedence over the initrd and can supply its own
kernel when the one on the boot disk differs (D67, D68).")

(defparameter *initrd-last-module* "boot-disks"
  "On a listener disk (D98) the last runtime module in the initrd: the storage drivers and FAT32,
which find the boot volume; the modules after it are files on that volume.")

(defun zlib-initrd-files ()
  "Keep the zlib worker's private root on the memory volume, independent of later disk mounts."
  (mapcar (lambda (file) (cons (concatenate 'string "/zlib/" (car file)) (cdr file)))
          (zlib-worker-files)))

(defun console-font-file ()
  "The octets of fonts/console.font (D188), made by tools/mkfont.py."
  (with-open-file (in (asdf:system-relative-pathname "djos-clc" "fonts/console.font") :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence bytes in)
      bytes)))

(defun genesis-disk-files (&key (final-forms *listener-forms*) (final-name "LISTENER") extra-files console
                                image-file kernel-options boot-volume)
  "The kernel (BOOTX64.EFI bytes) and the initrd of a genesis disk: the runtime modules, the
compiler's source, the stage-0 compiler, EXTRA-FILES ((name . contents) ...), then the unit of
FINAL-FORMS, /boot/zz-FINAL-NAME.fasl.  With CONSOLE the kernel has the console stack: output on the
framebuffer too, input from the PS/2 and Hyper-V keyboards as well as COM1.  With IMAGE-FILE the
kernel also stages that file from the first volume holding it, an image genesis boots if it can.
KERNEL-OPTIONS are more arguments to KERNEL-PROGRAM.
With BOOT-VOLUME (D98) the initrd keeps the modules up to *INITRD-LAST-MODULE*, the zlib worker
files and a unit that installs them and loads the rest from the boot volume, then the final unit; the third value
is the files for the boot volume, ((name . contents) ...), each named as the initrd would name it
(without the leading slash): the later modules, the compiler's source and the stage-0 compiler, and
EXTRA-FILES."
  (multiple-value-bind (genesis modules) (split-runtime)
    (let* ((compiler (host-compiler-unit))
           (final (djos-clc::unit-object-bytes (cons '(djos-system::compile-mode :normal :dump-macros t) final-forms)
                                               :name final-name))
           (module-files (mapcar (lambda (module)
                                   (destructuring-bind (name . bytes) module
                                     (cons (format nil "/boot/~A.fasl" name) (fasl-bundle (list bytes)))))
                                 modules))
           (cut (and boot-volume
                     (1+ (or (position (format nil "/boot/~A.fasl" *initrd-last-module*) module-files
                                       :key #'car :test #'string=)
                             (error "No runtime module ~S." *initrd-last-module*)))))
           (later (append (if cut (nthcdr cut module-files) '())
                          (list (cons "/src/compiler.lisp" (compiler-source-text))
                                (cons "/warm/compiler.fasl" (fasl-bundle (list compiler))))
                          extra-files))
           (binaries (when boot-volume (zlib-initrd-files)))
           (volume-unit (and boot-volume
                             (djos-clc::unit-object-bytes
                              `((djos-system::install-initrd-binaries ',(mapcar #'car binaries))
                                (djos-system::boot-volume-load
                                 ',(mapcar (lambda (file)
                                             (destructuring-bind (name . bytes) file
                                               (list name (length bytes) (djos-disk-image::crc32 bytes))))
                                           (remove-if-not (lambda (file) (fasl-name? (car file))) later))))
                              :name "VOLUME")))
           (initrd (initrd-bytes
                    (append (if cut (subseq module-files 0 cut) module-files)
                            binaries
                            (if boot-volume
                                (list (cons "/boot/zz-volume.fasl" (fasl-bundle (list volume-unit))))
                                later)
                            (list (cons (format nil "/boot/zz-~(~A~).fasl" final-name) (fasl-bundle (list final)))))))
           (efi (merge-pathnames "djos-genesis-BOOTX64.EFI" (uiop:temporary-directory))))
      (apply #'djos-kernel::build-kernel! efi :bundle (member-frame genesis 0) :warm :esp
             :dma-pool-bytes *genesis-dma-pool-bytes* :console console :image-file image-file
             kernel-options)
      (values (prog1 (with-open-file (in efi :element-type '(unsigned-byte 8))
                       (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
                         (read-sequence bytes in)
                         bytes))
                (ignore-errors (delete-file efi)))
              initrd
              (and boot-volume
                   (mapcar (lambda (file)
                             (destructuring-bind (name . contents) file
                               (cons (subseq name 1)
                                     (if (stringp contents)
                                         (map '(vector (unsigned-byte 8)) #'char-code contents)
                                         contents))))
                           later))))))

(defun fasl-name? (name)
  "Return true for the exact lowercase suffix .fasl used by genesis.
Only matching boot-volume entries go into the loader's checksum manifest."
  (let ((n (length name))) (and (>= n 5) (string= ".fasl" name :start2 (- n 5)))))

(defun genesis-disk-mib (contents minimum)
  "The MiB a genesis disk holding the files CONTENTS (octet vectors or strings) is given: at least MINIMUM, and room
for them with a tenth to spare and 16 MiB for the GPT, the FATs and the directories."
  (max minimum (+ 16 (ceiling (* 11/10 (fold-left #'+ 0 (mapcar #'length contents))) (* 1024 1024)))))

(defun build-genesis-disk! (directory &key selfhost quicklisp image-mib (name "djos-genesis")
                                           extra-files kernel-options)
  "Writes DIRECTORY/NAME.img and DIRECTORY/NAME.vhdx, a genesis disk; returns their pathnames.  The
disk ends in the listener; with SELFHOST, instead, in the fixed-point script (*FIXED-POINT-SCRIPT*,
or SELFHOST itself when it is a string, as /src/selfhost.lisp), which runs with no input and ends
the boot.  With QUICKLISP the listener disk also loads ASDF, UIOP and the Quicklisp client
(QUICKLISP-GENESIS-FILES) before the listener starts.  A listener disk's kernel boots an image saved
as \\djos.core on any volume (*IMAGE-FILE*, D67), under the kernel the image carries (D68).  The
disk also includes EXTRA-FILES ((name . contents) ...).  IMAGE-MIB sets the raw disk size in
MiB (by default GENESIS-DISK-MIB: what the files need, at least 64, 128 with QUICKLISP); KERNEL-OPTIONS go to
KERNEL-PROGRAM.
A listener disk keeps only the runtime up to its storage drivers in the initrd (D98): the later
modules, the compiler and EXTRA-FILES are files on the disk's FAT32 volume (boot/, warm/, src/),
which the runtime finds, mounts read-only and loads them from.  The self-host disk keeps everything
in its initrd."
  (multiple-value-bind (kernel initrd volume-files)
      (if selfhost
          (genesis-disk-files :final-forms *selfhost-forms* :final-name "SELFHOST" :kernel-options kernel-options
                              :extra-files (cons (cons "/src/selfhost.lisp"
                                                       (if (stringp selfhost) selfhost *fixed-point-script*))
                                                 extra-files))
          (genesis-disk-files :console t :image-file *image-file* :kernel-options kernel-options :boot-volume t
                              :extra-files (append (list (cons "/boot/console.font" (console-font-file)))
                                                   (and quicklisp (quicklisp-genesis-files)) extra-files)))
    (let* ((directory (uiop:ensure-directory-pathname directory))
           (image (merge-pathnames (format nil "~A.img" name) directory))
           (vhdx (merge-pathnames (format nil "~A.vhdx" name) directory))
           (disk (djos-disk-image:make-disk-image (list* (cons "EFI/BOOT/BOOTX64.EFI" kernel)
                                                         (cons "warm.bundle" initrd)
                                                         volume-files)
                                                  :size-mib (or image-mib
                                                                (genesis-disk-mib (list* kernel initrd (mapcar #'cdr volume-files))
                                                                                  (if quicklisp 128 64))))))
      (ensure-directories-exist image)
      (with-open-file (out image :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
        (write-sequence disk out))
      (djos-disk-image:write-vhdx vhdx disk)
      (values image vhdx))))

;;; ---- image-only disks (M8): the kernel and an image, nothing else

(defun image-frames (image)
  "The frames of the LFB1 image octets IMAGE, a list of (start . size) of each frame's data, after
checking each frame's magic, index and CRC-32 and that IMAGE is a DJOSCORE image."
  (flet ((u32 (o)
           "Read a 32-bit unsigned frame field at byte offset O in IMAGE."
           (djos-disk-image::get-integer image o 4)))
    (let ((frames '()))
      (do ((p 0) (index 0 (1+ index)))
          ((>= p (length image)))
        (let ((size (u32 (+ p djos-constants:+lfb-length+))))
          (unless (and (<= (+ p djos-constants:+lfb-header-bytes+) (length image)) (= (u32 p) djos-constants:+lfb-magic+))
            (error "Frame ~D of the image has no LFB1 magic." index))
          (unless (<= (+ p djos-constants:+lfb-header-bytes+ size) (length image)) (error "Frame ~D of the image is truncated." index))
          (unless (= (u32 (+ p djos-constants:+lfb-index+)) index) (error "The image's frames are out of order at ~D." index))
          (unless (= (djos-disk-image::crc32 image (+ p djos-constants:+lfb-header-bytes+)
                                             (+ p djos-constants:+lfb-header-bytes+ size))
                     (u32 (+ p djos-constants:+lfb-crc+)))
            (error "Frame ~D of the image fails its CRC-32." index))
          (push (cons (+ p djos-constants:+lfb-header-bytes+) size) frames)
          (setf p (+ p djos-constants:+lfb-header-bytes+ size))))
      (setf frames (nreverse frames))
      (unless (and frames (string= "DJOSCORE" (map 'string #'code-char (subseq image (car (first frames)) (+ (car (first frames)) 8)))))
        (error "Not a DJOS image."))
      frames)))

(defun image-kernel (image)
  "The EFI file of the kernel the image octets IMAGE carries: the last frame of a version 3 image
(D68).  A version 2 image carries none: an error."
  (let* ((frames (image-frames image))
         (header (car (first frames)))
         (version (djos-disk-image::get-integer image (+ header 8) 8)))
    (unless (= version 3)
      (error "A version ~D image carries no kernel; save it again under a listener kernel." version))
    (let ((kernel (subseq image (car (car (last frames))) (+ (car (car (last frames))) (cdr (car (last frames)))))))
      (unless (and (= (aref kernel 0) (char-code #\M)) (= (aref kernel 1) (char-code #\Z)))
        (error "The image's last frame is not an EFI file."))
      kernel)))

(defun build-image-disk! (image directory &key (name "djos-image"))
  "Writes DIRECTORY/NAME.img and DIRECTORY/NAME.vhdx, an image-only disk: its FAT32 volume holds only
\\EFI\\BOOT\\BOOTX64.EFI, the executable image of IMAGE under the kernel IMAGE carries (D99, D100).
That kernel finds the image in itself and boots it.  IMAGE is the image's octets or a pathname;
returns the two pathnames."
  (let* ((image (if (typep image '(vector (unsigned-byte 8)))
                    image
                    (with-open-file (in image :element-type '(unsigned-byte 8))
                      (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8))))
                        (read-sequence b in)
                        b))))
         (executable (executable-image (image-kernel image) image))
         (directory (uiop:ensure-directory-pathname directory))
         (raw (merge-pathnames (format nil "~A.img" name) directory))
         (vhdx (merge-pathnames (format nil "~A.vhdx" name) directory))
         ;; the files, their directories and FAT32's overhead, and at least FAT32's smallest volume
         (size-mib (max 64 (+ 16 (ceiling (* 11/10 (length executable)) (* 1024 1024)))))
         (disk (djos-disk-image:make-disk-image (list (cons "EFI/BOOT/BOOTX64.EFI" executable))
                                                :size-mib size-mib)))
    (ensure-directories-exist raw)
    (with-open-file (out raw :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence disk out))
    (djos-disk-image:write-vhdx vhdx disk)
    (values raw vhdx)))

;;; ---- a genesis disk that checks StorVSC under Hyper-V (test-hyperv-genesis.ps1; D53)

(defparameter *hyperv-check-script*
  "(cold-boot)
(load-warm-modules)
(handler-case
    (progn
      (let ((ds (block-devices)))
        (format t \"~&CHECK DEVICES ~D~%\" (length ds))
        (dolist (d ds) (format t \"~&CHECK DEVICE ~A ~D~%\" (block-device/name d) (block-device/sectors d))))
      ;; the scratch disk, 32 MiB: raw writes across request boundaries, a flush, reads
      (let ((d (find 65536 (block-devices) :key #'block-device/sectors)))
        (format t \"~&CHECK SCRATCH ~:[NONE~;FOUND~]~%\" d)
        (when d
          (let ((w (make-array (* 300 512) :element-type '(unsigned-byte 8))))
            (dotimes (k (length w)) (setf (aref w k) (mod (* k 7) 256)))
            (format t \"~&CHECK WROTE ~D~%\" (block-write d 100 w))
            (format t \"~&CHECK FLUSH ~S~%\" (block-flush d))
            (format t \"~&CHECK READ-BACK ~:[BAD~;OK~]~%\" (equalp (block-read d 100 300) w)))))
      (format t \"~&CHECK MOUNTED ~S~%\" (djos-system::mount-disks))
      (format t \"~&CHECK FROM-WINDOWS ~S~%\" (with-open-file (s \"/data/from-windows.txt\") (read-line s)))
      (with-open-file (s \"/data/from-storvsc.txt\" :direction :output :if-exists :supersede)
        (write-line \"written over StorVSC\" s))
      (format t \"~&CHECK READ-FILE ~S~%\" (with-open-file (s \"/data/from-storvsc.txt\") (read-line s)))
      (djos-system::unmount)
      (format t \"~&CHECK DONE~%\"))
  (error (e) (format t \"~&CHECK ERROR ~A~%\" e)))
"
  "The script of the Hyper-V check disk: the block devices (StorVSC), raw I/O on the 32 MiB scratch
disk, then the data volume at /data/ (a file Windows wrote, one DJOS writes).")

(defun build-hyperv-check-disk! (directory)
  "Writes DIRECTORY/djos-hyperv-check.{img,vhdx}, a genesis disk that runs *HYPERV-CHECK-SCRIPT* and
ends the boot (test-hyperv-genesis.ps1)."
  (build-genesis-disk! directory :name "djos-hyperv-check" :selfhost *hyperv-check-script*))
