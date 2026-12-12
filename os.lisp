;;; -*- mode: lisp; -*-
;;; The bootable DJOS image: the console kernel (KERNEL-PROGRAM :CONSOLE) running *OS-PROGRAM*, an
;;; interactive Lisp top level, packaged as a GPT/FAT32 disk image that boots on UEFI machines and
;;; in QEMU (OVMF).  BUILD-OS! writes:
;;;
;;;   <dir>/esp/EFI/BOOT/BOOTX64.EFI   the boot kernel (also usable as a QEMU fat: directory)
;;;   <dir>/djos.img                   a raw disk image to boot in QEMU or write to a USB stick
;;;   <dir>/djos.vhdx                  the same disk as a VHDX, for a Hyper-V generation 2 VM
;;;
;;; *OS-PROGRAM* is written in the subset DJOS-COMPILER accepts; it reuses the evaluator, reader and
;;; printer of the package library (PACKAGES.LISP) and adds what makes it an OS session: a banner,
;;; multi-line input (a form may span lines until its parentheses balance), system commands bound in
;;; COMMON-LISP-USER, and power-off when the session ends.

(defpackage "DJOS-OS"
  (:use "COMMON-LISP")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT")
  (:export "*OS-PROGRAM*" "*OS-SESSION*" "COLD-STORAGE-PROGRAM" "PATHNAME-PROGRAM" "FASL-LOADER-PROGRAM" "BUILD-OS!" "BUILD-COLD-DISK!" "OS-EFI-BYTES" "*QEMU*" "*FIRMWARE*" "QEMU-ARGUMENTS"))

(in-package "DJOS-OS")

(defparameter *os-session*
  '((defun main (a)
      (progn (os-banner)
             (os-install-commands)
             (storage-install-commands)
             (fasl-install-commands)
             (storage-start)
             (os-repl)
             (storage-unmount)
             (write-line "DJOS: session ended, powering off")
             (reset-system 2)
             a))
    (defun os-banner ()
      (progn (terpri)
             (write-line "DJOS - a Lisp operating system")
             (write-line "Type Lisp forms at the prompt; a form may span several lines.")
             (write-line "(help) lists the system commands; quit or (shutdown) powers off.")
             (terpri)))
    (defun os-help ()
      (progn (write-line "System commands:")
             (write-line "  (help)       this list")
             (write-line "  (room)       heap usage by generation")
             (write-line "  (gc)         collect every generation; returns the collection count")
             (write-line "  (clear)      clear the screen")
             (write-line "  (reboot)     restart the machine")
             (write-line "  (shutdown)   power off; quit does the same")
             (write-line "Disks and the data volume (DATA-DISK.md):")
             (write-line "  (disks)                    block devices and their partitions")
             (write-line "  (dir [path])               list a directory of the data volume")
             (write-line "  (directory pattern)        the pathnames matching pattern, e.g. \"src/*.lisp\"")
             (write-line "  (probe-file path), (truename path)   a file's pathname as stored")
             (write-line "A path is a string or a pathname, #P\"src/a.lisp\": parse-namestring, namestring,")
             (write-line "  make-pathname, merge-pathnames, pathname-name and the other accessors,")
             (write-line "  wild-pathname-p, pathname-match-p")
             (write-line "  (read-file path)           a file's text as a string")
             (write-line "  (write-file path string)   create or replace a file")
             (write-line "  (load path)                evaluate every form in a file")
             (write-line "  (load-fasl path)           load a compiled library, e.g. \"lib.fasl\"")
             (write-line "  (disk-save path)           save the whole heap as an image file")
             (write-line "  (disk-restore path)        go back to the state an image file holds")
             (write-line "  (delete-file path), (make-directory path), (delete-directory path),")
             (write-line "  (rename-file from to), (mount), (unmount)")
             (write-line "The evaluator knows defun, defmacro, defstruct, lambda, let, let*, cond, case,")
             (write-line "when, unless, and, or, dolist, dotimes, while, setq, setf, push, pop, quasiquote,")
             (write-line "ignore-errors and the list, string, vector and arithmetic functions.")
             nil))
    (defun os-command (name f) (fset (intern name (find-package "COMMON-LISP-USER")) f))
    (defun os-install-commands ()
      (progn (os-command "HELP" (lambda () (os-help)))
             (os-command "ROOM" (lambda () (os-room)))
             (os-command "GC" (lambda () (progn (gc 3) (gc-count))))
             (os-command "CLEAR" (lambda () (progn (write-char-code 12) nil)))
             (os-command "REBOOT" (lambda () (progn (storage-unmount) (reset-system 0))))
             (os-command "SHUTDOWN" (lambda () (progn (storage-unmount) (reset-system 2))))))
    (defun os-room ()
      (progn (dotimes (g 4)
               (write-string "  generation ")
               (write-fixnum g)
               (write-string ": ")
               (write-fixnum (generation-bytes g))
               (write-line " bytes"))
             (write-string "  collections so far: ")
             (write-fixnum (gc-count))
             (terpri)
             nil))
    ;; DEPTH plus the net parenthesis depth of the line S, ignoring strings, comments and #\( #\)
    (defun os-paren-depth (s depth)
      (let ((i 0) (n (string-length s)) (in-string nil) (c 0))
        (progn (while (< i n)
                 (setq c (schar s i))
                 (cond (in-string (cond ((= c 92) (setq i (+ i 1)))
                                        ((= c 34) (setq in-string nil))))
                       ((= c 34) (setq in-string t))
                       ((= c 59) (setq i n))
                       ((and (= c 35) (< (+ i 1) n) (= (schar s (+ i 1)) 92)) (setq i (+ i 2)))
                       ((= c 40) (setq depth (+ depth 1)))
                       ((= c 41) (setq depth (- depth 1))))
                 (setq i (+ i 1)))
               depth)))
    ;; one form's text: further lines are read while parentheses are open
    (defun os-read-text ()
      (let ((text (read-line)) (depth 0))
        (progn (setq depth (os-paren-depth text 0))
               (while (> depth 0)
                 (write-string "  ...> ")
                 (let ((more (read-line)))
                   (progn (setq depth (os-paren-depth more depth))
                          (setq text (string-append (string-append text " ") more)))))
               text)))
    ;; read, evaluate, print; a trap while reading or evaluating prints its message and the loop goes on
    (defun os-repl ()
      (let ((form nil) (line nil) (ok 0) (running t))
        (progn (while running
                 (write-string "DJOS> ")
                 (setq line (os-read-text))
                 (if (blank-line? line) nil
                     (progn (setq ok 0)
                            (if (= (guard-set) 0)
                                (progn (setq form (read-from-string line)) (guard-clear) (setq ok 1))
                                nil)
                            (if (= ok 0) nil
                                (if (eq form 'quit) (setq running nil)
                                    (if (= (guard-set) 0)
                                        (progn (prin1 (eval form)) (terpri) (guard-clear))
                                        nil))))))
               0))))
  "The DEFUNs of the OS session; the first, MAIN, is the entry the kernel calls.  *OS-PROGRAM*
(STORAGE.LISP) is this plus the storage stack.")

(defvar *os-program*)

(defun os-efi-bytes (&key (program *os-program*))
  "The boot kernel running PROGRAM, as the octets of a UEFI application.  The compiler's generated
names (labels and gensyms, which end up in the embedded COFF symbol table) start from fixed counters,
so the bytes do not depend on what the Lisp process compiled before (STRATEGY.md 6, reproducibility)."
  (let ((pathname (merge-pathnames "djos-os.efi" (uiop:temporary-directory)))
        (*gensym-counter* 1)
        (djos-compiler::*label-counter* 0))
    (unwind-protect
         (progn (djos-kernel:build-kernel! pathname program 0 :console t)
                (with-open-file (stream pathname :element-type '(unsigned-byte 8))
                  (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
                    (read-sequence bytes stream)
                    bytes)))
      (ignore-errors (delete-file pathname)))))

(defparameter *startup-script*
  (format nil "\\EFI\\BOOT\\BOOTX64.EFI~C~C" #\Return #\Newline)
  "STARTUP.NSH, for firmware that drops into the UEFI shell instead of booting the removable path.")

(defun build-os! (directory &key (program *os-program*) (image-mib 64))
  "Builds the OS under DIRECTORY (see the file header).  Returns the pathnames of the raw image, the
EFI application and the VHDX (the same disk, for Hyper-V generation 2 VMs)."
  (let* ((directory (uiop:ensure-directory-pathname directory))
         (efi (merge-pathnames "esp/EFI/BOOT/BOOTX64.EFI" directory))
         (image (merge-pathnames "djos.img" directory))
         (vhdx (merge-pathnames "djos.vhdx" directory))
         (bytes (os-efi-bytes :program program))
         (disk (djos-disk-image:make-disk-image
                (list (cons "EFI/BOOT/BOOTX64.EFI" bytes)
                      (cons "STARTUP.NSH" (map '(vector (unsigned-byte 8)) #'char-code *startup-script*)))
                :size-mib image-mib)))
    (ensure-directories-exist efi)
    (flet ((save (pathname octets)
             (with-open-file (stream pathname :direction :output :if-exists :supersede
                                              :element-type '(unsigned-byte 8))
               (write-sequence octets stream))))
      (save efi bytes)
      (save image disk))
    (djos-disk-image:write-vhdx vhdx disk)
    (values image efi vhdx)))

(defun build-cold-disk! (directory &key (image-mib 64))
  "Builds the cold image under DIRECTORY (DJOS-COLD:BUILD-COLD-IMAGE: the boot kernel with the cold
bundle linked in, and the warm bundle) and packages it as a boot disk, so the cold and warm boot run
outside QEMU too: <dir>/djos-cold.img and <dir>/djos-cold.vhdx (Hyper-V generation 2) hold
\\EFI\\BOOT\\BOOTX64.EFI and \\warm.bundle (a long name), which the UEFI stage stages before
ExitBootServices and COLD-FASLOAD loads once the cold load has finished (COLD.md 6.1, 6.5).  The
kernel has no console: its output goes to COM1.  Returns the pathnames of the raw image and the VHDX."
  (let* ((directory (uiop:ensure-directory-pathname directory))
         (built (djos-cold:build-cold-image directory))
         (image (merge-pathnames "djos-cold.img" directory))
         (vhdx (merge-pathnames "djos-cold.vhdx" directory))
         (kernel (with-open-file (stream (getf built :kernel) :element-type '(unsigned-byte 8))
                   (let ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8))))
                     (read-sequence octets stream)
                     octets)))
         (disk (djos-disk-image:make-disk-image
                (list* (cons "EFI/BOOT/BOOTX64.EFI" kernel)
                       (cons "STARTUP.NSH" (map '(vector (unsigned-byte 8)) #'char-code *startup-script*))
                       (when (getf built :warm-bundle)
                         (list (cons "warm.bundle" (getf built :warm-bundle)))))
                :size-mib image-mib)))
    (with-open-file (stream image :direction :output :if-exists :supersede
                                  :element-type '(unsigned-byte 8))
      (write-sequence disk stream))
    (djos-disk-image:write-vhdx vhdx disk)
    (values image vhdx)))

;;; Running it under QEMU (STRATEGY.md 6): the defaults are the Windows QEMU installation the
;;; kernel tests use; RUN-QEMU.PS1 and RUN-QEMU.SH do the same from the shell.

(defparameter *qemu* "C:/Program Files/qemu/qemu-system-x86_64.exe")
(defparameter *firmware* "C:/Program Files/qemu/share/edk2-x86_64-code.fd")
(defparameter *firmware-vars* "C:/Program Files/qemu/share/edk2-i386-vars.fd"
  "The empty variable store that goes with *FIRMWARE* (QEMU's 60-edk2-x86_64.json pairs them).")

(defun firmware-vars-for (data-disk)
  "A writable OVMF variable store beside DATA-DISK, copied from *FIRMWARE-VARS* if it is missing.
Without one, OVMF emulates its variables in a file NvVars on the first FAT volume it finds, which
is the data volume when one is attached (DATA-DISK.md 5)."
  (let ((vars (make-pathname :name (format nil "~A-ovmf-vars" (pathname-name data-disk)) :type "fd"
                             :defaults data-disk)))
    (unless (probe-file vars) (uiop:copy-file *firmware-vars* vars))
    vars))

(defun disk-format (pathname) (if (equalp (pathname-type pathname) "vhdx") "vhdx" "raw"))

(defun qemu-arguments (image &key (memory-mib 1024) (display t) (serial "stdio") monitor (machine "q35")
                                  data-disk)
  "QEMU arguments that boot IMAGE (raw, or VHDX if its type is vhdx) on MACHINE with OVMF; SERIAL
and MONITOR are QEMU chardev specifications (NIL omits them).  \"q35,i8042=off\" is a machine
without a PS/2 controller, like a Hyper-V generation 2 VM.  DATA-DISK, a raw or VHDX disk, is
attached as a modern-only virtio-blk device (DATA-DISK.md 5).  The real-time clock runs on local
time, as Windows and Hyper-V keep it, so file times agree with Windows (DATA-DISK.md 6.7)."
  (append (list "-machine" machine "-m" (princ-to-string memory-mib) "-no-reboot" "-rtc" "base=localtime"
                "-drive" (format nil "if=pflash,format=raw,readonly=on,file=~A" *firmware*)
                "-drive" (format nil "file=~A,format=~A" (namestring image) (disk-format image)))
          (when data-disk
            (list "-drive" (format nil "if=pflash,format=raw,file=~A" (namestring (firmware-vars-for data-disk)))
                  "-drive" (format nil "file=~A,format=~A,if=none,id=data" (namestring data-disk)
                                   (disk-format data-disk))
                  "-device" "virtio-blk-pci,drive=data,disable-legacy=on"))
          (djos-kernel:qemu-accelerator-arguments)
          (unless display (list "-display" "none"))
          (when serial (list "-serial" serial))
          (when monitor (list "-monitor" monitor))))
