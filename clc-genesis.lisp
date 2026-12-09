;;; -*- mode: lisp; -*-
;;; The genesis disk (COLD.md 6.9, DECISIONS.md D43): a boot disk that needs nothing from the host
;;; once it is written.  Its ESP holds the kernel, which carries only the genesis unit, and
;;; \warm.bundle, an initrd of the warm runtime modules, the compiler's source, the stage-0 compiler
;;; and a last unit that starts the listener.  At boot genesis links the runtime and the compiler
;;; from the initrd and the listener reads forms typed on COM1, or on the keyboard: the listener disk's
;;; kernel has the console (framebuffer, PS/2, and the Hyper-V synthetic keyboard the listener opens,
;;; DRIVERS.md 7a).  djos-genesis.img (raw) and djos-genesis.vhdx (Hyper-V generation 2) are the same disk.

(in-package "DJOS-CLC-TEST")

(defparameter *genesis-dma-pool-bytes* (* 128 1024 1024)
  "The DMA pool of a genesis kernel that also loads the compiler: the runtime's and the compiler's
code, and room for code loaded at run time.")

(defparameter *listener-forms* '((djos-system::listener))
  "The last unit of the genesis disk: the listener on COM1.")

(defparameter *selfhost-forms* '((in-package "DJOS-CL-USER") (djos-system::%run-initrd-script "/src/selfhost.lisp"))
  "The last unit of the self-host disk: runs /src/selfhost.lisp (*FIXED-POINT-SCRIPT*) from the initrd.")

(defun genesis-disk-files (&key (final-forms *listener-forms*) (final-name "LISTENER") extra-files console)
  "The kernel (BOOTX64.EFI bytes) and the initrd of a genesis disk: the runtime modules, the
compiler's source, the stage-0 compiler, EXTRA-FILES ((name . contents) ...), then the unit of
FINAL-FORMS, /boot/zz-FINAL-NAME.fasl.  With CONSOLE the kernel has the console stack: output on the
framebuffer too, input from the PS/2 and Hyper-V keyboards as well as COM1."
  (multiple-value-bind (genesis modules) (split-runtime)
    (let* ((compiler (host-compiler-unit))
           (final (djos-clc::unit-object-bytes (cons '(djos-system::%compile-mode :normal :dump-macros t) final-forms)
                                               :name final-name))
           (initrd (initrd-bytes
                    (append (loop for (name . bytes) in modules
                                  collect (cons (format nil "/boot/~A.fasl" name) (fasl-bundle (list bytes))))
                            (list (cons "/src/compiler.lisp" (compiler-source-text))
                                  (cons "/warm/compiler.fasl" (fasl-bundle (list compiler))))
                            extra-files
                            (list (cons (format nil "/boot/zz-~(~A~).fasl" final-name) (fasl-bundle (list final)))))))
           (efi (merge-pathnames "djos-genesis-BOOTX64.EFI" (uiop:temporary-directory))))
      (djos-kernel::build-kernel! efi nil 0 :bundle (djos-cold::member-frame genesis 0) :warm :esp
                                            :dma-pool-bytes *genesis-dma-pool-bytes* :console console)
      (values (prog1 (with-open-file (in efi :element-type '(unsigned-byte 8))
                       (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
                         (read-sequence bytes in)
                         bytes))
                (ignore-errors (delete-file efi)))
              initrd))))

(defun build-genesis-disk! (directory &key (image-mib 64) (name "djos-genesis") selfhost)
  "Writes DIRECTORY/NAME.img and DIRECTORY/NAME.vhdx, a genesis disk; returns their pathnames.  The
disk ends in the listener; with SELFHOST, instead, in the fixed-point script (*FIXED-POINT-SCRIPT*,
as /src/selfhost.lisp), which runs with no input and ends the boot."
  (multiple-value-bind (kernel initrd)
      (if selfhost
          (genesis-disk-files :final-forms *selfhost-forms* :final-name "SELFHOST"
                              :extra-files (list (cons "/src/selfhost.lisp" *fixed-point-script*)))
          (genesis-disk-files :console t))
    (let* ((directory (uiop:ensure-directory-pathname directory))
           (image (merge-pathnames (format nil "~A.img" name) directory))
           (vhdx (merge-pathnames (format nil "~A.vhdx" name) directory))
           (disk (djos-disk-image:make-disk-image (list (cons "EFI/BOOT/BOOTX64.EFI" kernel)
                                                        (cons "warm.bundle" initrd))
                                                  :size-mib image-mib)))
      (ensure-directories-exist image)
      (with-open-file (out image :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
        (write-sequence disk out))
      (djos-disk-image:write-vhdx vhdx disk)
      (values image vhdx))))

;;; ---- talking to the listener over QEMU's serial port (TCP: file character devices take no input
;;; on Windows)

(defun listener-session (image lines &key (port 45893) (timeout 600) (memory 2048))
  "Boots the raw disk IMAGE in QEMU and sends LINES, one each time the listener prompts \"* \";
returns everything the guest wrote, up to the kernel's final message or TIMEOUT seconds."
  (require :sb-bsd-sockets)
  (let ((process (sb-ext:run-program
                  *qemu*
                  (list* "-machine" "q35" "-m" (princ-to-string memory) "-display" "none" "-no-reboot"
                         "-drive" (format nil "if=pflash,format=raw,readonly=on,file=~A" *firmware*)
                         "-drive" (format nil "file=~A,format=raw" (namestring image))
                         "-serial" (format nil "tcp:127.0.0.1:~D,server=on,wait=on" port)
                         (djos-kernel:qemu-accelerator-arguments))
                  :wait nil :output nil :error nil))
        (socket (make-instance (find-symbol "INET-SOCKET" "SB-BSD-SOCKETS") :type :stream :protocol :tcp))
        (text (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
    (unwind-protect
         (progn
           (loop repeat 80
                 do (handler-case
                        (progn (funcall (find-symbol "SOCKET-CONNECT" "SB-BSD-SOCKETS") socket #(127 0 0 1) port)
                               (return))
                      (error () (sleep 0.25))))
           (let ((stream (funcall (find-symbol "SOCKET-MAKE-STREAM" "SB-BSD-SOCKETS") socket
                                  :input t :output t :buffering :none :external-format :latin-1))
                 (deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
             (loop while (< (get-internal-real-time) deadline)
                   do (let ((c (read-char-no-hang stream nil :eof)))
                        (cond ((eq c :eof) (return))
                              ((null c) (sleep 0.02))
                              (t (vector-push-extend c text)
                                 (when (and (>= (length text) 3)
                                            (string= (format nil "~%* ") text :start2 (- (length text) 3))
                                            lines)
                                   (format stream "~A~C" (pop lines) #\Return)
                                   (finish-output stream))
                                 (when (or (search "DJOS: compiled code returned" text) (search "DJOS: genesis: " text :start2 (max 0 (- (length text) 200)))
                                           (search "halted" text) (search "CLC error" text))
                                   (when (search "returned" text) (return)))))))
             (ignore-errors (close stream))))
      (sb-ext:process-kill process 9)
      (sb-ext:process-wait process))
    (remove #\Return (coerce text 'simple-string))))

(in-suite clc-qemu)

(test genesis-disk-listener
  "The genesis disk boots on its own: genesis links the runtime and the compiler from the initrd on
the disk, and the listener reads, compiles (natively) and runs what is typed on COM1, which
interrupts through the I/O APIC."
  (let* ((directory (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory))
         (output (listener-session
                  image
                  '("(+ 1 2)"
                    "(defun sq (x) (* x x))"
                    "(sq 12)"
                    "(car 5)"
                    "(* 6 7)"
                    "(with-open-file (s \"/tmp/g.lisp\" :direction :output) (write-string \"(defun cube (x) (* x x x))\" s))"
                    "(compile-file \"/tmp/g.lisp\" :output-file \"/tmp/g.fasl\")"
                    "(fasload \"/tmp/g.fasl\")"
                    "(list (cube 3) (compiled-function-p #'cube) (package-name *package*))"
                    "(list :console-interrupts (plusp (djos-system::%interrupt-count djos-system::%*console-vector*)))"
                    "(quit)"))))
    (flet ((has (s) (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "DJOS: genesis: initrd of")
      (has "DJOS: fasloaded /boot/packages.fasl")
      (has "DJOS: fasloaded /boot/reader.fasl")
      (has "DJOS: fasloaded /warm/compiler.fasl")
      (has "DJOS listener:")
      (has (format nil "(+ 1 2)~%3"))
      (has (format nil "(sq 12)~%144"))
      (has ";; error:")
      (has (format nil "(* 6 7)~%42"))
      (has (format nil "~%(27 T \"COMMON-LISP-USER\")"))
      (has "(:CONSOLE-INTERRUPTS T)")      ; typed bytes arrive by the I/O APIC (D47)
      (has "DJOS: listener done")
      (has "DJOS: compiled code returned"))))

;;; ---- the self-host disk: no input at all

(defun boot-disk-unattended (image &key (timeout 3600) (memory 2048) (expect "DJOS: compiled code returned"))
  "Boots the raw disk IMAGE in QEMU with nothing attached but the disk and the serial port, written to
a file; returns the serial output once EXPECT (or a fatal message) shows up or TIMEOUT seconds pass."
  (let* ((serial (merge-pathnames (format nil "djos-unattended-~D.txt" (get-universal-time)) (uiop:temporary-directory)))
         (process (sb-ext:run-program
                   *qemu*
                   (list* "-machine" "q35" "-m" (princ-to-string memory) "-display" "none" "-no-reboot"
                          "-drive" (format nil "if=pflash,format=raw,readonly=on,file=~A" *firmware*)
                          "-drive" (format nil "file=~A,format=raw" (namestring image))
                          "-serial" (format nil "file:~A" (namestring serial))
                          (djos-kernel:qemu-accelerator-arguments))
                   :wait nil :output nil :error nil)))
    (unwind-protect
         (loop repeat (* 4 timeout)
               until (let ((s (read-file-string serial)))
                       (or (search expect s)
                           ;; a genesis failure; "initrd of" is the line every boot prints
                           (let ((p (search "DJOS: genesis: " s :from-end t)))
                             (and p (not (eql (search "initrd of " s :start2 p) (+ p 15)))))
                           (search "arena exhausted" s) (search "halted" s) (search "CLC error" s)))
               do (sleep 0.25))
      (sb-ext:process-kill process 9)
      (sb-ext:process-wait process))
    (sleep 0.3)
    (prog1 (remove #\Return (read-file-string serial))
      (ignore-errors (delete-file serial)))))

(in-suite clc-selfhost)

(test genesis-disk-fixed-point
  "The self-host disk, once written, needs nothing from the host: booted with no input, genesis loads
the runtime and the compiler from the disk, and the target compiles the compiler twice to the same
bytes."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))
                                     :name "djos-genesis-selfhost" :selfhost t))
         (output (boot-disk-unattended image :timeout 5400)))
    (is (search "DJOS: fasloaded /warm/compiler.fasl" output))
    (is (search "*** DJOS IS FULLY SELF-HOSTING ***" output) "~A" (subseq output (max 0 (- (length output) 3000))))))
