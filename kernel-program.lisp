;;; -*- mode: lisp; -*-
;;;; The kernel: KERNEL-PROGRAM, which assembles the kernel from the routines of the other kernel files, and BUILD-KERNEL!.
;;;; Part of the kernel begun in kernel.lisp.

(in-package "DJOS-KERNEL")

(defun char16-bytes (string)
  "The bytes of STRING as UEFI CHAR16 (UCS-2 little-endian), without the terminator."
  (mappend (lambda (c) (list (char-code c) 0)) (coerce string 'list)))

(defun kernel-program (&key bundle warm console (stack-bytes (* 16 1024 1024))
                         (dma-pool-bytes +dma-pool-bytes+) (interrupts t) image-file
                         &aux (large-pool (>= dma-pool-bytes djos-constants:+static-base+))
                              (nursery-base (+ djos-constants:+arena-base+
                                               (if large-pool (* +large-page-bytes+ (ceiling dma-pool-bytes +large-page-bytes+)) 0))))
  "The LAP program for the kernel.  BUNDLE (bytes in the format of FASL.md 11) is required: the
bundle embedded in the kernel, whose members are linked in order and the entry of the last one
called with the fixnum 0 (CLC's genesis unit, or a test's runtime unit).  With WARM :ESP the UEFI
stage reads \\warm.bundle from the boot volume into loader-data pages before ExitBootServices and
records it in the boot information block (*BOOT-INFO*); the kernel calls no warm entry itself: the
genesis unit loads it (D43).  With CONSOLE the kernel is the bootable OS image: before
ExitBootServices it records the GOP framebuffer; afterwards the console stack of CONSOLE-ROUTINES
(UART if present, framebuffer text grid; the i8042 probe for the runtime's input) replaces the bare
serial port.  Lisp runs on a boot-heap stack of STACK-BYTES above an unmapped 2 MiB guard.  DMA-POOL-BYTES is the size of the DMA pool (where
DMA-ALLOCATE also places code linked at run time).  With INTERRUPTS (the default) the kernel enables
the local APIC and its 1000 Hz timer and sets RFLAGS.IF before calling into Lisp (:INTERRUPT-SETUP).
With IMAGE-FILE (a path such as \"\\djos.core\") and WARM :ESP the UEFI stage also stages the first
copy of that file it finds on any volume (IMAGE-SEARCH-ROUTINE, D67), which genesis boots if it can."
  (unless bundle
    (error "No BUNDLE for the kernel (D97: CLC builds every kernel's bundle)."))
  (unless (member warm '(nil :esp))
    (error "WARM must be NIL or :ESP, not ~S." warm))
  (when (and image-file (not (eq warm :esp)))
    (error "An IMAGE-FILE is staged beside an :ESP warm bundle; WARM is ~S." warm))
  (when (>= nursery-base #x70000000)
    (error "DMA pool exceeds the boot linker's REL32 range."))
  (multiple-value-bind (link-code link-data) (boot-link bundle)
    `(,@(entry-routine console)
      ,@(boot-stamp :firmware-setup)
      ,@(when image-file (pe-core-routine))
      ,@(when (eq warm :esp) (append (esp-stage-routine image-file) (boot-stamp :stage-initrd)))
      ,@(when image-file (image-search-routine))
      ,@(when image-file (boot-stamp :find-file-image))
      ,@(when image-file (sls-image-routine))
      ,@(when image-file '((:label :pe-core-found)))
      ,@(when image-file (image-kernel-routine))
      ,@(boot-services-exit)
      ,@(boot-state-setup)
      ,@(memory-map-scan)
      ,@(arena-setup console large-pool nursery-base)
      ,@(static-objects-setup)
      ,@(generations-setup)
      ,@(first-thread-setup)
      ,@(boot-self-test)
      ,@(code-link-setup link-code)
      ,@(lisp-stack-setup stack-bytes dma-pool-bytes large-pool)
      ,@(scheduler-setup console interrupts)
      ,@(lisp-start)
      ,@(cons-allocation-routines)
      ,@(collection-routines)
      ,@(collection-root-routines)
      ,@(collection-scan-routines)
      ,@(weak-pointer-routines)
      ,@(collection-end-routines)
      ,@(range-scan-routines)
      ,@(card-scan-routines)
      ,@(slot-scan-routines)
      ,@(ambiguous-root-routines)
      ,@(gc-evacuation-routines)
      ,@(heap-service-routines)
      ,@(fast-allocation-routines)
      ,@(locked-allocation-routines)
      ,@(large-allocation-routines)
      ,@(heap-exhaustion-routines)
      ,@(serial-routines console)
      ,@(mapping-routines)
      ,@(region-routines)
      ,@(driver-service-routines)
      ,@(reset-routines)
      ,@(loader-routines)
      ,@(image-routines)
      ,@(interrupt-routines)
      ,@(runlight-routines)
      ,@(thread-routines)
      ,@(firmware-data image-file)
      ,@(trap-routines)
      ,@(kernel-data bundle link-data))))

(defun build-kernel! (pathname &rest arguments)
  "Writes the UEFI application to PATHNAME."
  (funcall (find-symbol "ASSEMBLE-PE-EXECUTABLE" "LAP")
           (apply #'kernel-program arguments) '() pathname
           :entry :efi-main :subsystem :efi-application))


