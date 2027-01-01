;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; The DJOS kernel: a position-independent UEFI application written in LAP.  This file has the package, the QEMU
;;; settings of the host's launches and the first routines; KERNEL-PROGRAM (kernel-program.lisp) assembles them all.

(defpackage "DJOS-KERNEL"
  (:use "COMMON-LISP")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT")
  (:import-from "DJOS-SYSTEM" "%FX+" "%FX-" "%FX*" "%FX<" "%FX=" "%FX-ASH" "%FX-AND"
                "%MEM-REF8" "%MEM-REF16" "%MEM-REF32" "%MEM-REF-WORD"
                "%MEM-SET8" "%MEM-SET16" "%MEM-SET32" "%MEM-SET-WORD" "%MEM-U64<")
  (:import-from "DJOS-KERNEL-SYS" "MAP-PAGE-TABLE-LEVELS" "ENSURE-PAGE-DIRECTORY-ENTRY"
                "SAVE-FRAME-REGISTERS" "RESTORE-FRAME-REGISTERS")
  (:import-from "DJOS-CONSTANTS" "STATIC-ADDRESS" "STATIC-ROOT-ADDRESS"
                "+HW-PAGE-SHIFT+" "+HW-PAGE-BYTES+" "+HW-PAGE-MASK+"
                "+PT-ENTRIES+" "+LARGE-PAGE-BYTES+" "+LARGE-PAGE-MASK+"
                "+LARGE-PAGE-SHIFT+" "+PDPT-SHIFT+"
                "+GC-COUNT-OFFSET+" "+GC-UNIT+" "+STATIC-ROOT-COUNT+" "+CARD-SHIFT+" "+CARD-BYTES+"
                "+LFB-MAGIC+" "+LFB-LENGTH+" "+LFB-CRC+" "+LFB-HEADER-BYTES+"
                "+BOOT-MEMBER-BYTES+" "+IMAGE-HEADER-BYTES+" "+IMAGE-MEMBER-BYTES+"
                "CONSOLE-OFFSET" "+CELL-WIDTH+" "+CELL-HEIGHT+" "+CELL-BYTES+" "INTERRUPT-OFFSET" "CPU-OFFSET" "THREAD-OFFSET" "*FRAME-FIELDS*" "FRAME-OFFSET"
                "+FRAME-SYSTEM-CALL+" "+FRAME-EXCEPTION+" "+FRAME-SIGNAL+"
                "+FRAME-BYTES+" "+CPU-BLOCK-BYTES+" "+DEVICE-COUNTERS-OFFSET+"
                "+DEVICE-VECTOR-START+" "+DEVICE-VECTOR-END+" "+PTE-FRAME-MASK+"
                "+THREAD-BLOCK-BYTES+" "+THREAD-RUNNING+" "+THREAD-BLOCKED+" "+THREAD-DEAD+" "+USER-FXSAVE-BYTES+" "+USER-XSAVE-BYTES+" "+XSAVE-HEADER-OFFSET+" "+AVX-STATE-OFFSET+" "+AVX-STATE-BYTES+" "+XSTATE-AVX+" "+XSTATE-AVX-512+" "+USER-AREA-BYTES+" "+VALUES-OFFSET+" "+VALUES-SLOTS+" "+TLS-START+" "+TLS-SLOTS+"
                "*KEYBOARD-LAYOUTS*")
  (:export "KERNEL-PROGRAM" "BUILD-KERNEL!" "BUILD-DIRECT-LOADER!"
           "*QEMU-ACCELERATOR*" "QEMU-ACCELERATOR-ARGUMENTS"))

(in-package "DJOS-KERNEL")

(defvar *qemu-accelerator*
  ;; the target (M7, which builds the kernel too) has no QEMU and no environment
  (let ((name #-djos (uiop:getenv "DJOS_QEMU_ACCEL") #+djos nil))
    (if (and name (plusp (length name)))
        (intern (string-upcase name) "KEYWORD")
        #+win32 :whpx #-win32 :tcg))
  "The QEMU accelerator every host-side QEMU launch uses: :WHPX (Windows Hypervisor Platform, the
default on Windows; it needs the Windows feature HypervisorPlatform), :TCG (QEMU's emulator, the default elsewhere), :KVM or :HVF.  The
environment variable DJOS_QEMU_ACCEL sets it at load; run-tests.lisp's --accel NAME too.")

(defun qemu-accelerator-arguments ()
  "The QEMU arguments that select *QEMU-ACCELERATOR*."
  (list "-accel" (string-downcase (symbol-name *qemu-accelerator*))))

(defvar *qemu-port-offset*
  (let ((offset #-djos (uiop:getenv "DJOS_QEMU_PORT_OFFSET") #+djos nil))
    (if (and offset (plusp (length offset))) (parse-integer offset) 0))
  "Added to every fixed TCP port the QEMU tests give QEMU's serial line and monitor, so that test
runs side by side (run-tests.lisp's children, which set DJOS_QEMU_PORT_OFFSET) do not collide.")

(defun qemu-port (port)
  "PORT, one of the QEMU tests' fixed ports, moved by *QEMU-PORT-OFFSET*."
  (+ port *qemu-port-offset*))


(lap:deflapmacro uart-write (port value)
  `((mov :dx ,port) (mov :al ,value)
    ,@(djos-sysraw:intrinsic-template :outb)))

;;; Before ExitBootServices there is no console block, even on a console build.
(lap:deflapmacro uart-message (label)
  `((lea :rsi (@ ,label)) (call :uart-puts)))

(lap:deflapmacro serial-message (label)
  `((lea :rsi (@ ,label)) (call :serial-puts)))

(lap:deflapmacro serial-decimal (suffix)
  `((call :serial-put-decimal) (serial-message ,suffix)))

(lap:deflapmacro read-tsc ()
  '((rdtsc) (shl :rdx 32) (or :rax :rdx)))

;;; Reloads CR3, which drops this CPU's TLB entries but for the global ones.
(lap:deflapmacro flush-tlb (scratch)
  `((mov ,scratch :cr3) (mov :cr3 ,scratch)))

;;; Writes the local APIC's EOI register; clobbers EAX and ECX.
(lap:deflapmacro end-of-interrupt ()
  '((mov :ecx #xB0) (xor :eax :eax) (call :lapic-write)))

;;; The size of a heap object whose length, untagged, is in REGISTER: header, length and data, a multiple of 16 bytes.
(lap:deflapmacro word-object-bytes (register)
  `((add ,register 3) (and ,register -2) (shl ,register 3)))

;;; The same for strings, which end in a zero byte, and octet vectors.
(lap:deflapmacro byte-object-bytes (register)
  `((add ,register 16) (and ,register -16) (add ,register 16)))

(defun crlf (string)
  "STRING followed by a carriage return and a line feed."
  (concatenate 'string string (string (code-char 13)) (string (code-char 10))))

(defun mappend (function &rest lists)
  "The lists FUNCTION returns for the elements of LISTS (as MAPCAR), appended: every one copied but
the last, so FUNCTION may return constant or backquoted structure."
  (fold-right #'append (apply #'mapcar function lists) '()))

(defun integer-range (start end &optional (step 1))
  "The integers from START below END, STEP apart."
  (do ((i start (+ i step))
       (integers '() (cons i integers)))
      ((>= i end) (nreverse integers))))

;;; The console block (DRIVERS.md 4-7, HAL.md 9): static-space state of the console stack.  It is
;;; zeroed right after ExitBootServices in every build (the runtime-services pointer lives here too);
;;; the sinks and the cooked line discipline are enabled only by KERNEL-PROGRAM's :CONSOLE.
(defparameter *console* (static-address :console)
  "Address of the console block.")

(defconstant +console-uart+ 1
  "Console flag set when the COM1 probe finds a UART usable for serial input and output.")
(defconstant +console-framebuffer+ 2
  "Console flag indicating that the GOP framebuffer address and pixel geometry are available.")
(defconstant +console-keyboard+ 4
  "Console flag indicating that the i8042 probe succeeded and the runtime can poll PS/2 input.")
(defconstant +console-text+ 8
  "Select text-console output rather than raw serial output. Test +CONSOLE-FRAMEBUFFER+
separately before drawing glyphs.")

(defun console (field)
  "Absolute memory operand for FIELD of the console block."
  `(@ ,(+ *console* (console-offset field))))

(defun console-address (field)
  "The address of FIELD of the console block."
  (+ *console* (console-offset field)))

(defconstant +uart-burst-bytes+ 15
  "The characters sent after one look at the transmitter.  A 16550A's FIFO holds 16, but Hyper-V's COM1 loses the last of 16.")

(defun serial-routines (&optional console)
  "Boot and emergency COM1 output. :UART-PUTS works before the console block exists."
  `((:def com1 #x3F8)
    (:def uart-data com1)
    (:def uart-interrupt-enable (+ com1 1))
    (:def uart-fifo-control (+ com1 2))
    (:def uart-line-control (+ com1 3))
    (:def uart-line-status (+ com1 5))
    (:def uart-scratch (+ com1 7))
    ;; DLAB selects the divisor latch at the data and interrupt-enable ports.
    (:def uart-divisor-low uart-data)
    (:def uart-divisor-high uart-interrupt-enable)
    (:label :serial-init)
    (uart-write uart-interrupt-enable 0)
    (uart-write uart-line-control #x80)  ; DLAB on
    (uart-write uart-divisor-low 1)      ; 115200 baud
    (uart-write uart-divisor-high 0)
    (uart-write uart-line-control 3)     ; 8N1
    (uart-write uart-fifo-control #xC7)
    (ret)
    ;; AL = character
    (:label :serial-putc)
    ,@(when console
        `((test :byte ,(console :flags) ,+console-uart+)
          (je :serial-skip)
          (cmp :al 10)
          (jne :serial-send)
          (cmp :byte ,(console :last-output) 13)
          (je :serial-send)
          (mov :al 13)
          (call :uart-putc)
          (mov :al 10)
          (:label :serial-send)
          (mov ,(console :last-output) :al)))
    (jmp :uart-putc)
    (:label :serial-skip)
    (ret)
    ;; RSI = address of a NUL-terminated string, written to the UART only
    (:label :uart-puts)
    (or :rcx -1)
    (:label :uart-puts-length)
    (add :rcx 1)
    (cmp :byte (@ (+ :rsi :rcx)) 0)
    (jne :uart-puts-length)
    ;; UART-SEND (export GENERIC-UART-SEND): RCX bytes at RSI, which ends behind them; clobbers RAX, RCX and RDX.  In a
    ;; virtual machine each access to a port takes some 20 us, so a transmitter with a FIFO gets a burst after one look at
    ;; it, and in one instruction (D238).  It must be empty, LSR bit 6: with bit 5, the holding register's, Hyper-V's COM1
    ;; now and then loses a character.  The wait is bounded as :UART-PUTC's is.
    (:label :uart-send)
    (push :r8)
    (cld)
    (:label :uart-send-next)
    (test :rcx :rcx)
    (je :uart-send-done)
    (mov :r8d 100000)
    (:label :uart-send-wait)
    (mov :dx uart-line-status)
    ,@(djos-sysraw:intrinsic-template :inb)
    (test :al #x40)
    (jne :uart-send-ready)
    (sub :r8d 1)
    (jne :uart-send-wait)
    (:label :uart-send-ready)
    (mov :dx uart-fifo-control)          ; read, it is the interrupt identification: bits 6 and 7 say that the FIFO works
    ,@(djos-sysraw:intrinsic-template :inb)
    (and :eax #xC0)
    (cmp :eax #xC0)
    (mov :eax 1)
    (jne :uart-send-count)
    (mov :eax ,+uart-burst-bytes+)
    (:label :uart-send-count)
    (cmp :rax :rcx)
    (jbe :uart-send-burst)
    (mov :rax :rcx)
    (:label :uart-send-burst)
    (sub :rcx :rax)
    (mov :r8 :rcx)
    (mov :rcx :rax)
    (mov :dx uart-data)
    (:data :byte #xF3 #x6E)              ; rep outsb
    (mov :rcx :r8)
    (jmp :uart-send-next)
    (:label :uart-send-done)
    (pop :r8)
    (ret)
    ;; AL = character, kept; clobbers CL and DX
    ;; The wait for an empty transmitter is bounded (about a tenth of a second of port reads), so a
    ;; UART that never becomes ready, or a virtual one with nothing attached, slows output down but
    ;; cannot hang the kernel.
    (:label :uart-putc)
    (mov :cl :al)
    (push :r8)
    (mov :r8d 100000)
    (:label :serial-wait)
    (mov :dx uart-line-status)
    ,@(djos-sysraw:intrinsic-template :inb)
    (test :al #x20)
    (jne :serial-ready)
    (sub :r8d 1)
    (jne :serial-wait)
    (:label :serial-ready)
    (pop :r8)
    (mov :dx uart-data)
    (mov :al :cl)
    ,@(djos-sysraw:intrinsic-template :outb)
    (ret)
    ;; RSI = address of a NUL-terminated string that has a CR before each LF
    (:label :serial-puts)
    ,@(when console
        `((test :byte ,(console :flags) ,+console-uart+)
          (je :serial-skip)
          (cmp :byte (@ :rsi) 0)
          (je :serial-skip)))
    (call :uart-puts)
    ,@(when console
        `((mov :al (@ (- :rsi 1)))
          (mov ,(console :last-output) :al)))
    (ret)
    ;; RAX = non-negative integer, printed in decimal
    (:label :serial-put-decimal)
    (mov :rbx 10)
    (xor :r8d :r8d)
    (:label :decimal-divide)
    (xor :edx :edx)
    (div :rbx)
    (add :dl 48)
    (movzx :edx :dl)
    (push :rdx)
    (inc :r8)
    (test :rax :rax)
    (jne :decimal-divide)
    (:label :decimal-print)
    (pop :rax)
    (call :serial-putc)
    (dec :r8)
    (jne :decimal-print)
    (ret)
    ;; RAX printed as 16 hexadecimal digits; keeps RBX
    (:label :serial-put-hex)
    (mov :r8d 16)
    (:label :hex-digit)
    (rol :rax 4)
    (push :rax)
    (and :eax 15)
    (add :eax 48)
    (cmp :eax 58)
    (jb :hex-print)
    (add :eax 39)
    (:label :hex-print)
    (push :r8)
    (call :serial-putc)
    (pop :r8)
    (pop :rax)
    (dec :r8d)
    (jne :hex-digit)
    (ret)))

(defconstant +high-regions+ 8
  "D90: the most conventional regions the frame pool takes chunks from: above 4 GiB first, then
(D118) those below it outside the boot heap's and the arena's regions, where thread areas also go.")

(defconstant +boot-heap-reserve-bytes+ (* 10 1024 1024)
  "D118: the boot heap kept after the DMA pool, besides the Lisp stack: its 2 MiB guard, the per-CPU
page (2 MiB and a little) and the alignment of each to 2 MiB.")

(defconstant +high-map-limit+ #x8000000000
  "D90: memory is identity-mapped below this (PML4 slot 0, 512 GiB, which slot 65 aliases).")

(defun record-high-region (limit end next)
  "LAP that records the memory from RAX to RCX, cut off at LIMIT, in :HIGH-REGIONS; it goes to NEXT if there is none or the
table is full.  END is a label of its own.  Clobbers RDX."
  `((mov :rdx ,limit)
    (cmp :rcx :rdx)
    (jbe ,end)
    (mov :rcx :rdx)
    (:label ,end)
    (cmp :rax :rcx)
    (jae ,next)
    (mov :rdx ,(interrupt-field :high-count))
    (cmp :rdx ,+high-regions+)
    (jae ,next)
    (add :qword ,(interrupt-field :high-count) 1)
    (shl :rdx ,djos-constants:+region-entry-shift+)
    (add :rdx ,(interrupt-address :high-regions))
    (mov (@ :rdx) :rax)
    (mov (@ (+ :rdx ,djos-constants:+region-end+)) :rcx)
    (mov :qword (@ (+ :rdx ,djos-constants:+region-counts+)) 0)
    (mov (@ (+ :rdx ,djos-constants:+region-next+)) :rax)))

(defun page-table-setup ()
  "Builds DJOS's own page tables in the boot heap and loads CR3.  Everything is identity-mapped with
2 MiB pages by :MAP-RANGE: physical 0-4 GiB, the 2 MiB pages around the kernel image and the stack
(firmware may load them anywhere), the UEFI runtime-services regions of the memory map (memory types
5 and 6, for ResetSystem) and the framebuffer (which can sit above 4 GiB on real hardware).  The
first 512 GiB are also mapped at +PHYS-MAP-BASE+ (D33): its PML4 entry aliases the identity PDPT.
Expects the frame of KERNEL-PROGRAM at RSP (memory map size at +#x28, descriptor size at +#x38, the
map at +#x100).  R8 = PML4."
  (let ((physmap-slot (ash djos-constants:+phys-map-base+ -39)))
    `((add :r15 ,+hw-page-mask+)
      (and :r15 ,(- +hw-page-bytes+))
      (mov :r8 :r15)
      (mov :rdi :r8)
      (mov :ecx ,+pt-entries+)
      (mov :rax 0)
      ,@(djos-sysraw:intrinsic-template :fill-words)
      (add :r15 ,+hw-page-bytes+)
      (mov :rax 0)
      (mov :rcx #x100000000)
      (call :map-range)
      (lea :rax (@ :efi-main))
      (lea :rcx (@ (+ :rax #x400000)))
      (sub :rax ,+large-page-bytes+)
      (jae :map-image)
      (xor :eax :eax)
      (:label :map-image)
      (call :map-range)
      (mov :rax :rsp)
      (lea :rcx (@ (+ :rax ,+large-page-bytes+)))
      (sub :rax ,+large-page-bytes+)
      (jae :map-stack)
      (xor :eax :eax)
      (:label :map-stack)
      (call :map-range)
      ;; the staged image ([RSP+#xB8] length, [RSP+#xC0] address): a section of the kernel's own file
      ;; may lie anywhere the firmware loaded it (D100)
      (mov :rax (@ (+ :rsp #xC0)))
      (mov :rcx (@ (+ :rsp #xB8)))
      (test :rcx :rcx)
      (je :map-image-done)
      (add :rcx :rax)
      (call :map-range)
      (:label :map-image-done)
      (lea :rsi (@ (+ :rsp #x100)))
      (xor :r9d :r9d)
      (mov :qword ,(interrupt-field :high-count) 0)
      (:label :map-runtime-loop)
      (mov :eax (@ (+ :rsi :r9)))
      (cmp :eax 7)
      (je :map-high)
      (cmp :eax 5)
      (je :map-runtime)
      (cmp :eax 6)
      (jne :map-runtime-next)
      (:label :map-runtime)
      (mov :rax (@ (+ :rsi :r9 8)))
      (mov :rcx (@ (+ :rsi :r9 24)))
      (shl :rcx ,+hw-page-shift+)
      (add :rcx :rax)
      (call :map-range)
      (jmp :map-runtime-next)
      ;; D90: conventional memory above 4 GiB (below +HIGH-MAP-LIMIT+, whole 2 MiB pages), up to
      ;; +HIGH-REGIONS+ regions: identity-mapped and recorded for the frame pool
      (:label :map-high)
      (mov :rax (@ (+ :rsi :r9 8)))
      (mov :rcx (@ (+ :rsi :r9 24)))
      (shl :rcx ,+hw-page-shift+)
      (add :rcx :rax)
      (add :rax ,+large-page-mask+)
      (and :rax ,(- +large-page-bytes+))
      (and :rcx ,(- +large-page-bytes+))
      (mov :rdx #x100000000)
      (cmp :rax :rdx)
      (jae :map-high-start)
      (mov :rax :rdx)
      (:label :map-high-start)
      ,@(record-high-region +high-map-limit+ :map-high-end :map-runtime-next)
      (call :map-range)
      (:label :map-runtime-next)
      (add :r9 (@ (+ :rsp #x38)))
      (cmp :r9 (@ (+ :rsp #x28)))
      (jb :map-runtime-loop)
      ;; D118: then the conventional memory below 4 GiB that is neither the boot heap's region (it
      ;; holds R15) nor the arena's (it holds static space), whole 2 MiB pages, after those above
      ;; 4 GiB: already identity-mapped, recorded for the frame pool and for thread areas (Hyper-V
      ;; puts tens of MiB below the region the boot heap starts in)
      (xor :r9d :r9d)
      (:label :map-low-loop)
      (cmp :dword (@ (+ :rsi :r9)) 7)
      (jne :map-low-next)
      (mov :rax (@ (+ :rsi :r9 8)))
      (mov :rcx (@ (+ :rsi :r9 24)))
      (shl :rcx ,+hw-page-shift+)
      (add :rcx :rax)
      (cmp :r15 :rax)
      (jb :map-low-not-heap)
      (cmp :r15 :rcx)
      (jb :map-low-next)
      (:label :map-low-not-heap)
      (mov :rdx ,djos-constants:+static-base+)
      (cmp :rdx :rax)
      (jb :map-low-not-arena)
      (cmp :rdx :rcx)
      (jb :map-low-next)
      (:label :map-low-not-arena)
      (add :rax ,+large-page-mask+)
      (and :rax ,(- +large-page-bytes+))
      (and :rcx ,(- +large-page-bytes+))
      ,@(record-high-region #x100000000 :map-low-end :map-low-next)
      (:label :map-low-next)
      (add :r9 (@ (+ :rsp #x38)))
      (cmp :r9 (@ (+ :rsp #x28)))
      (jb :map-low-loop)
      (test :byte ,(console :flags) ,+console-framebuffer+)
      (je :map-no-framebuffer)
      (mov :rax ,(console :fb-base))
      (mov :rcx ,(console :height))
      (mov :rdx ,(console :stride))
      (imul :rcx :rdx)
      (add :rcx :rax)
      (call :map-range)
      (:label :map-no-framebuffer)
      (mov :rax (@ :r8))
      (mov (@ (+ :r8 ,(* 8 physmap-slot))) :rax)
      (mov :cr3 :r8))))

(defun mapping-routines ()
  "Page-table helpers for PAGE-TABLE-SETUP and the boot stack guard."
  `(;; R8 = root, RAX = aligned physical base, RCX = aligned VA, R9 = bytes.
    ;; Advance both addresses past the last leaf; RDX and RSI are scratch.
    (:label :map-alias)
    (add :r9 :rcx)
    (:label :map-alias-next)
    (cmp :rcx :r9)
    (jae :map-alias-done)
    ,@(ensure-page-directory-entry :rcx)
    (lea :rdx (@ (+ :rax #x83)))
    (mov (@ :rsi) :rdx)
    (add :rax ,+large-page-bytes+)
    (add :rcx ,+large-page-bytes+)
    (jmp :map-alias-next)
    (:label :map-alias-done)
    (ret)
    ;; RAX = start, RCX = end: identity-maps every 2 MiB page that meets [start, end) in the
    ;; tables rooted at R8, taking zeroed table pages from the boot heap (R15).  Keeps registers.
    (:label :map-range)
    (push :rax)
    (push :rcx)
    (push :rdx)
    (push :rsi)
    (push :r9)
    (and :rax ,(- +large-page-bytes+))
    (mov :r9 :rcx)
    (:label :map-range-loop)
    (cmp :rax :r9)
    (jae :map-range-done)
    ,@(ensure-page-directory-entry :rax)
    (lea :rdx (@ (+ :rax #x83)))         ; present, writable, 2 MiB page
    (or :rdx ,(console :map-extra))      ; PCD and PWT for an uncached MMIO window
    (mov (@ :rsi) :rdx)
    (add :rax ,+large-page-bytes+)
    (jmp :map-range-loop)
    (:label :map-range-done)
    (pop :r9)
    (pop :rsi)
    (pop :rdx)
    (pop :rcx)
    (pop :rax)
    (ret)
    ;; RCX = an address: RAX = the address of the present 2 MiB page entry mapping it in the current
    ;; tables, else 0 (not mapped, a 1 GiB page or 4 KiB pages).  Clobbers RDX.
    (:label :identity-pde)
    (call :large-page-slot)
    (test :rax :rax)
    (je :identity-pde-none)
    (mov :rdx (@ :rax))
    (and :edx #x81)
    (cmp :edx #x81)
    (jne :identity-pde-none)
    (ret)
    (:label :large-page-slot)
    (mov :rax :cr3)
    (and :rax ,(- +hw-page-bytes+))
    ,@(map-page-table-levels
       (lambda (shift)
         `((add :rax :rdx)
           ,@(unless (= shift +large-page-shift+)
               `((mov :rax (@ :rax))
                 (test :eax 1)
                 (je :identity-pde-none)
                 ,@(when (= shift +pdpt-shift+)
                     '((test :eax #x80)
                       (jne :identity-pde-none)))
                 (and :rax ,(- +hw-page-bytes+))
                 (shl :rax 12)               ; the address bits only (no XD, no software bits)
                 (shr :rax 12)))))
       :rcx)
    (ret)
    (:label :identity-pde-none)
    (xor :eax :eax)
    (ret)
    ;; RSI = address of a PML4 or PDPT entry: RSI = the table it points to, made if absent
    (:label :table-entry-next)
    (mov :rdx (@ :rsi))
    (test :dl 1)
    (jne :table-entry-present)
    (push :rax)
    (push :rcx)
    (push :rdi)
    (add :r15 ,+hw-page-mask+)
    (and :r15 ,(- +hw-page-bytes+))
    (mov :rdi :r15)
    (mov :ecx ,+pt-entries+)
    (mov :rax 0)
    ,@(djos-sysraw:intrinsic-template :fill-words)
    (lea :rdx (@ (+ :r15 3)))
    (mov (@ :rsi) :rdx)
    (add :r15 ,+hw-page-bytes+)
    (pop :rdi)
    (pop :rcx)
    (pop :rax)
    (:label :table-entry-present)
    (mov :rsi :rdx)
    (and :rsi ,(- +hw-page-bytes+))
    (ret)
    ;; RCX = a 2 MiB-aligned address mapped by a 2 MiB page in the current tables: unmaps it, and
    ;; returns once no CPU can still translate it (D116: TLB-SHOOTDOWN; under the kernel lock once
    ;; the scheduler runs)
    (:label :unmap-2m)
    (push :rax)
    (push :rdx)
    (mov :rax :cr3)
    (and :rax ,(- +hw-page-bytes+))
    ,@(map-page-table-levels
       (lambda (shift)
         `((add :rax :rdx)
           ,@(unless (= shift +large-page-shift+)
               `((mov :rax (@ :rax))
                 (and :rax ,(- +hw-page-bytes+))))))
       :rcx)
    (mov :qword (@ :rax) 0)
    ;; D116: every CPU flushes now, not at its next switch (D64): a guard any CPU could still
    ;; translate, from a speculative walk, would let an overflow run through it
    (call :tlb-shootdown)
    (pop :rdx)
    (pop :rax)
    (ret)))

(defconstant +dma-pool-bytes+ (* 640 1024 1024)
  "Default contiguous DMA reservation, including space for linked code and boot objects.")

(defun driver-service-routines ()
  "Kernel services for the runtime's drivers (DATA-DISK.md 10), reached through the exports
GENERIC-DMA-ALLOCATE and GENERIC-MAP-MMIO.  Each may clobber every register but RBP,
RSP and R12-R15; the compiled caller saves the rest."
  `(;; RAX = bytes: RAX = a zeroed, page-aligned block of the DMA pool, or 0 when it is exhausted
    (:label :dma-allocate)
    (call :klock)
    (call :dma-allocate-locked)
    (call :kunlock)
    (ret)
    (:label :dma-allocate-locked)
    (mov :rcx ,(console :dma-next))
    (test :rcx :rcx)
    (je :dma-none)
    (add :rax ,+hw-page-mask+)
    (and :rax ,(- +hw-page-bytes+))
    (lea :rdx (@ (+ :rcx :rax)))
    (cmp :rdx ,(console :dma-limit))
    (ja :dma-none)
    (mov ,(console :dma-next) :rdx)
    (push :rcx)
    (mov :rdi :rcx)
    (mov :rcx :rax)
    (shr :rcx 3)
    (xor :eax :eax)
    (cld)
    (rep (stos :qword))
    (pop :rax)
    (ret)
    (:label :dma-none)
    (xor :eax :eax)
    (ret)
    ;; D108: RAX = bytes: RAX = a 16-byte-aligned block of code memory, read-only and executable,
    ;; written at its address plus +CODE-ALIAS-BASE+; 0 when the DMA pool has no room.  Code is taken
    ;; from the top of the DMA pool down in whole 2 MiB pages, each made read-only and executable
    ;; (TLB-SHOOTDOWN), and the pool's limit comes down with them.
    (:label :code-allocate)
    (call :klock)
    (call :code-allocate-locked)
    (call :kunlock)
    (ret)
    (:label :code-allocate-locked)
    (mov :r8 ,(console :dma-next))
    (test :r8 :r8)
    (je :code-none)
    (mov :rcx ,(console :code-next))
    (test :rcx :rcx)
    (jne :code-have)
    (mov :rcx ,(console :dma-limit))
    (and :rcx ,(- +large-page-bytes+))
    (cmp :rcx :r8)
    (jb :code-none)
    (mov ,(console :dma-limit) :rcx)
    (mov ,(console :code-next) :rcx)
    (:label :code-have)
    (cmp :rcx :rax)
    (jb :code-none)
    (sub :rcx :rax)
    (and :rcx -16)
    (cmp :rcx ,(console :dma-limit))
    (jae :code-take)
    (mov :r9 :rcx)
    (and :r9 ,(- +large-page-bytes+))              ; the new pages: [R9, the limit)
    (cmp :r9 :r8)
    (jb :code-none)
    (push :rcx)
    (mov :r10 ,(console :dma-limit))
    (mov :r11 #x7FFFFFFFFFFFFFFD)        ; neither writable nor no-execute
    (mov :rcx :r9)
    (:label :code-page)
    (cmp :rcx :r10)
    (jae :code-pages-done)
    (call :identity-pde)
    (test :rax :rax)
    (je :code-page-next)
    (and :qword (@ :rax) -3)
    (push :rcx)
    (mov :rax ,djos-constants:+immobile-space-start+)
    (add :rcx :rax)
    (call :identity-pde)
    (pop :rcx)
    (test :rax :rax)
    (je :code-page-next)
    (and (@ :rax) :r11)
    (:label :code-page-next)
    (add :rcx ,+large-page-bytes+)
    (jmp :code-page)
    (:label :code-pages-done)
    (mov ,(console :dma-limit) :r9)
    (call :tlb-shootdown)
    (pop :rcx)
    (:label :code-take)
    (mov ,(console :code-next) :rcx)
    (mov :rax ,djos-constants:+immobile-space-start+)
    (add :rax :rcx)
    (ret)
    (:label :code-none)
    (xor :eax :eax)
    (ret)
    ;; RAX = physical base, RCX = length: maps the window uncached (2 MiB pages, page tables from
    ;; the boot heap) and flushes the TLB; returns the base, which is also its address
    (:label :map-mmio)
    (call :klock)
    (push :r15)
    ;; once threads exist, page tables come from the boot heap above thread 0's stack, where
    ;; thread areas come from too (each thread's R15 is only a copy)
    (cmp :qword ,(interrupt-field :scheduler) 0)
    (je :map-mmio-heap)
    (mov :r15 ,(interrupt-field :heap-next))
    (:label :map-mmio-heap)
    (push :rax)
    (lea :rcx (@ (+ :rax :rcx)))
    (mov :rdx :rax)
    (mov :rax :cr3)
    (and :rax ,(- +hw-page-bytes+))
    (mov :r8 :rax)
    (mov :rax :rdx)
    (mov :qword ,(console :map-extra) #x18)
    (call :map-range)
    (mov :qword ,(console :map-extra) 0)
    (flush-tlb :rax)
    (pop :rax)
    (cmp :qword ,(interrupt-field :scheduler) 0)
    (je :map-mmio-done)
    (mov ,(interrupt-field :heap-next) :r15)
    (:label :map-mmio-done)
    (pop :r15)
    (call :kunlock)
    (ret)))

(defvar *keyboard-layout* :qwerty
  "The layout a console kernel's keyboards start in (a key of *KEYBOARD-LAYOUTS*); build.lisp sets
it for the disks it writes.  The runtime's SET-KEYBOARD-LAYOUT changes it at run time.")

(defun keyboard-layout-index (layout)
  "The number of the keyboard LAYOUT, its place in *KEYBOARD-LAYOUTS*; an error for one that is not there."
  (or (position layout *keyboard-layouts* :key #'first) (error "No keyboard layout ~S." layout)))

(defun console-setup ()
  "Runs once the boot heap (R15) exists, before the arena is set up: the framebuffer text grid from
the GOP mode recorded at [RSP+#x50] before ExitBootServices (32-bit RGBX/BGRX only), its shadow cells
in the boot heap, and the PS/2 probe (the status port floats to #xFF without an i8042).  Keeps R10."
  `((or :qword ,(console :flags) ,+console-text+)
    (mov :rbx (@ (+ :rsp #x50)))
    (push :r10)
    (test :rbx :rbx)
    (je :console-no-framebuffer)
    (mov :rbx (@ (+ :rbx 24)))           ; EFI_GRAPHICS_OUTPUT_PROTOCOL_MODE
    (mov :rcx (@ (+ :rbx 8)))            ; EFI_GRAPHICS_OUTPUT_MODE_INFORMATION
    (mov :eax (@ (+ :rcx 12)))           ; PixelFormat
    (cmp :eax 1)
    (ja :console-no-framebuffer)
    (mov ,(console :pixel-format) :rax)
    (mov :rax (@ (+ :rbx 24)))           ; FrameBufferBase
    (mov ,(console :fb-base) :rax)
    (mov :eax (@ (+ :rcx 4)))            ; HorizontalResolution
    (mov ,(console :width) :rax)
    (xor :edx :edx)
    (mov :r8d ,+cell-width+)
    (div :r8)
    (mov ,(console :cols) :rax)
    (mov :eax (@ (+ :rcx 8)))            ; VerticalResolution
    (mov ,(console :height) :rax)
    (xor :edx :edx)
    (mov :r8d ,+cell-height+)
    (div :r8)
    (mov ,(console :rows) :rax)
    (mov :eax (@ (+ :rcx 32)))           ; PixelsPerScanLine
    (shl :rax 2)
    (mov ,(console :stride) :rax)
    (cmp :qword ,(console :cols) 0)
    (je :console-no-framebuffer)
    (cmp :qword ,(console :rows) 0)
    (je :console-no-framebuffer)
    (mov :qword ,(console :foreground) #xE0E0E0)
    (mov :qword ,(console :background) 0)
    (mov ,(console :shadow) :r15)        ; four bytes a cell (D188)
    (mov :rax ,(console :cols))
    (mov :rcx ,(console :rows))
    (imul :rax :rcx)
    (shl :rax 2)
    (lea :r15 (@ (+ :r15 :rax ,+hw-page-mask+)))
    (and :r15 ,(- +hw-page-bytes+))
    (or :qword ,(console :flags) ,+console-framebuffer+)
    (mov :rdi ,(console :shadow))
    (mov :rcx :rax)
    (shr :rcx 2)
    (mov :eax 32)
    (rep (stos :dword))
    (mov :rdx ,(console :fb-base))
    (mov :r8 ,(console :height))
    (xor :eax :eax)
    (:label :fb-clear-row)
    (mov :rdi :rdx)
    (mov :rcx ,(console :width))
    (rep (stos :dword))
    (add :rdx ,(console :stride))
    (dec :r8)
    (jne :fb-clear-row)
    (:label :console-no-framebuffer)
    (mov :dx #x64)
    ,@(djos-sysraw:intrinsic-template :inb)
    (cmp :al #xFF)
    (je :console-no-keyboard)
    (or :qword ,(console :flags) ,+console-keyboard+)
    (mov :ecx 64)                        ; drain what the firmware left in the output buffer
    (:label :console-drain)
    (mov :dx #x64)
    ,@(djos-sysraw:intrinsic-template :inb)
    (test :al 1)
    (je :console-no-keyboard)
    (mov :dx #x60)
    ,@(djos-sysraw:intrinsic-template :inb)
    (dec :ecx)
    (jne :console-drain)
    (:label :console-no-keyboard)
    (pop :r10)))

(defun reset-routines ()
  "(reset-system kind): UEFI ResetSystem with KIND an EFI_RESET_TYPE (0 cold reboot, 1 warm, 2
shutdown), called with the identity mapping through which the runtime services were mapped; if that
returns or is unavailable, the fallbacks of HAL.md 10: the i8042 reset pulse, or the QEMU ACPI
PM1a_CNT ports for S5 (q35 #x604, i440FX #xB004).  Never returns."
  `((:label :reset-system)
    (mov :rbx :rax)
    (sar :rbx 1)
    (serial-message :reset-message)
    (mov :rax ,(console :runtime))
    (test :rax :rax)
    (je :reset-fallback)
    (and :rsp -16)
    (sub :rsp 32)
    (mov :ecx :ebx)
    (xor :edx :edx)
    (xor :r8d :r8d)
    (xor :r9d :r9d)
    (call (@ (+ :rax #x68)))             ; EFI_RUNTIME_SERVICES.ResetSystem
    (:label :reset-fallback)
    (cmp :rbx 2)
    (je :reset-power-off)
    (mov :dx #x64)
    (mov :al #xFE)
    ,@(djos-sysraw:intrinsic-template :outb)
    (jmp :reset-halt)
    (:label :reset-power-off)
    (mov :dx #x604)
    (mov :ax #x2000)
    (out :dx :ax)
    (mov :dx #xB004)
    (out :dx :ax)
    (:label :reset-halt)
    (serial-message :reset-failed-message)
    (jmp :halt)
    (:label :reset-message) (:data :asciz ,(crlf "DJOS: reset requested"))
    (:label :reset-failed-message) (:data :asciz ,(crlf "DJOS: halted; it is safe to turn the machine off"))))

