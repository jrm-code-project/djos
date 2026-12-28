;;; -*- mode: lisp; -*-
;;;; The kernel: the descriptor tables (GDT, IDT, TSS) and the exception stubs.
;;;; Part of the kernel begun in kernel.lisp.

(in-package "DJOS-KERNEL")

;;; The collector's state, whose layout the page-fault handler (kernel-cpu.lisp) and the collector share.

(defparameter *gc-state* (static-address :gc-state)
  "Address of the GC state block; the generation table follows at +128.")

;;; Offsets from *GC-STATE* (RBX during collection).
(defconstant +gc-first-object-table+ 16
  "GC state offset of the biased table base. Index by absolute card number to find the
vector-area object covering the start of that card.")
(defconstant +gc-cons-scan+ 24
  "GC state offset of the first copied cons the tracer left to the Cheney scan, or 0 when it left none.")
(defconstant +gc-weak-head+ 32
  "GC state offset of the raw chain of copied weak pointers awaiting forwarding decisions.")
(defconstant +gc-vector-scan+ 40
  "GC state offset of the first copied vector-area object the tracer left to the Cheney scan, or 0.")
(defconstant +gc-vector-free+ 48
  "GC state offset of the next free byte in the destination vector half during evacuation.")
(defconstant +gc-trace-stack+ 64
  "GC state offset of the address of the tracer's stack (D227), which grows upward.")
(defconstant +gc-trace-limit+ 72
  "GC state offset of the end of the tracer's stack.")
(defconstant +gc-generation+ 80
  "GC state offset of the untagged generation number currently being evacuated in a cascade.")
(defconstant +gc-source+ 88
  "GC state offset of the address of the generation table entry being emptied.")
(defconstant +gc-destination+ 96
  "GC state offset of the entry address receiving survivors: the next generation or the
spare space when collecting the oldest generation.")
(defconstant +gc-force-until+ 104
  "GC state offset of the highest generation a collection request requires the cascade to
visit, even if earlier promotions do not exceed their triggers.")
(defconstant +gc-scan-generation+ 120
  "GC state scratch offset holding the older generation whose dirty cards are being scanned.")
(defconstant +gc-table+ 128
  "Byte offset from GC state to the first generation entry, followed by older entries and the spare.")

;;; The tracer's stack (D227): frames of two words, the next slot to trace and the end of its range.
(defconstant +trace-frame-bytes+ 16
  "Bytes of a frame of the tracer's stack.")
(defparameter *trace-stack-bytes* (* 256 1024)
  "Bytes of the tracer's stack. A frame is an object, or a run of conses, with slots still to trace, so
it is deep only in data nested through CARs and elements that are not the last.")

;;; Offsets within one entry, used both by GC-ENTRY and by dynamic walks.
(defconstant +gen-shift+ 6
  "Left shift converting an untagged generation number to a byte displacement within the table.")
(defconstant +gen-bytes+ (ash 1 +gen-shift+)
  "Stride in bytes between successive generation entries, including reserved space.")
(defconstant +gen-base+ 0
  "Entry offset of the generation's first byte, also the start of its cons half.")
(defconstant +gen-size+ 8
  "Entry offset of the generation's total byte capacity, split equally between conses and vectors.")
(defconstant +gen-cons-free+ 16
  "Entry offset of the first unreserved byte in the cons half, including all thread reservations below it.")
(defconstant +gen-vector-free+ 24
  "Entry offset of the upper bound of allocated or reserved vector space, including region fillers.")
(defconstant +gen-trigger+ 32
  "Entry offset of the byte threshold applied independently to each half when deciding whether to collect.")
(defconstant +gen-collections+ 40
  "Entry offset of the tagged fixnum counting completed evacuations of this generation.")
(defconstant +nursery+ 0
  "Generation supplying new thread allocation regions and the first source of every collection cascade.")
(defconstant +old-generation+ 3
  "Last live generation. A major collection copies its survivors to the spare instead of promoting them.")
(defconstant +spare-generation+ (1+ +old-generation+)
  "Table index of the inactive major-collection space, which exchanges storage with the old generation.")
(defconstant +card-pending-clean+ 2
  "Temporary card state after scanning finds no younger reference so far. Finalize as clean after evacuation.")
(defconstant +card-pending-dirty+ 3
  "Temporary card state recording a surviving younger reference. Keep the card dirty for the next collection.")

(defun gc-entry (generation field)
  "Offset from the GC state block of FIELD in the table entry of GENERATION (0-4)."
  (+ +gc-table+ (* +gen-bytes+ generation) field))

(defparameter *exception-vectors* 32
  "How many interrupt vectors, from 0, are the CPU's exceptions.")

(defparameter *ist-vectors* '(8 14)
  "Exceptions taken on the interrupt stack (IST 1): a double fault, and a page fault, which may
come from running off the end of the stack (OS.md 4.6), so the handler cannot use the faulting stack.")

(defconstant +ist-bytes+ 16384
  "Bytes reserved for the bootstrap interrupt stack used by IST 1 so double and page faults
can be handled even when the interrupted stack is exhausted.")

(defconstant +lock-stack-reserve-bytes+ (* 16 1024)
  "OS.md 4.6: the last bytes of a thread's control stack that a first :KLOCK refuses to start in
(the thread has overflowed): the deepest path under the kernel lock, a collection from the
allocation trap, needs well under a kilobyte.")

(defconstant +interrupt-stack-reserve-bytes+ (* 20 1024)
  "OS.md 4.6: the last bytes of a thread's control stack in which :IRQ-COMMON ends the thread instead
of handling the interrupt there.  More than +LOCK-STACK-RESERVE-BYTES+, so that a handler that takes
the kernel lock is never refused it.")

(defun vector-mask (vectors)
  "The 32-bit set of the exception VECTORS."
  (fold-left (lambda (mask vector) (logior mask (ash 1 vector))) 0 vectors))

(defparameter *error-code-vector-mask* (vector-mask '(8 10 11 12 13 14 17 21 29 30))
  "The exceptions whose frame begins with an error code.")

(defparameter *contained-vector-mask* (vector-mask '(0 3 4 5 6 7 11 12 13 14 16 17 19))
  "The exceptions a program's own code can raise (#DE, #BP, #OF, #BR, #UD, #NM, #NP, #SS, #GP, #PF, #MF, #AC, #XM), which
end its thread only (D79); NMI, #DF, #MC and the rest halt.")

(defun tss-descriptor ()
  "LAP that makes in RAX the low half of the descriptor of the TSS at RCX: limit 103, type #x89 (present, available
64-bit TSS).  Clobbers RDX."
  '((mov :rax :rcx)
    (and :eax #xFFFF)
    (shl :rax 16)
    (or :rax 103)
    (mov :rdx :rcx)
    (shr :rdx 16)
    (and :edx #xFF)
    (shl :rdx 32)
    (or :rax :rdx)
    (mov :rdx #x890000000000)
    (or :rax :rdx)
    (mov :rdx :rcx)
    (shr :rdx 24)
    (and :edx #xFF)
    (shl :rdx 56)
    (or :rax :rdx)))

(defun reload-segments (label)
  "LAP that reloads CS, by a far return to LABEL, the data segments and TR from the GDT just loaded.  Clobbers RAX."
  `((lea :rax (@ ,label))
    (push 8)
    (push :rax)
    (retfq)
    (:label ,label)
    (mov :eax #x10)
    (mov :ds :ax)
    (mov :es :ax)
    (mov :ss :ax)
    (mov :eax #x18)
    (ltr :ax)))

(defun running-guard (prefix)
  "LAP that puts the address of the running thread's stack guard in RCX, thread 0's before the scheduler starts; 0
without one.  Its labels begin with PREFIX."
  (let ((zero (intern (concatenate 'string prefix "-THREAD-ZERO") "KEYWORD"))
        (done (intern (concatenate 'string prefix "-GUARD") "KEYWORD")))
    `((cmp :qword ,(interrupt-field :scheduler) 0)
      (je ,zero)
      (mov :rcx ,(cpu-field :current-thread))
      (mov :rcx (@ (+ :rcx ,(thread-offset :control-stack-guard))))
      (jmp ,done)
      (:label ,zero)
      (mov :rcx ,(console :guard))
      (:label ,done))))

(defun descriptor-table-setup ()
  "Installs a GDT (null, 64-bit code #x08, data #x10, TSS #x18), a TSS whose IST 1 is a stack of
+IST-BYTES+, and an IDT whose first 32 vectors push their number and jump to :ISR-COMMON, which
panics (vectors in *IST-VECTORS* switch to IST 1 first).  Uses two pages and the IST stack from the
boot heap (R15).  Page 1 holds the GDT, the GDTR at +64, the IDTR at +80 and the TSS at +128."
  `((add :r15 ,+hw-page-mask+)
    (and :r15 ,(- +hw-page-bytes+))
    (mov :r9 :r15)                       ; page 1: GDT, then GDTR at +64 and IDTR at +80
    (lea :rdi (@ (+ :r9 ,+hw-page-bytes+)))         ; page 2: IDT
    (add :r15 ,(+ 8192 +ist-bytes+))
    ;; the TSS: zeroed, IST 1 = top of the stack just taken, no I/O permission bitmap
    ,@(mapcar (lambda (offset) `(mov :qword (@ (+ :r9 ,offset)) 0)) (integer-range 128 232 8))
    (mov (@ (+ :r9 ,(+ 128 36))) :r15)
    (mov :word (@ (+ :r9 ,(+ 128 102))) 104)
    ;; its descriptor at #x18
    (lea :rcx (@ (+ :r9 128)))
    ,@(tss-descriptor)
    (mov (@ (+ :r9 24)) :rax)
    (shr :rcx 32)
    (mov (@ (+ :r9 32)) :rcx)
    (mov :rcx 1024)
    (mov :rax 0)
    (mov :rsi :rdi)
    ,@(djos-sysraw:intrinsic-template :fill-words)
    (mov :rdi :rsi)    (mov :qword (@ :r9) 0)
    (mov :rax #x00AF9A000000FFFF)
    (mov (@ (+ :r9 8)) :rax)
    (mov :rax #x00CF92000000FFFF)
    (mov (@ (+ :r9 16)) :rax)
    (mov :word (@ (+ :r9 64)) 39)
    (mov (@ (+ :r9 66)) :r9)
    (mov :word (@ (+ :r9 80)) 4095)
    (mov (@ (+ :r9 82)) :rdi)
    ,@(mappend (lambda (vector)
                 (let ((offset (* 16 vector)))
                   `((lea :rcx (@ ,(isr-label vector)))
                     (mov :rax :rcx) (and :eax #xFFFF)
                     (mov :rdx :rcx) (shr :rdx 16) (and :edx #xFFFF) (shl :rdx 48)
                     (or :rax :rdx)
                     ;; selector #x08, present interrupt gate, IST 1 for *IST-VECTORS*
                     (mov :rdx ,(if (member vector *ist-vectors*) #x8E0100080000 #x8E0000080000))
                     (or :rax :rdx)
                     (mov (@ (+ :rdi ,offset)) :rax)
                     (shr :rcx 32)
                     (mov (@ (+ :rdi ,(+ offset 8))) :rcx))))
               (integer-range 0 *exception-vectors*))
    ;; vectors 32-255: interrupt gates to the 16-byte stubs from :IRQ-STUBS
    (lea :rcx (@ :irq-stubs))
    (mov :r8d ,*exception-vectors*)
    (:label :idt-irq-loop)
    (mov :rax :rcx)
    (and :eax #xFFFF)
    (mov :rdx :rcx)
    (shr :rdx 16)
    (and :edx #xFFFF)
    (shl :rdx 48)
    (or :rax :rdx)
    (mov :rdx #x8E0000080000)
    (or :rax :rdx)
    (mov :r10 :r8)
    (shl :r10 4)
    (mov (@ (+ :rdi :r10)) :rax)
    (mov :rdx :rcx)
    (shr :rdx 32)
    (mov (@ (+ :rdi :r10 8)) :rdx)
    (add :rcx 16)
    (inc :r8d)
    (cmp :r8d 256)
    (jb :idt-irq-loop)
    (lgdt (@ (+ :r9 64)))
    ,@(reload-segments :gdt-reloaded)
    (lidt (@ (+ :r9 80)))))

(defun isr-label (vector)
  "The label of the entry of interrupt VECTOR."
  (intern (format nil "ISR-~D" vector) "KEYWORD"))

(defun exception-stubs ()
  "Vector stubs.  A page fault inside the stack guard of a :CONSOLE kernel (console block :GUARD, the
2 MiB below the Lisp stack) is a stack overflow: it is reported like the other traps and recovered
through :TRAP-RECOVER, which ends the thread, not a panic."
  `(,@(mappend (lambda (vector)
                 `((:label ,(isr-label vector))
                   ,@(when (= vector 14)
                       `(;; from ring 3 (D85): no region, no guard; contained
                         (test :byte (@ (+ :rsp 16)) 3)
                         (jne :isr-14-user)
                         ,@(region-fault-check)
                         ;; the running thread's guard (thread 0's before the scheduler starts)
                         ,@(running-guard "ISR-14")
                         (test :rcx :rcx)
                         (je :isr-14-panic)
                         (mov :rax :cr2)
                         (sub :rax :rcx)
                         (cmp :rax ,+large-page-bytes+)
                         (jae :isr-14-panic)
                         (pop :rcx)
                         (pop :rax)
                         (jmp :stack-overflow-end)
                         (:label :isr-14-panic)
                         (pop :rcx)
                         (pop :rax)
                         (:label :isr-14-user)))
                   (push ,vector) (jmp ,(if (= vector 1) :step-trap :isr-common))))   ; #DB (D196)
               (integer-range 0 *exception-vectors*))
    ;; STACK-OVERFLOW-END: the running thread ran out of stack (a page fault in its guard, or
    ;; :STACK-RESERVE-CHECK at a first :KLOCK or in :IRQ-COMMON); it holds no lock of the kernel's.
    ;; An interrupt whose delivery or handling it cut short is acknowledged first (no Lisp code
    ;; runs with a vector in service, so any in-service vector is that one), then the thread ends,
    ;; or thread 0 resumes at its guard (:TRAP-RECOVER).  Interrupts are off.
    (:label :stack-overflow-end)
    (call :eoi-in-service)
    (lea :rsi (@ :stack-overflow))
    ;; another thread's overflow ends that thread only (:TRAP-RECOVER)
    (cmp :qword ,(interrupt-field :scheduler) 0)
    (je :stack-overflow-message)
    (mov :rax ,(cpu-field :current-thread))
    (cmp :rax ,(interrupt-field :thread-zero))
    (je :stack-overflow-message)
    (lea :rsi (@ :thread-stack-overflow))
    (:label :stack-overflow-message)
    (call :serial-puts)
    (jmp :trap-recover)
    ;; STACK-RESERVE-CHECK (OS.md 4.6): RAX = a reserve in bytes: RAX = 1 when the caller's RSP lies
    ;; in that many last bytes of the running thread's control stack (thread 0's before the
    ;; scheduler starts), else 0; RSP anywhere else (another stack, a thread without a guard) gives
    ;; 0.  The kernel's own paths on a thread's stack (an interrupt's frame and handler, everything
    ;; under the kernel lock, the collector included) need much less than the reserves, so a thread
    ;; that enters them inside one is ended before they start, never in the middle of them.
    ;; Clobbers RCX.
    (:label :stack-reserve-check)
    (push :rax)
    ,@(running-guard "STACK-RESERVE")
    (test :rcx :rcx)
    (je :stack-reserve-none)
    (add :rcx ,+large-page-bytes+)                  ; the stack's end, just above its guard
    (lea :rax (@ (+ :rsp 16)))           ; the caller's RSP
    (sub :rax :rcx)
    (cmp :rax (@ :rsp))                  ; unsigned: below the stack's end is not in the reserve
    (pop :rax)
    (mov :eax 0)
    (jae :stack-reserve-done)
    (mov :eax 1)
    (:label :stack-reserve-done)
    (ret)
    (:label :stack-reserve-none)
    (pop :rax)
    (xor :eax :eax)
    (ret)
    ;; EOI-IN-SERVICE: an EOI for each vector in service in this CPU's local APIC (at most 16).
    ;; Clobbers RAX, RCX and RDX.
    (:label :eoi-in-service)
    (cmp :qword ,(interrupt-field :lapic-mode) 0)
    (je :eoi-in-service-done)
    (mov :edx 16)
    (:label :eoi-in-service-scan)
    (mov :ecx #x100)                     ; ISR, 8 registers of 32 vectors
    (:label :eoi-in-service-register)
    (call :lapic-read)
    (test :eax :eax)
    (jne :eoi-in-service-eoi)
    (add :ecx #x10)
    (cmp :ecx #x180)
    (jb :eoi-in-service-register)
    (jmp :eoi-in-service-done)
    (:label :eoi-in-service-eoi)
    (end-of-interrupt)
    (sub :edx 1)
    (jne :eoi-in-service-scan)
    (:label :eoi-in-service-done)
    (ret)
    (:label :stack-overflow) (:data :asciz ,(crlf "DJOS: stack overflow"))
    (:label :isr-common-locked-message)
    (:data :asciz ,(crlf "DJOS: a trap in a thread that holds the kernel lock (D190)"))
    (:label :thread-stack-overflow) (:data :asciz ,(crlf "DJOS: a thread's stack overflowed; the thread ends"))
    ;; [RSP] = vector, then the error code for the vectors that have one, then RIP: reports the
    ;; vector, RIP and CR2 and halts.  Contained (D79): an exception a thread other than thread 0
    ;; takes in compiled code, outside kernel text, ends that thread only (:TRAP-RECOVER), like a
    ;; stack overflow.  Not while its CPU holds the kernel lock (D190): such code is the kernel's, whatever
    ;; text it is in, and what the lock guards may be half changed.
    (:label :isr-common)
    ;; from ring 3 (D86), one of the vectors a program's own code raises: to Lisp, as a system
    ;; call is (:USER-FAULT)
    (push :rax)
    (push :rcx)
    (mov :rcx (@ (+ :rsp 16)))           ; the vector
    (mov :eax ,*contained-vector-mask*)
    (shr :eax :cl)
    (test :al 1)
    (je :isr-common-kernel)
    (mov :eax ,*error-code-vector-mask*)
    (shr :eax :cl)
    (and :eax 1)
    (shl :eax 3)
    (add :rax :rsp)
    (test :byte (@ (+ :rax 32)) 3)       ; the saved CS
    (jne :user-fault)
    (:label :isr-common-kernel)
    (pop :rcx)
    (pop :rax)
    (cmp :qword ,(interrupt-field :scheduler) 0)
    (je :isr-common-panic)
    (mov :rax ,(cpu-field :current-thread))
    (cmp :rax ,(interrupt-field :thread-zero))
    (je :isr-common-panic)
    (mov :rcx (@ :rsp))
    (cmp :rcx 32)
    (jae :isr-common-panic)
    (mov :edx ,*contained-vector-mask*)
    (shr :edx :cl)
    (test :dl 1)
    (je :isr-common-panic)
    (mov :edx ,*error-code-vector-mask*)
    (shr :edx :cl)
    (lea :rax (@ (+ :rsp 8)))
    (test :dl 1)
    (je :isr-common-contained-rip)
    (add :rax 8)
    (:label :isr-common-contained-rip)
    (test :byte (@ (+ :rax 8)) 3)        ; ring 3 (D85): never kernel text
    (jne :isr-common-contained)
    (mov :rcx (@ :rax))
    ,@(jump-if-in-range :rcx :kernel-text-start :kernel-text-end :isr-common-panic :rdx)
    ,@(kernel-lock-held-jump :isr-common-locked :rcx)
    (:label :isr-common-contained)
    (serial-message :thread-exception)
    (mov :rax (@ :rsp))
    (call :serial-put-decimal)
    (call :isr-common-details)
    (serial-message :thread-exception-ends)
    (jmp :trap-recover)
    (:label :isr-common-locked)
    (serial-message :isr-common-locked-message)
    (:label :isr-common-panic)
    (serial-message :panic)
    (mov :rax (@ :rsp))
    (call :serial-put-decimal)
    (call :isr-common-details)
    (call :hv-crash-report)
    (serial-message :done)
    (jmp :halt)
    ;; Under Hyper-V with the guest crash MSRs (CPUID #x40000003 EDX bit 10), reports the exception
    ;; to the host (P0 vector, P1 RIP, P2 CR2, P3 error code or 0, P4 the exception frame's
    ;; address, then CRASH_CTL bit 63).  Called like :ISR-COMMON-DETAILS; clobbers everything.
    (:label :hv-crash-report)
    (mov :rcx (@ (+ :rsp 8)))
    (mov :r8 :rcx)
    (mov :edx ,*error-code-vector-mask*)
    (shr :edx :cl)
    (lea :rsi (@ (+ :rsp 16)))
    (xor :r10 :r10)
    (test :dl 1)
    (je :hv-crash-no-error-code)
    (mov :r10 (@ :rsi))
    (add :rsi 8)
    (:label :hv-crash-no-error-code)
    (mov :r9 (@ :rsi))
    (mov :r11 :cr2)
    (mov :eax 1)
    (xor :ecx :ecx)
    (cpuid)
    (shr :ecx 31)
    (test :cl 1)
    (je :hv-crash-done)
    (mov :eax #x40000000)
    (xor :ecx :ecx)
    (cpuid)
    (cmp :ebx #x7263694D)                ; "Micr"
    (jne :hv-crash-done)
    (mov :eax #x40000003)
    (xor :ecx :ecx)
    (cpuid)
    (shr :edx 10)
    (test :dl 1)
    (je :hv-crash-done)
    ,@(mappend (lambda (msr register)
                 `((mov :rax ,register)
                   (mov :rdx :rax)
                   (shr :rdx 32)
                   (mov :ecx ,msr)
                   (wrmsr)))
               '(#x40000100 #x40000101 #x40000102 #x40000103 #x40000104)
               '(:r8 :r9 :r11 :r10 :rsi))
    (xor :eax :eax)
    (mov :edx 1)
    (shl :edx 31)
    (mov :ecx #x40000105)
    (wrmsr)
    (:label :hv-crash-done)
    (ret)
    ;; prints " at RIP r, CR2 c" for the exception frame above the caller's return address
    (:label :isr-common-details)
    (serial-message :panic-rip)
    (mov :rcx (@ (+ :rsp 8)))
    (mov :edx ,*error-code-vector-mask*)
    (shr :edx :cl)
    (lea :rsi (@ (+ :rsp 16)))
    (test :dl 1)
    (je :isr-common-rip)
    (add :rsi 8)
    (:label :isr-common-rip)
    (mov :rax (@ :rsi))
    (call :serial-put-hex)
    (serial-message :panic-cr2)
    (mov :rax :cr2)
    (call :serial-put-hex)
    (ret)
    (:label :thread-exception) (:data :asciz "DJOS: a thread took exception ")
    (:label :thread-exception-ends) (:data :asciz ,(crlf "; the thread ends"))
    (:label :panic-rip) (:data :asciz " at RIP ")
    (:label :panic-cr2) (:data :asciz ", CR2 ")
    ;; vectors 32-255 (OS.md 4.1-4.2): 16-byte stubs that push the vector and enter :IRQ-COMMON
    ,@(mappend (lambda (vector)
                 `((:align 16)
                   ,@(when (= vector *exception-vectors*) '((:label :irq-stubs)))
                   (push ,vector)
                   (jmp :irq-common)))
               (integer-range *exception-vectors* 256))))

