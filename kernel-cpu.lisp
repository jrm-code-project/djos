;;; -*- mode: lisp; -*-
;;;; The kernel: the interrupt state block, per-CPU blocks, regions, threads and the run light.
;;;; Part of the kernel begun in kernel.lisp.

(in-package "DJOS-KERNEL")

;;; Interrupts (OS.md 4, HAL.md 6-7): the local APIC, its timer and the common interrupt entry.

(defparameter *interrupt-state* (static-address :interrupt-state)
  "Address of the interrupt state block.")

(defconstant +timer-vector+ #xF8
  "Local APIC timer vector that advances the tick counter and charges the running thread's time slice.")

(defconstant +resched-vector+ #xF1
  "VEC_IPI_RESCHED (OS.md 4.1).  On one CPU a thread raises it itself (INT) to yield.")

(defconstant +slice-ticks+ 10 "Timer ticks in a thread's time slice (OS.md 6.4).")


(defconstant +cons-chunk-bytes+ 65536
  "Size of the piece of the nursery's cons half a thread conses into before it takes another.")
(defconstant +vector-chunk-bytes+ 65536
  "Size of the piece of the nursery's vector half a thread allocates small vectors, strings and
closures in, without the kernel lock, before it takes another (D63).")
(defconstant +vector-region-max+ 16384
  "The largest object allocated in a thread's vector region; larger ones take the kernel lock.")
(defconstant +spurious-vector+ #xFF
  "Local APIC vector reserved for spurious interrupts, which require no end-of-interrupt write.")
(defconstant +tick-hz+ 1000 "Timer interrupts per second (OS.md 6.4, TICK_US = 1000).")

(defconstant +tlb-vector+ #xF2
  "VEC_IPI_TLB (OS.md 4.1, 8; D70): the target flushes its TLB and reports the generation it flushed
for.")



(defconstant +stop-vector+ #xF0
  "VEC_IPI_STOP (OS.md 4.1, 8): parks the CPU's thread while another CPU collects (GC.md 9.1).")


(defconstant +max-cpus+ 32 "Per-CPU blocks reserved at boot; an AP beyond them halts.")


(defconstant +entry-idt-offset+ (* +max-cpus+ +cpu-block-bytes+)
  "D85: the IDT's offset in the entry area, after the per-CPU blocks; both fit its one 2 MiB page.")

(defconstant +entry-stacks-offset+ (+ +entry-idt-offset+ +hw-page-bytes+)
  "D85: each CPU's 4 KiB entry stack (TSS.RSP0) in the entry area, after the IDT, in CPU order.")

(defconstant +entry-text-alias+ +large-page-bytes+
  "D85: the offset in the entry area of the alias of the 2 MiB pages holding the entry text.")

(defconstant +user-frame-bytes+ djos-constants:+frame-bytes+
  "D85: the frame a ring-3 thread's entry leaves near the top of its kernel stack, laid out like
:IRQ-COMMON's (registers, vector, then the CPU's frame).")



(assert (and (zerop (mod +entry-idt-offset+ +hw-page-bytes+))
             (<= (+ +entry-stacks-offset+ (* +max-cpus+ +hw-page-bytes+)) +entry-text-alias+)))

(defun cpu-field (field)
  "Memory operand for FIELD of the running CPU's block."
  `(@ :gs ,(cpu-offset field)))

(defconstant +klock-patience+ 4096
  "D190: how many times a CPU waiting for the kernel lock sees it free, with a pause between, before it
takes it although it is another CPU's turn.")

(defun kernel-lock-held-jump (label scratch)
  "Jumps to LABEL if the running CPU holds the kernel lock (D96); clobbers SCRATCH.  Only with the
scheduler on (GS valid)."
  `((mov ,scratch ,(cpu-field :self))
    (cmp ,scratch ,(interrupt-field :kernel-lock))
    (je ,label)))

(defun jump-if-in-range (register start end label scratch)
  "Jumps to LABEL if REGISTER lies in [START, END) (labels); clobbers SCRATCH."
  (let ((outside (intern (symbol-name (gensym "OUTSIDE-")) "KEYWORD")))
    `((lea ,scratch (@ ,start))
      (cmp ,register ,scratch)
      (jb ,outside)
      (lea ,scratch (@ ,end))
      (cmp ,register ,scratch)
      (jb ,label)
      (:label ,outside))))

(defun interrupt-field (field)
  "Absolute memory operand for FIELD of the interrupt state block."
  `(@ ,(interrupt-address field)))

(defun interrupt-address (field)
  "The address of FIELD of the interrupt state block."
  (+ *interrupt-state* (interrupt-offset field)))

(defun per-cpu-setup ()
  "The BSP's part of D45 step 5, after thread 0's block is set up: the entry area (D85), +MAX-CPUS+
zeroed per-CPU blocks in it, the BSP's (the first) with thread 0 current and an idle thread whose
first context returns to :IDLE-LOOP on its stack, the IDT copied into it, the BSP's own GDT, TSS and
GS (:CPU-TABLES-LOAD), what the APs copy (IDTR, GDTR, R12) and the TLS lock; then the scheduler is
on.  Keeps RAX."
  (let ((frame-bytes +frame-bytes+)
        (base djos-constants:+entry-area-base+))
    `((push :rax)
      ;; the entry area (D85, STRATEGY.md M11 step 1): a zeroed 2 MiB page of boot heap mapped at
      ;; +ENTRY-AREA-BASE+, PML4 slot 511, holding the per-CPU blocks and the IDT.  Every address
      ;; space will share that slot, so GS, the GDTs, the TSSs, the IST stacks and the IDTR use the
      ;; entry area's addresses; the page stays identity-mapped too.
      (add :r15 ,+large-page-mask+)
      (and :r15 ,(- +large-page-bytes+))
      (mov :rdi :r15)
      (mov :ecx ,(/ (+ +entry-idt-offset+ +hw-page-bytes+) 8))
      (xor :eax :eax)
      ,@(djos-sysraw:intrinsic-template :fill-words)
      (mov :r9 :r15)
      (add :r15 ,+large-page-bytes+)
      (mov :r8 :cr3)
      (and :r8 ,(- +hw-page-bytes+))
      (lea :rsi (@ (+ :r8 ,(* 8 (ldb (byte 9 39) base)))))
      (call :table-entry-next)           ; RSI = the slot's PDPT, made if absent
      (add :rsi ,(* 8 (ldb (byte 9 30) base)))
      (call :table-entry-next)           ; RSI = the page directory
      (lea :rdx (@ (+ :r9 #x183)))        ; present, writable, 2 MiB page, global (D90)
      (mov (@ (+ :rsi ,(* 8 (ldb (byte 9 21) base)))) :rdx)
      ;; the entry text (entry stubs, the CPL 3 entry and exit, D85) is reached through an alias
      ;; of its 2 MiB pages from +ENTRY-TEXT-ALIAS+, which every address space will map
      (lea :rax (@ :entry-text-start))
      (and :rax ,(- +large-page-bytes+))
      (mov :rcx :rax)
      (call :identity-pde)
      (mov :rdx (@ :rax))
      (and :rdx ,(- +large-page-bytes+))
      (or :rdx #x183)
      (mov :rax :rcx)
      (mov (@ (+ :rsi ,(* 8 (ldb (byte 9 21) (+ base +entry-text-alias+))))) :rdx)
      (lea :rcx (@ :entry-text-end))
      (sub :rcx 1)
      (and :rcx ,(- +large-page-bytes+))
      (cmp :rcx :rax)
      (je :entry-text-mapped)
      (add :rdx ,+large-page-bytes+)
      (mov (@ (+ :rsi ,(* 8 (1+ (ldb (byte 9 21) (+ base +entry-text-alias+)))))) :rdx)
      (:label :entry-text-mapped)
      (mov :rdx :cr3)
      (mov :cr3 :rdx)
      ;; the kernel-text address of each vector's stub, where the entry code continues
      (lea :rdi (@ :entry-targets))
      ,@(mappend (lambda (vector)
                   `((lea :rax (@ ,(isr-label vector)))
                     (mov (@ (+ :rdi ,(* 8 vector))) :rax)))
                 (integer-range 0 *exception-vectors*))
      (lea :rax (@ :irq-stubs))
      (mov :ecx ,*exception-vectors*)
      (:label :entry-targets-fill)
      (mov :rdx :rcx)
      (shl :rdx 3)
      (mov (@ (+ :rdi :rdx)) :rax)
      (add :rax 16)
      (add :ecx 1)
      (cmp :ecx 256)
      (jb :entry-targets-fill)
      (mov :rbx ,base)
      (mov ,(interrupt-field :cpu-base) :rbx)
      (mov (@ (+ :rbx ,(cpu-offset :self))) :rbx)
      (mov (@ (+ :rbx ,(cpu-offset :current-thread))) :r13)
      (lea :rcx (@ (+ :rbx ,(cpu-offset :idle-block))))
      (mov (@ (+ :rcx ,(thread-offset :self))) :rcx)
      (mov (@ (+ :rbx ,(cpu-offset :idle-thread))) :rcx)
      (mov :qword (@ (+ :rbx ,(cpu-offset :slice))) ,+slice-ticks+)
      (mov :qword (@ (+ :rbx ,(cpu-offset :online))) 1)
      (lea :rdi (@ (+ :rbx ,(- (cpu-offset :idle-stack) frame-bytes))))
      (mov (@ (+ :rcx ,(thread-offset :saved-context))) :rdi)
      (lea :rax (@ :idle-loop))
      (mov (@ (+ :rdi ,(frame-offset :rip))) :rax)
      (mov :qword (@ (+ :rdi ,(frame-offset :cs))) #x08)  ; CS
      (mov :qword (@ (+ :rdi ,(frame-offset :rflags))) #x202) ; RFLAGS: IF
      (lea :rax (@ (+ :rbx ,(cpu-offset :idle-stack))))
      (mov (@ (+ :rdi ,(frame-offset :rsp))) :rax)         ; RSP
      (mov :qword (@ (+ :rdi ,(frame-offset :ss))) #x10)  ; SS
      (mov (@ (+ :rdi ,(frame-offset :r12))) :r12)
      (mov (@ (+ :rdi ,(frame-offset :r13))) :rcx)         ; R13 = the idle block
      (mov ,(thread-field :cpu) :rbx)     ; thread 0 runs on the BSP
      ;; the IDT moves into the entry area; the APs copy the GDTR's code and data descriptors
      (sgdt (@ ,(interrupt-address :gdtr)))
      (sidt (@ ,(interrupt-address :idtr)))
      (mov :rsi (@ ,(+ (interrupt-address :idtr) 2)))
      (mov :rdi ,(+ base +entry-idt-offset+))
      (mov (@ ,(+ (interrupt-address :idtr) 2)) :rdi)
      (mov :ecx 512)
      (:label :entry-idt-copy)
      (mov :rdx (@ :rsi))
      (mov (@ :rdi) :rdx)
      (add :rsi 8)
      (add :rdi 8)
      (sub :ecx 1)
      (jne :entry-idt-copy)
      ;; each gate now enters through its entry stub's alias (D85), whatever the CPL
      (mov :rdi ,(+ base +entry-idt-offset+))
      (lea :rax (@ :entry-stubs))
      (lea :rcx (@ :entry-text-start))
      (and :rcx ,(- +large-page-bytes+))
      (mov :rdx ,(+ base +entry-text-alias+))
      (sub :rdx :rcx)
      (add :rax :rdx)
      (xor :ecx :ecx)
      (:label :entry-gate-patch)
      (mov :rdx (@ :rdi))
      (mov :r8 #x0000FFFFFFFF0000)        ; the selector and the attributes stay
      (and :rdx :r8)
      (mov :r8 :rax)
      (and :r8d #xFFFF)
      (or :rdx :r8)
      (mov :r8 :rax)
      (shr :r8 16)
      (and :r8d #xFFFF)
      (shl :r8 48)
      (or :rdx :r8)
      (mov (@ :rdi) :rdx)
      (mov :r8 :rax)
      (shr :r8 32)
      (mov (@ (+ :rdi 8)) :r8)
      (add :rdi 16)
      (add :rax 16)
      (add :ecx 1)
      (cmp :ecx 256)
      (jb :entry-gate-patch)
      (push :rbp)
      (mov :rbp :rbx)
      (call :cpu-tables-load)
      (pop :rbp)
      (mov :qword ,(interrupt-field :cpus-online) 1)
      (mov :qword ,(interrupt-field :cpu-next) 1)
      (mov ,(interrupt-field :card-base) :r12)
      (mov :rcx ,(static-address :tls-lock))
      (mov :qword (@ :rcx) 0)             ; CLC's TLS lock
      (mov :rdi ,(+ *interrupt-state* +device-counters-offset+))
      (mov :ecx 256)
      (xor :eax :eax)
      ,@(djos-sysraw:intrinsic-template :fill-words)
      (mov :rdi ,(interrupt-address :io-apic-lock))   ; D98: the lock and the I/O APIC windows
      (mov :ecx 9)
      ,@(djos-sysraw:intrinsic-template :fill-words)
      (mov :qword ,(interrupt-field :next-vector) ,(1+ +device-vector-start+))
      (mov :qword ,(interrupt-field :scheduler) 1)
      (pop :rax))))

(defparameter *syscall-slot* (static-root-address :syscall)
  "Static root slot 15 (D85, STRATEGY.md M11 step 3): the Lisp function a ring-3 thread's SYSCALL
calls, with the address of its frame and the thread's block.")

(defparameter *interrupt-slot* (static-root-address :interrupt)
  "Static root slot 16 (D135): the function (no arguments) that runs the interrupts posted to the
running Lisp thread.")

(defparameter *step-slot* (static-root-address :step)
  "Static root slot 17 (D196): the function a single-stepped thread stops in, with the address of the
frame :STEP-ENTRY made.")

(defconstant +interrupt-vector+ #xF3
  "VEC_IPI_INTERRUPT (D135): the target CPU delivers an interrupt posted to its running thread.")

(defconstant +interrupt-stack-margin-bytes+ 16384
  "D135: an interrupt is delivered only to a thread whose RSP is this far above its :STACK-LIMIT.")

(defparameter *region-fault-slot* (static-root-address :region-fault)
  "Static root slot 14 (D70): the Lisp function a page fault in the region window calls.")

(defparameter *fault-saved-registers*
  '(:rax :rbx :rcx :rdx :rsi :rdi :rbp :r8 :r9 :r10 :r11 :r12 :r13 :r14 :r15)
  "The registers :REGION-FAULT-ENTRY saves around the Lisp fault handler, in the order pushed.")

(defun heap-fault-check ()
  "Commit a reserved 2 MiB leaf on first supervisor data access. The backing
frame belongs to this PDE alone. Bit 11 is the reservation, bit 10 claims
zeroing without taking KLOCK (which the interrupted code may hold). RAX is
CR2; the region stub has already saved RAX, RCX and RDX."
  `((test :byte (@ (+ :rsp 24)) #xFD)
    (jne :heap-fault-other)
    (mov :rcx ,djos-constants:+dynamic-space-start+)
    (cmp :rax :rcx)
    (jb :heap-fault-other)
    (cmp :rax (@ ,(static-address :dynamic-end)))
    (jae :heap-fault-other)
    (push :rdi)
    (push :rsi)
    ;; These bounded copy loops publish their destination frontiers on exit.
    (mov :rcx (@ (+ :rsp 48)))
    ,@(jump-if-in-range :rcx :gc-copy-cons :gc-evacuated :heap-fault-valid :rdx)
    ,@(jump-if-in-range :rcx :gc-vector-copy :gc-vector-copied :heap-fault-valid :rdx)
    ,@(jump-if-in-range :rcx :image-copy-start :image-copy-end :heap-fault-valid :rdx)
    ,@(jump-if-in-range :rcx :snapshot-half :snapshot-half-end :heap-fault-valid :rdx)
    (mov :rsi ,(+ *gc-state* +gc-table+))
    (mov :edi ,(1+ +spare-generation+))
    (:label :heap-frontier)
    (mov :rcx (@ (+ :rsi ,+gen-base+)))
    (cmp :rax :rcx)
    (jb :heap-frontier-next)
    (cmp :rax (@ (+ :rsi ,+gen-cons-free+)))
    (jb :heap-fault-valid)
    (mov :rdx (@ (+ :rsi ,+gen-size+)))
    (shr :rdx 1)
    (add :rcx :rdx)
    (cmp :rax :rcx)
    (jb :heap-frontier-next)
    (cmp :rax (@ (+ :rsi ,+gen-vector-free+)))
    (jb :heap-fault-valid)
    (:label :heap-frontier-next)
    (add :rsi ,+gen-bytes+)
    (dec :edi)
    (jne :heap-frontier)
    (jmp :heap-fault-invalid)
    (:label :heap-fault-valid)
    (mov :rcx :rax)
    (call :large-page-slot)
    (test :rax :rax)
    (je :heap-fault-invalid)
    (mov :rsi :rax)
    (:label :heap-claim)
    (mov :rax (@ :rsi))
    (test :eax 1)
    (jne :heap-retry)
    (test :eax #x800)
    (je :heap-fault-invalid)
    (test :eax #x400)
    (jne :heap-wait)
    (mov :rdx :rax)
    (or :rdx #x400)
    (lock (cmpxchg (@ :rsi) :rdx))
    (jne :heap-claim)
    (mov :rdi ,djos-constants:+pte-frame-mask+)
    (and :rdi :rax)
    (and :rax -2049)
    (or :rax 1)
    (mov :rdx :rax)
    (mov :ecx ,(/ +large-page-bytes+ 8))
    (xor :eax :eax)
    (cld)
    (rep (stos :qword))
    (mov (@ :rsi) :rdx)
    (lock (add :qword (@ ,(static-address :heap-faults)) 1))
    (:label :heap-retry)
    (mov :rax :cr2)
    (invlpg (@ :rax))
    (pop :rsi)
    (pop :rdi)
    (pop :rdx)
    (pop :rcx)
    (pop :rax)
    (add :rsp 8)
    (iretq)
    (:label :heap-wait)
    (pause)
    (jmp :heap-claim)
    (:label :heap-fault-invalid)
    (pop :rsi)
    (pop :rdi)
    (mov :rax :cr2)
    (:label :heap-fault-other)))

(defun region-fault-check ()
  "The start of the page-fault stub (D70, D73): a fault at an address in the region window, taken in
Lisp code (not kernel text) while static root slot 14 holds a function, goes to that function, and
the faulting instruction runs again if it returns.  The stub leaves the IST stack: it writes the
error code, the address and the fault's interrupt frame (RIP, CS, RFLAGS, RSP, SS) below the
thread's RSP and continues the thread at :REGION-FAULT-ENTRY with its registers as they were.  Any
other fault goes on with RAX and RCX pushed, as before; so does one taken while the thread runs a
Windows driver (thread field :FOREIGN-SP not 0, D120), which D79 then treats as any other fault."
  `((push :rax)
    (push :rcx)
    (push :rdx)
    ;; [RSP] RDX, +8 RCX, +16 RAX, +24 the error code, +32 RIP, +40 CS, +48 RFLAGS, +56 RSP, +64 SS
    (mov :rax :cr2)
    ,@(heap-fault-check)
    ;; A kernel write to a frozen heap leaf, including from pseudo-atomic code.
    ;; Never wait for KLOCK here: the faulting CPU may already own it.
    (cmp :qword (@ ,(snapshot-cell 184)) 1)
    (jne :isr-14-ordinary)
    (cmp :qword (@ (+ :rsp 24)) 3)
    (jne :isr-14-ordinary)
    (cmp :rax (@ ,(snapshot-cell 0)))
    (jb :isr-14-ordinary)
    (mov :rcx (@ ,(snapshot-cell 16)))
    (add :rcx (@ ,(snapshot-cell 24)))
    (cmp :rax :rcx)
    (jae :isr-14-ordinary)
    (mov :rcx :rax)
    (call :identity-pde)
    (test :rax :rax)
    (je :isr-14-not-snapshot)
    (push :rdi)
    (push :rsi)
    (mov :rdi :rax)
    (mov :rsi :rcx)
    (and :rsi ,(- +large-page-bytes+))
    (:label :snapshot-claim)
    (mov :rax (@ :rdi))
    (test :eax 2)                       ; another CPU already saved it
    (jne :snapshot-retry)
    (test :eax #x200)
    (je :snapshot-not-owned)
    (test :eax #x400)
    (jne :snapshot-busy)
    (mov :rdx :rax)
    (or :rdx #x400)
    (lock (cmpxchg (@ :rdi) :rdx))
    (jne :snapshot-claim)
    (mov :rdx :rdi)
    (mov :rdi :rsi)
    (add :rdi (@ ,(snapshot-cell 176)))
    (mov :ecx ,(/ +large-page-bytes+ 8))
    (cld)
    (rep (movs :qword))
    (and :rax -513)
    (or :rax 2)
    (mov (@ :rdx) :rax)
    (:label :snapshot-retry)
    (mov :rax :cr3)
    (mov :cr3 :rax)
    (pop :rsi)
    (pop :rdi)
    (pop :rdx)
    (pop :rcx)
    (pop :rax)
    (add :rsp 8)
    (iretq)
    (:label :snapshot-busy)
    (pause)
    (jmp :snapshot-claim)
    (:label :snapshot-not-owned)
    (pop :rsi)
    (pop :rdi)
    (:label :isr-14-not-snapshot)
    (mov :rax :cr2)
    (:label :isr-14-ordinary)
    ;; Only the interval published after checking the boot identity mappings.
    (cmp :rax ,(interrupt-field :sls-end))
    (jae :isr-14-region-check)
    (cmp :rax ,(interrupt-field :sls-start))
    (jae :isr-14-pageable)
    (:label :isr-14-region-check)
    (mov :rcx ,djos-constants:+region-base+)
    (cmp :rax :rcx)
    (jb :isr-14-not-region)
    (mov :rcx ,(+ djos-constants:+region-base+ djos-constants:+region-window-bytes+))
    (cmp :rax :rcx)
    (jae :isr-14-not-region)
    (:label :isr-14-pageable)
    (mov :rcx (@ (+ :rsp 32)))
    ,@(jump-if-in-range :rcx :kernel-text-start :kernel-text-end :isr-14-not-region :rdx)
    (mov :rdx (@ ,*region-fault-slot*))
    (mov :ecx :edx)
    (and :ecx 15)
    (cmp :ecx ,djos-constants:+fun-lowtag+)
    (jne :isr-14-not-region)
    ;; nor in a Windows driver (D120): its R13 is its own, and Lisp must not run on its alien stack
    (cmp :qword ,(interrupt-field :scheduler) 0)
    (je :isr-14-lisp)
    (mov :rdx ,(cpu-field :current-thread))
    (cmp :qword (@ (+ :rdx ,(thread-offset :foreign-sp))) 0)
    (jne :isr-14-not-region)
    (:label :isr-14-lisp)
    ;; the thread's stack, from its RSP down: SS, RSP, RFLAGS, CS, RIP, the address, the error code
    (mov :rcx (@ (+ :rsp 56)))
    (sub :rcx 56)
    ,@(mappend (lambda (to from)
                 `((mov :rdx (@ (+ :rsp ,from)))
                   (mov (@ (+ :rcx ,to)) :rdx)))
               '(0 16 24 32 40 48) '(24 32 40 48 56 64))
    (mov (@ (+ :rcx 8)) :rax)
    (mov (@ (+ :rsp 56)) :rcx)
    (lea :rdx (@ :region-fault-entry))
    (mov (@ (+ :rsp 32)) :rdx)
    (pop :rdx)
    (pop :rcx)
    (pop :rax)
    (add :rsp 8)                         ; the error code
    (iretq)
    (:label :isr-14-not-region)
    (pop :rdx)))

(defun region-routines ()
  "Memory regions (D70; OS.md 9.1): 4 KiB pages in the region window (constants.lisp +REGION-BASE+,
after immobile code in slot 32), backed by frames of the boot heap or by given physical memory; their protection;
the synchronous TLB shootdown that changing a present entry needs; and the entry a fault in the
window continues at.  The exports may clobber every register but RBP, RSP and R12-R15."
  `(;; INTERRUPT-KICK (D135): RAX = the address of a thread block.  If a CPU other than this one
    ;; runs that thread, sends it VEC_IPI_INTERRUPT, so that it delivers the thread's pending
    ;; interrupt at once; else nothing (a thread that is not running notices it when it is
    ;; scheduled).  Keeps every register.
    (:label :interrupt-kick)
    (push :rax)
    (push :rcx)
    (pushfq)
    (cli)
    (mov :rcx (@ (+ :rax ,(thread-offset :cpu))))
    (test :rcx :rcx)
    (je :interrupt-kick-done)
    (cmp :rcx ,(cpu-field :self))
    (je :interrupt-kick-done)
    (mov :eax ,+interrupt-vector+)
    (call :send-ipi)
    (:label :interrupt-kick-done)
    (popfq)
    (pop :rcx)
    (pop :rax)
    (ret)
    ;; TLB-SHOOTDOWN (D70; OS.md 8, IPI_TLB): flushes this CPU's TLB and returns once every other
    ;; online CPU has flushed its own: a new TLB generation, IPI_TLB to each CPU behind it, again
    ;; every round until each has reported it (its :IRQ-TLB, or :KLOCK's spin loop when it waits for
    ;; the lock with interrupts off; a stop IPI cannot park anyone meanwhile, as collections take the
    ;; kernel lock first).  Under the kernel lock.  Keeps every register.
    (:label :tlb-shootdown)
    (push :rax)
    (push :rcx)
    (push :rdx)
    (push :rdi)
    (push :rsi)
    (push :r8)
    (push :r9)
    (rdtsc)                              ; D117: its start, to count its cycles
    (shl :rdx 32)
    (or :rax :rdx)
    (and :rax -2)
    (push :rax)
    (add :qword ,(interrupt-field :tlb-shootdowns) 1)
    (cmp :qword ,(interrupt-field :scheduler) 0)
    (jne :tlb-shootdown-smp)
    (add :qword ,(interrupt-field :tlb-generation) 1)   ; D90: PCID slots fall behind
    (mov :rax :cr3)
    (mov :cr3 :rax)
    (jmp :tlb-shootdown-done)
    (:label :tlb-shootdown-smp)
    (mov :rdx ,(interrupt-field :tlb-generation))
    (add :rdx 1)
    (mov ,(interrupt-field :tlb-generation) :rdx)
    (mov :rax :cr3)
    (mov :cr3 :rax)
    (mov ,(cpu-field :tlb-generation) :rdx)
    (xor :r9d :r9d)
    ;; a round: IPI_TLB to each online CPU behind; then, D117, the same scan again between pauses,
    ;; done as soon as none is behind (each CPU answers in microseconds), a new round after 20000
    ;; pauses (a lost IPI).  The round used to wait its 20000 pauses out, about a millisecond.
    (:label :tlb-shootdown-round)
    (xor :edi :edi)
    (mov :rcx ,(interrupt-field :cpu-base))
    (xor :r8d :r8d)
    (:label :tlb-shootdown-cpu)
    (cmp :r8 ,(interrupt-field :cpu-next))
    (jae :tlb-shootdown-check)
    (cmp :r8 ,+max-cpus+)
    (jae :tlb-shootdown-check)
    (cmp :rcx ,(cpu-field :self))
    (je :tlb-shootdown-next)
    (cmp :qword (@ (+ :rcx ,(cpu-offset :online))) 0)
    (je :tlb-shootdown-next)
    (cmp (@ (+ :rcx ,(cpu-offset :tlb-generation))) :rdx)
    (jae :tlb-shootdown-next)
    (add :edi 1)
    (mov :eax ,+tlb-vector+)
    (call :send-ipi)
    (:label :tlb-shootdown-next)
    (add :rcx ,+cpu-block-bytes+)
    (add :r8 1)
    (jmp :tlb-shootdown-cpu)
    (:label :tlb-shootdown-check)
    (test :edi :edi)
    (je :tlb-shootdown-done)
    (add :r9d 1)
    (cmp :r9d 5000)
    (jae :tlb-shootdown-timeout)
    (mov :esi 20000)
    (:label :tlb-shootdown-wait)
    (pause)
    (xor :edi :edi)
    (mov :rcx ,(interrupt-field :cpu-base))
    (xor :r8d :r8d)
    (:label :tlb-shootdown-poll-cpu)
    (cmp :r8 ,(interrupt-field :cpu-next))
    (jae :tlb-shootdown-poll-check)
    (cmp :r8 ,+max-cpus+)
    (jae :tlb-shootdown-poll-check)
    (cmp :rcx ,(cpu-field :self))
    (je :tlb-shootdown-poll-next)
    (cmp :qword (@ (+ :rcx ,(cpu-offset :online))) 0)
    (je :tlb-shootdown-poll-next)
    (cmp (@ (+ :rcx ,(cpu-offset :tlb-generation))) :rdx)
    (jae :tlb-shootdown-poll-next)
    (add :edi 1)
    (:label :tlb-shootdown-poll-next)
    (add :rcx ,+cpu-block-bytes+)
    (add :r8 1)
    (jmp :tlb-shootdown-poll-cpu)
    (:label :tlb-shootdown-poll-check)
    (test :edi :edi)
    (je :tlb-shootdown-done)
    (sub :esi 1)
    (jne :tlb-shootdown-wait)
    (jmp :tlb-shootdown-round)
    (:label :tlb-shootdown-timeout)
    (serial-message :tlb-shootdown-message)
    (jmp :halt)
    (:label :tlb-shootdown-done)
    (rdtsc)
    (shl :rdx 32)
    (or :rax :rdx)
    (sub :rax (@ :rsp))
    (add ,(interrupt-field :tlb-shootdown-cycles) :rax)
    (add :rsp 8)
    (pop :r9)
    (pop :r8)
    (pop :rsi)
    (pop :rdi)
    (pop :rdx)
    (pop :rcx)
    (pop :rax)
    (ret)
    (:label :tlb-shootdown-message) (:data :asciz ,(crlf "DJOS: a CPU did not answer a TLB shootdown"))
    ;; REGION-FAULT-ENTRY (D73): where REGION-FAULT-CHECK sends a thread, its registers as at the
    ;; fault, with [RSP] = the error code, [RSP+8] = the address, then the fault's interrupt frame.
    ;; Saves every general register and the thread's pseudo-atomic word, leaves pseudo-atomic, and
    ;; calls the function in static root slot 14 with the address, the error code and the RIP as
    ;; fixnums, pushed in that order as CLC's calls pass arguments.  The collector scans this frame
    ;; ambiguously, as a preempted thread's registers.  Should the function return, everything is
    ;; put back and IRETQ runs the faulting instruction again; it may instead signal an error, which
    ;; unwinds past this frame.  XMM registers are not saved: Lisp code keeps no float in them across
    ;; a region access, which is a pseudo-atomic section of its own.  A fault taken holding the kernel
    ;; lock stops the system (D189): the function takes mutexes and may read a disk.
    (:label :region-fault-entry)
    ,@(save-frame-registers *fault-saved-registers*)
    (cmp :qword ,(interrupt-field :scheduler) 0)
    (je :region-fault-unlocked)
    ,@(kernel-lock-held-jump :region-fault-locked :rax)
    (:label :region-fault-unlocked)
    (mov :rax ,(thread-field :pseudo-atomic-depth))
    (push :rax)
    (mov :qword ,(thread-field :pseudo-atomic-depth) 0)
    (cld)
    (mov :rbp :rsp)
    ,@(mappend (lambda (offset)
                 `((mov :rdx (@ (+ :rbp ,(+ 8 (* 8 (length *fault-saved-registers*)) offset))))
                   (shl :rdx 1)
                   (push :rdx)))
               '(8 0 16))                ; the address, the error code, the RIP
    (mov :rax (@ ,*region-fault-slot*))
    (mov :ecx 6)                         ; three arguments
    (call (@ (+ :rax 5)))
    (mov :rsp :rbp)
    (pop :rax)
    (mov ,(thread-field :pseudo-atomic-depth) :rax)
    ,@(restore-frame-registers *fault-saved-registers*)
    (add :rsp 16)                        ; the error code and the address
    (iretq)
    (:label :region-fault-locked)
    (cli)
    (serial-message :region-fault-locked-message)
    (jmp :halt)
    (:label :region-fault-locked-message)
    (:data :asciz ,(crlf "DJOS: a page fault in a memory region while holding the kernel lock (D189)"))))

(defun restricted-call (name &rest operands)
  "Enter a checked raw function with untagged word arguments. RDX is scratch
and returns the tagged result. The caller saves live CLC scratch registers."
  `(,@(mappend (lambda (operand)
                 `((mov :rdx ,operand) (shl :rdx 1) (push :rdx)))
               operands)
    (xor :eax :eax)
    (mov :ecx ,(* 2 (length operands)))
    (call ,(djos-clc::raw-label name))
    ,@(when operands `((add :rsp ,(* 8 (length operands)))))))

(defun thread-routines ()
  "Threads (D45 steps 4-5; THREADS.md 10, OS.md 6): creation, the first frame, exit, yielding and
the idle loop.  A thread's area is a 2 MiB guard page (unmapped), its control stack and its 32 KiB
block, in that order, so the block's address is the stack's top.  Areas come from the boot heap
above thread 0's stack, or from dead threads, under the kernel lock; the ring of threads and each
thread's :CPU are under the scheduler lock.  Only CLC creates threads; the old compiler's code runs
on thread 0 alone."
  (let ((frame-bytes +frame-bytes+))
    `(;; THREAD-ENQUEUE (export GENERIC-THREAD-ENQUEUE; D95 stage 2): RAX = a new thread's block,
      ;; made by the runtime's %THREAD-CREATE-ANY: into the ring after the running thread, under the
      ;; scheduler lock; any CPU may pick it from there.  Under the kernel lock.
      (:label :thread-enqueue)
      (mov :r8 :rax)
      (call :sched-lock)
      (mov :rax ,(cpu-field :current-thread))
      (mov :rcx (@ (+ :rax ,(thread-offset :next-thread))))
      (mov (@ (+ :r8 ,(thread-offset :next-thread))) :rcx)
      (mov (@ (+ :r8 ,(thread-offset :prev-thread))) :rax)
      (mov (@ (+ :rcx ,(thread-offset :prev-thread))) :r8)
      (mov (@ (+ :rax ,(thread-offset :next-thread))) :r8)
      (add :qword ,(interrupt-field :thread-count) 1)
      (call :sched-unlock)
      (ret)
      ;; UNMAP-2M-EXPORT (export GENERIC-UNMAP-2M; D95 stage 2): RAX = a 2 MiB-aligned address mapped
      ;; by a 2 MiB page: unmaps it (a new thread area's guard).  Under the kernel lock.
      (:label :unmap-2m-export)
      (mov :rcx :rax)
      (call :unmap-2m)
      (ret)
      ;; a new thread's first instruction (export GENERIC-THREAD-START, the RIP of its first frame,
      ;; with RAX = the function): (funcall function), then exit
      (:label :thread-start)
      (xor :ecx :ecx)
      (call (@ (+ :rax 5)))
      ;; THREAD-EXIT: the running thread leaves the ring for good; its area goes on the free list
      ;; (THREADS.md 10.2).  It first moves to its CPU's exit stack and makes the CPU's idle thread
      ;; current, so that the area can be reused at once and no collection waits for it; interrupts
      ;; stay off until it switches to the next runnable thread or the idle thread.  Thread 0 does
      ;; not exit: it halts.
      (:label :thread-exit)
      (cli)
      (xor :eax :eax)                    ; a Windows driver's IRQL (CR8, D121) ends with its thread
      (mov :cr8 :rax)
      (cmp :qword ,(interrupt-field :scheduler) 0)
      (je :halt)
      (mov :rax ,(cpu-field :current-thread))
      (cmp :rax ,(interrupt-field :thread-zero))
      (je :halt)
      (cmp :rax ,(cpu-field :idle-thread))
      (je :halt)
      (mov :rsp ,(cpu-field :self))
      (add :rsp ,(cpu-offset :exit-stack))
      ;; D190: a thread that ends inside a kernel-lock section (its stack ran out) leaves what the lock
      ;; guards half changed: the system stops
      ,@(kernel-lock-held-jump :thread-exit-locked :rcx)
      ;; one that ends while it waits for the lock (an interrupt found its stack too short) waits no more
      (cmp :qword ,(cpu-field :klock-waiting) 0)
      (je :thread-exit-unlocked)
      (mov :qword ,(cpu-field :klock-waiting) 0)
      (lock (sub :dword ,(interrupt-field :klock-waiters) 1))
      (:label :thread-exit-unlocked)
      (call :sched-lock)
      (mov :rcx (@ (+ :rax ,(thread-offset :next-thread))))
      (mov :rdx (@ (+ :rax ,(thread-offset :prev-thread))))
      (mov (@ (+ :rdx ,(thread-offset :next-thread))) :rcx)
      (mov (@ (+ :rcx ,(thread-offset :prev-thread))) :rdx)
      (sub :qword ,(interrupt-field :thread-count) 1)
      (mov :edx (@ (+ :rax ,(thread-offset :thread-id))))
      (mov :r8d ,+thread-dead+)
      (shl :r8 32)
      (or :rdx :r8)
      (mov (@ (+ :rax ,(thread-offset :thread-id))) :rdx)
      (mov :qword (@ (+ :rax ,(thread-offset :lisp-thread))) 0)
      (mov :qword (@ (+ :rax ,(thread-offset :cpu))) 0)
      (mov :rcx ,(cpu-field :idle-thread))
      (mov ,(cpu-field :current-thread) :rcx)
      (call :sched-unlock)
      (call :klock)
      (mov :rdx ,(interrupt-field :free-areas))
      (mov (@ :rax) :rdx)
      (mov ,(interrupt-field :free-areas) :rax)
      (call :kunlock)
      ;; the next runnable thread that no CPU runs, else this CPU's idle thread; the idle thread too
      ;; while the world is stopped (D189): this CPU counts as stopped since its idle thread became
      ;; current, so a collection may have begun, and :WORLD-STOP sends it nothing
      (call :sched-lock)
      (cmp :qword ,(interrupt-field :stop-requested) 0)
      (jne :thread-exit-idle)
      ,@(restricted-call 'pick-thread 0)
      (mov :rcx :rdx)
      (sar :rcx 1)
      (jne :thread-exit-to)
      (:label :thread-exit-idle)
      (mov :rcx ,(cpu-field :idle-thread))
      (mov :qword ,(cpu-field :slice) 1)
      (jmp :thread-exit-go)
      (:label :thread-exit-to)
      (mov :qword ,(cpu-field :slice) ,+slice-ticks+)
      (jmp :irq-switch-claim)            ; claims it and flushes a TLB that is behind, as any switch
      (:label :thread-exit-go)
      (mov :rsp (@ (+ :rcx ,(thread-offset :saved-context))))
      (call :sched-unlock)
      (jmp :irq-return)
      (:label :thread-exit-locked)
      (serial-message :thread-exit-locked-message)
      (jmp :halt)
      (:label :thread-exit-locked-message)
      (:data :asciz ,(crlf "DJOS: a thread ended while it held the kernel lock (D190)"))
      ;; THREAD-YIELD (export GENERIC-THREAD-YIELD): lets the other runnable threads run first.
      ;; Keeps every register.
      (:label :thread-yield)
      (cmp :qword ,(interrupt-field :scheduler) 0)
      (je :thread-yield-done)
      (push :rax)
      ,@(kernel-lock-held-jump :kernel-lock-blocked :rax)
      (pop :rax)
      (int ,+resched-vector+)
      (:label :thread-yield-done)
      (ret)
      ;; A compiled CALL already supplied the return RIP. Service a stop first,
      ;; then enter the same trampoline as an IRQ without waiting for a tick.
      (:label :pa-yield)
      (cmp :qword ,(interrupt-field :scheduler) 0)
      (je :pa-yield-done)
      (cmp :qword ,(thread-field :pseudo-atomic-depth) 0)
      (jne :pa-yield-done)
      (push :rax)
      ,@(kernel-lock-held-jump :pa-yield-held :rax)
      (cmp :qword ,(thread-field :preemption-pending) 0)
      (je :pa-check-interrupt)
      (mov :qword ,(thread-field :preemption-pending) 0)
      (int ,+resched-vector+)
      (:label :pa-check-interrupt)
      (cmp :qword ,(thread-field :interrupt-pending) 0)
      (je :pa-yield-held)
      (cmp :dword ,(thread-field :interrupt-mask) 0)
      (jne :pa-yield-held)
      (cmp :qword ,(thread-field :foreign-sp) 0)
      (jne :pa-yield-held)
      (cmp :qword ,(thread-field :cr3) 0)
      (jne :pa-yield-held)
      (mov :rax :cr8)
      (cmp :eax 2)
      (jae :pa-yield-held)
      (mov :rax (@ ,*interrupt-slot*))
      (and :eax 15)
      (cmp :eax ,djos-constants:+fun-lowtag+)
      (jne :pa-yield-held)
      (lea :rax (@ (+ :rsp ,(- +interrupt-stack-margin-bytes+))))
      (cmp :rax ,(thread-field :stack-limit))
      (jbe :pa-yield-held)
      (add :dword ,(thread-field :interrupt-mask) 1)
      (pop :rax)
      (jmp :interrupt-trampoline)
      (:label :pa-yield-held)
      (pop :rax)
      (:label :pa-yield-done)
      (ret)
      ;; D96: a thread that yields or waits while its CPU holds the kernel lock would hand the lock
      ;; to whichever thread runs next on the CPU (the lock is the CPU's, and recursive): the
      ;; system stops with this message instead
      (:label :kernel-lock-blocked)
      (cli)
      (serial-message :kernel-lock-blocked-message)
      (jmp :halt)
      (:label :kernel-lock-blocked-message)
      (:data :asciz ,(crlf "DJOS: a thread yielded or waited while it held the kernel lock (D96)"))
      ;; WAIT-WORD (export GENERIC-WAIT-WORD; D47, OS.md 6.5): RAX = the address of a 32-bit word
      ;; outside the heap (static or DMA memory), ECX = the value it held, R9 = the most ticks to
      ;; wait, 0 for no bound.  Blocks the running thread until the word differs or the ticks have
      ;; passed; a collection may end the wait early, so callers check again.  Returns at once if
      ;; the word differs already, or without a scheduler.  Clobbers RAX, RCX, RDX.
      (:label :wait-word)
      (cmp :qword ,(interrupt-field :scheduler) 0)
      (je :wait-word-done)
      ,@(kernel-lock-held-jump :kernel-lock-blocked :rdx)
      (pushfq)
      (cli)
      (mov :qword ,(thread-field :interrupted-state) 0)
      (cmp (@ :rax) :ecx)
      (jne :wait-word-woken)
      (mov ,(thread-field :wait-address) :rax)
      (mov :ecx :ecx)
      (mov ,(thread-field :wait-value) :rcx)
      (mov :rdx -1)
      (test :r9 :r9)
      (je :wait-word-unbounded)
      (mov :rdx ,(interrupt-field :ticks))
      (add :rdx :r9)
      (:label :wait-word-unbounded)
      (mov ,(thread-field :wait-deadline) :rdx)
      (mov :dword (@ (+ :r13 ,(thread-offset :state))) ,+thread-blocked+)
      (int ,+resched-vector+)
      (mov :dword (@ (+ :r13 ,(thread-offset :state))) ,+thread-running+)
      (:label :wait-word-woken)
      (popfq)
      (cmp :qword ,(thread-field :interrupted-state) 0)
      (jne :pa-yield)
      (:label :wait-word-done)
      (ret)
      ;; a CPU's idle thread (OS.md 6.7): halts until an interrupt; the timer then looks for work
      (:label :idle-loop)
      (mov :qword ,(thread-field :runlight) 4)   ; the runlight's idle state (D83)
      (call :runlight-thread)
      (sti)
      (hlt)
      (jmp :idle-loop))))

(defparameter *ap-trampoline*
  (let ((bytes (make-array #x90 :initial-element #xF4)))
    (flet ((put (offset &rest values)
             (replace bytes values :start1 offset)))
      ;; real mode at T (CS = T/16, IP = 0), straight to long mode: PAE, CR3, EFER.LME, then
      ;; CR0.PE and CR0.PG together; data at T+#x60 and up, read through DS = CS
      (put #x00 #xFA #x8C #xC8 #x8E #xD8)                ; cli; mov ax, cs; mov ds, ax
      (put #x05 #x66 #x0F #x01 #x16 #x78 #x00)           ; lgdt [#x78] (32-bit base)
      (put #x0B #x66 #xA1 #x80 #x00 #x0F #x22 #xE0)      ; mov eax, [#x80]; mov cr4, eax
      (put #x12 #x66 #xA1 #x84 #x00 #x0F #x22 #xD8)      ; mov eax, [#x84]; mov cr3, eax
      (put #x19 #x66 #xB9 #x80 #x00 #x00 #xC0)           ; mov ecx, IA32_EFER
      (put #x1F #x66 #xA1 #x88 #x00 #x66 #x31 #xD2 #x0F #x30) ; mov eax, [#x88]; xor edx, edx; wrmsr
      (put #x28 #x66 #xA1 #x8C #x00 #x0F #x22 #xC0)      ; mov eax, [#x8C]; mov cr0, eax
      (put #x2F #x66 #xEA 0 0 0 0 #x08 #x00)             ; jmp far #x08:T+#x40 (offset at #x31)
      ;; 64-bit, at T+#x40
      (put #x40 #xB8 #x10 0 0 0 #x8E #xD8 #x8E #xC0 #x8E #xD0) ; mov eax, #x10; ds, es, ss
      (put #x4B #x48 #xB8 0 0 0 0 0 0 0 0)               ; mov rax, :AP-ENTRY (at #x4D)
      (put #x55 #xFF #xE0)                               ; jmp rax
      ;; the GDT (null, 64-bit code #x08, data #x10), its GDTR (base at #x7A), then the BSP's
      ;; CR4, CR3, EFER and CR0 (low halves), patched by :SMP-START
      (put #x60 0 0 0 0 0 0 0 0 #xFF #xFF 0 0 0 #x9A #xAF 0 #xFF #xFF 0 0 0 #x92 #xCF 0)
      (put #x78 23 0 0 0 0 0)
      (fill bytes 0 :start #x80 :end #x90))
    (coerce bytes 'list))
  "The AP start-up trampoline (OS.md 3.1): a page below 1 MiB, entered in real mode by the SIPI.")

(defparameter *runlight-lambda*
  ;; a lower case lambda drawn like the console font's letters (ascender at row 1, baseline at row
  ;; 11, strokes two pixels wide), which has no glyph for it
  '(#x00 #xC0 #x60 #x30 #x30 #x18 #x18 #x3C #x2C #x66 #x46 #xC3 #x00 #x00 #x00 #x00)
  "The runlight's 8x16 lambda, top row first, bit 7 the leftmost pixel.")

(defparameter *runlight-states*
  ;; glyph (a character of the console font, or 16 bitmap bytes), foreground, background
  ;; (#xRRGGBB) of states 0-4 (D83)
  `((,*runlight-lambda* #x20C20E #x001800) ; 0 user: Lisp code, a lambda
    (#\S #x00D0FF #x001028)              ; 1 system: an interrupt handler or the scheduler
    (#\I #xFFB000 #x201000)              ; 2 I/O: a driver's request
    (#\G #xFF3333 #x280000)              ; 3 GC: a collection
    (,*runlight-lambda* #x5A7A5A #x282828))  ; 4 idle: the CPU halts until an interrupt; a dim
                                         ; lambda, so the light is always visible
  "The runlight's states.")

(defun runlight-routines ()
  "The runlight (D83): a 12x20 pill in the framebuffer's bottom right corner that shows what the
machine is doing (a lambda while Lisp runs), painted straight into the framebuffer (no back buffer), without a lock and without
consing, from interrupt handlers, the collector and the idle loop.  A thread's own state is its
:RUNLIGHT field (0 user, 2 I/O; the idle threads' 4), which the light shows whenever that thread
resumes."
  (flet ((swap (rgb) (logior (ash (logand rgb #xFF) 16) (logand rgb #xFF00) (ash rgb -16))))
    `(;; RUNLIGHT-SHOW: shows state AL (0-4) unless it is shown already; keeps every register but
      ;; the flags.  States from several CPUs race: the last painted wins.
      (:label :runlight-show)
      (cmp :qword ,(console :runlight-on) 0)
      (je :runlight-off)
      (push :rax)
      (push :rcx)
      (push :rdx)
      (push :rsi)
      (push :rdi)
      (push :r8)
      (push :r9)
      (push :r10)
      (push :r11)
      (and :eax 7)
      (cmp ,(console :runlight-state) :rax)
      (je :runlight-done)
      (mov ,(console :runlight-state) :rax)
      (mov :rcx :rax)
      (shl :rcx 3)
      (mov :rdx ,(console-address :runlight-counts))
      (add :qword (@ (+ :rdx :rcx)) 1)
      (lea :rsi (@ :runlight-colors))
      (cmp :qword ,(console :runlight-format) 0)
      (jne :runlight-bgrx)
      (add :rsi 40)                      ; RGBX
      (:label :runlight-bgrx)
      (mov :r8d (@ (+ :rsi :rcx)))       ; foreground
      (mov :r9d (@ (+ :rsi :rcx 4)))     ; background
      (shl :eax 4)
      (lea :rsi (@ :runlight-bitmaps))
      (add :rsi :rax)
      (mov :rdi ,(console :runlight-address))
      (xor :edx :edx)
      ;; 20 rows of 12 pixels; the glyph's 8x16 sits 2 pixels in from the top left
      (:label :runlight-row)
      (xor :ecx :ecx)
      (cmp :edx 2)
      (jb :runlight-bits)
      (cmp :edx 18)
      (jae :runlight-bits)
      (mov :cl (@ (+ :rsi :rdx -2)))
      (shl :ecx 2)                       ; pixel c is bit 11 - c
      (:label :runlight-bits)
      (mov :r11 :rdi)
      (mov :r10d 12)
      (:label :runlight-pixel)
      (mov :eax :r9d)
      (test :ecx #x800)
      (je :runlight-store)
      (mov :eax :r8d)
      (:label :runlight-store)
      (mov (@ :r11) :eax)
      (add :r11 4)
      (shl :ecx 1)
      (sub :r10d 1)
      (jne :runlight-pixel)
      (add :rdi ,(console :runlight-stride))
      (add :edx 1)
      (cmp :edx 20)
      (jb :runlight-row)
      (:label :runlight-done)
      (pop :r11)
      (pop :r10)
      (pop :r9)
      (pop :r8)
      (pop :rdi)
      (pop :rsi)
      (pop :rdx)
      (pop :rcx)
      (pop :rax)
      (:label :runlight-off)
      (ret)
      ;; RUNLIGHT-THREAD: shows the running thread's own state; keeps every register
      (:label :runlight-thread)
      (push :rax)
      (mov :rax ,(thread-field :runlight))
      (call :runlight-show)
      (pop :rax)
      (ret)
      ;; RUNLIGHT-SET (export GENERIC-RUNLIGHT): RAX = the running thread's new state (0-4), shown
      ;; at once; returns the old one in RAX and keeps every other register
      (:label :runlight-set)
      (push :rcx)
      (mov :rcx ,(thread-field :runlight))
      (and :eax 7)
      (mov ,(thread-field :runlight) :rax)
      (call :runlight-show)
      (mov :rax :rcx)
      (pop :rcx)
      (ret)
      ;; RUNLIGHT-START: a console kernel's light, in the GOP framebuffer's bottom right corner
      (:label :runlight-start)
      (test :byte ,(console :flags) ,+console-framebuffer+)
      (je :runlight-start-none)
      (cmp :qword ,(console :width) 16)
      (jb :runlight-start-none)
      (cmp :qword ,(console :height) 24)
      (jb :runlight-start-none)
      (push :rax)
      (push :rcx)
      (mov :rax ,(console :height))
      (sub :rax 20)
      (mov :rcx ,(console :stride))
      (imul :rax :rcx)
      (mov :rcx ,(console :width))
      (sub :rcx 12)
      (shl :rcx 2)
      (add :rax :rcx)
      (add :rax ,(console :fb-base))
      (mov ,(console :runlight-address) :rax)
      (mov :rax ,(console :stride))
      (mov ,(console :runlight-stride) :rax)
      (mov :rax ,(console :pixel-format))
      (mov ,(console :runlight-format) :rax)
      (mov :qword ,(console :runlight-state) #xFF)
      ,@(mapcar (lambda (i) `(mov :qword (@ ,(+ (console-address :runlight-counts) (* 8 i))) 0))
                '(0 1 2 3 4))
      (mov :qword ,(console :runlight-on) 1)
      (mov :eax 0)
      (call :runlight-show)
      (pop :rcx)
      (pop :rax)
      (:label :runlight-start-none)
      (ret)
      (:align 8)
      (:label :runlight-colors)          ; BGRX: foreground, background of each state; then RGBX
      (:data :byte ,@(mappend (lambda (word) (mapcar (lambda (k) (ldb (byte 8 (* 8 k)) word)) '(0 1 2 3)))
                              (append (mappend (lambda (state) (list (second state) (third state)))
                                               *runlight-states*)
                                      (mappend (lambda (state) (list (swap (second state)) (swap (third state))))
                                               *runlight-states*))))
      (:label :runlight-bitmaps)         ; 16 bytes a state
      (:data :byte ,@(mappend (lambda (state)
                                (let ((glyph (first state)))
                                  (if (characterp glyph)
                                      (let ((start (* 16 (- (char-code glyph) djos-font:+first-glyph+))))
                                        (coerce (subseq djos-font:*glyphs* start (+ start 16)) 'list))
                                      glyph)))
                              *runlight-states*)))))

