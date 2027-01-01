;;; -*- mode: lisp; -*-
;;; CLC primitives: floats, the collector and system exports, regions, pixels, threads, ring 3, stack frames and images.
;;; Part of the code generator begun in clc-codegen.lisp.

(in-package "DJOS-CLC")

;;; ------------------------------------------------------------------------------------------
;;; Floats (D38).  A single-float is an immediate: its IEEE bits in the high half, the
;;; SINGLE-FLOAT widetag in the low byte.  A double-float is an other-pointer object with the
;;; DOUBLE-FLOAT widetag and two elements, the high and low 32 bits of its IEEE bits as fixnums,
;;; so that the collector, which scans every word, never sees raw bits.  These primitives are
;;; internal: the Lisp runtime checks the types before using them.

(defun emit-load-double (register xmm)
  "XMM = the boxed double in REGISTER. Clobber R8 and RBX; the caller keeps the raw bits and XMM contents
inside a pseudo-atomic section."
  (emit-double-bits register)
  (emit `(movq ,xmm :r8)))

(defun emit-double-bits (register)
  "Reassemble the two fixnum halves of the boxed double in REGISTER into R8, with EMIT-LOAD-DOUBLE's demands."
  (emit `(mov :r8 (@ (+ ,register ,(element-offset 0)))) '(sar :r8 1) '(shl :r8 32)
        `(mov :rbx (@ (+ ,register ,(element-offset 1)))) '(sar :rbx 1) '(mov :ebx :ebx)
        '(or :r8 :rbx)))

(defun emit-box-double ()
  "Box XMM0 into a new double-float in RAX. Convert its high and low halves to fixnums before
allocation so the collector never scans untagged floating-point bits as payload descriptors."
  (emit '(movq :rcx :xmm0)
        '(mov :rdx :rcx) '(shr :rdx 32) '(shl :rdx 1)
        '(mov :edi :ecx) '(shl :rdi 1)
        '(mov :eax 4) '(call :generic-vector-alloc)
        `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,(djos-constants:widetag :double-float))
        `(mov (@ (+ :rax ,(element-offset 0))) :rdx)
        `(mov (@ (+ :rax ,(element-offset 1))) :rdi)))

(macrolet ((define-double-op (name parameters documentation)
             "Define NAME, an unchecked operation of PARAMETERS arguments whose result is a double: with the
operations of its kind that feed it, one section of SSE instructions (CG-UNCHECKED-OPERATION)."
             `(defprim ,name (,parameters) (args ctx)
                ,documentation
                (cg-unchecked-operation ',name args ctx))))
  (define-double-op djos-system::%d+ 2
    "Add two known double-floats using scalar SSE and return a newly boxed sum.")
  (define-double-op djos-system::%d- 2
    "Subtract the second known double from the first and box the scalar SSE difference.")
  (define-double-op djos-system::%d* 2
    "Multiply two known double-floats using scalar SSE and return a newly boxed product.")
  (define-double-op djos-system::%d/ 2
    "Divide the first known double by the second using scalar SSE and box the quotient.")
  (define-double-op djos-system::%dsqrt 1
    "Compute the scalar SSE square root of a known double and return a freshly boxed result.")
  (define-double-op djos-system::%fixnum-to-double 1
    "Untag a signed fixnum, convert it to double precision with SSE and box the result.")
  (define-double-op djos-system::%single-to-double 1
    "Extract an immediate single's high 32 bits, widen to double precision and box the result."))

(defprim djos-system::%d< (2) (args ctx)
  "Test strict ordering of two known doubles. Comparing the second above the first also rejects
unordered comparisons involving NaN."
  (compute-unchecked args)
  (emit '(ucomisd :xmm1 :xmm0)) (boolean-result 'ja) (pa-end) (single ctx))

(defprim djos-system::%d= (2) (args ctx)
  "Test two known doubles for numeric equality, rejecting unordered comparisons even when ZF is set."
  (compute-unchecked args)
  (let ((ordered (new-label "ORDERED")))
    ;; unordered (NaN) sets ZF and PF: clear ZF in that case
    (emit '(ucomisd :xmm0 :xmm1) `(jnp ,ordered) '(test :rsp :rsp) `(:label ,ordered)))
  (boolean-result 'je) (pa-end) (single ctx))

(defprim djos-system::%double-to-fixnum (1) (args ctx)
  "Truncate a boxed double toward zero and tag the integer. The caller ensures it fits a fixnum."
  (compute-unchecked args) (emit '(cvttsd2si :rax :xmm0) '(shl :rax 1)) (pa-end)
  (single ctx))

(defprim djos-system::%double-to-single (1) (args ctx)
  "Round a boxed double to single precision and pack its IEEE bits into a single-float immediate."
  (compute-unchecked args)
  (emit '(cvtsd2ss :xmm0 :xmm0) '(movd :eax :xmm0) '(shl :rax 32) `(or :rax ,(djos-constants:widetag :single-float)))
  (pa-end)
  (single ctx))

(defprim djos-system::%single-bits (1) (args ctx)
  "Return an immediate single's 32 IEEE bits as a nonnegative fixnum, preserving its sign bit."
  (cg-args args) (pa-begin) (emit '(shr :rax 32) '(shl :rax 1)) (pa-end) (single ctx))

(defprim djos-system::%make-single (1) (args ctx)
  "Build a single-float immediate from a fixnum bit pattern without numeric conversion."
  (cg-args args) (pa-begin) (emit '(shr :rax 1) '(shl :rax 32) `(or :rax ,(djos-constants:widetag :single-float))) (pa-end) (single ctx))

(defprim djos-system::single-float? (1) (args ctx)
  "Test the immediate single-float widetag without interpreting the IEEE payload."
  (cg-predicate args ctx (lambda ()
                           "Compare AL with the single-float tag, ignoring the entire high word."
                           (emit `(cmp :al ,(djos-constants:widetag :single-float))))))

(defprim djos-system::%address (1) (args ctx)
  "Return the current descriptor bits, including the lowtag, as a fixnum. A moving collection
can invalidate this address; it is not a root."
  (cg-args args) (emit '(shl :rax 1)) (single ctx))

(defprim djos-system::gc-count (0) (args ctx)
  "Read the kernel's already tagged total collection count, including collections during boot."
  (emit `(mov :r8 ,(+ (djos-constants:static-address :gc-state) djos-constants:+gc-count-offset+)) '(mov :rax (@ :r8)))
  (single ctx))

;;; The collector's test exports (D97 step 1: the KERNEL suite's collector checks as CLC probes).
;;; Each takes and returns fixnums; the counters they read are kept tagged.

(defprim djos-system::%gc (1) (args ctx)
  "Request immediate collection through generation N (0 to 3) and return the collection count."
  (cg-args args)
  (emit '(call :generic-gc))
  (single ctx))

(defprim djos-system::gc-verify (0) (args ctx)
  "Stop the world and count inconsistencies across generations 0 through 3: arena pointers outside
used storage of the expected kind and clean cards pointing into younger generations."
  (emit '(call :generic-gc-verify))
  (single ctx))

(defprim djos-system::%heap-usage (1) (args ctx)
  "With the kernel lock held, fill a zeroed +ROOM-SLOTS+ simple vector with fixnums."
  (cg-args args)
  (emit '(call :generic-heap-usage))
  (single ctx))

(defprim djos-system::generation-of (1) (args ctx)
  "Query a heap object's current generation (0 through 3), returning -1 for non-heap values."
  (cg-args args) (pa-begin)
  (emit '(call :generic-generation-of))
  (pa-end) (single ctx))

(defprim djos-system::%generation-count (1) (args ctx)
  "Read the number of collections of the specified generation (0 through 3), not the global total."
  (cg-args args)
  (emit '(call :generic-generation-count))
  (single ctx))

(defprim djos-system::%generation-bytes (1) (args ctx)
  "Read the number of bytes currently in use in the specified generation (0 through 3)."
  (cg-args args)
  (emit '(call :generic-generation-bytes))
  (single ctx))

;;; System access for the run-time linker and the initrd (D42): raw memory, the kernel's DMA pool,
;;; its name resolution and boot information block, and calls of raw code.  Addresses and bytes are
;;; fixnums.  The kernel services may clobber every register but RBP, RSP and R12-R15, and the
;;; generated code keeps nothing in registers across a primitive.

(defprim djos-system::%mem-ref8 (1) (args ctx)
  "Read one byte at a fixnum memory address and return the zero-extended value as a fixnum."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :al (@ :rax)) '(movzx :eax :al) '(shl :eax 1))
  (pa-end) (single ctx))

(defprim djos-system::%mem-set8 (2) (args ctx)
  "Store the low byte of a fixnum at the given address, returning the original untruncated value."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :r8 :rcx) '(sar :r8 1) '(mov (@ :rax) :r8b) '(mov :rax :rcx))
  (pa-end) (single ctx))

(defprim djos-system::%mem-ref16 (1) (args ctx)
  "Read an unsigned 16-bit word in one memory access, suitable for a word-sized device register."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :ax (@ :rax)) '(and :eax #xFFFF) '(shl :eax 1))
  (pa-end) (single ctx))

(defprim djos-system::%mem-set16 (2) (args ctx)
  "Store the low 16 bits of a fixnum in one memory access and return the original value."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :rdx :rcx) '(sar :rdx 1) '(mov (@ :rax) :dx) '(mov :rax :rcx))
  (pa-end) (single ctx))

(defprim djos-system::%mem-ref-word (1) (args ctx)
  "Read a machine word known to fit a signed fixnum, such as a canonical address or signed delta.
The conversion does not check for overflow."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :rax (@ :rax)) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%mem-set-word (2) (args ctx)
  "Store the untagged signed fixnum as a full machine word at the supplied address and return the fixnum."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :r8 :rcx) '(sar :r8 1) '(mov (@ :rax) :r8) '(mov :rax :rcx))
  (pa-end) (single ctx))

(defprim djos-system::%mem-u64< (2) (args ctx)
  "Compare the unsigned 64-bit words at two addresses for strict ascending order, without first
converting either word to a fixnum. This accommodates deadlines outside the fixnum range."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(mov :rax (@ :rax)) '(cmp :rax (@ :rcx)))
  (boolean-result 'jb) (pa-end) (single ctx))

(defprim djos-system::%mem-ref32 (1) (args ctx)
  "Read an unsigned 32-bit word at a fixnum address and tag the zero-extended result."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :eax (@ :rax)) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%mem-set32 (2) (args ctx)
  "Store the low 32 bits of a fixnum at the supplied memory address and return its original value."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :r8 :rcx) '(sar :r8 1) '(mov (@ :rax) :r8d) '(mov :rax :rcx))
  (pa-end) (single ctx))

(defprim djos-system::%dma-allocate (1) (args ctx)
  "Request at least N zeroed bytes from the DMA pool. Return the page-aligned address as a fixnum
or zero when the pool is exhausted."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(call :generic-dma-allocate) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%code-allocate (1) (args ctx)
  "Allocate at least N bytes of read-only executable code memory. Return a 16-byte-aligned address
or zero on exhaustion. Writers use the alias at this address plus DJOS-CONSTANTS:+CODE-ALIAS-BASE+."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(call :generic-code-allocate) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%map-mmio (2) (args ctx)
  "Map a physical window given its address and byte length, using an uncached identity mapping.
Return the window's address as a fixnum."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(call :generic-map-mmio) '(shl :rax 1))
  (pa-end) (single ctx))

;;; Memory regions (D70; OS.md 9.1): kernel exports GENERIC-REGION-MAP, -PROTECT, -UNMAP and -QUERY.
;;; Addresses are page-aligned addresses in the region window; a protection is bit 0 read, 1 write,
;;; 2 execute (bit 3 uncached, when mapping).

(defprim djos-system::region-window-base (0) (args ctx)
  "Return the first virtual address reserved for memory regions as a compile-time fixnum constant."
  (emit `(mov :rax ,(fixnum-value djos-constants:+region-base+)))
  (single ctx))

(defprim djos-system::region-window-bytes (0) (args ctx)
  "Return the total byte span of the region window, independent of which pages are currently mapped."
  (emit `(mov :rax ,(fixnum-value djos-constants:+region-window-bytes+)))
  (single ctx))

(defprim djos-system::%kernel-crc32 (2) (args ctx)
  "Compute reflected CRC-32 (polynomial #xEDB88320) over COUNT bytes at ADDRESS. Pass the raw
pointer in RSI and byte count in RCX to GENERIC-CRC32, returning its unsigned result as a fixnum."
  (cg-args args) (pa-begin)
  (emit '(push :rdx) '(push :rsi) '(push :r8)
        '(sar :rax 1) '(sar :rcx 1) '(mov :rsi :rax) '(call :generic-crc32) '(shl :rax 1)
        '(pop :r8) '(pop :rsi) '(pop :rdx))
  (pa-end) (single ctx))

(defprim djos-system::%uart-send (2) (args ctx)
  "Send COM1 the COUNT bytes at ADDRESS, which is outside the heap, and return NIL."
  (cg-args args)
  (emit '(push :rdx) '(push :rsi)
        '(sar :rax 1) '(sar :rcx 1) '(mov :rsi :rax) '(call :generic-uart-send)
        '(pop :rsi) '(pop :rdx) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%octets-crc32 (3) (args ctx)
  "Compute the kernel CRC-32 over octets from START inclusive to END exclusive. The caller checks
0 <= START <= END <= length. Keep the interior data pointer pseudo-atomic throughout the call."
  (cg-args args)
  (check-octets)
  (pa-begin)
  (emit '(push :rdx) '(push :rsi) '(push :r8)   ; the routine clobbers them (see %KERNEL-CRC32)
        '(sar :rcx 1) '(sar :r9 1) '(sub :r9 :rcx)
        `(lea :rsi (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+))))
        '(mov :rcx :r9) '(call :generic-crc32) '(shl :rax 1)
        '(pop :r8) '(pop :rsi) '(pop :rdx))
  (pa-end) (single ctx))

(defprim djos-system::console-font-address (0) (args ctx)
  "Return the address of the kernel's 10x20 font. Each glyph occupies 40 bytes, two a row, top row first,
with bit 7 of a row's first byte representing the leftmost pixel."
  (emit '(call :generic-console-font) '(shl :rax 1))
  (single ctx))

(defprim djos-system::window-font-address (0) (args ctx)
  "Return the address of the kernel's 8x16 font. Each glyph occupies 16 bytes, top row first,
with bit 7 representing the leftmost pixel."
  (emit '(call :generic-window-font) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%runlight (1) (args ctx)
  "Update the running thread's displayed runlight state (0 user, 2 I/O) and return the old state."
  (cg-args args)
  (emit '(sar :rax 1) '(call :generic-runlight) '(shl :rax 1))
  (single ctx))

;;; Pixels (D82): 32-bit stores into an octet vector, and copies from one to memory outside the
;;; heap (a framebuffer).  The caller checks the bounds; the data address is an interior pointer, so
;;; each loop is one pseudo-atomic section.

(defprim djos-system::%octets-fill32 (4) (args ctx)
  "Fill COUNT consecutive 32-bit words of an octet vector from byte START with VALUE's low bits.
The caller checks the range. Return NIL after the pseudo-atomic fill."
  (cg-args args)
  (check-octets)
  (let ((loop (new-label "FILL")) (done (new-label "FILLED")))
    (pa-begin)
    (emit '(sar :rcx 1) '(sar :r9 1) '(sar :r10 1)
          `(lea :r8 (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+))))
          '(test :r9 :r9) `(je ,done)
          `(:label ,loop)
          '(mov (@ :r8) :r10d) '(add :r8 4) '(sub :r9 1) `(jne ,loop)
          `(:label ,done)
          `(mov :eax ,+nil+))
    (pa-end))
  (single ctx))

(defprim djos-system::%octets-to-memory (4) (args ctx)
  "Copy COUNT 32-bit words from byte START of the octet vector to ADDRESS outside the heap.
The caller validates both ranges. Return NIL after the pseudo-atomic copy."
  (cg-args args)
  (check-octets)
  (let ((loop (new-label "COPY")) (done (new-label "COPIED")))
    (pa-begin)
    (emit '(sar :rcx 1) '(sar :r9 1) '(sar :r10 1)
          `(lea :r8 (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+))))
          '(test :r10 :r10) `(je ,done)
          `(:label ,loop)
          '(mov :r11d (@ :r8)) '(mov (@ :r9) :r11d) '(add :r8 4) '(add :r9 4) '(sub :r10 1) `(jne ,loop)
          `(:label ,done)
          `(mov :eax ,+nil+))
    (pa-end))
  (single ctx))

(defprim djos-system::boot-info-address (0) (args ctx)
  "Return the fixed address of the boot information block in static space, not a copy of its fields."
  (emit `(mov :rax ,(fixnum-value (djos-constants:static-address :boot-info))))
  (single ctx))

;;; Threads (D45 step 4): the kernel's scheduler.  A thread's block address is a fixnum.

;;; Ring 3 (D85, STRATEGY.md M11 step 2): address spaces, their pages and ring-3 threads.

(defprim djos-system::%thread-enqueue (1) (args ctx)
  "Insert a new thread block after the running thread in the scheduler ring. The caller must
hold the kernel lock; the operation returns NIL."
  (cg-args args)
  (emit '(sar :rax 1) '(call :generic-thread-enqueue) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%unmap-2m (1) (args ctx)
  "Unmap the 2 MiB page at the supplied address to create a thread stack guard. Call only
under the kernel lock; return NIL once the unmap completes."
  (cg-args args)
  (emit '(sar :rax 1) '(call :generic-unmap-2m) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::thread-start-address (0) (args ctx)
  "Return the address of the thread-start thunk for a new thread's initial RIP. The entry calls
the function supplied in the initial frame's RAX."
  (emit '(lea :rax (@ :generic-thread-start)) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%tlb-shootdown (0) (args ctx)
  "Request a synchronous TLB flush on all online CPUs under the kernel lock. Return NIL after
all CPUs have acknowledged the flush."
  (emit '(call :generic-tlb-shootdown) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%interrupt-kick (1) (args ctx)
  "Send VEC_IPI_INTERRUPT to the CPU that runs the thread whose block has the given address, if
another CPU does. Return NIL; no lock is needed."
  (cg-args args)
  (emit '(sar :rax 1) '(call :generic-interrupt-kick) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%interrupt-mask-up (0) (args ctx)
  "Add one to the running thread's interrupt mask (D135): while it is not 0, no interrupt posted to
the thread is delivered. One instruction, so no interrupt of this CPU can split it. Return NIL."
  (emit (mask-interrupts)
        `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%interrupt-mask-down (0) (args ctx)
  "Subtract one from the running thread's interrupt mask; the caller balances an earlier
%INTERRUPT-MASK-UP. Return NIL."
  (let ((done (new-label "UNMASK")))
    (emit-list (unmask-and-yield done))
    (emit `(:label ,done)
          `(mov :eax ,+nil+)))
  (single ctx))

(defprim djos-system::%interrupt-mask (0) (args ctx)
  "Return the running thread's interrupt mask as a fixnum."
  (emit `(mov :eax ,(thread-operand (djos-constants:thread-offset :interrupt-mask))) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%interrupt-mask-set (1) (args ctx)
  "Set the running thread's interrupt mask to the fixnum argument and return NIL."
  (cg-args args)
  (emit '(sar :rax 1)
        `(mov ,(thread-operand (djos-constants:thread-offset :interrupt-mask)) :eax)
        `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%kernel-lock (0) (args ctx)
  "Acquire one level of the recursive kernel lock with interrupts disabled and return NIL.
Use %WITH-KERNEL-LOCK to ensure release on every exit."
  (emit '(call :generic-kernel-lock) `(mov :eax ,+nil+)
        ;; a section around other code, so it counts (PA-BEGIN)
        '(clc-pa-enter))
  (single ctx))

(defprim djos-system::%kernel-unlock (0) (args ctx)
  "Release one level of the recursive kernel lock and return NIL. The outermost release restores
the saved interrupt flag."
  (emit '(call :generic-kernel-unlock) `(mov :eax ,+nil+)
        `(clc-pa-leave ,(new-label "PASLOW") ,(new-label "PA")))
  (single ctx))

(defprim djos-system::%thread-yield (0) (args ctx)
  "Yield to the scheduler and return NIL on resumption. The caller must not hold the
kernel lock: the kernel cannot park a thread that owns it."
  (emit '(call :generic-thread-yield) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%wait-word (3) (args ctx)
  "Wait while the 32-bit word at a static or DMA address equals VALUE, for at most TICKS ticks
(zero means no deadline). Return NIL; the caller must recheck the word after possible early wakeups."
  (cg-args args)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(call :generic-wait-word) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::current-thread-object (0) (args ctx)
  "Return the Lisp object associated with the running thread, or NIL before it has been installed."
  (emit `(mov :rax ,(thread-operand +lisp-thread-offset+)))
  (single ctx))

;;; Stack frames, for the debugger's backtrace (D81).  Every CLC function opens a frame with
;;; PUSH RBP / MOV RBP,RSP and keeps its closure in the slot below the saved RBP (SLOT 0).

(defprim djos-system::%frame-pointer (0) (args ctx)
  "Return the enclosing compiled function's RBP as a fixnum for walking the frame chain."
  (emit '(mov :rax :rbp) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%debug-frame-exit (3) (args ctx)
  "The caller must supply a live, verified CLC frame on this thread, a restart
flag and a proper list of return values. Aligned unwind entries leave bits 1
and 2 free for a frame target and a restart request respectively."
  (cg (first args) :value)
  (push-rax)
  (cg (second args) :value)
  (push-rax)
  (cg-prim 'djos-system::%values-list (cddr args) :mv)
  (pop-reg :r9)
  (pop-reg :r8)
  (let ((go-frame (new-label "FRAMEEXIT")))
    (emit '(sar :r8 1) '(add :r8 2)
          `(cmp :r9 ,+nil+) `(je ,go-frame)
          '(add :r8 4)
          `(:label ,go-frame) '(jmp :clc-unwind))))

(defprim djos-system::%resume-listener (4) (args ctx)
  "Only on the listener thread at its restart boundary. The checked simple vector holds
the TLS cells followed by relocated frames starting at the checkpoint function's RBP.
Install them atomically and return true directly to the checkpoint caller."
  (cg-args args)
  (emit `(mov :edx ,+t+) '(jmp :clc-install-stack)))

(defprim djos-system::%copy-continuation (3) (args ctx)
  "Copy TLS and [BASE,HIGH) into a simple vector of exactly the combined size.
Only for a suspended Lisp caller on this thread. Mark every destination card,
since a large snapshot can be allocated directly in the oldest generation."
  (cg-args args)
  (let ((mark (new-label "STACKCARD")))
    (with-pseudo-atomic
      (emit '(sar :rcx 1) '(sar :r9 1) '(sub :r9 :rcx) '(shr :r9 3)
            '(mov :r10 :rcx) '(lea :rdi (@ (+ :rax 1))) '(mov :r8 :rdi)
            `(lea :rsi (@ (+ :r13 ,djos-constants:+tls-start+)))
            `(mov :ecx ,djos-constants:+tls-slots+) '(cld) '(rep (movs :qword))
            '(mov :rsi :r10) '(mov :rcx :r9) '(rep (movs :qword))
            '(sub :rdi 1) '(shr :rdi clc-card-shift) '(shr :r8 clc-card-shift)
            `(:label ,mark) '(mov :byte (@ (+ :r12 :r8)) clc-card-dirty)
            '(add :r8 1) '(cmp :r8 :rdi) `(jbe ,mark))))
  (single ctx))

(defprim djos-system::%invoke-continuation (2) (args ctx)
  "Unwind to an active common protection entry (or zero) and install the
validated same-thread transfer packet in RAX. Bit 2 alone selects a stack copy."
  (cg-args args)
  (emit '(mov :r8 :rcx) '(sar :r8 1) '(add :r8 4) '(mov :ecx 2) '(jmp :clc-unwind)))

(defprim djos-system::control-stack-high (0) (args ctx)
  "Return the high address of the running thread's control stack as a fixnum for bounding a backtrace."
  (emit `(mov :rax ,(thread-operand (djos-constants:thread-offset :control-stack-high))) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%stack-object (1) (args ctx)
  "Read a Lisp descriptor directly from the stack word at a fixnum address. The caller must
ensure the word holds an object rather than an untagged address."
  (cg-args args)
  (emit '(sar :rax 1) '(mov :rax (@ :rax)))
  (single ctx))

(defprim djos-system::%thread-block-address (0) (args ctx)
  "Return the address of the running thread's block as a fixnum."
  (emit '(mov :rax :r13) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%set-current-thread-object (1) (args ctx)
  "Install and return the running thread's Lisp object in its off-heap thread block. This store
requires no heap card mark."
  (cg-args args)
  (emit `(mov ,(thread-operand +lisp-thread-offset+) :rax))
  (single ctx))

(defprim djos-system::%swap-car-fixnum (2) (args ctx)
  "Atomically exchange a cons's CAR with the supplied fixnum using XCHG and return the previous CAR.
The new value must be a fixnum because no card mark is emitted."
  (cg-args args)
  (emit '(xchg (@ (+ :rax -7)) :rcx) '(mov :rax :rcx))
  (single ctx))

(defprim djos-system::interrupt-state-address (0) (args ctx)
  "Load the fixed address of the interrupt state block as a fixnum without calling the kernel."
  (emit `(mov :rax ,(ash (djos-constants:static-address :interrupt-state) 1)))
  (single ctx))

;;; Images (D65, SAVE-RESTORE.md 9)

(defprim djos-system::static-space-base (0) (args ctx)
  "Return the fixed base address of static space as a fixnum. Runtime offsets for GC state,
static roots, boot members and the TLS counter are relative to this address."
  (emit `(mov :rax ,(fixnum-value djos-constants:+static-base+)))
  (single ctx))

(defprim djos-system::%image-snapshot (0) (args ctx)
  "Lease the static snapshot descriptor after full GC, or NIL if busy. Release on unwind."
  (emit '(call :generic-image-snapshot))
  (single ctx))

(defprim djos-system::%image-release (0) (args ctx)
  "End the caller's successful snapshot lease, including one invalidated by a major GC."
  (emit '(call :generic-image-release) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%image-read (4) (args ctx)
  "Copy one frozen leaf fragment into raw octets or a pinned DMA address. Caller checks bounds and
supplies a saved address and byte count within one 2 MiB leaf. NIL means lease lost."
  (cg-args args)
  (pa-begin)
  (let ((octets (new-label "OCTETS")) (ready (new-label "READY")))
    (emit '(push :rdx) '(push :rdi) '(push :rsi)
          '(sar :rcx 1) '(sar :r9 1) '(sar :r10 1)
          '(test :al 1) `(jne ,octets)
          '(sar :rax 1) `(jmp ,ready)
          `(:label ,octets) `(add :rax ,(- 16 djos-constants:+other-lowtag+))
          `(:label ,ready) '(lea :rdi (@ (+ :rax :rcx)))
          '(call :generic-image-read)
          '(pop :rsi) '(pop :rdi) '(pop :rdx)))
  (pa-end)
  (single ctx))

(defprim djos-system::%code-map (3) (args ctx)
  "Map code memory that %CODE-ALLOCATE has just returned, its address and byte count, onto the frames that hold a copy of
its contents at the third argument, an address that is the same modulo 2 MiB (D238)."
  (cg-args args) (pa-begin)
  (emit '(push :rdx) '(push :rdi) '(push :rsi)
        '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(mov :rsi :r9) '(call :generic-code-map)
        '(pop :rsi) '(pop :rdi) '(pop :rdx))
  (emit `(mov :rax ,djos-constants:+nil-descriptor+))
  (pa-end) (single ctx))

(defprim djos-system::%image-install (1) (args ctx)
  "Install a checked image from the address of frame zero. The kernel relocates the heap into
generation 3 and restores static roots. Return zero on success or one for insufficient space."
  (cg-args args) (pa-begin)
  (emit '(push :rdx) '(push :rdi) '(push :rsi)
        '(sar :rax 1) '(call :generic-image-install) '(shl :rax 1)
        '(pop :rsi) '(pop :rdi) '(pop :rdx))
  (pa-end) (single ctx))

(defprim djos-system::%call-unit-entry (1) (args ctx)
  "Call a linked unit's entry at the supplied fixnum address to build its constants and run
its top-level forms. Restore the caller's stack and return the primary value."
  (cg-args args)
  (emit '(sar :rax 1) '(call :rax) '(mov :rax :rdx))
  (set-rsp *base* *depth*)
  (single ctx))
