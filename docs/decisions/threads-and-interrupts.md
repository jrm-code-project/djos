# Decision D45: Threads and Interrupts

Part of the decision log; [DECISIONS.md](../DECISIONS.md) is the index and states the rules.

Milestone M5 (STRATEGY.md): asynchronous interrupts, threads and the scheduler, and how the
implementation gets from a single polled CPU to the model of THREADS.md and OS.md 3-8.

## D45. M5 follows the specified model, built up in five steps (STRATEGY.md M5; THREADS.md; OS.md 3-8; HAL.md 3.1, 6, 7; D6, D23, D24)
**Problem.** M5 is specified as preemption anywhere outside pseudo-atomic sections, IPI
stop-the-world, conservatively scanned contexts (D6, D24), a thread block at R13 with TLS special
bindings (D23, THREADS.md) and per-CPU blocks through GS (OS.md 3.2). The implementation differs
from that in every respect. R13/R14 are the cons allocation pointer and limit. CLC binds specials
shallowly in symbol value cells, and its unwind chain, binding chain and values buffer sit at fixed
static addresses. The collector copies and rewrites the words of a single stack in place, with no
pinning. And the kernel takes no asynchronous interrupt at all. Polled safepoints would fit the
current collector with less work, but D6 and D24 reject them.

**Decision.** M5 implements the specified model, not polled safepoints. It is built in this order,
with each step verified before the next:
1. **Interrupts and the timer** (HAL.md H3 and part of H4). See below.
2. **The thread block at R13** (THREADS.md 2-3). Allocation regions and the chain heads move into
   the block, which changes the register convention in the kernel, `compiler.lisp` and CLC.
3. **TLS special bindings** (THREADS.md 4), in CLC's code generator and runtime.
4. **Threads and a preemptive scheduler on one CPU** (THREADS.md 6, 9, 10; OS.md 5-7). This needs
   pseudo-atomic allocation sequences, so that no raw or interior heap pointer is live in a
   register where a thread can be preempted, and a collector that scans every thread's stack,
   context and TLS area.
5. **SMP**: per-CPU blocks through GS, AP bring-up, IPIs and stop-the-world (OS.md 3, 8; GC.md 9.1).

Step 1, as built:
- The kernel installs interrupt gates for all 256 vectors. Vectors 32-255 have 16-byte stubs that
  push the vector and enter `:irq-common`. That routine builds a frame laid out like the context
  record of THREADS.md 9, with the vector and the CPU's frame after it, and runs on the interrupted
  stack (OS.md 4.3). Only the timer (`VEC_TIMER` #xF8) and the spurious vector (#xFF) are handled.
  Any other vector is counted, and acknowledged only if its in-service bit is set: Hyper-V's SINT2,
  which the VMBus code unmasks with auto-EOI, must not be acknowledged a second time.
- `:interrupt-setup` masks the 8259s and enables the local APIC: xAPIC through an uncached MMIO
  window, or x2APIC through MSRs if the firmware left it on. It masks LINT0 and the error,
  performance and thermal LVTs, calibrates the timer, starts it periodic at 1000 Hz with divide 1,
  and sets RFLAGS.IF before the kernel calls into Lisp (`kernel-program :interrupts`, default true).
  A trap that recovers through the REPL guard sets IF again, because the page fault that reports a
  stack overflow arrives through an interrupt gate.
- **Calibration** deviates from HAL.md 7.2, which asks for the HPET or PM timer and a median of
  three windows. One 50 ms window of PIT channel 2 measures the local APIC timer and the TSC
  together. Without a PIT, Hyper-V's frequency MSRs (0x40000022/0x40000023) are used, and with
  neither the kernel guesses 100 MHz. The PIT comes first because QEMU on the Windows Hypervisor
  Platform reports the Hyper-V MSRs too, while its APIC timer counts at a different rate from the
  one they give. No ACPI parsing is needed yet.
- Until step 5 brings per-CPU blocks, the timer state lives in an interrupt state block at static
  base + 12288 (`*interrupt-fields*`: tick count, APIC mode and base, counts per millisecond,
  calibration source, unexpected-vector count). It is exported as `GENERIC-INTERRUPT-STATE` and read
  by the CLC primitive `%interrupt-state`. The CLC runtime takes its TSC rate from this block, not
  from one second of the RTC. Ticks are for scheduling slices, not time: QEMU under TCG drops
  periodic ticks the slow guest has not taken yet. Time comes from the TSC.

Step 2, as built:
- R13 holds the running thread's block, laid out as THREADS.md 3 (`*thread-fields*` in
  kernel.lisp). Thread 0's block is 32 KiB from the boot heap, zeroed, with `self`,
  `lisp_thread` = NIL and `control_stack_high`. The kernel sets it up when the arena exists.
- The cons region is `cons_free`/`cons_end`: the nursery's cons half for thread 0, as R13/R14 were.
  Both compilers allocate a cons by loading `[R13]`, adding 16 and comparing with `[R13+8]`. They
  store the new free pointer only after the check passes, so the slow path has no bump to undo.
  R14 is no longer used, but stays reserved.
- CLC's unwind chain head moves from static base + 8192 to `catch_block` (+#x50). Its one chain
  holds catch, block/tagbody and unwind-protect entries, so `unwind_block` stays 0. Its binding
  chain head moves from static base + 8200 to `binding_sp` (+#x38). The records are still linked
  on the control stack, not on the separate binding stack of D19, and step 3 revisits them.
- CLC's values buffer (256 words) moves from static base + 8448 to the top 2 KiB of the TLS area,
  +#x7800. That leaves the TLS area 3808 slots (#x100-#x77F8) instead of the 4064 of THREADS.md 4.
  A host test (`thread-block-offsets`) checks that CLC's constants match the kernel's, since CLC's
  portable sources cannot name the kernel's.
- Every kernel now runs Lisp on its own stack: `stack-bytes` (8 MiB) of boot heap above an unmapped
  2 MiB guard page, as console kernels already did. Kernels without a console used to keep the
  firmware's stack. That stack lies in memory the boot heap reuses after ExitBootServices: it sat
  just above the GDT, IDT and IST stack. A runaway recursion grew it over the IDT, and with the
  timer on, the next tick jumped through a corrupted gate and the machine stopped without a message
  (seen as a hung self-host boot). Before step 1, nothing used the IDT, so the corruption never
  showed. Overflow is now the guard's page fault: `DJOS: stack overflow` (kernel test
  `stack-overflow-without-console`).
- The recursion was a self-hosting regression from the Quicklisp work, not from M5:
  `djos-system::%defpackage`, the host's compile-time effect of DEFPACKAGE in clc.lisp, was
  compiled into the target's compiler too. There it replaced the runtime's own `%defpackage` with
  one that evaluates DEFPACKAGE, which calls `%defpackage` again. It is now `#+sbcl`.
  `compile-file` on the target now honours `:print`: it names each toplevel form as it reaches it,
  which is how the form was found.

Step 3, as built (CLC; the old compiler has no special bindings):
- A symbol's TLS index is a byte offset into the thread block, kept in the high 32 bits of its
  header (THREADS.md 4, OBJECT-LAYOUT.md 7); widetags are compared by their low byte, so nothing
  else notices. A symbol gets its index the first time it is bound (`clc-tls-index`): one counter
  at static base + 8192, shared by every thread, starting at #x100 and failing with
  `:tls-exhausted` (error code 7) at the values buffer. There is no free list or TLS lock yet:
  symbols are never freed with an index (no immobile sweep), and until step 5 one CPU hands
  indexes out with interrupts unable to bind.
- Every thread's TLS cells start as the no-TLS-value marker. Reading a special (`clc-special-ref`)
  takes the thread's cell unless the symbol has no index or the cell holds the marker, then the
  global value cell; setting one (`clc-special-set`) writes the same place, with a card mark only
  for the global cell. BOUNDP, SET, MAKUNBOUND, SYMBOL-VALUE, and DEFVAR and DEFPARAMETER (compiled
  or interpreted) all go through these, as SBCL's do; DEFCONSTANT and the runtime's own
  bootstrapping still write the global cell.
- A binding record on the control stack is still (old value, symbol, link), but the old value is
  the thread's previous cell, and unbinding restores the cell through the symbol's index. The
  global value is never touched by a binding, so other threads keep seeing it.
- The collector scans the running thread's TLS area as roots, after the static roots. Step 4
  scans every thread's.
- The CLC-QEMU corpus `specials` checks bindings, SETQ, SET and MAKUNBOUND under a binding, PROGV
  with missing values, non-local exits, EVAL, DEFVAR/DEFPARAMETER under a binding, and two
  bindings that only the TLS area keeps alive through about 6 million conses of collections.

Step 4, as built (one CPU; CLC's runtime file `threads.lisp`):
- **Scheduling.** Threads form a ring through `next_thread`/`prev_thread`, with thread 0 in it from
  boot. The timer handler acknowledges the tick and counts down a 10-tick slice. When the slice runs
  out, it switches to the next running thread unless the interrupted code is pseudo-atomic. A
  switch saves the interrupted RSP in `saved_context` and loads the next thread's: the
  `:irq-common` frame is the context record of THREADS.md 9. A voluntary yield (`:thread-yield`,
  export `GENERIC-THREAD-YIELD`) is `int #xF1` (`VEC_IPI_RESCHED`), so both kinds of switch save the
  same frame. XMM registers are not saved, so CLC keeps every float in XMM inside one pseudo-atomic
  primitive.
- **Pseudo-atomic** (THREADS.md 6) is bit 0 of the block's word at +#x30. The timer sets bit 1
  instead of switching. Leaving clears bit 0, and if the word is then non-zero it calls
  `GENERIC-PA-YIELD`. CLC brackets every inline cons, every store with its card mark (a minor
  collection between them loses the young object), every float primitive and every primitive that
  holds an untagged or derived pointer (`%object-ref`, `%mem-ref*`, ...). Deviation: the kernel's
  own text (`:kernel-text-start` to `:kernel-text-end`) is never preempted, which makes the
  allocator, the collector and the loaders implicitly pseudo-atomic without marking them.
- **Threads.** `:thread-create` (export `GENERIC-THREAD-CREATE`; CLC `%thread-create`) carves a
  thread area from the boot heap above thread 0's stack, up to static space (`heap-next`,
  `heap-limit`): a 2 MiB unmapped guard, a 2 MiB stack, then the 32 KiB block. A dead thread's area
  goes on a free list for reuse. The first context returns to `:thread-start`, which calls the
  function. `:thread-exit` unlinks the thread, marks it dead (state 5) and switches away. A trap
  in a thread other than thread 0 recovers by ending the thread. A stack overflow there prints
  `DJOS: a thread's stack overflowed; the thread ends`.
- **The runtime API** (DJOS-SYSTEM, imported into COMMON-LISP-USER) follows SBCL:
  - `make-thread` (`:name`, `:arguments`), `join-thread` (`:default`), `thread-yield`,
    `thread-alive-p`, `current-thread`.
  - Mutexes: `grab-mutex`/`release-mutex`/`call-with-mutex`, with a word swapped by XCHG
    (`%swap-car-fixnum`; `clc-asm.lisp` encodes XCHG).
  - Waitqueues: `condition-wait`/`-notify`/`-broadcast`.
  - A thread's error ends it; `join-thread` then returns the default.
  - `sleep` yields while it waits.
- **Allocation.** The nursery's cons half is handed out in zeroed 64 KiB chunks (`:cons-refill`).
  Generation 0's cons free pointer is the end of the chunks handed out. Every thread's region is
  emptied after a nursery collection. Vectors still come from the one shared vector half, inside
  kernel text.
- **Roots** (THREADS.md 8). The collector scans:
  - Precisely: the running thread's stack (as before), and every thread's TLS area and
    `lisp_thread`.
  - Ambiguously: every other thread's stack from its saved context to its top, and every thread's
    values buffer. A thread preempted between returning values and reading them holds them only
    there: `floor` binds `truncate`'s remainder that way.

  Deviation from D24: an ambiguous word is not pinned. It is evacuated and rewritten, but only if it
  designates the start of an object in the generation being collected. For a cons that means below
  the cons free pointer. For a vector-shaped object it means found by walking from the
  first-object table's entry for its card, so the nursery now records every vector allocation in
  that table. Pinning would need page-granular promotion, which the copying collector lacks. A
  register holding an untagged or interior pointer is excluded by pseudo-atomic, not by the scan.
- **Forwarding keeps the reference's lowtag.** CLC builds a closure through an other-pointer and
  retags it at the end. A collection in between forwards the closure through the other-pointer, so
  the forwarding lookup now combines the copy's address with the lowtag of the reference being
  updated. It used to return the stored descriptor, which turned function references into
  other-pointers ("not of type FUNCTION").
- Two boot fixes surfaced on the way. `L"\warm.bundle"` moved to an odd address when the kernel's
  strings grew, and OVMF asserts that CHAR16 strings are aligned: it now has `(:align 8)`. The heap
  limit is computed before ExitBootServices, so it waits in the frame until static space is the
  kernel's.
- The CLC-QEMU test `threads` checks:
  - joined results;
  - preemption of two threads that never yield;
  - TLS isolation of specials;
  - a mutex held across yields;
  - four threads plus the main one consing lists, vectors and boxed doubles through about 1100
    collections with exact sums;
  - a failing thread and a stack overflow in a thread;
  - the switch count, and the ring back to one thread.

**Rejected.** Polled safepoints, which D6 and D24 already rejected. Swapping shallow bindings on
each context switch, which works on one CPU only.
