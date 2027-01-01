# Decisions D45, D47, D51, D54: Threads, Interrupts and the MADT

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
- The timer state lives in an interrupt state block at static
  base + 12288 (`*interrupt-fields*`: tick count, APIC mode and base, counts per millisecond,
  calibration source, unexpected-vector count). It is exported as `GENERIC-INTERRUPT-STATE` and read
  by the CLC primitive `interrupt-state-address`. The CLC runtime takes its TSC rate from this block, not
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
  +#x7800. That leaves the TLS area 3808 slots (#x100-#x77F8; 3802 from #x130 since D135; 3792 from #x180 since D196) instead of the original 4064.
  A host test (`thread-block-offsets`) checks that CLC's constants match the kernel's, since CLC's
  portable sources cannot name the kernel's.
- Every kernel now runs Lisp on its own stack: `stack-bytes` (16 MiB default) of boot heap above an unmapped
  2 MiB guard page, as console kernels already did. Kernels without a console used to keep the
  firmware's stack. That stack lies in memory the boot heap reuses after ExitBootServices: it sat
  just above the GDT, IDT and IST stack. A runaway recursion grew it over the IDT, and with the
  timer on, the next tick jumped through a corrupted gate and the machine stopped without a message
  (seen as a hung self-host boot). Before step 1, nothing used the IDT, so the corruption never
  showed. Overflow is now the guard's page fault: `DJOS: stack overflow` (kernel test
  `stack-overflow-without-console`).
- The recursion was a self-hosting regression from the Quicklisp work, not from M5:
  `djos-system::apply-package-options`, the host's compile-time effect of DEFPACKAGE in clc.lisp, was
  compiled into the target's compiler too. There it replaced the runtime's own `apply-package-options` with
  one that evaluates DEFPACKAGE, which calls `apply-package-options` again. It is now `#+sbcl`.
  `compile-file` on the target now honours `:print`: it names each toplevel form as it reaches it,
  which is how the form was found.

Step 3, as built (CLC; the old compiler has no special bindings):
- A symbol's TLS index is a byte offset into the thread block, kept in the high 32 bits of its
  header (THREADS.md 4, OBJECT-LAYOUT.md 7); widetags are compared by their low byte, so nothing
  else notices. A symbol gets its index the first time it is bound (`clc-tls-index`): one counter
  at static base + 8192, shared by every thread, starting at #x100 and failing with
  `:tls-exhausted` (error code 7) at the values buffer. There is no free list:
  symbols are never freed with an index (no immobile sweep). Step 5 adds a spinlock at static
  base + 8200, taken inside the pseudo-atomic section, and the symbol's header is checked again
  under it, so two CPUs binding the same new symbol agree on one index.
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
  same frame. D135 adds a private FXSAVE64 area below the saved frame.
- **Pseudo-atomic** (THREADS.md 6) is bit 0 of the block's word at +#x30. The timer sets bit 1
  instead of switching. Leaving clears bit 0, and if the word is then non-zero it calls
  `GENERIC-PA-YIELD`. CLC brackets every inline cons, every store with its card mark (a minor
  collection between them loses the young object), every float primitive and every primitive that
  holds an untagged or derived pointer (`%object-ref`, `%mem-ref*`, ...). Deviation: the kernel's
  own text (`:kernel-text-start` to `:kernel-text-end`) is never preempted, which makes the
  allocator, the collector and the loaders implicitly pseudo-atomic without marking them.
- **Threads.** `:thread-create` (export `GENERIC-THREAD-CREATE`; CLC `create-thread-block`) carves a
  thread area from the boot heap above thread 0's stack, up to static space (`heap-next`,
  `heap-limit`): a 2 MiB unmapped guard, a 4 MiB stack, then the 32 KiB block. A dead thread's area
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

Step 5, as built (SMP):
- **Per-CPU blocks** (OS.md 3.2). The BSP reserves 32 blocks of 36 KiB (`+max-cpus+`,
  `+cpu-block-bytes+`) from the boot heap and points IA32_GS_BASE at its own. A block holds:
  - its fields (`*cpu-fields*`: self, CPU id, APIC id, current thread, idle thread, slice, online,
    parked);
  - its own GDT and TSS (IST 1 on its own 16 KiB stack);
  - an idle thread block, a small stack for exiting threads, and the idle thread's 16 KiB stack.

  The running thread is the CPU's `current_thread`. Each thread block gains `:cpu` at +#xC0, the
  block of the CPU that runs it, or 0 if none does.
- **AP bring-up** (OS.md 3.1). The BSP finds the highest conventional page below 1 MiB in the UEFI
  memory map, copies a hand-encoded trampoline there, and patches it with the BSP's CR4, CR3, EFER
  and CR0 and the address of `:ap-entry`. LAP has no 16-bit mode. The trampoline goes from real
  mode straight to long mode. It then broadcasts INIT, waits 10 ms (not under a hypervisor, D238), and sends two SIPIs.
  - **Deviation** (kept by D51, which checks it): the APs are not started one by one from the ACPI MADT, because a broadcast to all but
    self reaches every enabled CPU. An AP takes the next block with LOCK XADD and halts if none is
    left.
  - Each AP then:
    - loads its own GDT and TSS, the BSP's IDT, GS, and R12;
    - enables its local APIC in the BSP's mode (xAPIC or x2APIC);
    - starts its timer at the BSP's calibration;
    - becomes its idle thread (`sti; hlt` in a loop).
  - The BSP waits until as many CPUs as the MADT lists are online (D238), or after 50 ms every AP that took a block, and prints `DJOS: N CPUs online`.
- **Scheduling.** There is one ring of threads under a raw spinlock (`:sched-lock`, taken with IF
  clear), with no run queues or priorities.
  - **Picking a thread.** A CPU whose slice runs out takes the next running thread that no CPU
    runs. The idle thread looks for work on every tick, starting at thread 0. A thread with nothing
    else to run keeps running.
  - **Exit.** A thread that exits moves to its CPU's exit stack. It makes the idle thread current
    before it frees its area, so the area can be reused at once.
  - **Timekeeping.** Only CPU 0 counts the global ticks.
- **The kernel lock.** One recursive lock (`:klock`/`:kunlock`) covers the allocator, the
  collector, thread areas, the DMA pool and the page tables; this is a deviation from OS.md 7's
  finer locks.
  - **Holding it.** It is held with IF clear, and the outermost holder's RFLAGS are restored on
    release.
  - **Waiting for it.** A waiter spins with its caller's IF in a marked region, where a stop IPI
    may park it: it holds nothing there.
  - **Page tables.** `map-mmio` takes its page tables from the shared `heap-next` instead of R15,
    which each thread only copies.
  - **Without a scheduler**, before boot completes, KLOCK and KUNLOCK do nothing.
- **Stop-the-world** (OS.md 8; GC.md 9.1). `:gc-cascade` and `gc-verify` call `:world-stop`:
  1. It sets `stop-requested` under the scheduler lock.
  2. It sends `VEC_IPI_STOP` (#xF0) to every other CPU that runs a thread that has not parked, and
     repeats in rounds until all have parked.  Between two rounds it looks at their `parked` flags
     after each of up to 20000 pauses, as `:tlb-shootdown` does (D117), and goes on when all are set.
  3. When the collection is over, `:world-start` clears the flag and waits for the parked CPUs to
     leave.

  On the stop IPI, or on a tick while a stop is pending, a thread parks with its interrupt frame as
  its saved context, so the collector scans and rewrites it like any preempted thread's:
  - A thread in a pseudo-atomic section sets PA_INTERRUPTED instead. It yields at the section's
    end, and a yield parks while a stop is pending.
  - A thread in kernel text is left alone, and the next round asks it again.
  - A thread spinning for the kernel lock parks at once.

  Idle CPUs are not stopped. They check the flag under the scheduler lock before they take a
  thread.
- **No TLB shootdown.** The kernel unmaps nothing after boot. Guard pages are never present, so no
  CPU caches a translation for them, and new MMIO mappings only add entries.
- A race showed up in `join-thread`. On SMP a thread can finish and be marked dead between the
  joiner's two reads. A dead block now counts as a trap only if `finished` is still false after
  the block is found gone.
- The CLC-QEMU test `threads-smp` runs the `threads` program under `-smp 4`, then six spinning
  threads that record their CPUs. It checks:
  - that four CPUs are online;
  - that threads ran on at least three of them;
  - every check of `threads`: exact sums through many stop-the-world collections, and mutex
    counts.

**Rejected.** Polled safepoints, which D6 and D24 already rejected. Swapping shallow bindings on
each context switch, which works on one CPU only.

## D47. Device interrupts wake blocked threads; drivers keep their device work in thread context (STRATEGY.md M6; OS.md 4.1, 5.1, 6.5; HAL.md 6.3-6.6; DRIVERS.md 2.6-2.7)
**Problem.** M6 asks for interrupt-driven drivers. Every CLC driver polled: `net-wait` spun
through the network, and the console spun on `input-poll`. A thread that waits for a device
therefore kept a CPU busy, and no thread could wait without running. OS.md 6.5 specifies
`block`/`wake` on wait queues. DRIVERS.md 2.6 specifies raw handlers that copy descriptors into
static rings, with deferred handlers after them.

**Decision.** Use one kernel mechanism, a blocking wait on a word, and keep raw handlers minimal:
- **Blocking.** `:wait-word` (export `GENERIC-WAIT-WORD`; CLC `%wait-word address value ticks`)
  blocks the running thread until the 32-bit word at ADDRESS differs from VALUE, or until TICKS
  ticks pass. The word lives in static or DMA memory, never the heap. The thread is BLOCKED
  (state 3), with `wait_address`, `wait_value` and `wait_deadline` in its block (+#xC8, +#xD0,
  +#xD8), and switches away by `VEC_IPI_RESCHED`.
- **Waking.** There are no wait queues: the scheduler wakes lazily. When a CPU looks for a thread
  (`runnable?` since D130, under the scheduler lock), a blocked thread whose word changed or whose
  deadline passed becomes running. A CPU whose only thread blocks runs its idle thread, and idle
  CPUs look on every tick. A wait may end early (a stop for a collection), so callers check again.
- **Device vectors.** Vectors 49-239 are handed out by `:allocate-vector` (export
  `GENERIC-ALLOCATE-VECTOR`, CLC `allocate-vector`) and never given back. Vector 48 is Hyper-V's
  SINT2. The raw handler of every vector in 48-239 does three things:
  1. It adds 1 to that vector's counter, a word at interrupt state + 1024 + 8 × vector
     (`interrupt-counter-address`, `interrupt-count`).
  2. It acknowledges the vector if it is in service. SINT2 is auto-EOI and must not be
     acknowledged twice.
  3. On an idle CPU, it looks for a thread to run at once.

  A driver's thread waits on that counter. It samples the counter before it polls the device, so
  an interrupt that arrives in between ends the wait at once.
- **Deviation from DRIVERS.md 2.6-2.7.** The raw handler neither touches the device nor copies
  descriptors. The waiting thread reads the device as it did when polling: the virtio used ring,
  or the UART's FIFO. With edge-triggered sources (MSI-X, ISA) nothing needs masking, and no
  driver code runs at interrupt time. Level-triggered lines are not supported yet.
- **virtio-net.** It takes a vector and points MSI-X table entry 0 at the boot CPU
  (`pci-msix-enable`; HAL.md 6.6). Its receive queue interrupts through entry 0, and the transmit
  queue keeps NO_INTERRUPT. `net-wait` blocks between frames for at most 10 ticks, so TCP
  retransmission still runs. Without MSI-X it polls as before.
- **COM1.** `console-interrupts-start`, called by the listener, routes ISA IRQ 4 through the I/O
  APIC to a vector (physical, fixed, edge, active high), and sets the UART's IER and MCR.OUT2.
  `console-read-byte` blocks on that counter for at most 10 ticks at a time. Between waits it
  polls the keyboards. The i8042's IRQ 1 is routed since D51, and the Hyper-V
  keyboard's SINT2 since D54. Deviation (lifted by D51): the I/O APIC is assumed at #xFEC00000
  with IRQ 4 on pin 4, as on QEMU's q35 and Hyper-V. It is checked by reading its version, not
  taken from the MADT.
- **`sleep`** blocks too, on vector 0's counter, which never changes, for at most 10 ticks at a
  time. Ticks only approximate real time: QEMU under TCG drops some.
- The old compiler's storage drivers (virtio-blk, StorVSC) stay polled. They run on the console
  kernel's single thread, which has nothing to do while it waits.

**Rejected.** Wait queues with explicit wakes from raw handlers: they need the handler to find
threads and take the scheduler lock at interrupt time. The lazy check costs a scan of the ring per
pick, which is small while threads are few. Deferred (L2) handlers: no driver needs work that
cannot wait for its own thread.

Verification: CLC-QEMU `blocking-waits` checks:
- a thread blocked on a DMA word wakes when the main thread writes it;
- a 50-tick bounded wait lasts 50-80 ticks;
- a spinner runs while the main thread sleeps;
- vectors 49 and 50 are handed out.

`virtio-net-ping` sees the NIC on vector 49 with interrupts counted. `genesis-disk-listener` reads
what is typed with COM1 interrupting (`(:CONSOLE-INTERRUPTS T)`). The network, thread and timer
tests pass unchanged.

## D51. The MADT routes device interrupts and lists the CPUs (HAL.md H2, 6.1, 6.3; M6)
**Problem.** D47 assumed the I/O APIC at #xFEC00000 with ISA IRQ 4 on pin 4,
which holds on QEMU's q35 and on Hyper-V but on nothing in general. D45
started the APs by broadcast and so did not know which CPUs the machine has.
HAL.md 6.1 takes the I/O APICs, their GSI ranges and the ISA overrides from
the MADT.
**Decision.**
- **The kernel** finds the ACPI RSDP before ExitBootServices: the ACPI 2.0
  entry of the UEFI configuration table, else the ACPI 1.0 one. It records
  the address at +48 of the boot information block.
- **Runtime file `clc-runtime/acpi.lisp`**, a warm module before `system`,
  checks the RSDP and walks the XSDT, or the RSDT before ACPI 2.0. Every
  table's checksum is checked. The tables are read in place, in the
  identity-mapped first 4 GiB.
- **`(madt)`** parses the MADT: local APIC and x2APIC entries (APIC ID,
  enabled, online-capable), I/O APICs (ID, address, GSI base, and the number
  of pins, from the I/O APIC's version register), ISA interrupt source
  overrides (GSI, polarity, trigger), NMI entries and the PC-AT flag.
- **`(route-gsi gsi vector &key apic-id polarity trigger)`** programs the
  redirection entry of the I/O APIC that owns the GSI: fixed delivery,
  physical destination, by default the boot CPU. `route-isa-irq` applies
  the override for an ISA IRQ first. COM1's IRQ 4 is routed this way; the
  old fixed address is used only when there is no MADT.
- **The PS/2 keyboard.** `keyboard-interrupts-start`, called by the
  listener after COM1, routes ISA IRQ 1 through the MADT to COM1's vector.
  It then sets bit 0 of the i8042's command byte (keyboard IRQ enable) and
  keeps the translation bit. A key now wakes the thread blocked in
  `console-read-byte`, which still reads the byte through the kernel's poll.
  Nothing happens without an i8042 (status port reads #xFF, as on Hyper-V
  generation 2).
- **`(machine-cpus)`** lists the MADT's CPUs, each marked enabled and online
  by matching its APIC ID against the kernel's per-CPU blocks.
- `acpi-tables`, `madt`, `machine-cpus` and `route-gsi` are in
  COMMON-LISP-USER.
**Rejected.** Starting the APs one by one from the MADT's list (INIT-SIPI per
APIC ID). The broadcast reaches every enabled CPU, the per-CPU block limit
stops extras, and `machine-cpus` shows any difference. Parsing the MADT in the
kernel's assembly. Copying the tables into the boot heap, as HAL.md H2 has it:
the firmware's ACPI memory is never reused, since only conventional memory is.
**Limitation.**
- Level-triggered GSIs are refused (D47's raw handlers do not quiet the
  device).
- The MADT's NMI entries are recorded but LINT0/1 are not programmed from
  them.
- Interrupts go to the boot CPU (no round-robin).
- Tables above 4 GiB are ignored.

## D54. The Hyper-V keyboard interrupts on the console's vector (DRIVERS.md 7a; M6)
**Problem.** Under Hyper-V the listener noticed the synthetic keyboard only by
polling between 10-tick waits. The keyboard channel's inbound ring was masked,
and SINT2, the VMBus SINT, interrupted on a vector of its own that nothing
waited on.
**Decision.**
- **Routing.** `keyboard-interrupts-start` (system.lisp), once COM1 has its
  vector, clears the keyboard ring's inbound interrupt mask, so the host
  signals when it adds a packet. It then writes SINT2 with the console's
  vector (auto-EOI). A key now wakes the thread in `console-read-byte` as
  COM1 and the i8042 do, and `*keyboard-routed*` is `:vmbus`.
- **The event flag.** The host raises the SINT only when it sets a clear bit
  in the SIEFP event flags: the channel's relid bit in SINT2's 256 bytes.
  So `console-read-byte` clears that flag (`*console-event-flag*`,
  address and mask) before it samples the counter and polls. A key that
  arrives after the clear sets the bit again and interrupts. The raw handler
  still touches nothing (D47).
- **The first try** left the flag set and got exactly one interrupt per boot.
**Rejected.**
- A vector of its own for SINT2, with the reader waiting on two words:
  `%wait-word` waits on one.
- Clearing the flag in the kernel's interrupt handler, which would make the
  raw handler device-specific.
**Limitation.**
- The flag is cleared by a read-modify-write that is not atomic. Other bits
  in the same word belong to channels that do not signal (StorVSC's
  inbound ring stays masked).
- VMBus messages also arrive on SINT2, so they wake the reader for nothing.

## D63. Each thread allocates small vectors, strings and closures from its own region, without the kernel lock (D45 step 5; GC.md 5; THREADS.md 3)
**Problem.** `:vector-alloc` and `:string-alloc`, which serve every vector, string and closure, took
the kernel lock for each object and zeroed it while holding the lock. Conses already came from a
per-thread region. Measured under `-smp 4` with WHPX, each thread making 1M objects and no
collection running:

| Objects | 1 thread | 2 threads | 4 threads |
|---|---|---|---|
| closures | 16 ms | 120 ms | 482 ms |
| `(vector i i)` | 44 ms | 167 ms | 542 ms |

Conses took 4, 6 and 8 ms.

**Decision.**
- The thread block's reserved `:boxed-free`/`:boxed-end` (THREADS.md 3) delimit the running thread's
  vector region: a piece of the nursery's vector half, `+vector-chunk-bytes+` (64 KiB) or what is
  left.
- **Fast path, no lock:** an object of at most `+vector-region-max+` (16 KiB) that fits is bumped
  from the region. Its header and length are written, then a filler header over the rest of the
  region, then `:note-object` for the object.
- **The region always parses:** the objects allocated, then one filler simple-vector of zeros. Its
  length is a fixnum count of words; sizes are multiples of 16, so the rest is 0 bytes or at least
  16.
- **Refill:** under the lock, the thread takes the region from generation 0's vector free pointer
  (`(gc-entry 0 24)`). It unlocks, then zeroes the region, writes the filler and notes it in the
  first-object table outside the lock.
  - A world stop never parks a thread in kernel text (`:irq-stop`), so no collection walks a region
    while its thread is filling it.
  - Only that thread writes the table entries for the region's cards.
- **The first-object table:** an entry for a card start inside the region's rest points at the
  region's start, an object start before it. `:gc-evacuate-ambiguous` walks forward from the entry,
  so it reaches any object of the region. Card scanning reads only older generations.
- **Everything else stays under the lock:** larger objects, a refill when the vector half cannot
  hold the object, and the collections themselves.
  - A larger object takes the lock only to bump the free pointer and write its header and length.
    Its contents are zeroed (`rep stosq`) after the lock is released, so one large array does not
    hold up every other thread's refill while it is zeroed.
- A nursery collection empties every thread's vector region, as it does the cons regions.
  `generation-bytes` 0 leaves out the running thread's unused region.
- **Against the specs:** GC.md 3.1 and THREADS.md 3 give a thread a boxed and an unboxed region.
  Here one region, the boxed fields, holds vectors, closures, strings and octet vectors alike,
  because the nursery has one vector half for both; `unboxed_free`/`unboxed_end` stay unused. GC.md
  3.1's fast path is inline code in a pseudo-atomic section; this one is a kernel routine, which a
  world stop does not interrupt.

**Result.** The same measurement:

| Objects | 1 thread | 2 threads | 4 threads |
|---|---|---|---|
| closures | 7 ms | 11 ms | 20 ms |
| `(vector i i)` | 34 ms | 37 ms | 39 ms |

CLC-QEMU `vector-regions-smp` runs 4 threads on 4 CPUs. Each keeps 300 small objects of known
contents per round, plus a 24 KiB vector on the locked path, among enough garbage for 172 nursery
collections. Every object stays exact.

**Limitation.**
- A thread's unused region is lost until the next nursery collection: up to 64 KiB a thread.
- Larger objects, the refills, the DMA pool and the page tables still share the one kernel lock.
- The 4-thread closure case is still about 3× the 1-thread one. What remains is memory bandwidth
  and, probably, WHPX backing guest pages on first touch, not the lock.

## D64. A page unmapped at run time is flushed lazily: a TLB generation each CPU catches up with before it switches to a thread (D45 step 5; OS.md 7)
**Problem.** `:thread-create` unmaps the 2 MiB guard page below each new thread area it carves from
the boot heap, while other CPUs run. `:unmap-2m` reloaded CR3 on its own CPU only. Another CPU
holding a translation for that page would let a stack overflow run through the guard instead of
faulting. It could hold one only from a speculative page walk, since the page lies above
everything the boot heap has handed out: improbable, but allowed by the architecture.

**Decision.**
- The interrupt state block has a TLB generation (`:tlb-generation`, offset 256). `:unmap-2m`
  increments it after its local flush; at run time it runs under the kernel lock.
- Each per-CPU block records the generation it last flushed at (`:tlb-generation`, #x78).
  `:irq-switch-to`, before it restores a thread's context, reloads CR3 if the CPU's generation is
  behind, and records the new one.
- **Why no IPI:** the only page unmapped at run time is a new area's guard. Only that area's thread
  can reach it, and that thread runs only after a switch to it on some CPU, which flushes first.
  This needs no IPI, so it cannot deadlock with a CPU spinning for the kernel lock with interrupts
  off.
- A reused area (`:free-areas`) keeps its unmapped guard and unmaps nothing.

**Result.** CLC-QEMU `tlb-generation-smp` (`-smp 4`):
- 6 threads on new areas make 6 unmaps, and 6 more on the reused areas none;
- no CPU is ever ahead of the generation;
- the CPUs that switched since have caught up. In one run, `(0 0 0 1)` showed one CPU behind until
  its next switch.

**Limitation.** Unmapping memory that running threads may be using (freeing heap or DMA pages)
still needs a synchronous shootdown IPI. Nothing does that yet. (D70 built the shootdown, and D116
made this unmap use it too.)

## D70. Memory regions: 4 KiB pages in a window of their own, protected and unmapped with a synchronous TLB shootdown; a fault in the window is a Lisp error (OS.md 8, 9.1; D64)
**Problem.** Programs need memory outside the Lisp heap, in pages whose protection they can change
and which they can give back: guard and no-access areas, buffers that must not move, code they
generate, device memory mapped by hand. The kernel mapped nothing at run time but 2 MiB guard
pages (D64), and had no way to make another CPU forget a translation before the page was reused.

**Decision.**
- **The window.** `+REGION-BASE+` = `0x0000_1000_0000_0000` (PML4 slot 32), 512 GiB
  (`+REGION-WINDOW-BYTES+`), below the physmap. Only regions use it, in 4 KiB pages; the kernel
  builds its page tables on demand. Each entry carries two software bits: `+pte-region+` (#x400,
  a region maps this page) and `+pte-owned+` (#x200, its frame is the pool's).
- **Frames** come from a pool in the boot heap: frames given back first, then the next of a 2 MiB
  chunk carved from `:heap-next` like a thread area. Frames are zeroed when handed out. The page
  tables of the window come from the same pool and stay. Interrupt fields: `:region-frames` (264,
  frames regions hold), `:frame-next`/`:frame-limit`, `:free-frames`, `:nx` (296), `:tlb-shootdowns` (304).
- **Exports**, under the kernel lock: `GENERIC-REGION-MAP` (pages from the pool or from a
  physical address; protection bits read, write, execute, uncached), `GENERIC-REGION-PROTECT`,
  `GENERIC-REGION-UNMAP`, `GENERIC-REGION-QUERY`. Mapping touches only entries that were not
  present, so it flushes nothing. Protecting flushes on every CPU before it returns. Unmapping
  first makes the entries not present, then shoots down, and only then frees the frames, so no CPU
  can reach a frame that is reused. CLC primitives `%region-map`, `%region-protect`,
  `%region-unmap`, `%region-query`, `region-window-base`, `region-window-bytes`.
- **NX.** `:interrupt-setup` sets EFER.NXE when CPUID 80000001h has it (`:nx` = 1); the APs copy
  the BSP's EFER. A page without execute permission has XD set.
- **Synchronous shootdown** (`:tlb-shootdown`, `IPI_TLB` = #xF2). It bumps D64's generation and
  flushes locally. Then, round after round, it sends `IPI_TLB` to each online CPU still behind,
  until every CPU has caught up. A CPU catches up in `:irq-tlb`, or in `:klock`'s spin loop: a
  CPU waiting for the kernel lock with interrupts off would otherwise deadlock the shootdown.
  World stops cannot interfere, as a collection holds the kernel lock first. After 5000 rounds it
  panics.
- **Faults.** A page fault whose address is in the window, taken outside kernel text while static
  root slot 14 holds a function, does not panic. The stub drops the thread's registers and
  pseudo-atomic flag. It pushes the error code, the address and the RIP on the thread's own stack,
  then resumes the thread at `:region-fault-entry`, which calls the function in slot 14. The access is
  **not resumed** (D73 later resumes it), as with SBCL's `memory-fault-error`: CLC's raw accessors run inside
  pseudo-atomic sections whose registers cannot be trusted mid-instruction. A handler may change
  the protection and try again.
- **Runtime** (`clc-runtime/regions.lisp`, warm module after `threads`): `make-memory-region`
  (`:protection` `:none`/`:read`/`:read-write`/`:read-execute`/`:read-write-execute`,
  `:physical`, `:uncached`), `protect-memory-region` (whole or `:start`/`:end`),
  `destroy-memory-region`, `memory-regions`, `memory-region-page`/`-protection`, the accessors
  `memory-region-ref8`/`16`/`32` and their `setf`s (bounds checked), `memory-region-octets` and
  `replace-memory-region`. The condition is `memory-fault-error` (address, access `:read`/`:write`/
  `:execute`, region or NIL, pc). The window's address space is first fit over released ranges.
  Every region is followed by an unmapped guard page. Kernel calls cover at most 512 pages, so the
  kernel lock is not held for long. The fault handler is installed at load and by an init hook.
  Images boot with no regions (`*boot-state*`).

**Result.** Two CLC-QEMU tests:
- `memory-regions` (25 checks) covers:
  - map, zero fill, reads and writes;
  - read-only, no-access and mixed protections, and retrying after a handler fixes the protection;
  - the guard page, NX, and executing once the page allows it;
  - destruction returns the frames (back to the baseline count) and the address is reused;
  - a 768-page region;
  - a region over a DMA block it doesn't own, and an uncached region;
  - an unhandled fault ends its thread only.
- `memory-regions-smp` (`-smp 4`, 29 checks): three threads on other CPUs keep reading a page
  whose translation they hold. Taking the permission away, then destroying the region, makes each
  of them fault on its next read.

**Limitations.**
- Regions do not survive an image.
- The pool's frames return to the pool, never to the boot heap.
- The window's page tables are never freed.
- Faults are not resumable.
- No PAT: uncached is PCD|PWT.
- Kernel text faulting in the window still panics.

## D73. Page faults in the region window are resumed: the kernel calls a Lisp handler on the faulting thread's stack, and regions are populated on demand (D70, D72; OS.md 9.1)
**Problem.** Under D70 a fault in the region window unwound as a `memory-fault-error`, and the
access never ran again. So nothing could be paged in on first touch. A region's every page had
to be mapped when it was made, and a mapped file (D72) was copied in whole when mapped and
written back whole, with no way to tell which pages had changed.

**Decision.** The faulting instruction runs again when the Lisp handler returns.
- **The stub** (`region-fault-check`, on the IST stack) takes a fault in the window, outside kernel
  text, while static root slot 14 holds a function, as before. It writes the error code, the
  address and the fault's interrupt frame (RIP, CS, RFLAGS, RSP, SS) below the thread's RSP. Then it
  IRETQs to `:region-fault-entry` with every register as at the fault. The IST stack is free
  again, so a fault inside the handler is taken like any other.
- **The entry** (`:region-fault-entry`, kernel text) pushes the 15 general registers
  (`*fault-saved-registers*`) and the thread's pseudo-atomic word, then clears that word.
  - It calls the function in slot 14 with the address, the error code and the RIP as fixnums.
  - When the function returns, the entry restores the pseudo-atomic word and the registers, and
    IRETQs to the faulting instruction with its RSP and RFLAGS.
  - When the function signals an error instead, it unwinds past the frame as under D70.
- **Why this is safe while the faulting code is pseudo-atomic.**
  - The handler is Lisp: it allocates, it can be preempted, and a collection can run.
  - The saved registers sit on the thread's stack, which the collector scans ambiguously, as it
    scans a preempted thread's saved context.
  - The accesses that fault (`%mem-ref8`... and `%mem-set8`..., `%call-unit-entry`) hold only an
    untagged address in the window, which is not a heap address, and tagged values. They hold no
    interior heap pointer.
  - Code that touches region memory must keep to that rule. It may hold floats in vector registers, which
    the entry saves since D242.
  - A deferred preemption (pseudo-atomic bit 1) is kept and honoured when the section ends.
- **The kernel's protect routine** skips pages no region maps instead of stopping at the first
  one, so a protection can cover a partly populated region.
- **Regions** (`regions.lisp`):
  - `make-memory-region :populate nil` maps no page until one is touched. Each page then gets a
    zeroed frame with its protection, recorded per page, so a protection given before the page
    is mapped is kept.
  - `:fill` (a pager, which implies `:populate nil`) is called as `(fill region offset address)`.
    The page is first mapped with no access and filled through its frame's identity-mapped
    physical address, so no other thread sees it half filled. Then it gets its protection.
  - `:fault-handler` is called as `(handler region offset access)` for a fault on a mapped page;
    the access is retried when it returns true. It may not be called for the same address more
    than 16 times in a row with nothing in the region changed (`+region-fault-repeats+`): a
    handler that answers without changing anything gets a `memory-fault-error`.
  - `release-memory-region-pages` unmaps a demand region's pages; the next touch zeroes or fills
    them again. `memory-region-populated-p` says whether a page is mapped.
  - Each region has a mutex: population, protection and destruction take it, so a page is filled
    once even when several CPUs touch it at the same time. A `:fill` must not touch its own
    region, as the mutex is not recursive.
- **Mapped files** (D72) are demand paged.
  - The region's pages are filled on first touch from the bytes read at `map-file`.
  - A shared (`:io`) mapping's pages are mapped read-only. The first write to one faults, and the
    handler marks the page dirty and makes it writable.
  - A sync writes back only the dirty pages: each is made read-only again before its bytes are
    read, so a write that comes meanwhile dirties it anew. An unchanged mapping writes nothing,
    and does not read the file.
  - `mapped-file-dirty-pages` lists the dirty pages.

**Result.**
- CLC-QEMU `page-faults` (`-smp 4`, 15 checks):
  - demand-zero pages, touched by the accessors, by a raw pseudo-atomic store, and by an access
    across two pages;
  - pages released and touched again, and a protection given before the page is mapped;
  - a pager filling eight pages once each;
  - a collection inside a fault (400,000 lists allocated by the pager), after which the faulting
    code's live objects are intact;
  - a fault handler opening pages for writing, and one answering without a change: an error after
    17 calls;
  - four threads on four CPUs touching one region of 64 pages: each page filled once.
- `memory-regions` (25), `memory-regions-smp` (29) and `mapped-files` (23) pass. `mapped-files`
  now also checks lazy filling, dirty pages, a sync of nothing, and re-dirtying after a sync.

**Limitations.**
- Only region-window faults are resumed. A fault in kernel text panics as before, for example
  `%kernel-crc32` over a page not mapped yet.
- No eviction under memory pressure: pages go back only through `release-memory-region-pages` or
  when the region is destroyed.
- A mapped file's bytes are still read whole when it is mapped (volumes read files whole, D50),
  and a sync stores the whole file.

## D78. I/O completion ports: FIFO packets, LIFO waiters, a concurrency ceiling, and I/O issued to a port's own thread
**Problem.** Work arriving from I/O was handled by whichever thread waited on it, with nothing to
limit how many threads ran it at once. A spec asked for completion ports in the manner of Windows
NT. Completed operations queue as packets on a port. Worker threads take packets from the port,
the most recently idle worker first. The port counts its running workers against a ceiling. A
packet's context can be a continuation, which the worker resumes directly.

**Decision.** Runtime file **`clc-runtime/completion-ports.lisp`**, a warm module after `threads`.
- **The port.** A completion port has:
  - a lock, which is a mutex;
  - a FIFO queue of `completion` packets, each with a key, a byte count, a context and an optional
    `io-status`;
  - a LIFO stack of waiters;
  - the list of threads it counts as running, and its concurrency ceiling.
- **Posting.** `post-completion` queues a packet, then dispatches: while the queue and the stack
  are both non-empty and the running count is below the ceiling, the oldest packet goes to the
  latest waiter.
- **Taking.** `get-completion` removes the calling thread from the running list. Below the ceiling,
  it takes the oldest packet; otherwise it pushes itself on the stack and blocks. A timeout is in
  seconds: NIL waits as long as it takes, and 0 does not wait.
- **Blocking.** A waiter blocks in the kernel, through `%wait-word` (D47), on a wake word lent to it
  from a pool of DMA words. The pool is `*wake-words*`, which is per-boot state.
  - The poster sets the waiter's packet under the lock, and only then changes the word, so a woken
    worker already holds its packet.
  - `leave-completion-port` frees a slot, and so does a counted thread that ends: dispatch then
    gives queued packets to waiters.
- **Requests.** `issue-io` hands an operation to the port's I/O thread and returns at once with a
  `:pending` `io-status`. Operations run in the order issued. `complete-io` records the result
  (`:success` with the operation's values, the first being the byte count when it is an integer,
  or `:error` with the condition) and posts the packet. `close-completion-port` stops the I/O
  thread.
- **Workers.** `run-completion-worker` is a worker loop: it calls each packet's context when that is
  a function, until its `:until` predicate is true.

**The spec's own algorithm, corrected.**
- It lowers the running count on every get. A thread the port did not count would drive the count
  negative. Here, only a counted thread gives up its slot.
- A waiter that timed out removed itself without looking for a packet. A poster that handed it one
  between the timeout and the lock lost that packet. Here, the waiter checks under the lock first.
- A thread finding queued packets took one regardless of the ceiling. Here, it takes one only below
  the ceiling, and otherwise waits.
- A slot freed without a post (a worker leaving the port, or its thread ending) did not wake a
  waiter while packets stayed queued. Here, it does.

**Not taken from the spec.**
- **IRP driver stacks, MDLs, DPCs and APCs.** DJOS drivers are Lisp functions that block their own
  thread on interrupt counters (D47), and their transfers already use DMA memory outside the heap.
  Asynchrony comes from the port's I/O thread instead: the caller does not wait, and that thread
  does.
- **A spinlock.** The port's lock is a mutex, which yields while it is held.

**Result.** CLC-QEMU `completion-ports` (`-smp 4`, 12 checks) passes under WHPX:
- 20 packets come out in order, and timeouts return NIL after their time;
- the later of two waiters gets the first packet;
- six workers on a port of concurrency 2 never run more than two packets at once;
- a counted thread that ends frees its slot;
- three issued requests (a slow read with a continuation, a failure, a write with two values)
  return `:pending` at once and come back in order with their statuses;
- 2,000 packets against six workers polling with 1 ms timeouts arrive exactly once each.

**Limitations.**
- A port has a single I/O thread, so issued operations run one at a time.
- The running count is not lowered while a worker blocks elsewhere. NT lowers it when a counted
  thread waits on something else, which lets another worker in.
- Wake-word pages are never returned to the DMA pool; their words are reused.

## D79. Driver failures are contained in software; D24's single privilege level stays
**Problem.** A spec proposed isolating device drivers in their own privilege ring: ring 1 with a
TSS I/O permission bitmap and call gates, or VMX non-root. A crashing driver was to fault into
ring 0, which would end its requests and keep the system running. That reverses D24 (single
address space, ring 0 only), and on x86-64 ring 1 isolates nothing in memory: paging treats CPL 0-2
all as supervisor. Real isolation would need a page-table hierarchy per driver, out of reach of the
shared heap that DJOS drivers allocate in, mark cards in and are collected from. The failure DJOS
actually had was narrower:
- any CPU exception other than a stack overflow or a region fault (D70, D73) halted the machine,
  whichever thread took it;
- a mutex held by a thread that ended stayed held for good;
- a completion port whose I/O thread ended left its request pending for good.

**Decision.** D24 stays, and the containment is done in software at three levels.
- **Kernel (`:isr-common`).** An exception ends only the thread that took it, through
  `:trap-recover` and `:thread-exit`, as a stack overflow already did, when all of these hold:
  - the scheduler runs;
  - the thread is not thread 0;
  - the vector is one the program's own code can raise: #DE, #BP, #OF, #BR, #UD, #NM, #NP, #SS,
    #GP, #PF, #MF, #AC or #XM;
  - the saved RIP is outside kernel text.

  The serial line says `DJOS: a thread took exception N at RIP r, CR2 c; the thread ends`.
  Everything else still panics: thread 0, NMI, #DF, #MC, and any exception in kernel text, where
  the kernel lock or the scheduler lock may be held.
- **Mutexes (threads.lisp).** A thread waiting for a mutex whose owner has ended (`thread-done-p`)
  takes the hold over, under a separate `recovery` word that only one thread holds at a time. The
  mutex's word stays 1 throughout, so no other thread can have taken it meanwhile.
  `mutex-abandoned` counts these takeovers, so the new owner can tell that the data the mutex
  guards may be half changed.
- **Completion ports (D78).**
  - An operation's `serious-condition` ends its request with `:error`.
  - If the I/O thread itself ends (`check-io-thread`, run when a thread next uses the port, and
    every 10 ms by waiters), the request it was running fails with a `driver-failure` condition,
    posted before any later packet. A new I/O thread then runs the requests issued after it.

**Rejected.** Hardware rings for drivers: ring 1 without its own page tables (the I/O bitmap only,
memory unprotected), and per-driver page tables or VMX (a different OS: drivers outside the heap,
IPC for every buffer).

**Result.** CLC-QEMU `driver-failures` (`-smp 2`, 10 checks) passes under WHPX:
- a #GP (a non-canonical address) and a #PF (an unmapped address) in threads end those threads
  only;
- a mutex whose owner crashed is taken over (`mutex-abandoned` 1) and used again;
- a completion port's I/O thread crashing in its second request gives packets `:before`, `:crash`
  and `:after` in order, with statuses `:success`, `:error` (a `driver-failure`) and `:success`;
  later requests run on a new I/O thread;
- threads and collections go on, and nothing panics.

**Limitations.**
- A thread that ends between taking a mutex's word and recording itself as owner leaves the mutex
  held.
- A dead driver's device is not reset: whatever was in flight on it is the next owner's to sort
  out.
- Thread 0's exceptions still halt the machine.

## D80. Security descriptors and capabilities: NT's policy face over object capabilities
**Problem.** DJOS had no notion of who may do what to an object. A spec proposed two faces:
- object capabilities: unforgeable tokens that carry rights, derived with fewer rights, and
  revocable;
- Windows NT security descriptors (SIDs, a DACL, a SACL, an access check), for compatibility with
  NT's formats and drivers.

Its pseudocode had flaws:
- its loop evaluates ACEs in list order, so an allow ACE listed before a deny lets a denied right
  through, though the spec says denies come first;
- it maps no generic rights;
- its bit diagram puts the standard rights in bits 8-15, where NT keeps them in bits 16-20;
- its NULL DACL is the default, so an object without a policy is open to everyone.

**Decision.** Runtime file **`clc-runtime/security.lisp`** (a warm module after
`completion-ports`), in portable Common Lisp. The host loads it into DJOS-SECURITY to test it
(`clc-security.lisp`).
- **Masks.** NT's layout and values: the object's own rights in bits 0-15, `DELETE` through
  `SYNCHRONIZE` in 16-20, `ACCESS_SYSTEM_SECURITY` in 24, `MAXIMUM_ALLOWED` in 25, and the generic
  rights in 28-31. `access-mask` also takes keywords. Generic rights in requests and in ACEs are
  mapped through a `generic-mapping` (files' and devices': NT's `FILE_GENERIC_*`).
- **SIDs.** NT's string form and the well-known abbreviations SY, BA, BU, WD, CO and AU.
  Descriptors read and write NT's self-relative binary form (`parse-security-descriptor`,
  `security-descriptor-bytes`). Windows' own encodings parse and are written back byte for byte,
  and the components come in Windows' order: owner, group, SACL, DACL.
- **The access check.**
  - It makes two passes: every deny ACE, then every allow ACE, so list order cannot matter.
    `make-acl` also stores denies first.
  - A requested right matching any deny refuses the whole request; `MAXIMUM_ALLOWED` instead
    removes the denied rights.
  - The owner always keeps `READ_CONTROL` and `WRITE_DAC`, against any deny, so an owner cannot be
    locked out of its own descriptor.
  - A NULL DACL must be asked for (`:null`). The default DACL gives `GENERIC_ALL` to the owner and
    LOCAL SYSTEM, and an empty DACL allows only the owner's rights.
  - `ACCESS_SYSTEM_SECURITY` needs the context's `:security` privilege, never an ACE.
  - Audit ACEs call `*audit-hook*` on the outcome their flags name.
  - Devices get `device-security-descriptor`: GENERIC_ALL for LOCAL SYSTEM and the Administrators,
    nothing for anyone else.
- **Capabilities.**
  - `open-object` turns an access check into a `capability`. Its object is reachable only through
    `capability-object`, which checks validity and the rights a use needs; there is no plain
    accessor for the object.
  - `attenuate-capability` derives a capability with a subset of the rights. Asking for a right
    the parent lacks is an `access-denied` error, and so is asking for transferability the parent
    lacks.
  - `revoke-capability` invalidates a capability and, by ancestry, everything derived from it.
- **Security contexts.** A context holds a user, groups (Everyone always among them) and
  privileges (`:security`, `:take-ownership`). It keeps a handle table whose handles carry a
  generation, so a handle to a closed slot is refused even after the slot is reused.
  `transfer-handle` moves only transferable capabilities. `set-dacl` and `set-owner` work through
  a capability holding `WRITE_DAC` and `WRITE_OWNER`; a new owner must be the caller or one of its
  groups, unless the caller has `:take-ownership`.

**What it is not.** DJOS keeps one address space and one privilege level (D24, D79). So this is a
discipline the system's code keeps, not a barrier against hostile code: code that may use the raw
memory primitives can reach any object. Objects carry no descriptor in their headers, and the
existing drivers, volumes and files do not check capabilities yet. A subsystem opts in by keeping
a descriptor for its objects and handing out capabilities.

**Result.**
- CLC host tests:
  - `security-sids-and-binary-form` (15 checks): three descriptors encoded by Windows'
    `RawSecurityDescriptor` parse and are written back byte for byte, and one built with the API
    encodes as Windows encodes the same SDDL;
  - `security-access-check` (22 checks);
  - `security-access-check-model`: 20,000 random DACLs, contexts and requests agree with a
    set-based model, grant exactly what was asked, and give the same answer for every order of the
    ACEs. An allow-first single pass fails it;
  - `security-capabilities` (22 checks): 5,000 random derivation chains never escalate and are
    always refused beyond the parent's rights; revocation reaches derived capabilities; stale
    handles are refused; an owner restores its own DACL after a deny-all.
- CLC-QEMU `security-on-target`: the same module compiled by CLC gives the same results on the
  target.

**Limitations.**
- No inheritance of ACEs to new child objects. The inheritance flags are kept, and
  `:inherit-only` ACEs are skipped in checks.
- No object or callback ACE types.
- No SDDL parser.

## D82. Graphics: a framebuffer from the Bochs VGA or the GOP mode, a back buffer flushed by dirty rectangle, a text terminal (DRIVERS.md 6)
**Problem.** The kernel's text console draws on the GOP framebuffer the UEFI stage found, but the
runtime could not draw: it did not know where the framebuffer is, could not change the mode, and
had no way to compose pixels before showing them. A spec proposed two tiers. Tier 0 is the GOP
framebuffer handed over at boot. Tier 1 is mode setting: Bochs DISPI ports under QEMU, and "PCI
1414:5353, the Hyper-V synthetic video" under Hyper-V. It also proposed a write-combining mapping
through the PAT, a back buffer with dirty rectangles flushed at 60 Hz, and an 8x16 glyph blitter.

Some of it does not hold:
- PCI 1414:5353 is the emulated S3 adapter of a generation 1 VM. A generation 2 VM, the only kind
  a UEFI application like DJOS boots in, has no such PCI device. Its synthetic video is a VMBus
  device whose mode changes are messages of its own protocol.
- Write-combining pays off when stores cross PCIe to a real GPU's aperture. Under QEMU and Hyper-V
  the framebuffer is guest memory the host reads, so the boot page tables' write-back mapping is
  coherent and already the fastest.

**Decision.** Runtime file `clc-runtime/graphics.lisp`, a warm module after `net` (it uses net's PCI
configuration functions).
- `framebuffer` finds the display once (a boot-state variable).
  - Under QEMU it is the Bochs VGA (PCI 1234:1111, QEMU's default `-vga std`, which OVMF's GOP
    drives): BAR 0 is the framebuffer, and the DISPI registers (ports #x1CE/#x1CF, ID #xB0C0-#xB0CF)
    give the mode.
  - Elsewhere, Hyper-V included, it is the GOP mode a console kernel recorded in the console block.
    The kernel now records the pixel format too (field `:pixel-format`, +208).
  - `set-framebuffer-mode` changes a Bochs framebuffer's mode: 32 bits a pixel, checked against the
    device's video memory. It clears the console block's framebuffer flag, since the kernel's text
    grid was laid out for the old mode. A GOP framebuffer refuses: mode setting under Hyper-V would
    need the synthetic video's VMBus protocol, which is not implemented.
  - Pixels are BGRX or RGBX; `rgb` makes one in the framebuffer's format.
  - The framebuffer stays mapped as the boot page tables map it (identity, write-back, below 4 GiB);
    one above 4 GiB is mapped uncached with `%map-mmio`.
- A `canvas` is the back buffer: an `(unsigned-byte 8)` array in the heap, 4 bytes a pixel.
  `fill-rectangle`, `draw-pixel`, `draw-character` and `draw-string` (the kernel's 8x16 font, kernel
  export `GENERIC-CONSOLE-FONT`, now in every kernel, codes 32-126) widen its dirty rectangle.
  `flush-canvas` copies only that rectangle, a row at a time, and clears it.
  `start-canvas-flusher` flushes from a thread every 1/60 s. A mutex per canvas serializes drawing
  and flushing.
- Two CLC primitives do the per-pixel work: `%octets-fill32` stores a 32-bit value COUNT times into
  an octet vector, and `%octets-to-memory` copies 32-bit words from one to an address outside the
  heap. Each loop is one pseudo-atomic section, since it holds an interior pointer.
- A `terminal` is a character grid on a canvas: it writes, wraps, and scrolls by moving the canvas's
  pixel rows up.

**Consequences.**
- A program can draw and change the mode under QEMU, and draw in the boot mode under Hyper-V.
- The kernel's console and a canvas both draw on the same framebuffer unless the mode changes: the
  last flush wins on the screen.
- Not done: write-combining (a PAT entry, worth it only on real hardware), Hyper-V synthetic video
  mode setting (VMBus), hardware cursors and acceleration, ANSI escapes in the terminal.
- Tests: CLC-QEMU `graphics-bochs` changes the mode to 640x480, draws, checks every pixel of the
  framebuffer against the canvas and the dirty rectangles, scrolls the terminal and runs the
  flusher. QEMU screendumps taken through the monitor show the mode, the colours and the text.
  `genesis-disk-listener` reads the GOP mode a console kernel recorded.

## D83. The runlight: the kernel paints the machine's state into a corner of the framebuffer (D82)
**Problem.** Nothing on the screen said what the machine was doing: running Lisp, servicing
interrupts, waiting for a device, collecting, or idle. A spec asked for a Lisp Machine runlight: a
letter in the screen's corner, written straight into the framebuffer so that it keeps working when
the system is hung or thrashing, with no lock, no consing and no back buffer, from any context.
Its hooks assume rings, though: "S" at SYSCALL entry and "U" before SYSRET. DJOS has a single
privilege level (D24) and no system calls.

**Decision.** The kernel paints it (`runlight-routines`).
- A pill the size of a text cell (10x20 since D225; first 12x20) in the bottom right corner shows the glyph of the state:
  - λ (green): Lisp code, a lower case lambda;
  - S (cyan): an interrupt handler or the scheduler;
  - I (amber): a driver's request;
  - G (red): a collection;
  - a dim λ on grey: the CPU is idle. It was first a blank dark grey pill, nearly invisible on the
    black console, and at an idle listener the light shows idle almost all the time.
- `:runlight-show` (state in AL) stores straight into the framebuffer, and only when the state
  shown changes. It keeps every register but the flags, takes no lock, and conses nothing.
- It counts the paints of each state. Its fields are in the console block from +2048: on, the
  pill's address, stride, pixel format, state shown, counts.
- Each thread's own state is thread field `:runlight` (+#x70): 0 for a new thread, 4 for an idle
  thread.
- Where it is painted:
  - interrupt entry (`:irq-common`) paints S;
  - `:irq-return` paints the state of the thread it resumes, found through the R13 in the frame,
    so a switch shows the new thread;
  - a collection paints G after `:world-stop` and the thread's state before `:world-start`;
  - the idle loop sets its state and paints it before `hlt`.
- Lisp sets a thread's state with the CLC primitive `%runlight` (export `GENERIC-RUNLIGHT`).
  `call-with-runlight` (system.lisp) shows a state around a function and restores the old one.
  The drivers' request paths call it with I: `block-request`, which serves virtio-blk, NVMe and
  StorVSC, then `nic-send` and `net-wait`.
- A console kernel shows the light from boot on its GOP framebuffer (`:runlight-start`, after
  thread 0 exists and before interrupts are on). `runlight-on` (graphics.lisp) places it on any
  framebuffer, `set-framebuffer-mode` moves it, and `runlight-off` and `runlight-counts` are there
  too.
- Each state's glyph is a 40-byte bitmap in the kernel (`:runlight-bitmaps`, no SIMD constants).
  S, I and G are the console font's. Lisp's λ is the font's too, drawn by hand
  (`djos-font:*lambda-glyph*`, D225). Painting the 200 pixels takes about a microsecond, twice a timer tick.

**Consequences.**
- Under load the pill flickers between U and S, as a runlight does. A hung machine leaves its last
  state on the screen, and one whose timer still runs keeps showing it.
- The machine has one light, so CPUs race for it: the last paint wins, and a pill may briefly mix
  two glyphs until the next change.
- Text or a canvas flush that overwrites the pill is repaired at the next state change, at the
  latest the next timer tick.
- Kernel services that Lisp calls directly (allocation slow paths, thread creation) show λ, not S:
  only interrupts and the scheduler count as system.
- Tests: CLC-QEMU `graphics-bochs` turns the light on over the Bochs framebuffer. It reads the
  pill's colours (λ, then I inside `call-with-runlight`), and checks that consing makes the G count
  rise, sleeping the idle count, and time the S count. The screendump shows the idle pill's dim λ (or an interrupt's S).
  `genesis-disk-listener` finds a console kernel's light on, with idle and S paints counted.

## D84. Keyboard layouts: a table pair per layout in the kernel, chosen by a console field (DRIVERS.md 7, 7a)
**Problem.** The PS/2 keyboard and the Hyper-V synthetic keyboard deliver scan codes: key
positions, not characters. The kernel translated them with one US QWERTY table pair (`:scancode-char`),
so on a host keyboard laid out otherwise, the VM window typed the wrong characters. The user types
a modified Dvorak (as revised on 2026-12-12; the first version put the parentheses on Dvorak's
bracket keys):
- the two keys right of L, Dvorak's `/` `?` and `=` `+`, give `(` `[` and `)` `]`;
- the top row's last two keys, Dvorak's `[` `{` and `]` `}`, give `/` `?` and `=` `+`;
- shift-9 and shift-0 give `{` and `}` instead of `(` and `)`.

So the parentheses are unshifted, on the home row's right, and every character of the US layout
is still on exactly one key.

**Decision.**
- `*keyboard-layouts*` (kernel.lisp) lists each layout as its four rows of keys, unshifted and
  shifted. The layouts are `:qwerty`, and `:lisp-dvorak`, which is Dvorak with the keys above
  changed.
- Every console kernel carries a table pair per layout, one after another. Console field `:keymap`
  (+216) holds the layout's index, and `:scancode-char` adds 256 times it to the table it looks up.
- `*keyboard-layout*` (default `:qwerty`) is the layout a kernel starts in. It is set in the
  console block at boot.
- `build.lisp` sets it for the disks it writes: the environment variable `DJOS_KEYBOARD`
  (`qwerty`, `lisp-dvorak`), else `:lisp-dvorak`. Test builds stay QWERTY, since QEMU's `sendkey`
  names QWERTY keys.
- The runtime's `keyboard-layout` and `set-keyboard-layout` (system.lisp) read and change the
  field.
- COM1 input is not translated: a terminal sends characters, laid out by the host.

**Consequences.**
- Caps Lock, Shift and Ctrl work as before. Ctrl acts on the character the layout gives, so
  Dvorak's Ctrl+C is the key labelled J on QWERTY.
- A new layout is a new entry in `*keyboard-layouts*` and in the runtime's `*console-keyboard-layouts*`,
  in the same order.
- Tests:
  - OS `keymap-lisp-dvorak` checks the exchanged keys and that the layout has every character of
    the US layout, once.
  - CLC-QEMU `genesis-disk-listener` switches to `:lisp-dvorak` and types, through QEMU's PS/2
    keyboard, the keys that give `(list :dvorak (+ 1 2))` in it (`[pg;k Zh.soav [+ 1 2]]` on
    QWERTY, computed from the layout by `layout-keys`), and reads `(:DVORAK 3)`.

## D85. Foreign programs in ring 3: an address space per process, the kernel behind a slot-511 entry area, and no kernel access to user addresses (proposed; amends D24 for foreign code only)
**Status.** Proposed; steps 1-4 built (2026-12-12, validation-kernel-and-compiler.md). As built in
step 4: ring 3's x87/SSE state (FXSAVE64, 512 bytes) sits at the very top of the thread's kernel
stack, above its user frame (together `+user-area-bytes+`, which no collection scans); every entry
from ring 3 saves it and loads MXCSR's default for Lisp, every exit restores it and writes
IA32_FS_BASE from the thread's `:fs-base`, so a switch between threads needs no work of its own.
`GENERIC-USER-COPY` holds `:klock` for the whole copy. SMEP and SMAP are set wherever CPUID
offers them; QEMU's default CPU model under WHPX offers neither, so the tests that need them ask
for `-cpu max`. Descriptors are read whole at `open` and written back whole at `close`, as CL's
file streams do; `munmap` and `mprotect` succeed without changing anything until step 5. As built
in step 3: the SYSCALL frame's vector slot is 0; instead of RBP = 0, the stub
pushes a zero saved RBP and return address and points RBP at them, which ends the frame-pointer
chain the same way and lets it restore RSP; R15 is the boot heap's `:heap-next`, as on the APs;
the dispatcher (static root slot 15) returns the result or NIL, which ends the thread; and Lisp
reached ring-3 memory through the identity addresses of its frames (`GENERIC-USER-QUERY`) until
step 4's `GENERIC-USER-COPY` replaced that. D24 carries an amendment naming this exception, and OS.md 15 states it.

**Problem.** DJOS runs only Lisp, in ring 0, in one address space (D24). Running a foreign program,
a statically linked x86-64 Linux ELF executable (`ET_EXEC` at `#x400000`, glibc or Go), needs
ring 3, an address space of its own and system calls. The kernel is not ready for any of these:
- The GDT has only kernel code `#x08`, data `#x10` and the TSS `#x18`; the TSS sets only IST 1
  (#DF, #PF); the SYSCALL MSRs are never set; no page has U/S set; CR4.SMEP and CR4.SMAP are off.
- The kernel image, the boot heap (page tables, IDT, thread areas, DMA pool, frames), static space
  and the arena all lie in PML4 slot 0, identity-mapped with 2 MiB pages. That is where an
  `ET_EXEC` program must be loaded.
- `:irq-common` and `:isr-common` assume every interrupted frame is a Lisp thread's:
  - they use `cpu-field` (GS) at once, and GS is never swapped;
  - `:irq-return` dereferences the saved R13 as a thread block, for the runlight;
  - preemption, parking and D79's containment test the saved RIP against kernel text and
    `:klock-spin-start..end`, ranges a user RIP can fall into.
- The collector rewrites ambiguous stack words that designate an object start (no pinning), and a
  parked thread's saved context is its interrupt frame, so user registers saved there would be
  rewritten.

**Decision.** Lisp stays in ring 0 with its single heap. Only foreign programs run in ring 3.
- **Processes.** A process is a DJOS thread (one per process to begin with) with:
  - a thread field `:cr3` (0 for a Lisp thread);
  - its thread area's stack as its kernel stack;
  - a process object in Lisp (address space, descriptor table, exit status).

  User memory never holds a reference to a heap object.
- **Address spaces.**
  - A process's PML4 owns slot 0, in 4 KiB pages with U/S set, from `:frame-allocate` (boot-heap
    frames below 4 GiB).
  - Its only other entry is slot 511, the **entry area**, which every PML4, the kernel's included,
    shares. The entry area holds:
    - each CPU's block (#x9000 bytes: GDT, TSS, IST stack, fields), mapped supervisor-only;
    - the IDT;
    - the kernel image's text, with the entry stubs.
  - GS base becomes the CPU block's entry-area address, so `cpu-field` is unchanged and works
    under either CR3. The CPU block gains fields `:kernel-cr3`, `:entry-stack` and
    `:user-rsp`.
  - The IDT gates, LSTAR, GDTR, IDTR and the TSS descriptor point into the entry area.
  - The kernel always runs on the kernel's PML4. A process's CR3 is loaded only on the way out to
    ring 3. `:irq-switch-to` loads no CR3.
- **Entry from ring 3** (interrupt, exception or SYSCALL):
  1. TSS.RSP0 is fixed, one per CPU: a small entry stack in the CPU block.
  2. An entry-area stub that sees CPL 3 in the saved CS does `swapgs`, loads `:kernel-cr3` and
     copies the hardware frame (and the vector and error code) to the top of
     `(cpu-field :current-thread)`'s kernel stack.
  3. It then switches RSP there and jumps to `:irq-common` or `:isr-common` at their kernel-image
     addresses, so that kernel-text range checks see the usual RIPs.
  4. Entries from CPL 0 skip all of this.
  5. A #PF from ring 3 leaves IST 1 the same way, so its handling may block.
  6. SYSCALL's stub builds a frame laid out exactly like `:irq-common`'s, so every user frame has
     one size and syscalls return through `:irq-return`.
- **Exit to ring 3.** When the saved CS has CPL 3, `:irq-return`:
  1. copies the IRET frame to the entry stack;
  2. restores the general registers;
  3. loads the thread's `:cr3`;
  4. does `swapgs`;
  5. does `iretq`.

  `IA32_KERNEL_GS_BASE` starts at 0 on every CPU. Ring 3 cannot change it, so the swap pair
  stays consistent.
- **The common entry learns about user frames.** In `:irq-common` and `:isr-common`:
  - the CPL check and `swapgs` come before anything else, `:runlight-show` included;
  - every RIP range test (kernel text, the lock spin, D79's test) applies only to CPL 0 frames;
  - the runlight reads `(cpu-field :current-thread)`, not the frame's R13.

  An exception from ring 3 ends the process, never the machine (D79's rule, applied without its
  kernel-text and thread-0 conditions).
- **System calls.** The SYSCALL stub, after the entry above:
  1. sets R13 to the thread block, R12 to the card-table base and RBP to 0;
  2. enables interrupts;
  3. calls a Lisp dispatcher, which runs outside kernel text, so a long call can be preempted
     and parked like any Lisp thread.

  The numbers and arguments are Linux x86-64's. Blocking uses the existing waits (`%wait-word`,
  `int #xF1`).
- **User memory.** The kernel never dereferences a user address.
  - A new kernel export, `GENERIC-USER-COPY`, in kernel text, does all transfers. Page by page,
    under `:klock` and inside one pseudo-atomic section, it walks the process's page tables and
    copies through the frame's identity address. Holding `:klock` keeps the frame from being
    unmapped and freed, and keeps a collection from moving the Lisp object being copied to or
    from.
  - With that, CR4.SMEP and CR4.SMAP are turned on, without STAC/CLAC anywhere.
- **The collector.** For a thread whose `:cr3` is not 0:
  - its stack is scanned only below `control_stack_high` minus the user frame;
  - a thread parked from ring 3 (its saved context is the user frame) is not scanned at all.
- **File descriptors.** A process's descriptors index a vector of CL streams:
  - 0, 1 and 2 are the console streams;
  - `openat` is `open`, so it reaches the mounted volumes of `*mounts*` (pathnames.lisp) and
    in-memory files;
  - `read` and `write` are `read-sequence` and `write-sequence` on an octet stream, through
    `GENERIC-USER-COPY`;
  - `lseek` is `file-position`;
  - a file `mmap` is a mapped file (D72).

**Rejected.**
- **Sharing slot 0 with the process (supervisor-only).**
  - It would need no entry area and no CR3 writes.
  - But `ET_EXEC` programs cannot load at `#x400000`, which the identity map holds.
  - And the whole heap stays mapped under the process, readable by Meltdown on CPUs that have it.
- **Per-thread TSS.RSP0 pointing at the thread's kernel stack.** That stack is not mapped under the
  process's CR3, so the first interrupt in ring 3 would triple-fault.
- **Direct user access with STAC/CLAC.** The kernel's PML4 does not map user pages, and mapping
  them there would bring back the aliasing this design avoids.
- **Running foreign code in ring 0.** It would give no isolation at all.

**Consequences.**
- Every crossing between ring 3 and the kernel writes CR3 twice. With CR4.PCIDE off (the AP
  start-up clears it) and no global pages, each write flushes the whole TLB, and the 1000 Hz timer
  makes at least 2000 of them a second per CPU running a process. PCID, and the G bit on the entry
  area, are the later fix.
- The existing TLB shootdowns (`:irq-tlb`, the D64 catch-up in `:irq-switch-to`) reload the
  current CR3, which is always the kernel's. Because no page is global, that still flushes
  everything, and a CPU in ring 3 flushes on its way in.
- Files keep the volume interface's whole-file semantics:
  - `open` reads the whole file;
  - `finish-output` and `close` write it back.

  Large files, two descriptors on one file and `O_APPEND` across processes will need a block-level
  read and write in the handler protocol.
- Frames come only from below 4 GiB. Frames above it would need slot 64 (`+phys-map-base+`)
  extended past what slot 0 maps.
- Not covered here: several threads per process, `fork`, signals, dynamic linking. They are later
  steps of STRATEGY.md M11, each with its own decision.
- D85's four steps are STRATEGY.md M11 steps 1-4.

**Steps.** Each step is checked by the full suite before the next:
1. GS base and the descriptor tables move to the entry area, still all ring 0. No test should
   change.
2. The CPL checks, `swapgs`, the runlight fix and ring-3 descriptors. A ring-3 thread runs a
   hand-assembled loop while the timer preempts it, collections park it, and `-smp 2` runs
   beside it.
3. SYSCALL with `write` and `exit_group`, then a minimal static ELF.
4. `GENERIC-USER-COPY`, SMEP and SMAP, and file descriptors on streams.

## D86. A foreign process's memory and lifetime: mappings kept in Lisp, faults handled in Lisp, every frame back to the pool when it ends (proposed)
**Status.** Proposed; built as STRATEGY.md M11 step 5 (2026-12-12, validation-kernel-and-compiler.md).

**Problem.** After D85, a program's pages were all mapped at load and never given back.
- Anonymous `mmap` and the stack took their whole size in frames at once.
- `munmap` and `mprotect` succeeded without doing anything.
- An exception in ring 3 ended the thread from kernel text, and Lisp learnt only that the
  thread had gone, not why.
- The frames of an ended process's address space, and its page tables, stayed taken, so a
  workload that starts many short programs (a shell) exhausted the frame pool.

**Decision.**
- **Mappings live in Lisp.** A process keeps a list of mappings (`vma`: page-aligned start and
  end, protection bits read 1, write 2, execute 4). The kernel's page tables hold only the pages
  filled so far.
  - At load, the image's `PT_LOAD` pages are mapped and written, then given the union of the
    protections of the segments on each page. The top pages of the stack are mapped too, for
    the initial stack.
  - Everything else is filled on the first touch: anonymous `mmap`, the `brk` heap, and the
    rest of an 8 MiB stack mapping.
  - A system call's copy that meets a page of a mapping not yet filled fills it first, as the
    program's own touch would. So `read` into an untouched buffer works.
- **Ring-3 exceptions go to Lisp.**
  - Which vectors: those D79 already treats as a program's own (#DE, #BP, #OF, #BR, #UD, #NM,
    #NP, #SS, #GP, #PF, #MF, #AC, #XM). From CPL 3, `:isr-common` sends them to `:user-fault`.
  - How: `:user-fault` records the vector, error code and CR2 in the thread block (`:fault`,
    `:fault-code`, `:fault-address`). It builds the SYSCALL frame with `#x100` in its vector
    slot, and calls the dispatcher in static root slot 15 the way a system call does (outside
    kernel text, interrupts on).
  - The dispatcher returns NIL to end the thread, anything else to resume it unchanged.
  - A not-present #PF inside a mapping whose protection allows the access gets a zeroed page,
    and the thread resumes.
  - Anything else ends the process with Linux's signal for the vector: SIGFPE for #DE/#MF/#XM,
    SIGILL for #UD, SIGTRAP for #DB/#BP, SIGBUS for #AC, SIGSEGV otherwise.
  - A ring-3 thread without a process is reported on the error output and ends, as before.
  - NMI, #DF and #MC taken while ring 3 runs still panic: they are not the program's doing.
- **Three kernel routines change a process's tables**, under `:klock`:
  - `GENERIC-USER-UNMAP` clears the pages mapped in a range and gives their frames back;
  - `GENERIC-USER-PROTECT` rewrites the entries mapped in a range. A page stays present, so its
    frame stays the page's. PROT_NONE clears the user bit, so ring 3 faults and the kernel's copy
    refuses it. Execute-disable needs EFER.NXE.
  - `GENERIC-ADDRESS-SPACE-FREE` gives back every frame of the lower half, pages and tables,
    and the PML4.

  No TLB shootdown is needed while a process has one thread. Every CPU runs on the kernel's CR3
  until it returns to ring 3, and loading a process's CR3 there drops its old entries (user
  pages are not global; PCID is off). STRATEGY.md M11 step 6 (`clone`) must revisit this; D87
  does, with shootdowns at unmap and protect.
- **Copies to ring 3 need a writable page.** `GENERIC-USER-COPY` refuses a read-only page as it
  refuses a missing one.
- **Ending.**
  - `exit` and `exit_group` record the status, a fault records the signal, and `process-kill`
    (SIGKILL) sets the thread's `:kill` word. `:irq-return-user` then ends the thread instead of
    returning to ring 3, within a tick if it runs there.
  - `process-wait` waits until the thread has left the CPU (its block dead or reused). It then
    closes the descriptors and gives the address space back, once.
  - `run-program` returns the exit status, or NIL and the signal. With `:wait nil` it returns
    the process, as SBCL's `run-program` does (`process-status` :running, :exited or :signaled,
    `process-exit-code`, `process-wait`, `process-kill`).
- **Accounting.** Interrupt field `:frames-used` counts the pool's frames handed out and not
  given back (`pool-frames-used`).

**Alternatives.**
- *Keep the page tables as the only record of a process's memory* (no Lisp mappings). Demand
  filling then needs software bits for "may be filled, with this protection" in non-present
  entries, and every table level made in advance for a reservation of gigabytes. Lisp's list is
  simpler, and the fault already runs in Lisp.
- *Handle demand faults in kernel text*, as D73's region faults run their pager in Lisp only
  for some regions. A program's faults are rare next to its system calls, and Lisp has the
  mappings.
- *Shootdowns at every unmap.* Not needed with one thread per process (above). They come with
  threads.

**Consequences.**
- Memory a program never touches costs nothing. busybox, its stack and its heap take only what
  they use.
- 1,000 short programs in a row, a sixth of them faulting in five different ways, leave the
  pool exactly where it was. A program spinning in ring 3 is killed within a tick.
- Not covered: copy-on-write and file-backed `mmap` (step 7), `fork` (step 8), signal delivery
  to handlers (step 6). Several threads per process need shootdowns at unmap and protect.

## D87. Threads and signals of a foreign process: tasks in Lisp, waits on a per-thread wake word, signals delivered on the way out to ring 3 (proposed)
**Status.** Proposed; built as STRATEGY.md M11 step 6 (2026-12-12, validation-kernel-and-compiler.md).

**Problem.** Go's runtime, and any threaded program, needs several things after D86:
- several ring-3 threads in one address space (`clone`);
- blocking primitives that other threads wake (`futex`), and sleeps and timeouts;
- signals: handlers, masks, alternate stacks, and delivery to a thread that is running in ring 3
  without making a system call. Go preempts goroutines that way, with SIGURG from `tgkill`.
- the poller Go's timers sleep in (`epoll_pwait` on an `eventfd`).

D86's unmap and protect relied on one thread per process to need no TLB shootdown.

**Decision.**
- **Tasks.** A process has one task (`process-task`) per ring-3 thread, with its tid, signal mask,
  pending signals, alternate stack and clear-child-tid address. `*processes*` maps each thread
  to its task.
  - `clone` with `CLONE_VM` and `CLONE_THREAD` calls `GENERIC-USER-THREAD-CLONE` (CLC
    `%user-thread-clone`). The new thread copies the caller's whole user area: the frame of its
    system call and its x87/SSE image. It gets RAX = 0, the given stack, and the given FS base
    (CLONE_SETTLS) or the caller's. It joins the ring only after the copy.
  - `exit` ends one thread; its clear-child-tid word is zeroed and woken. The last thread's exit
    ends the process. `exit_group`, a fatal signal and `process-kill` set every thread's `:kill`
    word.
  - Other `clone` flags (`fork`) wait for step 8.
- **Waiting.** A task that blocks in Lisp waits on thread field `:wake` (+#x60, 32 bits) with
  `%wait-word`, at most 10 ticks at a time, deadlines on the TSC-based monotonic clock.
  - Wakers change the word under one mutex, so a change is never lost: futex wakes, eventfd
    writes, a signal that becomes deliverable, the end of the process.
  - The waiter checks its condition after reading the word. A pending deliverable signal or the
    kill word interrupts any wait (-EINTR).
  - Futex queues live in Lisp, per process and address, under the process's lock: WAIT, WAKE,
    REQUEUE, CMP_REQUEUE, and the BITSET forms without masks.
- **Signals.**
  - `rt_sigaction`, `rt_sigprocmask` and `sigaltstack` keep Linux's semantics in the process and
    task records.
  - A signal sent to a task (`kill`, `tgkill`, `tkill`, a fault) becomes pending. Once it is not
    blocked, thread field `:signal` (+#x64) is set, and `:irq-return-user` gives the thread's
    next return to ring 3 to the dispatcher instead, with vector slot `#x101`.
  - The dispatcher pushes Linux's `rt_sigframe`: the return address SA_RESTORER gave, the
    `ucontext` with `sigcontext` and signal mask, the `siginfo`, and below it the FXSAVE image as
    `fpstate`. It goes on the thread's stack below the red zone, or on its alternate stack for
    SA_ONSTACK, and the frame is aimed at the handler.
  - `rt_sigreturn` restores registers, flags (the bits a program may change), mask, alternate
    stack and x87/SSE state (MXCSR's reserved bits cleared, or FXRSTOR would fault in the
    kernel). It marks its frame's vector slot so that the kernel keeps the restored RAX.
  - A fault whose signal the program handles and does not block is delivered at once, with
    `si_code` and `si_addr`.
  - Default actions: ignore SIGCHLD, SIGCONT, SIGURG, SIGWINCH and the stop signals (no job
    control); end the process for the rest. SIGKILL ends the process at once.
  - A thread running in ring 3 sees a new signal within a tick on its CPU (no IPI).
- **TLB.** `GENERIC-USER-UNMAP` first makes every entry in the range not present, keeping the
  frame, then runs `:tlb-shootdown` (D70), and only then frees the frames, so no other CPU writes
  through a stale entry into a frame back in the pool. `GENERIC-USER-PROTECT` shoots down after
  rewriting.
- **Copies take the vector, not its data.** `GENERIC-USER-COPY` receives the octet vector's
  descriptor and takes the address of its data only once it holds the kernel lock. A thread that
  waits for the lock spins where a stop IPI may park it, and a collection then rewrites only
  references to an object's start: an interior address taken before the wait pointed into the
  vector's old copy, so a system call's copy went astray whenever another thread's collection
  moved it meanwhile (seen as signal frames that read back as zeros under Go).
- **Memory given back.** `madvise` MADV_DONTNEED and MADV_FREE unmap the range's pages; the
  mapping stays, so the next touch gets a zeroed page, as on Linux. Go's runtime reuses memory it
  gave back this way as already zeroed; ignoring the advice corrupted its heap.
- **Poller.** `eventfd`/`eventfd2` and `epoll_create(1)`/`epoll_ctl`/`epoll_wait`/
  `epoll_pwait(2)`.
  - Readiness is computed on demand and is what `poll` reports (`fd-poll-state`): an eventfd is
    readable when its count is above 0, a pipe or the terminal when something is in it; files are
    always ready.
  - Edge-triggered entries report what became ready or arrived since the last look. Arrivals are
    counted (`fd-arrivals`), so data that replaces as much data already read is reported too.
  - Waiters sleep on their wake words; an eventfd write wakes every task of the process. Pipes and
    the terminal do not wake them: `task-wait` looks again every 10 ms.
- **Smaller calls.** `nanosleep`, `clock_nanosleep`, `clock_getres`, `sched_yield`,
  `sched_getaffinity` (the online CPUs), `getrlimit`/`prlimit64`, `gettid`,
  `set_tid_address`, `F_GETFL`/`F_SETFL` with O_NONBLOCK, `prctl` (PR_SET_NAME accepted, the rest
  -EINVAL). `clock_gettime` and `gettimeofday`
  now count nanoseconds from the TSC.
- **Reporting.** A system call DJOS lacks is reported once per program on the error output, under
  the output lock.

**Alternatives.**
- *Futexes in the kernel*, waiting on the user word itself. FUTEX_WAKE must wake a waiter whether
  or not the word changed, and requeue moves waiters between addresses; both need queues. Lisp
  has them, and the wait already runs in Lisp.
- *An IPI per signal to the CPU running the target.* Faster than waiting up to a tick for the
  next one. The timer's tick is enough for preemption (Go sends SIGURG at most every 10 ms) and
  costs no new kernel path; step 9 can add one.
- *Delivering signals in kernel text.* The frame's layout, the masks and the actions are Lisp
  data, so it would mean copying them to the kernel; the dispatcher already runs for every
  return through `:syscall-common`.

**Consequences.**
- A threaded static program runs: Go's runtime with goroutines, its collector, timers and
  asynchronous preemption (CLC-QEMU `go-program`), beside Lisp threads and their collections.
- A test program covers the same under `-smp 4`: three threads counting under `clone` and
  futexes, handlers on an alternate stack, a SIGSEGV handler resuming elsewhere, a signal to a
  thread spinning in ring 3, a blocked signal, and epoll on an eventfd (CLC-QEMU
  `threads-and-signals`).
- Not covered:
  - `setitimer`/`timer_create`, which Go needs only for its profiler;
  - process-directed signals beyond picking a thread that does not block them;
  - `SA_RESTART`: every interrupted wait returns -EINTR;
  - signal queues: a signal pending twice is delivered once.

## D88. Position-independent and dynamically linked programs: `ET_DYN` at a chosen base, the interpreter from the program's root, file-backed private mappings filled on first touch (proposed)
**Status.** Proposed; built as STRATEGY.md M11 step 7 (2026-12-12, validation-kernel-and-compiler.md).

**Problem.** After D87, only static `ET_EXEC` files run. Every program a distribution ships is a
position-independent executable (`ET_DYN`) that names a dynamic loader in `PT_INTERP`, and the
loader maps libraries with `mmap` of a file descriptor, which DJOS refused (-ENODEV). The
programs also name their files by absolute paths (`/lib/ld-musl-x86_64.so.1`, `/usr/lib/...`)
that mean a distribution's tree, not DJOS's mount table.

**Decision.**
- **Bases.** An `ET_DYN` image is loaded with its lowest `PT_LOAD` page at a chosen base: the
  program at `#x555555554000` (Linux's `ELF_ET_DYN_BASE` without randomization), its interpreter
  at `#x7FFFF7000000`, below the 8 MiB stack. `ET_EXEC` images stay where they say. No address
  randomization: runs are repeatable.
- **The interpreter.** When the program has `PT_INTERP`, the file it names is read from the
  process's root and loaded as a second `ET_DYN` image; the thread starts at the interpreter's
  entry. The auxiliary vector then carries `AT_PHDR` (from `PT_PHDR`, else the segment holding
  the headers), `AT_PHENT`, `AT_PHNUM`, `AT_ENTRY` of the program, `AT_BASE` of the interpreter,
  and also `AT_HWCAP` (CPUID.1:EDX), `AT_CLKTCK` (100) and `AT_EXECFN`. No vDSO: the C libraries
  fall back to system calls for the clocks.
- **`PT_GNU_STACK`.** The stack mapping is read-write, and executable only when the program's
  `PT_GNU_STACK` says so (or it has none). `PT_GNU_RELRO` is the loader's to apply, with
  `mprotect`, which D86 made real.
- **File-backed mappings are private copies filled on first touch.** `mmap` of a descriptor
  (`MAP_PRIVATE`, or `MAP_SHARED` without `PROT_WRITE`) records a mapping whose source is the
  descriptor's bytes (read whole at `open`, D85) and the file offset. A page is filled on its
  first touch, by the fault or by a system call's copy (D86), from those bytes, zeros past the
  file's end, and then belongs to the process: writes never reach the file. `mprotect`,
  `munmap` and `MAP_FIXED` split mappings and keep each piece's source and offset. A writable
  `MAP_SHARED` file mapping is refused (-ENODEV) until a program needs one (D72's mapped files
  are the model).
- **A process root.** `run-program :root` names a directory of DJOS's file tree (a mount, say
  `/alpine/`) that is the program's `/`: every path it gives is resolved inside the root (`..`
  stops there), `getcwd` answers in its terms, and the program and its interpreter are read
  there. Without `:root` the program sees DJOS's tree as before. Symbolic links are not
  followed (the volumes have none); a tree copied to a volume has its links resolved to copies.
- **System calls the loaders and the distributions' programs make**: `pread64`, `pwrite64`,
  `set_robust_list` (accepted), `rseq` (-ENOSYS, glibc's documented fallback), `readlink` of
  `/proc/self/exe` (the program's path in its root), `statx`, `statfs`/`fstatfs`, `sendfile`,
  `fadvise64` (accepted), `umask`, `getpgrp`; `socket` answers -EAFNOSUPPORT.
- **Descriptors are ints.** A descriptor argument is read as the low 32 bits of its register,
  sign-extended, as Linux does: glibc passes `AT_FDCWD` in EDI and leaves RDI's upper half as it
  was, where musl sign-extends.

**Alternatives.**
- *Sharing frames between processes that map the same file, copying a page on its first
  write.* That needs a frame's reference count and a page cache keyed by file and offset, which
  `fork` (step 8) needs anyway for anonymous memory; until then each process filling its own
  copies costs memory, not correctness.
- *Running the interpreter as the program* (`ld.so program`), so the kernel loads one image.
  The loaders support it, but `AT_EXECFN`, `/proc/self/exe` and argv[0] then name the loader,
  and programs that re-execute themselves break. Linux loads both; so does DJOS.
- *Mapping file pages from the volume's own blocks.* The descriptor's bytes are already in
  memory (D85 reads files whole); block-level reads come with step 9.
- *Randomized bases.* Repeatable addresses make failures easier to compare across runs; ASLR can
  come with a decision of its own.

**Consequences.**
- Programs of a distribution run from a data disk: Alpine's musl busybox, and `apk`, which
  links libapk, libcrypto, libssl and libz through musl's loader (CLC-QEMU `dynamic-programs`);
  Ubuntu's coreutils and bash through glibc's `ld-linux-x86-64.so.2`, which finds libc,
  libselinux, libpcre2-8 and libtinfo in its default directories (CLC-QEMU `glibc-programs`).
  Both loaders also run as the program, loading the program named after them.
- Each process holds its own copy of every library page it touches.
- Not covered: shared writable file mappings, `dlopen` of a library written after the program
  started (the bytes are those read at `open`), symbolic links, `execve` (step 8).

## D89. Processes: `fork` with copy-on-write address spaces and frame reference counts, `execve` on the running thread, pipes and children in Lisp (proposed)
**Status.** Proposed; built as STRATEGY.md M11 step 8 (2026-12-12, validation-kernel-and-compiler.md).

**Problem.** After D88 a program runs alone: `run-program` starts it and Lisp waits for it.
A shell needs more:
- `fork` (or `clone` without `CLONE_VM`, or `vfork`) to make a child that runs on a copy of
  its memory;
- `execve` to replace a process's program in place;
- `wait4` to collect a child's status;
- pipes between processes, and a few device files: `/dev/null`, `/dev/tty`;
- process groups as far as a shell asks for them, and a minimal `/proc/self`.

**Decision.**
- **Frame reference counts in the kernel.**
  - Storage: a 32-bit count per frame of the pool, in a table the kernel carves from the boot
    heap at the first frame it hands out (interrupt fields `:frame-counts`,
    `:frame-counts-base`), covering every page from there to the heap's limit.
  - `:frame-allocate` sets a frame's count to 1. `:frame-free` decrements it, and gives the
    frame back only at 0.
  - So `GENERIC-USER-UNMAP` and `GENERIC-ADDRESS-SPACE-FREE` stay as they are: a shared frame
    outlives the first of its address spaces.
- **`GENERIC-ADDRESS-SPACE-FORK`** (CLC `%address-space-fork`) copies a PML4's lower half,
  every table level, into a new address space.
  - Every present leaf is shared, its frame's count incremented. Every one, writable or not,
    loses its writable bit in both spaces and gains the software bit 11, "copy on write"
    (`+pte-copy-on-write+`; bits 9 and 10 already mark region pages), so a later `mprotect`
    cannot make a shared frame writable.
  - The parent's TLBs are then shot down (D87), since its other threads may run.
- **`GENERIC-USER-UNSHARE`** (CLC `%user-unshare`) makes a copy-on-write page writable in one
  space: the page's own if its count is 1, else a copy in a new frame, the old count
  decremented.
  - Lisp calls it where D86 fills pages: from a write fault on a present page whose mapping
    allows writing, and from a system call's copy into such a page.
  - `GENERIC-USER-PROTECT` keeps bit 11 and never sets a copy-on-write page writable, so
    `mprotect` cannot break the sharing.
  - D88's file-backed pages need nothing more: once filled, they are ordinary private pages.
- **`fork`, `vfork` and `clone` without `CLONE_VM`** make a child process.
  - Its memory and mappings are copied as above. Its descriptor table is copied with the same
    descriptions (offsets shared, as on Linux). It also gets copies of the signal actions,
    root, working directory, umask and process group.
  - Its one thread is `GENERIC-USER-THREAD-CLONE` of the caller's in the new address space, so
    it returns 0 from the call.
  - `vfork` is a `fork`: the parent is not suspended, which no correct program can tell apart.
- **`execve`** replaces the calling process's program while its thread keeps running.
  - The new image (D88's loader: interpreter, root) is loaded into a fresh address space.
  - The thread's `:cr3` field, its system-call frame (RIP, RSP, every other register 0) and its
    user area's x87/SSE image (FCW `#x37F`, MXCSR `#x1F80`) are rewritten, and its FS base is
    cleared. The kernel's return to ring 3 then lands in the new program.
  - The old address space is freed, and the process's other threads are ended.
  - Descriptors marked close-on-exec are closed. Caught signals go back to their defaults.
  - The pid, root, working directory and the other descriptors stay.
- **Children and `wait4`.**
  - A process keeps its parent and its children. When it ends, it records its status, and its
    parent gets SIGCHLD (ignored by default) and is woken.
  - `wait4` (and `waitid`'s common case) waits on the parent's wake word for a child, or the
    given one, to end, with `WNOHANG`. It encodes the status as Linux does, and releases the
    child (D86's `process-wait`).
  - Orphans are released by a Lisp thread each, when they end.
  - A process's descriptors close as it ends (its status recorded), not when it is released: a
    shell reading a command substitution's pipe to its end waits for it before `wait4`.
  - `rt_sigsuspend` waits under its mask; the handler's frame records the mask from before, which
    `rt_sigreturn` restores (ash's `wait` waits for SIGCHLD this way).
  - `kill` reaches any process by pid, and a group by a negative pid.
- **Pipes.**
  - `pipe`/`pipe2` make two descriptions over one buffer of 64 KiB, which count their readers
    and writers.
  - A read blocks while the buffer is empty and a writer remains. A write blocks while it is
    full and a reader remains, and with no reader it gets -EPIPE and the task SIGPIPE.
  - Both wait on task wake words (D87), so signals interrupt them, and epoll sees them.
  - Descriptions count their descriptors, so a pipe end closes when its last descriptor, in
    any process, closes.
- **Close-on-exec** is per descriptor, as on Linux: `O_CLOEXEC`, `F_SETFD`, `dup3`,
  `F_DUPFD_CLOEXEC`.
- **Devices and `/proc`.** `/dev/null`; `/dev/tty`, `/dev/stdin`, `/dev/stdout` and `/dev/stderr`
  as the console or the process's descriptors; `/proc/self/exe`, `/proc/self/fd/` and
  `/proc/self/maps`, made when opened.
- **Process groups and sessions as far as a non-interactive shell goes**: `setpgid`, `getpgid`,
  `setsid`, `getsid`, and `TIOCGPGRP`/`TIOCSPGRP` answered for the console. No job control
  signals (SIGTTOU, SIGTSTP) yet.

**Alternatives.**
- *Copy a forking process's pages at once.* Simpler, with no counts in the kernel. But it costs
  a shell's whole memory at every command, and step 9 and shared library pages (D88's
  consequence) want the counts anyway.
- *Counts in Lisp*, in a table of shared frames. The kernel's unmap and free routines give
  frames back. They would then have to ask Lisp, or Lisp would have to take every unmap over.
- *`execve` by a new thread*, the old one ending. A process keeps its thread's identity (the
  TID a parent may wait on, the `clear_tid` address, the thread object Lisp knows) when its
  thread is reused, and nothing in the kernel prevents rewriting a frame on the way out.

**Consequences.**
- A shell runs scripts with pipelines, redirections, subshells, background jobs and `wait`
  (CLC-QEMU `shell-scripts`). Forking costs the page tables only, and a shell's memory is shared
  until written.
- Not covered:
  - job control;
  - terminal modes (`TCGETS` still answers -ENOTTY, so shells are non-interactive);
  - `ptrace`;
  - `/proc` beyond `self`;
  - pipes larger than 64 KiB in one atomic write;
  - shared library frames between unrelated processes (D88's copies stay).

## D90. Performance and limits of foreign programs: PCIDs cached per CPU and a global entry area, files read and written by range, frames above 4 GiB identity-mapped (proposed)
**Status.** Proposed; built as STRATEGY.md M11 step 9 (2026-12-12, validation-kernel-and-compiler.md).

**Problem.** Three limits that D85 recorded as consequences remain:
- **Every crossing flushes the TLB.** Entry and exit write CR3 with CR4.PCIDE off and no global
  pages, so a system call, a timer tick or a fault in ring 3 flushes everything, twice.
- **Files are whole.** A descriptor reads its file whole at `open` and writes it back whole at
  `close`. A file larger than the free heap cannot be read. Two descriptors on one file hold two
  copies, the last `close` wins, and `O_APPEND` from two processes loses writes.
- **Frames come from below 4 GiB.** The pool carves frames from the boot heap, the largest
  conventional region below 4 GiB, and reaches them through their identity addresses. Memory
  above 4 GiB, which QEMU and real machines with more than 2-3 GiB put there, is never used.

**Decision.**
- **PCIDs, cached per CPU and checked against the TLB generation.**
  - Where CPUID.1:ECX.PCID is set, `:cpu-tables-load` turns on CR4.PCIDE, and on every CPU
    CR4.PGE. The kernel runs as PCID 0.
  - The kernel's CR3 (CPU field `:kernel-cr3`) carries bit 63, so entering from ring 3 keeps
    the TLB. The kernel's own flushes (`mov cr3, cr3`) flush PCID 0, as before.
  - Each CPU has 8 PCID slots (1-8): a PML4 and the TLB generation (D64, D70) when its PCID was
    last flushed. On the way out to ring 3, `:irq-return-user` looks the thread's PML4 up:
    - found, at the current generation: CR3 = PML4 | PCID | bit 63, no flush;
    - otherwise: the slot (found, or the next in turn) gets the PML4, and CR3 = PML4 | PCID
      without bit 63, which flushes that PCID's entries.
  - So every change to an address space that can leave stale entries must move the TLB
    generation. `:tlb-shootdown` does already (unmap, protect, unshare, fork).
    `:address-space-free` moves it too, because a freed PML4's frame may come back as another
    address space's PML4, which must not find the old slot current.
  - The entry area's 2 MiB pages (the CPU blocks, the IDT, the entry stacks, the entry text's
    alias) are global (G, bit 8), so the crossing never misses on them. They never change
    after boot.
  - Without PCID: CR3 as before (no bit 63, no slots); global pages still save the entry area.
- **Files by range.**
  - The volume handler protocol gains `:size rest`, `:read-range rest offset count` (fewer
    octets at the end of the file) and `:write-range rest offset octets` (extends the file;
    a gap reads as zeros), and `:truncate rest size`. A handler names the ones it does itself
    in its answer to `:operations`.
  - FAT32 implements them over the cluster chain: reads by runs of clusters, writes in place,
    new clusters linked to the tail, then the directory entry's size.
  - A handler without them (LFS, whose extents are checked whole; NTFS; the in-memory volume)
    gets the same operations from `pathnames.lisp`, over `:entry` and `:store`, so callers see
    one protocol.
  - A regular file's descriptor no longer holds its bytes. It refers to an **open file**, one
    per real path for every process, which keeps the size and a lock:
    - `read`, `pread` and `sendfile` read a range, at most 16 MiB at a time (a larger request
      is a short read, as past Linux's own limit), through a 128 KiB window the open file keeps;
    - `write` and `pwrite` write through at the position, or under `O_APPEND` at the size,
      taken under the open file's lock;
    - `O_TRUNC` and `ftruncate` truncate;
    - `fstat` and `lseek(SEEK_END)` use the open file's size.
  - A file-backed mapping (D88) fills each page by a range read. The ELF loader still reads a
    program and its interpreter whole: they are small, and loading by range can come later.
- **Frames above 4 GiB, identity-mapped.**
  - `page-table-setup` records the conventional regions at or above 4 GiB (whole 2 MiB pages,
    below 512 GiB, up to 8: interrupt fields `:high-count`, `:high-regions`) and maps them in
    PML4 slot 0 at their physical addresses, as it maps 0-4 GiB and the framebuffer. Slot 64
    (`+phys-map-base+`) aliases slot 0's PDPT, so it covers them too.
  - So a frame's identity address is still its physical address, on either side of 4 GiB, and
    every routine that reads or writes frames and ring-3 page tables (`:user-copy`, `:user-leaf`,
    `:fork-table`, `:user-unshare`, D72's pagers through `%user-map`) is unchanged. Ring-3 PML4s
    do not map slot 0, so none of it is visible to a process.
  - The pool takes its 2 MiB chunks from the high regions first, then from the boot heap. Each
    high region keeps its frames' counts (D89) in a table at its own start, made with its first
    chunk; `:frame-count-address` finds a frame's count in either table.

**Alternatives.**
- *INVPCID to flush a page or a PCID on every CPU.* It is precise, but not every CPU has it,
  and QEMU's default model lacks it. The generation check needs only CR3 writes and costs one
  flush of a PCID after a change.
- *A PCID per address space for its whole life.* There are 4095 PCIDs and more address spaces
  may exist; it also needs the flush on reuse that the slots give.
- *A page cache keyed by file and offset.* It would also let processes share the frames of a
  mapped file (D88). Range reads alone meet the limit; a cache can come later, behind the same
  protocol.
- *A physmap of its own for high memory*, every dereference of a frame adding
  `+phys-map-base+`. It would change a dozen kernel routines and the addresses Lisp gets from
  `%user-map`, for no gain while memory ends below 512 GiB, which slot 0 covers.
- *1 GiB pages for the high regions.* They save tables, but not every CPU has them; 2 MiB pages
  cost one page directory per GiB.

**Consequences.**
- A system call no longer flushes the TLB. The suite measures a `getpid` round trip in cycles
  (CLC-QEMU `system-call-cost`).
- A program reads a file larger than the free heap, and two descriptors on one file, in one
  process or two, see each other's writes.
- Writes to a FAT32 file go to the volume as they are made, in place. The new data and the
  directory entry are written in that order, but no longer as a new chain swapped in, so a crash
  in the middle can leave part of a write (as on Linux without `fsync`).
- Memory above 4 GiB is used for the frame pool: ring-3 pages and page tables, and the pages of
  memory regions (D70), which no device reads by DMA. The heap and the DMA pool stay below 4 GiB.
- Not covered:
  - FAT32 names differing only in case are one file but two open files;
  - mapped files shared between processes;
  - `MAP_SHARED` file mappings, which stay whole-file (D72);
  - the heap above 4 GiB.

## D91. The console as a terminal for programs: a line discipline in Lisp, fed by an input thread while a program holds the console (proposed)
**Status.** Proposed; built as STRATEGY.md M11's exit (2026-12-12, validation-kernel-and-compiler.md).

**Problem.** M11 ends when the listener runs busybox `sh` interactively on the console. Today a
program's standard input on the console reads as end of file, and `ioctl` answers `-ENOTTY` to
everything but the process-group calls. An interactive shell needs:
- to read what is typed, a line at a time with echo and erase, or byte by byte with echo off for
  its own line editing;
- the terminal calls: `TCGETS`, `TCSETS`/`TCSETSW`/`TCSETSF`, `TIOCGWINSZ`, `TIOCGPGRP`,
  `TIOCSPGRP`, `FIONREAD`;
- Ctrl-C to interrupt the foreground job (a `sleep`, which never reads), and Ctrl-\.

**Decision.**
- **A terminal, `tty`**, for the console: Linux's termios fields (`c_iflag`, `c_oflag`,
  `c_cflag`, `c_lflag`, `c_cc`, with Linux's defaults), a window size (24 × 80, or the
  framebuffer terminal's), the foreground process group and the session.
- **Attached by `run-program :terminal t`.** The program's descriptors 0, 1 and 2 are the
  terminal, it leads its session and its process group is the foreground. Without `:terminal`
  nothing changes: descriptors on the console read end of file and are not terminals, as the
  tests' programs expect.
- **An input thread while the program holds the console.** It reads the console's bytes
  (`console-read-byte`) and does what Linux's line discipline does as each byte arrives:
  - `ICRNL` turns CR into LF;
  - with `ISIG`, VINTR (Ctrl-C), VQUIT (Ctrl-\) and VSUSP (Ctrl-Z) signal the foreground
    process group (SIGINT, SIGQUIT, SIGTSTP) and drop the line being edited;
  - with `ICANON`, VERASE (DEL or BS), VKILL and VWERASE edit the line, and LF or VEOF (Ctrl-D)
    hands it to readers; VEOF on an empty line is end of file;
  - without `ICANON`, every byte goes to readers as it comes;
  - with `ECHO`, what is typed is echoed (control characters as `^C` with `ECHOCTL`).

  The thread polls the console as `console-read-byte` does, but waits at most 10 ticks at a
  time, so it notices within 10 ms that the program ended and stops before the listener reads
  again; it never takes a byte meant for the listener.
- **Reads** take one line (canonical) or what there is (raw: at least VMIN bytes) from the
  terminal's queue, blocking on the task's wake word as pipe reads do (D89), so a signal
  interrupts them with -EINTR.
- **Writes** go to the console byte for byte (the program's bytes are already UTF-8). The
  console itself turns LF into CR LF, which is `ONLCR`.
- **`poll` and `ppoll`**, which busybox's line editing waits in: the terminal is readable when
  something typed is queued, pipes and eventfds as for epoll; the wait looks again every 10 ms.
- **`/dev/tty`** opens the terminal for a process attached to it.

**Alternatives.**
- *Cooking input only when a program reads.* No thread, but Ctrl-C would reach nobody while the
  foreground job does not read, which is when it is needed.
- *A pseudo-terminal pair, the listener as the master.* The general design, needed for terminal
  emulators and `script`; the console is the one terminal M11 needs.
- *The listener's own line reader for programs.* It knows neither raw mode nor signals.

**Consequences.**
- The listener runs busybox `sh` interactively over COM1, and on the framebuffer console, which
  shows the escape sequences ash's line editing writes only as far as the terminal (D82)
  interprets them.
- Not covered:
  - job control: SIGTSTP is sent but stopping a process is not supported (it is ignored), and
    no SIGTTIN or SIGTTOU guards reads and writes from background groups;
  - `VMIN`/`VTIME` timeouts (`VTIME` is ignored);
  - flow control (`IXON`) and `TCSBRK`.

## D92. Job control

**Status.** Proposed; built (2026-12-12, validation-kernel-and-compiler.md), after STRATEGY.md
M11 (D91's "not covered").

**Context.** D91 gives the console to a program as its terminal, and busybox `sh -i` turns on
job control: it puts each job in a process group of its own, makes it the terminal's foreground
group with `TIOCSPGRP`, and waits for it with `WUNTRACED`. Ctrl-Z sends SIGTSTP to that group, but
DJOS ignored the stop signals, so a job could not be stopped, put in the background (`bg`) or
brought back (`fg`).

**Decision.**
- **A stop is a process's.** A stop signal (SIGSTOP, SIGTSTP, SIGTTIN, SIGTTOU) with the default
  action, taken by any of a process's threads, stops the whole process: the process records the
  signal, every thread's `:SIGNAL` word is set while it is stopped, and each thread, at its next
  return to ring 3 or in the wait it is blocked in, waits on its wake word until SIGCONT or the
  end of the process. SIGKILL ends a stopped process; other signals stay pending until it runs.
- **In place.** A thread blocked in a system call (sleep, read, wait4, futex, poll) takes a
  default stop inside `task-wait` and goes on waiting after SIGCONT, as Linux restarts a call that
  no handler interrupted, so `sleep 1000` stopped and continued still sleeps its time. A signal
  with a handler still interrupts the wait with -EINTR.
- **SIGCONT** continues a stopped process whatever its action (then it is delivered like any
  signal, ignored by default) and forgets pending stop signals; a stop signal forgets a pending
  SIGCONT.
- **The parent learns** of a stop and of a continuation: SIGCHLD unless its action has
  `SA_NOCLDSTOP`, and a wake-up for `wait4`, which reports a stopped child under `WUNTRACED`
  (`sig << 8 | #x7F`) and a continued one under `WCONTINUED` (`#xFFFF`), once each, without
  reaping it.
- **Orphaned groups.** SIGTSTP, SIGTTIN and SIGTTOU with the default action are discarded for a
  process whose group no live process of the session has a parent outside (POSIX's orphaned
  process group): nothing could continue it. A program `run-program` starts has no parent, so
  Ctrl-Z cannot stop the program the listener waits for.
- **Background reads.** A read of its controlling terminal by a process outside the terminal's
  foreground group sends SIGTTIN to the process's group, then takes the stop in place and looks
  again when continued; -EIO when SIGTTIN is ignored or blocked or the group is orphaned. A
  background job that waits for input sees the foreground change within 10 ms and stops before
  it can take a line typed for the shell.

**Alternatives.**
- *Stopping only the thread that took the signal.* Simpler, but POSIX stops the process, and a
  multi-threaded program (Go) would keep running.
- *Interrupting blocked calls with -EINTR, as before.* Busybox `sleep` would end on `fg`.

**Consequences.**
- `sleep 1000`, Ctrl-Z, `jobs`, `fg`, `bg`; and `cat &` stops at its first read and reads once
  brought to the foreground.
- Not covered: SIGTTOU for writes under `TOSTOP` and for `tcsetattr`/`TIOCSPGRP` from a background
  group (ash ignores SIGTTOU anyway); `waitid`'s stop and continue reports; `/proc` states.

## D93. Shared file pages

**Status.** Proposed; built (2026-12-12, validation-kernel-and-compiler.md). STRATEGY.md's next
step after M11 (D88's and D90's deferred page cache).

**Context.** Every process fills its own private copy of each page of a file it maps (D88): two
shells running at once each hold their own libc. Fork (D89) already shares frames copy-on-write
through reference counts, and files are read by range (D90), so a page cache needs only a table
and three kernel exports.

**Decision.**
- **A page cache in Lisp**, `*page-cache*`: (file key, file page number) to a frame of the pool that
  the cache holds one reference to. Both the cache and the ELF loader hash page numbers, not
  aligned byte addresses, because the bucket mask selects low bits. File I/O and VMA offsets
  remain in bytes. The cache is per boot (`*boot-state*`), and bounded: when it holds
  `+page-cache-limit+` frames it lets go of all of them (the frames still mapped stay, by their
  own counts).
- **Filling a page of a file mapping** (`fill-page`, a source that is an open file): a cached
  frame is mapped read-only and copy-on-write (`GENERIC-USER-MAP-FRAME`, counted up); else a frame
  is filled with the file's bytes there and kept by the cache too (`GENERIC-FRAME-RETAIN`), then
  mapped the same way. A write to such a page faults and gets a frame of its own
  (`GENERIC-USER-UNSHARE`, D89), whatever the mapping's protection, since `GENERIC-USER-PROTECT`
  never makes a copy-on-write page writable.
- **Filled before it is mapped.** Every page with bytes, cached or not, is filled in
  `*fill-space*`, an address space no thread runs in, and only then mapped in the process, by
  one write of its page-table entry: another thread of the process never reads a page half
  filled. (Mapping a zeroed page and then copying into it, as D88 did, let a thread that touched
  the page meanwhile read zeros; with programs' pages filled on first touch, Go's runtime crashed
  on them under `-smp 4`.)
- **The ELF loader too.** A page of a program or interpreter that lies wholly in one segment's
  file bytes (its file offset and address agree modulo 4096, as ELF requires) is not written at
  load: its mapping's source is the file, and it is filled on first touch through the cache. A
  page with `.bss` zeros or of two segments is written at load as before. A program given as
  octets, not a file, is loaded as before. Adjacent pages share one VMA when protections agree
  and either both are already populated or both have the same file offset minus virtual address.
  A page shared by segments takes the union of their permissions.
- **Writes forget.** Every change of a file (`mount-call`'s `:store`, `:write-range`,
  `:truncate`, `:delete`, `:rename`, and the volume in memory's `store-file`) runs
  `*file-change-hooks*` first; the cache's forgets the file's frames and moves a generation, so
  a fill that read the old bytes does not add them. A page already mapped keeps the bytes it was
  filled with, as Linux leaves unspecified for `MAP_PRIVATE`.
- **`GENERIC-FRAME-RELEASE`** counts down a frame the cache lets go of.

**Alternatives.**
- *Filling the page in the faulting process, then sharing it.* Lisp has no primitive that copies
  into a frame outside an address space, and the process's other threads would see the page
  before its bytes.
- *Evicting by use.* Needs each frame's count from the kernel to know which frames only the cache
  holds; letting go of everything at the limit is enough while libraries are a few MiB.

**Consequences.**
- Processes mapping the same library share its unwritten pages; a second program costs its
  private pages only (CLC-QEMU `shared-file-pages` counts `:frames-used`).
- Every busybox a shell starts shares busybox's pages, and loads only the pages it touches.
- Tests that check the frame pool ends where it began leave the cache's frames aside
  (`page-cache-frames`: its pages and the fill space's four page-table frames).
- Not covered: writable `MAP_SHARED` mappings (D72), and two spellings of one FAT name (two
  keys).

## D95. The kernel's routines move into Lisp in stages, first those that hold no lock

**Status.** Accepted; stage 1 built (2026-12-12, validation-kernel-and-compiler.md). Stage 2's
rule is D96, and stage 2 is under way: address-space creation, `user-map` and `user-map-frame`
are Lisp, then `user-unmap`, `user-protect` and `user-unshare`, then `address-space-free` and `address-space-fork`, then `user-copy`, then the region exports (`regions.lisp`), then thread areas (`%thread-create-any`) (2026-12-12). What stays in the kernel from stage 2's list: the frame pool, `dma-allocate` (the genesis unit calls it) and `map-mmio` (it shares `:map-range` with the boot page tables). Stage 3's decision is D97 (loading-and-self-hosting.md): the old compiler's path retires first.

**Context.** `kernel.lisp` is about 8,000 lines of LAP. With inline LAP (D94), CLC code can run the
few instructions a routine needs, and clc-asm already assembles all of `kernel.lisp` (test
`assembler-matches-lap-for-the-kernel`), so moving a routine needs no assembler work. Five things
limit what can move:
1. **Kernel text is never preempted or parked** (D45, D63). A collection's stop IPI parks threads
   only outside it, and the collector takes `:klock` first. D63's allocation without the lock
   relies on the same rule. (D96 corrects what this means for Lisp: `:klock` holds interrupts
   off, so its holder is never parked; the dangers lie elsewhere.)
2. **The old compiler's OS session and the cold image** call the console routines,
   `GENERIC-LOAD-BUNDLE`, the image routines and the test exports (`GC-COUNT`, `GENERATION-*`,
   `CRC32`, `MEMBER-TABLE`, `BOOT-INFO`, `RESOLVE-NAME`, `READ-CHAR`, `RESET-SYSTEM`).
3. **`image-install` overwrites the heap** the running Lisp lives on.
4. **The raw interrupt paths** (`:irq-common`, the runlight, the entry text) touch no heap and run
   on the interrupted stack.
5. **The collector, the allocation traps and the scheduler's switch** are what make Lisp safe to
   run in the first place.

**Decision.** The move goes in stages, each its own step with the full suite and byte checks.
- **Stage 1 (built under this decision):** exports that take no lock, that only CLC code calls,
  and that need nothing beyond static space and memory primitives. Each leaves `*kernel-exports*`
  and the kernel text:
  - `GENERIC-INTERRUPT-STATE`: `interrupt-state-address` becomes the constant
    `(static-address :interrupt-state)` in `DJOS-CONSTANTS`.
  - `GENERIC-ALLOCATE-VECTOR`: `allocate-vector` in the runtime, the interrupt field
    `:scheduler` read, then a `%lap` `lock xadd` on `:next-vector`.
  - `GENERIC-USER-QUERY`: `%user-query` in the runtime, the same four-level walk over
    identity-mapped page-table frames with the memory primitives. It may now be preempted
    mid-walk; no lock guarded it before either, and on SMP another CPU could already change the
    tables during the walk.
- **Stage 2 (its own decision):** a rule for Lisp code that holds kernel locks, such as a thread
  block flag that the stop IPI treats as kernel text: the thread is parked only when it leaves the
  section, as pseudo-atomic defers preemption. No allocation would be allowed inside. With that
  rule, page tables, the DMA pool, the ring-3 memory exports and thread areas can move.
- **Stage 3 (its own decision):** the old compiler's OS session and the cold image either retire,
  move to CLC or keep their own copies; then the console, the loader and the test exports can
  move.
- **These stay in kernel text:** the UEFI stage, the entry text, `:irq-common`/`:isr-common`, the
  scheduler's switch, `:klock` itself, the collector and allocation traps, and `image-install`.

**Consequences.** Stage 1 is small and proves the pattern: a kernel export replaced by runtime
code, the tests unchanged. The later stages depend on decisions not yet taken, so this decision
makes no claim about the kernel's final size.

## D96. Lisp code may hold the kernel lock, in sections that cannot block

**Status.** Accepted; built (2026-12-12, validation-kernel-and-compiler.md).

**Context.** Stage 2 of D95 moves routines that run under the kernel lock (`:klock`) into Lisp.
The lock is the CPU's, recursive, and held with RFLAGS.IF clear. So a thread that holds it takes no
timer interrupt and no stop IPI: it is never preempted or parked, and a collection on another CPU
waits for the lock, spinning where it may itself be parked. D95's worry that a Lisp holder could
be parked does not arise. The real dangers are these:
1. **Yielding or waiting while holding it.** `int #xF1` works with interrupts off. The next
   thread on the CPU would find the lock "already held" by its CPU and enter, and mutual
   exclusion would be gone.
2. **Leaving abnormally.** An error, a `throw` or a `return-from` that skips `:kunlock` leaves the
   lock held, and the CPU with interrupts off, for good.
3. **Handlers and the debugger.** A handler or the interactive debugger that ran inside the
   section could wait for input with the lock held.
4. **Dying.** A thread that traps inside the section (D79) or is killed ends with the lock held.
5. **Pseudo-atomic yields.** `GENERIC-PA-YIELD` at a section's end yields.

**Decision.**
- **New primitives:** kernel exports `GENERIC-KERNEL-LOCK` and `GENERIC-KERNEL-UNLOCK` (`:klock`,
  `:kunlock`), CLC primitives `%kernel-lock` and `%kernel-unlock`.
- **A section:** Lisp code takes the lock only through `%with-kernel-lock` (hash tables have a section of
  their own, D189) (kernel-interface.lisp;
  `%call-with-kernel-lock`):
  - The body's values are returned.
  - `unwind-protect` releases the lock however the body ends.
  - A serious condition signalled inside is caught by a `handler-case` and signalled again
    outside the lock, so no handler and no debugger runs inside. Its restarts are lost, which is
    acceptable because an error inside a section is a bug.
- **Inside a section:**
  - **Allowed:** allocation, with any collection it causes running right there, as the kernel's
    allocation slow paths and collector always do under the lock. Nested sections, and calls to
    kernel exports, which take the lock recursively.
  - **Not allowed:** yielding, waiting, sleeping, taking a Lisp mutex, or anything else that can
    block.
- **What the kernel enforces:**
  - `:thread-yield` and `:wait-word` stop the system with "a thread yielded or waited while it
    held the kernel lock (D96)" when the running CPU holds it. A loud stop beats a silent loss of
    mutual exclusion.
  - `:pa-yield` leaves its deferred-switch bit set and returns, so the first pseudo-atomic end
    after the lock is released yields.
  - `:thread-exit` releases the lock if the ending thread's CPU holds it. (Since D190 the system stops.)
- **Long sections:** while a section runs, the CPU takes no interrupts. On CPU 0, ticks are lost,
  and other CPUs wait for the lock. Sections should be as short as the kernel routines they
  replace.

**Consequences.** Routines that run under `:klock` (page tables, the DMA and frame pools, thread
areas, the ring-3 memory exports) can move into Lisp as `%with-kernel-lock` sections, with `%lap`
for their few privileged instructions. The rule holds for code that only the runtime calls: the
old compiler's OS session keeps the kernel's routines until D95's stage 3.


## D98. M6 finished: level-triggered lines, an AHCI driver, and the runtime read from the boot volume (D47, D51, D43, D97; M6)

**Status.** Accepted; built (2026-12-13, validation-os-and-devices.md: parts 1-3).

**Context.** STRATEGY.md M6's exit asked to "boot from a disk image, read the cold-load FASLs from
the boot volume instead of the loader's memory, mount LFS, read and write files", and DECISIONS.md
section 4 listed level-triggered lines as M6's open item. Since D97 there is no cold load: the UEFI
stage reads the whole initrd (genesis's warm modules, the compiler, the listener) into memory, and
the runtime never reads its boot volume. QEMU's q35 attaches the boot disk to its AHCI controller
(ICH9, PCI 0:31.2), for which DJOS has no driver; Hyper-V's is a StorVSC disk. D47 refused
level-triggered GSIs because its raw handlers do not quiet the device: a level line still asserted
after the EOI would interrupt again at once.

Measured on QEMU's q35 with OVMF: the firmware sets a PCI function's Interrupt Line to ISA IRQ 10 or
11 (virtio-blk at 0:2.0 has 11, AHCI 10), and the MADT overrides IRQs 5, 9, 10 and 11 to level,
active high, on the GSIs of the same number. So a PCI function's INTx line is found without AML.

**Decision.**
1. **Level-triggered lines.** A vector's level route lives in the high half of its event counter
   (`+device-counters-offset+`): the I/O APIC (an index into interrupt field `:io-apics`), the pin
   and the polarity. The kernel's raw handler masks a routed pin before it acknowledges the vector
   (`:irq-level-mask`), under a new raw spinlock `:io-apic-lock`; Lisp writes I/O APIC registers
   only through `%io-apic-write` (acpi.lisp), which holds the kernel lock and that spinlock, since a
   register is selected and written in two steps. `route-gsi :trigger :level` records the route
   while the pin is still masked, then unmasks it; the driver calls `level-unmask` once its device
   no longer asserts the line, before each wait and after its request. `pci-intx-vector` routes a
   PCI function's INTx through its Interrupt Line and the MADT's ISA override (else level, active
   low), one vector per GSI shared by every function on it (`*intx-vectors*`, boot state).
   virtio-blk falls back to INTx without MSI-X: it reads the ISR status to quiet the line.
2. **AHCI.** A driver in the runtime (`ahci.lisp`, after `nvme`): every SATA disk a block device
   behind the same interface as virtio-blk, NVMe and StorVSC, one command slot per port, completing
   by MSI (else INTx, else polling). QEMU's default disks and real SATA disks mount like the others.
3. **The runtime from the boot volume.** The initrd keeps genesis's modules up to the storage
   drivers and FAT32; the modules after them, the compiler and the listener are files on the boot
   volume (`boot/`, `warm/`, `src/`, named as the initrd would name them). The initrd's
   `/boot/zz-volume.fasl` calls `boot-volume-load` (boot-volume.lisp) with the FASLs' names, lengths and
   CRC-32s: the FAT32 volume holding the first as expected is the boot volume, mounted read-only at
   `/boot-volume/` (others are probed and unmounted), and each file, checked, is copied to the DMA
   pool and linked by genesis's own `genesis-load-module`, so the modules sit and are recorded
   exactly as from the initrd. A missing or damaged boot volume is reported and the listener starts
   without the later modules. The self-host disk keeps everything in its initrd, since its
   fixed points compare initrds. The exit test is `genesis-disk-listener` on QEMU's default AHCI
   attachment.

**Rejected.** Parsing the DSDT's `_PRT` for INTx routing: that needs an AML interpreter, and the
Interrupt Line with the MADT's overrides gives the same answer on the machines DJOS runs on. Masking
INTx through the PCI command register in the raw handler: PCI configuration cycles are also two-step
(CF8/CFC) and would need the same lock, and the I/O APIC mask covers devices that share a line.
Keeping the whole runtime in the initrd and calling M6 done: the exit asks for the boot volume.

**Limitations.** A shared level line that a device without a waiting driver keeps asserted wakes the
other drivers on it until that device's driver runs. Interrupts still go to the boot CPU only.

## D106. USB keyboards through xHCI: a polled controller, root ports, boot reports as PS/2 scan codes (STRATEGY.md M9; DRIVERS.md 8; D84)
**Problem.** Many real machines have no PS/2 keyboard; their keyboard is on USB. M9's exit boots on
real machines, so the listener has to take a USB keyboard.

**Decision.** A new warm module, **`clc-runtime/xhci.lisp`** (after `e1000`), drives the first xHCI
controller. DRIVERS.md 8 has the built subset.
- **The controller runs polled.** No interrupter is enabled. Commands and control transfers wait by
  reading the event ring. Typing is read by the console, whose `input-poll` already looks for a
  byte at least every 10 ticks while a reader waits; it calls `*usb-input-poll*` (streams.lisp,
  NIL until `usb-start` sets it) after COM1, PS/2 and the Hyper-V keyboard. Interrupts can come
  later: the poll costs one look at an event TRB.
- **Enumeration** happens once, at `usb-start` (the listener calls it), on root ports only. Each
  port with a device is reset unless already enabled. Then Enable Slot and Address Device; then the
  device descriptor's first 8 bytes, which give EP0's packet size, corrected with Evaluate Context
  if the default was wrong; then the whole device descriptor, and the first configuration, which
  is set.
- **Keyboards.** A boot keyboard interface (class 3, subclass 1, protocol 1) gets SET_PROTOCOL boot
  and SET_IDLE 0. Its interrupt-IN endpoint is configured, and its ring is kept full of 8-byte
  transfers, each with its own report slot.
- **Reports become scan codes.** Each report is compared with the last. Modifier bits that changed,
  and keys released, become set 1 break or make codes; then keys newly down become make codes
  (`*usb-scancodes*`). They go to streams.lisp's `scancode-char`, the PS/2 and Hyper-V decoder,
  so the layouts (D84), Shift, Ctrl and Caps Lock are shared, and so is the one modifier state.
- `usb-devices` lists what was found (port, speed, vendor, product, interfaces, kind, reports
  taken). `*xhci*` and `*usb-input-poll*` are boot state, so an image starts USB afresh.

**Departures.** No hubs, so a keyboard behind a hub is not seen. Mice are recognized but not read.
There is no report protocol, no hot plug (devices attached after `usb-start` are not seen), no key
repeat, and no interrupts.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D107. Static space and the arena are no-execute (STRATEGY.md M9 hardening; OS.md 9; D70)
**Problem.** Every page the kernel maps for itself was writable and executable. A wild jump into the
heap, or a jump to data an attacker had written there, would execute it.

**Decision.** The Lisp heap never holds code. Compiled code is linked into the boot heap (the genesis
unit) and the DMA pool (`fasload`); closures and functions point there. So once `:interrupt-setup`
has turned EFER.NXE on, it sets XD on every 2 MiB page from static space's start to the end of
generation 4 (rounded down), then reloads CR3.
- Only present 2 MiB leaves are marked; a 1 GiB page would be left alone.
- The physmap aliases the same tables, so the heap is no-execute there too.
- Without NX (CPUID.80000001h:EDX[20] clear) nothing changes.
- A jump into the heap or static space is now a page fault (#PF with the I/D bit). On a thread other
  than thread 0 it ends that thread (D79); on thread 0 it is a panic, as any exception there is.

**Not yet.** Code is still writable: the DMA pool holds both code and device buffers. The boot heap
holds both code and stacks, so stacks stay executable. OS.md 9's R-X code, written through a
temporary writable alias, needs code in pages of its own. That is the next step: a code area separate
from the DMA pool.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D108. Compiled code is read-only and executable, written through a no-execute alias; DMA buffers are no-execute (STRATEGY.md M9 hardening; OS.md 9; D107)
**Problem.** After D107 the DMA pool held both compiled code and device buffers, all writable and
executable. A stray write could change code; a jump into a buffer, which a device or the network
fills, would run it.

**Decision.** Code gets pages of its own at the top of the DMA pool.
- **Code memory.** Kernel routine `:code-allocate` (export `GENERIC-CODE-ALLOCATE`, CLC primitive
  `%code-allocate`), under the kernel lock, hands out 16-byte-aligned blocks from the top of the pool
  down (console field `:code-next`). When a block needs more room it takes whole 2 MiB pages and
  clears their writable and no-execute bits. The pool's limit (`:dma-limit`) comes down with them, so
  `%dma-allocate` never reaches code. A synchronous `:tlb-shootdown` follows, so no CPU keeps the old
  entry. That matters most for a stale no-execute entry on a CPU about to run the new code.
- **The alias.** At boot, `:interrupt-setup` maps the whole pool a second time at
  `+code-alias-base+` (PML4 slot 33, from constants.lisp) plus its address, writable and no-execute.
  It also sets CR0.WP, so ring 0 obeys read-only pages (the APs copy CR0), and marks the pool's whole
  2 MiB pages no-execute.
- **The linkers write through the alias.** genesis.lisp `%genesis-link-unit` (so also
  `%genesis-restore`) and system.lisp `link-unit` copy code and apply relocations at
  `address + +code-alias-base+`. They compute against the address the code runs at.
- The rest of the pool (rings, buffers, unit objects, the unit table) stays writable and is
  no-execute.
- **The Hyper-V hypercall page** is page-aligned code memory (system.lisp `hv-code-page`): the
  hypervisor fills that page with its own code, and DMA pages no longer execute.
- `:interrupt-setup` stores R15 in `:heap-next` once the alias's tables are made. Thread areas and the
  frame pool begin there, and the first draft, which didn't, had threads' stacks overwrite the
  alias's tables.

**Departures.** The genesis unit the kernel links into the boot heap, the export thunks and the
kernel's own image stay writable and executable. So do thread stacks (the boot heap mixes them with
that code), and so do the identity pages at the pool's two ends that it shares with other memory.
Code memory costs up to 2 MiB of the pool for the partial page at its top, and the pool's free
middle is shared by code and buffers.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D109. USB hubs: enumerated once through hub class requests, devices addressed by route string (STRATEGY.md M9; DRIVERS.md 8; D106)
**Problem.** D106 saw only devices on the controller's root ports. On real machines a keyboard is
often behind a hub: a monitor's, a dock's, or one on the board.

**Decision.** xhci.lisp enumerates USB 2.0 hubs (device class 9), recursively, up to four hubs below
a root port.
- **Telling the controller.** The hub's descriptor gives its port count and TT think time. A
  Configure Endpoint command with only the slot context added sets the slot's Hub bit, Number of
  Ports, TTT, and MTT (a high-speed hub whose bDeviceProtocol is 2). xHCI 4.6.6 has that command
  evaluate those fields.
- **Ports.** Every port gets SET_FEATURE PORT_POWER, then a wait of bPwrOn2PwrGood plus 100 ms. Each
  port showing a connection gets SET_FEATURE PORT_RESET and is polled until C_PORT_RESET is set. Both
  change bits are then cleared, and after 20 ms of recovery the device's speed is read from the port
  status (low, high, else full).
- **Addressing.** A device on a hub's port is addressed with the hub's root port, a route string
  with that port number in the hub's tier (four bits per tier, xHCI 8.9), and its speed. A low- or
  full-speed device takes the nearest high-speed hub's slot and port as its TT, inherited through
  full-speed hubs. Every slot context the driver writes (Address Device, Configure Endpoint) carries
  these fields (`xhci-slot-context`).
- `usb-devices` gives each device's `:route` and the kind `:hub`.

**Departures.** The hub's status-change endpoint is not used, so there is still no hot plug: devices
are found once, at `usb-start`. No USB 3 hubs: a SuperSpeed hub would need its depth set and
SET_HUB_DEPTH. The polled waits use `thread-yield`.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D110. DMA remapping with VT-d: one domain that maps only the DMA pool's buffers (STRATEGY.md M9 hardening; HAL.md 17; OS.md 15)
**Problem.** Without an IOMMU any PCI device can write anywhere in memory: the Lisp heap, code, page
tables. A device programmed with a wrong address, or a hostile one, corrupts the system. HAL.md 17
names VT-d as the first hardening step.

**Decision.** A new warm module, **`clc-runtime/iommu.lisp`** (after `xhci`), turns on Intel VT-d
DMA remapping when `iommu-start` is called. That is opt-in for now; the test calls it.
- **Discovery.** The DMAR table's remapping hardware unit definitions (type 0) give each unit's
  register base. Each unit's registers are mapped with `%map-mmio`.
- **One domain.** Every PCI function is in domain 1: all 256 root entries name one context table,
  and its 256 entries name one set of second-level tables. Those have 3 levels (39-bit) or 4
  (48-bit), as CAP.SAGAW offers. The tables map only the DMA pool's buffers, read and write, in 4 KiB
  identity pages: from the pool's base (new console field `:dma-base`, set by the kernel when it
  carves the pool) to its limit at `iommu-start` (D108's code pages above it are not mapped).
- **Turning it on.** If ECAP.C is clear, the unit doesn't snoop the CPU caches when it walks the
  tables, so a `WBINVD` (a new no-operand opcode of clc-asm) writes the caches back first. Then a
  write-buffer flush if CAP.RWBF asks for one, RTADDR with SRTP, global context-cache and IOTLB
  invalidations, and TE. Each global command waits for its status bit.
- **Faults** are polled: `iommu-faults` reads and clears the fault recording registers. Each fault
  gives the requester (bus:device.function), the page, the reason and whether it was a write.
  `iommu-status` reports the units, levels, pages and whether translation is on.
- `*iommu*` is boot state: an image starts with remapping off, as the hardware does.

**Departures.**
- The tables were in the pool, so a device could rewrite them (moved out by D113).
- Code pages taken from the pool after `iommu-start` stay mapped.
- No interrupt remapping, no fault events (polled only), no AMD-Vi, and no per-device domains.
- Virtio devices reach memory through the IOMMU only if they offer `VIRTIO_F_ACCESS_PLATFORM` and the
  driver accepts it. QEMU's virtio devices need `iommu_platform=on` for that; DJOS's virtio drivers
  accept it since D111.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D111. Virtio devices accept VIRTIO_F_ACCESS_PLATFORM, so their DMA goes through the IOMMU (D110; virtio 1.2, 6)
**Problem.** A modern virtio device that does not negotiate `VIRTIO_F_ACCESS_PLATFORM` (feature 33)
may use physical addresses and bypass the platform's IOMMU, which is what QEMU's virtio devices do. A
device that offers the feature expects the driver to accept it, and may refuse `FEATURES_OK` if it
doesn't. So the virtio drivers were outside D110's domain.

**Decision.** virtio-net (virtio-net.lisp `virtio-net-attach`) and virtio-blk (block.lisp
`virtio-blk-attach`) accept `VIRTIO_F_ACCESS_PLATFORM` whenever it is offered. The addresses they
give the device are unchanged: physical addresses of the DMA pool, which D110's domain maps at those
same addresses, and which are right with no IOMMU as well. A virtio device that offers the feature is
then confined to the pool once `iommu-start` has run. The graphics driver's Bochs VGA does no DMA.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D112. The listener turns DMA remapping on where the machine has VT-d (D110)
**Problem.** D110's protection was opt-in. A machine that had VT-d ran with devices able to reach
all of memory unless someone called `iommu-start`.

**Decision.** The listener (system.lisp) calls `(iommu-start :report-absent nil)` after the Hyper-V
keyboard and before USB, so the domain is in place before the xHCI controller starts its own DMA. It
is silent when there is no DMAR table: QEMU without `intel-iommu`, and Hyper-V. An error is reported
and the listener goes on without remapping. The boot-volume drivers attached earlier keep working,
since their rings and buffers are already in the pool the domain maps.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D113. The remapping tables are frames of the frame pool, outside every device's reach (D110)
**Problem.** D110 took the root, context and second-level tables from the DMA pool, which the domain
maps. A device could rewrite the tables that confine it, giving itself the rest of memory.

**Decision.** `iommu-page` takes zeroed frames of the frame pool (`%frame-allocate` under the kernel
lock): identity-mapped memory that the domain does not map. `iommu-status` gives the root table's
address (`:root`).

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D114. Guard-page audit: a thread that runs out of stack inside the kernel ends before the kernel starts, not halfway (STRATEGY.md M9 hardening; OS.md 4.6; THREADS.md 5; D45, D79)
**Problem.** The audit went through every stack and the memory around it:

| Stack | Size | Below it | On overflow |
|---|---|---|---|
| thread 0 (the listener's) | the kernel's `stack-bytes` | a 2 MiB unmapped page (console field `:guard`) | page fault on IST 1; "DJOS: stack overflow"; `:trap-recover` halts, since nothing arms the REPL guard (static root slots 6-8) any more |
| other threads, ring-3 threads' kernel stacks | 4 MiB (`+thread-stack-bytes+`) | a 2 MiB unmapped page (thread field `:control-stack-guard`) | page fault on IST 1; the thread ends (D79) |
| per-CPU IST 1 (`#DF`, `#PF`), idle and exit stacks | 16 KiB, 16 KiB, and the rest of the block's first 4 KiB | each other, in the per-CPU block (entry area) | none; their use is bounded and small |
| per-CPU entry stack (TSS.RSP0, D85) | 4 KiB | the entry area | none; holds one frame while the entry code moves it |
| ring 3 programs' stacks (D86) | 8 MiB mapping | unmapped or another mapping, 4 KiB apart (`process-map-next`) | the program's SIGSEGV |

No Lisp code can jump the 2 MiB guard. A function's frame is a few hundred bytes and is written from
the top. APPLY and MULTIPLE-VALUE-CALL push arguments one at a time, and the tail-call copy writes
only where arguments already lay. The binding chain and catch blocks live in frames, and the values
buffer is bounded (`+values-slots+`). OS.md 4.6's binding-stack and alien-stack guards have no
counterpart.

The guard page is correct only where the overflow happens in Lisp code. The kernel runs on the
thread's stack too: an interrupt's frame and `:irq-common`, the allocation trap and the collection it
starts under the kernel lock, and every kernel service. A thread whose stack ran out in there was
ended in the middle, like a Lisp overflow. Recursing to 192 bytes above a thread's stack end and
calling `(%gc 0)` faulted in the guard inside the collector. The thread ended with the world
stopped, and the machine hung. An interrupt whose frame or handler ran into the guard ended the
thread with its vector still in service in the local APIC, which blocks that vector and every
vector of a lower priority on that CPU.

**Decision.** The kernel refuses to start its work in the last part of a thread's stack, instead of
running into the guard partway through.
- `:stack-reserve-check` (RAX = a reserve in bytes) tells whether RSP lies within that many bytes
  above the running thread's guard. Thread 0's guard is console field `:guard` before the scheduler
  starts.
- A first `:klock` (not a recursive one) checks `+lock-stack-reserve-bytes+` (16 KiB) before it
  takes the lock. Every collection and every allocation slow path starts under the lock, and the
  deepest of them uses well under 1 KiB.
- `:irq-common` checks `+interrupt-stack-reserve-bytes+` (20 KiB) right after it pushes its frame.
  This reserve is the larger, so that a handler that takes the kernel lock is never refused it.
- A failed check is a stack overflow, taken while the thread holds nothing. So is a fault in the
  guard. Both go through `:stack-overflow-end`, which acknowledges every in-service vector
  (`:eoi-in-service`; no Lisp code runs with one in service), reports, and goes to `:trap-recover`:
  another thread ends, thread 0 resumes at an armed guard or halts.

The last 16-20 KiB of a stack are therefore Lisp's only while no interrupt arrives and no lock is
taken. A thread that reaches them is out of stack, whichever of the three ways notices first. An
interrupt cut short this way is consumed: a timer tick or an edge-triggered device event is lost, and
a level-triggered line interrupts again. Drivers wait with deadlines.

**Not done (the next step of OS.md 4.6).** An overflow still ends a thread, and on thread 0, where
the listener runs its forms, halts the machine. OS.md 4.6 has the soft guard signal
`control-stack-exhausted` (a STORAGE-CONDITION) on the thread's own stack, with headroom, and re-arm
once the stack unwinds. That needs a limit Lisp code reaches before the reserve: a not-present
4 KiB page above it, from splitting the stack's last 2 MiB page, or a check in each function's
entry, against a limit in the thread block that the handler lowers and the unwind restores. The
guard pages of the per-CPU stacks stay out too: their use is bounded and they share one 2 MiB page.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D115. A stack overflow signals CONTROL-STACK-EXHAUSTED: a soft limit checked at each function's entry (OS.md 4.6; D114)
**Problem.** After D114 an overflow ends its thread, and on thread 0, where the listener evaluates
what is typed, it halts the machine. OS.md 4.6 asks for a soft guard that signals
`control-stack-exhausted` on the thread's own stack, with headroom for the handlers, and is re-armed
once the stack unwinds. A not-present soft-guard page would fault at any push, including inside a
pseudo-atomic section with a raw pointer in a register, where no Lisp code may run.

**Decision.** The soft guard is a limit checked in software, at a point where Lisp code may run.
- Thread field `:stack-limit` (#x98, formerly `:control-stack-low`, which nothing read) is the
  lowest RSP a compiled function may be entered with. It is `+stack-soft-limit-bytes+` (256 KiB)
  above the stack's end (its guard's top). The kernel sets thread 0's at boot and
  `%thread-create-any` sets each other thread's. 0 means no limit (idle threads).
- Every compiled function, once its frame is built and its slots hold valid words, compares RSP with
  the limit (`cmp rsp, [r13+#x98]; jb :clc-stack-exhausted`). The check costs two instructions per
  call.
- `:clc-stack-exhausted` (clc-unit.lisp) lowers the limit to `+stack-handler-limit-bytes+` (32 KiB)
  above the end, which leaves the handlers about 224 KiB, and calls the error handler with code 8.
  The runtime signals `control-stack-exhausted`, a STORAGE-CONDITION, with ERROR.
- If the stack runs out again while that limit is lowered, the stub clears the limit and signals
  again. Past that, D114's reserves and the guard end the thread.
- `:clc-unwind` re-arms through `:clc-stack-rearm`: an unwind (a cleanup's frame or its target) that
  lands `+stack-rearm-bytes+` (16 KiB) above the soft limit puts the limit back.
- Threads record any SERIOUS-CONDITION as their failure (`run-thread`), and so does the system-call
  dispatcher (`%syscall`, giving -EFAULT). Until now both caught only ERROR, and an unhandled
  STORAGE-CONDITION would have reached `unhandled-condition`'s `%halt`.

APPLY's loop that pushes a list's elements as arguments checks the limit before each push, so a list
longer than the stack holds signals too. MULTIPLE-VALUE-CALL pushes at most `+values-slots+` values.

The debugger's table of code names (debug.lisp `*code-names*`) is made again whenever the number of
linked units has changed since it was made, and it is boot state. Before, a function linked after
the first backtrace was named after the global function whose code came before it.

Making it asks for every symbol's SETF function, so `fboundp` must not intern the name it looks for. It did until
2026-12-25: each table added about as many symbols to DJOS-SYSTEM as there were already, and with the chatbot loaded the
first error at the listener filled the heap and halted the machine (`arena exhausted`).

The table is sorted first, and then only neighbors are compared to keep one name for each address (2026-12-26). Before,
`remove-duplicates` compared every pair of the unsorted entries, which was nine tenths of the time.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D116. Every run-time unmap is a synchronous TLB shootdown, the guards of new thread areas included (D64, D70; OS.md 8)
**Problem.** STRATEGY.md section 11 still listed a synchronous shootdown IPI before anything unmaps
memory that running threads may use. D70 built one (`:tlb-shootdown`, `IPI_TLB`). An audit of every
place that clears, narrows or replaces a present entry at run time found it used everywhere but one:
- regions' protect and unmap (D70);
- ring 3's `%user-unmap`, `%user-protect`, `%user-unshare` and `%address-space-fork` (D86-D89);
- code memory taking pool pages read-only and executable (`:code-allocate`, D108).

Mapping a page that was not present needs no flush, so `:map-mmio`, `%user-map` and
`%user-map-frame` need none. Nothing frees heap or DMA pages: the arena and the DMA pool are never
given back. `%address-space-free` frees a dead process's tables. No CPU runs that address space any
more, and the generation it moves makes a reused PML4's PCID slot flush (D90).

The one exception was `:unmap-2m`, the 2 MiB guard of each new thread area, flushed lazily (D64). Each
CPU caught up only at its next switch to a thread. D64 argued no CPU could hold a translation except
from a speculative page walk. If one did, a thread's overflow on that CPU would run through its
guard into the area below.

**Decision.** `:unmap-2m` ends with `:tlb-shootdown`. It is under the kernel lock at run time, as
`%thread-area` holds it, and the shootdown flushes locally alone before the scheduler starts, which
covers thread 0's guard at boot. D64's generation check in `:irq-switch-to` stays: PCIDs (D90) and
`%address-space-free` still rely on it. Creating a thread on a new area now costs one shootdown.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D117. The kernel lock is measured, not split: its contention was the TLB shootdown waiting out a fixed delay (STRATEGY.md section 11; D63, D70)
**Problem.** STRATEGY.md section 11 kept the rest of the kernel lock (DMA pool, page tables) whole
unless a workload showed contention. Nothing measured it.

**Decision.** The kernel counts the lock's use, in interrupt fields from 672, updated under the lock.
- `:klock-acquired`, `:klock-contended` and `:klock-wait-cycles`: outermost acquisitions, the ones
  that waited, and the TSC cycles those waits took.
- `:klock-wait-gc-cycles`: the part of those waits a collection ran in. A collection holds the lock
  with the world stopped, and no split would shorten that.
- `:klock-held-cycles`: the cycles from each outermost acquisition to its release, with
  `:klock-taken-at` as the start.
- `:tlb-shootdown-cycles`: the cycles `:tlb-shootdown` took.

A contended `:klock` keeps the collection count and the wait's start TSC on its stack, both even, so
a collection that scans a parked spinner's stack sees fixnums.

CLC-QEMU `kernel-lock-contention` (clc-programs.lisp) runs four workloads, each on four threads under
`-smp 4`, and prints the figures:
- small objects;
- 80 KB vectors;
- memory regions made and destroyed;
- busybox: `sh` running `busybox true` 20 times, and `sha256sum` of 100 KB, 5 times.

The first measurement (WHPX) had waits outside collections take 27.6% of four CPUs' time with
regions and 34.5% with processes. Shootdowns were 82% and 63% of the time the lock was held, at
about 1.3 million cycles each. `:tlb-shootdown` sent its IPIs and then always waited 20000 PAUSEs
before looking again, so each shootdown took about a millisecond, however fast the CPUs answered.

The shootdown now scans the CPUs' generations between pauses, returns as soon as none is behind,
and sends again only after 20000 pauses (an IPI lost). A shootdown now takes 23,000-48,000 cycles.
Waits outside collections fell to 3.4% (regions) and 3.1% (processes); they are 6.4% with small
objects (chunk refills) and 0.04% with large vectors, whose waits are collections.

The lock stays whole: no workload shows contention that a split would remove.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D118. The boot heap stays below its limit, and the memory beside it is used: frames and thread areas from every free region (D90, D45)
**Problem.** Under Hyper-V (generation 2, 2 GiB) no thread could be made and no address space
created: `run-program` failed with "No memory left for an address space".

Thread areas and the frame pool came only from the boot heap: the largest conventional region below
4 GiB, up to static space (#xF000000). Under Hyper-V that region starts at #x490B000, so it holds
167 MiB. About 31 MiB went before the DMA pool, and the pool took 128 MiB. The 10 MiB of thread 0's
guard and stack then ran past the heap's limit, and so did the per-CPU page: the stack's top 2 MiB
and the CPUs' blocks lay inside static space (heap next #xF404000). Nothing checked it, and static
space's used fields sit far below that offset, so nothing visibly broke.

Meanwhile 61 MiB of conventional memory at #x72A000-#x4400000, below the boot heap's region, went
unused. Only regions above 4 GiB were recorded (D90).

**Decision.**
- **The boot heap stays below its limit.** The DMA pool is cut, with a COM1 line
  ("DJOS: the boot heap is short: a DMA pool of N bytes"), so that thread 0's stack and
  `+boot-heap-reserve-bytes+` (10 MiB: guard, per-CPU page, alignment) fit below the limit. If the
  heap still ends past it after the per-CPU setup, the kernel halts with a message.
- **Every free region is recorded.** `page-table-setup` records the conventional regions below
  4 GiB that hold neither R15 (the boot heap's region) nor static space (the arena's) in the region
  table of D90 (`:high-count`, `:high-regions`, at most 8). They are whole 2 MiB pages, recorded after
  the regions above 4 GiB, which the frame pool still takes first. `:frame-count-address` finds a
  frame's count by searching the table for the region that holds the frame, else in the boot heap's
  table.
- **Thread areas fall back to those regions.** When the boot heap has no room, `%thread-area`
  (thread-areas.lisp `%region-thread-area`) carves an area of 6 MiB (guard, stack, block, in whole
  2 MiB pages) from a region's top and lowers the region's end past it. The frame pool takes chunks
  upwards from the region's next chunk and so never reaches the area. A region whose counts are not
  made yet keeps room for its count table.

**Result.** Under Hyper-V the boot heap ends at #xEA04000 with a 123 MiB pool, and the 60 MiB region
at #x800000 gives frames and thread areas. busybox runs there, four processes at once on four CPUs
(`test-hyperv-pcid.ps1`). See validation-os-and-devices.md, 2026-12-13.

## D122. Win32 console programs in ring 3: PE images in a process's address space, KERNEL32 and msvcrt done in Lisp behind SYSCALL stubs (D85-D89; WINDRV.md is drivers)
**Problem.** Run a Windows x64 console program on DJOS, with the official Win32 build of the Tiny
C Compiler (`tcc.exe` with `libtcc.dll`, MinGW's C runtime, a TLS directory) as the test. Such a
program needs these pieces of Windows:
- its images laid out at their RVAs, relocated and bound;
- the DLLs it imports: KERNEL32 (28 functions), msvcrt (about 100 functions and variables) and USER32
  (`MessageBoxA`);
- TLS callbacks and DllMain run before its entry point;
- a TEB reached through GS: MinGW's startup reads `gs:[0x30]` before `main`.

**Decision.**
- **A Windows program is a `process` (processes.lisp) with a `win32` slot** (win32.lisp `win32`).
  It has an address space of its own, a ring-3 thread, mappings (`vma`) filled on first touch,
  `process-wait` and `process-end`. `%syscall` sends its system calls to `%win32-call` and its
  exceptions to `%win32-exception`, which reports and ends the program unless a demand fault fills
  a page.
- **The system DLLs are this system's.**
  - Each function of `+w-functions+` is a 32-byte stub in the system image at `#x7FF000000000`:
    `mov r10, rcx; mov eax, index; syscall; ret`, R10 because SYSCALL takes RCX, as NT's own stubs
    do.
  - A function returning a double ends with `movq xmm0, rax`; `ldexp` begins with `movq r10, xmm0`.
  - `%win32-call` binds the call's frame and calls the Lisp function. `%w-arg` reads arguments from
    R10, RDX, R8, R9, then from the stack above the shadow space; a va_list is read as words.
  - The result goes to the frame's RAX whole: the vector slot is set to `+frame-sigreturn+`, so the
    kernel keeps RAX, since a 64-bit result need not be a fixnum.
  - Variables (`_fmode`, `_acmdln`, `__initenv`, `__argc`, `__argv`, `_environ`, `_iob`) are words in
    the system image's data page.
  - What calls the program back is ring-3 machine code (`+w-ring3-code+`, checked against
    clc-programs.lisp `win32-ring3-lap` by CLC `win32-ring3-golden-bytes`):
    - `_initterm`;
    - `qsort`, an insertion sort;
    - START, the thread's first instruction. It calls each entry of a start table that Lisp writes:
      the TLS callbacks and DllMain (DLL_PROCESS_ATTACH) of each DLL, dependencies first; then the
      program's TLS callbacks and entry point (RCX the PEB); then ExitProcess.
- **The loader** (`w-load-module`):
  - builds the image in Lisp at its RVAs;
  - applies base relocations when the preferred base is taken;
  - binds imports by name or ordinal, loading a PE DLL from beside the image when it is not this
    system's, and refuses an image with any import missing, naming them all;
  - reads the export table (GetProcAddress) and the TLS directory;
  - writes the image into ring 3 and gives each section its protection from its characteristics.
- **TLS and the TEB.** Each image with a TLS directory gets a block holding its template, its index
  written where the image says, and a TLS array whose address is the TEB's +#x58. The TEB (NT_TIB
  stack bounds, Self at +#x30, ClientId, the PEB at +#x60) is the thread's FS base.
- **The kernel gives ring 3 GS = FS.** `:irq-return-user` writes the FS base to
  IA32_KERNEL_GS_BASE as well, which ENTRY-EXIT's SWAPGS makes ring 3's GS base. Linux programs do
  not use GS (glibc, musl and Go keep their TLS in FS).
- **The heap** is a 4 GiB mapping filled on first touch at `#x10000000000`. `malloc` and the rest
  keep their blocks in Lisp (address to size, free lists by size), so no header in the program's
  memory can be overwritten.
- **Files.**
  - A path is a Windows path on drive C:, whose root is a DJOS directory (`run-windows-program
    :root`). Separators are `\` or `/`. A name in the volume in memory may differ in case.
  - An initrd's file (a string of byte characters) is read as those bytes.
  - `fopen`, `_open` and the stdio and io functions keep a file's bytes in Lisp and store them at
    `fclose`, `_close`, `fflush` and exit.
  - stdout and stderr go to the process's output streams.
- **printf, scanf and strtod** are Lisp: flags, widths, precisions, `h l ll I64 z` (long is 32
  bits), `%f %e %g` from the exact rational value, `%[`.

**Not yet.**
- One thread: no `CreateThread`; critical sections do nothing.
- No SEH: an exception ends the program. `SetUnhandledExceptionFilter` is recorded but not called.
- `RtlAddFunctionTable` is accepted and ignored.
- (D150 has since added `atexit`, CR LF in text files, `LoadLibrary`, console input, the wide-character
  functions and child processes.)

**Alternatives.**
- *Running Microsoft's own msvcrt.dll and kernel32.dll.* They need ntdll and the NT system calls
  beneath it.
- *Implementing msvcrt in ring-3 machine code.* A large body of hand-written assembly; Lisp
  through a system call is fast enough for a compiler that calls it a few thousand times.
- *A GS base field of its own in the thread block.* No 8-byte header slot is free, and a Linux
  program never looks at GS.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D123. Win32 GUI programs in ring 3: window procedures called back through a Lisp thread of the program's own, USER32 and GDI32 on a canvas (D122, D82)
**Problem.** Run a Windows GUI program, Wine 8.0's Minesweeper (`winemine.exe`, PE32+ built with
MinGW against ucrtbase; Wine's open-source build, since Microsoft's `winmine.exe` is not
redistributable). Beyond D122 it needs:
- 41 USER32, 6 GDI32, 5 ADVAPI32 and 23 ucrtbase functions, InitCommonControls, and wide
  strings (`wsprintfW`, `__p___wargv`, `GetCommandLineW`);
- its resources: bitmaps, a string table in many languages, a menu and an accelerator table;
- calls into the program from inside a call: CreateWindowExW sends WM_NCCREATE and WM_CREATE, and
  the window procedure, while handling them, calls MoveWindow and RedrawWindow, which send WM_MOVE,
  WM_SIZE and WM_PAINT. NT does this with KeUserModeCallback.

**Decision.**
- **Calls that may call the program back are `:callback` functions** in the function table. Their
  stub is `mov r10, rcx; mov eax, index; jmp CALLBACK-ENTRY`, ring-3 code
  (`+w-ring3-code+`, golden-bytes checked):
  - CALLBACK-ENTRY makes the system call.
  - When the answer has R10 = 0, it returns RAX.
  - When R10 = 1, it calls RAX with RCX RDX R8 R9 (32 bytes of shadow space, the stack aligned) and
    passes the result in R10 to system call #xFFFF. That call's answer is the next step.
- **The Lisp of a callback function runs on a Lisp thread of the program's own** ("win32 calls",
  started at the first such call). The program's thread and that thread take turns through two
  one-slot mailboxes (`win32-to-lisp`, `win32-to-program`). Each message is one of:
  - `(:invoke function arguments)`;
  - `(:call function a b c d)`;
  - `(:result value)`;
  - `(:return value)`.
- **In Lisp a callback is a plain call**: `(%w-call-back procedure hwnd message wparam lparam)`.
  - While it waits, it serves the callback functions the procedure calls, which nest: DefWindowProcW
    inside DispatchMessageW sends WM_CLOSE, then WM_DESTROY.
  - A Lisp thread keeps the nesting in its own stack, so ring 3 needs no second stack and the kernel
    no new mechanism.
  - Every other call still runs on the program's thread with its frame. `%w-arg` reads the
    arguments the program's thread copied (`*w-args*`) when there is no frame.
  - Both threads stop waiting once the process has ended. The Lisp thread then takes the program's
    windows off the screen.
- **USER32 and GDI32** (`clc-runtime/win32-gui.lisp` and the files split from it, which its header lists):
  - **The screen.** Windows are drawn on one screen canvas (graphics.lisp, flushed at 30 Hz), the
    desktop under them. A window has a frame drawn in Lisp: a border, a caption with its title on
    the 8x16 font's grid, a close box, and a menu bar with the menu's top items.
  - **Painting.** Each window keeps an invalid rectangle. RedrawWindow with RDW_UPDATENOW and
    UpdateWindow send WM_PAINT at once; otherwise GetMessageW makes one.
  - **Drawing.** BeginPaint erases with the class brush. DCs (a window's client area, or a memory DC
    with a selected bitmap) are drawn on with BitBlt, which copies rows between the canvas and the
    bitmaps, clipped on both sides.
  - **Resources.** They are read from the module's laid-out image. A name's language is chosen in
    this order: US English, neutral, any English, the first.
  - **Bitmaps.** DIBs (1/4/8/16/24/32 bits, palettes, bottom-up or top-down) become pixels in the
    screen's format.
  - **Other resources.** LoadStringW reads string tables; menus are parsed into items (GetMenu,
    CheckMenuItem); accelerators are virtual keys, since D198 with their
    modifiers, or characters (TranslateAcceleratorW sends WM_COMMAND).
  - **Messages.** GetMessageW waits on the program's thread, looking every 10 ms. In order it takes:
    input, posted messages, WM_QUIT, WM_PAINT, then due timers (SetTimer).
  - **Input.** Input is injected from Lisp (since D124 it comes from the mouse too, since D198 from the keyboards): `win32-mouse`, `win32-click` and `win32-key`, routed to
    the window under the point or the one holding the capture. A left click on the close box is
    WM_SYSCOMMAND SC_CLOSE. `win32-wait-idle` waits until the program waits with nothing to do.
  - **The registry.** It is a Lisp table (`*w-registry*`, kept in images; `win32-registry-set`,
    `win32-registry-value`), with RegOpenKeyExW, RegCreateKeyExW, RegQueryValueExW and
    RegSetValueExW over it.
- **ucrtbase.** Its names map onto D122's functions, plus `__stdio_common_vsprintf`, `rand`/`srand`
  (MSVC's generator), `strcspn` and the wide startup functions (`__wargv`, `_wenviron` and
  GetCommandLineW's string in the data page). `w-format` takes `wide`: `%s` is then UTF-16, and
  `%hs`/`%ls`/`%ws` choose for themselves. HeapAlloc and HeapReAlloc use the heap (PEB.ProcessHeap
  is its base).

**Not yet.**
- Dialogs: DialogBoxParamW reports and returns IDCANCEL; MessageBoxW prints.
- Menus are drawn but not opened by a click.
- No window classes of the system's (buttons, edit controls), no fonts or text drawing for
  programs.
- No GDI beyond BitBlt's copy (every ROP copies), no regions.
- No mouse or keyboard driver feeds the queue: QEMU's PS/2 or USB tablet is the next step.
- One window procedure call at a time per program; no SendMessage between programs.

**Alternatives.**
- *Callbacks on the program's thread with a ring-3 continuation stack.* KeUserModeCallback's design:
  the kernel saves the system call's state and runs the callback on the user stack. In Lisp the
  state of a half-done USER32 function is a Lisp stack, which only a thread can keep.
- *USER32 as ring-3 code.* Window management in machine code; Lisp is far shorter, and a paint is a
  few dozen system calls.
- *Microsoft's winmine.exe.* Not redistributable, so a test cannot fetch it. Wine's is LGPL and
  pinned (Debian's package by SHA-256).

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D124. A PS/2 mouse: the i8042's aux port polled, one drain shared with the keyboard, a pointer over the canvas, Win32 messages from its packets (DRIVERS.md 7; D82, D123)
**Problem.** D123's Minesweeper takes input only from Lisp (`win32-click`). A person at QEMU's or a
machine's screen needs a mouse. The i8042 is already the PS/2 keyboard's, and `ps2-poll` dropped
the aux port's bytes.

**Decision.**
- **One drain of the i8042** (streams.lisp `i8042-drain`).
  - It runs while a console kernel found the controller or a mouse is started.
  - It is guarded by an atomic flag (`*i8042-busy*`, `%swap-car-fixnum`), so only one thread reads
    port 0x60 at a time.
  - It reads every waiting byte: the aux port's (status bit 5) go to `*ps2-aux-byte*`, the
    keyboard's into a queue of at most 64 scan codes.
  - `ps2-poll` drains, then decodes the queue, so the console never takes a mouse byte and the mouse
    never loses a key.
- **The mouse** (`clc-runtime/mouse.lisp`, a warm module after `iommu`).
  - **Starting.** `mouse-start` holds the i8042 while it enables the aux port (0xA8). In the command
    byte it turns the aux clock on and leaves IRQ 12 off. It then sends the mouse 0xF6 and 0xF4
    through 0xD4, each answered by ACK.
  - **Polling.** A thread drains the i8042 a hundred times a second. Polling keeps the IRQ routing
    of D51 out of it; a hundred packets a second is more than a mouse sends.
  - **Packets.** 3-byte packets: a first byte without bit 3 is skipped to regain the frame, overflow
    drops the motion, and PS/2's y goes up. Each moves an absolute pointer clamped to the screen, and
    the hooks (`add-mouse-hook`) get x, y and the buttons. `mouse-position` also gives the number of
    packets taken.
- **The pointer** is an arrow written to the framebuffer over a canvas (graphics.lisp
  `set-canvas-cursor`); the canvas itself is not changed. Moving the arrow copies the canvas back
  where it was. `flush-canvas` draws it again after any copy that went over it.
- **Win32** (win32-screen.lisp). The screen starts the mouse when there is a framebuffer. Its hook moves
  the pointer and makes each changed button a press or a release at the pointer (`win32-mouse`), and
  anything else a WM_MOUSEMOVE. Winemine then shows the pressed cell under a held button.

**Not yet.**
- No wheel (IntelliMouse's 4-byte packets). IRQ 12 came with D174.
- No USB mouse or tablet (QEMU's absolute `usb-tablet`, which Hyper-V lacks anyway; Hyper-V's
  synthetic mouse is a VMBus device).
- No acceleration.

**Alternatives.**
- *IRQ 12 with `%wait-word`.* It needs the mouse's own vector (the keyboard's IRQ 1 shares the
  console's) and the pin unmasked. Polling costs a few port reads every 10 ms and is simpler to get
  right with two readers.
- *Drawing the pointer into the canvas.* It would be painted over by every BitBlt and would need a
  save-under kept in step with the programs' drawing.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D125. More kernel work in Lisp: physical frames, image framing and boot linking (D95-D97)

**Status.** Accepted (2026-12-13). See validation-kernel-and-compiler.md.

**Decision.** Use the phase where Lisp can do each job without weakening the rules
for boot, collection or preemption.

- After D95 no raw kernel path calls the physical frame pool. `frame-pool.lisp`
  allocates and counts frames under D96, using the existing word stores and bulk
  fill. Allocation and count lookup require the caller's lock; retain and release
  take it themselves because the page cache also calls them outside the lock.
  Thread areas and frame chunks share the calculation of space for a region's
  count table. D89, D90, D93 and D118 keep their layouts and allocation order.
- The kernel collects under the lock. D142 supersedes the initial copy:
  the kernel freezes and checksums both halves before resuming mutators.
  Lisp frames and writes them after unlocking (SAVE-RESTORE.md 9).
  Installation and relocation of the live heap stay in the kernel.
- The embedded bundle is known at build time. `boot-link` reads its original
  LFB1/COFF bytes and resolves REL32 references against D58's thunks and earlier
  members. Thunks now immediately precede the aligned texts: both endpoints
  move by the same amount, so the builder can compute every adjustment. A bad
  object or missing definition fails the build. Boot verifies the original
  member CRCs, copies the texts, adds the adjustments to the existing addends
  and calls the last entry. The member table still describes the original objects
  and loaded texts for D65. The EFI image also contains a directory in lookup
  order (32-bit record length and thunk-relative offset, NUL-terminated name;
  zero length ends it). Genesis `genesis-resolve-name` reads it without consing or
  shared scratch; `:boot-symbols` reuses the old resolver flag at static +3376.
  `boot-info-address` is a constant like `interrupt-state-address`. Later units still link
  at run time, and the disk and image formats are unchanged.

## D127. The Hyper-V synthetic mouse (D124, DRIVERS.md 7b)

`mouse-start` prefers the synthetic channel when offered, falling back to the
i8042. The channel uses the existing VMBus packet transport with its inbound
interrupt masked. A thread waits on the write index, leaving the console's
keyboard interrupt routing alone. Both transports feed `mouse-update`, so
Win32 and other hook clients need no device-specific input path.

Keep the negotiated channel for the boot, not in saved images. `mouse-stop`
joins the reader; a restart skips reports accumulated while stopped.

## D128. Console output in Lisp (D95, D96, D97)

The kernel probes COM1 and the i8042, records GOP geometry, clears the screen
and reserves the shadow grid. Its own boot and panic diagnostics use only
bounded polled COM1, not Lisp or the framebuffer. `boot.lisp` writes serial
diagnostics independently of the warm modules. Console flag 8 distinguishes
text output (CR before a bare LF) from byte-exact serial test output, even
without GOP or after a graphics mode change.

Once `text-console.lisp` loads, streams, keyboard echo and terminal bytes use
`console-byte` under D96. The renderer reads the shadow rather than video
memory, redraws only changed cells on scroll and inverts the cursor cell.
The interrupt-time runlight is independent of this path.

## D132. Structured keyboard events

Keyboard input is structured. A keystate tracker (`clc-runtime/keystate.lisp`) turns key transitions from PS/2 (`ps2-keyboard.lisp`, set 1 with E0/E1 prefixes), the Hyper-V synthetic keyboard (`vmbus-keyboard.lisp`) and USB (xhci.lisp feeds set-1 codes to `scancode-feed`) into events `(:key :code C :ctrl :meta :super :hyper :shift :state :down|:up)`. Meta is Left Alt, Super the Windows keys, Hyper Right Alt or Menu, so AltGr is not a character modifier. Characters still come from the layout tables (`*keymaps*`, console field `:keymap`). Events go through `*kernel-input-event-queue*` (256 entries, spin lock). Lisp reads them with `read-key-event` and `listen-key-event`. `input-poll` keeps its byte contract by transcoding key-down events with `key-event->vt100-bytes` (Ctrl letters, ESC prefix for Meta, ESC [ sequences with xterm modifier parameters). `scancode-char` is gone. Enter now sends LF; the keypad follows Num Lock (off at boot). Dead keys and compose are out.

The cooked console interprets navigation sequences and Emacs control keys before
delivering a line to Lisp. Only the listener's form reader enables its 64-line
history and submits on a newly typed outer `)` at the end of the line.
The editor tracks nesting across lines, ignoring escapes, character literals,
strings, escaped symbols and comments. It never calls the Lisp reader to
probe for completion, so read-time effects run only once. Ring-3 terminal
input still receives the original bytes (D91).


## D133. /dev/fb0 for ring-3 programs

`open("/dev/fb0")` (processes.lisp `open-special`) gives a `:framebuffer` descriptor when `(framebuffer)` exists, else -ENOENT. `ioctl` goes to `fb-ioctl`: FBIOGET_VSCREENINFO (0x4600) writes the 160-byte `fb_var_screeninfo` (32 bpp; colour offsets follow the memory byte order, so :rgbx has red at bit 0 and :bgrx red at bit 16), FBIOGET_FSCREENINFO (0x4602) the 80-byte `fb_fix_screeninfo` (LP64 size; id "djos-fb", smem_start, smem_len, line_length, packed pixels, true colour); other requests give -ENOTTY. `mmap` accepts shared writable mappings of it, offset page aligned and within the framebuffer's pages, and maps the physical pages at once (rolling back with -ENOMEM); a fault would map them too (`fill-framebuffer-page`). Those pages are not pool frames: `%user-map-device` (environment.lisp) writes the entry with software bit 10, `+pte-device+`, and `%user-unmap`, `%free-table` and `%fork-table` never release, retain or copy such a page (a fork shares it writable); `%user-protect` keeps the bit. `write` to the descriptor gives -EINVAL. A fatal exception in a ring-3 thread prints its vector, error code, address and RIP on the console (`%user-exception`). While a program holds the console's terminal, `console-held?` makes the listener's `console-read-byte` leave the keyboards to the terminal's input thread, so a program started with `:wait nil` gets its keys. The pixels go straight to the GOP linear framebuffer (write-back, no flush needed on Hyper-V); a program should read the stride from `line_length`.

## D134. Graceful shutdown under Hyper-V

**clc-runtime/hv-util.lisp** serves the VMBus shutdown (0E0B6031-5213-4934-818B-38D90CED39DB) and heartbeat (57164F39-9115-4E78-AB55-382F3BD5422D) integration channels, one thread each (\hv-util-start\, called by the listener after the keyboard). A packet is a pipe header, an ICMSG header (message type at +12 of the ICMSG, size +18, status +20, transaction and flags +24/+25) and the message; a reply is the same packet with the status set and the flags changed to transaction|response (1|4: the host's request carries 1|2, and a reply that keeps 2 makes the host mark the service No Contact). Negotiation answers the highest framework and message versions; a heartbeat's sequence number is incremented; a shutdown request (flags 0 or 1: Stop-VM sends 1) is answered, then \hv-util-power-off\ writes the store, unmounts the volumes (an error in either is printed and the next step goes on) and calls \%reset-system 2\ (UEFI ResetSystem, shutdown). Other flags get status 0x80004005. Channels are polled; \*hv-shutdown-hook*\ lets a test take over the power-off. Under QEMU there is no VMBus, so the module is Hyper-V-only and checked there: Heartbeat and Shutdown show OK in \Get-VMIntegrationService\, and \Stop-VM\ (no \-TurnOff\) ends the VM cleanly. Key-Value Pair Exchange, Time Synchronization and VSS are not served.

## D135. Asynchronous thread interrupts

`interrupt-thread` appends a thunk to the target's `interrupt-queue` (+#x110, a precise GC root) and sets `interrupt-pending` (+#x108) under the kernel lock. The same lock protects dequeue and block reuse. A remote CPU gets VEC_IPI_INTERRUPT (#xF3, export `GENERIC-INTERRUPT-KICK`, primitive `%interrupt-kick`). A timer tick retries every millisecond.

**Delivery** (kernel-interrupts.lisp `interrupt-delivery`, from the tick before its slice countdown and from the IPI) diverts a thread only where the scheduler could preempt it: ring 0, RIP outside kernel text, not pseudo-atomic, CR8 below 2, no alien stack or ring-3 address space, `interrupt-mask` (+#x120, 32 bits) 0, a function in static root 16 (`:interrupt`) and `+interrupt-stack-margin-bytes+` of stack. It adds 1 to the mask, saves the interrupted RIP in `interrupt-rip` (+#x128) and sets the frame's RIP to `:interrupt-entry`. The RIP cannot go on the interrupted stack: the CPU pushes the interrupt frame at the 16-aligned RSP, so the word below RSP may be the frame's SS slot. A blocked unmasked target becomes runnable with `interrupted-state` (+#x118) set; `wait-word` checks it before returning.

**Nesting.** The 64-bit `pseudo-atomic-depth` (+#x100) is separate from `preemption-pending` (+#x30). CLC increments it around allocation and initialization, stores with their barriers and Lisp-held kernel locks. On the transition to zero `GENERIC-PA-YIELD` handles any deferred switch or stop, then delivers eligible callbacks directly through `:interrupt-trampoline` using the call's return PC. This also handles self-posts. The trampoline clears the pending flag; the dispatcher publishes the remaining queue before calling each thunk outside the lock.

The stub pushes `interrupt-rip`, the flags and volatile registers, saves the 2 KiB values buffer and x87/SSE state, calls static root 16 (`%run-interrupts`) and restores the interrupted state on return. During Lisp calls each FXSAVE64 dword is a fixnum so the moving collector cannot mistake arbitrary bits for a descriptor. Scheduler switches instead keep the raw 512 bytes below the aligned saved frame, outside the GC scan. Root 16 is reinstalled at boot, not written into the 16-root image header.

**Masking.** The return stub lowers the mask. A non-local exit instead restores the destination's depth from the upper dword of its unwind entry's kind word (D39). CLC publishes only complete catch entries, protects binding changes and stack unlinking, and defers interrupts through cleanups. New workers start masked until the destruction catch exists. There are 17 static roots and 3802 TLS slots from #x130. CLC 0.2 uses a new ASDF cache because compiled code embeds these offsets.

**Users.** `destroy-thread` throws to the worker's catch in `run-thread`, so cleanup forms run. Mutex acquisition stays masked until release is protected; condition waits install the retake before release. FASL linking (not user toplevel execution), program output and finalizer registry edits use masked mutexes. The Bordeaux-Threads ports use asynchronous delivery; `check-interrupts` is a compatibility no-op.

Checked by CLC-QEMU `thread-interrupts` (sleep, condition wait, order, a finished thread, a consing loop, mask, `destroy-thread` cleanup) and `thread-interrupts-smp` (four CPUs, 900 interrupts with consing handlers through collections, `gc-verify`).

**SB-THREAD compatibility.** `clc-runtime/sb-thread.lisp` exposes the DJOS
thread, mutex and waitqueue types through `SB-THREAD` (`:sb-thread` in
`*features*`). Workers bind `*current-thread*` before enabling interrupts.
`join-thread` preserves multiple values and distinguishes `:timeout`, `:abort`
and `:self-join`. `symbol-value-in-thread` accesses only an existing TLS
binding, not the global value. `thread-os-tid` is the DJOS scheduler ID.

The package accepts relative timeouts in seconds. `condition-notify` wakes
one waiter by default; `condition-broadcast` wakes all. A timed-out
`condition-wait` returns without the mutex. The original DJOS functions keep
their absolute deadlines, broadcast notifications and unconditional mutex
reacquisition. Use one API consistently for a given waitqueue. Semaphores
and reader/writer locks use DJOS mutexes and condition queues. `barrier`
uses a full fence even for weaker requests. This is not an emulation of
SBCL's foreign threads, session management or runtime diagnostics.

## D139. Large DMA pool

The low boot heap ends at static space (240 MiB). A pool that cannot fit
even in that entire interval instead starts at `+arena-base+` (256 MiB),
rounded in size to whole 2 MiB pages. The default is 640 MiB, leaving
headroom for linked code and boot allocations above the 500 MiB target.
The nursery starts at 896 MiB; the generation sizes and both card-table
biases use that start. Static addresses and the SLS base do not move.
Code stays within REL32 reach of the boot thunks. Insufficient contiguous
RAM stops boot rather than reducing this reservation. Small test kernels
with explicit smaller pools retain D118's boot-heap allocation.

## D140. Isolated CFFI

Reuse D85's address spaces and D86's exception dispatch, not the NT driver's
ring-0 bridge. Each loaded DSO owns its mappings; each call starts a fresh
ring-3 thread with a private mailbox. Only the return and allocation services
are available to that thread. The caller waits for worker exit before reading
the result, signalling a condition or reclaiming mappings.

The collector moves objects and a page can contain several of them. Mapping
an octet vector's heap pages directly would expose unrelated objects and
leave stale mappings after collection. Lend dedicated pages instead, copying
at the boundaries of the buffer scope, not at every call. See [CFFI](../CFFI.md).

`call-with-cage` leases one of 32 lazily mapped 2 MiB stacks, each above
an unmapped page. The cage mutex protects leases, transfer ranges and heap
allocation, not foreign execution. A nested call by the owner uses the same
slot. Close refuses active leases and recycling waits for the last release.

## D141. Linux library workers

With `:linux-root`, use the D88 process loader instead of extending D140's
freestanding relocator. One persistent process runs `/bin/djos-cffi` with
the distribution's interpreter. Its `dlopen` handles dependencies, symbol
versions, TLS and constructors. The initial task parks at `0xCF13` and runs
`pthread_create` once per new slot. Only that task may clone, once per
request, with `CLONE_VM`, `CLONE_THREAD` and `CLONE_SETTLS`. D87 installs
libc's FS base. The child gets its own mailbox before becoming runnable,
then publishes its `dlsym` wrapper
and return stub by syscall `0xCF11` (`0xCF12` reports a loader error).
The worker parks in `task-wait` until the caller publishes a request.
Only the worker writes its saved user frame. `0xCF10` returns RDI (the
saved RAX) and XMM0 and parks again. Close resumes the initial task into
libc exit. Demand faults still use D86; terminal faults end the shared
process and reach the caller's CFFI restarts through its own mailbox.

The worker's syscall allowlist excludes device aliases, process creation and
networking. Write access is opt-in, confined to files directly under the
root's `/data` on a flush-capable mount. FAT32 exposes `:flush` through
the mount protocol. Linux `F_GETLK` and nonblocking `F_SETLK` for absolute,
nonnegative ranges share process-owned locks on the open file; closing
any descriptor for it releases that process's locks. Linux `AT_RANDOM`
and `getrandom` use `secure-random-octets` rather than CL `random`.

## D147. Futures

Each future owns a mutex, a thunk and a result slot. The thread that
claims the mutex runs the thunk once, clears it and publishes one tagged
outcome: a list of values, a serious condition, or abandonment. The
outcome is never overwritten. A failed computation is reported in the
touching thread, not by the worker's top-level error handler.

`delay` needs no scheduler. `future` also submits the work to a FIFO
implemented by two lists under a dispatch mutex. The worker limit is the
online CPU count, with a minimum of two for overlap on a single CPU.
Workers drain the queue and retire under the same lock used for submission;
no idle thread keeps yielding. A worker skips any job already claimed by
a toucher. User code runs outside the dispatch lock.

`touch` can execute unclaimed work directly. This lets a saturated pool
resolve nested dependencies without allocating more stacks, and works
when no worker can be started. It does not resolve cyclic dependencies.
Worker lists and queues are per-boot state, not persistent tasks.

## D150. Windows console programs as subprograms: `run-program` takes PE files, with stdin, children and the console (D122, D89, D91)
**Problem.** D122 ran `tcc.exe`, but not console programs in general. They had no stdin, no child
processes, no wide-character functions and no `atexit`. `run-program` took ELF files only. One import
DJOS lacked refused the whole program, even if the program never called it.

**Decision.**
- `run-program` looks at the file's first two bytes: `MZ` goes to `run-windows-program`, anything else
  is an ELF file as before. Both take `:input`, a stream for stdin (ELF programs gain it too), and
  `:terminal`, with the same default in the listener. `:arguments` may be a string for a PE program: the
  rest of the command line as it is. Windows programs parse their own command line, and `cmd.exe` does
  not read the quoting a list of words needs.
- A missing import of a system DLL is bound to a stub of its own. Calling it ends the program with
  `DJOS: X called DLL!Name, which DJOS lacks` and exit code `#xC0000139`. No made-up result is returned.
  A missing DLL that is not Windows' own, or a missing export of one, still refuses the program.
- API sets (`api-ms-win-*`) and KERNELBASE are KERNEL32; `api-ms-win-crt-*` and VCRUNTIME140 are UCRTBASE.
  MSVCRT and UCRTBASE have each other's functions.
- Files, pipes and the console are `w-file`s behind handles and descriptors alike. A child shares its
  parent's standard `w-file`s, so their positions and unread input are shared too. A pipe's end closes
  with the last handle or descriptor of it, or when the program that has it ends.
- A child is a `process` with a parent, in its parent's process group: Ctrl-C reaches both. A program that
  called `SetConsoleCtrlHandler` survives it; its handler is not called.
- `GetConsoleMode` succeeds only when the program has the terminal, which is how Windows programs find that
  they are redirected. Console modes are the terminal's termios flags.
- The last error is in the TEB, and the PEB has process parameters: programs read both without a call.
- Functions that call the program back (`exit` running `atexit`'s, `bsearch`, `LoadLibrary` running
  `DllMain`) run on the program's Lisp thread (D123). `setjmp` and `longjmp` work on the call's frame.
- Every code page is UTF-8, and local time is UTC.

New code is in `clc-runtime/win32-console.lisp` (KERNEL32) and `win32-crt.lisp` (the C runtime, text,
USER32 and SHELL32; its header lists the files later split from it), declared with the macro `define-win32`.

**Not yet.**
- Threads, exceptions and sockets: D151 has since added them.
- Only a child's three standard handles are inherited.
- No services, COM, Windows security or registry listing; the console's cursor position is not known.
- `runtime-forms`, the single-unit runtime of the ANSI harness, leaves the two new files out: with them it
  has more than the 65535 relocations a COFF section can count.

**Alternatives.**
- *Refuse a program with a missing import, as D122 did.* `cmd.exe` imports `GetFileSecurityW` and never
  calls it in ordinary use.
- *Return zero from missing functions.* The program would go on with wrong results.

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D151. Threads, exceptions and sockets of Win32 programs (D150, D123, D87, D44)
**Problem.** A program that D150 runs had one thread, ended at its first exception, and had no sockets. Most
C++ programs, and many Rust ones, need at least one of these.

**Decision.**
- *Threads.* A Windows thread is a ring-3 thread of the process with a TEB, a stack and thread-local storage of
  its own. Lisp does one call of a program at a time, under the program's lock; whatever may wait lets the lock
  go. A thread's `:callback` functions run on a Lisp thread of its own, made at the first such call.
- *Waiting.* Everything that waits (`WaitForSingleObject`, `WaitForMultipleObjects`, critical sections, slim locks, condition variables,
  `WaitOnAddress`, `InitOnce`, pipes, sockets) goes through `w-wait-until`, a predicate looked at again when something
  is changed, on the thread's wake word. So Ctrl-C and `ExitProcess` end any of them.
- *Exceptions.* A processor exception, or `RaiseException`, becomes an `EXCEPTION_RECORD` and a `CONTEXT` on the program's
  stack. Vectored handlers come first, then a walk of the frames by the image's own unwind data (`.pdata`, `.xdata`). The language handlers
  are the program's: C++'s are in its runtime (`__CxxFrameHandler3`, `4`). DJOS supplies `__C_specific_handler`,
  `RtlUnwindEx`, `RtlVirtualUnwind`, `setjmp` and `longjmp`, which unwinds and restores XMM6-XMM15.
- An exception nobody handles goes to `SetUnhandledExceptionFilter`'s filter, then ends the program with the
  exception's code as its exit code. A line says where it happened.
- *Sockets.* The machine's own addresses are served between the programs' sockets, with or without a network.
  Other addresses go through net.lisp, whose `tcp-connect` is split so that a socket can connect without
  blocking (`tcp-connect-start`) and end one direction (`tcp-finish`).
- *DLLs.* `vcruntime140.dll` and `msvcp140.dll` beside a program are loaded as its own, and Microsoft's code in them does C++
  exceptions. DJOS does not supply them: a program linked with `/MD` needs them copied beside it.

New code is in `clc-runtime/win32-threads.lisp`, `win32-exceptions.lisp` and `win32-sockets.lisp`, the last
Win32 module. The programs that test it are in `clc-tests/win32/`, built by its `build.bat`.

**Not yet.**
- Overlapped I/O and completion ports, the thread pool's timers and waits, asynchronous procedure calls, a
  timer's completion routine, TLS, and named events, mutexes and semaphores: D152 has since added them.
- Fibers and `RtlInstallFunctionTableCallback`.
- Threads' priorities and affinities are accepted and have no effect.

**Alternatives.**
- *Let several calls of a program run in Lisp at once.* Every table a program's threads share would need a lock
  of its own. Calls are short, and those that wait let the lock go.
- *C++ exceptions in Lisp.* Their tables differ by compiler version, and the program or its DLL already has the code.

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D152. Asynchronous I/O, Windows' own TLS, the thread pool and named objects for Win32 programs (D151, D78, D44)
**Problem.** Most network libraries for Windows (Go's runtime, libuv, ASIO, .NET's) are built on overlapped I/O
and completion ports, and reach HTTPS through Schannel and CRYPT32. Under D151 they failed at their first
`OVERLAPPED`. Thread-pool timers and named objects shared between processes were missing too.

**Decision.**
- *Operations.* An overlapped call (`ReadFile`, `WriteFile`, `WSARecv`, `WSASend`, `AcceptEx`, `ConnectEx`,
  `TransmitFile`, a named pipe's `ConnectNamedPipe`) either finishes at once or becomes an operation of the
  process's *service*, a Lisp thread that does the waiting. When an operation ends, it finishes as Windows does:
  the status block is written, the event signalled, a packet goes to the completion port, or a completion
  routine is queued to the thread as an APC. `FILE_SKIP_COMPLETION_PORT_ON_SUCCESS` and `CancelIoEx` behave as on Windows.
- *Completion ports* are the process's own objects: `GetQueuedCompletionStatus(Ex)` waits with `w-wait-until`,
  LIFO, limited to the port's concurrency.
- *APCs.* `QueueUserAPC`, `ReadFileEx`/`WriteFileEx` routines and a waitable timer's routine run when the thread
  waits alertably (`SleepEx`, `WaitFor...Ex`, `GetQueuedCompletionStatusEx`), as on Windows.
- *The thread pool.* The `Tp...` API (work, timers, waits, I/O) and the old one (`QueueUserWorkItem`, timer
  queues, `RegisterWaitForSingleObject`) run their callbacks on pool threads. These are ring-3 threads of the program
  that wait in `DjosPoolWorker` and end after ten seconds without work. The service keeps the alarms.
- *Named objects.* Events, mutexes, semaphores and waitable timers with a name are shared by every program, in
  one table, counted by handles. A mutex whose owner ended is abandoned (`WAIT_ABANDONED`).
- *TLS.* `crypto.lisp` (hashes, HMAC, HKDF, AES-GCM, ChaCha20-Poly1305, X25519, P-256/P-384 ECDSA, RSA PKCS#1
  and PSS), `x509.lisp` (DER, certificates, chains, host names) and `tls.lisp` (a sans-I/O TLS 1.3 and 1.2
  client) are portable Lisp. `win32-schannel.lisp` is Schannel's SSPI over that client. Its CRYPT32 stores and
  chains trust `*tls-trusted-roots*` (`trust-certificates`). The flags returned equal those asked for, since curl
  checks them.
- *KUSER_SHARED_DATA.* It is mapped read-only at `#x7FFE0000` in every program, with clocks kept every millisecond
  while a program runs. The frame goes back to the pool with the last program.

New code is in `clc-runtime/win32-async.lisp` (its header lists the files later split from it) and `win32-schannel.lisp`, and in the portable `crypto.lisp`,
`x509.lisp` and `tls.lisp`.

**Not yet.** TLS server contexts (`AcceptSecurityContext`), client certificates, renegotiation, session resumption,
OCSP and revocation (curl needs `--ssl-no-revoke`), and the system's root store: DJOS trusts only the roots it is given.

**Alternatives.**
- *Do each overlapped operation on a Lisp thread of its own.* Programs keep thousands of sockets
  open; one service thread per process waits for them all.
- *Load Windows' own `schannel.dll` and `ncrypt.dll`.* Their dependencies reach far into the system, which DJOS
  does not have.

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D153. Foreign PE libraries: Windows DLLs in ring 3, called through CFFI (D152, D150, D85)
**Problem.** Lisp calls an ELF library's functions through CFFI: the library runs in a ring-3 cage, alone or
in a Linux process, and Lisp reaches it only through a mailbox. A Windows DLL could only be loaded by a Windows program.

**Decision.**
- `cffi:load-foreign-library` of a PE file starts a Win32 process that has no program. It loads the DLL and the DLLs
  it needs as D150 loads a program's, runs their DllMains and TLS callbacks, and then runs `DjosLibraryServe`
  where a program's entry point would be. The DLL's exports are the cage's entry table.
- *The transport.* Each CFFI slot (a Lisp thread's lease, as for ELF cages) has a server: a ring-3 thread of the
  process, the first being its own thread. Its mailbox holds the state, request and result. The caller puts a
  request in it and wakes the server, whose Lisp makes the call with `%w-call-back`, the same mechanism as a
  program's callbacks, and puts the result back. The server follows Microsoft's convention: RCX RDX R8 R9,
  XMM0-3 by position (and the integer register too, for variadic callees), then the stack above the shadow space.
  The result is RAX or XMM0.
- Nothing in the DLL's address space names a Lisp object or a kernel address. A string argument is copied into the
  process's heap for the call's time. Pointers are the process's addresses, read and written with `cffi:mem-ref`.
  Transfer buffers are mapped in the cage window, which the process's images are kept out of.
- The DLL is a Windows program in all but its entry point. Its system calls are the Win32 personality's (heap,
  files, threads, sockets, TLS, exceptions), and it may start threads of its own.
- A fault the DLL does not handle ends the process. The call signals `cffi-access-violation` (or another
  `cffi-foreign-fault`), and the cage refuses calls until `recycle-cage` reloads it. A call that takes longer than
  30 s ends the process too. `cffi:close-foreign-library` closes every server: the process ends through
  `ExitProcess`, so the DLLs hear of it, and every frame goes back.

New code is in `clc-runtime/win32-library.lisp`, now the last Win32 module, with small changes to cffi.lisp
and cffi-elf.lisp (`cage-process`, the slot and invoke paths). `%w-call-back` takes XMM arguments and returns XMM0
as a second value.

**Not yet.** Structures by value and 32-bit DLLs (callbacks came with D154). A slot's server thread is not
reclaimed until the library closes.

**Alternatives.**
- *Load the DLL into a bare cage, as an ELF library.* A DLL imports KERNEL32 and a C runtime, which DJOS has only as
  the Win32 personality of a process. A cage of its own would need those imports bound to something else.
- *Call on the caller's own stack through a ring-3 thread made per call, as a bare ELF cage does.* A DLL keeps
  per-thread state (TLS, `GetLastError`, the C runtime's), so a Lisp thread keeps one DLL thread for its calls.

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D154. Callbacks from foreign libraries into Lisp, for DLLs and ELF libraries (D153, D85)
**Problem.** A foreign library often takes a function pointer: a comparison, a visitor, a completion routine. Lisp
code lives in the Lisp heap and runs in ring 0, so a pointer to it in a ring-3 address space could only be a stub
that crosses back, and the Lisp it reaches must run where the library's caller expects.

**Decision.**
- `cffi:defcallback name result ((variable type) ...) body` registers a Lisp function with its foreign signature
  (`*foreign-callbacks*`; redefining keeps the index), and `(cffi:callback name)` is an address in the current
  library's address space: a stub per library and callback, written the first time it is asked for.
- *ELF cages.* The stub (16 bytes on the cage's stub page at `+cage-stubs+`+#x1000) is
  `mov r10, rcx; mov rax, index<<32 | #xCF05; syscall; ret`. A freestanding cage's worker sends the request to
  the Lisp thread that made the call and waits. A Linux-mode library (`linux-library-syscall`) does the same through
  its `linux-rpc`. The arguments are read the System V way: integer registers RDI RSI RDX R10 (RCX's value, moved by
  the stub) R8 R9, XMM0-7 as their own bank, the rest on the stack above the return address. The answer goes back in
  RAX or XMM0.
- *PE libraries.* The stub (32 bytes at the system image +#x16000) is `mov r10, rcx; mov rax, index<<32 |
  position; jmp CALLBACK-ENTRY`, where `position` is the Win32 function `w-lisp-callback`'s. The library's ring-3 thread
  enters Lisp as any `:callback` function does, and the arguments are read Microsoft's way: RCX RDX R8 R9 or XMM0-3
  by position, then the stack above the shadow space.
- *Where the Lisp runs.* A callback runs on the Lisp thread whose foreign call is in progress, the one that is
  waiting for its result. Specials, handlers and restarts are therefore the caller's, as they would be with a
  library in the same address space. The library's side waits meanwhile and serves any nested foreign call the
  callback makes: a freestanding cage on another slot, which `call-with-cage` leases, and a DLL on the same server
  thread. A callback from a thread the library started itself, which has no caller, runs on that thread's own Lisp
  side.
- *Errors.* A callback that unwinds (an error handled outside the call, a throw) ends the foreign call. The
  library is then in an unknown state, so it is marked failed and refuses calls until `recycle-cage`, as after a
  fault. An error inside a callback from a library's own thread is reported, and the callback returns 0.
- Arguments of type `:string` are copied out of the library's memory; a callback cannot return a `:string`.

**Alternatives.**
- *Run the callback on the library's thread, in Lisp, without returning to the caller.* That loses the caller's
  dynamic environment, and two Lisp threads would run for one logical call.
- *Map Lisp code into the cage.* That contradicts D153: nothing in the library's address space names a Lisp object
  or a kernel address.

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D155. Modal windows for Win32 programs: dialogs and message boxes (D123, D150)
**Problem.** Many Windows programs are, or open, modal windows: a dialog from a template (`DialogBoxParam`), a
message box. DJOS's Win32 personality drew windows that programs register and paint themselves, but it answered
`DialogBoxParamW` with IDCANCEL and `MessageBoxW` by printing.

**Decision.**
- **`clc-runtime/win32-dialogs.lisp`** (a warm module before `win32-library`). A dialog is a top-level `w-window`
  whose procedure is a Lisp function. That function calls the program's DLGPROC and then does DefDlgProc's work.
  `w-send` calls a Lisp procedure directly and an address through `%w-call-back`.
- *Templates.* DLGTEMPLATE and DLGTEMPLATEEX come from the image's RT_DIALOG resources or from memory
  (`DialogBoxIndirectParam`, `CreateDialogIndirectParam`). Dialog units are two pixels each way, and the kernel font
  is 8 by 16.
- *Controls.* Push buttons, default buttons, check boxes, radio buttons with their groups, group boxes, static text,
  single- and multi-line edit fields (ES_NUMBER, ES_UPPERCASE/LOWERCASE, ES_READONLY, ES_PASSWORD, ES_WANTRETURN),
  list boxes, combo boxes (simple, drop-down, drop-down list) and comctl32's progress bars, trackbars and up-down
  controls (a buddy, UDS_SETBUDDYINT, alignment, arrow keys) are `w-control`s. They have handles, which the dialog item functions and SendMessage accept, and
  the dialog draws them and hit-tests them itself, with no window of their own.
- *Input.* The default procedure handles the following:
  - clicks: automatic check boxes and radio buttons, list rows, a combo box's arrow and its dropped list, a
    trackbar's channel, an up-down control's halves;
  - Tab, Enter (the focused button, else the default one; a new line in an ES_WANTRETURN field), Escape and
    Space;
  - arrow keys: radio groups, lists, trackbars, an up-down control's buddy;
  - typing: into a field (EN_CHANGE, CBN_EDITCHANGE), or the first matching item in a list;
  - mnemonics: Alt+letter, or the letter alone where the focus takes no text, which presses a button or moves to
    the control after a label;
  - the close box (IDCANCEL).
  Notifications go out as Windows sends them: LBN_SELCHANGE, CBN_SELCHANGE/DROPDOWN/CLOSEUP, and
  WM_HSCROLL/WM_VSCROLL with TB_ or SB_ codes.
- *Modal loop.* A modal dialog runs its own message loop on the program's Lisp thread until `EndDialog`. The
  program's other windows still get paints and timers but not input. Its owner window is disabled meanwhile, with
  a gray caption, and `EnableWindow`/`IsWindowEnabled` work on windows too. `win32-wait-idle` works as for GetMessage.
- *MessageBox.* `MessageBoxA`/`W` and `-ExA`/`W` build a template: wrapped text above a row of buttons for each
  MB_ type. The focus starts on the MB_DEFBUTTONn button, and Escape is IDCANCEL (IDOK for an OK box). The text also
  goes to the program's error output. A console program with no framebuffer gets the default button's answer at
  once, as before, since no one could see the box.
- *Dialog item functions.* `GetDlgItem`, `GetDlgCtrlID`, `Get`/`SetDlgItemText`(A/W), `Get`/`SetDlgItemInt`,
  `CheckDlgButton`, `IsDlgButtonChecked`, `CheckRadioButton`, `SendDlgItemMessage`, `SendMessage` (text, BM_ and
  EM_LIMITTEXT messages to controls), `Get`/`SetWindowText`, `EnableWindow`, `SetFocus`, `GetParent`,
  `MapDialogRect`, `IsDialogMessage`, `DestroyWindow` and `CreateDialogParam` (modeless). The LB_ and CB_
  messages (strings, insertion, deletion, sorting, selection, search, item data, the dropped state), PBM_, TBM_,
  UDM_ and EM_GETLINECOUNT/REPLACESEL/SETREADONLY are supported, and so is `InitCommonControlsEx`.
- *Driving dialogs from Lisp.* `win32-controls` lists a dialog's controls with their values. `win32-click-control`
  clicks one by its text (without ampersands), its ID or its label's text. `win32-choose` picks an item of a list
  or combo box by clicking. `win32-type` types into the focused field (WM_CHAR), `win32-key :alt t` types a
  mnemonic, and `win32-window-enabled` tells whether a window takes input.

**Not yet.** Common controls beyond the progress bar, trackbar and up-down control (list views, tree views,
tabs, tooltips) are drawn as nothing. (Controls became windows in D156: CreateWindowEx of a system class and
subclassing work.) An edit field's caret is
always at the end of its text, and lists select one item, with no LBS_EXTENDEDSEL or multiple selection.

**Alternatives.**
- *Make every control a real `w-window` with a class procedure in ring 3.* That needs USER32's control classes
  as ring-3 code. A dialog's controls drawn by the dialog in Lisp keep it small, and a program sees the same
  handles and messages.

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D156. Controls are windows: CreateWindowEx of a system class, subclassing (D155)
**Problem.** Under D155 a control existed only inside a dialog template, and the dialog handled its input.
Most Windows programs that are not dialogs make their controls themselves, with
`CreateWindowExW(0, L"BUTTON", ...)` in the WM_CREATE of an ordinary window. Many also subclass a control:
`SetWindowLongPtrW(GWLP_WNDPROC)` installs their own procedure, which calls the old one through `CallWindowProcW`.
Under D155 both failed.

**Decision.**
- **A control is a window.** Its handle is a window handle for every user32 function a program calls on it:
  `SendMessage`, `DispatchMessage`, `ShowWindow`, `MoveWindow`, `SetWindowPos`, `DestroyWindow`, `IsWindow`,
  `IsWindowVisible`, `GetClientRect`, `GetWindowRect`, `InvalidateRect`, `SetFocus`/`GetFocus`, `GetParent`, and
  `Get`/`SetWindowLong(Ptr)`. The `w-control` record stays: it has a `visible` slot (from WS_VISIBLE; a hidden
  control is not drawn, hit or focused), a `procedure` slot (NIL means its class's) and `longs`.
- **Hosts.** `CreateWindowEx` of BUTTON, EDIT, STATIC, LISTBOX, COMBOBOX or comctl32's progress bar, trackbar and
  up-down control (`+w-system-classes+`), with WS_CHILD, makes a control of the parent window's **host**
  (`w-host`). For a dialog the host is the dialog itself. For an ordinary window it is a `w-dialog` that is not
  `real?`, made the first time and registered under the window's handle. Its controls are drawn after the window's
  own WM_PAINT (`*w-after-paint*`, called by `w-send`). They go when it goes (`*w-window-gone*`: after its
  WM_DESTROY, as in Windows, where `IsWindow` of a child is still true in the parent's WM_DESTROY).
- **Input goes to the control.** `w-message-for-input` gives a mouse message to the child control under the point,
  in that control's coordinates (`*w-child-input*`; a button release goes to the pressed control). It gives keys
  and characters to the host's focused control (`*w-key-input*`). The program's GetMessage therefore sees the
  control's handle, as on Windows.
- **The class procedure is `w-control-default`.** It handles clicks, keys (`w-control-key`), characters
  (`w-control-char`), WM_GETDLGCODE, WM_PAINT, WM_SETFOCUS and, through `w-control-message`, every control message
  of D155. `w-send-control` calls a subclass's ring-3 procedure with `%w-call-back`, else that function.
- **Subclassing.** `GetWindowLongPtr(GWLP_WNDPROC)` of a control, or of a dialog whose procedure is Lisp, answers
  the stub address of the system function `DjosWindowProc`. Calling that address, directly or through
  `CallWindowProc`, runs the class procedure of the window it is called for (`w-class-procedure`). Storing it back
  removes the subclass.
- **The dialog manager (`w-dialog-navigate`).** It serves Tab, Enter (unless an ES_WANTRETURN field or a dropped
  combo box wants it), Escape, arrows in a radio group, and mnemonics: on WM_SYSKEYDOWN, or on WM_CHAR when the
  focus takes no characters. Before the target's procedure gets a message, `w-deliver` gives it to the dialog
  manager. This happens in the modal loop and in `IsDialogMessage`, which now serves any window that has a host,
  as on Windows.

**Alternatives.**
- *Separate `w-window`s for controls.* Each would need a window on `*w-windows*`, a gui and its own composition, so
  every walk over the program's windows would have to skip children. A host's control list already gives the
  drawing order, the hit test and the focus.

**Not yet.** A control cannot be a parent of controls of its own (a parent given as a control places the new one
relative to it, in the same host). A program's own window classes do not nest inside a window either (WS_CHILD of a
registered class is still a top-level window; D157 made them children). No `SetParent`. `WM_CTLCOLOR*` is not sent.
(D158 added `SetParent` and `WM_CTLCOLOR*`; a control still cannot parent controls.)

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D157. Child windows of registered classes (D123, D156)
**Problem.** A window of a class the program registered, created with WS_CHILD and a parent, became a top-level
window of its own: placed by screen coordinates, drawn over everything and given keys as if it were the program's
main window. Its "menu" argument, a child's ID, was taken for a menu handle. Programs that build their user
interface from panels, canvases and toolbars of their own classes were unusable.

**Decision.**
- **A window has a `parent`** (`w-window/parent`). Its rectangle stays in screen pixels, which the rest of the GUI
  code already uses. `w-shift` moves a window and its descendants together, and `w-place-window` (MoveWindow,
  SetWindowPos) takes a child's position in its parent's client coordinates. WM_MOVE reports the client area's corner
  in those coordinates for a child and in screen coordinates for a top-level window.
- **Order.** `CreateWindowEx` puts a child above its parent and the parent's other descendants in `*w-windows*`, so
  the topmost-first walk finds a child before its parent. Painting goes bottom-up (`w-next-message` takes the
  bottommost window to paint), so a parent paints before its children. Invalidating a window invalidates its visible
  children too, since its painting covers them.
- **Clipping.** `w-clip-rect` is a window's client rectangle within every ancestor's. A DC's clip, `w-fill-client`
  and a child's frame use it. `w-window-at` finds a child only where it shows inside its parent.
- **Visibility and input.** A window is shown only when it and all its ancestors are visible (`w-shown?`), and it
  takes input only when they are all enabled (`w-usable?`).
- **The focus.** `w-gui/focus` is the window `SetFocus` chose. Keys go to it while it is inside the program's topmost
  usable top-level window, else to that window (`w-key-window`). A modal dialog therefore still takes the keys from
  its owner. `w-move-focus` sends WM_KILLFOCUS to whatever had the focus (a control, through its procedure, or a
  window) and WM_SETFOCUS to a window that takes it. A click on a control moves the focus to the control's window as
  well.
- **IDs.** A child's ID is GWLP_ID (`w-window-id`). `GetDlgItem` and `GetDlgCtrlID` find child windows as well as
  controls. `GetParent`, GWLP_HWNDPARENT, `IsChild`, `GetAncestor`, `ScreenToClient`, `ClientToScreen`,
  `MapWindowPoints` and `EnumChildWindows` (controls and child windows, each child before its own descendants) answer
  for them.
- **Destruction.** A window's WM_DESTROY comes first, then its controls' and its child windows', which still exist
  during it, as on Windows.
- **Lisp side.** `win32-windows` lists top-level windows only; `win32-child-windows` lists a window's children.

**Alternatives.**
- *Positions relative to the parent.* That is closer to Windows, but every user of `w-window/x` (frames, DCs, hit
  tests, blits) would have to add up ancestors. Moving the descendants when a parent moves is cheaper, since
  windows move rarely.

**Not yet.** `SetParent`, WS_CLIPCHILDREN and WS_CLIPSIBLINGS (a parent's painting is followed by its children's
instead), WS_EX_CONTROLPARENT navigation through child windows in `IsDialogMessage`, and child windows inside a
modal dialog (the modal loop sends input only to the dialog and its controls). All four came with D158.

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D158. Clipping, GDI colors, SetParent and the dialog manager over child windows (D156, D157)
**Problem.** After D157, a parent painted over its children and siblings over each other, so programs that rely on
WS_CLIPCHILDREN or WS_CLIPSIBLINGS flickered or lost their drawing. GDI had only BitBlt: no brush, no FillRect,
no text. Controls ignored their parent's `WM_CTLCOLOR*` answer. There was no `SetParent`. `IsDialogMessage` and
the modal loop saw only one window's controls, so Tab stopped at a child window's edge, and a dialog template
item of the program's own class became an inert control.

**Decision.**
- **Clipping (win32-screen.lisp).** A window's client area may draw on `w-visible-pieces`: `w-clip-rect` minus
  `w-exclusions`. Those are its visible children under WS_CLIPCHILDREN, the siblings above it or above an
  ancestor with WS_CLIPSIBLINGS, and the top-level windows above its own (`w-siblings-above`), cut by `w-subtract`
  into at most four rectangles each. `w-dc-surface` returns the pieces as a seventh value, and `w-blit`,
  `w-fill-client`, `w-surface-fill` and `w-surface-text` draw only inside them. A parent with WS_CLIPCHILDREN no
  longer invalidates its children when it is invalidated.
- **GDI (`win32-gdi.lisp`, a warm module before `win32-dialogs`).** A DC has a text color, a background color and
  a background mode. `w-brush` is a solid brush (`CreateSolidBrush`). `w-brush-color` understands brushes, stock
  objects and system colors + 1 (`GetSysColorBrush`). `GetSysColor` comes from `w-system-colorref`. The new
  functions are `SetTextColor`, `SetBkColor`, `SetBkMode`, `GetTextColor`, `FillRect`, `TextOutA/W`,
  `DrawTextA/W` (lines at newlines or DT_SINGLELINE; DT_CENTER, DT_RIGHT, DT_VCENTER, DT_BOTTOM, DT_CALCRECT) and
  `GetTextExtentPoint32A/W` (8 by 16 a character). `DeleteObject` frees brushes too.
- **`WM_CTLCOLOR*`.** `w-ask-colors` sends each visible control's message to its window, with a fresh DC and the
  control's handle: EDIT, LISTBOX, BTN, or STATIC for labels, check boxes, radio buttons, read-only fields and
  ranges. A dialog also gets WM_CTLCOLORDLG. A brush in the answer gives the paper and the DC's text color the
  ink (`w-control/colors`, `w-dialog/paper`). This happens only on the paint path (the dialog's WM_PAINT and
  `*w-after-paint*`), where calling ring 3 is safe; later redraws use what was answered. A DLGPROC's answer to
  these messages is taken as a brush, not as a BOOL.
- **`SetParent`.** A window and its descendants move to the new parent's subtree in `*w-windows*` at the same
  position in its client coordinates (`w-reparent-window`). Parent 0 or `GetDesktopWindow`'s handle makes the
  window top-level. A window cannot be moved into itself or a descendant. A control moves to the new window's
  host (`w-reparent-control`).
- **The dialog manager over a tree.** `w-dialog-navigate` works from a root window (the dialog, or `IsDialogMessage`'s
  window, through `w-host`). `w-tab-walk` lists its controls and visible child windows in creation order (handles
  grow), a WS_EX_CONTROLPARENT child replaced by its own walk. Tab moves among the WS_TABSTOP targets with
  `w-give-focus` (WM_KILLFOCUS and WM_SETFOCUS), Enter finds the default push button anywhere in the walk, and
  mnemonics reach every control in it. A focused child window keeps the keys its WM_GETDLGCODE wants.
  `IsDialogMessage` and the modal loop deliver to any control or window under the root (`w-deliver` takes either).
- **Templates.** A dialog template item whose class the program registered becomes a child window of that class
  (`w-template-window-class`, `w-make-window`, the Lisp half of `CreateWindowEx`), made before WM_INITDIALOG.

**Alternatives.**
- *Region objects for clipping.* Rectangle lists are enough for rectangular windows and keep each drawing
  primitive a loop over pieces.

**Not yet.** A control still cannot parent controls. Shift+Tab (the input events carry no Shift). The common
controls beyond D155's (list view, tree view, tabs, tooltips). GDI has no lines, pens, fonts other than the
kernel's, or regions. A child window's frame is not clipped by siblings above it. All five came with D159.

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D159. Common controls, controls inside controls, Shift+Tab, and GDI's pens, shapes, fonts and regions (D158)
**Problem.** D158 left five gaps. A control could not be the parent of other controls, but a tab control's pages
usually are its children. Shift+Tab did not go back, because input events carried no Shift. There were no list
views, tree views, tab controls or tooltips. GDI had no pens, lines, shapes, fonts or regions. A child window's
frame was not clipped by the siblings above it.

**Decision.**
- **Controls inside controls (win32-dialogs.lisp).** A `w-control` has a `parent`, another control. Its rectangle
  stays in the host's client pixels, and `w-shift-control` moves the controls inside along with it.
  - `CreateWindowEx` with a control as the parent makes such a control. `SetParent` moves a control into one and
    keeps its position relative to the parent's corner.
  - `GetParent`, `IsChild` and `GetAncestor` know about parent controls. Destroying a control destroys the
    controls inside it first.
  - WM_COMMAND, WM_HSCROLL/WM_VSCROLL, WM_CTLCOLOR* and WM_NOTIFY go to the parent control's procedure, as on
    Windows, where a program subclasses the parent to hear them.
  - Shown and usable mean the control and every control it is inside (`w-control-shown?`, `w-control-usable?`).
  - Controls are drawn in tree order (`w-control-order`), each one piece at a time of `w-control-pieces`: the
    window's visible pieces within the parent controls. graphics.lisp's `*canvas-clip*` limits `fill-rectangle`
    and the glyphs to the piece, so controls are also clipped by sibling windows above.
  - `w-control-at` goes down into a control's children before taking the control itself.
  - A dialog's background is filled only on its visible pieces.
- **Double clicks.** A second press on the same control within half a second and four pixels is
  WM_LBUTTONDBLCLK (`w-double-click?`), since the control classes have CS_DBLCLKS. A control's class procedure
  treats it as a press, and a common control also as a double click.
- **Keys.** `w-gui/keys` holds the virtual keys that are down, from the input events. `GetKeyState` and
  `GetAsyncKeyState` read it, and the dialog manager's Tab goes back while Shift is down. `win32-key` takes
  `:shift`.
- **Common controls (`win32-common.lisp`, a warm module after `win32-dialogs`).** Each kind keeps its own state in
  the control's `extra`. Notifications are WM_NOTIFY with an NMHDR and what follows it, in a zeroed block of the
  program's heap (`w-control-notify`). A real dialog's answer is its DWLP_MSGRESULT. ITEMCHANGING, SELCHANGING,
  ITEMEXPANDING and TCN_SELCHANGING can refuse a change.
  - *List view:* report view with columns, a header whose clicks are LVN_COLUMNCLICK, full-row selection and
    grid lines; its other views show one column. Single or multiple selection (Ctrl), the focused item,
    LVN_ITEMCHANGING/CHANGED, NM_CLICK, NM_DBLCLK, LVN_ITEMACTIVATE and LVN_KEYDOWN. Sorted styles and
    LVM_SORTITEMS (the program's comparison through `%w-call-back`). The LVM_ messages for items, subitems,
    columns, states, finding and hit testing.
  - *Tree view:* items under items, with handles of their own. Buttons (TVS_HASBUTTONS, TVS_LINESATROOT),
    TVN_SELCHANGING/CHANGED and TVN_ITEMEXPANDING/EXPANDED (A or W by how the control was made), selection by
    clicks and the arrows, Left/Right collapsing and expanding or moving to the parent or child, and double
    clicks. TVM_INSERTITEM (TVI_FIRST, TVI_LAST, TVI_SORT), GETNEXTITEM, SELECTITEM, EXPAND, GET/SETITEM,
    DELETEITEM, HITTEST, GETITEMRECT, ENSUREVISIBLE and SORTCHILDREN.
  - *Tab control:* a row of tabs over its page. Clicks and Left/Right choose a tab through TCN_SELCHANGING and
    TCN_SELCHANGE. TCM_SETCURSEL is silent. The TCM_ messages for items, ADJUSTRECT, GETITEMRECT, HITTEST and
    SETITEMSIZE.
  - *Tooltip:* a popup of its owner window, held in the owner's host, not drawn as a control. Tools are
    rectangles or, with TTF_IDISHWND, controls and windows. Their text is given, or asked for with
    TTN_GETDISPINFO, which is answered by `lpszText` or `szText`.
    - `w-tooltips-see`, called from `w-child-input` under the GUI's lock, posts each mouse message of the owner and
      its child windows to the tooltips there as WM_MOUSEMOVE, with the original message in WPARAM. So the tip
      shows from the program's own DispatchMessage or IsDialogMessage, where calling ring 3 is allowed.
    - A TTF_SUBCLASS tool's tip shows (TTN_SHOW) when the mouse comes over it and goes (TTN_POP) when it leaves or
      a button goes down.
    - TTM_RELAYEVENT, tracking tips (TTM_TRACKACTIVATE, TTM_TRACKPOSITION) and the TTM_ tool messages are served.
    - The tip is drawn over the screen and again after each paint (`w-tips-redraw` from `*w-after-paint*`).
  - `win32-controls` shows their state; `win32-tooltip`, `win32-common-state` and `win32-common-row` are for tests.
- **GDI (win32-gdi.lisp).**
  - A DC has a selected pen, brush and font, a current position, a clip region and the DC_BRUSH and DC_PEN colors.
    `SelectObject` works for all of them, and a region selected becomes a copy as the clip region.
    `GetStockObject` covers every stock object; `GetCurrentObject`; `DeleteObject` frees pens, fonts and regions.
  - Pens: `CreatePen`, `CreatePenIndirect`; a width is a square brush, dashes are solid, PS_NULL draws nothing.
    `CreateHatchBrush` is solid; `CreateBrushIndirect` (BS_NULL); `SetDCBrushColor`, `SetDCPenColor`.
  - Drawing: `MoveToEx` and `LineTo` (Bresenham, the last point left out), `Polyline`, `Polygon` (alternate rule,
    at pixel centers), `Rectangle`, `Ellipse`, `SetPixel`, `GetPixel` and `FrameRect`, all through
    `w-call-with-painter`, which works the surface out once and fills spans within the DC's pieces.
  - Fonts: `CreateFont` and `CreateFontIndirect` give the 8 by 16 font at the nearest whole multiple of the asked
    height. TextOut, DrawText, GetTextExtentPoint32 and `GetTextMetrics` follow the scale.
  - Regions: lists of rectangles. `CreateRectRgn`, `CreateRectRgnIndirect`, `CreateEllipticRgn` (a rectangle a
    row), `SetRectRgn`, `CombineRgn` (AND, OR, XOR, DIFF, COPY), `OffsetRgn`, `PtInRegion`, `RectInRegion`,
    `EqualRgn`, `GetRgnBox`, `FillRgn` and `PaintRgn`.
  - A DC's clip region (`w-dc-clipped`, in its coordinates): `SelectClipRgn`, `ExtSelectClipRgn`,
    `IntersectClipRect`, `ExcludeClipRect` and `GetClipBox`.
- **Frames.** A child window's frame draws only on `w-frame-pieces`: its rectangle within its parent's client
  area, without the siblings above it that it, or an ancestor, clips with WS_CLIPSIBLINGS.

**Alternatives.**
- *Child windows for tooltips' tips.* A tip drawn over the screen and redrawn after paints is enough for programs
  that only show text, and needs no stacking of a popup above other programs' windows.

**Not yet.** A window of a registered class inside a control (`CreateWindowEx`, `SetParent`: error 1406). Image
lists, icons, state images, label editing, virtual list views, owner draw and NM_CUSTOMDRAW. A list view's other
views as icons. A tree view's lines. Tooltip delays (a tip shows at once), balloons, multi-line tips and titles.
Dashed pens, other line joins, arcs and pies, real fonts and italic or bold. (D160 did all of these.)

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D160. Image lists, icons, the list view's views, label editing, virtual and owner-drawn lists, custom drawing, tree lines, tooltip delays and balloons, and GDI's pens, arcs and TrueType text (D159)
**Problem.** D159 left a list of things undone. A window of a registered class could not live inside a control.
There were no image lists or icons, so list views, tree views and tab controls showed no pictures. There were no
state images or checkboxes, no label editing, no virtual (LVS_OWNERDATA) list views, no owner drawing and no
NM_CUSTOMDRAW. A list view's icon, small icon and list views were drawn as one column. Tree views had no lines.
Tooltips showed at once, as plain boxes on one line. GDI drew every pen solid and square, had no arcs or pies, and
its only font was the 8 by 16 console font scaled up.

**Decision.**
- **The paint path.** Drawing a list view, a tree view or an owner-drawn tab control now calls the program
  (NM_CUSTOMDRAW, LVN_GETDISPINFO, TVN_GETDISPINFO, WM_DRAWITEM). That is only allowed where ring 3 may be called.
  - `*w-painting*` (win32.lisp) is true only while controls are drawn on the paint path: a dialog's WM_PAINT,
    `w-after-paint`, and a control's own WM_PAINT. `%w-call-back` binds it to NIL again.
  - Anywhere else, `w-draw-control` invalidates such a control's rectangle in its window
    (`w-common-calls-program?`), and the paint path draws it later.
  - These controls are drawn once, not once per visible piece. `*w-pieces*` holds all the pieces, and each part
    is drawn on every piece through `w-each-piece`. So the program is called once per item.
  - The program draws through a DC that `w-control-dc` makes on the control: `w-dc` slots `shift` (the
    control's corner) and `bounds` (the pieces).
  - `w-redraw-control` also redraws the controls inside a control.
- **Windows inside controls (win32-windows.lisp).** `CreateWindowEx` and `SetParent` accept a control as the parent.
  The window's parent becomes the control's host window, and `w-window/container` is the control. Its position is
  relative to the control's corner, and the control clips it (`*w-container-geometry*`, `w-container-limit`).
  It moves and is destroyed with the control. `GetParent`, `IsChild` and `GetAncestor` answer the control.
- **Images (win32-images.lisp).**
  - *Icons* (`w-icon`: pixels and alpha) come from .ico files and RT_GROUP_ICON resources, by the size closest to
    the one asked for, scaled when none matches. The stock IDI_ icons are drawn. Covered: `LoadIcon`,
    `LoadImage` (bitmaps, icons and files; cursors are a placeholder), `CreateIconIndirect`, `DrawIcon`,
    `DrawIconEx` and `DestroyIcon`.
  - *Bitmaps*: `CreateBitmap` (including 1-bit), `CreateCompatibleBitmap` and `GetObject`.
  - *Raster operations*: every ROP3 code is computed from its truth table (`w-rop-value`), with a fast path for a
    plain copy. Also covered: conversion to and from monochrome, stretching (`StretchBlt`) and `TransparentBlt`.
  - *Image lists*: `w-image-list`, with every image stored with its alpha. Covered: ImageList_Create, Add,
    AddMasked, ReplaceIcon, Replace, Remove, the count and size calls, SetBkColor, SetOverlayImage, GetIcon,
    LoadImage, Draw and DrawEx (blending for ILD_SELECTED and ILD_FOCUS).
- **List views (win32-common.lisp).**
  - *Views.* The four views each lay items out in cells (`w-listview-item-rect`):
    - LVS_ICON: 76 by 60 cells across the rows, with the large image above the centred label.
    - LVS_SMALLICON: 112 by 16 cells across.
    - LVS_LIST: columns going down, as wide as LVM_SETCOLUMNWIDTH says.
    - Report view: rows, as before.

    Hit testing, the arrow keys and ensure-visible follow the layout. LVM_SETVIEW and LVM_GETVIEW change and read
    the view (a control's style cannot change).
  - *Images.* LVM_SETIMAGELIST takes LVSIL_NORMAL, SMALL and STATE. An item's image comes from LVITEM or, when it
    is I_IMAGECALLBACK, is asked for.
  - *State images and checkboxes.* LVS_EX_CHECKBOXES gives each item state image 1 (unchecked). A click on the
    box or Space toggles it through LVN_ITEMCHANGING and LVN_ITEMCHANGED. A state image list is drawn when the
    program gives one.
  - *Text asked for.* LPSTR_TEXTCALLBACK texts and images come from LVN_GETDISPINFO (A or W), on the paint path.
  - *Virtual lists (LVS_OWNERDATA).*
    - LVM_SETITEMCOUNT sets the count.
    - An item's state is made the first time its index is used.
    - Text and images always come from LVN_GETDISPINFO.
    - LVN_ODCACHEHINT is sent before each paint.
  - *Owner drawing* (LVS_OWNERDRAWFIXED, report view) sends WM_DRAWITEM (ODT_LISTVIEW) per row.
  - *NM_CUSTOMDRAW*: CDDS_PREPAINT, then each item's CDDS_ITEMPREPAINT when the answer asks for it, then the
    POSTPAINT stages. The answer may skip the default drawing or change the text and background colors.
  - *Label editing* (LVS_EDITLABELS):
    - F2, LVM_EDITLABEL, or a click on the focused item's label that half a second passes without a double click
      (control timer 7) starts an edit, after LVN_BEGINLABELEDIT.
    - The edit is an EDIT control inside the list view (`w-label-edit-begin`).
    - Enter or losing the focus ends it with the new text; Escape ends it with none (LVN_ENDLABELEDIT). A true
      answer takes the text.
    - LVM_GETEDITCONTROL and LVM_CANCELEDITLABEL are served.
- **Tree views.**
  - TVS_HASLINES draws dotted lines to each item's parent and siblings.
  - TVSIL_NORMAL images, with the selected image for the selected item. TVSIL_STATE images, and TVS_CHECKBOXES
    toggled by a click or Space.
  - TVN_GETDISPINFO for LPSTR_TEXTCALLBACK and I_IMAGECALLBACK.
  - NM_CUSTOMDRAW with the item's level.
  - Label editing as in list views: TVS_EDITLABELS, F2, a delayed click, TVM_EDITLABEL, TVM_GETEDITCONTROL and
    TVM_ENDEDITLABELNOW.
- **Tab controls.** TCM_SETIMAGELIST with each tab's image beside its text. TCS_OWNERDRAWFIXED sends WM_DRAWITEM
  (ODT_TAB) for each tab's inside.
- **Control timers.** `w-control-set-timer` and `w-control-kill-timer` keep a control's timers in the program's
  timer list, delivered as WM_TIMER to the control's procedure. `KillTimer` now exists.
- **Tooltips.**
  - A tip waits the initial delay (500 ms), or the reshow delay when another tip just went, before it shows
    (timer 1). It goes after the autopop delay (timer 2). TTM_SETDELAYTIME and TTM_GETDELAYTIME change and read
    the delays, and TTM_POPUP shows a tip at once.
  - TTM_SETMAXTIPWIDTH breaks the text into lines at the given width, and at line breaks.
  - TTM_SETTITLE gives a bold title, with a TTI_ icon or an icon handle.
  - TTS_BALLOON draws a rounded balloon with a stem up to the point.
- **GDI (win32-gdi.lisp).**
  - *Pens.* `ExtCreatePen` and the PS_ styles. Geometric pens of any width have flat, square or round end caps
    and miter (limit 10), bevel or round joins (`w-thick-path`). Dashes, dots and PS_USERSTYLE follow the path
    across its corners (`w-dash-pieces`). A cosmetic dashed line fills its gaps with the background colour when
    the background mode is OPAQUE. Rectangles and ellipses use the pen's dashes too.
  - *Arcs.* `Arc`, `ArcTo`, `Pie`, `Chord` and `RoundRect`, in the DC's arc direction (`SetArcDirection`).
- **Fonts (win32-fonts.lisp, a warm module after win32-gdi).**
  - A TrueType reader (`tt-read-face`): the head, hhea, maxp, OS/2, cmap (formats 4 and 12), loca, glyf and hmtx
    tables, simple and composite glyphs.
  - A rasterizer (`tt-rasterize`) that flattens the quadratic contours and fills with the nonzero winding rule,
    four subrows a pixel with exact coverage along each.
  - A face comes from the program's `C:\Windows\Fonts` or from `AddFontResource(Ex)`. Raph Levien's Inconsolata
    stands in for the usual system faces (Arial, Segoe UI, MS Shell Dlg, Courier New, ...) when they are not
    there, as Windows' FontSubstitutes key would (`*w-font-substitutes*`).
  - Bold and italic come from the family's own faces when it has them. Otherwise they are synthetic: each column
    struck twice for bold, and a 0.21 shear for italic. Without TrueType the 8 by 16 font is used, scaled, with
    the same synthetic styles.
  - Glyphs are made once and blended onto the surface with their alpha (graphics.lisp `blend-image`).
  - Covered: `CreateFont`, `CreateFontIndirect`, `GetTextMetrics` (usWinAscent and usWinDescent, as GDI's cell),
    `GetTextFace`, `GetTextExtentPoint32`, `GetCharWidth(32)`, `SetTextAlign` and `GetTextAlign`, `TextOut`,
    `ExtTextOut` (opaque and clipped), and `DrawText` (word breaks, prefixes, DT_CALCRECT, vertical centring).
    Underline and strikeout lines are drawn.
- **Smaller additions.** `RegisterClassW`, `PostMessageA`/`W` (onto the program's posted queue) and
  `SetForegroundWindow`.
- **Tests.** `clc-tests/win32/drawing.cpp` reads its own pixels back with `GetPixel`, so every line it prints is
  checked against what Windows 11 printed. `clc-tests/win32/views.cpp` is driven by
  `programs/win32-views-test.lisp`. The tests get Inconsolata 2.012 (Google Fonts' TrueType release, pinned by
  size and SHA-256 in `*inconsolata*`, fetched into `build/inconsolata/2.012/`).

**Alternatives.**
- *DejaVu Sans as the stand-in face.* It is broader, but the user chose Inconsolata. A monospaced face also keeps
  the controls' 8-pixel character layout close to what it was.
- *Calling the program from wherever a control is redrawn.* Ring 3 can only be called from the program's own
  thread inside one of its calls. The paint path is the place Windows itself calls custom drawing from.

**Not yet.**
- Hinting: glyphs are unhinted outlines, so stems may straddle pixels.
- Kerning, and fonts other than TrueType outlines (CFF/OpenType PostScript, bitmap .fon).
- ClearType.
- The list view's working areas, groups, tiles and LVS_ALIGNLEFT.
- Drag and drop of items.
- Cursors from resources.
- Tooltips with hyperlinks.

(D161 did all of these except LVS_ALIGNLEFT.)

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D161. Hinting, kerning, CFF and bitmap fonts, ClearType; list view groups, tiles and work areas; dragging; cursors from resources; tooltip links and SysLink (D160)

**Problem.** D160 left a list of things undone. Glyphs were unhinted outlines, so stems could straddle pixels.
GDI read only TrueType outlines: no CFF (OpenType PostScript) fonts, no bitmap .fon fonts, no kerning and no
ClearType. The list view had no groups, tiles or work areas. Items could not be dragged. A program's cursor
resources were placeholders, and the pointer was always the arrow. Tooltips could not hold links, and there was no
SysLink control.

**Decision.**
- *Fonts* (win32-fonts.lisp):
  - `tt-read-face` accepts OpenType files with a `CFF ` table. `cff-contours` is a Type 2 charstring
    interpreter: stems and hint masks skipped, every move, line and curve operator, flex, and local and global
    subroutines with their bias. CID-keyed fonts get their private dictionary through FDSelect. Cubic points carry
    `:cubic`, and `tt-flatten` splits them like the quadratic ones.
  - `tt-hint` is a small autohinter. Horizontal edges are runs of points with equal y. A stem pairs a bottom edge
    with the nearest top edge that overlaps it within a quarter em. A stem keeps at least one pixel and is
    anchored at its bottom, or at its top when only the top is on the x-height or cap height. The other edges
    are rounded, and y between them maps piecewise linearly. Like GDI's grayscale text, it hints vertically only.
  - Quality comes from CreateFont's and LOGFONT's lfQuality:
    - NONANTIALIASED (3): one bit a pixel, by threshold.
    - CLEARTYPE (5, 6): three times the width, filtered 1 2 3 2 1. graphics.lisp `blend-into` blends each byte
      with its own subpixel (`channels` 3, R G B left to right).
    - Anything else: grayscale.
  - The format-0 kern table: GetKerningPairs gives the pairs scaled to the font.
  - Bitmap fonts: `fon-read-face` reads an NE file's FONT resources (FNT versions 2 and 3; every strike of the
    first's face and weight). `w-strike-form` picks the largest strike not taller than asked, else the smallest,
    scaled by a whole number. TEXTMETRIC tells a bitmap font from a vector one.
  - RemoveFontResource(Ex) takes a face back out.
- *List views* (win32-common.lisp):
  - Groups (LVM_INSERTGROUP and the rest; an item's LVIF_GROUPID): in report view each group's header comes
    before its items, and `w-listview-lines` gives the rows.
  - Tiles: LV_VIEW_TILE lays cells of LVM_SETTILEVIEWINFO's size across the rows. An item's rectangle is 4 pixels
    narrower and 2 lower than its cell, as Windows has it.
  - Work areas: the icon and tile views lay items out in the first one.
  - LVM_CREATEDRAGIMAGE draws the item into a new image list.
- *Dragging:* a list or tree view item pressed and moved more than four pixels sends LVN_BEGINDRAG or
  TVN_BEGINDRAG, and the press ends there. ImageList_BeginDrag and the rest show the image on the framebuffer
  over the screen, as the pointer is drawn (graphics.lisp `set-canvas-drag`). While a window has the capture,
  mouse messages skip the child controls. TVGN_DROPHILITE highlights the drop target in the selection's colors.
- *Cursors* (win32-images.lisp):
  - A cursor is a `w-icon` with a hotspot, from RT_GROUP_CURSOR/RT_CURSOR, a .cur file or CreateCursor.
  - The system's cursors are each one handle per program, with an I-beam and a cross drawn; the others are
    the arrow.
  - DispatchMessage sends WM_SETCURSOR before a mouse message, unless a window has the capture.
    DefWindowProc answers it with the class's cursor over a client area (WNDCLASS's hCursor, kept in
    `w-class/cursor`), the arrow elsewhere.
  - SetCursor, GetCursor, ShowCursor, GetIconInfo, GetCursorPos and SetCursorPos, CopyIcon and GetCursorInfo.
  - The pointer is drawn from the cursor by its hotspot (graphics.lisp `canvas/cursor-image`; :none hides it).
- *Links:*
  - `w-parse-links` reads `<a href="..." id="...">`.
  - A TTF_PARSELINKS tip shows its links blue and underlined and stays while the mouse is over it. A click on a
    link sends TTN_LINKCLICK, and the mouse over the tip is the tip's own.
  - SysLink (`:link` controls): links drawn, NM_CLICK with an NMLINK, LM_GETITEM, LM_HITTEST and
    LM_GETIDEALHEIGHT.

**Alternatives.**
- *TrueType's own hinting instructions.* That needs a bytecode interpreter of the whole instruction set.
  Inconsolata's outlines hint well enough from their edges, and an autohinter serves CFF fonts too, which have no
  instructions.
- *Drawing the drag image on the canvas.* The windows under it would need repainting at every move. An overlay on
  the framebuffer, restored from the canvas, costs one rectangle.

**Not yet.**
- LVS_ALIGNLEFT, and groups outside report view.
- A translucent drag image, OLE drag and drop (DoDragDrop), animated cursors (.ani), and GCLP_HCURSOR.
- Hinting of x, and TrueType's own instructions.

(D162 did all of these.)

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D162. TrueType's own instructions; LVS_ALIGNLEFT and groups in the icon views; OLE drag and drop; a translucent drag image; animated cursors; GCLP_HCURSOR (D161)

**Problem.** D161 left a list of things undone. Glyphs were hinted by an autohinter in y only, so text drawn
without antialiasing did not match Windows' pixels. The icon views had no LVS_ALIGNLEFT and no groups. Drag and
drop between windows needs OLE's DoDragDrop, which ole32 did not have. A dragged image hid what was under it. .ani
cursors did not load, and a class's cursor could not be changed.

**Decision.**
- *TrueType instructions* (win32-fonts.lisp, "TrueType instructions (D162)"):
  - An interpreter of the whole instruction set, after the specification and FreeType: the stack, storage,
    control values, the graphics state, FDEF/IDEF/CALL/LOOPCALL, the jumps and IF/ELSE, rounding (all states,
    SROUND, S45ROUND), the vectors (from axes, lines and the stack, dual projection), the moves (MDAP, MIAP, MDRP,
    MIRP with the cut-in, minimum distance, single width and auto flip; MSIRP, SHP, SHC, SHZ, SHPIX, IP, ALIGNRP,
    ALIGNPTS, ISECT, UTP, IUP by the outline's font units), DELTAP/DELTAC and GETINFO (version 35).
  - `tt-size-exec` runs the fpgm, scales the control values and runs the prep once per size, kept by pixels to the
    em in the face. `tt-hinted-contours` runs a glyph's own program on its points and four phantom points, the
    advance's on the grid; a composite glyph's components each, placed by their offsets (on whole pixels when
    ROUND_XY_TO_GRID).
  - `tt-make-glyph` uses it where the font has programs and its gasp table allows: x and y for
    NONANTIALIASED_QUALITY, y only for gray and ClearType text (GDI's way since Windows XP's ClearType); else
    `tt-hint` as before. Any error, or a million steps, gives the glyph to `tt-hint` (`*tt-program-trace*` says
    why).
  - Text without antialiasing fills the pixels whose centers are inside (`tt-rasterize-centers`), as TrueType's
    scan converter does. Inconsolata's H and n at 15 and 24 pixels match Windows' pixel for pixel.
- *Icon views* (win32-common.lisp):
  - LVS_ALIGNLEFT (#x800) lays the icon and small-icon views down the columns (`w-listview-down-columns?`), and
    the keys move as in list view.
  - Group view in the icon, small-icon and tile views (`w-listview-icon-groups?`): each group with items has a
    header across the view (`+w-group-header-height+`) and its items in rows under it, the items in no group last
    (`w-listview-group-layout`); the view scrolls by those rows. Windows' list view (LV_VIEW_LIST) shows no
    groups, and neither does DJOS's.
- *OLE drag and drop* (win32-images.lisp):
  - ole32's OleInitialize, CoInitialize(Ex) and their ends, RegisterDragDrop/RevokeDragDrop (AddRef and Release,
    `*w-drop-targets*` by window), ReleaseStgMedium, and DoDragDrop: a modal loop on the program's Lisp thread
    that calls the program's IDropSource (QueryContinueDrag, GiveFeedback) and the IDropTarget of the window under
    the mouse or its nearest ancestor that has one (DragEnter, DragOver, DragLeave, Drop) through their vtables
    (`w-com-call`; `w-call-words` puts a fifth argument on the stack). It takes the mouse and key input itself,
    paints the windows that wait for it, and is idle for WIN32-WAIT-IDLE while it waits.
  - DRAGDROP_S_USEDEFAULTCURSORS shows the arrow, or IDC_NO (a system cursor now) where nothing takes the drop.
  - kernel32's GlobalLock, GlobalUnlock and GlobalSize (and Local*): every block is fixed, so the handle is the
    memory.
- *A translucent drag image:* graphics.lisp `draw-overlay` blends an image over the canvas's pixels under it when
  its opacity is below 255; ImageList drags are drawn at `+w-drag-opacity+` (176).
- *Animated cursors:* `w-ani-cursor` reads a .ani file (RIFF ACON: anih, rate, seq, and a LIST fram of .cur or
  .ico frames) from RT_ANICURSOR resources (LoadCursor and LoadImage try them first), from files (LoadCursorFromFile,
  LoadImage with LR_LOADFROMFILE) and through DrawIconEx's step. GetMessage's polls and a modal dialog's loop show the
  next frame when the clock says so (`w-animate-cursor`, from `w-next-message`).
- *Class values:* GetClassLongPtr/GetClassLong and SetClassLongPtr/SetClassLong. GCLP_HCURSOR and
  GCLP_HBRBACKGROUND can be changed; GCLP_WNDPROC, GCLP_HMODULE, GCW_ATOM and GCLP_MENUNAME are read.

**Alternatives.**
- *Hinting x in gray text too.* Windows does not (its ClearType and grayscale text hint vertically, as FreeType's
  v40 interpreter does), so `HINT 0 1` would no longer match.
- *A thread for DoDragDrop's loop.* The program's own thread must make the IDropSource and IDropTarget calls,
  and its Lisp thread already serves its calls back.
- *Animating the cursor from a timer thread.* A program shows its cursor only while it takes messages, so the
  message polls suffice and need no locking against the program.

**Not yet.**
- IDragSourceHelper and IDropTargetHelper (the Shell's drag images), and OLE clipboard functions.
- Groups in list view's arrangements other than rows (LVM_SETGROUPMETRICS, collapsible groups).
- TrueType's instructions for CFF2 or variable fonts (gvar and the rest).

(D163 did all of these.)

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D163. The clipboard and OLE's; the Shell's drag image helper; collapsible list view groups; variable fonts and CFF2 (D162)

**Problem.** D162 left three things undone. Programs could not copy and paste: user32 had no clipboard, an EDIT
control no WM_COPY or WM_PASTE, and ole32 no OleSetClipboard. The Shell's drag image helper (IDragSourceHelper,
IDropTargetHelper), which Explorer-style programs use to show what they drag, needs CoCreateInstance. List view
groups could not collapse. And variable fonts (gvar, HVAR, avar, cvar) and CFF2 outlines did not load, so a program
that ships one, or the Windows 11 faces that are variable, fell back to the substitutes.

**Decision.**
- *The clipboard* (win32-images.lisp, "the clipboard (D163)"):
  - One `w-clipboard` for every Win32 program (`*w-clipboard*`, under `*w-clipboard-lock*`). It keeps each
    format's bytes in Lisp, since each program has its own address space. SetClipboardData copies an HGLOBAL's
    bytes (GlobalAlloc's size, else its block's), and CloseClipboard frees the handles it was given.
    GetClipboardData makes the reader its own HGLOBAL, made again only when the clipboard has changed (its
    sequence number). CF_BITMAP keeps the `w-bitmap`.
  - CF_TEXT, CF_OEMTEXT and CF_UNICODETEXT are made from one another, and CF_LOCALE comes beside them. The order
    of EnumClipboardFormats is Windows' (13 16 1 7 after CF_UNICODETEXT).
  - Also: OpenClipboard (refused while another running program has it), EmptyClipboard (the owner),
    IsClipboardFormatAvailable, CountClipboardFormats, GetClipboardOwner, GetOpenClipboardWindow,
    GetClipboardSequenceNumber, AddClipboardFormatListener and RemoveClipboardFormatListener (WM_CLIPBOARDUPDATE
    posted at the close after a change).
  - RegisterClipboardFormat and RegisterWindowMessage share one table of names from #xC000 (`w-atom`), as
    Windows' global atoms do. GetClipboardFormatName reads it.
  - GetClipboardData without the clipboard open returns NULL and leaves the last error alone, as Windows 11 does.
  - An EDIT control has WM_COPY, WM_CUT, WM_PASTE and WM_CLEAR (`w-edit-copy`, `w-edit-paste`, `w-edit-clear`),
    and Ctrl+A, Ctrl+C, Ctrl+X and Ctrl+V. A password field does not copy, and a single-line field pastes the
    first line. `win32-key` has `:control`.
- *OLE's clipboard:*
  - OleSetClipboard asks the program's IDataObject for its formats (EnumFormatEtc) and the bytes of each in an
    HGLOBAL (GetData) at once, so every program can read them at once. It keeps the object (AddRef) for
    OleIsCurrentClipboard until OleFlushClipboard, or until the clipboard changes.
  - OleGetClipboard gives an IDataObject of DJOS's own, which reads the clipboard when it is asked. Its
    EnumFormatEtc gives an IEnumFORMATETC of DJOS's own.
  - DJOS's own COM objects (`w-com`: a kind, an address in the program's heap, a count) have vtables of system
    functions (`+w-com-methods+`, `Djos...` names found by `w-function-address`). They are kept by address in the
    new `win32/com-objects` table, and QueryInterface answers from `+w-com-interfaces+` (`w-guid` reads an IID).
- *The drag image helper:*
  - CoCreateInstance knows one class, CLSID_DragDropHelper. Its object has two vtable pointers, IDragSourceHelper
    at +0 and IDropTargetHelper at +8. Any other class gives REGDB_E_CLASSNOTREG. Also CoTaskMemAlloc and
    CoTaskMemFree.
  - InitializeFromBitmap makes a drag image from the SHDRAGIMAGE's bitmap: its color key's pixels clear, else
    the bitmap's own alpha. It keeps the image by data object, and the bitmap becomes the system's.
  - InitializeFromWindow takes a list view's first selected item as LVM_CREATEDRAGIMAGE draws it. Any other
    window is sent the registered message ShellGetDragImage.
  - The target's DragEnter, DragOver, DragLeave, Drop and Show draw the data object's image with
    `set-canvas-drag` at `+w-drag-opacity+`.
  - Windows' InitializeFromBitmap stores the image in the data object through SetData. DJOS keeps it itself, so
    a data object without SetData works too.
- *Collapsible groups* (win32-common.lisp):
  - The list view keeps the groups' LVGS_ states (`w-listview/group-states`), set and read by LVGF_STATE in
    LVM_INSERTGROUP, LVM_SETGROUPINFO and LVM_GETGROUPINFO, and by LVM_GETGROUPSTATE.
  - A collapsed group shows only its header and a hidden one nothing, in report view (`w-listview-lines`) and in
    the icon views (`w-listview-group-layout`).
  - A collapsible group's header has a chevron, and a click on the header opens or closes the group
    (`w-listview-group-at`).
  - LVM_SETGROUPMETRICS and LVM_GETGROUPMETRICS keep the ten fields by LVGMF_ mask. Like comctl32 6, DJOS draws
    nothing with them.
- *Variable fonts and CFF2* (win32-fonts.lisp, "font variations (D163)"):
  - `tt-read-faces` makes a face of every named instance in fvar, as GDI lists them. The family is the
    typographic family (name 16, else 1) plus the instance's name without Regular, Bold, Italic or Oblique, and
    the weight is the instance's. AddFontResource returns how many faces it added (74 for Inconsolata's variable
    font).
  - A face's coordinates are normalized through avar (`tt-normalize`). gvar's tuples (shared and private, with
    intermediate regions, packed points and deltas, and the deltas of untouched points inferred per contour)
    move a simple glyph's points (`tt-vary-points`) and a composite's component offsets
    (`tt-component-shifts`).
  - Advances come from HVAR, else from gvar's phantom points (`tt-advance-delta`). cvar varies the control value
    table before the prep (`tt-size-exec`).
  - CFF2 (`cff2-read`) has 32-bit INDEX counts, format 4 FDSelect, blend and vsindex in charstrings and in the
    Private dictionary, and item variation stores (`tt-region-scalars`, `tt-item-delta`).
  - The interpreter has GETVARIATION, GETINFO's "font varies" bit, and SCANCTRL and SCANTYPE. Text without
    antialiasing applies the font's dropout control (`tt-rasterize-centers`): rules 1, 2, 4 and 5, with stubs
    left out under rules 1 and 5. D162's static Inconsolata lines still match Windows'.

**Alternatives.**
- *Delayed rendering for OleSetClipboard* (Windows' way: WM_RENDERFORMAT to OLE's clipboard window). A program's
  data object is code in its own address space, which another program cannot call, and DJOS has no message
  between processes. Rendering every HGLOBAL format at once gives the same bytes. TYMED_ISTREAM, TYMED_ISTORAGE
  and TYMED_GDI are not rendered.
- *The drag helper's image in the data object* (SetData of "DragImageBits", as Windows does). Every data object
  would need SetData, and the image would be rendered into the program's memory for nobody. Keeping it by data
  object is enough within one program.
- *Instancing variable fonts by their default only.* Programs choose a weight or width by face name (the
  "Inconsolata Condensed Bold" instance), so every named instance is a face, as in GDI.

**Not yet.**
- Delayed rendering (SetClipboardData with NULL, WM_RENDERFORMAT), clipboard viewers (SetClipboardViewer), and
  formats in media other than HGLOBAL and GDI.
- A drag image that moves between programs. The helper's image belongs to the data object of the program that
  made it.
- MVAR, the variations of the font-wide metrics: ascent, descent and the underline. A variable face's
  TEXTMETRIC is its default's.
- Text without antialiasing in variable fonts does not yet match Windows' pixels everywhere: 24 of 45 cases of
  Inconsolata's and Source Code's variable fonts differ by a pixel, some at the default instance too (an IUP
  shift of the n's baseline at 20 pixels, the stems of ExtraLight). The outlines and advances match GDI's
  unhinted ones exactly. cvar and GETVARIATION are implemented but no font tested uses them.

(D164 did all of these.)

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D164. Requests between programs: delayed rendering, clipboard viewers, streams and drags between programs; MVAR; mono variable fonts (D163)

**Problem.** D163's Not yet. A program's data object, its window procedure and its memory are its own: another
program cannot call or read them. So DJOS could not render a format when it was asked for (WM_RENDERFORMAT),
pass WM_DRAWCLIPBOARD down a viewer chain whose windows are in different programs, or drag an IDataObject onto
another program's window. TYMED_ISTREAM had no IStream. MVAR was not read, so a variable face's metrics were its
default's. Text without antialiasing in variable fonts still differed from Windows' in 24 of 45 cases. And cvar
and GETVARIATION had not run on a real font.

**Decision.**
- *Requests between programs* (win32-gui.lisp, D164):
  - Each program's GUI state (`w-gui`) has its process and a queue of requests (`w-request`: a function, its
    answer, done or not). `w-ask gui function` runs FUNCTION on GUI's program's Lisp thread. It is called
    directly when that is the current program. Otherwise it is queued, and with `:wait? t` the caller waits,
    serving its own program's requests meanwhile, so two programs that ask each other do not deadlock. It answers
    0 if that program ended.
  - A program serves its requests (`w-serve-requests`) only inside a callback, where the function can call its
    ring 3: GetMessageW (now a `:callback` system function), a modal loop's idle wait, and DoDragDrop's wait. A
    program with a request waiting is not idle (`win32-wait-idle`).
  - SendMessage to another program's window goes through `w-send-across` (its procedure runs on its own
    thread), and PostMessage to another program's window posts to that program's queue.
- *Delayed rendering* (win32-images.lisp):
  - SetClipboardData with NULL keeps the format as `:delayed`. GetClipboardData (now a callback) and OLE's
    clipboard object render it first. `w-clipboard-render` sends WM_RENDERFORMAT to the owner's window across
    programs. While it renders, the owner may call SetClipboardData without having the clipboard open
    (`rendering`), and the handle is freed at once, as Windows does.
  - EmptyClipboard and OleSetClipboard send WM_DESTROYCLIPBOARD to the old owner. DestroyWindow of the owner
    sends WM_RENDERALLFORMATS first (`w-clipboard-owner-going`). A format still delayed after its owner is gone
    is dropped (`w-clipboard-entries`).
- *Clipboard viewers:* SetClipboardViewer (returns the previous first viewer and sends WM_DRAWCLIPBOARD to the new
  one), GetClipboardViewer and ChangeClipboardChain. ChangeClipboardChain returns 1 when the window removed was
  first (as Wine does), else the WM_CHANGECBCHAIN result from the first viewer, which is 0 when the chain
  procedure returns 0, as Windows 11 does. Each change also sends WM_DRAWCLIPBOARD to the first viewer, and the
  programs pass it on themselves with SendMessage.
- *Streams:* CreateStreamOnHGlobal and GetHGlobalFromStream, and a DJOS IStream (`w-stream`, kind `:stream`):
  Read, Write, Seek, SetSize, CopyTo, Commit and Revert (S_OK), LockRegion and UnlockRegion
  (STG_E_INVALIDFUNCTION), Stat and Clone.
  - Its bytes are kept in Lisp in a `w-stream-store` that the clones share. GetHGlobalFromStream copies them into
    the HGLOBAL. The HGLOBAL is freed with the last release when fDeleteOnRelease is set.
  - ReleaseStgMedium releases a TYMED_ISTREAM medium's stream. OleSetClipboard reads a stream format's bytes
    (`w-stream-octets`, through Stat, Seek and Read for a program's own stream), and OLE's clipboard object
    offers those formats as TYMED_ISTREAM again.
- *Drags between programs:*
  - DoDragDrop calls a target in another program through `w-drop-target-call`: the target's program runs
    DragEnter, DragOver, DragLeave and Drop, and gets the source's IDataObject as a proxy (`w-proxy-for`, kind
    `:proxy-data-object`, which holds a reference to the source's object).
  - The proxy's GetData, QueryGetData and EnumFormatEtc ask the source's Lisp thread (`w-data-object-fetch`,
    `-query`, `-formats`), and the bytes come back in a new HGLOBAL or stream, as the FORMATETC allows
    (`w-fill-medium`).
  - During the drag the mouse and keys go to the dragging program (`*w-dragging*`), as Windows' capture gives
    them to it.
  - The helper's drag images are global (`*w-drag-images*`, keyed by (process . data object)), and a proxy
    resolves to its source's (`w-drag-image`), so the target draws the source's image.
- *MVAR* (`tt-apply-metric-variations`): a variable instance's ascent and descent (hcla and hcld, else hasc and
  hdsc), x-height (xhgt) and cap height (cpht) through the item variation store. Underline and strikeout are
  not read, because DJOS draws them from the cell.
- *Instance names* (`tt-stat-words`): from STAT's axis values when the font has STAT, as GDI does. Formats 1, 2
  and 3 are read, in the design axes' order, and elidable values are left out. This gives Segoe UI Variable's
  "Small Light", "Text Semibold" and similar names, and all 88 faces of SegUIVar and bahnschrift match GDI's
  EnumFontFamiliesEx. Family names are cut to 31 characters, as GDI's LF_FACESIZE cuts them ("Bahnschrift
  SemiBold SemiConden"). GetTextFace still returns the whole name.
- *Mono text in variable fonts* (`tt-rasterize-centers`):
  - Mono glyphs flatten curves finely (`tt-flatten` with fine?).
  - SHP, SHC and SHPIX touch a point even when it moves 0.
  - All rows' centers are lit before any dropout. The smart rules light nothing when either pixel is already on;
    otherwise they light the pixel that joins ink on the next lines (in its own column first, then
    diagonally), else the nearer.
  - A stub must also stay within half a pixel of the span along the line (`tt-stub?`).

**Alternatives.**
- *Marshalling COM between address spaces as Windows does* (an RPC proxy per interface, with the source's thread
  blocked in a modal loop). DJOS runs every program's Lisp on its own thread already, so a request run there is
  the same thing without a proxy for each interface. Only IDataObject crosses programs.
- *Copying the whole data object's formats at DragEnter*, as D163 did for OleSetClipboard. That gives the same
  bytes, but it renders every format for every drag, and the target's QueryGetData and EnumFormatEtc would not
  see the source's answers.
- *Keeping the drag image per program.* The image the source's helper made is what the target's helper must
  draw.

**Not yet.**
- TYMED_ISTORAGE, TYMED_FILE and TYMED_GDI between programs.
- Text without antialiasing in variable fonts still differs from Windows in places: 9 of 45 Inconsolata and
  Source Code cases (the ExtraLight a at 12 pixels among them), and 53 of 276 glyphs of ExtraLight Inconsolata
  against GDI's GGO_BITMAP. Segoe UI Variable and Bahnschrift differ in 327 of 1980 small glyphs (30 instances,
  sizes 9-24, "naoHRe"). Their own hinting is long, and these fonts run no GETVARIATION.

(D165 did all of these.)

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D165. Storage, files and bitmaps between programs; GDI's order for gvar and its scaler's rounding (D164)

**Problem.** D164's Not yet. A STGMEDIUM of TYMED_ISTORAGE, TYMED_FILE or TYMED_GDI could not cross from one
program to another, and DJOS had no IStorage at all. Text without antialiasing in variable fonts still differed
from Windows': 327 of 1980 small glyphs of Segoe UI Variable and Bahnschrift. Was that the interpreter, the
variations or the rasterizer?

**Decision.**
- *Media as values* (win32-images.lisp, "media as values (D165)"):
  - A medium taken from a program (`w-medium-take`) becomes a value no program owns. HGLOBAL and stream media
    become octets. A GDI medium becomes a copied `w-bitmap`. A FILE medium becomes a `w-file-medium` (the path).
    An ISTORAGE medium becomes a `w-storage-node` tree (`w-storage-snapshot`), read through the program's own
    IStorage when it is not DJOS's.
  - `w-fill-medium` makes the value again in the receiving program: a new HGLOBAL, stream, bitmap, wide file
    name or storage.
  - A FILE medium passes ownership with it, as Windows does. The source's release does not delete the file, and
    the receiver's ReleaseStgMedium does.
  - `w-release-medium` behaves like ReleaseStgMedium. It releases a stream or storage, then calls
    pUnkForRelease's Release when there is one. Otherwise it frees the HGLOBAL, deletes the GDI object, or
    deletes the file and frees its name.
- *Structured storage in memory* (win32-images.lisp, "structured storage in memory (D165)"):
  - An IStorage (`w-storage` over a `w-storage-node`: elements, CLSID, state bits) supports CreateStream,
    CreateStorage, OpenStream, OpenStorage, CopyTo, MoveElementTo, EnumElements (IEnumSTATSTG), DestroyElement,
    RenameElement, SetClass, SetStateBits and Stat. Commit, Revert, SetElementTimes and the lock methods
    answer S_OK.
  - Names compare without case. Elements are listed in a compound file's order: shorter names first, then by
    upper case.
  - StgCreateDocfile with a NULL name, and StgCreateDocfileOnILockBytes, make one in memory.
    CreateILockBytesOnHGlobal makes a DJOS ILockBytes, and GetHGlobalFromILockBytes returns its HGLOBAL.
    WriteClassStg and ReadClassStg also work.
  - IStream's Stat gives an element's name.
- *OLE's clipboard:*
  - OleSetClipboard keeps a snapshot of every format offered as HGLOBAL, ISTREAM, ISTORAGE or GDI.
  - A format offered only as another medium (a file) stays `live`. GetData fetches it from the source's object on
    demand (`w-clipboard-live-fetch`, through `w-ask` on the source's thread).
  - The data object offers each snapshot format in its own medium, plus the live ones.
  - Releasing the clipboard's object of another program goes through `w-ask :wait? nil`.
- *GDI's arithmetic for variable outlines and hinting* (win32-fonts.lisp). GDI's GGO_NATIVE outlines, hinted at
  the size and unhinted at 2048 ppem (one unit = one 64th), showed each step separately:
  - gvar (`tt-glyph-variation`, `tt-infer-contour`, `tt-vary-points`): a variation's own deltas are scaled
    first, the ones it leaves out are inferred from the scaled ones and truncated toward zero, and the summed
    point is rounded with halves up. All 180 unhinted outlines (30 instances, "naoHRe") then match exactly; 99
    did before.
  - The scaler rounds a size's original points, the cvt and WCVTF with halves away from zero (`tt-round-half`).
  - An original distance between two of the glyph's points is measured from their font units scaled exactly
    (`tt-org-distance`), not from their rounded positions.
  - IUP's interpolation rounds with halves away from zero.
  - With all of these, 1914 of 1980 hinted outlines are GDI's to the 64th; 517 were.
  - `tt-stub?`: a tip that turns back less than half a pixel past the line must stay within the span itself, not
    within half a pixel of it.

**Alternatives.**
- *Marshalling an IStorage or a file between programs as COM does* (the receiver calling the source's
  interface). A value copied once is simpler, and the source may release its medium at once.
- *Named compound files on disk* (the Compound File Binary format). No test program needs one, so
  StgCreateDocfile with a name answers STG_E_INVALIDFUNCTION, and StgOpenStorage and
  StgOpenStorageOnILockBytes answer STG_E_FILENOTFOUND.
- *FreeType's arithmetic:* fixed-point IUP (FT_MulFix, FT_DivFix), deltas kept fractional, and gasp's
  SYMMETRIC_GRIDFIT for mono. None of these brought DJOS closer to GDI.
- *Coarser curve flattening for mono:* GDI's own outlines through DJOS's rasterizer match GDI's bits more often
  the finer the curves are flattened. Subdividing to a quarter of a pixel matched 864 glyphs, a sixteenth 1336,
  and DJOS's 16 steps a pixel 1760.
- *Exact curves, or crossings in fixed point* (tried 2026-12-22, GDI's own outlines through DJOS's rasterizer):
  flattening to within 1/64 of a pixel matched 1671 glyphs, 1/1024 1761, 1/16384 1768, the same as DJOS's 16 steps a
  pixel, so the curves are converged. Rounding each crossing to a fixed point, as a scan converter working in
  integers would, did worse at every precision (1/64 1663, 1/256 1737, 1/1024 1760; floored to 1/64, 1548). What is
  left is dropout control's choices, not where an edge crosses a scan line.

**Not yet.**
- ILockBytes' bytes are never written: a storage on one lives in memory beside it.
- Mono bitmaps: 270 of 1980 Segoe UI Variable and Bahnschrift glyphs still differ from Windows by a pixel or so.
  Rasterizing GDI's own outlines gives the same bits in 1768 of them, so most of what is left is which spans
  dropout control calls stubs. GDI lights some spans that FreeType's rule and DJOS's call stubs, and leaves
  out some that they light, and the spans' geometry alone does not tell the two apart. Inconsolata's cases are
  unchanged: 9 of 45, and 52 of 276 ExtraLight glyphs.
- On Windows 11, the target's T-FILE line was empty in 1 run of 3: the source's file arrived after the target
  read it.

(D166 did the first: a storage on an ILockBytes is written into it. The mono bitmaps are D166's Not yet; the empty
T-FILE line is Windows' own timing, not DJOS's.)

**Result.** See validation-os-and-devices.md, 2026-12-21.

## D166. Compound files; a file medium's keeper (D165)

**Problem.** D165's Not yet. A storage on an ILockBytes lived in memory beside it, and its bytes were never
written. StgCreateDocfile with a name and StgOpenStorage were refused. On Windows 11, clip.cpp's target read an
empty file in 1 run of 3: its file medium had no pUnkForRelease, so the file could be deleted before the
receiver read it.

**Decision.**
- *The Compound File Binary format* (win32-compound-files.lisp, a warm module after win32-storage):
  - `cfb-octets` writes a storage's `w-storage-node` tree as a version 3 file (512-byte sectors). Large streams
    come first, each in consecutive sectors. Then come the mini stream (streams under 4096 bytes, in 64-byte
    sectors), the mini FAT, the directory, the FAT, and DIFAT sectors past the header's 109 FAT sectors.
  - Each storage's children form a balanced tree in a compound file's order. Entries at the deepest level are
    red and all others black, so every path has the same number of black entries.
  - `cfb-node` reads version 3 and version 4 files through the FAT and the DIFAT chain. It answers NIL for a
    file that is not one, or whose chains leave their table, loop, or form a directory tree that is not a tree.
- *Roots with a backing* (`w-storage` slots `root`, `backing`, `snapshot`, `closed?`; a stream's `root`):
  - The backing is a file (`(:file . path)`) or an ILockBytes (`(:lock-bytes . address)`).
  - In direct mode the whole file is written again whenever something opened under the root is released, at
    Commit, and at the root's last Release.
  - A transacted root (STGM_TRANSACTED) keeps what it last committed. Revert goes back to it, Commit writes, and
    a Release without a Commit writes nothing.
  - A root opened only to read is never written.
  - Another program's ILockBytes is written through SetSize, WriteAt and Flush, which only a callback can call.
    So a storage's Release and Commit are callbacks (`DjosStorageRelease`, `DjosStorageCommit`), and a stream's
    release under such a root leaves the write for the next of them.
- *The functions:*
  - StgCreateDocfile with a name makes the file at once. It answers STG_E_FILEALREADYEXISTS when the file
    exists without STGM_CREATE, and STG_E_PATHNOTFOUND when its directory does not exist.
  - StgOpenStorage answers STG_E_FILENOTFOUND, or STG_E_FILEALREADYEXISTS for a file that is not a compound
    file, as Windows does.
  - StgCreateDocfileOnILockBytes and StgOpenStorageOnILockBytes hold a reference to the ILockBytes until the
    root's last Release. An empty ILockBytes gives STG_E_FILEALREADYEXISTS.
  - StgIsStorageFile and StgIsStorageILockBytes.
  - StgCreateStorageEx and StgOpenStorageEx for STGFMT_STORAGE and STGFMT_DOCFILE (and STGFMT_ANY to open), through
    the interface asked for. Other formats answer STG_E_INVALIDPARAMETER.
  - STGM_DELETEONRELEASE deletes a docfile at its root's last Release instead of writing it.
  - A storage or a storage's stream opened only to read refuses every change with STG_E_ACCESSDENIED, as Windows
    does: CreateStream, CreateStorage, DestroyElement, RenameElement, SetClass, SetStateBits, MoveElementTo
    (other than a copy), Write and SetSize.
  - CreateILockBytesOnHGlobal on an existing HGLOBAL now has that HGLOBAL's size.
  - StgCreateDocfile with a NULL name makes a temporary docfile as Windows does: `~DF`, 16 hexadecimal digits and
    `.TMP` in the program's directory for temporary files (`w-temporary-docfile-name`). Stat names it, and it
    stays after the last Release unless STGM_DELETEONRELEASE. Stat's mode leaves out STGM_CREATE.
  - Element times (`w-storage-node` `ctime`, `mtime`; the directory entry's FILETIMEs): a storage made now has
    the present as both. SetElementTimes (`DjosStorageSetElementTimes`) sets a storage's own or an element's.
    For a stream, which has no times, it answers STG_E_FILENOTFOUND. STATSTG's access time is the
    modification time.
  - StgOpenStorage and StgOpenStorageOnILockBytes take SNB exclusions (`w-storage-exclude`): a named stream opens
    empty and a named storage with no elements, and the change is written as any other is.
- *Constants before their uses:*
  - A constant the runtime uses before its DEFCONSTANT is a special variable to the host's compiler. To the
    target's, which reads every runtime file's definitions first, it is a constant. The two builds then differ,
    which CLC-SELFHOST `runtime-build-fixed-point` found in `win32-gui` (`+w-stock-base+` in W-DC's slot
    defaults, defined further down) and `win32-run` (`+w-ring3-functions+`, defined in win32-exceptions).
  - Both are now defined before they are used.
  - CLC `runtime-constants-before-use` (`runtime-early-constant-uses`) finds any such use in the text of
    `*runtime-files*`, leaving out COMMON-LISP's constants.
- *A file medium's keeper:*
  - clip.cpp's file medium now has a pUnkForRelease (`FileKeeper`) whose last Release deletes the file. On
    Windows its T-FILE line was then the same in 5 runs of 5.
  - DJOS keeps such an object in the source program while the medium crosses (`w-file-medium` slot `keeper`,
    `w-medium-take`). The receiver's medium gets a `:keeper` COM object as its pUnkForRelease. Its Release
    releases the source's object on the source's thread and waits for it (`w-keeper-let-go`, `w-ask`), so the
    file is gone when ReleaseStgMedium returns.
  - A medium without a pUnkForRelease still passes the file to the receiver to delete.

**Alternatives.**
- *Windows' own layout, byte for byte.* Readers need only a sound file: Windows reads DJOS's (the 23 KB copy of
  windows.stg and a 7.6 MB file with a DIFAT sector), and DJOS reads Windows'. The test compares what a
  program sees, not the bytes.
- *Writing each change as it happens in direct mode.* The whole file is written at each release instead. Only
  another view of the same file or ILockBytes taken while an element is still open could tell the difference.

- *Added later (2026-12-21):*
  - CopyTo merges into the target as Windows does: an existing storage of the same name gets the copied
    elements, and a stream of the same name is replaced (`w-storage-merge-into`, `w-storage-write-into`). An
    excluded IID_IStream leaves out streams at every depth, and IID_IStorage leaves out storages. An SNB leaves
    out names at the top only, and any other IID is ignored.
  - STGM_PRIORITY opens to read only. With no share bits it adds STGM_SHARE_DENY_NONE to the mode, and with
    write access it answers STG_E_INVALIDFLAG. StgOpenStorage with a NULL name and a priority storage releases
    that storage and opens its file (so StgOpenStorage is a callback).
  - STGFMT_FILE answers STG_E_PATHNOTFOUND for any interface, as on a FAT volume of Windows'. DJOS's volumes keep
    no property sets beside a file. STGFMT_NATIVE and creating with STGFMT_ANY answer STG_E_INVALIDPARAMETER.
  - A root on a file reports the file's times (`w-storage-stat`).

  - *Added 2026-12-22:* SetElementTimes on a file root sets the file's write time at once (pathnames.lisp
    `file-set-date`, run by a volume's `:set-date`: FAT32 writes the directory entry's date and time, LFS the
    entry's mtime in one commit, NTFS the record's $STANDARD_INFORMATION write time (`ntfs-set-date`, the change
    time now) and the same times in the directory's index entries, which Windows' listings read (CLC-WINDOWS
    `ntfs-windows-accepts-host-writes` checks the date Windows sees after chkdsk), memory files their date). A write-back that changes nothing
    leaves the file alone (`w-storage` `written`), and a root that wrote changes since its last Commit or Release
    dates the file now at the next one (`unflushed?`, `w-storage-flushed`), as Windows' direct mode, which writes
    them only then. SetFileTime sets a file's write time the same way, its bytes stored first.

**Not yet.**
- D165's mono bitmaps (270 of 1980 glyphs, and Inconsolata's 9 of 45 and 52 of 276). No rule tried so far
  comes closer.

**Result.** See validation-os-and-devices.md, 2026-12-21 and 2026-12-22.

## D167. OLE property sets (D166)

**Problem.** D166's Not yet named the formats other than docfiles. On Windows they are NTFS's property sets
beside a file. On a FAT volume, which is what DJOS's volumes resemble, they reduce to IPropertySetStorage on
docfiles and on streams. Programs keep their summary information (title, author, dates) and their own
properties there. None of IPropertySetStorage, IPropertyStorage, PROPVARIANTs or BSTRs existed.

**Decision.**
- *The property set stream* (win32-property-sets.lisp, a warm module after win32-compound-files), as MS-OLEPS
  describes it and Windows 11 writes it:
  - `w-property-stream-octets` writes a header (byte order, version, system 0x0002000A, class), then the
    sections. `w-property-section-octets` writes each section's pairs in the order Windows adds them
    (`w-property-set` `order`):
    - a new set's code page and locale, with the behaviour first in a case-sensitive one;
    - at each write, the dictionary when a property is first named;
    - the code page and locale when the set lacks them (the user-defined properties start with none);
    - then new properties.
  - Version 1 is used for case-sensitive sets and for VT_I1, VT_INT and VT_UINT. Values are padded to 4.
    Strings in a Unicode set are UTF-16, LPSTRs and BSTRs counted in bytes, LPWSTRs in characters. The
    dictionary's entries are padded in a Unicode set; an ANSI set pads once at the end.
  - Its pair table has room Windows' way (`capacity`, `w-property-set-grow`). A full table that one or two new
    pairs outgrow gets 1 + count/10 more pairs than it needs. Any other outgrown table gets exactly what it
    needs. The room is zeros, and a read takes it from the first value's offset. Three probes on Windows 11 fixed
    the rule (a set written once or one property at a time, 2 to 42 pairs).
  - `w-property-stream-sets` reads both; the document's summary stream holds the user-defined properties as a
    second section (an empty document section made first when needed).
  - An ANSI set's code page is the program's (65001, where Windows writes its ANSI code page). Its strings are
    read and written in it.
  - Types: the integers, floats, VT_BOOL, VT_ERROR, VT_CY, VT_DATE, VT_FILETIME, VT_CLSID, VT_DECIMAL (16 bytes,
    the first two zero), VT_LPSTR, VT_LPWSTR, VT_BSTR, VT_BLOB, VT_CF, VT_VECTOR of them and of VT_VARIANT, and
    VT_ARRAY (element type, dimensions, each (size, lower bound) as SafeArrayCreate took them, then the elements in
    memory order, written as a vector's are). A DECIMAL, a versioned stream or an array makes a version 1 set.
    Another type is refused as Windows refuses it: VT_UNKNOWN and arrays of VT_UNKNOWN, VT_DISPATCH or VT_RECORD
    with ERROR_NOT_SUPPORTED's HRESULT, VT_DISPATCH with ERROR_INVALID_DATA's, the rest with
    STG_E_INVALIDPARAMETER (`w-variant-refusal`).
  - Deleting leaves the pair table room for one more, however many go. A set written at Release has the largest
    size its stream reached through the session's changes since the last Commit, padded with zeros, unless the
    changes left fewer entries (`w-property-storage` `extent`); Commit writes it exactly.
- *Element names* (FmtIdToPropStgName, PropStgNameToFmtId): `\005` then SummaryInformation,
  DocumentSummaryInformation, or 26 characters of the FMTID taken 5 bits at a time from the low bits, in
  "abcdefghijklmnopqrstuvwxyz012345", a character that starts a byte upper case.
- *IPropertySetStorage* on every DJOS storage (`:storage`'s vtable list gains `:property-set-storage`; QueryInterface
  of 0000013A answers it): Create (STG_E_FILEALREADYEXISTS without STGM_CREATE), Open (STG_E_FILENOTFOUND), Delete,
  Enum (in element order: a stream's first set; no class, NONSIMPLE the only flag). PROPSETFLAG_NONSIMPLE sets are a
  storage holding a CONTENTS stream. StgCreatePropSetStg.
- *Streams and storages as properties* (VT_STREAM, VT_STORAGE, VT_STREAMED_OBJECT, VT_STORED_OBJECT and
  VT_VERSIONED_STREAM, whose GUID comes before the name and whose VERSIONEDSTREAM ReadMultiple allocates; a
  non-simple set's, else STG_E_PROPSETMISMATCHED): the value is the name of an element `propN` beside CONTENTS
  (`w-property-store-indirect`). A stream is copied from its seek position to its end, which moves the position,
  as Windows has the source's CopyTo do it: a DJOS stream's bytes directly, the program's own through its
  CopyTo into a DJOS stream on the element (a failure is WriteMultiple's answer, the rest done). A storage's
  elements are copied (`w-storage-snapshot`). ReadMultiple opens the element (to read and write in a writable
  set); deleting the property destroys it. WriteMultiple is a callback.
- *IPropertyStorage* (`w-property-storage`, holding a reference to its storage):
  - ReadMultiple gives VT_EMPTY for what is missing, and S_FALSE when nothing was found.
  - WriteMultiple gives a new name the lowest free ID from propidNameFirst. IDs 0, 1 and those from 0x80000000
    answer STG_E_INVALIDPARAMETER, as does a propidNameFirst below 2; one from 0x80000000 answers
    ERROR_NOT_SUPPORTED's HRESULT. VT_EMPTY deletes.
  - Names are case-insensitive unless PROPSETFLAG_CASE_SENSITIVE. WritePropertyNames moves a name to its new ID,
    and any ID may have one, 0 and 1 included.
  - DeleteMultiple keeps names. Missing deletes are S_OK.
  - ReadPropertyNames gives NULL for a missing name, S_FALSE when all are missing.
  - Enum, SetClass, Stat (no times), Commit (written at each change, as in direct mode), Revert.
  - A set opened to read refuses every change with STG_E_ACCESSDENIED.
  - StgCreatePropStg and StgOpenPropStg work on DJOS's streams and storages, and on the program's own IStream
    (read through Stat, Seek and Read when opened, written through SetSize, Seek and Write at Commit and
    Release, held with AddRef until then), and a non-simple set on the program's own IStorage, as Windows uses
    one: QueryInterface for IStorage, CONTENTS made (mode 1012) or opened (mode 12) through it and kept open, each
    `propN` made by CreateStream or CreateStorage (a DJOS source written into it, the program's own copied by its
    CopyTo), opened by OpenStream or OpenStorage, destroyed by DestroyElement, the storage committed at Commit and
    Release (`w-property-storage` `foreign-storage`, `w-foreign-element`). ReadMultiple and DeleteMultiple are
    callbacks for it.
- *PROPVARIANTs:* PropVariantClear, FreePropVariantArray, PropVariantCopy (deep; an interface counted).
- *OLE Automation* (win32-automation.lisp, a warm module before win32-property-sets): BSTRs (SysAllocString,
  SysAllocStringLen, SysFreeString, SysStringLen, SysStringByteLen); SAFEARRAYs laid out as Windows lays them out
  (the element type 4 bytes before the descriptor, the bounds reversed, the first index given varying fastest):
  SafeArrayCreate, CreateVector, AllocDescriptor, AllocData, Destroy, DestroyData, DestroyDescriptor, GetDim,
  GetElemsize, GetLBound, GetUBound, Lock, Unlock, AccessData, UnaccessData, PtrOfIndex, GetElement,
  PutElement, Copy, GetVartype (DISP_E_BADINDEX, DISP_E_ARRAYISLOCKED, E_UNEXPECTED as Windows answers);
  VariantInit, VariantClear, VariantCopy. OLEAUT32 is imported by ordinal, so `+w-system-ordinals+`
  (win32-functions.lisp) now numbers any system DLL's exports (WS2_32's before).

**Alternatives.**
- *A table with fixed room.* MS-OLEPS allows any room. Windows' rule was kept so that a set's bytes compare
  with Windows' in the test.
- *NTFS's own property sets* (STGFMT_FILE). DJOS's volumes have no alternate streams. FAT32 on Windows answers
  STG_E_PATHNOTFOUND, and DJOS answers the same.

**Not yet.**
- After a Commit, Windows sometimes leaves a shrunk set's stream at its old size with the old bytes after the
  set (once in a test run, not in a probe with the same calls); DJOS writes it exactly. The test leaves that out.
- Windows' second AddRef and its Stat calls on the program's own storage are not made: the program sees the
  same elements and answers, not the same sequence of calls.

**Result.** See validation-os-and-devices.md, 2026-12-21 and 2026-12-22.

## D174. The PS/2 mouse interrupts by IRQ 12 (D47, D51, D124)
**Problem.** D124 polled the i8042 a hundred times a second: up to 10 ms of delay, and a thread that
woke without cause.

**Decision.**
- `mouse-start` routes ISA IRQ 12 through the MADT (`route-isa-irq`) to a vector of the mouse's own from
  `allocate-vector` (`*mouse-vector*`, kept across `mouse-stop`, boot state) and sets bit 1 of the i8042's
  command byte.
- The kernel's raw handler only counts, as for every device (D47). The mouse's thread waits for the count
  (`%wait-word`), then drains the controller. It samples the count before it drains, so a byte that comes
  later ends the wait.
- `i8042-drain` returns NIL when another thread (the console's reader) was draining. That thread may have
  looked before the last byte came, and no further edge follows until the byte is read, so the mouse's
  thread tries again instead of waiting.
- The wait ends after 100 ticks, to see `mouse-stop` and to recover should an edge be lost. Without a MADT,
  an I/O APIC or a vector the thread polls as before.
- The five mouse functions are exported from DJOS-SYSTEM.

**Alternatives.**
- *A raw handler that reads port 0x60.* The keyboard and the mouse share the port and its lock
  (`*i8042-busy*`); a handler that interrupts the lock's holder could neither wait for it nor ignore it. It
  could not call the hooks either: they are Lisp and may allocate.
- *A fixed vector, 0x3C.* `allocate-vector` hands out 49-239, so another device could get it.

**Not yet.** On `mouse-stop` the mouse keeps reporting and IRQ 12 keeps counting; the bytes are dropped by
the console's reader.

## D175. A region fault that no longer holds is retried (D73)
**Problem.** `%region-fault` judged a fault by whether its page was marked populated. Of two threads
that touched a page at the same moment, one filled it; the other's fault could reach the handler just
after, find the page populated and end in a `memory-fault-error` for an access that was allowed.

**Decision.** The page tables decide (`%region-query`), not the fault:
- An access the page's entry allows by now runs again, before any `:fault-handler` is asked. The CPU drops
  its translation of an address that faults, so the retry sees the new entry. A reserved-bit fault is not
  retried: it would repeat for ever.
- In a demand region, a page that is not mapped, or whose recorded protection allows the access although its
  entry did not, is being filled, released or protected by another thread. The handler goes through
  `%region-populate`, which waits for the region's mutex and fills the page if it is still missing, and
  the access runs again.
- Anything else goes to the `:fault-handler` or is an error, as before.

The entry and the region's vectors are read without the mutex, so the entry may be the older of the two.
Comparing it with the populated mark is therefore not enough: an entry read while the page was being filled
and a mark read just after give a false error. Only an entry and a recorded protection that both refuse
mean that the access is refused.

**Alternative.** *Taking the region's mutex for the whole decision.* It would hold it while a fault handler
or an error runs, and the mutex is not recursive.

## D187. The framebuffer console decodes UTF-8 and keeps scrollback (D128)

**Problem.** Streams give the console UTF-8 bytes, and the text grid drew a question mark for each: `λ` took two cells, an emoji four. A
row that scrolled off the screen was lost.

**Decision.**

- **Decoding** is in `console-byte`, between COM1, which still gets the bytes as they are, and the grid, which gets characters. It is not in
  `console-output-byte`, which feeds both. The state between bytes is changed only under the kernel lock. A malformed sequence (overlong,
  a surrogate, cut short) shows one replacement character for each part that could not be used, and the byte that cut it short counts afresh.
- **The font** had only codes 32 to 126, so any other character was one question mark, until D188.
- **The line editor** reads a typed UTF-8 sequence as one character. It took each byte for a character, which would no longer match the
  cells on the screen.
- **Scrollback** is a ring of 1000 rows in the heap, made when the listener turns input on. Page Up and Page Down in the line editor move the
  screen by a page less one row. Any byte written to the console, an echo too, returns to the live screen first. A form feed clears the screen
  without saving it. The ring is boot state (D67): an image does not bring back the screen of the machine that saved it.
- **A program that holds the terminal** gets the page keys itself. Its canonical line editing still erases a byte at a time, as before.

## D188. Glyphs for the Basic Multilingual Plane (D82, D98, D187)

**Problem.** The console could decode any character and draw 95.

*D225 replaced the console's 8x16 glyphs described here with 10x20 ones; Win32 windows keep these. The rest stands.*

**Decision.**

- **Two fonts.** `tools/mkfont.py` rasterizes Inconsolata at 8x16 and takes GNU Unifont's glyph for each character Inconsolata lacks or an
  8x16 cell would cut. Inconsolata gives 790 of the 57,021 glyphs. It has no Cyrillic and one Greek letter, so those scripts are Unifont's.
- **Two places.** The kernel keeps codes 32 to 126 (1,520 bytes, `GENERIC-CONSOLE-FONT` as before), which boot messages, the runlight and
  the Win32 fallback font use. The rest is `fonts/console.font`, 1.9 MB, a file on the listener disk's boot volume (D98) that the listener
  checks (CRC-32) and reads into one octet vector in the heap. Neither the kernel nor the initrd grows. A saved image keeps the vector.
- **Lookup** has two levels: a page number for the code's high byte, then an entry for its low byte with the glyph's offset and width. It
  allocates nothing, since the console looks glyphs up under the kernel lock.
- **Wide glyphs** are stored as two 8x16 cells, left then right, so the renderer only ever draws cells.
- **The shadow** has 32 bits a cell instead of eight: the code, a flag for the right half of a wide character, and one for the blank last
  cell of a row that a wide character did not fit. Overwriting half of a wide character blanks the other half. The scrollback keeps three
  bytes a cell.
- **Without a glyph**, a character is U+FFFD; without the font (before it is loaded, or if it is missing or damaged) a question mark.
- **Editing** counts cells with `console-columns`, the width of the glyph on the screen. A terminal on COM1 may give some symbols another
  width, and then its cursor is off by a column while a line holding them is edited.

**Not done.** Planes above the first (emoji), and combining: a combining mark takes a cell of its own.

**Alternative.** *The whole font in the kernel or the initrd.* Every kernel would carry it, those without a framebuffer too.

## D189. What may run under the kernel lock, and what the kernel checks (D38, D45, D70, D96)

**Problem.** A review of the kernel lock's states found no exit that leaves it held, but these:

1. **Hash tables ran everything under it.** `with-table-lock` called `%kernel-lock` without D96's re-signalling.
   A stack that ran out in `gethash` ran its handlers with the lock held and interrupts off, and a handler
   that yielded stopped the system. `equal` on two circular keys never returned, so every CPU that needed
   the lock stood still for good.
2. **A thread's exit could start another thread during a collection.** `:thread-exit` makes its CPU's idle
   thread current, so `:world-stop` counts the CPU as stopped. Then it picked a thread without looking at
   `:stop-requested`. If a collection began in between, the thread ran while its objects moved. It also
   skipped the TLB generation.
3. **Some mistakes were silent:** a `:kunlock` by a CPU that does not hold the lock, a region fault inside a
   section (its handler takes mutexes and may read a disk), and a CPU that never parks for a collection.

**Decision.**

- **Hash tables** hash, compare and allocate outside the lock. The lock covers only changes to links.
  - *Searching* takes no lock. Each table has a version that moves when entries change buckets and is odd
    meanwhile. An entry found was in the table during the call. A miss counts only if the version is
    unchanged and, for a key hashed by address, no collection has happened; otherwise the search is repeated.
    This relies on x86 keeping stores, and loads, in order.
  - *Inserting* makes the entry first, then links it only if the version, the bucket's head and (by address)
    the collection count are what the search saw. *Removing* checks the version.
  - *An entry keeps its key's hash* unless that depends on the address, so relinking calls no hash
    function, and a search compares keys only when their hashes agree.
  - *A section* (`with-table-section`) allocates and signals nothing. It sets the thread's `:stack-limit`
    to 0 and puts it back, so a stack or heap running out is signalled at the first function entry after it.
  - *`maphash` and the iterators* copy the entries without the lock. The copy is no longer one instant's:
    entries added or removed meanwhile may or may not be in it; every other entry is, once.
- **`:thread-exit`** looks at `:stop-requested` under the scheduler lock, as `:irq-switch` does, and goes to the
  idle thread if it is set. Otherwise it joins `:irq-switch-claim`, which brings the TLB up to date.
- **`:kunlock`** by a CPU that does not hold the lock, and a region fault while holding it, stop the system
  with a message. **`:world-stop`** reports, once, a CPU that has not parked after 5000 rounds and keeps
  waiting, since the CPU may only be slow.

- **`%with-kernel-lock`** hides the handlers established outside it, the debugger, its hook and
  `*break-on-signals*`, so SIGNAL, WARN and BREAK run nothing of the user's inside either. D96 covered only
  serious conditions, which are still signalled again outside, where every handler sees them.
- **`:trap-recover`** no longer resumes at a REPL guard. Nothing set one since the old compiler went (D97), and
  resuming would have left the lock held. A trap of thread 0 halts, as it already did.

**What remained** was lifted by D190: relinking a big table held the lock for a time proportional to its
entries, the lock had no queue, and a thread that trapped inside a section released it with its work half done.

**Alternatives.** *A mutex in each table.* Tables are used inside kernel-lock sections, where waiting is
forbidden, and by functions `interrupt-thread` runs, which could wait for a mutex their own thread holds.
*D96's `handler-case` around each operation.* It costs a closure and a handler for every lookup and does nothing
for a comparison that does not end.

## D190. Turns at the kernel lock, relinking in steps, and traps inside a section (D79, D96, D189)

**Problem.** D189 left three limits. The first lookup in a big address-hashed table after a collection
relinked all of it under the kernel lock. The lock had no queue: a CPU that released it and took it again at
once usually won against those waiting. And a thread that trapped inside a section released the lock
although what it guards could be half changed.

**Decision.**

- **Turns.** A CPU that waits says so in its block (`:klock-waiting`, counted in `:klock-waiters`). The outermost
  `:kunlock`, if anyone waits, gives the turn (`:klock-turn`) to the next waiting CPU after its own, round the
  per-CPU blocks; every other CPU then waits, the one that released the lock too.
  - *A turn lapses* when a waiting CPU has seen the lock free 4096 times (`+klock-patience+`), with a pause
    between. So a CPU that its hypervisor has stopped cannot hold the others up, nor can one whose thread
    ended while it waited, which `:thread-exit` also takes off the list.
  - Without waiters, taking the lock costs one more comparison and releasing it another.
- **Relinking in steps.** The table holds how far relinking has come. A step, one section, empties up to
  4096 buckets and links up to 256 entries; between steps the lock is free and interrupts are on. The version is
  odd until the end, and whoever needs the table meanwhile takes the next step instead of waiting, so a
  thread that is preempted or ends in the middle holds nobody up. New buckets are allocated and emptied
  outside the lock.
  - *A collection between two steps* moves the keys already linked by address, so relinking starts again,
    with steps twice as long each time. Collections that keep coming therefore cannot keep a table from
    being finished; the price is that such a table's steps grow.
  - *Removal* no longer walks the bucket under the lock. The search returns the entry before the one
    found, and a removed entry is marked, so a look at both shows whether they are still linked.
- **A trap inside a section stops the system**, with "a trap in a thread that holds the kernel lock" and the
  panic's report; so does a thread that ends there because its stack ran out. This reverses D96's release.
  Code in a section is the kernel's, though it is written in Lisp: the same trap in the kernel's own text, under
  the same lock, has always been a panic. The page tables, frame pool or thread areas it was changing cannot
  be trusted, and running on could corrupt a disk. D79 still contains every other trap of a thread.

**Consequences.** A lookup that relinks a big table takes longer while other CPUs want the lock (about 60%
in the test that keeps one CPU at it), and they no longer wait for it.

**Alternatives.** *A ticket lock.* Strictly first come, first served, but a ticket cannot lapse: a virtual CPU
stopped by its hypervisor, or a thread that ends while waiting, would stop every CPU behind it.
*Hashes that do not depend on the address.* They would make relinking after a collection unnecessary, but a cons
has no room for one. *Undoing a section that traps.* Every section would have to log what it changes.

## D191. Ring 3's addresses are checked, and long work on its memory is done in steps (D85-D90, D189, D190)

**Problem.** An audit of the kernel lock after D190 found four faults on the way between ring 3 and the kernel.

- `munmap`, `madvise` or `mmap` with `MAP_FIXED` at an address in the kernel's half stopped the system.
  Such an address reaches Lisp as a negative number and passed the checks. `%user-unmap` then walked slot 511, the
  entry area shared with the kernel, and took the per-CPU blocks' 2 MiB page for a page table. Win32's
  `VirtualFree` and `VirtualProtect` led there too.
- An FS base or a RIP that is not canonical (`arch_prctl`, a signal handler, a program's entry) faulted in the
  kernel, in the WRMSR or IRETQ of the return to ring 3.
- `%user-unmap`, `%user-protect`, `%address-space-fork`, `%address-space-free` and `%user-copy` held the kernel lock for
  as long as their range took. A program that unmapped 1 GiB with one page in each 2 MiB kept another CPU waiting
  0.66 s, and since page tables outlive `munmap` it could repeat that without a page of its own.
- When two threads wrote the same copy-on-write page, the second got SIGSEGV: `%user-unshare` returned 0
  because the first had already made the page writable.

**Decision.**

- **Ranges are checked twice.** `check-user-range` in `%user-unmap` and `%user-protect` signals an ordinary error before
  the lock is taken, whoever calls; `user-span?` in the system calls and the Win32 calls gives the program its answer:
  -EINVAL, -ENOMEM for `mprotect`, error 487 for Win32. `brk` does not move past the half's end.
- **The return to ring 3 checks RIP and the FS base**, in `:irq-return-user-go`, which every return passes. One
  outside the lower half is delivered to the program as its own #GP, so SIGSEGV; a bad FS base is zeroed first.
  `arch_prctl` and `clone` refuse one with -EPERM before that. RSP needs no check: IRETQ loads any value.
- **One step is one page table's part of the range**, a section of its own, or at most 512 missing tables skipped.
  - *Unmap* clears the entries, shoots the TLBs down and gives the frames back in the same section, so no
    frame is free while a CPU can still reach it.
  - *Fork* shares one table and shoots down if an entry was writable. A thread that writes a page already
    shared waits for the process's memory lock, so the child is still one moment's copy: a write that
    followed another is never in it without the other. `sys-fork` copies the mappings under the same lock.
  - *Free* gives the PML4 back last, in the section that moves `:tlb-generation`, so no other address space
    has its address while a PCID slot (D90) still matches.
  - *Copy* frees the lock after every 512 pages.
- **The caller holds the process's memory lock** (a CFFI cage's lock) for unmap, protect and fork: between steps any
  thread may run.
- **A page that is writable already** resolves a write fault, and `user-fill` succeeds whoever filled the pages.

**Consequences.** Other threads of a process can see part of a range changed, as on Linux. A copy of more than
2 MiB is no longer one section. The operations became faster too, since a table is found once for its 512
entries and frames are counted without a nested section each.

**Alternatives.** *Checks in the system calls only.* The next caller would forget them, as Win32's did. *Testing the user
bit in the walk.* `%user-unmap` and PROT_NONE clear it on pages that are still the program's. *Checking RIP and the FS
base where they are set.* There are five places today. *Steps of 512 pages, as for regions.* An
empty table would cost as much as a full one, 0.6 ms a pass.

**What remained** was lifted by D192: `process-wait` freed the address space holding `*process-lock*`, and a CPU that
waited for the kernel lock with interrupts off could not be parked.

## D192. Waiting for the kernel lock with interrupts off, and freeing a program's memory (D45, D86, D190, D191)

**Problem.** Two limits left by D191.

- A collection stops the other CPUs with an IPI. A CPU that waits in `:klock` with RFLAGS.IF clear never takes it, while
  the collector, which holds the lock, waits for that CPU: neither goes on. Nothing in Lisp or ring 3 waits so, but
  an NT driver that executes CLI and then calls an import can.
- `process-wait` gave a finished program's memory back holding `*process-lock*`, the mutex every system call takes to
  find its process, so all programs waited for as long as that took.

**Decision.**

- **The waiting CPU parks itself.** In `:klock`'s loop, with interrupts off and `:stop-requested` set, it raises the
  stop vector by INT. The handler parks it as it does a CPU that waits with interrupts on. It sends no EOI when the
  interrupted code had them off: no IPI arrived, and the EOI would end the service of another interrupt.
  Interrupts stay off for the code that waits, and it is not preempted.
- **The first caller of `process-wait` claims the process** under `*process-lock*` (`process/released` is `:freeing`), gives
  the memory back without the mutex and then sets it to T. Other callers wait for that, so every caller still
  returns only when the memory is back.

**Consequences.** Code that takes the lock with interrupts off must expect a collection there, as code with interrupts
on does. An allocation could always collect, so this is no new demand on an import.

**Alternatives.** *Enabling interrupts for the wait.* The driver turned them off for a reason, and a device's handler or a
switch would come in between. *Refusing imports with interrupts off.* Windows allows several of them.

## D193. A surface for each top-level window, and input states that threads share (D123, D157, D158, D159)

**Problem.** Windows drew on one canvas, the screen. Showing, moving, hiding, renaming or enabling any window drew the
desktop again and sent every window WM_PAINT. Windows 11 keeps a top-level window's pixels and asks only for what is
new. `AttachThreadInput` was missing: the focus, the capture and the keys were each thread's alone.

**Decision.**

- **Surfaces.** A top-level window has a canvas of its own (`w-window/surface`), on which it, its child windows and their
  controls are drawn, covered or not. The screen's canvas is composed of these, the topmost first (`w-compose`). Whoever
  draws marks the surface and calls `w-present`. A canvas has a place on the screen (`canvas/x`, `canvas/y`), so drawing code keeps
  screen coordinates.
- **What is painted.** A window's region is a list of rectangles (`w-window/region`; `invalid` is its bounds). BeginPaint erases
  it, and its DC draws only there. Showing a window invalidates it; moving a top-level one invalidates nothing, sizing it the
  new part, or everything under CS_HREDRAW and CS_VREDRAW. A child that moves takes its pixels along, and its parent
  paints what it uncovered. A new title or EnableWindow draws the frame only.
- **Controls** are drawn after their window's WM_PAINT within its region. A control that shows without its window having to
  paint waits in `w-window/inside`, for which the window gets a WM_PAINT with an empty rectangle: Windows sends that
  too when a child appears in a parent that clips its children.
- **Tips** are drawn on the screen's canvas, where `w-compose` leaves them alone (`*w-overlays*`).
- **Shared input.** The focus, active window, capture, keys and buttons are a `w-input`, which attached threads' `w-gui`s share.
  The state of the thread that was last in the foreground is kept, whichever way they are attached, as on Windows
  (`w-foreground`: a window shown or clicked on, or SetForegroundWindow; not SetFocus). When they part, each keeps the focus and capture only if its own window had them. SetFocus and SetCapture
  refuse windows of threads with another state.

**Consequences.** A window costs 4 bytes a pixel. Every drawing call copies what it changed to the screen.

**Alternatives.** *Painting only what a change uncovered, on one canvas.* It has more cases than composing and still paints where
Windows does not. *Saving the pixels under a window that shows.* They are stale once the window below draws.

**What remained**, the combo box's list and the order of the windows, was done in D194.

## D194. Activating a window raises it, and a combo box's list is over all windows (D155, D158, D193)

**Problem.** SetFocus made a window active where it was, below others. A combo box's list was drawn on its window: it was
cut at the window's edge, and closing it had the window paint what was under it.

**Decision.**

- **Order.** Activating a top-level window puts it on top (`w-activate`, `w-restack`): SetFocus, SetActiveWindow,
  SetForegroundWindow, BringWindowToTop, SetWindowPos without SWP_NOACTIVATE, ShowWindow and a click. SetWindowPos
  also obeys the window to insert after. The surfaces of D193 are composed again; nothing is painted.
- **Owners.** A top-level window remembers its owner (`w-window/owner`). An owner and all it owns move together, what is owned
  above.
- **Lists.** A list that is down has its own canvas (`w-control/popup`, `*w-popups*`), which `w-compose` puts over the windows.
  It opens above the field when only that has room, stays where it opened when its window moves, and takes the mouse
  outside its window too (`w-popup-at`). A combo box's rectangle is its field's.

**Consequences.** A program that focuses a window below another now changes what the user sees, as it does on Windows. SetFocus
on a disabled window or control does nothing and returns 0.

**Alternatives.** *Saving the pixels under the list.* The window may draw there while the list is down. *A window for the list.*
It would need a class procedure and a handle in the window order for what only GetComboBoxInfo shows.

**Not yet.** Child windows keep their order in SetWindowPos; HWND_TOPMOST is HWND_TOP;
`GetComboBoxInfo`. What an owner owns is destroyed with it since D195.

## D195. A window's owned windows are destroyed with it (D194)

**Problem.** Destroying a window left the popups and dialogs it owned on the screen, with an owner that was gone.

**Decision.** `w-destroy` hides the window, then destroys what it owns, the topmost first and each with its own, before the
window hears WM_DESTROY: Windows 11's order. An owned window of another thread stays, without an owner, as it does there;
the same goes for one whose owner's thread ends. A modal dialog's loop also ends when its window is gone, with the result
0; it would wait for EndDialog for ever otherwise. The clipboard's owner renders what it left for
delayed rendering however it is destroyed, WM_CLOSE included, no longer only by DestroyWindow.

**Not yet.** When the active window goes and its owner is hidden, DJOS activates the topmost window left; Windows passes over
the owner's own owner.

## D198. The keyboards type at Win32 windows (D123, D132, D156, D159, D193)

Until now only `win32-key` and `win32-type` made keys for a Win32 program; the keyboards' went to the console, whatever
window was on top.

**Where a key goes.** `scancode-key-transition` offers each transition, a modifier's too, to `*keyboard-hook*` after the
keystate has it; what the hook takes makes no console event. `w-screen` sets it to `w-keyboard-hook` when there is a
framebuffer. PS/2, USB and Hyper-V keyboards all come through there, and so does text Hyper-V types without keys. COM1 does
not: it is the listener's always.

**Who has the keyboard.** One program (`*w-keyboard*`) or the console. In the program, the thread last in the foreground gets
the keys, for its focus window (D157, D193). A program's first window takes the keyboard when it shows; a later one does not
take it from another program or the console, so that a dialog in the background does not catch what is typed at the listener.
A click takes it to the window under it, or beside all windows to the console. SetForegroundWindow moves it only for the
program that has it. When that program has no visible window left the console has it again. Alt+Tab goes through the windows
in the order they were made and then the console, with Shift backwards. Scroll Lock does the same, since the host of a virtual
machine usually keeps Alt+Tab. A window's caption is blue while its program has the keyboard, else gray. A key's release goes
where its press went.

**What the program hears.** WM_KEYDOWN and WM_KEYUP, or their WM_SYS forms with Alt, with the scan code, the extended bit and
the repeat bit. Virtual keys follow DJOS's layout, as Windows' do: the key that types an A is VK_A. TranslateMessage, which
did nothing, now makes WM_CHAR or WM_SYSCHAR the next message to the same window, Ctrl with a letter its control character;
IsDialogMessage and modal dialogs do it for keys they do not navigate by. `win32-key` types no character, as before.
Alt+F4 closes the window by default.

**What typing brought out.**
- TranslateAccelerator ignored Shift, Ctrl and Alt, so that a plain S would have been Ctrl+S. It asks for them now, and knows
  accelerators that are characters.
- A message PeekMessage left in the queue came after newer input, a key's release before its press. It now comes first.
- `mouse-enable` took a key typed just then for the i8042's command byte and wrote it back, which could end the translation to
  scan-code set 1 until the next boot. The keyboard is held meanwhile.

**Not yet.** WM_ACTIVATE, and WM_KILLFOCUS when the keyboard leaves a program (done in D200); the toggle bit of GetKeyState; ToUnicode and
MapVirtualKey; menus by key; dead keys. Shift, Ctrl or Alt held while the keyboard moves is not known to the program it moves
to. PeekMessage with a window or a range of messages still sees no input (D123).

## D199. The console's text is the desktop under the windows (D128, D187, D193)

**Problem.** The console and the windows' canvas both drew on the framebuffer, neither knowing of the other. Listener output went
over the windows. The teal desktop went over the listener's text, of which only the cells that changed came back.

**Decision.** Once a Win32 program has made the screen's canvas (`w-screen`), only the canvas is copied to the framebuffer. The
console keeps its shadow grid but draws no cell: `%console-cell` notes that something changed (`*console-redirected*`,
`*console-changed*`). The canvas flusher's thread, 30 times a second, compares the grid with the cells it last drew, draws the
ones that differ on a canvas of its own (graphics.lisp `console-picture`), and composes the screen there (`w-compose`). So the
desktop shows the text with its cursor and scrollback, windows cover it, and it is there when they move or close. It takes the
kernel lock for one row at a time. A burst of output is drawn once a tick.

**Without a text grid** (a kernel without a console, or after `set-framebuffer-mode`) the desktop is teal, as before. If the
flusher's thread ends, the console draws on the framebuffer itself again.

**Consequences.** The canvas keeps the screen after the last window closes, until the next boot. Text shows up to 1/30 s later.
What is printed just before a reset may not reach the screen; COM1 has it. The picture costs 4 bytes a pixel.

**Alternative.** *The console skipping the cells under a window.* It would have to draw them when the window goes, and it draws
under the kernel lock, where it cannot look at the windows.

## D200. A program hears that it got or lost the keyboard (D164, D193, D198)

**Problem.** The keyboard moved between programs and the console, and only a caption's color said so. A game could not pause, an
editor kept its caret, and `GetFocus` answered as if nothing had happened.

**Decision.** `w-give-keyboard` asks the foreground thread of the program that lost the keyboard, and of the one that got it, to
tell it (`w-tell-keyboard`), as another program's sent message (D164).
- **Losing it**, the active window hears WM_NCACTIVATE and WM_ACTIVATE with 0, all the program's top-level windows WM_ACTIVATEAPP
  with 0, and what had the focus WM_KILLFOCUS. A combo box's list closes. GetFocus still answers during WM_ACTIVATE, since
  programs save the focus there, and is 0 from WM_KILLFOCUS on, as GetActiveWindow is.
- **Getting it**, they hear WM_ACTIVATEAPP, WM_NCACTIVATE and WM_ACTIVATE with 1, then WM_SETFOCUS for what had the focus, unless
  the program moved the focus itself meanwhile. A program's first window hears this when it shows.
- **What it knows** is kept (`w-gui/told`), and compared when the request is served: a program that was busy while the keyboard
  left and came back hears nothing.
- **Order.** GetMessage and modal dialogs serve sent messages before input, as PeekMessage did and Windows does, so WM_SETFOCUS
  comes before the first key.
- **Carets** and other marks of the focus are drawn only while the program has the keyboard.
- GetForegroundWindow is new. SetFocus on a control now sends it WM_SETFOCUS, which only a subclassed one can see.

**Not yet.** WM_ACTIVATE when another window of the same program becomes active, WA_CLICKACTIVE and a window's refusal by
WM_NCACTIVATE (done in D201). A click that also brings the keyboard activates the program's last active window first. The other
program's window is 0 in WM_ACTIVATE, and its thread in WM_ACTIVATEAPP. A control's parent does not hear EN_KILLFOCUS and the
like. The mouse capture stays with a program that loses the keyboard.

## D201. A program's windows hear when another of them becomes active (D157, D193, D200)

**Problem.** WM_ACTIVATE came only when the keyboard moved between programs. Between two windows of one program the focus moved
without it, and showing, hiding or destroying a window or running a dialog moved the focus without a message at all.

**Decision.** Every such change goes through `w-switch-active`, in the order recorded on Windows 11 (clc-tests/win32/activate.c):
- The old window hears WM_NCACTIVATE and WM_ACTIVATE with 0, then the new one both with 1, WM_ACTIVATE with the other's handle.
  A click says WA_CLICKACTIVE. Then WM_KILLFOCUS and WM_SETFOCUS. Until then GetFocus answers what had the focus (`w-gui/held`).
- A window that answers WM_NCACTIVATE with 0 when it should give way stays active, unless it is being hidden or destroyed.
- A program that calls SetFocus while it hears WM_ACTIVATE keeps the focus where it put it.
- When the active window is hidden or destroyed its owner becomes active, else the topmost window that can, else none.
- `w-gui/heard` is the window that last heard it is active. A modal dialog disables its owner before it shows; the owner still
  hears WM_ACTIVATE then, as the one that was active.
- EndDialog gives the focus to the dialog itself first. A program's first window hears all this when it shows, not at its first
  GetMessage as in D200.

**Consequence.** After a dialog the focus is on the owner window, not on the control that had it, as on Windows, unless the owner
is a dialog too.

**Not yet.** Windows of threads that do not share their input: a switch between them sends nothing. SetActiveWindow of a disabled
window, which Windows allows. A disabled window keeping GetActiveWindow. WM_MOUSEACTIVATE and WM_NCLBUTTONDOWN.

## D209. Four ways a thread waited for ever (D78, D79, D87, D152, D189)

**Problem.** Reading the runtime for hangs found four.
1. `kill-task`, `wake-task` and `signal-update` wrote to the block address a task had recorded. A dead thread's block goes to
   the next thread made, so a program that ended could kill a thread of another program. The kernel ends such a thread without
   `task-exit`, so its process never ends, and whoever waits for that waits for ever.
2. A thread in GetQueuedCompletionStatus lets the program's lock go between seeing a packet and taking it. When another worker
   took it first, the first was told that the port had closed (735), and a program's worker loop ends on that.
3. A thread that waited for a mutex it held waited for ever. Ctrl-C led there: volumes' and block devices' mutexes were held
   with interrupts on, so the debugger could run inside one, and its first file operation wanted the same mutex.
4. `get-completion` took and released the port's lock by hand. An error (no memory for a wake word) or an interrupt between the
   two left it locked, and a worker thrown out of its wait lost the packet it had been handed and kept its slot.

**Decision.**
- **Task blocks** are written only through `call-with-task-block`: under the kernel lock, where blocks are reused, and only if
  the task's thread is not `thread-gone?`. `start-task` makes a task's thread and records its block and id in one section of
  that lock, so the check never sees half of it. The wake words' own mutex is gone. An exited flag would not do as the check:
  `execve` and TerminateThread set it first and kill then.
- **Win32 ports**: the wait's test takes the packets, under the program's lock. `:closed` means closed.
- **Mutexes**: waiting for a mutex the thread holds signals `mutex-self-deadlock`. A try (`:waitp nil`, or a deadline that has
  passed) still returns NIL, and `call-with-recursive-mutex` still nests.
- **Devices and volumes** use `call-with-io-mutex`, as file commits do: interrupts wait for the release, and a serious
  condition is signalled again outside, as `%call-with-kernel-lock` does, so no debugger runs with the mutex held.
- **Completion ports**: every section is a `call-with-masked-mutex`. A wake word is made before anything is locked or queued. A
  worker thrown out of its wait puts its packet back at the head of the queue and gives up its slot.

**Consequences.** Ctrl-C during disk I/O takes effect when the operation ends, at worst after the device's timeout (30 s; 60 s on
VMBus). The debugger's backtrace of an I/O error starts where it left the mutex, not in the driver.

**Not yet.** An interrupt that throws just as `get-completion` returns still loses the packet; a worker that must not lose one
calls it under `without-interrupts`. The network was left out, and hung the same way: D210.

## D216. Colors by ANSI escape sequences, on the console and in the debugger (D187, D188, D199, D208)

**Problem.** The debugger's text was all one color. COM1 carries escape sequences to a terminal that can show colors, but the
framebuffer's text grid drew them as text, the debugger's or any program's.

**Decision.**
- **The grid** takes `ESC [ ... m`: 0, 1, 22, 30-37, 39 and 90-97. A bright color stands for bold. It drops every other `ESC [`
  sequence whole. A control character or a byte above 126 ends an unfinished one and is shown itself. COM1 gets all bytes as before.
- **A cell** holds its color in bits 24-28, so scrolling, wide characters, the canvas of D199 and scrollback keep it. A
  scrollback row takes four bytes a cell, not three. The pen and the sequence's state are boot state.
- **The debugger** names kinds of text (`with-color`), and `*debugger-colors*` gives each its parameters; NIL turns color off.
  Sequences go out only when standard output is the console itself, and past the stream's column, so that `fresh-line`, the
  limit on a frame's length and text collected in strings see none.
- **The prompt** `debug[N]> ` ends uncolored: `run-hyperv.ps1` and the tests recognize a prompt by its end, a word and `> `. For
  the same reason the color of the `>` that marks the selected frame ends before the space: `ESC [ 1;32 m > ` passed for a
  prompt, and a script typed its next line too early.
- **`run-qemu.ps1`** turns on the Windows console's escape processing a second after QEMU starts: QEMU does not, and PowerShell
  turns it off for each program it starts.

**Limits.** No background colors, and no 256-color or RGB ones (38 and 48): a sequence with one changes nothing. The grid does not
move its cursor or erase by sequences. The stepper colors only its backtrace, and the inspector nothing.

## D220. The debugger and the stepper talk on `*debug-io*` (D187, D196)

**Problem.** Both used the standard streams, as the program had left them. `(ql:quickload ... :silent t)` discards its output:
when the load failed, the debugger waited at a prompt nobody saw, and the system looked frozen. A program that collected its
output got the debugger's text in it, and one that read from a string had the debugger read its commands from there.

**Decision.** `run-debugger` and the stepper's `step-command` bind `*standard-input*`, `*standard-output*` and
`*error-output*` to `*debug-io*`, the console unless something binds it. Forms typed at the prompt use these streams as well. The
program has its own streams again when it goes on. A script that feeds the stepper commands binds `*debug-io*`.

## D224. The listener's colors (D208, D216)

**Problem.** The prompt, what was typed and what Lisp printed looked alike.

**Decision.** `*listener-colors*` gives `:prompt` (yellow), `:input` (bright green) and `:output` (bright cyan) their parameters; NIL turns
the colors off.
- **Input** is any line edited on the console, also one a program or the debugger reads. Its color starts at the first key, so
  that a prompt stays the last output, by which scripts and tests know it, and Page Up is not undone.
- **Output** starts before the newline that ends the input, so that text at the start of a line stays there, and again before
  the values, as the program may have changed the color. The debugger's colored text goes back to it, not to the usual color.
- **The prompt's** color goes out before `fresh-line`. At column 0 it still comes between the newline and the prompt, so the
  Hyper-V tests look for `CL-USER> ` without the newline.
- The listener's end sets the usual color again.
- **The grid** keeps bold (1) apart from a bright color (90-97). D216 had one bit for both, so after the output's bright cyan
  a program's `ESC [ 31 m` came out bright red in the window, though not on COM1.

**Limits.** What is printed before the first prompt has the usual color. A program that ends its own color with `ESC [ 0 m` prints
the rest of its output in the usual one. The debugger's prompt keeps its red.

## D225. The console's font is 10x20 (D83, D160, D188)

**Problem.** The console's text was almost unreadable. An outline font made into one bit a pixel at 8x16 has strokes of uneven
width, and on a 1280x800 screen 160 columns of it are small.

**Decision.** A cell is 10x20 pixels, so 1280x800 is a grid of 128 by 40. The size is `+cell-width+` and `+cell-height+` in
constants.lisp, which the kernel, the runtime and the tests use.

- **The glyphs** are those of misc-fixed 10x20 (X.org, public domain): drawn by hand for this cell, strokes two pixels wide, and
  5,204 characters in one style, among them all of Latin, IPA, arrows, mathematical operators, box drawing, block elements and
  geometric shapes, and nearly all of Greek and Cyrillic. Each takes one cell. The other 51,817 are GNU Unifont's, centered in
  one cell or two and moved to the same baseline.
- **The lambda** is drawn in `tools/mkfont.py`: misc-fixed's looks like a partial differential.
- **`console.font`** has two bytes a row and the magic `DJOSFNT2`. It holds Unifont's glyphs as they are, 16 bytes a cell, with a
  flag in their entries, and `console-glyph-row` puts them in place: 2.0 MB instead of 4.4, as the font stays in the heap and in
  every image. The kernel's part, codes 32 to 126, is 3,800 bytes.
- **The runlight** is one cell of 10x20 instead of 12x20: at 1280x800 it covers the grid's last cell and nothing else. Text there is
  hidden, as before.
- **Win32 windows keep the 8x16 font.** Their layout counts on the size of Windows' System font, and tests compare it with Windows'
  own. The old `console.font` is now `window.font`, byte for byte, which the first window reads from the boot volume. The kernel
  keeps its codes 32 to 126 too (`GENERIC-WINDOW-FONT`). `draw-window-string` draws with it, `draw-string` with the console's.

**Limits.** An image saved before any window was opened does not hold `window.font`. On a disk without that file, its windows show
a question mark for what is not ASCII.

**Alternatives.**
- *Inconsolata at 20 pixels:* one bit a pixel leaves its strokes uneven here too, and it has no Greek but one letter.
- *Terminus 10x20:* as clear, but 1,356 characters, without the sum, the product or the circled operators.

## D226. AVX (D85, D135)

**Problem.** DJOS saved only the x87 and SSE state of a thread, so it left AVX off (`CR4.OSXSAVE` clear), and no program could use
it. QEMU's default CPU, which `run-qemu.ps1` gave DJOS, has no AVX at all.

**Decision.** `:cpu-tables-load`, which every CPU runs, turns AVX on where CPUID offers XSAVE and AVX with its state at the standard
offset 576: it sets `CR4.OSXSAVE` and writes 7 (x87, SSE, AVX) to `XCR0`. Interrupt field `:avx` then holds 1, and `(avx?)` says so
in Lisp. On another CPU nothing changes but the size of the save areas.

- **A save area** is 832 bytes (`+user-xsave-bytes+`), 64-byte aligned: FXSAVE64's 512 bytes, XSAVE's header, and the high halves of
  YMM0-15. `save-float-state` and `restore-float-state` make all the kernel's saves: a thread switch, below the interrupt frame; ring
  3's state at the top of its kernel stack; and `save-lisp-state`, for `interrupt-thread` and the stepper.
- **FXSAVE64 stays**, and XSAVE64 and XRSTOR64 are given the mask 4, AVX alone. So the first 512 bytes are always whole and mean what
  they did, for the runtime's code that reads and sets XMM registers there. With the mask 7, XSTATE_BV would say which of them count.
- **After ring 3's state is saved**, `vzeroupper`: Lisp's SSE instructions do not pay for high halves, and later saves are shorter.
- **Linux signals** have Linux's XSAVE frame: `UC_FP_XSTATE`, the two magics, the sizes and the state after the FXSAVE image.
  `rt_sigreturn` takes the high halves from it, or zeroes them if the frame has none. `execve` zeroes them.
- **Windows exceptions**: a program that goes on after one keeps its high halves, though a CONTEXT has no room for them; elsewhere
  Windows' calling convention lets them go. `IsProcessorFeaturePresent` tells of XSAVE, AVX and AVX2.
- **QEMU** gets `-cpu max` from the launchers and the tests, so DJOS sees the PC's own CPU.

**Cost.** Under WHPX, against the same CPU with its AVX hidden: a thread switch takes 0.33 microseconds instead of 0.23, and a getpid
call about 4,300 cycles instead of 4,100.

**Limits.** AVX-512 stayed off here; D228 turns it on. Every CPU is taken to
be like the first. A CONTEXT has no XSTATE part, so a Windows handler cannot see or change the high halves. CLC does not generate AVX
code; `%lap` can.

**Alternatives.**
- *XSAVE for all three parts, or XSAVEOPT or XSAVEC:* one instruction for two, but the runtime would have to respect XSTATE_BV
  wherever it reads or writes an XMM register.
- *Lazy switching by `CR0.TS`:* less to save, but a trap on first use, and a known leak between processes (CVE-2018-3665).

## D228. AVX-512 (D226)

**Problem.** D226 left AVX-512 off, so no program could use ZMM registers, XMM16-31 or the opmask registers K0-7, on PCs that have them.
Its three state components lie at offsets 1088 to 2687 in Intel's standard XSAVE format and 832 to 2431 in AMD's.

**Decision.** `:cpu-tables-load` also writes AVX-512's bits (`+xstate-avx-512+`, #xE0) to `XCR0` where CPUID offers AVX512F, the
three components in `XCR0` and XSAVEC, and the components have their usual sizes and follow one another in the standard format.
Interrupt field `:avx` now holds the components saved: 0, 4 or #xE4. `(avx-512?)` tells in Lisp. A CPU with AVX alone runs as in D226.

- **A save area** is 2,432 bytes on every CPU. With AVX-512, XSAVEC64 writes it in the compact format, whose layout is the same on Intel
  and AMD and whose AVX part is where it was. FXSAVE64 still writes the first 512 bytes. XSAVEC writes no component that is
  unused, so a thread that never touched AVX-512 costs what it did.
- **After ring 3's state is saved**, if it used AVX-512, XRSTOR64 from `:entry-initial-state` makes those registers initial, so that thread
  switches in the kernel need not save them. VZEROUPPER does not reach ZMM16-31 and K0-7.
- **Linux signals** have the standard format, as CPUID describes it to programs: `signal-float-state` and `signal-avx-state` convert.
  The frame grows to about 3 KB, more than the 2,048 bytes of the old `MINSIGSTKSZ`, so programs get `AT_MINSIGSTKSZ`, as on Linux.
- **Windows exceptions** keep the whole state, as in D226; `IsProcessorFeaturePresent` tells of AVX512F.

**Cost.** None measured under WHPX, against the same CPU with its AVX-512 hidden: about 3.2 million thread switches a second and
3,700 cycles a getpid call in both, also between threads that hold a value in ZMM31.

**Limits.** A CPU with AVX-512 but without XSAVEC (Knights Landing) gets AVX alone. An alternate signal stack of 2,048 bytes is accepted, as
before, but cannot take a frame; the program then ends by SIGSEGV, as on Linux (before, a frame too large ran past the stack's end). Under WHPX the size CPUID leaf #xD gives for the
current `XCR0` stays at 576 bytes, whatever `XCR0` holds; DJOS does not use it. CLC does not generate AVX-512 code; `%lap` can.

**Alternatives.**
- *XSAVE in the standard format:* no conversion for signals, but 2,688 bytes, two layouts for the kernel, and every component written.
- *XSAVEOPT:* it also skips a component unchanged since the last XRSTOR from the same address. Save areas lie on stacks, where
  something else may have been written there since.

## D242. A page fault keeps the vector registers (D73, D226, D228, D241)

**Problem.** A page fault in a region or in the model disk's addresses calls Lisp in the middle of the faulting code and then runs the
instruction again (D73), but only the general registers were put back. Compiled Lisp holds no float over such an access. A matrix kernel
in AVX2 that reads weights as they come from the disk (D241) holds its sums in YMM registers, and would have gone on with wrong ones, without an error.

**Decision.** `:region-fault-entry` does what `interrupt-thread`'s entry does (D135): `save-lisp-state` before the call and `restore-lisp-state`
after it. So the faulting code keeps its x87, XMM, YMM, ZMM and opmask registers, MXCSR, and the values buffer, which the handler's own
multiple values overwrote before.

**Cost.** 0.5 microseconds a fault under WHPX: 2.2 instead of 1.7 for a zeroed page, the cheapest. A fault on the model disk takes some
590. About 7 KB more of the thread's stack during a fault; the limits of D115 leave at least 32.

**Limits.** The general registers come back as they were, but a collection during the fault moves objects. So code that reads such memory must
still hold no address inside a heap object: a matrix kernel's own vectors belong outside the heap (`%dma-allocate`, or a populated memory region), or
it must take their addresses again after each access that can fault.

**Alternative.** *Saving only what the faulting code uses:* the kernel cannot know that, and XSAVEC already leaves out unused components.

## D243. The firmware's page tables may lie where the heap goes (D108, D118)

**Problem.** In a Hyper-V VM with processor compatibility mode DJOS ended in a triple fault right after `ExitBootServices`. That mode hides AVX
and XSAVE, and also the CPU's 1 GiB pages. The firmware maps the whole 48-bit address space, now with 2 MiB pages, which takes 1 GiB of page
tables (4 MiB with 1 GiB pages): boot services data from 68 to 1096 MiB. Static space and the arena have fixed addresses in there, and the
firmware maps its tables read-only. The kernel's first write to static space faulted, without an interrupt table of its own.

**Decision.**

- After `ExitBootServices` the kernel clears CR0.WP, so that it may write to read-only pages, until `:interrupt-setup` sets the bit again (D108),
  on page tables of its own. It clears CR4.CET first, because WP cannot be cleared while that is on.
- The arena's region may be boot services data as well as conventional memory, unless the stack is in it. The firmware's tables are still in use when
  the kernel writes there. Those for the addresses it uses are the first few of the 1 GiB, and static space begins 172 MiB further up.
- The kernel clears the first 16 KiB of static space, where all its blocks are, in one go. Some fields had relied on finding zeros. `:heap-low` was
  one: what the firmware left there made the first collection a full one.

**Limits.** The heap below 4 GiB ends with the firmware's tables, and the DMA pool comes first. So a VM with 2 GiB in this mode has a heap of some
230 MiB (computed from the memory map) instead of about 1 GiB. That is enough for small programs, but the self-host disk runs out of heap. With
more memory the heap lies above 4 GiB, as always. Joining the region with the free memory after it would help, but the boot heap is there in such a VM.

**Alternative.** *Other addresses for static space and the arena:* both are constants in compiled code, and no address is free on every machine.
