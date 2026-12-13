# Operating-System Layer

This document specifies the part of the system that sits between the hardware
and the Lisp runtime: CPU and paging setup, interrupts and exceptions, the
scheduler, SMP, the device model, and the services Lisp code relies on. It
completes the boot story in BOOT.md (which ends at "hand off to Lisp", BOOT.md 10)
and uses the thread structures of THREADS.md and the collector of GC.md.

Design stance: **single address space, single privilege level.** All code runs
in ring 0 in one virtual address space (the arena plus the physmap, section 9). Safety comes from the Lisp type
system and the GC, not from hardware protection. There are no system calls,
no user/kernel split and no processes; isolation is by package, capability
objects and (optionally) separate heaps in later work. The one exception is
foreign programs (DECISIONS.md D85, proposed; section 15): each runs in ring 3
in an address space of its own and makes Linux system calls; Lisp never does. **Services are continuation-passing.** The OS interface (`OS-API`) consists
of "syscalls" that take explicit continuations, one per outcome: success is an
ordinary return and each error outcome is an alternative continuation chosen
by the caller (COMPILER.md 9). Device and filesystem errors in this document
are such outcomes.

**Everything is Lisp, down to the metal.**
There is no C, no foreign kernel and no separate assembler: the boot stub,
interrupt entry code, collector, context switch and drivers are all Lisp
source, compiled by this system's own compiler to x86-64 machine code. Where
instructions have no Lisp-level equivalent (`lgdt`, `iretq`, `rdmsr`, port I/O,
`lock cmpxchg`), code uses **VOPs/intrinsics** and the in-Lisp **assembler**
(section 1.1). The "kernel" is the *runtime core* (section 2), a set of Lisp
functions written in the restricted dialect `SYS-RAW` plus Lisp code in the
`OS` package.

Cross-references use the form `FILE.md N.M`.

---

## 1. Layers and Responsibilities

| Layer | Written in | Contents |
|-------|-----------|----------|
| L0 Boot stub | Lisp (`SYS-RAW`) with inline assembler forms, cross-compiled and linked into the boot image | BOOT.md phases 0-4 |
| L1 Runtime core | Lisp (`SYS-RAW`), in static+immobile space | interrupt entry stubs, allocator slow path, GC, context switch, IPI, spinlocks |
| L2 System Lisp | full Lisp, `SYS` and `OS` packages | scheduler policy, timers, device drivers, console, filesystem, networking |
| L3 User Lisp | Lisp | the REPL, applications |

Rule: **L1 never allocates in dynamic space and never takes a Lisp lock.** It
uses only static memory, the thread block, and raw spinlocks (section 7). L2 may
allocate but must observe the interrupt rules of section 5.

### 1.1 The `SYS-RAW` dialect and the in-Lisp assembler
The full specification is SYS-RAW.md; this section is an outline.

`SYS-RAW` is the subset of Lisp the compiler accepts for L0/L1. It exists
because the runtime core executes where the full runtime cannot be relied on
(no GC yet, no allocation, interrupts in flight, or inside the collector
itself). Rules, enforced by the compiler (compile-time errors):

- **No heap allocation:** no `cons`, no boxing of doubles/bignums, no closures
  that escape, no `&rest`. Values live in registers, on the control stack, or
  in static memory.
- **No dynamic binding, no non-local exit, no condition system, no generic
  dispatch.** Calls are to known functions only (static `fdefn`s are never
  redefined; calls use `call rel32` or `call [runtime_vector+n]`).
- **No GC-visible hidden state:** every live descriptor is either in a
  register/stack slot the conservative scan covers (GC.md 1, 9) or in static
  memory; there are no untagged pointers across a safepoint-free region
  *except* in `WITH-RAW-POINTERS` forms, where values are `(unsigned-byte 64)`
  or `SAP` types that the GC never treats as pointers.
- **Types are mandatory** for arguments and results of low-level functions
  (`(declaim (ftype ...))` + `(safety 0)` inside `SYS-RAW` forms).
- **Intrinsics** are compiler-known functions that emit one or a few
  instructions: `(sys:inb port)`, `(sys:outb port v)`, `(sys:rdmsr n)`,
  `(sys:wrmsr n v)`, `(sys:lgdt sap)`, `(sys:lidt sap)`, `(sys:invlpg a)`,
  `(sys:hlt)`, `(sys:cli)`, `(sys:sti)`, `(sys:pause)`, `(sys:rdtsc)`,
  `(sys:cpuid ...)`, `(sys:cmpxchg place old new)`, `(sys:xadd place n)`,
  `(sys:fence)`, `(sys:iretq)`, plus memory accessors `(sys:sap-ref-8/16/32/64 sap off)`
  and `(setf ...)` for MMIO and page tables.
- **Naked functions:** `(sys:define-naked name () asm-forms...)` emits a
  function without the standard prologue/epilogue, for interrupt stubs, the
  context switch and the thread trampoline.

The **assembler** is a Lisp library (`SYS-ASM`, which is LAP: LAP.md) that accepts s-expression
instruction forms (`(mov rax (rbx 8))`, `(lock cmpxchg (r13 #x30) rcx)`),
produces bytes and relocations in the same `.text` COFF sections the
compiler uses (COFF.md, FASL.md). The compiler's own code generator uses
the same library, so the runtime core and ordinary compiled code share
instruction encoders and calling conventions (REGISTERS.md).

### 1.2 Bootstrapping: building the first image
Because the system is its own implementation, the first image is produced
**off-system** (once), then the system rebuilds itself:

1. A host Common Lisp (any conforming implementation, e.g. SBCL) runs the
   *cross-compiler*: it loads the compiler, `SYS-ASM`, the object-layout
   constants (OBJECT-LAYOUT.md) and the cold-load sources.
2. It compiles all cold-load files (BOOT.md 8) into FASL/COFF objects for the
   target (FASL.md) and links the cold image, including the L0 stub and the
   `runtime_vector`.
3. The image is packaged as a PE/COFF boot file for the UEFI loader
   (SAVE-RESTORE.md 2, BOOT.md 2).
4. The target boots, runs the REPL, and compiles itself; the result is saved
   as a new core (SAVE-RESTORE.md). The host is not needed thereafter
   (*self-hosting*), but the cross-compiler path remains as the recovery route
   and for new-architecture ports.

Compile-time constants shared by host and target (offsets, tags, vector
indices) are generated from one Lisp source of truth, so the Markdown specs
and the code cannot drift apart; the `abi_hash` (README.md) is computed from
the same source.

---

## 2. Runtime Core

The runtime core is the small set of `SYS-RAW` Lisp functions (section 1.1)
that is part of every image. It is compiled into static and immobile space
(never moved or evicted) and is reached through the `runtime_vector`.

### 2.1 The runtime vector
`runtime_vector` is a table of 8-byte absolute entry addresses at the fixed
static-space address `RUNTIME_VECTOR_ADDR = STATIC_BASE + 0x1000`. Compiled
code calls entries by `call [abs32]` into the table, so entry points can move
between builds without recompiling callers. The table's *indices* are
`abi_hash` inputs (README.md). Entries:

| Entry | Purpose |
|-------|---------|
| `alloc_slow` | allocation region exhausted (GC.md 3.2) |
| `gc_entry` | start a collection (GC.md 9) |
| `int3_trap` | pseudo-atomic-interrupted trap (THREADS.md 6) |
| `switch_context` | save/restore thread state (section 6.2) |
| `ipi_stop`, `ipi_resched`, `ipi_tlb` | inter-processor interrupts (section 8) |
| `idt_stub[256]` | vector entry stubs (section 4.2) |
| `panic` | print message and register dump, halt all CPUs |
| `hal_ops` | HAL operations table (HAL.md 5.1) |

Hardware access goes through the HAL (HAL.md).
The core owns the **per-CPU block** (section 3), the IDT, the GDT/TSS, and the
local APIC / IOAPIC. Nothing else programs these.

---

## 3. CPUs and Per-CPU State

### 3.1 Bring-up
BOOT.md runs on the bootstrap processor (BSP). After phase 8 (BOOT.md 10) the
BSP enumerates application processors (APs) from the ACPI MADT, and starts
each with the INIT-SIPI-SIPI sequence at a trampoline page below 1 MiB that
the boot loader marked reserved (BOOT.md 3.2). Each AP:

1. loads the shared GDT and IDT and its own TSS (section 4.3);
2. enables the same CR0/CR4/EFER/MXCSR settings as the BSP (BOOT.md 7.4);
3. loads CR3 with the shared page table root (section 9);
4. sets R12 to the shared biased card table (REGISTERS.md 2), allocates an idle
   thread block (THREADS.md 2) and loads R13;
5. enters the scheduler (section 6) and reports itself online.

### 3.2 The per-CPU block
One 20 KiB block per CPU (a 4 KiB structure at offset 0 followed by its 16 KiB
interrupt stack), allocated from the boot heap (BOOT.md 7.1), array `cpu_table[ncpu]`.
The array, with the IDT after it, lies in the **entry area** (DECISIONS.md D85): one 2 MiB
page of boot heap mapped at `+ENTRY-AREA-BASE+` (PML4 slot 511, `#xFFFFFF8000000000`), which
every address space will share. GS base, `self`, each CPU's GDTR, TSS descriptor and IST1,
and the IDTR all use entry-area addresses; the page stays identity-mapped as well.

| Offset | Field | Notes |
|--------|-------|-------|
| 0x00 | `self` | address of this block (GS base points here) |
| 0x08 | `cpu_id` | dense 0..ncpu-1 |
| 0x10 | `apic_id` | |
| 0x18 | `current_thread` | thread-block address; the thread in R13 |
| 0x20 | `idle_thread` | |
| 0x28 | `run_queue_head` / 0x30 `run_queue_lock` | per-CPU run queue (section 6.3) |
| 0x38 | `irq_depth` | nesting count of external interrupts |
| 0x40 | `need_resched` | set by timer/IPI, tested on interrupt exit |
| 0x48 | `ticks` | local timer ticks |
| 0x50 | `ipi_pending` | bitmask of IPI reasons |
| 0x58 | `online` | |
| 0x60 | `slice_left` | ticks remaining in the running thread's time slice (6.4) |
| 0x68 | `irql` | emulated NT interrupt level, used only when NT drivers are enabled (WINDRV.md 6.2) |
| 0x1000 | interrupt stack (16 KiB; stack top is block offset 0x5000) | section 4.3 |

GS is used **only** to find this block (`mov rax, gs:[0]`). Ordinary Lisp code
never touches GS; R13 remains the thread base (REGISTERS.md 2). In interrupt
context R13 may be stale, so entry stubs always reload it from
`gs:[0x18]` (section 4.2).

---

## 4. Interrupts and Exceptions

### 4.1 Vector map

| Vectors | Use |
|---------|-----|
| 0-31 | CPU exceptions |
| 32-47 | legacy PIC range, **unused**; PICs are masked, IOAPIC is used |
| 48-239 | device IRQs, allocated dynamically (section 10.1) |
| 0xF0 | `VEC_IPI_STOP` (stop-the-world, GC.md 9.1) |
| 0xF1 | `VEC_IPI_RESCHED` |
| 0xF2 | `VEC_IPI_TLB` (only needed if page tables change after boot) |
| 0xF8 | `VEC_TIMER` (local APIC timer) |
| 0xFF | `VEC_SPURIOUS` |

### 4.2 Entry stubs
Every vector has a 16-byte stub that pushes a dummy error code (when the CPU
does not) and the vector number, then jumps to a common entry:

```
common_entry:
    ; from ring 0, no swapgs is needed: GS is always the per-CPU block
    ; (from ring 3, D85's entry-area stub has already done swapgs and
    ; switched to the kernel's CR3 and the thread's kernel stack)
    push all 15 GPRs                  ; builds a context frame (4.4)
    mov  r13, gs:[0x18]               ; thread of the interrupted code
    ; R12 is invariant across all threads and CPUs, left as is
    inc  qword gs:[0x38]              ; irq_depth
    mov  rdi, rsp                     ; frame pointer argument
    call [dispatch_table + vector*8]
    dec  qword gs:[0x38]
    (resched check, 6.4)
    pop all GPRs; add rsp,16; iretq
```

Because there is no ring transition, the CPU does not switch stacks unless
an IST entry is configured (4.3).

### 4.3 Stacks, GDT, TSS
- GDT: null, 64-bit code, data. TSS descriptor per CPU. Each CPU, the BSP
  included, loads the GDT and TSS of its own per-CPU block in the entry area
  (D85; implementation: `:cpu-tables-load`); the one IDT is in the entry area too.
  The GDT also holds ring 3's descriptors (D85): `#x28` null, user data `#x30`,
  user 64-bit code `#x38` (selectors `#x33` and `#x3B`, the order SYSRET needs).
- The IDT's gates point at entry stubs in the **entry text**, a block of kernel
  text that the entry area aliases (D85). From ring 3 the CPU pushes its frame
  on the CPU's 4 KiB entry stack (TSS.RSP0, in the entry area); the entry code
  does SWAPGS, loads the kernel's CR3 and moves the frame to the top of the
  thread's kernel stack. From either ring it then continues at the vector's
  stub in kernel text. The way back to ring 3 goes through the entry stack and
  the entry text again (thread's CR3, SWAPGS, IRETQ).
- Each CPU has a **16 KiB interrupt stack** in its per-CPU block, and the TSS
  `IST1` points to it. IDT entries for NMI, double fault, machine check and
  the **stack-overflow guard fault** (vector 14 with the fault address in a
  guard page) use IST1; so does `VEC_IPI_STOP`. All other vectors run on the
  interrupted thread's control stack (cheaper; and keeps the interrupted
  frame contiguous for the conservative stack scan, THREADS.md 5).
- Consequence: a thread's control stack must leave 4 KiB of headroom below
  the soft guard for interrupt frames. THREADS.md 5's soft guard is
  therefore sized `>= 8 KiB`.

### 4.4 Context frame
The frame pushed by `common_entry` has the layout of the saved context record
(THREADS.md 9) except that the fxsave area is *not* saved by default; it is
saved lazily only when the handler reschedules or calls `gc_entry`
(section 6.2). A handler that uses SSE/AVX must save/restore state itself;
the runtime core never does.

### 4.5 Exceptions delivered to Lisp
CPU faults raised by Lisp code are converted to conditions:

| Vector | Cause | Lisp condition |
|--------|-------|----------------|
| 0 | divide error | `division-by-zero` |
| 3 (`int3`) | pseudo-atomic-interrupted, or `int3` + byte code | see below |
| 6 | `ud2` + byte code | internal error, error code follows in code stream |
| 13 | general protection | `memory-fault-error` |
| 14 | page fault | guard-page handling (4.6) or `memory-fault-error` |
| 16/19 | x87 / SIMD FP | `floating-point-exception` subtypes by MXCSR flags |

Software traps encode their meaning in the byte after the trap
(`int3; .byte code`, `ud2; .byte code`). Codes: 0 = pseudo-atomic
interrupted (THREADS.md 6), 1 = allocation trap, 2 = breakpoint, 3 = single
step, 0x10+ = internal error with argument descriptors following in the code
stream. The handler reads the code from the faulting rip.

Delivery procedure: if the faulting thread is in Lisp code and interrupts are
enabled, the handler arranges for the thread to **call `OS::SIGNAL-HARDWARE-ERROR`**
as if called from the faulting instruction (push the return address, set
rip, preserve all registers in a context record reachable from the condition).
If the fault is inside the runtime core, the handler calls `panic`.

### 4.6 Guard pages
Page faults at addresses within a thread's guard pages (THREADS.md 5):
- control stack soft guard: unprotect it, set a "guard re-arm" flag, signal
  `control-stack-exhausted`; re-protect when the stack unwinds below the guard
  (checked at unwind-to-frame);
- control stack hard guard / binding / alien guards: `panic` for the hard
  guard, `binding-stack-exhausted` for the binding guard, kill-the-thread for
  alien overflow.
GC.md does **not** use page protection for write barriers (it uses the card
table), so page faults on heap addresses are always errors.

Implementation (D114, the guard-page audit; D115): each control stack has one
2 MiB unmapped guard below it; there is no binding or alien stack. The soft
guard is a limit checked in software at each compiled function's entry,
256 KiB above the stack's end: below it the function signals
`control-stack-exhausted` (a STORAGE-CONDITION) on the thread's own stack,
with the limit lowered to 32 KiB above the end while the handlers run, and an
unwind above the soft limit re-arms it; APPLY checks it before each argument it
pushes. Running out again ends the thread (thread 0 halts). The kernel's own
work on a thread's stack never reaches the guard: a first kernel-lock
acquisition within 16 KiB of the stack's end, or an interrupt within 20 KiB of
it, is an overflow taken before that work starts, and an interrupt cut short
is acknowledged.

---

## 5. Interrupt Discipline and the Garbage Collector

This section integrates interrupts with pseudo-atomic allocation
(THREADS.md 6) and stop-the-world (THREADS.md 7, GC.md 9.1).

### 5.1 Two classes of interrupt handler
1. **Raw handlers** (L1). Run on the interrupt context, may not allocate or
   take Lisp locks, may not run Lisp code. Used for: IPIs, timer tick
   accounting, acknowledging devices, waking threads. They manipulate only
   static memory and thread blocks.
2. **Deferred handlers** (L2). A raw handler queues a deferred work item
   (a record in static memory) and sets `PENDING_USER` in the target thread's
   `interrupt_flags` (THREADS.md 7). The Lisp thread runs the handler at its
   next *interrupt-safe point*: when it leaves pseudo-atomic or enables
   interrupts. Deferred handlers run in ordinary Lisp with all the usual
   rights (allocation, locks).

### 5.2 Interrupted pseudo-atomic sections
If a raw handler finds the interrupted thread inside pseudo-atomic
(`PA_ACTIVE` set in `[R13+0x30]`), it **must not** return into a path that
could start a GC or deferred handler. It sets `PA_INTERRUPTED`, records the
work, and returns. The `int3` at the end of the section (THREADS.md 6) then
traps into `int3_trap` code 0, which drains deferred work and, if needed,
starts a GC.

### 5.3 A raw handler never moves objects
Raw handlers may see descriptors in the saved frame. Since the GC runs only
with all other threads parked (GC.md 9.1) and a thread inside a raw handler is
not parked until the handler finishes, a collection cannot start while a raw
handler is mid-way. IPI_STOP is the one exception and is handled on the IST
stack: it saves the frame in the thread's context record (THREADS.md 9),
sets `PARKED`, and spins until released. The interrupted frame is then scanned
conservatively as usual.

### 5.4 Interrupts-disabled regions
`WITHOUT-INTERRUPTS` sets `INTERRUPTS_DISABLED` (THREADS.md 7). It affects only
deferred handlers and software interrupts such as `interrupt-thread`; hardware
IRQs are never masked by it (raw handlers must be safe any time). The CPU
interrupt flag (`rflags.IF`) is cleared only inside the runtime core, for
the shortest spans: spinlock acquisition (section 7), scheduler critical
sections and context switches.

### 5.5 Unwind-protect cleanups defer interrupts (D39)
A deferred handler or software interrupt runs Lisp that may make a non-local
exit. If it did so during an `unwind-protect` cleanup, the rest of the cleanup
would never run and its resources would leak. So every cleanup runs as if
inside `WITHOUT-INTERRUPTS`:

1. On entry to the cleanup, on both the normal and the unwinding path, the code
   saves `INTERRUPTS_DISABLED` and sets it.
2. Interrupts that arrive meanwhile are only queued: the raw handler sets
   `PENDING_USER` (5.1).
3. When the cleanup finishes, the saved state is restored. If that enables
   interrupts and `PENDING_USER` is set, the queued handlers run at once, an
   interrupt-safe point. On the unwinding path this happens before the unwind
   continues, so a handler's own exit replaces the unwind in progress, as an
   exit from the cleanup itself would (CLHS 5.2).
4. A cleanup that blocks (waits on a lock, a device, a timer) or runs for long
   reopens interrupts for that part with `WITH-LOCAL-INTERRUPTS`. Inside an
   explicit `WITHOUT-INTERRUPTS`, `ALLOW-WITH-INTERRUPTS` marks where that is
   permitted.

Code that claims a resource does so with interrupts deferred and the
`unwind-protect` already established, so no interrupt can fall between the
claim and the protection:

```lisp
(without-interrupts
  (unwind-protect
       (progn (claim-resource)
              (with-local-interrupts (use-resource)))
    (release-resource)))
```

Raw handlers, IPIs (including IPI_STOP for a collection) and the CPU interrupt
flag are unaffected (5.4): a cleanup can still be parked for a GC.

---

## 6. Scheduling

### 6.1 Model
Preemptive, priority-based, per-CPU run queues with work stealing. A
**kernel thread** is exactly a Lisp thread (THREADS.md 2): there is no
separate schedulable entity. Number of threads is limited by memory only.

Priorities 0 (idle) .. 31; default 16; real-time 24-31 (strict priority);
levels 1-23 use round-robin time slices of 10 ms (`TIMESLICE_TICKS`). A
thread's state (THREADS.md 10) maps to scheduler classes:

| THREADS.md state | Scheduler meaning |
|---|---|
| NEW | not yet runnable |
| RUNNING | on a run queue or executing (ready/running distinguished by `current_thread`) |
| BLOCKED | on a wait queue (6.5) |
| FOREIGN | executing outside Lisp; treated as parked for GC |
| EXITING / DEAD | not schedulable |

### 6.2 Context switch (`switch_context(old, new)`)
Runs with `IF=0` and the CPU's run-queue lock held.

1. Save callee-visible state of `old`: all GPRs except R12/R13, rflags, rsp,
   return rip, into its context record (THREADS.md 9); mark `valid`. Save
   fxsave state if the thread has used SSE since its last switch
   (lazy: CR0.TS plus the `#NM` trap on first use; a thread's `fpu_owner`
   bit is in `interrupt_flags` bit 8, reserved here).
2. Store `old.state` as appropriate.
3. Set `gs:[0x18] = new`; load R13 = `new`.
4. Load `new`'s registers, rsp and rip; resume.

R12 is **not** switched (shared card table). The saved context's `valid` flag
is cleared when a thread is running, so the GC never scans stale registers.
A thread that has never run has a synthetic context whose rip is
`thread_trampoline` (THREADS.md 10.1).

### 6.3 Run queues
Per-CPU array of 32 FIFO lists plus a 32-bit bitmap (`bsr` finds the highest
ready priority). Enqueue targets the thread's last CPU (affinity) unless it
is idle-stealable. An idle CPU executes `hlt` after checking its queue; it
steals from the busiest CPU's lowest-priority non-running entries.
The run-queue lock is a raw spinlock (section 7).

### 6.4 Preemption and resched
The local APIC timer (`VEC_TIMER`) fires every `TICK_US = 1000` us (periodic,
calibrated against the HPET or PM timer at boot). Its raw handler
decrements the running thread's slice and sets `need_resched` when it expires.
On exit from *any* interrupt where `irq_depth` becomes 0 and `need_resched`
is set and the thread is not inside pseudo-atomic and not in a runtime-core
critical section, `common_entry` calls the scheduler to switch. A thread
inside pseudo-atomic is never preempted: the section is short and the flag
is re-checked at the `int3`/exit test.

### 6.5 Blocking and waiting
Wait queues are lists of thread blocks threaded through a reserved field in the
Lisp `thread` instance (`waiting-for`, THREADS.md 11). Operations:

- `block(thread, queue)` - enqueue, state = BLOCKED, switch away;
- `wake(thread)` - remove from queue, state = RUNNING, enqueue on a run queue,
  send `VEC_IPI_RESCHED` if its target CPU is idle or lower priority.

Mutexes, condition variables, semaphores and timers are built in Lisp
(L2) on `block`/`wake`. Spinning is allowed only in raw (L1) code.

### 6.6 Timers
A global min-heap of `(deadline_ticks, thread-or-callback)` kept in static
memory (fixed capacity 4096 entries, grows by remapping a larger static block
in a later revision). The BSP timer handler advances `now_ticks` and wakes
due entries via deferred handlers. `SLEEP` and timeouts on every blocking
operation use this.

### 6.7 Idle and power
Idle threads run `hlt` with interrupts enabled; MONITOR/MWAIT where available.
No dynamic tick (tickless) in the initial design.

---

## 7. Locks

| Lock | Where | Rules |
|------|-------|-------|
| raw spinlock | L1 | test-and-test-and-set on a 64-bit word; acquire with `IF=0`; never held across allocation, never nested out of the order below |
| Lisp mutex | L2 | built on `block`/`wake` (6.5); holder is a thread |
| allocation locks | GC.md 3.1 | region refill, immobile allocation |
| thread-list lock | THREADS.md 8 | held by the GC during the stop |

**Global lock order** (outer to inner): thread-list lock, immobile-space lock,
page-table/free-page lock (GC.md 3.1), run-queue locks in CPU-id order,
timer-heap lock, device locks. A thread requesting a lower-order lock while
holding a higher one is a bug; debug builds check with a per-CPU held-lock
bitmap.

A thread blocked on a Lisp mutex is BLOCKED and therefore GC-parkable.
A thread spinning on a raw spinlock polls `interrupt_flags.STOP_REQUESTED`
every iteration, with `IF=1` between attempts only if it holds no other raw
lock; otherwise the IPI is delivered at the next window when `IF` is set
(raw critical sections are bounded to `< 20 us` so stop latency is bounded).

---

## 8. Inter-Processor Interrupts

| Vector | Sender | Action on target |
|--------|--------|------------------|
| `IPI_STOP` | GC initiator (GC.md 9.1) | save frame into context record, set PARKED, spin until `gc_inhibit`/`STOP_REQUESTED` clear, `iretq` |
| `IPI_RESCHED` | `wake` | set `need_resched` |
| `IPI_TLB` | region changes (D70) | reload CR3, record the TLB generation; sent again until every online CPU has it (a CPU spinning for the kernel lock catches up there) |

Delivery: fixed mode, physical destination, edge. `IPI_STOP` is broadcast
to all-but-self, then the initiator waits (bounded spin, then panic after
`STOP_TIMEOUT = 2 s`) until every non-FOREIGN thread has `PARKED` set.
Threads that are BLOCKED or FOREIGN need no IPI: the initiator marks them
parked directly under the thread-list lock. NMI is never used for IPIs.

---

## 9. Paging

- **Physmap**: all physical RAM seen at boot is mapped linearly at
  `PHYS_MAP_BASE` (`0x0000_2000_0000_0000`), so physical address `p` is the
  virtual address `PHYS_MAP_BASE + p` (D33). It uses 2 MiB pages (1 GiB where
  available), writable, supervisor-only, NX. Physical is **not** virtual: the
  Lisp arena (BOOT.md 3.3, 4.1) is a separate mapping of scattered blocks at
  `ARENA_BASE`, and all non-arena kernel memory (boot heap, thread areas,
  DMA pool, NT pool) is reached through the physmap. MMIO is mapped
  separately (section below). The kernel keeps a small identity mapping only for the first 1 MiB
  (trampoline) and the UEFI runtime-services regions (HAL.md 4.4); the
  loader's broader identity map is dropped when the kernel's CR3 is loaded
  (BOOT.md 3.3).
- **Region window** (9.1, D70): `REGION_BASE` (`0x0000_1000_0000_0000`,
  PML4 slot 32, 512 GiB) holds memory regions in 4 KiB pages: zeroed frames
  of the boot heap or given physical memory, each page readable, writable,
  executable (XD otherwise, when the CPU has NX) or not present, and
  optionally uncached. Changing or removing a present entry ends with a
  synchronous `IPI_TLB` shootdown before the frame is reused. A page fault
  in the window outside kernel text calls a Lisp handler on the faulting
  thread's stack, and the access runs again when it returns (D73): regions
  can be populated on demand, by a pager; an unanswered fault is a
  `memory-fault-error`.
- Code placement in immobile space is RWX during load and not remapped. A
  later hardening step may map immobile code R-X and use a temporary writable
  alias for the loader; this does not change any addresses in the specification.
  Built (D107, D108): static space and the arena, which never hold code, are
  no-execute; code linked at run time is read-only and executable in pages at
  the top of the DMA pool, written through a writable no-execute alias at
  `+code-alias-base+` (PML4 slot 33), and CR0.WP is set. The genesis unit in the
  boot heap and the boot heap's stacks are still writable and executable.
- Guard pages (THREADS.md 5) are 4 KiB not-present mappings inside the 2 MiB
  physmap pages: the map splits that 2 MiB region into 512 4 KiB entries on
  first guard creation.
- Framebuffer and device MMIO are mapped uncached (PAT/MTRR) at their
  physical addresses; the map is extended after boot from ACPI/PCI discovery.
- The page tables themselves live in boot-heap memory (BOOT.md 7.1) that is
  excluded from the GC arena and from save images (SAVE-RESTORE.md 3.5).
  The tables are rebuilt on restore.

---

## 10. Devices

### 10.1 Interrupt routing
- Local APIC in x2APIC mode where supported, xAPIC otherwise.
- IOAPIC pins from ACPI MADT. A device registers `(gsi, handler)` with
  `OS::ALLOCATE-VECTOR`, receiving a free vector in 48-239, routed to a
  chosen CPU (default: round-robin).
- MSI/MSI-X is preferred for PCI devices; the vector is allocated the same way.

### 10.2 Driver model
A driver is a Lisp object of class `OS::DEVICE-DRIVER` with methods
`PROBE`, `ATTACH`, `DETACH`, `INTERRUPT` (raw), `DEFERRED-INTERRUPT` (L2).
Raw handlers must be written in `SYS-RAW` (section 1.1; the compiler rejects
allocation, generic dispatch and special variable binding). They only acknowledge
the device, move data into a **preallocated static ring buffer**, and call
`wake`.

Buses enumerated at boot: ACPI tables, PCI/PCIe (ECAM from MCFG), USB (xHCI
later). Device objects are ordinary instances; a device's MMIO window
and DMA buffers are **never in the moving arena**:

- DMA buffers are allocated from an *unmovable*, **physically contiguous**
  block outside the arena (a `dma-pool` carved from raw memory by the boot
  heap, sized by `--dma-pool-size`, BOOT.md 12, default 16 MiB, with a
  sub-pool below 4 GiB) and reached through the physmap; they are raw
  (unboxed) memory;
- Objects handed to hardware by address must be pinned or in static/immobile
  space. A moving-GC object is never given to a device.

### 10.3 Minimum device set for a bootable system
The drivers are specified in DRIVERS.md.
1. Serial console (16550/UART), polled and interrupt-driven.
2. UEFI GOP framebuffer text/graphics console (mapped from boot info).
3. PS/2 and USB HID keyboard/mouse.
4. Block storage: NVMe first, then AHCI/SATA, then virtio-blk (for VMs).
5. Network: virtio-net, then e1000-class NICs.
6. RTC/HPET/ACPI PM timer for time.

### 10.4 Console
`*TERMINAL-IO*` is bound at boot to a console stream over serial +
framebuffer. Console output from raw handlers and `panic` uses a
static-memory emergency printer that writes directly to the UART and
framebuffer without allocating.

---

## 11. Storage and Filesystem

- **Block layer:** `OS::BLOCK-DEVICE` with `READ-BLOCKS`, `WRITE-BLOCKS`,
  `FLUSH`; 4 KiB logical blocks; asynchronous completions wake waiting threads.
- **Filesystem:** a simple log-structured, copy-on-write filesystem
  (`LFS`, specified in LFS.md), with a single-writer superblock and checksummed extents; plus
  read-only FAT32 for the boot volume (UEFI System Partition) so the
  cold-load FASLs (BOOT.md 8) and saved cores (SAVE-RESTORE.md) can be read
  without LFS; plus read-write FAT32 for a data volume on a second disk that
  Windows also reads and writes when the VM is off (DATA-DISK.md). The
  read-only boot-volume FAT32 is the same driver mounted read-only.
- **Pathnames:** the standard Common Lisp pathname protocol on top.
- **Saved images:** a core is a PE/COFF file on the boot volume
  (SAVE-RESTORE.md 2); the boot loader loads and starts it exactly as in
  BOOT.md 2 or SAVE-RESTORE.md 4.

---

## 12. Networking
Out of scope for the first milestone. Interface contract: `OS::NETWORK-DEVICE`
(`SEND-FRAME`, receive ring), a Lisp TCP/IP stack in L2, per-socket
streams. Receive rings are static; packet buffers come from the DMA pool.

---

## 13. Time

- `*now*`-style monotonic time = TSC calibrated against HPET at boot
  (invariant TSC required; fallback is HPET reads).
- `GET-INTERNAL-REAL-TIME` returns microseconds since boot.
- Wall-clock time from the RTC, adjusted by network time if available; stored
  as a universal time offset in a static variable.
- Saved images reset monotonic time on restore (SAVE-RESTORE.md 4.8).

---

## 14. Panic and Debugging

`panic(msg)`:
1. disable interrupts on this CPU; broadcast an NMI to halt others;
2. print message, vector, error code, registers, backtrace (frame-pointer walk
   on the control stack, symbolising rip via the code objects' debug info) to
   the emergency console;
3. halt.

A built-in **monitor** (entered by a console key or on panic if configured)
offers memory dump, thread list, run-queue state and a reboot command, using
only static memory and the emergency printer. Lisp-level debugging
(`*DEBUGGER-HOOK*`, backtraces, inspect) is L3 and built on condition
signalling (section 4.5).

---

## 15. Security Model and Non-Goals

- Lisp has no process isolation or user mode: all Lisp code, the runtime and
  drivers share one address space in ring 0. Trust boundary = the image.
- Foreign programs (DECISIONS.md D85, proposed) are the one exception:
  statically linked x86-64 Linux ELF executables, each in ring 3 with an
  address space of its own, entering the kernel only through Linux system
  calls. The kernel never dereferences their addresses, and their memory
  never holds a reference into the Lisp heap.
- No ASLR (addresses are fixed by the layout constants, and foreign programs
  load at their `ET_EXEC` addresses).
- Loaded Windows driver binaries (WINDRV.md) are fully trusted ring-0 code.
- Untrusted Lisp code execution is a non-goal for this revision; the type
  safety of compiled Lisp plus a safe compiler policy is the only protection.
  Untrusted foreign programs are confined by paging and ring 3 (D85).
- Fault containment: a fault in one thread terminates or signals only that
  thread unless the fault is in the runtime core; a fault in a foreign
  program ends its process (D85).

---

## 16. Boot-to-Running Timeline

1. BOOT.md phases 0-8: the cold image is up on the BSP; Lisp `main` runs.
2. Lisp `OS::INIT`: parse ACPI, program APIC/IOAPIC/timer, install IDT
   dispatch table entries for devices (section 4).
3. Bring up APs (section 3.1).
4. Enumerate PCI, attach drivers, mount the boot volume.
5. Run the init file and start the REPL thread on the console.

---

## 17. Constants

| Name | Value |
|------|-------|
| `TICK_US` | 1000 |
| `TIMESLICE_TICKS` | 10 |
| priorities | 0..31 (default 16) |
| `VEC_TIMER` / `VEC_IPI_STOP` / `VEC_IPI_RESCHED` / `VEC_IPI_TLB` / `VEC_SPURIOUS` | 0xF8 / 0xF0 / 0xF1 / 0xF2 / 0xFF |
| per-CPU block | 20 KiB: 4 KiB structure + 16 KiB interrupt stack |
| `STOP_TIMEOUT` | 2 s |
| `--dma-pool-size`, `DMA_POOL_BYTES` | 16 MiB (default) |
| timer heap capacity | 4096 |

---

## 18. Cross-References

- BOOT.md 2-3: entry state and memory map; this document continues from 10.
- THREADS.md 2-11: thread block, stacks, pseudo-atomic, interrupt flags, context, states.
- GC.md 3.1, 9.1: allocation locks and stop-the-world.
- REGISTERS.md 2: register assignments (R12, R13; GS reserved for the per-CPU block).
- SAVE-RESTORE.md 3.5, 4: what is excluded from images and how the OS state is re-initialized.
