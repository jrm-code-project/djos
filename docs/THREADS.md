# Thread Objects: Layout and Lifecycle

This document specifies the **thread structure** (the native per-thread block
addressed by R13), the **Lisp `thread` instance** that represents it to Lisp
code, the per-thread stacks, the saved-context record, and the thread
lifecycle. It is the authoritative source for every thread-structure field
offset; those offsets are baked into compiled code and are therefore inputs to
`abi_hash` (README.md "Compatibility hashes").

Related documents:

- REGISTERS.md 1, 2, 2.1, 6, 7: R13 = thread base, pseudo-atomic, catch/unwind
  chains, dynamic binding.
- OBJECT-LAYOUT.md 6, 7: instances, symbols, the TLS index in the symbol header.
- GC.md 3.1, 6.1, 6.2, 9.1: allocation regions, roots, conservative scanning,
  stop-the-world.
- BOOT.md 7: construction of thread 0.
- SAVE-RESTORE.md 3.5, 4.5: threads are not saved; thread 0 is rebuilt.
- COFF.md 5.4: `tls_index` in NAME-EXTENSION; COFF.md 6.2 thread templates.

## 1. Overview

A running thread has three representations:

| Representation | Where | Moves? | Reached by |
|----------------|-------|--------|------------|
| **Thread block** (native): fixed header + TLS area | boot heap / thread-area pool, **outside the arena** | never | R13 |
| **Stacks**: control, binding, alien | thread-area pool, outside the arena | never | header fields, RSP |
| **Lisp thread object**: an instance of layout `thread` | dynamic space | yes (ordinary object) | header field `lisp_thread`; Lisp references |

The native block is never seen by the GC as an object. The GC finds the Lisp
object and all TLS values through the **thread list** (section 8) and treats
them as roots (GC.md 6.1 step 3).

## 2. The Thread Block

The block is a single contiguous, **page-aligned**, 32 KiB (`THREAD_BLOCK_BYTES`)
region. R13 points at its first byte.

```
R13 + 0x000 .. 0x12F   fixed header (section 3)
R13 + 0x180 .. 0x77FF  TLS area (section 4): 3792 eight-byte slots
R13 + 0x7800 .. 0x7FFF values buffer: 256 eight-byte slots (D45)
```

The **values buffer** holds the values of a multiple-value return beyond what fits in
registers (`MULTIPLE-VALUES-LIMIT` is 256). Its words are descriptors only while a
multiple-value transfer is in flight. D135 saves them on the scanned stack during a callback.

Because R13-relative displacements are below 32 KiB, every header field and
TLS slot is reachable with a `disp32`; the hot fields (offsets below `0x80`)
fit a `disp8`.

## 3. Fixed Header

All fields are 8 bytes, little-endian, at the offsets shown. "Raw" fields are
never scanned by the GC; "desc" fields are tagged descriptors scanned as roots.

```c
struct thread {                      /* offsets from R13 */
  /* hot fields: reachable with disp8 */
  uint64_t cons_free;                /* 0x00 raw: cons region free pointer          */
  uint64_t cons_end;                 /* 0x08 raw: cons region end                   */
  uint64_t boxed_free;               /* 0x10 raw: boxed region free pointer         */
  uint64_t boxed_end;                /* 0x18 raw: boxed region end                  */
  uint64_t unboxed_free;             /* 0x20 raw: unboxed region free pointer       */
  uint64_t unboxed_end;              /* 0x28 raw: unboxed region end                */
  uint64_t preemption_pending;       /* 0x30 raw: deferred switch or stop */
  uint64_t binding_sp;               /* 0x38 raw: binding stack pointer (grows up)  */
  uint64_t self;                     /* 0x40 raw: address of this block == R13      */
  uint64_t lisp_thread;              /* 0x48 desc: the Lisp `thread` instance or NIL*/
  uint64_t catch_block;              /* 0x50 raw: head of catch-block chain (stack) */
  uint64_t unwind_block;             /* 0x58 raw: head of unwind-protect chain      */
  uint64_t interrupt_flags;          /* 0x60 raw: STOP_REQUESTED etc. (section 7)   */
  uint64_t gc_inhibit;               /* 0x68 raw: nesting count; GC deferred if > 0 */
  uint64_t reserved_hot[2];          /* 0x70..0x7F, must be 0                       */
  /* cold fields */
  uint64_t cons_start;               /* 0x80 raw: region start (for bytes_used)     */
  uint64_t boxed_start;              /* 0x88 raw                                    */
  uint64_t unboxed_start;            /* 0x90 raw                                    */
  uint64_t control_stack_low;        /* 0x98 raw: lowest usable address             */
  uint64_t control_stack_high;       /* 0xA0 raw: one past the highest address      */
  uint64_t control_stack_guard;      /* 0xA8 raw: address of the soft guard page    */
  uint64_t binding_stack_start;      /* 0xB0 raw                                    */
  uint64_t binding_stack_end;        /* 0xB8 raw: address of guard page             */
  uint64_t alien_sp;                 /* 0xC0 raw: alien stack pointer (grows down)  */
  uint64_t alien_stack_low;          /* 0xC8 raw                                    */
  uint64_t alien_stack_high;         /* 0xD0 raw                                    */
  uint64_t foreign_sp;               /* 0xD8 raw: RSP at last foreign call-out, else 0 */
  uint64_t saved_context;            /* 0xE0 raw: pointer to the context record (section 9), or 0 */
  uint32_t thread_id;                /* 0xE8 raw: unique, never reused while any reference may exist */
  uint32_t state;                    /* 0xEC raw: lifecycle state (section 10)      */
  uint64_t next_thread;              /* 0xF0 raw: thread-list link (section 8)      */
  uint64_t prev_thread;              /* 0xF8 raw                                    */
  uint64_t pseudo_atomic_depth;      /* 0x100 raw: nesting count */
  uint64_t interrupt_pending;        /* 0x108 raw: 0 or 1 */
  lispobj  interrupt_queue;          /* 0x110 precise root: FIFO of thunks or NIL */
  uint64_t interrupted_state;        /* 0x118 raw: last wait interrupted (0 or 1) */
  uint32_t interrupt_mask;           /* 0x120 raw: deferred delivery depth */
  uint32_t reserved;                 /* 0x124 padding */
  uint64_t interrupt_rip;            /* 0x128 raw: interrupted PC until stub entry */
  uint64_t step_state;               /* 0x130 raw: single stepping (D196): 0 off, 1 over, 2 into calls */
  uint64_t step_return;              /* 0x138 raw: where a call run without stopping returns */
  uint64_t step_frame;               /* 0x140 raw: that call's caller's RBP */
  uint64_t step_last_rip;            /* 0x148 raw: before the last instruction */
  uint64_t step_last_rsp;            /* 0x150 raw: likewise */
  uint64_t step_rip;                 /* 0x158 raw: where a stopped thread resumes */
  uint64_t step_skip;                /* 0x160 raw: the instruction there has not run yet */
  uint64_t step_called;              /* 0x168 raw: a call led to this stop */
  uint64_t step_trampoline;          /* 0x170 raw: address of the kernel's :step-return */
  uint64_t reserved2;                /* 0x178 raw: padding */
};                                   /* sizeof == 0x180 */
```

Rules:

1. **Hot fields come first** so allocation pointers need only `disp8`.
2. `cons_*`, `boxed_*` and `unboxed_*` are the three allocation regions of
   GC.md 3.1. Region fields are `(free, end)` for the fast path and `start`
   for closing the region. There is **no code region**: code and all other
   immobile objects are allocated under the global immobile-space lock
   (GC.md 6.9), never inline. (This corrects the four-region wording of the
   earlier GC.md 3.1.)
3. An empty region has `free == end == start == 0`; the first allocation takes
   the slow path (BOOT.md 7.2).
4. `self` lets runtime code recover the block address from any register copy.
5. The collector visits `lisp_thread` and `interrupt_queue` precisely, including
   on the running thread. All other header fields are raw.
6. Adding, moving or resizing a field changes `abi_hash`.

## 4. The TLS Area

Bytes `0x180 .. 0x77FF` of the block are **thread-local symbol value cells**.

- A **TLS index** is the *byte offset from R13* of a cell: a multiple of 8 in
  `[0x180, 0x77F8]`. It is stored in the high 32 bits of the symbol header
  (OBJECT-LAYOUT.md 7; mirrored by COFF.md 5.4 `tls_index`). Index 0 means "no
  index assigned".
- Reading special variable `S`: `mov rax,[R13 + idx]; cmp rax,NO_TLS_VALUE;
  jne done; mov rax,[S.value]`.
- Every cell of a new thread is initialised to the immediate
  `no-tls-value` marker (not zero), meaning "not bound in this thread".
- Indexes are **global**: the same index addresses the symbol's cell in every
  thread. They are handed out from a process-wide allocator (bump counter plus
  free list) under the TLS lock the first time a symbol is dynamically bound
  or declared thread-local. The allocator is part of the static runtime state
  and is saved in cores (SAVE-RESTORE.md 3.6 item 8).
- When the immobile sweep (GC.md 6.9) frees a symbol that has an index, the
  index returns to the free list; before it is reused, every live thread's
  cell for that index is reset to `no-tls-value`.
- **Exhaustion**: after 3792 indexes are in use, binding a new symbol signals
  `tls-exhausted`. `THREAD_BLOCK_BYTES` and hence the capacity are a build
  parameter; changing it changes `abi_hash` and the core's recorded TLS size.
- The whole TLS area is scanned **precisely** as tagged words (every cell is
  either `no-tls-value` or a descriptor).

### 4.1 Thread templates

COFF.md 6.2 thread templates (`THREAD-LOCAL-TEMPLATE`) name symbols whose cells
get a non-default initial value in every new thread (for example
`*standard-output*` bound to a per-thread stream). Thread creation copies the
template values into the new block after filling it with `no-tls-value`.

## 5. Stacks

Each thread owns three stacks allocated from the thread-area pool (outside the
arena), each bracketed by unmapped **guard pages** (BOOT.md 7.3).

| Stack | Default | Growth | Contents | GC treatment |
|-------|---------|--------|----------|--------------|
| Control | 16 MiB for thread 0, 4 MiB otherwise | down | frames, return addresses, spills, DX objects, catch/unwind blocks | **conservative**, from the saved RSP to `control_stack_high` (GC.md 6.2) |
| Binding | 1 MiB | **up** | 16-byte `(old value, TLS index)` pairs (REGISTERS.md 7) | **precise**: the old-value word is a descriptor; the index word is raw and skipped |
| Alien | 1 MiB | down | foreign-call temporaries | not scanned |

Two guard pages per control stack: a **soft guard** (`control_stack_guard`,
triggers a catchable `stack-exhausted` condition once, then is re-armed when
the stack unwinds below the return guard) and a **hard guard** beyond it
(fatal). The binding stack has one guard page at `binding_stack_end`.

When a thread is inside a foreign call, `foreign_sp` holds the RSP at call-out
so the GC scans the control stack from there; it is 0 while executing Lisp
(the saved context supplies RSP instead, section 9).

## 6. Pseudo-Atomic State

CLC brackets allocation, initialization, store/card updates and Lisp kernel-lock
sections with a thread-local nesting count. Only the owner writes the count.

```
add  qword [R13+0x100], 1
...bump pointer, initialise header and slots...
sub  qword [R13+0x100], 1
jnz  done
cmp  qword [R13+0x30], 0
jne  slow
cmp  qword [R13+0x108], 0
je   done
slow: call GENERIC-PA-YIELD
done:
```

The slow path services a deferred stop or switch first. If delivery is
permitted, it enters `:interrupt-trampoline` with the CALL return address
already on the stack, without waiting for another tick. The timer/IPI path
instead redirects RIP to `:interrupt-entry`, which pushes the saved PC first.

## 7. Interrupt and Stop-the-World State

The kernel lock serializes FIFO updates and block reuse. The dispatcher
removes one thunk and rearms the flag for the rest before calling it outside
the lock, with delivery masked. A blocked unmasked target becomes runnable;
the scheduler sets `interrupted_state` and `wait-word` dispatches on return.
The next wait resets that word. A wait must still recheck its predicate.

Protocol (extends GC.md 9.1):

1. The initiator sets `STOP_REQUESTED` in every other thread's block, then
   sends an IPI to every CPU currently running a Lisp thread. Threads that are
   not running (descheduled or blocked in the OS) are handled in step 4.
2. The IPI handler runs on the per-CPU interrupt stack and writes the
   interrupted context into the running thread's context record (section 9)
   and sets `valid`.
3. If the depth is nonzero, the handler sets `preemption_pending` and resumes the
   thread; it parks at PA exit (section 6). Otherwise the handler marks the
   thread `PARKED` and the CPU idles until the collector resumes it.
4. A thread that is **not running** (descheduled, blocked, or in a foreign
   call with `foreign_sp != 0`) is treated as parked as soon as its context
   record is current; descheduling always saves the context (section 9), and a
   thread blocked in foreign code is parked by definition because it cannot
   touch the heap without first returning through a trampoline that checks
   `STOP_REQUESTED`.
5. When every thread is `PARKED`, the collector runs; it then clears
   `STOP_REQUESTED` and `PARKED` and releases the CPUs.

`gc_inhibit > 0` defers *starting* a collection requested by this thread; it
does not prevent a stop request from another thread, since a parked thread
cannot mutate the heap.

## 8. The Thread List

All live thread blocks form a doubly linked list through `next_thread` and
`prev_thread`, headed by the static runtime variable `all_threads`, protected
by the **thread-list lock**. The GC takes this lock (after the GC lock) before
stopping the world and holds it until resume, so the list is stable while
roots are scanned.

For each thread in the list the collector treats as roots:

1. the TLS area (precisely);
2. the binding stack from `binding_stack_start` to `binding_sp` (precisely,
   old-value words only);
3. the control stack, conservatively, from the saved RSP (or `foreign_sp`)
   to `control_stack_high` (GC.md 6.2);
4. the saved context registers, conservatively (GC.md 6.6 item 7);
5. `lisp_thread` (precisely), so the Lisp object stays alive while the thread
   runs;
6. the catch and unwind block chains are on the control stack and are covered
   by item 3.

Allocation regions are closed for every thread before collection (GC.md 9.2).

## 9. Saved Context Record

When a thread is interrupted or descheduled its machine state is stored in a
**context record**. Each thread has one, allocated beside its stacks (not in
the 32 KiB block) and pointed to by `saved_context`.

```c
struct context {           /* 16-byte aligned */
  uint64_t rax, rcx, rdx, rbx, rsp, rbp, rsi, rdi;   /* 0x00..0x3F */
  uint64_t r8, r9, r10, r11, r12, r13, r14, r15;     /* 0x40..0x7F */
  uint64_t rip;                                      /* 0x80 */
  uint64_t rflags;                                   /* 0x88 */
  uint64_t valid;                                    /* 0x90 nonzero iff the record is current */
  uint64_t reserved;                                 /* 0x98 */
  uint8_t  fxsave[512];                              /* 0xA0 FXSAVE/XSAVE area, 64-byte aligned in the pool */
};
```

The GC scans `rax..r15` (except `rsp`, which delimits the control stack scan,
and `r12`/`r13`, which are not heap words) and `rip` (a potential return
address into immobile code, which marks its component, GC.md 6.9). XMM state is
not scanned: Lisp never keeps descriptors in SSE registers across an
interruptible point.

## 10. Lifecycle

States (`state`):

| Value | Name | Meaning |
|-------|------|---------|
| 0 | `NEW` | block allocated and initialised, not yet started |
| 1 | `RUNNING` | executing Lisp (or runnable) |
| 2 | `FOREIGN` | in a foreign call-out (`foreign_sp != 0`); counts as parked for GC |
| 3 | `BLOCKED` | waiting on a Lisp-level lock/condition; context saved |
| 4 | `EXITING` | unwinding and releasing resources |
| 5 | `DEAD` | block returned to the pool; the Lisp object holds the result |

### 10.1 Creation

1. Take the thread-list lock. Allocate a block, three stacks with guard pages,
   and a context record from the thread-area pool; if the pool is empty, fail
   with `thread-resource-exhausted`.
2. Zero the header; set `self`, `thread_id`, stack bounds, `binding_sp =
   binding_stack_start`, `alien_sp = alien_stack_high`, regions empty,
   `catch_block = unwind_block = 0`, `state = NEW`.
3. Fill the TLS area with `no-tls-value`, then apply thread templates (4.1).
4. Allocate the Lisp `thread` instance (in dynamic space; this may GC) and
   store its descriptor in `lisp_thread` **before** linking the block into the
   thread list, so the GC never sees a half-initialised thread.
5. Link into `all_threads`, set `state = RUNNING`, schedule: the first
   instruction run loads `R12 = card_table_r12`, `R13 = block`, `RSP =
   control_stack_high - 16`, with a sentinel return address that calls the
   thread-exit stub (BOOT.md 7.4 shows the same register setup for thread 0).

### 10.2 Exit

1. Unwind: run `unwind-protect` cleanups (with interrupts deferred, OS.md 5.5), pop the binding stack to
   `binding_stack_start` (restoring TLS cells), release locks held by the
   thread.
2. Store the thread's result in its Lisp object and mark it finished.
3. Take the thread-list lock; unlink; set `state = DEAD`; close the allocation
   regions; return block, stacks and context to the pool. The pool zeroes the
   header and invalidates `thread_id`.
4. Drop `lisp_thread` (set to 0) so the Lisp object is collectible once the
   program drops its references.

### 10.3 Context switching

The scheduler (OS layer) switching threads on one CPU saves the full context
into the outgoing thread's record, sets `valid`, and loads the incoming
thread's registers, including `R13 = incoming block`. R12 is identical for all
threads. A newly created thread's `valid` is 0 until it first runs.

## 11. The Lisp `thread` Instance

The Lisp-visible object is an ordinary instance (OBJECT-LAYOUT.md 6) with
layout `thread`:

| Slot | Type | Meaning |
|------|------|---------|
| 0 | raw `(unsigned-byte 64)` | address of the thread block (raw; a stale value is detected via `thread_id`) |
| 1 | raw `(unsigned-byte 32)` | `thread_id` (matches the block while alive) |
| 2 | tagged | `name` (string or NIL) |
| 3 | tagged | `function` (the thread's entry function) |
| 4 | tagged | `result` (list of values, or a condition if it terminated abnormally) |
| 5 | tagged | `interruptions` (queue of pending user interruptions) |
| 6 | tagged | `waiting-for` (lock/condition currently blocked on, or NIL) |

The layout bitmap marks slots 0 and 1 raw. Because the object may move, native
code never caches its address; it reads `lisp_thread` from the block each time.
A `thread` instance whose `thread_id` no longer matches its block's is *dead*.

## 12. Saving and Restoring

- Thread blocks, stacks, context records and the Lisp objects of *other*
  threads are not saved (SAVE-RESTORE.md 3.5). The saving thread must be the
  only running thread (`save-error` otherwise).
- Restore builds a fresh thread 0 exactly as BOOT.md 7.2-7.4, with the TLS
  area size recorded in the core so symbol TLS indexes stay valid
  (SAVE-RESTORE.md 4.5). The TLS-index allocator state (counter and free list)
  is part of the saved static state.
- Saved heap objects never contain a pointer to a thread block; `thread`
  instances encountered at save time are written as dead (`thread_id = 0`).

## 13. Summary of Fixed Constants

| Constant | Value |
|----------|-------|
| `THREAD_BLOCK_BYTES` | 32 KiB, page aligned |
| Header size / TLS start | `0x180` (D196; see section 3) |
| TLS slots | 3792 (indexes `0x180`..`0x77F8`, step 8) |
| Values buffer | `0x7800`..`0x7FFF` (256 slots) |
| `no-tls-value` | immediate marker (OBJECT-LAYOUT.md 3.3) |
| Hot-field offsets | cons `0x00/0x08`, boxed `0x10/0x18`, unboxed `0x20/0x28`, `preemption_pending 0x30`, `binding_sp 0x38`, `self 0x40`, `lisp_thread 0x48`, `catch_block 0x50`, `unwind_block 0x58` |
| Default stacks | control 16 MiB for thread 0, 4 MiB otherwise; binding 1 MiB, alien 1 MiB |
