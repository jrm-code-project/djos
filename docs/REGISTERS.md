# Register Usage and Calling Conventions (x86-64)

This document describes register assignments and the Lisp calling convention.
It is modeled on 64-bit SBCL for x86-64 (see OBJECT-LAYOUT.md for object
representations and tagging). Details that vary among SBCL versions are noted.
The *Lisp* convention described here is distinct from the System V / Windows
C ABI, which is used only at foreign-call boundaries (section 9).

## 1. Register Overview

x86-64 has 16 general-purpose 64-bit registers. Hardware numbering: RAX 0,
RCX 1, RDX 2, RBX 3, RSP 4, RBP 5, RSI 6, RDI 7, R8-R15 8-15.

| Register | Lisp role                                                          |
|----------|--------------------------------------------------------------------|
| RAX      | Function/closure being called (lexenv on entry); general temporary; low-byte for byte ops |
| RCX      | Argument count (`nargs`, fixnum-tagged) on call and multiple-value return; shift counts; general temporary |
| RDX      | Argument 0; first (or only) return value                           |
| RDI      | Argument 1; second return value                                    |
| RSI      | Argument 2; third return value                                     |
| RBX      | General descriptor register; holds the caller's stack pointer value (old SP) for stack-passed multiple values |
| RSP      | Control stack pointer (also the hardware stack)                    |
| RBP      | Control frame pointer                                              |
| R8-R10   | General-purpose descriptor/temporary registers                     |
| R11      | Allocation/assembler temporary (scratch, never live across calls)  |
| R12      | **Biased GC card-table base** `card_table - (arena_base >> 9)` (reserved; GC.md 4.2). Never allocated, never clobbered by Lisp code |
| R13      | **Thread base** (reserved): pointer to the current thread structure, TLS area, allocation regions, binding-stack pointer |
| R14      | General-purpose                                                    |
| R15      | General-purpose                                                    |

Notes:
- **There are no callee-saved registers in Lisp calls.** All registers are
  caller-saved; live values are kept in stack frame slots across a call.
- Registers holding Lisp objects are **descriptor registers**; the GC treats
  their contents as tagged descriptors (conservatively for the control stack
  and registers). Registers holding raw integers/addresses are **unboxed
  registers**. A value must not be left as an untagged pointer in a
  descriptor register across a GC point.
- Floating-point and SIMD values use **XMM0-XMM15**, all caller-saved.
  Double/single floats are unboxed in XMM registers within a function and
  boxed (see OBJECT-LAYOUT.md 8.3) when passed or returned.

## 2. Stacks and Thread State

Threads maintain several areas, reached through the thread base
register (R13):

- **Control stack**: RSP; grows **downward**; holds frames, return addresses,
  spilled values, stack-passed arguments, and dynamic-extent objects.
- **Binding stack**: grows **upward**; records dynamic (special) bindings as
  (old value, TLS index) pairs (section 7); its pointer lives in the thread
  structure, not a dedicated register.
- **Alien stack**: for foreign-call temporaries and stack-allocated aliens.
- **Allocation region**: free pointer and end pointer for the thread's current
  allocation region are fields of the thread structure; allocation is inline
  bump-pointer allocation with a trap to the runtime when the region is full.
- **Thread-local storage (TLS)**: symbol values that are dynamically bound in
  a thread live at `R13 + TLS-index` (byte offset; index stored in the symbol).
  The thread block layout, field offsets and TLS area are defined in THREADS.md 2-4.
  Reading a special variable: load TLS slot; if it holds the `no-tls-value`
  marker, load the symbol's global value instead.
- Per-thread fields also include the pending-interrupt state
  (pseudo-atomic depth and pending flags), the stack bounds, and GC-related info.

### 2.1 Pseudo-atomic allocation

Inline allocation is bracketed by a pseudo-atomic section so that asynchronous
interrupts and GC cannot observe a half-initialized object. Entry increments
the thread's depth. The outermost exit checks both pending words and calls
`GENERIC-PA-YIELD` for deferred work (THREADS.md 6).

## 3. Stack Frame Layout

A Lisp frame (stack grows toward lower addresses):

```
higher addresses
+--------------------------+
| stack-passed arguments   |   (arg 3, 4, ... placed by the caller)
+--------------------------+
| return address           |   RBP + 8   (pushed by CALL)
+--------------------------+
| old frame pointer (OCFP) |   RBP       (saved caller RBP)
+--------------------------+
| local slot 0 ...         |   RBP - 8   (spills, locals, DX objects)
| local slot n             |
+--------------------------+   <- RSP
lower addresses
```

- The prologue (for functions that need a frame) is: push RBP; mov RBP, RSP;
  sub RSP, frame-size. The epilogue is the reverse (`leave`/`mov rsp, rbp;
  pop rbp`) followed by `ret`.
- Frame size is a multiple of 16 bytes so the stack stays 16-byte aligned,
  required for SSE and for foreign calls.
- Leaf functions that need no spills may omit the frame.
- Stack-allocated (dynamic-extent) objects live in the frame area and are
  scanned conservatively.
- Return address and old-FP slots are interpreted by the debugger and unwinder
  (backtrace, `unwind-protect`, `catch/throw`).

## 4. Argument Passing

### 4.1 Full call (unknown function)

| Argument | Location                                |
|----------|-----------------------------------------|
| 0        | RDX                                     |
| 1        | RDI                                     |
| 2        | RSI                                     |
| 3 and up | control stack, in the new frame, in order |

- **RCX** = number of arguments as a **fixnum** (raw count shifted left by 1).
- **RAX** = the function object being called (a closure, simple-fun, funcallable
  instance, or fdefn's function). For closures this is how the callee finds its
  closed-over values (the *lexenv*): closure values are loaded relative to RAX
  (`RAX - fun-lowtag + offset`, see OBJECT-LAYOUT.md 9.3).
- Arguments are always descriptors (boxed). Unboxed arguments (e.g.
  double-floats) are boxed by the caller.
- Argument registers beyond `nargs` hold unspecified values; the callee must
  honor RCX.

### 4.2 Calling a global function

Named global calls go through the function's **fdefn**:

```
mov  rax, <fdefn or fdefn's function>
call [fdefn + raw-addr-offset]     ; or direct CALL when the fdefn is in immobile space
```

Redefinition only rewrites the fdefn, not callers. An undefined function has a
raw-address that jumps to an "undefined function" trampoline, which signals
the error.

### 4.3 Call sequence

1. Evaluate arguments into RDX/RDI/RSI and the stack (stack args stored into the
   space reserved below the caller's frame so the callee's frame abuts them).
2. Load RCX with the fixnum argument count.
3. Load RAX with the function.
4. `CALL` the function's entry address (pushes the return address).
5. On return, the result(s) are in the locations described in section 5.

### 4.4 Tail calls

A tail call reuses the current frame: the caller restores its own return
address and old frame pointer position, moves arguments into place, and
`JMP`s to the callee instead of `CALL`ing. Stack-passed arguments are moved
into the caller's incoming-argument area (so tail calls do not grow the stack).

### 4.5 Entry points and argument parsing

Each simple-fun has a **XEP** (external entry point) that:
1. Compares RCX against the function's arity (or range for `&optional`) and
   branches to an argument-count error trap on mismatch.
2. Supplies defaults for missing `&optional` arguments (filling with an
   "unsupplied" marker).
3. For `&rest`, builds a list from the stack-passed arguments and registers
   (heap-allocated, or dynamic-extent if declared).
4. For `&key`, scans the supplied keyword/value pairs.
5. Establishes the frame and jumps to the body (the *internal* entry point,
   which uses a more optimized, local calling convention).

**Local calls** between functions in the same component can use a specialized
convention (custom argument registers, no argument-count check, known return
convention) chosen by the compiler.

### 4.6 Calls with continuations (CPS service calls)

A call to a function declared with alternative outcomes (a *syscall*,
COMPILER.md 9) uses the standard convention above plus **R8 = KREC**, a
pointer to a caller-built continuation record in the caller's frame. The
success continuation is the ordinary return address (so section 5 applies
unchanged); error outcomes are raised by loading the KREC's saved frame
pointer and jumping to the outcome's entry stub. R8 is otherwise a general
register. Record layout and raising protocol: COMPILER.md 9.5-9.6.

## 5. Return Values

### 5.1 Single value

The caller expects exactly one value: the callee places it in **RDX** and
returns with `RET` (after restoring RBP/RSP). For zero values RDX is set to
NIL when the caller requested one value.

### 5.2 Multiple values

- Values 0, 1, 2 are returned in **RDX, RDI, RSI**.
- Values 3 and beyond are pushed onto the control stack at the top of the
  caller's frame region (below the return area).
- **RCX** = number of values as a fixnum.
- **RBX** (or the equivalent "old SP" register) is set so the receiver can find
  and later discard the stack-passed values: the receiver restores RSP from it
  after consuming them.
- A caller that wants a fixed small number of values ignores RCX for the
  count after checking, and fills missing values with NIL; a caller that wants
  all values (multiple-value-call / multiple-value-list) reads RCX and copies
  stack values.
- The distinction between "single value returned" and "multiple values
  returned" is signalled by the **carry flag**: a callee returning exactly one
  value executes `clc` before `ret`; a callee returning any other number of
  values executes `stc` before `ret`. The caller's return-point code tests CF
  (`jc`) only if it wants other than exactly one value. A caller that wants
  exactly one value and receives multiple values takes RDX (or NIL if RCX is 0)
  and restores RSP from RBX to discard the stack values.

### 5.3 Non-local exit

`throw`, `return-from`, and `go` out of a frame unwind by restoring RBP/RSP
from a saved *catch block* or *unwind block*, running `unwind-protect` cleanups
and unbinding dynamic bindings (popping the binding stack back to the saved
binding-stack pointer). Each cleanup runs with `INTERRUPTS_DISABLED` set (OS.md
5.5), on the normal path as well as during an unwind.

## 6. Catch and Unwind Blocks

Established on the control stack (inside the frame) by `catch`,
`unwind-protect`, and `block`/`tagbody` with non-local exit.

```
catch block:
  current-uwp        ; previous unwind-protect chain pointer
  current-cont       ; saved frame pointer (RBP)
  entry-pc           ; code address to resume at
  tag                ; catch tag (for CATCH)
  previous-catch     ; chain of active catch blocks
  saved binding-stack pointer
  saved alien-stack pointer
```

The thread structure holds the heads of the active catch-block and
unwind-protect chains.

## 7. Dynamic Binding of Specials

Binding `(let ((*x* v)) ...)`:
1. Ensure the symbol has a TLS index (allocate lazily).
2. Push `(old TLS value, TLS index)` onto the binding stack (pointer in the
   thread structure; bound-checked against the binding stack guard page).
3. Store the new value in `thread-base + TLS-index`.

Unbinding pops the entry and restores the old value; non-local exits
unbind up to the saved binding-stack pointer.

## 8. Instruction/Addressing Conventions

- **Tagged addressing**: object slots are addressed as `reg + offset - lowtag`,
  folding the tag into the displacement (no untagging instruction needed).
  E.g. `(car x)` = `mov rdx, [x - 7]`; `(cdr x)` = `mov rdx, [x + 1]`.
- **Fixnum arithmetic** operates directly on tagged words; overflow is detected
  with the overflow flag and falls back to bignum arithmetic.
- **Type tests** use `test reg, 1` (fixnum) and `and reg, 15 / cmp` (lowtag)
  followed by header loads (see OBJECT-LAYOUT.md 13).
- **Write barrier**: every store of a descriptor into a heap object marks the
  GC card with a single byte store through R12, which holds the *biased* base
  `card_table_address - (arena_base >> card_shift)`:
  `lea tmp,[addr]; shr tmp,9; mov byte [R12+tmp],0`. Card size, bias and
  semantics are defined in GC.md 4.2-4.3.
- **Traps and interrupts**: error conditions (type error, bounds error, argument
  count error, undefined function) are signalled with an `INT3`/`UD2`-style trap
  followed by inline data bytes encoding the error code and the operand
  registers; the trap handler decodes them. There are no POSIX signals and no
  polled safepoints: GC stop-the-world uses an inter-processor interrupt whose
  handler saves the context and honors pseudo-atomic sequences (GC.md 9.1).

## 9. Foreign (C) Calls

Foreign calls use the platform C ABI:

| Item                        | System V AMD64 (Linux, BSD, macOS)                    | Win64 |
|-----------------------------|-------------------------------------------------------|-------|
| Integer args                | RDI, RSI, RDX, RCX, R8, R9                            | RCX, RDX, R8, R9 |
| Float args                  | XMM0-XMM7                                             | XMM0-XMM3 |
| Integer return              | RAX (RDX for second word)                             | RAX |
| Float return                | XMM0                                                  | XMM0 |
| Callee-saved                | RBX, RBP, R12-R15                                     | RBX, RBP, RDI, RSI, R12-R15, XMM6-XMM15 |
| Stack alignment at call     | 16 bytes                                              | 16 bytes + 32-byte shadow space |
| Varargs                     | AL = number of vector registers used                  | - |

Around a foreign call the compiler:
1. Converts Lisp arguments to raw C values (untagging fixnums, taking addresses
   of pinned/SAP data).
2. Aligns RSP to 16 bytes; reserves shadow/spill space as required.
3. Saves any Lisp state that lives in C-callee-clobbered registers (all Lisp
   registers other than R12/R13 are considered clobbered). R12 and R13 are
   callee-saved in both C ABIs, so the card-table and thread bases survive the
   call unchanged.
4. Calls the function, then converts the return value back to a descriptor.

**Callbacks** (C calling Lisp) enter through a trampoline that saves C
callee-saved registers, establishes the Lisp thread base register and a Lisp
frame, converts C arguments to Lisp objects, performs a full Lisp call, and
converts the result back before restoring the saved registers.

## 10. Register Allocation Summary for Compiler Writers

- **Reserved (never allocated)**: RSP, RBP, R13 (thread base) and R12 (card-table base).
- **Fixed-purpose at call boundaries**: RAX (function), RCX (nargs / value
  count), RDX/RDI/RSI (args 0-2 and values 0-2), CF (single-vs-multiple return).
- **Scratch**: R11 and RAX are commonly used as assembler/inline-allocation
  temporaries between calls.
- **Allocatable descriptor registers**: RBX, RDX, RDI, RSI, R8, R9, R10, R14,
  R15 (and RCX/RAX when not otherwise committed).
- **Spilling**: any value live across a call must reside in a frame slot (no
  callee-saved registers). The GC treats stacks and saved registers
  conservatively (GC.md 6.2); optional per-return-address frame maps
  (COFF.md 7.2) refine this.

## 11. Cross-References

- Object tagging and the layouts referred to above: OBJECT-LAYOUT.md.
- Card marking sequence, allocation regions, pseudo-atomic sections,
  stop-the-world and conservative stack scanning: GC.md 3, 4, 6.2, 9.
- Return-address -> code component lookup and frame maps: COFF.md 7.2-7.4.
- Calls to global functions via fdefn `raw-addr` slots are expressed as `REL32`
  relocations in FASL files: FASL.md 6, 10.

## 12. Fixed Assignments

R12 (biased card-table base) and R13 (thread base) are fixed for this system; the
code generator, the GC, the runtime's interrupt/trap handlers and FASL-loaded code
all rely on them. If the layout of the thread structure or the card table
changes, the `abi_hash` in the FASL header (FASL.md 4) must change so stale
FASLs are rejected.
- The control stack must remain 16-byte aligned at every `CALL` boundary into
  C; Lisp-to-Lisp calls need only maintain 8-byte alignment of the return
  address but the compiler keeps frames 16-byte sized.
