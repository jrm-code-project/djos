# Compiler and ABI

The [clc](../clc/) directory contains the compiler, the target-only
LAP adapter and the host test harness. `djos-clc.asd` stays at the
repository root beside `clc-runtime/` (runtime sources) and `clc-tests/`
(test inputs). The self-host build still presents the compiler to DJOS
as a single `/src/compiler.lisp`.

This document specifies the compiler that produces every byte of machine code
in the system (including the runtime core, OS.md 1.1), the application binary
interface it targets, and the **continuation-passing service ABI** used by
operating-system calls ("syscalls").

It builds on REGISTERS.md (register roles and the standard Lisp call), 
OBJECT-LAYOUT.md (representations), GC.md (write barrier, safe points),
THREADS.md (thread block, pseudo-atomic), COFF.md and FASL.md (output format)
and OS.md (the `SYS-RAW` dialect, bootstrapping). Where this document and
REGISTERS.md differ on the standard call, REGISTERS.md governs; sections 9-10
here *extend* it.

---

## 1. Goals

1. One compiler for everything: user code, drivers, the collector, interrupt
   stubs. No second toolchain.
2. Fast, predictable code: type-driven representation selection, unboxed
   arithmetic, inline allocation, tail calls everywhere they are specified.
3. Native support for **multiple continuations** so that failure is a
   control-flow path chosen by the caller, not a value to be tested (section 9).
4. A small, explicit, checkable low-level dialect (`SYS-RAW`) with the same
   code generator as ordinary Lisp.
5. Output is COFF/FASL (COFF.md, FASL.md); the compiler runs on the target
   (self-hosted) or on a host Lisp as a cross-compiler (OS.md 1.2).

Non-goals: ahead-of-time whole-program optimization across component
boundaries (calls between components go through fdefns, REGISTERS.md 4.2); other
target architectures in this revision.

---

## 2. Pipeline

`compiler-let` is a DJOS extension, available in `COMMON-LISP-USER` and as
`djos-let:compiler-let`. Like `let`, it accepts bare names (default `nil`)
and `(name init)` bindings. CLC evaluates the initializers left to right in
the compiler's global environment **before** installing any of the dynamic
bindings. They are in effect while processing the body, including nested
macro expansion and top-level definitions, but not when the compiled code
runs. Surrounding lexical bindings remain visible to the compiled body.

```lisp
(defmacro buffer-size () (symbol-value '*buffer-size*))
(compiler-let ((*buffer-size* 256))
  (defun new-buffer () (make-array (buffer-size))))
```

`new-buffer` needs no runtime binding of `*buffer-size*`. In the interpreter
there is no separate compilation phase: `eval` dynamically binds the names
for the duration of body evaluation.

```
 source forms
    |  read, macroexpand, source-path recording
    v
 [IR1]  continuation-based flow graph  (section 3)
    |  type derivation, constraint propagation, let-conversion,
    |  inlining, tail-call and continuation analysis (section 4)
    v
 [IR2]  virtual-operation (VOP) graph with TNs  (section 5)
    |  representation selection, VOP selection, lifetime analysis,
    |  register packing, spill insertion  (section 6)
    v
 [LAP]  instruction stream in SYS-ASM  (section 7)
    |  assembly, branch relaxation, constant/fixup collection
    v
 code component  ->  COFF object / FASL  (section 11)
```

Unit of compilation is a **component**: a set of functions that are mutually
reachable by local calls (one code object, OBJECT-LAYOUT.md 9.1). Top-level
forms are grouped into components and emitted in order (FASL.md 13).

---

## 3. IR1: A Continuation-Based Graph

IR1 is already in continuation-passing form: every node delivers its value to
a **continuation** object (a named point in the graph), and control flow is
the graph of continuations. Source-level CPS (section 9) maps onto it
directly, so no extra transformation is needed for syscalls.

### 3.1 Node kinds
| Node | Meaning |
|------|---------|
| `ref` | read a lexical variable, constant, or global function |
| `set` | assign a lexical variable |
| `if` | two-way branch on a test continuation |
| `combination` | call; arguments are continuations; has `kind` (full, local, known, tail, CPS) |
| `cif`/`cblock` | basic-block structure and join points |
| `bind` / `return` | function entry / function exit |
| `entry` / `exit` | non-local exit points (`block`, `tagbody`, `catch`) |
| `cast` | type assertion (checked or trusted per policy) |
| `mv-combination` | `multiple-value-call` and friends |
| `cps-call` | call with an explicit continuation set (section 9.4) |
| `cont-ref` | reference to a continuation as a first-class value (section 9.3) |

### 3.2 Lambda kinds
- **Let-converted**: called from exactly one place; becomes inline code.
- **Local**: all call sites known; may use a custom convention (REGISTERS.md 4.5).
- **External (XEP)**: escapes or is called by name; uses the full convention.
- **Continuation lambda (k-lambda)**: a lambda whose uses are all as continuations
  (section 9.3); never has a closure object unless it escapes (9.10).

### 3.3 Environment analysis
Closure conversion decides, per lambda, which variables are captured; captured
and mutated variables become **value cells** (OBJECT-LAYOUT.md 11). Closures and
cells that provably are not used after their frame has gone are allocated in it
(REGISTERS.md 3; CLC: `clc-extent.lisp`, DECISIONS.md D235). A tail call ends the
frame, so what is passed to one, or called by one, is in the heap. `dynamic-extent`
declarations and k-lambdas that do not escape are to do the same; CLC still
ignores the declaration.

Mutated variables without a value cell are in single-assignment form from the
optimizer to type inference (CLC: `clc-versions.lisp`, DECISIONS.md D236), and
in loops the frame slots read most have copies in registers (`clc-registers.lisp`,
D237).

---

## 4. Optimization

Run to a fixed point (bounded passes, default 4):

1. **Type derivation.** Forward propagation of derived types through
   combinations using per-function *derive-type* methods; backward propagation
   of asserted types from `cast` nodes and `the`.
2. **Constraint propagation.** Types refined by `if` tests (e.g. after `(if (fixnum? x) ...)`)
   along dominated blocks.
3. **Let-conversion and inlining.** Functions declared inline, or called once,
   or smaller than `INLINE_COST` (default 30 IR1 nodes). Syscalls declared
   `inline-syscall` (9.12) are inlined so their continuations become jumps.
4. **Tail-call and continuation analysis.** Marks tail combinations; computes
   which k-lambdas are "return-like" (can use the caller's return address).
5. **Dead code, copy propagation, constant folding.** Folding is done on the
   *host* arithmetic with the target's fixnum/float semantics (cross-compilation
   must not use host-specific behaviour: bignum cutoffs, float traps).
6. **Loop analysis.** Natural loops, loop-invariant motion of type checks and
   TLS-index loads, induction-variable simplification (fixnum increments).

Policy qualities are those of CL `optimize` (`speed`, `safety`, `debug`, `space`,
`compilation-speed`) plus **`sys-raw`** (0/1). `(sys-raw 1)` activates the
restrictions of OS.md 1.1 as hard compile errors.

---

## 5. IR2: VOPs and Representations

### 5.1 Representations
Each value (a **TN**, temporary name) has a *representation*:

| Representation | Machine location | Contents |
|---|---|---|
| `any-reg` | GPR or stack slot | fixnum (tag 0, OBJECT-LAYOUT.md 2.1) |
| `descriptor-reg` | GPR or stack | any tagged Lisp object |
| `character-reg` | GPR | character immediate (OBJECT-LAYOUT.md 3.1) |
| `signed-reg` / `unsigned-reg` | GPR | raw 64-bit integer |
| `sap-reg` | GPR | raw address (system-area pointer); never a heap pointer |
| `single-reg` / `double-reg` | XMM | unboxed float |
| `complex-single-reg`/`complex-double-reg` | XMM | unboxed complex |
| `*-stack` forms | frame slot | the same, spilled |
| `constant` | code header | constant vector slot |

Descriptor and `any-reg`/`character-reg` TNs may be seen by the GC; `signed-reg`,
`unsigned-reg`, `sap-reg` and float TNs are **not** descriptors. Since stack
and register scanning is conservative (GC.md 1), raw values in descriptor
slots are harmless but may retain garbage; compilers avoid it, `SYS-RAW` is
not allowed to rely on it.

### 5.2 VOP definition
```lisp
(define-vop (fixnum-+ :translate +)
  (:args (x :scs (any-reg) :target r)
         (y :scs (any-reg)))
  (:results (r :scs (any-reg)))
  (:arg-types fixnum fixnum)
  (:result-types fixnum)
  (:policy :fast-safe)
  (:generator 2 (move r x) (inst add r y)))
```
A VOP lists operand storage classes, types, a cost, and a generator in `SYS-ASM`.
Selection picks the cheapest applicable VOP for a function given its argument
representations; if a chosen representation requires a conversion, a *move VOP*
(e.g. `move-from-signed` which boxes via fixnum shift or bignum allocation) is
inserted. Generators may use **temporaries** (`:temporary`) and can request
**pseudo-atomic** (5.3) or **GC points** (5.4).

### 5.3 Allocation and pseudo-atomic
Inline allocation (THREADS.md 3, 6; GC.md 3.1):

```
  add  qword [r13+0x100], 1       ; enter pseudo-atomic
  mov  r11, [r13+FREE]            ; boxed region free pointer
  lea  r11', [r11 + size]
  cmp  r11', [r13+END]
  ja   slow                       ; -> alloc_slow via runtime_vector
  mov  [r13+FREE], r11'
  ... initialize header and slots, tag the pointer ...
  sub  qword [r13+0x100], 1
  jnz  done
  cmp  qword [r13+0x30], 0
  jne  pending
  cmp  qword [r13+0x108], 0
  jz   done
pending: call GENERIC-PA-YIELD
done:
```
Slots are written before pseudo-atomic ends; no safepoint intervenes. Cons
cells use the cons region at `[r13+0x00]`. Floating or unboxed allocations use
the unboxed region.

### 5.4 GC points
A GC point is any instruction sequence at which the collector can run: calls,
allocation slow paths, and `(sys:safepoint)` in long loops. There are **no stack
maps**: the control stack and registers are scanned conservatively
(THREADS.md 5, 9), so the compiler need not enumerate live descriptors. It
must still obey: no *untagged* pointer to a movable object across a GC point,
and interior pointers must lie within their object (they pin it, GC.md 1).

### 5.5 Write barrier emission
For a store of descriptor `v` into heap object `o` (GC.md 4.3):

```
  mov  [o + disp], v
  lea  tmp, [o + disp]
  shr  tmp, 9
  mov  byte [r12 + tmp], 0
```
Elided when: `v` is a fixnum/character/immediate/NIL or other constant known
to be non-heap; `o` is known to be stack-allocated; `o` was allocated in the
same pseudo-atomic section; or the store is to a raw (unboxed) slot. The barrier
is **not** elided for stores into static or immobile objects (they have cards).

### 5.6 Type checks
Type-test sequences follow OBJECT-LAYOUT.md 13. Under `(safety 0)` casts are trusted;
under `(safety 1)` they emit `ud2; .byte INTERNAL-ERROR-TYPE` with operand
descriptors after the trap (OS.md 4.5). `SYS-RAW` code defaults to `(safety 0)`.

---

## 6. Register Allocation

Allocation works on TNs with live ranges computed from IR2 blocks.

- **Available GPRs** for allocation: RAX, RCX, RDX, RBX, RSI, RDI, R8-R10, R14, R15.
  RSP, RBP, R11 (assembler scratch), R12 and R13 are reserved
  (REGISTERS.md 1).
- **Packing**: greedy graph colouring by priority (loop depth x use count),
  with *targets* (e.g. `:target r` above) to remove moves, and pre-coloured TNs for
  argument and return locations (REGISTERS.md 4.1, 5).
- **Spilling**: spilled TNs live in the frame (`RBP - 8*(i+1)`); at calls all
  live TNs are spilled (no callee-saved registers, REGISTERS.md 1).
- **Frames**: size a multiple of 16; leaf functions with no spills omit the
  frame (REGISTERS.md 3).
- **Unboxed values** never share a slot with descriptors in the same lifetime
  unless the slot is also never visible across a GC point.

---

## 7. Code Generation and Assembly

- The code generator emits a list of instruction forms (`SYS-ASM` = LAP, LAP.md 11; OS.md 1.1).
- **Branch relaxation**: forward branches start as `rel8`, are widened until
  stable.
- **Constants** go into the code header's constant vector (OBJECT-LAYOUT.md 9.1);
  references are `[rip + disp]` loads. Immediates > 32 bits are loaded via `mov r64, imm64`.
- **Fixups** (absolute addresses, fdefn addresses, layout ids, static symbols,
  `runtime_vector` entries) are recorded as COFF relocations (COFF.md 9) with
  FASL load actions (FASL.md 6); code lives in immobile space and is never
  moved, so no per-move fixup list exists (GC.md 6.9).
- **Debug info**: pc-to-source maps, per-variable location lists, argument
  descriptions, stored in the component's debug section; the unwinder uses
  frame pointers only (REGISTERS.md 3).
- **Alignment**: function entries 16-byte aligned; XEPs have the standard
  simple-fun header (OBJECT-LAYOUT.md 9.2).

---

## 8. The Standard Call ABI (summary)

This is REGISTERS.md 4-5; summarized to define terms:

- Args 0-2 in RDX, RDI, RSI; the rest on the stack; RCX = fixnum arg count;
  RAX = function object.
- No callee-saved registers. All values boxed across full calls.
- One value: RDX, carry clear. Other counts: RDX/RDI/RSI + stack, RCX = count,
  RBX = old SP, carry set.
- Tail calls reuse the frame; stack arguments are moved to the incoming area.

Compiler obligations: honour RCX in XEPs; never leave a descriptor in a
caller-saved register across a call; keep RSP 16-byte aligned at calls.

---

## 9. The Continuation-Passing Service ABI (Syscalls)

### 9.1 Rationale
The OS has no privilege boundary (OS.md 1), so a "syscall" is an ordinary
function that is part of the system's stable interface. What makes it special
is its **contract**: it does not report failure by returning an error value
that the caller must remember to test, nor by signalling a condition that unwinds
to a handler found dynamically. Instead, every syscall takes **explicit
continuations**: one per outcome. The caller decides, statically and per call
site, what happens in each case. This gives:

- exhaustive handling (the compiler knows every outcome of a syscall and
  checks the caller covers them);
- zero cost on the success path;
- failure paths as direct jumps, with no condition-system search;
- natural restart points (9.9);
- a uniform model for synchronous and asynchronous (completion) operations (9.10).

### 9.2 Source syntax

Declaring a syscall:

```lisp
(define-syscall os:open-file (path &key (mode :input) (create nil))
  (:returns (handle file-handle))              ; success continuation
  (:outcomes
    (:not-found    (path pathname))            ; named error continuations
    (:access-denied (path pathname))
    (:io-error     (device block-device) (code (unsigned-byte 32)))
    (:no-space))
  (:restartable (:io-error)))                   ; 9.9
```

`:returns` is the **success** outcome; each `:outcomes` entry is an alternative
outcome with a typed parameter list. The set of outcome names, their order
and their types is the syscall's **signature** and is part of `abi_hash`
(README.md); changing it is an ABI change.

Calling a syscall with explicit continuations:

```lisp
(syscall-case (os:open-file path :mode :output)
  ((:ok handle)            (use handle))
  ((:not-found p)          (create-and-retry p))
  ((:access-denied p)      (report-denied p))
  ((:io-error dev code)    (log-io-error dev code) (fail))
  ((:no-space)             (fail)))
```
Rules:
- `syscall-case` must handle every outcome, or an `(otherwise ...)` clause. Missing
  outcomes are a compile-time style warning; they fall to the **default**
  (9.7).
- Clause bodies are in the dynamic context of the `syscall-case` form (same
  specials, same `unwind-protect` stack) and run in its frame.
- `(:ok ...)` clause is the normal continuation: values are the syscall's
  declared results.

CPS-level primitive form (what `syscall-case` expands into):

```lisp
(with-continuations ((k-ok (handle) ...)
                     (k-nf (p) ...)
                     (k-io (dev code) ...))
  (os:open-file/k path :mode :output
                  :ok k-ok :not-found k-nf :io-error k-io))
```

`os:open-file/k` is the CPS entry point; `os:open-file` (direct style,
section 9.7) is a thin wrapper expanded from the same declaration.

### 9.3 Continuations as values
Within `with-continuations`, a name bound by the form is a **k-lambda**
(3.2). It is an ordinary lexical lambda restricted by the compiler:
- it may be passed only to CPS parameters (`:ok`, outcome keywords), forwarded
  to another CPS call, or called as a tail call;
- it may not be stored in a data structure, returned, or closed over by a
  non-k-lambda *unless* the escape declaration `(declare (escaping k))`
  is given (9.10);
- it is never invoked by `funcall`, only by **continuation invocation** (9.6).

The restriction lets the compiler implement k-lambdas as code addresses within
the creator's frame, with no closure allocation.

### 9.4 ABI lowering

A CPS call has the **standard call convention** (REGISTERS.md 4.1) for its
ordinary arguments, plus:

1. **Success continuation = the return address.** The call is an ordinary
   `call` instruction. The `:ok` clause is the code that follows the call; success
   returns with an ordinary `ret`, **carry flag and value registers exactly as
   in REGISTERS.md 5**. The success path therefore costs nothing extra and
   backtraces and the GC see ordinary frames.
2. **Alternative continuations = a continuation record** pointed to by **R8**
   (`KREC`) at the call. R8 is a normal general register otherwise
   (REGISTERS.md 1); it is not preserved and not meaningful on return.
3. RCX = fixnum count of *ordinary* arguments only. KREC is not counted.

If the call has no alternative continuations (all outcomes default, 9.7),
R8 holds the **default KREC** (a static record, 9.7).

### 9.5 The continuation record (KREC)
Allocated by the caller in its own frame (dynamic extent, scanned
conservatively). All slots are 8 bytes:

| Offset | Field | Description |
|-------:|-------|-------------|
| 0 | `header` | fixnum: number of outcomes `n` (low 8 bits), flags (bit 8 = `HAS_DYNAMIC_STATE`) |
| 8 | `frame` | creator's RBP |
| 16 | `binding_sp` | binding stack pointer at creation (THREADS.md 3: `binding_sp`) |
| 24 | `unwind_block` | head of the unwind-protect chain at creation (THREADS.md 3) |
| 32 | `catch_block` | head of the catch chain at creation (THREADS.md 3) |
| 40 + 8(i-1) | `pc_i` | code address of the entry of outcome *i*'s k-lambda (immobile code never moves) |

`pc_i` is the **entry stub** of the k-lambda: the code that sets
`rsp = rbp - frame_size` (`lea rsp,[rbp-N]`; the caller's frame size is a
compile-time constant) and falls into the clause body. On entry the
outcome's arguments are in the standard value locations: RDX, RDI, RSI, then
stack (values count fixed by the signature, so RCX is unspecified).

`n` and the pc order are exactly the signature order of 9.2. A KREC is
initialized with 5 header stores plus `n` `lea`s; the compiler hoists
loop-invariant pieces. Outcomes whose k-lambda is just "forward to my own
continuation" reuse the caller's KREC entry (9.8) and need no stub.

### 9.6 Raising an outcome (continuation invocation)

In the callee, raising outcome *i* with values `v...` is the intrinsic

```lisp
(sys:invoke-k krec i v1 v2 ...)        ; compiles to the sequence below; never returns
```

1. Place `v1..v3` in RDX, RDI, RSI; further values on the stack at the
   top (rare; signatures are limited to `MAX_K_VALUES = 6` values, so at most 3 on
   the stack, pushed before the unwind).
2. **Fast path** (`HAS_DYNAMIC_STATE` clear and the thread's `binding_sp`,
   `unwind_block`, `catch_block` equal the KREC's): `mov rbp,[krec+8]; jmp [krec+40+8*(i-1)]`.
   The callee's frames are discarded simply by the stub resetting RSP.
3. **Slow path** (otherwise): call the runtime function `unwind_to_krec`
   (via `runtime_vector`), which runs the intervening `unwind-protect` cleanup
   forms from innermost out, unbinds specials down to `krec.binding_sp`, pops the
   catch/unwind chains to the KREC's, then performs step 2. Cleanups may signal
   or invoke other continuations; that is the same as for `throw` (REGISTERS.md 5.3).

The fast-path predicate is three compares against R13-relative fields. A
syscall written in `SYS-RAW` (no bindings, no unwind-protect, OS.md 1.1) is
compiled so the predicate is statically true and step 2 is two instructions.

Raising the **success** outcome is a plain `ret` (9.4); `sys:invoke-k` is
only for alternatives. Outcome 0 is reserved for success so that numbering
matches `syscall-case` order.

### 9.7 Defaults, direct style, and conditions
Every outcome has a **default continuation**, derived from the declaration:
- an error outcome's default **signals the condition** named by the outcome
  (`os:not-found` is a condition class with the outcome's parameters as
  slots), via `error`. If no handler takes a non-local exit, the standard
  debugger entry is reached with the *continuation chain still live*, so the
  debugger can offer the syscall's **restarts** (9.9);
- the direct-style function `os:open-file` is
  `(syscall-case (os:open-file/k ...) ((:ok h) h) (otherwise default))`,
  i.e. it returns the success values or signals;
- a **default KREC** per syscall exists as a static object whose `pc_i` all
  point to default stubs, used when the caller does not supply continuations.

Thus existing direct-style code and the condition system keep working; CPS is
a strictly more precise, cheaper alternative chosen where it matters.

### 9.8 Forwarding (tail position)
When a syscall call is in tail position of a function that itself has the
same outcome type (or a subtype) for a given outcome, that outcome **forwards**:
the caller passes **its own KREC** (R8 unchanged) rather than building a new one.
Frames are discarded as usual by tail-call; failure then jumps straight
to the grand-caller's handler, with no intermediate frames. The compiler does
this automatically for k-lambdas whose body is just a continuation invocation
or tail call with the same arguments. Forwarding requires the
`HAS_DYNAMIC_STATE` check (9.6) only at the final raise.

### 9.9 Restartable outcomes (retry continuations)
For outcomes listed in `:restartable`, the callee passes an additional
trailing value: a **retry continuation**, a heap or static closure that, when
called with no arguments, re-attempts the operation (with the original
arguments, possibly modified by the handler through the closure's cells).
It must be heap-allocated (or static) because raising discards the callee's
frames (9.6). Allocation happens only on the error path. In `syscall-case`
clauses the retry is bound as `(:io-error dev code retry)`; calling `(retry)`
is a tail call to the CPS entry with the **same KREC as the original call**
(for a restart that must re-enter the clause set). The debugger exposes retries as
restarts (`retry`, `abort-syscall`).

### 9.10 Blocking and asynchronous operations
- **Blocking syscalls** (the default): the calling thread blocks in the callee
  (OS.md 6.5) with its stack, KREC and frames intact; completion (a deferred
  interrupt handler, OS.md 5.1) wakes it and the callee resumes on its stack,
  then returns or raises via KREC. No heap allocation needed.
- **Asynchronous syscalls** (`os:open-file/async`): continuations that outlive
  the caller's frame are **escaping**: `(declare (escaping k))` makes them
  ordinary closures (heap or static), and the syscall takes `:ok`/outcome
  keywords whose values are closures, queued on a completion queue and invoked
  later on a worker thread by the deferred-handler mechanism. Escaping
  k-lambdas may not capture the KREC and may not be forwarded.
- A syscall is **either** blocking **or** async; the `/async` suffix marks
  the second family. Both families are generated from one declaration when the
  implementation provides both.

### 9.11 Syscall registry and versioning
- The public syscall set is the exported symbols of the `OS-API` package; each
  has an fdefn (immobile) and a **signature record** in its code object's
  debug info: argument types, outcome names/types, restartable set.
- The compiler reads the signature at compile time (from the image or from
  FASL metadata) and **type-checks every call site**: argument types,
  continuation arity and types, exhaustiveness.
- `abi_hash` includes the signatures of `OS-API` (README.md). A FASL compiled
  against a different signature fails to link (FASL.md 7, 14).

### 9.12 Compiler optimizations specific to CPS
1. **Inline syscalls** (`inline-syscall`): the callee is inlined at the call
   site; each `sys:invoke-k` becomes a local jump to the clause (no KREC at all).
2. **KREC elision**: if every outcome except success has the default, R8
   gets the static default KREC (one `mov r8, imm32`).
3. **Hoisting**: KREC pieces independent of the call (frame, binding_sp, etc.) are
   built once per function when many calls share a clause set.
4. **Outcome merging**: clauses with identical bodies share one stub.
5. **Success inlining for leaf syscalls**: syscalls that cannot fail (empty
   `:outcomes`) are ordinary full calls; no KREC.
6. **Dead outcome elimination**: if derived argument types make an outcome
   impossible (e.g. `:not-found` when the path is already known to exist),
   that continuation is not built.

### 9.13 Interaction with other mechanisms
- **GC:** KREC lives on the stack (conservative scan); `pc_i` are addresses in
  immobile code, so nothing moves; no extra roots.
- **Threads:** KREC is only meaningful on its own thread; passing one to
  another thread is a bug (checked by `frame` being within the current
  control stack bounds in debug builds, THREADS.md 3).
- **Interrupts:** a raw interrupt handler (OS.md 5.1) may invoke a KREC of
  the interrupted thread only via the deferred mechanism, never directly.
- **Conditions:** when a syscall is called from a handler running inside an
  outcome clause, raising unwinds *to the clause's* KREC (not the outer
  one); nested CPS is well-parenthesised.
- **catch/throw/unwind-protect:** KREC captures chain heads, so unwinding
  through them runs cleanups (9.6).
- **Multiple values:** outcome arguments use the multiple-value convention
  (REGISTERS.md 5.2) up to `MAX_K_VALUES`.

### 9.14 Worked example

Source:
```lisp
(defun slurp (path)
  (syscall-case (os:open-file path)
    ((:ok f)       (read-all f))
    ((:not-found p) (declare (ignore p)) nil)
    (otherwise     (error "cannot open ~A" path))))
```

Generated code for the call (x86-64, sketch):

```
  ; KREC at [rbp-0x40 .. rbp-0x08], 2 non-success outcomes + default
  mov  qword [rbp-0x38], 0x0200      ; header: n = 2
  mov  [rbp-0x30], rbp               ; frame
  mov  rax, [r13+BINDING_SP]  ; mov [rbp-0x28], rax
  mov  rax, [r13+UNWIND_BLOCK]; mov [rbp-0x20], rax
  mov  rax, [r13+CATCH_BLOCK] ; mov [rbp-0x18], rax
  lea  rax, [rip+Knf]         ; mov [rbp-0x10], rax
  lea  rax, [rip+Kother]      ; mov [rbp-0x08], rax
  lea  r8,  [rbp-0x38]               ; KREC
  mov  rdx, path
  mov  ecx, 2                        ; one argument, fixnum
  mov  rax, <fdefn os:open-file/k>
  call [rax + FDEFN_RAW_ADDR]
  ; ---- success continuation (:ok f), carry clear, f in RDX ----
  ...
Knf:     lea rsp,[rbp-0x50]   ; entry stub
         xor edx, edx          ; NIL -> result
         ...
Kother:  lea rsp,[rbp-0x50]   ; signals the error
```

Callee raising `:not-found` (from `SYS-RAW` code with static fast path):
```
  mov  rbp, [r8+8]
  jmp  [r8+40]                ; outcome 1: :not-found
```

### 9.15 Limits and rules summary
- `MAX_OUTCOMES = 16` per syscall (KREC is at most 168 bytes);
  `MAX_K_VALUES = 6`.
- Success outcome is always outcome 0 and uses `ret`.
- A syscall callee never executes `ret` after raising an alternative; the
  compiler marks `sys:invoke-k` as noreturn.
- It is an error to raise an outcome not in the declaration (compile-time
  for `SYS-RAW` code, trap `ud2; .byte INTERNAL-ERROR-BAD-OUTCOME` otherwise).

---

## 10. Other ABI Rules

### 10.1 Foreign calls
Follow REGISTERS.md 9: raw System V (or Microsoft x64 for firmware calls)
arguments, alien stack for aggregates, thread marked FOREIGN (THREADS.md 10)
for the duration if the callee may block.

### 10.2 Interrupt and trap entry
Entry stubs are `define-naked` code (OS.md 4.2). They save registers into the
context frame, reload R13 from the per-CPU block, and call a normal
`SYS-RAW` function with the frame pointer as its single argument
(RDX, RCX = 2). R12 is invariant and is never reloaded.

### 10.3 Special registers and clobbers
- R11 is the assembler scratch: any VOP may clobber it, no TN lives in it.
- R12, R13 are never in a TN.
- RBP is always the frame pointer in compiled code; `SYS-RAW` naked code
  may break this rule but must restore it (the unwinder assumes it).
- Floating-point control: MXCSR is per-thread state, saved in the context
  record (THREADS.md 9); compiled code assumes round-to-nearest
  with exceptions masked or trapped per the `float-traps` policy.
- Direction flag is clear at every call boundary.

### 10.4 Names and linkage
Global function = symbol + fdefn (OBJECT-LAYOUT.md 9.4). Calls between
components go through fdefns; calls within a component are direct `call rel32`.
Static symbols (NIL, T, `runtime_vector`) are addressable with 32-bit
absolute operands (OS.md 2.1).

---

## 11. Compiler Output and Bootstrapping

- Every component becomes a COFF object (FASL.md 10, 13). Functions,
  fdefns, constants and debug info are COFF symbols with auxiliary records
  (COFF.md 3, 5); code relocations use COFF.md 9.
- **Determinism**: output depends only on source, policy and the
  `abi_hash` inputs; no timestamps or address-dependent ordering. Cross-compiling
  the same source on two hosts yields bit-identical FASLs (a bootstrap
  regression test).
- **Constants table**: all numeric ABI constants (lowtags, widetags, header
  offsets, thread offsets, `runtime_vector` indices, KREC offsets, syscall
  signatures) are defined once in the `ABI` package from which both the
  compiler and the `abi_hash` derive.
- **Cross-compilation** (OS.md 1.2): the host Lisp must supply a conforming
  CL; target-specific behaviour (fixnum width, float formats, `char-code-limit`)
  is parameterised through `*TARGET-FEATURES*`, never inherited from the host.
- **Self-hosting check**: stage 1 (host-built compiler) builds stage 2;
  stage 2 builds stage 3; stage 2 and 3 must be identical.

---

### 11.1 Restricted kernel code (D129, D130)

```lisp
(djos-clc:compile-unit-to-lap
 '((defun checked () (double-it 21))
   (defun double-it (x) (djos-system::%fx* x 2)))
 :restricted-stack-bytes 104)
```

Returns standalone LAP and `((checked . 104) (double-it . 64))`. Each
bound starts **before pushing the entry's arguments** and includes return
PCs, saved frame pointers, fixed slots, temporaries and nested calls.
`compile-unit-to-object` accepts the same keyword. These are not loadable
Lisp definitions: enter `CLC-RAW-<name>` with arguments pushed left to
right, RAX zero and RCX the tagged argument count. The single result is
in RDX; the caller reclaims the arguments. Reserve interrupt space separately.

Use only with preemption and collection excluded. Supply fixnums in range,
valid shift counts and resident, correctly owned memory for `%mem-ref8/16/32`
and `%mem-set8/16/32`. `%mem-ref-word` and `%mem-set-word` require a
machine word representable as a signed fixnum. `%mem-u64<` compares the
full unsigned words at two addresses without tagging their contents.
Allowed operations include `%fx+`, `%fx-`, `%fx*`, `%fx-and`,
`%fx<`, `%fx=`, `%fx-ash`, `fixnum?`, `eq`, `null` and `not`. Ordinary
`+` can call the numeric runtime and is rejected. Local branches may loop;
the call graph must be acyclic. Restricted `(let next ((i init) ...) body)`
lowers tail calls of `next` to a local branch, evaluating all arguments
left to right before replacing any variable. The stack checker requires
the same depth on every trip. Non-tail recursion is rejected.

---

## 12. Testing and Verification

1. **VOP tests**: each VOP is checked against a generic reference function over
   random and boundary inputs.
2. **ABI conformance**: a table-driven test generates calls with every
   combination of arg count (0..8), return count (0..8), and CPS outcome
   choice; checks registers, carry flag, stack alignment and KREC unwinding.
3. **GC stress**: compile under `(debug 3)` with `gc-stress` enabled
   (collect at every allocation slow path, GC.md 10).
4. **SYS-RAW linter**: compile-time errors for every forbidden construct.
5. **Bootstrapping fixpoint**: section 11.

---

## 13. Constants

| Name | Value |
|------|-------|
| KREC register | R8 |
| KREC header / frame / binding_sp / unwind_block / catch_block / pc_1 | offsets 0 / 8 / 16 / 24 / 32 / 40 |
| `MAX_OUTCOMES` / `MAX_K_VALUES` | 16 / 6 |
| `INLINE_COST` | 30 IR1 nodes |
| optimizer passes | 4 |
| `HAS_DYNAMIC_STATE` | bit 8 of the KREC header |

---

## 14. Open Issues

- Whole-program (cross-component) CPS inlining is not specified.
- The `SYS-RAW` intrinsics and restrictions are specified in SYS-RAW.md.
- Interaction of escaping continuations with `save-lisp-and-die` (closures in
  completion queues must be saved or the queues quiesced, SAVE-RESTORE.md 3.5).
- Typed-outcome subtyping rules for forwarding (9.8) are described informally.

---

## 15. Cross-References

- REGISTERS.md 1, 3-5, 9: registers, frames, standard call, foreign calls.
- OBJECT-LAYOUT.md 2, 9, 13: tags, code/functions, type tests.
- GC.md 1, 3.1, 4.3: conservative roots, allocation regions, write barrier.
- THREADS.md 3, 6, 9, 10: thread block, pseudo-atomic, context, states.
- OS.md 1.1, 1.2, 2.1, 4.5, 5.1, 6.5: dialect, bootstrapping, runtime vector, traps, interrupt classes, blocking.
- COFF.md 3, 5, 9 and FASL.md 6, 7, 10, 13, 14: symbols, relocations, loader, output.
