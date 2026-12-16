# SYS-RAW: The Low-Level Dialect

`SYS-RAW` is the subset of Lisp in which the bottom of the system is written:
the boot stub, interrupt and trap entry, the context switch, the collector,
the allocator slow paths, spinlocks, IPIs, and the first-level device
accessors. It is compiled by the same compiler as all other Lisp
(COMPILER.md), with the same code generator and the same calling convention
(REGISTERS.md 4-5). What distinguishes it is a set of **hard restrictions**
that guarantee it can run where the full runtime cannot, and a set of
**intrinsics** that reach hardware features Lisp has no words for.

This document makes precise the outline in OS.md 1.1.

Cross-references use the form `FILE.md N.M`.

---

## 1. Purpose and Scope

SYS-RAW code runs in situations where:

- the garbage collector may be mid-collection, or may be the code running;
- interrupts are arriving and must be handled without allocating or locking;
- the thread block (R13) or stack may not be in a normal state (an interrupt
  entry, a context switch, early boot);
- there is no heap yet (BOOT.md phases 0-4);
- the code manipulates raw addresses and hardware registers.

Code that does none of these belongs in ordinary Lisp (layer L2/L3,
OS.md 1). SYS-RAW is deliberately **small and boring**: if a function can be
written in full Lisp, it should be.

Layers (OS.md 1): L0 boot stub and L1 runtime core are SYS-RAW.

---

## 2. Packages and Entering the Dialect

| Package | Contents |
|---------|----------|
| `SYS-RAW` | the dialect's special forms and macros (`define-raw`, `with-raw-pointers`, ...) |
| `SYS` | intrinsics (`sys:inb`, `sys:cmpxchg`, ...) and raw types |
| `SYS-ASM` | the assembler (section 11) |

A form enters the dialect in one of three ways:

1. `(define-raw name (args) ...)`: a function compiled under `(sys-raw 1)`.
2. `(define-naked name () asm...)`: a function with no compiler-generated
   code at all (section 10).
3. `(with-raw-pointers (...) ...)`: a lexical region inside ordinary Lisp in
   which raw pointer types are permitted (section 6.3). The region itself still
   obeys the allocation restrictions of section 4.

Compiling a function under `(sys-raw 1)` makes every violation of sections 4-5 a
**compile-time error** (not a warning). The policy is lexically scoped and cannot
be turned off inside a `define-raw`.

Files containing SYS-RAW code are named `*.raw.lisp` by convention and live in
the `runtime/` tree; the build system compiles them first (OS.md 1.2).

---

## 3. Types

### 3.1 Raw machine types

| Type | Representation | Notes |
|------|----------------|-------|
| `(unsigned-byte N)`, `(signed-byte N)` for N <= 64 | `unsigned-reg` / `signed-reg` | unboxed |
| `sys:word` | 64-bit unsigned | alias for `(unsigned-byte 64)` |
| `sys:sword` | 64-bit signed | alias for `(signed-byte 64)` |
| `sys:sap` | `sap-reg` | untyped raw address; arithmetic with `sys:sap+` |
| `sys:phys` | `unsigned-reg` | physical address (distinct type, section 6.4) |
| `sys:port` | `(unsigned-byte 16)` | I/O port number |
| `sys:bool` | flag | result of comparisons; compiles to branches |
| `fixnum` | `any-reg` | tagged integer (OBJECT-LAYOUT.md 2.1) |
| `sys:lispobj` | `descriptor-reg` | any tagged Lisp object, handled opaquely |
| `single-float`, `double-float` | XMM | unboxed in registers |

### 3.2 Rules
- **No boxing.** A `(unsigned-byte 64)` or `double-float` value that would need
  a bignum or float box (OBJECT-LAYOUT.md 8) to cross a function boundary is a
  compile error. Raw values pass between SYS-RAW functions in registers
  (local-call convention, section 7.2) or as arguments typed `sys:word`,
  `sys:sap`, etc. at a full-call boundary.
- **Types are mandatory.** Every parameter and `let`-bound variable has a
  declared or derivable type. Results are declared with `(declaim (ftype ...))`
  or a `(:returns ...)` clause on `define-raw`.
- **No generic arithmetic.** `+`, `-`, `*`, `logand`, etc. are allowed
  only when every argument type is derivable to a machine type; otherwise the
  compile error names the operation. Overflow behaviour is explicit:
  `sys:+` / `sys:-` / `sys:*` wrap modulo 2^64; `sys:+/trap` raises
  trap code `INTERNAL-ERROR-OVERFLOW` (OS.md 4.5). Plain `+` on `fixnum`
  types behaves as in CL and is permitted only if the result is declared `fixnum`
  (no promotion to bignum).

### 3.3 Lisp objects in raw code
Raw code may *hold, compare, store and pass* descriptors (`sys:lispobj`), and
read/write their slots through typed accessors (section 6.2), but may not
call generic functions on them or allocate new ones (section 4).

---

## 4. Restrictions (Compile-Time Errors)

Under `(sys-raw 1)` the compiler rejects:

| # | Restriction | Reason |
|---|-------------|--------|
| R1 | Any heap allocation: `cons`, `list`, `make-*`, `vector`, bignum/float boxing, string building, `&rest`, `&key` runtime parsing | the heap may be unusable; interrupts forbid it |
| R2 | Closures that escape or that need an environment object; `(declare (dynamic-extent))` closures are allowed | allocation |
| R3 | Dynamic binding of specials (`let`/`progv` of a special); reading a special is allowed only for `defstatic` variables (section 8) | binding stack and TLS may be unusable |
| R4 | `catch`, `throw`, `unwind-protect`, `block`/`return-from` crossing a function boundary, `handler-case`, `signal`, `error`, `restart-case` | no condition system or unwinding; local `block`, `tagbody`, `go` are fine |
| R5 | Calls to non-SYS-RAW functions, except those in the **whitelist** (section 5.2) | callee might allocate or lock |
| R6 | `funcall`, `apply`, generic function calls, `call-next-method`, `multiple-value-call` with unknown count | unknown callee |
| R7 | Full `multiple-value` receipt with more than 3 values | stack-passed values need frame cleanup the dialect does not do |
| R8 | `with-pinned-objects` or any object-address use that would hold an untagged pointer across a call to non-raw code | GC safety (section 9) |
| R9 | `eval`, `compile`, `load`, runtime type dispatch (`typecase` on non-machine types, `typep` with a non-constant type) | needs the full runtime |
| R10 | Floating-point operations that can trap, unless the trap mask is established (section 6.7) | traps inside raw code |
| R11 | `loop` forms that cons or use `collect`/`append` | allocation; `loop` with only numeric/`do` clauses is fine |
| R12 | Any `declare (optimize (sys-raw 0))` or `(safety 3)` inside a SYS-RAW function | policy must stay |

`SYS-RAW` allows (not exhaustive): `let`, `let*`, `flet`, `labels` (local calls
only), `if`, `cond`, `case` on integer/keyword constants, `and`, `or`, `when`,
`unless`, `do`, `dotimes` (integer), `tagbody`/`go`, `block` (local),
`multiple-value-bind` (<= 3 values), `setf` of raw places, `the`, `declare`,
`progn`, `return-from` (local), `macrolet`, `symbol-macrolet`, and macros that
expand into these.

The compiler's diagnostic names the rule number (`R3`...) and the offending form.

---

## 5. Calls

### 5.1 Within SYS-RAW
Calls to other SYS-RAW functions use the standard ABI (REGISTERS.md 4) or, for
functions declared `(declaim (local-call-only f))` within one component,
a **local convention**: arguments in any registers chosen by the allocator,
no `nargs`, no `RAX` function object, direct `call rel32`. All SYS-RAW
function names are static (immobile) fdefns and are **never redefined**;
the dialect forbids `(setf fdefinition)` on them and the loader refuses to
replace them (FASL.md 7).

### 5.2 Whitelist of non-raw callees
Raw code may call only:
- other SYS-RAW functions;
- intrinsics (`sys:` package, section 6);
- the runtime-vector entries (OS.md 2.1): `alloc_slow`, `gc_entry`, `panic`,
  `switch_context`, `unwind_to_krec`, ...
- functions explicitly declared `(declaim (raw-callable f))` by a SYS-RAW
  author after audit (they must themselves satisfy R1-R12).

### 5.3 Continuation-passing calls
Raw code participates fully in the CPS ABI (COMPILER.md 9):
- It may **raise** outcomes with `(sys:invoke-k krec i v ...)` (9.6). In raw
  code the fast-path check is elided at compile time (R3/R4 guarantee no
  bindings or unwind-protects intervene), compiling to
  `mov rbp,[krec+8]; jmp [krec+40+8*(i-1)]`.
- It may **call** CPS functions using `syscall-case`; clauses must be raw.
- It may define syscalls with `define-syscall` + `define-raw` bodies.

### 5.4 Tail calls
Tail calls are guaranteed (as in full Lisp). Raw loops over state machines
(e.g. interrupt dispatch) use them freely.

---

## 6. Intrinsics

Intrinsics are compiler-known functions in package `SYS` that expand to one or a
few instructions. Naming: predicates end in `?`; operations that cannot be
undone end in `!` (`sys:halt!`, `sys:reboot!`).

### 6.1 CPU control and status

| Intrinsic | Instruction | Notes |
|-----------|-------------|-------|
| `(sys:cli)` / `(sys:sti)` | `cli` / `sti` | only in L1 critical sections (OS.md 5.4) |
| `(sys:hlt)` | `hlt` | |
| `(sys:halt!)` | `cli; hlt` loop | does not return |
| `(sys:pause)` | `pause` | spin-wait hint |
| `(sys:rdtsc)` / `(sys:rdtscp)` | `rdtsc` | returns `sys:word` (edx:eax combined) |
| `(sys:cpuid leaf subleaf)` | `cpuid` | returns 4 values packed via `(values eax ebx ecx edx)` (4 raw values allowed for this one intrinsic, returned in registers) |
| `(sys:rdmsr n)` / `(sys:wrmsr n v)` | `rdmsr` / `wrmsr` | |
| `(sys:read-cr0)`, `-cr2`, `-cr3`, `-cr4` and `(setf ...)` | `mov r, crN` | |
| `(sys:rflags)` / `(sys:interrupts-enabled?)` | `pushfq` | |
| `(sys:xgetbv n)` / `(sys:xsetbv n v)` | | |
| `(sys:lgdt sap)` `(sys:lidt sap)` `(sys:ltr sel)` | | |
| `(sys:invlpg addr)` | `invlpg` | |
| `(sys:wbinvd!)` | `wbinvd` | irreversible-in-effect (cache contents lost) |
| `(sys:iretq)` | `iretq` | noreturn |
| `(sys:syscall-unused)` | | not used; the OS has no syscall instruction |

### 6.2 Memory access
All memory is accessed through typed, explicit operations (no implicit
dereferencing of `sys:sap`).

| Intrinsic | Meaning |
|-----------|---------|
| `(sys:sap-ref-8 sap off)` ... `-16`, `-32`, `-64` | unsigned load, byte offset `off` |
| `(sys:signed-sap-ref-N sap off)` | signed load |
| `(setf (sys:sap-ref-N sap off) v)` | store |
| `(sys:sap-ref-double ...)`, `-single` | float load/store |
| `(sys:sap-ref-lispobj sap off)` | load a descriptor (no barrier on load) |
| `(setf (sys:sap-ref-lispobj sap off) v)` | **store a descriptor and emit the write barrier** if `sap` can address a heap object (COMPILER.md 5.5). Use `sys:raw-set-lispobj` for a store known to be non-heap (no barrier) |
| `(sys:object-ref obj index)` / `(setf ...)` | word `index` of a heap object relative to its tag (OBJECT-LAYOUT.md 2.2); barriered like `sap-ref-lispobj` |
| `(sys:with-mmio (sap) ...)` | region in which loads/stores are `volatile`: not reordered, not elided, not combined |
| `(sys:copy-words dst src n)` / `(sys:fill-words dst v n)` | `rep movsq` / `rep stosq`; `n` words, non-overlapping |
| `(sys:zero-words dst n)` | |

**Volatility.** All `sys:sap-ref-*` are volatile by default (the compiler never
caches, removes or reorders them across other volatile or atomic operations).
`(sys:cached ...)` marks a load as pure for optimization when profitable.

### 6.3 Raw pointers and object addresses

| Intrinsic | Meaning |
|-----------|---------|
| `(sys:int-sap w)` / `(sys:sap-int s)` | word <-> sap |
| `(sys:sap+ s n)` / `(sys:sap- a b)` | address arithmetic |
| `(sys:object-sap obj)` | address of the object's first byte **valid only until the next GC point** unless the object is pinned (immobile/static, or `with-pinned-objects`) |
| `(sys:sap-lispobj sap)` | reinterpret an address as a tagged descriptor (needs an explicit tag, `(sys:sap-lispobj sap :lowtag 3)`; checked against heap layout in debug builds) |
| `(sys:static-address 'symbol)` | constant address of a static or immobile object (32-bit encodable) |
| `(sys:lisp-obj-lowtag obj)`, `(sys:widetag-of obj)` | tag extraction |
| `(sys:pointer-in-heap? w)` | predicate: is `w` within the arena (GC.md 2) |

`with-raw-pointers` documents (and in debug builds, verifies) that SAPs derived from
`object-sap` are not live across a GC point.

### 6.4 Physical vs. virtual addresses
`sys:phys` is a distinct type from `sys:sap`. The kernel maps all RAM at
`PHYS_MAP_BASE` (OS.md 9), so `(sys:phys->sap p)` is `p + PHYS_MAP_BASE` (one
`add`) and `(sys:sap->phys s)` is its inverse for physmap addresses; for
arena addresses use `hal:virt->phys` (HAL.md 8.1). The distinct type is
mandatory in source so that DMA code cannot confuse the two.
`(sys:sap->phys s)` is defined only for physmap addresses and registered MMIO
windows; otherwise it traps in debug builds.

### 6.5 I/O ports

| Intrinsic | Instruction |
|-----------|-------------|
| `(sys:inb p)`, `-w`, `-l` | `in al/ax/eax, dx` |
| `(sys:outb p v)`, `-w`, `-l` | `out dx, al/ax/eax` |
| `(sys:insb p sap n)`... | `rep ins` |

### 6.6 Atomics and ordering

| Intrinsic | Meaning |
|-----------|---------|
| `(sys:cmpxchg sap off old new)` | `lock cmpxchg`; returns the previous value; success iff it equals `old` |
| `(sys:cmpxchg16b sap old-lo old-hi new-lo new-hi)` | double-width |
| `(sys:xchg sap off v)` | `xchg` (implicitly locked) |
| `(sys:xadd sap off n)` | `lock xadd`, returns the old value |
| `(sys:atomic-and/or/xor! sap off mask)` | `lock and/or/xor` |
| `(sys:bts-atomic sap bit)` / `-btr-` | `lock bts/btr`, returns old bit |
| `(sys:mfence)`, `(sys:lfence)`, `(sys:sfence)` | fences |

Memory model: x86-TSO. Plain stores are ordered w.r.t. other stores; loads are
not reordered with other loads. A `sys:mfence` (or a locked instruction) is
required only for store->load ordering (Dekker-style algorithms), and for
ordering against MMIO side effects marked `with-mmio` when the device requires it.

### 6.7 Bits and arithmetic

| Intrinsic | Instruction |
|-----------|-------------|
| `(sys:popcnt w)`, `(sys:lzcnt w)`, `(sys:tzcnt w)`, `(sys:bsr w)`, `(sys:bsf w)` | |
| `(sys:rotl w n)`, `(sys:rotr w n)`, `(sys:shl/shr/sar w n)` | |
| `(sys:mul-hi a b)`, `(sys:mul-wide a b)` | `mul` (two values) |
| `(sys:div-wide hi lo d)` | `div` (traps on overflow) |
| `(sys:bswap w)` | |
| `sys:+`, `sys:-`, `sys:*`, `sys:logand`... | wrap modulo 2^64 |
| `(sys:float-traps-masked ...)` | region that masks FP exceptions (via MXCSR) so FP ops cannot fault (R10) |

### 6.8 Thread and per-CPU access
These replace explicit register tricks (REGISTERS.md 1: R12/R13 are
never ordinary TNs):

| Intrinsic | Meaning |
|-----------|---------|
| `(sys:thread-ref field)` / `(setf ...)` | access a field of the current thread block at the constant offset of `field` (THREADS.md 3), via `[r13+off]` |
| `(sys:current-thread)` | R13 as a `sys:sap` |
| `(sys:tls-ref index)` / `(setf ...)` | `[r13+index]` (THREADS.md 4) |
| `(sys:cpu-ref field)` / `(setf ...)` | per-CPU block field via `gs:[off]` (OS.md 3.2) |
| `(sys:card-mark sap)` | the barrier sequence on an address (GC.md 4.3; for raw code that stores through `sap-ref-64` into the heap and wants an explicit barrier) |
| `(sys:set-r13! sap)` | for the context switch and thread entry only (naked code) |

### 6.9 Pseudo-atomic and safepoints

| Intrinsic | Meaning |
|-----------|---------|
| `(sys:with-pseudo-atomic ...)` | brackets the body as in COMPILER.md 5.3; the body may not call anything and may not exceed `PA_MAX_INSNS` (256 instructions) |
| `(sys:safepoint)` | a GC point in a long loop: tests `interrupt_flags.STOP_REQUESTED` and calls the stop path (THREADS.md 7); legal only where no raw pointers are live in the loop (section 9) |
| `(sys:without-gc ...)` | increments `gc_inhibit` (THREADS.md 3) for the dynamic extent; used by code that must not be preempted by a collection; the GC may still run on another CPU if no thread requests it, but this thread will not be stopped until the region exits |

---

## 7. Functions and Calling

### 7.1 `define-raw`
```lisp
(define-raw spin-lock! ((lock sys:sap))
  (:returns nil)
  (loop
    (when (zerop (sys:cmpxchg lock 0 0 1))
      (return))
    (sys:pause)))
```
- `(:returns ...)` clause or `ftype` is required for exported functions.
- `(:inline t)` is allowed; inlining of SYS-RAW functions is always safe.
- Optimization defaults: `(speed 2) (safety 0) (debug 1) (sys-raw 1)`.
- Stack frames use the standard layout (REGISTERS.md 3) unless the function is
  a leaf with no spills.

### 7.2 Local convention for raw functions
A SYS-RAW function that is not exported (declared `(:local t)`) may use the local
convention (5.1). Exported functions use the standard convention so that
tools, the debugger and other components can call them.

### 7.3 Return values
Up to 3 values in RDX, RDI, RSI as in REGISTERS.md 5.2; the carry flag convention
applies (clear = exactly one value). Raw functions may also return values via
**flags**: `(:returns-flags :z)` for functions that conclude with a `cmp`,
which the compiler uses to branch in the caller (used by spinlock try-acquire
and similar).

### 7.4 Stack discipline
- Control stack depth in SYS-RAW functions is statically bounded: the
  compiler computes the maximum frame depth for each raw function and rejects
  recursion unless annotated `(:recursion-depth N)`.
- Interrupt-handler SYS-RAW functions are limited to `RAW_HANDLER_STACK =
  2 KiB` of stack (checked by the compiler); the IST stack is 16 KiB
  (OS.md 4.3).
- `dynamic-extent` is allowed for raw arrays and structs (section 8.3).

---

## 8. Static Data

### 8.1 `defstatic`
SYS-RAW code has no heap, so shared state lives in **static space** at
link-time-assigned fixed addresses:

```lisp
(defstatic *all-threads* sys:sap 0)                 ; 8-byte word
(defstatic *timer-heap* (sys:array sys:word 4096))   ; raw array
(defstatic *run-queue-lock* sys:word 0)
```
- Static variables are raw, never descriptors, never moved, never scanned
  by the GC unless declared `(:roots t)`, in which case the collector scans
  them as descriptor slots (used e.g. for the root of the symbol table).
- They are accessed as `(static name)` and `(setf (static name) v)`; the
  compiler emits absolute-32 addressing (OS.md 2.1: static space is below
  2 GiB).
- Static space is saved in the image (SAVE-RESTORE.md 3.5).
- Initial values are emitted into `.data` sections of the COFF object
  (COFF.md 4), so there is no runtime initialization code.

### 8.2 `defstatic` vs. Lisp globals
Lisp special variables (symbol values, TLS) are **not** accessible from SYS-RAW
except via `(sys:tls-ref ...)` and `(sys:symbol-global-value sym)` which are
raw reads of the symbol's value slot (OBJECT-LAYOUT.md 7). Writing a global
symbol value from raw code uses the barriered store.

### 8.3 Raw structures
```lisp
(define-raw-struct krec
  (header   sys:word)
  (frame    sys:sap)
  (binding-sp sys:sap)
  (unwind-block sys:sap)
  (catch-block sys:sap)
  (pcs      (sys:array sys:sap 16)))
```
Generates `(krec-header p)`, `(setf (krec-header p) v)`, `sizeof`, and an
`offsetof` per field as compile-time constants. Raw structs are untyped
memory: no header, no layout object, no GC scanning. Slot names follow the same
volatile/non-volatile rules as sap accessors. These structures are the
**single source of truth** for ABI offsets (COMPILER.md 11): thread-block
offsets (THREADS.md 3), the per-CPU block (OS.md 3.2) and the KREC are all
defined with `define-raw-struct` and hashed into `abi_hash`.

---

## 9. Garbage-Collector Rules for Raw Code

1. **No allocation, so no GC point from allocation.** Raw code reaches a GC
   point only by calling `gc_entry`, `alloc_slow`, `sys:safepoint`, or
   being interrupted by an `IPI_STOP` (OS.md 8).
2. **Roots are conservative.** A raw function holding a descriptor in a
   register or stack slot across a call is safe: the control stack and saved
   registers are scanned conservatively (GC.md 1), and the object is pinned.
3. **Raw addresses are not roots.** A `sys:sap` into a movable object may be
   invalidated by a collection. SAPs obtained from `sys:object-sap` of a
   movable object must not be live across a GC point; the compiler's
   `with-raw-pointers` checks this statically. Objects in static or immobile
   space (never moved, GC.md 6.9) are exempt.
4. **The collector itself** is SYS-RAW. It runs with all other threads parked
   (GC.md 9) and may therefore write heap memory with plain stores; it must
   still maintain the card table consistently (GC.md 4.4). Inside the collector
   `sys:safepoint` and `sys:without-gc` are errors.
5. **Write barrier.** `(setf (sys:object-ref ...))` and
   `(setf (sys:sap-ref-lispobj ...))` emit it; `sys:raw-set-lispobj` does not
   and is for code that knows the target is not in the arena (stack, static
   scratch).
6. **Interrupt safety.** A SYS-RAW function that may run in an interrupt
   handler (OS.md 5.1) is annotated `(:interrupt-safe t)`; the compiler then
   additionally forbids any lock acquisition outside the permitted raw
   spinlock set and checks that all accesses to thread state go through
   `sys:thread-ref`.

---

## 10. Naked Functions and the Assembler Escape

### 10.1 `define-naked`
```lisp
(define-naked idt-stub-14 ()
  (:no-prologue t)
  (push 14)                       ; vector
  (jmp common-entry))
```
- The compiler emits **no** prologue, epilogue, frame, return, or argument
  handling; the body is the full function.
- A naked function has no Lisp-visible arguments or results; it communicates
  through registers specified in its `(:in ...)` and `(:out ...)` clauses.
- It may be called only from other naked code or via `runtime_vector`/IDT
  entry (never from compiled code with the standard ABI).
- Must be 16-byte aligned (`(:align 16)` default).
- The debugger treats naked functions as opaque frames.

### 10.2 Assembler forms in ordinary raw code
`(sys:asm ...)` may appear in a `define-raw` body to emit instructions inline.
Operands may be Lisp variables bound to TNs, with explicit storage classes:

```lisp
(sys:asm (:in ((a :unsigned-reg rax) (b :unsigned-reg rdx))
          :out ((r :unsigned-reg rax))
          :clobbers (flags))
  (xor rdx rdx) (mul rcx) ...)
```
The compiler allocates registers to honour `:in`/`:out` and treats `:clobbers`
as such. Inline asm is verified only syntactically; it is the user's duty to
declare all side effects. Prefer a VOP or an intrinsic.

---

## 11. The Assembler: `SYS-ASM`

### 11.1 Syntax
**`SYS-ASM` is LAP (LAP.md).** The authoritative syntax is LAP's: keyword
registers and `(@ ...)` memory operands, e.g. `(mov :rax (@ (+ :rbx 8)))`;
LAP.md 11.1 maps the informal forms below onto it. The sketch below is
illustrative only.

Instruction forms are s-expressions in Intel operand order (destination first):

```lisp
(mov rax rbx)                       ; reg, reg
(mov rax (rbx 8))                   ; [rbx+8]
(mov rax (rbx rcx 3 8))             ; [rbx + rcx*8 + 8]   (base index scale-exponent disp)
(mov (rip table) rax)               ; rip-relative
(mov (gs 0) rax)                    ; segment override
(mov rax 12345)                     ; immediate
(lock cmpxchg (r13 #x30) rcx)       ; prefixes are symbols before the mnemonic
(jmp label) (jz label)
(label name)                        ; defines a label
(.align 16) (.byte 1 2 3) (.quad x) ; data directives
```
Registers: `rax` ... `r15`, `eax`..., `ax`..., `al`..., `xmm0`..., `ymm0`... as
needed. Operand size is inferred from registers or given by the mnemonic
suffix/size keyword `(mov :dword ...)`.

### 11.2 Facilities
- Encoding of all instructions the compiler and drivers need: integer,
  SSE/SSE2/SSE4.2, AVX/AVX2, BMI1/2, system instructions (`lgdt`, `lidt`,
  `ltr`, `iretq`, `swapgs`, `rdmsr`, `wrmsr`, `xsave*`), atomics.
- **Labels** and **forward references**; branch relaxation (COMPILER.md 7).
- **Relocations**: operands naming a symbol (`(rip some-symbol)`,
  `(abs32 'static-symbol)`) produce COFF relocations (COFF.md 9, FASL.md 6).
- **Data** directives and `.align`.
- **Macros**: ordinary Lisp macros produce instruction lists; no separate
  assembler macro language.
- **Disassembler**: `SYS-ASM:DISASSEMBLE` is the inverse of the encoder and
  is used in the test suite (round-trip over every encoding) and the monitor
  (OS.md 14).

### 11.3 Validation
The encoder is tested against a table of (mnemonic, operands, expected bytes)
generated once from a reference assembler and checked in as data; a CI check
round-trips every table row through the disassembler.

---

## 12. Interrupts, Traps and the Raw Handler Skeleton

Handlers are SYS-RAW functions with the standard single argument: the
frame pointer (OS.md 4.2, 4.4).

```lisp
(define-raw timer-handler ((frame sys:sap))
  (:interrupt-safe t)
  (let ((cpu (sys:cpu-ref self)))
    (sys:lapic-eoi!)                                   ; acknowledge
    (incf (sys:cpu-ref ticks))
    (when (zerop (decf (sys:cpu-ref slice-left)))      ; slice counter, OS.md 6.4
      (setf (sys:cpu-ref need-resched) 1))
    nil))
```
Rules (summary of OS.md 5):
- never allocate, never take a Lisp mutex, never bind specials;
- if the pseudo-atomic depth is nonzero, set `preemption_pending` instead of doing work that could start
  a collection (OS.md 5.2);
- queue deferred work by writing to a static ring (`defstatic`), then set
  `PENDING_USER` in the target thread (THREADS.md 7).

---

## 13. Locks in SYS-RAW

All raw locks are spinlocks (OS.md 7). Library (in `SYS-RAW`):

Names: `sys:spin-acquire`, `sys:spin-release`, `sys:spin-try-acquire?`
(predicate, ends in `?`). Rules: acquire with interrupts disabled (`pushfq; cli`
saved in the lock-holder record), release restores the saved flags; lock
order is the global order of OS.md 7; each acquire in debug builds records the
lock's rank in a per-CPU bitmap and traps on inversion.

---

## 14. Worked Examples

### 14.1 Ticket spinlock
```lisp
(defstatic *sched-lock* (sys:array sys:word 2) #(0 0)) ; next-ticket, now-serving

(define-raw sys:spin-acquire ((lock sys:sap))
  (let ((my (sys:xadd lock 0 1)))
    (loop until (= (sys:sap-ref-64 lock 8) my)
          do (sys:pause))))

(define-raw sys:spin-release ((lock sys:sap))
  (sys:xadd lock 8 1)
  nil)
```

### 14.2 Reading a PCI config register
```lisp
(define-raw pci-config-read32 ((bus (unsigned-byte 8)) (dev (unsigned-byte 5))
                               (fn (unsigned-byte 3)) (reg (unsigned-byte 8)))
  (:returns (unsigned-byte 32))
  (sys:outl #xCF8 (sys:logior #x80000000 (sys:ash bus 16) (sys:ash dev 11)
                              (sys:ash fn 8) (sys:logand reg #xFC)))
  (sys:inl #xCFC))
```

### 14.3 Raising a syscall outcome
```lisp
(define-raw read-block-hw ((krec sys:sap) (dev sys:sap) (lba sys:word) (buf sys:sap))
  (let ((status (nvme-submit-and-wait dev lba buf)))
    (cond ((= status 0) (values))                       ; success: plain return
          ((= status 1) (sys:invoke-k krec 1 dev status))  ; :io-error
          (t            (sys:invoke-k krec 2)))))          ; :no-space
```

---

## 15. Testing and Enforcement

1. **Linter.** Each of R1-R12 has a negative test (a snippet that must fail
   to compile with that rule number).
2. **Instruction golden tests.** Every intrinsic expands to a golden byte
   sequence (checked in), verified against `sys-asm:disassemble`.
3. **Emulated run.** Raw functions without privileged instructions are run
   in the host test harness against a software model of the thread block and
   memory (OS.md 1.2 cross-compiler path) to test control flow and atomics.
4. **Fuzz + stress.** The interrupt-safe annotation is tested by delivering
   timer and IPI interrupts at random points (QEMU/hardware) while a
   `gc-stress` workload runs (GC.md 10).
5. **Static stack depth.** Reported by the compiler per function; CI fails if
   any `:interrupt-safe` function exceeds `RAW_HANDLER_STACK`.

---

## 16. Constants

| Name | Value |
|------|-------|
| `RAW_HANDLER_STACK` | 2 KiB |
| `PA_MAX_INSNS` | 256 |
| `MAX_RAW_VALUES` | 3 (4 for `sys:cpuid`) |
| default policy | `(speed 2) (safety 0) (debug 1) (sys-raw 1)` |
| restriction rules | R1-R12 (section 4) |

---

## 17. Open Issues

- The complete SIMD/AVX intrinsic list for drivers (crypto, checksums) is not
  enumerated.
- `sys:object-sap` pin-checking is only enforced in debug builds; a sound static
  analysis is future work.
- Re-entrancy rules for raw functions called both from interrupt context and
  from ordinary context (`:interrupt-safe`) need a formal lock-set analysis.
- A `define-raw-struct` syntax for bit fields (page-table entries, APIC
  registers) is sketched but not specified.

---

## 18. Cross-References

- OS.md 1.1, 2.1, 3.2, 4.2-4.5, 5, 7, 9: dialect outline, runtime vector, per-CPU block, interrupts, locks, paging.
- COMPILER.md 5.3, 5.5, 7, 9, 11: pseudo-atomic, write barrier, assembly, CPS ABI, constant table.
- THREADS.md 3, 4, 7: thread block fields, TLS, interrupt/stop state.
- GC.md 1, 4, 6.9, 9: conservative roots, card table, non-moving immobile, stop-the-world.
- REGISTERS.md 1, 3-5: registers, frames, calling convention.
- OBJECT-LAYOUT.md 2, 7, 8: tags, symbols, numbers.
- COFF.md 4, 9 and FASL.md 6, 7: sections, relocations, loader.
