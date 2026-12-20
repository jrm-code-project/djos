# Lisp Runtime Library, Conditions, Debugging and Conformance

This document fills the gap between the machine-level specifications and the
Common Lisp that applications see: what the standard library consists of, how it
is layered onto the kernel (OS.md, HAL.md), how errors, out-of-memory and
floating-point traps surface as conditions, what debug information the compiler
emits, and how conformance is tested. Cross-references use `FILE.md N.M`.

---

## 1. Scope and Layering

The target is ANSI Common Lisp plus a defined set of extensions. The library is
loaded as cold-load FASLs (BOOT.md 8) in strict layers; each layer may use only
the layers below it.

| Layer | Contents | Restrictions |
|-------|----------|--------------|
| L0 `SYS-RAW` kernel | allocator, GC entry points, interrupts, scheduler | no allocation in raw handlers (SYS-RAW.md 4) |
| L1 `SB`-style core | types, structures, symbols, packages, sequences, arrays, hash tables, numbers, strings, characters | no CLOS dispatch, no conditions beyond `PANIC` |
| L2 conditions & I/O | condition system, restarts, streams, reader, printer, pathnames | may signal; may not need CLOS generics |
| L3 CLOS | `DEFCLASS`, generic functions, method combination, the metaobject protocol (section 2.1) | bootstrapped in two stages (section 2) |
| L4 system | `OS` package services, devices, filesystems, networking, `COMPILE`/`LOAD` | CPS APIs (COMPILER.md 9) |

`COMPILE`, `COMPILE-FILE`, `LOAD` and the assembler are part of the image
(self-hosting, OS.md 1.2); a saved image can recompile itself.

## 2. Bootstrapping CLOS and Conditions

- Cold load defines structure classes and the layouts they need (OBJECT-LAYOUT.md
  6) before any generic function exists. Early functions that must dispatch use
  `typecase` on layout ids (a switch on the 32-bit layout id).
- Stage 1 installs a minimal generic-function implementation: one
  discriminating function per generic with a per-function class-to-method cache
  (plain cached lookup); `STANDARD-OBJECT`, `STANDARD-CLASS`, `STANDARD-GENERIC-FUNCTION`,
  `STANDARD-METHOD` and method combination `STANDARD` only.
- Stage 2 rebuilds these using themselves (the metaobject protocol,
  section 2.1) and redefines the classes in place so
  that no instance is ever stranded; generic functions are funcallable
  instances (OBJECT-LAYOUT.md 8).
- Conditions: `SIGNAL`, `ERROR`, `WARN`, restarts and `HANDLER-BIND` use the
  dynamic-extent handler-cluster lists in TLS; condition classes are
  `STANDARD-OBJECT`s defined after stage 2. Before stage 2 completes, an
  error is a fatal `PANIC` with the emergency UART (DRIVERS.md 2.1).
- Redefinition of a class changes its layout; instances are updated lazily on
  next access (`UPDATE-INSTANCE-FOR-REDEFINED-CLASS`). Layout ids are never
  reused within a run (OBJECT-LAYOUT.md 6).

### 2.1 The metaobject protocol (D40)

DJOS implements the protocol of *The Art of the Metaobject Protocol* (AMOP),
chapters 5 and 6. The symbols are in the package `SB-MOP`, with SBCL's exports.

- **Metaobjects.** Classes, slot definitions, generic functions, methods,
  method combinations and specializers are standard instances of the
  metaobject classes of AMOP 5.3.1. Every one of those classes is an instance
  of `STANDARD-CLASS`, including `STANDARD-CLASS` itself.
  `FUNCALLABLE-STANDARD-CLASS` makes funcallable instances, such as generic
  functions. The slots that a standard metaobject class defines keep fixed
  positions in every subclass, and the runtime reads them by position. The
  public readers (`CLASS-NAME`, `CLASS-SLOTS`, `METHOD-SPECIALIZERS` and so
  on) are generic functions.
- **Standard instances.** A standard instance has three elements: its class,
  a simple-vector of slot values, and its wrapper, the vector of its class's
  instance slot names when the slots were made. When a class is redefined or
  its instances are made obsolete, it gets a new wrapper. An instance whose
  wrapper differs is brought up to date when it is next accessed.
- **Funcallable instances.** In CLC, a funcallable instance is a closure whose
  entry is a shared trampoline. Element 1 is the unit's
  constants, as in every closure. The trampoline calls the function in
  element 2, which `SET-FUNCALLABLE-INSTANCE-FUNCTION` sets. Elements 3 to 5
  hold the class, the slot vector and the wrapper, as elements 0 to 2 of a
  standard instance do. The collector needs no change. The native system's
  funcallable instances have a widetag of their own (OBJECT-LAYOUT.md 9.3).
- **Protocols.** All of these are generic and specializable:
  - class initialization: `ENSURE-CLASS-USING-CLASS`, `VALIDATE-SUPERCLASS`,
    `DIRECT-SLOT-DEFINITION-CLASS`;
  - finalization: `FINALIZE-INHERITANCE`, `COMPUTE-CLASS-PRECEDENCE-LIST`,
    `COMPUTE-SLOTS`, `COMPUTE-EFFECTIVE-SLOT-DEFINITION`,
    `EFFECTIVE-SLOT-DEFINITION-CLASS`, `COMPUTE-DEFAULT-INITARGS`;
  - instance structure: `SLOT-VALUE-USING-CLASS`, `(SETF
    SLOT-VALUE-USING-CLASS)`, `SLOT-BOUNDP-USING-CLASS`,
    `SLOT-MAKUNBOUND-USING-CLASS`, `STANDARD-INSTANCE-ACCESS`,
    `FUNCALLABLE-STANDARD-INSTANCE-ACCESS`;
  - generic function invocation: `COMPUTE-APPLICABLE-METHODS-USING-CLASSES`,
    `COMPUTE-EFFECTIVE-METHOD`, `COMPUTE-DISCRIMINATING-FUNCTION`,
    `MAKE-METHOD-LAMBDA`, `METHOD-FUNCTION`;
  - specializers: `EQL-SPECIALIZER`, `INTERN-EQL-SPECIALIZER`,
    `SPECIALIZER-DIRECT-METHODS`;
  - accessor methods: `READER-METHOD-CLASS`, `WRITER-METHOD-CLASS`,
    `ACCESSOR-METHOD-SLOT-DEFINITION`;
  - dependent maintenance: `ADD-DEPENDENT`, `MAP-DEPENDENTS`,
    `UPDATE-DEPENDENT`.
- **Fast paths.** AMOP 5.3.1.2 forbids a portable program to specialize the
  protocol on the standard metaobject classes, so the standard methods are
  the only ones that can apply to them. Slot access therefore bypasses
  `SLOT-VALUE-USING-CLASS` when the object's metaclass is exactly
  `STANDARD-CLASS` or `FUNCALLABLE-STANDARD-CLASS`. Dispatch is internal, with
  the per-function cache, when the generic function's class is exactly
  `STANDARD-GENERIC-FUNCTION`. Other metaclasses and generic function classes
  go through the protocol generic functions. Discrimination still caches,
  where `COMPUTE-APPLICABLE-METHODS-USING-CLASSES` gives a definitive answer.
- **`MAKE-METHOD-LAMBDA`.** `DEFMETHOD` compiles the function that the
  standard method would make. It also passes the method lambda along: a
  generic function with a `MAKE-METHOD-LAMBDA` method of its own gets that
  method's result instead, evaluated in the null lexical environment.

## 3. Standard Library Scope

| Area | Specification |
|------|---------------|
| Numbers | fixnums (63-bit), bignums (OBJECT-LAYOUT.md 9, digit = 64-bit word), ratios, single/double floats, complex; no extended floats; `SB`-compatible `DECODE-FLOAT` and rounding |
| Characters/strings | Unicode code points (21 bits) as `CHARACTER`; `BASE-CHAR` = ASCII; base-strings 1 byte/char, character strings 4 bytes/char (OBJECT-LAYOUT.md 10); normalization and case mapping from a Unicode data table built at cold-load time |
| External formats | UTF-8 (default), UTF-16LE/BE, Latin-1, ASCII; invalid input signals `STREAM-DECODING-ERROR` with `USE-VALUE`/`REPLACE` restarts |
| Hash tables | open addressing with address-based keys (`EQ`/`EQL`) rehashed after GC; weakness per GC.md 8; synchronized variants use `sys:cmpxchg` |
| Packages | as OBJECT-LAYOUT.md 7 and BOOT.md 6; package locks on all system packages |
| Pathnames | logical pathnames supported; physical pathnames map onto the VFS namespace (OS.md 11); native namestring syntax is POSIX-like with a `device` for volume names |
| Streams | Gray streams for devices and network; fd-free design: stream classes wrap the OS block/character protocols (OS.md 10, 11) |
| Reader/printer | full standard syntax, `*READ-EVAL*` defaults to `NIL` at the REPL for remote input; printer follows `*PRINT-...*` variables; circularity detection uses an `EQ` hash table |
| Random | `MT19937` default; seed from `hal:entropy` (RDRAND/RDSEED when present, else TSC jitter, HAL.md 10); the state is saved with the image but re-seeded on restore (SAVE-RESTORE.md 4) |
| Time | universal time from the RTC (HAL.md 7); time zone rule database compiled from IANA data into a static table loaded on demand; default zone UTC; `GET-INTERNAL-REAL-TIME` from the monotonic clock `hal:now-ticks` |
| Threads | `BORDEAUX-THREADS`-style API over THREADS.md: threads, mutexes, condition variables, semaphores, atomic CAS on struct slots, `SB-EXT`-style `ATOMIC-INCF` |
| Finalizers and weak objects | GC.md 8; finalizers run in a dedicated system thread |
| Profiling | statistical sampler over the timer interrupt, using the debug maps of section 5 |

### Stack-copy continuations (D146)

In `CL-USER`, `(call/cc receiver)` (also `call-with-current-continuation`)
passes a function to `receiver`. If the receiver returns normally, its
values are the result. Calling the function instead abandons the current
computation and returns its arguments from the original `call/cc`, even
if that call already returned. For example:

```lisp
(multiple-value-list
 (call/cc (lambda (leave)
            (funcall leave 17 25)
            :unreachable)))             ; => (17 25)
```

The function can be called repeatedly on the capturing Lisp thread.
Each invocation restores stack slots, special bindings and the interrupt
mask, not global assignments or mutations to shared heap objects. Use
`(dynamic-wind before body after)` with three zero-argument functions
when a resource must be acquired again on re-entry. `after` runs from
inner to outer on exit, `before` from outer to inner on entry. Neither
runs for a shared extent. Ordinary `unwind-protect` runs cleanup on each
exit but does not repeat setup on re-entry.

### Nondeterministic choice

`(amb value ...)` chooses the first value. `(amb)` rejects the current
branch and resumes the most recent choice with an untried alternative.
Search proceeds depth first, left to right. `nil` is an ordinary choice.
When no alternatives remain, `(amb)` signals `amb-exhausted`.

```lisp
(with-amb
  (let ((x (amb 1 2 3)) (y (amb 4 5)))
    (unless (= (+ x y) 8) (amb))
    (list x y)))                        ; => (3 5)
```

`with-amb` starts an independent search and discards its alternatives on
exit. Without it, choices stay available on the same thread: enter
`(+ 40 (amb 1 2))` at the listener for `41`, then `(amb)` for `42`.
`amb` is a function, so arguments are evaluated before selection. To
defer work, choose functions and call the selected one, for example
`(funcall (amb (lambda () (amb)) (lambda () :ok)))`. Backtracking
restores dynamic bindings but does not undo side effects.

### Futures (D147)

In `CL-USER`, `(future form ...)` schedules work immediately and returns
a future. `(delay form ...)` waits for the first `touch` before starting.
For an existing zero-argument function, use `(make-future thunk)` or
`(make-future thunk :parallel nil)` respectively.

```lisp
(let ((left (future (values 17 25)))
      (right (future (* 6 7))))
  (multiple-value-bind (a b) (touch left)
    (list (+ a b) (touch right))))       ; => (42 42)
```

`future?` recognizes a future. `future-ready?` reports completion without
starting work. `touch` returns all the values, including zero values, or
re-signals the saved condition. Repeated touches share the same result.
Touching a non-future returns it unchanged.

A worker or the first toucher can run the body. Capture inputs in lexical
variables rather than relying on a particular thread's special bindings.
A future cannot touch itself. Avoid cycles and do not wait for a future
while holding a lock its body needs.

## 4. Errors, Out-of-Memory and Hardware Traps

All hardware and runtime failures become conditions through one dispatch path:

| Event | Source | Condition | Restarts |
|-------|--------|-----------|----------|
| Heap exhaustion | GC.md 9 (after a full collection cannot satisfy the request) | `HEAP-EXHAUSTED-ERROR` (a `STORAGE-CONDITION`) | `ABORT`; `RELEASE-RESERVE` (frees the emergency reserve, below) |
| Control-stack exhaustion | guard page (THREADS.md 5, OS.md 4.6) | `CONTROL-STACK-EXHAUSTED` | `ABORT`; the guard re-arms when the stack unwinds below the page |
| Binding/alien-stack exhaustion | guard pages | `BINDING-STACK-EXHAUSTED`, `ALIEN-STACK-EXHAUSTED` | `ABORT` |
| Integer divide by zero | `#DE` | `DIVISION-BY-ZERO` | `USE-VALUE` |
| FP invalid/overflow/divide-by-zero/underflow/inexact | MXCSR | `FLOATING-POINT-*` | `USE-VALUE`; traps are unmasked per-thread by default for invalid/overflow/divide-by-zero and masked inside `sys:float-traps-masked` (SYS-RAW.md 6.7) |
| Undefined function / unbound variable / type or arg-count error | trap entries (REGISTERS.md 8) | standard CL conditions | `USE-VALUE`, `STORE-VALUE`, `CONTINUE` |
| Page fault on an unmapped address | OS.md 4.2 | `MEMORY-FAULT-ERROR` (or fatal panic in raw code) | `ABORT` |
| Device error | DRIVERS.md, HAL.md 12 | the CPS error continuations; the CL layer wraps them as `DEVICE-ERROR` for stream use | per call |

**Emergency reserve.** At boot the collector sets aside `RESERVE_PAGES` (default
64 pages = 2 MiB) in dynamic space, outside normal allocation. Heap exhaustion
signals `HEAP-EXHAUSTED-ERROR` with that reserve available to the handler so
that the debugger or a cleanup form can run; a second exhaustion while the
reserve is released is fatal (`PANIC`, BOOT.md 11).

**FP environment.** MXCSR is part of the thread context (THREADS.md 9). New
threads inherit the creator's rounding mode and trap mask; the context switch
saves and restores MXCSR and x87 control words; interrupt handlers run with
all FP exceptions masked and do not use XMM registers except in the saved
context (OS.md 4.2).

## 5. Debug Information

The compiler emits, per code object, a `debug-info` structure (a boxed constant
of the code header, OBJECT-LAYOUT.md 8) so that the debugger, profiler and
backtrace work without the source:

1. **Function map**: for each simple-fun, name, lambda list, arg-count info,
   entry offset, and the frame layout (which stack slots hold Lisp objects).
2. **PC map**: a compressed (delta-encoded varint) table of
   `(pc-offset, source-form-path)` pairs; for LAP-assembled functions the
   fourth return value of `assemble` (LAP.md 12.9).
3. **Variable map**: for each variable, its name, storage (register or
   frame offset) and the live pc range, for the debugger's `FRAME-VARIABLE`.
4. **Safepoint/call-site map**: pc offsets of return addresses with the live
   register/stack-slot set (used for precise stack scanning in later work; the
   current GC scans conservatively, GC.md 6.2).
5. **Source location**: pathname, file position and form-number of the
   toplevel form, when compiled with `COMPILE-FILE`.

Backtraces walk RBP chains (REGISTERS.md 3); return addresses are mapped to
code objects through the immobile-space object table (GC.md 6.9). The `debug-info`
is stripped by the save option `:purify-debug` (SAVE-RESTORE.md 3) and by
`(declaim (optimize (debug 0)))` per function. The `debug` quality maps
to: 0 = function map only; 1 = + PC map; 2 = + variable map for arguments;
3 = all variables kept live and tail-call merging disabled.

The debugger (`INVOKE-DEBUGGER`) runs on the REPL console (DRIVERS.md 2.1,
2.2) or a remote stream; a `*DEBUGGER-HOOK*` is honoured. In the absence of a
console it prints the backtrace to the emergency UART.

### Named function advice (D131)

At the DJOS listener, use `add-advice`, `list-advice` and `remove-advice` with
a global function name, including a `(setf accessor)` name. Registrations
apply to all threads. For example:

```lisp
(defun divide-parts (n d) (floor n d))
(add-advice 'divide-parts :entry 'inputs
  (lambda (args) (format t "~&Dividing ~S~%" args)))
(add-advice 'divide-parts :exit 'outputs
  (lambda (args results) (format t "~&~S gave ~S~%" args results)))
(add-advice 'divide-parts :around 'guard
  (lambda (next args)
    (if (zerop (second args)) (values :undefined nil) (funcall next))))
(divide-parts 17 5)                   ; prints both events; returns 3 and 2
(divide-parts 17 0)                   ; skips both events; returns :UNDEFINED and NIL
(list-advice 'divide-parts)
(remove-advice 'divide-parts :around 'guard)
```

`(add-advice name kind id function)` returns the symbolic ID. Reusing an ID
within one kind replaces the hook in place. `list-advice` returns fresh
`(kind id function)` lists in registration order; `remove-advice` returns
true only when it removed a hook. `trace` uses a private around hook, so
`untrace` leaves user advice in place and vice versa.

The newest around hook runs first. `(funcall next)` passes the current
arguments inward; `(funcall next new-args)` substitutes a proper list,
including NIL for no arguments. Use NEXT only during the hook. Calling it
twice invokes the remaining chain twice. Each call that reaches the target
runs entry hooks oldest first and, **only on normal return**, exit hooks
newest first. Treat argument and result lists as read-only. No values
means NIL in the result list position; one NIL means `(nil)`. Entry and exit
return values are ignored. Around hooks determine their caller's values.
Errors and nonlocal transfers propagate normally.

The call uses the chain installed when it started. Changing advice from a
hook affects subsequent calls, including recursive calls by name. Redefining
the function retains advice; `fmakunbound` and conversion to a macro clear it.
Methods can be added to or removed from an advised generic function without
changing its identity. Existing references and aliases to that generic
function see the same advice; register and manage it through one owning name.
Ordinary closures captured before installation still call the original.

Advice intercepts runtime dispatch, not lexical bindings, inline code,
open-coded operations or raw kernel entries. Special operators, macros,
undefined functions and the definition/locking machinery itself cannot be
advised. A hook calling its own target by name enters the advice again.
Entry-only advice and around hooks forwarding NEXT in tail position preserve
proper tail recursion (D46). Exit advice, TRACE's return printing and around
hooks with work pending after NEXT may retain a frame per call.

## 6. Packages, Systems and Versioning

- A **system definition** facility (ASDF-compatible subset) is part of L4 and
  loads FASLs through the linking loader (FASL.md 7). FASL compatibility is
  governed by the three hashes of README.md (`abi_hash`, `layout_hash`,
  `feature_hash`), checked on every load; a mismatch refuses the load with a
  `FASL-INCOMPATIBLE-ERROR`.
- **API versioning.** The OS API (`OS-API`, OS.md 6) carries a version
  `(major . minor)` in the runtime vector (OS.md 2.1). A minor increment only
  adds; a major increment may remove or change continuations. FASLs record the
  OS-API major they were compiled against (a section-1 header field, FASL.md 4)
  and are refused if it differs.
- Package locks protect `COMMON-LISP`, `SYS-RAW`, `OS`, `HAL`, `SB`-style
  system packages; unlocking requires an explicit `WITHOUT-PACKAGE-LOCKS`.

## 7. Conformance and Testing

| Suite | Purpose | Gate |
|-------|---------|------|
| ANSI test suite (the public `ansi-tests`) | CL conformance of L1-L3 | pass rate tracked per milestone (STRATEGY.md 2) |
| Layout/ABI golden tests | field offsets, widetags, forwarding markers vs. tables in README.md | every build |
| GC stress | randomized allocation with verification mode (GC.md 10) | every build |
| LAP golden bytes | instruction encodings vs. a reference assembler (LAP.md 13) | every build |
| Differential tests | native driver vs. NT driver (WINDRV.md 12.2), HAL on real vs. emulated hardware | per driver |
| Save/restore round trip | SAVE-RESTORE.md validation list | every milestone exit |

Tests run on the host first (QEMU/OVMF with `-device` set per DRIVERS.md 17),
then on real hardware; each CI run saves the serial log.

## 8. Security Model Beyond OS.md 15

The single-address-space design gives no hardware isolation; the Lisp-level
model is therefore:

- **Capabilities** are unforgeable instances created by the owning package;
  `SYS-RAW` is unavailable to untrusted code because the `SYS` and `SYS-RAW`
  packages are locked and untrusted FASLs are refused if their code section
  contains instructions outside the compiler's emitted subset (the loader's
  verifier, FASL.md 7.4, rejects `syscall`, `wrmsr`, port I/O and `lgdt` in
  non-system FASLs).
- Remote loading of FASLs requires a signed bundle (an authenticated
  `.lsig` section; algorithm chosen at implementation time, hash covers all
  sections).
- NT drivers remain trusted (WINDRV.md 14).

## 9. Open Questions

- Whether to ship a Unicode normalization table in the base image or load it on demand.
- Concurrent finalizers vs. at-GC-end finalization.

---

## 10. References

- OBJECT-LAYOUT.md 6-10, REGISTERS.md 3, 8, THREADS.md 5, 9, GC.md 6.2, 6.9, 8-10.
- OS.md 1.2, 2.1, 4.2, 4.6, 6, 10, 11, 15.
- HAL.md 7, 10, 12; DRIVERS.md 2.1, 17; COMPILER.md 9; LAP.md 12.9, 13.
- FASL.md 4, 7; SAVE-RESTORE.md 3, 4; WINDRV.md 12.2, 14; STRATEGY.md 2.
