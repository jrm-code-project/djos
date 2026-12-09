# Decisions D38–D40: CLC, the Common Lisp Compiler

Part of the decision log; [DECISIONS.md](../DECISIONS.md) is the index and states the rules.

CLC and its runtime, `unwind-protect` cleanups with interrupts deferred, and the metaobject protocol.

## D38. CLC: a Common Lisp compiler and runtime written in Common Lisp (STRATEGY M2; OBJECT-LAYOUT, RUNTIME)
**Problem.** The cross-compiler of `compiler.lisp` compiles a small subset
(narrow lambda lists, no multiple values, no non-local exits, no
conditions) and cannot grow into a conforming implementation; the session's
evaluator is a tree walker. DJOS needs a compiler for full Common Lisp whose
runtime library is itself compiled Lisp.
**Decision.** CLC (`clc.lisp` front end, `clc-codegen.lisp` LAP back end,
`clc-unit.lisp` COFF units) compiles Common Lisp to a single COFF member.
Its runtime is ordinary Common Lisp in `clc-runtime/` (macros, loop, boot,
lists, struct, sequences, arrays, numbers, floats, strings, types, packages,
symbols, conditions, hashtables, streams, reader, print, format), compiled
with the program into one unit; load order matters only for toplevel
evaluation. Representations: instances are other-pointers with the INSTANCE
widetag and the layout (a simple-vector: name, inherits, depth, length, slot
names, printer, extras alist, constructor) in element 0; bignums carry a sign
and base-2^30 fixnum digits, least significant first; ratios and complexes
are two-element objects; a single-float is an immediate (`bits<<32 | 5`); a
double-float object holds its high and low 32 bits as fixnums, so the
collector never sees raw bits; characters are Latin-1. Symbols have value,
function (NIL when undefined), plist, name, package and flag (keyword,
special, constant, macro) slots. `(SETF name)` functions live in the
DJOS-SYSTEM symbol `"(SETF NAME)"` (package-qualified unless NAME is in CL or
DJOS-SYSTEM). EQ/EQL hash tables hash heap objects by address and rehash when
the collection count changed. Condition slot readers look slots up by name,
since multiple parents give a slot different positions in different
subtypes. `exp` works in 128-bit fixed point and rational-to-float is
correctly rounded. The LAP assembler resolves opcodes only after its
templates are loaded (`ensure-templates!`), which made SSE instructions
usable. Tests (`CLC-QEMU`) boot each corpus of `clc-tests/` and compare
`prin1` of every form's values with SBCL's.
**Rejected.** Extending `compiler.lisp` (its subset conventions are baked into
the session and the storage stack). Writing the runtime in a restricted
dialect (the library would then not be conforming code itself). Raw 64-bit
double payloads (the collector would need non-descriptor objects).
CLOS (`clos.lisp`): a standard object is an instance whose element 0 is
its class's slot-name vector, element 1 the class and element 2 a
simple-vector of slot values; classes, slot definitions, methods and generic
functions are structures; a generic function is a closure mapped back to its
structure through an EQ table, and dispatch caches the effective method per
list of argument classes (cleared when any method or class changes).
Structure and condition classes are made lazily from their layouts.
`subtypep` (`subtypep.lisp`) normalises a type to a union of disjoint parts:
leaf kinds, numeric intervals per number kind, classes and `member` objects,
with a separate "unknown" flag, so it answers NIL NIL only when a part is
unknown. Pathnames (`pathnames.lisp`) use Unix namestrings for physical
pathnames and the standard syntax for logical ones; files live on a volume in
memory (namestring to contents), so `open`, `load` and `compile-file` work
without the storage stack; `compile-file` performs the compile-time effects
of each form and writes the source forms as its output. A literal pathname
in compiled code is rebuilt from its namestring when evaluated.
The pretty printer (`pprint.lisp`) records a logical block's output as
operations on a pretty stream and lays them out when the outermost block
ends, with full lookahead but SBCL's XP rules (a section runs to the next
newline at the same or an enclosing level and fits when it ends at or before
the margin; a block whose section fits prints on one line; fill newlines
also break after a broken line), so that layouts match SBCL's; the standard
dispatch table's functions were fitted to SBCL's output on the host.
The long form of `define-method-combination` turns the effective-method
form its body computes into a closure through `eval`, with `call-method` and
`make-method` as local macros. Compile-time code the host evaluates (macro
bodies, `eval-when`) calls CLC's `macroexpand`, `macroexpand-1` and
`get-setf-expansion` in place of SBCL's, since the environments it receives
are CLC's. Time comes from the CMOS real-time clock (taken as UTC) and the
time-stamp counter, calibrated against the clock on first use (new
primitives `%read-tsc`, `%cmos-read`).
**Limitation.** Files do not reach the data volume yet; `eval` is an interpreter
(`compile` returns its closures); `in-package` in compiled code acts only at
compile time.

## D39. Unwind-protect cleanups run with interrupts deferred (OS.md 5.5; THREADS.md 7, REGISTERS.md 5.3)
**Problem.** Deferred (L2) handlers and software interrupts such as
`interrupt-thread` run ordinary Lisp, which can make a non-local exit: a break
that aborts to the REPL, a `throw` from an interrupt, thread termination. One
that arrives during an `unwind-protect` cleanup ends the cleanup before its
remaining forms run, so a lock, a DMA buffer or a device stays claimed. Nothing
in the documents said whether cleanups can be interrupted.
**Decision.** Every cleanup runs with `INTERRUPTS_DISABLED` set, both when the
protected form returns normally and when a non-local exit unwinds through it. The
previous state of the bit is saved and restored, so nesting works. Interrupts
that arrive meanwhile stay queued (`PENDING_USER`) and run when the bit is
restored after the cleanup. On the unwinding path that is before the unwind
continues, so a handler's own exit supersedes it, as CLHS 5.2 allows for an exit
from a cleanup. A cleanup that has to block or run for long reopens interrupts
explicitly with `with-local-interrupts` (`allow-with-interrupts` marks a
`without-interrupts` body that may do so). Raw (L1) handlers and the CPU
interrupt flag are not affected (OS.md 5.4). Resources are acquired with
interrupts deferred and the `unwind-protect` already established
(`(without-interrupts (unwind-protect (progn (acquire) (with-local-interrupts
...)) (release)))`), which closes the gap between acquiring and protecting.
**Rejected.** Interruptible cleanups that each guard themselves with
`without-interrupts`: every cleanup would need it, and a missed one leaks in
rare timing windows that are hard to reproduce. Masking IF during cleanups:
raw handlers must be able to run at any time (D24).
**Status.** Not implemented yet. The kernel has no asynchronous interrupts today
(the IDT holds only the 32 exception vectors, devices are polled), so nothing
can interrupt a cleanup. CLC's `cg-uwp` (`clc-codegen.lisp`) runs cleanups with
nothing deferred, and must set and restore the bit on both paths when deferred
handlers arrive. The same goes for the session compiler's non-local exits and
for thread exit (THREADS.md 10.2).

## D40. The full metaobject protocol (RUNTIME.md 2.1; supersedes D35's rejection, closes RUNTIME.md 9)
**Problem.** D35 left the MOP at a subset and deferred the full protocol to
M7. CLC's CLOS falls short even of that subset: its classes, generic
functions, methods and slot definitions are structures, `:metaclass` is
ignored, generic functions are closures found through a table, and class
finalization, slot access and dispatch are fixed internal functions. Portable
libraries that rely on the MOP, usually through Closer-MOP, cannot run.
**Decision.** DJOS implements the metaobject protocol of *The Art of the
Metaobject Protocol* (chapters 5 and 6), as SBCL provides it in `SB-MOP`.
- The metaobjects are standard instances, and the standard metaobject classes are
  instances of `STANDARD-CLASS`, including `STANDARD-CLASS` itself. Generic
  functions are funcallable instances of `FUNCALLABLE-STANDARD-CLASS`.
- The symbols live in a package named `SB-MOP` that exports what SBCL's does,
  so code written for SBCL and Closer-MOP, and the CLC-QEMU comparison with
  SBCL, work unchanged.
- The protocols are generic and specializable: class initialization and
  finalization, instance structure and slot access, generic function
  invocation, specializers, accessor methods and dependent maintenance.
- When only the standard methods apply, the implementation keeps its fast
  paths: slots are read by index and dispatch uses its cache. User methods on
  a protocol switch only the affected classes or generic functions to the
  general path.
**Rejected.**
- The stage-2 subset of D35: it leaves out user metaclasses, which most MOP
  code needs.
- A DJOS-named MOP package: SBCL's name lets MOP code run unchanged.
**Status.** Implemented in CLC (clos.lisp).
- The metaobject classes are made by hand and then finalized: AMOP 5.3.1 plus
  the class of `EQL` specializers.
- Funcallable instances use the `CLC-FIN-TRAMPOLINE` routine of clc-unit.lisp
  and the primitives `%MAKE-FUNCALLABLE-INSTANCE` and
  `%FUNCALLABLE-INSTANCE-P`.
- `DEFCLASS` expands into `ENSURE-CLASS`, with the canonical slot
  specifications and options of AMOP 5.4.2.
- Accessor methods are made when a class is initialized.
- On the host, `DJOS-SYSTEM` imports SB-MOP's own symbols, so the runtime
  defines SB-MOP's symbols. The target's SB-MOP package exports SBCL's list,
  taken when the runtime is compiled.

## D46. Proper tail calls everywhere: both compilers, both interpreters, generic function dispatch (RUNTIME.md; COMPILER.md)

**Decision.** A call in tail position never grows the stack, so code may loop by recursion.
- **CLC** tracks tail position through IF, PROGN, LET and LET* without special bindings, and local
  BLOCKs (`*tail*`, `cg-node`). A call there replaces the frame (`emit-tail-call`): the arguments
  move to end where the function's own arguments ended, under its return address, RBP becomes the
  caller's, and control jumps to the callee with RCX = the count. The callee may take more or fewer
  arguments than the function it replaces, because every call that returns now restores RSP from
  its own frame (`set-rsp`) instead of popping its arguments. That includes the arithmetic slow
  paths, `%raw-call`, `%call-unit-entry` and the runtime's error-handler call, which now builds a
  frame of its own. A form that leaves work in the frame passes no tail position on: CATCH,
  UNWIND-PROTECT, a special binding, a non-local BLOCK, MULTIPLE-VALUE-PROG1.
- `%apply` (and so APPLY and FUNCALL, runtime functions that end in it) and MULTIPLE-VALUE-CALL in
  tail position use `emit-tail-call-counted`, the same with a count known only at run time.
- **Generic functions** need no change of their own. The discriminating function, `%dispatch`, the
  effective method, `%call-method`, the method function and its APPLY are a chain of tail calls,
  CALL-NEXT-METHOD and :AROUND methods included. Method combination keeps the last call a tail call
  where the combination allows: the primary method when no :AFTER methods follow it, and the last
  method of PROGN, AND and OR (`%combine-progn`, `%combine-and`, `%combine-or`; these now return all
  of its values, as CLHS 7.6.6.4 wants, where they used to return one).
- **The CLC interpreter** evaluates a body's last form as a tail call (`%eval-body` is a recursion,
  not a loop), and a BLOCK establishes its CATCH only when its body might leave it
  (`%block-exit-possible-p`): it says RETURN-FROM the name or mentions the name other than as an
  operator or in `#'name` (a lambda expression's body is searched), or, for NIL, says RETURN, MACROLET, or uses a local function or a non-standard macro.
  Every interpreted DEFUN body is a BLOCK, and a self-call names the function only as an operator.
- **The old compiler** already turned tail calls, FUNCALL included (closures too), into jumps. It
  gains APPLY (`compile-apply`): at most six arguments, so the spread list's length picks one call
  sequence per argument count, each with its arity check; in tail position each one jumps.
- **The old evaluator** (packages.lisp) evaluates the last form of a body, the chosen COND clause
  and the last AND/OR form as tail calls, and its APPLY and FUNCALL accept symbols and spread their
  arguments.
**Rejected.** A trampoline or a "tail call" that only reuses the frame when the argument counts
match: both fail for calls between functions of different arity, which is the common case.
**Known gap.** A global macro that hardcodes `(return-from f ...)` for an enclosing interpreted
function F, without F's name appearing in the call, leaves the block without a catch.
**Status.** Implemented. Tests: CLC-QEMU `tail-calls` (compiler) and `tail-calls-dispatch`
(dispatch, method combination, the interpreter), every case a million calls deep; kernel tests
`apply-and-tail-apply`, `closure-tail-calls` and `interpreted-tail-calls`.
