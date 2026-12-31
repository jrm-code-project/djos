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
primitives `read-tsc`, `%cmos-read`).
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
**Status.** Implemented for CLC (D135). The thread's interrupt mask is a depth,
not a bit. `cg-uwp` masks before unlinking the cleanup on fall-through; the
unwinder runs each cleanup at its saved depth plus one, restoring the target's
depth on arrival. `with-interrupts` explicitly reopens delivery.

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
  `FUNCALLABLE-INSTANCE-P`.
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
- **Generic functions** need no change of their own. The discriminating function, `dispatch-generic-function`, the
  effective method, `invoke-method`, the method function and its APPLY are a chain of tail calls,
  CALL-NEXT-METHOD and :AROUND methods included. Method combination keeps the last call a tail call
  where the combination allows: the primary method when no :AFTER methods follow it, and the last
  method of PROGN, AND and OR (`combine-progn`, `combine-and`, `combine-or`; these now return all
  of its values, as CLHS 7.6.6.4 wants, where they used to return one).
- **The CLC interpreter** evaluates a body's last form as a tail call (`eval-body` is a recursion,
  not a loop), and a BLOCK establishes its CATCH only when its body might leave it
  (`block-exit-possible?`): it says RETURN-FROM the name or mentions the name other than as an
  operator or in `#'name` (a lambda expression's body is searched), says MACROLET, uses a
  non-standard macro that could introduce a named exit, or, for NIL, says RETURN.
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

## D60. Bulk bytes and text: one-subscript AREF, REPLACE by index, file streams over octets and strings (D59; RUNTIME.md)
**Problem.** Measured on the target, a megabyte through any byte or text path cost 1.5-2.5 s. Each
element went through general code:
- `aref` with one subscript on an `array-header` (every `(unsigned-byte 8)` array, every adjustable or
  fill-pointered vector) consed its `&rest` subscripts, applied `array-row-major-index` (which copies
  the dimensions) and dispatched in `row-major-aref`; `(setf aref)` also checked the element type with
  `typep`.
- `replace` made a list of the whole source, then stored each element.
- `adjust-array` copied element by element through `apply` with reversed subscript lists.
- `vector-push-extend` called `fill-pointer` and `array-dimension`, which check and copy.
- A file stream held its contents in a general vector, 8 bytes per byte, written and read one element
  per call; `close` scanned and copied it, and a mounted volume converted it to octets again.

**Decision.**
- **`aref` / `(setf aref)`**: one subscript into a simple vector, a simple string, or a non-displaced
  rank-1 `array-header` in range goes straight to its data: `%octet-ref`/`%octet-set` (which checks the
  value is a byte), `svref`/`%svset` for element type T, and `schar`/`%set-schar` for characters.
  Everything else, including element types like `fixnum`, takes the general path with its checks and
  errors.
  - The lambda lists are `(a &optional (i nil i-p) &rest more)`.
  - On the target, 1M calls cost the same with any of the lambda-list shapes measured (4-13 ms).
- **`replace`** between vectors goes by index:
  - octet data to octet data, and character data to character data, through the primitives
    (`%octet-data`, `%string-data`);
  - a string's path is used only when every character fits the target;
  - overlapping regions of one object copy backwards;
  - lists keep the old path.
- **`adjust-array`** of a vector copies by index, past the fill pointer. **`vector-push-extend`**
  reads the header's slots.
- **File streams:**
  - `data` is an adjustable octet vector for a byte stream (element type a subtype of
    `(unsigned-byte 8)`) or for reading a file whose contents are octets (a text stream decodes
    them as UTF-8). It is a character string for a text stream over a string or a new file, and a
    general vector otherwise.
  - `close` stores octets or a string as they are, and `contents-octets` passes octets through.
  - `read-sequence`/`write-sequence` on a byte file stream copy in one call.
  - `read-line` on a character file stream scans the data for the newline and copies the line. Over
    octets this holds while the line is ASCII, and a byte of 128 or more falls back to the decoding
    path.
  - `write-string` on one copies the range and sets the column from its last newline.
  - The stream closures read the fill pointer from the slot.

**Result.** On the target, per megabyte:

| Operation | Before | After |
|---|---|---|
| `write-sequence` | 2292 ms | 163 ms |
| `read-sequence` | 1601 ms | 15 ms |
| `store-file` on LFS | 1997 ms | 201 ms |
| `lfs-file` | 1445 ms | 195 ms |

600 KB of text written and read back by line: 2256 ms before, 382 ms after.

**Limitation.**
- Byte-at-a-time `write-byte`/`read-byte` still go through the stream closure, and `write-byte`
  calls `subtypep` through `binary-stream-p`.
- `read-char` and the reader take a character at a time.
- Copies stay element loops over the primitives, not a native block move.

## D74. CLC's intermediate representation is formal, and each phase over it has its own file (D38, D42, D46; COMPILER.md)
**Problem.** CLC's IR was implicit. Nodes were lists headed by a keyword, described by one comment
and read with `second`, `third` and `destructuring-bind`. Conversion did more than convert: it found
closed-over and assigned variables, built each function's free list, decided which exits were
non-local (from environment entries that marked function and dynamic-state boundaries) and gave
`load-time-value` forms constant slots in the code generator's tables. The code generator kept its
frame positions and labels in the same structures as the scoping information. Nothing checked that
a tree was well formed.
**Decision.**
- **The IR** (`clc-ir.lisp`) is a tree of nodes, one structure per kind, made by `define-node`. Each
  field has a declared type (`:node`, `:nodes`, `:items`, `:var`, `:blk`, `:datum`, ...), and the
  children are the fields of node types in evaluation order. There are 26 kinds: `const`,
  `ltv-ref`, `ltv-init`, `ref`, `set`, `gref`, `gset`, `if`, `seq`, `bind`, `mvbind`, `closure`,
  `call`, `gcall`, `gfun`, `prim`, `block`, `return`, `tagbody`, `go`, `catch`, `throw`, `uwp`,
  `mvcall`, `mvprog1` and `progv`. A node's `kind` is a keyword, and the code generator dispatches
  on it with `ecase`, as before.
  - Nodes share binding objects: `var`, `fn`, `blk`, `tb`, `tag` and `ltv-cell`. Their fields are
    grouped by the phase that sets them: conversion (scoping), analysis, and code generation (frame
    slot, labels, an `exit-point`).
  - Node fields are read-only, except the two analysis fields (`return`'s and `go`'s `id`).
  - `map-children` walks any node. `ir-sexp` prints a tree as a list. `verify-ir` checks a root
    function's tree. Each field must hold its type. Variables, blocks and tags must be used only in
    their scope, from their owner or a function inside it. A variable is bound once, and a
    tagbody's tags are its own. With `:analyzed`, the analysis must agree with the tree.
- **The phases** are separate, in pipeline order:
  - **Toplevel processing** (`clc.lisp`) handles the compile-time environment and macroexpansion.
    Lexical environments are now pure name scopes, without `(:lambda fn)` or `(:dynamic)` entries,
    and `lookup` returns only the entry.
  - **Conversion** (`clc-convert.lisp`) turns source into IR. A `load-time-value` makes an
    `ltv-cell`.
  - **Analysis** (`clc-analyze.lisp`) is one walk per root function, closures included, in
    evaluation order. It finds captured and assigned variables, builds free lists (in order of first
    reference, as before) and marks non-local exits. An exit is non-local when it leaves its
    function or crosses a dynamic-state boundary of its own: the body of a special binding, a CATCH
    or a PROGV, or UNWIND-PROTECT's protected form. Its identity variable is now named by
    `make-symbol` rather than `gensym`, so that running the analysis later does not change later
    gensym names, which reach the constant data.
  - **Code generation** (`clc-codegen.lisp`).
  - `clc-unit.lisp` runs the phases over all of a unit's root functions (the toplevel function, raw
    functions, the constant builder). Between conversion and code generation it gives the
    load-time-value cells their constant slots, in the order of their forms, and it runs
    `verify-ir` before and after analysis when `*verify-ir*` is true.
- **The code is unchanged.** With the identity variables' names fixed first, the restructured
  compiler gives byte-identical COFF objects for the genesis unit, every warm module, the
  single-unit runtime, the 20 corpora and the 62 Quicklisp, ASDF and port units.

**Rejected.**
- Dispatching on structure types (`etypecase`) instead of a kind keyword: the target compiles
  the compiler, and type dispatch there costs more than `ecase` on a keyword.
- Keeping the code generator's annotations in hash tables keyed by binding objects: the target's
  EQ tables on moving objects cost more than a field. The fields stay, grouped and documented as the
  code generator's.

**Relation to COMPILER.md.** This is CLC's tree IR, not COMPILER.md's IR1 (a continuation-based
flow graph). An optimizer or a lowering to IR1 would be a new phase between analysis and code
generation, over these structures.

**Status.** Implemented. Tests: CLC host tests `ir-closure-analysis`, `ir-exit-analysis`,
`ir-sexp-shape`, `ir-verifier-rejects` and `ir-verifies-runtime` (the single-unit runtime and every
corpus, verified before and after analysis). CLC-SELFHOST checks that the target compiles the new
files to the same fixed points.

## D75. An optimization phase between analysis and code generation (D74)
**Problem.** CLC generated code from the tree as conversion made it. Macroexpansions and lambda
lists leave much behind that costs instructions and frame slots:
- temporaries bound to other variables or to constants;
- `(if (not x) ...)`, which builds T or NIL only to test it;
- tests that are constants after expansion;
- nested PROGNs with literal statements;
- the implicit BLOCK of every DEFUN, and unused local functions.

**Decision.** `clc-optimize.lisp` rewrites an analyzed root function's tree, closures included.
It works in rounds, each a simplification and then a pruning, until a round changes nothing (at
most 16). Then it clears the analysis fields and runs the analysis again, so code generation gets
free lists and non-local exits that match the final tree.
- **Simplification.**
  - Copy and constant propagation. A lexical variable that is never assigned and that a BIND binds
    to a CONST, or to a REF of another never-assigned variable, is replaced by that node (the
    `substitute` field) wherever it is referenced, in closures too. A closure then no longer closes
    over it.
  - An IF on a constant test becomes the chosen branch.
  - An IF on `(not x)` or `(null x)` becomes an IF on `x` with the branches exchanged.
  - A SEQ as IF's test leaves its statements before the IF.
  - SEQs are flattened, and their statements other than the last are dropped when they can neither
    have an effect nor signal: CONST, REF, LTV-REF, CLOSURE.
- **Pruning,** from use counts taken after the simplification (`uses`, `returns`):
  - A BIND drops a lexical variable that has no REF or SET and whose init can be dropped. A BIND
    left with none becomes its body.
  - A BLOCK that no RETURN exits becomes its body.
- **Never changed.** Calls (of primitives too), global references and assignments, special
  bindings, multiple-value forms and exits are never removed or moved, so redefinition, rebinding
  and the place an error is signalled are as in the source.
- **The IR gains:**
  - `map-node`, which rebuilds a node with new children through the constructor `define-node`
    now registers;
  - the optimization fields: var `uses` and `substitute`, blk `returns`.
- **Pipeline.** `prepare-function` (clc-unit.lisp) runs it after the analysis when `*optimize*` is
  true (the default), with `verify-ir :analyzed t` after it when `*verify-ir*` is true.

**Result.**
- The single-unit runtime's COFF object shrinks from 12,985,427 to 12,066,582 bytes (7.1%).
- Host compile time is unchanged (about 3 s).

**Rejected.**
- Folding primitive calls on constants: arithmetic would have to reproduce the target's overflow
  to bignums, and most primitives can signal.
- Dropping unused bindings whose init is `%arg` or another primitive: some primitives signal, and
  keeping the rule to effect-free node kinds keeps it obviously safe.
- Inlining a FUNCALL of a LAMBDA: conversion lowers a lambda list to `%arg` primitives in the
  function's own frame, so inlining needs a lambda-list conversion of its own. Left for later.

**Status.** Implemented. Tests: CLC host tests `optimizer-rewrites`, `optimizer-keeps`, and
`ir-verifies-runtime` (verifies after optimization too). The CLC-QEMU corpora compare the
optimized code's results with SBCL's, and CLC-SELFHOST checks that the optimizing compiler reaches
its fixed points on the target.

## D76. The optimizer inlines LAMBDAs called in place and local functions called once (D75)
**Problem.** D75 left `((lambda ...) args)`, `(funcall (lambda ...) args)` and calls of local
functions as calls. Each one allocates a closure, makes a frame, checks the arity, copies the
arguments, and can turn an exit to an enclosing BLOCK or TAGBODY into a non-local one, with an
unwind entry on the stack. D75 rejected inlining because conversion lowers a lambda list to
primitives that read the function's own frame.

**Decision.** `clc-optimize.lisp` simplifies a CALL whose callee is a CLOSURE node, or a REF of a
local function, by inlining it.
- **Local functions qualify** when the variable is never assigned, is bound by a BIND to a CLOSURE,
  and has one use, which is this call. Use counts are now taken at the start of each round too.
  A function that a propagated copy names is excluded, so no body is ever placed twice. LABELS
  functions are assigned variables, so they are excluded, which also rules out recursion.
- **The body replaces the call** (`inline-body`), inside a BIND of new variables (named `ARG`) to
  the arguments, which are still evaluated once, in order:
  - `%arg k` becomes the k-th of those variables (or NIL in a branch that cannot run);
  - `%arg-supplied-p k` and `%nargs` become constants;
  - `%rest-list k` becomes a chain of `cons` primitives, a fresh list each time.
- The variables, blocks and tagbodies of the body, and the closures it makes, are re-owned by the
  calling function. The re-analysis then finds exits that have become local, and closures that
  capture the caller's variables.
- An inlined local function's binding is dropped at once.
- **Not inlined:**
  - a raw function;
  - an argument count the lambda list refuses, which keeps the call so that it signals at run time;
  - a frame primitive with an index that is not a constant integer.
- **The next round cleans up.** Propagation dissolves the parameters' bindings (the new variables
  are never assigned). Constant `%arg-supplied-p` tests fold, so a missing optional argument costs
  only its default.
- **Dead code.** Statements after a RETURN, GO or THROW in a SEQ are dropped.
- This supersedes D75's rejection of inlining.

**Result.** The runtime has no call of these kinds, and its object is unchanged. Its local calls
are of FLET functions used more than once, LABELS functions, and functions passed as arguments.
Elsewhere:

| Code | Sites inlined | Size before (D75) | Size after |
|---|---|---|---|
| The 20 corpora (before `inlining`) | 43 | 4,227,092 bytes | 4,200,585 bytes (−0.6%) |
| The Quicklisp, ASDF and port units | 36 | 14,819,751 bytes | 14,766,011 bytes (−0.4%) |

**Not done.**
- Non-recursive LABELS functions called once.
- Local functions called more than once: copying a body needs fresh binding objects.

**Status.** Implemented. Tests:
- CLC host test `optimizer-inlines`;
- a new corpus `clc-tests/inlining.lisp`, checked against SBCL. It covers each kind of parameter,
  argument order, arity errors still signalled, multiple values, special parameters, closures over
  inlined parameters, the exits made local, a million-deep tail loop through an inlined lambda, and
  local functions called once, twice or passed as values.

## D77. The optimizer inlines LABELS functions called once and drops LABELS functions never called (D76)
**Problem.** D76 inlined FLET functions called once, but not LABELS functions. LABELS converts to
`(bind (f ...) (nil ...) (seq (set f closure) ... body))`, so its functions are assigned variables,
and D76's rule wants variables that are never assigned. An unused LABELS function was never
dropped either: its assignment counts as a use.

**Decision.**
- **Recognizing LABELS.** `labels-functions` recognizes LABELS's shape: a BIND of variables to NIL
  whose body starts with one SET per variable, in order, each to a CLOSURE.
- **Which functions.** A LABELS function is inlined at its call (`inline-body`, as in D76) when:
  - its uses are exactly two, its SET and that call;
  - its body, nested closures included, refers to no function of its LABELS (`refers-to-any?`).

  This rules out self- and mutual recursion, and inlining one of them never makes another
  recursive. Inlining can still enable a later one: in `(labels ((f () (g)) (g () 1)) (f))`, G is
  inlined into F, after which F refers to no function of its LABELS and is inlined in the next
  round. The call cannot run before the assignment, because the SETs only make closures.
- **Removing it.** The inlined function's variable and SET go (`remove-functions`). A SET reached
  after its function was inlined, earlier in the same round, simplifies to NIL and is dropped as a
  statement.
- **Pruning.** A LABELS function whose only use is its SET is dropped with it, so chains of unused
  helpers go round by round.

**Result.**
- The runtime is unchanged. Its 41 LABELS functions are 34 recursive ones and 7 non-recursive ones
  called two or more times, so none qualifies.
- The Quicklisp, ASDF and port units gain 9 inlined sites (45 against 36) and shrink from
  14,766,011 to 14,761,322 bytes.
- The corpora other than `inlining` are unchanged.

**Not done.** Copying a body into several call sites, which needs fresh binding objects for each
copy.

**Status.** Implemented. Tests: CLC host test `optimizer-inlines-labels`, and LABELS forms added to
corpus `inlining`:
- a helper called once, and a chain of helpers;
- an unused function that would signal;
- self- and mutual recursion, one a million deep;
- a function called twice, and one called through `#'` with keys;
- closures made in a loop;
- RETURN-FROM its own block, and GO out of it.

## D81. An interactive debugger in the listener; the condition system stays as it is
The commands, the display and the prompt described here are as of 2026-12-24; D208 replaced them.

**Problem.** A spec of the Common Lisp condition system (CLHS chapter 9) asked for its machinery:
- two-phase handling: handlers run without unwinding, and a handler that returns declines;
- `handler-bind`, a `handler-case` that unwinds before its clause, and restarts;
- an interactive debugger with restart selection, backtrace, frame motion, variables and return
  from a frame.

CLC's runtime already had the machinery in `conditions.lisp` and `macros.lisp`, and passes the
ANSI suite's conditions chapter:
- `signal` binds `*handler-clusters*` to the older clusters while a handler runs;
- `handler-case` unwinds before its clause;
- `cerror`, `warn` with `muffle-warning`, `compute-restarts`, `find-restart`, `invoke-restart`,
  `invoke-restart-interactively` and `with-condition-restarts` all exist.

What it lacked was the debugger. `invoke-debugger` printed the condition and threw to the top
level (or halted), `break` only printed, and the listener caught every error with `handler-case`,
so no handler ever saw the stack of the error.

**Decision.** Runtime file **`clc-runtime/debug.lisp`** (a warm module after `system`).
- **When it runs.** `invoke-debugger` calls `run-debugger` after `*debugger-hook*`, but only where
  `*debugger-interactive*` is true. The listener binds it around each form, which now runs under
  an `abort` restart ("Return to the listener.") instead of a `handler-case`. Everywhere else
  (tests, threads, boot scripts) an unhandled condition is reported and unwound as before.
- **BREAK.** It enters the debugger with a `continue` restart ("Return from BREAK.") where the
  debugger is interactive, and only reports elsewhere.
- **Levels.** The debugger prints the condition and the numbered restarts, then reads lines at
  the prompt `N] `, N being the nesting level. Each level adds an `abort` restart ("Return to
  debugger level N."), and an error in a form typed there enters level N+1. The display lists
  the restarts outside the level, innermost first, with every level's `abort` (until 2026-12-24 only
  the listener's).
- **Commands.** A number invokes that restart interactively. `:b [n]` is the backtrace,
  `:up`/`:down`/`:frame [n]` move or show the current frame, `:e` shows the condition again, and
  `:a` invokes the innermost `abort` outside the level, which goes back to the level below and shows
  its condition again (until 2026-12-24 the outermost). Anything else is evaluated and its values
  printed. End of input returns, and `invoke-debugger` then reports as before.
- **Backtrace.** It walks the RBP chain. Every CLC function opens its frame with `push rbp; mov
  rbp, rsp`, so the walk stays below the thread's `control_stack_high` and reads only stack words.
  New primitives give it the pointers: `%frame-pointer`, `control-stack-high` and `%stack-object`.
  - Each frame is named by its return address, the function it lies in: the nearest entry at or
    below the address in a table of every global function's entry (symbols and SETF functions,
    read from `[closure+5]`, re-read if a collection intervenes).
  - Each linked unit's start (from the unit table, static root slot 12) marks code before its
    first global function, its top-level forms, and its end marks code that is no unit's. So code
    outside any named function shows as "(a toplevel form)" or `??` instead of borrowing a
    neighbour's name.
  - `backtrace-names` returns the same names to programs.
  - `:b`, `:frame`, `:up` and `:down` show calls such as `(foo "test")`
    with live locals below. `:v` shows named arguments and locals. The `DBG1` trailer in
    each new CLC unit maps code ranges to parameter names, frame slots
    and closure captures. The debugger uses the caller's saved RBP and
    the last byte of the call to select the scope. It follows shared
    value cells, skips optimized-away locals and never guesses at the
    layout of raw code or older units.
- **Frame transfers.** `:restart` re-enters the selected closure with the
  original argument words. `:return form` (`:r form`) evaluates in the
  debugger and returns all values directly to the selected call's caller.
  The target must be on the listener thread inside the listener boundary.
  `DBG1` kind 0, index 3 identifies the saved entry interrupt mask at
  `[RBP-32]`; old kind-0 index-0 frames remain inspectable, not resumable.
  Raw and restricted functions do not advertise a frame.
  `%debug-frame-exit` passes the aligned frame pointer in R8 with bit 1
  set (bit 2 requests restart). `clc-unwind` removes entries below that
  boundary, running the same cleanups as for a throw. At the boundary it
  unbinds younger special bindings, re-arms the stack limit and restores
  the entry mask. Returning uses the normal multiple-value convention;
  restarting reuses the original return address, closure and argument count.
  Neither operation needs a catch record at each call.

**Not done.**
- Lambdas are named after the global function whose code precedes theirs, and frames replaced by
  tail calls (D46) do not appear.
- Code the listener evaluates is interpreted (`compile` is the identity), so its frames are the
  interpreter's (`eval-compound`, ...); code from `compile-file` has frames of its own.

**Result.** CLC-QEMU `genesis-disk-listener` (34 checks) passes under WHPX. In the listener:
- an error two calls deep in code compiled from a file shows its backtrace, F1 then F2 then
  `LISTENER`;
- a form evaluated in the debugger prints 42;
- a nested error enters level 2, and `:a` twice returns to the listener;
- a `use-value` restart with an `:interactive` function returns 99;
- `break` continued returns NIL.

## D94. Inline LAP: `%lap`

**Status.** Proposed; built (2026-12-12, validation-clc.md).

**Context.** A routine that needs a few machine instructions (a compare-and-swap, a fence, a
privileged register) gets a one-off `defprim` in `clc-codegen.lisp` or lives as LAP in
`kernel.lisp`. Either way the compiler or the kernel changes for each one.

**Decision.** `(djos-system::%lap inputs output &rest instructions)`, a special form of CLC:
- **Inputs**, `((register expression [:raw]) ...)`: the expressions are evaluated left to right,
  as arguments are, then loaded into their registers. All but the last are pushed, the last moved
  to its register, the others popped into theirs, so any number of distinct registers works.
  The registers allowed are RAX, RBX, RCX, RDX, RSI, RDI and R8-R11; CLC keeps nothing live in
  them across a primitive. `:raw` untags a fixnum (`sar`) inside the pseudo-atomic section; an
  input without it arrives as a Lisp descriptor.
- **Output**: `nil` (the form's value is NIL) or `(register [:raw])`: the register's contents are
  the value, moved to RAX; `:raw` tags it as a fixnum (`shl`) inside the section. Options follow
  it: `:pa t` (the default) wraps the instructions, the untagging and the tagging in one
  pseudo-atomic section; `:pa nil` does not.
- **Instructions** are LAP forms that clc-asm encodes, `(:label name)` included; what it has no
  mnemonic for can be `(:data :byte ...)`.
- **A prim node**, as `%raw-call` is: `(%lap spec input ...)` with the spec a constant the code
  generator reads. The IR, the analysis and the optimizer need no change: they already walk a
  prim's arguments, and a prim is never pure, so a `%lap` used only for its effect is never
  dropped. It is one of `*frame-primitives*`, which get no function of their own.
- **Labels** the instructions define are renamed (`new-label`) at every emission, references
  included, so inlining and macros can repeat a `%lap`; other labels (`:klock`, an export) stay.
- **Refused at compile time**: a register not in the list above; RSP, RBP and R12-R15 as an
  instruction's destination; a label named like a register; more pushes than pops or fewer;
  under `:pa t`, `cli`, `sti`, `hlt`, `iretq`, a move to a control register and `(call :klock)`.
- **Compiled code only**: the interpreter signals an error for `%lap`.
- The author's: under `:pa t`, no call that allocates or can collect; a raw value left in a
  register or on the stack outside the section must not look like a heap pointer.

**Alternatives.**
- *A node kind of its own* (`define-node :lap`): the IR's walkers, its verifier and the
  optimizer's rules would all learn it, for what the prim node already gets right.
- *Inputs only in `cg-args`'s registers* (RAX, RCX, R9, R10): fewer moves, but every body would
  start by moving values where its instructions want them.
- *Leaving tagging to the body*: every existing `defprim` untags and tags by hand, and a mistake
  hands the collector a raw integer.

**Consequences.**
- One-off primitives can be written where they are used. Moving existing `defprim`s to `%lap`
  changes the runtime's bytes and is a step of its own.
- Without a use of `%lap`, the runtime, corpora and Quicklisp units compile to the same bytes.

## D131. Named function advice without call-site instrumentation (D40, D46, D81)

**Problem.** TRACE saved and replaced a function cell, then restored the old
definition on UNTRACE. This could discard a redefinition, and generic dispatch
needed a separate map back from tracing closures to generic functions.

**Decision.** Publish a complete chain per named definition. The bootstrap
definition writer in `boot.lisp` handles compiled DEFUN and macro installation
before the warm runtime exists. After `threads`, `advice.lisp` installs the
writer that also handles changes through FDEFINITION. A mutex serializes
registry changes, never invocation. Already running calls retain their
snapshot. TRACE is a private around hook. Ordinary functions use the same
function cell as before; generic functions keep their identity and install
the chain in their funcallable slot, rebuilding it on discriminator changes.

**Consequences.** No extra check on unadvised calls. With no exit hooks the
core tail-applies its target; a tail call to NEXT is a tail call through
every adapter. Only a normal-return observer needs to collect and replay
values. A previously captured ordinary function does not follow its name,
but a captured generic function follows changes to its discriminator.
RUNTIME.md section 5 specifies ordering, replacement and removal.

## D146. Stack-copy continuations

`call/cc` captures the caller by copying TLS and the live stack from the
capture helper's frame pointer to the thread's stack top. A simple vector
keeps the descriptors visible to the moving collector; the copy dirties
every destination card. Invocation restores a fresh working copy at the
same addresses, so frame links, binding records and exit targets need no
relocation. Only the original thread can invoke it. Kernel-lock sections,
alien stacks and ring-3 threads are excluded.

`dynamic-wind` uses the unused tag word of a kind-2 `unwind-protect`
record for an identity containing the entry thunk. Ordinary protections
get an identity on first capture and have no entry action. Comparing the
outermost records first distinguishes a shared extent from a later use of
the same stack address. CLC unwinds to the last shared protection, running
departing cleanups under D39, then installs the saved stack and TLS while
pseudo-atomic. A replacement exit from a cleanup supersedes the transfer.

On the working copy, suspend inner bindings by exchanging their saved
values with their TLS cells. Expose only the outer exit and binding chains
to each entry thunk, outermost first, with its saved interrupt mask. Thus
an exit from a thunk cannot run the corresponding cleanup prematurely.
Reverse the exchanges on the way back in, restore the capture mask and
deliver the invocation's arguments as multiple values. The original copy
remains available for subsequent invocations.

## D148. Checked integer bounds

Amended by D223: declarations are checked only at safety 3, and trusted at lower safety with speed above 1.

Ordinary CLC code checks `fixnum` and `(unsigned-byte 8)` on lexical
bindings (including parameters and multiple-value bindings), on assignments
before changing the slot or box, and on the primary result of `the`.
For example, `(declare (type (unsigned-byte 8) x y))` checks both inputs
before `(+ (* x 3) (* y 5))` can use unchecked arithmetic. A failed check
signals `type-error` with the offending value and expected type. Checks
still run if the value is unused or optimization is disabled. A successful
`the` preserves secondary values; only a proven check can pass tail
position through to its operand.

D183 adds the float formats. This is not general declaration enforcement. Special variables, free
declarations, other type specifiers, interpreted forms and restricted
kernel code are unchanged. The optimizer must not discard a binding
whose check can signal. An assigned variable retains only the bounds
checked on every write. Unassigned lexicals can also inherit initializer
bounds; a `fixnum?` test refines an unassigned lexical only in its true arm.

Code generation uses inclusive intervals within the target's signed
63-bit range. Literals, checked results, byte loads and character codes
can supply bounds. For `+`, `-` and `*`, compute endpoints using exact
integer arithmetic, considering all four products for multiplication.
If any result could overflow, retain the overflow branch and generic
operation. A missing proof never means a fixnum. For indexing, knowing
the tag does not establish that an index is in bounds: the unsigned
length comparison stays. No global function's name proves its return type.

## D170. Open-coded ATOM, ENDP and LIST

Profiling DERIV and BOYER from outside the guest (RIP sampled through QEMU's
monitor) found almost no collection time: the cost was full calls to tiny
functions, each with a frame, a stack check and an argument count.

- `(atom x)` converts to `(not (consp x))`; as an IF's test the optimizer
  drops the NOT.
- `endp` is a primitive: a lowtag check, which signals the type error for
  LIST, and a comparison with NIL.
- `list` of up to 64 arguments is a primitive. It evaluates them in order
  onto the stack, then allocates all the conses with one bump. Longer calls
  use the function. The allocation trap promises room for only one cons, so
  the retry first abandons a region too short for the whole list; otherwise
  it could loop at the nursery's end.

Allocation sites call the kernel's trap through one jump at the end of the
unit's entry. Each `list` had added a relocation, and the runtime compiled as
one unit passed COFF's limit of 65,535 (62,201 before, 71,883 after); with the
jump it has 52,609.

NOTINLINE and lexical functions of these names still get calls, and the
global functions remain for FUNCALL and APPLY. As with CAR, redefining or
tracing the global function does not affect open-coded calls.

EQUAL decides more by itself. Objects that are not EQ can be EQUAL only if
both are conses or both are other-pointers and neither is a symbol, so only
those reach EQL and EQUAL-HOOK's string, bit-vector and pathname tests.

## D171. ASSOC and MEMBER with a constant :TEST are loops

A call of `assoc` or `member` whose only keyword argument is `:test #'name`
or `:test 'name` converts to a loop that calls the test directly: `eq` is
two instructions, any other function one call per element instead of three.
The function had parsed keywords, coerced the test and called an identity
key for every element.

- The item and list are evaluated once, in order, before the loop's
  variables are bound. The only user code inside is the test's name, so the
  loop uses fixed names; GENSYM's could differ between host and target.
- `#'name` may be a lexical function. `'name` means the global one, so a
  lexical function of that name leaves the call alone.
- Still calls: no keyword (until D173), `:key`, `:test-not`, a computed test, a LAMBDA,
  NIL, and NOTINLINE.
- ENDP and CAR keep the type errors for dotted lists and bad entries. An
  undefined test function is reported when first called, so not at all for
  an empty list.

## D172. Open-coded NUMBERP and GET

- `numberp` is a primitive: the two immediate tags, then one range test of
  the header byte. The widetags of bignum, ratio, complex and double-float
  are consecutive, and the emitter refuses to compile if they are not. The
  function had asked REALP, RATIONALP, INTEGERP and so on in turn, so a
  symbol took seven calls to reject.
- `get` with two or three arguments converts to a loop over the property
  list, in the manner of D171. A heap symbol's list is read from its slot.
  SYMBOL-PLIST is called only for NIL, T and arguments that are not
  symbols. T needs its own test: it has a symbol's header but no slots, and
  its list is kept aside.

NOTINLINE, `#'get`, `#'numberp` and `(setf get)` are unchanged.

## D173. ASSOC and MEMBER without keywords compare with EQ where EQL would

A call of `assoc` or `member` with no keyword, or with `:test #'eql`, is
D171's loop with the test EQL. EQL differs from EQ only when both arguments
are numbers, so the loop does not call it for every element:

- A literal symbol, character or target fixnum as the item: EQ alone.
- Any other item: whether it is a number that is no fixnum is decided once,
  before the loop. Each element is compared with EQ, and only for such an
  item then with EQL.

`(notinline eql)` keeps a call of EQL per element. These are the commonest
calls of the two functions: the runtime as one unit grew by 212 KB, 1.4%.

## D176. Float arithmetic, AREF with two subscripts and 1+ without generic calls

The Gabriel benchmarks (gabriel/REPORT.md) had FFT at 1,447 times SBCL's time, PUZZLE at 260
and FRPOLY on floats at 79. A float `+` was a call of TWO-ARG-+, which dispatched on both types and
called FLOAT-OP. That widened, checked and narrowed through more calls.

- **Floats.** When `+`, `-`, `*` or a comparison of two arguments meets a non-fixnum, its slow path
  first calls one of four routines of the runtime (`:clc-float-add`, `-subtract`, `-multiply`,
  `-compare`). Each works in SSE on two floats of one format, or on one and a fixnum
  of at most 24 or 53 bits, whose conversion is exact. A comparison returns two fixnums in the same
  order, and the site compares those. The types are found at run time, so declarations are
  not needed, and still not used.
- An infinite or NaN result, a NaN operand of a comparison and any other mixture are refused with the
  operands unchanged. The generic function then does the work, so errors and exact comparisons are as
  before. A single result is computed in single precision. It equals the former rounding of the
  double result, since a double has more than twice a single's digits.
- XMM registers are not saved at a thread switch, so each routine works inside one pseudo-atomic section.
- A unit reaches a routine through one jump of its own, as for allocation (D170), and only for the routines
  it uses: a unit linked before the runtime cannot refer to them.
- **Steps and signs.** `1+`, `1-`, `zerop`, `plusp` and `minusp` convert to the primitive with a constant.
  They were full calls, three of every seven that TAK made.
- **AREF** and its setter with two subscripts call AREF2 and SET-AREF2, of fixed arity. AREF took the
  subscripts as a list and applied ARRAY-ROW-MAJOR-INDEX to it. The two check the header once and
  read its slots by index, because each structure accessor is a call that checks its argument again.
  It is still a call, not open-coded. Anything but an undisplaced matrix with subscripts in range takes the former path.

NOTINLINE keeps the calls, and the functions remain for FUNCALL and APPLY. `/` is unchanged, as are
AREF with one subscript and unary `-`. The runtime as one unit grew by 1.6%.

## D177. AREF with one subscript and structure functions open-coded

AREF with one subscript was a full call, and a structure accessor a full call that checked its argument through more calls.

- **AREF** and its setter with one subscript read or write a simple vector in place when the subscript is a
  fixnum in range. Any other array, and every error, goes to AREF1 or SET-AREF1, of fixed arity.
- **Structures.** At the end of a toplevel DEFSTRUCT the unit notes its slot readers, writers and predicate. Later calls
  in that unit compare the object's layout with the structure's, kept in one constant of the unit. If they are the same they work in place.
  For any other object they call the function, which accepts an instance of a structure that includes this one and
  signals the errors. A predicate answers NIL without a call for anything that is not an instance.
- **Only in the defining unit.** A structure of another unit keeps its calls. Whether the compiler has seen that unit can differ
  between the host's build and the target's, whose units must be identical.
- A later toplevel DEFUN of an accessor's name in the unit ends its open-coding. So do NOTINLINE, a local function of the name and
  a wrong number of arguments. A redefinition from another unit is not seen by calls already compiled, which CLHS 3.2.2.3 allows
  within a file.
- The three structure primitives take constants as operands, so they have no functions of their own (`*frame-primitives*`).
- AREF2 and SET-AREF2 (D176) use the accessors of ARRAY-HEADER again, now that these are open-coded in arrays.lisp.

## D178. Lambda lifting and closure hoisting

A phase after the optimizer (clc-lift.lisp) removes closures from a unit's toplevel function and all it contains.
A LABELS function was a closure in a value cell, since its variable is assigned and closed over. Each call loaded the
cell, checked for a function and jumped through it.

- **Lifting.** A local function whose every use is a call takes the variables it closes over as further parameters.
  It then closes over nothing, and a KCALL node calls it by its label. All it needs from a closure is the
  unit's constants, which every closure of the unit has, so the caller passes its own.
- **What is not lifted:** a function that needs an assigned variable (until D180), an exit of an enclosing BLOCK
  or TAGBODY, or more than 8 variables; one that needs parameters and has optional ones or is used as a value; and one called
  with a wrong number of arguments, which must signal. A function needs what the functions it calls need, so the choice is a greatest
  fixed point.
- **A tail call of itself** is a loop in the same frame that does not store again the parameters that stay the same. Without
  this, lifting made a long loop slower (4.3 ns a step, against 3.5). The jump goes to the stack check, by which a
  thread also learns that the heap is low.
- **Hoisting** (first committed under the name drifting, which is D179) moves a closure outward as far as what it closes over allows, without adding parameters. One that closes over nothing
  is made once, when the unit is loaded, in a constant slot like LOAD-TIME-VALUE's. One in a loop that uses nothing
  bound there is made before the loop, even if the loop would not have reached it.
- Two evaluations of one FUNCTION form may now return the same object, as CLHS 3.1.2.1.3 permits. Code must not
  use a fresh LAMBDA as a unique key.
- Constant slots are assigned after this phase, which adds some. Raw functions are left alone. `*lambda-lifting*` turns it off.

Measured in one guest, off and on: a loop over a free variable 3.3 and 2.1 ns a step, a loop of four steps 29 and 11 ns, a closure
over nothing 15 and 7.5 ns, one hoisted from a loop 16 and 7.6 ns. The Gabriel benchmarks use hardly any local functions and did not change.

## D179. Lambda drifting

A closure bound to a variable was made where the variable was bound, also on the paths that never use it. The phase of
D178 now ends by moving such closures down to the innermost place that encloses their uses.

- **What drifts:** a closure bound by FLET or LET to a variable that is not assigned, and the functions of a LABELS, which
  refer to each other and move together. Inner bindings go first, so a function used only by one that has drifted follows it.
- **Only for a gain.** It moves only if some path then never makes it: the place is in an arm of an IF, in a
  TAGBODY, or after something that may leave by RETURN, GO or THROW. A closure that both arms use stays above the IF; it is not copied
  into them.
- **Never made more often.** It does not enter a loop or another function.
- **It means the same.** The variables a closure closes over are either never assigned, or read through a value cell that is made
  where they are bound, so when the closure is made cannot be seen.

Measured in one guest, without and with it: a closure used in one arm, on the other path 12.6 and 4.6 ns a call; one after an early
exit that is taken, the same; a LABELS pair, 27 and 4.7 ns. The paths that use the closure did not change.

## D180. Lifting functions that share assigned variables

D178 left a function its closure if it closed over an assigned variable, such as a counter or an accumulator. Such a
variable already lives in a value cell, so the cell is what a lifted function now gets.

- **The cell is the argument.** A KCALL passes it with a VALUE-CELL node. The parameter that receives it (`var/shared` is
  `:given`) is a boxed variable that allocates no cell: it reads and assigns the caller's. No variable gets a cell that had none.
- **A shared variable always counts as assigned.** Its assignments may all have moved to another root function, and
  the function that binds it must not take its initial value for constant, nor a type test of it as lasting.
- **Functions that keep their closure** are assigned variables to those that call them, so they no longer prevent lifting the callers.
- Still not lifted: functions that leave an enclosing BLOCK or TAGBODY, and D178's other cases.

Measured in one guest, lifting off and on: a counter loop 3.4 and 2.5 ns a step, a loop of four steps 31 and 13 ns, a tree walk that counts
3.6 and 2.6 ns a node, one that pushes 4.0 and 2.9 ns. Two functions that call each other and share two counters got
slower, 3.7 and 4.05 ns a step, since each call passes both cells.

## D181. Division, EQL and AREF with two subscripts open-coded; SIN and COS without rationals

FFT took 89 times SBCL's time and PUZZLE 25 times (gabriel/REPORT.md). Timed by parts, 40% of an FFT was `(/ k 2)` in the bit reversal
and 35% its twenty calls of SIN and COS. Nearly all of PUZZLE was 760,000 calls of AREF2, at 21 ns each.

- **Division.** `/` of two fixnums made a ratio and reduced it. Now it divides in place, and uses the quotient if nothing
  remains and it is a fixnum. Floats go to a fifth routine of D176's kind. The generic function makes the ratios and signals
  the errors: a division by zero gives an infinity or a NaN, which the routine refuses.
- **AREF** and its setter with two subscripts work in place on an undisplaced matrix over a simple vector; storing also needs the element
  type T. All else goes to AREF2 or SET-AREF2.
- **Recognizing a matrix.** It is an instance of ARRAY-HEADER, a structure of another unit, which D177 does not open-code. The
  layout is therefore in a static root (`:array-layout`, slot 9, which the old OS had). It is 0 until arrays.lisp has run, so earlier units call the
  function. An image restores it with roots 10, 11 and 13. Without it the results would be right, but slow.
- **EQL** was always a call. It is EQ if an operand is a constant symbol, character or fixnum, so CASE needs no calls. Otherwise the
  function is called only if the first operand is a boxed number and the two are not EQ.
- **SIN and COS** found the quadrant by rounding an exact rational. Below 10^6 they now truncate the double and correct it to the same integer.
  The series ends at the first term that does not change the sum. The results are the same bits: 312,015 arguments compared.

One operation in one guest, before and after: `/` of fixnums 250 and 1.5 ns, of floats 249 and 3 ns, AREF with two subscripts 21 and 2.5 ns, its
setter 23.5 and 4 ns, EQL with 0 7 and 1.4 ns, SIN and COS 13.7 and 0.5 microseconds. FFT is now 24 times SBCL's time and PUZZLE 5.2 times.

## D182. Arithmetic with more than two arguments nested; AREF, CHAR and STRING of strings open-coded

FRPOLY with bignums took 26 times SBCL's time and BROWSE 7.6 times. Of FRPOLY, 80% was bignum `*` and `+`, whose loops add three
numbers per digit, and `(+ a b c)` was a call of the general function with a list of its arguments: 15 ns. 60% of BROWSE
was `(aref (string symbol) 0)`, 227,000 times at 74 ns.

- **Nesting.** A call of `+`, `-`, `*`, `/`, `logand`, `logior` or `logxor` with more than two arguments is converted to primitives of two,
  from the left, as the functions themselves work, so contagion and rounding are the same. A wrong type may now be signalled
  before the later arguments are evaluated, as in SBCL. Comparisons, `max` and `min` stay calls: they use an argument twice.
- **AREF** with one subscript also reads simple strings in place, a byte or a word per character. `(char s i)` is converted to the same
  primitive. Writing characters still calls SET-AREF1, which checks what a base string can hold.
- **STRING** returns a simple string or a symbol's name in place, and calls the function for NIL and T, which have no symbol slots,
  for characters, for other strings and for errors.
- **The byte goes through RCX.** SCHAR and %OCTET-REF loaded it into the low byte of the register that held the string. For one instruction
  that register could look like a pointer to another object, and a collection by another thread could have changed
  it. No failure was seen; the byte now goes into the register of the index, a small integer.

A 5x5-digit product takes 290 ns, was 720; `(aref (string symbol) 0)` 4 ns, was 74. FRPOLY with bignums is now 18 times SBCL's time and BROWSE 2.8 times.
The runtime's object grew by 0.7%.

## D183. Declared floats: checked variables, and expressions computed in XMM registers

Amended by D223: declarations are checked only at safety 3, and trusted at lower safety with speed above 1.

Each float operation called a routine that found its operands' types and made an object of its result (D176). Most of FFT's time went there,
though it declares all its floats.

- **Checked declarations.** `single-float` and `double-float` (also `short-float`, `long-float` and forms with limits, which are not
  checked) join `fixnum` in D148: a lexical binding, every assignment to it and `the` check the value, and a wrong one is a
  `type-error`, as in SBCL. A type defined by `deftype`, a special variable, a structure slot and `ftype` are still not used.
- **Expected formats.** FLOAT-FORMAT (clc-floats.lisp) derives an expression's format from literals, variables and operations, and whether it is
  certain. An undeclared variable first bound to a float is expected to hold one. So is an element of an array whose declaration
  names a float type. That is only a hint: such an array is an ordinary vector and may hold anything.
- **One section per expression.** A `+`, `-`, `*`, `/` or comparison with an operand expected to be a float is compiled with the operations that
  feed it. Their operands are evaluated and saved first; one pseudo-atomic section then loads, tests and computes in at most
  eight XMM registers, and makes one object at the end. An integer or a single is converted in place where that is exact.
  Each operation keeps its own format: in `(+ double (* single single))` the product is rounded to a single.
- **Fallback.** If an operand is not as expected, or the result is infinite or not a number, the operations are done again from the saved
  operands, one by one, by the routines and generic functions. They signal the errors. One test of the last result covers sums, differences
  and products, but a computed divisor is tested by itself, since a quotient by an infinity is zero.
- **Order.** An operand that could have effects is not evaluated before an earlier operation, which might signal an error; that operation's value is saved
  instead. A variable that such an operand might assign is saved too.
- **Related defaults.** `make-array` without initial contents fills an array of a float element type with zeros of that type, not NIL, and
  LOOP's variables of a type such as `(single-float 0.0)` start as floats.

FFT is 15 times SBCL's time, was 27. Declared code in one guest, before and after: a single polynomial of degree 4 21 and 6 ns, a double
one 85 and 24, a Mandelbrot step 87 and 40, a dot product's step 22 and 12. SBCL needs 1 to 4 ns for each. A double kept in a variable is still
allocated; leaving it unboxed in the frame is the next step.

## D184. DISASSEMBLE, and the debugger's :DIS

DISASSEMBLE only said that there was no disassembler, though LAP has one, and the debugger could not show the code of a frame.

- **The decoder** is LAP's own, all of it: its five files follow the assembler in the compiler's source, with the two Alexandria functions it uses
  in `lap-target.lisp`. The assembler's templates still come from the host. LAP got `map-instructions`, which DISASSEMBLE, the
  dumper and CLC share.
- **Extents.** Nothing said where a function starts or ends: names exist only for global functions, and lambdas lie between them. The DBG1
  table (D81's frame ranges) has one more record per function, kind 0 with index 4, for its prologue. The existing record for the entry mask
  covers the rest. Assembly routines and code compiled before this have no extent, and DISASSEMBLE says so.
- **Comments** (`clc-disassemble.lisp`, target only) name what operands refer to: constants of the unit, through the closure's vector; variables in
  frame slots, from DBG1; fields of the thread block; string literals; NIL, T, characters and fixnums. Calls out of the function show the
  routine's name, from the directory the loader resolves names in.
- **Interpreted functions.** A function typed at the listener, or made by COMPILE, is a closure of the interpreter. It now captures one object
  that holds its source. DISASSEMBLE compiles that into a unit of its own, prints it and installs nothing; the unit's code memory
  is not reclaimed. A closure inside other interpreted code is refused, since compiled alone it would be other code. The interpreter's DEFUN no
  longer expands to a SETF form, whose bindings gave every function such an environment.
- **Generic functions** show their discriminating function.
- **The debugger.** `:dis` prints the selected frame's function around the call it is in, marked `=>`; `:dis n` and `:dis :all` print more.

The runtime reaches the compiler's part through two variables, so a boot without the compiler still has DISASSEMBLE, which then says that the compiler is missing.

## D185. The inspector

INSPECT only called DESCRIBE. It is now interactive, in `clc-runtime/inspect.lisp`, loaded after `debug`.

- **Parts.** `object-parts` knows the representations and gives a description, a count, and a function from an index to a part. A page of a big vector
  makes only that page's parts. Lists, hash tables and slots are collected each time the object is shown, so changes made meanwhile appear.
- **Writing.** A part has a writer where storing makes sense: elements, slots, hash values, a symbol's cells unless it is a constant, and captured
  variables that are assigned. Standard objects go through the slot access protocol. A structure's declared slot types are not checked.
- **Closures** show their unit's constants and their captures, named by the DBG1 table (D184); an interpreted function shows its source.
- **Commands** are a line each at `inspect> `, keywords as in the debugger, and any other line is evaluated with `*inspected*` bound to the object. An error
  there enters the debugger, with a restart back to the inspector.

## D186. Browsing lexical environments

`clc-runtime/lexical-environments.lisp` gives four representations one list of bindings, innermost first, with shadowed names marked: the interpreter's
environment, a compiled closure's captures, the variables of a call suspended in the debugger, and the compiler's environment, which a macro
gets as `&environment`.

- **Names** in compiled code come from the DBG1 table (D184), which has no packages: a form evaluated in such a scope finds them in the current package.
  Compiled code keeps only what it uses, so other variables of its scope are absent.
- **Assignment.** A variable that is assigned and captured lives in a cons, which the browser shares; storing there is seen by the running code. Others are
  kept by value, perhaps in several places, and cannot be set. `:eval` says so when a form assigns one.
- **A suspended call's** variables are read from its frame each time, so its environment is valid only inside the debugger's `:env`, and refuses afterwards.
- **The walker**, `walk-environment`, goes from a binding to the closure it holds and on, entering each environment once.
- **Function names** are shared by all runtime files, and a later DEFUN silently replaces an earlier one. The first version of the inspector took
  SUBTYPEP's `array-parts` that way, and no test noticed. The host test `runtime-functions-defined-once` now finds such pairs.

## D196. Single-stepping compiled code

`(step form)` returned the form. It now steps compiled code: `clc-runtime/stepper.lisp`, over a trap in the kernel (`kernel-interrupts.lisp`
`step-routines`) and source records from the compiler. There is no separate stepped version of a function and no breakpoint in its code.

- **The trap.** RFLAGS.TF makes every instruction end in #DB. The handler stops only where the scheduler could preempt the thread, so registers can be
  taken for objects and the stepper may allocate: it diverts the thread to a stub that saves every register and calls the function in static root slot 17
  on the thread's own stack, as D135 does for interrupts. In kernel code and pseudo-atomic sections the thread goes on to the next instruction.
- **Calls run at full speed** unless the user steps in. The handler recognizes a call by RSP and the word it now points to, and replaces that return address
  by `:step-return`, which sets TF again. The word belongs to the callee's frame, so this survives tail calls and moving to another CPU. A non-local exit past
  the frame ends in the unwinder, whose `:clc-step-landing` sees that and sets TF there. The backtrace translates the replaced address.
- **State** is in nine new thread fields (#x130-#x170), so threads can be stepped independently and the TLS area starts at #x180.
- **Source.** A node of the IR has the text of the expression it computes, and the DBG1 table (D184) two more kinds of record: 6, an expression with its
  value in RAX at the end, and 7, one for effect. Only expressions the user wrote count; what a macro makes belongs to the macro call. They are recorded
  under `(optimize (debug 3))` and for interpreted functions compiled to be stepped. The records do not change a function's code, and without them a unit is the
  same byte for byte. The code is therefore the optimizer's: an expression computed at compile time has no stop.
- **Registers.** A register may hold anything, so a word is shown as an object only if it is an immediate or designates a cons or an object start in the heap,
  the collector's own test for ambiguous roots, made under the kernel lock.
- **Limits.** A function without records that is called runs without stopping, and so does what it calls back; only `apply` and the dispatch of generic functions
  are passed through. `call-next-method` is run, not stepped into. An interpreted closure with a lexical environment cannot be compiled alone.
- **From the debugger**, `:step` replaces the return address of the call the selected frame is in and invokes the restart, so stepping starts when the
  frame goes on; after Ctrl-C it sets TF in the flags the interrupt stub will restore, so it starts at the interrupted instruction. `:step :restart` leaves
  the start to `:clc-step-landing`, which the unwinder also calls when it returns to or restarts a frame. Such a stepper is in the thread object, as the
  debugger's bindings are gone by then, and ends when the outermost function that records its source returns. The backtrace now shows the
  interrupted function; it used to read a saved register as that frame's return address.

## D202. INLINE across compilation units (D75)

**Problem.** An INLINE call copied the function's body only within the unit that defined it. The runtime is one unit per file and a
program usually several, so most such declarations did nothing.

**Decision.** A toplevel DEFUN of a name that is declaimed INLINE at that point also saves its body for later units (`saved-body`,
clc-convert.lisp).
- **What is saved** is the converted body, not the source as in SBCL: macros are expanded and names resolved once, where the function
  is defined. A macro that exists only while the first file compiles, or means something else in the second, does no harm.
- **Declined**, so that the call stays a call: what INLINE declines within a unit too (more than 512 nodes; closures and loops until
  D203), LOAD-TIME-VALUE, and literals with an identity (strings, conses, uninterned symbols), which a copy would not share.
- **In a build**, the runtime's, the bodies are in a table that lives as long as the build (`*inline-bodies*`). Such units take no body
  and no declaration from the running system, so the target's build stays equal to the host's, and save none for when they are loaded:
  programs never copy the runtime's functions.
- **Otherwise** the body goes into the unit's code. Loading it calls `note-inline-body`, which keeps the body with the function object.
  A later unit copies it only while that object is the name's definition, so redefining, undefining or advising the function ends it.
  Callers compiled before keep their copy, as the standard allows.
- NOTINLINE keeps the call. A call declared INLINE of a function that was not declaimed INLINE when defined stays a call.

**Consequence.** `arrays.lisp` and `floats.lisp` load before PROCLAIM exists, so they declaim at compile time only:
`(eval-when (:compile-toplevel) (proclaim '(inline ...)))`.

**Not yet.** COMPILE-FILE does not pass bodies on to a file compiled before the first is loaded.

## D203. INLINE copies loops and closures (D76, D202)

**Problem.** A function containing a closure or a TAGBODY was never copied, so none with a DO, a named LET, a HANDLER-CASE or a
local function was. Those are the functions that take a function, where copying helps most: the lambda they are given can then be
inlined as well.

**Decision.** `inline-copy` copies the functions a body makes closures of, and its tagbodies, with every variable, block, tag and
function made anew and owned by the function it is in; references to what is outside the body stay. `saved-body` saves them too.
- A variable is made each time its binding is evaluated, so closures made in different turns of a copied loop stay distinct.
- A recursive local function stays one, called by label (D178). A recursive global function's calls of itself stay calls.
- NOTINLINE on a local function holds in the copy.
- The limit of 512 nodes counts nested functions, and is per call.

**Consequence.** Copying can be expensive. Bytes per call when the runtime's own calls were forced inline: `call-with-recursive-mutex`
200, `maphash` 252, `mapcar` 964, `call-with-mutex` 1,358, `fold-left` 3,824 (both its loops are copied, although a call needs
one). None of them is declaimed INLINE; a caller for which speed matters can declare a function of its own so.

**Not yet.** The optimizer does not know that a &REST list of no arguments is NIL where it is tested with ENDP, so a copy keeps the
branch for more lists.

## D208. The debugger shows the program, not the system
**Problem.** The debugger of D81 worked but was hard to trust. Its backtrace began with the runtime's error
handling, and frame 0, selected by default, was one of those: `:v`, `:return` and `:restart` acted on the wrong
call until another was selected. The interpreter's, the listener's and the boot's frames surrounded the program's.
Unfinished input was dropped in silence, and only the first form on a line was evaluated. Two commands were traps:
`:return` in the listener's frame returned from the listener and ended the system, and `:step :restart` could step
a function of a lower debugger level.

**Decision.**
- **Frames have kinds** (`frame-kinds`): a compiled call, a form of interpreted code, the form typed, or the system's.
  The system's are hidden unless `:b :all` asks, and keep their numbers. DJOS-SYSTEM's functions count as the
  system's unless the program runs no others, so its own drivers can still be debugged. The innermost shown frame is
  selected.
- **A level ends at the form typed in it.** The listener evaluates through `evaluate-typed-form`, as the debugger does,
  so that form has a frame that can be returned from and run again. The listener's own frame cannot (`frame-exit?`),
  and stepping does not look past it.
- **`:continue` takes only its own level's restart.** One from a level below would leave the level unannounced; its
  number still takes it.
- **One table** (`*debugger-commands*`) holds each command's names, arguments, function and summary. Dispatch,
  usage messages, prefixes and `:help` all read it, so none can disagree.
- **Input.** The prompt is `debug[N]> `. Unfinished input goes on over lines, scanned by `listener-line-state` so that
  READ sees only finished text; what cannot be read is reported without a new level; Ctrl-C at the prompt drops the
  line. The Enter typed after a form the listener took at its last parenthesis is no input (`*prompt-reading*`).
- Returning to a level prints one line, not the whole display; `:e` shows that.

**Limits.** Interpreted calls leave no frame of their own: their forms are shown after macro expansion, with the
function's name. Runtime code that does not record its arguments shows as `(car ...)`.

## D217. Inferred types, and double-floats kept unboxed
**Problem.** D183 computes an expression of floats in registers, but its result was still an object: a loop that added to a
double-float allocated 32 bytes a turn. Nothing carried what one expression proves to the next, so only declarations
helped, and only within an expression.

**Decision.** A phase between lifting (D178) and code generation, `clc-types.lisp`, infers types and chooses what to unbox.
- **Types** are sets of number classes (integer, ratio, single and double, each float split at zero by its sign, everything
  else) and a range of the integers among them. They come from literals, checked declarations, arithmetic, tests (`(< i n)`
  narrows I in the branch where it holds; so do tests for fixnums and single-floats), followed through assignments, loops, exits and the calls of
  lifted functions. A loop's types are found by repetition; a range that keeps growing loses its bound.
- **Nothing is trusted that the program could change.** A global function's name proves nothing, except where the code checks
  the result. Declared element types of arrays stay hints (D183).
- **Places** are variables, parameters of lifted functions and their results. One can be unboxed if all its values are proved
  double-floats and no closure reaches it. Boxing costs an allocation, so each place's savings and costs are counted, weighted
  by the loops around them; places that lose are taken back until none does. A variable passed to a function on
  every turn stays an object.
- **The word** of an unboxed double-float is its 64 bits inverted. Stacks are scanned as ambiguous roots, and the bits of
  a small denormalized number could be taken for a pointer and rewritten. Inverted, only a NaN that no operation makes looks
  so, and that one's payload is changed. So the collector, thread switches and interrupts need no map of the frame.
- **In registers** besides `+ - * /`: `sqrt`, `abs`, one-argument `-`, and `coerce` and `float` to a float format. The slow path
  calls the global function, as before, so errors and complex roots are the same. The runtime's unchecked primitives
  (`%d+` and the like) combine too, which speeds up `sin` and `cos`.
- **INCF's temporary.** The optimizer puts a macro's temporary in the place of its only use if that is evaluated first
  (`fold-temporary`). A sum of products then stays in registers even when array elements are not proved floats.
  Only uninterned names are folded, so the debugger loses no variable of the source.
- **Ranges** also drop overflow checks and slow paths that `integer-bounds` could not (D183's bounds saw one expression).
- **Debugging.** Bit 30 of a DBG1 location (`+raw-double-location+`) marks an unboxed word. The debugger, the stepper,
  lexical environments and the disassembler read it. A checkpoint (D138) saves such words as integers, since its
  copy of the stack is scanned precisely.

**Consequence.** A lifted function with an unboxed result makes a tail call only to others like it. A function that needs an
object of that result calls it, then boxes: one more frame, not a chain of them, so D46 holds.

**Relocations.** The compiler's own unit had 62,242 of the 65,535 relocations COFF can count, and this phase's source passed
the limit. Calls of undefined functions now go through one jump in each unit, as allocations do.

**Limits.** Global functions still take and return objects, arrays and structures hold objects, and single-floats are
immediate already. `*infer-types*` false turns the phase off.

## D223. Malformed code signals an error, definitions keep docstrings, and SAFETY and SPEED decide about declared types

Amends D148, D177, D183 and D217; replaces the last paragraph of D222.

**Problem.** Malformed special forms such as `(if)`, `(quote a b)` or `(let ((x 1 2)) x)` ran as if nothing were wrong. A
definition typed at the listener lost its docstring. Declared fixnums, octets and floats were checked by compiled code
under every policy, other types and evaluated code never.

**Malformed code.** `form-problem` (clc-runtime/syntax.lisp) says what is wrong with a special form, a lambda expression or
a call. The compiler and the evaluator both ask it, so they agree, and the host loads the same file.
- Evaluated, the form signals a `program-error` when it is reached. What came before it has run.
- Compiled, it is replaced by code that signals the same error, and the compiler gives a `warning`. `compile` and
  `compile-file` return true as their second and third values. ASDF takes that as a failed build, as it does on SBCL.
- Included are bindings and assignments of constants, variables bound twice by one `let` or lambda list, dotted
  calls, unknown `go` tags and block names, and macros whose expander signals an error.
- A function named twice in one `flet` passes, as on SBCL.

**Docstrings.** Evaluated DEFUN, DEFMACRO, DEFVAR, DEFPARAMETER, DEFCONSTANT, DEFSTRUCT, DEFTYPE, DEFCLASS, DEFINE-CONDITION,
DEFSETF, DEFINE-SETF-EXPANDER, DEFINE-MODIFY-MACRO, DEFINE-METHOD-COMBINATION, DEFINE-COMPILER-MACRO and DEFPACKAGE
record theirs; defining a function again without one forgets the old one, and `compile` keeps it. Files compiled by
`compile-file` still leave out the docstrings of functions, macros and types, so the genesis disk does not carry the
runtime's.

**Declared types.**

| Policy | A declared type is |
|---|---|
| `safety` 3 | checked: a wrong value is a `type-error` |
| `safety` below 3, `speed` above 1 | trusted: the compiler takes it as proved. A wrong declaration is undefined behaviour and can damage the heap |
| otherwise (both are 1 by default) | a hint: it chooses which fast path is tried first, and that path tests its operands |

- Checked are lexical bindings and assignments to them, bindings of special variables, `the`, parameters, and a
  structure's slots in its constructors and writers. Any type `typep` knows is checked; an unknown one checks nothing.
- Trusted are fixnums, ranges within them, octets and the float formats, the types CLC has representations for.
- The evaluator checks at safety 3 and never trusts. An evaluated function keeps the safety it was defined under.
- `(declaim (optimize ...))` holds to the end of its file in `compile-file`, and `load` restores the evaluator's
  qualities. At the listener it holds for what is typed next, and for `compile-file` there.
- A build of the runtime starts at safety 1 and speed 1, so its bytes don't depend on the listener's qualities.

**Consequence.** Code that declares its floats and sets no policy lost the proof its checks gave, and some speed with it: a
loop of 3 million double-float steps takes 39 ms, was 16. `(optimize (speed 2))` or `(safety 3)` gives it back.

**Limits.** `ftype` declarations, proclaimed types of global variables, declarations that belong to no binding, slot types of
DEFCLASS, and assignments to special variables are not checked at any safety.

## D234. Code within a factor of two of SBCL's: tests as jumps, short sections, runs

**Problem.** After D183, 10 of the 19 Gabriel benchmarks took more than twice SBCL's time (gabriel/REPORT.md): FFT 15 times,
FRPOLY bignum 18, PUZZLE 5. No single cause; in profiles and disassembly these stood out:

- Every test made T or NIL and compared it with NIL again. Every argument went through a frame slot and the stack.
- A pseudo-atomic section counted its depth in memory, so each waited for the one before.
- Every statement on floats was a section that loaded, tested and stored all its operands anew.
- Bignums were converted to vectors of digits, multiplied and converted back.

**Decision.** The stack machine stays; there is no register allocator. Instead:

- **Tests are jumps.** `cg-test` gives a primitive a `branch` for its context, and the comparison jumps itself.
- **Operands** that are literals or variables are loaded into the register or the instruction that needs them. Arguments that
  are never assigned stay where the caller pushed them (negative slot numbers). Frame slots are used again after a binding form.
- **Slow paths** of a unit are shared stubs (`call-global`), which leave the frames an ordinary call would.
- **Sections** of `pa-begin` set and clear the top byte of the depth word (`clc-leaf-enter`, `clc-leaf-leave`). They must not
  contain another such section. `%with-kernel-lock` still counts, in the low bytes.
- **No section** where a store cannot make a reference to the heap (`immediate-node?`).
- **Calls** of `first` to `fourth`, `cadr` and the like are primitives; `append` and `nconc` of two lists call functions without a
  `&rest` list. Division by a literal power of two is a shift if it is exact.
- **Matrices.** An array header has slots ROWS and COLUMNS, zero unless the array is a two-dimensional one over a simple vector.
- **Bignums** are added and multiplied digit by digit in place, with `%lap`.
- **Runs** (`clc-float-runs.lisp`): below.

**Runs.** A run is a sequence of simple statements on single-floats, fixnums and vector elements, or a loop of only these, with the
loops, bindings and blocks inside it. It is compiled twice.

- The first copy is one section and keeps variables, vectors and elements in registers. Types are tested on entering a loop.
- The second copy is the ordinary code. Where something is not as the first expects (a type, an index, an overflow, a float
  result that is not finite), the first stores its variables and leaves for the same statement in the second, which decides
  and signals. The next iteration enters the first copy again.
- Each iteration tests whether a preemption or an interrupt is pending, and whether a special variable was assigned by another
  thread, so a loop delays neither longer than one iteration.
- The finite tests of several statements are one test, and their stores wait for it.
- Within a handler, `catch` or `unwind-protect` of the same function, a variable keeps its old value until the new one is final,
  since the code an error unwinds to can read it.

**Debugging.** Bit 29 of a DBG1 location (`+caller-word-location+`) marks a slot numbered below zero, an argument left in the
caller's words. A test has no value in RAX at its end: its record (kind 7, index 1 or 2) says which outcome jumps, and the
stepper sees whether it did. Code that records its source, `(debug 3)`, has no runs, since the stepper shows variables from
their slots.

**Consequences.** Compiled code is 14% smaller: 26.7 MB instead of 30.9 for the runtime, the warm modules and the compiler.
All 19 benchmarks take at most 1.9 times SBCL's time in the two last runs.

**Limits.** Runs are for single-floats and simple vectors: not double-floats, specialised arrays or loops with calls. A declaration is still only a hint by default (D223).

## D235. Closures and value cells in frames

**Problem.** Every closure left after inlining, lifting and hoisting (D75, D178-D180) was made in the heap, and so was the value
cell of every variable both assigned and closed over, even where `(mapc (lambda (x) (incf n x)) list)` was done with them at once.

**Decision.** A phase after lifting, `clc-extent.lisp`, finds how far each closure and cell can get, and those that are not used after
the frame of the function that makes them has gone are made in that frame. It changes no tree; it annotates it:

| Annotation | Meaning | Code |
|---|---|---|
| `var/extent` `:local` | not closed over, or never assigned, so closures copy it | a frame slot, also if it is assigned |
| `var/extent` `:dynamic` | its value cell stays within the frame | the cell is in the frame; a store marks no card |
| `var/extent` `:heap` | its value cell may outlive the frame | a cons; a store marks its card |
| `fn/extent` `:dynamic`, `:heap` | the same of a function's closure | words of the frame, or a vector |

A closure that is not needed at all has no annotation: it was inlined, or its function is called by label (`:kcall`).

- **A tail call ends the frame.** Proper tail calls come first: a frame is never kept for what is in it. What is passed to a tail
  call is in the heap, as if it were returned.
- **So is the function that is called.** The callee reads what it closes over from its closure, so `(funcall f x)` in tail position
  needs `f` in the heap no less than `x`. A LAMBDA called in place is no closure: it is inlined (D75). So is now an `apply` of a
  LAMBDA with only required parameters; a list of the wrong length goes to a function that refuses it.
- **A call not in tail position proves nothing by itself.** The callee may keep what it is given. An argument stays in the frame only if
  the callee is a function of the unit whose own body does not let the parameter escape, or is one of `*downward-functions*`:
  standard functions such as `mapcar`, `sort`, and `find` with `:key`, which programs may not redefine. Everything else escapes.
- **Whose frame.** In a known function, a tail call that passes on a parameter does not end the frame of the caller that made the
  object. Such a parameter only "leaves"; it matters only if it can hold something of the function's own.
- **What escapes takes along** what it closes over: cells, and the values in them. All cells passed as one parameter (D180) have the same
  extent, since the code that assigns it must know whether there is a card.
- **Least fixed point.** All is assumed to stay, and the functions of the unit are walked until nothing changes.

**Loops.** A tail call of a lifted function to itself stays in its frame. What such a loop makes in each turn and closes only over
parameters that every turn passes on is made before a `:loop-head` node, where those calls go back to. It may be passed from turn to
turn and still be in the frame. What a turn makes for the next is in the heap, for the next would make its own in the same words.
A function that keeps its closure (it leaves an enclosing BLOCK, say) calls itself through that closure, and has no such loop.

**Layout.** An object in a frame has the words of one in the heap, aligned to 16 bytes with one word to spare. No slot shares them, so an
object lasts until its expression is evaluated again. The collector needs no change: stack words are roots one by one, and a
reference to the stack designates no object of a generation.

**What else had to know.**

- A listener checkpoint (D138) moves frames: it now records references into the stack and the code address in such a closure.
  Every listener's frame is aligned to 16 bytes, so moving keeps objects aligned.
- An arity error's condition held the function called. It holds NIL for one in a frame.

**Consequences.** Three loops of 10 and 20 million steps, with the phase and without: a cell and a closure for each step, 15 ns against 21 to 38;
a closure for each call, 17 against 21; a loop entered each step, 49 against 54. Without it they collect 9 to 18 times, with it never.

**Limits.**

- `(mapcar (lambda ...) list)` as the last form of a function still makes its closure in the heap. Bind the result to keep it out.
- A continuation (`call/cc`) copies frames, so entering it again finds a `:dynamic` cell as it was then, as it does an assigned variable
  nothing closes over. A cell in the heap keeps the last value.
- A function a debugger command takes from a frame's variable is valid only as long as the frame.
- `dynamic-extent` declarations are still ignored. Closures given to other global functions, such as `call-with-` ones, are in the heap.

## D236. Assigned variables in single-assignment form

**Problem.** After D235 the compiler knows which variables need heap cells. The others, `:local`, could still be assigned, so a reference
said nothing of the value it saw: neither its type, nor whether it was a constant or a copy.

**Decision.** `clc-versions.lisp`, after the optimizer, gives each SET of such a variable (its *home*) a variable of its own, a *version*
(`var/home`). Each version has one definition, one value and one type.

- Where paths with different versions meet, at a tag, the end of a BLOCK or the end of an IF, a version is a parameter, and a `:pass` node on
  each path gives it its value. So a loop's variables are the parameters of its tag, and a GO passes the next values.
- References to a version that is a constant or a copy are replaced, and an assignment nothing reads goes if its value has no effect.
  The optimizer then runs again, at most four rounds.
- Lifting, extents and inference see versions. `resolve-versions` then puts the homes back: only one version of a home is ever current,
  so all have its slot, and a `:pass` moves nothing. Nodes keep the types found for the versions.

**Left alone:** variables with value cells or bound to closures; special ones; those assigned inside a CATCH, UNWIND-PROTECT, or BLOCK or
TAGBODY left by an unwinder, and bound outside it; and functions with source records (D196), whose debugger shows variables.

**Consequences.** Almost no speed by itself: of 17,404 references to versions in the runtime, 41 were to constants or copies. What it gives
is exact types and loop parameters for later phases.

## D237. Copies of frame slots in registers

**Problem.** Every variable was read from its frame slot each time.

**Decision.** `clc-registers.lisp` works on a function's finished LAP. In loops it gives the slots read most a copy in a register
that the function's code does not name (of RBX, RSI, RDI, R10, R9, R11).

- **The slot stays the truth.** Every store still goes to it, so the collector, unwinder, debugger, `call/cc` and checkpoints need no change.
  A copy only replaces reads.
- **No copy outlives a call,** as no register does. The exception is `GENERIC-PA-YIELD`, which keeps all registers. After a slow path's call,
  copies are loaded again in a landing pad after the function's code.
- A copy is wanted where a read may follow, and there only if it is on every path; labels the unwinder goes to start without any.
- A slot gets a register if it gains at least two loads a turn. What one turn stores and the next reads counts more.
- A function with an instruction outside `*plain-instructions*`, such as inline LAP's, is left alone.

**Consequences.** Medians over six placements of the code: 18 Gabriel benchmarks take 2.4% less time on average (FRPOLY bignum 10%, TRAVERSE 7%),
none over 1% more. The nineteenth, FFT, is level. It takes twice as long until its arrays have survived two collections, with the phase or without,
so a single timing of it can mislead. The phase adds about 1 s to compiling the runtime.

**Limits.** Loops that call a function on their main path gain little. Keeping values in registers across calls would need callee-saved
registers, which the collector and the unwinder would have to know.
