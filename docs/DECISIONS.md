# Design Review and Decision Log

This log records the critique of the first-draft documents (OBJECT-LAYOUT,
REGISTERS, GC, COFF, FASL, BOOT, SAVE-RESTORE), each problem found, the
decision taken, the alternatives rejected, and the documents changed.
Severity: **S** = unsound/incorrect, **C** = cross-document inconsistency,
**O** = non-optimal or underspecified.

## 1. Method

1. Read every document and build the list of shared constants and mechanisms
   (cards, generations, spaces, registers, section names, aux records).
2. For each mechanism, trace it through every document that mentions it
   (e.g. the card table: GC 4 -> REGISTERS barrier -> BOOT 4/5 -> COFF aux
   -> SAVE-RESTORE 4.4) and look for disagreements and soundness holes.
3. Fix at the source document, then propagate; record here.
4. Validate with a cross-reference checker (section citations resolve) and
   greps for retired terms (see section 5).

## 2. Decisions

### D1. Exact card table, biased R12 (S; GC 4.2-4.4, REGISTERS 1/8/12, BOOT 4.2/5.2/5.3, COFF 5.3/5.6, SAVE-RESTORE 4.4, README)
**Problem.** The draft hashed addresses into a power-of-two table with a mask.
Two address ranges sharing a card byte means the GC cleaning one range can
erase the dirty mark of another, losing an old-to-young pointer: unsound.
It also forced the arena base to be aligned to the whole table span.
**Decision.** One byte per arena card (`card_count = arena_bytes/512`), index
`addr >> 9`, no mask. R12 holds `card_table - (arena_base >> 9)` so the barrier
is `lea; shr; mov byte [R12+tmp],0`. COFF's `card_hint`/`card_index` fields
become reserved (cards are all dirty at load).
**Rejected.** Keeping the mask with larger tables (still aliases if the arena
exceeds the table); two-level tables (extra load on every store).
**Cost.** The table is 1/512 of the arena (16 MiB per 8 GiB), as before.

### D2. Arena base low and fixed by default (C/O; GC 2.1, BOOT 4.1, SAVE-RESTORE 3.7/4.2/4.7)
**Problem.** BOOT demanded alignment to `card_table_bytes*CARD_BYTES`, while
SAVE-RESTORE said the default base was "chosen high", yet FASL/BOOT rely on
32-bit absolute addresses for static and immobile objects.
**Decision.** `ARENA_BASE = 0x1000_0000`; static + immobile < 2 GiB; only page
alignment required. Rebase is allowed only when the 32-bit constraint holds.
`ARENA_BASE` is an `abi_hash` input.

### D3. Layout id, not layout address, in instance headers (O/C; OBJECT-LAYOUT 4/6, COFF 5.5)
**Problem.** OBJECT-LAYOUT hedged ("compact header... otherwise slot 0").
A 32-bit address in the header would need patching on rebase and cannot
cover a high arena.
**Decision.** Header high 32 bits = index into static `layout_table`. Headers
contain no pointers, so neither GC nor rebase touches them.

### D4. NIL layout fully specified (C; OBJECT-LAYOUT 5/7, BOOT 6)
**Problem.** "NIL is a list and a symbol" was not made concrete.
**Decision.** Descriptor `B+7`; car/cdr at `B`,`B+8` overlap the symbol's
value/hash slots; symbol object starts at `B-8` (the only unaligned symbol),
pad word at `B-16`. `symbol?` compares against the NIL constant.

### D5. Return-value signal retained (O; REGISTERS 5)
Carry clear = exactly one value is kept: it makes the common single-value
return a cheap `jc` that is never taken, as in SBCL. RBX is the saved-SP
register used only by multiple-value receivers (REGISTERS 5).

### D6. Stop-the-world without POSIX signals (C; GC 9.1, REGISTERS 8, BOOT 7.2, SAVE-RESTORE 4.8)
**Problem.** Drafts spoke of signals and polled safepoints; this is an OS.
**Decision.** Initiator sets `stop_requested` and sends an IPI; the handler
saves the context into the thread structure and parks the thread unless it is
inside pseudo-atomic, where it sets the PA-interrupted flag and parks on exit.
Contexts are scanned conservatively. Interrupt handlers use per-CPU stacks and
must not heap-allocate outside PA-safe code. COFF "safepoint" records remain
as *return-point maps*; the name does not imply polling.

### D7. All code is immobile; immobile space is mark-swept in place (S/O; GC 2.1/6.5/6.6/6.9, OBJECT-LAYOUT 12, COFF 4/7.3, FASL 4/7.2/10, BOOT 4/8)
**Problem.** The draft allowed code to move (CODE pages, fixup lists, `-delta`
re-biasing of PC-relative references) *and* let code embed 32-bit addresses
of fdefns and static data. Moving code breaks REL32 reach, makes return
addresses on stacks need pinning, and makes the "IMMOBILE" flag an unsound
option. It also left immobile space with no collector, so unloaded code leaks.
**Decision.** Code, symbols, fdefns and layouts always live in immobile space.
Closures and funcallable instances are ordinary dynamic objects. Immobile
space is collected only on full GCs by non-moving mark/sweep (bitmap 1 bit/16 B,
explicit mark stack, dead objects become fillers, free list). Return addresses
and interior simple-fun pointers mark their component; no pinning. Fixup lists
survive only for core rebase. FASL flag bit 0 is reserved.
**Rejected.** Moving code with fixups (slower GC, complex, breaks REL32);
never collecting code (leaks).
**Limitation.** Immobile space can fragment; accepted.

### D8. Saved heap restores into generation 5 (S; SAVE-RESTORE 3.2/3.6/4.4/4.8/4.9/7)
**Problem.** Restoring saved data as `PSEUDO_STATIC` made it uncollectable, so
"save again" could never shrink the image, contradicting SAVE-RESTORE 7.
**Decision.** Saved dynamic pages are generation 5. `PSEUDO_STATIC` means
static space only; `IMMOBILE` is its own page generation value.

### D9. Page table covers the whole arena (C; GC 2.2, BOOT 4.2/5.1)
The page table was sized for dynamic space only while GC 6.2 needed to
classify any address and static/immobile pages carry generations. It now
indexes `arena_pages`.

### D10. Section names at most 8 characters (S; COFF 1/12)
PE section names are 8 bytes inline; `.lversion` (9) was invalid. Renamed
`.lver`; the rule is stated in COFF 1.

### D11. PACKAGE-INFO aux record (C; COFF 3.1/5.9)
Symbol kind `0x09` and FASL 7.3 referenced package marker records that had no
format. Added tag `0x09` with flags, uses, nicknames, shadows.

### D12. Saved image limited to 4 GiB (S; SAVE-RESTORE 3.7/5)
PE `SizeOfImage` and section sizes are 32-bit. Save now checks and fails with
`save-error`. Larger heaps need a multi-file format (limitation).

### D13. Magic fields are 8 bytes, NUL padded (C; FASL 4, SAVE-RESTORE 3.4)
`"\x7FLFASL\0"` is 7 characters plus pad; documented explicitly.

### D14. SCRATCH never card-scanned; card scan set defined (S; GC 4.4)
Scan set = generations above the condemned one, IMMOBILE and PSEUDO_STATIC;
SCRATCH (conservative-pin staging) is excluded.

### D15. Closure vs simple-fun vs funcallable-instance evacuation (S; GC 6.5)
A function-tagged pointer could denote three different things; the draft only
handled simple-funs inside code. Now decided by header widetag; only closures
and funcallable instances are copied.

### D16. Forwarded objects' sizes (S; GC 6.6)
The draft said old sizes could be lost, yet step 6 of GC 6.1 walks pinned pages
after forwarding. Sizes are now recovered from the copy.

### D17. Weak "survived" definition (S; GC 8.1)
Survival now includes pinned, immobile-marked and non-condemned referents, not
only forwarded ones.

### D18. FASL PSEUDO-STATIC means static space (C; FASL 4/7.2, BOOT 8)
Cold `.ldata`/`.lrodata` go to static space (size configurable, default
16 MiB; the old fixed 4 MiB was too small).

### D19. Binding stack format and direction (C; REGISTERS 2/7, BOOT 7.3)
REGISTERS said (symbol, old-value) pairs, REGISTERS 7 and BOOT said (old
value, TLS index) and "grows upward". Unified.

### D20. Compatibility hash inputs listed (O; README)
Hash inputs were unspecified; README now enumerates them.

### D21. BOOT 4.1 table rows (C)
Boot tables and thread areas were listed as arena rows but live outside the
arena; clarified.

### D22. Immobile pages carry a distinct generation (C; GC 2.2, BOOT 5.1, FASL 7.2, COFF 5.1)
`gen = 0xFD` lets the card scan and weak processing treat immobile space
uniformly.

### D23. Authoritative thread-structure layout (C/O; THREADS.md, GC 3.1, BOOT 7.2, README)
**Problem.** Thread fields were scattered across REGISTERS, GC and BOOT with
no offsets, yet compiled code bakes them in. GC 3.1 also still gave each thread
a code allocation region although code is now allocated only in immobile space.
**Decision.** THREADS.md fixes a 32 KiB page-aligned block at R13: 0x100-byte
header (hot allocation/PA/binding fields below 0x80 for `disp8`), then a
4064-slot TLS area whose indexes are byte offsets from R13 (global across
threads). Stacks, context record and the Lisp `thread` instance are specified;
the thread block is outside the arena and never moves. The code region is
removed. Offsets are `abi_hash` inputs.
**Rejected.** Indexing TLS from a separate base (needs another register);
variable-size blocks (offset no longer a constant).

### D24. OS layer specified (OS.md)
**Problem.** BOOT.md ended at hand-off to Lisp; interrupts, scheduling, SMP,
devices and DMA were undefined, yet GC.md and THREADS.md depend on them
(IPI stop-the-world, interrupted pseudo-atomic sections).
**Decision.** Single address space, ring 0 only, no syscalls. A runtime core
reached through a `runtime_vector`; GS holds the per-CPU block while R12/R13
keep their Lisp meaning; raw (non-allocating) vs deferred (Lisp) interrupt
handlers; per-CPU priority run queues with work stealing; a global lock order;
IPI_STOP on an IST stack; page-table-based guard pages only (no write-barrier
protection); DMA buffers only from an unmovable static pool
(`--dma-pool-size`).
**Rejected.** POSIX-style processes and syscalls; polled safepoints;
masking IF for `WITHOUT-INTERRUPTS`.

### D25. The whole system is Lisp, down to the metal (OS.md 1.1, 1.2)
**Problem.** OS.md first described the runtime core as a separate
non-Lisp kernel written in assembler, which contradicts the project goal.
**Decision.** No C or foreign assembler anywhere. L0/L1 are written in
`SYS-RAW`, a non-allocating, statically-dispatched Lisp subset with
intrinsics for privileged instructions, port/MMIO access and atomics,
plus `define-naked` functions for stubs. The assembler (`SYS-ASM`) is a Lisp
library shared with the compiler. The first image is built once by a
host-Lisp cross-compiler, after which the system is self-hosting. Layout
constants come from a single Lisp source that also generates `abi_hash`.
**Rejected.** A small C kernel; hand-written `.asm` files; a permanent
dependency on a host Lisp.
**Consequence.** A compiler/ABI document (the next design step) is now on the
critical path: `SYS-RAW` rules, VOP/intrinsic catalogue and the cross-compiler
are specified only at outline level in OS.md 1.1-1.2.

### D26. Compiler/ABI specified; syscalls are continuation-passing (COMPILER.md)
**Problem.** The compiler, VOP model and the interface between system
services and callers were undefined; error reporting by return codes or
dynamic condition search would lose exhaustiveness and cost on the hot path.
**Decision.** COMPILER.md defines a continuation-based IR (IR1/IR2), the
register allocator and the standard ABI. Syscalls are declared with
`define-syscall` and a typed set of **outcomes**. Success = ordinary return
(zero extra cost); each alternative outcome is a code address in a
**continuation record (KREC)** built in the caller's frame and passed in R8.
Raising an outcome jumps through the KREC, unwinding dynamic state only if it
changed. Default continuations signal conditions, so direct-style code still
works; retry continuations give restarts; signatures are `abi_hash` inputs.
**Rejected.** Error codes in registers (not exhaustive, easy to ignore);
condition-system-only errors (dynamic search, no static checking);
heap-allocated continuations for every call (allocation on the hot path).

### D27. SYS-RAW specified (SYS-RAW.md)
**Problem.** OS.md and COMPILER.md relied on a restricted low-level dialect
without defining it, leaving the collector, interrupt code and drivers without
a checkable contract.
**Decision.** SYS-RAW.md defines 12 compile-time restrictions (no allocation,
binding, unwinding or unknown calls), raw machine types (`sys:word`, `sys:sap`,
`sys:phys`), a catalogue of intrinsics (CPU control, volatile memory/MMIO,
ports, atomics under x86-TSO, thread/per-CPU access, pseudo-atomic), `defstatic`
static data, `define-raw-struct` as the single source of ABI offsets,
`define-naked` and the `SYS-ASM` assembler syntax, and the GC and interrupt
rules for raw code.
**Rejected.** A separate assembler language and macro system; making raw
restrictions warnings; heap allocation with a special "raw heap".

### D28. SYS-ASM is LAP (LAP.md)
**Problem.** SYS-RAW.md 11 sketched an assembler syntax that did not match the
existing LAP library (keyword registers, `(@ ...)` memory operands).
**Decision.** LAP (`d:\repositories\lap`) is the system assembler, disassembler,
COFF writer and linker. Its syntax is authoritative; LAP.md documents it and
lists additive extensions (sections, symbol kinds, relocation kinds, data
directives, debug maps) needed by the OS.
**Rejected.** A second assembler with a translation layer.

### D29. HAL specified (HAL.md)
**Problem.** OS.md scattered hardware facts (APIC, timers, PCI, DMA, console,
power) across sections with no single contract for drivers.
**Decision.** HAL.md defines the HAL scope, boot phases H0-H7, a
boot-selected `hal_ops` table reached through the runtime vector, inline
intrinsic-level services, interrupt-controller, time, MMIO/port/PCI/DMA
rules (x86-TSO ordering, PAT types), early console, power, CPS error
conventions, and rebuild-on-restore of all hardware state.
**Rejected.** A loadable or relinkable HAL; per-driver direct hardware access;
using the IOMMU or AML in the first milestone.

### D30. Initial drivers specified (DRIVERS.md)
**Problem.** OS.md 10.3 listed devices without a framework or per-driver contract.
**Decision.** DRIVERS.md defines the driver framework (probe/attach, resource
ownership, raw handler plus deferred half, static rings and tag tables, CPS
outcomes) and the P0-P2 drivers: UART, GOP console, PS/2, virtio-blk, NVMe,
virtio-net, xHCI/HID, AHCI, e1000. Modern virtio only, no IOMMU, no
transitional devices.
**Rejected.** Legacy virtio and IDE; passing moving objects to hardware;
per-driver ad hoc error signalling from raw code.

### D31. Implementation strategy (STRATEGY.md)
**Problem.** The specification set had no build order or verification plan.
**Decision.** STRATEGY.md fixes cross-compile-first bootstrapping, QEMU before
hardware, milestones M0-M9 with scripted exit criteria, a diagnostics-first
runtime-core order, model-tested collector, always-on debug checks, a risk
register and a deferral table.
**Rejected.** Self-hosting from the start; building features before a
verified end-to-end slice (compile, load, run one function on the target).

### D32. Windows kernel driver support (WINDRV.md)
**Problem.** New hardware needs drivers; writing a native one per device is
slow, while vendors ship Windows `.sys` drivers.
**Decision.** Support loading unmodified x64 `.sys` drivers via a PE loader
into a non-moving foreign region, an ABI bridge that owns R12/R13 and uses the
existing FOREIGN thread state, `foreign_sp` and alien stack, an independently
written NT personality (ntoskrnl/hal/NDIS/StorPort/KMDF/USB in tiers), IRQL
mapped onto interrupt classes (new per-CPU `irql`), and adapters to the
OS block, network and input protocols. Foreign memory holds no Lisp
references; nothing movable is passed to drivers. Off by default
(`--nt-drivers`); drivers are trusted; native drivers win in `PROBE`.
**Rejected.** Running drivers in a separate address space (no IOMMU, high
cost); interpreting INF files; supporting display/audio/Wi-Fi stacks in the
first revision; letting the collector know about drivers.

### D33. Physmap instead of an identity map
**Problem.** BOOT.md mapped scattered physical blocks at consecutive virtual
addresses at `ARENA_BASE`, while OS, SYS-RAW, HAL and WINDRV all assumed an
identity map with physical == virtual. These contradict each other and
`ARENA_BASE = 0x1000_0000` would collide with identity-mapped RAM.
**Decision.** All RAM is mapped linearly at `PHYS_MAP_BASE`
(`0x0000_2000_0000_0000`); the arena is a separate virtual mapping. Boot heap,
thread areas, per-CPU blocks, DMA pool and NT pool live outside the arena and
are reached through the physmap. The DMA pool is physically contiguous (a
sub-pool below 4 GiB). `hal:dma-allocate` returns `(values sap phys)` with
distinct values; `sys:phys->sap` is one add; `hal:virt->phys` walks the page
tables for arena addresses; `MmGetPhysicalAddress` uses these. The loader's
identity map is used only until the kernel's CR3 is installed and for UEFI
runtime-services calls.
**Rejected.** Identity-mapping the arena (collides with the low base and
forces the arena to be physically contiguous); relocating `ARENA_BASE` into the
high half (loses 32-bit addressing of static/immobile objects).

### D34. Smaller harmonization fixes
- UEFI is the reference boot platform; other loaders must provide the same
  boot-info fields (README).
- HAL 5.2 `hal:` inline names are aliases of the canonical `sys:` intrinsics.
- The per-CPU block is 20 KiB (4 KiB structure + 16 KiB interrupt stack)
  allocated from the boot heap, not static space.
- WINDRV: NT drivers use the existing 1 MiB alien stack with an enforced 64 KiB
  budget, not an enlarged stack.
- `(:no-peephole)` added to LAP as extension 12.10.
- STRATEGY milestones reordered (M9 before M10); README reading order puts
  DECISIONS last and its scope text is refreshed.

### D35. Runtime library, debug information and conformance (RUNTIME.md)
**Problem.** No document covered the CL library scope, CLOS/condition
bootstrap, out-of-memory and FP-trap behaviour, debug info, versioning,
testing or a Lisp-level security model.
**Decision.** Added RUNTIME.md: five layers L0-L4; two-stage CLOS bootstrap;
unified trap-to-condition table; emergency heap reserve; MXCSR saved per
thread; debug-info records (function, PC, variable, call-site, source maps);
OS-API major version recorded in FASLs; test suites; verifier-based loading
restrictions and signed remote FASLs.
**Rejected.** Full MOP in the first revision; precise stack maps for the first
collector (call-site maps are recorded but unused).

### D36. A FAT32 data disk shared with Windows (DATA-DISK.md; OS 11, DRIVERS 1/14/15, HAL 11, STRATEGY 3)
**Problem.** Nothing persists between boots: DJOS has no storage driver, and
the planned file systems (OS.md 11) are LFS, which Windows cannot read, and a
read-only FAT32 boot volume. Files could not move between Windows and DJOS.
Under Hyper-V generation 2 the problem is worse: its only disk controller is
the synthetic SCSI controller on VMBus, and DRIVERS.md planned only virtio-blk,
NVMe and AHCI, none of which exist there.
**Decision.** A second VHDX holds a GPT basic-data partition named
`DJOS-DATA` with a FAT32 volume. Windows reads and writes it after
`Mount-VHD`; DJOS mounts it read-write. The disk has one owner at a time; the
run scripts dismount it from Windows before a VM starts and mount it on
request while no VM runs. Write ordering instead of a journal (new data, FAT,
directory entry, then freeing old clusters, with a flush between each) limits
crash damage to lost clusters (one cross-link in a rename), and the volume's
dirty flag makes a crashed side's partner mount read-only or run `chkdsk`.
Built in three steps on the polled console kernel, ahead of M5: block layer
and virtio-blk under QEMU; FAT32 read-write; VMBus (hypercall page, SynIC
polled, version 5.x connection, GPADLs, ring buffers) and StorVSC (vstor
protocol 5.1 or newer, SCSI READ/WRITE (16)) under Hyper-V. The data disk is
found by its GPT, not by its controller location, so one disk serves QEMU and
Hyper-V.
**Rejected.** exFAT or NTFS (much larger; FAT32's 4 GiB file limit is
acceptable for now); LFS plus a Windows file-system driver; writing to the
boot ESP (a bug could stop the machine booting); file transfer over the serial
line (not a file system; kept as a possible aid); network sharing (no network
stack, and Hyper-V's network adapter is VMBus too); Hyper-V generation 1 IDE
(it boots only with BIOS); NVMe through Direct Device Assignment (server hosts
and spare hardware only); loading Windows' own `storvsc.sys` through WINDRV
(not implemented, and it pulls in `vmbus.sys` and StorPort); concurrent access
through shared VHDX (meant for cluster file systems).

### D37. Interim images: LFB1 bundles restored into a running session (SAVE-RESTORE 8; FASL 11, COLD 6.7, GC 5)
**Problem.** SAVE-RESTORE 1-7 needs pieces that do not exist yet: PE core
writing, a boot-time restore entry, immobile code, a page table and pointer
maps. Without them a session's work (definitions typed at the REPL, loaded
libraries, data) was lost at every reboot.
**Decision.** `(disk-save path)` writes an image to the data volume and
`(disk-restore path)` loads one into the running session. The image is an
LFB1 bundle: a header frame (magic `"DJOSIMG1"`), the cons and vector halves
of generation 3 after a full collection, and the frames of the members linked
at run time. Restore copies the heap into generation 3's free space, relocates
it, sets static root slots 0-4 (the packages) from the image and lets the
collector drop the old heap. The session's device state (slots 5-15) is kept,
and the REPL simply continues. Code stays outside the heap. The kernel and cold
set must match the image (address, length and CRC of each boot member's
text). Run-time members are shared when the session has them at the same
address, and relinked otherwise, with closure entries and string literals
moved per member.
**Rejected.** Writing the PE core of SAVE-RESTORE 3 now (it needs immobile
space and the boot-time restore path, M3/M4 work). Restoring at boot before
storage is up (the image is read through the storage stack, which must keep
its own state). Overwriting the heap in place at its saved addresses (the
running session's objects would be corrupted, and the arena layout depends on
memory size). Saving code inside the image (cold code is in the boot heap,
whose addresses another boot might give to something else; it is checked
instead).
**Limitation.** An image only restores under the same kernel and cold set.
Raw addresses held as fixnums are not translated, and whatever the saving
caller's stack holds is saved.

### D38. CLC: a Common Lisp compiler and runtime written in Common Lisp (STRATEGY M2; OBJECT-LAYOUT, RUNTIME)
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

### D39. Unwind-protect cleanups run with interrupts deferred (OS.md 5.5; THREADS.md 7, REGISTERS.md 5.3)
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

### D40. The full metaobject protocol (RUNTIME.md 2.1; supersedes D35's rejection, closes RUNTIME.md 9)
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

### D41. The warm load: a FASL.md loader in the cold set, fed from the ESP (COLD.md 6.1, 6.5, 6.8; FASL.md 4-8, 11; BOOT.md 2)
**Problem.** The warm bundle reached the cold image only over COM1, as
single-section COFF objects linked by the kernel's assembly loader, which
knows REL32 only and runs no load-time actions. A warm set that defines the
rest of the OS needs top-level forms, data and a loader it can grow. The
pattern SBCL suggests, a FOP byte-code stream interpreted by `fasload`, is
ruled out by FASL.md, whose FASLs are COFF objects and whose only opcode
stream is `.linit`.
**Decision.**
- **Staging.** The UEFI stage reads `\warm.bundle` from the boot volume into
  `EfiLoaderData` pages below 4 GiB (kernel `:warm :esp`). Every kernel writes
  a 64-byte boot information block at static base + 3392 (`DJOSBOOT`, version,
  address, length, CRC-32, flags). The memory-map scan ignores loader data, so
  neither the boot heap nor the arena takes those pages.
- **Format.** Each warm source becomes one FASL member (`fasl-writer.lisp`)
  with the sections `.lfasl` (FASL.md 4 header: magic, version, flags
  HAS-INIT and BUNDLE-MEMBER, layout and ABI hashes as CRC-32s of the host's
  constants, `init_count`, the digest of the later sections), `.ltext`,
  `.ldata` and `.linit`.
  - `DEFUN` becomes DEFINE-FUNCTION, whose third operand is the closure
    signature, since there are no fdefns or code headers to carry the arity.
  - A literal `DEFPARAMETER` becomes SET-SYMBOL-VALUE.
  - `DEFINE-ADDRESS` becomes an `ADDR64` word plus the implementation opcode
    `#xF0` SET-SYMBOL-ADDRESS.
  - Every other form becomes CALL-THUNK of a generated function.
  - Name operands are undefined kind-`#x01`/`#x04` symbols, interned rather
    than linked.
- **Loader.** `cold-fasload` (`cold-fasload.lisp`) is a cold member written in
  the cross-compiled subset, and the cold entry `cold-start` calls it. It uses
  only raw memory primitives, the DMA pool and the package library.
  - It checks the frames in index order, and each header, hash and digest.
  - It copies `.ltext` and `.ldata` to the DMA pool.
  - It resolves undefined symbols against the warm functions linked so far,
    then through the new raw primitive `resolve-name`, which is the kernel's
    own resolver (exports, then cold members) with a miss returning 0
    instead of halting.
  - It applies `REL32` and `ADDR64` relocations, then runs each member's
    actions before the next member loads.
  - The new raw primitive `boot-info` returns the block's address, and
    `entry-closure` gained an optional signature argument.
- **The serial path** (`:warm t`) stays for its tests and links only the warm
  sources' `DEFUN`s.
**Rejected.**
- A FOP stream (FASL.md says FASLs are COFF objects with no bytecode
  interpreter).
- Growing the assembly loader into the action executor: the loader that
  defines the OS should be Lisp, and the kernel only stages bytes.
- Embedding the warm bundle in the EFI image: it would not be replaceable
  without relinking the kernel.
- AllocateAnyPages: it may return memory above the 4 GiB identity map on large
  machines.

### D42. Self-hosting CLC: the target compiles the compiler (COMPILER.md; D38, D41; FASL.md 11; COLD.md 6.8)
**Problem.** CLC ran only on the host. It used SBCL's quasiquote structures and
float bits, and it assembled through LAP, which needs SERIES and other
libraries the target lacks. The target's COMPILE-FILE wrote source text. So
DJOS could not compile its own compiler.
**Decision.**
- **Portable sources.** `clc.lisp`, `clc-codegen.lisp` and `clc-unit.lisp` are
  portable Common Lisp. SBCL-only code is under `#+sbcl` (the host reader's
  quasiquote, float bits, SB-MOP imports). The target's reader expands
  backquote itself and its `*features*` have `:djos`, not `:sbcl`.
- **Assembler.** `clc-asm.lisp` is CLC's own x86-64 assembler and COFF writer,
  covering the instructions CLC emits. It reproduces LAP's choices exactly:
  - the shortest encoding;
  - LAP's layout rounds, in which branches start short, are encoded against
    the previous round's label addresses, and only grow;
  - LAP's symbol table: every label, by address then name, and undefined names
    in the order of their first relocation.
  For the whole runtime unit (7.6 MB) its output is byte-identical to LAP's,
  and it is 17 times faster. CLC no longer uses LAP.
- **The image's environment.** On the target, CLC consults the running image
  after its own tables: specials (symbol flag 2), constants (flag 4), symbol
  macros (`%symbol-macro`) and macros (`macro-function`). The runtime's macro
  expanders then receive CLC's environments, which are lists. The runtime's
  `%environment-macro` and `%symbol-macro-expansion` send a list environment
  to `%*foreign-environment-macro*` and `%*foreign-environment-symbol-macro*`,
  which `clc-target.lisp` sets when the compiler loads.
- **Native COMPILE-FILE.** `clc-target.lisp`, part of the compiler source only,
  replaces COMPILE-FILE with `native-compile-file`:
  - each form is read after the one before it is processed
    (`compile-unit-to-lap` accepts a form reader);
  - the file becomes one CLC unit named after it, written as an LFB1 bundle of
    one member;
  - `*gensym-counter*` is bound to 0, so the output depends only on the source
    and the compiler.
- **Run-time linker.** `fasload` (`clc-runtime/system.lisp`) is Lisp, unlike
  the kernel's assembly loader:
  - it checks each frame (magic, index, CRC-32);
  - it copies the code to the DMA pool;
  - it applies the REL32 relocations, resolving each undefined name once
    through the kernel's `resolve-name` (kernel exports, then the boot-linked
    runtime unit's routines);
  - it calls the unit's entry, which interns the unit's symbols into their
    packages, builds its constant vector and runs its toplevel forms.
  The kernel's loader looks a name up per relocation by scanning every
  member's whole symbol table, which is far too slow for a compiler-sized
  unit. New CLC primitives: `%mem-ref8`, `%mem-set8`, `%mem-ref32`,
  `%mem-set32`, `%dma-allocate`, `%resolve-name`, `%boot-info` and
  `%call-unit-entry`. A kernel option `:dma-pool-bytes` sizes the pool.
- **Initrd and the warm load.** A `:warm :esp` kernel stages an initrd from the
  boot volume (D41's staging), in the format `DJOSINRD`, version, count, then
  per file: name length, data length, name, data, padding to 8 bytes.
  - `cold-boot` reports the boot information block.
  - `load-warm-modules` installs the files on the volume in memory, `.fasl`
    files as bytes, and fasloads each `.fasl` file in order.
  - The runtime's last form runs `/src/script.lisp` from the initrd with the
    target's READ and EVAL.
- **Bootstrap.**
  - `/src/compiler.lisp` is the concatenation of `constants.lisp`, the four CLC
    files and `clc-target.lisp`.
  - The host compiles it with CLC, reading it as the target does, into the
    stage-0 FASL `/warm/compiler.fasl`.
  - On the target: stage 0 compiles the source into stage 1, stage 1 is loaded
    in place of stage 0, and stage 1 compiles the source into stage 2. Stage 1
    and stage 2 must be the same bytes.
**Rejected.**
- Porting LAP to the target (SERIES, FOLD and the disassembler-derived template
  tables are far more than CLC needs).
- Self-hosting the M1 subset compiler (`compiler.lisp`): it compiles only the
  subset and emits LAP for the host.
- Linking through the kernel's `load-bundle`: its per-relocation symbol-table
  scans, and its member table is unnecessary for units that reach each other
  through symbols.
- Interpreting CLC on the target instead of compiling it: a fixed point needs
  the compiler's own output to run.

### D43. Genesis: the CLC runtime comes from the initrd (COLD.md 6.5, 6.9; D41, D42)
**Problem.** The CLC runtime was one host-compiled unit linked into the
kernel. Only the compiler and later programs came through `fasload`, and
`fasload` is part of that runtime. So the cold image held the whole system,
and the warm load could only add to a world that was already complete.
**Decision.**
- **Split.** A genesis boot links only the **genesis unit** into the kernel:
  - `boot.lisp`: the raw package registry, `%intern-for-load` and the early
    error handler;
  - the primitives' functions;
  - `genesis.lisp`.
  Every later runtime file is a **warm module**: one CLC unit, compiled on the
  host in load order, written to the initrd as `/boot/NAME.fasl`. The macro
  files come last and are compiled for the target only, as in the
  single-unit runtime. Units reach each other through symbols, and each unit
  interns its own symbols at its entry through the registry of `boot.lisp`.
  So the split changes no code; it only changes which unit holds a file.
- **The cold loader.** `%genesis-load` (`clc-runtime/genesis.lisp`) is the
  genesis unit's last toplevel form. It conses nothing and uses no warm
  function: primitives and `boot.lisp` only, with its tables in the DMA pool
  (the CRC-32 table, a name cache per unit by symbol index, the table of
  loaded modules). It:
  - checks the boot information block and the initrd's magic and CRC-32;
  - links and runs every `.fasl` file in initrd order, the order the host
    builder wrote: per LFB1 frame it checks the magic, index and CRC-32;
  - copies the code to the DMA pool and applies the REL32 relocations,
    resolving undefined names through `resolve-name` (kernel exports and the
    genesis unit's routines; long names are passed in place in the string
    table);
  - calls the unit's entry.
  Any failure prints `DJOS: genesis: <message>` and halts.
- **Afterwards.** `%*genesis-modules*` holds the address of the table of
  loaded modules. Each module is recorded before it runs, because a module's
  toplevel may itself call `load-warm-modules`. `load-warm-modules` neither
  installs nor loads those modules. It checks the initrd's CRC-32 in place:
  copying the whole 12 MB initrd into a heap vector exhausted the arena. Files after the
  runtime, such as the stage-0 compiler `/warm/compiler.fasl` or a test unit,
  are loaded by genesis in the same pass. `clc-fin-trampoline` became a global
  symbol, since `clos` now links against it from outside the genesis unit.
- **Host.** `split-runtime` (clc-test.lisp) compiles the genesis unit and the
  warm modules once per session. `boot-split` boots them, with extra initrd
  files and a final unit. `run-target` (CLC-QEMU) and `selfhost-boot` use it
  when `*genesis-boot*` is true, the default. The final unit starts with
  `(%compile-mode :normal :dump-macros t)`, the mode it inherited in the single
  unit. Without it, a test's `defmacro` defined no macro function on the
  target, so `macroexpand-1` returned the form unchanged. The single-unit runtime remains
  for the ANSI harness and the assembler test.
- **The genesis disk and the listener.** `build-genesis-disk!` writes a
  GPT/FAT32 disk (raw and VHDX) whose ESP holds the genesis kernel and an
  initrd of the runtime modules, the compiler's source, the stage-0 compiler
  and a unit that starts `listener`. Once written, the disk needs nothing
  from the host: genesis links the system from the disk, and the listener
  reads COM1. COM1 is polled through the new CLC primitives `%io-in8` and
  `%io-out8`; `clc-asm.lisp` gained `in al, dx` and `out dx, al`, encoded as
  LAP does. The console reads end of file until the listener turns input on,
  so programs without a terminal never block.
**Rejected.**
- Loading the warm modules with `fasload`: it is part of the warm system and
  conses into hash tables before they exist.
- Linking warm modules in place in the staged initrd: that would change the
  bytes `load-warm-modules` installs as files.
- One FASL for the whole warm runtime: one module per file names the failing
  layer and keeps the order visible in the initrd.

## 3. Retained decisions

- 16-byte objects, 4-bit lowtags, SBCL widetags (OBJECT-LAYOUT).
- Calls through fdefn `raw-addr` slots; RAX/RCX/RDX/RDI/RSI convention.
- 32 KiB pages, 512 B cards, six generations, stop-the-world, conservative
  stacks with precise heap.
- FASLs and cores are real COFF/PE files readable by standard tools.

## 4. Open issues and limitations

- Immobile space fragmentation; no compaction.
- Saved image < 4 GiB.
- Images are interim (SAVE-RESTORE.md 8, D37): restore only under the kernel
  and cold set that saved them, into a running session; no PE core yet.
- Network protocol stacks and the LFS on-disk format are
  specified only at interface level (FAT32 is specified in DATA-DISK.md 6).
- The VMBus and StorVSC constants of DATA-DISK.md 8-9 come from the Linux and
  FreeBSD drivers, as VMBus has no public specification. They were confirmed
  against a Windows 11 host, with one correction (DATA-DISK.md 16.3); other
  hosts may differ.
- The data disk's host-side FAT32 tests, crash simulation and VMBus golden-byte
  tests (DATA-DISK.md 12.1) are not written yet (DATA-DISK.md 14).
- No IOMMU: DMA-capable devices (and NT drivers) are trusted.
- SYS-RAW.md 11.1 assembler examples use an informal syntax; LAP.md is
  authoritative.
- Single-pass stop-the-world only; no concurrent or incremental GC.
- Non-ASCII package/symbol names rely on the string encoding of
  OBJECT-LAYOUT 10.2.
- Physical vs. virtual memory, intrinsic names, constants, and the reading
  order were cross-checked across all documents (D33-D35).
- None of the documents has been validated against an implementation.
- The warm loader (D41, COLD.md 6.8) implements only `REL32`/`ADDR64` and
  the actions DEFINE-FUNCTION, SET-SYMBOL-VALUE, CALL-THUNK and
  SET-SYMBOL-ADDRESS. It has no `.lsym`/`.lfdefn`/`.llayout`, no GC
  registration and no load atomicity (FASL.md 7.5-7.6). Warm code is not in
  the kernel's member table, so run-time `load-bundle` and images cannot
  resolve against it. The cold bundle is still embedded in the kernel.
- Self-hosting (D42) has these limits:
  - Code loaded by `fasload` stays in the DMA pool for good, and is not in the kernel's member table, so images cannot hold it.
  - Files compiled on the target live only in the volume in memory.
  - Compiling and loading in QEMU under TCG takes minutes.
  - The host's stage 0 and the target's stage 1 differ: the hosts' readers expand backquote differently. Only stage 1 and stage 2 are compared.
  - The compiler state left by the first compilation (macros, specials) is still present during the second. This is harmless only while nothing in the compiler's source is used before it is defined.
- `unwind-protect` cleanups do not yet defer interrupts (D39). Nothing can
  interrupt them while the kernel has no asynchronous interrupts, but CLC's
  `cg-uwp` must set `INTERRUPTS_DISABLED` around its cleanups before deferred
  handlers or `interrupt-thread` exist.

## 5. Validation record

- Every `X.md N.M` citation was checked against the actual headings of the
  target document by script.
- Retired terms were grepped and removed: `card_mask`, modulo/aliasing card
  tables, `CODE` page type, `.lversion`, signal/safepoint wording for GC,
  `PSEUDO_STATIC` as the restored heap generation, "high" default base.
- Implementation started (STRATEGY.md M0): `constants.lisp` and `sysraw.lisp` with golden-bytes tests (`sbcl --load run-tests.lisp [--end-toplevel-options --lap]`). The golden tests found a LAP bug (fences encoded with ModRM rm=3 instead of 0), fixed in the LAP disassembler.
- The genesis listener reads the Hyper-V synthetic keyboard too (2026-12-08, DRIVERS.md 7a, COLD.md 6.9). The listener disk's kernel is built with `:console` (framebuffer output, PS/2). The kernel exports `GENERIC-INPUT-POLL` (COM1, PS/2 and the VMBus ring in a console kernel, COM1 alone otherwise) and `GENERIC-VKBD-ATTACH`. CLC's console reads through `%input-poll`, and `listener` first runs `%vmbus-keyboard-start`, a Common Lisp VMBus client in `system.lisp` (new CLC primitives `%cpuid`, `%rdmsr-lo`, `%wrmsr`, `%hypercall`, `%hypercall-fast`, `%mfence`, `%vkbd-attach`; `clc-asm.lisp` encodes CPUID, RDMSR, WRMSR and MFENCE). In a generation 2 VM (2 GiB), text typed through `Msvm_Keyboard` evaluated `(+ 1 2)` and `(format nil "~R" 42)`, wrote a file, ran `compile-file` and `fasload` on it and called the result; raw scan codes with Shift and the keypad Enter and `(quit)` worked too. Under QEMU with WHPX, which reports a Microsoft hypervisor, the listener prints `DJOS: VMBus: no connection` and starts without delay. Every suite passes, including CLC-QEMU and CLC-SELFHOST (the fixed point holds with the new primitives).
- The Hyper-V synthetic keyboard works (2026-12-08, DRIVERS.md 7a). `vmbus.lisp` opens the keyboard's VMBus offer (`F912AD6D-2B17-48EA-BD65-F927A61C7684`), negotiates synth-kbd protocol 1.0 and publishes the inbound ring in new console fields `:vkbd-ring`/`:vkbd-mask`. The console kernel's `:input-wait` polls it in `:vkbd-poll` after COM1 and PS/2. Keystrokes go through `:scancode-char`, the set-1 decoder split out of `:ps2-poll`; Unicode key-down events (text the host types) give their character directly. In a generation 2 VM (1 GiB, no data disk), `Msvm_Keyboard.TypeText` and `TypeKey` typed `(+ 1 2)`, a string with spaces and quotes, Backspace and `quit` at the REPL. `TypeScancodes` typed Shift, the keypad Enter (E0 1C) and right Ctrl+U (E0 1D). The boot prints `DJOS: VMBus keyboard ready`. OS-QEMU test `os-vmbus-keyboard-ring` feeds a fabricated ring whose packets wrap around its end, including a skipped completion packet; it reads `Hi!` and consumes every packet. `test-hyperv.ps1` gains two keyboard checks (not yet run: it needs an elevated shell). KERNEL, OS and OS-QEMU pass.
- The genesis disks boot in Hyper-V (2026-12-07, D43). The self-host disk
  ran in a generation 2 VM (2 GiB, `run-hyperv.ps1 -Genesis -SelfHost`) with
  no input. Genesis loaded the runtime and the compiler from the VHDX, and the
  target compiled the compiler twice to the same bytes: `*** DJOS IS FULLY
  SELF-HOSTING ***`, 54 s from VM start to power-off.
  - The listener disk took a session over the VM's COM1 pipe, sent one byte
    at a time: arithmetic, a DEFUN, an error report (`(car 5)`), a file
    compiled with `compile-file` and `fasload`ed (`(27 T)`), `(quit)`.
  - Under QEMU, CLC-SELFHOST `genesis-disk-fixed-point` (raw image, serial to
    a file, no input) passes in 89 s together with `genesis-disk-listener`.
- The genesis disk boots into the listener with nothing from the host
  (2026-12-07, D43, COLD.md 6.9). `build.lisp` writes
  `build/genesis/djos-genesis.{img,vhdx}` (64 MiB; initrd 12 MB). The new
  CLC-QEMU test `genesis-disk-listener` boots the raw image as a disk and
  types a session over COM1: genesis loads the 25 runtime modules and the
  compiler; `(+ 1 2)` gives 3; a DEFUN; `(car 5)` reports an error and the loop
  goes on; a file written, `compile-file`d natively, `fasload`ed and called
  (`(27 T "COMMON-LISP-USER")`); `(quit)`. 12 checks pass, in 10 s under WHPX.
  - CLC (11 checks, `assembler-matches-lap` included, with the runtime now
    using `in al, dx`) and CLC-QEMU (48 checks) pass.
  - The fixed point holds under WHPX: 84 s, against 755 s under TCG.
- QEMU runs on the Windows Hypervisor Platform by default on Windows
  (2026-12-07). Every host-side QEMU launch takes its accelerator from
  `djos-kernel:*qemu-accelerator*`: `:whpx` on Windows, `:tcg` elsewhere,
  `DJOS_QEMU_ACCEL` or `run-tests.lisp --accel NAME` to override.
  `run-qemu.ps1 -Accel` and `run-qemu.sh` (`DJOS_QEMU_ACCEL`) do the same.
  - Under WHPX, KERNEL (331 checks, 554 s), OS-QEMU (153, 94 s) and CLC-QEMU
    (36, 77 s against about 25 minutes under TCG) all pass.
- Genesis: the CLC runtime comes from the initrd (2026-12-07, D43, COLD.md
  6.9). The kernel carries only the genesis unit (147 KB: `boot.lisp`, the
  primitives' functions, `genesis.lisp`). Its non-consing cold loader links
  and runs, from the initrd, the 25 runtime modules in load order (`lists` ...
  `packages` ... `reader` ... `eval`, `clos` ... `system`, `macros`, `loop`;
  9.4 MB), then the stage-0 compiler, then the program's unit.
  - The fixed point holds on this boot: the target compiles CLC with the
    stage-0 compiler genesis loaded, loads stage 1, compiles again, and the two
    FASLs are equal (`*** DJOS IS FULLY SELF-HOSTING ***`, 755 s in QEMU, TCG).
  - CLC (11 checks) and CLC-QEMU (36 checks, every corpus on the genesis boot)
    pass.
  - Three faults found on the way. `clc-fin-trampoline` was not a global
    symbol. The program unit lacked the dumped-macro mode it had inherited
    inside the single unit (`macroexpand-1` failed in `iteration`).
    `load-warm-modules` copied the whole initrd into the heap to check its
    CRC-32 and exhausted the arena; the CRC is now computed in place, and
    modules genesis loaded are neither installed nor loaded again. Each
    module is recorded before it runs, since the script unit calls
    `load-warm-modules` itself.
- The cold image boots in Hyper-V (2026-12-07). `djos-os:build-cold-disk!` (run by `build.lisp`) packages it as `build/cold/djos-cold.{img,vhdx}` with `\warm.bundle` beside the kernel. `disk-image.lisp` now writes a name that is not upper-case 8.3 as a VFAT long name with a `BASE~N.EXT` alias (the helpers moved there from `data-disk.lisp`), and its reader finds files by either name. OVMF opens `\warm.bundle` from the real disk (KERNEL test `cold-disk-boots-cold-then-warm`). `.\run-hyperv.ps1 -Cold` in a generation 2 VM (1 GiB) printed the cold load, `cold load finished`, the warm actions, `warm code returned 45` and `compiled code returned 30`, and the script then turned the VM off. With a data disk it also mounted it over VMBus/StorVSC and loaded `lib.fasl` from it. The OS test `disk-image-long-names` replaces the old checks that rejected such names.
- CLC compiles itself on the target to a fixed point (2026-12-07, D42). The target boots in QEMU (2 GiB, TCG) with an initrd holding `/src/compiler.lisp` (179 KB: constants, CLC, its assembler and `clc-target.lisp`) and the host-compiled stage-0 FASL (2.3 MB). It runs the definition of done as typed, read and evaluated by the target: `(cold-boot)`, `(load-warm-modules)`, `compile-file` to `/tmp/c1.fasl` (2,387,307 bytes), `(fasload "/tmp/c1.fasl")`, `compile-file` to `/tmp/c2.fasl`, `(assert (fasl-binary-equal ...))`. It prints `*** DJOS IS FULLY SELF-HOSTING ***` after about 16 minutes of QEMU: about 85 s for the warm load, and 5 to 6 minutes per compilation. The collector survives both compilations.
  - CLC's assembler gives LAP's bytes for the whole runtime unit (7,600,596 bytes; 0.7 s against LAP's 11.9 s). The host CLC suite checks this, plus relocations, the initrd layout and the portability of the compiler's source.
  - Full run after the change: CONSTANTS, GC-SIM, GC-GEN-SIM, SYSRAW, COMPILER, OS, CLC (11 checks), KERNEL (326), OS-QEMU (153) and CLC-QEMU (36, every corpus now assembled by CLC's assembler) all pass.
  - Before the fixed point: stage 0 compiled a small file natively on the target (`defmacro`, `defstruct`, `loop`, specials) and the result ran (`native-compile-file`, CLC-QEMU); a 32 KB file compiled in 41 s.
- Warm load from the ESP (2026-12-07, D41, COLD.md 6.8). The UEFI stage stages `\warm.bundle` and writes the boot information block. The cold member `cold-fasload` links the warm FASL member (header, `.ltext`, `.ldata`, `.linit`; REL32 and ADDR64) and runs its actions in source order. The output of `warm-fasload-from-esp` shows `warm init`, `*WARM-BASE*` = 40, `(square 7)` = 49 called through an ADDR64 address, and `warm code returned 45` through the function DEFINE-FUNCTION bound. The boot switches to the warm load only once the cold load has finished: `cold-start` runs `cold-main`, prints `cold load finished`, then calls `cold-fasload`. The test asserts that order. The cold entry returns 30.
  - Negative tests: no file on the ESP gives `no warm bundle`; a flipped byte gives `bundle member CRC mismatch`; an ADDR64 against a missing name gives `unresolved symbol MISSING-FUNCTION`; opcode `#x55` gives `unsupported .linit opcode 85`.
  - `boot-info-and-resolve-name` checks the block, the soft-miss lookup and `entry-closure` signatures, `&optional` included.
  - Host test `fasl-writer-member-layout`.
  - Full run: CONSTANTS, GC-SIM, GC-GEN-SIM, SYSRAW, COMPILER, OS, KERNEL (324 checks), OS-QEMU and CLC-QEMU all pass, including the serial warm tests on `:warm-transport :serial`.
- CLC hash tables survive collections during their operations (2026-12-06, D38). EQUALP.35 (random tables of fresh gensyms) failed about once in 2,000 comparisons: on the old runtime the same pattern gave 4 to 7 failures in 12,000 trials. An address-hashed table is stamped with the collection count it was hashed at, and is rehashed when the count differs. But GETHASH and %PUTHASH checked the stamp and then searched without checking it again. A collection between the two (the rehash itself allocates) made a lookup miss a key that was there, or made an insert put a key in the wrong bucket under a valid stamp. A first fix, a loop until the rehash held plus a retry when the count changed during the search, still failed at the same rate. The fix kept: %LOOKUP reads the count before it checks the stamp, and searches again unless the count is unchanged at the end; %PUTHASH reads the count before its lookup and rehashes after inserting if the count changed. 0 failures in two runs of 12,000 trials. data-and-control-flow 1,424 passed, 0 failed; hash-tables 163 passed, 0 failed. One full run of the final tree (ansi31): all 23 chapters, 19,713 passed, 0 failed; host suites and LAP's suite pass; CLC-QEMU 34/34, the MOP corpus included.
- CLC implements the metaobject protocol (2026-12-06, D40). clos.lisp is rewritten:
  - Metaobjects are standard instances. The classes are made by hand at load time, then finalized; finalizing them during the bootstrap decides which classes have slots by an EQ test on the metaclass, because asking STANDARD-CLASS-P of T recursed through BUILT-IN-CLASS's precedence list.
  - Generic functions are funcallable instances (the trampoline and primitives of D40's status).
  - DEFCLASS goes through ENSURE-CLASS and ENSURE-CLASS-USING-CLASS. Unknown class and slot options reach the metaclass's initialization; their names are quoted, which the first version did not do, failing DEFCLASS.ERROR.12, 13 and 21.
  - The protocols of RUNTIME.md 2.1 are generic.
  - On the host, DJOS-SYSTEM imports SB-MOP's own symbols. The first version kept them in DJOS-SYSTEM and imported them into the target's SB-MOP at load time; this conflicted with the SB-MOP symbols the loader had already made for the program's references.
  - METHOD-LAMBDA-LIST is the unspecialized lambda list.
  - Validation: a new CLC-QEMU corpus, clc-tests/mop.lisp, covers 68 forms against SBCL's SB-MOP: readers, accessor methods, EQL specializers, funcallable instances, a metaclass that specializes SLOT-VALUE-USING-CLASS, COMPUTE-SLOTS, DIRECT-SLOT-DEFINITION-CLASS with a slot option of its own, COMPUTE-DISCRIMINATING-FUNCTION, COMPUTE-EFFECTIVE-METHOD and dependents.
  - All 23 chapters: 19,712 passed, 1 failed. The failure, EQUALP.35, was a hash-table race; see the bullet above. Host suites and LAP's suite pass; CLC-QEMU 34/34.
- CLC case conversion covers Unicode (2026-12-06, D38): CHAR-UPCASE, CHAR-DOWNCASE, UPPER-CASE-P, LOWER-CASE-P, BOTH-CASE-P and ALPHA-CHAR-P use tables taken from the host SBCL when strings.lisp is compiled (`#.` forms), kept as strings of 6-digit hex codes (a constant vector of the pairs made the binary 1.7 MB larger, the strings 58 KB): the simple upper/lower pairs from code 255 up, and the alphabetic ranges. The decoder parses hex by hand, because DIGIT-CHAR-P is defined later in the file. A 65,536-character flags string (bit 1 upper, 2 lower, 4 alphabetic) answers the BMP in one lookup; a binary search of the pairs gives the other case. Case functions became five times faster with it. Titlecase characters (U+01C5, U+01C8, U+01CB, U+01F2) have no case here, which CLHS 13.1.4.3 allows: a character with case must have a one-to-one partner; SBCL maps them. GRAPHIC-CHAR-P is true from code 160 up, and CHAR-NAME of a character from 256 up is "U+XXXX" (NAME-CHAR reads it back). SYNTAX.SHARP-BACKSLASH.6 takes about 7 minutes: it reads the name of every character, about 261,000 reads. That is the reader chapter's time, not a slowdown. All 23 chapters: 19,713 passed, 0 failed; host suites and LAP's suite pass; CLC-QEMU 32/32.
- CLC passes the whole ANSI test suite as run (2026-12-06, D38): 19,713 passed, 0 failed over all 23 chapters; host suites and LAP's suite pass; CLC-QEMU 32/32. The last two: MACRO-FUNCTION.7 quotes (MACRO-FUNCTION '%M ENV) of a MACROLET macro into its expansion, and that value is the host's expander, a host function the target cannot run. `macro-lambda` (clc.lisp) now records each expander's source and its local macros (*EXPANDER-SOURCES*, weak on the key), and CONVERT and QUOTE compile such a literal from that source for the target (`convert-expander-literal`; a MACROLET expander sees only the local macros of its definition, CLHS MACROLET). DEFINE-SETF-EXPANDER.5 defines its expander inside a top-level IGNORE-ERRORS, so it is not a top-level form; rt loads every file before compiling a test, so the expander exists when its tests compile. The harness (clc-ansi.lisp, `hoisted-definition`) compiles such a wrapped DEFINE-SETF-EXPANDER, DEFSETF, DEFMACRO, DEFTYPE or DEFINE-MODIFY-MACRO as the bare definition. That is a change to how the tests run, not to the compiler: a file compiled with COMPILE-FILE still sees such a definition only when its code runs. A literal package in code (ansi-test's DEF-PPRINT-TEST splices (FIND-PACKAGE "CL-TEST") into its expansion) is now the target package of that name, looked up when the code runs (`convert-package-literal`, clc.lisp); before, the harness's skip mode replaced the undumpable constant with NIL and those printer tests bound *PACKAGE* to NIL. Rerun with that fix: still 19,713 passed, 0 failed; CLC-QEMU 32/32. The only forms the harness leaves out are the suite's 18 (COMPILE-AND-LOAD* "random-aux.lsp") calls, whose file it loads itself.
- CLC characters are Unicode (2026-12-05, D38): CHAR-CODE-LIMIT is #x110000 (it was 256: CODE-CHAR of a larger code made a character whose code strings then truncated to a byte). A character is still the immediate `code<<8 | widetag`. Simple strings come in two kinds, as in SBCL: SIMPLE-BASE-STRING (element type BASE-CHAR, the codes below 256, a byte each; the layout the kernel and the code's literals use) and SIMPLE-CHARACTER-STRING (element type CHARACTER, the `:simple-character-string` widetag of constants.lisp, a word per character holding the character immediate, so the collector scans it as an ordinary vector and needed no change). The primitives SCHAR and %SET-SCHAR dispatch on the widetag; storing a character from 256 up into a base string is a TYPE-ERROR (trap type code 10, BASE-CHAR). MAKE-STRING, MAKE-ARRAY of CHARACTER, string output streams and (COERCE x 'STRING) make character strings (CLHS: their default element type CHARACTER must hold every character); BASE-CHAR asks for base strings, and so does WITH-OUTPUT-TO-STRING's :ELEMENT-TYPE, now passed on. BASE-CHAR, EXTENDED-CHAR, BASE-STRING and STRING are distinct types for TYPEP, SUBTYPEP (character leaves :BASE-CHAR and :EXTENDED-CHAR; STRING is the array element pseudo-kind :STRING, either character kind) and UPGRADED-ARRAY-ELEMENT-TYPE; TYPE-OF of a base character is BASE-CHAR (TYPE-OF.1: it must be a subtype of every standard type the object has). Readtables keep characters from 256 up in an alist beside their 256-entry vectors (syntax, macro and dispatch functions); the helpers are %READER-MACRO-FUNCTION and %SET-READER-MACRO-FUNCTION (a first version named one %SET-MACRO-FUNCTION and replaced the symbols.lisp function of that name, breaking EVAL of DEFMACRO: 18 tests until renamed). A literal string with wide characters is built by the unit's constant builder as a character string (it was an error). The console writes UTF-8, and the test harness reads the serial log as UTF-8 (`read-file-string`, clc-test.lisp, read Latin-1). Case conversion still covers only the characters it did (ASCII and Latin-1), and CHAR-NAME of a wide character is NIL: both allowed by CLHS 13.1.4.3 and 13.1.7. All 23 chapters: 19,711 passed, 2 failed, as before; host suites and LAP's suite pass; CLC-QEMU 32/32.
- CLC against the ANSI test suite, run as rt runs it; compile speed and determinism (2026-12-05, D38): 19,711 passed, 2 failed (99.99%), all 23 chapters on the same sources; 21 chapters pass everything. The harness (`clc-ansi.lisp`) now does what rt's DO-TESTS does: DEFTESTs only register their compiled thunks as the files load, and the tests run in order once every file of the slice has loaded (a test may use a later top-level definition: CLASS-04.ERROR.3, DEFUN.4); the suite's sandbox files are written to `/sandbox/`, the default directory, as doit2.lsp sets it. Runtime: a logical namestring with no directory has directory (:ABSOLUTE) (CLHS 19.3.1; merging `CLTEST:probe-file.txt` used to take the default's directory); the volume in memory records directories, so ENSURE-DIRECTORIES-EXIST creates the missing ones, says whether it made any and reports them when :VERBOSE; (SETF GET) of a non-symbol signals TYPE-ERROR (it overwrote the object and faulted, which since the first runs had kept symbols' second slice, 40 tests, from finishing unnoticed). Compiler: a literal function that is a name's global definition on the host (`#.(symbol-function 'f)`) compiles to `(fdefinition 'f)`. The 2 left: DEFINE-SETF-EXPANDER.5 needs an expander defined inside IGNORE-ERRORS, not a top-level form, at compile time (rt compiles a test only after loading); MACRO-FUNCTION.7 quotes a MACROLET expander, a host closure a cross-compiler cannot carry. Compile speed: LAP's `write-object-image` found each long symbol name's string-table offset with ASSOC over all of them (quadratic: 57 s for the runtime's ~87,000 symbols); a hash table takes 0.2 s and writes the same bytes. `compile-unit-to-lap` appended each function's code to all before it; it now joins them once (same LAP). The runtime compiles in 22 s instead of 86; a chapter takes 1-8 minutes (numbers 35, printer 31 with its slow PRINT.SYMBOL.RANDOM.3, which needs ANSI_TIMEOUT 2400 now that it runs after the slice's other files), against 3-10 minutes a slice before. Determinism: a fresh compiler and one that had compiled the runtime before gave different code, because `*handler-clusters*`, `*restart-clusters*` and `*readtable*` were bound (HANDLER-CASE, RESTART-CASE, the reader) in files compiled before their DEFVARs: lexically the first time, so those handlers and restarts were invisible in each chapter's first slice and the first CLC-QEMU test. `lists.lisp` now proclaims them special first; repeated compiles give identical LAP. QEMU (TCG) accounts for 3-5% of a slice; under WHPX (`-accel whpx`, available here) DJOS boots unchanged and compute runs at least 15 times faster, so it pays only for compute-heavy runs. Host suites and LAP's suite pass; CLC-QEMU 32/32.
- CLC against the ANSI test suite, the last real failures (2026-12-05, D38): 19,664 passed, 9 failed (99.95%), each chapter's latest run; 18 of 23 chapters pass everything (types-and-classes 611, misc 740, environment 210 now too). The 9 left are not compiler faults: files 4 (the suite's directory contents and CLTEST: logical host), objects 1 (CLASS-04.ERROR.3 expects PROGRAM-ERROR from calling a function the class never defines), data-and-control-flow 2 (DEFINE-SETF-EXPANDER.5, DEFUN.4: a definition inside IGNORE-ERRORS must act before forms compiled earlier in the same unit; the suite assumes form-by-form loading), conditions 1 and eval-and-compile 1 (HANDLER-BIND.9, MACRO-FUNCTION.7: a host function object captured at read or macroexpansion time cannot cross to the target). CODE-CHAR returns NIL from CHAR-CODE-LIMIT (256) up: strings hold 8-bit characters, and a wider code used to come back truncated (MISC.638). A traced generic function stays one (the wrapper maps to it in %*GENERIC-FUNCTIONS*), so DEFMETHOD keeps the trace. The target's COMPILE-FILE writes a top-level EVAL-WHEN without :LOAD-TOPLEVEL as nothing and one with it as its body (CLHS 3.2.3.1). SUBTYPEP decides AND/OR/NOT of user standard classes over the classes there are, compares two complex types by their upgraded part types ((COMPLEX) is (COMPLEX *)), and member/eql types by EQL; classes and methods are of type STANDARD-OBJECT. CLC-QEMU 32/32.
- CLC against the ANSI test suite, CLOS, streams and places (2026-12-05, D38): 19,658 passed, 15 failed (99.9%), each chapter's latest run. Zero failures now also in streams (787), packages (499), printer (737), sequences (3284), structures (1394) and pathnames (215); objects 840/1 (CLASS-04.ERROR.3 calls a writer the class does not define and expects PROGRAM-ERROR, where an undefined function signals UNDEFINED-FUNCTION), conditions 670/1, misc 739/1, environment 209/1, eval-and-compile 316/2, files 83/4 (the suite's directory contents and CLTEST: logical host), data-and-control-flow 1422/2 (DEFINE-SETF-EXPANDER.5 and DEFUN.4 need a definition inside IGNORE-ERRORS to act before forms compiled earlier in the same unit: the suite assumes its files are loaded form by form, the harness compiles each as one unit), types-and-classes 608/3. ADD-METHOD, REMOVE-METHOD, FIND-METHOD, COMPUTE-APPLICABLE-METHODS, METHOD-QUALIFIERS, ALLOCATE-INSTANCE, CLASS-NAME and (SETF CLASS-NAME) are generic functions defined at the end of clos.lisp over %-functions, which the dispatch and defining machinery call so that dispatch never dispatches; condition slot readers and writers are methods once CLOS is loaded (%DEFINE-CONDITION-READER, struct.lisp). Generic functions are standard objects, and SUBTYPEP of two class names one of which is a standard class answers from the precedence list. :ARGUMENT-PRECEDENCE-ORDER orders methods; CALL-NEXT-METHOD with arguments that select other methods is an error; long-form DEFINE-METHOD-COMBINATION binds :ARGUMENTS variables (supplied-p included) to forms built from the generic function's lambda list. SLOT-VALUE and SLOT-BOUNDP return only the primary value of SLOT-UNBOUND/SLOT-MISSING. Echo streams echo a peeked character only when it is read; FINISH-OUTPUT writes a file stream's data back. Code compiled before a non-toplevel DEFSETF or DEFINE-SETF-EXPANDER stores through the expander once it exists (the undefined-function trap for |(SETF name)| evaluates the SETF); long-form DEFSETF is a full setf expansion with all its store variables. CALL-ARGUMENTS-LIMIT is 65536 (APPLY verified with 300,000 arguments). CLC host-evaluates a DEFUN under (EVAL-WHEN (:COMPILE-TOPLEVEL :LOAD-TOPLEVEL)) as written rather than its target expansion (DMC-07). CLC-QEMU 32/32.
- CLC against the ANSI test suite, make-load-form and defgeneric (2026-12-05, D38): 19,578 passed, 95 failed (99.5%), each chapter's latest run. Zero failures in arrays, cons, characters, strings, numbers (1435), reader, iteration, hash-tables, symbols (1104), structures (1394); then misc 739/1, environment 209/1, sequences 3282/2, eval-and-compile 316/2, conditions 668/3, printer 734/3, pathnames 211/4, files 83/4, packages 493/6, types-and-classes 600/11, data-and-control-flow 1412/12, streams 775/12, objects 807/34. The target's `compile-file` writes a literal object that `make-load-form` describes as its creation form, then its initialization form, and each use as `#.(%loaded-object n)`; an initialization form follows its creation form at once unless it refers to an object still being created or initialized, and then waits for it (the suite's `make-load-form.order` tests, all 14). Default `make-load-form` methods for standard objects, structures and conditions signal errors; a class is written as `(find-class 'name)`. `defgeneric` signals `program-error` for unknown or repeated options, an `:argument-precedence-order` that is not a permutation of the required parameters, `&aux` or defaults in the lambda list, and macro, special operator or ordinary function names (the runtime's own placeholders in CL and DJOS-SYSTEM excepted); a method must accept the generic function's `&key` names, and a call passing a keyword no applicable method accepts signals `program-error` (cached with the effective method; generic functions without `&key` skip the check). Printing a class object no longer runs the structure printer over the class graph (it hung `make-instance.error.6`). Pathname designators exclude symbols, `merge-pathnames` follows the version rule, logical pathnames have device `:unspecific`, `directory` rejects `:up`/`:back` after `:absolute` or `:wild-inferiors`. Structure fixes: keyword constructors use fresh variables (slots named by specials, keywords or constants), typed structures with a stored-name requirement they cannot meet are errors. CLC-QEMU 32/32.
- CLC against the ANSI test suite, reruns (2026-12-05, D38): 19,386 passed, 122 failed (99.4%) over the 22 chapters, each chapter's latest run. Arrays 1290/0, cons 1722/0, characters 259/0, strings 464/0, reader 580/0, iteration 838/0, hash-tables 163/0, symbols 1104/0, numbers 1433/2, misc 739/1, environment 209/1, eval-and-compile 316/2, sequences 3282/2, conditions 668/3, printer 734/3, structures 1388/6, packages 493/6, files 83/4, data-and-control-flow 1412/12, streams 775/12, types-and-classes 598/13, pathnames 189/26, objects 647/29; pathnames, files, numbers, misc and environment not rerun since the 2026-12-04 pass. The driver's own bug: a unit's toplevel `in-package` changes `*package*` only at compile time, so the suite's run-time forms ran outside CL-TEST, and `defstruct` evaluated at run time named its functions in the wrong package (structures 357/1037 until the prelude set `*package*`, as LOAD would). Fixes: typed structures lay out the included structure's elements, then `:initial-offset`, the name and the own slots; `:predicate`, `:copier` and `:constructor` without an argument mean the default name; `(:type (vector bit))` builds that vector; metaclasses: `class` and `method` are standard classes under `standard-object`, and conditions, pathnames, generic functions and metaobjects are not `structure-object`s; `subtypep` takes classes nested in compound types and sees `(and A (not B))` empty when A is a subtype of B; arrays of element type NIL are not the empty type; printing readably uses the standard readtable's case and signals `print-not-readable` for specialized arrays and pathnames whose namestring does not parse back; `export`/`unintern` name conflicts, `import` restarts, `make-package` nickname conflicts and `delete-package` (unknown name, deleted package, users) are correctable errors; `unexport` checks accessibility; `slot-value`/`slot-exists-p` on built-in objects (crashed); `gensym`, `gentemp`, `make-symbol`, `set` type checks; `peek-char` uses the readtable's whitespace; `listen` at end of file; broadcast `file-position`/`file-string-length`; `:end` checked before `:start`; `destructuring-bind` rejects NIL as a variable; `(funcall)` under `eval`. CLC-QEMU 32/32.
- CLC against the ANSI test suite, all 22 chapters (2026-12-04, D38): a full pass in slices of ten test files, each test's name traced to the serial port (`%*ansi-trace*`) so a crash names its test. Passed/failed: arrays 1290/0, cons 1722/0, characters 259/0, strings 464/0, hash-tables 52/0 (one slice lost), numbers 1433/2, misc 739/1, environment 209/1, data-and-control-flow 1411/13, eval-and-compile 311/6, files 83/4, sequences 3262/22, reader 384/17, printer 417/14, pathnames 189/26, streams 748/39, iteration 794/49, packages 459/40, types-and-classes 569/42, conditions 293/10, objects 249/35 (three slices crashed), structures 45/71, symbols 0/0 (both slices crashed); the early chapters ran before most of the fixes below. The driver missed every DEFTEST inside an `eval-when` (what `defstruct-with-tests` and `define-condition-with-tests` expand into): structures goes from 116 tests to 1395, conditions from 303 to 674. Two lost slices were a host race: `unit-object-bytes` named its object file with `random` from SBCL's initial state, the same in every process, so two compilations at once overwrote each other (now pid, time and a seeded random). Crashes fixed: `ensure-generic-function` replaced ordinary functions such as `car` (now an error, as for macros and special operators; congruence and keyword checks); `(setf symbol-plist)`, `makunbound`, `slot-makunbound` on non-symbols or built-in objects. Also: `defclass`, `defpackage` and LOOP syntax errors are `program-error`s; `add-method`/`remove-method` return the generic function and check congruence and ownership; `find-method` checks the specializer count; `standard-object`, `structure-object`, generic functions and conditions get their own metaclasses (a `condition-class`), and `subtypep` takes a properly named class as its name; exact `subtypep` between array types; `(eql x)` types compare by `eql`; `coerce` checks its result; `type-of` of positive integers and anonymous classes; `deftype` bodies in a block; `restart-case` sees through macros; leftmost of several condition initargs; `*print-readably*` ignores `*print-level*`/`*print-length*`; the `*print-circle*` scan stops where the printer stops, and logical blocks label shared lists; `print-unreadable-object` spacing; arrays past the print level print as `#`; `*read-suppress*` for lists, `#'`, `#*`, `#\`; `1/0` and `#:a:b` are reader errors; `macrolet` expanders see enclosing symbol macros; LOOP `with ... and` binds in parallel and multiple `initially` clauses keep their order; `incf`/`decf` evaluate the delta before reading the place; `find`/`position` stop at the first match; `map-into` sets the fill pointer; composite streams report their components' element type. A target probe of about 70 of these forms matches SBCL except where SBCL itself differs from the suite. CLC-QEMU not yet rerun after these changes.
- CLC against the ANSI test suite, more chapters (2026-12-04, D38): cons 1722 passed, 0 failed (now with the tests the suite's own macros define); characters 259/0; data-and-control-flow 1408 passed, 18 failed (8 use a setter defined after compile time, as rt evaluates tests at run time; `apply.4` expects SBCL's argument limit). Tests carrying rt's note `:nil-vectors-are-strings` are not run (vectors of element type NIL are not strings in CLC). Fixes: a non-local `go` set no value count, so an `unwind-protect` it passed through saved garbage (hung); local `(setf f)` functions (environment lookup by `equal`); `psetf`/`psetq` evaluate each place's subforms then its value, left to right, and `psetq`/`multiple-value-setq` handle symbol macros; nested `(values ...)` places take one value each; `ecase`/`ccase` treat `t` and `otherwise` as keys; only the first `:allow-other-keys` argument counts; `defvar`/`defparameter`/`defconstant` record documentation; `type-of` of packages, non-simple arrays, generic functions and non-standard characters; calling a macro or special operator name signals `undefined-function`; `(funcall)` signals `program-error`; `values-list` checks for a proper list. CLC-QEMU still 32/32.
- CLC against the ANSI test suite, cons chapter (2026-12-03, D38): `clc-ansi.lisp` compiles a chapter of the ANSI CL test suite (`rt.lsp`, the auxiliary files, the chapter's test files; DEFTESTs, and the suite macros that expand into them, become calls of a target runner that compares with rt's `equalp-with-case`) into one unit, in slices of test files, and boots it. The suite's other forms are also evaluated on the host first, since its macros call its functions while expanding. Cons chapter: 1638 passed, 0 failed (every DEFTEST outside feature conditionals). Fixes it needed: implicit blocks in `flet`/`labels` functions, macro bodies (`defmacro`, `macrolet`), long `defsetf` and `define-setf-expander`; destructuring `&whole`; host evaluation of macro bodies routes only call positions of the environment-taking functions (`macroexpand`, `typep`, `subtypep`, `macro-function`, `upgraded-array-element-type`, ...) to CLC's versions, leaving quoted data and backquote templates alone; literal bit vectors, arrays, pathnames and classes nested in quoted data are rebuilt by code; iterative `append` (2048 arguments exhausted the arena); `nthcdr`/`last` stop at the end of the list (bignum counts); dotted lists and type errors in `last`, `butlast`, `nbutlast`, `ldiff`, `getf`, `get-properties`, `make-list`; `remf` expands in its environment and evaluates the indicator before reading the place; `(setf fourth)` to `(setf tenth)`; `tree-equal` returns a boolean. All 22 chapters (about 17,600 tests) compile on the host.
- CLC iteration and evaluation (2026-12-03, D38): `clc-tests/iteration.lisp` (101 forms: destructuring and parallel LOOP clauses, every accumulation and termination clause, hash-table and package iteration, DO/DOLIST/DOTIMES, macro lambda lists, `&environment` with `macrolet` and `symbol-macrolet`, `macroexpand`, `compile`, `eval` of every special form) matches SBCL. LOOP `for ... and ...` clauses now step in parallel (each later clause saw the earlier clauses' new values). The fourteen COMMON-LISP symbols nothing in the runtime referred to (declaration identifiers, optimize qualities, documentation types) now exist, so the package has its 978 external symbols. Host-evaluated macro bodies use CLC's `macroexpand` inside backquote commas as well.
- CLC CLOS protocols and conditions (2026-12-03, D38): `clc-tests/clos2.lisp` (96 forms: initialization protocol and its methods, `reinitialize-instance`, `change-class` with `update-instance-for-different-class`, class slots, default initargs, multiple dispatch, built-in method combinations with `:most-specific-last`, `call-next-method` with arguments, `no-applicable-method`, `slot-unbound`, `slot-missing`, class redefinition updating instances, `define-condition` with reports and default initargs, nested handlers) matches SBCL. `unbound-slot` has a report; `documentation` returns a generic function's `defgeneric` documentation.
- CLC symbols and syntax (2026-12-03, D38): `clc-tests/symbols.lisp` (69 forms: package operations, symbol printing under the print variables and readtable cases, reader syntax and errors, readtable and dispatch macros, `*print-circle*`, rank-0 arrays) matches SBCL. Symbols whose names are potential numbers (CLHS 2.3.1.1, such as `1+X`) are printed escaped; a rank-0 array was taken for a vector (`vectorp`, `stringp` and `length` tested only that the dimensions had no second element) and prints as `#0A5`.
- CLC floats (2026-12-03, D38): `clc-tests/floats.lisp` (40 forms: float printing and reading at the format limits, `~F`/`~E`/`~$`, irrational and complex functions, bignums and ratios, sequence functions on adjustable, fill-pointer and displaced arrays) matches SBCL; forms whose last digit the standard leaves open compare to a tolerance. `~F` with D fraction digits rounds the float's exact value, ties up (SBCL's rule, checked on 15,000 random floats; previously the shortest printed digits were rounded, so `(format nil "~,2F" 2.675d0)` gave "2.68"), and prints "3." for D = 0. The shortest-digit printer no longer overflows on the largest floats. `expt` with an integer power squares for every base (a complex rational base gave an error) and complex `sqrt` uses the closed formula in double precision.
- CLC conformance corpora (2026-12-03, D38): `clc-tests/conformance.lisp` (100 forms: sequence keywords, arrays, numbers, characters, strings, restarts, FORMAT and LOOP) and `clc-tests/forms.lisp` (95 forms: special forms, binding, multiple values, reader, printer variables, lists, symbols, the correctable-error macros) match SBCL; forms whose results the standard leaves to the implementation (backquote's representation, `sxhash`, `union` order, generalized booleans) test a property instead. Fixed: a local `return-from` or `go` out of a block or tagbody that a closure also exits left that construct's unwind entry on the chain (it hung `restart-case` inside `loop`); the code generator now records the entries it has pushed and a local exit past one restores the chain head from it. `ecase`/`etypecase`/`check-type` called undefined helpers; `check-type`, `ccase`, `ctypecase` now offer `store-value` and `assert` offers `continue`. A condition's report is now taken in class precedence order (`simple-type-error` reported with `type-error`'s). Bare `signed-byte` and `unsigned-byte` are type specifiers. `clc-tests/objects.lisp` (86 forms: `defstruct` options, the stream types, `print-object`, `setf` places, `deftype`, symbol macros) matches SBCL; `(setf ldb)` and `(setf mask-field)` added. The ANSI test suite driver (`clc-ansi.lisp`) is written but has not been run.
- CLC method combinations and environment (2026-12-03, D38): long-form `define-method-combination` (method groups by qualifier pattern or predicate, `:order`, `:required`, `:arguments`, `:generic-function`, combination options); `clc-tests/combination.lisp` (40 forms, the CLHS examples among them) matches SBCL. A probe of SBCL's 908 external CL symbols with a definition found the missing ones; added `defpackage`, `do-symbols`/`do-external-symbols`/`do-all-symbols`, `with-package-iterator`, `with-hash-table-iterator`, `define-modify-macro`, `define-setf-expander`, `get-setf-expansion`, `define-compiler-macro`, the bit-array functions, universal and internal time, `sleep`, `time`, `trace`/`untrace`, `step`, `apropos`, `provide`/`require`, the implementation and machine queries, `room`/`ed`/`inspect`/`dribble`/`disassemble`, `make-load-form-saving-slots`, the REPL variables and the call/values limits (`clc-runtime/environment.lisp`); `defsetf` now also installs its expander at load time, so it works under `eval`. Literal bit vectors and other specialised arrays are rebuilt from their contents. `clc-tests/environment.lisp` (45 forms) matches SBCL.
- CLC pretty printer (2026-12-03, D38): `clc-runtime/pprint.lisp`: `pprint-logical-block` (with `pprint-pop`, `pprint-exit-if-list-exhausted`, per-line prefixes, `*print-length*`/`*print-level*`/`*print-lines*`), `pprint-newline`/`-indent`/`-tab`, `pprint-fill`/`-linear`/`-tabular`, pprint dispatch tables, and the format directives `~<...~:>`, `~:@>`, `~_`, `~I`, `~:T`. The standard table's 25 functions (call forms, data lists, `let`, `defun`, `flet`, `case`, `do`, `defmethod`, `setq`, ...) were written as portable Lisp and checked on the host against SBCL's own at margins 6-110 (4200 layouts) before going into the runtime. `clc-tests/pprint.lisp` (39 forms, most printing at several margins) matches SBCL. The harness now evaluates host forms with standard printer variables and accepts multi-line results. Literal multidimensional arrays in compiled code are rebuilt with `make-array`; `equal` and EQUAL hashing no longer call `pathnamep` before pathnames.lisp is loaded.
- CLC CLOS, types and files (2026-12-03, D38): `clc-runtime/clos.lisp` (classes, generic functions, standard and operator method combinations, `make-instance` protocol, `change-class`, `reinitialize-instance`, `print-object`, `with-slots`), `subtypep.lisp` and `pathnames.lisp` join the runtime. New corpora match SBCL: `clc-tests/clos.lisp` (92 forms), `types.lisp` (85 forms of `subtypep`/`typep`), `files.lisp` (41 forms: parsing, merging, wildcards, logical pathname translation, `open` with every `if-exists`/`if-does-not-exist` case, `file-position`, `load`, `compile-file`, rename and delete). Bugs found: negating `most-negative-fixnum` inside the fixnum-to-bignum conversion and the integer printer recursed forever, `typep` passed an extra argument to `deftype` expanders, `(setf (apply #'f ...))` was not a place.
- CLC eval (2026-12-03, D38): `eval` and `compile` run on the target (`clc-runtime/eval.lisp`): an evaluator over lexical environments whose closures are ordinary functions, special bindings through `progv`, `block`/`tagbody` through `catch`. Macros now exist on the target: `macros.lisp` and `loop.lisp` are compiled twice, first for the host only (defining the compiler's macros), then at the end of the runtime for the target only, where their compile-time helpers become load-time code and each `defmacro` installs its expander (function cell plus flag 8); later `defmacro`s install theirs in place. Each open-coded primitive also gets a function (`primitive-function-forms`). Quoted data read by the host has its quasiquote structures expanded, as the target reader does. `clc-tests/eval.lisp` (66 forms: lambda lists, closures, non-local exits, dynamic binding, local macros and symbol macros, `defun`/`defmacro`/`defvar` at run time, `setf` functions, `compile`, error conditions) matches SBCL; `CLC-QEMU` 6 checks pass. Also fixed: `macro-lambda` flattened a nested `(&rest x)` pattern, dotted destructuring patterns failed the length check, and `(setf fdefinition)` had no target setter.
- CLC (2026-12-03, D38): the full CLC runtime (19 files in `clc-runtime/`) compiles to one unit and loads on the target. `CLC-QEMU` (now in `run-tests.lisp`) runs `clc-tests/core.lisp` (76 forms: special forms, closures, multiple values, non-local exits, dynamic binding, setf) and `clc-tests/library.lisp` (117 forms: lists, sequences, strings and characters, bignums, ratios, floats and transcendental functions, complexes, hash tables, format, printer, reader, structures, conditions and restarts, loop); every form's printed values match SBCL's. Each form is guarded, so an error is reported as `ERROR message` and the run continues. Bugs the corpus found: `(SETF GETF)` and `REMF` missing, logical operations on bignums (now a fixnum fast path with a generic fallback), a misparenthesised `%float-digits`, condition readers by fixed slot index, report functions not inherited through secondary parents, `read` not consuming the whitespace after a token, `#\Name` reading its second character twice, `~F` rounding the binary value instead of the printed digits, one-ulp errors in `exp` and in `log` with a rational base.
- Images (2026-12-03, SAVE-RESTORE.md 8, D37): `(disk-save path)` writes the whole heap to the data volume as an LFB1 bundle (header frame with magic `DJOSIMG1`, generation 3's cons and vector halves after a full collection, and the frames of members linked at run time); `(disk-restore path)` checks it against the running kernel and cold set (boot member count at static base + 2040, each boot member's text address, size and CRC), shares or relinks the run-time members, copies the heap into generation 3's free space with pointers, closure entries and string literals relocated, takes static root slots 0-4 (the packages) from the image and keeps slots 5-15 (guard, storage). New primitives: `image-snapshot`, `string-address`, raw `image-install`, `crc32`, `member-table` (exports `GENERIC-IMAGE-SNAPSHOT`, `GENERIC-IMAGE-INSTALL`, `GENERIC-CRC32`, `GENERIC-MEMBER-TABLE`); `load-fasl` refuses an image and checks CRCs with the kernel's CRC. Tests: `crc32-and-string-address`, `image-snapshot-and-install` (KERNEL), `repl-saves-and-restores-image` (OS-QEMU: save, change, restore in the same session with shared library members, then reboot and restore with the library relinked). Full run: CONSTANTS 132, GC-SIM 28, GC-GEN-SIM 192, SYSRAW 47, COMPILER 17, OS 93, KERNEL 290, OS-QEMU 153 checks, no failures.
- Library FASLs (2026-12-03, COLD.md 6.7): `lib/*.lisp` (32 list, integer and string functions) is compiled by `djos-cold:build-library` into one LFB1 bundle whose generated last member `LIBRARY-EXPORTS` returns `(name . function)` pairs; `build.lisp` writes `build/lib.fasl` and new data disks hold `lib.fasl` (the host disk writer gained VFAT long names with `BASE~N.EXT` aliases). `fasl-loader.lisp` is cold member 4 and part of the OS program: `(load-fasl path)` checks frames and CRCs, links through the new raw primitive `load-bundle` (export `GENERIC-LOAD-BUNDLE`; code placed in the DMA pool, not the boot heap), calls the entry through the new form `entry-closure` and binds the functions in COMMON-LISP-USER. Kernel loader failures entered this way restore R15 and unwind to the guard instead of halting. Tests: `cold-image-loads-library-fasl`, `cold-image-survives-bad-library-fasl` (CRC mismatch, unresolved symbol), `repl-loads-library-fasl`, `data-disk-long-names`; the full run (CONSTANTS through OS-QEMU) passes.
- Data disk, step 3 (2026-12-02): VMBus and StorVSC (`vmbus.lisp`) run on Hyper-V (Windows 11, generation 2): hypercall page, SynIC polled through SIMP slot 2, `INITIATE_CONTACT` (version 5.3 accepted), offers, a GPADL of 34 pages, an open channel with 64 KiB rings, the vstor handshake (protocol `#x0602`) and SCSI INQUIRY, READ CAPACITY (16), READ/WRITE (16) and SYNCHRONIZE CACHE as GPA-direct and in-band packets. Both SCSI disks appear (`sda` the OS disk, `sdb` the data disk) and the data volume mounts through its GPT. One correction to the design: an offer's `connection_id` is at offset 192, not 190 (DATA-DISK.md 16.3); with the wrong value the SCSI channel never answered. Confirmed by hand and then by `test-hyperv.ps1`: files written on Windows load and read in DJOS (UTF-8 with BOM and CRLF), files and a 2 MiB file written by DJOS read on Windows with local times, `chkdsk` finds no problems, a VM turned off without `quit` mounts read-only next time and Windows sees the volume dirty, and `(reboot)` reconnects VMBus. `run-hyperv.ps1` gained `-DataDisk`, `-NoDataDisk`, `-MountData`, `-DismountData` and `-ResetDataDisk` (asks first); the data disk is attached in place at SCSI location 1 and dismounted from Windows before the VM starts.
- Data disk, step 2 (2026-12-02): read-write FAT32 and the file commands (`storage.lisp`: `dir`, `read-file`, `write-file`, `load`, `delete-file`, `make-directory`, `delete-directory`, `rename-file`, `mount`, `unmount`), with long names, `~N` short names, NTRes case bits, directory growth, the write ordering and dirty flags of DATA-DISK.md 6, UTF-8 text and UEFI `GetTime` timestamps. Tests (`data-disk-test.lisp`): a QEMU session of every command, read back on the host; a session killed after a write leaves the volume dirty and the next boot mounts it read-only; and suite `WINDOWS` (opt-in, `run-tests.lisp --windows`): Windows writes long, mixed-case and Latin-1 names, a BOM/CRLF file, nested directories, an empty and a 2 MiB file; DJOS reads them and writes its own; Windows reads those, and `chkdsk` reports no problems. Found and fixed on the way: lookup by short name compared the raw 11-character field; OVMF without a variable store wrote `NvVars` into the data volume (QEMU now gets a store beside the data disk); the serial console carries CR LF, which the new tests expect. Deviations from the design (everything through the cache, vectors instead of structures, errors unwind to the prompt) are listed in DATA-DISK.md 16.1.
- Data disk, step 1 (2026-12-02): compiled-subset primitives for drivers (DATA-DISK.md 10.1: port I/O, physical memory, `map-mmio`, a 4 MiB DMA pool reserved at boot, CPUID, MSRs, hypercalls, `get-time`, string copies, `abort-to-guard`), tested by the kernel test `driver-primitives`; the block layer with a 256-block write-back cache and GPT parsing; polled virtio-blk; `(disks)`; the data-disk writer (`data-disk.lisp`: sparse 1 MiB blocks, so the 1 GiB disk is written as a VHDX of a few MiB without a 1 GiB vector; `make-data-disk.lisp`); `-DataDisk`/`-NoDataDisk` in `run-qemu.ps1` and `run-qemu.sh`. Test: 10 000 random writes of 1-8 sectors through virtio-blk, each read back in the guest, then the whole disk file compared on the host with a replay of the writes. A guard resumed after a trap restores the stack but not argument registers (noted in DATA-DISK.md 10.1).
- Hyper-V run (2026-12-02, Windows 11, generation 2 VM, 1 GiB, Secure Boot off): `run-hyperv.ps1` boots `build/djos.vhdx` to the REPL. A scripted serial session passed the checks of the QEMU serial test (`(help)`, a two-line `defun`, `(fact 20)`, `(car 5)` type error, `(room)`, stack overflow and recovery, `quit` turning the VM off); the framebuffer, captured through Hyper-V's thumbnail API, matches the serial output; `(reboot)` restarts the VM. One fix: Hyper-V's COM1 keeps only the first byte of a multi-byte pipe write, so the relay now writes input one byte at a time with a 2 ms pause (typed keys were always single bytes; piped and pasted lines lost all but their first character). Output still queued at power-off or reset is lost (the echo of `quit`, the "powering off" line). This supersedes "not yet run under Hyper-V itself" below.
- Hyper-V step: `vhdx.lisp` writes the OS disk as a dynamic VHDX ([MS-VHDX] 2.0: 1 MiB blocks, all-zero blocks left unallocated, empty log, CRC-32C headers and region tables, fixed GUIDs, so reproducible like the raw image); `build-os!` writes `build/djos.vhdx` beside `djos.img`. `run-hyperv.ps1` makes a generation 2 VM (Secure Boot off, 1 vCPU, static memory, no NIC, no checkpoints), boots a fresh copy of the VHDX and relays COM1 (`\\.\pipe\<name>-com1`) to the terminal; it relaunches itself elevated when Hyper-V refuses the user. A generation 2 VM has no i8042 (its keyboard is a VMBus device), so input there is the serial console; a VMBus keyboard driver would lift that (DRIVERS.md 8 territory). Two kernel changes for emulated and absent UARTs: COM1 also counts as present when its line status register is not #xFF (the scratch register is optional in emulations), and `:uart-putc` gives up waiting for an empty transmitter after 100000 status reads instead of spinning forever. Tests: CRC-32C check values; VHDX round trip and checksum rejection (suite OS); `qemu-img` reading the built VHDX back as the raw disk and a QEMU boot of the VHDX on `q35,i8042=off` (suite OS-QEMU). The relay was tested in pwsh 7 and Windows PowerShell 5.1 against QEMU's named-pipe serial port. Not yet run under Hyper-V itself (no Hyper-V rights where it was built).
- Exception step (OS.md 4.6): the GDT gains a TSS (selector `#x18`, loaded with `ltr`) whose IST 1 is a 16 KiB boot-heap stack; vectors 8 (double fault) and 14 (page fault) switch to it. Without it a fault caused by the stack itself cannot push its frame and the CPU triple-faults, which on hardware is a silent reboot (seen under QEMU with `(deep 10000000)` in the REPL). A page fault inside the stack guard of a console kernel (console block `:guard`) prints `DJOS: stack overflow` and leaves through `:trap-recover`, so the REPL continues; any other page fault still panics. Caveat: an overflow inside the collector (which runs on the Lisp stack) would resume with the heap half-collected; the collector is iterative and needs little stack, so this needs a nearly full stack exactly at a collection. Tested in suite OS-QEMU (overflow, then a 2000-deep call succeeds).
- Bootable OS step: `os.lisp` (system `djos-os`) builds the first image meant to be booted rather than tested: the console kernel running `*os-program*`, a session written in the compiled subset (banner; a REPL whose forms may span lines until their parentheses balance, with the guard-based trap recovery of the library REPL; `help`, `room`, `gc`, `clear`, `reboot`, `shutdown` bound in COMMON-LISP-USER; `quit` powers off). `disk-image.lisp` writes it as a 64 MiB GPT disk with one FAT32 EFI System Partition holding `\EFI\BOOT\BOOTX64.EFI` (the removable-media path firmware boots without configuration) and `STARTUP.NSH`, without external tools and reproducibly (fixed GUIDs, serial and timestamps). `build.lisp` writes `build/djos.img` and `build/esp/`; `run-qemu.ps1`/`run-qemu.sh` boot it. Tests (suite OS, host): the image read back through the on-disk structures only (GPT CRCs, FAT chains), FAT32 cluster-count rule, rejected names, keymap and font tables, build products. Suite OS-QEMU boots the raw image (not a `fat:` directory): a serial session (multi-line defun, trap recovery, backspace, `quit` ending QEMU), keys typed through the QEMU monitor into the i8042 with the answer read off a screendump by matching the font's glyphs, and `(reboot)`. Not verified on real hardware.
- Console step (DRIVERS.md 4-7, HAL.md 9; `kernel-program :console`): `:serial-putc` becomes `:console-putc`, fanning out to COM1 (only if the scratch-register probe finds a 16550; bare LF gets CR) and a GOP framebuffer text grid (32-bit RGBX/BGRX modes; 8x16 font `font.lisp`, rasterized from DejaVu Sans Mono by `tools/mkfont.py`; inverse-video cursor; CR LF BS TAB, FF clears). A shadow copy of the cells in the boot heap makes a scroll redraw only the cells that change and never read video memory. Input polls the UART and the i8042 (scan-code set 1 as translated by the controller, US keymap with Shift, Caps Lock, Ctrl; E0 keypad Enter/right Ctrl; mouse bytes dropped). `:read-char` becomes a cooked line discipline in the console block (static base + 4096): echo, backspace/delete, Ctrl-U, CR/LF/CRLF line ends, terminal escape sequences dropped. Non-console kernels are unchanged (raw serial `:read-char`), so the kernel suite's byte-exact serial transcripts still hold; a console kernel cannot take a warm bundle (raw bytes) and refuses `:warm`. Departures from DRIVERS.md: polled rather than interrupt-driven, no input event ring, scan-code set 1 with translation left on, no ANSI escapes on output.
- Boot step for real machines (BOOT.md 2-3, 7.3): ExitBootServices is retried with a fresh memory map (the key goes stale when firmware changes the map; QEMU never needed it). The boot heap is the largest conventional region *below 4 GiB* (only its part below 4 GiB counts), since with more RAM the largest region of all is usually above 4 GiB, where the old page tables did not reach it. The arena's region must also contain static space (static space was assumed, never checked), and the arena is clamped to 4 GiB. Page tables come from a general identity mapper (`:map-range`, 2 MiB pages, tables allocated on demand): 0-4 GiB, the image's and the stack's neighbourhoods, the UEFI runtime-services regions of the memory map and the framebuffer (which can lie above 4 GiB); the physmap alias is unchanged. A console kernel calls Lisp on an 8 MiB boot-heap stack above an unmapped 2 MiB guard (`:unmap-2m`), not on the firmware's stack, so a runaway recursion faults instead of corrupting the boot heap.
- Power step (HAL.md 10): `(reset-system kind)` (export `GENERIC-RESET-SYSTEM`, compiled like `gc`) calls UEFI `ResetSystem` (0 cold reboot, 2 shutdown) through the identity mapping, with the runtime-services pointer saved in the console block before ExitBootServices; fallbacks are the i8042 reset pulse and the QEMU ACPI PM1a_CNT ports (q35 `#x604`, i440FX `#xB004`). Verified under OVMF: shutdown and reboot both end QEMU (`-no-reboot`).
- Test harness: `boot-and-capture` writes each boot's serial output to a fresh file. Deleting one shared `serial.txt` failed when a killed QEMU still held it on Windows, and every later kernel test then errored (73 of 110 in one run).
- Generational GC on target (nursery + aging generations + old, card-scanned roots; GC.md 5, 4.6). The arena is carved at boot into regions `[gen0 U][gen1 2U][gen2 4U][gen3 8U][spare 8U]` (U = (arena/32) rounded to pages, capped by `:semispace-limit`), each with a cons half and a vector half; the table (64 bytes per generation from state +128: base, size, cons free, vector free, trigger, collection count) drives everything. The nursery fast path is unchanged (R13/R14; nursery vector pointer is table entry 0 +24). Collection is sequential: `collect(g)` condemns only generation g, its survivors go to g+1 (g=3 copies into the spare, then the two swap), and the cascade after each collection collects g+1 if its used cons or vector half exceeds its trigger (half(g+1) - half(g), which guarantees room), or if `(gc n)` forces it; after the cascade generation 3 over its trigger halts with "arena exhausted". Roots: the stack as before plus every non-clean card of generations above g (cards over used extents only; cons areas as a flat range, vector areas by walking objects, strings skipped, a clean card skips to the next 512-byte boundary). A scanned card becomes 2 (no younger pointer) or 3 (still points to a younger generation), and a cleaning pass turns 2 into clean and 3 into dirty; promoted objects never point to younger ones so need no marks. Vectors larger than half the nursery are allocated straight into generation 3's vector half (up to its trigger, else one full collection, else OOM). New primitives: `(gc n)`, `(gc-verify)` (error count: pointers outside used areas of their kind, younger-generation pointers on clean cards), `(generation-of x)`, `(generation-count g)`, `(generation-bytes g)`. Tests `generation-promotion`, `old-to-young-roots` (disabling the card scan makes it fail), `large-vectors-go-old`, `generational-counters`. The host simulator `gc-gen-sim.lisp` was then extended to the same design (see below). First-object table (follow-up): one qword per card (boot heap, biased like the card table, pointer at state +16) holding the start of the object covering the card's first byte; `:note-object` fills it for every vector evacuated and every large allocation, and the vector card scan starts each dirty card at that object and scans only the slots inside the card, so a minor collection no longer walks old vector areas. Test `first-object-table`.
- Bug fix: the Cheney scan of the to-space vector area (`:gc-scan-vectors`) sized every object in words and scanned its bytes as descriptors, which is wrong for heap strings (it only worked by luck). It now skips a simple-base-string by 16 + roundup16(n+1) bytes without scanning. Test `gc-scans-past-strings` (strings interleaved with vectors holding conses, forced collection); I did not confirm that this test fails without the fix.
- Runtime step: `(gc-count)` (export `GENERIC-GC-COUNT`, counter at static GC block +56, fixnum, includes the boot self-test collection so tests compare deltas). It exposed that the first `gc-stress-library` never collected (descending input makes every insertion-sort insert conse one cell); the test now uses `gc-count` to assert collections happened, and `gc-count` tests cover 0 / many collections.
- Prelude step: `list-to-vector` and `vector-to-list` (svset goes through the card barrier). Test `vector-list-conversion`, including survival across GC.
- Test step: `gc-stress-library` runs `sort`, `length`, `last`, `fold-left` and `fixnum-to-string` in an 8 KiB semispace (sort conses roughly 12 KiB, so it must collect); result checked.
- Prelude step: `sort` (list, predicate; stable insertion sort, O(n^2), non-destructive) with helper `insert-sorted`, pulled in transitively. Test `sort`.
- Prelude step: `string<` (lexicographic by character code) and `position` (by `equal`, nil when absent). Test `string-order-and-position`.
- Compiler step: derived form `write-line` (`write-string` + `terpri`, returns the string). Test `write-line`.
- Prelude step: `fixnum-to-string` (decimal, negatives, zero), composed with `string-append` to build strings. Test `fixnum-to-string`.
- Prelude step: `string-append` (two arguments) and `substring` built on `make-string`/`string-set`. Test `string-library`.
- Runtime step: heap strings. `(make-string n)` (export `GENERIC-STRING-ALLOC`, sharing the vector allocator via a kind slot in its frame) allocates a zeroed simple-base-string of n+1 bytes padded to 16 in the arena; `(string-set s i code)` stores a byte. The GC now sizes a vector-area object by header: simple-base-string = 16 + roundup16(n+1) bytes, else words. Test `heap-strings` (includes survival across GC).
- Prelude step: `remove-if`, `remove-if-not`, `some`, `every`, `nthcdr` (linked only when mentioned). Test `list-library-higher-order`.
- Compiler step: derived forms `oddp`, `push`, `pop` (push/pop on variables only). Test `push-pop-oddp`.
- Compiler step: list library over symbols. Added test `list-library-on-symbols` confirming prelude `assoc`, `member`, `append`, `reverse` and `equal` work on quoted symbol/list data (no compiler change needed).
- Compiler step: quoted lists and atoms. `expand-quotes` runs first on every defun body: `(quote sym)` becomes `(symbol-literal "NAME")` (a string atom, so no later pass mistakes the name for a variable), `(quote (a . b))` becomes `(cons ...)` forms, other atoms stand for themselves. Quoted structure is therefore consed fresh at each evaluation and lives in the arena (a constant in the code object would bypass the GC and the card-marking barrier). Test: `quoted-lists`.
- Compiler step: quoted symbols. `(quote sym)` yields a symbol object (lowtag 15, header `:symbol`, 32 bytes: header, value, plist, spare) emitted in the code object right before its name string, so `symbol-name` is descriptor+32 and `symbolp` checks lowtag and header (NIL and T count as symbols). Symbols are interned per compilation unit only (no packages or cross-unit identity yet), live outside the GC arena (the GC ignores them), and have no value cell semantics. Test: `quoted-symbols`.
- Kernel step: a mismatched `funcall` argument count now takes its own export `GENERIC-ARITY-TRAP` and prints `DJOS: wrong number of arguments` (the closure header compare jumps there; a non-function still reports the type error). Covered by `funcall-arity-check`.
- Compiler step: `funcall` arity check. A closure header is now `widetag :closure` plus the parameter count in bits 8 and up (`closure-header`); the GC only compares headers with the forwarding marker and sizes closures from the length word, so it is unaffected. `funcall` and tail `funcall` compare the whole header word against the expected count and take `:generic-type-trap` on mismatch (no separate arity message yet). Test: `funcall-arity-check`.
- Compiler step: up to six arguments. Arguments 4-6 travel in R9, R10, R11 (`*argument-registers*`). A callee with more than three parameters spills them into frame slots in its prologue (before anything can allocate), so no register the GC does not scan holds a live value and the kernel allocation trap needs no change; self tail calls re-store them. `funcall` and lifted lambdas accept up to six arguments, and local functions inherit that. Test: `many-arguments`.
- Compiler step: `labels` and `flet`. `expand-local-functions` (run before boxing and lambda lifting) binds each local function name to a closure: `(let ((f nil)) (progn (setq f (lambda ...)) body))`, and calls `(f x)` become `(funcall f x)`, so recursion and mutual recursion work through the shared boxed variable and local tail calls are real jumps. Limits: at most 3 parameters, and a local variable named like a local function is not distinguished. Test: `local-functions`.
- Compiler step: `case` (derived: keys are fixnums or characters, `t`/`otherwise` default, compared with `eq`) and host character literals (`#\a`) as immediates. Test: `case-and-character-literals`.
- Compiler step: type predicates `fixnump functionp stringp vectorp` (lowtag, plus header widetag for the heap ones) usable as conditions or values, and a prelude `equal` (eq, conses recursively, strings via `string=`). Test: `type-predicates-and-equal`.
- Compiler step: prelude additions `last copy-list mapcar fold-left string=`, written in the compiled subset (mapcar and fold-left take closures via `funcall`) and linked on demand. Test: `prelude-higher-order`.
- Compiler step: shared mutable closure variables. `box-captured-variables` (run per defun before lambda lifting) puts every variable that is both assigned (`setq`/`incf`/`decf`) and referenced inside a lambda into a cons cell: bindings and parameters allocate it, references become `car`, assignments `(car (rplaca cell v))`, so closures share the variable. This supersedes capture-by-value for such variables. Variables are matched by name within one defun (a shadowing binding of the same name is boxed too, which is harmless), and `dotimes`/`dolist` variables stay captured by value. Test: `shared-mutable-captures`.
- Compiler step: proper tail calls. `rewrite-tail-calls` now turns every tail-position call to a known function into `(tail-call f args...)` and every tail `funcall` into `(tail-funcall f args...)`, besides the self-call loop. They evaluate arguments onto the stack, pop them into RDX/RDI/RSI, release the frame (a `(:frame-exit)` pseudo-instruction resolved in `compile-one-defun` once the slot count is known) and `jmp`, so mutual recursion and computed calls run in constant stack. `tail-funcall` keeps the closure in RAX for capture loading. Test `proper-tail-calls` runs 10^6 mutual calls and 5*10^5 closure-allocating computed calls.
- Compiler step: `char` and `write-char`. Derived forms: `(char s i)` = `(code-char (schar s i))`; `(write-char c)` prints via `write-char-code` and returns the character. Test: `compiled-char-and-write-char`.
- Compiler step: characters. Immediates `code<<8 | (widetag :character)`; low byte is not a GC-visible lowtag, so the GC ignores them. Primitives `code-char`, `char-code` (type-checked, trap otherwise) and `characterp`; `eq` compares characters. `schar` still returns a code fixnum for now. Test: `compiled-characters`.
- Compiler step: real closures. Every function value is now a heap closure: a vector-area object with fun lowtag 11, header `:closure`, element 0 = raw entry address, elements 1..k = captured values. `lift-lambdas` tracks enclosing bindings, finds free variables, and emits `(make-closure G captured...)`. The lifted defun's prologue copies captures from the closure (RAX on entry) into frame slots. `funcall` calls through `[closure+5]`. Capture is by value, so mutation is not shared. The GC's `gc-evacuate-vector` is lowtag-aware (instance of vector and closure forwarding). Tests: `compiled-closures`, including survival across GC.
- Compiler step: non-capturing `lambda`. `lift-unit-lambdas` replaces `(function (lambda ...))` and bare `(lambda ...)` with `(function G)` for a fresh top-level defun G added to the unit; a captured variable surfaces as an "Unbound variable" compile error. Closures proper need heap closure objects (fun-lowtag pointer to a header + entry + captured values, scanned by the GC) and are the next step on this line. Booted test `compiled-lambdas` (kernel suite 62 checks).
- Compiler step: first-class functions. `(function name)` yields the function's entry address (functions are now 16-byte aligned via `(:align 16)`) tagged with the fun lowtag (11); `(funcall f args...)` (up to 3 arguments) checks the tag, strips it and calls through the register, with the same caller-save protocol as direct calls. The GC ignores these values (lowtag 11 is neither list nor other-pointer; code is outside the arena). No arity check, no closures yet. Booted test `compiled-function-values` (kernel suite 60 checks).
- Compiler step: serial output primitives `write-fixnum` (decimal, with minus sign), `write-char-code`, `terpri` (CRLF), backed by kernel routines `:write-fixnum` / `:write-char` (exports GENERIC-WRITE-FIXNUM / GENERIC-WRITE-CHAR) that preserve RAX/RDX/RDI/RSI; fixnum argument checked. Booted test `compiled-serial-output` (kernel suite 58 checks).
- Object step (M3.2, strings): string literals compile to `simple-base-string` objects (header, fixnum length, NUL-terminated bytes, padded to 16) emitted after the unit's code, 16-byte aligned, and referenced by `lea rax,[rip+label]; or rax,15`; they live in the loaded code object (boot heap, outside the arena, so the GC's range filter never moves them — a copying string constructor will need real heap strings). Primitives: `string-length`, `schar` (returns the character code as a fixnum; no character type yet), `write-string` (kernel routine `:write-string`, exported as GENERIC-WRITE-STRING, prints the bytes on COM1). All type- and bounds-checked. Booted test `compiled-string-literals` (kernel suite 55 checks).
- Compiler step: self tail-call elimination. `rewrite-tail-calls` expands derived forms and rewrites calls to the function itself in tail position (through `if`, `progn`, `let`, and thus `cond`/`when`/`and`/`or`) into `(self-tail args...)`, which evaluates the arguments, pops them into the argument registers and jumps to a body label placed after the prologue (the frame and let slots are reused; the label is emitted only when used so object symbol tables are unchanged). Booted test `self-tail-calls-reuse-the-frame` sums 1..100000 in a tail-recursive loop (kernel suite 51 checks). Mutual and non-self tail calls still grow the stack.
- Compiler step: a prelude (`*prelude*` in compiler.lisp) of library functions written in the compiled subset — `length nth reverse append assoc member` (eq-based, 2-argument `append`) — is linked into a unit only when it (transitively) calls them and does not define them itself (`with-prelude`). Booted test `compiled-prelude-library` (kernel suite 50 checks). `append`, `assoc`, `member` recurse, so long lists need stack; no tail-call elimination yet.
- Compiler step: derived forms `max min abs mod evenp oddp` (`mod` has floor semantics: `rem`, then add the divisor when the remainder is non-zero and its sign differs from the divisor's); booted test `compiled-numeric-helpers` (kernel suite 49 checks).
- Test step: `heap-exhaustion-is-reported` checks that an over-sized `make-vector` and a live list larger than the cons half both end in a clean "arena exhausted" halt after a collection attempt (kernel suite 47 checks).
- Verification: the LAP suite (451 checks) was re-run alongside constants, GC-SIM, GC-GEN-SIM, sysraw and compiler after the vector work; all pass.
- Object step (M3.1, first non-cons object): simple-vectors on target. Each semispace is split in two: conses bump-allocate in the first half (R13/R14, limit now = middle), vectors in the second half via `:vector-alloc` (state block +32 = vector pointer; exported as GENERIC-VECTOR-ALLOC). A vector is header (widetag :simple-vector), length fixnum, elements, padded to an even word count; elements start at 0. `gc-collect` keeps a second Cheney scan over the to-space vector area (state +40 scan, +48 free), `gc-evacuate` copies other-pointer vectors and forwards with the same marker (header = marker, word 1 = new descriptor); keeping the two kinds in separate areas avoids a heap walk that would have to tell a cons car from a header. Compiler: `make-vector`, `vector-length`, `svref`, `svset` / `(setf (svref v i) x)` with type, bounds and card marking on the element's own address. Booted test `compiled-vectors` (400 conses + 400 300-element vectors through an 8 KiB semispace, plus type/bounds traps; kernel suite 45 checks). Not yet: vectors larger than half a semispace, other array types, strings, symbols.
- Compiler step: `(ash x n)` with a literal count (left = `imul` by 2^n with an overflow trap, right = `sar` then clear the tag bit) and 2-argument `truncate` / `rem` (untag, `cqo`, `idiv`, retag; RDX is saved around the division because it is an argument register; a zero divisor takes the #DE panic handler). Booted test `compiled-shift-and-division` (kernel suite 42 checks).
- Compiler step: `logand logior logxor lognot` operate directly on tagged fixnums (the tag bit stays 0; `lognot` is `xor rax,-2`); booted test `compiled-bitwise` (kernel suite 40 checks).
- Compiler step: `let*` and multi-form `let`/`let*` bodies are derived forms (`let*` nests `let`, bodies wrap in `progn`); booted test `compiled-let-star-and-bodies` (kernel suite 38 checks).
- Compiler step: derived forms `1+ 1- zerop plusp minusp incf decf dotimes dolist` (`dotimes`/`dolist` expand to `let` + `while` + `setq` with gensym limit/tail variables; `incf`/`decf` take an optional delta); booted test `compiled-iteration-forms` (kernel suite 37 checks).
- Compiler step: `setq` (arguments and let variables; stack/register stores need no card mark) and `while` (loop returning NIL) in compiler.lisp. Booted test `compiled-loops` includes a 500-iteration allocating loop through a 2 KiB semispace with a live list in a let slot, so GC updates stack slots in place (kernel suite 36 checks).
- Compiler step: `cond` is a derived form (clauses with bodies become nested `if`/`progn`; test-only clauses use `or`; no matching clause yields NIL); booted test `compiled-cond` (kernel suite 33 checks).
- Compiler step: `list` (nested `cons`, at least one argument) and the list accessors `first second third rest cadr cddr caar cdar` are derived forms in `expand-derived-form`; booted test `compiled-list-accessors` (kernel suite 30 checks).
- Compiler step: `and`, `or`, `not`, `when`, `unless` are derived forms (`expand-derived-form` in compiler.lisp) expanded to `if`/`let`/`null`; `or` binds a gensym so each operand is evaluated once. Booted test checks both branches (kernel suite now 29 checks).
- GC step (M4.1, compiled-code trigger): the compiled `cons` sequence now retries: on a failed bump it undoes it, pushes the car/cdr, and calls `:generic-alloc-trap`, which pushes RDX/RDI/RSI and runs `gc-collect` with every stack word from RSP to the stack top (recorded at base+152 before entering compiled code) as a root; non-heap words (return addresses, saved RBP, fixnums) are discarded by the range/lowtag filter. Function prologues zero let slots so stale stack garbage is never scanned. Booted test churns 500 garbage conses through a 2 KiB semispace (`:semispace-limit`) with the live cons held only on the stack. Still conservative on the stack (conses only, no pinning needed yet); next: cards/generations on target, non-cons objects.
- GC step (M4.1, on target): `gc-collect` / `gc-evacuate` in kernel.lisp port the simulator's single-generation Cheney collector to LAP: the arena splits into two page-multiple semispaces (state block in static space at base+128: from-base, S, to-base; R14 = end of the from-space), the roots are an array of slots (RSI, ECX), conses are forwarded with the `:forwarding-marker` widetag in the car and the new descriptor in the cdr, then the spaces swap and R13/R14 are reset. Booted test: a 10-element live list among garbage is collected and still sums to 55 with 160 bytes live. Not yet: calling it from GENERIC-ALLOC-TRAP (needs root enumeration for compiled code: stack/register scanning or a shadow stack), cards, generations, non-cons objects.
- GC step (M4.1, host-side): `gc-sim.lisp` (system `djos-gc-sim`) simulates the single-generation Cheney collector of GC.md 6 on a byte vector with the real descriptor encodings and the GC.md 6.6 cons forwarding (car = `:forwarding-marker` widetag, cdr = new descriptor), two semispaces at ARENA_BASE, roots as a vector, NIL/T/fixnums unmoved, plus a verifier (GC.md 10 items 1, 2, 4, 5). Tests: survival and movement, garbage reclaimed, sharing and cycles, out-of-memory then collect, and a 4000-step random mutator checked against a host model with verification after every collection. Next: port the same routines to the target (needs an on-target allocation trap handler and root enumeration), then cards/generations (M4.2-3) and non-cons objects.
- GC step (M4.2-3, host-side): `gc-gen-sim.lisp` adds the generational layer to the simulator: nursery + two old semispaces, one-byte-per-512-byte card table (dirty = 0, clean = 1, as the compiler's `:card-mark`), minor collections that promote every survivor (age 1) treating dirty old cards as roots (GC.md 6.3) and then clean all cards, major collections that copy both generations into the other old space, and a verifier that also checks the card invariant (GC.md 4.6). A test shows that a store without the barrier is caught; a 30000-step random mutator (including in-place car rewrites of old cells) runs minor and major collections against a host model. Promotion policy is the simplest possible; aging, per-page generation tables and non-cons objects remain.
- Mutation step: `progn`, `(rplaca c v)` and `(rplacd c v)`. The store is followed by the `:card-mark` intrinsic template (shr 9; store 0 at R12+index) on the cons, so compiled code obeys the GC.md 4.3 write barrier; NIL and non-conses trap (NIL is outside the card table). `djos-compiler` now depends on `sysraw`. Not yet checked from compiled code: that the card really became dirty (only the kernel's hand-written test reads the table).
- T step: `T` is a 48-byte symbol object at `+T-ADDRESS+` (static base + 64, descriptor with the other-pointer lowtag); NIL's header/info/package words are now filled too (names/packages still unset). The compiler adds `t`, `(eq a b)`, and predicate-valued `<`/`null`/`consp`/`eq` returning T or NIL.
- NIL step: static space (interim) is the 16 MiB below `ARENA_BASE` (`+STATIC-BASE+` = 0x0F000000); NIL's cons-shaped words live at B = base+16 with descriptor D = B+7 holding D in both words, written by the kernel after the card table is set up. The compiler knows NIL as the constant `+NIL-DESCRIPTOR+`; `IF` accepts any test (true unless NIL), `(null x)` and `(consp x)`. Still missing: the NIL symbol-shaped fields, T, the real static-space reservation in the boot-info memory map.
- Compiler step: `(* a b)` (untag one operand, `imul`, `jo` to the arith trap) and multi-binding parallel `let` (one frame slot per variable). Booted tests cover both.
- Compiler step: compilation units (a list of DEFUNs in one COFF section) and direct calls `(f arg...)`: the caller pushes RDX/RDI/RSI, evaluates arguments onto the stack, pops them into the argument registers, `call`s the local label, moves the result from RDX to RAX and restores the saved registers (caller-saves everything; callees only preserve RBP/RSP and the allocation registers). Self-recursion works (fib(10)=55 booted). No tail calls, no stack-depth check, no calls to functions outside the unit yet (needs fdefns, M3).
- Compiler step: single-binding `(let ((v e)) body)`: each LET gets an RBP-relative frame slot (prologue `push rbp; mov rbp,rsp; sub rsp,8n` only when n>0), so slots are unaffected by expression temporaries pushed on the stack. LET is matched by symbol name because the author's CL-USER shadows it.
- Compiler step: `(if (< a b) then else)` with signed comparisons `< > <= >= =` as the only conditions (NIL is not yet an object, so no general truthiness); local labels are generated keywords. Booted tests cover both branches.
- Compiler step: DJOS-COMPILER now supports `cons`, `car`, `cdr` (list lowtag check, inline bump allocation from R13/R14, scratch R8/RCX). Out-of-line failures go to externals `GENERIC-ARITH-TRAP`, `GENERIC-TYPE-TRAP`, `GENERIC-ALLOC-TRAP`, resolved by the on-target loader from a kernel export list (`*kernel-exports*`). Booted tests: `(+ (car (cons x 1)) (cdr (cons 0 1)))` returns 42 and `(car 41)` reports a type error. Missing: NIL, `if`/comparisons, `let`, calls between functions, closures.
- Loader step (M2 exit criterion): the compiled function is no longer linked statically. The cross-compiler's COFF object is embedded as data; an on-target loader (`load-fasl` in `kernel.lisp`, LAP) parses the COFF header, copies `.text` to the boot heap, applies IMAGE_REL_AMD64_REL32 relocations (undefined symbols resolved against a one-entry kernel export list, `GENERIC-ARITH-TRAP`; defined symbols against the load address), finds the first external symbol in `.text` and calls it. Limitations: raw COFF object not a FASL (no FASL.md records, header, fixups, symbol/package tables), one section, REL32 only, code lives in the boot heap rather than immobile space, no disk/network source yet. Next: boot-info block, FASL container + loader fixups, immobile space, per-CPU GS block, symbols/fdefns.
- Arena/card-table step: the arena is now fixed at `ARENA_BASE` (0x1000_0000) to the end of the conventional region containing it (a panic "no conventional memory at ARENA_BASE" otherwise; QEMU now runs with `-m 512`). Registers: R13 = allocation pointer, R14 = arena limit (interim), R12 = biased card-table base (REGISTERS.md; table of one byte/card, initialised clean, GC.md 4.2), R15 = boot-heap bump pointer (page tables, GDT/IDT, card table live in the boot heap at the bottom of the largest region, outside the arena). The `:card-mark` SYS-RAW template is exercised: the first cons's card reads 0 (dirty), a card 4 KiB later 1 (clean). Caveat: the boot heap and arena can collide if the largest region starts at or above ARENA_BASE. Next: boot-info block, per-CPU block via GS, FASL loader, GC sim tests.
- Traps step: the kernel loads its own GDT (code #x08, data #x10, reload CS with REX.W retf) and an IDT for vectors 0-31 whose stubs push the vector and jump to a panic routine (prints "DJOS: PANIC: exception N", halts). `kernel-program :fault t` executes UD2 to test it (vector 6). Limitations: no TSS/IST (a stack fault would double-fault into triple-fault), error codes/registers not dumped, vectors >= 32 not present. Next: boot-info block, fixed `ARENA_BASE`, card table, per-CPU block with GS, timer/APIC.
- Paging step: the kernel builds its own PML4/PDPT/4 PDs (2 MiB pages, phys 0-4 GiB) in the arena, aliases the identity PDPT at `PHYS_MAP_BASE` (PML4 slot 64, D33) and loads CR3 after ExitBootServices; a cons car is read back through the physmap alias. Limitations: only the first 4 GiB, no NX/guard pages, no IDT yet (a fault would triple-fault). Next: GDT/IDT + panic handler, boot-info block, fixed `ARENA_BASE`, card table.
- Allocator step: the largest EfiConventionalMemory region becomes the (firmware-identity-mapped) arena; R12 = bump pointer, R11 = limit; `alloc-cons` returns list-tagged (lowtag 7) 16-byte conses and the kernel reads them back. Interim register use: R12/R11 are repurposed until the real per-thread allocation region and card-table base (REGISTERS.md) exist. Next: own page tables + physmap, boot-info block, fixed ARENA_BASE, card table.
- Boot-info step: the kernel now calls UEFI `GetMemoryMap` and `ExitBootServices` (MS x64 ABI, buffer on the stack), sums EfiConventionalMemory and prints it (205 MiB under QEMU `-m 256`) before running compiled code with the firmware gone. Next: build the real boot-info block (BOOT.md 2-3), page tables/physmap, arena + card table, bump allocator.
- First-cut OS (M2 slice): `kernel.lisp` builds a UEFI PE32+ application (`BOOTX64.EFI`, LAP `:efi-application` subsystem 10, RELOCS_STRIPPED cleared, position independent) that initialises COM1, prints a banner, calls a function compiled by DJOS-COMPILER and prints the result. `kernel-test.lisp` boots it under QEMU + OVMF and checks the serial output ("DJOS: compiled code returned 42"). Still missing from M2: boot-info/memory map, ExitBootServices, spaces/arena/card table, bump allocator, FASL loader (the function is linked statically for now), and no GC. Run: `sbcl --load run-tests.lisp [--end-toplevel-options --lap --no-qemu]`.
- M1 started: `compiler.lisp` (package DJOS-COMPILER) compiles a fixnum-only `defun` subset (integers, args in RDX/RDI/RSI, `+`, `-`, overflow trap to external `GENERIC-ARITH-TRAP`) to LAP and a COFF object; golden bytes for `(defun f (x) (+ x 1))` match the Intel SDM. Pending for M1: FASL packaging (FASL.md), `dump-coff-file` round-trip, conses/symbols/closures/`labels`.
- LAP.md 12.1-12.4 implemented in `D:\repositories\lap` (`lap-sections.lisp`, `data-bytes` in `lap-assembler.lisp`): N-section COFF output (`assemble-sections`), `:global/:local/:type/:size/:bss`, relocation types 1-11 and `#x8000+`, and `(:data :zero/:rel/:diff/:addr32nb/:secrel32)`. `lap-suite` passes 451 checks. Not yet done: `:weak` (needs COFF auxiliary records; currently an error).
- GC step (host simulator extended): `gc-gen-sim.lisp` now mirrors the on-target generational GC: regions [gen0 U][gen1 2U][gen2 4U][gen3 8U][spare 8U] with cons and vector halves, simple-vectors and strings, sequential `collect(g)` into g+1 (gen 3 into the spare, then swap), the trigger cascade and forced `gen-collect! heap n`, card states 0/1/2/3 with a cleaning pass, a first-object table for vector-area card scans, direct gen 3 allocation of large vectors, and a verifier (forwarding markers, pointer areas, young-on-clean-card, first-object entries). Tests cover promotion, barrier/svset, missing barrier, strings and vectors, large vectors, spare swap, OOM and a 30000-step stress against a host model (192 checks).
- Object step (M3, fdefns): a call to a name that is not a function of the unit now compiles to a late-bound call through an fdefn object (32 bytes in the code object: header = `:fdefn` widetag plus the arity in bits 8 and up, name unset, function = NIL, raw-addr at +24; raw-addr 0 = undefined). The call site checks raw-addr (kernel export GENERIC-UNDEFINED-TRAP prints `DJOS: undefined function`) and the header arity (GENERIC-ARITY-TRAP), then calls raw-addr. `(fset 'name f)` installs a closure that captures nothing (anything else is a type error) by writing header and raw-addr; `(fmakunbound 'name)` zeroes raw-addr, so redefinition just updates the fdefn. Limits: fdefns are per unit (no cross-unit identity until symbols/packages and a loader), they live outside the arena so captured closures cannot be stored (the function slot stays NIL until fdefns are in immobile space and rooted), and the name slot is unset. A known function called with the wrong argument count is still a compile-time error. Tests: kernel `fdefn-calls` (kernel suite 144 checks); compiler test `calls` updated.
- Object step (M3, packages and symbols): symbols and packages are real heap objects managed by the GC, replacing the per-unit static symbols and code-object fdefns. A symbol is vector-shaped (header `:symbol`, 6 elements: value (`unbound-marker` if none), function, plist, name, home package, flags); a package is an `:instance` of 7 slots (name, nicknames, use list, used-by list, internal table, external table, shadowing symbols); symbol tables are vector hash tables (count + bucket vector of lists, string hash, rehash on growth). This is an interim deviation from OBJECT-LAYOUT.md 7 (noted there). NIL and T stay static and are special-cased by the library. New compiler primitives: `object-ref`/`object-set` (vector, symbol or instance elements, with the card mark), `make-symbol-object`, `make-instance-object`, `static-ref`/`static-set`, `unbound-marker`, `instancep`, `trap-type`, `trap-undefined`. 16 static root slots at static base + 1024 (zeroed at boot, evacuated by every collection) hold the package list, current package, GENSYM counter and the KEYWORD and COMMON-LISP packages; `:gc-verify` accepts the two new headers. The library (`packages.lisp`, Lisp in the compiled subset, linked on demand like the prelude) has `make-package`, `find-package`, `intern`, `find-symbol`, `symbol-status`, `export`/`unexport`, `import`, `shadow`, `shadowing-import`, `use-package`/`unuse-package`, `unintern`, `delete-package`, `in-package`, symbol cells (`symbol-value`, `set`, `boundp`, `makunbound`, `symbol-function`, `fset`, `fboundp`, `fmakunbound`), plists (`get`, `put`, `remprop`), `make-symbol`, `gensym`, keywords and package-symbol listing, with name-conflict checks on use/export. `'foo` compiles to `(intern-name "FOO")` (interned in the current package at run time, so identity holds across units and no symbol address is cached), a keyword to `(intern-keyword ...)`, and a call to a function the unit does not define to `(funcall (global-function (intern-name ...)) args)`; a unit using either is compiled a second time with the library linked in. `fset` now accepts any closure (captures included). Errors are kernel traps (type error / undefined function). Limits: no multiple values (`find-symbol` returns the symbol only; use `symbol-status`), no `&optional` (`intern` takes its package), NIL/T have no function, plist or settable value, symbols are not yet in immobile space and carry no hash/info slot, global calls do a hash lookup per call (no fdefn caching), the host simulators are unchanged. Tests: kernel `symbols-interning`, `symbol-cells`, `package-operations`, `packages-survive-collection`; `fdefn-calls` and the quote tests still pass.
- Object step (M3, reader): `read-from-string` in `packages.lisp` (compiled subset, linked on demand) parses one object from a string: decimal integers, symbols (upcased, interned in the current package), `:keywords`, `"strings"` with `\` escapes, proper lists, `'x` and `;` comments. It builds the same objects the compiler's `quote` does, so `(equal (read-from-string "(foo 1)") '(foo 1))` holds. Malformed input (unterminated list, stray `)`) is a type-error trap. Limits: no dotted pairs, `#` syntax, floats or package prefixes. Next for the REPL: serial-console line input, `eval` of the compiled subset, and printing (`prin1`). Test: kernel `reader` (kernel suite 158 checks).
- Object step (M3, printer): `prin1` in `packages.lisp` writes fixnums, symbols (`:` prefix for keywords, name only otherwise), strings with `\` escapes for `"` and `\`, lists (dotted tails included), simple-vectors as `#(...)`, characters as `#\c`, packages as `#<PACKAGE name>`, other objects as `#<FUNCTION>` / `#<OBJECT>`; it returns its argument. With `read-from-string` this is the read and print halves of a REPL; what is missing is console line input and `eval`. Test: kernel `printer` (kernel suite 160 checks).
- Object step (M3, evaluator): `eval` in `packages.lisp` is a tree-walking interpreter over read-syntax forms: self-evaluating atoms, symbol values, lexical variables (an alist, so `let` and `setq` work), `quote`, `if`, `progn`, `let`, `setq`, calls of functions set with `fset` (up to 3 arguments) and a few builtins (`+ - * = < > cons car cdr eq null list`). Unknown operators trap as undefined. `with-prelude` now runs `expand-quotes` over the prelude functions it links, so library code may use `'x` like user code. Test: kernel `evaluator` (kernel suite 162 checks).
- Object step (M3, REPL): new primitive `(read-char-code)` (kernel `:read-char`) polls the COM1 line status for data and returns the byte as a fixnum. `read-line` (1024-character buffer, CR ignored) and `repl` in `packages.lisp` loop prompt `> `, read, `eval`, `prin1`, newline, until the form is `quit`. Test harness: `boot-and-capture :input` serves the serial port over TCP (QEMU file chardevs cannot take input on Windows) and sends each input line after the guest's next prompt, because bytes sent before the guest initialises the UART are lost. Test: kernel `repl` (kernel suite 167 checks). Limits: an empty line traps in the reader; EOF just blocks.
- Object step (M3, interpreted functions): the evaluator gains `lambda` (a `(:closure params body env)` list over its alist environment), `defun` (stores the closure on the symbol's plist under `interpreted`; calls look it up by name, so recursion works), `funcall` of closures and `((lambda ...) args)`. Interpreted functions are not native function objects, so `fset`/`fboundp` do not see them. Test: kernel `interpreted-functions` (factorial, closures, fib 15 through the serial REPL; kernel suite 172 checks).
- Object step (M3, REPL forms): the evaluator gains `cond`, `and`, `or`, `when`, `unless`, `let*` and the builtins `not 1+ 1- length append reverse equal consp atom`; `repl` skips blank lines (`blank-line?`). The harness sends blank input lines too. Test: kernel `repl-forms` (kernel suite 179 checks).
- Object step (M3, structures): the evaluator's `(defstruct name slot...)` defines `make-NAME`, `NAME-p` and `NAME-SLOT` accessors as plist entries on those symbols (`struct-kind` 1/2/3 and `struct-data`; `eval-call` dispatches on them), over `:instance` objects whose slot 0 is the type symbol and slots 1..n the fields (NIL-filled). `(setf (accessor obj) v)` and `(setf var v)` are supported; a wrong-type object traps. `prin1` prints these as `#S(NAME v...)` (packages, whose slot 0 is a string, keep `#<PACKAGE ...>`). Layouts proper (SBCL-style layout objects, inheritance, `:read-only`) remain to do. Test: kernel `repl-structures` (kernel suite 184 checks).
- Compiler step (M3, multiple values): `values`, `multiple-value-list` and `multiple-value-bind` are derived forms in `expand-derived-form`. Software scheme, no calling-convention change: `(values a b ...)` stores the list of all its values in static root slot 5 (a GC root) and returns the first; the receiver stores 0 in the slot, runs the form, and uses the slot only if its first element is `eq` to the form's primary value, else the one value. Known imprecision: a callee that internally produced `(values x ...)` and then returned a different-looking-equal `x` as a single value is misread; `(values)` yields NIL as one value. `&optional` still needs the arity-in-header convention to change. Test: kernel `multiple-values` (kernel suite 185 checks).
- Compiler step (M3, &optional): `(defun f (a &optional (b d) c) ...)` is rewritten to a defun of all its parameters whose body starts with `let*` replacing each `(unbound-marker)` argument by its default (`expand-optional-parameters`); no supplied-p, no `&rest`/`&key`. Calls to a unit function with fewer arguments are padded with `(unbound-marker)` at compile time. For `funcall`/global calls the caller still compares the closure header exactly (`arity-check-code`); on a mismatch it calls kernel `:arity-fixup`, which reads the required count (stored plus one at header bit 24, 0 = no optionals) and the maximum (bits 8-15), pads the missing argument registers with the unbound marker, or traps with the arity error. Test: kernel `optional-parameters` (kernel suite 187 checks).
- **Interpreter lambda lists.** `eval-bind` in packages.lisp supports `&optional` (bare name or `(name default)`, default evaluated in the environment so far) and `&rest` for interpreted `defun`/`lambda`. An explicit NIL for an optional is indistinguishable from absent and takes the default. Test `repl-lambda-lists`; kernel suite 191 checks.
- **Interpreter loops.** The evaluator gains `while`, `dolist`, `dotimes` (with result forms; the loop variable is one mutable env cell per loop, so closures capturing it see the final value) and `function` (lambda form or global function). Test `repl-loops`; kernel suite 194 checks.
- **Interpreter builtins.** Added `<= >= / rem mod zerop cadr cddr caar first second third rest nth nthcdr last assoc member symbolp rplaca rplacd` plus `mapcar` and `apply` (interpreted closures only; compiled functions are reached by name through `eval-call`). Test `repl-builtins`; kernel suite 199 checks.
- **Interpreter I/O builtins.** Added `prin1 princ print terpri symbol-name string-append read-from-string eval` to the evaluator, so interpreted code can print and re-enter the reader and evaluator. Test `repl-io-builtins`; kernel suite 203 checks.
- **REPL error recovery.** Compiled primitives `(guard-set)` / `(guard-clear)` are a setjmp-style guard: `guard-set` saves RSP, a resume address and RBP in static root slots 6-8 (raw non-heap words, ignored by the evacuator's range filter) and returns 0; the kernel trap routines (type, arity, undefined, overflow) jump to `:trap-recover`, which prints the message as before and, if a guard is armed, disarms it and resumes at the saved address with the fixnum 1 (otherwise halts). `repl` guards both reading and evaluation, so errors no longer end the session. Not unwinding anything else: no dynamic bindings or cleanup exist yet. Test `repl-error-recovery`; kernel suite 208 checks.
- **Interpreter `ignore-errors`.** `(ignore-errors form...)` runs the forms under a nested `guard-set`: it saves static slots 6-8 (the enclosing REPL guard), returns NIL if a kernel trap fires, and restores the outer guard on both paths. Test `repl-ignore-errors`; kernel suite 211 checks.
- **Interpreter macros.** `(defmacro name params body...)` stores an interpreted closure on the symbol's plist under `macro`; a call form whose operator has one applies it to the unevaluated arguments (full lambda lists, so `&rest` works) and evaluates the expansion in the caller's environment. No backquote yet (the reader has no quasi-quote syntax), so expanders build forms with `list`/`cons`. Test `repl-macros`; kernel suite 213 checks.
- **Backquote.** The reader turns `(backquote x)` / `,x` / `,@x` into `(QUASIQUOTE x)`, `(UNQUOTE x)` and `(UNQUOTE-SPLICING x)` (and `  ` and `,` now end atoms); the evaluator's `eval-qq` builds the structure directly, supporting unquote in car and cdr positions and splicing of lists, at a single nesting level (nested backquotes and vector templates are not handled). Macros can now be written with templates, superseding the no-backquote note above. Test `repl-backquote`; kernel suite 217 checks.
- **Interpreter strings and vectors.** Added `string= string< string-length schar char-code code-char substring make-vector svref svset vector-length vector stringp vectorp characterp numberp integerp functionp` to the evaluator's builtins (`schar` returns a character). Test `repl-strings-vectors`; kernel suite 222 checks.
- **Interpreter CASE and places.** Added `case` (keys compared with `eq`; `(k1 k2)` lists, `t`/`otherwise`), `incf`/`decf` (optional delta) and `push`/`pop`, the last three rewritten to `setf` forms so they work on any place `setf` supports (the place is evaluated twice). Test `repl-case-places`; kernel suite 228 checks.
- **Reader `#` syntax.** `rd-hash` reads `#'f` (as `(FUNCTION f)`), `#\x` characters (single characters plus `Space`, `Newline` and `Tab`) and `#(...)` simple-vector literals (self-evaluating). Other `#` dispatches trap. Test `repl-hash-syntax`; kernel suite 233 checks.
- **Cold bundle build and linking.** `cold.lisp` (`djos-cold:build-cold-image`) reads the cold/warm sources into a `COMMON-LISP`-only package, compiles each file to a COFF member (`compiler.lisp` `*external-functions*` makes calls to earlier members direct calls through undefined COFF symbols), frames the members as an `LFB1` bundle (CRC-32 per member) and embeds it in the kernel. The loader's `:load-bundle` loads members in order, resolving undefined symbols against a member table (`:resolve-member`; an unresolved name prints `unresolved symbol NAME` and halts). With `:warm` the cold image prints `waiting for warm bundle`, receives a length-prefixed bundle on COM1, links it against the cold members and prints `warm code returned N`. Tests `cold-bundle-links-and-loads` (30), `warm-bundle-fasloads-over-serial` (45), `cold-bundle-rejects-corruption`, `warm-bundle-with-unresolved-symbol`.
- **Storage and `directory` in the cold set.** The storage stack (block layer, virtio-blk, VMBus/StorVSC, FAT32; 178 definitions, about 300 KB as a member) is cold member 2, between `lists.lisp` and `main.lisp`, built from the same DEFUN lists as the OS session: `cold.lisp` accepts a source `(:program name system function)` and `*cold-sources*` names `DJOS-OS:COLD-STORAGE-PROGRAM`, which is `storage-program` without `storage-install-commands` (it needs the session's `os-command`). Because `djos-os` depends on `djos-kernel`, the cold build loads `djos-os` when its package is missing; `djos-kernel/test` now depends on it. `(directory pattern)` (DATA-DISK.md 7) returns root-based path strings until pathnames exist, matches `*` and `?` in any component case-insensitively, and is also a REPL command. `cold-main` mounts the data volume, prints `(directory "*")` under its own guard and unmounts, and still returns 30. Goes beyond COLD.md 7.1's "minimal cold set" deliberately: the cold image now has a disk without a warm load. Rejected: a copy of the storage code under `cold/` (two sources to keep in step); moving `storage.lisp` into `djos-kernel` (larger reorganization). Tests `cold-image-lists-the-data-volume`, `directory-wildcards`.
- **Pathnames in the cold set.** `pathnames.lisp` (`*pathname-program*`) implements the CL pathname functions (DATA-DISK.md 7.1) in the compiled subset; it is cold member 2 (`(:program "pathnames" ...)`), before storage, and part of `*os-program*` before the storage stack. A pathname is an instance of eight slots whose slot 0 is the fixnum 112, not a symbol: the printer (`#P"..."`) and the prelude's `equal` (namestrings compared) recognize it without the package system, and it cannot be mistaken for a package (a string there) or a structure (a symbol). Slot 7 holds the namestring, made once since pathnames are never changed. Host, device and version are always NIL (one volume; logical pathnames later). `directory` now returns truenames, as DATA-DISK.md 7 foresaw, and `probe-file`/`truename` were added; every file command accepts a pathname (`path-text`). `wild?`, `wild-match?` and `upcase-code` moved from storage to pathnames. Two compiler limits shaped it: no `&key` and at most six parameters, so the compiled `make-pathname` takes three keyword pairs and the REPL installs an interpreted `&rest` `make-pathname` over `make-pathname-from-list`; and calls across bundle members did not pad `&optional` arguments (`source-definitions` also counted the `&optional` marker as a parameter), now fixed with `*external-minimums*` (compiler) and `source-minimums` (cold.lisp), which `build-bundle` carries into the warm bundle too. The reader's `#P` calls `parse-namestring` as a global function in units that do not define it. Tests `pathname-functions` (36 checks), `directory-wildcards` (20), the cold tests' `merge-pathnames` and `probe-file` lines.
