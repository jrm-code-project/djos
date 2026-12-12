# Decisions D24–D35: System Design

Part of the decision log; [DECISIONS.md](../DECISIONS.md) is the index and states the rules.

The OS layer, the compiler and ABI, SYS-RAW, LAP, the HAL, the drivers, the implementation
strategy, Windows drivers, the physmap and the runtime library.

## D24. OS layer specified (OS.md)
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
**Amended (D85, proposed).** The rule above still holds for all Lisp code,
the runtime and drivers: one address space, ring 0, no syscalls. Foreign
programs (statically linked x86-64 Linux ELF executables) are the exception:
each runs in ring 3 in an address space of its own and enters the kernel
through Linux x86-64 system calls. That is the only kind of process; it is not
a way to run Lisp, and the continuation-passing "syscalls" of D26 are unrelated.

## D25. The whole system is Lisp, down to the metal (OS.md 1.1, 1.2)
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

## D26. Compiler/ABI specified; syscalls are continuation-passing (COMPILER.md)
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

## D27. SYS-RAW specified (SYS-RAW.md)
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

## D28. SYS-ASM is LAP (LAP.md)
**Problem.** SYS-RAW.md 11 sketched an assembler syntax that did not match the
existing LAP library (keyword registers, `(@ ...)` memory operands).
**Decision.** LAP (`d:\repositories\lap`) is the system assembler, disassembler,
COFF writer and linker. Its syntax is authoritative; LAP.md documents it and
lists additive extensions (sections, symbol kinds, relocation kinds, data
directives, debug maps) needed by the OS.
**Rejected.** A second assembler with a translation layer.

## D29. HAL specified (HAL.md)
**Problem.** OS.md scattered hardware facts (APIC, timers, PCI, DMA, console,
power) across sections with no single contract for drivers.
**Decision.** HAL.md defines the HAL scope, boot phases H0-H7, a
boot-selected `hal_ops` table reached through the runtime vector, inline
intrinsic-level services, interrupt-controller, time, MMIO/port/PCI/DMA
rules (x86-TSO ordering, PAT types), early console, power, CPS error
conventions, and rebuild-on-restore of all hardware state.
**Rejected.** A loadable or relinkable HAL; per-driver direct hardware access;
using the IOMMU or AML in the first milestone.

## D30. Initial drivers specified (DRIVERS.md)
**Problem.** OS.md 10.3 listed devices without a framework or per-driver contract.
**Decision.** DRIVERS.md defines the driver framework (probe/attach, resource
ownership, raw handler plus deferred half, static rings and tag tables, CPS
outcomes) and the P0-P2 drivers: UART, GOP console, PS/2, virtio-blk, NVMe,
virtio-net, xHCI/HID, AHCI, e1000. Modern virtio only, no IOMMU, no
transitional devices.
**Rejected.** Legacy virtio and IDE; passing moving objects to hardware;
per-driver ad hoc error signalling from raw code.

## D31. Implementation strategy (STRATEGY.md)
**Problem.** The specification set had no build order or verification plan.
**Decision.** STRATEGY.md fixes cross-compile-first bootstrapping, QEMU before
hardware, milestones M0-M9 with scripted exit criteria, a diagnostics-first
runtime-core order, model-tested collector, always-on debug checks, a risk
register and a deferral table.
**Rejected.** Self-hosting from the start; building features before a
verified end-to-end slice (compile, load, run one function on the target).

## D32. Windows kernel driver support (WINDRV.md)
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

## D33. Physmap instead of an identity map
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

## D34. Smaller harmonization fixes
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

## D35. Runtime library, debug information and conformance (RUNTIME.md)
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
