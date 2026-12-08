# DJOS Documentation: Quickstart

This directory holds the DJOS documentation: two user guides and the design
specification. This page gets DJOS booting, then tells you which
document to read next.

## Boot DJOS

You need SBCL with Quicklisp, QEMU, and on Windows the Windows Hypervisor Platform
feature (or add `-Accel tcg` below). Then:

```sh
git clone https://github.com/jrm-code-project/lap.git     # the assembler, next to djos
git clone https://github.com/jrm-code-project/djos.git
cd djos
sbcl --non-interactive --load build.lisp                    # writes build/
```

The build takes about 20 seconds. It writes every bootable disk (the OS session, the
cold image, the genesis and self-host disks) and `lib.fasl`. Measured on 2026-12-08
with SBCL 2.6.8 on Windows 11 (AMD Ryzen AI 9 HX PRO 370): 17 seconds from fresh
clones, 13 seconds to rebuild. The build runs on one core, so expect it to scale with
single-thread speed. The run scripts also create the data disk on their first run.

```powershell
.\run-qemu.ps1              # Windows: boot in a QEMU window
```

```sh
./run-qemu.sh               # Linux/macOS (DJOS_QEMU_ACCEL=kvm to accelerate)
```

At the `DJOS>` prompt, try:

```lisp
DJOS> (+ 1 2)
DJOS> (help)
DJOS> (load-fasl "lib.fasl")
DJOS> (factorial 10)
DJOS> quit
```

To use full Common Lisp, boot the genesis disk instead: `.\run-qemu.ps1 -Genesis`.
Its listener has the CLC compiler on the target, so `compile-file` and `fasload`
work there.

For Hyper-V, the data disk, real hardware and troubleshooting, see
[GETTING-STARTED.md](GETTING-STARTED.md).

## Where to go next

| If you want to | Read |
|----------------|------|
| Build and boot under QEMU, QEMU with acceleration, or Hyper-V | [GETTING-STARTED.md](GETTING-STARTED.md) |
| Understand the cold load and the warm load, or run them | [LOADING.md](LOADING.md) sections 2-3 |
| Compile your own Lisp code and load it into DJOS | [LOADING.md](LOADING.md) sections 4-6 |
| Know what is implemented today and what was verified | The validation record ([DECISIONS.md](DECISIONS.md) section 5 lists its files), [COLD.md](COLD.md) section 13 |
| Understand the design as a whole | The [root README](../README.md): reading order, architecture in one page, shared constants |
| Work on the code | [STRATEGY.md](STRATEGY.md), then the specification documents below; [CLAUDE.md](../CLAUDE.md) has the build, test and code conventions |

## The documents

### User guides

| Document | Covers |
|----------|--------|
| [GETTING-STARTED.md](GETTING-STARTED.md) | Prerequisites, the build, the bootable disks, QEMU (TCG, WHPX, KVM, HVF), Hyper-V, the data disk, tests, troubleshooting |
| [LOADING.md](LOADING.md) | Cold load and warm load, writing a warm set, library FASLs in the OS session, `compile-file` and `fasload` on the genesis disk |

### Specification

The specification describes the complete design, which goes further than the code
does today. Where a document and [DECISIONS.md](DECISIONS.md) disagree, DECISIONS.md
is right. Read them in this order; each depends on the ones before it.

| # | Document | Covers |
|---|----------|--------|
| 1 | [OBJECT-LAYOUT.md](OBJECT-LAYOUT.md) | Tagging, headers, the layout of every object type, memory regions |
| 2 | [REGISTERS.md](REGISTERS.md) | Register assignments, stacks, calling conventions, write-barrier registers |
| 3 | [GC.md](GC.md) | The arena, cards, generations, the copying collector, pinning, weak objects |
| 4 | [COFF.md](COFF.md) | The unified Lisp/COFF symbol table and Lisp sections |
| 5 | [FASL.md](FASL.md) | FASL files as COFF objects, the linking loader, bundles |
| 6 | [BOOT.md](BOOT.md) | Cold boot and boot from a saved image |
| 6a | [COLD.md](COLD.md) | The cold load, the warm load, saving the first image |
| 7 | [THREADS.md](THREADS.md) | Thread blocks, stacks, thread lifecycle |
| 8 | [SAVE-RESTORE.md](SAVE-RESTORE.md) | Saving a running image and restoring it |
| 9 | [OS.md](OS.md) | Interrupts, scheduler, SMP, paging, devices, file system, panic |
| 10 | [COMPILER.md](COMPILER.md) | The compiler pipeline, register allocation, the ABI |
| 11 | [SYS-RAW.md](SYS-RAW.md) | The low-level dialect used for kernel code |
| 12 | [LAP.md](LAP.md) | The LAP assembler and linker |
| 13 | [HAL.md](HAL.md) | The hardware abstraction layer |
| 14 | [DRIVERS.md](DRIVERS.md) | The driver framework and the first drivers |
| 14a | [DATA-DISK.md](DATA-DISK.md) | The FAT32 data disk shared with Windows; virtio-blk, VMBus, StorVSC |
| 15 | [WINDRV.md](WINDRV.md) | Loading Windows kernel drivers |
| 16 | [RUNTIME.md](RUNTIME.md) | The CL library, conditions, debugging, conformance |
| 17 | [STRATEGY.md](STRATEGY.md) | Implementation milestones, build order, verification, risks |
| 18 | [DECISIONS.md](DECISIONS.md) | The decision log, retained decisions, limitations, the validation record (an index; the content is in [decisions/](decisions/)) |

The [root README](../README.md) gives each document's dependencies and defines the
shared constants (lowtags, widetags, addresses) the documents cite.
