# djos Lisp OS: Specification Overview

These documents together specify the runtime of a 64-bit x86-64 Lisp system
modeled on SBCL, from cold boot to saved images. Every design choice that
differs from the naive reading of an earlier draft, and the reason, is logged
in [DECISIONS.md](docs/DECISIONS.md). Where a document and DECISIONS.md disagree,
fix the document.

**Guides.** [docs/README.md](docs/README.md) is a quickstart and map of the documentation. [docs/GETTING-STARTED.md](docs/GETTING-STARTED.md) covers building DJOS and booting it
under QEMU (emulated or accelerated) and Hyper-V. [docs/LOADING.md](docs/LOADING.md) covers the cold
load, the warm load, and compiling and loading your own Lisp programs.

## Building and booting

The implementation so far boots to an interactive Lisp session on UEFI machines. It needs SBCL with
Quicklisp, and the [LAP assembler](https://github.com/jrm-code-project/lap) checked out next to this
directory (`../lap/`):

```sh
git clone https://github.com/jrm-code-project/lap.git
git clone https://github.com/jrm-code-project/djos.git
```

```powershell
sbcl --non-interactive --load build.lisp   # writes the disks in build/genesis/
.\run-qemu.ps1                             # boot the listener disk in QEMU + OVMF (-Headless: serial console only)
.\run-hyperv.ps1                           # boot it in a Hyper-V VM (see below)
./run-qemu.sh                              # the same on Linux/macOS (set OVMF=... if not found)
```

`build/genesis/djos-genesis.img` is a raw GPT disk with one FAT32 EFI System Partition
(`disk/disk-image.lisp`), and `djos-genesis.vhdx` the same disk for Hyper-V (`disk/vhdx.lisp`). Its kernel
links CLC's genesis unit; the runtime's warm modules and the compiler come from the initrd beside
it, and the listener then reads, compiles (natively) and runs full Common Lisp: `compile-file`,
`fasload`, the debugger, threads, the network, `save-lisp-and-die` (COLD.md 6.9, DECISIONS.md D43,
D97). Output goes to the GOP framebuffer and COM1; input comes from a PS/2 keyboard, Hyper-V's
synthetic keyboard or COM1 (115200 8N1). `(quit)` leaves the listener, and the machine halts.
ASDF, UIOP and the Quicklisp client are loaded before the listener starts.
`djos-genesis-selfhost` compiles the compiler on the target to a fixed point (`run-hyperv.ps1
-SelfHost`).

**Hyper-V** (Windows with Hyper-V enabled). `.\run-hyperv.ps1` builds if needed, creates a
generation 2 VM named `DJOS` (Secure Boot off, 1 processor, 2 GiB static memory, no network unless
`-Network`, no checkpoints), boots a fresh copy of `build/genesis/djos-genesis.vhdx` and attaches
the terminal to the VM's COM1. Type in the terminal, or open the VM window with `-Window` and type
there: a generation 2 VM has no PS/2 keyboard, and the listener opens its synthetic VMBus keyboard
instead ([DRIVERS.md 7a](docs/DRIVERS.md)). Ctrl+] detaches (`-Attach` reattaches); when the boot
ends the script turns the VM off, and `-Remove` deletes it; `-MemoryMB`, `-Name`, `-Build`,
`-Window` and `-NoConsole` adjust the run. Hyper-V needs administrator rights or the Hyper-V
Administrators group. Without them the script builds as you and then relaunches itself elevated
(one UAC prompt). To skip the prompt for good, run `Add-LocalGroupMember -SID S-1-5-32-578 -Member
$env:USERNAME` once from an elevated prompt, then sign out and in. PuTTY also works as the terminal
(connection type Serial, serial line `\\.\pipe\DJOS-com1`). Hyper-V's COM1 keeps only the first
byte of a multi-byte pipe write, so the relay sends input one byte at a time; a terminal that sends
pasted text in one write would lose all but its first character.

**The data disk** ([DATA-DISK.md](docs/DATA-DISK.md)). Both run scripts attach `data/djos-data.vhdx`, a
1 GiB disk with one FAT32 volume, creating it on first use (`-NoDataDisk` leaves it out, `-DataDisk`
names another). The listener mounts it at `/data/`, through virtio-blk under QEMU and StorVSC under
Hyper-V, and CL's file functions work on it (`(directory "/data/*.*")`, `with-open-file`,
`compile-file`, `load`). Windows opens the same disk: `.\run-hyperv.ps1 -MountData` mounts it and
prints its drive letter, and starting a VM (or `-DismountData`) dismounts it again; the disk has one
owner at a time. `(quit)` unmounts the volume first; after a crash or a VM turned off without it,
DJOS mounts it read-only until `chkdsk E: /f` on Windows clears it. `.\run-hyperv.ps1
-ResetDataDisk` replaces it with an empty disk. `.\test-hyperv-genesis.ps1` (elevated) tests all of
this in a VM of its own.

**Real hardware** (not yet tried on any machine). Either write the image to a USB stick
(`dd if=build/genesis/djos-genesis.img of=/dev/sdX bs=4M conv=fsync`, or Rufus in DD mode on
Windows), then boot it from the firmware's boot menu.
Requirements and current limits:

- x86-64 with UEFI boot (no legacy BIOS); **Secure Boot off** (the image is unsigned).
- At least 512 MiB of RAM, with conventional memory covering physical 240 MiB-256 MiB and beyond:
  static space and `ARENA_BASE` are still fixed physical addresses. Otherwise boot stops with
  `no conventional memory region holds static space and ARENA_BASE`.
- A 32-bit-per-pixel GOP mode for the screen (the firmware's mode is kept).
- A keyboard the i8042 can see: a PS/2 keyboard, or a USB keyboard with the firmware's legacy USB
  (8042) emulation enabled. There is no USB HID driver yet (DRIVERS.md 8). Without either, use COM1.
- No interrupts, timers, SMP or storage drivers yet: the console is polled.

`sbcl --non-interactive --load run-tests.lisp --end-toplevel-options` runs every suite. `CLC-QEMU`
boots QEMU, in five shards side by side; `--no-qemu` skips it.
The runner uses its own checkout and the sibling `lap` directory. Set
`DJOS_QEMU` and `DJOS_FIRMWARE` to absolute paths to override the test
executable and OVMF code image (`QEMU` and `OVMF` are fallbacks).

## Reading order

| # | Document | Scope | Depends on |
|---|----------|-------|------------|
| 1 | [OBJECT-LAYOUT.md](docs/OBJECT-LAYOUT.md) | Tagging, headers, layout of every object type, NIL, forwarding markers, memory regions | - |
| 2 | [REGISTERS.md](docs/REGISTERS.md) | Register assignments, stacks, calling/return conventions, write-barrier registers, foreign calls | 1 |
| 3 | [GC.md](docs/GC.md) | Arena, pages, cards, generations, copying collector, non-moving immobile collector, pinning, weak objects, stop-the-world | 1, 2 |
| 4 | [COFF.md](docs/COFF.md) | Unified Lisp/COFF symbol table, Lisp sections, auxiliary records with GC metadata | 1-3 |
| 5 | [FASL.md](docs/FASL.md) | FASL files as COFF objects; linking loader, relocations, load-time actions, bundles | 1-4 |
| 6 | [BOOT.md](docs/BOOT.md) | Boot: cold boot (raw blocks, arena, card/page tables, static objects, mini-loader) and boot from a saved image (slots, validation, mapping, restore) | 1-5 |
| 6a | [COLD.md](docs/COLD.md) | Cold load: delivering FASLs into QEMU, cold/warm sets, warm load, pre-save checks, saving the image (the cold image and warm load retired with D97; 6.9 is CLC's genesis) | 1-6 |
| 6b | [MEMORY-MAP.md](docs/MEMORY-MAP.md) | The memory map in one place: address-space slots, low memory, static space, generations, ring-3 processes | 1-6 |
| 7 | [THREADS.md](docs/THREADS.md) | Thread block (R13) layout, TLS area, stacks, pseudo-atomic and stop state, context record, lifecycle, Lisp `thread` instance | 1-3 |
| 8 | [SAVE-RESTORE.md](docs/SAVE-RESTORE.md) | Dumping a running image as a PE/COFF core; restoring it with optional rebasing | 1-7 |
| 9 | [OS.md](docs/OS.md) | OS layer: runtime core, interrupts, per-CPU state, scheduler, SMP/IPI, paging, devices, filesystem, panic | 1-8 |
| 10 | [COMPILER.md](docs/COMPILER.md) | Compiler pipeline, VOPs, register allocation, standard ABI, continuation-passing syscall ABI (KREC) | 1-9 |
| 11 | [SYS-RAW.md](docs/SYS-RAW.md) | The low-level dialect: restrictions R1-R12, types, intrinsics, static data, naked functions, assembler | 1-10 |
| 12 | [LAP.md](docs/LAP.md) | The LAP assembler/linker (the concrete `SYS-ASM`): syntax, API, extensions | SYS-RAW, COMPILER, COFF |
| 13 | [HAL.md](docs/HAL.md) | Hardware abstraction layer: CPU, interrupt controllers, timers, MMIO/DMA/PCI, console, power | OS, SYS-RAW, BOOT |
| 14 | [DRIVERS.md](docs/DRIVERS.md) | Initial device drivers and the driver framework | OS, HAL |
| 14a | [DATA-DISK.md](docs/DATA-DISK.md) | A FAT32 data disk shared with Windows: first block layer, virtio-blk, read-write FAT32, VMBus, Hyper-V storage (StorVSC) | DRIVERS, OS, HAL |
| 14b | [LFS.md](docs/LFS.md) | LFS, DJOS's log-structured copy-on-write file system: on-disk format, commits, mounting | OS, DRIVERS, DATA-DISK |
| 15 | [WINDRV.md](docs/WINDRV.md) | Loading Microsoft Windows kernel drivers: PE loader, ABI bridge, NT personality, adapters | DRIVERS, OS, GC |
| 16 | [RUNTIME.md](docs/RUNTIME.md) | CL library scope, CLOS/condition bootstrap, traps/OOM/FP, debug info, versioning, testing, security | OBJECT-LAYOUT, OS, COMPILER |
| 17 | [STRATEGY.md](docs/STRATEGY.md) | Implementation strategy: milestones, build order, verification, risks | all |
| 18 | [DECISIONS.md](docs/DECISIONS.md) | Critique, decision log, retained decisions, limitations | all |

## Architecture in one page

```
 boot loader (UEFI) --> boot kernel (native) --> mini-loader --> cold FASLs
        raw blocks              arena + tables          COFF link       Lisp loader
                                                                           |
 compiler --> FASL (= COFF) --> Lisp linking loader --> running image --> SAVE --> core (PE/COFF)
                                                              ^                        |
                                                              +---------- RESTORE -----+
```

**Layering.** Compiler and ABI (COMPILER, SYS-RAW, LAP) -> runtime core and
OS layer (OS, THREADS, GC) -> HAL and drivers (HAL, DRIVERS, optional WINDRV)
-> CL library (RUNTIME). UEFI is the reference boot platform (BOOT.md 2);
other loaders (Multiboot2, BIOS) must supply the same boot-info fields:
memory map, RSDP, framebuffer, runtime-services pointer.

**Address space.** [D143](docs/decisions/storage-and-images.md#d143-canonical-heap)
separates immobile code, dynamic Lisp objects and GC metadata. Code stays
within REL32 reach of the export thunks. The heap uses high RAM when available,
with 2 MiB pages committed on first touch. NIL and T retain their low addresses.
The boot heap, thread stacks and DMA pool are outside the collector. Drivers
use physical DMA addresses, never Lisp virtual addresses.

**Write barrier.** One byte store per pointer store:
`lea tmp,[addr]; shr tmp,9; mov byte [R12+tmp],0`, where R12 is the *biased*
card-table base. The card table has exactly one byte per arena card, so no two
addresses share a card.

**Concurrency and traps.** No POSIX signals and no polled safepoints. GC
stop-the-world uses an inter-processor interrupt; the handler saves the context
into the thread structure and defers to the end of any pseudo-atomic sequence.
Saved contexts and control stacks are scanned conservatively; everything else
is precise.

## Canonical shared constants

Each value is defined in one place; other documents must agree with it.

| Constant | Value | Defined in |
|----------|-------|------------|
| Word size / object alignment | 8 bytes / 16 bytes | OBJECT-LAYOUT 1 |
| Fixnum tag | low bit `0`, 63-bit values | OBJECT-LAYOUT 2.1 |
| Pointer lowtags | instance `0011`, list `0111`, function `1011`, other `1111` (pointer iff `(w & 3) == 3`) | OBJECT-LAYOUT 2.2 |
| Instance layout reference | 32-bit **layout id** (index into static `layout_table`) in header high half | OBJECT-LAYOUT 6 |
| NIL | descriptor `B+7` (list lowtag); symbol starts at `B-8`; value/hash slots overlap car/cdr | OBJECT-LAYOUT 5 |
| Forwarding markers | tagged pointer in first word; `FORWARD_CONS_MARKER` in cons car | OBJECT-LAYOUT 12.1 |
| Symbol size | 6 words; TLS index in header high 32 bits | OBJECT-LAYOUT 7 |
| Function in call | RAX = function, RCX = fixnum nargs, args in RDX/RDI/RSI then stack | REGISTERS 4 |
| Return values | RDX/RDI/RSI then stack; RCX = count; CF clear = exactly one value, set = otherwise | REGISTERS 5 |
| Reserved registers | RSP, RBP, R12 = biased card-table base, R13 = thread base | REGISTERS 1, 10 |
| Binding stack | grows upward; (old value, TLS index) pairs | REGISTERS 2, 7 |
| Thread block | 32 KiB at R13: 0x100-byte header + TLS area; TLS index = byte offset from R13 | THREADS 2-4 |
| `PAGE_BYTES` / `CARD_BYTES` | 32 KiB / 512 B | GC 2.1 |
| Card index / R12 | `addr >> 9`; `R12 = card_table - (dynamic_space_start >> 9)` | GC 4.2, BOOT 5.2 |
| Card values | `0` = dirty, `1` = clean | GC 4.2 |
| Generations | 0..5; `IMMOBILE` = `0xFD`; `SCRATCH` = `0xFE`; `PSEUDO_STATIC` = `0xFF` (static space) | GC 5.1, 2.2 |
| Saved heap generation | 5 | SAVE-RESTORE 3.2 |
| `IMMOBILE_SPACE_START` | `0x0000_1000_0000_0000`, 2 GiB | D143 |
| `REGION_BASE` | `0x0000_1000_8000_0000`, 510 GiB window of memory regions (4 KiB pages) | OS 9, D143 |
| `DYNAMIC_SPACE_START` | `0x0000_2000_0000_0000`, 128 GiB virtual reservation | D143 |
| `PHYS_MAP_BASE` | `0x0000_2080_0000_0000` (physical map) | OS 9, BOOT 3.3 |
| `CARD_TABLE_BASE` | `0x0000_3000_0000_0000` | D143 |
| Per-CPU block | 20 KiB: 4 KiB structure at `gs:0` + 16 KiB interrupt stack | OS 3.2 |
| `--dma-pool-size` / `--nt-pool-size` | 16 MiB / 32 MiB (boot heap, physically contiguous) | BOOT 12, WINDRV 6.1 |
| `RESERVE_PAGES` | 64 pages (emergency heap-exhaustion reserve) | RUNTIME 4 |
| `ARENA_BASE` / static size | `0x1000_0000` (low physical boundary) / 16 MiB | BOOT 4.1 |
| Symbol-table kinds | `0x01` symbol .. `0x09` package | COFF 3.1 |
| Aux record tags | `0x01`..`0x09` | COFF 5 |
| Section names | at most 8 characters | COFF 1 |
| Magic fields | 8 bytes, NUL padded (`"\x7FLFASL\0"`, `"\x7FLCORE\0"`) | FASL 4, SAVE-RESTORE 3.4 |
| FASL actions | opcodes `0x01`..`0x0F` | FASL 8.2 |
| Max saved image | < 4 GiB | SAVE-RESTORE 3.7 |

## Compatibility hashes

A FASL or core is rejected if any of these hashes differ from the runtime's.
`abi_hash` covers: register assignments (REGISTERS), thread-structure field
offsets, `card_shift` and the biased-R12 barrier sequence, `ARENA_BASE`
(because code embeds absolute addresses of static/immobile objects), and the
calling-convention flag semantics. `layout_hash` covers widetags, lowtags, the
header format, and NIL's placement. `feature_hash` covers the `*features*`
that change code generation. Changing any constant in the table above means
updating every document that cites it and bumping the affected hash (FASL 4).

## Scope and limitations

This specification covers the runtime and the OS layer (OS.md), all of which
is implemented in Lisp (no C or external assembler; OS.md 1.1), together with
the compiler/ABI (COMPILER, SYS-RAW, LAP), HAL, initial drivers, Windows driver
support, the CL library layering and debug information (RUNTIME), and the
implementation strategy (STRATEGY). Network protocol stacks and the filesystem
on-disk format are specified only at interface level.
Known limitations (fragmentation of immobile space, 4 GiB saved-image limit, no
generational treatment of immobile space) are listed in DECISIONS.md.
