# Memory Map

Where everything is while DJOS runs. This page only collects addresses: each is defined in the source named
beside it, which wins where they disagree (most are in `constants.lisp`). The reasons are in
[D143](decisions/storage-and-images.md#d143-canonical-heap), BOOT.md 4 and OS.md 9.

Fixed addresses come from the source. Those chosen at boot are marked *measured*: read on 2026-12-28 from a
listener disk without Quicklisp, in QEMU with 6 CPUs and 16 GiB (the default of `run-qemu.ps1`) or 2 GiB. They
move with the firmware, the memory size and the kernel's size. All numbers without a unit are hexadecimal.

## 1. Kernel virtual address space

Each PML4 slot covers 512 GiB; slots not shown are unused.

```
FFFFFF80_00000000  slot 511  ENTRY AREA, shared with every ring-3 process
  +000000   32 per-CPU blocks, 36 KiB each
  +120000   IDT (4 KiB)
  +121000   32 entry stacks, 4 KiB each
  +200000   alias of the kernel's entry text
00003000_00000000  slot 96   GC METADATA
  +00000000   card table, 1 byte per 512 bytes of heap  (256 MiB at most)
  +10000000   first-object table, 8 bytes per card      (2 GiB at most)
00002080_00000000  slot 65   PHYSICAL MAP (physical 0 up; shares slot 0's tables)
00002000_00000000  slot 64   LISP HEAP, no-execute, zeroed on first touch (128 GiB at most)
00001080_00000000  slot 33   CODE WRITE ALIAS: the slot 32 address + 512 GiB, no-execute
00001000_00000000  slot 32   IMMOBILE SPACE AND REGIONS
  +0_00000000   2 GiB code window (REL32 reach)
     +0F000000    alias of static space
     +10000000    run-time code, read-only and executable (offset = address in the DMA pool)
     +70000000    kernel text
  +0_80000000   memory regions, 4 KiB pages (D70)
  +3_00000000   single-level store segments, the upper 500 GiB (D137)
00000080_00000000  slot 1    orthogonal store mounts, when a store is mounted
00000000_00000000  slot 0    IDENTITY MAP (section 2)
  +30_00000000   the model disk, its first byte first, read-only and read on demand (320 GiB at most, D241)
```

Sources: `constants.lisp`; `kernel/kernel-cpu.lisp` (entry area); `kernel/kernel-boot.lisp` `map-lisp-heap`;
`clc-runtime/store.lisp`; `clc-runtime/model-loader.lisp`.

## 2. Low memory

Virtual and physical addresses are the same here.

| Address | Size | Contents |
|---|---|---|
| `0009F000` (measured) | 4 KiB | AP start-up trampoline: the highest free page below 1 MiB |
| `01785000` (measured) to `0F000000` | about 216 MiB | Boot heap |
| `0F000000` | 16 MiB | Static space |
| `10000000` | 640 MiB | DMA pool: buffers grow up, code grows down from the top |
| `38000000` | the rest of low RAM | The Lisp heap, on a machine without enough RAM above 4 GiB |
| `80000000` (measured) | | Framebuffer, under QEMU |
| `FEE00000` | 4 KiB | Local APIC |

Where the CPU has no 1 GiB pages (Hyper-V's processor compatibility mode), the firmware's page tables fill `04400000` to `44800000`. The heap on
low RAM then ends there, and the boot heap lies above it (D243).

### 2.1 Boot heap (measured)

| Contents | 16 GiB | 2 GiB |
|---|---|---|
| Page tables, the PML4 first | `01785000` | `01785000` |
| Card and first-object tables | after the heap, in high RAM | `01800000` |
| Collector's trace stack, 256 KiB (D227) | `017A9000` | `02E05000` |
| Thread 0's block, 32 KiB | `017E9000` | `02E45000` |
| Genesis code | after the block | after the block |
| Guard, 2 MiB, unmapped | `01A00000` | `03000000` |
| Thread 0's stack, 16 MiB | `01C00000` | `03200000` |
| The entry area's page, 2 MiB | `02C00000` | `04200000` |
| Other threads: 2 MiB guard, 4 MiB stack, 32 KiB block | from `03000000` | from `04600000` |

### 2.2 Static space

Offsets from `0F000000` (`*static-fields*` in `constants.lisp`).

| Offset | Contents |
|---|---|
| `+10` | NIL |
| `+40` | T |
| `+80` | GC state, then the generation table at `+100` |
| `+280` | Snapshot state |
| `+400` | 18 static roots |
| `+800` | Loaded-member table |
| `+D40` | Boot information block |
| `+1000` | Console block |
| `+2000` | TLS index counter and its lock |
| `+3000` | Interrupt and scheduler state |

## 3. Lisp heap

The heap is divided into 32 units of U (`generations-setup` in `kernel/kernel-boot.lisp`). The lower half of
each generation holds conses, the upper half vectors.

| Generation | Size | 16 GiB machine (measured) | 2 GiB machine (measured) |
|---|---|---|---|
| 0, the nursery | 2U | `200000000000`, 620 MiB | `200000000000`, 67.9 MiB |
| 1 | 4U | `200026C00000`, 1240 MiB | `2000043E0000`, 135.8 MiB |
| 2 | 4U | `200074400000`, 1240 MiB | `20000CBA0000`, 135.8 MiB |
| 3, the old generation | 10U | `2000C1C00000`, 3100 MiB | `200015360000`, 339.4 MiB |
| 4, the spare for a major collection | 10U | `200183800000`, 3100 MiB | `20002A6C0000`, 339.4 MiB |
| Unused | 2U | to `20026C000000` | to `200043E00000` |
| Total | 32U | 9.69 GiB at physical `140200000` | 1.06 GiB at physical `38000000` |

Generations 3 and 4 swap regions at each major collection. The heap takes about three quarters of the largest
block of RAM above 4 GiB, at most 128 GiB, if that is more than the low fallback. The GC metadata then follows
it, and the rest supplies page frames.

## 4. Ring-3 processes

Each process has a lower half of its own and shares only slot 511 with the kernel. CFFI workers use other, low
addresses (`clc-runtime/cffi-elf.lisp`).

| Address | Linux | Win32 |
|---|---|---|
| `010000000000` | | Process heap, 4 GiB |
| `100000000000` | `mmap` area, grows up | Default allocations |
| `555555554000` | Position-independent program, then `brk` | |
| `7FF000000000` | | System stubs, data page, TEB, PEB |
| `7FFFF7000000` | ELF interpreter | |
| `7FFFFFFFF000` | Top of the 8 MiB stack | |

Sources: `clc-runtime/process-memory.lisp`, `processes.lisp`, `win32.lisp`.
