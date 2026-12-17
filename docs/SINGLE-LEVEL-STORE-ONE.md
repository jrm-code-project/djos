  # DJOS Architecture Specification: The 64-Bit Persistent Single-Level Store
(SLS)

  **Document:** `docs/SINGLE-LEVEL-STORE.md` (Draft / Architectural Spec)
**Author:** V & The Boss (JRM) **Status:** Design Proposal / M-Next
**Dependencies:** `OBJECT-LAYOUT.md`, `GC.md`, `BOOT.md`, `constants.lisp`,
`kernel-tables.lisp`, `kernel-interrupts.lisp`

  ---

  ## 1. Executive Summary & Design Philosophy

  In classical computing (POSIX/Unix), physical memory and secondary storage are
treated as fundamentally distinct abstractions with separate APIs: pointers and
virtual addresses for ephemeral memory, and file descriptors, byte offsets, and
syscalls (`open`, `read`, `write`, `fsync`) for persistent storage.

  DJOS rejects this impedance mismatch. By leveraging the vast 48-bit canonical
virtual address space of modern x86-64 hardware, high-bandwidth NVMe storage,
and a generational card-marked garbage collector, DJOS implements a
**Multics/Lisp-Machine Single-Level Store (SLS)**.

### Core Invariants:
1. **Uniform Address Space:** There is no "filesystem" driver or serialization layer. The backing block storage (NVMe/VHDX partition) is mapped directly into a dedicated 128 TiB virtual window.
2. **Hardware Demand-Paging:** Pages are backed by physical RAM frames on demand via the CPU's Page Fault (`#PF`, Vector 14) trap handler.
3. **Card-Marked Dirty Tracking:** Modifications to persistent objects are caught via the existing generational write-barrier card table.
4. **Transparent Checkpointing & Resumption:** Rebooting the machine or reloading the OS does not involve "loading files"; it merely repoints page tables to the persistent backing store.

  ---

  ## 2. Virtual Address Space Mapping & Constants

  DJOS splits canonical 48-bit x86-64 address space at PML4 (Page Map Level 4)
into user and kernel halves (`+USER-PML4-ENTRIES+ = 256` = 128 TiB).

```text
+-------------------------------------------------------------------------+
| Canonical User Address Space (Lower 128 TiB)                           |
+--------------------+---------------------+------------------------------+
| 0x0000_0000_0000   | Ephemeral Heap      | Static Space (16 MiB)        |
|                    |                     | Immobile Space (256 MiB)     |
|                    |                     | Dynamic Space (RAM-backed)   |
+--------------------+---------------------+------------------------------+
| 0x0000_1000_0000   | Persistent SLS Base | 500 GB - 16 TB SLS Window    |
| (PML4 Slot 32+)    | (+SLS-BASE+)        | Direct-mapped disk LBAs      |
+--------------------+---------------------+------------------------------+
```

  ### Proposed Additions to `constants.lisp`:

```lisp
;;; Single-Level Store (SLS) Layout
(defconstant +sls-base+ #x0000100000000000
  "Virtual address base for the persistent Single-Level Store (PML4 entry 32).")

(defconstant +sls-page-shift+ 12
  "4 KiB hardware page translation shift.")
(defconstant +sls-page-bytes+ (ash 1 +sls-page-shift+)) ; 4096

(defconstant +sls-gc-page-shift+ 15
  "32 KiB GC page translation shift (+PAGE-BYTES+).")
(defconstant +sls-gc-page-bytes+ (ash 1 +sls-gc-page-shift+)) ; 32768

(defconstant +sls-magic+ #x534C532D534F4A44) ; "DJOS-SLS" in ASCII little-endian
(defconstant +sls-version+ 1)
```

  ---

  ## 3. Storage Layout & The Superblock

  The SLS block device (e.g., `E:\djos-store.vhdx` or raw GPT partition) is
partitioned into 4 KiB sectors (or 32 KiB GC pages).

  ### 3.1 Superblock (LBA 0 – LBA 7, 32 KiB) The first 32 KiB GC page of the
persistent device contains the system anchor:

  | Byte Offset | Field Name | Type | Description | |---|---|---|---| | `0x00` |
`magic` | `u64` | `+SLS-MAGIC+` (`"DJOS-SLS"`) | | `0x08` | `version` | `u32` |
Format revision (`1`) | | `0x0C` | `flags` | `u32` | State flags
(`CLEAN_SHUTDOWN`, `DIRTY_LOG`, etc.) | | `0x10` | `total_pages` | `u64` | Total
4 KiB (or 32 KiB) storage pages | | `0x18` | `generation` | `u64` |
Epoch/Checkpoint generation counter | | `0x20` | `root_descriptor` | `u64` |
Persistent Lisp root object (tagged descriptor) | | `0x28` | `symbol_table` |
`u64` | Pointer/LBA of interned persistent symbol root | | `0x30` |
`free_lba_head` | `u64` | Allocator bitmap / B-tree root for free disk blocks |
| `0x38` | `checkpoint_log` | `u64` | LBA of two-phase commit redo log | |
`0x40..0x7FFF` | `reserved` | `[u8]` | Checkpoint checksums, cryptographic
signatures, padding |

  ---

  ## 4. Hardware Demand Paging (`#PF` Architecture)

  Instead of pre-allocating RAM frames, the SLS utilizes **demand paging**.

  ### 4.1 PTE Encoding for Unmapped SLS Pages When an address in the SLS range
is referenced but not currently resident in physical RAM, its Page Table Entry
(PTE) is set with `P = 0` (Not Present).

  x86-64 architecture dictates that when bit 0 (`Present`) is 0, bits 12–62 are
completely ignored by the MMU. DJOS exploits this to encode storage coordinates
directly into the PTE:

```text
 63    62                                12 11     1  0
+----+------------------------------------+-------+---+
| NX | Storage Block LBA (51 bits)        | Flags | 0 |
+----+------------------------------------+-------+---+
                                              |
                                              +--> Bit 9: SLS_VALID
                                                   Bit 10: PINNED
```

  ### 4.2 The Page Fault Handler (`kernel-interrupts.lisp`) When user code or
the Lisp runtime touches an unmapped SLS address `VA`:

1. **CPU Action:** Traps to Interrupt Vector 14 (`#PF`), pushing an error code and loading `CR2` with `VA`.
2. **Range Check:** Handler checks if `+SLS-BASE+ <= VA < (+SLS-BASE+ + SLS_SIZE)`.
3. **PTE Inspection:** Traverse PML4 -> PDPT -> PD -> PT.
   - If `PTE.P == 0` and `PTE.SLS_VALID == 1`:
     - Extract `LBA = (PTE >> 12) & 0x7FFFFFFFFFFFF`.
4. **Frame Allocation:**
   - Pop a clean physical frame `PA` from the kernel free page frame allocator.
5. **Storage DMA:**
   - Issue an asynchronous block read (via Hyper-V VMBus synthetic SCSI or VirtIO-Block) to transfer sector `LBA` into physical address `PA`.
6. **PTE Update:**
   - Update PTE: `PA | PTE_PRESENT | PTE_USER | PTE_WRITABLE`.
   - Invalidate TLB for `VA` via `INVLPG [VA]`.
7. **Resume Execution:**
   - Execute `IRETQ`. The faulting instruction retries transparently and succeeds.

  ---

  ## 5. Persistence, Write Barriers & Checkpointing

  A single-level store must guarantee consistency across reboots or sudden power
loss without corrupting pointer graphs.

### 5.1 Utilizing the Card Table
DJOS already possesses a card-marking write barrier (`GC.md` §4.2):
- Every store to heap memory updates the card table (`addr >> CARD_SHIFT`).
- The SLS range has its own dedicated card table slice in kernel memory.
- When an object in the SLS is modified, the compiler-emitted write barrier marks the card dirty:

  ```x86-64
  ;; Write barrier on R12-biased card table
  SHR  RDI, 9
  MOV  BYTE PTR [R12 + RDI], 0   ; Dirty card
  ```

### 5.2 Two-Phase Checkpoint Commit
To ensure atomicity:
1. **Quiesce:** Pause mutator threads (or enter a short safe-point epoch).
2. **Scan Dirty Cards:** Scan the SLS card table for dirty regions.
3. **Shadow/CoW Paging:**
   - Write dirty pages out to an **intent/redo log** on the disk (or allocate new LBAs in an append-only tree).
4. **Update Superblock:**
   - Atomically overwrite the secondary superblock with the new `generation` counter and root pointer.
   - Issue an NVMe `FLUSH` / flush-cache command.
5. **Clear Cards:** Mark card table entries clean (`1`).

  ---

  ## 6. Garbage Collection in the SLS

  The SLS is divided into two logical zones:

1. **Ephemeral/Transient Heap:** (Existing Dynamic Space in RAM). Standard Cheney-copying collector runs here frequently. Short-lived cons cells, buffers, and computation frames never touch the SLS.
2. **Persistent SLS Arena:**
   - Managed as an **Immobile/Non-moving generation** (or mark-region collector).
   - Objects promoted into the SLS do not move, ensuring virtual addresses and disk offsets remain stable.
   - Inter-generational pointers from Persistent space to Ephemeral space are strictly prohibited; pointers from Ephemeral to Persistent are treated as static roots.

  ---

  ## 7. Implementation Roadmap & Next Steps

1. **Phase 1: Boot-Time Probing & Superblock Formatter**
   - Implement `djos-sls.lisp` tool to write the initial `+SLS-MAGIC+` superblock and empty root table into `E:\djos-store.vhdx`.
   - Update UEFI boot loader (`BOOT.md`) to enumerate secondary SCSI/VirtIO handles and pass the SLS block descriptor in the boot block.
2. **Phase 2: Page Table Wire-up & `#PF` Handler**
   - Populate initial PML4/PDPT entries at `+SLS-BASE+` with `P=0, SLS_VALID=1`.
   - Hook `#PF` in `kernel-interrupts.lisp` to decode `CR2` and trigger block reads.
3. **Phase 3: Synchronous Block Driver**
   - Connect the Hyper-V synthetic storage / VirtIO block driver to satisfy `#PF` frame filling.
4. **Phase 4: Checkpointing & Write-Back**
   - Implement dirty-card sweep and page flush to commit the persistent heap across VM reboots.
