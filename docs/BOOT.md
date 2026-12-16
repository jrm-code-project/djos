# Boot Sequence

This document specifies how the machine boots. There are two paths that share
phases 0-5 (sections 2-7):

- **Cold boot** (sections 1-13): build the heap from nothing and link the
  cold-load FASLs. It happens once per build, inside the cold load described
  in COLD.md, which also covers where the FASLs come from and how the finished
  system is saved.
- **Boot from a saved image** (sections 14-20): the normal path. Find the
  image on disk, validate and map it, restore the GC structures and start Lisp.
  The core format and the restore algorithm are in SAVE-RESTORE.md; this
  document gives the boot-time flow around it.

The cold-boot part goes from "machine handed control by a
boot loader" to "Lisp is running with the cold-load FASL files loaded". It
uses the object formats (OBJECT-LAYOUT.md), register assignments
(REGISTERS.md), heap/GC structures (GC.md), COFF symbol table (COFF.md) and
FASL format and linking loader (FASL.md). See README.md for the shared constants.

"Cold" means there is no running Lisp yet: no symbols, packages, layouts, or
fdefns exist, the collector has never run, and the only code is the
**boot kernel**, a small non-Lisp (assembly/C-like) program that is part of the
boot image. The goal of cold boot is to build just enough heap state for the
**cold-load FASLs** to be linked and their `.linit` actions run, after which
Lisp code (including the full loader and compiler runtime) takes over.

## 1. Overview of Phases

| Phase | Name                          | Result                                                      |
|-------|-------------------------------|-------------------------------------------------------------|
| 0     | Entry from boot loader        | 64-bit long mode, boot info captured, temporary stack       |
| 1     | Locate raw memory blocks      | sorted list of usable physical/virtual blocks               |
| 2     | Carve the address-space map   | boot-kernel data, static, immobile, dynamic spaces, card table, thread areas, stacks |
| 3     | Initialize page table and card table | GC page table zeroed (all FREE); card table filled with "dirty" |
| 4     | Bootstrap static objects      | NIL, T, unbound/no-TLS markers, trampolines, thread 0       |
| 5     | Initialize registers and thread structure | R12, R13, RSP set; allocation regions open       |
| 6     | Cold-load FASLs               | cold FASLs linked and relocated by the boot kernel's mini-loader |
| 7     | Run cold init actions         | symbols, packages, layouts, fdefns usable; Lisp loader installed |
| 8     | Hand off to Lisp              | GC enabled, remaining FASLs loaded by the Lisp loader, toplevel entered |

Failure at any phase before 8 is fatal: the boot kernel prints a diagnostic to
the boot console (serial/UEFI text output/VGA), and halts.

## 2. Phase 0: Entry

The boot loader (UEFI application, Multiboot2, or equivalent) transfers control
to the boot kernel's entry point with:

- the CPU in 64-bit long mode, paging enabled with an identity mapping of at least
  the boot image and the loader-provided structures;
- interrupts disabled (`cli`), direction flag clear;
- a pointer to a **boot information block** (memory map, kernel command line,
  location and size of the boot image and the cold-load FASL bundle, optional
  framebuffer/serial info, ACPI RSDP).

*Implemented subset* (COLD.md 6.8): the UEFI stage writes the block itself,
right after `ExitBootServices()`, at static base + 3392 (64 bytes):

| Offset | Field |
|--------|-------|
| 0 | magic `DJOSBOOT` |
| 8 | version (1) |
| 16 | address of the warm bundle staged from `\warm.bundle` (`EfiLoaderData` pages below 4 GiB) |
| 24 | its length in bytes; 0 if none was staged |
| 32 | its CRC-32 (FASL.md 11) |
| 40 | flags: bit 0, a warm bundle is present |
| 48 | physical address of the ACPI RSDP, from the UEFI configuration table (ACPI 2.0 entry, else 1.0); 0 if none |
| 56-63 | reserved |

Compiled code reads it through the raw primitive `(boot-info)`. The memory
map, command line and framebuffer are not recorded yet.

The boot kernel immediately:
1. switches to its own small static stack (16 KiB, 16-byte aligned) located in
   the boot image's `.bss` -- this is a *boot stack* and is not the Lisp control stack;
2. clears `.bss`;
3. enables SSE (`CR0.EM=0, CR0.MP=1, CR4.OSFXSR=1, CR4.OSXMMEXCPT=1`) and
   sets MXCSR to the default masked state, since compiled Lisp code uses XMM
   registers;
4. verifies CPU features required by the compiler (SSE2, `cmpxchg16b` if
   used, `popcnt`/`bmi` if the compiled code uses them) against the FASL
   `feature_hash` requirements (FASL.md 4); missing features are fatal;
5. initializes the early console for diagnostics.

## 3. Phase 1: Locating Raw Memory Blocks

### 3.1 Sources of the memory map

The boot kernel obtains the platform memory map from the boot information block:

| Boot protocol | Source                                              |
|---------------|-----------------------------------------------------|
| UEFI          | `GetMemoryMap()` output (EFI_MEMORY_DESCRIPTOR array); the map key is retained until `ExitBootServices()` is called |
| Multiboot2    | memory-map tag (type 6), entries: base, length, type |
| BIOS/other    | INT 15h E820 entries copied by the first-stage loader |

Entries are normalized into a common form:

```c
struct mem_block {
    uint64_t base;        // physical start, page-aligned (4 KiB)
    uint64_t length;      // bytes, multiple of 4 KiB
    uint32_t kind;        // USABLE, BOOT_LOADER_RECLAIMABLE, ACPI_RECLAIM,
                          // ACPI_NVS, RESERVED, MMIO, BAD
};
```

### 3.2 Normalization rules

1. Round `base` **up** and `base+length` **down** to 4 KiB for usable
   kinds (so no partial pages are claimed); for reserved kinds round the
   opposite direction (claim more as reserved).
2. Sort by `base`; merge adjacent/overlapping blocks of the same kind;
   if usable and reserved blocks overlap, the reserved kind wins.
3. Carve out of USABLE memory every region the kernel must not touch:
   - the boot kernel image and the cold-load FASL bundle (as located by the
     boot information block),
   - the boot information block itself and the memory map copy,
   - the first 1 MiB (legacy hardware areas, real-mode trampolines),
   - any region named by the kernel command line as reserved.
4. `BOOT_LOADER_RECLAIMABLE` blocks (loader data) are not usable until
   the boot kernel has finished consuming the boot information; after phase 6
   they may be added to the pool (optional).
5. UEFI only: after the final `GetMemoryMap`, call `ExitBootServices()`.
   Any allocation after this point must come from the already-normalized map,
   not from firmware.

The result is the **raw block list**: a sorted array of non-overlapping
`USABLE` blocks (`raw_blocks[]`, `raw_block_count`), stored in a statically
sized table inside the boot image (at most 128 entries; excess small blocks
are dropped smallest-first with a warning).

### 3.3 Virtual mapping of raw blocks

The kernel establishes its **virtual address layout** and builds page tables
so that all memory used by Lisp is contiguous in virtual address space even if
the physical blocks are scattered:

- A single **Lisp arena** is reserved in the virtual address space (see 4.1).
- Each chosen physical block is mapped, in order, at consecutive virtual
  addresses inside the arena using 2 MiB pages where alignment allows and 4 KiB
  pages otherwise (large pages reduce TLB pressure for the GC's linear
  scans). Gaps between physical blocks are invisible to Lisp.
- Memory is mapped read/write, no-execute, except the immobile space's code
  area (read/write/execute at first; may be tightened to RX after loading,
  FASL.md 7.4 step 5).
- The mapping is **write-back cacheable**; the card table and thread
  structures live in ordinary RAM (no special attributes).
- The kernel also builds the **physmap** (OS.md 9, D33): every raw block and
  every other RAM range is mapped linearly at `PHYS_MAP_BASE`
  (`0x0000_2000_0000_0000`). The loader's identity map is dropped when
  the kernel's tables are loaded into CR3 (only the first 1 MiB and the UEFI
  runtime-services regions stay identity-mapped); after that, physical != virtual
  and non-arena memory (boot heap, DMA pool, thread areas) is addressed via
  the physmap. `ARENA_BASE` therefore no longer collides with physical RAM.
- If the platform provides an MMU-less or identity-mapped-only environment, the
  arena is the largest raw block (or a set of blocks used as separate spaces,
  see 4.4), and GC page-table indexes are computed per space.

## 4. Phase 2: Carving the Address-Space Map

### 4.1 Arena layout

Let `total_usable` be the sum of the raw block lengths. The kernel chooses sizes:

| Region                  | Size                                                      |
|-------------------------|-----------------------------------------------------------|
| Boot-kernel tables      | fixed (page table + card table + structures; see below)   |
| Static space            | `--static-size` or default 16 MiB (NIL, T, early symbols, trampolines, cold `.ldata`/`.lrodata`) |
| Immobile space          | `--immobile-size` or default 256 MiB (all code, symbols, fdefns, layouts); static + immobile must be < 2 GiB so 32-bit relative/absolute references work (OBJECT-LAYOUT.md 12, FASL.md 6) |
| Thread areas            | per thread: control stack, binding stack, alien stack, TLS area, thread structure; allocated outside the arena (section 7) |
| **Dynamic space**       | all remaining usable memory, rounded down to a multiple of `PAGE_BYTES` (32 KiB), or `--dynamic-space-size` if given and available |

The boot-kernel tables (page table, card table, thread areas) are *not* arena
rows: they come from the boot heap (7.1) outside the arena.

Virtual layout, increasing addresses, inside one contiguous arena whose base
`A = ARENA_BASE` (default `0x1000_0000`, a low address so static and immobile
objects are reachable by 32-bit ADDR32/REL32; GC.md 2.1). `A` need only be
`PAGE_BYTES`-aligned (the card index is `addr >> card_shift` with the bias
folded into R12, GC.md 4.2):

```
A + 0                : static space
A + static_size      : immobile space
A + ...              : dynamic space  (page-aligned to PAGE_BYTES)
```

Thread areas and the boot-kernel tables are allocated from the **boot
heap** (7.1) outside the arena so that the GC never sees them as objects.
Static and immobile spaces precede dynamic space and lie below 2 GiB, so
32-bit absolute addressing of static objects works (ADDR32 relocations,
FASL.md 6).

### 4.2 Sizing the structures

```
arena_pages        = arena_bytes / PAGE_BYTES          ; page table covers the WHOLE arena
arena_bytes        = static_size + immobile_size + dynamic_space_bytes
card_count         = arena_bytes / CARD_BYTES          ; exact: one byte per card
card_table_bytes   = card_count                        ; GC.md 4.2
card_shift         = log2(CARD_BYTES)                  ; 9 for 512-byte cards
card_bias          = A >> card_shift
page_table_bytes   = arena_pages * sizeof(struct page) ; GC.md 2.2
```

Example: 8 GiB dynamic + 256 MiB immobile + 16 MiB static = about 8.27 GiB ->
`card_count ~= 16.9 M` (about 16.1 MiB table); no power-of-two rounding and no
masking.

The card table, page table, and boot-time bookkeeping come from the first raw
blocks via the **boot heap allocator** (7.1), a trivial bump allocator over
raw blocks that is never freed.

### 4.3 Reserved GC pages

- The page-table entries for the static space are created in phase 3
  and marked `PSEUDO_STATIC` (gen `0xFF`); immobile-space entries are marked
  `IMMOBILE` (gen `0xFD`, GC.md 2.2).
- Dynamic space pages start `FREE` with generation 0 on first use (GC.md 2.2).
- A guard page (unmapped) separates each stack from adjacent memory (section 7).

### 4.4 Discontiguous fallback

If the platform cannot provide a single contiguous virtual arena, each raw
block becomes a separate **segment** of dynamic space with its own page-table
range, and the card table is indexed by `(addr - A_i) >> card_shift` through
a per-segment base; this complicates the barrier (R12 is no longer a single
base) and is not supported by the default code generator. Cold boot treats the
discontiguous case as fatal unless the boot image was built with segmented-heap
support.

## 5. Phase 3: Initializing the Page Table and Card Table

### 5.1 Page table

1. Zero the page-table array: every entry has `bytes_used = 0`, `gen = 0`,
   `type = FREE`, `flags = 0` (GC.md 2.2).
2. Mark pages overlapping static space with `gen = PSEUDO_STATIC` (0xFF) and
   immobile space with `gen = IMMOBILE` (0xFD) as they are populated
   (phase 6/4); until then those spaces are empty and their entries are `FREE`.
3. Dynamic-space free-page search starts at page 0; the first-fit cursor is
   reset.
4. Initialize generation bookkeeping (GC.md 5.2): every generation 0..5 has
   `bytes_allocated = 0`, `num_gc = 0`, and the default triggers and policies
   from GC.md 12 (`bytes_consed_between_gcs` computed from `dynamic_space_bytes`).

### 5.2 Card table

1. The card table is `card_table_bytes` of zero-initialized memory from the
   boot heap. Because **`0` means dirty** (GC.md 4.2), a freshly zeroed table
   already marks every card dirty, which is the required initial
   state: nothing about the contents of loaded static data is known, so the
   first collection must treat all of it as possibly containing young pointers.
2. Compute `R12 = card_table_base - card_bias` (`card_bias = A >> card_shift`)
   and store it in the boot kernel's `card_table_r12` variable. This is the
   value loaded into **R12** for the lifetime of the system (REGISTERS.md 1,
   12). The barrier is `R12 + (addr >> card_shift)` (GC.md 4.3), so no mask is
   needed and R12 is *not* the table's address.
3. Store `card_shift` and `card_bias` in the runtime's constants block (the
   shift is baked into compiled code as an immediate; both are in the FASL
   header's `abi_hash` input, FASL.md 4, so FASLs compiled for different
   card geometry are rejected).
4. Optionally pre-clean cards for pages known to hold no pointers (free dynamic
   pages): not required, since dirty cards on free pages are ignored by the
   collector (GC.md 4.4 item 4) and are reset when the page is allocated.

### 5.3 Verifying alignment

Assert: `A % PAGE_BYTES == 0`; `A + static_size + immobile_size <= 2 GiB`;
`card_count * CARD_BYTES == arena_bytes`; `card_table_base` is 16-byte aligned
(cache-line aligned preferred). Any failure is fatal.

## 6. Phase 4: Bootstrapping Static Objects

Before the first FASL can be linked, a handful of objects must exist because
every relocation and compiled constant assumes them. The boot kernel builds
them by hand (no Lisp, no allocator) at fixed offsets in static space, so
their addresses are link-time constants known to the compiler
(addresses are referenced as ADDR32/REL32 immediates).

| Object / datum                   | Notes                                              |
|----------------------------------|----------------------------------------------------|
| **NIL**                          | static; descriptor has the list lowtag `0111`; car and cdr contain NIL; also symbol-shaped (OBJECT-LAYOUT.md 5, 7). NIL's symbol `name` slot is filled later (phase 7) when strings can be created, but the slot is pre-set to a static `"NIL"` string object |
| **T**                            | static symbol; `value` slot = T; flagged constant, special |
| **Markers**                      | `unbound-marker`, `no-tls-value`, `FORWARD_CONS_MARKER`, filler header patterns -- immediates, no storage |
| **Undefined-function trampoline**| a small code stub (in the boot kernel's code, ADDR32-addressable) whose address is the default `raw-addr` of every new fdefn; it signals "undefined function" (initially: a fatal boot error until the condition system exists) |
| **Closure trampoline / error traps** | the INT3/UD2-style trap handlers (REGISTERS.md 8) and the argument-count error entry |
| **Static strings**               | `"NIL"`, `"T"`, `"COMMON-LISP"`, `"KEYWORD"`, `"COMMON-LISP-USER"`: needed to name the first symbols and packages; emitted in static space with correct headers |
| **Initial package table**        | a static simple-vector of `PKG_COUNT` slots (initially empty); packages are created by cold-init actions (phase 7) |
| **Layout bootstrap**             | static layout objects for `layout`, `structure-object`, `instance`, `t`, and `function` themselves (the layout of a layout is itself, a circular reference resolved by static relocation in the boot image) |
| **fdefn for the cold loader**    | none: cold-load actions are executed natively, not through fdefns |
| **The boot symbol/layout index** | a table (name -> static address) for the symbols above, used by the mini-loader to resolve undefined COFF symbols (6.3) |

All of these have normal object headers, so the GC (and verification) can
parse static space as a sequence of objects (GC.md 7). Static space is
registered as `PSEUDO_STATIC` pages in the page table (5.1 item 2).

## 7. Phase 5: Initial Thread, Stacks, and Registers

### 7.1 Boot heap

A bump allocator over the raw block list, **outside** the Lisp arena, used for
tables that are never freed: the page table, card table, thread structures,
stacks, the cold-load staging copy of the FASL bundle (if the boot loader's copy
is in reclaimable memory), and the mini-loader's symbol index. It never calls
the GC and is not scanned (except thread areas, via section 7.3).

### 7.2 Thread 0 structure

Allocate and zero a **thread structure** for the boot thread (the same layout
every thread uses). Field offsets are defined in THREADS.md 3. Contents (see REGISTERS.md 2 and GC.md 3, 9):

| Field                                  | Initial value                       |
|----------------------------------------|-------------------------------------|
| Allocation regions (boxed, unboxed, cons): `free`, `end`, `start` | all 0 (empty; first allocation takes the slow path) |
| Pseudo-atomic flags                    | cleared                             |
| Binding-stack pointer                  | base of the binding stack           |
| Control-stack bounds                   | `[stack_low, stack_high)` and guard page addresses |
| Alien-stack pointer                    | base of alien stack                 |
| Catch-block / unwind-protect chain heads | NIL                               |
| TLS area                               | all words set to `no-tls-value` (not zero!) so unbound-in-thread reads fall through to the global value (OBJECT-LAYOUT.md 7) |
| `thread_id`, `state`                   | 0, RUNNING                          |
| GC bookkeeping (stop-request flag, saved context pointer) | cleared  |

### 7.3 Stacks

For thread 0 allocate, from the boot heap with guard pages around each:

| Stack          | Default size | Notes                                              |
|----------------|--------------|----------------------------------------------------|
| Control stack | 16 MiB for thread 0, 4 MiB otherwise | grows downward; scanned conservatively by the GC (GC.md 6.2) from the saved RSP to `stack_high` |
| Binding stack  | 1 MiB        | grows upward; precisely scanned as (value, TLS-index) pairs |
| Alien stack    | 1 MiB        | foreign-call temporaries                           |

Guard pages are mapped no-access; a fault in one signals a stack-exhaustion
condition (fatal during cold boot).

### 7.4 Register initialization

Immediately before running any Lisp-convention code, the boot kernel sets:

| Register | Value                                                        |
|----------|--------------------------------------------------------------|
| RSP      | `control_stack_high` (16-byte aligned); then push a sentinel return address (a stub that halts with "return from toplevel") |
| RBP      | 0 (terminates frame-pointer chains for the backtrace/GC walker) |
| R12      | `card_table_r12` = `card_table_base - card_bias` (5.2)       |
| R13      | address of thread 0's structure                              |
| RAX, RCX, RDX, RDI, RSI, RBX, R8-R11, R14, R15 | 0 (fixnum 0, a valid descriptor, so conservative scanning is harmless) |
| Flags    | DF clear; CF clear                                           |

From here on R12 and R13 are never modified (REGISTERS.md 12).

### 7.5 Allocation and GC state

- Allocation uses the normal slow path (GC.md 3.1) from the first allocation;
  the first region is carved from dynamic-space page 0.
- **GC is disabled** (`gc_inhibit` flag in the thread structure/global state)
  throughout phases 6-7: the cold-load FASLs are linked by native code that
  holds raw (untracked) pointers in C-like locals, and the symbol/package
  tables are not yet roots-registered. The dynamic space is sized so the cold
  set cannot exhaust it (cold-load memory use is checked against an
  `ABORT_IF_BELOW` reserve; low memory is fatal).
- The write barrier is **active from the first store** (R12 is valid), but
  since the card table is entirely dirty, the barrier's effect on state is
  nil until the first GC.

## 8. Phase 6: Loading the Cold-Load FASLs

### 8.1 What the cold set is

The **cold-load FASL set** is the minimal ordered list of FASLs needed to bring
up the full loader and the runtime above the kernel: the object system
primitives, the package system, `intern`/`find-symbol`, the reader/printer
essentials, the Lisp-side FASL loader, condition-system core, GC interface,
and the function that parses `.linit` actions. They are compiled by a
cross-compiler (or the previous generation of the system) as normal FASL files
(FASL.md) with these constraints:

- code, symbols, fdefns and layouts always go to immobile space and never
  move (FASL.md 7.2); `PSEUDO-STATIC` set for their data, which then goes to
  static space (FASL.md 4);
- no `.linit` action requires a Lisp feature defined later in the cold
  set than the FASL containing it (the set is topologically ordered at build
  time, enforced by the build tool);
- they reference only symbols, layouts, and fdefns defined by earlier
  members or by the static objects of phase 4.

The set is delivered as a single **bundle** (FASL.md 11): the boot loader loads
it into memory alongside the boot kernel, and the boot information block gives
its address and length. Members are frames `LFB1 | length | index | crc32`
followed by a COFF image.

### 8.2 The mini-loader

The boot kernel contains a small native implementation of the FASL linking
loader (FASL.md 7), restricted to what cold FASLs need. It is intentionally
simpler than the Lisp loader:

| Capability                    | Mini-loader behavior                                   |
|-------------------------------|--------------------------------------------------------|
| COFF parsing                  | headers, sections, symbols, aux records, string table; checks `.lfasl` header (magic, version, `feature_hash`, `layout_hash`, `abi_hash`, `section_digest`) |
| Section placement             | `.lsym`, `.lfdefn`, `.llayout`, `.ltext` into immobile space and `.ldata`/`.lrodata` into static space; bump allocation inside those spaces; 16-byte alignment; registers pages in the page table as `IMMOBILE` / `PSEUDO_STATIC` respectively |
| Symbol table                  | native hash table keyed by `(kind, name)`; seeded from phase 4's boot symbol index |
| Undefined symbols             | resolved from the table; a missing fdefn or symbol is *created in place* (static `.lsym`/`.lfdefn` object, fdefn default trampoline); other undefined kinds are fatal |
| Relocations                   | `ADDR64` (with lowtag check), `ADDR32`, `ADDR32NB`, `REL32` with range checks (FASL.md 7.4) |
| GC metadata                   | records `.lroots` and `.lgcmap` locations for the future collector; builds the address index (COFF.md 8.1) lazily (sorted by address after the last member) |
| `.linit` actions              | **not executed here**; the mini-loader only validates and records the action streams, deferring execution to phase 7 |
| Redefinition/merge rules      | symbols and layouts defined in more than one cold FASL are errors (cold set must define each once) |

### 8.3 Placement procedure per member

For each bundle member in index order:

1. **Validate the frame** (magic `LFB1`, CRC-32, index continuity) and the COFF
   header/`.lfasl` header; reject incompatible members (fatal).
2. **Allocate space** in the destination spaces for each section, in this order:
   `.lsym`, `.lfdefn`, `.llayout`, `.ldata`/`.lrodata`, `.ltext`. Bump the
   space's free pointer by the 16-byte-aligned section size; check against
   the space limit.
3. **Copy** raw section data to the destination (relocations are applied
   after copy). Zero-fill any `SizeOfRawData < VirtualSize` tail.
4. **Define symbols**: for each defined symbol, compute `address = dest(section) + value`;
   insert `(kind, name) -> address` into the native symbol table; for kind
   `0x01`, also verify the symbol object's header/name binding (COFF.md 8.3).
5. **Resolve undefined symbols** as in 8.2, creating missing symbols/fdefns in
   static/immobile space (initialized per OBJECT-LAYOUT.md 7 and 9.4:
   unbound `value`, empty `info`, fdefn `raw-addr` = undefined-function
   trampoline).
6. **Apply relocations** section by section in the order given in FASL.md 7.4.
7. **Write fillers** over alignment gaps so the spaces remain walkable, and set
   page-table entries for pages touched (`bytes_used`, `type`, `gen =
   PSEUDO_STATIC` for static pages or `IMMOBILE` for immobile pages,
   `scan_start_offset`).
8. **Record** the member's `.linit` stream and `.lroots`/`.lgcmap` extents in a
   member table (boot heap).
9. **Make code executable**: set the immobile code pages RX (or defer to the
   end of phase 6 to batch).

Because the cards are all dirty (5.2), no card marking is needed during loading.

### 8.4 End of phase 6 invariants

- All cold members are placed; every symbol (defined or created-on-demand) has
  an address; no unresolved relocations remain.
- Static and immobile spaces are walkable as whole objects, with fillers.
- No object in dynamic space exists yet except boot allocations (typically
  none), so there are no old-to-young references to track.
- The member table lists each member's `.linit` actions in load order.

## 9. Phase 7: Running the Cold Init Actions

### 9.1 Bootstrapping the action interpreter

`.linit` actions (FASL.md 8) are executed in bundle order, then member order.
Early actions must run *before* the Lisp-level machinery they ultimately
install exists, so the boot kernel contains a **native action executor** for
the minimal opcode subset:

| Opcode | Native support in phase 7                                                |
|--------|--------------------------------------------------------------------------|
| `DEFINE-FUNCTION` (0x01) | store function into fdefn: set `function` slot and `raw-addr` (entry address of the simple-fun, or the closure trampoline) |
| `SET-SYMBOL-VALUE` (0x02) | store into the symbol's `value` slot (with card marking, harmless here) |
| `SET-SYMBOL-FUNCTION-PLIST` (0x03) / `DEFINE-MACRO` (0x04) | store into the symbol's `info` structure |
| `DEFINE-LAYOUT` (0x05)   | register the layout in the layout table (compatibility check trivially true in cold boot) |
| `PROVIDE-PACKAGE` (0x08) / `IMPORT-EXPORT` (0x09) | **early package code**: a native, minimal implementation that builds package objects, the symbol-name hash tables and the initial `COMMON-LISP`, `KEYWORD`, and `COMMON-LISP-USER` packages from the static strings of phase 4; every symbol created by phases 4 and 6 is interned into its home package here (the *deferred interning* step: the symbols already exist in static space, this action just links them to their package's tables) |
| `SET-CAR`/`SET-SLOT` (0x0A) | patch the slot; mark its card (always dirty at this stage) |
| `CALL-THUNK` (0x07)      | **calls compiled Lisp code** using the REGISTERS.md convention (RAX = function, RCX = 0 as fixnum nargs, no args) |

The first `CALL-THUNK` action marks the transition from "kernel only" to
"Lisp code running". The thunks of the earliest members install the real
(Lisp-level) implementations of `intern`, package operations, and the FASL
action interpreter itself; afterwards the executor delegates remaining actions
to the Lisp interpreter by calling its entry through its fdefn, except that
actions of members already executed natively are never rerun.

### 9.2 Ordering rule

All `.linit` actions of member *k* complete before any action of member *k+1*
begins. Within a member, actions run in order. A fatal error (unhandled
condition) in cold init aborts the boot with a message including member
index/name and action index, since no debugger exists yet.

### 9.3 Fixing up early symbols

Symbols created natively in phases 4-6 may lack package/hash information. After
the early package code is running (9.1) the boot code performs a sweep over
the boot symbol index and over every kind-`0x01` symbol recorded in the member
table:

1. set the symbol's `package` slot (OBJECT-LAYOUT.md 7) from its linking name's
   package prefix;
2. compute and store the symbol-name hash;
3. insert into the package's table; mark exported/external per the
   NAME-EXTENSION flags (COFF.md 5.4);
4. assign TLS indexes to symbols with the SPECIAL flag and a non-zero
   `tls_index`, writing the index into the symbol header's high 32 bits and
   initializing that TLS slot of thread 0 to `no-tls-value`.

### 9.4 Layout and class bootstrap

Layout objects (kind `0x06`) are registered; the circular
`layout -> layout` self-reference and inheritance links (`parent_ref`, COFF.md
5.5) are validated against `slot_count` and bitmaps; any inconsistency is fatal
(this is the same check the GC's scavenger relies on).

## 10. Phase 8: Handing Off to Lisp

When the last cold `.linit` action has run:

1. **Register GC roots.** Install the member table's `.lroots` extents,
   `.lgcmap` data, and the sorted address index (COFF.md 8.1) into the GC.
   Register static and immobile spaces and thread 0's stacks, binding stack,
   TLS area and saved context as roots (GC.md 6.1 step 3).
2. **Verify the heap** (GC.md 10) once, in debug boots, before enabling GC.
3. **Enable GC**: clear `gc_inhibit`. Cards are still all dirty; the first
   collection scavenges all static/immobile data and cleans cards (GC.md 4.4).
   (An optional "initial full GC" here establishes a clean baseline, then
   cards are mostly clean and later minor GCs are cheap.)
4. **Release boot memory**: boot-loader-reclaimable blocks (3.2 item 4) and the
   staging copy of the cold bundle may be added to the free dynamic pool.
5. **Install the full loader**: the Lisp-level FASL loader (installed by the
   cold set) loads the remaining system FASLs (the "warm" set: compiler,
   CLOS, streams, pathnames, REPL support) with normal merge/redefinition
   semantics (FASL.md 7.3); these go to dynamic space (or immobile for code
   per their header flags).
6. **Start the toplevel**: call the initial function named in the boot
   configuration (conventionally `SYSTEM::TOPLEVEL-INIT`) with the parsed
   command line, via a normal full call (REGISTERS.md 4). If it returns,
   the system halts or reboots as configured.

## 11. Error Handling During Cold Boot

No Lisp condition system exists until late in phase 7, so errors are handled
by the boot kernel's native fatal-error routine:

| Condition                                        | Action                                  |
|--------------------------------------------------|-----------------------------------------|
| No usable memory / fewer than the minimum blocks | print memory map, halt                  |
| Static/immobile/dynamic sizes do not fit         | print requested vs available, halt      |
| Bad bundle frame, CRC, COFF, header hash         | print member index and reason, halt     |
| Undefined non-weak symbol, relocation overflow   | print symbol name/kind/section, halt    |
| Layout/bitmap inconsistency (9.4)                | print layout name, halt                 |
| Fault (page fault, #UD, #GP, stack guard)        | trap handler prints registers, RIP, and the code component/function from the address index if available; halt |
| Error inside cold init action                    | print member/action index, halt         |

The fatal routine uses only the boot console and the boot stack, never the heap
or Lisp, and disables interrupts before halting (`cli; hlt` loop).

## 12. Boot Parameters

Taken from the command line in the boot information block (defaults in brackets):

| Parameter                 | Meaning                                              |
|---------------------------|------------------------------------------------------|
| `--dynamic-space-size N`  | dynamic space bytes [all remaining usable memory]    |
| `--static-size N`         | static space bytes [16 MiB]                          |
| `--immobile-size N`       | immobile space bytes [256 MiB]                       |
| `--control-stack-size N` | thread control stack [4 MiB; thread 0 defaults to 16 MiB] |
| `--card-bytes N`          | write-barrier card size [512]; fixed at build time unless the compiler agrees (abi hash) |
| `--dma-pool-size N`       | unmovable, physically contiguous DMA pool (boot heap, outside the arena) for device buffers (OS.md 10.2) [16 MiB] |
| `--nt-drivers`            | enable Windows driver support (WINDRV.md 11) [off]   |
| `--nt-image-size N`       | foreign region for NT driver images [64 MiB]         |
| `--nt-pool-size N`        | NT driver pool in static space [32 MiB]              |
| `--no-large-pages`        | use 4 KiB pages only                                 |
| `--debug-boot`            | verbose boot log, heap verification (GC.md 10) before enabling GC |
| `--toplevel FORM`         | initial function [`SYSTEM::TOPLEVEL-INIT`]           |

## 13. Summary Checklist

1. Entry: long mode, boot stack, SSE enabled, console.
2. Memory map normalized into the raw block list; kernel/FASL/boot info carved out.
3. Contiguous Lisp arena mapped over the raw blocks; sizes chosen; arena base aligned to `card_count * CARD_BYTES`.
4. Page table zeroed (all FREE); card table zeroed (all dirty); R12 value fixed.
5. Static objects built by hand: NIL, T, markers, trampolines, strings, package table, bootstrap layouts.
6. Thread 0 structure, stacks, guard pages; registers set (R12, R13, RSP, RBP); GC inhibited.
7. Cold FASL bundle validated, placed, resolved, relocated by the mini-loader; GC metadata recorded.
8. Cold init actions executed natively until Lisp code can take over; symbols interned into packages; TLS indexes assigned.
9. GC roots registered, GC enabled, warm FASLs loaded by the Lisp loader, toplevel entered.

## 14. Booting from a Saved Image: Overview

An image is produced by the last stage of the cold load (COLD.md 9) and is
laid out as in SAVE-RESTORE.md 3. A normal boot never links FASLs or runs
`.linit` actions: the heap already contains their effects.

| Step | Name | Result |
|------|------|--------|
| R0 | Entry | phase 0 (section 2) |
| R1 | Memory | phases 1-2 (sections 3-4), but the arena base and sizes come from the image |
| R2 | Locate image | a valid slot on a block device is chosen (section 15) |
| R3 | Validate | slot header and core header checked (section 16) |
| R4 | Load and map | sections read into the arena, relocated by delta if the base differs (section 17) |
| R5 | Restore GC state | page table, card table, free lists rebuilt from the image (section 18) |
| R6 | Thread 0 and registers | phase 5 (section 7) with the saved static roots |
| R7 | Foreign linkage and startup | `startup_function` runs, GC enabled, toplevel called (section 19) |

### 14.1 Cold or image?

The boot kernel decides before phase 1:

1. `--cold` given: cold boot (COLD.md 6.2).
2. Otherwise scan block devices for slots (section 15). A valid slot found:
   image boot. None found: fall through to cold boot (COLD.md 6.2); if no cold
   bundles are present either, print `DJOS: no image and no cold bundle` and halt.
3. `--core PATH` or `--slot N` overrides the scan.

### 14.2 Image storage

The image lives in a raw GPT partition of type `DJOS-IMAGE` (COLD.md 9.2), not
in a file: reading needs only the block driver of the boot environment. Before
`ExitBootServices()` the UEFI stage reads it through `EFI_BLOCK_IO_PROTOCOL`
into the stage area; afterwards the virtio-blk or NVMe driver is used
(DRIVERS.md 9-10). The slot starts with the 4096-byte `slot_header`
(COLD.md 9.2).

## 15. Locating the Image

1. The UEFI stage enumerates `EFI_BLOCK_IO_PROTOCOL` handles, parses GPT headers
   and collects partitions whose type GUID is `DJOS-IMAGE`.
2. For each, it reads the 4096-byte `slot_header` and keeps slots with magic
   `DJOSIMG\0`, supported `version` and `VALID` set.
3. It picks the slot with the largest `sequence`. Ties are an error. A slot
   with `PENDING-TRIAL` set is chosen only if the other slot's trial count is
   exhausted (section 20).
4. The ESP copy of the boot kernel (`BOOTX64.EFI`) is a small stub: it does this
   scan, reads the core into memory and jumps to the runtime in the core's
   `.ltext` (executable core, SAVE-RESTORE.md 3.9) or runs its own
   runtime with the core as data (separate-runtime core, SAVE-RESTORE.md 4.1).

## 16. Validation

Before any mapping (SAVE-RESTORE.md 6):

1. `image_crc32` of the slot header equals the CRC of `image_length` bytes read.
2. PE/COFF headers and section table are sane; `core_header` magic, version,
   `build_id` (equals the slot's) and `feature_hash`/`layout_hash`/`abi_hash`
   match the runtime's compiled-in values.
3. Section sizes fit the arena the kernel can build (`--dynamic-space-size`
   defaults to the saved value, BOOT.md 12).
4. Any failure: mark the slot unusable in memory, try the other slot, else halt
   with the check that failed (section 20).

## 17. Loading and Mapping

1. Phases 1-2 run exactly as for cold boot, except that static, immobile and
   dynamic sizes are taken from the `core_header`, and the preferred arena base
   is the saved one (SAVE-RESTORE.md 4.3).
2. Each section is copied from the stage area (or read directly) to its
   place in the arena: `.ltext .lsym .lfdefn .llayout .ldata .ldyn` (read-only
   and executable attributes as in the section flags).
3. If the arena base equals the saved base, no relocation is needed. Otherwise
   every pointer listed in `.lptrs` and every `.reloc` entry is adjusted by
   `delta = new_base - saved_base` (SAVE-RESTORE.md 4.4-4.5). The `.ldyn`
   pointers are relocated by the same delta, since the dynamic space is
   contiguous.
4. The stage area is released once all sections are mapped.

## 18. Restoring GC Structures

1. `.lpages` is copied into the page table (the saved 16-byte `saved_page`
   records, SAVE-RESTORE.md 3.6); pages beyond the image are FREE.
2. The card table is zeroed to **clean** for pages holding only generation 5
   objects whose targets are also pinned/old; every other card is marked
   dirty. The simple safe default is all dirty, which costs one extra
   scan at the first collection (BOOT.md 5.2 and GC.md 4).
3. The saved `.lgcmap` extents are loaded into the boot heap's lookup tables.
4. Saved objects are in generation 5 (pseudo-static). They are never moved,
   and `.lroots` cards give the roots from them to younger data.
5. `R12`, allocation regions and the GC trigger are set as in section 7.5 with
   the free space counted from the end of `.ldyn`.

## 19. Starting Lisp

1. Static roots (symbol table, package list, `*startup-function*`,
   `*toplevel-function*`) come from the saved static space.
2. Foreign linkage: resolve the runtime entry points the image references
   (SAVE-RESTORE.md 4.7), patch the linkage table.
3. Thread 0 is initialized (section 7.2); its TLS is empty, so global values
   apply. The lisp thread object saved in the image is discarded.
4. GC is enabled; `--debug-boot` verifies the heap first (GC.md 10).
5. The runtime calls `startup_function` (`SYSTEM::RESTORE-STARTUP`: reinitialize
   streams, devices, command line, `*init-hooks*`; SAVE-RESTORE.md 4.8), then
   `toplevel_function` (`SYSTEM::TOPLEVEL-INIT`), usually the REPL.
6. A line `DJOS: boot ok build <build-id>` is printed on the console; the
   smoke test of COLD.md 9.4 checks it.

### 19.1 Cold versus image boot

| Aspect | Cold boot | Image boot |
|--------|-----------|------------|
| Static objects | built by hand (section 6) | loaded from image |
| Packages and symbols | created by cold init | already present |
| FASL linking | mini-loader | none |
| GC state | empty | from `.lpages` |
| Time | seconds | dominated by reading the image |
| Determinism | same inputs give same image | same image gives same state, apart from hardware and command line |

## 20. Image Boot Errors, Parameters and Update

| Error | Action |
|-------|--------|
| no `DJOS-IMAGE` slot | cold boot if bundles exist, else halt |
| slot header or CRC invalid | try the other slot, else halt naming the slot |
| hash mismatch with runtime | halt, "image built by incompatible runtime" |
| arena too small | halt with required and available sizes |
| relocation entry out of range | halt, print index |
| startup function signals | print the condition, enter the debugger-lite on the console |

Additional boot parameters:

| Parameter | Meaning |
|-----------|---------|
| `--cold` | ignore any image, cold boot |
| `--core PATH` / `--slot N` | choose the image explicitly |
| `--no-relocate` | fail rather than relocate if the preferred base is unavailable |
| `--after-save halt\|reboot` | used with the save function (COLD.md 9.3) |

**A/B update and trial boot.** The new image is written to the inactive slot
(COLD.md 9.2). When `--trial N` is set, the new slot is flagged `PENDING-TRIAL`
with a counter. The startup function clears the flag once the system is up
(after the smoke test). If the system halts or resets N times with the flag
still set, section 15 step 3 falls back to the previous slot.

**Checklist (image boot).**
1. Entry and memory phases as for cold boot.
2. Choose the highest valid slot.
3. Validate CRC, headers and hashes.
4. Map sections, relocating by delta if needed.
5. Restore page table, card table, GC extents.
6. Initialize thread 0; resolve foreign linkage.
7. Enable GC; run startup function, then toplevel.
