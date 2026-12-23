# Saving and Restoring a Lisp Image (PE/COFF Core Files)

This document specifies how a running Lisp image is **dumped** (saved) as a
standalone PE/COFF executable file (a *core image*), and how the system is
**restored** (reloaded) from that file. It builds on:

- OBJECT-LAYOUT.md: object formats, forwarding markers;
- REGISTERS.md: R12 = biased card-table base, R13 = thread base, calling convention;
- GC.md: pages, generations, cards, pinning, full collection;
- COFF.md: unified symbol table, Lisp sections, aux records;
- FASL.md: loader; section 12 introduces the PRE-RELOCATED "core" idea made
  precise here;
- BOOT.md: cold boot. Restore is a *warm* variant of that sequence.

## 1. Goals and Non-Goals

Goals:
- One self-contained file holds the full heap state (code, symbols, packages,
  data, layouts) so startup is a map-and-relocate, not a load of many FASLs.
- The file is a valid PE32+ image (`dumpbin`, debuggers, and the boot loader can
  read it) and, when the boot loader supports it, directly executable
  (UEFI application or boot-loader payload).
- The image can be mapped at its preferred base address with **zero
  relocation work**, or at any other base with a standard PE base-relocation
  pass (ASLR) plus Lisp-specific fixups.
- Saving is deterministic enough to be reproducible when inputs are equal.

Non-goals: saving live stacks or OS resources (open files, sockets, threads
in progress). A saved image resumes from a *function call*, not from an
arbitrary machine state (section 3.5).

## 2. Terminology

| Term | Meaning |
|------|---------|
| **Core / image file** | the PE/COFF file produced by save |
| **Saved spaces** | static, immobile and dynamic spaces as written to the file |
| **Preferred base** | the arena base address `A` recorded in the file (BOOT.md 4.1) |
| **Restore** | mapping the file and bringing Lisp to the point of calling the saved startup function |
| **Save function** | the Lisp function (`save-lisp-and-die`) that creates the file |

## 3. Saving an Image

### 3.1 Entry and preconditions

`(save-lisp-and-die path &key toplevel executable compress purify
runtime-options)`:

1. Runs `*save-hooks*` (user cleanup: close streams, drop caches).
2. Requires that **exactly one Lisp thread** is running (the caller); other
   threads must have been terminated or joined by the hooks (else error).
3. Finalizers are run/discarded per policy; weak tables are cleaned by the GC
   in step 3.2.
4. Foreign state is *detached*: alien (foreign) pointers/SAPs stored in the
   heap are recorded and invalidated (section 3.7).
5. Disables interrupts and takes the world lock; this call never returns.

### 3.2 Pre-dump collection ("purify and compact")

Perform a **full collection** with all generations condemned and *no
conservative pinning*:

- The control stack of the saving thread is treated precisely using frame
  maps where available; otherwise the save function runs from a trampoline that
  first resets to a known-shallow state: all live data is reachable from
  roots (static symbols, `.lroots`, package table, thread-0 globals) because
  save re-enters via the startup function (3.5), so **nothing on the stack
  needs to survive**. The collection therefore uses *no stack roots* other
  than the arguments of the save function (copied into static roots first).
- Objects are copied into the target generation **5** (the oldest normal
  generation, GC.md 5.1) in *a canonical order*:
  1. static-space objects (kept in place; never swept),
  2. immobile space (kept in place; unreachable immobile objects are swept to
     fillers by the full GC, GC.md 6.9, and the saved immobile section is
     written verbatim, holes included),
  3. everything else, copied into the new gen-5 dynamic region in
     **depth-first, root-table order** (the order roots appear in `.lroots`
     and the package table), yielding better locality than Cheney's order.
- Weak pointers/tables/finalizer tables are processed (GC.md 8); address-
  sensitive hash tables are flagged for rehash on restore (OBJECT-LAYOUT.md 4
  flag; section 3.6).
- **Compaction**: the new region has no gaps, no filler other than 16-byte
  alignment, no unused tail; `bytes_used` of every page except the last equals
  `PAGE_BYTES`. Large objects are written contiguous at page boundaries.
- After the collection all older heap contents are garbage and are *not*
  written.

The output is a single compact dynamic-space image ("saved dynamic") plus
static and immobile space contents.

### 3.3 Section layout of the core file

The file is a PE32+ image with the following structure.

```
+---------------------------+ 0
| DOS header + stub         |  e_magic "MZ", e_lfanew -> PE header
+---------------------------+
| "PE\0\0" signature        |
| COFF file header (20 B)   |  Machine 0x8664
| Optional header (PE32+)   |  magic 0x20B, ImageBase = A, SectionAlignment
|   + data directories      |  = PAGE_BYTES (32 KiB), FileAlignment = 512
+---------------------------+
| Section headers           |
+---------------------------+
| Section raw data ...      |
+---------------------------+
| COFF symbol table + string table (PointerToSymbolTable kept; see 3.4)
+---------------------------+
```

**Optional header fields**

| Field | Value |
|-------|-------|
| `ImageBase` | preferred base = arena base `A` (BOOT.md 4.1) |
| `SectionAlignment` | `PAGE_BYTES` (32 KiB) so each section maps onto whole GC pages |
| `FileAlignment` | 512 (or `SectionAlignment` when the file is mmap-loaded directly) |
| `AddressOfEntryPoint` | RVA of the **restore entry** in the boot-kernel code section (section 4.1) |
| `Subsystem` | 10 (EFI application) or the platform value |
| `DllCharacteristics` | `HIGH_ENTROPY_VA \| DYNAMIC_BASE \| NX_COMPAT` only when relocatable (3.8) |
| `SizeOfImage` | end of last section rounded to `SectionAlignment` |
| Data directory 5 (base relocation) | `.reloc`, if relocatable |
| Data directory 6 (debug) | optional |

**Sections** (names reuse COFF.md 4; sizes multiples of `SectionAlignment`):

| Section | Contents | Characteristics |
|---------|----------|-----------------|
| `.ltext` | boot-kernel **runtime code** (restore entry, mini-loader, GC, trap handlers) followed by immobile Lisp code components | CODE, EXECUTE, READ |
| `.lsym` | static symbol objects (NIL, T, all static/immobile symbols) | DATA, READ, WRITE |
| `.lfdefn` | fdefns | DATA, READ, WRITE |
| `.llayout` | layouts | DATA, READ, WRITE |
| `.ldata` | static + immobile non-code data | DATA, READ, WRITE |
| `.ldyn` | **saved dynamic space** (compacted generation-5 pages, 3.2) | DATA, READ, WRITE |
| `.lpages` | **saved page table** (3.4) | DATA, READ |
| `.lroots` | root table (COFF.md 6.1) | DATA, READ |
| `.lgcmap` | bitmaps, frame maps, code maps (COFF.md 7) | DATA, READ |
| `.lcore` | **core header** and metadata (3.4) | DATA, READ |
| `.lptrs` | **pointer-slot list** for Lisp relocation (3.8) | DATA, READ |
| `.reloc` | standard PE base relocations (3.8) | DATA, READ, DISCARDABLE |
| `.lsymtab` | copy of the COFF symbol table when `PointerToSymbolTable` is not used (COFF.md 12) | DATA, READ |
| `.ldebug` | optional debug data | DATA, READ, DISCARDABLE |

Placement within `ImageBase`-relative RVAs matches the arena layout of BOOT.md
4.1: static space first, then immobile, then the saved dynamic space, so a
mapped image *is* the arena (relative offsets preserved). The card table is
**not** saved (3.6).

### 3.4 Core header (`.lcore`) and saved page table (`.lpages`)

```c
struct core_header {            // 128 bytes, at offset 0 of .lcore
    char     magic[8];          // "\x7FLCORE\0"
    uint16_t version_major, version_minor;
    uint32_t flags;             // bit0 RELOCATABLE, bit1 EXECUTABLE (runtime embedded),
                                // bit2 COMPRESSED, bit3 PRESERVE-GC-STATE
    uint32_t feature_hash;      // as FASL.md 4
    uint32_t layout_hash;       // OBJECT-LAYOUT constants
    uint32_t abi_hash;          // REGISTERS + card geometry
    uint64_t preferred_base;    // == ImageBase (arena base A)
    uint64_t static_bytes;      // sizes of the spaces as saved
    uint64_t immobile_bytes;
    uint64_t dynamic_bytes;     // size of .ldyn (multiple of PAGE_BYTES)
    uint32_t dynamic_pages;     // page count in .lpages
    uint32_t card_shift;        // log2(CARD_BYTES)
    uint32_t page_bytes;        // PAGE_BYTES
    uint32_t reserved0;
    uint64_t startup_function;  // descriptor of the function called after restore
    uint64_t toplevel_function; // descriptor of the toplevel (may equal startup)
    uint64_t package_table;     // descriptor of the package table vector
    uint64_t symbol_hash_seed;  // for address-independent symbol hashes
    uint32_t pointer_count;     // entries in .lptrs
    uint32_t root_count;        // entries in .lroots
    uint32_t build_id[4];       // 128-bit id: lets restore detect a runtime/core mismatch
    uint32_t section_digest;    // CRC-32 of non-debug sections (cf. FASL.md 4)
    uint32_t reserved1;
};
```

All descriptors in the header are **tagged absolute addresses assuming
`preferred_base`**; they are adjusted by relocation delta on restore (3.8).

**Saved page table (`.lpages`)**: one 16-byte record per dynamic page, a
compact form of GC.md 2.2:

```c
struct saved_page {      // 16 bytes
    uint32_t bytes_used;     // 32768 except possibly the last page of a run
    uint8_t  type;           // BOXED / UNBOXED / CONS / CODE, LARGE_CONTINUED flags
    uint8_t  flags;
    uint16_t reserved;
    uint32_t scan_start_offset;
    uint32_t reserved2;
};
```

Generation is implicitly **5** for every saved dynamic page; static space
pages are `PSEUDO_STATIC` and immobile pages `IMMOBILE`, both described by the section headers and by the page types
re-derived from `OBJECT-INFO` aux records (COFF.md 5.1).

### 3.5 What state is saved, and where execution resumes

**Saved**: the whole heap reachable from static/immobile roots: symbols with
their values, plists and function bindings; packages; fdefns; layouts and
class metaobjects; code components; all data; the *global* values of special
variables.

**Not saved**: thread structures, control/binding/alien stacks, TLS area
contents (including dynamic bindings in effect during the save: the saved
global value is the one *outside* any binding; the save function unbinds
specials by unwinding to the base before dumping), the card table, the
allocation regions, the pseudo-atomic state, and foreign resources.

Execution resumes by **calling `startup_function` with zero arguments on a
fresh thread 0** (section 4.5), identical to how BOOT.md 9 ends in the toplevel
call. The saved image therefore never represents a mid-computation state.

### 3.6 Preparing data for relocation-free reload

Before writing, save performs these normalizations (each recorded so restore
can undo/reapply it):

1. **Address-sensitive hash tables**: EQ/EQL tables keyed by address are
   marked *needs-rehash* (their addresses on restore may differ if the base
   changes; they are rehashed lazily on first access, OBJECT-LAYOUT.md /
   GC.md 8.4).
2. **Stable hashes**: symbol hashes and `sxhash` results do not depend on
   addresses; they are stored as is.
3. **Card state**: saved dynamic pages restore as generation 5 (so a later
   full GC can still collect them, unlike pseudo-static). The card table is
   rebuilt on restore with *all cards dirty* (BOOT.md 5.2), so no card data is
   stored. (When `PRESERVE-GC-STATE` is set a compact bitmap of clean cards for
   the saved dynamic area may be stored in `.lcore` so the first restore GC is
   cheaper; not required.)
4. **Weak pointers**: broken weak pointers are written as broken; live ones are
   written as normal pointers.
5. **Finalizers** are dropped (their registrations are runtime state).
6. **Dynamic-extent / stack objects**: none exist by construction (no stack
   roots).
7. **Foreign pointers**: every SAP object, alien-value, and callback pointer in
   the heap is converted to an *invalidated* form: SAPs are zeroed and flagged
   `stale` (reading them signals an error); linkage-table entries (foreign
   symbol addresses) are stored by *name* and re-resolved at restore (4.6).
8. **Thread-local symbol indexes**: TLS indexes are part of symbol headers
   (OBJECT-LAYOUT.md 7) and are saved unchanged; restore reserves the same TLS
   size.
9. **Padding and unused bytes** are zeroed for determinism.

### 3.7 Writing the file

1. Choose `A` (preferred base): the arena base of the running image if
   relocation is not requested, else a fresh `PAGE_BYTES`-aligned base that
   keeps static + immobile below 2 GiB (BOOT.md 4.1). Before writing, check
   that every section and `SizeOfImage` fit in 32 bits: **a saved image must
   be smaller than 4 GiB** (PE `SizeOfImage` and section sizes are u32); if
   the compacted heap is larger, save fails with `save-error` (a larger heap
   needs a multi-file core format, listed as a limitation in DECISIONS.md).
2. Lay out sections as in 3.3; compute RVAs so the mapped layout equals the arena
   layout.
3. Write the boot-kernel runtime into `.ltext`: *the runtime that is saved is
   the running runtime*, copied from its own mapping (it is itself part of an
   earlier core or boot image); its internal references are PC-relative or
   covered by `.reloc`.
4. Write each space from memory. For a running system whose static/immobile
   spaces are already mapped at `A`, they are written verbatim; `.ldyn` is the
   compacted region from 3.2.
5. Rewrite **absolute pointers** in the written image only if the destination
   base differs from the running base (delta = new - old): this applies the
   same relocation procedure as restore (3.8) to the *copy* being written, so the
   file is internally consistent at its stated `ImageBase`.
6. Emit `.lpages`, `.lroots`, `.lgcmap`, `.lptrs`, `.lcore`.
7. Emit the **COFF symbol table**: all kind `0x01-0x07` symbols with their aux
   records (COFF.md 5), so the file works with debuggers and so restore can
   rebuild its name/address indexes (4.4); long names in the string table.
8. Emit `.reloc` (3.8) if `RELOCATABLE`.
9. Compute `section_digest`, write PE headers last (sizes now known), write to
   `path.tmp`, `fsync`, rename to `path`.
10. Exit (`save-lisp-and-die` does not return); in an `executable` image, the
    runtime and core are one file; otherwise the core is passed to a separate
    runtime on the command line (4.1).

### 3.8 Relocation information

A core mapped at `preferred_base` needs **no relocation work**. To allow other
bases, two lists describe every absolute address stored in the image.

**(a) PE base relocations (`.reloc`)** for the *runtime code* and any untyped
data: standard blocks `{PageRVA u32, BlockSize u32, entries u16[]}`, each entry
`(type << 12) | page_offset`, type `10` = `IMAGE_REL_BASED_DIR64`, `0` =
ABSOLUTE padding. Covers absolute addresses in `.ltext` runtime code
(jump tables, vtables, static data pointers).

**(b) Lisp pointer-slot list (`.lptrs`)** for the **Lisp heap**
(`.lsym`, `.lfdefn`, `.llayout`, `.ldata`, `.ldyn`, code boxed prefixes): a
sorted array of 32-bit **slot RVAs** (image-relative offsets of 8-byte words
that hold a *tagged absolute pointer*):

```
u32 count (== pointer_count)
u32 slot_rva[count]           ; ascending; 8-byte aligned; low nibble of the
                              ; stored word is the lowtag
```

This list is exactly the set of `ADDR64` relocation sites the loader applied at
FASL link time (FASL.md 6.1), re-derived at save time by scanning each saved
object with its pointer map (the same bitmaps used by the GC: widetag/layout
bitmap, code `boxed_bytes`, fixup list). Each tagged slot that holds a pointer
into the saved spaces is included; immediates, raw data, and pointers outside
the image (none by 3.6 item 7) are excluded. To keep the file small, long runs
may be encoded as `(start_rva, run_length)` pairs when `COMPRESSED` is set.

**(c) Code fixups**: `.lgcmap` code maps (COFF.md 7.3) list, per code component,
the `abs64`/`abs32`/`rel32` fixups inside machine code, including `rel32`
references to targets *outside* the component's own section group that would
change if sections moved *relative to each other*. Since the arena preserves
relative layout, only absolute fixups change on rebase; `rel32` to other
spaces stays valid because those spaces are rebased by the same delta
(an invariant: section RVAs are fixed, only `ImageBase` varies).

Because all spaces move together by one delta, relocation is the sum of
(a) and (b) and (c)'s absolute entries; no per-object logic is needed.

### 3.9 Executable vs. separate-runtime images

| Mode | Layout |
|------|--------|
| `:executable t` | the file contains the runtime (`.ltext` boot-kernel part, entry point = restore entry); the boot loader runs it directly |
| `:executable nil` | the file contains only the Lisp spaces and metadata; a separate runtime (kernel image) is invoked as `runtime --core file.core` and maps it by section (section 4.2). The PE `AddressOfEntryPoint` is 0 |

Both forms use the same format; the runtime is merely absent or present.

### 3.10 Compression

If `COMPRESSED`, `.ldyn`, `.ldata`, and `.lptrs` are stored as independent
**blocks** (64 KiB, LZ-compressed, with a block index in `.lcore`) so restore
can decompress directly into the arena pages. Section headers describe the
mapped (uncompressed) sizes in `VirtualSize` and the compressed size in
`SizeOfRawData`. Compression is optional and must not change layout in memory.

## 4. Restoring an Image

Restore is BOOT.md's boot sequence with phases 4, 6 and 7 replaced by
mapping a core. Phases 0-3 and 5 are reused.

### 4.1 Entry

Two start paths:
- **Executable core**: the boot loader maps the PE image (headers + sections
  at `ImageBase` or relocated) and jumps to `AddressOfEntryPoint` (the *restore
  entry*) with the boot information block (BOOT.md 2). The mapping done by the
  loader is *provisional* (4.2): the runtime may remap sections itself.
- **Separate runtime**: the runtime boots as in BOOT.md phase 0, then locates
  the core file (boot information block gives its address/length, or the
  command line gives a path read through a firmware file service), validates
  it (4.3), and maps it as in 4.2.

### 4.2 Mapping the core into the arena

1. Phase 1 of BOOT.md: locate raw memory blocks, normalize and carve out.
2. Read and validate the PE and core headers (4.3).
3. Choose the arena base:
   - If the preferred base `A` (and the whole arena range `[A, A + arena_size)`)
     is available, use it: **no relocation**.
   - Else choose a new base `A'` that is `PAGE_BYTES`-aligned and keeps static
     and immobile space below 2 GiB (BOOT.md 4.1), and compute `delta = A' - A`. Relocation is
     required (4.7); requires the core to be `RELOCATABLE`, else fatal.
4. Compute space sizes from `core_header` (static, immobile, dynamic bytes) plus
   **growth room**: dynamic space = `max(saved dynamic_bytes * 2,
   --dynamic-space-size)`, immobile gets additional free space for loading
   new FASLs. The arena is mapped over raw blocks exactly as in BOOT.md 3.3,
   using 2 MiB pages where possible.
5. **Populate** the mapped arena from the file by one of:
   - *copy*: read each section into its RVA (decompressing blocks if
     `COMPRESSED`), or
   - *map*: if the OS/firmware supports file mapping and the sections are
     `SectionAlignment`-aligned and uncompressed, map them copy-on-write,
     avoiding the copy (pages become dirty-private on first write).
6. Zero the remainder of dynamic space beyond the saved `.ldyn` (free pages).

### 4.3 Validation

Before touching any heap content: PE signature and machine; `core_header`
magic, `version_major` (reject newer), `feature_hash`, `layout_hash`,
`abi_hash` (including `card_shift`), runtime `build_id` match for an
executable core, `section_digest`, section bounds. Failure is fatal with a
diagnostic (BOOT.md 11).

### 4.4 Restoring GC and runtime structures

1. **Page table** (BOOT.md 5.1): zero it, then for each `saved_page` record set
   `bytes_used`, `type`, `flags`, `scan_start_offset`, `gen = 5`.
   Pages beyond the saved dynamic area are `FREE`. Static page-table
   entries (`PSEUDO_STATIC`) and immobile entries (`IMMOBILE`) are filled from section extents and the OBJECT-INFO aux records.
   Generation counters: `bytes_allocated[5]` = saved dynamic
   bytes; generations 0..4 empty.
2. **Card table** (BOOT.md 5.2): allocate from the boot heap, zero-fill (all
   dirty), set R12 to `table - (A' >> card_shift)` (the biased base); if
   `PRESERVE-GC-STATE` provided a
   clean-card bitmap and the base is unchanged, pre-clean those cards.
3. **Indexes**: rebuild the address index (COFF.md 8.1) and name index
   (COFF.md 8.2) by walking the symbol table (from `.lsymtab`/the PE symbol
   table) or, for a stripped core, by walking the symbol objects in `.lsym` and
   the code components via their headers; validate symbol-object bindings
   (COFF.md 8.3).
4. **Roots**: register `.lroots`, `.lgcmap`, and static/immobile/saved-dynamic
   spaces with the GC (GC.md 6.1 step 3).

### 4.5 Thread 0, stacks, registers

Exactly as BOOT.md 7: build thread 0's structure, stacks with guard pages and
TLS area (all `no-tls-value`); set RSP, RBP = 0, R12 = biased card-table base (4.4 item 2), R13 = thread 0. The TLS area size is the one recorded in the core (so saved TLS
indexes remain valid); TLS indexes in symbol headers need no change.

### 4.6 Re-establishing foreign linkage

The saved **linkage table** (names of foreign symbols and the
`rip`-relative call/data slots that use them, kept in a static vector) is
rebuilt: for each entry resolve the foreign symbol by name in the runtime's own
export table and in dynamic libraries named in the core (`:dynamic-libraries`
list in `.lcore`), then write the address into its slot. Unresolvable entries
are bound to a stub that signals `undefined-alien` on use (not fatal at
restore). Saved SAP objects flagged `stale` stay invalid.

### 4.7 Relocating (when the base changed)

Apply in this order, before any Lisp code runs and with GC inhibited:

1. **PE base relocations (`.reloc`)** over the runtime code and data,
   adding `delta` to each 64-bit entry (type 10).
2. **Lisp pointer slots (`.lptrs`)**: for each slot RVA `r`, the word `w` at
   `A' + r` becomes `w + delta` (the lowtag lives in the low 4 bits and is
   unaffected as long as `delta` is a multiple of 16, guaranteed by the
   arena alignment).
3. **Header-resident descriptors**: the `.lcore` descriptors (`startup_function`,
   `toplevel_function`, `package_table`) get `+ delta`; instance headers hold
   *layout ids*, not addresses (OBJECT-LAYOUT.md 6), so need no change.
4. **Code fixups**: apply `abs64`/`abs32` fixups from the code maps (+delta);
   `rel32` fixups between components within the arena are unchanged;
   `rel32` references from code to *runtime* locations outside the arena
   (if the runtime is mapped separately) are recomputed against the target
   symbol's new address.
5. **Absolute/immediate 32-bit addresses** (ADDR32 into static/immobile space
   in code): valid only if `A'` still satisfies the 32-bit addressing
   constraint (static and immobile spaces below 2 GiB); otherwise the core is
   not relocatable to that base -> fatal, retry another base.
6. **Hash recomputation**: tables flagged *needs-rehash* (3.6) are marked so
   the first access rehashes; symbol-name hashes are address-independent.
7. The page table, card table, thread structure are built after relocation
   from already-relocated addresses.

Relocation touches every page once; mapping with copy-on-write means touched
pages become private. A relocating restore is therefore slower and uses more
memory than a base-address restore; the default `ARENA_BASE` (low, GC.md 2.1) is the same for every image so the common case is relocation-free.

### 4.8 Resuming Lisp

1. **GC remains inhibited** until step 4.
2. **Re-run runtime initialization hooks** (natively): reinitialize
   thread-local runtime state, interrupt/trap and fault handlers
   (REGISTERS.md 8), clock/time bases, the random state seed if configured.
3. **Call `startup_function`** through a normal full call (REGISTERS.md 4):
   RAX = function, RCX = fixnum 0, return address = the halt sentinel
   (BOOT.md 7.4). This Lisp function runs `*init-hooks*`: reopens standard
   streams, re-resolves devices and pathnames, reinitializes the PRNG,
   reparses the command line (stored by the runtime in a static slot), reports
   any stale SAPs, runs `*restore-hooks*`.
4. **Enable GC** when the startup function signals "GC-ready" (a runtime call
   made once the Lisp side is consistent), or immediately before calling
   `toplevel_function`. The first collection treats all saved pages as
   generation-5 pages as roots through dirty cards and cleans them (GC.md 4.4).
5. **Call `toplevel_function`** (the REPL or the application's `main`); if it
   returns, the system exits via the platform's exit service.

### 4.9 Differences from a cold boot (summary)

| Aspect | Cold boot (BOOT.md) | Restore |
|--------|---------------------|---------|
| Static objects | hand-built, phase 4 | present in the file |
| Cold FASLs | linked by the mini-loader | already linked; in the file |
| `.linit` actions | executed | none (their effects are in the heap) |
| Symbol/package tables | built by cold init | present |
| Relocation | per FASL (`ADDR64` etc.) | none, or one delta pass (4.7) |
| Dynamic space contents | empty | saved pages (generation 5) |
| Card table | zero = all dirty | same |
| Threads/stacks | fresh thread 0 | fresh thread 0 |

## 5. Error Handling

| Condition | Phase | Action |
|-----------|-------|--------|
| other threads still running at save | save | `save-error`, no file written |
| compacted heap or image exceeds 4 GiB | save | `save-error`, no file written |
| write failure / disk full | save | delete `path.tmp`, signal error (image still running if before the point of no return, step 3.7.9) |
| bad PE/core header, version, hash, digest | restore | fatal diagnostic, halt |
| preferred range unavailable and core not `RELOCATABLE` | restore | fatal |
| 32-bit addressing constraint violated after rebase | restore | try another base; if none, fatal |
| unresolved foreign symbol | restore | warning; slot bound to `undefined-alien` stub |
| stale SAP used after restore | runtime | Lisp error `stale-alien-pointer` |

## 6. Validation and Debugging

A **core verifier** (`--verify-core`) maps a core and checks without running Lisp:
1. every `.lptrs` slot holds a pointer into the image with a valid lowtag and
   object start;
2. every tagged slot per the GC bitmaps either is in `.lptrs` (if it is a
   pointer) or holds an immediate;
3. each saved page parses into whole objects covering `bytes_used`;
4. symbol table entries agree with the symbol objects (COFF.md 8.3);
5. `startup_function` is a function descriptor in the image.

A **round-trip test**: save, restore at the preferred base, save again,
and compare the files bit-for-bit (determinism); then restore at a forced
different base and compare the *heap contents modulo `delta`*. Other aids:
`dumpbin /headers`, `/symbols` and `/relocations` must work on the core.

## 7. Compatibility with Other Documents

- FASL.md 12 (cores) describes this format at a summary level; the loader
  maps both FASLs and cores using the same section names and relocation
  concepts. A core may contain `.lfasl` metadata of its source FASLs for
  provenance, but they are not used on restore.
- Loading a FASL *after* restore uses the Lisp loader (FASL.md 7) with
  the saved name index (4.4 item 3) as the global symbol table; new code and
  data go to immobile and dynamic space free areas; they then follow normal GC
  rules (generation 0 -> older).
- **Saving again** after loading more FASLs re-runs section 3 from the
  current heap; previously saved generation-5 pages are collected and recompacted
  like any other (full GC with no pinning), so a saved image can grow and
  shrink between generations of cores.
- Constants whose change invalidates cores (header `layout_hash`, `abi_hash`,
  card geometry) are the ones listed in README.md; bump them together.

## 8. Interim implementation: images in LFB1 bundles

> **Status (2026-12-13, DECISIONS.md D97, D125).** The session this section describes (the old compiler's
> REPL, `save-image`/`restore-image`, `GENERIC-MEMBER-TABLE`, frames 3.. of members linked at run
> time) is retired; git history has it. Section 9 uses the raw heap snapshot and
> `image-install` still relocates the heap as 8.4 describes.

Sections 1-7 describe the target design (PE/COFF core files, restore at boot,
immobile code). Until that exists, the running system can **save its heap to
a file and restore it into a running session** with an interim format built
from the pieces already implemented: the generational collector, the LFB1
bundle frames of FASL.md 11, the kernel member loader and the data volume
(DATA-DISK.md). The decision and what it departs from are recorded in
DECISIONS.md D37.

### 8.1 Interface

In the compiled subset (`fasl-loader.lisp`, cold member 4 and part of the OS
session), and as REPL commands:

| Function | Effect |
|----------|--------|
| `(disk-save path)` | writes the image of the whole heap to `path` on the data volume; prints `DJOS: saved path, N bytes` and returns N |
| `(disk-restore path)` | checks the image at `path`, relinks its run-time code if needed, and makes its heap the system's; prints `DJOS: restored path` and returns T |

Errors (no volume, not an image, an image saved by another kernel, no room in
generation 3, a member that no longer links) are `fail` errors: they print a
message and return to the REPL's guard with the session unchanged, except
that members already relinked stay in the member table.

They rest on five primitives (COMPILER.md subset; kernel exports in
`kernel.lisp`):

| Primitive | Kernel export | Meaning |
|-----------|---------------|---------|
| `(image-snapshot)` | `GENERIC-IMAGE-SNAPSHOT` | a full collection, then a new string in generation 3 holding the image (8.2), or NIL when generation 3 has no room under its trigger |
| `(image-install address)` | `GENERIC-IMAGE-INSTALL` | raw primitive: installs the checked image whose bytes start at `address` (8.4); 0, or 1 when there is no room |
| `(string-address s)` | (inline) | the address of the first character of `s`, valid until the next allocation |
| `(crc32 address count)` | `GENERIC-CRC32` | the CRC-32 of FASL.md 11 over memory |
| `(member-table)` | `GENERIC-MEMBER-TABLE` | the address of the kernel's member table (COLD.md 6.3); the word below it, static base + 2040, is the number of members linked at boot |

### 8.2 File format

An image is an LFB1 bundle (`"LFB1"`, length, index, CRC-32, payload, per
frame), so the FASL frame checks apply unchanged. `load-fasl` refuses an
image and `disk-restore` refuses a FASL.

| Frame | Payload |
|-------|---------|
| 0 | header (below) |
| 1 | the cons half of generation 3 after the pre-save collection, `[cons base, cons base + cons bytes)` |
| 2 | its vector half, `[vector base, vector base + vector bytes)` |
| 3.. | one frame per member linked at run time (after the cold set), copied from the bundle it was loaded from; its payload is the member's COFF object |

The header is little-endian 64-bit words:

| Offset | Word |
|--------|------|
| 0 | magic `"DJOSIMG1"` |
| 8 | version, 1 |
| 16 | B, members linked at boot |
| 24 | M, all members |
| 32, 40 | saved cons base, cons bytes |
| 48, 56 | saved vector base, vector bytes |
| 64-191 | the 16 static root slots (descriptors as saved) |
| 192 + 32i | member i: text address, text bytes, text CRC-32, load address |

The load address equals the text address in a saved file. A restore sets it
to where the member's code lives in the restoring session.

### 8.3 Saving

`image-snapshot` runs a full collection (every generation into generation 3,
GC.md 5) with the stack and the static root slots as roots, then records
generation 3's two used extents. After that collection generations 0-2 are
empty, so every pointer in those extents points into them or into static
space. The string is then allocated after the extents, like a large vector,
and filled: the header with a CRC of every member's text, the two heap frames,
and the run-time members' frames.

Departures from 3.2-3.6: the save does not end the session, so the stack is
a root and whatever the caller's frames hold is saved too (garbage after a
restore). Nothing is compacted beyond what the collection does, and nothing
is normalized: there are no hash tables keyed by address, weak objects or
foreign pointers yet. Fixnums holding raw addresses (DMA buffers, MMIO) are
saved as they are and are stale in another session.

### 8.4 Restoring

`disk-restore` reads the file into a string and checks the following:

1. the frames and their CRCs;
2. the magic and the version;
3. the frame lengths against the header, and the frame count against `3 + M - B`;
4. that the session has the same number of boot members;
5. that each boot member has the same text address, length and CRC as in the
   image.

Code is not part of the heap here. Closures hold raw entries into member
text, and string literals live in that text. So the image is only valid
with the same kernel and cold set loaded at the same addresses. That is the
case for the same build booted on the same machine type.

Then each run-time member, in order, is either shared or relinked:

- **Shared:** the session already has that member, with the same code at the
  same address. The load address stays the text address.
- **Relinked:** from the first member that differs on, each member's frame
  is copied to the DMA pool and linked by `load-bundle`, as `load-fasl` does.
  Its load address becomes the new text address.

This is section 4.7's relocation done per member. Each relinked member is
linked again against the kernel exports and the members before it, so its
REL32 fixups are correct.

`image-install` then works without allocating:

1. It copies frames 1 and 2 to the free ends of generation 3's cons and vector
   halves, provided they fit under the generation's trigger.
2. It relocates every word. The conses are walked as pairs of descriptors.
   The vectors are walked object by object, with strings skipped and each
   object recorded in the first-object table (GC.md 13).
3. A pointer into a saved half moves by that half's delta. A pointer into a
   member's saved text, such as a string literal, moves with the member.
   Element 0 of a closure, its raw entry, moves with the member too.
4. It sets static root slots 0-4 from the image: the package list, the current
   package, the gensym counter, KEYWORD and COMMON-LISP. Every symbol, with its
   value, function and plist, is reached through them.

Slots 5-15 stay the session's. These are the guard (6-8), the storage state
(9) and the drivers' state, which describe devices that belong to the running
session (4.6). Nothing of the old heap is overwritten. It becomes garbage and
the collection that follows reclaims it.

Nothing on the stack refers into the restored heap, which is why execution
can go on in the caller (the REPL) instead of restarting through a startup
function (4.8). The caller's own objects are old-heap objects and stay
valid. The next form is read and evaluated against the image's packages.

### 8.5 Limitations

- Restore needs the kernel and cold set the image was saved with, at the same
  addresses. There is no relocation of boot code.
- A restore needs room in generation 3 for the session's live data and the
  image together. The file is read whole (FAT32 reads are limited to 16 MiB
  in DATA-DISK.md 6.5).
- Relinked members take member-table slots (64 in all) and DMA memory that
  are never freed. A restore that fails after relinking keeps them.
- Garbage reachable only from the saving caller's stack is saved.
- The image's copies of device state (the old storage vector, for instance)
  are unreachable after the install and are collected.

## 9. Bootable images of the CLC runtime

Section 8 restores into a running session of the old compiler. The CLC runtime's images boot: a
genesis kernel (COLD.md 6.9) boots one in place of the initrd. The decision is DECISIONS.md D65.

### 9.1 Interface

| Name | Meaning |
|------|---------|
| `(save-lisp-and-die path &key (toplevel #'listener))` | runs `*save-hooks*`, writes the image to `path` on a mounted volume, unmounts the volumes, prints `DJOS: saved image PATH, N bytes` and halts |
| `*save-hooks*` | functions called, in order, before the image is taken |
| `*init-hooks*` | functions an image calls, in order, when it boots, before `toplevel` |

To boot an image from a listener disk, save it as `djos.core` at the root of any volume the firmware
can read, such as the data disk: `(save-lisp-and-die "/data/djos.core")`. The listener disks' kernel
looks for `\djos.core` on every volume and boots the first one it finds (section 9.5, D67). Any
kernel also boots an image put on the boot volume as `\warm.bundle`, beside the kernel it was saved
with.

### 9.2 What is in an image

`%image-snapshot` returns a leased descriptor address, or NIL if another
writer holds it (D142). Before restarting mutators after a full collection,
the kernel records both base/count pairs and 16 static roots (160 bytes at
static base + 640), then the two CRCs, the displacement to the collector's
spare and the lease state. `write-image` copies only the first 160 bytes to
header offset 32. It releases the lease on normal return or unwind.

The kernel walks the identity map down to its 2 MiB leaves. It copies partial
edges to the spare immediately and write-protects complete leaves. The first
writer claims the leaf, saves its original bytes at the same offset in the
spare, then restores write permission. `%image-read` copies at most one leaf
fragment per pseudo-atomic section. If the protection marker disappears during
the copy, the reader repeats it from the spare. A minor collection can run;
a major collection revokes the lease before reusing the spare. If more heap
bytes are needed the save fails and the previous file or bank remains current.

FAT32 and SLS pack frames into the controller's pinned buffer (at most 64 KiB,
or less for smaller requests). There is no additional heap-sized capture or
output vector. This is one copy into DMA memory, not direct device access to
movable objects. Headers, filesystem metadata and executable prefixes still
use Lisp memory. Whole-file-only backends still allocate the output file.

An LFB1 bundle (FASL.md 11):

| Frame | Payload |
|-------|---------|
| 0 | the header: section 8.2's layout, magic `"DJOSCORE"`, version 3 (2 without a kernel) |
| 1, 2 | the heap after a full collection: generation 3's conses and vectors |
| 3.. | the COFF object of each unit linked into the DMA pool, in link order |
| last (version 3) | the EFI file of the kernel the image was saved under (section 9.6) |

- **Members.** The header's members are the boot members (the genesis unit, linked into the
  kernel) and then those units. Each has its text address, text bytes, the CRC-32 of its COFF object,
  and its load address.
- **Extra words.** After the members come two words: the TLS index counter (static base + 8192) and
  the collection count.
- **Static roots.** All 16 slots are in the header. Slot 12 is the session's unit table and slot 13
  the startup closure.

Every unit linked into the DMA pool is recorded in the unit table. Genesis records the initrd's
modules, and `link-unit` the units linked at run time (`fasload`, `load` of a native FASL, ASDF).
Each record holds the unit's code address and size and where its COFF object is. An image needs the
objects so that their code can be linked again wherever the DMA pool is.

### 9.3 Booting an image

`%genesis-load` (genesis.lisp) finds frame 0's magic, or an image staged from a volume (section
9.5), and calls `%genesis-restore`, which does not cons:

1. It checks every frame (magic, index, CRC-32), the version, the frame count against the header,
   and the boot members: the same number, each the same object (its frame's CRC and text size),
   wherever the kernel put its text now.
2. It links each unit's object into the DMA pool, without running its entry, and records it in the
   new unit table. Where its code lands is its load address.
3. `image-install` copies the heap into generation 3 and relocates every word. A pointer into a
   saved half moves with the half. A pointer into a member's old text moves with the member: string
   literals, closure entries, funcallable instances' trampoline. It installs static roots 0-4, 9 (D181),
   10, 11 and 13.
4. It restores the TLS counter, so symbols keep their TLS indexes. It sets the collection count
   above the saved one, so tables hashed by address rehash on first use.
5. It calls root 13. `%image-start` sets each variable of `*boot-state*` back to its boot value:
   devices, their DMA memory, the VMBus connection, the console's interrupts, mounted volumes. Then
   it runs `*init-hooks*` and calls `toplevel`. Its value is the boot's result.

### 9.4 Limitations

- The image runs under the kernel it was saved with: the same genesis unit (checked) and the same DMA
  pool size. A version 3 image carries that kernel and starts it when another kernel finds the image
  (section 9.6). The arena and the DMA pool may lie elsewhere.
- Not saved: other threads, dynamic bindings (only global values), and what describes the boot's
  machine. A runtime file that keeps such state adds its variables to `*boot-state*`.
- Code is relinked, not mapped. A unit linked at run time keeps a copy of its object in the DMA pool.

### 9.5 Images found on a volume

A kernel built with an image file (`kernel-program :image-file "\\djos.core"`; the listener disks
have one, the self-host disk does not) also looks for that file before ExitBootServices:

1. It asks the firmware for every handle with a simple file system (`LocateHandleBuffer`): the boot
   volume, the data disk if its volume is FAT, any other FAT volume.
2. On each in turn it opens `\djos.core` and reads the first one it finds into loader pages below
   4 GiB, as it reads `\warm.bundle`. An LFS volume has no firmware driver, so an image must be on
   FAT32.
3. It records the image in the boot information block (version 3): address at +56, length at +64,
   CRC-32 at +72, flag bit 1. It prints `DJOS: image staged, N bytes`.

Before that, a version 3 image whose kernel is not this one is handed to its own kernel (section
9.6).

Genesis boots the staged image if it can. `genesis-image-problem` checks the CRC, every frame, the
version, the frame count and the boot members without halting. If any check fails it prints
`DJOS: genesis: not booting the image staged from a volume: REASON` and loads the initrd as usual.
So an image saved by another build of the kernel, or a damaged one, costs only the message.

To go back to the initrd, delete the image: `(delete-file "/data/djos.core")`, or remove the file on
the host.

### 9.6 The kernel inside the image

An image runs only under the kernel it was saved with, so a version 3 image carries that kernel
(DECISIONS.md D68). This differs from section 3, where the kernel is the image's own code.

1. **At boot.** A listener kernel also reads its own file, `\EFI\BOOT\BOOTX64.EFI` on its boot
   volume. Boot information version 3 records it at +80 (address) and +88 (length).
2. **At save.** `save-lisp-and-die` appends that file to the image as its last frame. Without it
   (the kernel didn't read its file), it writes version 2 as before.
3. **At the next boot.** After the search, `image-kernel-routine` finds the last frame of a version 3
   image and checks its CRC-32 and its `MZ` magic. It compares the frame's length and CRC-32 with the
   kernel's own file:
   - **The same.** The boot goes on as in section 9.5.
   - **Different.** It prints `DJOS: starting the image's own kernel`. It publishes the staged
     image's address and length in a UEFI configuration table (GUID
     6A0D1B5E-58C1-4D3C-9E54-4A4F53494D47). Then it calls `LoadImage` on the frame (from memory) and
     `StartImage` on a fresh 1 MiB stack.
4. **The started kernel.** It finds the image in that table instead of searching, and takes the
   image's last frame as its own file, so the next save carries it again. It reads no
   `\warm.bundle`: a kernel loaded from memory has no boot volume. Then it calls ExitBootServices
   and boots the image.
5. **If it doesn't start.** If `LoadImage` or `StartImage` fails, the first kernel removes the table,
   prints `DJOS: the image's kernel did not start` and goes on. Genesis then boots the image if the
   genesis units match, else the initrd.

The started kernel's code comes from the data disk. Anyone who can write `\djos.core` could already
run code through the image's units, so this adds no new trust.

### 9.7 Executable images: one PE file

`(save-lisp-and-die path :executable t)` writes section 3.9's `:executable t` form in the shape of
section 9 (DECISIONS.md D100). The file is the kernel's own PE file with one more section, `.djcore`,
which holds the version 3 image of section 9.2, LFB1 frames and all. As `\EFI\BOOT\BOOTX64.EFI`
it boots by itself.

1. **The descriptor.** A listener kernel carries 16 bytes of data after the magic
   `DJOS-PE-CORE-V1.` (`djos-constants:+pe-core-magic+`): the distance from those bytes to the
   image, then the image's length. Both are 0 in a plain kernel.
2. **At save.** `executable-kernel` copies the kernel's own file and adds the section header
   (VirtualSize the image's length, at the next section-aligned RVA, raw data at the file's end). It
   updates NumberOfSections, SizeOfImage and SizeOfInitializedData and fills in the descriptor. The
   image follows, padded to the file alignment. A kernel whose own file is already an executable
   image is refused.
3. **At boot.** The firmware loads the whole file, the section included. Before anything else in
   the UEFI stage, `pe-core-routine` reads the descriptor. When it is filled in, the kernel stages
   the section's bytes as the image and prints `DJOS: the image is a section of this kernel's own
   file`. It reads no `\warm.bundle` and searches no volume. It takes the image's last frame as its
   own file, as a kernel that was handed an image does (9.6). `page-table-setup` identity-maps the
   staged image wherever the firmware loaded it. Genesis then boots it as in section 9.3.
4. **Saving again.** The kernel's own file is now the image's last frame, the plain kernel. So a
   further save, executable or not, carries that kernel.

Departures from section 3: the heap and the units are not sections of their own. The image is the
same LFB1 bundle in one section, relinked and relocated at boot as before, and its last frame
repeats the kernel (about 400 KB).
