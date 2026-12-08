# Unified Lisp/COFF Symbol Table

This document defines how Lisp symbols, functions, code components, and static
data are represented in a standard **COFF** (PE/COFF, x86-64, `Machine =
0x8664`) object/image file, and how **auxiliary symbol records** carry the
information that the garbage collector (GC.md) and debugger need to trace
pointer values. The goal is a single symbol table that serves as:

1. the linker's symbol table (ordinary COFF symbols and relocations),
2. the Lisp runtime's symbol/function/fdefn directory, and
3. the GC's root, layout, and pointer-map database.

Object representations are in OBJECT-LAYOUT.md; registers and frames in
REGISTERS.md; collector behavior in GC.md.

## 1. Design Principles

This file is the symbol-table layer of the system. It is loaded by the FASL
linking loader (FASL.md), describes objects whose layout is in OBJECT-LAYOUT.md,
and supplies the metadata the collector (GC.md) and stack walker
(REGISTERS.md 3) need. The generation byte `0xFF` below is GC.md's
`PSEUDO_STATIC`, `IMMOBILE` is `0xFD`, and the card values are those of GC.md 4.2.

- **Stay valid COFF.** Standard tools (`dumpbin`, `objdump`, `lld-link`,
  `link.exe`) must be able to read and link the file. Lisp-specific data lives
  in ordinary records (auxiliary symbols and dedicated sections) that unaware
  tools ignore or treat as opaque data.
- **One name, one entry.** A Lisp symbol that names a global function, variable,
  or static object has exactly one COFF symbol; its auxiliary records describe
  Lisp-level and GC-level properties.
- **Pointer maps are data, not code.** GC metadata is emitted into read-only
  sections referenced from auxiliary records and relocations, so it relocates
  with the image.
- **Section names are at most 8 characters** (PE/COFF inline name field;
  no `/nnn` string-table names), e.g. `.lversion` is illegal and is spelled
  `.lver`.
- **Everything is 8-byte words, 16-byte-aligned objects**, matching
  OBJECT-LAYOUT.md. Heap-resident static objects keep their normal headers and
  lowtags.

## 2. COFF Recap (the parts used here)

All multi-byte fields are little-endian.

### 2.1 File header (20 bytes)

| Offset | Size | Field                  | Use                                     |
|--------|------|------------------------|-----------------------------------------|
| 0      | 2    | Machine                | `0x8664` (AMD64)                        |
| 2      | 2    | NumberOfSections       |                                         |
| 4      | 4    | TimeDateStamp          |                                         |
| 8      | 4    | PointerToSymbolTable   | file offset of the symbol table         |
| 12     | 4    | NumberOfSymbols        | counts **aux records as symbols**       |
| 16     | 2    | SizeOfOptionalHeader   | 0 for object files                      |
| 18     | 2    | Characteristics        |                                         |

### 2.2 Section header (40 bytes)

Name[8], VirtualSize, VirtualAddress, SizeOfRawData, PointerToRawData,
PointerToRelocations, PointerToLinenumbers, NumberOfRelocations (u16),
NumberOfLinenumbers (u16), Characteristics (u32). Relevant flags:
`0x20` CNT_CODE, `0x40` CNT_INITIALIZED_DATA, `0x80` CNT_UNINITIALIZED_DATA,
`0x00500000` ALIGN_16BYTES, `0x00600000` ALIGN_32BYTES, `0x20000000` MEM_EXECUTE,
`0x40000000` MEM_READ, `0x80000000` MEM_WRITE.

### 2.3 Relocation (10 bytes)

`VirtualAddress` (u32), `SymbolTableIndex` (u32), `Type` (u16). AMD64 types
used: `1` ADDR64 (absolute 64-bit; the usual way a heap word holds a pointer),
`2` ADDR32, `3` ADDR32NB (image-relative), `4` REL32 (call/jmp/rip-relative),
`0xB` SECREL.

### 2.4 Symbol record (18 bytes, unpacked)

```c
struct coff_symbol {          // sizeof == 18
    union {
        char     short_name[8];            // NUL-padded if <= 8 bytes
        struct { uint32_t zeroes;          // == 0  => long name
                 uint32_t string_offset; } // offset into string table
    } name;
    uint32_t value;
    int16_t  section_number;   // 1.. = section; 0 undefined; -1 absolute; -2 debug
    uint16_t type;             // low byte base type, high byte derived (0x20 = function)
    uint8_t  storage_class;    // 2 EXTERNAL, 3 STATIC, 6 LABEL, 101 FUNCTION, 103 FILE,
                               // 104 SECTION, 105 WEAK_EXTERNAL
    uint8_t  number_of_aux;    // count of following 18-byte aux records
};
```

Immediately after the symbol table is the **string table**: a `u32` total size
(including itself) followed by NUL-terminated names. Names longer than 8 bytes
live here; `zeroes == 0` selects this form. Lisp names (package-qualified,
mixed case, arbitrary characters) always use the string table, UTF-8 encoded.

### 2.5 Auxiliary records

Each aux record is exactly 18 bytes and follows its owning symbol. COFF defines
formats for some storage classes (function definitions, section definitions,
file names, weak externals). For Lisp symbols this design defines new
formats, distinguished by a **Lisp kind code** in the owning symbol's `type`
field (section 3).

## 3. Mapping Lisp Entities onto COFF Symbols

### 3.1 The `type` field as Lisp kind

The 16-bit `type` is split: low byte = **Lisp kind**, high byte = COFF derived
type (`0x20` for functions so generic tools still see functions).

| Kind (low byte) | Entity                                         | Storage class | Section            |
|-----------------|------------------------------------------------|---------------|--------------------|
| `0x00`          | plain/foreign (non-Lisp) COFF symbol           | any           | any                |
| `0x01`          | Lisp **symbol object** (static symbol)         | EXTERNAL      | `.lsym`            |
| `0x02`          | **function** (simple-fun entry in a code component) | EXTERNAL / STATIC | `.ltext`   |
| `0x03`          | **code component** header                      | STATIC        | `.ltext`           |
| `0x04`          | **fdefn**                                      | EXTERNAL      | `.lfdefn`          |
| `0x05`          | static **heap object** (vector, string, instance, cons, bignum...) | STATIC / EXTERNAL | `.ldata` / `.lrodata` |
| `0x06`          | **layout** (structure/class descriptor)        | EXTERNAL      | `.llayout`         |
| `0x07`          | **GC root** (global slot/cell, special variable cell) | EXTERNAL | `.lroots`        |
| `0x08`          | **label** inside a code component (safepoint/return point) | LABEL | `.ltext`     |
| `0x09`          | **package / namespace** marker                 | STATIC        | absolute (-1)      |

Kinds `0x0A-0x7F` reserved; `0x80-0xFF` for implementation use.

### 3.2 Naming

- A Lisp symbol `PKG::NAME` is named `PKG::NAME` (package name, two colons,
  symbol name); symbols with the keyword package use `:NAME`; uninterned symbols
  are not exported (they are only reachable from other objects).
- `(setf foo)` functions: `(SETF PKG::FOO)`; internal lambdas:
  `(LAMBDA (...) :IN PKG::OUTER)` or `(FLET name :IN outer)`.
- Names are interned in the COFF string table exactly once; the symbol object's
  `name` slot (OBJECT-LAYOUT.md section 7) points at a static string object whose
  contents equal the COFF name.
- Symbols marked `EXTERNAL` participate in linking; `STATIC` symbols are
  file-local and are kept in the table (rather than stripped) because the GC and
  debugger still need them.

### 3.3 `value` and `section_number`

- For symbols defined in a section, `value` is the **offset within that
  section** of the object's *untagged* start address. The runtime adds the
  correct lowtag when materializing a descriptor (symbol: `1111`, function:
  `1011`, cons: `0111`, instance: `0011`).
- For *absolute* symbols (`section_number = -1`), `value` holds a 32-bit
  constant (e.g. a layout id or a TLS index).
- Undefined symbols (`section_number = 0`) are imports resolved by the linker
  or by the runtime loader; the aux record may name the fallback (section 5.7).

## 4. Sections

All sections are 16-byte aligned (`ALIGN_16BYTES`). Sections whose names start
with `.l` are Lisp-specific.

| Section    | Contents                                                       | Flags (besides align)    |
|------------|----------------------------------------------------------------|--------------------------|
| `.ltext`   | code components (boxed header, constants, simple-funs, machine code); always loaded into immobile space | CODE, EXECUTE, READ, WRITE¹ |
| `.lsym`    | static symbol objects (6 words each)                           | DATA, READ, WRITE        |
| `.lfdefn`  | fdefn objects                                                  | DATA, READ, WRITE        |
| `.ldata`   | mutable static heap objects                                    | DATA, READ, WRITE        |
| `.lrodata` | constant heap objects (literal strings, quoted constants)      | DATA, READ               |
| `.llayout` | layout/class descriptors                                       | DATA, READ               |
| `.lroots`  | root table (section 6.1)                                       | DATA, READ               |
| `.lgcmap`  | pointer maps / stack maps (section 7)                          | DATA, READ               |
| `.ldebug`  | line/variable debug info (optional)                            | DATA, READ, DISCARDABLE  |
| `.lfasl`   | FASL header record (FASL files only; FASL.md 4)                | DATA, READ               |
| `.linit`   | load-time action stream (FASL files only; FASL.md 8)           | DATA, READ               |
| `.lsrcmap` | source-location info (FASL files only; optional; FASL.md 3)    | DATA, READ, DISCARDABLE  |
| `.lstrtab` | optional extra string pool (FASL files; FASL.md 3)             | DATA, READ, DISCARDABLE  |

¹ Code components hold mutable boxed words (constants, fdefn caches), so the
component is READ|WRITE or the boxed header region is split into a data
section; implementations that need W^X place the boxed region in `.ldata`
and have code reference it via RIP-relative addressing.

The loaded **immobile space** is the union of `.ltext`, `.lsym`, `.lfdefn` and
`.llayout`; the loaded **static space** holds `.ldata` and `.lrodata` (GC.md
2.1). Neither is ever moved; both are scanned as roots via cards, and immobile
space is additionally mark-swept on full GCs (GC.md 6.9).
Sections must be page-aligned (GC.md `PAGE_BYTES`) in the final image.

## 5. Auxiliary Record Formats

Each aux record is 18 bytes. The first byte of every Lisp aux record is a
**record tag** so that `number_of_aux > 1` chains can be parsed
unambiguously. Fields are little-endian and packed. `u8[n]` pads to 18 bytes.

| Tag    | Record               | Used by kinds          |
|--------|----------------------|------------------------|
| `0x01` | OBJECT-INFO          | 0x01, 0x03-0x07       |
| `0x02` | FUNCTION-INFO        | 0x02                  |
| `0x03` | GC-INFO              | 0x02, 0x03, 0x05, 0x06 |
| `0x04` | NAME-EXTENSION       | any (long Lisp names) |
| `0x05` | LAYOUT-INFO          | 0x06                  |
| `0x06` | ROOT-INFO            | 0x07                  |
| `0x07` | WEAK-LINK            | undefined/weak refs   |
| `0x08` | SAFEPOINT-INFO       | 0x08                  |
| `0x09` | PACKAGE-INFO         | 0x09                  |

Order: the first aux record is always the one for the owning kind (OBJECT-INFO
or FUNCTION-INFO), followed by GC-INFO, then any extension records.

### 5.1 OBJECT-INFO (tag `0x01`)

Describes a heap-resident object that the symbol names.

```c
struct aux_object_info {      // 18 bytes
    uint8_t  tag;             // 0x01
    uint8_t  lowtag;          // 4-bit lowtag in low nibble (0x7, 0x3, 0xB, 0xF)
    uint8_t  widetag;         // object widetag (OBJECT-LAYOUT.md section 2.3); 0 for cons
    uint8_t  flags;           // bit0 CONSTANT (read-only), bit1 PINNED (never moves),
                              // bit2 WEAK-ROOT, bit3 THREAD-LOCAL-TEMPLATE,
                              // bit4 ADDRESS-SENSITIVE
    uint32_t size_bytes;      // total object size, aligned to 16
    uint32_t aux_ref;         // symbol-table index of layout (kind 0x06), or 0
    uint8_t  generation;      // initial generation: 0xFF = PSEUDO_STATIC (static space), 0xFD = IMMOBILE, else 0..5
    uint8_t  reserved[3];
};
```

The `size_bytes` field lets tools and the GC walk a section as a sequence of
objects without decoding every header. `aux_ref` for instances refers to the
layout symbol; for vectors it is 0.

### 5.2 FUNCTION-INFO (tag `0x02`)

```c
struct aux_function_info {    // 18 bytes
    uint8_t  tag;             // 0x02
    uint8_t  arg_kind;        // 0 fixed, 1 optional, 2 rest, 3 key, 4 mixed
    uint8_t  min_args;
    uint8_t  max_args;        // 0xFF = unlimited (&rest)
    uint32_t code_component;  // symbol-table index of the owning code component (kind 0x03)
    uint32_t xep_size;        // bytes from entry to end of function body
    uint32_t frame_size;      // bytes of fixed frame (multiple of 16); 0 = frameless leaf
    uint8_t  flags;           // bit0 CLOSURE-TEMPLATE, bit1 TAIL-CALLS, bit2 DX-ALLOC,
                              // bit3 NO-GC-POINTS (leaf, never calls/allocates)
    uint8_t  reserved;
};
```

Also standard COFF: set `type`'s high byte to `0x20` so `dumpbin /symbols`
reports a function, and optionally emit the usual `.bf/.ef` function-delimiter
symbols (`storage_class = 101`) for debugger compatibility. Those delimiters
are separate non-Lisp symbols (kind `0x00`).

### 5.3 GC-INFO (tag `0x03`)

Tells the collector how to trace the object or code the symbol names.

```c
struct aux_gc_info {          // 18 bytes
    uint8_t  tag;             // 0x03
    uint8_t  scan_kind;       // see table below
    uint16_t boxed_words;     // leading boxed words (code: header+constants count)
    uint32_t map_rva;         // section-relative offset into .lgcmap, or 0
    uint32_t map_length;      // bytes of map data
    uint32_t reserved32;      // formerly card_hint; the card table is always all-dirty at load (BOOT.md 5.2), so no per-object card state exists
    uint16_t reserved;
};
```

`scan_kind`:

| Value | Meaning                                                              |
|-------|----------------------------------------------------------------------|
| 0     | **None**: object holds no pointers (unboxed data)                    |
| 1     | **All boxed**: every word after the header is a tagged descriptor    |
| 2     | **Bitmap**: `map_rva` points to a bitmap of tagged words (1 = tagged); `boxed_words` is its bit length |
| 3     | **Layout**: use the referenced layout's bitmap (instances)           |
| 4     | **Code**: boxed prefix of `boxed_words` words; remainder is machine code; the `.lgcmap` record carries fixups and safepoint maps (section 7.3) |
| 5     | **Vector**: header+length, then boxed elements                       |
| 6     | **Weak**: object needs weak handling (GC.md 8)                       |
| 7     | **Custom**: runtime-registered scavenger identified by `map_rva`     |

### 5.4 NAME-EXTENSION (tag `0x04`)

Supplies metadata too large for the symbol name field:

```c
struct aux_name_extension {   // 18 bytes
    uint8_t  tag;             // 0x04
    uint8_t  package_id;      // index into the package table (0xFF = none)
    uint16_t flags;           // bit0 SPECIAL, bit1 CONSTANT, bit2 ALWAYS-BOUND,
                              // bit3 GLOBAL, bit4 EXPORTED, bit5 KEYWORD, bit6 MACRO,
                              // bit7 SPECIAL-OPERATOR
    uint32_t plist_ref;       // symbol index of a static plist object, or 0
    uint32_t docstring_ref;   // string-table offset of the doc string, or 0
    uint32_t tls_index;       // thread-local-storage index (REGISTERS.md 2); 0 if none
};
```

### 5.5 LAYOUT-INFO (tag `0x05`)

For kind `0x06` layout symbols (structure/class descriptors):

```c
struct aux_layout_info {      // 18 bytes
    uint8_t  tag;             // 0x05
    uint8_t  depth;           // inheritance depth
    uint16_t slot_count;      // number of slots
    uint32_t bitmap_rva;      // offset in .lgcmap of the tagged-slot bitmap
    uint32_t parent_ref;      // symbol index of parent layout (or 0)
    uint32_t layout_id;       // index into the static layout_table, stored in instance headers (OBJECT-LAYOUT.md 6); never an address
    uint8_t  flags;           // bit0 PURE, bit1 FROZEN, bit2 HAS-RAW-SLOTS
    uint8_t  reserved;
};
```

The bitmap has one bit per instance slot (slot 0 = first word after the
header); 1 = tagged descriptor, 0 = raw. Bitmaps longer than 32 slots are
stored in `.lgcmap` as little-endian `u64` words.

### 5.6 ROOT-INFO (tag `0x06`)

For kind `0x07` root symbols: individually registered words the GC must treat as
roots (static special variable values, runtime globals).

```c
struct aux_root_info {        // 18 bytes
    uint8_t  tag;             // 0x06
    uint8_t  root_kind;       // 0 strong, 1 weak, 2 ephemeron-key, 3 thread-template
    uint8_t  word_count;      // number of consecutive tagged words at the symbol's address (1..255)
    uint8_t  flags;           // bit0 IMMOBILE-TARGET (referent never moves)
    uint32_t reserved32;      // formerly card_index; cards are addressed directly (GC.md 4.2), nothing precomputed
    uint8_t  reserved[10];
};
```

### 5.7 WEAK-LINK (tag `0x07`)

Supports lazy/optional linking (e.g. an fdefn for a function defined in a
separately loaded module). Paired with `storage_class = 105`
(WEAK_EXTERNAL):

```c
struct aux_weak_link {        // 18 bytes
    uint8_t  tag;             // 0x07
    uint8_t  search;          // 1 no-library, 2 library, 3 alias (COFF values)
    uint16_t reserved;
    uint32_t default_index;   // symbol-table index used if unresolved
                              // (e.g. the UNDEFINED-FUNCTION trampoline)
    uint8_t  pad[10];
};
```

### 5.8 SAFEPOINT-INFO (tag `0x08`)

For kind `0x08` labels (return points, loop back-edges, call sites):

```c
struct aux_safepoint_info {   // 18 bytes
    uint8_t  tag;             // 0x08
    uint8_t  kind;            // 0 call-return, 1 allocation, 2 loop-poll, 3 trap
    uint16_t live_slots;      // number of live tagged frame slots at this point
    uint32_t stackmap_rva;    // offset in .lgcmap of the frame bitmap
    uint32_t code_component;  // symbol index of owning component
    uint32_t reserved;
    uint16_t pad;
};
```

### 5.9 PACKAGE-INFO (tag `0x09`)

For kind `0x09` package markers; the symbol's name is the package name:

```c
struct aux_package_info {     // 18 bytes
    uint8_t  tag;             // 0x09
    uint8_t  package_id;      // index into the package table (the value NAME-EXTENSION.package_id refers to)
    uint16_t flags;           // bit0 LOCK, bit1 KEYWORD-PACKAGE, bit2 IMPLEMENTATION
    uint32_t uses_ref;        // string-table offset of a NUL-separated list of used package names, or 0
    uint32_t nicknames_ref;   // string-table offset of a NUL-separated list of nicknames, or 0
    uint32_t shadows_ref;     // string-table offset of a NUL-separated list of shadowing symbol names, or 0
    uint16_t reserved;
};
```

The loader creates the package if absent (or checks that `flags` and `uses`
agree if it exists); `package_id` values are assigned per image and are
remapped through the package table when a FASL is linked.
## 6. Root Tables

### 6.1 `.lroots` section

A flat array of 16-byte entries, one per registered root range, created by the
linker from kind-`0x07` symbols plus roots implied by section contents:

```c
struct root_entry {           // 16 bytes
    uint64_t address;         // image-relative address (ADDR64 relocation applies)
    uint32_t word_count;
    uint8_t  root_kind;
    uint8_t  flags;
    uint16_t reserved;
};
```

At startup the loader relocates addresses, then the GC's *static roots*
phase (GC.md 6.1 step 3) iterates this table calling `evacuate` on each word.
Static sections (`.lsym`, `.lfdefn`, `.ldata`) additionally act as old-space
pages whose dirty cards (GC.md 4) are scavenged; `.lroots` enumerates only
words that live *outside* those sections (e.g. runtime C globals).

### 6.2 Thread templates

Symbols with `root_kind = 3` identify per-thread state (TLS area layout,
REGISTERS.md 2). The GC scans each thread's TLS area using the template's
`word_count` and tagged-bit map.

## 7. Pointer Maps in `.lgcmap`

`.lgcmap` is a packed byte stream of records referenced by `map_rva`. All
offsets are section-relative; relocations apply (`ADDR32NB`) when a field
refers to other sections.

### 7.1 Bitmaps

```
u32 bit_count
u64 words[ceil(bit_count / 64)]     ; bit i = 1 => word i is a tagged descriptor
```

Used for instance layouts, `scan_kind = 2` objects, and frame maps.

### 7.2 Frame (stack) maps

Since REGISTERS.md has no callee-saved registers, every live Lisp value
across a call is in a frame slot. A frame map lists which slots are tagged:

```
u16 frame_words           ; slots from RBP-8 downward
u16 flags                 ; bit0 HAS-DX-OBJECTS
bitmap tagged_slots       ; bit i => slot at [RBP - 8*(i+1)] is a descriptor
```

Because stacks are scanned **conservatively** (GC.md 6.2), frame maps are
*optional refinements*: if present, the collector may scan the frame precisely
(and therefore unpin objects referenced only through dead/raw slots); if
absent, all words are treated as ambiguous roots. Return addresses are located
by walking RBP chains; each return address is resolved to a code component via
the symbol table (section 8.1) and to a `kind 0x08` label via its offset.

### 7.3 Code component maps

For `scan_kind = 4`:

```
u32 boxed_bytes                      ; length of the boxed prefix (header..constants)
u32 fixup_count
fixup[fixup_count]:                  ; absolute/PC-relative references inside machine code
    u32 offset                       ; byte offset within the component
    u8  kind                         ; 0 abs64, 1 rel32, 2 abs32, 3 rel32-to-fdefn-entry
    u8  reserved[3]
    u32 target_symbol                ; symbol-table index of the referent
u32 safepoint_count
safepoint[safepoint_count]:          ; sorted by pc_offset for binary search
    u32 pc_offset                    ; offset of the return address within the component
    u32 stackmap_rva                 ; frame map (7.2) valid at this pc, or 0
```

The fixup list exists only for **core rebase** (SAVE-RESTORE.md 4.7); the GC
never uses it, because code never moves (GC.md 6.6 item 5). On rebase each
`abs64`/`abs32` fixup gets `+delta`; `rel32` fixups to targets in other
sections need no change when all spaces shift together; fixups to the
component's own interior need no change.

### 7.4 Return-address lookup

To interpret a stack word `w` as a return address (and to mark its component):
1. binary-search the **sorted code-symbol index** (section 8.1) for the
   `kind 0x03` symbol with the greatest address `<= w`;
2. verify `w < address + size_bytes`;
3. compute `pc_offset = w - address` and binary-search that component's
   safepoint list. (Return addresses mark their component in immobile space,
   GC.md 6.9; nothing is pinned. "Safepoint" here means a return-point map
   entry, not a polled safepoint.)

## 8. Runtime Indexes Built from the Table

At load time the runtime builds in-memory indexes from the COFF table; the file
need not store them.

### 8.1 Address index

A sorted array of `(address, size, symbol_index)` for kinds `0x02`, `0x03`,
`0x05`, `0x06`, supporting:
- conservative-root validation for objects in static/immobile sections,
- return-address resolution (section 7.4),
- backtraces and `disassemble`.

### 8.2 Name index

A hash table from `(package, name)` to symbol index, used by the linker/loader,
`find-symbol`, and `fdefinition`. Interning at runtime for static symbols
consults this table first.

### 8.3 Symbol-object binding

For each `kind 0x01` symbol, the loader checks the static symbol object in
`.lsym` against the COFF entry: header widetag = symbol, name slot points to the
string whose content equals the COFF name, and TLS index equals the
NAME-EXTENSION value. Mismatches abort the load.

## 9. Relocations for Lisp Data

Heap words that contain pointers use standard relocations so the linker and
loader fix them up with no Lisp-specific code:

| Situation                                             | Relocation          |
|-------------------------------------------------------|---------------------|
| Tagged pointer slot to another object (static data)   | `IMAGE_REL_AMD64_ADDR64`; the addend (stored in the slot) is the **lowtag** (`1111`, `0111`, ...) |
| Code `call` to a function / fdefn entry               | `IMAGE_REL_AMD64_REL32` |
| Code reference to a constant in the boxed prefix      | `REL32` (RIP-relative) |
| Image-relative tables (`.lgcmap` offsets, `.lroots`)  | `ADDR32NB`          |
| 32-bit absolute reference (immobile/static < 4 GiB)   | `ADDR32`            |

Because `ADDR64` relocations treat the existing slot contents as an addend, the
lowtag is carried in the unrelocated word and survives linking; the
loader/linker adds the target's final address (which is 16-byte aligned, so
low 4 bits remain the lowtag).

The set of `ADDR64` relocations in a section is also a **precise list of
pointer slots** for that section; a tool may derive GC bitmaps from it as
a verification cross-check (every relocated slot must be marked tagged
in the object's map).

## 10. Worked Example

Source: a global function `(defun square (x) (* x x))` in package `DEMO`, a
special variable `*count*`, and a static structure instance `*origin*` of
structure `POINT` with slots `x`, `y` (both fixnums) and `tag` (a raw
64-bit integer).

Symbol table (indices illustrative):

| Idx | Name              | Value (offset) | Sect | Type     | Class | Aux |
|-----|-------------------|----------------|------|----------|-------|-----|
| 0   | `.ltext`          | 0              | 1    | 0        | 104 (SECTION) | 1 (standard section aux) |
| 2   | `DEMO::SQUARE`    | 0x0040         | 1    | 0x2002   | 2     | 2: FUNCTION-INFO, GC-INFO(kind 4) |
| 5   | `DEMO::SQUARE-CODE` | 0x0000       | 1    | 0x0003   | 3     | 2: OBJECT-INFO, GC-INFO |
| 8   | `DEMO::SQUARE-RET1` | 0x0072       | 1    | 0x0008   | 6     | 1: SAFEPOINT-INFO |
| 10  | `DEMO::*COUNT*`   | 0x0000         | 2 (`.lsym`) | 0x0001 | 2 | 2: OBJECT-INFO, NAME-EXTENSION(SPECIAL, tls_index=0x18) |
| 13  | `DEMO::POINT`     | 0x0000         | 3 (`.llayout`) | 0x0006 | 2 | 2: OBJECT-INFO, LAYOUT-INFO |
| 16  | `DEMO::*ORIGIN*`  | 0x0000         | 4 (`.ldata`) | 0x0005 | 2 | 2: OBJECT-INFO(lowtag 0x3, aux_ref=13), GC-INFO(scan_kind 3) |

`POINT` layout: `slot_count = 3`, bitmap `0b011` (slots 0 and 1 tagged,
slot 2 raw). Collector behavior for `*ORIGIN*`: `scan_kind = 3` -> read the
bitmap from symbol 13 -> evacuate slots `x` and `y`, skip `tag`.

`DEMO::SQUARE`'s FUNCTION-INFO: `min_args = max_args = 1`, `frame_size = 16`.
The call in some other function to `SQUARE` is an `IMAGE_REL_AMD64_REL32`
relocation against the **fdefn** symbol's raw-address slot (kind `0x04`), so
redefinition updates only the fdefn.

## 11. Producing and Consuming the Table

### 11.1 Emitter (compiler/assembler)

1. Lay out sections; assign each object/function an offset.
2. Create section symbols and Lisp symbols; emit aux records in the order of
   section 5. Compute `number_of_aux` (count in the symbol; each aux record
   consumes one slot of `NumberOfSymbols`).
3. Emit relocations for every pointer slot and code reference (section 9).
4. Emit `.lgcmap` bitmaps, frame maps, code maps; patch `map_rva` fields (use
   `ADDR32NB`-style relocation against the `.lgcmap` section symbol).
5. Build the string table; patch long-name offsets.
6. Write headers with final `PointerToSymbolTable` and `NumberOfSymbols`.

### 11.2 Loader / linker

1. Map sections to their final addresses (page-aligned, GC.md 2.1).
2. Apply relocations (ADDR64 with lowtag addends; REL32; ADDR32NB).
3. Resolve undefined symbols by name index; for WEAK_EXTERNAL use
   `default_index`.
4. Register `.ldata`/`.lrodata` with the GC page table as **PSEUDO_STATIC**
   pages and `.ltext`/`.lsym`/`.lfdefn`/`.llayout` as **IMMOBILE** pages
   (GC.md 5.1); cards start dirty (BOOT.md 5.2) so the first collection
   scans them, then the GC cleans them.
5. Build address and name indexes (section 8); validate symbol-object
   bindings; process `.lroots`.

### 11.3 Validation checklist

- Every symbol's `value` lies within its section and is 16-byte aligned for
  kinds 0x01-0x07.
- `number_of_aux` matches the records actually emitted; aux chains stay inside
  the table; the first byte of each aux record is a defined tag.
- Every object's `size_bytes` matches its header-derived size.
- Every `ADDR64` relocated slot is marked tagged in its owner's map.
- Layout bitmaps have exactly `slot_count` meaningful bits.
- Code components' `boxed_bytes` is a multiple of 8 and <= component size;
  safepoint tables are sorted.
- No two symbols with the same `(package, name)` and kind in the same
  namespace unless one is `WEAK_EXTERNAL`.

## 12. Compatibility Notes

- **Stripping**: `strip`-style tools that drop STATIC symbols would remove GC
  information; mark Lisp symbols with storage class EXTERNAL or keep `.lgcmap`
  self-contained (section 5.3 references are to `.lgcmap`, not to the
  symbol, so only the aux-record-driven *discovery* is lost).
- **Debug formats**: CodeView/DWARF sections may coexist; Lisp aux records do
  not conflict with `.debug$S`.
- **PE images**: in a linked PE image the COFF symbol table may be absent
  (`PointerToSymbolTable = 0`); a Lisp image must retain it, or emit an
  equivalent copy in an `.lsymtab` section using the same 18-byte format.
- **Versioning**: a `.lver` section (u32 major, u32 minor) records the
  schema version; readers reject a larger major version.
