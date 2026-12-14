# FASL Files as COFF Object Files

A FASL (fast-load) file is the compiled form of a Lisp source file. In this
system a FASL file **is a COFF object file** (AMD64, `Machine = 0x8664`) using
the unified Lisp/COFF symbol table defined in COFF.md. A *linking loader*
maps its sections into memory, resolves symbols, applies COFF relocations, and
registers GC metadata. No bytecode interpreter for a separate FASL opcode
stream is needed for ordinary definitions: code and data are already in final
heap-object form (OBJECT-LAYOUT.md) and only need relocation.

For things that cannot be expressed as static data and relocations (running
top-level forms, interning symbols at load time, constructing objects with
`make-load-form`), the FASL contains a small **load-time action stream**
(section 8).

Related documents: OBJECT-LAYOUT.md (object formats), REGISTERS.md (calling
convention), GC.md (collector), COFF.md (symbol table, aux records, section
names).

## 1. Goals

- **Valid COFF**: `dumpbin`, `objdump`, and `lld-link` can parse, list, and
  disassemble a FASL. File extension: `.fasl` (conventionally; content is COFF).
- **Zero-parse loading** for the common case: sections are copied/mapped and
  relocated; heap objects are already in their final format.
- **Linking loader**: undefined symbols (functions, variables, layouts,
  symbols from other packages) are resolved at load time by name; relocations are
  patched by the loader.
- **Relocatable into a moving heap**: loaded objects are placed in the dynamic
  space (generation 0, or the static space when PSEUDO-STATIC is set) and
  code, symbols, fdefns and layouts in immobile space,
  and all pointer slots are tracked so the GC can trace them (GC.md).
- **Concatenable**: FASL files may be concatenated at the file level
  (a "bundle"); each COFF image is self-describing (section 11).

## 2. File Structure

```
+--------------------------------+ offset 0
| COFF file header (20 bytes)    |
+--------------------------------+
| Section headers (40 B each)    |
+--------------------------------+
| Section raw data               |   .ltext .lsym .lfdefn .ldata .lrodata
|   (including relocation tables)|   .llayout .lroots .lgcmap .lfasl ...
+--------------------------------+
| Symbol table (18 B records)    |   PointerToSymbolTable
+--------------------------------+
| String table                   |   immediately follows the symbol table
+--------------------------------+
```

Standard COFF header fields are as in COFF.md 2.1. For a FASL:

| Field                  | Value                                              |
|------------------------|----------------------------------------------------|
| Machine                | `0x8664`                                           |
| Characteristics        | `0x0004` (LINE_NUMS_STRIPPED) \| `0x0020` (LARGE_ADDRESS_AWARE); not EXECUTABLE_IMAGE |
| TimeDateStamp          | compile time; `0` for reproducible builds          |
| SizeOfOptionalHeader   | 0 (object file)                                    |

All section `VirtualAddress` fields are 0 (object file); the loader assigns
addresses. Sections are 16-byte aligned (`IMAGE_SCN_ALIGN_16BYTES`), or
page-aligned when they contain large objects.

## 3. Sections

Sections defined in COFF.md section 4 are reused unchanged. FASL-specific
sections are added:

| Section     | Contents                                                        | Flags                         |
|-------------|-----------------------------------------------------------------|-------------------------------|
| `.lfasl`    | **FASL header record** (section 4); always section 1            | DATA, READ                    |
| `.ltext`    | code components                                                 | CODE, EXECUTE, READ (boxed prefix placement: COFF.md 4, note 1) |
| `.lsym`     | static symbol objects for symbols *defined* by this file        | DATA, READ, WRITE             |
| `.lfdefn`   | fdefns for functions defined or referenced                      | DATA, READ, WRITE             |
| `.ldata`    | mutable heap objects (vectors, structures, conses, strings)     | DATA, READ, WRITE             |
| `.lrodata`  | constant heap objects                                           | DATA, READ                    |
| `.llayout`  | layout descriptors for structures/classes defined here          | DATA, READ                    |
| `.lroots`   | root table (COFF.md 6.1)                                        | DATA, READ                    |
| `.lgcmap`   | pointer bitmaps, frame maps, code maps (COFF.md 7)              | DATA, READ                    |
| `.linit`    | **load-time action stream** (section 8)                         | DATA, READ                    |
| `.lsrcmap`  | source-location and debug info (optional)                       | DATA, READ, DISCARDABLE       |
| `.lstrtab`  | optional string pool for docstrings/names beyond the COFF string table | DATA, READ, DISCARDABLE |

Sections that are empty are omitted. Each section's relocation table is
standard COFF (10-byte entries; section 6).

## 4. The FASL Header (`.lfasl`)

A fixed-format record, 64 bytes, at offset 0 of the `.lfasl` section.

```c
struct fasl_header {          // 64 bytes
    char     magic[8];        // "\x7FLFASL\0": 7 characters plus one NUL pad; visible with `strings`
    uint16_t version_major;   // schema version; loader rejects greater major
    uint16_t version_minor;
    uint32_t flags;           // see below
    uint32_t feature_hash;    // hash of the *features* list affecting codegen
    uint32_t layout_hash;     // hash of OBJECT-LAYOUT constants (widetags, lowtags)
    uint32_t abi_hash;        // hash of REGISTERS.md conventions
    uint64_t source_mtime;    // source file mtime (seconds since epoch), 0 if unknown
    uint32_t source_name;     // string-table offset of the source path
    uint32_t compiler_id;     // string-table offset of the compiler version string
    uint32_t init_count;      // number of top-level init actions in .linit
    uint32_t reserved;
    uint32_t section_digest;  // CRC-32 of all non-debug section contents
    uint32_t reserved2;
};
```

`flags`:

| Bit | Name              | Meaning                                                        |
|-----|-------------------|----------------------------------------------------------------|
| 0   | (reserved)        | formerly IMMOBILE; code, symbols, fdefns and layouts are *always* immobile (7.2). Must be 0 |
| 1   | PSEUDO-STATIC     | place `.ldata`/`.lrodata` in static space (never moved, never swept; part of a core) |
| 2   | HAS-INIT          | `.linit` is present and must be run                            |
| 3   | CONSTANTS-COALESCED | constants were coalesced across the file (see 9.3)           |
| 4   | DEBUG-INFO        | `.lsrcmap` present                                             |
| 5   | PRE-RELOCATED     | image-relative; already assigned to a fixed base (core files)  |
| 6   | BUNDLE-MEMBER     | this FASL is part of a concatenated bundle (section 11)        |

The loader verifies `magic`, `version_major`, `feature_hash`, `layout_hash`,
and `abi_hash`; any mismatch aborts with a "FASL compiled for an incompatible
system" error. `section_digest` detects truncated/corrupt files before any
section is mapped.

The header is also exposed through the standard COFF symbol `FASL$HEADER`
(storage class STATIC, kind `0x00`) at offset 0 of `.lfasl`.

## 5. Symbols

The symbol table follows COFF.md. In a FASL the relevant roles are:

| Role                                  | COFF symbol                              |
|---------------------------------------|------------------------------------------|
| Defined function                      | kind `0x02`, EXTERNAL, in `.ltext`       |
| Code component                        | kind `0x03`, STATIC, in `.ltext`         |
| Defined global symbol object          | kind `0x01`, EXTERNAL, in `.lsym`        |
| fdefn for a defined/called function   | kind `0x04`, EXTERNAL (defined) or **undefined** (section 0) when only called |
| Defined structure layout              | kind `0x06`, EXTERNAL, in `.llayout`     |
| Static heap constant                  | kind `0x05`, STATIC, in `.ldata`/`.lrodata` |
| Referenced symbol/layout/fdefn from elsewhere | **undefined** symbol (section 0), EXTERNAL |
| Package marker                        | kind `0x09`                              |

### 5.1 Linking names

Symbol names use the naming scheme of COFF.md 3.2. Because a FASL is
position-independent with respect to the image, **names are the interface**:

| Entity                | Linking name                                   |
|-----------------------|------------------------------------------------|
| Symbol `PKG::FOO`     | `PKG::FOO`                                     |
| Function `PKG::FOO`   | `PKG::FOO` with kind `0x04` (fdefn) / `0x02`   |
| `(setf foo)` function | `(SETF PKG::FOO)`                              |
| Layout/class          | `PKG::FOO` with kind `0x06`                    |
| Special variable cell | `PKG::*VAR*` with kind `0x01`                  |

The same text may name several entities (a symbol, its function, its layout);
the **kind** in `type` disambiguates, and the loader's name index is keyed by
`(kind, name)`.

### 5.2 Defined vs. undefined

- A symbol with `section_number >= 1` is *defined*: the loader adds it to the
  global name index and (for kind `0x01`) makes it the unique symbol object
  for `PKG::NAME`. If the name already exists in the image, behavior depends on
  kind (section 7.3).
- A symbol with `section_number == 0` is *undefined*: the loader resolves it
  by name. Resolution failure is an error, except for `WEAK_EXTERNAL` symbols
  (COFF.md 5.7), whose `default_index` supplies a fallback such as the
  `UNDEFINED-FUNCTION` trampoline. Calls to functions not yet defined are
  *always* emitted as weak references to an fdefn, matching Lisp's late-binding
  semantics (the fdefn is created on demand by the loader if absent).

### 5.3 Uninterned and anonymous objects

Uninterned symbols, gensyms, and anonymous constants have no linking name. They
get STATIC symbols named `.L<n>` (so tools see them) that are **file-local**;
other FASLs cannot reference them. Within the file they are reached via
relocations against their STATIC symbol.

## 6. Relocations

Every section's relocations are standard COFF entries:
`VirtualAddress` (section-relative offset), `SymbolTableIndex`, `Type`.

| Type (AMD64)               | Use in a FASL                                              |
|----------------------------|------------------------------------------------------------|
| `ADDR64` (1)               | a tagged pointer slot in heap data; **addend = lowtag** stored in the slot (COFF.md 9) |
| `ADDR32` (2)               | 32-bit absolute (static or immobile targets only)          |
| `ADDR32NB` (3)             | image-relative tables (`.lgcmap`, `.lroots` offsets)       |
| `REL32` (4)                | `call`/`jmp`/RIP-relative operands in code                 |
| `SECREL` (0xB)             | offset within a section (e.g. within `.lgcmap`)            |

Two extra Lisp-specific meanings are expressed through standard types plus the
aux records of the target symbol:

1. **Tagged pointer**: `ADDR64` where the target symbol's OBJECT-INFO gives the
   lowtag. The slot's stored addend should equal that lowtag; the loader
   verifies.
2. **Function entry call**: `REL32` against an fdefn symbol points at the fdefn's
   `raw-addr` slot *indirectly* when emitted as `call [rip+disp]`, so the
   loader binds to the *slot*, not the function. Direct `call rel32`
   to a function is always permitted because all code is in immobile space.

Relocation processing order (section 7.4) ensures targets are placed before
they are referenced.

### 6.1 Relocations as the pointer map

The set of `ADDR64` relocations within an object's extent is exactly the set
of its **pointer slots that refer to other loaded objects**. Slots holding
immediates (fixnums, characters, single-floats) need no relocation. The
emitter additionally records every *tagged* slot (relocated or not) in the
object's bitmap (`.lgcmap`, COFF.md 7.1); the loader debug-verifies that each
relocated slot is marked tagged.

## 7. The Linking Loader

> **Status (2026-12-13, DECISIONS.md D97, D125).** CLC uses one `.text` section, REL32
> relocations and one unit entry, not `.linit`. For the embedded bundle the Lisp builder
> `boot-link` resolves symbols and computes the adjustments relative to the export thunks.
> Boot checks each member's CRC, copies the text and applies the adjustments. The runtime's
> genesis linker and `fasload` link later units in Lisp, using `genesis-resolve-name` to search
> the builder's directory of kernel exports and boot definitions.

### 7.1 Overview

```
load-fasl(path):
    1. map file; validate header (section 4)
    2. allocate memory for each section (7.2)
    3. copy raw data; zero BSS-like parts
    4. build local symbol addresses
    5. resolve undefined symbols (7.3)
    6. apply relocations (7.4)
    7. register GC metadata and static roots (7.5)
    8. flush instruction cache / mark code executable
    9. run .linit actions in order (section 8)
```

### 7.2 Placement

| Section group                      | Destination                                      |
|------------------------------------|--------------------------------------------------|
| `.ltext`                           | immobile space (always); non-moving; first-fit from the immobile free list (GC.md 6.9) |
| `.lsym`, `.lfdefn`, `.llayout`     | immobile space (symbols, fdefns, layouts are never moved) |
| `.ldata`, `.lrodata`               | dynamic space BOXED/UNBOXED pages (generation 0), or static space if PSEUDO-STATIC |
| `.lgcmap`, `.lroots`, `.linit`, `.lsrcmap` | loader-private memory; `.lgcmap` retained for the life of the code |
| `.lfasl`                           | not retained after loading                       |

Rules:
- Each object in `.ldata`/`.ltext` begins at a 16-byte boundary and is a whole
  object, so the loaded region is a valid heap segment (GC.md 7): the loader
  writes filler objects over any gaps and sets the page table entries
  (`bytes_used`, `gen`, `type`, `scan_start_offset`). Immobile pages get
  `gen = IMMOBILE`, static pages `PSEUDO_STATIC` (GC.md 2.2).
- Loaded dynamic-space data is placed in **generation 0** so it is traced
  normally; it is dirty-marked on all cards (the loader stores into it, and
  it is conservatively assumed to point to younger objects). Immobile and
  static data is not moved; its cards start dirty and are cleaned by the
  first GC (GC.md 4.4). Loader stores into old objects (symbol values, fdefn
  slots, code constants) take the normal card mark.
- Large objects are placed on their own page runs (GC.md 2.3).

### 7.3 Symbol resolution and redefinition

For each **defined** global symbol:

| Kind        | If name already present in the image                           |
|-------------|----------------------------------------------------------------|
| `0x01` symbol object | **Merge**: the existing symbol object wins. The FASL's static symbol is *forwarded*: relocations against it are redirected to the existing object. Flags (special, constant) and plist entries from NAME-EXTENSION are merged (conflicting constantness is an error). |
| `0x04` fdefn         | Merge likewise: one fdefn per function name; the loader later installs the new function into the existing fdefn (this is what "redefining a function" means). |
| `0x02` function / `0x03` code | New code is simply loaded; the fdefn's function slot is updated by the init stream (8.2), not by symbol resolution. |
| `0x06` layout        | **Compare**: if an existing layout has the same name, the definitions must be compatible (same slot count/bitmap/parent). If compatible, merge (use existing). If not, signal a "structure redefinition" condition, with a restart to continue with the new layout (instances of the old layout become obsolete). |
| `0x05` constants     | File-local unless EXTERNAL; no merging (optional coalescing by content for `.lrodata`). |

For each **undefined** symbol, look up `(kind, name)` in the global name index:
- found: bind to that address (adding the lowtag where needed);
- not found, kind `0x04` fdefn: create a fresh fdefn pointing at the
  undefined-function trampoline, register it, bind;
- not found, kind `0x01`: intern a new symbol object in the package named in the
  NAME-EXTENSION (or the package prefix of the name), then bind;
- not found, other kinds: error `undefined-linkage`, unless WEAK_EXTERNAL.

Package prefixes in names are resolved through the package table; a missing
package is created if the FASL carries a package marker record (kind `0x09`)
describing it, otherwise it is an error.

### 7.4 Applying relocations

Order of operations:
1. Assign final addresses to all defined symbols (section base + `value`).
2. Resolve undefined symbols (7.3) so every symbol has an address.
3. Process relocation tables for `.lsym`, `.lfdefn`, `.llayout`, `.ldata`,
   `.lrodata`, then `.ltext`, then metadata sections (`.lgcmap`, `.lroots`).
4. For each relocation:
   - `ADDR64`: `*(u64*)p = target_address + *(u64*)p` (the stored value is
     the lowtag/addend); assert result low nibble equals the intended lowtag.
   - `REL32`: `*(i32*)p = target_address + addend - (p + 4)`; abort if the
     displacement does not fit in 32 bits (code and its callees/fdefns must be
     within +/-2 GiB; guaranteed because code, fdefns and static data all
     lie within immobile + static space, which is below 2 GiB, GC.md 2.1).
   - `ADDR32` / `ADDR32NB`: analogous, with range checks.
5. After relocating code: flush the instruction cache (no-op on x86-64, but
   required hook for portability) and set page protections (RX for code).

All relocations are performed **before** any Lisp code from the FASL runs and
**before** a GC can occur (the loader holds the world lock, or the loaded data
is not yet reachable).

### 7.5 GC registration

After relocation:
1. Insert code components and static symbols into the address index (COFF.md 8.1).
2. Register `.lgcmap` data and layout bitmaps so scavenging dispatch finds them
   (`scan_kind` in each object's GC-INFO).
3. Add `.lroots` entries to the root set.
4. Add loaded dynamic-space pages to the page table (7.2); mark cards dirty.
5. Register finalizer/weak-object chains for objects flagged WEAK-ROOT.

### 7.6 Load atomicity

Loading is a critical section with respect to GC: allocation of target pages
and the page-table updates occur under the GC lock; the loader runs
pseudo-atomically while patching. If loading fails midway (undefined linkage,
corrupt data), the loader frees the allocated pages and removes any names it
added to the global index, leaving the image unchanged. Init actions (section 8)
run only after a successful link, outside this critical section, and failures
there are ordinary Lisp errors (partial effects of earlier init actions persist,
as with any failed `load`).

## 8. Load-Time Actions (`.linit`)

Some effects cannot be static data. `.linit` is a sequence of **actions** run in
order after linking. The stream is deliberately tiny and stack-based.

### 8.1 Format

```
u32 action_count (== fasl_header.init_count)
action[action_count]
```

Each action is:

```
u8  opcode
u8  operand_count
u32 operand[operand_count]     ; symbol-table indices, or immediate values
```

Operands that name objects are **COFF symbol-table indices** resolved to
descriptors at load time (the loader maintains the resolved address for every
symbol). Operands that are immediate integers are raw 32-bit values.

### 8.2 Opcodes

| Opcode | Name                | Operands                         | Effect |
|--------|---------------------|----------------------------------|--------|
| `0x01` | `DEFINE-FUNCTION`   | fdefn-sym, function-sym          | store function into the fdefn (updates `function` and `raw-addr`); run redefinition hooks |
| `0x02` | `SET-SYMBOL-VALUE`  | symbol-sym, value-sym            | set global value (or TLS-independent global) |
| `0x03` | `SET-SYMBOL-FUNCTION-PLIST` | symbol-sym, plist-sym    | install property list |
| `0x04` | `DEFINE-MACRO`      | symbol-sym, function-sym         | record macro function in symbol info |
| `0x05` | `DEFINE-LAYOUT`     | layout-sym                       | register structure/class layout with the class system (after the compatibility check in 7.3) |
| `0x06` | `PROCLAIM`          | form-sym                         | install a declaim/proclaim (special, inline, ftype, optimize) |
| `0x07` | `CALL-THUNK`        | function-sym                     | funcall a zero-argument compiled function (the general top-level form) |
| `0x08` | `PROVIDE-PACKAGE`   | package-marker-sym               | create/update a package, imports, exports |
| `0x09` | `IMPORT-EXPORT`     | package-sym, symbol-sym, flags   | import/export a symbol |
| `0x0A` | `SET-CAR` / `SET-SLOT` | object-sym, index, value-sym  | patch a slot for circular/shared structure not expressible by relocation (with card marking, GC.md 4.3) |
| `0x0B` | `FINALIZE-OBJECT`   | object-sym                       | e.g. `make-load-form` completion: run `initialize-instance` on a created instance |
| `0x0C` | `REHASH-TABLE`      | table-sym                        | mark a static hash table as needing rehash (address-sensitive keys) |
| `0x0D` | `RECORD-SOURCE`     | function-sym, srcmap-offset      | associate debug source info |
| `0x0E` | `REQUIRE-FEATURE`   | feature-keyword-sym              | abort load if the feature is absent (compile-time conditional leftovers) |
| `0x0F` | `PROVIDE`           | string-sym                       | `provide` a module name |
| `0xF0`      | `SET-SYMBOL-ADDRESS` (DJOS) | symbol-sym, data-sym  | set the global value to the raw address in the (relocated) data word, as a fixnum: a reference to a function's code that compiled code turns into a closure with `entry-closure` (COLD.md 6.8) |
| `0xF1-0xFF` | reserved for implementation use |        |        |

The compiler turns each top-level form into one or more actions: `defun` ->
`DEFINE-FUNCTION`; `defvar`/`defparameter` -> `SET-SYMBOL-VALUE` (guarded
by "if unbound" for `defvar`, implemented as a thunk); `defstruct` -> layout +
`DEFINE-LAYOUT`; `defmacro` -> `DEFINE-MACRO`; arbitrary forms ->
`CALL-THUNK` of a compiled anonymous function in `.ltext`.

The interim warm loader (COLD.md 6.8) implements `DEFINE-FUNCTION`,
`SET-SYMBOL-VALUE` (fixnum, NIL or T values), `CALL-THUNK` and
`SET-SYMBOL-ADDRESS`. Its `DEFINE-FUNCTION` takes a third, immediate operand:
the function's signature (parameter count, plus `(required + 1) * 65536` when
it has `&optional` parameters). It names the fdefn by an undefined kind-`0x04`
symbol, which the loader interns, because there is no `.lfdefn` yet.

### 8.3 Ordering and errors

Actions execute strictly in source order, matching `load` semantics for a
source file. Errors invoke the normal Lisp condition system; the loader
binds `*load-pathname*`, `*load-truename*`, and `*package*`/`*readtable*`
(restored on exit) around the run. `eval-when` effects that belong to
`:load-toplevel` are the only ones present.

## 9. Heap Objects in a FASL

### 9.1 Static objects

Literal objects (strings, vectors, conses, bignums, double-floats, ratios,
structure instances created via `make-load-form` of "pure" forms) are emitted
exactly as they exist in memory (OBJECT-LAYOUT.md): header word, length, payload,
16-byte alignment. Their embedded pointers carry `ADDR64` relocations against
the pointed-to object's symbol (usually a STATIC `.L<n>` symbol) with the
lowtag as addend. Immediates are stored directly.

Rules for emitted objects:
- Every object lies wholly inside one section; sections walk as a sequence of
  objects (COFF.md 5.1 `size_bytes` lets tools skip).
- Conses live in a run of 16-byte cells with no header (GC.md: cons pages); the
  emitter keeps conses contiguous within `.ldata` so the loader can mark them
  with the CONS page type.
- Generation field in OBJECT-INFO is 0 unless PSEUDO-STATIC (0xFF) or immobile (0xFD).
- Strings carry the trailing NUL; `base-char` vs `character` representation is
  chosen from the content.

### 9.2 Symbols

A symbol referenced but not defined by the file is an **undefined** kind-`0x01`
COFF symbol; the code references it through an `ADDR64` (data slot, tagged
`1111`) or as a constant in a code component's boxed prefix. Symbols *defined*
(first interned) by the file get an `.lsym` object whose `name` slot points to
a string object, `package` slot to the package marker, and `value` slot to the
unbound marker (or an initial constant value).

### 9.3 Coalescing and sharing

When `CONSTANTS-COALESCED` is set, `equal`-comparable immutable constants
(strings, numbers, `eql` lists of constants) appear once in `.lrodata` and are
shared by relocations. Per CLHS 3.2.4, coalescing is permitted for literal
constants of the same file; it must **not** merge across mutable objects or
across files.

### 9.4 Circular and shared structure

Because relocations name symbols, any graph (including circular lists and
structures sharing substructure) is representable directly: each node is an
object with relocated pointer slots. No separate "back-patching" opcodes are
needed; `SET-SLOT` (8.2) exists only for objects created at load time by
`make-load-form`.

## 10. Code Components in a FASL

A code component (OBJECT-LAYOUT.md 9.1) occupies a region of `.ltext`:

```
+------------------------------+
| code header (boxed, 16B-aligned)
| boxed constants ...          |  <- ADDR64 relocations (symbols, fdefns, constants)
+------------------------------+
| simple-fun header(s)         |
| machine code                 |  <- REL32 relocations (calls via fdefn slots,
|                              |     RIP-relative constant refs, static data)
+------------------------------+
```

- Header slots such as `debug-info` are relocated like any pointer; the
  `entry-points` of simple-funs are **component-relative** and need no
  relocation. Absolute entry addresses stored in function headers
  (OBJECT-LAYOUT.md 9.2 "entry point") use `ADDR64` against the function
  symbol with addend equal to the entry offset (the target is untagged
  here).
- **Calls to global functions** use `call [rip+disp32]` through the target's
  fdefn `raw-addr` slot with a `REL32` relocation against the fdefn symbol
  (adjusted by the loader to point at the slot offset, via addend). Calls to
  functions in the same component use fixed offsets and need no relocation.
- **Fixup list** (COFF.md 7.3) in `.lgcmap` duplicates the relocation
  information needed to *rebase* the component when a saved core is restored at
  a different arena base (SAVE-RESTORE.md 4.7); the GC never moves code. The
  loader generates it from the COFF
  relocations if the emitter omitted it.
- The component's `size_bytes`, `boxed_bytes`, and safepoint table let the GC
  and the debugger interpret return addresses (COFF.md 7.4).

## 11. Bundles (Concatenated FASLs)

Several FASLs may be concatenated (`cat a.fasl b.fasl > c.fasl`). Since a COFF
file does not self-delimit in a stream, each member is preceded by a **bundle
frame** of 16 bytes:

```
char     magic[4]   = "LFB1"
uint32_t length     ; size in bytes of the following COFF member
uint32_t index      ; member index (0-based)
uint32_t crc32      ; CRC-32 of the member bytes
```

and `flags` bit 6 (BUNDLE-MEMBER) is set in each member's header. A file that
begins directly with a COFF `Machine` field (`0x8664`) is a single, unbundled
FASL. The loader auto-detects by the first four bytes. Members load in index
order, each fully linked and initialized before the next (so later members may
depend on earlier ones). A bundle may be restricted to link-only (`load` no init)
for cores.

## 12. Cores and Pre-relocated Images

A **core** (saved image) is produced by loading FASLs into a fresh heap,
collecting, then writing the heap sections as a COFF/PE image with
PRE-RELOCATED set and fixed base addresses. Relocations are retained for ASLR
(`.reloc`-style `ADDR64` list) but all symbols are resolved, and the
auxiliary GC data from loaded FASLs is merged into the core's `.lgcmap` and
`.lroots`. Because the core uses the same COFF.md schema, the same loader code
maps it.

## 13. Compiler Output Procedure

For `(compile-file "foo.lisp")`:

1. Read and macroexpand forms; classify top-level forms.
2. For each function/lambda: compile to a code component (machine code +
   constants), record relocations and safepoint/fixup maps.
3. Coalesce constants; lay out `.ldata`/`.lrodata` objects.
4. Create symbols: defined (symbols, fdefns, layouts, functions) and undefined
   (everything referenced). Assign kinds and aux records (COFF.md 5).
5. Build `.linit` actions in source order.
6. Emit section data, relocation tables, `.lgcmap`, `.lroots`.
7. Write COFF header, symbol table, string table; compute `section_digest`;
   write `.lfasl`.
8. Write output atomically: write to `foo.fasl.tmp`, then rename.

## 14. Error Handling and Validation

Loader errors (all signalled as Lisp conditions before any init action, unless
noted):

| Condition                  | Cause                                              |
|----------------------------|----------------------------------------------------|
| `fasl-format-error`        | bad magic, truncated file, bad section/symbol/aux structure, digest mismatch |
| `fasl-version-error`       | `version_major` too new                            |
| `fasl-incompatible-error`  | feature/layout/ABI hash mismatch                   |
| `undefined-linkage`        | unresolved non-weak symbol                         |
| `relocation-overflow`      | REL32/ADDR32 displacement out of range             |
| `layout-conflict`          | incompatible structure redefinition (continuable)  |
| `symbol-conflict`          | constantness/package conflict on merge             |
| `fasl-init-error`          | error in `.linit` action (ordinary condition)      |

Validation checklist (COFF.md 11.3 plus):
- `.lfasl` is section 1 and `FASL$HEADER` resolves to it.
- `init_count` equals the number of actions parsed; every operand index is a
  valid symbol index.
- Every relocation offset lies inside its section and is 8-byte aligned for
  `ADDR64`.
- Every `ADDR64` target has OBJECT-INFO, and the stored addend equals its
  lowtag (or the declared entry-offset convention for function entries).
- Objects in each loaded section parse into whole objects covering the
  section exactly (fillers included).

## 15. Worked Example

`foo.lisp` in package `DEMO`:

```lisp
(in-package :demo)
(defvar *count* 0)
(defun square (x) (* x x))
(defun bump () (incf *count*) (square *count*))
```

Resulting `foo.fasl` (COFF), abbreviated:

Sections: `.lfasl`, `.ltext` (code component with `SQUARE` and `BUMP`),
`.lsym` (symbols `DEMO::*COUNT*`, `DEMO::SQUARE`, `DEMO::BUMP`), `.lfdefn`
(fdefns for `SQUARE`, `BUMP`), `.lgcmap`, `.linit`.

Symbols (kinds from COFF.md 3.1):

| Name              | Kind | Defined? | Notes |
|-------------------|------|----------|-------|
| `DEMO::*COUNT*`   | 0x01 | yes (`.lsym`) | NAME-EXTENSION: SPECIAL |
| `DEMO::SQUARE`    | 0x01 / 0x04 / 0x02 | yes | symbol, fdefn, function |
| `DEMO::BUMP`      | 0x01 / 0x04 / 0x02 | yes | same |
| `COMMON-LISP::*`  | 0x04 | **undefined** (weak, trampoline default) | generic `*` call |
| `COMMON-LISP::+`  | 0x04 | undefined | arithmetic if not inlined |
| `DEMO-CODE`       | 0x03 | yes (`.ltext`) | scan_kind = 4 |

Relocations in `.ltext` (for `BUMP`): `ADDR64` to `DEMO::*COUNT*` (constant slot
in the boxed prefix, addend `0xF`), `REL32` `call [rip+x]` to `DEMO::SQUARE`'s
fdefn raw-address slot. In `.lfdefn`: each fdefn's `name` slot has `ADDR64` to
its symbol; its `raw-addr` slot is initially a relocation to the undefined
function trampoline (filled by `DEFINE-FUNCTION` later).

`.linit` (3 actions):

1. `SET-SYMBOL-VALUE  *COUNT*, <static fixnum 0>` (via a thunk guarding
   boundp for `defvar`)
2. `DEFINE-FUNCTION  fdefn(SQUARE), fun(SQUARE)`
3. `DEFINE-FUNCTION  fdefn(BUMP), fun(BUMP)`

Loading: map sections; create/merge symbols; resolve `COMMON-LISP::*` to the
existing fdefn; patch REL32s; register the code component and `.lgcmap`;
run the three actions. After step 2, calls through `SQUARE`'s fdefn reach
the new code.
