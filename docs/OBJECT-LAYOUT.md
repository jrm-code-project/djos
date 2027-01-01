# Object Layout

This document specifies the in-memory layout of Lisp objects. The design follows
SBCL's 64-bit (x86-64) object representation: tagged machine words, a 4-bit
lowtag in every pointer, header words with an 8-bit widetag for boxed heap
objects, and a two-word cons cell. Exact widetag numbers are an implementation
constant; the values below are SBCL-compatible where given, but only the
structure is normative.

## 1. Basic Conventions

- **Word**: 64 bits (8 bytes). All objects are word-aligned.
- **Object alignment**: every heap object starts on a 16-byte boundary
  (two words, "dual-word" alignment). Objects are padded to a multiple of 2 words.
- **Little-endian** byte order.
- **Lisp object reference ("descriptor")**: one 64-bit word. Its low bits
  determine what kind of value it is.
- Offsets below are in bytes from the *untagged* object address. A pointer with
  lowtag `L` addresses slot at offset `k` as `pointer - L + k`.

## 2. Tagging Scheme

### 2.1 Fixnums

Low bit `0`. The value is stored shifted left by 1 (`n-fixnum-tag-bits = 1`),
giving 63-bit signed fixnums: range `-2^62 .. 2^62-1`.

```
 63                                       1  0
+------------------------------------------+---+
|           signed integer (63 bits)       | 0 |
+------------------------------------------+---+
```

Addition/subtraction of fixnums works directly on descriptors; multiplication
requires shifting one operand right by 1.

### 2.2 Lowtags (low 4 bits)

Every word whose low bit is 1 is not a fixnum. Its low 4 bits (the *lowtag*)
classify it.

| Lowtag (binary) | Name                  | Meaning                                  |
|-----------------|-----------------------|------------------------------------------|
| `xxx0`          | fixnum                | immediate integer (see 2.1)              |
| `0011`          | instance-pointer      | pointer to a structure/CLOS instance     |
| `0111`          | list-pointer          | pointer to a cons cell                   |
| `1011`          | fun-pointer           | pointer to a function object             |
| `1111`          | other-pointer         | pointer to any other boxed/unboxed object|
| `0001`          | other-immediate-0     | immediate; widetag in low 8 bits         |
| `0101`          | other-immediate-1     | immediate; widetag in low 8 bits         |
| `1001`          | other-immediate-2     | immediate; widetag in low 8 bits         |
| `1101`          | other-immediate-3     | immediate; widetag in low 8 bits         |

The four pointer lowtags (`0011`, `0111`, `1011`, `1111`) all have the low bit
set (so they are never fixnums) and the next bit set. A pointer is always
16-byte aligned *before* tagging, so the lowtag never collides with address
bits. The four other-immediate lowtags (`0001`, `0101`, `1001`, `1101`) have the
low bit set and the next bit clear, so a word is a pointer iff
`(word & 3) == 3`.

Because every object is 16-byte aligned, the heap, GC (GC.md) and COFF symbol
table (COFF.md, `value` fields) all deal in untagged, 16-byte-aligned
addresses; the lowtag is added when a descriptor is materialized (and is the
addend of `ADDR64` relocations in FASL files, FASL.md 6).

### 2.3 Widetags

An 8-bit tag identifying an object's type. Its low 4 bits are itself an
other-immediate lowtag for immediates, which is why immediates and header words
are distinguishable from pointers and fixnums. For heap objects the widetag
occupies the low byte of the **header word** (see 4).

Illustrative SBCL-compatible assignments (version-dependent):

| Type                         | Widetag role                            |
|------------------------------|-----------------------------------------|
| bignum                       | header, unboxed payload                 |
| ratio, complex               | header, boxed payload                   |
| single-float                 | immediate (value in upper 32 bits)      |
| double-float                 | header, unboxed payload                 |
| complex-single/double-float  | header, unboxed payload                 |
| symbol                       | header, boxed payload                   |
| code-component               | header, mixed payload                   |
| simple-fun / closure         | header (reached through fun-pointer)    |
| value-cell, weak-pointer     | header                                  |
| simple-vector                | header, boxed payload                   |
| simple-array-* (specialized) | header, unboxed payload                 |
| simple-base-string / character-string | header, unboxed payload        |
| complex-array / array header | header, boxed payload                   |
| character                    | immediate                               |
| unbound-marker, no-tls-value | immediate markers                       |
| filler                       | GC-internal header: widetag + length in words, covers gaps so pages stay walkable (GC.md 7) |
| forwarding marker            | GC-internal; see 12.1                   |

## 3. Immediate Objects

Immediates occupy a full word and require no allocation.

### 3.1 Characters

```
 63        32 31          8 7        0
+------------+-------------+----------+
|  zero/unused| code point (21 bits) | character-widetag
+------------+-------------+----------+
```

The Unicode code point is stored in bits 8 and up; the low byte is the
character widetag.

### 3.2 Single-floats

IEEE-754 binary32 stored in the **upper 32 bits** of the word; the low 8 bits
are the single-float widetag. Single-floats are therefore never consed.

### 3.3 Special markers

`NIL`-related and internal markers (unbound marker, no-TLS-value marker,
GC forwarding marks) are immediates with distinct widetags. They are never
visible as ordinary Lisp values.

## 4. Header Words

Most non-cons heap objects begin with a one-word **header**:

```
 63                    32 31       24 23       8 7        0
+------------------------+-----------+----------+----------+
|  type-specific (hi)    | GC/flags  | size/len | widetag  |
+------------------------+-----------+----------+----------+
```

- Bits 0-7: widetag.
- Bits 8-23 (and for some types, higher bits): type-specific data, such as the
  object length in words for boxed-payload objects, or attribute bits.
- Bits 24-31: flags (e.g. GC generation/"pseudo-static" marks, hash-table/vector
  flags such as *weak*, *hashing*, *address-sensitive*, *shareable*).
- Bits 32-63: for instances, the **layout id** (index into `layout_table`, 6);
  for others, extra length or flag bits.

Because header widetags have a low nibble that is an other-immediate lowtag,
a scanning GC walking the heap can distinguish headers from tagged pointers
and fixnums stored in slots.

## 5. Cons Cells and Lists

A cons is exactly two words, with **no header**, 16-byte aligned:

```
offset 0: CAR   (descriptor)
offset 8: CDR   (descriptor)
```

Referenced via a pointer with lowtag `0111`. `(car x)` loads from `x - 7`,
`(cdr x)` from `x - 7 + 8 = x + 1`.

`NIL` is a distinguished object. It is allocated at a fixed static address and
is *both* a list and a symbol. Let `B` be a 16-byte-aligned static address.
The NIL *descriptor* is `D = B + 7` (list lowtag `0111`), so `(car nil)` loads
from `B` and `(cdr nil)` from `B + 8` with the same instruction sequence as for
conses; both words contain `NIL` (`D`). The NIL **symbol object** is laid out so
that its `value` and `hash` slots coincide with those two words (see 7): the
symbol starts at `S = B - 8`, i.e. NIL is the one symbol that is *not*
16-byte aligned, and a pad word (filler) occupies `B - 16`. Consequently
`(symbol-value nil)` = NIL and NIL's `hash` slot holds `NIL` (read as
"hash not yet computed"; `sxhash` of NIL is computed from its name on demand
and never cached in the slot). Type tests identify NIL by comparing against
the constant `D`, never by lowtag alone (`D` has the list lowtag, not the
other-pointer lowtag, so `symbol?` must also accept `D`).

## 6. Instances (Structures and Standard Objects)

Referenced via lowtag `0011`.

```
offset  0: header word   (widetag = instance, length in words, layout in high 32 bits)
offset  8: slot 0
offset 16: slot 1
   ...
```

- The **layout** (the object's class/structure descriptor: inheritance depth,
  slot description, bitmap of tagged slots, and the class link) is identified by
  a **layout id** held in the upper 32 bits of the header. The layout id is an
  *index* into the static `layout_table` (a vector of descriptors of layout
  objects in immobile space), not an address, so instance headers never need
  patching when a core is rebased. The header word is therefore never a
  pointer and never needs GC scavenging; the layout objects are kept alive by
  `layout_table`. Layout id 0 is invalid.
- Slots are word-sized. Raw (unboxed) slots (e.g. `(unsigned-byte 64)`,
  `double-float`) are held directly; the layout's **bitmap** tells the GC which
  words are tagged descriptors and which are raw.
- `defstruct` objects use this layout directly, one slot per word.
- A STANDARD-OBJECT instance stores its slot vector in a slot and a layout /
  wrapper identifying its class; funcallable instances use the function layout
  (see 9.3).
- Total size is rounded up to an even number of words.

## 7. Symbols

> **Interim implementation (M3 step "packages and symbols").** On the target, heap symbols are
> vector-shaped (header `symbol`, length word 6, then value, function, plist, name, home package,
> flags) and packages are vector-shaped `instance` objects of 7 slots, both in the GC arena;
> only NIL and T keep the static layout below. See `packages.lisp` and DECISIONS.md section 5.
> The layout below remains the target once symbols move to immobile space.

Lowtag `1111` (other-pointer). Header widetag `symbol`.

```
offset  0: header word  (widetag, plus flag bits: constant, special,
                         always-bound, global, ...)
offset  8: value        (global/symbol-value cell; unbound-marker if unbound)
offset 16: hash         (fixnum, or 0 until computed) / info
offset 24: info         (property list + type info: packed fdefn, plist, declarations)
offset 32: name         (simple string)
offset 40: package      (package object or NIL / package id in header)
```

Notes:
- Thread-local (dynamically bound) values live in the thread's TLS area at
  `R13 + tls-index` (REGISTERS.md 2, 7). The **TLS index is stored in the high
  32 bits of the symbol's header word** (it is mirrored by the `tls_index`
  field of the NAME-EXTENSION aux record, COFF.md 5.4). The `value` slot holds
  the global value; the marker `no-tls-value` in a TLS cell means "not bound
  in this thread, use the global value".
- The symbol's function is **not** stored in the symbol; it lives in an
  *fdefn* (function name definition) object found through the `info` slot (see 9.4).
- Total size: 6 words (48 bytes). NIL's symbol object is the exception to 16-byte
  alignment (see 5): it starts 8 bytes before a 16-byte boundary.

## 8. Numbers

### 8.1 Bignums

Lowtag `1111`, header widetag `bignum`; the header's length field is the number
of 64-bit digits.

```
offset 0: header (bignum widetag, length in words)
offset 8: digit 0 (least significant, two's complement)
offset 16: digit 1
   ...
```

Digits are little-endian words; the top digit carries the sign (two's
complement). Normalized bignums never fit in a fixnum.

### 8.2 Ratios

```
offset  0: header (ratio widetag)
offset  8: numerator   (integer descriptor)
offset 16: denominator (positive integer descriptor)
```

### 8.3 Floats

- **single-float**: immediate (3.2).
- **double-float**: 
  ```
  offset 0: header (double-float widetag)
  offset 8: 64-bit IEEE-754 payload
  ```
  (2 words / 16 bytes, naturally aligned.)

### 8.4 Complex numbers

```
complex (rational parts):          offset 8 real, offset 16 imag  (descriptors)
complex single-float:              offset 8: 32-bit real | 32-bit imag (packed)
complex double-float:              offset 16 real, offset 24 imag (padding at 8)
```
Each begins with a header whose widetag selects the variant.

## 9. Functions and Code

### 9.1 Code components

A code component is the unit of compiled code, with lowtag `1111`:

```
offset  0: header  (code-component widetag, boxed size in words)
offset  8: code size (fixnum, bytes of machine code)
offset 16: debug-info
offset 24: fixup/aux info
offset 32: boxed constants ... (constants referenced by the code, boxed descriptors)
 ...      : simple-fun headers + machine instructions (unboxed region)
```

The boxed section (header through constants) is scanned by the GC; the machine
code section is not scanned as descriptors.

### 9.2 Simple functions (`simple-fun`)

A simple-fun lives **inside** its code component, and a function descriptor to
it uses lowtag `1011`:

```
offset 0: header (simple-fun widetag, offset-to-code-header in words)
offset 8: entry point (self / machine-code address)
offset 16: name
offset 24: arglist
offset 32: type specifier
offset 40: info / source form / docstring
offset 48: machine code ...
```

### 9.3 Closures and funcallable instances

Closure (lowtag `1011`):

```
offset  0: header (closure widetag, number of closed-over values)
offset  8: function (pointer to the underlying simple-fun's entry)
offset 16: closed-over value 0
offset 24: closed-over value 1
   ...
```

Funcallable instance (generic functions): header with widetag
`funcallable-instance`, followed by the trampoline/entry word, the layout, and
the instance slots, with lowtag `1011` so it can be called like any function.

### 9.4 FDEFNs

```
offset  0: header (fdefn widetag)
offset  8: name (function name: symbol or (setf symbol))
offset 16: function (simple-fun/closure, or NIL if undefined)
offset 24: raw-addr (entry-point address to jump to; trampoline to
                     "undefined function" handler when no function)
```
Global calls load `raw-addr` from the fdefn and jump, so redefinition requires
only updating the fdefn.

## 10. Vectors and Arrays

### 10.1 Simple vectors (`simple-vector`)

Lowtag `1111`.

```
offset  0: header (simple-vector widetag, flags)
offset  8: length (fixnum)
offset 16: element 0
offset 24: element 1
   ...
```

Total words = 2 + length, rounded up to an even count.

### 10.2 Specialized simple arrays

Same shape (`header`, `length` fixnum, data) but with widetag selecting the
element type and data stored **packed and unboxed**:

| Element type                    | Bits/element |
|---------------------------------|--------------|
| `bit`                           | 1            |
| `(unsigned-byte 2/4)`           | 2 / 4        |
| `(unsigned-byte 8)` / `(signed-byte 8)`   | 8  |
| `(unsigned-byte 16/32/64)`, signed variants | 16 / 32 / 64 |
| `fixnum`                        | 64 (tagged)  |
| `single-float`                  | 32           |
| `double-float`                  | 64           |
| `(complex single-float)`        | 64           |
| `(complex double-float)`        | 128          |
| `base-char` (simple-base-string)| 8            |
| `character` (simple-character-string) | 32     |

Strings carry an extra implicit trailing NUL element for foreign-call
convenience (not counted in `length`). Padding bytes are zero.

### 10.3 Non-simple arrays (array headers)

Arrays that are adjustable, have fill pointers, are displaced, or are
multi-dimensional use an **array header** (lowtag `1111`):

```
offset  0: header (complex-array / complex-vector / complex-string widetag,
                   rank in header bits)
offset  8: fill-pointer      (fixnum; = total size if none)
offset 16: elements          (total-size in elements, fixnum)
offset 24: data vector       (simple vector, displaced-to array, or address, D240)
offset 32: displacement      (fixnum offset into data vector)
offset 40: displaced-p       (T/NIL, or flags)
offset 48: displaced-from    (weak list of arrays displaced to this one)
offset 56: dimension 0       (fixnum)
offset 64: dimension 1 ...   (one fixnum per extra dimension)
```

Element access goes through the `data` vector plus `displacement`.

## 11. Other Boxed Objects

- **value-cell**: `header`, `value`. Holds a closed-over variable that is
  mutated after capture.
- **weak-pointer** (D136): `header`, tagged length 2, `value`, broken flag
  (fixnum 0 live, 1 broken; temporary raw GC link during strong tracing).
- **hash table**: an ordinary instance (section 6) whose slots include the
  key/value storage vector, index vector, next vector, hash vector, test,
  weakness, free-list pointer, and rehash/size parameters.
- **package**, **stream**, **condition**, **class** objects: instances (section 6).
- **sap** (system-area-pointer): `header`, 64-bit raw address.
- **character strings and pathnames**: see 10.2 and instances respectively.

## 12. Memory Regions, Allocation, and GC Interaction

The full collector design is in GC.md; this section only fixes the constants
that object layout depends on.

- **Allocation**: bump-pointer allocation in per-thread regions (thread-local
  allocation buffers, fields of the thread structure at R13). Allocation returns
  an untagged pointer to which the appropriate lowtag is added. Conses, unboxed
  objects and boxed objects are allocated on separate page types (GC.md 2.2);
  code and other immobile objects are allocated only from immobile space.
- **Generational, copying GC**: the heap is divided into fixed-size
  *pages* (`PAGE_BYTES` = 32 KiB) and write-barrier *cards* (`CARD_BYTES` =
  512 B). Objects are copied between generations; large objects are not copied.

### 12.1 Forwarding markers

When the collector copies an object, it overwrites the old object's first word:

- **Header-bearing objects**: the first word becomes the *new address as a tagged
  pointer* (lowtag `0011`, `0111`, `1011` or `1111`). Every legal header word has
  an other-immediate low nibble, so a first word with `(word & 3) == 3` is
  unambiguously a forwarding pointer.
- **Cons cells** (no header): the `car` becomes the reserved immediate
  `FORWARD_CONS_MARKER` (an other-immediate word Lisp code can never store) and
  the `cdr` becomes the new tagged address.

Mutator code never observes forwarding markers (the world is stopped during GC).
- **Static space**: holds NIL, T, the early symbols, `layout_table`, and cold
  data; addresses are fixed, so they may appear as immediates in code. Never
  moved or swept.
- **Immobile space**: holds **all code components**, plus all symbols, fdefns
  and layouts; none of them ever moves (the GC marks and sweeps it in place on
  full collections, GC.md 6.9). It lies below 2 GiB together with static space,
  so 32-bit absolute or relative addresses reach it. It is populated by loading
  FASL files / core images (FASL.md 7.2, 12) from the `.ltext`, `.lsym`,
  `.lfdefn` and `.llayout` sections (COFF.md 4), and is treated by the GC as an
  older-than-every-generation region with its own cards.
  Closures and funcallable instances are *not* immobile: they are ordinary
  dynamic-space objects pointing at immobile code.
- **Symbol and heap-object metadata** (names, kinds, layouts' tagged-slot
  bitmaps) for statically linked objects is carried in the COFF symbol table
  (COFF.md); the GC's scavenge dispatch for any object is determined by its
  widetag (this document) and, for instances, the layout bitmap (COFF.md 5.5).
- **Pinning**: objects referenced from the control stack are conservatively
  pinned; stack words are interpreted as potential descriptors.
- **Write barrier**: card marking on boxed stores to old-generation objects.

## 13. Quick Reference: Type Test Sequence

1. `word & 1 == 0` → fixnum.
2. Else `word & 15`:
   - `0111` → cons (or NIL)
   - `0011` → instance
   - `1011` → function
   - `1111` → read header at `word - 15`, then dispatch on `header & 0xFF`
   - others (`0001`, `0101`, `1001`, `1101`) → dispatch on `word & 0xFF`
     (character, single-float, markers).

## 14. Size Summary

| Object                    | Words (rounded to even) |
|---------------------------|-------------------------|
| cons                      | 2                       |
| fixnum / character / single-float | 0 (immediate)    |
| double-float              | 2                       |
| ratio                     | 4                       |
| complex (rational)        | 4                       |
| bignum (n digits)         | 1 + n                   |
| symbol                    | 6                       |
| simple-vector (n)         | 2 + n                   |
| closure (n values)        | 2 + n                   |
| instance (n slots)        | 1 + n                   |
| value-cell                | 2                       |
