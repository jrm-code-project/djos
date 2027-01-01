# Decisions D1–D23: Core Runtime (the Design Review)

Part of the decision log; [DECISIONS.md](../DECISIONS.md) is the index and states the rules.

The critique of the first-draft documents (OBJECT-LAYOUT, REGISTERS, GC, COFF, FASL, BOOT,
SAVE-RESTORE): each problem found, the decision taken, the alternatives rejected, and the documents
changed.

Severity in the headings: **S** = unsound/incorrect, **C** = cross-document inconsistency,
**O** = non-optimal or underspecified.

## D1. Exact card table, biased R12 (S; GC 4.2-4.4, REGISTERS 1/8/12, BOOT 4.2/5.2/5.3, COFF 5.3/5.6, SAVE-RESTORE 4.4, README)
**Problem.** The draft hashed addresses into a power-of-two table with a mask.
Two address ranges sharing a card byte means the GC cleaning one range can
erase the dirty mark of another, losing an old-to-young pointer: unsound.
It also forced the arena base to be aligned to the whole table span.
**Decision.** One byte per arena card (`card_count = arena_bytes/512`), index
`addr >> 9`, no mask. R12 holds `card_table - (arena_base >> 9)` so the barrier
is `lea; shr; mov byte [R12+tmp],0`. COFF's `card_hint`/`card_index` fields
become reserved (cards are all dirty at load).
**Rejected.** Keeping the mask with larger tables (still aliases if the arena
exceeds the table); two-level tables (extra load on every store).
**Cost.** The table is 1/512 of the arena (16 MiB per 8 GiB), as before.

## D2. Arena base low and fixed by default (C/O; GC 2.1, BOOT 4.1, SAVE-RESTORE 3.7/4.2/4.7)
**Problem.** BOOT demanded alignment to `card_table_bytes*CARD_BYTES`, while
SAVE-RESTORE said the default base was "chosen high", yet FASL/BOOT rely on
32-bit absolute addresses for static and immobile objects.
**Decision.** `ARENA_BASE = 0x1000_0000`; static + immobile < 2 GiB; only page
alignment required. Rebase is allowed only when the 32-bit constraint holds.
`ARENA_BASE` is an `abi_hash` input.

## D3. Layout id, not layout address, in instance headers (O/C; OBJECT-LAYOUT 4/6, COFF 5.5)
**Problem.** OBJECT-LAYOUT hedged ("compact header... otherwise slot 0").
A 32-bit address in the header would need patching on rebase and cannot
cover a high arena.
**Decision.** Header high 32 bits = index into static `layout_table`. Headers
contain no pointers, so neither GC nor rebase touches them.

## D4. NIL layout fully specified (C; OBJECT-LAYOUT 5/7, BOOT 6)
**Problem.** "NIL is a list and a symbol" was not made concrete.
**Decision.** Descriptor `B+7`; car/cdr at `B`,`B+8` overlap the symbol's
value/hash slots; symbol object starts at `B-8` (the only unaligned symbol),
pad word at `B-16`. `symbol?` compares against the NIL constant.

## D5. Return-value signal retained (O; REGISTERS 5)
Carry clear = exactly one value is kept: it makes the common single-value
return a cheap `jc` that is never taken, as in SBCL. RBX is the saved-SP
register used only by multiple-value receivers (REGISTERS 5).

## D6. Stop-the-world without POSIX signals (C; GC 9.1, REGISTERS 8, BOOT 7.2, SAVE-RESTORE 4.8)
**Problem.** Drafts spoke of signals and polled safepoints; this is an OS.
**Decision.** Initiator sets `stop_requested` and sends an IPI; the handler
saves the context into the thread structure and parks the thread unless it is
inside pseudo-atomic, where it sets the PA-interrupted flag and parks on exit.
Contexts are scanned conservatively. Interrupt handlers use per-CPU stacks and
must not heap-allocate outside PA-safe code. COFF "safepoint" records remain
as *return-point maps*; the name does not imply polling.

## D7. All code is immobile; immobile space is mark-swept in place (S/O; GC 2.1/6.5/6.6/6.9, OBJECT-LAYOUT 12, COFF 4/7.3, FASL 4/7.2/10, BOOT 4/8)
**Problem.** The draft allowed code to move (CODE pages, fixup lists, `-delta`
re-biasing of PC-relative references) *and* let code embed 32-bit addresses
of fdefns and static data. Moving code breaks REL32 reach, makes return
addresses on stacks need pinning, and makes the "IMMOBILE" flag an unsound
option. It also left immobile space with no collector, so unloaded code leaks.
**Decision.** Code, symbols, fdefns and layouts always live in immobile space.
Closures and funcallable instances are ordinary dynamic objects. Immobile
space is collected only on full GCs by non-moving mark/sweep (bitmap 1 bit/16 B,
explicit mark stack, dead objects become fillers, free list). Return addresses
and interior simple-fun pointers mark their component; no pinning. Fixup lists
survive only for core rebase. FASL flag bit 0 is reserved.
**Rejected.** Moving code with fixups (slower GC, complex, breaks REL32);
never collecting code (leaks).
**Limitation.** Immobile space can fragment; accepted.

## D8. Saved heap restores into generation 5 (S; SAVE-RESTORE 3.2/3.6/4.4/4.8/4.9/7)
**Problem.** Restoring saved data as `PSEUDO_STATIC` made it uncollectable, so
"save again" could never shrink the image, contradicting SAVE-RESTORE 7.
**Decision.** Saved dynamic pages are generation 5. `PSEUDO_STATIC` means
static space only; `IMMOBILE` is its own page generation value.

## D9. Page table covers the whole arena (C; GC 2.2, BOOT 4.2/5.1)
The page table was sized for dynamic space only while GC 6.2 needed to
classify any address and static/immobile pages carry generations. It now
indexes `arena_pages`.

## D10. Section names at most 8 characters (S; COFF 1/12)
PE section names are 8 bytes inline; `.lversion` (9) was invalid. Renamed
`.lver`; the rule is stated in COFF 1.

## D11. PACKAGE-INFO aux record (C; COFF 3.1/5.9)
Symbol kind `0x09` and FASL 7.3 referenced package marker records that had no
format. Added tag `0x09` with flags, uses, nicknames, shadows.

## D12. Saved image limited to 4 GiB (S; SAVE-RESTORE 3.7/5)
PE `SizeOfImage` and section sizes are 32-bit. Save now checks and fails with
`save-error`. Larger heaps need a multi-file format (limitation).

## D13. Magic fields are 8 bytes, NUL padded (C; FASL 4, SAVE-RESTORE 3.4)
`"\x7FLFASL\0"` is 7 characters plus pad; documented explicitly.

## D14. SCRATCH never card-scanned; card scan set defined (S; GC 4.4)
Scan set = generations above the condemned one, IMMOBILE and PSEUDO_STATIC;
SCRATCH (conservative-pin staging) is excluded.

## D15. Closure vs simple-fun vs funcallable-instance evacuation (S; GC 6.5)
A function-tagged pointer could denote three different things; the draft only
handled simple-funs inside code. Now decided by header widetag; only closures
and funcallable instances are copied.

## D16. Forwarded objects' sizes (S; GC 6.6)
The draft said old sizes could be lost, yet step 6 of GC 6.1 walks pinned pages
after forwarding. Sizes are now recovered from the copy.

## D17. Weak "survived" definition (S; GC 8.1)
Survival now includes pinned, immobile-marked and non-condemned referents, not
only forwarded ones.

## D18. FASL PSEUDO-STATIC means static space (C; FASL 4/7.2, BOOT 8)
Cold `.ldata`/`.lrodata` go to static space (size configurable, default
16 MiB; the old fixed 4 MiB was too small).

## D19. Binding stack format and direction (C; REGISTERS 2/7, BOOT 7.3)
REGISTERS said (symbol, old-value) pairs, REGISTERS 7 and BOOT said (old
value, TLS index) and "grows upward". Unified.

## D20. Compatibility hash inputs listed (O; README)
Hash inputs were unspecified; README now enumerates them.

## D21. BOOT 4.1 table rows (C)
Boot tables and thread areas were listed as arena rows but live outside the
arena; clarified.

## D22. Immobile pages carry a distinct generation (C; GC 2.2, BOOT 5.1, FASL 7.2, COFF 5.1)
`gen = 0xFD` lets the card scan and weak processing treat immobile space
uniformly.

## D23. Authoritative thread-structure layout (C/O; THREADS.md, GC 3.1, BOOT 7.2, README)
**Problem.** Thread fields were scattered across REGISTERS, GC and BOOT with
no offsets, yet compiled code bakes them in. GC 3.1 also still gave each thread
a code allocation region although code is now allocated only in immobile space.
**Decision.** THREADS.md fixes a 32 KiB page-aligned block at R13: 0x100-byte
header (hot allocation/PA/binding fields below 0x80 for `disp8`), then a
4064-slot TLS area whose indexes are byte offsets from R13 (global across
threads; D45 gives the top 2 KiB to the values buffer, leaving 3808 slots, 3802 since D135, 3792 since D196). Stacks, context record and the Lisp `thread` instance are specified;
the thread block is outside the arena and never moves. The code region is
removed. Offsets are `abi_hash` inputs.
**Rejected.** Indexing TLS from a separate base (needs another register);
variable-size blocks (offset no longer a constant).

## D136. Weak pointers and finalizers (GC.md 8)

A weak pointer is a four-word vector-area object: widetag, tagged length 2,
referent, broken flag. It is immutable to Lisp and allocated no earlier than
its referent. The collector chains copied live cells through the flag slot
until strong tracing finishes, then follows forwarding markers or breaks
unforwarded references in the collected generation. A live NIL is distinct
from a broken cell. Dirty-card scans skip weak payloads.

`clc-runtime/weak-pointers.lisp` keeps registrations under a masked mutex.
A worker waits for changes of the collection count, detaches broken entries
and runs zero-argument callbacks outside the collector and the lock. This is
the trivial-garbage contract, not resurrection: a callback must not capture
its referent. Cancellation removes live registrations. An image creates a
fresh lock and restarts the worker when needed. Conservative roots can delay
collection. Weak hash tables are not implemented.

## D227. Depth-first copying, with Cheney as the fallback (GC.md 6.4)

**Problem.** The Cheney scan copied breadth first, so it interleaved the conses of lists that lie beside each other: in a list
of lists no cons lay next to its cdr.

**Decision.** `:gc-evacuate` copies an object and then everything reachable from it, depth first.

- **`:gc-copy`** copies one object, or a list along its cdrs into adjacent conses, and returns the range of the slots it copied.
  Following cdrs needs no stack.
- **The stack** holds ranges still to trace, 16 bytes each. The rest of a range is pushed before a new object is entered, unless
  nothing is left of it. So only nesting through cars, and through elements that are not the last, costs depth.
- **Its size** is 256 KiB, 16,384 ranges (`*trace-stack-bytes*`), taken once from the boot heap. Only a collection uses it, but
  memory taken at the start of one could not be counted on: collections run when memory is short, and the spare space can be
  leased to a snapshot.
- **When it is full**, the new object is left to the Cheney scan. Copies go to rising addresses, so the first object left in each
  half is the lowest, and a scan from there to the free pointer finds them all. It meets traced objects again, which does no harm.
- **Weak pointers** are queued when they are copied, not when they are scanned, since a scan can now meet one twice.

**Alternatives.**
- *Cheney with cdr copying alone:* no stack, but trees of vectors and what cars refer to would still be scattered.
- *A queue for a strict breadth-first order:* more memory for worse locality.

## D222. Standard errors for bad arguments, and files of any integer type (D115, D221)
**Problem.** A comparison of 565 forms with SBCL found places where the
runtime broke the standard or the machine:
- `apply` took its list on trust, so a dotted one, as in `(apply #'list 1 2)`,
  panicked the kernel; so did `(defconstant nil 3)` and `(defparameter t 3)`.
- A file of `(unsigned-byte 16)` or `(signed-byte 8)` kept its elements only
  in the memory volume; a disk volume refused what was no octet.
- `y-or-n-p` and `yes-or-no-p` took every unclear answer as no.
- `dribble` did nothing.
- `destructuring-bind` ignored unknown keywords, `typep` the part type of
  `complex`, `make-array` negative dimensions, and `values-list` every value
  after the 256th. `1e400` signalled an arithmetic error from the reader.

**Decision.** The code of `%apply` checks each tail's lowtag before it reads
it, a few instructions per argument. `defvar`, `defparameter`, `defconstant`
and `proclaim` refuse NIL and T, which have no symbol's slots. The others signal the standard's conditions; more than 256 values
are a `program-error`.

`open` gives an integer type other than octets a codec (pathnames.lisp,
`file-element-codec`): 1, 2, 4 or 8 bytes, or as many as needed from 9 to 128,
low byte first, as SBCL writes on x86-64. `unsigned-byte` and `signed-byte`
alone are 8 bits wide, and a type without bounds is an error. The stream's
data stay integers, so positions and lengths count elements; `open` decodes,
the commit encodes. Writing to a file that ends within an element is an error.

The prompts ask again until the answer is clear; the end of input is a no,
since nobody is there to ask. `dribble` taps the console stream itself, so it
records the listener, the debugger and traces alike. It appends to its file,
stores it after each typed line, and ends with a message if that fails. A
saved image starts without one (`*boot-state*`).

Malformed special forms, docstrings of evaluated definitions and declared types
were left as they were here; D223 changed all three.

## D240. Arrays displaced to an address (D70, D137, D181)

**Problem.** Model weights and other tables in the single-level store, a mapped file or a memory region could be read only by
`%mem-ref8` and its like, or after a copy into the heap. They had no shape, and no Lisp function took them.

**Decision.** `make-array` takes an address, a fixnum, as `:displaced-to`. The header is as any other displaced array's, with
the address in the slot for the array, so `aref`, `array-displacement`, the sequence functions and the printer work on it.

- *`array-raw-address`* gives the address of the first element, the index offset included, for code that reads the memory
  itself. It is NIL for any other array, also for one displaced to such an array. `array-raw-address-p` is the test, and
  `element-byte-size` the size of an element.
- *The element types* are `(unsigned-byte 8)`, `16`, `32` and `64`, `single-float`, `double-float` and `fixnum`, which is a signed
  64-bit word without a tag. Any other is an error, T too, so the type must be given.
- *The array keeps the type asked for.* Elsewhere `(unsigned-byte 32)` is upgraded to FIXNUM and `single-float` to T, which would read
  memory at the wrong size. Types compare the upgraded types of both sides (`array-element-kind`), so an array over memory is of
  type `(array single-float)` as is one in the heap.
- *The index is checked at each access*, also by `row-major-aref`, which leaves it to the vector for other arrays: memory has no length.
- *`adjust-array`* takes an address too. In place the element type stays, so an array made with another one is refused.

**Alternatives.**
- *Reading `(unsigned-byte 64)` by `%mem-ref-word`*: one load, but a fixnum has 63 bits, so the top bit would be lost. Two 32-bit loads
  make a bignum where one is needed.
- *Upgrading to these types everywhere*: arrays in the heap would report them too, but still hold a tagged word for each element.

**Limits.**
- The memory must lie outside the heap, whose objects move, and stay there as long as the array is used. Nothing checks either; memory
  that is not mapped is a `memory-fault-error`. The heap starts at `#x10000000`; the store's window is at `+sls-window+` and up.
- `aref` is a call and not open-coded, and a 64-bit element is not read or written in one access.
- Alignment is not required.
