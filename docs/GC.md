# Generational Copying Garbage Collector

This document specifies a generational, copying, stop-the-world garbage
collector for this Lisp system. It builds on the object representation in
OBJECT-LAYOUT.md (tagging, headers, lowtags, 16-byte alignment) and the
register/stack conventions in REGISTERS.md (R13 = thread base, R12 = card
table base, no callee-saved registers, conservative stack scanning). The
design follows SBCL's gencgc: a page-structured heap, generations, a card-marking
write barrier, Cheney-style copying, and conservative pinning of objects
referenced from the stack.

The document is intended to be sufficient to implement the collector.

## 1. Goals and Design Summary

- **Generational**: most objects die young; collect young generations often and
  old generations rarely.
- **Copying**: live objects are evacuated to fresh pages, which compacts the
  heap and makes allocation a pointer bump.
- **Stop-the-world, single collector thread**: all mutator threads are
  stopped at safe points before collection.
- **Mostly-precise heap, conservative roots on stacks and registers**: the heap
  is scanned precisely using headers/layout bitmaps; the control stacks and
  saved register contexts are scanned conservatively, and objects they may
  point to are *pinned* (not moved).
- **Card-marking write barrier** records old-to-young pointers so that
  minor collections need not scan the old generations.
- **Page granularity**: memory is managed in fixed-size pages; generations and
  allocation state are per-page.

## 2. Heap Organization

### 2.1 Dynamic space

The heap is one contiguous virtual **arena** (BOOT.md 4.1) made of three
regions, in increasing address order, all divided into fixed-size **GC pages**:

| Region          | Contents                                                        | Moves? | Collected by |
|-----------------|-----------------------------------------------------------------|--------|--------------|
| **Static space**  | NIL, T, cold-load data (`.ldata`/`.lrodata` of PSEUDO-STATIC FASLs), runtime constants | never | never (roots only) |
| **Immobile space**| code components, symbols, fdefns, layouts (all `.ltext`, `.lsym`, `.lfdefn`, `.llayout` content) | never | non-moving mark-in-place, full GCs only (6.9) |
| **Dynamic space** | everything else; generations 0..5                              | yes (except pinned/large) | copying (section 6) |

| Constant            | Value        | Notes                                       |
|---------------------|--------------|---------------------------------------------|
| `PAGE_BYTES`        | 32768 (32 KiB) | size of a GC page                         |
| `CARD_BYTES`        | 512 (fixed; power of two, <= PAGE_BYTES) | granule of the write barrier |
| `CARDS_PER_PAGE`    | `PAGE_BYTES / CARD_BYTES` = 64 |                          |
| `GENERATIONS`       | 6 normal (0..5) + immobile + pseudo-static + scratch | see 5.1 |
| Object alignment    | 16 bytes     | from OBJECT-LAYOUT.md                       |

All code lives in immobile space, so code is never relocated by the collector
(decision D7, DECISIONS.md). Static and immobile space together lie below
2 GiB so 32-bit absolute addresses (`ADDR32`) and `REL32` displacements reach
them from anywhere in the arena (BOOT.md 4.1).

### 2.2 Page table

One entry per GC page of the **whole arena** (static, immobile and dynamic),
indexed by `(addr - arena_base) / PAGE_BYTES`.

```c
struct page {
    uint32_t  bytes_used;     // bytes in use from the page start (multiple of 16); 0 = free
    uint8_t   gen;            // 0..5 normal; IMMOBILE (0xFD), SCRATCH (0xFE), PSEUDO_STATIC (0xFF); see 5.1
    uint8_t   type;           // FREE, UNBOXED, BOXED, CONS, LARGE_*
    uint8_t   flags;          // PINNED, OPEN_REGION, LARGE_CONTINUED
    uint32_t  scan_start_offset; // offset back to the first object-start page region
                                 // (used to find object boundaries for a page)
};
```

Page types allow the scavenger to skip pages that contain no pointers:

| Type        | Contents                                              | Scavenged? |
|-------------|-------------------------------------------------------|-----------|
| FREE        | unused                                                | no        |
| UNBOXED     | bignums, floats, specialized arrays, strings          | no        |
| BOXED       | simple-vectors, instances, closures, value cells, etc. (dynamic space) | yes |
| CONS        | only cons cells (two descriptors each, no headers)    | yes       |
| IMMOBILE    | pages of immobile space: mixed object kinds (code, symbols, fdefns, layouts), walked object by object | yes, per object type (code: boxed prefix only) |

Segregating cons cells onto their own pages lets the scavenger walk them as a
dense array of descriptor pairs with no header decoding.

**scan_start_offset**: for each page, the distance back to the lowest address of
an object that begins on or before this page, so the first object boundary on
any page can be located (needed for card scanning and conservative-root
resolution). Large objects spanning pages mark continuation pages.

### 2.3 Large objects

Objects at least `LARGE_OBJECT_SIZE` (e.g. 4 pages, or 4 * PAGE_BYTES / 2) are
allocated on their own contiguous run of pages. They are **never copied**:
promotion changes the `gen` field of their pages in place (and unboxed large
objects can be freed page-wise). This avoids costly copying of big vectors.

## 3. Allocation

### 3.1 Allocation regions

Each thread has one open **allocation region** per page type it uses
(boxed, unboxed, cons), described by `free_pointer` and `end_addr`, stored
in the thread structure (reached through R13; offsets in THREADS.md 3).
Code and other immobile objects are not allocated from thread regions
(GC.md 6.9).

Fast path (inline, in pseudo-atomic section):

```
new = region.free_pointer
region.free_pointer = new + size            ; size rounded to 16
if region.free_pointer > region.end_addr: slow path
object = new | lowtag
```

Slow path: close the current region (write `bytes_used` back to the page
table), find a free page (or a run of pages for a big request) via the
first-fit free-page search, tag the page with `gen = 0`, set its type,
open a new region over the remaining free bytes. If no free pages remain,
trigger a GC (section 9) or signal heap exhaustion.

### 3.2 New objects are generation 0

All newly allocated objects are in generation 0 ("nursery"). Pages in an open
region are *open*; they are closed (their `bytes_used` finalized) before GC.

### 3.3 Zero-filled memory

Free pages are zero-filled before reuse (or zeroed on allocation), so every
newly allocated object begins with all-zero slots. A zero word is a valid
fixnum 0, which makes partially initialized objects safe to scan.

### 3.4 GC trigger

A collection of generation 0 starts when bytes allocated since the last GC
exceed `bytes_consed_between_gcs` (e.g. 5% of dynamic space or a fixed
value such as 53 MiB). The allocator sets a flag; the mutator takes the
slow path at the next region refill, or the thread requests stop-the-world.

## 4. Card Marking (Write Barrier)

### 4.1 Purpose

A minor GC collects generation 0 (and possibly 1..k) without tracing older
generations. To remain correct, every pointer from an **older** generation into
a **younger** one must be found. The barrier records which memory cards of old
objects may contain such pointers.

### 4.2 Card table

A byte array with **exactly one byte per card of the whole arena** (static,
immobile and dynamic space): `card_count = arena_bytes / CARD_BYTES`. A card
covers `CARD_BYTES` bytes. Card values:

| Value | Meaning                                                    |
|-------|------------------------------------------------------------|
| `0`   | **Marked / dirty**: the card may contain a pointer to a younger generation (a store happened since last scan) |
| `1`   | **Clean / protected**: the card contains no known old-to-young pointer |

(Any encoding with two states works; the inline code is a single byte store,
so the "dirty" value is the one written by the mutator. This system uses
`0 = dirty` so that zero-filled new memory is conservatively treated as dirty.)

The card index of address `x` is `x >> CARD_SHIFT` with **no masking**. R12
holds the *biased* base

```
R12 = card_table_address - (arena_base >> CARD_SHIFT)        ; modulo 2^64
```

so that `R12 + (x >> CARD_SHIFT)` is the card byte for any arena address `x`
in a single addressing mode. Because the table is exact, there is **no
aliasing**: each card byte describes exactly one `CARD_BYTES` range. (An earlier
draft hashed addresses modulo a power-of-two table size; that is unsound because
the collector may mark a card clean after scanning only one of several memory
ranges that share it, losing dirtiness of the others. Decision D1.)

### 4.3 The barrier (mutator side)

On every store of a descriptor into a heap object slot at address `A`
(not needed for stores of fixnums/immediates known at compile time, nor for
initializing stores into an object allocated earlier in the *same*
pseudo-atomic sequence; a collection cannot occur inside that sequence, whereas
a collection may promote the object at any later instruction):

```
mov  [A], value                 ; the store itself
lea  tmp, [A]                   ; address of the slot (or of any byte of its card)
shr  tmp, 9                     ; CARD_SHIFT = log2(CARD_BYTES) = 9
mov  byte [R12 + tmp], 0        ; mark card dirty (R12 is biased, 4.2)
```

Properties:
- Unconditional: a single byte store; no check of generations or of the value.
  This is cheaper than testing and is the primary advantage over page
  protection.
- The barrier is applied to **all** pointer-slot stores into heap objects:
  `setf` of conses, svref, structure slots, symbol-value/function/plist
  slots, closure value-cells, array data, hash-table storage, etc.
- For multi-word stores (e.g. `replace`, `fill`, `adjust`), mark every card
  the range overlaps.
- Stores of header-bearing instances initializing new objects need no barrier
  while the object is guaranteed generation 0 at that point (initialization
  inside the pseudo-atomic allocation sequence).
- Objects with "address-sensitive" hash tables (EQ tables keyed by address)
  additionally need rehash after objects move; see section 8.4.

### 4.4 Collector side

During a collection:
1. The collector treats every **dirty card on a page of an older generation (not
   being collected)** as a root range: all pointer slots in objects overlapping
   that card are scavenged (section 6.3).
2. After scavenging a card, if none of the slots in it point into a younger
   generation than the page's own, the card is marked **clean (1)**; if any
   still do, it stays dirty.
3. Pages moved/promoted by this GC have their cards set according to what
   they point to: after evacuation, scan the new page; mark cards dirty
   only if they contain a pointer to a generation younger than the page's
   generation (a *young pointer*).
4. Cards of generation-0 and from-space pages are *don't-care*: they are never
   consulted while the page belongs to a condemned generation, and every page
   that survives a collection (copied, promoted in place, large, pinned) has
   its cards recomputed by item 3. Nothing needs to be reset when a page is
   freed or reallocated.
5. Card scanning covers pages with `gen` in `(k, 5]`, `IMMOBILE` and
   `PSEUDO_STATIC` (and, on a full collection where immobile is condemned,
   the immobile region is marked instead, 6.9); it **excludes `SCRATCH`** pages,
   whose numeric `gen` (0xFE) would otherwise satisfy `gen > k`.

### 4.5 Why cards instead of mprotect

Older gencgc used `mprotect` of whole pages and SIGSEGV handlers to detect the
first write. Software card marking avoids signal-handling cost, handles fine
granularity (512 B instead of 32 KiB), and works the same on all platforms.
Page protection can be offered as an alternative backend (same invariants: a
page is clean or may-have-young-pointers).

### 4.6 Invariant

**Card invariant**: for every card `c` in a generation `g` page, if `c` is
clean, then no slot in `c` holds a pointer to an object in a generation
`< g` (younger). The barrier preserves it on stores; the collector
re-establishes it for every page it writes or scans.

## 5. Generations

### 5.1 Structure

| Generation | Role                                                                 |
|------------|----------------------------------------------------------------------|
| 0          | Nursery. All new objects. Collected every GC.                        |
| 1          | Survivors of one GC. Collected when its size/age threshold is hit.   |
| 2 .. 4     | Progressively older. Collected rarely.                               |
| 5          | Oldest normal generation; full-heap GC only. A restored/saved image's heap lives here (SAVE-RESTORE.md 3.2, 4.4). |
| IMMOBILE (`0xFD`) | Immobile space (code, symbols, fdefns, layouts). Never moved. Treated as older than generation 5 for card purposes (a minor GC scans its dirty cards); collected only by a full GC, in place (6.9). |
| PSEUDO_STATIC (`0xFF`) | Static space only (NIL, T, cold-load data; BOOT.md 4.1, 8): never collected, never moved; treated as the oldest generation for card purposes (roots via dirty cards). |
| SCRATCH (`0xFE`) | Temporary to-space during a collection (section 6). Never card-scanned (4.4 item 5). |

### 5.2 Per-generation bookkeeping

```c
struct generation {
    uint64_t bytes_allocated;       // live bytes (after last GC) + new allocations
    uint64_t gc_trigger;            // collect this gen when bytes_allocated exceeds
    uint64_t bytes_consed_between_gcs;
    double   minimum_age_before_gc; // average age gate (see below)
    uint32_t num_gc;                // GCs of this gen since last promotion
    uint32_t number_of_gcs_before_promotion; // e.g. 1
    uint64_t cum_sum_bytes_allocated;
};
```

### 5.3 Promotion policy

When generation `g` is collected, its live objects are copied either:
- **into `g` itself** (*non-promoting*: survivors remain in `g`), or
- **into `g+1`** (*promoting*).

Rule: a generation promotes its survivors when `num_gc >= number_of_gcs_before_promotion`;
otherwise it copies survivors within itself and increments `num_gc`. The default
for generation 0 is to promote every GC into generation 1 (or keep one
more cycle to filter out short-lived but not instantly dead objects: "aging").
Aging: an object must survive `number_of_gcs_before_promotion` collections of
its generation before moving to the next.

### 5.4 Choosing what to collect

A request `collect_garbage(last_gen)` collects generations `0 .. last_gen`
together. Automatic policy:

```
gen = 0
loop:
    collect generation gen (promoting or not as per 5.3)
    gen++ ;; escalate
    until gen > MAX or gen's bytes_allocated <= gc_trigger
          or average object age < minimum_age_before_gc
```

where *average age* = `cum_sum_bytes_allocated / bytes_allocated` (how many
bytes of allocation have happened per live byte in the generation; high values
mean its contents are stable and not worth recollecting yet).

Collecting generation `k` implies **all younger generations `0..k-1` are
also collected** (their objects are in from-space too), which is what makes
"old-to-young" the only cross-generation direction that needs recording.

### 5.5 Young-to-old pointers

Pointers from younger to older generations need no recording: a collection of
the younger generation only evacuates objects *in* the condemned generations;
a pointer to an older (non-condemned) object is left unchanged, and an old
object is never moved by a minor GC.

## 6. The Copying Collector

### 6.1 Overview of a collection of generations `0..k`

Let **from-space** = all pages with `gen <= k`, and **to-space** = new pages
with `gen = target` (either `k` or `k+1`; before the collection the target pages
are tagged `SCRATCH` so the collector can distinguish already-copied objects
from not-yet-copied ones).

Phases:

1. **Stop the world** (9.1): park all threads and capture their register
   contexts; close all allocation regions.
2. **Pin from conservative roots** (6.2): for every word on every control stack
   and in saved registers that could be a pointer into a from-space page,
   find the object it refers to and pin its page/object.
3. **Scavenge roots**:
   - static space and immobile space (the loaded `.lsym`, `.lfdefn`, `.llayout`,
     `.ldata`, and `.ltext` sections, via their dirty cards on a minor GC;
     on a full GC the immobile region is condemned and traced, 6.9), plus
     every entry of the `.lroots` tables of loaded FASLs/cores (COFF.md 6,
     FASL.md 7.5),
   - the binding stack and TLS areas of each thread,
   - thread-local data (catch/unwind block chains, `*pseudo-atomic*` state),
   - **dirty cards** of non-condemned pages (6.3),
   - pinned objects (kept in place; scavenged as to-space contents),
   - any runtime/C-side roots (finalizer tables, weak pointer lists, the symbol/
     package tables if not part of the heap).
4. **Scavenge to-space (Cheney scan)** until no unscanned objects remain (6.4).
5. **Process weak objects, finalizers, and hash tables** (section 8), possibly
   iterating with step 4 (resurrection through ephemeron/key-weak tables).
6. **Free from-space pages**: every from-space page not holding a pinned object
   is released (zeroed or marked for lazy zero). On pages that hold pinned
   objects (6.2), every non-pinned object is wiped to filler now, after weak
   processing has finished using forwarding pointers. Counts updated.
7. **Rebuild card state and page tables**, update generation stats, reset
   allocation, resume the world.

### 6.2 Conservative roots and pinning

Control stacks, and the register state saved at the stop point, may contain
tagged pointers *or* raw integers that look like pointers. The collector
cannot update them, so the objects they reference **must not move**.

For each candidate word `w`:
1. If `w` is not inside the arena (`[arena_base, arena_end)`): ignore.
2. `page = page_index(w)`; if the page is `FREE`, or not condemned in this
   collection (`gen > k` for dynamic pages; static space always; immobile space
   unless this is a full GC), ignore. (On a minor GC, non-condemned objects do
   not move, so they need no pin.)
3. Locate the object containing `w` by starting at the page's
   `scan_start_offset` and walking object-to-object (object sizes derived from
   headers/lowtags; cons pages walk in 16-byte units) until the candidate
   address falls within an object.
4. Validate: the word's lowtag must be consistent with the object's type (cons
   lowtag only for conses, instance lowtag only for instances, etc.), and
   the address must point at a legal object start (or, for other-pointer
   etc., exactly the object start plus lowtag). Interior pointers into code
   components (return addresses on the stack, saved RIPs) are valid for code
   objects: they **keep the component alive** (marking, 6.9) and, since code
   never moves, need no pin. Invalid candidates are ignored (they are not
   live references).
5. **Pin**: record the object in a *pinned-object set* (a hash table or a bit per
   16-byte granule). Mark its page with `PINNED`.

Pinned objects stay where they are; everything else evacuates normally:
- A page containing at least one pinned object is **promoted in place** (its
  `gen` becomes the target generation) so the pinned objects keep valid
  addresses. Its other objects are **not** kept: if reached by tracing they are
  copied out like any other object (`evacuate` checks the pinned-object set,
  6.5); in step 6 of 6.1 every non-pinned object left on the page is overwritten
  with an unscanned filler, so stale pointers in dead or already-copied
  objects do not act as roots on later collections.
- Consequently a pinned page's `bytes_used` may include filler gaps. Filler
  headers preserve page walkability (section 7).

### 6.3 Scavenging old-generation cards

For each page `p` with `gen > k` (and the pseudo-static/immobile regions)
that has at least one dirty card:
1. For each dirty card `c` in `p`, determine the object(s) overlapping
   `[c.start, c.end)`; use `scan_start_offset` to find the first object
   boundary at or before `c.start`.
2. For each such object, scavenge only the slots lying inside the card range
   (object slots as determined by the object's type: all boxed words for
   vectors/closures/conses, bitmap-selected words for instances, boxed
   header portion for code components, etc.).
3. Scavenging a slot applies **evacuate** (6.5) to it.
4. After the page is done, for every card: if no slot in it points to a
   younger-than-`p.gen` generation (checking the *post-evacuation* values),
   set the card clean; else leave it dirty.

Cards are an over-approximation: scanning a dirty card with no young pointers
is only wasted time.

### 6.4 Cheney scan with page-based to-space

Standard Cheney uses a single to-space with a *scan pointer* chasing the
*free pointer*. With page-structured to-space:

- The collector keeps, per target generation and page type, an allocation
  region exactly like a mutator's (to-space allocation).
- A work list / page range of **to-space pages that contain unscanned
  objects** is maintained. Each page records how far it has been scavenged
  (`scan_pointer` within `[page_start, page_start + bytes_used)`).
- Loop:

```
while exists to-space page P with unscanned bytes:
    scavenge P from its scan_pointer to its bytes_used (the bytes_used can
        grow as new objects are copied onto it while we scan)
```

Scavenging an object means: for each tagged slot, call `evacuate(slot)`.
Raw (unboxed) slots are skipped: strings, float arrays, bignum digits, double-float
payloads, code-component instruction bytes, the raw slots of instances
(from the layout bitmap), and the raw words of header-only objects.
This terminates when the scan pointer meets the free pointer on every
to-space region (the Cheney invariant).

Breadth-first traversal order means objects are copied in the order they
are discovered. (Depth-first or hybrid reordering to improve locality is an
optional refinement, e.g. copying the pointed-to cdr list immediately
to keep lists contiguous. The kernel does both: section 13,
[D227](decisions/core-runtime.md#d227-depth-first-copying-with-cheney-as-the-fallback-gcmd-64).)

### 6.5 Evacuation (`evacuate`)

Given a slot containing a descriptor `d`:

```
evacuate(slot):
    d = *slot
    if d is an immediate or fixnum: return
    obj_addr = d & ~15                  ; untagged address
    page = page_of(obj_addr)
    if page is outside condemned from-space (gen > k, static, free, or SCRATCH/to-space):
        return                          ; not moved
    if page is in immobile space:       ; condemned only on a full GC
        mark_in_place(obj_addr); return ; 6.9 (code: mark the whole component)
    if object at obj_addr is in the pinned-object set: return   ; stays in place (6.2)
    if object at obj_addr is already forwarded:
        *slot = forwarding_address_of(obj_addr) | lowtag(d)
        return
    ; copy
    size = object_size(obj_addr)                      ; header/lowtag based
    new = allocate_in_to_space(size, page_type_for(object))
    memcpy(new, obj_addr, size)
    install_forwarding_pointer(obj_addr, new)
    *slot = new | lowtag(d)
```

Key points:
- The **lowtag of the original descriptor is preserved** when rewriting the slot
  (a function-pointer or instance-pointer to the same underlying object
  retains its tag).
- **Function pointers** (lowtag `1011`) designate one of three things; the
  header widetag at `d - 11` (for closures and funcallable instances) or the
  simple-fun header decides: a **closure** and a **funcallable instance** are
  ordinary dynamic-space objects, copied like any other (their `function` slot
  is then scavenged: it points to a simple-fun inside immobile code); a
  **simple-fun** lives inside an immobile code component, which never moves:
  evacuate only *marks* the owning component (`fun_addr -
  header.offset_to_code_words*8`, 6.9) and leaves the slot unchanged.
- Target page type is chosen from the object's widetag (cons -> CONS page,
  unboxed -> UNBOXED page, others -> BOXED). Code, symbols, fdefns and
  layouts never reach `evacuate`'s copy path: they are in immobile or static
  space.
- The target generation is `g_target` determined in 5.3. Objects copied into
  the same generation as their referrer need no card dirtiness; a copied object
  can never be *younger* than its to-space parent, since both land in the
  target generation. Cards of to-space pages are computed after copying
  (4.4 item 3).
- Large objects (section 2.3): not copied; instead promote their pages in
  place: set `gen = g_target`, push onto the to-space "unscanned page" list so
  their slots are scavenged.

### 6.6 Forwarding pointers and relocation

Relocation is the process of updating every reference to a moved object.

**Forwarding pointer representation**

After copying, the first word of the old object is overwritten (the normative
encoding is OBJECT-LAYOUT.md 12.1; restated here):

```
header-bearing object:  old[0] = new_address | lowtag     ; (word & 3) == 3
cons cell:              old.car = FORWARD_CONS_MARKER ; old.cdr = new_address | lowtag
```

The marker must be distinguishable from any valid first word of an object:
- For header-bearing objects every legal header has an other-immediate low
  nibble, so any first word whose low two bits are `11` (a pointer lowtag) must
  be a forwarding pointer.
- For **cons cells** (no header), the car may legitimately hold any
  descriptor. Use a dedicated sentinel: overwrite `car` with a special
  **`FORWARD_CONS_MARKER`** immediate (an other-immediate widetag value
  that Lisp code can never store in a car), and `cdr` with the new
  address. 
- A header word also encodes the object length. A forwarded object's size is
  recovered from its **copy** (follow the forwarding pointer; the copy's header
  has the same length; conses are always 16 bytes). This is what lets the
  collector walk and wipe pinned pages in step 6 of 6.1 after forwarding
  pointers have been installed over their headers.

**Updating references**

References are updated lazily as they are discovered:
1. Roots (stacks aside) are scanned and each slot is passed through `evacuate`,
   which either copies the target and installs a forwarding pointer, or finds
   an existing forwarding pointer, and in either case rewrites the slot to the
   new address.
2. Each object copied to to-space has its own slots scanned later by the Cheney
   loop, thereby rewriting its outgoing references.
3. Because every reachable slot is visited exactly once from a reachable
   object, after the scan completes there are no references to from-space
   non-pinned objects among reachable data.
4. Slots on pinned objects and on promoted-in-place pages are scavenged in
   place the same way.
5. **Code components never move** (they live in immobile space), so the
   collector performs no code relocation and keeps no code fixups for GC
   purposes. Machine code may therefore embed absolute addresses of immobile
   and static objects, and `REL32` displacements between code, fdefns and
   static data stay valid forever. The only time code addresses change is a
   **core rebase** at restore time (SAVE-RESTORE.md 4.7), which uses the
   per-component fixup list in `.lgcmap` (COFF.md 7.3). Dynamic-space objects
   referenced from code (boxed constants) are ordinary tagged slots in the
   component's boxed prefix, scavenged via cards like any slot in an old object
   (the prefix is an old-object slot range; stores into it, e.g. fdefn or
   constant patching, take the write barrier). Code never embeds the address
   of a *movable* dynamic-space object in its instruction bytes.
6. **Return addresses on stacks** point into code components. Because stack
   contents are conservative roots, a return address keeps its code component
   alive (marked, 6.9); no pinning is needed because code is immobile.
7. **Saved register contexts** (e.g. interrupted threads) are scanned
   conservatively exactly like stack words: movable referents are pinned,
   code and immobile referents are marked.
8. **Interior pointers in C/foreign code (SAPs)** are not heap references and
   are never updated; objects passed to foreign code must be pinned explicitly
   (`with-pinned-objects`, which holds the object in a stack slot so the
   conservative scan finds it).

**Address-based hashing**

EQ-hash tables keyed by address become invalid when objects move (section 8.4).

### 6.7 Size computation

`object_size(addr)` is needed for copying, heap walking, and pin lookup:

| Object                | Size                                          |
|-----------------------|-----------------------------------------------|
| cons                  | 16 bytes                                      |
| instance (header)     | `align16((1 + length) * 8)`                   |
| simple-vector         | `align16((2 + length) * 8)`                   |
| specialized array     | `align16(16 + ceil(length * bits / 8))` (+ NUL for strings) |
| bignum                | `align16((1 + digits) * 8)`                   |
| double-float          | 16                                            |
| symbol                | 48                                            |
| closure               | `align16((2 + nvalues) * 8)`                  |
| code component        | `align16(boxed_words*8 + code_bytes)`         |
| filler                | stored length                                 |

### 6.8 Unboxed and mixed objects

- **Unboxed objects** (bignum, floats, specialized arrays): copy bytes only; never
  scavenged.
- **Instances**: the layout's bitmap (a bit per slot, 1 = tagged) drives
  scavenging; raw slots are skipped.
- **Code components**: scavenge the boxed header region (constants, debug
  info, entry slots) as tagged words; skip the instruction bytes. Code is
  in immobile space and is never moved, so no fixups are applied (6.6 item 5).
- **Weak vectors, hash tables, weak pointers**: handled specially (section 8).
- **Fillers**: a *filler* header (widetag + length) exists to cover gaps (end
  of an allocation region, wiped dead objects) so pages can always be walked
  linearly.

### 6.9 Non-moving collection of immobile space

Immobile space (code, symbols, fdefns, layouts) is collected **in place**,
only during a **full collection** (`k = 5`, which condemns every generation and
the immobile region). Minor GCs treat it as an old region: dirty cards only.

Data structures:
- A **mark bitmap**, one bit per 16 bytes of immobile space (allocated at
  boot with the page table; 1 bit per 16 B is 1/128 of the space).
- An explicit **mark stack** (growable, in the boot heap; on overflow set an
  `overflow` flag and rescan the immobile region for marked-but-unscanned
  objects).

Algorithm, integrated with the copying phases of 6.1:
1. Roots mark immobile objects through `evacuate` (6.5): `mark_in_place(obj)`
   sets the object's mark bit (for a code component, the bit of the component
   header, never an interior simple-fun) and, if it was unmarked, pushes the
   object on the mark stack. Conservative stack/register words that point into
   immobile objects (including return addresses) call `mark_in_place` after
   validating against the object walk (6.2 step 3-4).
2. The Cheney loop (6.4) is extended: whenever it would otherwise terminate,
   pop the mark stack, scavenge each popped object's tagged slots with
   `evacuate` (marking further immobile objects, copying dynamic-space
   objects), and continue until both the to-space scan and the mark stack are
   empty.
3. After weak processing (section 8), **sweep**: walk each immobile page object
   by object; every unmarked object is overwritten with a filler and added to
   the immobile **free list** (size-segregated; adjacent fillers coalesce); an
   immobile page that becomes entirely free returns to the page pool. Marks are
   then cleared. Symbols reachable through a package are kept by that
   package's own table (a strong reference); fdefns are kept by their symbols
   and by calling code's constants; layouts by their instances.
4. Allocation in immobile space (the loader, `compile`) is first-fit from the
   free list, else bump from the unused tail. Objects are 16-byte aligned like
   everywhere else.

Immobile objects hold pointers to dynamic-space objects (symbol values, fdefn
function slots, code constants), so after any collection their cards are
recomputed exactly like old-generation cards (4.4 item 3, treating `IMMOBILE`
as older than every dynamic generation). Static space is never swept.

## 7. Heap Walking Invariants

To be implementable, the heap must be linearly parsable page by page:

- Every page's used part `[page_start, page_start + bytes_used)` is a sequence
  of whole objects, each starting at a 16-byte boundary, with no gaps (gaps are
  covered by filler objects).
- Consequently, closing an allocation region writes a filler over unused
  remaining space if the page is later walked beyond `bytes_used`, or simply
  records `bytes_used` accurately.
- Cons pages: sequence of 16-byte cons cells.
- Large-object continuation pages: skip to the next page not marked
  `LARGE_CONTINUED`.

## 8. Weak Objects, Finalizers, and Hash Tables

### 8.1 Weak pointers

During scavenging, weak pointers' `value` slot is **not** treated as a strong
reference. The weak pointer object is placed on a chain
(`weak_pointer_chain`). After the Cheney loop reaches a fixpoint:
for each chained weak pointer: if its referent survived, update the `value`
slot (new address if forwarded); otherwise break it (store the
broken-weak-pointer marker/NIL). **Survived** means: forwarded, in the pinned
set, marked in immobile space (6.9), or not condemned in this collection
(older generation, static space). Newly broken pointers may allow other
objects to die; weak pointers themselves must be live to be processed.

### 8.2 Weak hash tables

For weakness `:key`, `:value`, `:key-and-value`, `:key-or-value`: the table's
storage vector is not scavenged strongly. Repeat until no change:
scavenge pairs whose liveness condition is met (e.g. for `:key` weakness,
a pair's value is scavenged if its key is already live; this is
*ephemeron* semantics); after the fixpoint remove dead pairs (set the
entries to empty and thread them into the free list).

### 8.3 Finalizers

Objects with finalizers are registered through weak pointers (D136).
After weak processing a Lisp worker detaches broken registrations and
calls their zero-argument functions outside the registry lock. Objects are
not resurrected. A callback that captures its referent keeps it alive.
The weak hash tables in section 8.2 remain a design, not an implementation.

### 8.4 Address-sensitive (EQ/EQL) hash tables

A hash table whose hash depends on object addresses is flagged
(address-sensitive bit in its header). Upon moving any key, the table's
**rehash-needed** flag is set; the next access rehashes. Implementation: the
collector, when it scavenges the key vector of such a table and observes that a
key moved (the slot changed), sets the table's `needs-rehash` flag.
Pinned or immobile keys that did not move need no rehash. Alternatives:
stable per-object hash stored in the header/extra slot (then no flag needed).

## 9. Collection Triggering, Safe Points, and Threads

### 9.1 Stop-the-world

1. The thread requesting GC (or the thread that hit the trigger) takes the
   global GC lock.
2. The initiator sets `stop_requested` and sends an inter-processor interrupt
   (IPI) to every other CPU running a Lisp thread (there are no POSIX
   signals and no polled safepoints). The interrupt handler, on its per-CPU
   interrupt stack, saves the interrupted context into the thread structure.
   If the thread was inside a pseudo-atomic sequence, the handler sets the
   *pseudo-atomic-interrupted* flag and resumes it; the thread traps and parks
   when it leaves the sequence. Otherwise the thread parks immediately.
   Interrupt handlers must not heap-allocate except inside a PA-safe sequence.
3. Each parked thread's saved context is scanned conservatively (6.6 item 7).
4. When all are parked, the collector runs; afterwards threads resume.

### 9.2 Allocation regions at GC time

All threads' open regions are closed (their unused tail becomes filler or
is reflected in `bytes_used`) before the collector begins so the page table
exactly describes the heap.

### 9.3 `collect_garbage(gen)` API

```
(gc :gen n)  ; collect generations 0..n (n defaults to 0); promotion per 5.3
(gc :full t) ; collect all generations 0..5 (and optionally scrub pseudo-static)
```

Also expose: `(bytes-consed-between-gcs)`, `(generation-number-of-gcs-before-promotion g)`,
`(generation-average-age g)`, and hooks `*after-gc-hooks*` run in the
mutator context.

## 10. Verification and Debugging Aids

A heap verifier (run under a debug flag before and after each GC) checks:

1. Every page's used region parses into whole objects.
2. Every tagged slot in every live object points to a valid object start with
   a compatible lowtag, within an allocated page.
3. **Card invariant** (4.6): for each clean card on an older-generation page, no slot
   in the card points to a younger generation.
4. No pointers to free pages; none to `SCRATCH` after GC completes.
5. No forwarding pointers remain reachable after GC.
6. Generation byte counts equal the sum of page `bytes_used` for each generation.

Useful modes: *gc-stress* (collect on every region refill), *scrub on free*
(fill freed pages with a poison pattern so stale pointers fault or fail
verification), and logging of per-GC bytes copied, pinned pages, and times.

## 11. Implementation Plan (Suggested Order)

1. Page table, free-page search, allocation regions, large-object allocation.
2. Object size/scavenge dispatch tables keyed by widetag (and layout bitmaps for
   instances).
3. Non-generational stop-the-world copying GC with precise heap and conservative
   stack pinning (sections 6.1-6.7).
4. Generations and promotion policy (section 5): tag pages with `gen`; copy
   from `0..k`; target `k` or `k+1`.
5. Card table and mutator barrier (section 4); scavenging of dirty cards
   (6.3); card cleaning and the card invariant.
6. Weak pointers, weak tables, finalizers, address-sensitive hash tables
   (section 8).
7. Code-component relocation and fixups (6.6), or place code in non-moving
   immobile space to avoid it.
8. Multi-thread stop-the-world (section 9).
9. Heap verifier and stress modes (section 10); tune thresholds.

## 12. Parameters (defaults)

| Parameter                              | Default                    |
|----------------------------------------|----------------------------|
| `PAGE_BYTES`                           | 32 KiB                     |
| `CARD_BYTES`                           | 512 B                      |
| Dynamic space size                     | configurable (e.g. 8 GiB)  |
| `bytes_consed_between_gcs`             | 5% of dynamic space (max ~ 53 MiB) |
| `number_of_gcs_before_promotion` gen 0 | 1                          |
| `number_of_gcs_before_promotion` gen 1..4 | 1                       |
| `minimum_age_before_gc`                | 0.75                       |
| Large object threshold                 | 4 pages                    |
| Generations                            | 0..5 + immobile + pseudo-static |
| Static space size                      | configurable (default 16 MiB) |
| Immobile space size                    | configurable (default 256 MiB; static + immobile < 2 GiB) |
| `ARENA_BASE`                           | 0x1000_0000                |

## 13. Current Target Implementation (kernel.lisp)

The running kernel implements a simplified form of sections 4-6 without a
per-page GC table. [D143](decisions/storage-and-images.md#d143-canonical-heap)
places the dynamic arena in slot 64 and the card and first-object tables in
slot 96. R12 subtracts the first dynamic card number, not the low DMA base.

- The arena is split at boot into fixed regions `[gen0 2U][gen1 4U][gen2 4U][gen3 10U][spare 10U]` (U = arena/32 rounded to pages; [D169](decisions/storage-and-images.md#d169-a-2u-nursery)); each has a cons half and a vector half with separate bump pointers (conses and vector headers cannot be told apart by a linear walk).
- `collect(g)` condemns exactly generation g and copies survivors to g+1 (generation 3 into the spare, after which the two swap). A cascade then collects g+1 when its half exceeds its trigger: U/4, U/4 and 2.5U for generations 1 to 3. Nothing checks for room while copying; the triggers guarantee it, since a half receives at most a whole cascade from below on top of its trigger (1.25U and 1.5U of the aging halves' 2U; 4U of generation 3's 5U). A major collection that leaves a generation 3 half over 3U signals HEAP-EXHAUSTED; over 4U the kernel halts, since a full nursery (U a half) might not fit.
- Roots are the stack plus all non-clean 512-byte cards of generations above g, scanned over their used extents. Card states during a collection: 0 dirty, 1 clean, 2 scanned with no younger pointer (becomes clean), 3 still points to a younger generation (stays dirty).
- Survivors are copied depth first ([D227](decisions/core-runtime.md#d227-depth-first-copying-with-cheney-as-the-fallback-gcmd-64)): a list along its cdrs into adjacent conses, then what each car or element refers to. The stack holds 16,384 ranges of slots (256 KiB of boot heap, state +64 and +72). What does not fit is left to a Cheney scan, which starts at the first object left in each half (state +24 and +40, 0 when there is none).
- Vectors larger than half the nursery are allocated directly in generation 3.
- `(gc n)`, `(gc-verify)`, `(generation-of x)`, `(generation-count g)` and `(generation-bytes g)` expose it to tests (DECISIONS.md section 5).
- A first-object table (one qword per card, pointer at state +16) records the object covering each card's first byte, so dirty cards in vector areas are scanned without walking from the area start.
