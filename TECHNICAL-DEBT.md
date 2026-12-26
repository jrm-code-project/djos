# DJOS technical debt

Reviewed 2026-12-20 at `c80ae78`. The findings below describe that
revision, not the behavior after the changes recorded here.

The inventory covered 203 tracked `.lisp` files. This is a targeted review
of first-party runtime, CLC, kernel and host tooling, not a line-by-line
audit of every file. Generated data and Quicklisp overrides were not
reviewed in depth. Source locations refer to the revision above.

| Priority | Work | Evidence |
|---|---|---|
| P1 | 1. Aborted writes; 2. stale close; 3. inconsistent hash keys | Reproduced in QEMU |
| P2 | 4. Timeout decoding; 5. failed links; 6. disk discovery; 7. unwind layout | Source inspection |
| P2 | 8. Kernel lock contention; 9. runnable waiters; 10. whole-file buffering | Guest measurements below |
| P3 | 11. Compiler/interpreter parity; 12. kernel assembly boundaries; 13. host paths | Maintenance and portability |

## Disposition (2026-12-20)

1. **Abort:** creation and replacement wait for commit. Aborting discards
   pending writes, not a previous `finish-output`. Non-file cleanup still runs.
2. **Stale close:** normal close shares the dirty check with `finish-output`.
   Dirty streams validate their last committed snapshot under the file
   commit mutex. A conflict signals `file-error` and leaves the stream
   open for abort. `concurrent-file-commits` races two creators;
   `fat32-volume` covers stale writes in memory and through FAT case aliases.
3. **Hash equality:** `equalp-vector-keys` exercises equivalent active
   vectors, including strings, in both directions across growth and GC.
4. **Timeouts:** `threads-and-signals` checks both calls for unreadable,
   invalid and zero deadlines. Each timespec is read once.
5. **Linking:** resolve imports and relocate each member in private storage.
   Check space for code, the saved object and unit-table growth under the
   kernel lock before allocating. `failed-links` rejected 18 attempts,
   including REL32 overflow and pool exhaustion, without changing permanent
   allocation or publication state, then linked a valid member.
6. **Discovery:** report failed reads with context and continue probing
   other partitions. `disk-discovery` also checks quiet blank media.
7. **Unwind ABI:** shared offsets and tagged kinds preserved emitted bytes.
   Continuations, listener frame transfers and the runtime fixed point passed.
8. **Lookup:** bypass locking only for revalidated EQ or fixnum-EQL head
   hits. In a four-vCPU sample, 40,960 shared fixnum reads went from
   40,978 kernel lock acquisitions to 7 (12 on repeat). All sums agreed
   for private/shared tables, fixnum/heap keys, one/four CPUs and with/without
   forced GC. Misses, rehashes and mutations still take the lock.
9. **Waits:** park on thread state or a non-moving counter, with bounded
   retries for owner death. Eight of eight readers sampled blocked on both
   CPU counts. Wake timings varied substantially; no latency claim.
10. **File input:** a mounted `(unsigned-byte 8)` input stream uses one
    16 KiB window when size and range reads are native. Reading 32 bytes
    of a 1 MiB FAT file took 49 rather than 2,065 sectors. Size is fixed at
    open, not contents; a short refill signals `file-error`. Text, mixed
    I/O and output retain buffering. Two append commits still cost 2,081
    sectors read and 4,236 written; a write-side change needs to preserve
    seek, abort and explicit commit semantics.
11. **Bindings:** `binding-parity` checks initialization order, specials,
    supplied flags, duplicate keys and malformed calls/forms. Keep the
    bootstrap paths independent: EVAL must work before CLC loads, and the
    host macro must work without the runtime.
12. **LAP:** isolated evacuation and world-stop/start with register, lock
    and return contracts. Three kernel variants were byte-identical after
    each extraction.
13. **Discovery:** `run-tests.lisp` resolves sibling projects relative to
    itself and reports source and tool paths. Separate clones passed all
    host suites and a guest boot with `DJOS_QEMU` and `DJOS_FIRMWARE`.

## P1 — Reproduced correctness problems

The probes used `DJOS-CLC-TEST::boot-split` in disposable guests. File
probes used the in-memory filesystem, not a mounted data disk. The examples
describe observed behavior, not existing regression tests.

### 1. Aborting an output stream commits partial contents

`with-open-file` passes `:abort t` on abnormal exit
(`clc-runtime/macros.lisp:1022-1029`). `close` explicitly ignores it
(`clc-runtime/streams.lisp:686-693`). For `:supersede`, `open` also
stores an empty file before the body runs, then installs a hook that
stores the whole buffer (`clc-runtime/pathnames.lisp:751-765,817-826`).

**Probe:** write `"original"`, reopen with `:direction :output :if-exists
:supersede :if-does-not-exist :create`, write `"partial"`, then `throw`
out of `with-open-file`. Reopening returned **`"partial"`**.

**Fix:** separate discarding a file buffer from releasing stream resources.
Defer replacement until commit; skipping the close hook alone leaves the
earlier truncation. Keep cleanup hooks for sockets and other streams.
Test successful replacement, an aborted new file, an aborted replacement,
and an exit after an explicit `finish-output`. Repeat on a disposable
mounted volume before claiming filesystem-wide behavior.

### 2. Closing an untouched stream can undo a later write

`file-write-back` checks and clears the dirty flag, but `close` bypasses
that check. The file hook unconditionally stores `:io` and `:output`
buffers (`clc-runtime/streams.lisp:686-693,914-927`;
`clc-runtime/pathnames.lisp:782-789,823-826`).

**Probe:** open `"old"` for `:io :if-exists :overwrite` and leave that
stream untouched. Replace the file with `"new"` via a second stream.
Reading before and after closing the first stream gave **`"new"` then
`"old"`**. No concurrency was required.

**Fix:** route normal file close and `finish-output` through the same
dirty-aware commit operation. Track intentional creation/truncation
separately from data writes. Test a clean `:io` close, an empty successful
supersede, and `finish-output` followed by close with no new writes.
This does not by itself resolve conflicts between two dirty writers.

### 3. `equalp` can say two keys match while `gethash` misses

`equalp` compares vectors by their active length and elements. The hash
instead treats strings separately and samples general arrays by physical
size (`clc-runtime/hashtables.lisp:113-127,150-154,280-293`). A bucket
miss prevents the equality test from running on the stored key.

```lisp
(let ((table (make-hash-table :test 'equalp))
      (key (vector #\a #\b)))
  (setf (gethash "AB" table) :found)
  (list (equalp "AB" key) (gethash key table :miss)))
;; DJOS: (T :MISS)    Expected: (T :FOUND)
```

The same miss occurred with a capacity-three vector containing `1 2 3`
and a fill pointer of two, looked up using `(vector 1 2)`.

**Fix:** use the same active-length seed, sampling bound, depth rule and
element normalization for all rank-one keys, including strings. Test both
insertion directions, changes to inactive elements, and lookups after
growth and GC. Updating via an equivalent key must leave the count at one.

## P2 — Failure handling and shared contracts

### 4. An unreadable `epoll_pwait2` timeout becomes an unlimited wait

`user-timespec` returns `nil` for a failed read. `epoll_pwait2` passes
that through as the same `nil` used for no deadline. Nearby `ppoll`
checks for failure but reads the structure twice
(`clc-runtime/process-signals.lisp:135-138`, `clc-runtime/syscalls.lisp:223-231`,
`clc-runtime/process-epoll.lisp:93-100`).

Decode once into separate timeout and error values. Distinguish a null
pointer, an unreadable structure, an invalid nanosecond field and a valid
zero timeout. Exercise both calls with bounded guest tests; only the null
pointer should request an unlimited wait.

### 5. Failed FASL links can consume permanent space

`%link-unit` allocates code before resolving all symbols and relocations.
It copies the COFF object and records the unit **before** checking for an
external entry point (`clc-runtime/system.lisp:238-271`). The kernel
advances `:code-next` (`kernel.lisp:562-618`), and the image writer walks
the accumulated unit table (`clc-runtime/genesis.lisp:78-102`,
`clc-runtime/system.lisp:841-850,976-989`). The error paths shown do not
roll those steps back.

Preflight the entry point, imports and relocation kinds before allocation.
Publish the unit only after successful linking. Measure free pool bytes
and unit count before and after repeated failed loads, then save and
restore an image. Treat reclaiming *successfully* linked old definitions
as separate work: live closures and saved return addresses may need them.

### 6. Disk discovery hides read failures

`disk-partitions` and `volume-kind` read device sectors. `mount-disks`
wraps the entire partition search in `ignore-errors`, so a read error
while probing one partition can skip the rest of that device. `disks`
also suppresses partition enumeration errors
(`clc-runtime/partitions.lisp`, `clc-runtime/mounts.lisp`).

Keep an unrecognized format quiet, but report device, partition or sector
and condition on an I/O failure. Handle errors per partition where safe.
Test a blank device, a failed partition-table read and two partitions
where the first probe fails and the second is readable.

### 7. The unwind record is an implicit compiler/runtime ABI

`push-unwind-entry` emits six words; two pop paths hard-code 48 bytes
(`clc/clc-codegen.lisp:405-425`, `clc/clc-codegen-nodes.lisp:497`).
The unwinder and continuation code independently read offsets 8, 24,
40 and 44 (`clc/clc-unit.lisp:120-144`, `clc-runtime/threads.lisp:165-174,200-211`).
In particular, runtime `4` is the **tagged representation of kind 2**,
not a fourth kind. The high half of that word holds the interrupt mask.

Define one layout and kind vocabulary alongside the existing thread and
frame layouts in `constants.lisp`. Keep the distinction between tagged
kinds and raw byte offsets explicit. Require unchanged emitted bytes for
the mechanical conversion, then exercise `continuations`, debugger frame
transfers, interrupt masks and `runtime-build-fixed-point`.

## P2 — Measure before optimizing

### 8. Independent hash tables contend on the kernel lock

Since D189 a lookup takes no lock, and insertion and removal hold the
kernel lock only to change links. An address-dependent table still
relinks all its entries on its first lookup after a GC, and any table
does when it grows, but in steps with the lock free in between (D190,
`%relink-step`, `clc-runtime/hashtables.lisp`).

Compare independent versus shared tables on one and four CPUs, using
fixnum and heap keys, with and without forced collections. Record rehash
counts, kernel-lock hold/wait cycles and lookup latency. If rebuilds
dominate, evaluate stable identity hashes before changing synchronization.
Preserve `hash-tables-smp` and insertion-order behavior.

### 9. Waiting threads remain runnable

`join-thread`, contended mutex acquisition and `condition-wait` retry
with `thread-yield` (`clc-runtime/threads.lisp:358-364,392-407,461-472`).
`touch` inherits that behavior when a future's computation owns its mutex
(`clc-runtime/threads.lisp:493-516`). In contrast, completion ports already
use `%wait-word` with a deadline (`clc-runtime/completion-ports.lisp:153-168`).

Measure idle CPU use and wake latency with many readers of one slow future.
Prototype parking first for long waits, with a stable non-moving wait word,
a predicate recheck before sleep and wakeup on abandonment. Test timeout,
interrupt, owner death and notification just before sleeping. Preserve
the ability of a toucher to run queued work in a saturated pool.

### 10. Small stream operations can copy a whole file

`open` fetches the entry and copies its contents into adjustable storage.
`file-stream-contents` copies again at commit, even for a small edit
(`clc-runtime/pathnames.lisp:727-746,766-783,817-826`). Range operations
already exist at `clc-runtime/pathnames.lisp:542-575`.

After items 1–2, measure peak heap use and device bytes for reading a
prefix and appending a small record to a large file. Start with a bounded
window for mounted binary input where the backend supports range reads.
Keep text decoding, seek behavior and the intentional `force-output`
versus `finish-output` distinction intact.

## P3 — Reduce the cost of future changes

### 11. Language rules are maintained in several places

Named `let` has matching rewrites in `clc/clc-convert.lisp:321-330`
and `clc-runtime/eval.lisp:286-296`, plus the host macro in
`named-let.lisp:23-38`. Ordinary lambda lists are parsed by CLC and
walked independently by the interpreter (`clc/clc-convert.lisp:761-805`,
`clc-runtime/eval.lisp:331-373,429`). These paths have different bootstrap
requirements; duplication is not itself evidence of a semantic bug.

Extend `named-let` and the argument-binding corpus with paired compiled
and interpreted cases for initializer order, special bindings, supplied
flags, duplicate keywords and malformed forms. Share pure normalization
only where it introduces no bootstrap dependency. Keep restricted kernel
iteration lowering separate.

### 12. Large LAP generators hide register and control-flow contracts

`kernel-program` starts at `kernel-program.lisp:151` and spans collection,
evacuation, verification and vector allocation (labels at 778, 1344, 1505
and 1521). `interrupt-routines` starts at `kernel-interrupts.lisp:52`
and contains interrupt entry, switching, locking and world-stop logic
(60, 325, 752, 869). The risk is changing a fall-through edge or clobbering
a register expected by a distant label, not the line counts alone.

Extract one contiguous label group at a time into a form-producing helper.
Document inputs, clobbers, lock state and fall-through. Compare assembled
bytes before and after, in addition to `assembler-matches-lap-for-the-kernel`:
two assemblers can agree on the same unintended source change.

### 13. Test discovery depends on the author's checkout

`run-tests.lisp:33-34` registers absolute `D:` checkout paths, whereas
`build.lisp:15-19` derives its paths from `*load-truename*`. QEMU and
firmware defaults are Windows installation paths (`clc/clc-test.lisp:189-192`).
This makes it harder to tell which checkout a host suite actually loaded.

Use the build's relative discovery in the runner, allow explicit tool
overrides, and print resolved ASDF source directories and emulator paths
once. Verify `--no-qemu` and a guest smoke test from a second checkout
outside the default location, with the original checkout still present.
