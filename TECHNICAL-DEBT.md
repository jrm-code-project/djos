# DJOS technical debt

Two reviews are recorded here, of 2026-12-20 (items 1-13) and 2026-12-26
(items 14-27). All items are resolved. Each review starts with what was done;
the findings below it are kept for their evidence and describe the old code.
Numbers are never reused, so "item 14" stays a stable citation.

## Review of 2026-12-26, at `970c18a` (resolved)

**Scope.** A static pass read all first-party Lisp: 324 of the 348 tracked
`.lisp` files, without `gabriel/`, `ql-overrides/` and `font.lisp`. It
looked at definition sizes, identical bodies, names mentioned only once,
swallowed errors and host compiler warnings. The leads were then checked in
the source, and items 14-16 reproduced with probes. It was not a line-by-line
audit: the kernel's locking, the collector, the file systems' on-disk formats
and the NT driver layer were not reviewed in depth.

| Priority | Item | Evidence |
|---|---|---|
| P1 | 14. Certificate chains ignore CA and usage constraints | Reproduced on the host |
| P1 | 15. A restored image keeps the old boot's clock | Reproduced in QEMU |
| P1 | 16. Closed streams still read, and silently lose writes | Reproduced in QEMU |
| P2 | 17. One slow or hostile client can hold `http-serve` | Source inspection |
| P2 | 18. `*boot-state*` is a hand-kept list with no check | Item 15 is an instance |
| P2 | 19. Failures that leave no trace | Source inspection |
| P2 | 20. The ANSI suite is not part of any test run | Source inspection |
| P2 | 21. TCP recovers from loss only by timeout | Documented; not measured |
| P2 | 22. Changing a file on a volume rewrites all of it | Rest of item 10 |
| P3 | 23. 16 GiB test guests queue for memory | Counted in one full run |
| P3 | 24. Thirteen host compiler warnings hide new ones | Counted in one build |
| P3 | 25. Dead definitions | Static pass |
| P3 | 26. Repeated helpers and unnamed Win32 status codes | Static pass |
| P3 | 27. Very long assembly generators; stale notes | Static pass |

### Disposition (2026-12-26)

14. **Certificates:** a chain is refused for a CA's path length, a key usage
    without `keyCertSign`, a purpose other than the caller's, and any critical
    extension the code does not know, name constraints among them.
    `certificate-constraints` compares each verdict with OpenSSL's.
15. **Clocks:** the three variables are reset when an image starts.
    `image-save-and-boot` compares the clock with the RTC after a restore.
16. **Closed streams:** `close` replaces the stream's functions with ones that
    signal, so open streams pay nothing. The console's streams stay usable.
17. **HTTP server:** a thread per connection, one deadline per request, a body
    limit of 16 MiB that the caller can change, strict lengths (D218). The
    handler still runs in the caller's thread, so a slow handler delays others.
18. **Boot state:** host test `image-state-is-declared` requires every variable
    the runtime changes to be in `*boot-state*` or on the list of those that
    outlive a boot.
19. **Silent failures:** the three sites use `report-failure`, which writes
    each site and condition type once a boot.
20. **ANSI suite:** `run-tests.lisp --ansi` runs it in 8 shards, about 5 min.
    All 19,776 tests pass. It and the work around it found five defects, now fixed:
    `equalp` said no for equal pathnames; `compile-file` returned wrong
    warning and failure flags; `load` of a stream ignored `:verbose`;
    `adjust-array` lost the element of an array of rank 0; and `loop` set NIL
    when a hash-table clause named it as the variable to ignore.
21. **TCP:** early segments are kept, the timeout is measured, three duplicate
    acknowledgments send a segment again, windows are scaled and a closed one is
    probed (D219). 600 KB with 2% loss went from 34.7 s to 1.7 s. No SACK.
22. **Writing files:** an append writes only what was added. The two appends of
    item 10 cost 2,050 sectors read and 6 written, not 2,081 and 4,236. A
    change inside a file writes the blocks that changed (D221), except on FAT32
    when the length changes too. Appending a character above 127 to a
    volume's text file used to signal a type error; fixed.
23. **Guest memory:** the listener's default is 2,048 MiB. Tests that compile much
    on the target ask for 8,192: with 4,096 the heap runs out for the compiler
    and for SERIES. `sls-listener-checkpoint` asks for 16,384; it needs memory
    above 4 GiB. In a full run no guest waited for memory, but the slowest
    shard without a failure still took 1,626 s, against 1,747 s before.
24. **Warnings:** the definitions moved up, and `run-tests.lisp` fails on any
    compiler `WARNING`. Its first run found another, `*ubuntu-test-files*`.
25. **Dead definitions:** deleted, except `*declaration-symbols*`. Nothing reads
    it, but naming those symbols puts them in the target's COMMON-LISP package,
    as the comment above it says. `check-sequence` guarded nothing that the
    sequence functions do not already refuse.
26. **Repeated helpers:** one `%word` for the six memory readers, and one each
    of `zero-octets`, `rotl32` and `ascii-octets` in `bytes.lisp`. The Win32
    test scripts share `programs/win32-prelude.lisp`, and the common status codes
    are constants in `win32.lisp`.
27. **Long generators:** `kernel-program` is 95 lines, over `kernel-boot.lisp`,
    `kernel-collector.lisp`, `kernel-allocation.lisp` and `kernel-smp.lisp`, and
    `runtime-routines` is split too. Six kernel variants and the genesis unit are
    byte-identical. `%syscall-dispatch` looks its number up in a table of 82
    `define-system-call` definitions; that object grew from 357 to 611 KB. The
    header of `xhci.lisp` is current.

### P1 - Reproduced correctness problems

#### 14. Certificate chains ignore CA and usage constraints

`parse-certificate` stores the path length, the key usage and every extension
with its critical flag (`clc-runtime/x509.lisp:174-215`), but
`certificate-chain` (`:264`) checks only signatures, dates, the host name and
`ca?`. Nothing reads `path-length` or `key-usage` at all. The TLS client
(`clc-runtime/tls.lisp:490`) and Schannel (`win32-schannel.lisp:582`) both
rely on it.

**Probe:** chains made with OpenSSL, checked by both for the host `a.test`:

| Chain | `openssl verify` | DJOS |
|---|---|---|
| Ordinary leaf | OK | `:OK` |
| CA below a `pathlen:0` CA | path length constraint exceeded | **`:OK`** |
| Issuer whose key usage lacks `keyCertSign` | invalid CA certificate | **`:OK`** |
| Leaf with only `clientAuth` | unsuitable certificate purpose | **`:OK`** |
| Leaf with an unknown critical extension | unhandled critical extension | **`:OK`** |
| Leaf outside its CA's name constraints | permitted subtree violation | **`:OK`** |

An attacker still needs a CA that chains to a trusted root, but a constrained
intermediate can then speak for any host.

**Fix:** enforce path length, `keyCertSign` and `serverAuth`, and refuse any
critical extension the code does not understand. That last rule also makes
name constraints fail safely until they are implemented. Add the rows above
to the host tests beside `tls-against-openssl`.

#### 15. A restored image keeps the old boot's clock

`*tsc-origin*` and `*tsc-per-second*` (`clc-runtime/time.lisp:89-90`) and
`*realtime-offset*` (`clc-runtime/process-signals.lisp:146`) are set once,
when nil. None is in `*boot-state*` or reset by an init hook, so an image
measures the new machine's counter against the old machine's.

**Probe:** a guest calibrated, waited 25 s, saved an image and booted it:

| | Internal real time | `realtime-ns` minus the RTC |
|---|---|---|
| Before saving | 25,726 ms | 0.01 s |
| After restoring | **-925 ms** | **-33.64 s** |

Linux programs therefore get a wrong `CLOCK_REALTIME`, by more the longer the
saved system had run. The rate is also the old machine's: on a CPU with
another TSC frequency, `sleep` and every timeout should be wrong by the ratio.
That is inferred from the code; both boots here ran on one CPU.

**Fix:** add the three variables to `*boot-state*` with value nil. Extend
`image-save-and-boot` to compare `realtime-ns` with the RTC after a restore.
Check first whether any saved deadline depends on internal time continuing.

#### 16. Closed streams still read, and silently lose writes

`check-open` (`clc-runtime/streams.lisp:601`) signals an error for a closed
stream, but nothing calls it. `read-char` (`:811`) and `write-char` (`:975`)
do not look at the open flag.

**Probe:** `read-char` on a closed file stream and a closed string stream
returned `#\a`. `write-char` followed by `finish-output` on a closed output
file signalled nothing, and the character never reached the file.

**Fix:** check at the operations' entry points, or make `close` replace the
stream's functions with ones that signal, which costs the fast paths nothing.
Cover character, byte and sequence operations, and leave `close` on a closed
stream and `open-stream-p` legal.

### P2 - Robustness and coverage

#### 17. One slow or hostile client can hold `http-serve`

`http-serve` handles one connection at a time (`clc-runtime/net-http.lisp`).
Its docstring calls `timeout` the seconds a client may take to send its
request, but each `tcp-read` gets the whole timeout again (`:74`, `:102`). A
client that sends one byte at a time, each within the timeout, blocks everyone
else. A `Content-Length` header alone also makes the server allocate up to
64 MiB before any body arrives (`:97`), and `:junk-allowed t` (`:95`) reads
`10abc` as 10.

Use one deadline for the whole request, grow the body as it arrives with a
limit the caller can set, and reject malformed lengths. Then decide whether
connections need their own threads.

#### 18. `*boot-state*` is a hand-kept list with no check

`*boot-state*` (`clc-runtime/system.lisp:904`) names 127 variables from many
files. Forgetting one has no symptom until an image is restored, as item 15
shows. Others not listed include the Win32 tables `*w-dialogs*`,
`*w-controls*`, `*w-drop-targets*` and `*w-clipboard*`, although `*w-windows*`
is; no failure was reproduced for these.

Let a file declare such a variable where it defines it, for example with a
`define-boot-variable` macro that registers the reset value. Until then, a
host test could require each runtime `defvar` that is assigned at run time to
be either listed or on an explicit list of variables that survive.

#### 19. Failures that leave no trace

About 60 runtime sites use `ignore-errors`, and many suit cleanup. These hide
a defect in the code they run:

- `w-serve-requests` (`clc-runtime/win32-gui.lisp:259`) answers 0 for any
  error in a request from another thread;
- `run-finalizers` (`clc-runtime/weak-pointers.lisp:86`) drops a serious
  condition in a user's finalizer;
- `%syscall` (`clc-runtime/syscalls.lisp:34`) ends a foreign-library call on
  any serious condition without recording it, while the path for processes
  below it reports.

Send them through one reporting function, limited to once per site and
condition type, as unknown system calls already are.

#### 20. The ANSI suite is not part of any test run

`run-ansi-chapter` (`clc/clc-ansi.lisp:276`) must be called by hand with
`ANSI_TEST` set. The last full result in the validation records is from
2026-12-06: 19,713 passed, none failed. The compiler and runtime have changed
a great deal since, most recently in float inference (D217), so whether that
still holds is unknown.

Add an opt-in `--ansi` option to `run-tests.lisp` that runs the chapters in
parallel and expects no failures. Run it once by hand first, to see whether
anything has regressed.

#### 21. TCP recovers from loss only by timeout

`clc-runtime/net-tcp.lisp:8-20` says so itself: segments out of order are
dropped, and there is no window scaling or SACK. The retransmission timeout
starts at 1 s whatever the round trip, there is no fast retransmit, and the
review found no congestion control. One lost segment should stall a transfer
for about a second, and the 64 KiB window limits fast, distant links.

Measure first, with loss and delay added on the host side. Keeping segments
that arrive out of order and estimating the round trip are likely the
cheapest gains.

#### 22. Changing a file on a volume rewrites all of it

Item 10 fixed reading only. `open` still loads the file, `file-committer`
stores it whole, and when another file has changed meanwhile
`file-snapshot-current?` reads it all again to compare
(`clc-runtime/pathnames.lisp:771-842`). Item 10 measured two appends at 2,081
sectors read and 4,236 written.

Appending is the case to do first, since volumes offer `:write-range`. Keep
the guarantees for abort and conflicts from items 1 and 2.

### P3 - Cost of future changes

#### 23. 16 GiB test guests queue for memory

`listener-session` (`clc/clc-genesis-session.lisp:140`) and
`boot-disk-unattended` (`clc/clc-genesis-selfhost.lisp:10`) default to
16,384 MiB. In the full run of 2026-12-26 a guest waited for host memory 26
times, 25 of them for that size, and the slowest shard took 1,747 s. Many
similar tests already pass with 2,048.

Lower the default and let the tests that need more ask for it. `CLAUDE.md`
gives 77 s for CLC-QEMU, which that run did not come near; update it.

#### 24. Thirteen host compiler warnings hide new ones

A clean build of the test system reports 13 full `WARNING`s. All are variables
or constants used above their definitions: `*gc-state*` and seven `+gen-...+`
style constants in `kernel-cpu.lisp` (defined later, in `kernel-exports.lisp`),
`*skip-failing-forms*` and `*skipped-forms*` in `clc/clc-unit.lisp`,
`+symbol-widetag+` in `clc/clc-convert.lisp`, `*stress-common-forms*` in
`clc/clc-stress.lisp` and `*scancode-prefix*` in `clc/clc-keyboard.lisp`.

They are harmless today, but a misspelled variable would look the same. Move
the definitions up, then have `run-tests.lisp` fail on any `WARNING`. Compare
the kernel bytes before and after moving the kernel's.

#### 25. Dead definitions

Each name below occurs once in the Lisp sources, at its definition, and in no
document. Standard Common Lisp names and entry points used by scripts were
excluded. Check for names built at run time before deleting.

- **Leftovers:** `lambda-list-keywords-placeholder` (`macros.lisp`),
  `*toplevel-fn*` (`clc.lisp`), `+runtime-root-slot+` (`clc-codegen.lisp`),
  `*declaration-symbols*` (`environment.lisp`), `readtable-case*`
  (`reader.lisp`), `synonym-stream-symbol*` (`streams.lisp`).
- **Predicates and helpers:** `class-slot-value-cell?`, `structure-class?`,
  `condition-class?`, `function-generic-function?`, `key-event-shift?`,
  `check-sequence`, `some-list`, `bound-value`, `float-series`, `put-u48`,
  `%package-tables`, `process-of-thread`, `nt-interrupt-calls`,
  `base64-encode`.
- **Win32:** `w-error-status`, `w-dialog-text`, `w-default-id`,
  `w-minus-one`, `w-sent`, `w-property-set-copy`.
- **Tests:** `kb-state` (`clc-keyboard.lisp`).

`check-open` is in the same state but should be used, not deleted (item 16).
`check-sequence` deserves the same question: is a check missing?

#### 26. Repeated helpers and unnamed Win32 status codes

- **Raw memory:** `%page-entry`, `%word`, `%memory-word` and `%xhci-ref64`
  have the same body in four runtime files; `%stack-word` and `word64` share
  another. Keep one of each in the first file loaded.
- **Text to octets:** six functions with one body, among them `ascii-octets`
  (`tls.lisp`), `ntfs-octets` and `text-octets`.
- **Win32 test programs:** nine files in `programs/` define their own
  `settle`, and three each `control`, `middle`, `color-at` and `count-color`.
  A shared prelude would do.
- **Status codes:** `#x80070057` is written out 13 times in five files,
  `#xC0000005` 12 times in four, `#x80004005` and `#xC0000008` nine times
  each. None has a constant. Name the common ones once.

Some duplication is deliberate and should stay: `disk-image.lisp` must compile
alone on the target, `boot.lisp` defines stand-ins that later files replace,
and macro helpers exist at compile time and run time.

#### 27. Very long assembly generators; stale notes

Item 12 took out two groups, but `kernel-program` (`kernel-program.lisp:295`)
is still one function of 1,666 lines and `interrupt-routines`
(`kernel-interrupts.lisp:382`) one of 1,616. Next come `runtime-routines`
(383 lines, `clc/clc-unit.lisp:156`) and `%syscall-dispatch` (349,
`clc-runtime/syscalls.lisp:102`). Continue as item 12 did, one group at a
time with identical bytes.

The header of `clc-runtime/xhci.lisp:21` says hubs and mice are "not yet"
supported; the file has routes through hubs, and `usb-keyboard` tests both.

## Review of 2026-12-20, at `c80ae78` (resolved)

The findings below describe that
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

### Disposition (2026-12-20)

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

### P1 — Reproduced correctness problems

The probes used `DJOS-CLC-TEST::boot-split` in disposable guests. File
probes used the in-memory filesystem, not a mounted data disk. The examples
describe observed behavior, not existing regression tests.

#### 1. Aborting an output stream commits partial contents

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

#### 2. Closing an untouched stream can undo a later write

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

#### 3. `equalp` can say two keys match while `gethash` misses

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

### P2 — Failure handling and shared contracts

#### 4. An unreadable `epoll_pwait2` timeout becomes an unlimited wait

`user-timespec` returns `nil` for a failed read. `epoll_pwait2` passes
that through as the same `nil` used for no deadline. Nearby `ppoll`
checks for failure but reads the structure twice
(`clc-runtime/process-signals.lisp:135-138`, `clc-runtime/syscalls.lisp:223-231`,
`clc-runtime/process-epoll.lisp:93-100`).

Decode once into separate timeout and error values. Distinguish a null
pointer, an unreadable structure, an invalid nanosecond field and a valid
zero timeout. Exercise both calls with bounded guest tests; only the null
pointer should request an unlimited wait.

#### 5. Failed FASL links can consume permanent space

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

#### 6. Disk discovery hides read failures

`disk-partitions` and `volume-kind` read device sectors. `mount-disks`
wraps the entire partition search in `ignore-errors`, so a read error
while probing one partition can skip the rest of that device. `disks`
also suppresses partition enumeration errors
(`clc-runtime/partitions.lisp`, `clc-runtime/mounts.lisp`).

Keep an unrecognized format quiet, but report device, partition or sector
and condition on an I/O failure. Handle errors per partition where safe.
Test a blank device, a failed partition-table read and two partitions
where the first probe fails and the second is readable.

#### 7. The unwind record is an implicit compiler/runtime ABI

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

### P2 — Measure before optimizing

#### 8. Independent hash tables contend on the kernel lock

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

#### 9. Waiting threads remain runnable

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

#### 10. Small stream operations can copy a whole file

`open` fetches the entry and copies its contents into adjustable storage.
`file-stream-contents` copies again at commit, even for a small edit
(`clc-runtime/pathnames.lisp:727-746,766-783,817-826`). Range operations
already exist at `clc-runtime/pathnames.lisp:542-575`.

After items 1–2, measure peak heap use and device bytes for reading a
prefix and appending a small record to a large file. Start with a bounded
window for mounted binary input where the backend supports range reads.
Keep text decoding, seek behavior and the intentional `force-output`
versus `finish-output` distinction intact.

### P3 — Reduce the cost of future changes

#### 11. Language rules are maintained in several places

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

#### 12. Large LAP generators hide register and control-flow contracts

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

#### 13. Test discovery depends on the author's checkout

`run-tests.lisp:33-34` registers absolute `D:` checkout paths, whereas
`build.lisp:15-19` derives its paths from `*load-truename*`. QEMU and
firmware defaults are Windows installation paths (`clc/clc-test.lisp:189-192`).
This makes it harder to tell which checkout a host suite actually loaded.

Use the build's relative discovery in the runner, allow explicit tool
overrides, and print resolved ASDF source directories and emulator paths
once. Verify `--no-qemu` and a guest smoke test from a second checkout
outside the default location, with the original checkout still present.
