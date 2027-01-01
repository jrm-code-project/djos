# Validation Record: Kernel, Compiler and Objects

Part of the decision log; [DECISIONS.md](../DECISIONS.md) is the index and states the rules. Each entry is one verified implementation step, newest first and dated.

The specification checks, then milestones M0-M4: the kernel, the cross-compiler and its prelude, the
on-target GC and its simulators, heap objects, and the OS session's reader, printer and evaluator.

- DJOS starts in Hyper-V's processor compatibility mode (D243, 2027-01-01).
  - Cause, found with marks on the serial port: the first write to static space after `ExitBootServices`, on a page that the firmware maps read-only.
  - In that mode (4 CPUs, 2 and 8 GiB) the forms of `page-fault-registers` keep the XMM registers in all four threads, without AVX: the case that
    D242 had seen only in QEMU. `test-hyperv-pcid.ps1 -Compatible` (new) passes its 11 checks, with busybox processes on four CPUs. The listener disk
    saves a checkpoint and resumes it, and finds the model disk.
  - New test `boot-in-used-memory`: QEMU fills static space with #x5B before the boot. The kernel before fails it.
  - A kernel that first fills all free memory with junk also boots, in both modes.
  - At 2 GiB in that mode the self-host disk runs out of heap (D243, limits), so the script gives this VM 8 GiB.
  - Found on the way: `test-hyperv-pcid.ps1` and `test-hyperv-genesis.ps1` took a line cut off at `genesis: initr` for an error and turned the VM off.
    They wait for the line's end now.
  - Passed besides: `test-hyperv-pcid.ps1` and `test-hyperv-genesis.ps1` without the mode, and the full suite with CLC-SELFHOST (5,969 checks).
    Not run: real hardware.
- A page fault keeps the vector registers (D242, 2027-01-01).
  - New test `page-fault-registers`: four threads at once take 32 page faults each with all of XMM0-15, then YMM0-15, then ZMM0-31 and
    K0-7 loaded, and a word in the values buffer. The handler zeroes the registers, collects and returns three values. Half of the registers' words are
    addresses of young objects, which the collections move and must leave alone in the registers. Also on a CPU without AVX (`qemu64`).
  - On the kernel before, not one of the 32 faults kept them, in any thread and for any of the three.
  - A fault on a zeroed page takes 2.2 microseconds instead of 1.7 (WHPX, 15 rounds of 8,192 pages, twice).
  - Passed besides: CLC-SMOKE, the source rules, `page-faults`, `memory-regions`, `memory-regions-smp`, `mapped-files`, `single-level-store`,
    `raw-arrays`, `model-disk`, the four AVX tests and `stepper`. Not run: real hardware.
  - On Hyper-V, 4 CPUs with AVX-512: the forms of `page-fault-registers`, built into a boot disk, keep all three sets in all four threads; on the
    kernel before, in no fault. This kernel also read all of Gemma through the window with the host's checksum.
  - Found on the way: with Hyper-V's processor compatibility mode (`-CompatibilityForMigrationEnabled`) DJOS does not start, before this change
    either: a triple fault between `kernel running` and `boot services exited`. So the case without AVX ran only in QEMU. D243 corrects it.
  - The full suite with CLC-SELFHOST: 5,964 of 5,965 checks. `model-disk-swap` failed, as QEMU found a port in use: RUN-TESTS.LISP kept the ports of
    its parallel children 100 apart, but those of one child span 131. They are 200 apart now, and the full suite passes (5,967 checks).
- AVX-512 is on where the CPU has it (D228, 2026-12-27).
  - `avx-512-state-preserved`: two ring-3 programs keep ZMM0-31 and K0-7 over 20,000 system calls each, fork, and signals whose
    handler checks the frame's standard format and zeroes the registers, beside one that uses AVX alone; four Lisp threads keep
    ZMM31 and K7 while an interrupt's function zeroes them and collections run. A signal frame that does not fit its alternate
    stack ends the program. `avx-512-absent`: with AVX512F hidden only AVX is on. `win32-avx` also keeps a ZMM register over a
    fault; the same program prints the same on Windows.
  - With XRSTOR64 given the AVX component alone, the first of these fails.
  - Passed under WHPX on a Ryzen AI 9 HX PRO 370: the host suites, all of CLC-QEMU and CLC-SELFHOST (5,718 checks). The elevated
    Hyper-V scripts pass (22, 29 and 11 checks; PCID is not offered here), and a probe there read XCR0 = #xE7 on each of 4 CPUs
    and ran the ring-3 program.
  - Not run: CLC-ANSI, CLC-WINDOWS, and any Intel CPU, whose standard format has AVX-512 at other offsets, or real hardware.
- The collector copies depth first (D227, 2026-12-27).
  - `collector-order`: lists built side by side come out with adjacent conses; data nested 100,000 deep, weak pointers and a
    circular list survive the collection of every generation. `collector-short-stack` does the same with a stack of one range.
    The simulator has the same algorithm, tested with stacks of 0 to 100 ranges and by its random mutator.
  - Old and new kernel in turn, two boots each, WHPX: `(gc 3)` of 300,000 lists of 8 took 8.4 and 6.5 ms, of a tree of a
    million conses 18.1 and 13.8 ms, of a tree of 262,000 vectors 20.7 and 16.1 ms; a minor collection 1.9 and 1.7 ms. Visiting
    300,000 lists out of order took 185 and 97 ms; walking the same data in order took the same time as before.
  - Passed under WHPX: GC-SIM, GC-GEN-SIM, CLC, CLC-SMOKE, all of CLC-QEMU with 60-second stress tests, and CLC-SELFHOST.
    Not run: CLC-ANSI, CLC-WINDOWS and the Hyper-V scripts.
- AVX is on where the CPU has it (D226, 2026-12-27).
  - `avx-state-preserved`: three ring-3 programs at once keep YMM0-15 over 20,000 system calls each, fork, and signals whose handler
    zeroes them; four Lisp threads keep YMM0 while an interrupt's function zeroes it and collections run. `avx-absent`: on QEMU's
    `qemu64` CPU AVX stays off, and the program sees that. `win32-avx`: a Windows program goes on after a fault with its register
    whole; the same program prints the same on Windows.
  - With XRSTOR64 taken out, or the exception path's high halves dropped, the first and the last of these fail.
  - Passed under WHPX, now with `-cpu max`: the host suites, all of CLC-QEMU and CLC-SELFHOST (5,500 checks). The elevated Hyper-V scripts pass
    (22, 29 and 11 checks; PCID is not offered here), and a probe there read XCR0 = 7 on each of 4 CPUs and ran the ring-3 program.
  - Not run: CLC-ANSI, CLC-WINDOWS, `run-qemu.sh`, and any Intel or real hardware.
- The root directory's Lisp files are simplified (2026-12-27).
  - Repeated kernel LAP is made by shared macros and generators (`each-cpu`, `evacuate-slots`, `flush-tlb`,
    `end-of-interrupt`, `running-guard` and others). The boot disk and the data disk share the writers of the GPT, the
    FAT32 boot sector and directory entries, and CRC-32 has a table. 14 constants nothing used are gone. With
    these changes alone, six kernel variants, a disk image, a VHDX, a data disk and the 183 runtime units were
    byte-identical.
  - The kernel changed on purpose afterwards. `:world-stop` looks at the `parked` flags between its pauses, as
    `:tlb-shootdown` does (D117), instead of always waiting 20,000 of them. `:note-object` returns at once for an
    object that covers no card's start. Some redundant instructions are gone.
  - A minor collection with three other CPUs busy took 57 to 270 microseconds, against 567 to 750 with the fixed wait
    (300 collections a round, WHPX, each boot's slower first round left out).
  - Passed under WHPX: the host suites, CLC-SMOKE, all of CLC-QEMU with 60-second stress tests, and CLC-SELFHOST.
    Not run: CLC-ANSI, CLC-WINDOWS and the Hyper-V scripts.
- The kernel's long generators and the system-call dispatch are split (TECHNICAL-DEBT.md 27, 2026-12-26).
  - Six kernel variants, the genesis unit and the runtime units are byte-identical before and after, but for `syscalls`, which
    changed on purpose, and `sequences`, which lost a dead function.
  - `syscalls.lisp` has 82 `define-system-call` definitions entered in a table; its object grew from 356,833 to 611,374 bytes.
    `system-call-cost`: 10,145 cycles a call with `-cpu max` and 9,735 with the default model, against 11,133 to 13,746 in
    earlier records.
  - Passed: `elf-program`, `busybox-on-volumes`, `threads-and-signals`, `go-program`, `glibc-programs`, `process-lifetime`,
    `cffi-cages`, `glibc-library-cage`, `large-files`, `mapped-files`, `job-control`, `interactive-shell`, `shell-scripts`,
    the ring-3 and the kernel tests. The full suite with `--selfhost` and `--ansi` under WHPX (5,410 checks) had
    four failing tests: `image-state-is-declared`, for want of an entry for `*system-calls*`, and `disk-fixed-point`,
    `genesis-disk-fixed-point` and `quicklisp-genesis-disk`, whose guests had too little memory. All four passed after that.
    Not run: CLC-WINDOWS and Hyper-V.
- Four ways a thread waited for ever (D209, 2026-12-25), found by reading; no hang had been reproduced before.
  - CLC-QEMU `hangs` (17/17) brings each interleaving about on purpose. The runtime before the change, with the same test:
    a finished task's kill, signal and wake reached the thread that had got its block (1 1 2, now 0 0 0); a waiter whose
    packet a rival took heard `:closed` from an open port; a packet handed to a worker thrown out of its wait was lost and
    its slot kept; a wake word that could not be made left the port's lock held. The checks of `call-with-io-mutex` and
    `mutex-self-deadlock` did not run there, as neither existed.
  - 53 affected CLC-QEMU tests passed under WHPX: threads, interrupts, futures and completion ports; processes, signals and
    Win32 programs (`win32-async` with two CPUs); FAT32, LFS, NTFS, NVMe, AHCI and virtio-blk; images and checkpoints; the
    listener's Ctrl-C; TCP and HTTP. So did smoke, `ir-verifies-runtime` and `runtime-build-fixed-point` (137/137). The
    full suite was not run, nor anything on Hyper-V, whose StorVSC mutex is now held with interrupts off too.
- The kernel lock's changes on Hyper-V (D189-D192, 2026-12-24): the user ran the Hyper-V tests and reports
  that they pass; the scripts proposed were `test-hyperv-genesis.ps1` and
  `test-hyperv-pcid.ps1` (4 CPUs, four busybox processes at once). The stress tests have run only in QEMU.
- Stress tests of the kernel lock and the hash tables (D189-D192, 2026-12-24), `clc/clc-stress.lisp`:
  `hash-table-stress-address`, `hash-table-stress-structural` and `kernel-lock-stress`. Random operations on more threads
  than CPUs, with collections of every generation, `interrupt-thread` and `destroy-thread`; what they check holds for every
  interleaving. With DJOS_STRESS_SECONDS=60 all three passed (39,325 collections, 1.6 million contested insertions,
  639,347 sections, 2,435 threads destroyed). Eight bugs planted one at a time were all caught: a removal that does not
  see that the entry before was removed, an insertion that ignores the bucket's head, a miss that ignores the
  version or the collection count, relinking that does not start again after a collection, a lock taken although
  another CPU has it, a waiter never taken off the count, and D192's parking left out. The first version of the tests
  missed the two about collections, because keys that had reached generation 3 no longer moved.
- Waiting with interrupts off, and process exit (D192, 2026-12-24). `kernel-lock-interrupts-off`: two threads that take
  the lock with RFLAGS.IF clear during 300 collections; on 2b29e1d the first ones never ended ("a collection is
  waiting for a CPU that does not stop"). `process-exit-lock`: while 128 MiB of a program's pages were freed, a look for
  a process waited 100% of the time, and now 2%; two waiters both return only when the memory is back. No NT driver
  that executes CLI was run. The full suite with CLC-SELFHOST passed 4,162 of 4,163 checks on this kernel. The
  other was `hash-table-relink-steps`' measurement: its prober could be waiting for the collection before the
  lookup and count that wait, to the microsecond the collection's time, as the lookup's. In it,
  `user-memory-steps` and `process-exit-lock` only waits begun during the operation count now. The three then passed
  repeatedly, alone and three guests at once, and still fail on the code before D190, D191 and D192.
- The full suite runs every test (2026-12-24). `clc-programs-linux`, `-hyperv`, `-nt`, `-nt-edu` and `-win32` had no
  `in-suite`, so `run-tests.lisp` never ran their 43 tests; `every-test-has-a-suite` now checks that. Two of them
  failed. `win32-fonts` expected the pixels of the console font D188 replaced: the new H has 26, not 34, and
  `fonts.exe` on Windows 11 prints the test's new lines (`FON 1 DJOS Console 16 12 8 0 40 26 0`, `FON32 32 80 104 0`).
  `win32-ripgrep` ran out of heap in 768 MiB: the harness passes `rg.exe` in the initrd, whose files
  `load-warm-modules` keeps as strings, a word per character, so 34 MB of the 37 MB live. It and `win32-threads` have
  1 GiB now, as the larger Win32 tests do. On the way: a string removed from a table or vector is collected, unless
  a stale slot of a live frame still holds it. The full suite
  passed without CLC-SELFHOST, 4,014 checks; the runtime had not changed since it passed with it.
- Ring 3's addresses and long work on its memory (D191, 2026-12-24). The new tests also ran on fb3ce07.
  `ring3-kernel-range`: there the first `munmap` of the entry area froze the guest, on two CPUs without a panic's
  message; now 13 system calls, a signal handler, an entry point and an FS base at 2^63, `brk` at the half's end and
  Win32's three calls give an errno, error 487 or SIGSEGV. `copy-on-write-second-fault` failed there.
  `user-memory-steps`: another CPU's longest wait for the lock was 99% of the time of each operation on 16 MiB
  of pages, and is 11-14% (1% for the unmap of 128 tables with a page each). `user-memory-smp` checks every page and
  frame on four CPUs during collections. The full suite with CLC-SELFHOST passed, 3,431 checks; of the 43 tests it
  does not run, 41 passed, and `win32-ripgrep` and `win32-fonts` failed as they did before D189.
  `hash-table-relink-steps` could miss a wait that lasted until the end of the lookup; corrected, it still measures under
  1% as the best of eight rounds. (Waits of 2.5 ms in some rounds were the collection's before them: see D192.)
- Turns at the kernel lock, relinking in steps, traps inside a section (D190, 2026-12-24). The same forms ran on
  the kernel before and after. Four threads fighting for the lock on five CPUs: waits in which the others took it
  more than eight times fell from 61 and 517 in 10,000 (two runs) to 1 and 0. The first lookups after a
  collection in a table of 300,000 address-hashed entries: another CPU's longest wait for the lock fell from
  99-100% of the time they took to under 1% (best of eight rounds). The four workloads of
  `kernel-lock-contention` took about as long as before. New `kernel-lock-turns`, `hash-table-relink-steps` and
  `hash-tables-relinked-in-steps-smp`; `kernel-lock-sections` now expects a panic for a trap in a section. The
  full suite with CLC-SELFHOST passed, 3,395 checks. It does not run the tests of `clc-programs-linux`,
  `-hyperv`, `-nt`, `-nt-edu` and `-win32`, whose files name no suite; run by name, 41 of those 43 passed.
  `win32-ripgrep` (heap exhausted) and `win32-fonts` (DJOS Console's metrics) failed, and fail the same way on
  a404848, before D189.
- Conditions inside `%with-kernel-lock`, and the REPL guard's removal (D189, 2026-12-24).
  `kernel-lock-sections` now checks that SIGNAL and WARN inside nested sections reach no handler outside them
  and that a section's own handlers still work. It passed with 22 related tests, among them `kernel-stops`,
  `stack-guards`, `heap-exhausted`, `driver-failures`, `genesis-disk-listener`, `kernel-lock-contention`,
  `corpora`, `assembler-matches-lap-for-the-kernel` and `runtime-build-fixed-point`. BREAK has no test. The
  first `corpora` run died before its guest booted, in the host's SBCL ("GC invariant lost", win32-os.c line
  752); two reruns passed.
- What runs under the kernel lock (D189, 2026-12-24). On the old hash tables a handler for a stack that ran
  out in `gethash` ran with interrupts off and the lock held, a yield there halted the system, and comparing
  two circular EQUAL keys stopped a second CPU for good; `hash-tables-outside-the-lock` now passes on both.
  The thread-exit race was provoked by a temporary delay after `:thread-exit`'s `:kunlock`, with full
  collections back to back on four CPUs: without the `:stop-requested` check the heap was corrupted and the
  system died; with it, 42,619 collections ran and `gc-verify` returned zero. New `hash-tables-relinked-smp`
  and `kernel-lock-misuse` pass. One run of a benchmark, in millions of TSC ticks, old → new: 300,000 EQUAL
  string lookups 313 → 113, 100,000 string updates 102 → 40, 300,000 fixnum misses 41 → 31; EQ and fixnum
  hits about the same. The full suite with CLC-SELFHOST passed, 3,384 checks.
- A 2U nursery (D169, 2026-12-22). With aging triggers of U the simulator put 11,456 bytes into
  an 8,192-byte half; with U/4 its new `full-cascade-fits` passes. Host suites, CLC-SELFHOST and
  CLC-QEMU ran, the QEMU groups side by side. Three QEMU tests failed there. `image-save-and-boot`
  sized its array by the nursery (now 2U) where it meant U: fixed. `image-disk-on-target` and
  `genesis-disk-listener` got no output from a guest under that load. All three passed rerun
  outside the full run. DERIV and BOYER under WHPX, before → after:

  | Guest | Nursery, MiB | DERIV collections per 1,000 | DERIV, ms | BOYER collections per 300 | BOYER, ms |
  | --- | ---: | ---: | ---: | ---: | ---: |
  | 2 GiB | 52 → 104 | 143 → 72 | 1.66 → 1.65 | 62 → 31 | 12.8 → 12.8 |
  | 8 GiB | 118 → 236 | 63 → 32 | 1.66 → 1.64 | 27 → 14 | 13.0 → 12.9 |

  Half the collections, the same time: minor collections are not what these benchmarks wait for.

- SB-THREAD (2026-12-19). The same client ran on SBCL and compiled inside
  a two-CPU DJOS listener: thread identity and multiple values, timeout and
  abort joins, recursive and nonblocking locks, counted and broadcast wakeups,
  semaphores, interrupts, TLS reads and writes, barriers and reader/writer
  exclusion. CLC-QEMU `sb-thread`, `threads-smp`, `thread-interrupts`,
  `thread-interrupts-smp`, `image-save-and-boot` and `asdf-load-system`:
  70 checks passed.

- Page hashing and ELF mapping runs (D93, 2026-12-19). `tools/page-bench.lisp` on QEMU/WHPX,
  2 GiB, three boots each of `e3130c0` and the optimized runtime. Medians in millions of guest
  TSC ticks, before → after. Each phase starts after a full collection, outside the timing.
  Cache fills retain the same frame for each key to exclude disk I/O; probes sample 1,024 hits.

  | File span | Cache fill | Warm probes | Longest chain |
  | --- | ---: | ---: | ---: |
  | 4 MiB | 21.537 → 3.627 | 11.222 → 2.096 | 1,024 → 2 |
  | 16 MiB | 318.183 → 14.112 | 47.350 → 2.065 | 4,096 → 2 |
  | 32 MiB | 1,233.196 → 28.392 | 75.680 → 2.073 | 8,192 → 2 |
  | 64 MiB | 3,128.981 → 57.453 | 77.047 → 2.184 | 8,192 → 2 |

  Loading a 4 MiB demand-paged ELF segment took 68.267 → 3.112 and made 1,024 VMAs → 1.
  For 4,096 successful lookups, 478.453 → 1.317 on that ELF and 246.366 → 111.419 with
  1,024 disjoint VMAs on both versions. Both lookup batches went from two collections to none;
  `gc-verify` returned zero on all six boots. CLC-QEMU `elf-mapping-runs`, `elf-program`,
  `process-lifetime`, `shared-file-pages`, `cffi-cages`, `dynamic-programs`, `glibc-programs`
  and `threads-and-signals` passed 80 checks, including split offsets, holes, overlapping
  segments and cache invalidation.
- Thread-safe hash tables (2026-12-15). `gethash`, `(setf gethash)`, `remhash`, `clrhash` and the `maphash` snapshot run under the recursive kernel lock (`with-table-lock` in hashtables.lisp; the table is type-checked first, since nothing may signal while the lock is held), so every table is synchronized and `:synchronized` is accepted and redundant. CLC-QEMU `hash-tables-smp` (four CPUs, one EQL and one EQUAL table) passes, as do `threads-smp`, `kernel-probes` and `corpora`.
- Heap exhaustion (2026-12-15). The old generation's trigger is 2.5U per half (was 4U). After a major collection the heap is checked against a soft limit (4.125U: `heap-low` raised, `HEAP-EXHAUSTED` signalled at the next function entry via `:stack-limit` -1, error code 9) and a hard limit (5.44U: `arena exhausted` with old-generation byte counts, trigger and collection count). While `heap-low` is set every collection is full; large allocations may use the reserve above the trigger. CLC-QEMU `heap-exhausted`, `kernel-stops`, `stack-exhausted` (apply list 1.5M) pass; `m8-exit` fails here only on the environment's socket `Access is denied`.
- Kernel LAP readability (2026-12-14). Named UART ports, UEFI service
  aliases and macros for checked calls and serial messages left five PE
  images byte-identical (bare, interrupts off, ESP, ESP with console,
  and console with image search). `assembler-matches-lap-for-the-kernel`,
  `kernel-probes`, `genesis-disk-image` and `disk-fixed-point` passed
  all 54 checks.
- D130, self-host and bare boots (2026-12-13). All three self-host
  fixed points passed, including the disk built with the target's own
  restricted compiler. The only two QEMU failures were Windows locks on
  `warm.bundle` before bare boots. With separate ESPs, `named-let`,
  `restricted-iteration`, `kernel-probes`, `restricted-entry` passed
  in that order (24 checks).
- D130, restricted kernel Lisp (2026-12-13). Verified stack bounds in
  bytes: `pick-thread` 176, `finish-generation` 360, `record-object` 120,
  `relocate-image` 480 and `verify-heap` 696 (the maximum). `kernel-probes`,
  `image-save-and-boot`, `stack-guards` and `threads-smp` passed 71 checks.
  `restricted-iteration` swapped two values 100,000 times without the
  runtime; `restricted-effects` rejects non-tail calls, wrong arity,
  escaping iteration functions and malformed bindings.
- D128, compiled text console (2026-12-13). `genesis-disk-console` reads
  back keyboard echo and a scrolled line with tab and backspace after a
  form feed. Together with `interactive-shell`, `genesis-disk-image`,
  `kernel-probes` and `graphics-bochs`, 91 QEMU checks passed.
- Kernel generator pilot (2026-12-13). `DJOS-KERNEL-SYS` emits the shared
  page-table walks and register saves/restores at image construction time.
  With the same genesis member, the printed LAP sequences and EFI bytes
  matched the pre-refactor versions for all three ESP variants below.
  Both assembler comparisons passed (4 checks), as did `kernel-probes`,
  `memory-regions-smp`, `threads-smp`, `ring3-thread` and `disk-fixed-point`
  (68 checks), including compiling the generators on DJOS.

- Named layout constants (2026-12-13). Against `2cbcfec`, the changed Lisp
  sources have 777 fewer numeric literals net (decimal, hex and binary
  tokens outside strings and comments, excluding `constants-test.lisp`).
  The collector's state and generation fields are local to the kernel;
  paging, card barriers, frame regions, image and FASL records, keyboard
  rings and FAT32 layouts use `DJOS-CONSTANTS`. All runtime COFF units
  and three ESP kernel variants (no console, console, console with image
  search) matched the baseline byte for byte, 23,742,382 bytes in total.
  `--selfhost`: 840 host, 1,001 QEMU and 61 self-host checks passed,
  including the compiler, runtime and disk fixed points.

- D125, boot linker and final comparison (2026-12-13). With the same
  genesis bundle, console, ESP and image search, `kernel-program` emits
  6,789 instruction forms against 7,510 at `413840f` (exclude `:global`,
  `:align`, `:label`, `:data`), 721 fewer; 29 exports against 35.
  `boot-link` checks a cross-member call through both COFF name encodings,
  a missing definition at build time and a bad CRC at boot. `run-tests.lisp
  --end-toplevel-options --selfhost`: 837 host, 999 QEMU and 61 self-host
  checks passed, none skipped. Includes both assemblers' PE byte comparison,
  relocated image boots and all three self-host fixed points.

- D125, raw heap snapshot (2026-12-13). `image-save-and-boot` and
  `genesis-disk-image`: 71/71 with Lisp writing both heap frames and
  computing their CRCs directly over the snapshot instead of unpacking D37.

- D125, frame pool in `environment.lisp` (2026-12-13). Removed four kernel
  exports and their primitives. `high-frames`, `memory-regions-smp`,
  `shared-file-pages` and `process-lifetime`: 52/52, including reuse of
  shared pages, frames above 4 GiB and return to the initial live count.

- D97 step 4, part 2: console input moves into the runtime (2026-12-12).
  - streams.lisp: `input-poll` is Lisp (`uart-poll`, `ps2-poll`, `vkbd-poll`, `scancode-char`,
    `vkbd-attach`); the modifiers and the synthetic keyboard's ring are boot state
    (`*keyboard-state*`, `*vkbd-ring*`, `*vkbd-mask*`), the tables `*keymaps*` come from
    constants.lisp `keymap-octets` (`*keyboard-layouts*` and `keymap-bytes` moved there from
    kernel.lisp).
  - Kernel: the polling routines, the keymap tables and exports `GENERIC-INPUT-POLL` and
    `GENERIC-VKBD-ATTACH` are gone (34 exports remain; CLC primitives `input-poll` and
    `vkbd-attach` with them). The UART probe runs in every kernel, so the console flags say whether
    COM1 exists; a console kernel still probes the i8042. The console block's line-discipline and
    keyboard fields are gone (their offsets stay unused).
  - Checks: DISK 127 (the runtime's tables), CONSTANTS 152, CLC 265; CLC-QEMU
    `genesis-disk-console` 9 (PS/2 keys, the synthetic-keyboard ring with wrap, Unicode and E0
    keys, the VHDX on a machine without an i8042), `genesis-disk-listener` 38, `interactive-shell` 7
    (the terminal's input thread), `kernel-probes` 12, `image-save-and-boot` 34,
    `genesis-disk-image` 26.
  - The full suite with `--selfhost` passed (about 7.5 minutes), including the fixed points: the
    target evaluates `keymap-octets` when it rebuilds streams.lisp (`runtime-build-fixed-point`
    48).

- D97 step 4, part 1: the kernel routines only the old path used, deleted (2026-12-12).
  - Exports gone (no CLC primitive or unit code calls them): the arith, type, arity and undefined
    traps, `ARITY-FIXUP`, `GC-COUNT`, `WRITE-FIXNUM`, `READ-CHAR`, `GET-TIME`, `LOAD-BUNDLE`,
    `MEMBER-TABLE`; 36 remain.
  - Routines gone with them: the console's cooked line discipline (`:read-char`, `:input-wait`,
    `:echo-rubout`; the runtime's streams.lisp has its own), the serial `:read-char`,
    `:receive-bundle` and the `:warm t` path, `:runtime-load-bundle` (the runtime's `fasload` links
    run-time units), `:get-time`, `:write-fixnum`.
  - `kernel-program` takes keywords only: the old test FUNCTION and ARGUMENT, `:fault`,
    `:semispace-limit` and `:warm-argument` are gone; the entry is called with 0, as genesis always
    was. About 400 lines fewer.
  - Kept: the boot-time linker (`:load-bundle`, `:load-fasl`, `:resolve-symbol`), which links the
    embedded genesis unit and serves `genesis-resolve-name`; the image routines (`save-lisp-and-die`).
  - Checks: CLC 265 (with `assembler-matches-lap-for-the-kernel`); CLC-QEMU `kernel-probes` 12,
    `kernel-stops` 7, `image-save-and-boot` 34, `genesis-disk-console` 9, `genesis-disk-listener`
    38, `genesis-disk-image` 26, `threads-smp` 14; CLC-SELFHOST `disk-fixed-point`.

- D97 step 3, the old path deleted (2026-12-12).
  - Deleted:
    - the cross-compiler (`compiler.lisp`, `packages.lisp`, `djos-compiler.asd`) and the COMPILER
      suite;
    - the OS session and its storage stack (`os.lisp`, `storage.lisp`, `vmbus.lisp`,
      `pathnames.lisp`, `fasl-loader.lisp`);
    - the cold image and warm load (`cold.lisp`, `fasl-writer.lisp`, `cold-fasload.lisp`, `cold/`,
      `warm/`), library FASLs (`lib/`, `build/lib.fasl`), and D37's images;
    - the KERNEL suite (108 tests, `kernel-test.lisp`; what tested the kernel itself moved to CLC-QEMU
      in step 1) and OS-QEMU and WINDOWS (`os-test.lisp`, `data-disk-test.lisp`).
  - `djos-kernel` is `font.lisp` and `kernel.lisp` alone, with no dependency on the old compiler:
    `kernel-program` requires a BUNDLE (`fasl-bytes` is gone).
  - New system `djos-disk` (`disk-image.lisp`, `elf-image.lisp`, `data-disk.lisp`, `vhdx.lisp`)
    replaces `djos-os`. Its host suite DISK (126 checks) holds the disk, VHDX, data-disk, keymap and
    font tests.
  - `member-frame` moved into clc-test.lisp. `make-data-disk.lisp` writes an empty data disk.
  - `run-tests.lisp` runs CONSTANTS, GC-SIM, GC-GEN-SIM, SYSRAW, DISK and CLC on the host, then
    CLC-QEMU in five shards.
  - CLAUDE.md, README.md, and notes in COLD.md and DATA-DISK.md updated.
  - The full suite with `--selfhost` found one defect, from step 1 (fixed in its own commit):
    `%genesis-restore` added 1 to the kernel's tagged collection count. The old doubling `gc-count`
    had hidden the odd word; once that was fixed, it read as a non-fixnum after an image boot.
    - CLC-QEMU `image-save-and-boot` (34) and `genesis-disk-image` (26) failed on it, and pass with
      the fix, as does `runtime-build-fixed-point` (48).
  - Full suite with `--selfhost`, otherwise clean: CONSTANTS 152, GC-SIM 28, GC-GEN-SIM 192,
    SYSRAW 47, DISK 126, CLC 265, the other CLC-QEMU shards, and CLC-SELFHOST.

- D97 step 2, the listener disk is the default boot (2026-12-12).
  - `build.lisp` writes only the genesis disks (listener, Quicklisp, self-host) and, until step 3,
    `build/lib.fasl`; no more `djos.img`, `djos.vhdx`, `build/esp/` or `build/cold/`.
  - `run-qemu.ps1`/`run-qemu.sh` boot `djos-genesis.img` by default: a window with the framebuffer
    console and PS/2, COM1 in the terminal, 2 GiB, the NIC, the data disk; `-Quicklisp`
    (`--quicklisp`); `-Genesis` is accepted and does nothing.
  - `run-hyperv.ps1` boots `djos-genesis.vhdx` by default, with `-Quicklisp`/`-SelfHost`; `-Cold` is
    gone, and the VM is turned off whenever the boot ends.
  - `test-hyperv.ps1` is deleted: `test-hyperv-genesis.ps1` covers StorVSC, the synthetic keyboard
    and the data disk shared with Windows.
  - GETTING-STARTED.md, LOADING.md, README.md and docs/README.md describe only the listener disk.
  - Checks:
    - `build.lisp` builds the three disk pairs;
    - `run-qemu.ps1 -Headless -NoDataDisk` boots the disk to the listener's banner (input piped into
      QEMU's `-serial stdio` from a script never reaches the guest on Windows, so typing was not
      checked this way; CLC-QEMU `genesis-disk-console` and `genesis-disk-listener` type at the same
      disk over TCP and on PS/2);
    - the scripts parse (PowerShell parser, `sh -n`).

- D97 step 1, the console checks on the listener disk (2026-12-12).
  - CLC-QEMU `genesis-disk-console` (9 checks) takes over OS-QEMU's `os-keyboard-and-framebuffer`,
    `os-vmbus-keyboard-ring`, `os-vhdx-boots-without-ps2` and `os-reboot-resets-the-machine`:
    - a form typed on PS/2 is echoed and answered on the framebuffer console, read off a screendump;
    - a fabricated synthetic-keyboard ring attached with `vkbd-attach` gives the console the line
      "Hi!", every packet consumed (the read index at 424 after wrapping);
    - `(reboot)` resets the machine;
    - `qemu-img` reads the genesis VHDX back as the raw disk, and the VHDX boots on
      `q35,i8042=off` and answers on COM1.
  - The runtime gains `reboot` (system.lisp, imported into COMMON-LISP-USER), over the new CLC
    primitive `%reset-system` (export `GENERIC-RESET-SYSTEM`).
  - `listener-session` takes `:format` and `:machine`, and a `(:screen pathname)` item.
  - `screen-lines`/`read-ppm` moved into clc-genesis.lisp.
  - Tests:
    - host CLC (265);
    - CLC-QEMU `genesis-disk-console`, `genesis-disk-listener` (38);
    - CLC-SELFHOST `runtime-build-fixed-point` (48).

- D97 step 1, the kernel's collector and stop checks as CLC probes (2026-12-12).
  - CLC primitives over the collector's test exports: `%gc`, `gc-verify`, `generation-of`,
    `%generation-count`, `%generation-bytes`.
  - CLC-QEMU `kernel-probes` (12 checks), on one boot:
    - collection counting, promotion through generations 1-3, immediates;
    - old-to-young stores through dirty cards;
    - a vector bigger than half the nursery allocated in generation 3, with deep dirty cards;
    - strings among vectors, and ageing while minor collections dominate;
    - a clean `gc-verify` after each;
    - the kernel's CRC-32 check value, `resolve-name`, the boot information block, and PCI port I/O.
  - CLC-QEMU `kernel-stops` (7 checks): thread 0's exception panic, thread 0's stack overflow, and
    arena exhaustion.
  - Two defects found and fixed:
    - `gc-count` shifted the kernel's already-tagged count again, so it reported twice the
      collections. Every caller compared deltas, so nothing had broken.
    - `:gc-verify` knew only six widetags and stopped at any other with an inconsistency, so it
      could not walk a CLC heap. It now takes any well-formed header as header, length and
      descriptors, as the collector scans it (CLC keeps raw data as fixnums).
  - Tests:
    - host CLC (265);
    - CLC-QEMU `kernel-probes`, `kernel-stops`, `kernel-lock-sections`, `corpora` (22);
    - CLC-SELFHOST `runtime-build-fixed-point` (48);
    - KERNEL `generation-promotion`, `old-to-young-roots`, `first-object-table`,
      `gc-scans-past-strings`, `generational-counters`, `large-vectors-go-old`, `gc-count`,
      `on-target-collection`.

- D95 stage 2, thread areas in Lisp (2026-12-12).
  - `create-thread-block`, `%user-thread-create` and `%user-thread-clone` (environment.lisp
    `%thread-create-any`, `%thread-area`) replace `GENERIC-THREAD-CREATE`,
    `GENERIC-USER-THREAD-CREATE`, `GENERIC-USER-THREAD-CLONE` and the kernel's `:thread-create-any`.
  - Under `%with-kernel-lock`, the code:
    - takes a dead thread's area or carves one;
    - fills the block (zeroes, TLS markers, ids, stack bounds);
    - builds the first frame: a kernel thread's, a ring-3 thread's, or a clone of the caller's
      user area.
  - It stores the function and the Lisp thread object last, with nothing allocated until the block
    is in the ring.
  - New exports: `GENERIC-THREAD-ENQUEUE` (the ring under the scheduler lock), `GENERIC-UNMAP-2M`
    (the guard) and `GENERIC-THREAD-START` (the first frame's RIP).
  - The thread stack size, thread states and user-area sizes moved to `DJOS-CONSTANTS`.
  - Tests:
    - host CLC (265);
    - CLC-QEMU `threads`, `threads-smp`, `kernel-lock-sections`, `vector-regions-smp`,
      `tlb-generation-smp`, `blocking-waits`, `memory-regions-smp`, `ring3-thread`,
      `process-lifetime`, `threads-and-signals`, `go-program`, `job-control`, `shell-scripts`,
      `elf-program`, `glibc-programs`;
    - CLC-SELFHOST `runtime-build-fixed-point` (48);
    - the full run with `--selfhost`, 2,030 checks, every suite passing (the kernel shards
      included).
  - This closes stage 2. The frame pool, `dma-allocate` and `map-mmio` stay in the kernel; D95
    says why.

- D95 stage 2, the region exports in Lisp (2026-12-12).
  - `%region-map`, `%region-protect`, `%region-unmap` and `%region-query` (regions.lisp, with
    `%region-pte` and `region-bits`) replace the four `GENERIC-REGION-*` exports and the kernel's
    `:region-pte`/`:region-bits`.
  - They run under `%with-kernel-lock`.
  - Unmapping keeps D70's order: not present, then the shootdown, then the entries cleared and
    the frames given back.
  - `%interrupt-field-add` (environment.lisp) keeps `:region-frames`.
  - `+pte-owned+` and `+pte-region+` moved to `DJOS-CONSTANTS`.
  - Tests:
    - host CLC (265);
    - CLC-QEMU `memory-regions` (25), `memory-regions-smp` (29), `vector-regions-smp`,
      `nvme-volume`, `virtio-net-ping`, `completion-ports`, `graphics-bochs` (25),
      `mapped-files`, `shared-file-pages`, `kernel-lock-sections`, `elf-program`;
    - CLC-SELFHOST `runtime-build-fixed-point` (48).

- D95 stage 2, `user-copy` in Lisp (2026-12-12).
  - `%user-copy-in`/`%user-copy-out` (environment.lisp `%user-copy`, `%user-frame`) replace
    `GENERIC-USER-COPY` and its two CLC primitives.
  - Under `%with-kernel-lock`, page by page through frames' identity addresses: present and user at
    every level, writable for copies out.
  - D87 still holds. The vector's data address is computed only inside the copy's `%lap`
    (`rep movs`), under the lock, and the loop allocates nothing, so no collection moves it.
  - Tests:
    - host CLC (265);
    - CLC-QEMU `ring3-thread`, `elf-program`, `process-lifetime`, `threads-and-signals`,
      `high-frames`, `dynamic-programs`, `glibc-programs`, `shell-scripts`,
      `shared-file-pages`, `mapped-files`, `go-program`, `busybox-on-volumes`, `job-control`,
      `kernel-lock-sections`;
    - CLC-SELFHOST `runtime-build-fixed-point` (48);
    - no full run (full runs now come every few steps).

- D95 stage 2, address-space free and fork in Lisp (2026-12-12).
  - `%address-space-free` and `%address-space-fork` (environment.lisp, under `%with-kernel-lock`,
    with `%free-table` and `%fork-table`) replace `GENERIC-ADDRESS-SPACE-FREE`,
    `GENERIC-ADDRESS-SPACE-FORK` and the kernel's `:free-table` and `:fork-table`.
  - Freeing moves the TLB generation on (`%tlb-generation-advance`, D90).
  - A fork that runs out of frames gives its partial copy back and returns 0.
  - No new exports.
  - Tests: the affected set as before, all passing.
  - Two full runs with `--selfhost` passed every suite but the first kernel shard (2,030 checks).
    - In both, cold-image tests that attach a data disk failed with an empty serial capture.
      The host's read of the test's `data.img` then failed with Windows error 4 ("The system
      cannot open the file", too many open files).
    - The first run failed three such tests in two shards; the second failed only
      `cold-image-lists-the-data-volume`.
    - The test passed five times in a row alone, and its shard (`--suites KERNEL#1-3`, offset and
      TEMP as in the full run) passed all 102 checks.
    - So it fails only with every shard running at once: a host resource limit under that load,
      not this change (the cold image runs no CLC runtime code). Open: find the handle leak or
      limit in the test harness.

- D95 stage 2, unmapping, protection and copy-on-write in Lisp (2026-12-12).
  - `%user-unmap`, `%user-protect` and `%user-unshare` (environment.lisp, under
    `%with-kernel-lock`) replace `GENERIC-USER-UNMAP`, `GENERIC-USER-PROTECT` and
    `GENERIC-USER-UNSHARE`.
  - The kernel's `:user-leaf` walk is `%user-leaf`.
  - New exports, both expecting the lock:
    - `GENERIC-TLB-SHOOTDOWN` (CLC `%tlb-shootdown`);
    - `GENERIC-FRAME-COUNT-ADDRESS` (CLC `%frame-count-address`).
  - Entries are handled as 32-bit halves, so an execute-disable entry (bit 63) stays two fixnums.
    Each entry is still stored in one 64-bit write (`%page-entry-store`).
  - Unmapping keeps D87's order: entries not present, then the shootdown, then the frames counted
    down.
  - The first run failed in every program test: a shared constant was read at run time instead of
    with `#.`.
  - Tests:
    - the same affected set as the first step;
    - the full run with `--selfhost`, 2,030 checks.

- D95 stage 2, the mapping routines in Lisp (2026-12-12).
  - `address-space-create`, `%user-map` and `%user-map-frame` (environment.lisp) replace
    `GENERIC-ADDRESS-SPACE-CREATE`, `GENERIC-USER-MAP` and `GENERIC-USER-MAP-FRAME`.
  - They run under `%with-kernel-lock` (D96) and allocate tables through the new export
    `GENERIC-FRAME-ALLOCATE`.
  - Each page-table entry is written in one 64-bit store (`%page-entry-set`, a `%lap`
    `mov [rcx], rax`), so the D93 rule holds: a filled frame is mapped in one entry write.
  - `+pte-copy-on-write+` moved to `DJOS-CONSTANTS`.
  - Tests:
    - `high-frames` (frames above 4 GiB, so entries with a high half), `ring3-thread`,
      `elf-program`, `process-lifetime`, `threads-and-signals`, `dynamic-programs`,
      `glibc-programs`, `shell-scripts`, `shared-file-pages`, `mapped-files`, `go-program`,
      `busybox-on-volumes`, `job-control`, `kernel-lock-sections` and
      `runtime-build-fixed-point`;
    - the full run with `--selfhost`, 2,030 checks.

- Lisp holding the kernel lock (D96, 2026-12-12).
  - CLC-QEMU `kernel-lock-sections` (8 checks, `-smp 4`):
    - RFLAGS.IF is 1, then 0 inside a section and inside nested ones, and 1 after;
    - an error inside is caught outside with interrupts back on, and a `throw` leaves the section;
    - multiple values come through;
    - four threads bump a DMA word 2,000 times each, reading and writing it apart with 200 conses
      in between, while a fifth thread allocates outside any section: 8,000 exactly;
    - a thread that executes UD2 inside a section ends, and the next section takes the lock;
    - a second boot that yields inside a section stops with the new message.
  - The full run with `--selfhost`, 2,030 checks.

- D95 stage 1, three kernel exports become runtime code (2026-12-12).
  - `GENERIC-INTERRUPT-STATE`: `interrupt-state-address` now loads the address as a constant.
  - `GENERIC-ALLOCATE-VECTOR`: `allocate-vector` (environment.lisp) is a `%lap` `lock xadd` on
    interrupt field `:next-vector`.
  - `GENERIC-USER-QUERY`: `%user-query` (environment.lisp) walks the four page-table levels with
    `%mem-ref32`.
  - Their kernel routines are gone: 55 exports remain.
  - `+device-vector-start+`/`-end+`, `+pte-frame-mask+` and the new `+user-limit+` moved to
    `DJOS-CONSTANTS`.
  - Tests:
    - `blocking-waits` (vectors 49 and 50 as before), the device tests (`virtio-net-ping`,
      `virtio-blk`, `nvme-volume`), the ring-3 and program tests (`ring3-thread`,
      `elf-program`, `mapped-files`, `dynamic-programs`, `shared-file-pages`, `go-program`,
      `threads-and-signals`), `inline-lap` and `runtime-build-fixed-point`;
    - the full run with `--selfhost`, 2,022 checks.

- Shared layouts in `DJOS-CONSTANTS` (2026-12-12): the console, interrupt-state, per-CPU and thread
  block tables moved from kernel.lisp to constants.lisp with their lookups, beside new tables for
  static space, the static root slots by name and the frame `:irq-common` builds, and the frame
  kinds (system call, exception, signal, sigreturn).
  - Who uses them now:
    - kernel.lisp imports the names. Its static-space parameters, root slots, frame builders and
      entry code's frame references go through them.
    - CLC's thread-block constants derive from them.
    - The runtime names its frame, thread-block, interrupt-field, static-space and root-slot
      offsets with `#.(djos-constants:...)`.
  - Byte identity, against the previous commit:
    - kernel images (no options, `:console t`, `:interrupts nil`, and the listener's `:console t
      :image-file`), the old OS's EFI, the 46 runtime units and the single-unit runtime.
    - On a first try only `system` differed (186 bytes): a rewrite had folded `(+ (static-space-base)
      4096 216)`'s three arguments into two, which CLC compiles differently.
  - Tests:
    - the constants test `layouts` (16 checks: no two fields share a name or an offset, each
      table fits its block, the frame's words are 8 apart);
    - CLC-SELFHOST `thread-block-offsets` now checks that the kernel and CLC share one table;
    - the full run with `--selfhost`, 2,022 checks.

- Programs' own pages shared (D93, 2026-12-12): the ELF loader maps a program's and its
  interpreter's whole file pages from the file, filled on first touch through the page cache.
  CLC-QEMU `shared-file-pages` (14 checks): the cache holds 375 pages after bash's first run,
  `/usr/bin/bash` and `ld-linux-x86-64.so.2` among its keys, and the second run hits all 375.
  `shell-scripts` and `high-frames` failed at first, rightly: the pool kept busybox's pages
  (253 and 116 frames) in the cache; their checks now leave the cache's frames aside.
  Regressions passed: glibc-programs, dynamic-programs, mapped-files, go-program, large-files,
  process-lifetime, busybox-on-volumes, elf-program, threads-and-signals, job-control,
  ring3-state-preserved.
  - The full run then failed `go-program` (7 checks): Go's runtime died with "morestack on g0"
    in its collector, under `-smp 4`. A page was mapped zeroed and then copied into, so another
    thread could read zeros meanwhile; the loader used to write a program's pages before it
    ran, which hid the window D88's file mappings always had. `GENERIC-USER-MAP-FRAME` had a
    window of its own (it mapped a zeroed frame, then swapped). Now every page with bytes is
    filled in `*fill-space*` and mapped by one entry write; `GENERIC-USER-SHARE` gave way to
    `GENERIC-FRAME-RETAIN`. `go-program` then passed four times, three of them beside other
    QEMU suites.
  - Full run with `--selfhost` under WHPX: 2001 checks, all passed.
- Shared file pages (D93, 2026-12-12): CLC-QEMU `shared-file-pages` (13 checks) passes under WHPX.
  Ubuntu's bash runs three times from a FAT32 root:
  - the first run fills the page cache with 175 pages of libc.so.6 and libtinfo.so.6;
  - the second hits all 175 and adds none, and ld.so's relocations write into private copies
    (copy-on-write) without disturbing the cached frames;
  - libtinfo rewritten with its own bytes from Lisp: the cache forgets it, and the third run hits
    libc's 154 pages and fills libtinfo's 21 again;
  - after each run the pool holds exactly the cache's 175 frames.
  - Regressions passed: glibc-programs, dynamic-programs, mapped-files, go-program, large-files,
    shell-scripts, process-lifetime, high-frames, busybox-on-volumes, elf-program,
    threads-and-signals, job-control.
  - Full run with `--selfhost` under WHPX: 2000 checks, all passed.
- Job control (D92, 2026-12-12): CLC-QEMU `job-control` (8 checks) passes under WHPX. In busybox
  `sh -i` on the listener (`shell-session`, shared with `interactive-shell`):
  - `sleep 1000`, Ctrl-Z: `^Z[1]+  Stopped                    sleep 1000`; `jobs` lists it;
  - `fg` prints `sleep 1000`, and the sleep goes on (taken in place in `task-wait`, not -EINTR)
    until Ctrl-C three seconds later, with no prompt in between;
  - `cat &` stops at its first read: `jobs` shows `Stopped (tty input)`; `fg`, `meow` typed,
    cat writes it back; Ctrl-D ends it;
  - `sleep 1000`, Ctrl-Z, `bg`: `jobs` shows `Running`; `kill %1`: `Terminated`.
  - It passed at the first run of the implementation.
  - Full run with `--selfhost` under WHPX: 1987 checks, all passed.
- The console as a terminal for programs (D91, STRATEGY.md M11's exit, 2026-12-12): CLC-QEMU
  `interactive-shell` (7 checks) passes under WHPX. The genesis listener runs busybox `sh -i` with
  `:terminal t`, typed on COM1 through `listener-session`'s new `(:after pattern send)` items:
  - `echo hello $((6*7))` prints `hello 42`;
  - ash's line editing runs in raw mode (DEL comes back as `^H ESC[J`) and `echo abX`, DEL, `c`
    prints `abc`;
  - `printf 'a\nb\n' | wc -l` prints 2;
  - Ctrl-C ends a `sleep 1000`, longer than the session may last, and the shell prompts again;
  - `exit` returns 0 to the listener, which reads `(+ 1 2)` and answers 3.
  - ash asks the terminal for its cursor position (`ESC[6n`) before each line; with no answer
    on the test's serial line it waits briefly and goes on.
  - Found by the full run: the first `%terminal` structure's constructor `build-terminal`
    replaced graphics.lisp's terminal's (D82), and `graphics-bochs` failed 13 checks with a
    wrong argument count; the structure is `tty` now. And the test sat before clc-genesis.lisp's
    `(in-suite clc-qemu)`, outside every suite the runner runs; it is in CLC-QEMU now.
  - Full run with `--selfhost` under WHPX: 1979 checks, all passed, `interactive-shell` in it:
    every step of M11 passes in one run of the suite.
- Files by range (D90, STRATEGY.md M11 step 9, 2026-12-12): CLC-QEMU `large-files` (7 checks)
  passes under WHPX, and with it every test of M11 step 9; built in a worktree by a second agent
  and merged.
  - busybox `md5sum` and `wc -c` read a 300 MiB file on a 400 MiB FAT32 volume, with a 191 MiB
    arena (200,671,232 bytes, printed by the test), and match the host's (sb-md5).
  - A busybox `sh` script appends from three processes (`O_APPEND`), reads through an earlier
    descriptor what a later one wrote, writes through two descriptors on one file, and uses
    `truncate -s` and `dd seek=1000` (ftruncate, then a gap that reads as zeros).
  - Found on the way: `block-read`/`block-write` copied through generic `aref`; through the
    octet vector, reading 300 MiB fell from about 50 s to 6 s. A 614,400-element cluster list
    given to `make-array :initial-contents` ran out of heap, so chains are filled by index.
  - On merging, one read of an open file was capped at 16 MiB (a short read beyond), so a
    program asking for more than the heap holds in one call still works.
  - Before the merge the agent ran `busybox-on-volumes`, `dynamic-programs`, `glibc-programs`,
    `shell-scripts`, `process-lifetime`, `threads-and-signals`, `elf-program`,
    `ring3-state-preserved`, `fat32-volume`, `lfs-volume`, `ntfs-volume`, `mapped-files`,
    `virtio-blk`, `nvme-volume`, the CLC host suite and `runtime-build-fixed-point`: all passed.
  - Full run with `--selfhost` under WHPX after the merge: 1972 checks, all passed
    (`system-call-cost` 11,133 cycles a call under the run's load).
- D90's kernel parts, full run with `--selfhost` under WHPX (2026-12-12): 1965 checks, all
  passed. In it `system-call-cost` measured 13,746 cycles a call (-cpu max) and 13,143 (default
  model), twice the figure alone, with ten QEMUs beside it; `*system-call-cycles*` is now 30,000.
- Frames above 4 GiB (D90, STRATEGY.md M11 step 9, 2026-12-12): CLC-QEMU `high-frames` (4 checks)
  passes under WHPX with 3 GiB. The boot records one region, 4-5 GiB, and identity-maps it.
  - 600 pages of an address space all come from above 4 GiB, and Lisp writes and reads each
    through its identity address.
  - busybox `sh` runs a pipeline and a command substitution (fork, copy-on-write, page tables)
    on those frames, and the pool is back where it began.
  - `memory-regions`, `page-faults`, `process-lifetime`, `shell-scripts`, `threads-and-signals`
    and `elf-program` (512 MiB, no high memory) pass on the same kernel.
- PCIDs and a global entry area (D90, STRATEGY.md M11 step 9, 2026-12-12): CLC-QEMU
  `system-call-cost` (5 checks) passes under WHPX, as do `elf-program`, `ring3-state-preserved`,
  `ring3-thread`, `process-lifetime`, `threads-and-signals`, `shell-scripts`, `threads-smp`,
  `memory-regions` and `page-faults` on the new kernel.
  - A `getpid` round trip costs about 6,700 cycles (-cpu max 6,759, the default model 6,988).
    The kernel from before, without global pages, measured 6,711 and 6,519. The entry area is a
    few pages, so global pages make no difference that shows; the cost is the Lisp dispatcher.
  - No CPU model here offers the guest PCID: CPUID.1:ECX bit 17 is clear under WHPX for `max`,
    `max,+pcid`, `host` and `Skylake-Client,+pcid`, and under TCG for `max` and `max,+pcid`.
    CR4.PGE is on everywhere. So the PCID path (CR4.PCIDE, the kernel CR3's bit 63, the slots
    in `:irq-return-user`) has not run yet; Hyper-V's own VMs are the next place to check it.
  - 2026-12-13: not on this host. A 4-CPU Hyper-V VM (`test-hyperv-pcid.ps1`) reports CPUID.1:ECX
    bit 17 clear too: Hyper-V on this AMD Ryzen AI 9 HX PRO 370 passes no PCID through, and WSL 2's
    guest sees `invpcid` but not `pcid`. The path waits for an Intel host or real hardware.
- Processes (D89, STRATEGY.md M11 step 8, 2026-12-12): CLC-QEMU `shell-scripts` (5 checks)
  passes under WHPX.
  - busybox `sh` (the pinned static busybox, under the names on its PATH) runs a script with
    pipelines, `>`, `>>`, `<` and `2> /dev/null`, a subshell with `cd`, command substitution,
    background jobs and `wait`, `false ||` and `sh -c 'exit 3'`; its output is the expected text,
    and the frame pool is where it was once every process is released (copy-on-write counts
    balance).
  - A ladder of small runs found the two faults: a process's descriptors closed only at its
    release, so a shell reading a command substitution's pipe waited for an end that needed its
    `wait4` (they now close as it ends); and ash's `wait` uses `rt_sigsuspend`.
  - Full run with `--selfhost` under WHPX: 1955 checks; every one passed but CLC-SELFHOST
    `runtime-build-fixed-point`, whose `processes.fasl` differed by 90 bytes. The dispatcher used
    the constant `+unblockable+` before its definition: the host, which knows its value,
    inlined it, while the target compiled a variable reference. With the code moved after the
    constant, `runtime-build-fixed-point` (47 checks) and `shell-scripts` pass again.
- Position-independent and dynamically linked programs (D88, STRATEGY.md M11 step 7,
  2026-12-12): CLC-QEMU `dynamic-programs` (11 checks) and `glibc-programs` (9 checks) pass under
  WHPX.
  - Alpine 3.21.3's minirootfs (pinned) on a FAT32 volume that is the programs' root: the
    dynamically linked busybox (`echo`, `cat`, `ls`, `pwd` in a working directory,
    `readlink /proc/self/exe`, `sha256sum` of a relative path), `apk --version` with libapk,
    libcrypto, libssl and libz mapped from their files by musl's loader, and musl's loader run as
    the program, loading busybox itself.
  - Ubuntu 24.04.3's base (pinned): `cat`, `ls` (libselinux, libpcre2-8), `readlink`, `wc` of a
    relative path, `bash -c` arithmetic and `$PWD`, and glibc's loader run as the program; the
    interpreter is found through the `/lib64` link, resolved on the host.
  - Both tests fail on any system call DJOS lacks; the first boots showed glibc's dirfd in EDI with
    RDI's upper half as it was (`AT_FDCWD` read as 4294967196), now read as an int, and the calls
    then added (`statx`, `statfs`, `sendfile`, `umask`, `fadvise64`, `getpgrp`, `socket`).
  - Full run with `--selfhost` under WHPX: 1950 checks, all pass, including the three fixed points.
- Threads and signals of a foreign process (D87, STRATEGY.md M11 step 6, 2026-12-12): CLC-QEMU
  `go-program` (`-smp 4 -cpu max`, 2 GiB, 11 checks) passes. A static Go 1.27.5 program built from
  `programs/go-test/` by the pinned toolchain runs to completion beside two Lisp threads that
  allocate through collections. It covers a prime sieve over channels, 16 goroutines churning maps
  and lists, a mutex under contention, a ticker, `time.After` and `time.Sleep`, asynchronous
  preemption of a spinning goroutine (SIGURG by `tgkill`) and three forced collections. It passed
  seven runs out of seven after the last two fixes.
  - `threads-and-signals` (8 checks; four programs, 30 repeats with frames in use unchanged)
    passes. So do `process-lifetime`, `elf-program`, `ring3-thread`, `ring3-state-preserved` and
    `busybox-on-volumes` again.
  - The full run with `--selfhost` under WHPX did 1913 checks. Its only failures were the 7
    checks of `keymap-lisp-dvorak` and the real-internet step of `tcp-connections`, which passes
    alone (9 checks). The keymap failures came from an edit of the `:lisp-dvorak` layout outside
    this step, which stays out of this step's commit.
  - Two bugs showed only under Go.
    - `GENERIC-USER-COPY` received the octet vector's data address, which the caller took before
      waiting for the kernel lock. A thread in `:klock`'s spin loop can be parked and the vector
      moved, and only pointers to an object's start are rewritten. So a copy now and then went to
      the vector's old place, and signal frames read back as zeros. It now receives the vector and
      takes the data address under the lock.
    - `madvise` MADV_DONTNEED was a no-op. Go reuses memory it gave back as zeroed, and its
      collector then found pointers to free objects. The pages are now unmapped.
- Process memory and lifetime (D86, STRATEGY.md M11 step 5, 2026-12-12): CLC-QEMU
  `process-lifetime` (`-smp 2 -cpu max`, 5 checks) passes, so do `busybox-on-volumes`,
  `ring3-state-preserved`, `ring3-thread` and `elf-program` again, and the full run with
  `--selfhost` under WHPX passes (1885 checks, none failing).
  - 1,000 programs run one after another in 11 s, cycling through six behaviours.
    - The well-behaved one maps 64 KiB anonymously and writes every page (sixteen demand
      faults), unmaps half, grows its `brk` heap by 64 KiB and writes both ends, then makes a
      page read-only and reads it; it exits 0.
    - The others end with the right signal: a load from address `#x10` (SIGSEGV), UD2
      (SIGILL), a division by zero (SIGFPE), a write to the read-only page (SIGSEGV) and a write
      to the unmapped half (SIGSEGV).
    - Every status and signal is as expected.
  - A program spinning in ring 3, started with `:wait nil`, is `:running` and holds frames.
    After `process-kill` and `process-wait` it is `:signaled` with signal 9.
  - The pool's frames in use are the same after all of them as before (none: each test boots
    fresh, and the first run gives back everything it took).
  - The first busybox run after the change failed `cat` with "read error: Bad address": its
    buffer was a page of a mapping not filled yet, which the kernel's copy rightly refused. A
    system call's copy now fills such pages first.
  - The kernel stays byte-identical between LAP and CLC's assembler.
  - Not done yet: copy-on-write and file-backed `mmap`, `fork`, signal handlers, several threads
    per process (which will need shootdowns at unmap and protect).

- Files and memory for ring 3 (D85, STRATEGY.md M11 step 4, 2026-12-12): CLC-QEMU
  `busybox-on-volumes` (11 checks), `ring3-state-preserved` (4) and CLC `sha256-matches-fips` (3)
  pass, and so does the full run with `--selfhost` under WHPX, 1880 checks, none failing.
  - busybox 1.35.0 (static, musl; pinned by size and SHA-256, fetched once into `build/busybox/`)
    is copied onto a FAT32 volume beside an LFS volume, both mounted by `mount-disks`. From
    `/djos/bin/busybox`, `run-program` runs `cat` (absolute and relative to the working directory
    `/lfsdata`), `ls` of a directory and of a volume's root, `wc` of two files with the total,
    `sha256sum` of a 100,000-byte file and a text file, `sh -c "echo ... > /lfsdata/out.txt"`
    (a file Lisp then reads) and `cat` of a missing file (status 1, musl's message, so `errno` in
    its TLS through the FS base works). Every output equals what the host computes, field by
    field for `wc`, and no system call failed.
  - A hand-written program sets its FS base, all sixteen XMM registers and MXCSR (round toward
    zero), then checks them after each of 20,000 system calls while two Lisp threads compute with
    floats on two CPUs; two copies run at once and both find everything unchanged. With the
    FXRSTOR replaced by NOPs both exit 1, so the test sees a lost state.
  - QEMU's default CPU model under WHPX offers neither SMEP nor SMAP; with `-cpu max` both are
    offered and the kernel turns both on (`%cr4`), and both tests above run that way.
  - `GENERIC-USER-COPY` is now the only way Lisp reaches ring-3 memory.
  - Not done yet: no page of a process is unmapped and no frame given back (`munmap` and
    `mprotect` succeed without effect); a file is read whole at `open`; no console input for
    programs; `fork`, signals and threads of a process are later steps.

- System calls and a static ELF (D85, STRATEGY.md M11 step 3, 2026-12-12): CLC-QEMU `elf-program`
  (`-smp 2`, 8 checks) passes, and so does the full run with `--selfhost` under WHPX, 1862 checks, none failing.
  - An ELF executable written on the host (`elf-image.lisp`; code by LAP; four `PT_LOAD`
    segments, one of them only `.bss`) is installed as `/bin/hello` on the volume in memory and
    run by `run-program`. It prints its argv[1] and "hello from ring 3" through `write` on
    SYSCALL, finds its `.bss` zero, gets -EBADF for descriptor 7 and -ENOSYS for call 999, and
    `exit_group(42)` brings 42 back to Lisp. Without an argument it exits 1, as it checks argc.
  - Two programs run at once from two Lisp threads on two CPUs, each in its own address space,
    and both return 42.
  - Their two `write`s first interleaved character by character on COM1; a `write` now appears
    whole (a mutex around the stream), as on a terminal.
  - The kernel stays byte-identical between LAP and CLC's assembler with the SYSCALL entry.
  - The first full run failed `ntfs-volume`: processes.lisp defined a one-argument `file-octets`,
    which replaced mapped-files.lisp's two-argument one in DJOS-SYSTEM, so `map-file` failed.
    `run-program` now reads through the existing function.
  - Not done yet: XMM/x87 state of ring-3 threads (also across their system calls), user memory
    through `GENERIC-USER-COPY`, SMEP/SMAP, and freeing an address space's frames.

- Ring-3 threads (D85, STRATEGY.md M11 step 2, 2026-12-12): CLC-QEMU `ring3-thread` (`-smp 2`, 11
  checks) passes, and the full run with `--selfhost` under WHPX passes, 1853 checks, none failing.
  - A ring-3 program in an address space of its own loads a user selector into GS, keeps known
    values in all fifteen general registers and counts in its data page. It goes on counting
    while two Lisp threads allocate through 44 collections on two CPUs (preempted, and parked by
    every collection), and it never finds a register changed. Told to stop, it executes HLT and
    only its thread ends.
  - A #PF (a load from an unmapped page) and a #GP (HLT) in two other ring-3 threads end those
    threads only (state 5), each reported on the serial line.
  - Every IDT gate now enters through the entry text's alias in the entry area, so all existing
    interrupt, exception, SMP, page-fault and TLB tests ran through the new entry path unchanged.
  - Two problems found on the way. The two fault reports, taken at the same moment on two CPUs,
    interleaved character by character on COM1 (exception reports are not serialised across
    CPUs); the test starts the faulting threads 100 ms apart. And the host test
    `assembler-matches-lap-for-the-kernel` failed: with the entry stubs before `:entry-common`,
    LAP and CLC's assembler relaxed the last stubs' forward jumps differently at the rel8 limit
    (LAP gave `66 EB 7F`). The stubs now follow `:entry-common`, so every stub's jump is backward.
  - Not done yet: the XMM/x87 state of ring-3 threads is not saved at switches, address spaces'
    frames are never given back, and only the kernel creates the code a ring-3 thread runs.

- The entry area (D85, STRATEGY.md M11 step 1, 2026-12-12): the full run with `--selfhost` under WHPX
  passes, 1842 checks, none failing, the fixed points included.
  - `per-cpu-setup` takes a 2 MiB page of boot heap and maps it at `+entry-area-base+`
    (`#xFFFFFF8000000000`, PML4 slot 511) as well as identity. It holds the 32 per-CPU blocks
    and, after them, a copy of the IDT.
  - GS base, `:self` and `:cpu-base` use the entry-area addresses. Every CPU, the BSP now
    included, loads its own block's GDT and TSS (IST 1 = its block's stack) through
    `:cpu-tables-load`, and all load the entry area's IDTR.
  - The first run failed two CLC-QEMU tests that read the CPU blocks from Lisp, `acpi-madt`
    (CPU 1 shown offline) and `tlb-generation-smp` (no flushes seen). `interrupt-field`
    (environment.lisp) built 64-bit fields unsigned, so the upper-half `:cpu-base` became a
    bignum that `%mem-ref32` cannot use. It now sign-extends, so an upper-half address is a
    negative fixnum, as `+entry-area-base+` is.

- Resumable page faults (D73, 2026-12-10): CLC-QEMU `page-faults` (`-smp 4`, 15 checks) passes under
  WHPX.
  - It covers demand-zero and pager-filled pages, a raw pseudo-atomic store and an access across two
    pages, released pages, and a collection inside a fault.
  - A fault handler opens pages for writing; one that changes nothing gets an error after 17
    calls. Four threads on four CPUs fill each of 64 pages once.
  - `memory-regions` (25), `memory-regions-smp` (29) and `mapped-files` (23, now demand paged
    with dirty pages) pass unchanged in what they check.
  - The full run with `--selfhost --windows` passed except one check: corpus `specials` again saw
    `*tls-b*` still bound after its `let`, as during D70's run (below). `corpora` alone passed
    on the next run. Found and fixed since: a stack restore that left RSP above live words for one
    instruction (validation-clc.md, "A special binding not undone").
- Memory regions (D70, 2026-12-10): CLC-QEMU `memory-regions` (25 checks) and `memory-regions-smp`
  (`-smp 4`, 29 checks) pass under WHPX.
  - Protections, NX, guard pages, frame accounting, physical and uncached mappings.
  - A fault becomes a `memory-fault-error` that a handler answers; an unhandled one ends its thread.
  - Three threads on other CPUs reading a page all fault on their next read after it is protected,
    and after it is destroyed.
  - First run: the stub passed the handler's arguments in registers, while CLC passes them on the
    stack (first argument deepest); the handler saw garbage.
  - A race: a fault during `destroy-memory-region` named the region, which was still listed. The
    region is now dead before its pages go.
  - The full run with `--selfhost` passed except one check: corpus `specials` once saw
    `*tls-b*` still bound after its `let` (3 million conses, with collections). It did not happen
    again in 5 runs (`corpora` once, `specials` alone 4 times). None of D70's kernel paths runs
    there; intermittent. Later explained and fixed: validation-clc.md, "A special binding not
    undone".
- `runtime-build-fixed-point` and `disk-fixed-point` check their output natively (2026-12-10).
  - Timed piece by piece, `runtime-build-fixed-point`'s boot took 500 s:
    - 28 s for the genesis unit;
    - 135 s for the 25 warm modules (clos 23 s, macros 10 s, streams 9 s, net 8 s);
    - 330 s for its check of the rewritten 19 MB initrd, which called a closure for every byte.
  - The check now compares each piece whole: an integer with `%mem-ref32`, an octet vector by
    `crc32` against `%memory-crc32` of the staged bytes (both the kernel's routine). It takes
    4.4 s, and the boot 186 s.
  - `disk-fixed-point` computes each MiB's CRC of the disk it builds with the runtime's
    `crc32` (native) instead of disk-image.lisp's portable loop: 69 s alone, from 93.
  - The whole run with `--selfhost` now takes 6 min 12 s, all 844 QEMU checks passing.
    `runtime-build-fixed-point` takes 330 s with the other 9 children running; CLC-QEMU's second
    shard 295 s.

- KERNEL and CLC-QEMU in three shards each (2026-12-10).
  - A group name `SUITE#K-N` runs shard K of N of the suite's tests, dealt round-robin.
    CLC-QEMU's Quicklisp tests (`*shard-together*`) share a costly setup, compiling
    `quicklisp-units` once per process, so they make up its first shard alone.
  - Each child gets its own fixed QEMU ports through `DJOS_QEMU_PORT_OFFSET` (100 × its index;
    `djos-kernel::qemu-port`).
  - The parent compiles the test systems before it starts the children. Without that, two
    children wrote `kernel-test.fasl` into ASDF's cache at once, and Windows refused one of them
    the rename.
  - Times with 10 children at once:
    - KERNEL shards 252, 257 and 262 s;
    - OS-QEMU 145 s;
    - CLC-QEMU shards 272, 297 and 217 s;
    - CLC-SELFHOST 197, 231 and 662 s.
    - All 844 checks pass. Without `--selfhost` the QEMU part takes about 5 minutes; with it,
      `runtime-build-fixed-point` sets the length of the run, 11 min 40 s.

- The QEMU suites trimmed and run side by side (2026-12-09).
  - Before, one after another under WHPX: KERNEL 579 s (108 tests, 178 boots), OS-QEMU 81 s,
    CLC-QEMU 640 s, CLC-SELFHOST 1022 s; about 39 minutes with the host suites.
  - Boots: QEMU is polled every 50 ms instead of every 0.5 s, with no closing sleep, and gets
    `-nic none` unless a test asks for a network (a KERNEL boot went from 3.2 s to 1.95 s).
  - Cut, with what they checked kept elsewhere:
    - the 20 corpus tests are one test, `corpora` (one boot);
    - `tail-calls-dispatch` recurses 300,000 deep, not a million;
    - `quicklisp-setup` and `quicklisp-http-fetch`: `quicklisp-volume` installs and quickloads
      over the network too;
    - `genesis-disk-image` boots 4 times, not 5;
    - CLC-SELFHOST loses `fixed-point`, `runtime-fixed-point` and `kernel-fixed-point`.
      `runtime-build-fixed-point` covers the modules, `disk-fixed-point` the kernel, and
      `genesis-disk-fixed-point` now also compares stage 1 with the host's compiler FASL.
  - `run-tests.lisp` runs the host suites (about 25 s), then the QEMU suites in child SBCLs at
    once, each with its own TEMP: KERNEL; OS-QEMU then CLC-QEMU; one child per CLC-SELFHOST test.
    `--serial` keeps the old order. `genesis-disk-image` moved to ports 45940-45952, clear of
    OS-QEMU's.
  - After, under load: KERNEL 535 s, OS-QEMU 114 s, CLC-QEMU 466 s; `genesis-disk-fixed-point`
    126 s, `disk-fixed-point` 155 s, `runtime-build-fixed-point` 643 s (it now reads each source
    once). The whole run takes 11 min 18 s. The parallel children slow each other: a suite alone
    is faster.
  - The first run lost one check: a QEMU that had just been killed still held the
    `quicklisp-volume` disk when the test deleted it. The deletion now retries for 10 s
    (`delete-file-patiently`). The second run passed every check: KERNEL 353, OS-QEMU 157,
    CLC-QEMU 292, CLC-SELFHOST 42. It took 11 min 34 s, and `runtime-build-fixed-point` (661 s)
    finished last.

- Lazy TLB flush for unmapped guard pages; large objects zeroed outside the lock (2026-12-09, D64,
  D63).
  - New CLC-QEMU test `tlb-generation-smp` (5 checks, `-smp 4`) passed twice alone: 6 new thread
    areas make 6 unmaps, reused areas none, and no CPU is ahead of the generation. In one run
    `(0 0 0 1)`, one CPU had not switched since the last unmap; it flushes at its next switch.
  - Large objects (24 KiB arrays, 20,000 per thread): 1, 2 and 4 threads took 201, 280-286 and
    359-372 ms (from 200, 289-298 and 394). Memory bandwidth limits them, not the lock.

  Full run, `--accel whpx --selfhost`, 35 min 41 s: 1,408 of 1,411 checks.
  - `kernel-fixed-point`: the new kernel equals the host's, 225,792 bytes.
  - The 3 failures were all in CLC-QEMU `tcp-connections`'s real-internet part: the HTTP request to
    beta.quicklisp.org (52.84.158.36) got nothing in 30 s. `quicklisp-setup` and
    `quicklisp-volume` reached the same host in the same run, and `tcp-connections` alone then
    passed 3 times out of 3 (9 checks each).

- Per-thread vector regions (2026-12-09, D63). Measured under `-smp 4`, WHPX, each thread making 1M
  objects, no collection, before → after:
  - closures: 1 thread 16 → 7 ms, 2 threads 120 → 11 ms, 4 threads 482 → 20 ms;
  - `(vector i i)`: 44 → 34 ms, 167 → 37 ms, 542 → 39 ms;
  - `(make-string 2)`, mostly the runtime's own `make-string`: 161 → 155 ms, 205 → 173 ms,
    474 → 180 ms;
  - conses, already per thread: 5, 6, 7 ms, unchanged.

  Zeroing a new region outside the lock took the 4-thread closure case from 28 to 20 ms. New
  CLC-QEMU test `vector-regions-smp` (4 checks) passed 3 times out of 3 alone, with 172 nursery
  collections a run.

  Full run, `--accel whpx --selfhost`: 1,406 checks, none failed, 35 min 5 s. `kernel-fixed-point`:
  the target's build of the new kernel equals the host's, 225,792 bytes.

- Export thunks (2026-12-09, D58). At 2.5 GiB, OVMF loaded the kernel near `#x9DC00000`. The
  REL32 calls from code in the boot heap wrapped, and the boot faulted at `RIP ffffffff9dcdf44d`.
  This was found when `disk-fixed-point` ran out of its 2 GiB arena.
  - With the thunks, genesis boots and runs at 2560 and 4096 MiB.
  - `boot-info-and-resolve-name` passes.
  - `disk-fixed-point` and the self-host disk (`run-hyperv.ps1 -SelfHost`) now get 2560 MiB.

- SMP (2026-12-09, D45 step 5; OS.md 3, 7, 8; GC.md 9.1). There are per-CPU blocks through
  GS, each with its own GDT, TSS, idle thread and stacks. The APs start from an INIT-SIPI-SIPI
  broadcast into a hand-encoded real-mode trampoline below 1 MiB. One ring of threads sits under a
  scheduler spinlock, and threads carry their CPU in `:cpu` (+#xC0). A recursive kernel lock
  covers allocation, collection, thread areas, the DMA pool and the page tables. Stop-the-world
  works by `VEC_IPI_STOP` (#xF0) in rounds until every running thread parks: pseudo-atomic
  threads park at their section's end, kernel-lock waiters at once. CLC's TLS counter takes a
  spinlock and checks the header again under it. `join-thread` no longer mistakes a thread that
  has just finished for a trapped one. CLC-QEMU `threads-smp` (`-smp 4`) passes 14/14: four CPUs
  online, threads on at least three, and every `threads` check. `threads` still passes on one CPU.
- Threads with a preemptive scheduler on one CPU (2026-12-09, D45 step 4; THREADS.md 6, 8-10).
  Thread blocks form a ring; the 1000 Hz timer switches every 10 ticks through the `:irq-common`
  frame unless the thread is pseudo-atomic (bit 0 at +#x30) or in kernel text; `int #xF1` yields.
  CLC brackets inline conses, store-plus-card-mark, float primitives and raw-pointer primitives in
  pseudo-atomic sections. Conses come from 64 KiB nursery chunks per thread; the collector scans
  every thread's TLS precisely and its stack and values buffer as validated ambiguous roots (no
  pinning). Three bugs that only preemption exposes were found by the stress test and fixed:
  values buffers were not roots (`floor` keeps `truncate`'s remainder only there), forwarding
  returned the first reference's lowtag (a closure under construction is an other-pointer), and
  `L"\warm.bundle"` landed on an odd address, which OVMF asserts against. Runtime `threads.lisp`:
  `make-thread`, `join-thread`, mutexes, waitqueues. CLC-QEMU `threads`: results, preemption,
  TLS isolation, a mutex across yields, five threads consing lists, vectors and doubles through
  1110 collections with exact sums, a failing thread, a thread's stack overflow, 8632 switches.
  Every suite passes: CONSTANTS 132, GC-SIM 28, GC-GEN-SIM 192, SYSRAW 47, COMPILER 17, OS 103,
  CLC 18, KERNEL 353, OS-QEMU 157, CLC-QEMU 99 (`tcp-connections` lost its real-internet fetch
  once in the full run and passed 9/9 alone), CLC-SELFHOST 3.
- CLC's special bindings live in each thread's TLS area (2026-12-08, D45 step 3). A symbol gets a TLS
  index (a byte offset into the thread block, in its header's high 32 bits) the first time it is
  bound; reads and writes go through `clc-special-ref`/`clc-special-set`, so SYMBOL-VALUE, SET,
  BOUNDP, MAKUNBOUND and DEFVAR/DEFPARAMETER (compiled and interpreted) see the binding of the
  running thread, as SBCL's do. The kernel fills thread 0's TLS area with the no-TLS-value marker
  and scans it as roots. New CLC-QEMU corpus `specials` (bindings, PROGV, non-local exits, EVAL,
  DEFVAR under a binding, bindings kept alive only by the TLS area through collections). Every
  suite passes: CONSTANTS 132, GC-SIM 28, GC-GEN-SIM 192, SYSRAW 47, COMPILER 17, OS 103, CLC 16,
  KERNEL 353, OS-QEMU 157, CLC-QEMU 88, CLC-SELFHOST 3.
- The thread block in R13 (2026-12-08, D45 step 2, M5; THREADS.md 3). Thread 0's 32 KiB block
  holds the cons region (both compilers allocate through `[R13]`/`[R13+8]`), CLC's unwind and
  binding chain heads and its values buffer. Every kernel now runs Lisp on a boot-heap stack above
  an unmapped guard page: a non-console kernel's firmware stack had grown over the IDT, which the
  timer then jumped through (new kernel test `stack-overflow-without-console`). The self-host
  regression behind it, the host's `apply-package-options` replacing the target's, is fixed, and target
  `compile-file` honours `:print`. Every suite passes, self-hosting included: CONSTANTS 132,
  GC-SIM 28, GC-GEN-SIM 192, SYSRAW 47, COMPILER 17, OS 103, CLC 15, KERNEL 332, OS-QEMU 157,
  CLC-QEMU 82, CLC-SELFHOST 3 (fixed point in about a minute under WHPX).
- Interrupts and the local APIC timer (2026-12-08, D45 step 1, M5; OS.md 4, HAL.md 6-7). The IDT
  has gates for all 256 vectors (16-byte stubs into `:irq-common`). The local APIC is enabled (xAPIC
  under QEMU), the 8259s are masked, and the timer runs periodic at 1000 Hz, calibrated with the
  TSC over 50 ms of PIT channel 2. RFLAGS.IF is set before Lisp runs. A panic now reports RIP and
  CR2. Every suite passes with the timer on (CONSTANTS, GC-SIM, GC-GEN-SIM, SYSRAW, COMPILER, OS,
  CLC, KERNEL 331, OS-QEMU 157, CLC-QEMU 82 under WHPX). The new CLC-QEMU test `timer-interrupts`
  counts about 500 ticks in a half-second `sleep` under WHPX, but 333 under TCG, which drops ticks.
  Two bugs were found on the way: LAP's `(push imm8)` sign-extends vectors 128-255, and
  `read-tsc` counts a quarter of the TSC, which the kernel's rate must be scaled to. Under QEMU on
  WHPX the Hyper-V frequency MSRs disagree with the emulated APIC timer, so the PIT comes first.
- Every `X.md N.M` citation was checked against the actual headings of the
  target document by script.
- Retired terms were grepped and removed: `card_mask`, modulo/aliasing card
  tables, `CODE` page type, `.lversion`, signal/safepoint wording for GC,
  `PSEUDO_STATIC` as the restored heap generation, "high" default base.
- Implementation started (STRATEGY.md M0): `constants.lisp` and `sysraw.lisp` with golden-bytes tests (`sbcl --load run-tests.lisp [--end-toplevel-options --lap]`). The golden tests found a LAP bug (fences encoded with ModRM rm=3 instead of 0), fixed in the LAP disassembler.
- Test harness: `boot-and-capture` writes each boot's serial output to a fresh file. Deleting one shared `serial.txt` failed when a killed QEMU still held it on Windows, and every later kernel test then errored (73 of 110 in one run).
- Generational GC on target (nursery + aging generations + old, card-scanned roots; GC.md 5, 4.6). The arena is carved at boot into regions `[gen0 U][gen1 2U][gen2 4U][gen3 8U][spare 8U]` (U = (arena/32) rounded to pages, capped by `:semispace-limit`), each with a cons half and a vector half; the table (64 bytes per generation from state +128: base, size, cons free, vector free, trigger, collection count) drives everything. The nursery fast path is unchanged (R13/R14; nursery vector pointer is table entry 0 +24). Collection is sequential: `collect(g)` condemns only generation g, its survivors go to g+1 (g=3 copies into the spare, then the two swap), and the cascade after each collection collects g+1 if its used cons or vector half exceeds its trigger (half(g+1) - half(g), which guarantees room), or if `(gc n)` forces it; after the cascade generation 3 over its trigger halts with "arena exhausted". Roots: the stack as before plus every non-clean card of generations above g (cards over used extents only; cons areas as a flat range, vector areas by walking objects, strings skipped, a clean card skips to the next 512-byte boundary). A scanned card becomes 2 (no younger pointer) or 3 (still points to a younger generation), and a cleaning pass turns 2 into clean and 3 into dirty; promoted objects never point to younger ones so need no marks. Vectors larger than half the nursery are allocated straight into generation 3's vector half (up to its trigger, else one full collection, else OOM). New primitives: `(gc n)`, `(gc-verify)` (error count: pointers outside used areas of their kind, younger-generation pointers on clean cards), `(generation-of x)`, `(generation-count g)`, `(generation-bytes g)`. Tests `generation-promotion`, `old-to-young-roots` (disabling the card scan makes it fail), `large-vectors-go-old`, `generational-counters`. The host simulator `gc-gen-sim.lisp` was then extended to the same design (see below). First-object table (follow-up): one qword per card (boot heap, biased like the card table, pointer at state +16) holding the start of the object covering the card's first byte; `:note-object` fills it for every vector evacuated and every large allocation, and the vector card scan starts each dirty card at that object and scans only the slots inside the card, so a minor collection no longer walks old vector areas. Test `first-object-table`.
- Bug fix: the Cheney scan of the to-space vector area (`:gc-scan-vectors`) sized every object in words and scanned its bytes as descriptors, which is wrong for heap strings (it only worked by luck). It now skips a simple-base-string by 16 + roundup16(n+1) bytes without scanning. Test `gc-scans-past-strings` (strings interleaved with vectors holding conses, forced collection); I did not confirm that this test fails without the fix.
- Runtime step: `(gc-count)` (export `GENERIC-GC-COUNT`, counter at static GC block +56, fixnum, includes the boot self-test collection so tests compare deltas). It exposed that the first `gc-stress-library` never collected (descending input makes every insertion-sort insert conse one cell); the test now uses `gc-count` to assert collections happened, and `gc-count` tests cover 0 / many collections.
- Prelude step: `list-to-vector` and `vector-to-list` (svset goes through the card barrier). Test `vector-list-conversion`, including survival across GC.
- Test step: `gc-stress-library` runs `sort`, `length`, `last`, `fold-left` and `fixnum-to-string` in an 8 KiB semispace (sort conses roughly 12 KiB, so it must collect); result checked.
- Prelude step: `sort` (list, predicate; stable insertion sort, O(n^2), non-destructive) with helper `insert-sorted`, pulled in transitively. Test `sort`.
- Prelude step: `string<` (lexicographic by character code) and `position` (by `equal`, nil when absent). Test `string-order-and-position`.
- Compiler step: derived form `write-line` (`write-string` + `terpri`, returns the string). Test `write-line`.
- Prelude step: `fixnum-to-string` (decimal, negatives, zero), composed with `string-append` to build strings. Test `fixnum-to-string`.
- Prelude step: `string-append` (two arguments) and `substring` built on `make-string`/`string-set`. Test `string-library`.
- Runtime step: heap strings. `(make-string n)` (export `GENERIC-STRING-ALLOC`, sharing the vector allocator via a kind slot in its frame) allocates a zeroed simple-base-string of n+1 bytes padded to 16 in the arena; `(string-set s i code)` stores a byte. The GC now sizes a vector-area object by header: simple-base-string = 16 + roundup16(n+1) bytes, else words. Test `heap-strings` (includes survival across GC).
- Prelude step: `remove-if`, `remove-if-not`, `some`, `every`, `nthcdr` (linked only when mentioned). Test `list-library-higher-order`.
- Compiler step: derived forms `oddp`, `push`, `pop` (push/pop on variables only). Test `push-pop-oddp`.
- Compiler step: list library over symbols. Added test `list-library-on-symbols` confirming prelude `assoc`, `member`, `append`, `reverse` and `equal` work on quoted symbol/list data (no compiler change needed).
- Compiler step: quoted lists and atoms. `expand-quotes` runs first on every defun body: `(quote sym)` becomes `(symbol-literal "NAME")` (a string atom, so no later pass mistakes the name for a variable), `(quote (a . b))` becomes `(cons ...)` forms, other atoms stand for themselves. Quoted structure is therefore consed fresh at each evaluation and lives in the arena (a constant in the code object would bypass the GC and the card-marking barrier). Test: `quoted-lists`.
- Compiler step: quoted symbols. `(quote sym)` yields a symbol object (lowtag 15, header `:symbol`, 32 bytes: header, value, plist, spare) emitted in the code object right before its name string, so `symbol-name` is descriptor+32 and `symbolp` checks lowtag and header (NIL and T count as symbols). Symbols are interned per compilation unit only (no packages or cross-unit identity yet), live outside the GC arena (the GC ignores them), and have no value cell semantics. Test: `quoted-symbols`.
- Kernel step: a mismatched `funcall` argument count now takes its own export `GENERIC-ARITY-TRAP` and prints `DJOS: wrong number of arguments` (the closure header compare jumps there; a non-function still reports the type error). Covered by `funcall-arity-check`.
- Compiler step: `funcall` arity check. A closure header is now `widetag :closure` plus the parameter count in bits 8 and up (`closure-header`); the GC only compares headers with the forwarding marker and sizes closures from the length word, so it is unaffected. `funcall` and tail `funcall` compare the whole header word against the expected count and take `:generic-type-trap` on mismatch (no separate arity message yet). Test: `funcall-arity-check`.
- Compiler step: up to six arguments. Arguments 4-6 travel in R9, R10, R11 (`*argument-registers*`). A callee with more than three parameters spills them into frame slots in its prologue (before anything can allocate), so no register the GC does not scan holds a live value and the kernel allocation trap needs no change; self tail calls re-store them. `funcall` and lifted lambdas accept up to six arguments, and local functions inherit that. Test: `many-arguments`.
- Compiler step: `labels` and `flet`. `expand-local-functions` (run before boxing and lambda lifting) binds each local function name to a closure: `(let ((f nil)) (progn (setq f (lambda ...)) body))`, and calls `(f x)` become `(funcall f x)`, so recursion and mutual recursion work through the shared boxed variable and local tail calls are real jumps. Limits: at most 3 parameters, and a local variable named like a local function is not distinguished. Test: `local-functions`.
- Compiler step: `case` (derived: keys are fixnums or characters, `t`/`otherwise` default, compared with `eq`) and host character literals (`#\a`) as immediates. Test: `case-and-character-literals`.
- Compiler step: type predicates `fixnump functionp stringp vectorp` (lowtag, plus header widetag for the heap ones) usable as conditions or values, and a prelude `equal` (eq, conses recursively, strings via `string=`). Test: `type-predicates-and-equal`.
- Compiler step: prelude additions `last copy-list mapcar fold-left string=`, written in the compiled subset (mapcar and fold-left take closures via `funcall`) and linked on demand. Test: `prelude-higher-order`.
- Compiler step: shared mutable closure variables. `box-captured-variables` (run per defun before lambda lifting) puts every variable that is both assigned (`setq`/`incf`/`decf`) and referenced inside a lambda into a cons cell: bindings and parameters allocate it, references become `car`, assignments `(car (rplaca cell v))`, so closures share the variable. This supersedes capture-by-value for such variables. Variables are matched by name within one defun (a shadowing binding of the same name is boxed too, which is harmless), and `dotimes`/`dolist` variables stay captured by value. Test: `shared-mutable-captures`.
- Compiler step: proper tail calls. `rewrite-tail-calls` now turns every tail-position call to a known function into `(tail-call f args...)` and every tail `funcall` into `(tail-funcall f args...)`, besides the self-call loop. They evaluate arguments onto the stack, pop them into RDX/RDI/RSI, release the frame (a `(:frame-exit)` pseudo-instruction resolved in `compile-one-defun` once the slot count is known) and `jmp`, so mutual recursion and computed calls run in constant stack. `tail-funcall` keeps the closure in RAX for capture loading. Test `proper-tail-calls` runs 10^6 mutual calls and 5*10^5 closure-allocating computed calls.
- Compiler step: `char` and `write-char`. Derived forms: `(char s i)` = `(code-char (schar s i))`; `(write-char c)` prints via `write-char-code` and returns the character. Test: `compiled-char-and-write-char`.
- Compiler step: characters. Immediates `code<<8 | (widetag :character)`; low byte is not a GC-visible lowtag, so the GC ignores them. Primitives `code-char`, `char-code` (type-checked, trap otherwise) and `characterp`; `eq` compares characters. `schar` still returns a code fixnum for now. Test: `compiled-characters`.
- Compiler step: real closures. Every function value is now a heap closure: a vector-area object with fun lowtag 11, header `:closure`, element 0 = raw entry address, elements 1..k = captured values. `lift-lambdas` tracks enclosing bindings, finds free variables, and emits `(make-closure G captured...)`. The lifted defun's prologue copies captures from the closure (RAX on entry) into frame slots. `funcall` calls through `[closure+5]`. Capture is by value, so mutation is not shared. The GC's `gc-evacuate-vector` is lowtag-aware (instance of vector and closure forwarding). Tests: `compiled-closures`, including survival across GC.
- Compiler step: non-capturing `lambda`. `lift-unit-lambdas` replaces `(function (lambda ...))` and bare `(lambda ...)` with `(function G)` for a fresh top-level defun G added to the unit; a captured variable surfaces as an "Unbound variable" compile error. Closures proper need heap closure objects (fun-lowtag pointer to a header + entry + captured values, scanned by the GC) and are the next step on this line. Booted test `compiled-lambdas` (kernel suite 62 checks).
- Compiler step: first-class functions. `(function name)` yields the function's entry address (functions are now 16-byte aligned via `(:align 16)`) tagged with the fun lowtag (11); `(funcall f args...)` (up to 3 arguments) checks the tag, strips it and calls through the register, with the same caller-save protocol as direct calls. The GC ignores these values (lowtag 11 is neither list nor other-pointer; code is outside the arena). No arity check, no closures yet. Booted test `compiled-function-values` (kernel suite 60 checks).
- Compiler step: serial output primitives `write-fixnum` (decimal, with minus sign), `write-char-code`, `terpri` (CRLF), backed by kernel routines `:write-fixnum` / `:write-char` (exports GENERIC-WRITE-FIXNUM / GENERIC-WRITE-CHAR) that preserve RAX/RDX/RDI/RSI; fixnum argument checked. Booted test `compiled-serial-output` (kernel suite 58 checks).
- Object step (M3.2, strings): string literals compile to `simple-base-string` objects (header, fixnum length, NUL-terminated bytes, padded to 16) emitted after the unit's code, 16-byte aligned, and referenced by `lea rax,[rip+label]; or rax,15`; they live in the loaded code object (boot heap, outside the arena, so the GC's range filter never moves them — a copying string constructor will need real heap strings). Primitives: `string-length`, `schar` (returns the character code as a fixnum; no character type yet), `write-string` (kernel routine `:write-string`, exported as GENERIC-WRITE-STRING, prints the bytes on COM1). All type- and bounds-checked. Booted test `compiled-string-literals` (kernel suite 55 checks).
- Compiler step: self tail-call elimination. `rewrite-tail-calls` expands derived forms and rewrites calls to the function itself in tail position (through `if`, `progn`, `let`, and thus `cond`/`when`/`and`/`or`) into `(self-tail args...)`, which evaluates the arguments, pops them into the argument registers and jumps to a body label placed after the prologue (the frame and let slots are reused; the label is emitted only when used so object symbol tables are unchanged). Booted test `self-tail-calls-reuse-the-frame` sums 1..100000 in a tail-recursive loop (kernel suite 51 checks). Mutual and non-self tail calls still grow the stack.
- Compiler step: a prelude (`*prelude*` in compiler.lisp) of library functions written in the compiled subset — `length nth reverse append assoc member` (eq-based, 2-argument `append`) — is linked into a unit only when it (transitively) calls them and does not define them itself (`with-prelude`). Booted test `compiled-prelude-library` (kernel suite 50 checks). `append`, `assoc`, `member` recurse, so long lists need stack; no tail-call elimination yet.
- Compiler step: derived forms `max min abs mod evenp oddp` (`mod` has floor semantics: `rem`, then add the divisor when the remainder is non-zero and its sign differs from the divisor's); booted test `compiled-numeric-helpers` (kernel suite 49 checks).
- Test step: `heap-exhaustion-is-reported` checks that an over-sized `make-vector` and a live list larger than the cons half both end in a clean "arena exhausted" halt after a collection attempt (kernel suite 47 checks).
- Verification: the LAP suite (451 checks) was re-run alongside constants, GC-SIM, GC-GEN-SIM, sysraw and compiler after the vector work; all pass.
- Object step (M3.1, first non-cons object): simple-vectors on target. Each semispace is split in two: conses bump-allocate in the first half (R13/R14, limit now = middle), vectors in the second half via `:vector-alloc` (state block +32 = vector pointer; exported as GENERIC-VECTOR-ALLOC). A vector is header (widetag :simple-vector), length fixnum, elements, padded to an even word count; elements start at 0. `gc-collect` keeps a second Cheney scan over the to-space vector area (state +40 scan, +48 free), `gc-evacuate` copies other-pointer vectors and forwards with the same marker (header = marker, word 1 = new descriptor); keeping the two kinds in separate areas avoids a heap walk that would have to tell a cons car from a header. Compiler: `make-vector`, `vector-length`, `svref`, `svset` / `(setf (svref v i) x)` with type, bounds and card marking on the element's own address. Booted test `compiled-vectors` (400 conses + 400 300-element vectors through an 8 KiB semispace, plus type/bounds traps; kernel suite 45 checks). Not yet: vectors larger than half a semispace, other array types, strings, symbols.
- Compiler step: `(ash x n)` with a literal count (left = `imul` by 2^n with an overflow trap, right = `sar` then clear the tag bit) and 2-argument `truncate` / `rem` (untag, `cqo`, `idiv`, retag; RDX is saved around the division because it is an argument register; a zero divisor takes the #DE panic handler). Booted test `compiled-shift-and-division` (kernel suite 42 checks).
- Compiler step: `logand logior logxor lognot` operate directly on tagged fixnums (the tag bit stays 0; `lognot` is `xor rax,-2`); booted test `compiled-bitwise` (kernel suite 40 checks).
- Compiler step: `let*` and multi-form `let`/`let*` bodies are derived forms (`let*` nests `let`, bodies wrap in `progn`); booted test `compiled-let-star-and-bodies` (kernel suite 38 checks).
- Compiler step: derived forms `1+ 1- zerop plusp minusp incf decf dotimes dolist` (`dotimes`/`dolist` expand to `let` + `while` + `setq` with gensym limit/tail variables; `incf`/`decf` take an optional delta); booted test `compiled-iteration-forms` (kernel suite 37 checks).
- Compiler step: `setq` (arguments and let variables; stack/register stores need no card mark) and `while` (loop returning NIL) in compiler.lisp. Booted test `compiled-loops` includes a 500-iteration allocating loop through a 2 KiB semispace with a live list in a let slot, so GC updates stack slots in place (kernel suite 36 checks).
- Compiler step: `cond` is a derived form (clauses with bodies become nested `if`/`progn`; test-only clauses use `or`; no matching clause yields NIL); booted test `compiled-cond` (kernel suite 33 checks).
- Compiler step: `list` (nested `cons`, at least one argument) and the list accessors `first second third rest cadr cddr caar cdar` are derived forms in `expand-derived-form`; booted test `compiled-list-accessors` (kernel suite 30 checks).
- Compiler step: `and`, `or`, `not`, `when`, `unless` are derived forms (`expand-derived-form` in compiler.lisp) expanded to `if`/`let`/`null`; `or` binds a gensym so each operand is evaluated once. Booted test checks both branches (kernel suite now 29 checks).
- GC step (M4.1, compiled-code trigger): the compiled `cons` sequence now retries: on a failed bump it undoes it, pushes the car/cdr, and calls `:generic-alloc-trap`, which pushes RDX/RDI/RSI and runs `gc-collect` with every stack word from RSP to the stack top (recorded at base+152 before entering compiled code) as a root; non-heap words (return addresses, saved RBP, fixnums) are discarded by the range/lowtag filter. Function prologues zero let slots so stale stack garbage is never scanned. Booted test churns 500 garbage conses through a 2 KiB semispace (`:semispace-limit`) with the live cons held only on the stack. Still conservative on the stack (conses only, no pinning needed yet); next: cards/generations on target, non-cons objects.
- GC step (M4.1, on target): `gc-collect` / `gc-evacuate` in kernel.lisp port the simulator's single-generation Cheney collector to LAP: the arena splits into two page-multiple semispaces (state block in static space at base+128: from-base, S, to-base; R14 = end of the from-space), the roots are an array of slots (RSI, ECX), conses are forwarded with the `:forwarding-marker` widetag in the car and the new descriptor in the cdr, then the spaces swap and R13/R14 are reset. Booted test: a 10-element live list among garbage is collected and still sums to 55 with 160 bytes live. Not yet: calling it from GENERIC-ALLOC-TRAP (needs root enumeration for compiled code: stack/register scanning or a shadow stack), cards, generations, non-cons objects.
- GC step (M4.1, host-side): `gc-sim.lisp` (system `djos-gc-sim`) simulates the single-generation Cheney collector of GC.md 6 on a byte vector with the real descriptor encodings and the GC.md 6.6 cons forwarding (car = `:forwarding-marker` widetag, cdr = new descriptor), two semispaces at ARENA_BASE, roots as a vector, NIL/T/fixnums unmoved, plus a verifier (GC.md 10 items 1, 2, 4, 5). Tests: survival and movement, garbage reclaimed, sharing and cycles, out-of-memory then collect, and a 4000-step random mutator checked against a host model with verification after every collection. Next: port the same routines to the target (needs an on-target allocation trap handler and root enumeration), then cards/generations (M4.2-3) and non-cons objects.
- GC step (M4.2-3, host-side): `gc-gen-sim.lisp` adds the generational layer to the simulator: nursery + two old semispaces, one-byte-per-512-byte card table (dirty = 0, clean = 1, as the compiler's `:card-mark`), minor collections that promote every survivor (age 1) treating dirty old cards as roots (GC.md 6.3) and then clean all cards, major collections that copy both generations into the other old space, and a verifier that also checks the card invariant (GC.md 4.6). A test shows that a store without the barrier is caught; a 30000-step random mutator (including in-place car rewrites of old cells) runs minor and major collections against a host model. Promotion policy is the simplest possible; aging, per-page generation tables and non-cons objects remain.
- Mutation step: `progn`, `(rplaca c v)` and `(rplacd c v)`. The store is followed by the `:card-mark` intrinsic template (shr 9; store 0 at R12+index) on the cons, so compiled code obeys the GC.md 4.3 write barrier; NIL and non-conses trap (NIL is outside the card table). `djos-compiler` now depends on `sysraw`. Not yet checked from compiled code: that the card really became dirty (only the kernel's hand-written test reads the table).
- T step: `T` is a 48-byte symbol object at `+T-ADDRESS+` (static base + 64, descriptor with the other-pointer lowtag); NIL's header/info/package words are now filled too (names/packages still unset). The compiler adds `t`, `(eq a b)`, and predicate-valued `<`/`null`/`consp`/`eq` returning T or NIL.
- NIL step: static space (interim) is the 16 MiB below `ARENA_BASE` (`+STATIC-BASE+` = 0x0F000000); NIL's cons-shaped words live at B = base+16 with descriptor D = B+7 holding D in both words, written by the kernel after the card table is set up. The compiler knows NIL as the constant `+NIL-DESCRIPTOR+`; `IF` accepts any test (true unless NIL), `(null x)` and `(consp x)`. Still missing: the NIL symbol-shaped fields, T, the real static-space reservation in the boot-info memory map.
- Compiler step: `(* a b)` (untag one operand, `imul`, `jo` to the arith trap) and multi-binding parallel `let` (one frame slot per variable). Booted tests cover both.
- Compiler step: compilation units (a list of DEFUNs in one COFF section) and direct calls `(f arg...)`: the caller pushes RDX/RDI/RSI, evaluates arguments onto the stack, pops them into the argument registers, `call`s the local label, moves the result from RDX to RAX and restores the saved registers (caller-saves everything; callees only preserve RBP/RSP and the allocation registers). Self-recursion works (fib(10)=55 booted). No tail calls, no stack-depth check, no calls to functions outside the unit yet (needs fdefns, M3).
- Compiler step: single-binding `(let ((v e)) body)`: each LET gets an RBP-relative frame slot (prologue `push rbp; mov rbp,rsp; sub rsp,8n` only when n>0), so slots are unaffected by expression temporaries pushed on the stack. LET is matched by symbol name because the author's CL-USER shadows it.
- Compiler step: `(if (< a b) then else)` with signed comparisons `< > <= >= =` as the only conditions (NIL is not yet an object, so no general truthiness); local labels are generated keywords. Booted tests cover both branches.
- Compiler step: DJOS-COMPILER now supports `cons`, `car`, `cdr` (list lowtag check, inline bump allocation from R13/R14, scratch R8/RCX). Out-of-line failures go to externals `GENERIC-ARITH-TRAP`, `GENERIC-TYPE-TRAP`, `GENERIC-ALLOC-TRAP`, resolved by the on-target loader from a kernel export list (`*kernel-exports*`). Booted tests: `(+ (car (cons x 1)) (cdr (cons 0 1)))` returns 42 and `(car 41)` reports a type error. Missing: NIL, `if`/comparisons, `let`, calls between functions, closures.
- Loader step (M2 exit criterion): the compiled function is no longer linked statically. The cross-compiler's COFF object is embedded as data; an on-target loader (`load-fasl` in `kernel.lisp`, LAP) parses the COFF header, copies `.text` to the boot heap, applies IMAGE_REL_AMD64_REL32 relocations (undefined symbols resolved against a one-entry kernel export list, `GENERIC-ARITH-TRAP`; defined symbols against the load address), finds the first external symbol in `.text` and calls it. Limitations: raw COFF object not a FASL (no FASL.md records, header, fixups, symbol/package tables), one section, REL32 only, code lives in the boot heap rather than immobile space, no disk/network source yet. Next: boot-info block, FASL container + loader fixups, immobile space, per-CPU GS block, symbols/fdefns.
- Arena/card-table step: the arena is now fixed at `ARENA_BASE` (0x1000_0000) to the end of the conventional region containing it (a panic "no conventional memory at ARENA_BASE" otherwise; QEMU now runs with `-m 512`). Registers: R13 = allocation pointer, R14 = arena limit (interim), R12 = biased card-table base (REGISTERS.md; table of one byte/card, initialised clean, GC.md 4.2), R15 = boot-heap bump pointer (page tables, GDT/IDT, card table live in the boot heap at the bottom of the largest region, outside the arena). The `:card-mark` SYS-RAW template is exercised: the first cons's card reads 0 (dirty), a card 4 KiB later 1 (clean). Caveat: the boot heap and arena can collide if the largest region starts at or above ARENA_BASE. Next: boot-info block, per-CPU block via GS, FASL loader, GC sim tests.
- Traps step: the kernel loads its own GDT (code #x08, data #x10, reload CS with REX.W retf) and an IDT for vectors 0-31 whose stubs push the vector and jump to a panic routine (prints "DJOS: PANIC: exception N", halts). `kernel-program :fault t` executes UD2 to test it (vector 6). Limitations: no TSS/IST (a stack fault would double-fault into triple-fault), error codes/registers not dumped, vectors >= 32 not present. Next: boot-info block, fixed `ARENA_BASE`, card table, per-CPU block with GS, timer/APIC.
- Paging step: the kernel builds its own PML4/PDPT/4 PDs (2 MiB pages, phys 0-4 GiB) in the arena, aliases the identity PDPT at `PHYS_MAP_BASE` (PML4 slot 64, D33) and loads CR3 after ExitBootServices; a cons car is read back through the physmap alias. Limitations: only the first 4 GiB, no NX/guard pages, no IDT yet (a fault would triple-fault). Next: GDT/IDT + panic handler, boot-info block, fixed `ARENA_BASE`, card table.
- Allocator step: the largest EfiConventionalMemory region becomes the (firmware-identity-mapped) arena; R12 = bump pointer, R11 = limit; `alloc-cons` returns list-tagged (lowtag 7) 16-byte conses and the kernel reads them back. Interim register use: R12/R11 are repurposed until the real per-thread allocation region and card-table base (REGISTERS.md) exist. Next: own page tables + physmap, boot-info block, fixed ARENA_BASE, card table.
- Boot-info step: the kernel now calls UEFI `GetMemoryMap` and `ExitBootServices` (MS x64 ABI, buffer on the stack), sums EfiConventionalMemory and prints it (205 MiB under QEMU `-m 256`) before running compiled code with the firmware gone. Next: build the real boot-info block (BOOT.md 2-3), page tables/physmap, arena + card table, bump allocator.
- First-cut OS (M2 slice): `kernel.lisp` builds a UEFI PE32+ application (`BOOTX64.EFI`, LAP `:efi-application` subsystem 10, RELOCS_STRIPPED cleared, position independent) that initialises COM1, prints a banner, calls a function compiled by DJOS-COMPILER and prints the result. `kernel-test.lisp` boots it under QEMU + OVMF and checks the serial output ("DJOS: compiled code returned 42"). Still missing from M2: boot-info/memory map, ExitBootServices, spaces/arena/card table, bump allocator, FASL loader (the function is linked statically for now), and no GC. Run: `sbcl --load run-tests.lisp [--end-toplevel-options --lap --no-qemu]`.
- M1 started: `compiler.lisp` (package DJOS-COMPILER) compiles a fixnum-only `defun` subset (integers, args in RDX/RDI/RSI, `+`, `-`, overflow trap to external `GENERIC-ARITH-TRAP`) to LAP and a COFF object; golden bytes for `(defun f (x) (+ x 1))` match the Intel SDM. Pending for M1: FASL packaging (FASL.md), `dump-coff-file` round-trip, conses/symbols/closures/`labels`.
- LAP.md 12.1-12.4 implemented in `D:\repositories\lap` (`lap-sections.lisp`, `data-bytes` in `lap-assembler.lisp`): N-section COFF output (`assemble-sections`), `:global/:local/:type/:size/:bss`, relocation types 1-11 and `#x8000+`, and `(:data :zero/:rel/:diff/:addr32nb/:secrel32)`. `lap-suite` passes 451 checks. Not yet done: `:weak` (needs COFF auxiliary records; currently an error).
- GC step (host simulator extended): `gc-gen-sim.lisp` now mirrors the on-target generational GC: regions [gen0 U][gen1 2U][gen2 4U][gen3 8U][spare 8U] with cons and vector halves, simple-vectors and strings, sequential `collect(g)` into g+1 (gen 3 into the spare, then swap), the trigger cascade and forced `gen-collect! heap n`, card states 0/1/2/3 with a cleaning pass, a first-object table for vector-area card scans, direct gen 3 allocation of large vectors, and a verifier (forwarding markers, pointer areas, young-on-clean-card, first-object entries). Tests cover promotion, barrier/svset, missing barrier, strings and vectors, large vectors, spare swap, OOM and a 30000-step stress against a host model (192 checks).
- Object step (M3, fdefns): a call to a name that is not a function of the unit now compiles to a late-bound call through an fdefn object (32 bytes in the code object: header = `:fdefn` widetag plus the arity in bits 8 and up, name unset, function = NIL, raw-addr at +24; raw-addr 0 = undefined). The call site checks raw-addr (kernel export GENERIC-UNDEFINED-TRAP prints `DJOS: undefined function`) and the header arity (GENERIC-ARITY-TRAP), then calls raw-addr. `(fset 'name f)` installs a closure that captures nothing (anything else is a type error) by writing header and raw-addr; `(fmakunbound 'name)` zeroes raw-addr, so redefinition just updates the fdefn. Limits: fdefns are per unit (no cross-unit identity until symbols/packages and a loader), they live outside the arena so captured closures cannot be stored (the function slot stays NIL until fdefns are in immobile space and rooted), and the name slot is unset. A known function called with the wrong argument count is still a compile-time error. Tests: kernel `fdefn-calls` (kernel suite 144 checks); compiler test `calls` updated.
- Object step (M3, packages and symbols): symbols and packages are real heap objects managed by the GC, replacing the per-unit static symbols and code-object fdefns. A symbol is vector-shaped (header `:symbol`, 6 elements: value (`unbound-marker` if none), function, plist, name, home package, flags); a package is an `:instance` of 7 slots (name, nicknames, use list, used-by list, internal table, external table, shadowing symbols); symbol tables are vector hash tables (count + bucket vector of lists, string hash, rehash on growth). This is an interim deviation from OBJECT-LAYOUT.md 7 (noted there). NIL and T stay static and are special-cased by the library. New compiler primitives: `object-ref`/`object-set` (vector, symbol or instance elements, with the card mark), `make-symbol-object`, `make-instance-object`, `static-ref`/`static-set`, `unbound-marker`, `instancep`, `trap-type`, `trap-undefined`. 16 static root slots at static base + 1024 (zeroed at boot, evacuated by every collection) hold the package list, current package, GENSYM counter and the KEYWORD and COMMON-LISP packages; `:gc-verify` accepts the two new headers. The library (`packages.lisp`, Lisp in the compiled subset, linked on demand like the prelude) has `make-package`, `find-package`, `intern`, `find-symbol`, `symbol-status`, `export`/`unexport`, `import`, `shadow`, `shadowing-import`, `use-package`/`unuse-package`, `unintern`, `delete-package`, `in-package`, symbol cells (`symbol-value`, `set`, `boundp`, `makunbound`, `symbol-function`, `fset`, `fboundp`, `fmakunbound`), plists (`get`, `put`, `remprop`), `make-symbol`, `gensym`, keywords and package-symbol listing, with name-conflict checks on use/export. `'foo` compiles to `(intern-name "FOO")` (interned in the current package at run time, so identity holds across units and no symbol address is cached), a keyword to `(intern-keyword ...)`, and a call to a function the unit does not define to `(funcall (global-function (intern-name ...)) args)`; a unit using either is compiled a second time with the library linked in. `fset` now accepts any closure (captures included). Errors are kernel traps (type error / undefined function). Limits: no multiple values (`find-symbol` returns the symbol only; use `symbol-status`), no `&optional` (`intern` takes its package), NIL/T have no function, plist or settable value, symbols are not yet in immobile space and carry no hash/info slot, global calls do a hash lookup per call (no fdefn caching), the host simulators are unchanged. Tests: kernel `symbols-interning`, `symbol-cells`, `package-operations`, `packages-survive-collection`; `fdefn-calls` and the quote tests still pass.
- Object step (M3, reader): `read-from-string` in `packages.lisp` (compiled subset, linked on demand) parses one object from a string: decimal integers, symbols (upcased, interned in the current package), `:keywords`, `"strings"` with `\` escapes, proper lists, `'x` and `;` comments. It builds the same objects the compiler's `quote` does, so `(equal (read-from-string "(foo 1)") '(foo 1))` holds. Malformed input (unterminated list, stray `)`) is a type-error trap. Limits: no dotted pairs, `#` syntax, floats or package prefixes. Next for the REPL: serial-console line input, `eval` of the compiled subset, and printing (`prin1`). Test: kernel `reader` (kernel suite 158 checks).
- Object step (M3, printer): `prin1` in `packages.lisp` writes fixnums, symbols (`:` prefix for keywords, name only otherwise), strings with `\` escapes for `"` and `\`, lists (dotted tails included), simple-vectors as `#(...)`, characters as `#\c`, packages as `#<PACKAGE name>`, other objects as `#<FUNCTION>` / `#<OBJECT>`; it returns its argument. With `read-from-string` this is the read and print halves of a REPL; what is missing is console line input and `eval`. Test: kernel `printer` (kernel suite 160 checks).
- Object step (M3, evaluator): `eval` in `packages.lisp` is a tree-walking interpreter over read-syntax forms: self-evaluating atoms, symbol values, lexical variables (an alist, so `let` and `setq` work), `quote`, `if`, `progn`, `let`, `setq`, calls of functions set with `fset` (up to 3 arguments) and a few builtins (`+ - * = < > cons car cdr eq null list`). Unknown operators trap as undefined. `with-prelude` now runs `expand-quotes` over the prelude functions it links, so library code may use `'x` like user code. Test: kernel `evaluator` (kernel suite 162 checks).
- Object step (M3, REPL): new primitive `(read-char-code)` (kernel `:read-char`) polls the COM1 line status for data and returns the byte as a fixnum. `read-line` (1024-character buffer, CR ignored) and `repl` in `packages.lisp` loop prompt `> `, read, `eval`, `prin1`, newline, until the form is `quit`. Test harness: `boot-and-capture :input` serves the serial port over TCP (QEMU file chardevs cannot take input on Windows) and sends each input line after the guest's next prompt, because bytes sent before the guest initialises the UART are lost. Test: kernel `repl` (kernel suite 167 checks). Limits: an empty line traps in the reader; EOF just blocks.
- Object step (M3, interpreted functions): the evaluator gains `lambda` (a `(:closure params body env)` list over its alist environment), `defun` (stores the closure on the symbol's plist under `interpreted`; calls look it up by name, so recursion works), `funcall` of closures and `((lambda ...) args)`. Interpreted functions are not native function objects, so `fset`/`fboundp` do not see them. Test: kernel `interpreted-functions` (factorial, closures, fib 15 through the serial REPL; kernel suite 172 checks).
- Object step (M3, REPL forms): the evaluator gains `cond`, `and`, `or`, `when`, `unless`, `let*` and the builtins `not 1+ 1- length append reverse equal consp atom`; `repl` skips blank lines (`blank-line?`). The harness sends blank input lines too. Test: kernel `repl-forms` (kernel suite 179 checks).
- Object step (M3, structures): the evaluator's `(defstruct name slot...)` defines `make-NAME`, `NAME-p` and `NAME-SLOT` accessors as plist entries on those symbols (`struct-kind` 1/2/3 and `struct-data`; `eval-call` dispatches on them), over `:instance` objects whose slot 0 is the type symbol and slots 1..n the fields (NIL-filled). `(setf (accessor obj) v)` and `(setf var v)` are supported; a wrong-type object traps. `prin1` prints these as `#S(NAME v...)` (packages, whose slot 0 is a string, keep `#<PACKAGE ...>`). Layouts proper (SBCL-style layout objects, inheritance, `:read-only`) remain to do. Test: kernel `repl-structures` (kernel suite 184 checks).
- Compiler step (M3, multiple values): `values`, `multiple-value-list` and `multiple-value-bind` are derived forms in `expand-derived-form`. Software scheme, no calling-convention change: `(values a b ...)` stores the list of all its values in static root slot 5 (a GC root) and returns the first; the receiver stores 0 in the slot, runs the form, and uses the slot only if its first element is `eq` to the form's primary value, else the one value. Known imprecision: a callee that internally produced `(values x ...)` and then returned a different-looking-equal `x` as a single value is misread; `(values)` yields NIL as one value. `&optional` still needs the arity-in-header convention to change. Test: kernel `multiple-values` (kernel suite 185 checks).
- Compiler step (M3, &optional): `(defun f (a &optional (b d) c) ...)` is rewritten to a defun of all its parameters whose body starts with `let*` replacing each `(unbound-marker)` argument by its default (`expand-optional-parameters`); no supplied-p, no `&rest`/`&key`. Calls to a unit function with fewer arguments are padded with `(unbound-marker)` at compile time. For `funcall`/global calls the caller still compares the closure header exactly (`arity-check-code`); on a mismatch it calls kernel `:arity-fixup`, which reads the required count (stored plus one at header bit 24, 0 = no optionals) and the maximum (bits 8-15), pads the missing argument registers with the unbound marker, or traps with the arity error. Test: kernel `optional-parameters` (kernel suite 187 checks).
- **Interpreter lambda lists.** `eval-bind` in packages.lisp supports `&optional` (bare name or `(name default)`, default evaluated in the environment so far) and `&rest` for interpreted `defun`/`lambda`. An explicit NIL for an optional is indistinguishable from absent and takes the default. Test `repl-lambda-lists`; kernel suite 191 checks.
- **Interpreter loops.** The evaluator gains `while`, `dolist`, `dotimes` (with result forms; the loop variable is one mutable env cell per loop, so closures capturing it see the final value) and `function` (lambda form or global function). Test `repl-loops`; kernel suite 194 checks.
- **Interpreter builtins.** Added `<= >= / rem mod zerop cadr cddr caar first second third rest nth nthcdr last assoc member symbolp rplaca rplacd` plus `mapcar` and `apply` (interpreted closures only; compiled functions are reached by name through `eval-call`). Test `repl-builtins`; kernel suite 199 checks.
- **Interpreter I/O builtins.** Added `prin1 princ print terpri symbol-name string-append read-from-string eval` to the evaluator, so interpreted code can print and re-enter the reader and evaluator. Test `repl-io-builtins`; kernel suite 203 checks.
- **REPL error recovery.** Compiled primitives `(guard-set)` / `(guard-clear)` are a setjmp-style guard: `guard-set` saves RSP, a resume address and RBP in static root slots 6-8 (raw non-heap words, ignored by the evacuator's range filter) and returns 0; the kernel trap routines (type, arity, undefined, overflow) jump to `:trap-recover`, which prints the message as before and, if a guard is armed, disarms it and resumes at the saved address with the fixnum 1 (otherwise halts). `repl` guards both reading and evaluation, so errors no longer end the session. Not unwinding anything else: no dynamic bindings or cleanup exist yet. Test `repl-error-recovery`; kernel suite 208 checks.
- **Interpreter `ignore-errors`.** `(ignore-errors form...)` runs the forms under a nested `guard-set`: it saves static slots 6-8 (the enclosing REPL guard), returns NIL if a kernel trap fires, and restores the outer guard on both paths. Test `repl-ignore-errors`; kernel suite 211 checks.
- **Interpreter macros.** `(defmacro name params body...)` stores an interpreted closure on the symbol's plist under `macro`; a call form whose operator has one applies it to the unevaluated arguments (full lambda lists, so `&rest` works) and evaluates the expansion in the caller's environment. No backquote yet (the reader has no quasi-quote syntax), so expanders build forms with `list`/`cons`. Test `repl-macros`; kernel suite 213 checks.
- **Backquote.** The reader turns `(backquote x)` / `,x` / `,@x` into `(QUASIQUOTE x)`, `(UNQUOTE x)` and `(UNQUOTE-SPLICING x)` (and `  ` and `,` now end atoms); the evaluator's `eval-qq` builds the structure directly, supporting unquote in car and cdr positions and splicing of lists, at a single nesting level (nested backquotes and vector templates are not handled). Macros can now be written with templates, superseding the no-backquote note above. Test `repl-backquote`; kernel suite 217 checks.
- **Interpreter strings and vectors.** Added `string= string< string-length schar char-code code-char substring make-vector svref svset vector-length vector stringp vectorp characterp numberp integerp functionp` to the evaluator's builtins (`schar` returns a character). Test `repl-strings-vectors`; kernel suite 222 checks.
- **Interpreter CASE and places.** Added `case` (keys compared with `eq`; `(k1 k2)` lists, `t`/`otherwise`), `incf`/`decf` (optional delta) and `push`/`pop`, the last three rewritten to `setf` forms so they work on any place `setf` supports (the place is evaluated twice). Test `repl-case-places`; kernel suite 228 checks.
- **Reader `#` syntax.** `rd-hash` reads `#'f` (as `(FUNCTION f)`), `#\x` characters (single characters plus `Space`, `Newline` and `Tab`) and `#(...)` simple-vector literals (self-evaluating). Other `#` dispatches trap. Test `repl-hash-syntax`; kernel suite 233 checks.
