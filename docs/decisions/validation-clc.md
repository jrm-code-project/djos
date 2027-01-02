# Validation Record: CLC, Self-Hosting and Genesis

Part of the decision log; [DECISIONS.md](../DECISIONS.md) is the index and states the rules. Each entry is one verified implementation step, newest first and dated.

CLC and its runtime, the ANSI test suite runs, self-hosting, and the genesis disks.

- Constants that only the compiler knows, in code evaluated while compiling (2027-01-01).
  - After a file with a DEFCONSTANT was compiled but not loaded, compiling the same DEFCONSTANT inside an EVAL-WHEN failed with "(QUOTE 2)
    cannot be defined as a constant": `host-form` put the value in place of the symbol wherever it stood. A function or a slot of that name
    broke too, and a key of CASE silently stopped matching. `with-noted-constants` uses a SYMBOL-MACROLET, which replaces references only.
  - New host test `noted-constants`, and the two files in CLC-QEMU `native-compile-file`; both fail with the compiler before. The runtime's
    185 units keep their bytes.
  - The default run, CLC-SELFHOST and CLC-ANSI pass: 6,080 checks, no failures; 19,776 ANSI tests (ansi-test 941290a).
- Arrays displaced to an address (D240) (2027-01-01).
  - New CLC-QEMU test `raw-arrays`, over a memory region: each element type's bytes and extreme values, offsets, shapes, types and
    declarations, refused indices, values, element types and addresses, views, fill pointers, `adjust-array`, a collection, and memory
    that has gone. In `single-level-store` a matrix of floats over a segment is the same after a checkpoint and a boot.
  - The example of the request wrote to `#x10000000`, which is the heap's first page (`+arena-base+`), so the tests use memory of their own.
  - Passed besides: CLC-SMOKE, the source rules, `ir-verifies-runtime`, `register-copies-in-runtime`, `corpora`, `inspector`,
    `memory-regions`, `page-faults`, `mapped-files`, `runtime-build-fixed-point`, and the ANSI chapters arrays, types-and-classes and
    sequences (5,185 tests, ansi-test 941290a). The full suite has not been run.
- Closures and cells in frames, single assignment, and copies of slots in registers, D235-D237 (2026-12-31).
  - The default run with 60 s stress tests, CLC-SELFHOST and CLC-ANSI pass: 5,946 checks, no failures. All 19,776 ANSI tests pass
    (ansi-test 941290a). The target, compiled with all three phases, builds its runtime, compiler and disk to the same bytes as the host.
    CLC-SMOKE passes. CLC-WINDOWS and the Hyper-V scripts have not been run with these phases.
  - New: the corpora `extents` and `versions`; host tests `extents`, `versions` and `register-copies`; and `extents-on-target`, which boots a guest
    (nothing allocated, and values held through collections, preemption and interrupts).
  - Host test `register-copies-in-runtime` follows every path of every function of the runtime: a register read for a slot has the
    slot's value, and without the copies the code is what it was. It takes `GENERIC-PA-YIELD` for the one call that keeps registers,
    as the kernel's code does.
  - Speed of D237: medians over six placements of the code, 18 benchmarks 2.4% faster on average. One placement is not enough: TAK,
    whose code the phase does not change, differed by 21% between two runs.
  - gabriel/REPORT.md keeps D234's table. A run after the tests had a largest ratio of 1.7, but SBCL itself was 23% slower in it than
    in the table and DJOS 12%, so it shows no more than that the factor of two still holds.
- Compiled code within a factor of two of SBCL's on the Gabriel benchmarks, D234 (2026-12-31).
  - The largest ratio in two runs of the final code is 1.9 (FRPOLY bignum); it was 18 (gabriel/REPORT.md).
  - New: the corpus `code-shapes`, whose results are compared with SBCL's: loops in registers with every way out, wrong types,
    overflow, aliased vectors and values that a handler sees. CLC-QEMU `run-stress` runs such loops beside threads that allocate,
    collect, interrupt them and assign a special variable they read.
  - The corpus found a variable whose register the compiler recorded wrongly. The debugger's tests found that `:env`, `:v`, the
    stepper and `disassemble` had lost arguments and the values of tests; the DBG1 records have them again.
  - Expectations changed: a restricted function's stack bound is 88 bytes, was 112 (host) and 104 (target); STEPPER has one stop
    fewer, since no instruction tests the boolean of a comparison; `process-exit-lock` has a guest of 3 GiB, was 2. The smaller
    initrd leaves the kernel a larger arena, whose tables took the last 2 MiB that test had for a thread's stack.
  - The default run with 60 s stress tests and CLC-SELFHOST pass (5,772 checks), and CLC-SMOKE. All 19,776 ANSI
    tests pass (ansi-test 941290a), and so do CLC-WINDOWS (988 checks) and, under Hyper-V, `test-hyperv-genesis.ps1` (22),
    `test-hyperv-network.ps1` (29) and `test-hyperv-pcid.ps1` (11; its PCID path was skipped, as this host offers no PCID).
- `bounds` compares two numbers at a time (2026-12-28).
  - It checks :START and :END for every string and sequence function, with comparisons of three and four numbers, which are calls
    with a list (D182). In a profile of loading a large system they were 14.4% of the samples, and are 3.2% now.
  - The gain is smaller than that share: compiling SERIES's `s-code` takes 12.8 s against 13.2 s (twelve runs each, over four
    boots), about 3%.
  - The default run, CLC-SELFHOST (5,718 checks together) and CLC-ANSI pass.
- `clc/` says things once (2026-12-27), about 560 lines fewer.
  - The compiler: `call-global`, `finish-call` and `finish-counted-call` replace the calls that primitives and nodes wrote out;
    BLOCK and TAGBODY share the structure `exit-scope`; `process-toplevel` has one loop over forms; three functions that
    only renamed `clc-macroexpand`, `clc-macroexpand-1` and `macro-function-in` are gone.  The runtime's 183 units compile to the
    same bytes.
  - The harness (clc-test.lisp): `has-in-order`, `virtio-disk-arguments`, `temporary-path`, `count-matches`, `octets-hex` and
    `sock` replace local copies, and `call-with-tls-servers` three copies of the same frame.  `boot-bundle` and
    `boot-disk-unattended` wait in one function, `await-boot`, for one list, `*fatal-messages*`, and read only what is new in the
    serial log.  The modules' bundles and the stage-0 compiler (`compiler-fasl`) are made once a process, not once a boot.
  - The host suites, CLC-SMOKE, all of CLC-QEMU and CLC-SELFHOST pass under WHPX.  Not run: CLC-ANSI, CLC-WINDOWS and the
    Hyper-V scripts.
- `console-under-windows` no longer fails now and then (2026-12-26).  The screen was right and the picture was not: under
  windows text reaches the framebuffer up to 1/30 s after COM1 (D199), and `listener-session` took its screendump as the prompt
  arrived, so QEMU could read the top of the screen before the prompt's scroll and the rest after it.  One line was lost at the
  seam, and a glyph there was half of each.  `:screen` now takes pictures until two in a row are the same
  (`settled-screendump`, 10 s at most).  Before, 3 of 6 runs of the test failed on one commit; now 15 of 15 pass, and in 8 of
  them the first picture after the window closed was not the final one.  The seven other tests that read screendumps, suite CLC
  and the smoke test pass.  `read-ppm` is the only PPM reader left.
- The tests share one output check (2026-12-26): `has`, `lacks`, `text-tail` and `text-from` (clc-test.lisp) replace about 50
  local copies.  Comments no longer cite deleted files or the old compiler, and `.github/copilot-instructions.md`, which still
  described it, points to CLAUDE.md.
  - Mended on the way: `*wait-until-form*` was used above its definition, a compiler WARNING that fails `run-tests.lisp`; and
    gc-gen-sim.lisp redefined DJOS-CONSTANTS' `card-index`, so `memory-map` failed once the simulator was loaded (now
    `arena-card-index`).
  - The host suites and the smoke test pass, and of the 135 QEMU tests that changed or call changed helpers all but
    `console-under-windows`.  That one fails now and then on the commit before too: a line missing from a screendump under
    load (mended since, see above).  Not run: the other QEMU tests, CLC-WINDOWS (whose `ntfs-windows-accepts-target-writes`
    changed) and Hyper-V.
- `w-listview-message` is six functions (2026-12-26), each answering the messages about one subject and NIL to any other: items,
  columns, look, places, groups, tiles and work areas; LVM_FINDITEM and LVM_SETEXTENDEDLISTVIEWSTYLE have functions of their own.
  Only `win32-listview` compiles to other bytes, and the Win32 window tests pass.
- Comments that only repeated a docstring, and the headers' "split from" history, are gone (2026-12-26): 63 lines and 89
  headers, which keep where shared state is.  Only comments changed, and the runtime's 183 units compile to the same bytes.
- Tests wait for what they need instead of for a fixed time (2026-12-26): `wait-until` (clc-test.lisp) calls a test until it is
  true, 10 s at most by default, and says `;; waited N s in vain` when it gives up.  The host has it, `boot-split` puts it in
  units that call it, and `win32-script` before its scripts.  40 of 135 sleeps are gone: threads that must have started or been
  interrupted, page frames and windows that ended programs give back (`wait-for-cleanup`), tips, whole screendumps
  (`wait-for-screendump`), and OpenSSL's servers, which one function launches and whose `ACCEPT` is waited for
  (`launch-tls-server`, `wait-for-tls-servers`).  The sleeps left poll, test time itself, show that something does not happen,
  or give the host time the guest cannot see.  36 tests (729 checks) pass with no wait in vain.
- Host tests keep rules about the runtime's sources (clc/clc-source-rules.lisp, 2026-12-26; CLAUDE.md, "Rules for new
  code"): no two functions with the same body, no unused function, macro or variable, one docstring for each definition, no
  new `ignore-errors` without raising `*most-ignored-errors*`, and constants for the styles of controls and the results of
  structured storage.  They found four unused functions, now gone (`hv-do-hypercall`, `listen-key-event`,
  `hash-table-iterator`, `loop-main-clause-start?`), and three results still written as numbers.
- Malformed code signals a `program-error`, evaluated definitions keep their docstrings, and SAFETY and SPEED decide about
  declared types (D223, 2026-12-26).
  - New: corpora `malformed` and `declarations`, tests `malformed-code`, `declaration-policy` and `definitions-at-the-listener`.
    Of 599 forms compared with SBCL again, only the intended ones changed.
  - The full suite with `--selfhost` and `--ansi` under WHPX (5,537 checks) failed in `m8-exit`, whose own list of defining
    forms lacked DECLAIM, and in four ANSI tests. Two of those showed older faults that the new checks brought out: DEFMETHOD put
    `&allow-other-keys` after `&aux`, and `(typep x '(string n))` measured to the fill pointer. The other two wanted a
    `simple-error`, which `simple-program-error` is now.
  - After those fixes `m8-exit`, the corpora, suite CLC, `genesis-disk-fixed-point` and all 19,776 ANSI tests pass. The other QEMU
    tests were not run again. Not run: CLC-WINDOWS and Hyper-V.
- Bad arguments signal the standard's conditions, files hold any bounded integer type, prompts ask again and `dribble`
  records (D222, 2026-12-26).
  - Found by comparing what 565 forms do on a listener disk and in SBCL. `(apply #'list 1 2)`, `(defconstant nil 3)` and
    `(defparameter t 3)` had panicked the kernel. `conformance` keeps the forms that differed; `fat32-volume` checks the
    bytes of a `(signed-byte 16)` file on a disk, and `dribble-and-prompts` types at a listener.
  - The full suite with `--selfhost` and `--ansi` under WHPX (5,489 checks) had one failing test,
    `genesis-disk-fixed-point`: its 8 GiB guest ran out of heap. The commit before passes there with 228 full
    collections; with 12 GiB, as `run-hyperv.ps1 -SelfHost` has, 4 are enough. The harness gives 12 GiB now, and the test
    passed. All 19,776 ANSI tests pass.
    Not run: CLC-WINDOWS and Hyper-V.
- The ANSI suite runs with `run-tests.lisp --ansi`, and a compiler warning fails a run (TECHNICAL-DEBT.md 20, 24-26, 2026-12-26).
  - Eight shards, about 5 min under WHPX. The first complete run passed 19,774 tests and failed two, COMPILE-FILE.16 and
    MISC.629, the second by how the harness cuts files into boots. With both mended all
    19,776 pass. The full suite with `--selfhost` and `--ansi` under WHPX (5,410 checks) had
    four failing tests: `image-state-is-declared`, for want of an entry for `*system-calls*`, and `disk-fixed-point`,
    `genesis-disk-fixed-point` and `quicklisp-genesis-disk`, whose guests had too little memory. All four passed after that.
    Not run: CLC-WINDOWS and Hyper-V.
  - Defects found on the way and mended: EQUALP of equal pathnames, the warning and failure flags of COMPILE-FILE, `:verbose`
    for LOAD of a stream, ADJUST-ARRAY of rank 0, and LOOP over a hash table with NIL as a variable.
  - A misspelled variable, put in on purpose, ended `run-tests.lisp` with exit code 1 and its name, also on the next run.
- Nine large source files are split by subject, 77 files in all (2026-12-26). Runtime: `win32-gui`, `net`, `environment`,
  `win32-crt`, `fat` and `win32-async`; tests: `clc-test`, `clc-genesis` and `clc-programs-win32`. The first file of each
  keeps the name, and most of their headers list the others in load order.
  - Definitions moved without a change. A comparison of the sorted lines of code before and after found none lost or added,
    and the same 279 tests are defined.
  - The initrd of a listener disk now ends with `boot-disks` (`*initrd-last-module*`), the last part of the old `fat`.
    The parts of `win32-crt` and `win32-async` are in `*separate-runtime-files*`, as those files were.
  - The full suite with `--selfhost` under WHPX passed, 4,992 checks: `disk-fixed-point`, `genesis-disk-fixed-point` and
    `runtime-build-fixed-point` among them. CLC-WINDOWS and Hyper-V were not run.
- Inferred types and unboxed double-floats (D217, 2026-12-26). Milliseconds before
  and after under WHPX, with the collections in three runs: a DOTIMES sum of
  10 million, 181 and 45 (77 and 0); the same by a local function, 183 and 60 (78
  and 0); Mandelbrot, 210 and 33 (87 and 0); a dot product of a million, 37 and 5
  (16 and 0); a million square roots, 96 and 10 (15 and 0); a million sines, 1294
  and 348 (371 and 82). A fixnum loop did not change, nor in substance did EXP
  and LOG, whose time goes to bignums. New tests: `inferred-types`,
  `unboxed-choices`, `unboxed-code`, `unboxed-debugging`, the corpus
  `unboxed-floats`, and unboxed values in `sls-listener-checkpoint`. The full suite
  with `--selfhost` passed, the three fixed points included, but for `m8-exit`: one
  form of the new corpus had a wrong declaration, which the interpreter does not
  check. It is in `unboxed-code` now, and `m8-exit`, `corpora`, `unboxed-code` and
  `clc-smoke` passed after that. Not run: Hyper-V, the Gabriel benchmarks.
- Lists built by mapping and folding (2026-12-26). 26 functions of the runtime
  that pushed onto a variable in a loop and reversed it use MAPCAN, `map-range`,
  REMOVE and FOLD-LEFT, and `clc-pe.lisp` has lost its three REDUCEs. State
  machines, byte cursors, allocators and glyph code keep their loops. The
  corpora and `named-advice` found one mistake: TRACE's hook has the kind
  `:trace`, and `advice-wrapper` took only `:around` for an around hook. Passed
  after it was mended: `corpora`, `named-advice`, `stepper`, the smoke tests and
  `runtime-build-fixed-point` (140 checks). The host suites and 28 more
  CLC-QEMU tests (volumes, disks, network, images, debugger, Win32) passed
  before that one-function fix. The full suite was not run, nor anything on
  Hyper-V, which `hv-expect` needs.
- Labels are uninterned symbols, on the host and on the target (2026-12-25). LAP
  takes one wherever it takes a keyword (`lap::label?`), so `new-label` is
  MAKE-SYMBOL and `make-label`, which disguised a symbol as a keyword on SBCL
  and interned it on the target, is gone. On the target, compiling the compiler
  used to leave 147,625 keywords behind. The runtime, the corpora and two
  kernels, 67 files, are the same bytes before and after, and the three
  fixed points of CLC-SELFHOST hold. `native-compile-file` now looks for labels
  left in KEYWORD; it fails with the old `make-label`. LAP refuses an object
  with two labels of one name, which keywords could not have.
- `run-hyperv.ps1 -SelfHost` gives its VM 12 GiB (2026-12-25), not 2.5, with
  which the self-host disk ran out of heap in 28 s. The heap is 3/4 of the RAM
  above 4 GiB (D143), and Hyper-V has nearly 4 GiB below. On Hyper-V 8 GiB
  failed after 54 s; 10, 12 and 16 GiB reached `DJOS IS FULLY SELF-HOSTING` in
  314, 274 and 250 s, side by side. QEMU's q35 has 2 GiB below, and passes
  with 8 GiB (492 s).
- The host's labels are not interned (2026-12-25). SBCL keeps interned keywords
  in a space of 63 MB that never grows, and stops when it is full. CLC interned
  every label for good: `build.lisp` peaked at 60.9 MB, and D210's 697 more
  labels had stopped `ir-verifies-runtime`. `make-label` (clc-codegen.lisp) now
  makes a symbol whose package is KEYWORD, which is all LAP asks for, without
  entering it there, so it is ordinary garbage. `build.lisp` peaks at 1.7 MB,
  as does the whole host suite in one process (1271 checks), which used to stop
  there; the test's `release-labels` and D210's reordering of it are gone.
  The 222 units of the runtime, Quicklisp and the corpora are the same bytes
  before and after. New host test `labels-are-not-interned` fails on the old
  code. On the target labels were still interned: its KEYWORD table kept those
  of every file compiled, in 512 buckets.
  The full suite with `--selfhost` passed: 4734 checks, 195 CLC-QEMU tests.
  Nothing was run on Hyper-V.
- LOOP and REDUCE leave the source (2026-12-25). The runtime, the compiler,
  the disk builders and the test harness use higher-order functions, named
  LET and FOLD-LEFT instead; `lists.lisp` has the helpers `for-each-in-range`,
  `map-range`, `for-each-from` and `map-from`. LOOP stays in its own
  implementation, the corpora and the tests that are about it, and DO and
  DOTIMES stay in low-level code. A debugger frame is a read-only structure
  (`frame/name`, `frame/rbp`, `frame/return-address`), slots that nothing sets
  are read-only, and over 200 definitions have gained docstrings. The
  kernel image and every unit of the previous runtime, built by the compiler
  before and after, are the same bytes. The full suite with `--selfhost` found
  two mistakes of the conversion, `w-thread-gui` returning a process entry for
  a thread and a host helper called in the `nt-edu` program; with both mended
  their tests pass.
- The debugger shows the program, not the system (D208, 2026-12-25). New
  CLC-QEMU test `debugger-commands` types every command, by name, alias or
  prefix, and its misuse, in two sessions: 87 checks. The nine tests that use the
  debugger, stepper, inspector or Ctrl-C pass with it, 479 checks in all, and
  so does CLC-SMOKE. The full suite was not run: the kernel, collector and
  compiler are unchanged. Driving a live guest first found two faults no
  test had: `:return` in the listener's frame ended the system, and
  `:step :restart` stepped a function of a lower level.
- INLINE copies loops and closures (D203, 2026-12-24). Seven cases more in
  `inline-evaluation` and `inline-across-units`: loops, closures made in
  them, GO out of a closure, local recursion, thunks, HANDLER-CASE. Random
  programs with these gave SBCL's values and order of evaluation: 288 runs
  with 2,296 copies in one unit, 144 runs with 1,047 across two. A runtime
  with `mapcar`, `maphash`, `fold-left` and `call-with-mutex` forced inline
  (898 copies, IR verified) passed smoke, the corpora, and network, NTFS,
  font and common control tests.
- A program holds the console before it runs (D91, 2026-12-24). RUN-PROGRAM
  started the program's thread and only then made its group the terminal's
  foreground; a program that read first got -EIO, which cmd.exe took for the
  end of its input. `interactive-cmd` failed so now and then under load (in
  the full suite, and once in 19 runs of the commit before). With the gap
  widened to 3 s it failed at once; the new test `console-held-at-start`
  keeps the launch that slow.
- INLINE across units (D202, 2026-12-24). New CLC-QEMU tests:
  `inline-across-units`, the 16 cases of `inline-evaluation` with functions
  and calls in different units, against the host; `inline-across-files`, two
  files compiled on the target: a macro only the first has, a literal's
  identity, NOTINLINE, a function redefined, set and advised. Eight small
  functions of the runtime are declaimed INLINE; across modules this makes it
  4,909 bytes smaller (of 64 MB of objects). Speed was not measured.
- Repeated patterns in the runtime became functions that take functions
  (2026-12-24): `call-with-recursive-mutex`, `call-until-true` (a poll with a
  deadline), `some-pci-capability`, `pci-functions-of-class`,
  `attach-block-controllers`, `find-mount`, `float-quotient`; the drivers' and
  the Win32 locks' own functions are written with them, and three DMA
  allocators are `dma-allocate`. The resets of virtio, xHCI and e1000 now
  yield while they wait.
- Inline calls evaluate as calls do (2026-12-24). A DEFUN that is not at
  toplevel, inside a LET or a function, now forgets the body kept for later
  INLINE calls and a slot reader of that name; before, those calls ran the
  old body. No duplicate evaluation was found: 1,440 runs of random programs
  (assignments, exits, specials, local functions, optional and keyword
  parameters; eight seeds; calls INLINE, NOTINLINE and neither; 3,557 copied
  bodies) gave SBCL's values and its order of evaluation. New CLC-QEMU test
  `inline-evaluation`: 16 cases, each three ways, against the host.
- Restarts that ask (2026-12-24, D81, D196). USE-VALUE for an unbound variable
  or undefined function was called without a value when chosen by number, and
  signalled an arity error instead. It asks now, as does the new STORE-VALUE;
  CONTINUE tries again. Errors in forms typed at a prompt no longer count
  towards the recursive-error limit, which halted the system at the fifth.
  After Ctrl-C inside an assembly routine the backtrace and `:step` find the
  function that called it. `:a` leaves one level, not all of them, and every
  level's ABORT is listed. New CLC-QEMU test `debugger-restarts`.
- The debugger's `:step` (2026-12-24, D196). New CLC-QEMU test
  `stepper-from-debugger`: BREAK, a USE-VALUE restart and Ctrl-C continued by
  steps, frames and interpreted forms started again, and a form being stepped
  that enters the debugger. The listener now sets `-`.
- The single stepper (2026-12-24, D196). New CLC-QEMU test `stepper` steps compiled,
  interpreted and generic functions through tail calls, non-local exits,
  collections and other threads, and compares what they return; new host tests
  `source-records` and `stepper-heap-constants`. Without `(debug 3)` every
  runtime unit came out as before the compiler change. The self-host fixed
  points passed. Images carry no step function: an init hook puts it back.
- FORMAT took the argument of `~A`, `~S`, `~F`, `~E`, `~G`, `~$`, `~/name/` and an
  empty `~{~}` before the values of `V` and `#` parameters (2026-12-24). New forms
  in the corpus `conformance`.
- Unicode glyphs on the console (2026-12-23, D188). New CLC-QEMU test
  `console-unicode` compares screendumps with `console.font` bit for bit:
  narrow, wide and missing glyphs, wrapping, overwritten halves, editing and
  scrollback; a canvas draws the same. New host test `console-font-file`.
- UTF-8 and scrollback on the framebuffer console (2026-12-23, D187). New
  CLC-QEMU test `console-scrollback` reads screendumps: whole and malformed
  sequences, a typed one edited, and paging to both ends of a full ring from
  COM1 and the PS/2 keyboard.
- The inspector and lexical environments (2026-12-23, D185, D186). New
  CLC-QEMU tests `inspector` and `lexical-environments`, and host test
  `runtime-functions-defined-once`, written after two of the new functions
  replaced others of the same name. SETF of all 30 CAR/CDR compositions,
  open-coded and as functions, equals SBCL's (corpus `objects`). The host
  suites, CLC-QEMU and CLC-SELFHOST pass.
- DISASSEMBLE and the debugger's `:dis` (2026-12-23, D184), with LAP's
  disassembler in the target's compiler. New test `disassembler`: 64 KiB of
  pseudorandom bytes decode on the target as on the host, and compiled,
  interpreted, generic and macro functions and a debugger frame are shown.
  `genesis-disk-fixed-point` failed at first: the host read some LAP symbols in
  two packages, so its compiler had constants twice. New host test
  `compiler-source-shares-lap-symbols` finds that without a boot. Host suites,
  CLC-QEMU, CLC-SELFHOST and LAP's suite pass; after that fix only the
  self-host tests, `disassembler` and the two checks of the compiler's source
  were run again.
- Declared floats checked and float expressions computed in XMM registers
  (2026-12-23, D183). FFT went from 27 to 15 times SBCL's time. New test
  `float-declarations`, `checked-floats` (wrong declarations) and corpus
  `declared-floats`: overflow inside expressions, mixed formats, evaluation order, closures and
  40 random expressions, bit for bit SBCL's. Of 900 more in two one-off runs
  one differed: SBCL folds `(* d -3 1.0e10)` to a rounded single constant.
  `kernel-stops` failed now and then, before this too: the harness stopped the
  guest at "Unhandled " before the rest was written, and now waits for it.
  Host suites, CLC-QEMU and CLC-SELFHOST pass, `m8-exit` and `kernel-stops` in
  reruns after changes to the tests.
- Arithmetic with more than two arguments nested, `aref`, `char` and `string`
  open-coded for strings and symbols (2026-12-23, D182). Against SBCL, FRPOLY
  with bignums went from 26 to 18 times and BROWSE from 7.6 to 2.8
  (gabriel/REPORT.md). `optimizer-inline-policy` checks the conversion, and
  corpus `open-coded` contagion, overflow, evaluation order, errors, and narrow,
  wide, displaced and filled strings. Host suites, CLC-QEMU and CLC-SELFHOST
  pass.
- `/`, `eql` and `aref` with two subscripts open-coded, `sin` and `cos`
  without rationals (2026-12-23, D181). Against SBCL, FFT went from 89 to 24
  times and PUZZLE from 25 to 5.2 (gabriel/REPORT.md). New corpus
  `open-coded` (its hash of 8,000 float quotients equals SBCL's); the old and
  new `sin` and `cos` gave the same bits for 312,015 arguments, both evaluated
  by SBCL; `image-save-and-boot` checks static root 9, and failed while images
  did not restore it. `m8-exit`'s data disk got 4 KiB clusters, since the
  corpora no longer fitted its root directory. Host suites, CLC-QEMU and
  CLC-SELFHOST pass, `m8-exit` in a rerun after that change.
- Lifting functions that share assigned variables (2026-12-23, D180). Lifting
  off and on in one guest: a counter loop 3.4 and 2.5 ns a step, a tree walk
  that counts 3.6 and 2.6 ns a node, one that pushes 4.0 and 2.9 ns; two
  functions that share two counters got slower, 3.7 and 4.05 ns a step. More
  checks in host test `lambda-lifting`, 19 more forms in corpus `lifting`. Host
  suites, CLC-QEMU and CLC-SELFHOST pass.
- Lambda drifting (2026-12-23, D179). Without and with it in one guest: a
  closure used in one arm of an IF, on the other path 12.6 and 4.6 ns a call; a
  LABELS pair, 27 and 4.7 ns; the paths that use the closure unchanged. Host
  test `lambda-drifting`, more forms in corpus `lifting`. The new test pushed
  one of the four host CLC shards past SBCL's immobile space, so there are now
  five. Host suites, CLC-QEMU and CLC-SELFHOST pass.
- Lambda lifting and closure hoisting (2026-12-23, D178; hoisting was first
  called drifting). Off and on in one
  guest: a loop over a free variable 3.3 and 2.1 ns a step, a loop of four
  steps 29 and 11 ns, a closure over nothing 15 and 7.5 ns, one hoisted from a
  loop 16 and 7.6 ns; the Gabriel benchmarks did not change. New corpus
  `lifting` and host test `lambda-lifting`; `ir-verifies-runtime` now verifies
  the lifted functions too. Host suites, CLC-QEMU and CLC-SELFHOST pass.
- `aref` with one subscript and structure functions open-coded (2026-12-23,
  D177). DJOS's time over SBCL's on the Gabriel benchmarks, before and after:
  TRIANGLE 7.2 and 2.4, TRAVERSE 7.2 and 1.8, FFT 173 and 89, PUZZLE 42 and 25
  (gabriel/REPORT.md). The `inlining` corpus compares with SBCL every kind of
  vector, bad subscripts, included structures, wrong types, evaluation order
  and stores into old objects across collections; `optimizer-inline-policy`
  checks what is open-coded and what stays a call. Host suites, CLC-QEMU and
  CLC-SELFHOST pass.
- Float arithmetic, `aref` with two subscripts and `1+` without generic calls
  (2026-12-23, D176). Gabriel benchmarks on WHPX, before and after: FFT 110.5
  and 13.3 ms, FRPOLY on floats 54.8 and 1.44 ms, PUZZLE 176.5 and 29.0 ms, TAK
  0.414 and 0.255 ms (gabriel/REPORT.md, with SBCL's times). The `inlining`
  corpus compares exact results with SBCL's: signed zeros, denormals, floats
  mixed with integers around 2^24 and 2^53, overflow, every kind of matrix.
  It found an older bug: the function `+` summed from the integer 0, so
  `(funcall #'+ -0.0 -0.0)` was `0.0`. `m8-exit` lost the guest's last lines
  while the corpus printed exact denormals as fractions of hundreds of digits,
  because `listener-session` searched its whole transcript for every character
  and fell behind a guest that powers off. It now looks only at the end, and
  the corpus prints residues. Host suites, CLC-QEMU and CLC-SELFHOST pass.
- Guests claim their memory one at a time (2026-12-22). Two full runs had
  lost guests to QEMU's `WHPX: failed to map GPA range`: guests of
  different test processes could count the same free memory. `start-qemu`
  now looks and launches under a named mutex, not held while a guest waits
  for memory. A QEMU whose serial port waits for a connection claims
  nothing until it has one (measured: 0, then 16 GiB within 50 ms), so
  `start-qemu` makes that connection too (`:serial-port`), under the lock.
  Five 16 GiB guests started at the same moment all ran. New tests
  `guest-start-lock` (CLC) and `guests-claim-memory-before-the-next-starts`
  (CLC-QEMU). All 13 groups then passed in one run without that error.

- ASSOC and MEMBER without keywords as loops (2026-12-22, D173). `assoc`
  of the third of three entries took 77 → 8.3 ns; BOYER and DERIV, whose
  calls pass `:test #'eq`, did not change. The runtime as one unit grew by
  212 KB to 14.97 MB with the same 52,609 relocations. The `inlining`
  corpus matches SBCL on bignums, ratios, both float formats, signed zeros,
  complexes, the fixnum limits, NIL entries and type errors. The host
  suites, the three self-host fixed points and CLC-QEMU passed, except that
  one guest of `sls-listener-checkpoint` ended with QEMU's `WHPX: failed to
  map GPA range` while the host was short of memory; the test then passed
  twice, two copies side by side.

- Open-coded NUMBERP and GET (2026-12-22, D172). On a 2 GiB guest under
  WHPX BOYER took 9.2 → 4.7 ms and `get` of a second property 22.7 → 4.7
  ns; the runtime as one unit grew by 7 KB. The `inlining` corpus matches
  SBCL on every kind of number, 19 other objects, defaults, evaluation
  order, type errors and the property lists of NIL and T. It caught a first
  version that read T's list from a slot T does not have. The host suites,
  the five CLC-QEMU shards (1,224 checks) and the three self-host fixed
  points passed in one run.

- Guests take turns for the host's memory (2026-12-22). The harness starts
  every guest through `start-qemu`, which waits until Windows can commit
  the guest's memory and as much again (at most 8 GiB), and signals QEMU's
  own message if it gives up at once. `guests-wait-for-host-memory` and
  `qemu-start-failures` check both. The host suites, the five CLC-QEMU
  shards (1,224 checks) and the three self-host fixed points, side by side
  on a host with a 93 GiB commit limit, passed in one run of 927 s; 16 GiB
  guests waited 21 times.

- ASSOC and MEMBER with a constant :TEST as loops (2026-12-22, D171). On a
  2 GiB guest under WHPX BOYER took 11.55 → 9.2 ms, `assoc` with `:test
  #'eq` of the third of three entries 78 → 8.7 ns and of an empty list 49 →
  2.3 ns. The runtime as one unit grew by 14 KB to 14.7 MB, with the same
  52,609 relocations. `optimizer-inline-policy` checks which calls stay
  calls; the `inlining` corpus matches SBCL on argument order, dotted lists,
  bad entries, and lexical functions beside quoted names. The host suites
  and all three self-host fixed points passed. `image-disk-on-target`
  failed beside the other shards and passed alone: its first guest never
  wrote the disk. Several 16 GiB guests at once exceed the host's commit
  limit, and QEMU then exits at once with an error the harness discards.

- Open-coded ATOM, ENDP and LIST, and a faster EQUAL (2026-12-22, D170).
  On a 2 GiB guest under WHPX DERIV took 1.62 → 1.09 ms and BOYER 13.2 →
  11.6 ms; a three-element `list` 10 → 5 ns, `equal` of a symbol and a
  cons 90 → 5.7 ns and of two short lists 119 → 20 ns. The `inlining`
  corpus matches SBCL on ENDP's errors, evaluation order, calls of 63 to
  65 arguments, 300,000 rounds of lists across collections and EQUAL on
  every pair of 34 objects. All three self-host fixed points passed. The
  first version overflowed COFF's relocation count in the single-unit
  runtime (71,883); with one trap jump per unit it has 52,609.
  `ir-verifies-runtime` then filled SBCL's 60 MB immobile space with
  labels, so it now uninterns them after each batch of units.
  `genesis-disk-image` missed its time limits with 13 test groups at once
  and passed alone (41 checks).

- Integer FORMAT parameters (2026-12-21). `~V,V,'0R` consumed the value
  before the field width, so CL-JSON printed an em dash as 8,211 zeros
  followed by `4` instead of `2014`. Resolving the parameters first also
  fixes remaining-argument counts (`~#D`). All 110 `conformance` forms
  matched SBCL. On an isolated listener disk, the same uncached Google
  request with the full persona shrank from 424,066 to 37,338 characters
  and the decoded system instructions matched the original. With the
  chatbot's optional greeting profile the request was 629 characters.

- INLINE and NOTINLINE (2026-12-20). `optimizer-inline-policy`,
  `inline-declarations` and `native-compile-file` checked lexical
  shadowing, compiler macros, primitives, compile-time `proclaim`,
  recursion, SETF names and replacement definitions. CLC copies small
  converted bodies from local bindings and earlier definitions in the
  same unit; nested closures, jump scopes and bodies over 512 nodes
  fall back to calls. All 1,577 host checks and all three self-host
  fixed points passed, including a serial rerun of the compiler build.
  The only remaining QEMU failure, `quicklisp-volume`, also reproduced
  on unmodified 214d0a4 (22 cached FASLs became 44 on the second boot).

- ROOM (2026-12-20). On two CPUs `room-report` checked that the
  per-generation byte totals equal the sum over heap types, counted a
  1 MiB octet vector, exercised all three detail levels and found zero
  heap verification errors afterward. The census uses the collector's
  object sizing under world stop and subtracts active thread-region
  tails. Formatting runs after resumption. All 1,567 host checks, 60
  guest checks (including kernel probes and image restore) and 98
  compiler, runtime and disk fixed-point checks passed.

- Functional traversals (2026-12-20). Host and target folds, bundle and
  initrd writers, array literal reconstruction, printing, page accounting
  and file and network size calculations passed 144 guest checks across
  `named-let`, `corpora`, `native-compile-file`, `mapped-files`, `ntfs-volume`,
  `elf-program`, `udp-dhcp-dns` and `image-save-and-boot`. The array corpus
  covers rank zero, an empty dimension and nested rows.

- Functional pathname matching (2026-12-20). `glob-match` and
  `directory-match` share a greedy search that copies captures only on
  success. `pathname-captures` checked nested and empty captures, case
  folding and a 10,000-character miss. All 22 `corpora` checks passed.

- File commits and warm linking (2026-12-20). `concurrent-file-commits`
  produced one winner. `fat32-volume` rejected stale flush and close in
  memory and through a differently cased FAT name without losing the newer
  contents. `failed-links` preserved the allocation cursors and unit table
  across 18 rejections, including REL32 overflow and insufficient space for
  the saved object or table growth, then checked a successful relocation.
  Passed 1,567 host checks, 165 targeted guest checks including image
  restore, and both self-host fixed points (93 runtime and 3 compiler checks).

- Checked integer bounds (D148, 2026-12-20). Compared with the checked
  compiler before specialization, summed COFF `.text` sizes for genesis
  and all warm runtime modules fell from 15,698,368 to 15,204,336 bytes
  (3.15%). The octet blend unit went from 2,184 to 1,400 bytes, a fixnum
  comparison from 1,608 to 1,288 and an octet read plus one from 1,672
  to 1,352. These are section sizes including unit setup, not timings.
  `optimizer-integer-bounds` checked generated branches and object size;
  `checked-integers` and `integer-specialization` passed 9 guest checks
  including failed boxed assignment, unused assertions, secondary values,
  overflow at both limits, mixed arithmetic and index errors. All 1,567
  host checks passed. `corpora`, `genesis-disk-fixed-point` and
  `runtime-build-fixed-point` passed 22, 3 and 93 checks respectively.

- Test discovery, LAP boundaries and binding parity (2026-12-20).
  From the original working directory, a second pair of DJOS/LAP clones
  passed `--no-qemu` and `CLC-QEMU/BINARY-FILE-RANGES` with explicit
  `DJOS_QEMU` and `DJOS_FIRMWARE`. After each of the evacuation and
  world-stop extractions the serial, console and image-search EFI bytes
  matched their baselines. `assembler-matches-lap-for-the-kernel` passed
  3 checks, `binding-parity` 9, `named-let` 10, `corpora` 22 and
  `runtime-build-fixed-point` 93. Rebuilt both local genesis disk pairs.

- Mounted binary input (2026-12-20). `binary-file-ranges` passed 5 checks
  including a cross-window read, rewind, EOF, seeking past end and append
  commits. The prefix probe read 49 rather than 2,065 sectors. Sampled
  heap growth after a major GC was 411,312 bytes for the prefix and
  8,877,920 for buffered append (not peak measurements). `fat32-volume`,
  `lfs-volume` and `ntfs-volume` passed 29, 21 and 24 checks.

- Hash lookups and parked waits (2026-12-20). Four workers each summed
  512 EQ lookups 20 times to 2,616,320 in all 16 configurations. On four
  CPUs the shared fixnum run without forced GC took 7–12 kernel locks
  rather than 40,978. Eight future readers sampled blocked on one and
  four CPUs; wake time varied. `hash-tables-smp`, `futures-smp`,
  `parked-waiters`, `driver-failures`, `blocking-waits`, `sb-thread`
  and the interrupt tests passed, including a notification between the
  counter sample and sleep and recovery without an owner notification.

- Poll deadlines, link preflight, disk discovery and unwind layout
  (2026-12-20). `threads-and-signals` passed with both poll calls checking
  unreadable, invalid and zero deadlines. Nine failed links left code and
  DMA cursors and unit count unchanged; `boot-link`, `image-save-and-boot`,
  `disk-discovery` and `fat32-volume` passed. Sharing exit offsets and
  tagged kinds preserved the runtime COFF bundle byte for byte (SHA-256
  `DE388601AF0D4A569CD48C0448163BBF9D2B8467C2E1C8BC116A436FF0E378C2`);
  `layouts`, `continuations`, `thread-interrupts` and `genesis-disk-listener`
  passed 21, 15, 7 and 81 checks.

- File commits and EQUALP keys (2026-12-20). `fat32-volume` passed
  29 checks including aborted creation/replacement, explicit flush,
  untouched close and empty supersede in memory and on FAT32.
  `equalp-vector-keys` passed both lookup directions across growth and
  major GC; `hash-tables-smp` passed both checks.

- Parallel futures (2026-12-20, D147). `futures` and `futures-smp`
  passed six checks each. Four workers entered before any touch, three
  more jobs waited and drained, nested touches completed and six readers
  shared one result across major GC. Covered interrupted evaluation,
  worker failure and interpreted forms. `threads-smp`, `thread-interrupts-smp`,
  `amb`, `image-save-and-boot` and all 93 comparisons in
  `runtime-build-fixed-point` passed.

- Deferred futures (2026-12-20). QEMU `futures` passed five checks:
  lazy execution, repeated multiple values, condition identity, zero
  values and recursive touch rejection.

- McCarthy's `amb` (2026-12-20). Five QEMU checks covered depth-first
  enumeration including NIL, scoped and thread-local choices, retry after
  major GC, interpreted search and exhaustion. `genesis-disk-listener`
  passed 81 checks, including retry across prompts: `(list :amb (+ 40
  (amb 1 2)))` produced `(:AMB 41)` then `(:AMB 42)` after `(amb)`.
  `eval-arguments` now preserves partial argument lists across retries.
  `continuations`, `threads` and `corpora` passed 15, 11 and 22 checks.

- Stack-copy continuations (2026-12-20, D146). QEMU `continuations`
  passed 15 checks: repeated invocation across major GC, zero and multiple
  values, nested specials, sibling and shared winds, cleanup and entry
  overrides, mutex re-entry, interrupt masks, interpreted calls and
  thread and kernel-lock restrictions. Stack, thread, interrupt and
  listener regressions passed, including 32 listener checkpoint checks.
  `corpora` passed 22 checks in a fresh SBCL after a Windows host GC
  failure in a combined run. `runtime-build-fixed-point` passed all 93
  comparisons.

- Debugger frame transfers (2026-12-20, D81). `genesis-disk-listener`
  passed 78 checks. Returning 35 to the caller produced 42; restarting
  a closure retained its capture and argument. A forced two-value return
  ran cleanup once, restored the outer special binding and preserved
  the caller's interrupt mask until `without-interrupts` ended. An unmapped
  frame was rejected. `corpora`, stack, interrupt, IR and assembler checks
  passed, as did all 93 comparisons in `runtime-build-fixed-point`.

- Debugger layout (2026-12-20). `genesis-disk-listener` passed 73 checks
  in QEMU, including nested condition headers, aligned restart reports,
  grouped help and the selected frame marker. Empty locals are omitted
  in the backtrace but explicit in `:v`.

- Runtime object stores (2026-12-20). 72 calls on 68 lines now use
  `(setf (%object-ref ...) ...)`. The simple setter expands directly to
  `%object-set` even in the bootstrap layer. `kernel-probes` and `corpora`
  passed 36 checks; `runtime-build-fixed-point` passed all 93 byte comparisons.

- `(setf %object-ref)` (2026-12-20) delegates to `%object-set`.
  `kernel-probes` passed 14 checks in QEMU, including the returned value
  and an independent `svref` read of the updated slot.

- Gray input streams (2026-12-20). `STREAMP` recognizes Gray streams
  while native slot access stays restricted to DJOS streams. Offline
  `quicklisp-genesis-disk` passed 27 checks including byte ranges, EOF,
  character pushback and output. On a disposable disk, Dexador's
  `convert-body` wrapped two HTTP chunks in a keep-alive stream and
  decoded `AéB` with the UTF-8 bytes of `é` split across chunks. The
  next read returned EOF and the connection callback ran exactly once.

- Quicklisp cache isolation (2026-12-20). Loading the old `0` cache's
  CL-JSON encoder on a disposable volume reproduced the missing `DATUM`
  slot; forcing an ASDF rebuild restored both inherited slots. Replacing
  the fallible boot-directory length scan with CRCs of the linked objects
  gave the same `units-` directory on two boots, both encoding nested
  payloads correctly. Offline `quicklisp-genesis-disk` passed 25 checks,
  including key stability after loading a user system.

- Condition inheritance across builds (2026-12-20). `DEFINE-CONDITION`
  now saves slot specifications at load time for parents absent from the
  compiler's table. Previously even a fresh listener subclass of `TYPE-ERROR`
  lacked `DATUM`. `native-compile-file` passed 12 checks including a subclass
  with its own reader and a default `:expected-type`. On a disposable disk,
  CL-JSON encoded both a flat alist and nested `contents`/`parts` arrays as
  JSON offline, exercising its `UNENCODABLE-VALUE-ERROR` recovery path.

- `SB-CONCURRENCY` mailboxes (2026-12-20). The warm module provides
  `:sb-concurrency` at boot. CLC-QEMU `sb-thread` compiled and loaded a
  client requiring it on two CPUs, checking FIFO order, partial and full
  drains, NIL versus absence, timeout and cross-thread wakeup. The rebuilt
  Quicklisp listener accepted `(require :sb-concurrency)` and returned
  `:DELIVERED`, `T` for a message round trip. Only the mailbox API is provided.

- `SB-EXT` UTF-8 conversions (2026-12-20). `genesis-disk-listener` passed
  55 checks, including sliced input, a supplementary character, a truncated
  sequence, null termination and the listener's empty `POSIX-ENVIRON`.
  On a disposable data disk, `chatbot` compiled `inbox-polling` and its
  quoted-printable and Base64 decoders both returned U+00E9. Loading stopped
  later at `(require :sb-concurrency)` in `mcp`.

- Re-exported `CL:NIL` (2026-12-20). Package lookup now returns the matching
  bucket cell, distinguishing NIL from a miss even outside COMMON-LISP. The
  symbols corpus matched SBCL for re-export, inheritance, shadowing import
  and uninterning. The offline `quicklisp-genesis-disk` passed 24 checks:
  a package using C2CL read `NIL`, then Closer MOP recompiled and reloaded
  without conflict and `find-symbol` returned `NIL, :INHERITED`.

- Flexi Streams external formats (2026-12-20). `quicklisp-genesis-disk`
  passed 23 offline checks, including Latin-1 round trips and bounded list
  input. On a six-CPU guest with a disposable data volume, Quicklisp loaded
  `embeddings`; Drakma's header format was `:ISO-8859-1` and its URL encoder
  returned `%E9` for U+00E9. No HTTP request was made.

- Quicklisp local projects (2026-12-20). `quicklisp-genesis-disk` passed
  21 offline checks, including a read-only reboot that quickloaded `my-local`.
  A dirty FAT32 copy reproduced the stale `/quicklisp/local-projects/` path.
  With the rebuilt listener, Quicklisp found 19 projects under
  `/data/quicklisp/local-projects/` and loaded `trivial-gray-streams` without
  writing to the volume.

- Empty destructuring patterns (2026-12-20). `native-compile-file` and the
  forms corpus passed 13 checks, including `(() &body body)` in compiled and
  loaded macros and rejection of nonempty options. Recompiling Serapeum's
  `level0/static-let` on a disposable volume produced no expansion errors;
  `make-type-declaration` returned `(TYPE INTEGER FOO)`.

- Global symbol macros in FASLs (2026-12-19). `native-compile-file` and the
  objects corpus passed 12 checks. After removing the compile-time entries,
  loading the unit restored both a NIL expansion and an assignable place.
  Recompiled `serapeum/defining-types` on a disposable volume, then quickloaded
  it on a fresh boot: `macroexpand-1` of `serapeum/unlocked:%union` returned
  `NIL, T` and `defconstructor` produced a working `agroup` structure.

- Compiler macro exits and optimization policy (2026-12-19). The environment
  corpus and offline Quicklisp listener passed 21 checks. On a six-CPU guest,
  ASDF loaded Serapeum's `level0/functions`; the compiler macro for `(fnil f)`
  returned `(PROGN F)` and `SPACE` defaulted to 1. Nested declarations gave
  `SPACE` 3 inside and 0 outside. Loading `completions` progressed to a
  separate `%UNION` error in Serapeum's `level1/sequences`.

- Macro-generated block exits (2026-12-19). `tail-calls-dispatch` matched
  SBCL, including interpreted global and local macros introducing named exits
  and 300,000-deep tail calls. On a disposable data volume the old Serapeum
  FASL reproduced the missing `CLAUSE` catch. After forcing just
  `serapeum/control-flow` through ASDF, a fresh boot quickloaded it normally
  and `string-case` selected the second of two keys.

- Unicode names and Trivia (2026-12-19). `native-compile-file` and
  `quicklisp-genesis-disk` passed 35 checks, including interned and uninterned
  names beginning with U+039B, a wide package name, and nested declarations.
  The raw constant builder now constructs wide names like other wide strings.
  On a six-CPU listener `ql:quickload` loaded `trivia.level2` and a macro in
  a natively compiled file retrieved `:TEST` from a local `optimizer` declaration.
  The `trivial-cltl2` port handles free `:declare` information in CLC environments,
  not interpreter environments or the full CLtL2 environment API.

- Structure literals and debugger printing (2026-12-19). `native-compile-file`
  and `genesis-disk-listener` passed 61 checks, including shared and circular
  references through `make-load-form` and mandatory breaks in a condition.
  On a six-CPU listener, Quicklisp loaded `lisp-namespace`, a new namespace
  returned `:BLUE` for `SKY`, and the built-in namespace's `NAME` slot was
  `eq` to the symbol `NAMESPACE`. Its custom printer adds the quotes; debugger
  reports now honor its line breaks and show one slot per line.

- Gray character output (2026-12-19). On a six-CPU listener with a disposable
  data disk, `ql:quickload` loaded `com.inuoe.jzon` 1.1.4. Parsing and
  stringifying `[true,42,"hi"]` and writing the vector into a one-character
  adjustable string produced identical JSON. Offline `quicklisp-genesis-disk`
  and `asdf-load-system` passed 28 checks, including fallback and specialized
  `stream-write-string` methods with substring bounds.

- Debugger call display (2026-12-19). CLC-QEMU `genesis-disk-listener`
  (52 checks) printed `(f1 "test")`, `(f2 5)` with `DELTA=7`, a closure
  with `COUNTER=42`, and `(deep 0)` on overflow. `:v` retained `X=5`.

- UIOP directory probes (2026-12-19). `PROBE-FILE*` now uses `PROBE-FILE`
  instead of requiring a file write date on DJOS. CLC-QEMU `asdf-load-system`
  (10 checks) found `/data/.config/googleapis/` through `XDG-CONFIG-PATHNAME`
  and returned NIL for a missing directory.

- Release media (2026-12-19). `build.lisp --end-toplevel-options --release`
  builds fresh boot disks in `build/release/`. Synthetic `.config/googleapis/`
  files at two depths were absent from the Quicklisp file list and manifest;
  `googleapis-other` remained. The local release ZIP contained only the two
  boot images, fresh store, three launchers and README.
- File errors and debugger bindings (2026-12-19). `genesis-disk-listener`
  reported the missing pathname for OPEN and DELETE-FILE, and showed
  arguments, a lexical local and an updated boxed capture (50 checks).
  Assembler parity, native compilation and the self-host compiler fixed
  point also passed with the `DBG1` frame records.

- ASDF and Quicklisp loading (2026-12-19). Indexed FAT32 directory snapshots
  under the volume lock, immediate Quicklisp directory listings, one LOAD
  probe, bulk octet copies and COFF symbol-index resolution. On QEMU/WHPX,
  two local systems of ten files with 30 functions each on fresh FAT32:
  ASDF/Quicklisp first compile 4736/2656 to 3734/1528 million TSC ticks,
  cached after reboot 546/680 to 96/82 (single runs); already loaded
  251/388 to 40/49 per call (median of six batches of five). Both systems
  returned 47 and `gc-verify` zero. FAT32, ASDF, native compilation,
  image restore, corpora and online Quicklisp passed 125 checks.

- UIOP configuration directories (2026-12-19). DJOS defaults
  `xdg-config-dirs` to a list containing `xdg-config-home` instead of
  `/etc/xdg/`. All 10 `asdf-load-system` checks passed, including the
  singleton pathname lists for `/data/.config/` and its `app/` subdirectory.

- Data disk home directory (2026-12-19). `user-homedir-pathname` returns
  `#P"/data/"`. `genesis-disk-listener` read `HELLO.TXT` relative to home
  and `asdf-load-system` found native FASLs under `/data/.cache/` with
  default output translations. All 55 checks passed.

- Google and local SERIES 2.2.11 (2026-12-19). `DEFSTRUCT` now resolves
  named printers when printing and keeps inherited accessors shared, so
  `PRINT-SERIES` can be defined later and `ALTER-FN` accepts sibling
  structures. Added UTF-8 `FLEXI-STREAMS:OCTETS-TO-STRING`. All 44
  `corpora` and online `quicklisp-genesis-disk` checks passed. On a copy
  of the data disk with the local `PROMISE` package (not the dist's
  `ORG.SHIRAKUMO.PROMISE`), Google compiled and loaded, then loaded again
  offline. Header lookup returned `"application/json"` and a scanned
  series printed as `#Z(1 2 3)`.

- Quicklisp STR (2026-12-19). Added `Vt`, `Next-Line`, `NO-BREAK_SPACE`
  and `IDEOGRAPHIC_SPACE` to the runtime character name table. All 22
  `corpora` checks and 20 online `quicklisp-genesis-disk` checks passed:
  the reader and `char-name` agree with SBCL and the unmodified CL-STR
  20261129 release trimmed all four whitespace characters around `"A"`.

- CL-JSON then local JSONX (2026-12-19). Seeding Quicklisp now indexes
  the entire local-projects directory, not only the ports in the boot
  manifest. JSONX's load-time round trip requires object members in input
  order. Hash entries now link insertion order separately from bucket
  chains, so updates, growth and address rehashing preserve snapshot order.
  QEMU loaded both systems in sequence on a copy of the data disk, first
  compiling and then reusing cached FASLs after reboot. The nested JSON
  round trip was byte-identical. All 44 checks passed across
  `hash-table-insertion-order`, `hash-tables-smp`, `hash-table-literal`,
  `corpora`, offline `quicklisp-genesis-disk` and `genesis-disk-fixed-point`.

- Quicklisp CL-CHANGE-CASE 1.1.0 (2026-12-19). UIOP 3.2.1 had no DJOS
  initializer for `*unspecific-pathname-type*`, so its docstring became the
  extension of `version`. Select NIL on DJOS. All nine `asdf-load-system`
  checks passed, including `:version (:read-file-line "version")`. The
  unmodified Quicklisp release loaded on QEMU and converted `helloWorld`
  to `hello_world` and `hello-world` to `helloWorld`.

- Quicklisp CLOSER-MOP (2026-12-19). In the 20261129 release no reader
  conditional selects a MOP package for DJOS, leaving `DIRECT-SLOT-DEFINITION`
  in the package position of `:import-from`. The local project re-exports
  DJOS's native SB-MOP symbols and adds Closer's helpers and C2CL packages.
  All 13 offline `quicklisp-genesis-disk` checks passed. A second boot without
  a NIC loaded the cached FASL, inspected the `PAYLOAD` slot and returned 42
  through both generic dispatch and the computed effective method.

- Quicklisp CL-UNICODE 20241012 (2026-12-19). The Flexi Streams override
  now exports `octet` and decodes UTF-8 input with LF line endings. Enable
  compiler macros for CL-UNICODE's ASDF compilation so PPCRE builds constant
  scanners once at load time rather than for every field. Resolve `:up`
  during physical lookup (`build/../methods.lisp`), and pack byte strings
  and interned symbols alongside integers in CLC's large literal trees.
  On a fresh FAT32 volume after SERIES, `quicklisp-genesis-disk` built the
  tables on target and returned `(:UNICODE "Lu" "GREEK SMALL LETTER LAMDA")`
  for the category of A and name of U+03BB. All 42 checks passed across
  that test (including malformed UTF-8), `packed-integer-tree`, `corpora`
  and `genesis-disk-fixed-point`.

- Quicklisp SERIES 2.2.11 (2026-12-19). After ASDF loads `series/s-package`,
  import `djos-let:compiler-let` before reading `s-code`. SERIES relies on
  `nsubst` modifying its optimizer fragments even when it discards the return
  value. The unmodified Quicklisp release now loads on the default 16 GiB
  guest and `(series:collect-sum (series:scan '(1 2 3)))` returns 6.
  `quicklisp-genesis-disk` (online, FAT32) and `corpora` passed 35 checks.
  A 4 GiB probe exhausted the heap assembling `s-code` before the `nsubst` fix.

- `compiler-let` (2026-12-19). Nested macro expansions saw parallel dynamic
  bindings while compiled code saw the runtime value. `eval` bound and
  restored the special, and native `compile-file` expanded a macro in a
  top-level `compiler-let` without leaving the variable bound. 24 checks
  passed across `compiler-let`, `named-let`, `native-compile-file`,
  `compiler-source-is-portable` and `genesis-disk-fixed-point`.

- Lisp source conventions (2026-12-19). All 212 DJOS and 25 LAP `.lisp` and
  `.asd` files start with the Lisp modeline, select a package within 20 lines
  and use LF. Both corpus readers consume the package declaration without
  numbering it as a test. The host suites including LAP passed 2,051 checks;
  `corpora`, `cffi-cages` and `m8-exit` passed 54 guest checks.

- LAP layout reuse (2026-12-19). LAP keeps fixed bytes on normalized entries and
  patches resolved direct branches per site, retrying selection when they outgrow
  their displacement. The 89-unit runtime build made 3,430,670 `build-instruction`
  calls instead of 8,336,884. LAP passed 491 checks including cascading widening.
  Single fresh SBCL runs with the same revised CLC, elapsed seconds and decimal GB
  allocated before → after; all length-prefixed COFF streams byte-identical:
  runtime 12.324 → 8.314 s (7.90 → 5.52 GB), 21 corpora 1.627 → 1.042 s
  (1.08 → 0.67 GB), 62 Quicklisp units 8.429 → 6.039 s (4.85 → 3.32 GB),
  string literals 1.249 → 1.024 s (0.67 → 0.51 GB). These are whole host
  compilation times, not assembler-only timings. All 208 focused CLC checks
  passed, including kernel and runtime byte comparisons, native compilation,
  `genesis-disk-fixed-point` and `runtime-build-fixed-point`.

- CLC allocation and literal lookup (2026-12-19). Indexed literal labels, reused
  private instruction spines and immutable IR leaves, and streamed COFF symbols.
  With LAP unchanged, single fresh SBCL builds of runtime, corpora and Quicklisp
  allocated 8.25 → 7.90, 1.13 → 1.08 and 5.05 → 4.85 decimal GB respectively;
  elapsed times were close to baseline. A vector of 6,000 distinct strings and
  6,000 equal copies compiled in 1.607 → 1.249 s. All four object streams
  matched the pre-change bytes with the gensym counter reset per workload.

- Sequence scans and FIFO appends (2026-12-19). CLC-QEMU `corpora` (against SBCL),
  `completion-ports`, `driver-failures`, `tcp-connections`, `tcp-server` and `network-threads`
  passed 72 checks. Forward searches no longer copy their input; editing consumes ordered
  match indices once. List writes advance a cursor. Vector `subseq` copies directly, and TCP
  receive chunks and pending I/O requests use tail pointers under their existing locks.
  Single-run microbenchmarks in a 2 GiB WHPX guest, guest TSC ticks before → after, with
  a full GC before each timed section:
  - 65,536 octets all equal to 7: 64 pairs of `(position 7 v)` and `(some #'plusp v)`
    followed by `(find 7 v)`, 2,086,615,140 → 154,640 (four collections → zero).
    `(count 7 v)` took 16,803,000 → 2,225,020; `(length (subseq v 1 65535))`
    took 80,996,360 → 537,520.
  - 4,096 ones in a list: removing the first 4,000 and taking the length took
    229,216,540 → 277,840; filling with 42 and reading the last cell took 119,286,460 → 110,540.
  - With a completion port's first operation waiting on a mutex, issuing 2,048 more requests
    took 42,661,360 → 3,282,560 (one collection → zero). All 2,048 ran after release;
    `gc-verify` returned zero on both boots.
- Concurrent CFFI leases (D140, D141, 2026-12-18). On two CPUs, `cffi-cages`
  and `linux-library-cages` passed a two-caller barrier inside one DSO with
  distinct live stack addresses, string arguments and results. The freestanding
  stack's bottom byte was mapped and the byte below it was not. Alpine OpenSSL
  returned distinct `ERR_get_state` pointers for simultaneous leases and the
  original pointer within a lease. Both fixtures recovered their frames after
  close. Together with `glibc-library-cage`, `threads-and-signals`,
  `process-lifetime` and `ir-verifies-runtime`: 65 checks passed, none skipped.

- Printer identity lifetime and CFFI transfer ranges (2026-12-18). CLC-QEMU
  `printer-identity-lifetime` assigned 2,000 temporary identities on a worker,
  collected the unreferenced test object, retained a live object's number across
  full GC and printed independent cycle labels for `~A` and `~S`. `cffi-cages`
  passed 13 checks on two CPUs, including cancellation of an older transfer,
  reuse of its pages while a newer buffer remained intact, refusal to close
  with live buffers, fault recycling and zero net frames left allocated.
  `run-tests.lisp --selfhost` passed 2,639 checks, including both compiler
  stages and the runtime, initrd and disk fixed points. Separate `ipv6-network`,
  `linux-library-cages` and `hypervisor-agnostic` runs passed 24 checks.

- Predicate names, unit updates and heap validation (2026-12-18). DJOS
  predicates use `?`, including generated structure predicates; CL and
  library interfaces retain their required names. Replaced 32 unit increments
  and 7 decrements with `incf` and `decf`. Ordinary test guests now get
  768 MiB, QEMU launchers 2560 MiB, and the compiler fixed point 3328 MiB
  on `pc` to keep RAM below 4 GiB. Both builds read LF-normalized runtime
  sources, and the stack-restore check accounts for the RBP-relative base.
  `run-tests.lisp --selfhost` passed all 2634 checks (1558 host, 981 QEMU,
  95 self-host). The runtime, initrd and disk reproduced exactly, and the
  host and both target compiler builds produced identical FASLs.

- Structure accessors (2026-12-18). Audited 146 DJOS structures including
  `define-node` expansions: 489 read-only slots and 443 writable slots.
  Accessors use `type/slot`, writes use `setf`, and the standard CL readers
  retain their names. The corpora, virtio ping, TCP, completion ports and
  disk fixed point passed. `stack-exhausted`, `ntfs-volume` and
  `single-level-store` exhausted the 512 MiB guest heap and passed all 40
  checks at 768 MiB. The host stack-restore expectation still omits RBP;
  the runtime fixed point differed in keystate, ps2-keyboard, hv-util and
  hypervisor, and the genesis compiler fixed point exhausted the guest heap.

- Hash-table literals (2026-12-17). CLC allocates a load-time cell per table
  and inserts its entries on the target. `hash-table-literal` checked shared
  and self references, nesting, an empty EQ table and EQUALP lookup. Together
  with `packed-integer-tree` and `ir-verifies-runtime`, 24 checks passed.
  Native `compile-file` on a quoted list containing a `#.` EQUAL table failed
  before the fix and returned 42 on lookup after loading the rebuilt FASL.
  On a copy of the Quicklisp volume, `fast-http` and then `dexador` loaded
  across two boots of the rebuilt listener.

- Long-form `defsetf` (2026-12-17). Recognize the documentation string before collecting declarations. UIOP's `getenv` no longer evaluates `declare` as a function during `build.lisp`. Both genesis disks built, and `check-test-file` on `environment` matched SBCL with the documented setter used by `setf` and `incf`.

- Nested pseudo-atomic delivery (2026-12-15, D135): CLC-QEMU
  `pseudo-atomic-interrupts` woke a sleeper, threw out of a non-cooperating
  loop, ran 100 handlers during consing with a full GC and zero verification
  errors, and deferred a self-post through nested kernel locks. `interrupt-state`,
  `thread-interrupts`, `thread-interrupts-smp`, `kernel-lock-sections`,
  `threads-smp`, `page-faults` and `asdf-load-system` passed. The larger
  image exposed a large-allocation reserve measured from the vector half's
  start instead of its end; after correction `heap-exhausted` and
  `image-save-and-boot` passed, including a second save and restore.

- Larger Lisp control stacks (2026-12-15): 16 MiB for thread 0 by default and
  4 MiB for workers, retaining the 2 MiB guard and existing overflow reserves.
  CLC-QEMU `stack-guards`, `stack-exhausted`, `threads-smp` and
  `thread-interrupts-smp` passed. The APPLY overflow probe now sizes its
  argument list from the actual stack bounds.

- Thread interrupt hardening, D39/D135/D136 (2026-12-15). `interrupt-state` preserves
  XMM0 through an interrupt and a full GC, restores PROGV and mask state across a
  queued THROW, honors a cleanup exit and defers a callback through output unlock.
  `thread-interrupts`, `thread-interrupts-smp`, `threads`, `threads-smp`, `hash-tables-smp`
  and `weak-pointers` passed. The latter compiled the trivial-garbage override and
  checked live NIL, young and old referents, cancellation and callbacks that collect
  or signal. `ring3-state-preserved`, `stack-exhausted`, `kernel-lock-sections`,
  `image-save-and-boot` (two restores), `asdf-load-system` and `corpora` passed.
  The image header retains 16 serialized roots and the writer reserves its buffer
  once. A COM1 listener boot of the rebuilt disk loaded Alexandria and Bordeaux-Threads:
  BT2 create/join returned `:THREAD-OK` and `with-timeout` stopped a busy loop.
  Reading a list starting with `.known-threads.` now pushes back only the lookahead
  rather than backing up over the opening parenthesis (corpus `forms`).

- Asynchronous thread interrupts, D135 (2026-12-15). CLC-QEMU `thread-interrupts` (7 checks:
  sleep, condition wait, order, a finished thread, a consing loop, mask, `destroy-thread`),
  `thread-interrupts-smp` (-smp 4, 900 interrupts with consing handlers, `gc-verify`), and `threads`,
  `threads-smp`, `kernel-lock-sections`, `stack-guards`, `stack-exhausted`, `ring3-thread` and
  `hash-tables-smp` still pass. The first design pushed the interrupted RIP at RSP-8 and failed with
  #GP in `iretq` whenever RSP was 16-aligned (it overwrote the frame's SS slot); the RIP now goes
  through the thread block's `interrupt-rip`.
- Quicklisp dist on the boot disk (2026-12-14). `quicklisp-genesis-files` bundles
  the beta dist's index files under `quicklisp/dists/quicklisp/`; the listener's boot hook
  (`boot-setup`) homes Quicklisp on `/data/` and seeds the dist from `/boot-volume/`. Booted
  with a fresh data disk, offline: `ql:*quicklisp-home*` = `/data/quicklisp/`, `ql-dist:version`
  "2026-11-29", 6401 provided systems, `find-system "alexandria"` found.
- Bignum shifts and full-width syscall results (2026-12-14). `corpora`
  matched SBCL for fixnum promotion and demotion, signed shifts across
  30-bit digit boundaries (one value, not FLOOR's two), multiword division
  and hexadecimal round trips. A negative bignum survived a major GC.
  `elf-program` sought to INT64_MAX, got -EOVERFLOW without moving the
  position, then sought back by a negative bignum. Together with
  `threads-and-signals`, `tcc-program`, `system-call-cost` and
  `runtime-build-fixed-point`, all 107 checks passed.

- CLC LAP macros (2026-12-14). Generated code and runtime routines share
  pseudo-atomic and card-mark macros, a unit-local flags operand and LAP
  constants. The 119 host-built runtime, corpus and Quicklisp objects were
  byte-identical before and after. CLC passed 320 checks; `native-compile-file`
  (including two stores to the same cons), `genesis-disk-fixed-point` and
  `runtime-build-fixed-point` passed all 66 checks.

- D131, named advice (2026-12-14). CLC, `named-advice`, `advice-tail-calls`,
  `corpora` and `genesis-disk-listener` passed 408 checks. The entry hook
  observed a constant frame address across a million mutually recursive
  calls and through stacked tail-forwarding around hooks on generic and
  interpreted functions. The listener retained advice across a native FASL
  reload. `genesis-disk-fixed-point` and `runtime-build-fixed-point` passed
  all 60 checks, including the new `advice` module.
- Compiler and runtime naming and documentation (2026-12-14). The host reader
  found documentation on every compiler definition checked. All 51 kernel
  constants and 28 embedded restricted functions have docstrings; compiling
  the latter with and without their documentation produced identical LAP
  and stack bounds. After renaming ordinary helpers, variables and constants,
  475 checks passed across CLC, kernel probes, corpora, the genesis listener,
  TCP, LFS, NTFS, BusyBox and the NT bridge.
- CLC source layout (2026-12-14). Both ASDF systems load their Lisp
  components from `clc/`. The host CLC suite passed 320 checks, and
  `compiler-source-text` produced the same `/src/compiler.lisp` bytes
  before and after the move, including LAP's templates and target adapter.
- D129, restricted compilation (2026-12-13). `restricted-stack` accepts
  112 bytes and rejects 111 for a nested call with a live operand.
  `restricted-effects` rejects forbidden effects and unchecked calls.
  `restricted-entry` returned 42 in QEMU without the runtime, and
  `native-compile-file` compiled and assembled a 104-byte-bound unit on DJOS.
  `genesis-disk-fixed-point` passed all three checks: the host, stage 1
  and stage 2 compiler FASLs were byte-identical.
- D126, compiler fixed point (2026-12-13). The host reader and compile-time
  `IN-PACKAGE` now use the same package mapping, so `DEFSTRUCT` interns
  LAP's generated names in the package that references them. The host,
  stage 1 and stage 2 produced identical 5,188,522-byte compiler FASLs.
  `--lap --selfhost` passed 838 host, 1,001 QEMU, 61 self-host (including
  the runtime and disk fixed points) and 453 LAP checks.

- D126, LAP on the host and target (2026-12-13). The runtime COFF stream
  went from 22,893,598 to 22,893,486 bytes; only two units differed, with
  short jumps in place of near jumps. Reusing layout-independent encodings
  in LAP gave the same bytes as uncached LAP. `native-compile-file` now also
  assembles EVEX `vaddps` without executing it and compiles and runs inline
  `bswap` on DJOS. `assembler-relocations` rejects a SECREL32 record.

- The runtime's byte helpers in one file, and Linux's numbers named (2026-12-12).
  - `clc-runtime/bytes.lisp` (the first warm module) holds the little- and big-endian readers and
    writers that fat, lfs, ntfs, security, net, netvsc and system each had their own copies of;
    processes.lisp's `%le` became `u16`/`little-endian-u32`/`u64`.
  - processes.lisp names Linux's system call numbers, errnos, flags, ioctls, signals and ELF
    constants. `constant-case`, `case`'s expansion with each key spliced in unquoted, dispatches
    on them: CLC turns a reference to a numeric constant into the constant node a literal makes.
    The function code is the same, but two errno returns now negate a constant like every other
    in the file.
  - Tests:
    - the Linux-program tests (ELF, dynamic, glibc, Go, signals, shell, job control, shared
      pages, busybox, large and mapped files) and `runtime-build-fixed-point` (48);
    - the full run with `--selfhost`, 2,009 checks.

- Inline LAP, `%lap` (D94, 2026-12-12).
  - On the host: a compare-and-swap loads three inputs into R8, RAX and RDX (pushed, the last
    moved, the others popped), untags them, runs `lock cmpxchg` and tags RAX, all inside one
    pseudo-atomic section; one loop label emitted twice in a function became `T-LAP8` and
    `T-LAP10`. Refused with their messages: `(mov :rsp :rax)`, an unbalanced `push`, `cli`
    under `:pa t` (accepted with `:pa nil`), input register R12, a label named `:rax`.
  - CLC-QEMU `inline-lap` (7 checks): the compare-and-swap on a DMA word succeeds (7 to 9) and
    fails (9 stays); the macro-emitted loops return 3 and 5; a `%lap` for effect returns NIL; a
    list passed through RDI 300,000 times while the loop allocates survives the collections
    (600,000 elements); the interpreter's error names compiled code only.
  - Byte identity: every runtime unit built on the host by the new compiler and by the one before
    (a checkout of the previous commit): 45 of 46 identical, `eval` 1,250 bytes longer by the
    `%lap` evaluator.
  - CLC host suite 268/268, `corpora` 22/22 (after recreating `C:\tmp`, which the host's side
    of the `files` corpus writes to and which had been removed from the machine),
    `runtime-build-fixed-point` 47/47, `genesis-disk-fixed-point` 3/3.

- Named LET, FOLD-LEFT/FOLD-RIGHT, and the code without LOOP (2026-12-12).
  - CLC's LET takes Scheme's named form (compiler and interpreter); on the host `DJOS-LET:LET` does,
    and every package but DJOS-CL-USER and DJOS-FONT shadows LET with it and imports the folds.
    CLC keeps constants under `target-symbol`: before that, the host compiled `DJOS-LET:LET` and
    `CL:LET` into two constants and CLC-SELFHOST `genesis-disk-fixed-point` found stage 1 different
    from the host's compiler FASL (416 bytes).
  - 920 LOOPs replaced by DO, DOTIMES, DOLIST, mapping functions, named LET and the folds, in ten
    commits; one LOOP is left on purpose (a file the target compiles in clc-selfhost.lisp, to test
    LOOP), besides clc-runtime/loop.lisp and the corpora.  Two faults found by the suite:
    `destructuring-bind` refusing the PCI ID LOOP had ignored (every boot with a disk failed), and
    a named LET in EXPT, a closure per call, which TYPEP of `(unsigned-byte 8)` makes per element
    (CLC-QEMU `ntfs-volume` ran out of arena; found by bisecting groups, files, hunks).
  - Full run with `--selfhost` under WHPX: 1930 checks, all pass, including the three fixed points;
    the committed tree is the one tested, byte for byte.
- The interactive debugger (2026-12-11, D81).
  - CLC-QEMU `genesis-disk-listener` (34 checks) passes under WHPX with a debugger session: an
    error in file-compiled code shows F1, F2 and `LISTENER` in its backtrace; a form evaluated at
    level 1, a nested error at level 2, `:a` twice to the listener, a `use-value` restart with an
    interactive function (99), and `break` continued (NIL).
  - Full run with `--selfhost` under WHPX, with D80: every suite passes. CLC 251, CLC-QEMU
    34 + 222 + 190, KERNEL 102 + 122 + 129, OS-QEMU 157, CLC-SELFHOST 2 + 3 + 45.
- LABELS functions inlined and pruned (2026-12-10, D77).
  - **Sites.** The Quicklisp, ASDF and port units: 45 sites inlined (36 before), 14,766,011 to
    14,761,322 bytes. The runtime is unchanged: a survey of its 41 LABELS functions found 34
    recursive ones and 7 called two or more times.
  - **Tests.** New CLC host test `optimizer-inlines-labels`, and LABELS forms in corpus
    `inlining`, which matches SBCL on the target.
  - **Full run** with `--selfhost` under WHPX: every suite passes. CLC 189 checks, CLC-QEMU
    34 + 197 + 178, KERNEL 102 + 122 + 129, OS-QEMU 157, and the three CLC-SELFHOST fixed points
    (2 + 3 + 42).
- Inlining in the CLC optimizer (2026-12-10, D76).
  - **Sites.** 43 calls inlined in the corpora and 36 in the Quicklisp, ASDF and port units; none
    in the runtime, which has no LAMBDA called in place or local function called once. Sizes
    against D75: corpora 4,227,092 to 4,200,585 bytes, Quicklisp 14,819,751 to 14,766,011.
  - **Tests.** New CLC host test `optimizer-inlines`, and corpus `inlining`, which matches SBCL on
    the target. While writing it, SBCL's package lock refused an FLET named `step` (a CL symbol),
    so the corpus names it `inl-step`.
  - **Full run** with `--selfhost` under WHPX: every suite passes. CLC 182 checks, CLC-QEMU
    34 + 197 + 178, KERNEL 102 + 122 + 129, OS-QEMU 157, and the three CLC-SELFHOST fixed points
    (2 + 3 + 42).
- The CLC optimizer (2026-12-10, D75).
  - **Size.** The single-unit runtime's COFF object went from 12,985,427 to 12,066,582 bytes
    (-7.1%). The host compile still takes about 3 s.
  - **Tests.** New CLC host tests `optimizer-rewrites` and `optimizer-keeps`.
    `ir-verifies-runtime` now also verifies after optimization.
  - **Full run** with `--selfhost` under WHPX: every suite passes. CLC 174 checks, CLC-QEMU
    34 + 196 + 178 (every corpus's results equal SBCL's), KERNEL 102 + 122 + 129, OS-QEMU 157.
    CLC-SELFHOST: the optimizing compiler reaches `disk-fixed-point`, `genesis-disk-fixed-point` and
    `runtime-build-fixed-point` (42 checks). The last took 384 s, against 404 s in the previous
    run. That is one run each, too few to call it a speed-up.
- CLC's IR made formal; conversion, analysis and code generation separated (2026-12-10, D74).
  - **Same code.** The genesis unit, every warm module, the single-unit runtime, the 20 corpora and
    the 62 Quicklisp, ASDF and port units compile to COFF objects byte-identical to the previous
    compiler's. The baseline was made with one change first: exit identity variables named by
    `make-symbol`, not `gensym`.
  - **Tests.** New CLC host tests `ir-closure-analysis`, `ir-exit-analysis`, `ir-sexp-shape`,
    `ir-verifier-rejects` and `ir-verifies-runtime`. The last verifies every function of the
    runtime and the corpora before and after analysis, about 0.1 s over a 3 s compile.
  - **Full run** with `--selfhost` under WHPX: every suite passes. CLC 160 checks, CLC-QEMU
    34 + 196 + 178, KERNEL 102 + 122 + 129, OS-QEMU 157. The target compiles the new files to the
    CLC-SELFHOST fixed points: `disk-fixed-point`, `genesis-disk-fixed-point` and
    `runtime-build-fixed-point` (42 checks).
- A special binding not undone: found and fixed (2026-12-10).
  - **Symptom.** Corpus `specials` twice saw `*tls-b*` still bound after its `let` (a 3-million
    cons loop), during D70's full run and D73's.
  - **Reproduced** with four corpora boots side by side under WHPX: 4 of 12 runs failed, with output
    otherwise identical. The program is deterministic, so the cause had to be where timer
    interrupts land.
  - **Cause.** `set-rsp`, which restores RSP after every call, did it in two instructions:
    `mov rsp, [base slot]` then `lea rsp, [rsp - 8*depth]`. Between them RSP stood above the
    words pushed below the base. A timer interrupt arriving there pushed its frame (5 words, then
    16 from `:irq-common`) over them. Here that was the binding record (old TLS value, symbol,
    link), so the unbind restored a saved register value into the wrong cell. Any pushed argument
    or record live across a call was at risk, about once per few hundred thousand calls under load.
  - **Fix.** `resolve-pseudo` emits `mov r11, [base slot]; lea rsp, [r11 - 8*depth]`. R11 is never
    live across a restore.
  - **Tests.** CLC host test `stack-restores-move-rsp-once` checks the expansion, and that no
    instruction pair in the runtime unit raises RSP and then lowers it. Its control shows the old
    pattern is caught.
- The kernel inside the image (2026-12-09, D68). CLC-QEMU `genesis-disk-image`, now 30 checks over
  five boots on two listener disks whose kernels differ (B's thread 0 stack is 12 MiB) and one
  FAT32 data disk, 81 s under WHPX:
  - **Boots 1-2.** A saves; A boots the image directly (no hand-over) and saves again.
  - **Boot 3.** B finds that image, prints `DJOS: starting the image's own kernel`, and A's kernel,
    started from memory, boots it: the session's definitions are there. It saves again.
  - **Boot 4.** B hands over again, so the image saved under the started kernel still carries A's
    kernel. The session overwrites `djos.core` with text.
  - **Boot 5.** B reports the text and boots its own initrd.
  - `assembler-matches-lap-for-the-kernel` (CLC's assembler against LAP for the image kernel, with
    the new routines) and `genesis-disk-listener` passed.

- Images from the genesis disks (2026-12-09, D67). New CLC-QEMU test `genesis-disk-image`, 17
  checks, three boots of one listener disk with one FAT32 data disk (256 MiB), 36.5 s in all under
  WHPX:
  - **Boot 1.** The initrd boots; the session defines a special, a function and an EQUAL hash table,
    then `(save-lisp-and-die "/data/djos.core")` writes 18.9 MB.
  - **Boot 2.** The UEFI stage finds `\djos.core` on the data disk (`DJOS: image staged`), and genesis
    boots it (37 units) without loading the initrd: the definitions are there, `compile` works, the
    listener mounts `/data/` again. The session overwrites the file with 12 bytes of text.
  - **Boot 3.** `DJOS: genesis: not booting the image staged from a volume: it is not an image`, then
    the initrd boots as usual.
  - `genesis-disk-listener` (no image on its disk) passed unchanged, and `assembler-matches-lap-for-the-kernel`
    covers the kernel with the image search.
  - **Full suite** (WHPX, `--selfhost`): 1,475 checks: CONSTANTS 132, GC-SIM 28, GC-GEN-SIM 192,
    SYSRAW 47, COMPILER 17, OS 103, CLC 56, KERNEL 353, OS-QEMU 157, CLC-QEMU 313, CLC-SELFHOST 77.
    KERNEL's `boot-info-and-resolve-name` expected boot information version 1; it now checks version
    2 and no image staged, and passed on its own after the run.

- The Quicklisp disk (2026-12-09; D57-D62 packaged).
  - **What it is.** `build.lisp` writes `build/genesis/djos-genesis-quicklisp.{img,vhdx}`: the
    genesis listener disk (128 MiB ESP) whose initrd also holds ASDF, UIOP and the Quicklisp client
    (62 FASLs; initrd 33.3 MB, 99 files). `run-qemu.ps1 -Genesis -Quicklisp` and
    `run-hyperv.ps1 -Genesis -Quicklisp` boot it.
  - **Test.** New CLC-QEMU test `quicklisp-genesis-disk`, 10 checks, passed in 66 s. It builds the
    disk as build.lisp does and types at its listener. ASDF finds a system on a FAT32 data disk
    (512 MiB, 4 KiB clusters), compiles and loads it. Then `network-start`,
    `(ql:use-volume "/data/")` (which installs the dist: about 1 MB in 5 s) and
    `(ql:quickload "alexandria")` all on FAT32; until then Quicklisp had run only on LFS and in
    memory.
  - **Timing.** The whole session, boot to `(quit)`, took 51 s under WHPX.

- Bootable images (2026-12-09, D65). New CLC-QEMU test `image-save-and-boot`, 34 checks, three
  boots on one FAT32 disk:
  - **Boot 1.** A genesis boot defines a list (string, character, double, bignum, ratio), an EQ hash
    table keyed by a cons and a symbol, a CLOS instance and a generic function, a closure with
    state and a special. It fasloads a unit at run time (`link-unit`), then `save-lisp-and-die`
    writes a 15.2 MB image of 36 units.
  - **Boot 2.** The host stages the image as `\warm.bundle`. It boots with no module loaded, every
    object intact; the closure counts on, the table rehashes, the reader, `eval` and `intern` work,
    and the heap collects. It mounts the disk again and saves a second image.
  - **Boot 3.** The second image boots the same way.
  - **Timing.** In the first passing run the genesis boot reached its save in 22.1 s and the image
    boot reached its own in 4.9 s, mount and a 15 MB write included.
  - **Two failures on the way.** A boot from a kernel built with another DMA pool size ran out of
    pool. A FAT32 volume left dirty by the halt came back read-only, so `save-lisp-and-die` now
    unmounts first.

  Full run, `--accel whpx --selfhost`: all 1,445 checks passed.
  - `kernel-fixed-point`: the kernel equals the host's, 241,152 bytes.
  - `runtime-build-fixed-point`: genesis unit 211,834 bytes, initrd 18,906,216 bytes.
  - `quicklisp-volume`: 23.7 s, 2.0-2.3 s and 0.6 s, as with D62. Copying each run-time unit's
    object into the DMA pool costs nothing measurable.

- Native ASDF compilation (2026-12-09, D61). With the stage-0 compiler in the Quicklisp boots'
  initrd and `load` linking `LFB1` files, ASDF writes native FASLs with no change to ASDF:
  - CLC-QEMU `asdf-load-system` checks `NATIVE ("LFB1" "LFB1")`;
  - `quicklisp-volume` checks that all 22 of alexandria's FASLs in `/data/cache/` are native.

  Target times, WHPX: alexandria's first `quickload` (download, gunzip, untar, compile, load)
  43.5 s, against D59's 20 s fetch plus 65 s compile and load; offline from the volume, 10.0 s.

  Full run, `--accel whpx --selfhost`, 35 min 27 s:
  - CLC-QEMU 243 of 243, CLC-SELFHOST 75 of 75 (initrd 18,760,952 bytes, equal on both sides).
  - OS-QEMU 149 of 157: `repl-loads-library-fasl` got `DJOS: disk read error on vda` on its first
    `load-fasl`, and 7 checks after it failed with it. The test boots the old OS session, none of
    whose sources changed. It passed 3 times out of 3 alone, and in D60's run an hour before: an
    intermittent virtio-blk error under WHPX, not yet explained.

- Bulk bytes and text (2026-12-09, D60). Measured on the target under WHPX with a probe boot
  (`boot-split`), per megabyte, before → after:
  - `write-sequence` to a file 2292 → 163 ms, `read-sequence` 1601 → 15 ms;
  - `contents-octets` of octets 1078 → 0 ms;
  - `store-file` on LFS 1997 → 201 ms, `lfs-file` 1445 → 195 ms;
  - 600 KB of text by `write-line`/`read-line` 2256 → 382 ms.

  The steps that mattered:
  - the one-subscript `aref`, and `vector-push-extend` reading the header's slots: a stream's write
    went 2292 → 1273 ms;
  - octet data for byte streams: 1273 → 150 ms;
  - `replace` from octets: `read-sequence` 260 → 9 ms;
  - the line paths, then `replace` between strings: `read-line` 1394 → 859 → 382 ms.

  On the target, 1M calls cost 4-13 ms whatever the lambda list (`&optional` with a supplied-p
  parameter, `&rest`), so `aref`'s shape is not its cost. Full run, `--accel whpx --selfhost`:
  1,400 checks, none failed, 34 min 44 s (40 min 16 s at D59). CLC-QEMU took about 10 min (about
  15 at D59), and `disk-fixed-point` about 1.5 min (about 10). `runtime-build-fixed-point`: the
  target's initrd equals the host's, 18,754,552 bytes.

- Quicklisp on a mounted volume (2026-12-09, D59). New CLC-QEMU test `quicklisp-volume` (15 checks,
  WHPX), two boots with the same empty 128 MiB LFS disk:
  - Boot 1, with the network: `(ql:use-volume "/data/")`, then `quickload` of alexandria; 22 FASLs
    in `/data/cache/`; 233 commits.
  - Boot 2, without network: the dist is found, alexandria is installed, and `quickload` loads it.
    The FASLs' count and latest write date are the same, so nothing was compiled.

  How the cause was found:
  - The first try timed out after 15 minutes.
  - Per-phase timings showed `find-system` (the CDB indexes) past 13 minutes. Quicklisp's CDB writer
    forces output after every record, and DJOS wrote the whole file back on `force-output`.
  - With `force-output` fixed, the phases take 19 s (dist), 17 s (indexes), 20 s (fetch, gunzip,
    untar) and 65 s (compile, load).

  Target measurements on the way, per megabyte:
  - CRC-32: table loop 450 ms, bitwise 580 ms, kernel routine 26 ms;
  - `contents-octets` 1.1 s;
  - `store-file` on LFS 1.8-2.0 s;
  - `lfs-file` 1.4 s;
  - `write-sequence` 2.3 s;
  - `read-sequence` 1.6 s.

  One LFS commit costs about 25 ms. The new primitive at first took an `(unsigned-byte 8)` array for
  its octet vector; the array is an `array-header` whose data is the octet vector.

  All suites pass under WHPX with `--selfhost`, in 40 min 16 s against 53 min 32 s before D59 (one
  test more). CLC-QEMU took about 15 minutes instead of about 50, and `disk-fixed-point` about 5
  instead of 25-30: the target's file output had also been rewritten on every flush.

- ASDF and `quickload` on the target (2026-12-09, D57). Quicklisp's asdf.lisp 3.2.1, patched
  (12 text patches), compiles as 39 units (9.6 MB of COFF).
  - New CLC-QEMU test `asdf-load-system` (7 checks; no network): ASDF 3.2.1 on `:OS-UNIX`,
    `djos-0.1-djos-x64`. A two-file system in the volume in memory is found, compiled to
    `/home/.cache/...` and loaded, and its macro works. A second `load-system` has nothing to do.
  - `quicklisp-setup` (8 checks, WHPX): `(ql:quickload "alexandria")` returns `("alexandria")`,
    and `alexandria:flatten` works.

  The failures that led to the D57 fixes, in order:
  - a macro used by a compile-time function (fixed by host evaluation of standard macro forms);
  - `deftype`, then the OS check, then `raw-command-line-arguments` evaluated at compile time;
  - a macro whose lambda list starts with `function`;
  - too many relocations for one unit;
  - UIOP's implementation check on the target;
  - `defsystem` undefined (macros were not dumped);
  - Quicklisp's `%directory-entries`, then `directory-write-date`.

- The whole Quicklisp client on the target (2026-12-09, D56). New CLC-QEMU test
  `quicklisp-setup` (7 checks, WHPX; needs the internet). It loads 24 cross-compiled units (the
  client without `bundle.lisp`, QL-INFO, the ASDF stand-in and the port).
  - `ql:setup` installs the dist "quicklisp" (releases.txt 574 KB and systems.txt 472 KB, at about
    125 KB/s).
  - `find-system "alexandria"` builds the CDB indexes.
  - `ensure-installed` fetches alexandria's .tgz (57 KB), gunzips and untars it, and its .asd
    reads back.
  - `quickload` stops at the stand-in's `load-system`.

  `quicklisp-http-fetch` passes on the whole client too. Four runs failed before the pass:
  - The host could not evaluate deflate.lisp's
    `(eval-when (:compile-toplevel ...) (defconstant ...))`; CLC now hands such definitions to the
    host as written.
  - `bundle.lisp` reads its template at load time.
  - `probe-file` called every directory present, so `ql:setup` skipped the install.
  - The arena was exhausted building the CDBs in a 512 MiB guest.

  A last run failed because `quickload` found no system "asdf", which a real ASDF provides.

- M7 step 4, the bootstrap fixpoint (2026-12-09, D48). CLC-SELFHOST `disk-fixed-point` (2 checks):
  booted with no input from a 64 MiB self-host disk, the target compiles sysraw, font, kernel and
  disk-image.lisp, assembles the kernel (222,208 bytes), writes the initrd (16,016,056 bytes) and the
  GPT/FAT32 disk; its 64 per-MiB CRC-32s equal the host's for the disk it booted from. New:
  octet vectors (SIMPLE-ARRAY-UNSIGNED-BYTE-8) for (unsigned-byte 8) arrays, checked in the
  `library` corpus (GC survival, fill pointers, 2-D, type errors).
- M7 step 3, the kernel built on the target (2026-12-09, D48). CLC-SELFHOST `kernel-fixed-point`
  (1 check): the target compiles sysraw.lisp, font.lisp and kernel.lisp, runs `kernel-program` and
  assembles it with clc-asm's PE writer into the 219,136-byte EFI image of the kernel it booted, byte
  for byte. The first run stopped compiling kernel.lisp on an unbound `+values-offset+`, used in a
  later DEFCONSTANT's value: `host-form` now substitutes constants known only to CLC.
- M7 step 2, the runtime's build on the target (2026-12-09, D48). The build's code moves to the
  portable `clc-build.lisp`, which the host's tests and the target share. CLC-SELFHOST
  `runtime-build-fixed-point` passes 29 checks: the genesis unit (191,897 bytes), all 27 warm modules
  and the initrd (16,527,672 bytes) are the target's own. Three failures on the way: a stack overflow
  from re-evaluating the macro files on the target, then twice running out of generation 3 holding
  whole-runtime octet vectors (a word per byte on the target). clc-asm assembles the genesis kernel and
  writes its EFI image byte for byte as LAP does (`assembler-matches-lap-for-the-kernel`, 2 checks;
  27,648 and 32,256 bytes); `assembler-matches-lap` and `assembler-relocations` still pass.
- M7 step 1, the runtime rebuilt on the target (2026-12-09, D48). Compiled on the target with
  `compile-file`, the compiler (3,081,870 bytes) and all 25 warm runtime modules (`lists` 249,886 bytes
  through `clos` 2,617,456 and `net` 813,723) are byte-identical to the host-built FASLs the target
  booted from. Three causes of difference were found by diffing COFF symbol tables in address order.
  First, SBCL's quasiquote: the host now reads target sources with `*target-readtable*`, which
  expands backquote as the target's reader does. Second, SB-MOP symbols that the target's
  DJOS-SYSTEM lacked (`environment`, `clos`). Third, DEFMACROs that the target's `compile-file` did
  not install at load time (`floats`, `format`, `eval`, `clos`, the compiler). Compiling `clos` after the compiler
  exhausted generation 3's 2U trigger, so the arena is now `[U][2U][4U][12U][12U]` with a 4U trigger
  (GC-GEN-SIM's simulator too; KERNEL `heap-exhaustion-is-reported` allocates twice as much). New
  CLC-SELFHOST test `runtime-fixed-point`; `native-compile-file` checks that a loaded FASL defines its
  file's macro. The unattended disk boot no longer mistakes genesis's "initrd of" line for a failure. Full run with
  `--selfhost`: CONSTANTS 132, GC-SIM 28, GC-GEN-SIM 192, SYSRAW 47, COMPILER 17, OS 103, CLC 18,
  KERNEL 353, OS-QEMU 157, CLC-QEMU 122, CLC-SELFHOST 29 checks.
- Proper tail calls everywhere (2026-12-08, D46). CLC jumps for calls in tail position, `%apply` and
  MULTIPLE-VALUE-CALL included; generic function dispatch, method combination and the CLC interpreter
  keep their last calls tail calls; the old compiler gains APPLY and its evaluator tail-calls through
  bodies, COND, AND/OR, APPLY and FUNCALL. New corpora `tail-calls` (38 forms) and
  `tail-calls-dispatch` (62 forms: three mutually recursive generic functions, :BEFORE/:AROUND,
  CALL-NEXT-METHOD, PROGN/AND/OR and long-form combinations, interpreted DEFUN, LABELS, closures and
  APPLY) loop a million calls deep; new kernel tests `apply-and-tail-apply`, `closure-tail-calls`,
  `interpreted-tail-calls`. SBCL does not tail-call a primary method after :BEFORE methods, so the
  host now evaluates corpus forms on a 1 GiB-stack thread. Every suite passes: CONSTANTS 132, GC-SIM
  28, GC-GEN-SIM 192, SYSRAW 47, COMPILER 17, OS 103, CLC 15, KERNEL 353, OS-QEMU 157, CLC-QEMU 86,
  CLC-SELFHOST 3 (the compiler reaches its fixed point emitting tail calls).
- Quicklisp's own HTTP client fetches over DJOS's network (2026-12-08, D44). New host module
  `clc-quicklisp.lisp` downloads the Quicklisp client release 2021-02-13 (`quicklisp.tar`, size and
  MD5 checked, cached in `build/quicklisp/`). It cross-compiles `package`, `utils`, `config`, `impl`,
  `impl-util`, `network`, `progress` and `http` with the target's features, plus a generated `QL-INFO`
  and the DJOS port (`ql-djos-setup.lisp`, `ql-djos.lisp`). The runtime gained `open-tcp-stream`, a
  binary stream over a TCP connection. Streams gained `flush-fn`, which `finish-output` and
  `force-output` call. A character read of an in-memory file written as bytes now decodes UTF-8, and
  a binary read of one written as text gives character codes. CLC's `defpackage` now acts at compile
  time too. New CLC-QEMU test `quicklisp-http-fetch` (internet; skipped when the host cannot resolve
  `beta.quicklisp.org`): the 11 units load after the runtime, then `ql-http:fetch` downloads
  `dist/quicklisp.txt` (408 bytes) and the file reads back. `tcp-connections` now also reads 5000
  bytes through `open-tcp-stream`, and the `files` corpus covers the byte/text conversions.
- Client-side TCP in the CLC runtime (2026-12-08, D44). `net.lisp` gained `tcp-connect`, `tcp-write`, `tcp-read`, `tcp-close` and `tcp-abort`: MSS 1460, retransmission from `net-wait` (1 s doubling, 8 tries), in-order receive into a 64 KiB window, RST for unknown segments. UDP and TCP share `pseudo-checksum`. The new CLC-QEMU test `tcp-connections` passes (8 checks) against a line-command TCP server on the host's 127.0.0.1 (the guest's 10.0.2.2), polled through `:poll`. An echo works, and the connection ends `:CLOSED` with no error after both FINs. 300000 bytes from the host arrived intact in 2.2 s under WHPX, and 200000 bytes to the host arrived intact (checked on the host). A connection to a closed port times out: QEMU's user network on Windows drops that SYN instead of answering RST, so the refused path is not exercised. An HTTP/1.0 GET of `http://beta.quicklisp.org/dist/quicklisp.txt` returned `HTTP/1.1 200 OK` and the dist file. CLC-QEMU passes (73 checks).
- UDP, DHCP and DNS in the CLC runtime (2026-12-08, D44). `net.lisp` gained UDP ports with receive queues (`udp-open`, `udp-send`, `udp-receive`, `udp-close`; pseudo-header checksums), a DHCP client (`network-start` without `:address`), and `resolve-host` (A records, compressed names, CNAME chains, TTL cache). The new CLC-QEMU test `udp-dhcp-dns` passes (9 checks). The host serves a UDP echo and a fake DNS server on 127.0.0.1, polled from `boot-split`'s new `:poll` hook, and the guest reaches them as 10.0.2.2. QEMU's DHCP gave 10.0.2.15/24, gateway 10.0.2.2, DNS 10.0.2.3 and a 86400 s lease. The echo came back from 10.0.2.2; `test.djos.example` followed a CNAME to 192.0.2.7; a missing name gave `(NIL :NOT-FOUND)`. `beta.quicklisp.org` resolved through QEMU's forwarder to the host's resolver (52.84.158.24). `virtio-net-ping` now takes a static address. CLC-QEMU passes (65 checks).
- The network, first part: virtio-net, Ethernet, ARP, IPv4 and ICMP echo in the CLC runtime (2026-12-08, D44, DRIVERS.md 11). New runtime file `clc-runtime/net.lisp` is a polled virtio-net driver (modern transport, queues of 64 entries, no interrupts) with ARP, IPv4 and ICMP echo above it. New CLC primitives are `%io-in16`, `%io-out16`, `%io-in32`, `%io-out32` and `%map-mmio`; `%mem-ref16` and `%mem-set16` are now primitives (one access) instead of functions in `system.lisp`. `clc-asm.lisp` gained the 16-bit registers and `in`/`out` with AX and EAX. The new CLC-QEMU test `virtio-net-ping` attaches `virtio-net-pci` (modern only) on QEMU's user network. The target finds the device at 0:2.0 (BAR at `#xC000000000`, mapped with `GENERIC-MAP-MMIO`) and reads MAC 52:54:00:12:34:56. It resolves the gateway 10.0.2.2 to 52:55:0a:00:02:02 by ARP and gets 3 of 3 echo replies (0-1 ms under WHPX); the RFC 1071 checksum example gives `220D`. CLC (11 checks, `assembler-matches-lap` included), CLC-QEMU (55) and CLC-SELFHOST (3, the fixed point) pass. `run-qemu.ps1 -Genesis` now attaches the same NIC.
- The genesis listener reads the Hyper-V synthetic keyboard too (2026-12-08, DRIVERS.md 7a, COLD.md 6.9). The listener disk's kernel is built with `:console` (framebuffer output, PS/2). The kernel exports `GENERIC-INPUT-POLL` (COM1, PS/2 and the VMBus ring in a console kernel, COM1 alone otherwise) and `GENERIC-VKBD-ATTACH`. CLC's console reads through `input-poll`, and `listener` first runs `vmbus-keyboard-start`, a Common Lisp VMBus client in `system.lisp` (new CLC primitives `%cpuid`, `%rdmsr-lo`, `%wrmsr`, `%hypercall`, `%hypercall-fast`, `mfence`, `vkbd-attach`; `clc-asm.lisp` encodes CPUID, RDMSR, WRMSR and MFENCE). In a generation 2 VM (2 GiB), text typed through `Msvm_Keyboard` evaluated `(+ 1 2)` and `(format nil "~R" 42)`, wrote a file, ran `compile-file` and `fasload` on it and called the result; raw scan codes with Shift and the keypad Enter and `(quit)` worked too. Under QEMU with WHPX, which reports a Microsoft hypervisor, the listener prints `DJOS: VMBus: no connection` and starts without delay. Every suite passes, including CLC-QEMU and CLC-SELFHOST (the fixed point holds with the new primitives).
- The genesis disks boot in Hyper-V (2026-12-07, D43). The self-host disk
  ran in a generation 2 VM (2 GiB, `run-hyperv.ps1 -Genesis -SelfHost`) with
  no input. Genesis loaded the runtime and the compiler from the VHDX, and the
  target compiled the compiler twice to the same bytes: `*** DJOS IS FULLY
  SELF-HOSTING ***`, 54 s from VM start to power-off.
  - The listener disk took a session over the VM's COM1 pipe, sent one byte
    at a time: arithmetic, a DEFUN, an error report (`(car 5)`), a file
    compiled with `compile-file` and `fasload`ed (`(27 T)`), `(quit)`.
  - Under QEMU, CLC-SELFHOST `genesis-disk-fixed-point` (raw image, serial to
    a file, no input) passes in 89 s together with `genesis-disk-listener`.
- The genesis disk boots into the listener with nothing from the host
  (2026-12-07, D43, COLD.md 6.9). `build.lisp` writes
  `build/genesis/djos-genesis.{img,vhdx}` (64 MiB; initrd 12 MB). The new
  CLC-QEMU test `genesis-disk-listener` boots the raw image as a disk and
  types a session over COM1: genesis loads the 25 runtime modules and the
  compiler; `(+ 1 2)` gives 3; a DEFUN; `(car 5)` reports an error and the loop
  goes on; a file written, `compile-file`d natively, `fasload`ed and called
  (`(27 T "COMMON-LISP-USER")`); `(quit)`. 12 checks pass, in 10 s under WHPX.
  - CLC (11 checks, `assembler-matches-lap` included, with the runtime now
    using `in al, dx`) and CLC-QEMU (48 checks) pass.
  - The fixed point holds under WHPX: 84 s, against 755 s under TCG.
- Genesis: the CLC runtime comes from the initrd (2026-12-07, D43, COLD.md
  6.9). The kernel carries only the genesis unit (147 KB: `boot.lisp`, the
  primitives' functions, `genesis.lisp`). Its non-consing cold loader links
  and runs, from the initrd, the 25 runtime modules in load order (`lists` ...
  `packages` ... `reader` ... `eval`, `clos` ... `system`, `macros`, `loop`;
  9.4 MB), then the stage-0 compiler, then the program's unit.
  - The fixed point holds on this boot: the target compiles CLC with the
    stage-0 compiler genesis loaded, loads stage 1, compiles again, and the two
    FASLs are equal (`*** DJOS IS FULLY SELF-HOSTING ***`, 755 s in QEMU, TCG).
  - CLC (11 checks) and CLC-QEMU (36 checks, every corpus on the genesis boot)
    pass.
  - Three faults found on the way. `clc-fin-trampoline` was not a global
    symbol. The program unit lacked the dumped-macro mode it had inherited
    inside the single unit (`macroexpand-1` failed in `iteration`).
    `load-warm-modules` copied the whole initrd into the heap to check its
    CRC-32 and exhausted the arena; the CRC is now computed in place, and
    modules genesis loaded are neither installed nor loaded again. Each
    module is recorded before it runs, since the script unit calls
    `load-warm-modules` itself.
- CLC compiles itself on the target to a fixed point (2026-12-07, D42). The target boots in QEMU (2 GiB, TCG) with an initrd holding `/src/compiler.lisp` (179 KB: constants, CLC, its assembler and `clc-target.lisp`) and the host-compiled stage-0 FASL (2.3 MB). It runs the definition of done as typed, read and evaluated by the target: `(cold-boot)`, `(load-warm-modules)`, `compile-file` to `/tmp/c1.fasl` (2,387,307 bytes), `(fasload "/tmp/c1.fasl")`, `compile-file` to `/tmp/c2.fasl`, `(assert (fasl-binary-equal ...))`. It prints `*** DJOS IS FULLY SELF-HOSTING ***` after about 16 minutes of QEMU: about 85 s for the warm load, and 5 to 6 minutes per compilation. The collector survives both compilations.
  - CLC's assembler gives LAP's bytes for the whole runtime unit (7,600,596 bytes; 0.7 s against LAP's 11.9 s). The host CLC suite checks this, plus relocations, the initrd layout and the portability of the compiler's source.
  - Full run after the change: CONSTANTS, GC-SIM, GC-GEN-SIM, SYSRAW, COMPILER, OS, CLC (11 checks), KERNEL (326), OS-QEMU (153) and CLC-QEMU (36, every corpus now assembled by CLC's assembler) all pass.
  - Before the fixed point: stage 0 compiled a small file natively on the target (`defmacro`, `defstruct`, `loop`, specials) and the result ran (`native-compile-file`, CLC-QEMU); a 32 KB file compiled in 41 s.
- CLC hash tables survive collections during their operations (2026-12-06, D38). EQUALP.35 (random tables of fresh gensyms) failed about once in 2,000 comparisons: on the old runtime the same pattern gave 4 to 7 failures in 12,000 trials. An address-hashed table is stamped with the collection count it was hashed at, and is rehashed when the count differs. But GETHASH and PUTHASH checked the stamp and then searched without checking it again. A collection between the two (the rehash itself allocates) made a lookup miss a key that was there, or made an insert put a key in the wrong bucket under a valid stamp. A first fix, a loop until the rehash held plus a retry when the count changed during the search, still failed at the same rate. The fix kept: LOOKUP-HASH-ENTRY reads the count before it checks the stamp, and searches again unless the count is unchanged at the end; PUTHASH reads the count before its lookup and rehashes after inserting if the count changed. 0 failures in two runs of 12,000 trials. data-and-control-flow 1,424 passed, 0 failed; hash-tables 163 passed, 0 failed. One full run of the final tree (ansi31): all 23 chapters, 19,713 passed, 0 failed; host suites and LAP's suite pass; CLC-QEMU 34/34, the MOP corpus included.
- CLC implements the metaobject protocol (2026-12-06, D40). clos.lisp is rewritten:
  - Metaobjects are standard instances. The classes are made by hand at load time, then finalized; finalizing them during the bootstrap decides which classes have slots by an EQ test on the metaclass, because asking STANDARD-CLASS-P of T recursed through BUILT-IN-CLASS's precedence list.
  - Generic functions are funcallable instances (the trampoline and primitives of D40's status).
  - DEFCLASS goes through ENSURE-CLASS and ENSURE-CLASS-USING-CLASS. Unknown class and slot options reach the metaclass's initialization; their names are quoted, which the first version did not do, failing DEFCLASS.ERROR.12, 13 and 21.
  - The protocols of RUNTIME.md 2.1 are generic.
  - On the host, DJOS-SYSTEM imports SB-MOP's own symbols. The first version kept them in DJOS-SYSTEM and imported them into the target's SB-MOP at load time; this conflicted with the SB-MOP symbols the loader had already made for the program's references.
  - METHOD-LAMBDA-LIST is the unspecialized lambda list.
  - Validation: a new CLC-QEMU corpus, clc-tests/mop.lisp, covers 68 forms against SBCL's SB-MOP: readers, accessor methods, EQL specializers, funcallable instances, a metaclass that specializes SLOT-VALUE-USING-CLASS, COMPUTE-SLOTS, DIRECT-SLOT-DEFINITION-CLASS with a slot option of its own, COMPUTE-DISCRIMINATING-FUNCTION, COMPUTE-EFFECTIVE-METHOD and dependents.
  - All 23 chapters: 19,712 passed, 1 failed. The failure, EQUALP.35, was a hash-table race; see the bullet above. Host suites and LAP's suite pass; CLC-QEMU 34/34.
- CLC case conversion covers Unicode (2026-12-06, D38): CHAR-UPCASE, CHAR-DOWNCASE, UPPER-CASE-P, LOWER-CASE-P, BOTH-CASE-P and ALPHA-CHAR-P use tables taken from the host SBCL when strings.lisp is compiled (`#.` forms), kept as strings of 6-digit hex codes (a constant vector of the pairs made the binary 1.7 MB larger, the strings 58 KB): the simple upper/lower pairs from code 255 up, and the alphabetic ranges. The decoder parses hex by hand, because DIGIT-CHAR-P is defined later in the file. A 65,536-character flags string (bit 1 upper, 2 lower, 4 alphabetic) answers the BMP in one lookup; a binary search of the pairs gives the other case. Case functions became five times faster with it. Titlecase characters (U+01C5, U+01C8, U+01CB, U+01F2) have no case here, which CLHS 13.1.4.3 allows: a character with case must have a one-to-one partner; SBCL maps them. GRAPHIC-CHAR-P is true from code 160 up, and CHAR-NAME of a character from 256 up is "U+XXXX" (NAME-CHAR reads it back). SYNTAX.SHARP-BACKSLASH.6 takes about 7 minutes: it reads the name of every character, about 261,000 reads. That is the reader chapter's time, not a slowdown. All 23 chapters: 19,713 passed, 0 failed; host suites and LAP's suite pass; CLC-QEMU 32/32.
- CLC passes the whole ANSI test suite as run (2026-12-06, D38): 19,713 passed, 0 failed over all 23 chapters; host suites and LAP's suite pass; CLC-QEMU 32/32. The last two: MACRO-FUNCTION.7 quotes (MACRO-FUNCTION '%M ENV) of a MACROLET macro into its expansion, and that value is the host's expander, a host function the target cannot run. `macro-lambda` (clc.lisp) now records each expander's source and its local macros (*EXPANDER-SOURCES*, weak on the key), and CONVERT and QUOTE compile such a literal from that source for the target (`convert-expander-literal`; a MACROLET expander sees only the local macros of its definition, CLHS MACROLET). DEFINE-SETF-EXPANDER.5 defines its expander inside a top-level IGNORE-ERRORS, so it is not a top-level form; rt loads every file before compiling a test, so the expander exists when its tests compile. The harness (clc-ansi.lisp, `hoisted-definition`) compiles such a wrapped DEFINE-SETF-EXPANDER, DEFSETF, DEFMACRO, DEFTYPE or DEFINE-MODIFY-MACRO as the bare definition. That is a change to how the tests run, not to the compiler: a file compiled with COMPILE-FILE still sees such a definition only when its code runs. A literal package in code (ansi-test's DEF-PPRINT-TEST splices (FIND-PACKAGE "CL-TEST") into its expansion) is now the target package of that name, looked up when the code runs (`convert-package-literal`, clc.lisp); before, the harness's skip mode replaced the undumpable constant with NIL and those printer tests bound *PACKAGE* to NIL. Rerun with that fix: still 19,713 passed, 0 failed; CLC-QEMU 32/32. The only forms the harness leaves out are the suite's 18 (COMPILE-AND-LOAD* "random-aux.lsp") calls, whose file it loads itself.
- CLC characters are Unicode (2026-12-05, D38): CHAR-CODE-LIMIT is #x110000 (it was 256: CODE-CHAR of a larger code made a character whose code strings then truncated to a byte). A character is still the immediate `code<<8 | widetag`. Simple strings come in two kinds, as in SBCL: SIMPLE-BASE-STRING (element type BASE-CHAR, the codes below 256, a byte each; the layout the kernel and the code's literals use) and SIMPLE-CHARACTER-STRING (element type CHARACTER, the `:simple-character-string` widetag of constants.lisp, a word per character holding the character immediate, so the collector scans it as an ordinary vector and needed no change). The primitives SCHAR and %SET-SCHAR dispatch on the widetag; storing a character from 256 up into a base string is a TYPE-ERROR (trap type code 10, BASE-CHAR). MAKE-STRING, MAKE-ARRAY of CHARACTER, string output streams and (COERCE x 'STRING) make character strings (CLHS: their default element type CHARACTER must hold every character); BASE-CHAR asks for base strings, and so does WITH-OUTPUT-TO-STRING's :ELEMENT-TYPE, now passed on. BASE-CHAR, EXTENDED-CHAR, BASE-STRING and STRING are distinct types for TYPEP, SUBTYPEP (character leaves :BASE-CHAR and :EXTENDED-CHAR; STRING is the array element pseudo-kind :STRING, either character kind) and UPGRADED-ARRAY-ELEMENT-TYPE; TYPE-OF of a base character is BASE-CHAR (TYPE-OF.1: it must be a subtype of every standard type the object has). Readtables keep characters from 256 up in an alist beside their 256-entry vectors (syntax, macro and dispatch functions); the helpers are READER-MACRO-FUNCTION and SET-READER-MACRO-FUNCTION (a first version named one SET-MACRO-FUNCTION and replaced the symbols.lisp function of that name, breaking EVAL of DEFMACRO: 18 tests until renamed). A literal string with wide characters is built by the unit's constant builder as a character string (it was an error). The console writes UTF-8, and the test harness reads the serial log as UTF-8 (`read-file-string`, clc-test.lisp, read Latin-1). Case conversion still covers only the characters it did (ASCII and Latin-1), and CHAR-NAME of a wide character is NIL: both allowed by CLHS 13.1.4.3 and 13.1.7. All 23 chapters: 19,711 passed, 2 failed, as before; host suites and LAP's suite pass; CLC-QEMU 32/32.
- CLC against the ANSI test suite, run as rt runs it; compile speed and determinism (2026-12-05, D38): 19,711 passed, 2 failed (99.99%), all 23 chapters on the same sources; 21 chapters pass everything. The harness (`clc-ansi.lisp`) now does what rt's DO-TESTS does: DEFTESTs only register their compiled thunks as the files load, and the tests run in order once every file of the slice has loaded (a test may use a later top-level definition: CLASS-04.ERROR.3, DEFUN.4); the suite's sandbox files are written to `/sandbox/`, the default directory, as doit2.lsp sets it. Runtime: a logical namestring with no directory has directory (:ABSOLUTE) (CLHS 19.3.1; merging `CLTEST:probe-file.txt` used to take the default's directory); the volume in memory records directories, so ENSURE-DIRECTORIES-EXIST creates the missing ones, says whether it made any and reports them when :VERBOSE; (SETF GET) of a non-symbol signals TYPE-ERROR (it overwrote the object and faulted, which since the first runs had kept symbols' second slice, 40 tests, from finishing unnoticed). Compiler: a literal function that is a name's global definition on the host (`#.(symbol-function 'f)`) compiles to `(fdefinition 'f)`. The 2 left: DEFINE-SETF-EXPANDER.5 needs an expander defined inside IGNORE-ERRORS, not a top-level form, at compile time (rt compiles a test only after loading); MACRO-FUNCTION.7 quotes a MACROLET expander, a host closure a cross-compiler cannot carry. Compile speed: LAP's `write-object-image` found each long symbol name's string-table offset with ASSOC over all of them (quadratic: 57 s for the runtime's ~87,000 symbols); a hash table takes 0.2 s and writes the same bytes. `compile-unit-to-lap` appended each function's code to all before it; it now joins them once (same LAP). The runtime compiles in 22 s instead of 86; a chapter takes 1-8 minutes (numbers 35, printer 31 with its slow PRINT.SYMBOL.RANDOM.3, which needs ANSI_TIMEOUT 2400 now that it runs after the slice's other files), against 3-10 minutes a slice before. Determinism: a fresh compiler and one that had compiled the runtime before gave different code, because `*handler-clusters*`, `*restart-clusters*` and `*readtable*` were bound (HANDLER-CASE, RESTART-CASE, the reader) in files compiled before their DEFVARs: lexically the first time, so those handlers and restarts were invisible in each chapter's first slice and the first CLC-QEMU test. `lists.lisp` now proclaims them special first; repeated compiles give identical LAP. QEMU (TCG) accounts for 3-5% of a slice; under WHPX (`-accel whpx`, available here) DJOS boots unchanged and compute runs at least 15 times faster, so it pays only for compute-heavy runs. Host suites and LAP's suite pass; CLC-QEMU 32/32.
- CLC against the ANSI test suite, the last real failures (2026-12-05, D38): 19,664 passed, 9 failed (99.95%), each chapter's latest run; 18 of 23 chapters pass everything (types-and-classes 611, misc 740, environment 210 now too). The 9 left are not compiler faults: files 4 (the suite's directory contents and CLTEST: logical host), objects 1 (CLASS-04.ERROR.3 expects PROGRAM-ERROR from calling a function the class never defines), data-and-control-flow 2 (DEFINE-SETF-EXPANDER.5, DEFUN.4: a definition inside IGNORE-ERRORS must act before forms compiled earlier in the same unit; the suite assumes form-by-form loading), conditions 1 and eval-and-compile 1 (HANDLER-BIND.9, MACRO-FUNCTION.7: a host function object captured at read or macroexpansion time cannot cross to the target). CODE-CHAR returns NIL from CHAR-CODE-LIMIT (256) up: strings hold 8-bit characters, and a wider code used to come back truncated (MISC.638). A traced generic function stays one (the wrapper maps to it in *GENERIC-FUNCTIONS*), so DEFMETHOD keeps the trace. The target's COMPILE-FILE writes a top-level EVAL-WHEN without :LOAD-TOPLEVEL as nothing and one with it as its body (CLHS 3.2.3.1). SUBTYPEP decides AND/OR/NOT of user standard classes over the classes there are, compares two complex types by their upgraded part types ((COMPLEX) is (COMPLEX *)), and member/eql types by EQL; classes and methods are of type STANDARD-OBJECT. CLC-QEMU 32/32.
- CLC against the ANSI test suite, CLOS, streams and places (2026-12-05, D38): 19,658 passed, 15 failed (99.9%), each chapter's latest run. Zero failures now also in streams (787), packages (499), printer (737), sequences (3284), structures (1394) and pathnames (215); objects 840/1 (CLASS-04.ERROR.3 calls a writer the class does not define and expects PROGRAM-ERROR, where an undefined function signals UNDEFINED-FUNCTION), conditions 670/1, misc 739/1, environment 209/1, eval-and-compile 316/2, files 83/4 (the suite's directory contents and CLTEST: logical host), data-and-control-flow 1422/2 (DEFINE-SETF-EXPANDER.5 and DEFUN.4 need a definition inside IGNORE-ERRORS to act before forms compiled earlier in the same unit: the suite assumes its files are loaded form by form, the harness compiles each as one unit), types-and-classes 608/3. ADD-METHOD, REMOVE-METHOD, FIND-METHOD, COMPUTE-APPLICABLE-METHODS, METHOD-QUALIFIERS, ALLOCATE-INSTANCE, CLASS-NAME and (SETF CLASS-NAME) are generic functions defined at the end of clos.lisp over %-functions, which the dispatch and defining machinery call so that dispatch never dispatches; condition slot readers and writers are methods once CLOS is loaded (DEFINE-CONDITION-READER, struct.lisp). Generic functions are standard objects, and SUBTYPEP of two class names one of which is a standard class answers from the precedence list. :ARGUMENT-PRECEDENCE-ORDER orders methods; CALL-NEXT-METHOD with arguments that select other methods is an error; long-form DEFINE-METHOD-COMBINATION binds :ARGUMENTS variables (supplied-p included) to forms built from the generic function's lambda list. SLOT-VALUE and SLOT-BOUNDP return only the primary value of SLOT-UNBOUND/SLOT-MISSING. Echo streams echo a peeked character only when it is read; FINISH-OUTPUT writes a file stream's data back. Code compiled before a non-toplevel DEFSETF or DEFINE-SETF-EXPANDER stores through the expander once it exists (the undefined-function trap for |(SETF name)| evaluates the SETF); long-form DEFSETF is a full setf expansion with all its store variables. CALL-ARGUMENTS-LIMIT is 65536 (APPLY verified with 300,000 arguments). CLC host-evaluates a DEFUN under (EVAL-WHEN (:COMPILE-TOPLEVEL :LOAD-TOPLEVEL)) as written rather than its target expansion (DMC-07). CLC-QEMU 32/32.
- CLC against the ANSI test suite, make-load-form and defgeneric (2026-12-05, D38): 19,578 passed, 95 failed (99.5%), each chapter's latest run. Zero failures in arrays, cons, characters, strings, numbers (1435), reader, iteration, hash-tables, symbols (1104), structures (1394); then misc 739/1, environment 209/1, sequences 3282/2, eval-and-compile 316/2, conditions 668/3, printer 734/3, pathnames 211/4, files 83/4, packages 493/6, types-and-classes 600/11, data-and-control-flow 1412/12, streams 775/12, objects 807/34. The target's `compile-file` writes a literal object that `make-load-form` describes as its creation form, then its initialization form, and each use as `#.(loaded-object n)`; an initialization form follows its creation form at once unless it refers to an object still being created or initialized, and then waits for it (the suite's `make-load-form.order` tests, all 14). Default `make-load-form` methods for standard objects, structures and conditions signal errors; a class is written as `(find-class 'name)`. `defgeneric` signals `program-error` for unknown or repeated options, an `:argument-precedence-order` that is not a permutation of the required parameters, `&aux` or defaults in the lambda list, and macro, special operator or ordinary function names (the runtime's own placeholders in CL and DJOS-SYSTEM excepted); a method must accept the generic function's `&key` names, and a call passing a keyword no applicable method accepts signals `program-error` (cached with the effective method; generic functions without `&key` skip the check). Printing a class object no longer runs the structure printer over the class graph (it hung `make-instance.error.6`). Pathname designators exclude symbols, `merge-pathnames` follows the version rule, logical pathnames have device `:unspecific`, `directory` rejects `:up`/`:back` after `:absolute` or `:wild-inferiors`. Structure fixes: keyword constructors use fresh variables (slots named by specials, keywords or constants), typed structures with a stored-name requirement they cannot meet are errors. CLC-QEMU 32/32.
- CLC against the ANSI test suite, reruns (2026-12-05, D38): 19,386 passed, 122 failed (99.4%) over the 22 chapters, each chapter's latest run. Arrays 1290/0, cons 1722/0, characters 259/0, strings 464/0, reader 580/0, iteration 838/0, hash-tables 163/0, symbols 1104/0, numbers 1433/2, misc 739/1, environment 209/1, eval-and-compile 316/2, sequences 3282/2, conditions 668/3, printer 734/3, structures 1388/6, packages 493/6, files 83/4, data-and-control-flow 1412/12, streams 775/12, types-and-classes 598/13, pathnames 189/26, objects 647/29; pathnames, files, numbers, misc and environment not rerun since the 2026-12-04 pass. The driver's own bug: a unit's toplevel `in-package` changes `*package*` only at compile time, so the suite's run-time forms ran outside CL-TEST, and `defstruct` evaluated at run time named its functions in the wrong package (structures 357/1037 until the prelude set `*package*`, as LOAD would). Fixes: typed structures lay out the included structure's elements, then `:initial-offset`, the name and the own slots; `:predicate`, `:copier` and `:constructor` without an argument mean the default name; `(:type (vector bit))` builds that vector; metaclasses: `class` and `method` are standard classes under `standard-object`, and conditions, pathnames, generic functions and metaobjects are not `structure-object`s; `subtypep` takes classes nested in compound types and sees `(and A (not B))` empty when A is a subtype of B; arrays of element type NIL are not the empty type; printing readably uses the standard readtable's case and signals `print-not-readable` for specialized arrays and pathnames whose namestring does not parse back; `export`/`unintern` name conflicts, `import` restarts, `make-package` nickname conflicts and `delete-package` (unknown name, deleted package, users) are correctable errors; `unexport` checks accessibility; `slot-value`/`slot-exists-p` on built-in objects (crashed); `gensym`, `gentemp`, `make-symbol`, `set` type checks; `peek-char` uses the readtable's whitespace; `listen` at end of file; broadcast `file-position`/`file-string-length`; `:end` checked before `:start`; `destructuring-bind` rejects NIL as a variable; `(funcall)` under `eval`. CLC-QEMU 32/32.
- CLC against the ANSI test suite, all 22 chapters (2026-12-04, D38): a full pass in slices of ten test files, each test's name traced to the serial port (`*ansi-trace*`) so a crash names its test. Passed/failed: arrays 1290/0, cons 1722/0, characters 259/0, strings 464/0, hash-tables 52/0 (one slice lost), numbers 1433/2, misc 739/1, environment 209/1, data-and-control-flow 1411/13, eval-and-compile 311/6, files 83/4, sequences 3262/22, reader 384/17, printer 417/14, pathnames 189/26, streams 748/39, iteration 794/49, packages 459/40, types-and-classes 569/42, conditions 293/10, objects 249/35 (three slices crashed), structures 45/71, symbols 0/0 (both slices crashed); the early chapters ran before most of the fixes below. The driver missed every DEFTEST inside an `eval-when` (what `defstruct-with-tests` and `define-condition-with-tests` expand into): structures goes from 116 tests to 1395, conditions from 303 to 674. Two lost slices were a host race: `unit-object-bytes` named its object file with `random` from SBCL's initial state, the same in every process, so two compilations at once overwrote each other (now pid, time and a seeded random). Crashes fixed: `ensure-generic-function` replaced ordinary functions such as `car` (now an error, as for macros and special operators; congruence and keyword checks); `(setf symbol-plist)`, `makunbound`, `slot-makunbound` on non-symbols or built-in objects. Also: `defclass`, `defpackage` and LOOP syntax errors are `program-error`s; `add-method`/`remove-method` return the generic function and check congruence and ownership; `find-method` checks the specializer count; `standard-object`, `structure-object`, generic functions and conditions get their own metaclasses (a `condition-class`), and `subtypep` takes a properly named class as its name; exact `subtypep` between array types; `(eql x)` types compare by `eql`; `coerce` checks its result; `type-of` of positive integers and anonymous classes; `deftype` bodies in a block; `restart-case` sees through macros; leftmost of several condition initargs; `*print-readably*` ignores `*print-level*`/`*print-length*`; the `*print-circle*` scan stops where the printer stops, and logical blocks label shared lists; `print-unreadable-object` spacing; arrays past the print level print as `#`; `*read-suppress*` for lists, `#'`, `#*`, `#\`; `1/0` and `#:a:b` are reader errors; `macrolet` expanders see enclosing symbol macros; LOOP `with ... and` binds in parallel and multiple `initially` clauses keep their order; `incf`/`decf` evaluate the delta before reading the place; `find`/`position` stop at the first match; `map-into` sets the fill pointer; composite streams report their components' element type. A target probe of about 70 of these forms matches SBCL except where SBCL itself differs from the suite. CLC-QEMU not yet rerun after these changes.
- CLC against the ANSI test suite, more chapters (2026-12-04, D38): cons 1722 passed, 0 failed (now with the tests the suite's own macros define); characters 259/0; data-and-control-flow 1408 passed, 18 failed (8 use a setter defined after compile time, as rt evaluates tests at run time; `apply.4` expects SBCL's argument limit). Tests carrying rt's note `:nil-vectors-are-strings` are not run (vectors of element type NIL are not strings in CLC). Fixes: a non-local `go` set no value count, so an `unwind-protect` it passed through saved garbage (hung); local `(setf f)` functions (environment lookup by `equal`); `psetf`/`psetq` evaluate each place's subforms then its value, left to right, and `psetq`/`multiple-value-setq` handle symbol macros; nested `(values ...)` places take one value each; `ecase`/`ccase` treat `t` and `otherwise` as keys; only the first `:allow-other-keys` argument counts; `defvar`/`defparameter`/`defconstant` record documentation; `type-of` of packages, non-simple arrays, generic functions and non-standard characters; calling a macro or special operator name signals `undefined-function`; `(funcall)` signals `program-error`; `values-list` checks for a proper list. CLC-QEMU still 32/32.
- CLC against the ANSI test suite, cons chapter (2026-12-03, D38): `clc-ansi.lisp` compiles a chapter of the ANSI CL test suite (`rt.lsp`, the auxiliary files, the chapter's test files; DEFTESTs, and the suite macros that expand into them, become calls of a target runner that compares with rt's `equalp-with-case`) into one unit, in slices of test files, and boots it. The suite's other forms are also evaluated on the host first, since its macros call its functions while expanding. Cons chapter: 1638 passed, 0 failed (every DEFTEST outside feature conditionals). Fixes it needed: implicit blocks in `flet`/`labels` functions, macro bodies (`defmacro`, `macrolet`), long `defsetf` and `define-setf-expander`; destructuring `&whole`; host evaluation of macro bodies routes only call positions of the environment-taking functions (`macroexpand`, `typep`, `subtypep`, `macro-function`, `upgraded-array-element-type`, ...) to CLC's versions, leaving quoted data and backquote templates alone; literal bit vectors, arrays, pathnames and classes nested in quoted data are rebuilt by code; iterative `append` (2048 arguments exhausted the arena); `nthcdr`/`last` stop at the end of the list (bignum counts); dotted lists and type errors in `last`, `butlast`, `nbutlast`, `ldiff`, `getf`, `get-properties`, `make-list`; `remf` expands in its environment and evaluates the indicator before reading the place; `(setf fourth)` to `(setf tenth)`; `tree-equal` returns a boolean. All 22 chapters (about 17,600 tests) compile on the host.
- CLC iteration and evaluation (2026-12-03, D38): `clc-tests/iteration.lisp` (101 forms: destructuring and parallel LOOP clauses, every accumulation and termination clause, hash-table and package iteration, DO/DOLIST/DOTIMES, macro lambda lists, `&environment` with `macrolet` and `symbol-macrolet`, `macroexpand`, `compile`, `eval` of every special form) matches SBCL. LOOP `for ... and ...` clauses now step in parallel (each later clause saw the earlier clauses' new values). The fourteen COMMON-LISP symbols nothing in the runtime referred to (declaration identifiers, optimize qualities, documentation types) now exist, so the package has its 978 external symbols. Host-evaluated macro bodies use CLC's `macroexpand` inside backquote commas as well.
- CLC CLOS protocols and conditions (2026-12-03, D38): `clc-tests/clos2.lisp` (96 forms: initialization protocol and its methods, `reinitialize-instance`, `change-class` with `update-instance-for-different-class`, class slots, default initargs, multiple dispatch, built-in method combinations with `:most-specific-last`, `call-next-method` with arguments, `no-applicable-method`, `slot-unbound`, `slot-missing`, class redefinition updating instances, `define-condition` with reports and default initargs, nested handlers) matches SBCL. `unbound-slot` has a report; `documentation` returns a generic function's `defgeneric` documentation.
- CLC symbols and syntax (2026-12-03, D38): `clc-tests/symbols.lisp` (69 forms: package operations, symbol printing under the print variables and readtable cases, reader syntax and errors, readtable and dispatch macros, `*print-circle*`, rank-0 arrays) matches SBCL. Symbols whose names are potential numbers (CLHS 2.3.1.1, such as `1+X`) are printed escaped; a rank-0 array was taken for a vector (`vectorp`, `stringp` and `length` tested only that the dimensions had no second element) and prints as `#0A5`.
- CLC floats (2026-12-03, D38): `clc-tests/floats.lisp` (40 forms: float printing and reading at the format limits, `~F`/`~E`/`~$`, irrational and complex functions, bignums and ratios, sequence functions on adjustable, fill-pointer and displaced arrays) matches SBCL; forms whose last digit the standard leaves open compare to a tolerance. `~F` with D fraction digits rounds the float's exact value, ties up (SBCL's rule, checked on 15,000 random floats; previously the shortest printed digits were rounded, so `(format nil "~,2F" 2.675d0)` gave "2.68"), and prints "3." for D = 0. The shortest-digit printer no longer overflows on the largest floats. `expt` with an integer power squares for every base (a complex rational base gave an error) and complex `sqrt` uses the closed formula in double precision.
- CLC conformance corpora (2026-12-03, D38): `clc-tests/conformance.lisp` (100 forms: sequence keywords, arrays, numbers, characters, strings, restarts, FORMAT and LOOP) and `clc-tests/forms.lisp` (95 forms: special forms, binding, multiple values, reader, printer variables, lists, symbols, the correctable-error macros) match SBCL; forms whose results the standard leaves to the implementation (backquote's representation, `sxhash`, `union` order, generalized booleans) test a property instead. Fixed: a local `return-from` or `go` out of a block or tagbody that a closure also exits left that construct's unwind entry on the chain (it hung `restart-case` inside `loop`); the code generator now records the entries it has pushed and a local exit past one restores the chain head from it. `ecase`/`etypecase`/`check-type` called undefined helpers; `check-type`, `ccase`, `ctypecase` now offer `store-value` and `assert` offers `continue`. A condition's report is now taken in class precedence order (`simple-type-error` reported with `type-error`'s). Bare `signed-byte` and `unsigned-byte` are type specifiers. `clc-tests/objects.lisp` (86 forms: `defstruct` options, the stream types, `print-object`, `setf` places, `deftype`, symbol macros) matches SBCL; `(setf ldb)` and `(setf mask-field)` added. The ANSI test suite driver (`clc-ansi.lisp`) is written but has not been run.
- CLC method combinations and environment (2026-12-03, D38): long-form `define-method-combination` (method groups by qualifier pattern or predicate, `:order`, `:required`, `:arguments`, `:generic-function`, combination options); `clc-tests/combination.lisp` (40 forms, the CLHS examples among them) matches SBCL. A probe of SBCL's 908 external CL symbols with a definition found the missing ones; added `defpackage`, `do-symbols`/`do-external-symbols`/`do-all-symbols`, `with-package-iterator`, `with-hash-table-iterator`, `define-modify-macro`, `define-setf-expander`, `get-setf-expansion`, `define-compiler-macro`, the bit-array functions, universal and internal time, `sleep`, `time`, `trace`/`untrace`, `step`, `apropos`, `provide`/`require`, the implementation and machine queries, `room`/`ed`/`inspect`/`dribble`/`disassemble`, `make-load-form-saving-slots`, the REPL variables and the call/values limits (`clc-runtime/environment.lisp`); `defsetf` now also installs its expander at load time, so it works under `eval`. Literal bit vectors and other specialised arrays are rebuilt from their contents. `clc-tests/environment.lisp` (45 forms) matches SBCL.
- CLC pretty printer (2026-12-03, D38): `clc-runtime/pprint.lisp`: `pprint-logical-block` (with `pprint-pop`, `pprint-exit-if-list-exhausted`, per-line prefixes, `*print-length*`/`*print-level*`/`*print-lines*`), `pprint-newline`/`-indent`/`-tab`, `pprint-fill`/`-linear`/`-tabular`, pprint dispatch tables, and the format directives `~<...~:>`, `~:@>`, `~_`, `~I`, `~:T`. The standard table's 25 functions (call forms, data lists, `let`, `defun`, `flet`, `case`, `do`, `defmethod`, `setq`, ...) were written as portable Lisp and checked on the host against SBCL's own at margins 6-110 (4200 layouts) before going into the runtime. `clc-tests/pprint.lisp` (39 forms, most printing at several margins) matches SBCL. The harness now evaluates host forms with standard printer variables and accepts multi-line results. Literal multidimensional arrays in compiled code are rebuilt with `make-array`; `equal` and EQUAL hashing no longer call `pathnamep` before pathnames.lisp is loaded.
- CLC CLOS, types and files (2026-12-03, D38): `clc-runtime/clos.lisp` (classes, generic functions, standard and operator method combinations, `make-instance` protocol, `change-class`, `reinitialize-instance`, `print-object`, `with-slots`), `subtypep.lisp` and `pathnames.lisp` join the runtime. New corpora match SBCL: `clc-tests/clos.lisp` (92 forms), `types.lisp` (85 forms of `subtypep`/`typep`), `files.lisp` (41 forms: parsing, merging, wildcards, logical pathname translation, `open` with every `if-exists`/`if-does-not-exist` case, `file-position`, `load`, `compile-file`, rename and delete). Bugs found: negating `most-negative-fixnum` inside the fixnum-to-bignum conversion and the integer printer recursed forever, `typep` passed an extra argument to `deftype` expanders, `(setf (apply #'f ...))` was not a place.
- CLC eval (2026-12-03, D38): `eval` and `compile` run on the target (`clc-runtime/eval.lisp`): an evaluator over lexical environments whose closures are ordinary functions, special bindings through `progv`, `block`/`tagbody` through `catch`. Macros now exist on the target: `macros.lisp` and `loop.lisp` are compiled twice, first for the host only (defining the compiler's macros), then at the end of the runtime for the target only, where their compile-time helpers become load-time code and each `defmacro` installs its expander (function cell plus flag 8); later `defmacro`s install theirs in place. Each open-coded primitive also gets a function (`primitive-function-forms`). Quoted data read by the host has its quasiquote structures expanded, as the target reader does. `clc-tests/eval.lisp` (66 forms: lambda lists, closures, non-local exits, dynamic binding, local macros and symbol macros, `defun`/`defmacro`/`defvar` at run time, `setf` functions, `compile`, error conditions) matches SBCL; `CLC-QEMU` 6 checks pass. Also fixed: `macro-lambda` flattened a nested `(&rest x)` pattern, dotted destructuring patterns failed the length check, and `(setf fdefinition)` had no target setter.
- CLC (2026-12-03, D38): the full CLC runtime (19 files in `clc-runtime/`) compiles to one unit and loads on the target. `CLC-QEMU` (now in `run-tests.lisp`) runs `clc-tests/core.lisp` (76 forms: special forms, closures, multiple values, non-local exits, dynamic binding, setf) and `clc-tests/library.lisp` (117 forms: lists, sequences, strings and characters, bignums, ratios, floats and transcendental functions, complexes, hash tables, format, printer, reader, structures, conditions and restarts, loop); every form's printed values match SBCL's. Each form is guarded, so an error is reported as `ERROR message` and the run continues. Bugs the corpus found: `(SETF GETF)` and `REMF` missing, logical operations on bignums (now a fixnum fast path with a generic fallback), a misparenthesised `decimal-float-digits`, condition readers by fixed slot index, report functions not inherited through secondary parents, `read` not consuming the whitespace after a token, `#\Name` reading its second character twice, `~F` rounding the binary value instead of the printed digits, one-ulp errors in `exp` and in `log` with a rational base.
