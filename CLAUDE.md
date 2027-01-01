# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

DJOS is a 64-bit x86-64 Lisp OS modeled on SBCL, written in Lisp down to the metal (no C, no external assembler). The repo holds a Markdown design spec (`README.md` at the root, the other documents in `docs/`) and a growing implementation (CLC, a Common Lisp compiler that also runs on the target; the UEFI kernel; generational GC; the genesis runtime with its listener, drivers and storage) that follows the milestones in `docs/STRATEGY.md`. The assembler is LAP, in the sibling repo `D:\repositories\lap` (`../lap/`); LAP may be extended as needed. This directory is a git repository (branch `main`); LAP is a separate repository.

## Build, run, test

Requires SBCL with Quicklisp and fiveam; QEMU + OVMF at `C:/Program Files/qemu/` for the QEMU suites (`*qemu*` / `*firmware*` in `clc-test.lisp`), and on Windows the Windows Hypervisor Platform feature for QEMU's default accelerator, WHPX (or set `DJOS_QEMU_ACCEL=tcg`). Within one process the QEMU suites share temp ESP directories, so don't start two test runs at once; `run-tests.lisp` gives each of its parallel children its own TEMP.

```powershell
sbcl --non-interactive --load build.lisp     # build/genesis/djos-genesis{,-selfhost}.{img,vhdx} (CLC genesis disks)
.\run-qemu.ps1 [-Headless] [-FastBoot] [-HttpPort N] [-SerialPort N] [-Facecam] [-CaptureCard]   # boot the listener disk (D97): CLC runtime + compiler from the initrd, listener on the
                                             # window and COM1 (this terminal); 2 GiB, NIC, data disk at /data/; ./run-qemu.sh on Linux/macOS;
                                             # ASDF, UIOP and the Quicklisp client are loaded
.\run-hyperv.ps1 [-SelfHost] [-Network] [-Facecam] [-CaptureCard] [-Window]   # the same disk (or the self-host disk) in a Hyper-V gen 2
                                             # VM, input via the terminal (COM1 relay); -Network adds an adapter on the Default Switch
                                             # (NetVSC); VM off when the boot ends (-Genesis is still accepted, a no-op)
.\test-hyperv-genesis.ps1                    # (elevated) the CLC runtime's StorVSC and synthetic keyboard in a Hyper-V VM (own VM, temp disks)
.\test-hyperv-network.ps1                    # (elevated, internet) NetVSC: DHCP, DNS, HTTP, then quickload onto StorVSC (own VM)
.\test-hyperv-pcid.ps1                       # (elevated) 4 CPUs: PCID (a skip where Hyper-V hides it), the boot heap layout,
                                             # busybox processes serially and four at once (own VM); -Compatible: in processor
                                             # compatibility mode, without AVX and 1 GiB pages (D243)
sbcl --non-interactive --load make-data-disk.lisp   # data/djos-data.vhdx (run scripts do this when missing)
sbcl --non-interactive --load make-memory-disk.lisp # data/djos-memory.vhdx: the chatbot's vectors, minions and personas (D229)
sbcl --non-interactive --load make-model-disk.lisp --eval '(defparameter cl-user::*gguf-source* "model.gguf")'
                                             # data/djos-model.vhdx: a GGUF file as a disk, DJOS's *active-model* (D241)
sbcl --dynamic-space-size 4096 --non-interactive --load make-image-disk.lisp   # build/image/djos-image.{img,vhdx}: an image-only
                                             # disk from data/djos-data.vhdx's \djos.core (D99; run-qemu.ps1 -Image)

# the host suites in order: CONSTANTS, GC-SIM, GC-GEN-SIM, SYSRAW, DISK, then CLC in 5 shards side by side
# (for speed); then the QEMU suites side by side in child SBCLs, output prefixed [GROUP]: CLC-QEMU in 5 shards (SUITE#K-N, the
# Quicklisp tests together in the first, the others dealt round-robin) | with --selfhost one child per
# CLC-SELFHOST test.  Each child has its own TEMP and its own fixed QEMU ports
# (env DJOS_QEMU_PORT_OFFSET; a test's fixed port goes through djos-kernel::qemu-port).  Each prints
# "SUITE NAME: N s".
sbcl --noinform --non-interactive --load run-tests.lisp --end-toplevel-options [--no-qemu] [--windows] [--lap] [--selfhost] [--ansi] [--serial]
# --no-qemu skips the QEMU suites; --windows runs CLC-WINDOWS (elevated, Mount-VHD, chkdsk); --lap runs LAP's suite;
# --selfhost adds CLC-SELFHOST (the target compiles CLC, its runtime, kernel and disk to fixed points;
#   its longest test, runtime-build-fixed-point, about 3 min alone under WHPX); --serial runs all the
#   shards in separate child processes, one after another.
# --ansi adds CLC-ANSI in 8 shards (about 5 min): the ANSI test suite of the checkout named by the environment variable
#   ANSI_TEST (https://gitlab.common-lisp.net/ansi-test/ansi-test), in slices of 100 KB of source a boot
# a compiler WARNING in a test system fails the run (REFUSE-WARNINGS), and so does a suite without results
# --accel NAME picks QEMU's accelerator (djos-kernel:*qemu-accelerator*, env DJOS_QEMU_ACCEL): whpx is the
#   default on Windows (CLC-QEMU takes about 30 min, its slowest shard; under tcg far longer), tcg elsewhere
# --smoke (.\smoke.ps1, ./smoke.sh) runs only CLC-SMOKE: one boot, under a minute, exit code 0 and "SMOKE GREEN" when heap and
#   collector, a static ELF, a PE with window callbacks and the power off work.  For the inner loop; it does not replace the
#   affected tests before a commit
# filter noise: | ? { $_ -notmatch '^\[GC' } | ? { $_ -match 'Did |Fail:|rror|Unexp' }
```

`run-tests.lisp` re-launches itself in a child SBCL with a 4 GiB heap, and hardcodes `D:/repositories/lap/` and `D:/repositories/djos/` in the ASDF registry.

**One suite or test:** load the system, then `(fiveam:run! 'name)` in its package. Never use `fiveam:run-all-tests`.

| System | Package | Suites |
|---|---|---|
| `djos-constants/test` | `DJOS-CONSTANTS-TEST` | `CONSTANTS` |
| `djos-gc-sim/test` | `DJOS-GC-SIM-TEST`, `DJOS-GC-GEN-SIM-TEST` | `GC-SIM`, `GC-GEN-SIM` |
| `sysraw/test` | `DJOS-SYSRAW-TEST` | `SYSRAW` |
| `djos-disk/test` | `DJOS-DISK-TEST` | `DISK` (disk builders, VHDX, data disk, keymaps, font) |
| `djos-clc/test` | `DJOS-CLC-TEST` | `CLC` (host), `CLC-QEMU` (boots QEMU), `CLC-SELFHOST` (opt-in), `CLC-ANSI` (`--ansi`; `clc-ansi.lisp`), `CLC-WINDOWS` (opt-in), `CLC-SMOKE` (`--smoke`; `clc-smoke.lisp`) |

Probes of the kernel itself are CLC-QEMU tests (`kernel-probes`, `kernel-stops`, `kernel-lock-sections`, ...): `(run-target forms)` boots a runtime with the forms and compares what they print; `listener-session` (clc-genesis-session.lisp) types at a listener disk. A harness function that boots a guest uses `start-qemu`/`stop-qemu` (clc-test.lisp): they wait until Windows can commit the guest's memory and as much again (at most 8 GiB), start guests one at a time across test processes (a named mutex), and report QEMU's own error if it gives up. A serial port QEMU waits on goes through `start-qemu`'s `:serial-port`, never `wait=on` in the arguments: such a guest claims its memory only once connected. After changing the kernel lock, the stop of the world or `hashtables.lisp`, run the stress tests in `clc/clc-stress.lisp` with `DJOS_STRESS_SECONDS=60` or more (default 10; `DJOS_STRESS_SEED` varies them). Write host-side probe forms in package `DJOS-CLC-TEST`, not CL-USER: the user's CL-USER shadows `let` and `+`. Since D97 there is no KERNEL, OS-QEMU or COMPILER suite: the old cross-compiler, its OS session, the cold image and warm load, library FASLs and D37's images are gone (git history has them).

## Spec documents

`README.md` has the reading order, the dependency table and the canonical shared constants (each constant is defined in one document; changing one means updating every document that cites it and bumping the affected compatibility hash). **`docs/DECISIONS.md` is authoritative**: where a document and DECISIONS.md disagree, fix the document. DECISIONS.md is an index: the decisions D1-D43 and the validation record live in `docs/decisions/`, one file per subject, and the index keeps the old section numbers so citations like "DECISIONS.md D38" still resolve. A new decision takes the next D-number, goes in the file for its subject and gets a row in the index. After each verified implementation step, add a bullet at the top of the matching `docs/decisions/validation-*.md` file (DECISIONS.md section 5 lists them; newest first, dated).

`docs/GETTING-STARTED.md` and `docs/LOADING.md` are user guides (booting the listener disk; how it loads, compiling and loading programs). Keep them in step when run-script options, build outputs or loader messages change.

## Architecture

The `clc*.lisp` sources and `lap-target.lisp` are in `clc/`, including the host test harness, the `kernel*.lisp` sources in `kernel/`, and the collector's host simulators (`djos-gc-sim`) in `gc-sim/`. `djos-clc.asd`, `clc-runtime/` and `clc-tests/` remain at the repository root.

- **`constants.lisp`** (`DJOS-CONSTANTS`): lowtags, widetags, NIL/T addresses, static base. Shared by CLC, the kernel, simulators and tests. It also holds the layouts the kernel, CLC and the runtime share (plists with a lookup each). `kernel.lisp` imports them, CLC's codegen derives its thread-block constants from them, and the runtime writes them as `#.(djos-constants:...)`, so its code holds the same immediates; a change to a layout is checked by comparing the kernel images and runtime units before and after (constants test `layouts`). The target has `DJOS-CONSTANTS` because `constants.lisp` is the compiler's first source file.
- **`sysraw.lisp`**: machine-code templates for SYS-RAW intrinsics (e.g. `:card-mark`), golden-bytes tested.
- **Kernel** (`kernel/`: `kernel.lisp` and the `kernel-*.lisp` files: boot, paging, interrupts, threads and SMP, ring 3, system calls, GC): before changing any of it, or runtime code that maps memory, takes the kernel lock or handles interrupts, read `docs/notes/kernel.md`. Always:
  - The heap must never hold code (static space and the arena are no-execute); code memory comes from `%code-allocate`.
  - A kernel service that touches shared state must take `:klock`; Lisp takes it only through `%with-kernel-lock`, whose body may allocate but must not yield, wait, block or touch a memory region, and hash tables through `with-table-section`, whose body must not allocate or signal either (D189). A trap inside a section stops the system (D190).
  - Never hold an interior heap pointer across `:klock`: the waiting thread can be parked and the object moved.
  - Raw interrupt handlers never touch the device; the driver's thread does.
  - Anything that can leave stale ring-3 TLB entries must move `:tlb-generation`.
  - Tests that recurse into the stack guard on purpose set the thread's `:stack-limit` to 0.
  - UEFI CHAR16 data must be 2-aligned: keep `(:align 8)` before such labels. LAP's `(push imm)` sign-extends imm8.
  - `direct-loader.lisp` (D239, `run-qemu.ps1 -FastBoot`) stands in for UEFI firmware in QEMU and has only the boot services the kernel uses: a new one the kernel calls must be added there (test `direct-loader`).
  - `font.lisp`, `fonts/console.font` (10x20) and `fonts/window.font` (8x16, Win32 windows) are generated by `tools/mkfont.py`; do not edit them.
- **Disk builders** (`disk/`; system `djos-disk`, package `DJOS-DISK-IMAGE`; suite DISK): **`disk-image.lisp`** (GPT + FAT32 writer/reader, no external tools; output is a pure function of its inputs; names that aren't upper-case 8.3 get VFAT long-name entries; portable: the target compiles it to write its own disk), **`vhdx.lisp`** (VHDX), **`data-disk.lisp`** (the data disk as a sparse disk; `make-data-disk.lisp`), **`memory-disk.lisp`** (the chatbot's memory, D229; `make-memory-disk.lisp`), **`model-disk.lisp`** (a GGUF file as a disk, D241; `make-model-disk.lisp`), and **`elf-image.lisp`** (`DJOS-ELF-IMAGE`, ELF files for the ring-3 tests).
- **CLC, self-hosting and genesis** (the only compiler for the target; `clc/`, `clc-tests/`): before changing the compiler, the test harness, macros or the boot's file split, read `clc/CLAUDE.md`. Always:
  - Conversion must not decide closure or exit questions; analysis must not call `gensym`. Check a compiler refactor by comparing COFF bytes before and after.
  - Host packages shadow `LET` with `DJOS-LET:LET`: write `cl:let` where CLC means the symbol itself. `*host-to-target-packages*` must stay one-to-one.
  - Runtime toplevel forms run in `*runtime-files*` order: load-time code must not call functions from later files (guard with `fboundp`). Genesis code must not call a function a warm module defines.
  - A helper function a macro expander calls must exist on the host and on the target: define it once, in `(eval-when (:compile-toplevel :load-toplevel :execute) ...)`.
  - Corpora share package `DJOS-CL-USER`: don't reuse a name another corpus defines differently.
  - A `defun` named like a `defstruct` accessor silently replaces the accessor.
- **Images** (`save-lisp-and-die`, image and executable disks): before changing them, read `docs/notes/images.md`. Always: a runtime file whose variables hold per-boot machine state (DMA addresses, devices, mounts) must list them in `*boot-state*`.
- **Runtime drivers** (network and NetVSC, block devices, FAT32, NVMe, StorVSC, LFS, ACPI, threads): see `clc-runtime/CLAUDE.md`, loaded when working in `clc-runtime/`.
- **NT drivers** (`clc-runtime/nt.lisp`, M10): before changing them, read `docs/notes/nt-drivers.md`. Always: driver sections are never writable and executable both.
- **Quicklisp and ASDF** (`clc/clc-quicklisp.lisp`, `ql-djos*.lisp`): before changing them, or file-stream buffering, read `docs/notes/quicklisp.md`.

## Runtime conventions the code depends on

- Tagging: fixnum = value<<1; lowtags instance 3, list 7, fun 11, other 15; characters are immediates `code<<8 | widetag`.
- Calling convention (implemented, narrower than REGISTERS.md): at most 6 arguments in RDX, RDI, RSI, R9, R10, R11 (callee spills the last three to frame slots on entry); result in RDX; compiled expressions leave their value in RAX; RCX/R8 scratch; callee may clobber everything except RBP/RSP and R12-R15. R12 = biased card-table base (card byte = R12 + addr>>9), R13 = the running thread's block (THREADS.md 3, D45; `*thread-fields*` in constants.lisp: cons region free/end at [R13]/[R13+8], `self` +#x40, `lisp_thread` +#x48; CLC's unwind chain head at +#x50 (`catch_block`), binding chain head at +#x38 (`binding_sp`), values buffer at +#x7800; single stepping's fields +#x130..+#x170, D196; TLS cells from +#x180, D45 step 3 (D135: fields `interrupt` +#x100, `interrupt_mask` +#x104, `interrupt_rip` +#x108; `interrupt-thread` runs asynchronously, delivered at a timer tick or VEC_IPI_INTERRUPT #xF3 only where the scheduler could preempt, through static root 16 and `:interrupt-entry`; `without-interrupts` raises the mask): CLC reads and sets specials through `clc-special-ref`/`-set` and the symbol's TLS index in its header's high 32 bits, assigned on first binding from the counter at static base + 8192; DEFVAR/DEFPARAMETER/SET/BOUNDP use the thread's value, not the global cell), R14 unused (still reserved), R15 = boot-heap pointer. Thread 0's 32 KiB block comes from the boot heap.
- Console block at static base + 4096 (`*console-fields*` in constants.lisp). Messages before ExitBootServices must use `:uart-puts`; the console block doesn't exist yet.
- Allocation/GC: conses bump [R13] up to [R13+8], a zeroed 64 KiB chunk of the nursery's cons half (slow path `:generic-alloc-trap` → `:cons-refill`, else `gc-collect`; roots = the running stack from RSP to the thread's `control_stack_high`, then every thread's TLS, values buffer and saved stack). Vectors, strings and closures come from `:vector-alloc` in the second half of the nursery (objects larger than half the nursery go straight to generation 3); objects up to 16 KiB are bumped without the kernel lock from the thread's vector region at [R13+#x10]/[R13+#x18] (`:boxed-free`/`:boxed-end`, D63), which always parses as its objects then one zero-filled simple-vector filler, and which a nursery collection empties. GC state block at `+static-base+`+128 (+56 is the collection count, which includes the boot self-test collection, so tests compare `(gc-count)` deltas), then the generation table, 64 bytes per generation 0-4 (arena regions `[2U][4U][4U][10U][10U]`, U = arena/32; triggers per half U/4, U/4 and 2.5U, which leave room for a whole cascade, D169; heap exhaustion: after a major collection over 3U (soft) the kernel raises interrupt field `:heap-low` and sets the thread's `:stack-limit` to -1, so the next function entry reaches `:clc-stack-exhausted`, which signals `HEAP-EXHAUSTED` (error code 9, a STORAGE-CONDITION); past 4U (hard) it halts with `arena exhausted` and diagnostics). Cards: 0 dirty, 1 clean, 2/3 only during a collection. Test primitives: `gc`, `gc-count`, `gc-verify`, `generation-of`, `generation-count`, `generation-bytes`.
- Function values are heap closures (lowtag 11, header `:closure`, element 0 = raw entry, then captured values; entry at `[closure+5]`). Captures are by value except variables both assigned and captured, boxed in conses by `box-captured-variables`.
- Tail calls (D46) must stay proper everywhere: code may loop by recursion. CLC: `*tail*` marks tail position (IF, PROGN, LET without specials, local BLOCK); `emit-tail-call` moves the arguments over the caller's and jumps, so every call that returns restores RSP from its frame (`set-rsp`), never by popping, and in one instruction (through R11): RSP must never stand above words still in use, even for one instruction, since an interrupt's frame lands right under it. `%apply` and MULTIPLE-VALUE-CALL use `emit-tail-call-counted`. Generic function dispatch and method combination, and the CLC interpreter (`eval-body`, `block-exit-possible-p`) keep their last calls tail calls. Corpora `tail-calls` and `tail-calls-dispatch` loop a million and 300,000 deep; the host evaluates corpus forms on a 1 GiB-stack thread (`call-with-host-stack`), since SBCL does not tail-call everywhere DJOS does.
- GC forwarding: header = `(widetag :forwarding-marker)`, word 1 = new descriptor; a lookup keeps the incoming reference's lowtag (a closure under construction is referenced through an other-pointer).
- Pseudo-atomic (D45 step 4): `[R13+#x30]` (`:pseudo-atomic-depth`) is not zero while the thread is in a section. CLC's `pa-begin`/`pa-end` set and clear its top byte, so such sections must not contain each other (D234); leaving calls `GENERIC-PA-YIELD` if a switch was deferred. Any CLC code that holds an untagged or interior heap pointer or a float in XMM, bumps the cons region, or does a store plus its card mark must be inside one pseudo-atomic section, because a thread can be preempted at any other instruction and another thread's collection moves objects. `%with-kernel-lock` counts in the low bytes, so its section may contain others. The deferred switch is a field of its own (`:preemption-pending`). Other threads' stacks and every values buffer are ambiguous roots (rewritten only when they designate an object start; no pinning).

## Editing conventions

- LF line endings (a few older files have stray CRLFs); keep each file consistent.
- Adding a CLC primitive: a `defprim` in clc-codegen.lisp (a kernel routine it calls needs an entry in `*kernel-exports*`), and a CLC-QEMU check.
- LAP quirks: no `neg` or `jns`; `movzx` only in register form; hex literals can't contain `_`; `(:type ...)` is rejected by plain `assemble`; `:weak` is unimplemented. The on-target COFF loader handles one section and REL32 relocations only (no absolute data relocations).
- Lisp style (host-side Lisp, not the runtime's CL names, and not LAP forms): predicates end in `?`; `!` only for irreversible actions; `GET-` prefix for CLOS readers; `:read-only` defstruct slots and `:reader`-only defclass slots unless mutation is intended.
- In both compiler and runtime Lisp, reserve a leading `%` for functions with unusual preconditions the caller must know. Document those requirements. Internal visibility alone does not qualify; variables and constants do not take this prefix.
- Don't name a local function after a CL symbol (`directory`): SBCL's package lock refuses it when the host loads the core (it loads the runtime's forms, e.g. LFS).

## Rules for new code

Host tests in `clc/clc-source-rules.lisp` keep those marked (tested) for the runtime.

- Look for an existing function before writing one, and extract a shared one instead of copying (tested: no two functions with the same body). Don't wrap a function only to rename it.
- Delete what nothing uses (tested), also when your change is what made it unused.
- One docstring for each definition (tested). It says what the code does not: a contract, a unit, a reason. A comment that repeats the code, the docstring or a constant's name goes; history belongs in git and `docs/decisions/`, not in headers.
- Don't guard against errors that cannot happen. Where work must go on after one that can, use `reporting-errors`; `ignore-errors` only for an error that says nothing new (tested: a new one must raise `*most-ignored-errors*`).
- A number from Windows, Linux or a device's manual gets a constant with its official name (tested for control styles and storage results).
- A test checks a guest's output with `has` and `lacks` (clc-test.lisp), and shows it with `text-tail` or `text-from`; no local copies.
- A test waits for what it needs, with a limit, and not for a fixed time. `sleep` is for a test of time itself, for showing that something does *not* happen, and inside such a wait.
