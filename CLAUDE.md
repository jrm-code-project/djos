# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

DJOS is a 64-bit x86-64 Lisp OS modeled on SBCL, written in Lisp down to the metal (no C, no external assembler). The repo holds a Markdown design spec (`README.md` at the root, the other documents in `docs/`) and a growing implementation (cross-compiler, UEFI kernel, generational GC, OS session, storage drivers) that follows the milestones in `docs/STRATEGY.md`. The assembler is LAP, in the sibling repo `D:\repositories\lap` (`../lap/`); LAP may be extended as needed. This directory is a git repository (branch `main`); LAP is a separate repository.

## Build, run, test

Requires SBCL with Quicklisp and fiveam; QEMU + OVMF at `C:/Program Files/qemu/` for the QEMU suites (`*qemu*` / `*firmware*` in `kernel-test.lisp`), and on Windows the Windows Hypervisor Platform feature for QEMU's default accelerator, WHPX (or set `DJOS_QEMU_ACCEL=tcg`). All QEMU suites share temp ESP directories, so don't boot two QEMU test runs of the same kind at once.

```powershell
sbcl --non-interactive --load build.lisp     # build/djos.img (GPT+FAT32 ESP), build/djos.vhdx, build/esp/EFI/BOOT/BOOTX64.EFI,
                                             # build/cold/djos-cold.{img,vhdx} (cold image + \warm.bundle),
                                             # build/genesis/djos-genesis{,-selfhost}.{img,vhdx} (CLC genesis disks), build/lib.fasl
.\run-qemu.ps1 [-Headless]                   # boot in QEMU+OVMF; ./run-qemu.sh on Linux/macOS
.\run-qemu.ps1 -Genesis                      # boot the genesis disk: CLC runtime + compiler from the initrd, listener on COM1 (this terminal)
.\run-hyperv.ps1 -Genesis [-SelfHost]        # the same disk (or the unattended self-host disk) in Hyper-V; use -Name DJOS-Genesis
                                             # to keep the default DJOS VM untouched
.\run-hyperv.ps1                             # boot in a Hyper-V gen 2 VM; input via the terminal (COM1 relay); -Window also opens vmconnect
.\run-hyperv.ps1 -Cold                       # boot the cold image in Hyper-V: cold load, then warm load; output on COM1, VM off at the end
.\test-hyperv.ps1                            # (elevated) data-disk tests in a Hyper-V VM
sbcl --non-interactive --load make-data-disk.lisp   # data/djos-data.vhdx (run scripts do this when missing)

# all suites, in order: CONSTANTS, GC-SIM, GC-GEN-SIM, SYSRAW, COMPILER, OS, CLC, then KERNEL, OS-QEMU and CLC-QEMU (boot QEMU)
sbcl --noinform --non-interactive --load run-tests.lisp --end-toplevel-options [--no-qemu] [--windows] [--lap] [--selfhost]
# --no-qemu skips the QEMU suites; --windows runs WINDOWS (elevated, Mount-VHD); --lap runs LAP's suite;
# --selfhost runs CLC-SELFHOST (the target compiles CLC with itself to a fixed point, ~15 min under TCG)
# --accel NAME picks QEMU's accelerator (djos-kernel:*qemu-accelerator*, env DJOS_QEMU_ACCEL): whpx is the
#   default on Windows (CLC-QEMU 77 s against ~25 min under tcg), tcg elsewhere
# filter noise: | ? { $_ -notmatch '^\[GC' } | ? { $_ -match 'Did |Fail:|rror|Unexp' }
```

`run-tests.lisp` re-launches itself in a child SBCL with a 4 GiB heap, and hardcodes `D:/repositories/lap/` and `D:/repositories/djos/` in the ASDF registry.

**One suite or test:** load the system, then `(fiveam:run! 'name)` in its package. Never use `fiveam:run-all-tests`.

| System | Package | Suites |
|---|---|---|
| `djos-constants/test` | `DJOS-CONSTANTS-TEST` | `CONSTANTS` |
| `djos-gc-sim/test` | `DJOS-GC-SIM-TEST`, `DJOS-GC-GEN-SIM-TEST` | `GC-SIM`, `GC-GEN-SIM` |
| `sysraw/test` | `DJOS-SYSRAW-TEST` | `SYSRAW` |
| `djos-compiler/test` | `DJOS-COMPILER-TEST` | `COMPILER` |
| `djos-kernel/test` | `DJOS-KERNEL-TEST` | `KERNEL` |
| `djos-os/test` | `DJOS-OS-TEST` | `OS` (host only), `OS-QEMU`, `WINDOWS` (opt-in) |
| `djos-clc/test` | `DJOS-CLC-TEST` | `CLC` (host), `CLC-QEMU` (boots QEMU), `CLC-SELFHOST` (opt-in) |

Kernel tests call `(boot-and-capture form-or-forms argument &key timeout expect fault semispace-limit)` and `search` the serial output for `"returned N"`. Write probe forms in package `DJOS-COMPILER-TEST` (or the kernel test package), not CL-USER: the user's CL-USER shadows `let` and `+`. `OS-QEMU` boots the raw image, types through the QEMU monitor and reads the screen back from a screendump.

## Spec documents

`README.md` has the reading order, the dependency table and the canonical shared constants (each constant is defined in one document; changing one means updating every document that cites it and bumping the affected compatibility hash). **`docs/DECISIONS.md` is authoritative**: where a document and DECISIONS.md disagree, fix the document. After each verified implementation step, add a bullet to DECISIONS.md section 5 "Validation record" (newest first, dated).

`docs/GETTING-STARTED.md` and `docs/LOADING.md` are user guides (booting; cold/warm load, compiling and loading programs). Keep them in step when run-script options, build outputs or loader messages change.

## Architecture

- **`constants.lisp`** (`DJOS-CONSTANTS`): lowtags, widetags, NIL/T addresses, static base. Shared by compiler, kernel, simulators and tests.
- **`compiler.lisp`**: cross-compiler from a Lisp subset to LAP forms (`compile-defun-to-lap`), assembled to COFF. Per unit: `with-prelude` (links library functions written in the subset) → `lift-unit-lambdas` (boxes assigned+captured variables, lifts lambdas into closures) → `compile-one-defun` per defun → `compile-expression`. Derived forms (`and or when cond dotimes incf ...`) are rewritten by `expand-derived-form`. Quoted symbols and calls to functions the unit doesn't define go through the package library in **`packages.lisp`** (`*package-prelude*`: reader, printer, evaluator, heap symbols/packages; static GC root slots at static base + 1024); a unit that needs it is compiled twice (`*uses-global-calls*`).
- **`sysraw.lisp`**: machine-code templates for SYS-RAW intrinsics (e.g. `:card-mark`), golden-bytes tested.
- **`kernel.lisp`**: the UEFI application built with LAP: serial, page tables, GDT/IDT, arena with card table, on-target COFF/FASL loader (`:load-fasl`), generational copying GC (`gc-collect`, `gc-evacuate`, ...), allocation traps, routines exported via `*kernel-exports*`. `kernel-program :console t` adds the GOP framebuffer text console + PS/2/COM1 input with a line discipline. **`font.lisp`** is generated by `tools/mkfont.py`; do not edit it.
- **`cold.lisp`** (`DJOS-COLD`, COLD.md): host side of the cold load. Compiles `*cold-sources*` (`cold/*.lisp`, plus programs built by other systems, such as `(:program "storage" "djos-os" "DJOS-OS:COLD-STORAGE-PROGRAM")`) and `*warm-sources*` (`warm/`) into COFF members and FASL bundles. Members call earlier members' functions through undefined COFF symbols that the on-target loader resolves; the last cold member's first function is the entry (`cold-start`).
- **Warm load** (COLD.md 6.8, DECISIONS.md D41): **`fasl-writer.lisp`** turns each warm source into a FASL.md member (`.lfasl` header, `.ltext`, `.ldata`, `.linit`; top-level forms become DEFINE-FUNCTION / SET-SYMBOL-VALUE / `#xF0` SET-SYMBOL-ADDRESS for `(define-address var "NAME")` / CALL-THUNK). `build-cold-image` writes it to `esp/warm.bundle`; the kernel (`:warm :esp`) stages it before ExitBootServices and records it in the boot information block (static base + 3392, raw primitive `boot-info`). **`cold-fasload.lisp`** (cold member 5, compiled subset) links it: REL32 and ADDR64, undefined names via the raw primitive `resolve-name` (kernel exports, then cold members), then runs the actions. `:warm-transport :serial` keeps the old COM1 path (DEFUNs only).
- **`os.lisp`** (`DJOS-OS`, system `djos-os`): the bootable OS. `*os-session*` (banner, multi-line REPL, system commands, power-off on `quit`) is written in the compiled subset and runs on the console kernel. `build-os!` writes the EFI binary, `djos.img` via **`disk-image.lisp`** (GPT + FAT32 writer/reader, no external tools; output is a pure function of its inputs; names that aren't upper-case 8.3 get VFAT long-name entries) and `djos.vhdx` via **`vhdx.lisp`**. `build-cold-disk!` packages the cold image (`build-cold-image`) the same way, with `\warm.bundle` beside the kernel, for `run-hyperv.ps1 -Cold`.
- **Storage** (DATA-DISK.md), also in the compiled subset as lists of DEFUNs compiled with the session: **`pathnames.lisp`** (`*pathname-program*`), **`storage.lisp`** (block cache, GPT, virtio-blk, read-write FAT32, REPL file commands; all state in a vector at static root slot 9, read with `st-ref`; user-visible errors via `fail`, which unwinds to the REPL guard), **`vmbus.lisp`** (Hyper-V VMBus + StorVSC, polled; and the synthetic keyboard, whose inbound ring the console kernel polls in `:vkbd-poll` once `vkbd-publish` sets console fields `:vkbd-ring`/`:vkbd-mask`; scan codes go through `:scancode-char`, shared with PS/2). **`data-disk.lisp`** builds the data disk on the host as a sparse disk.
- **Library FASLs** (COLD.md 6.7): `lib/*.lisp` is a library in the compiled subset; `djos-cold:build-library` links it into one LFB1 bundle whose generated last member, `LIBRARY-EXPORTS`, returns `(name . function)` pairs (`build/lib.fasl`; new data disks hold `lib.fasl`). **`fasl-loader.lisp`** (`*fasl-loader-program*`, cold member 4 and part of `*os-program*`): `(load-fasl path)` reads a bundle from the data volume, checks its frames, links it with the raw primitive `load-bundle` (export `GENERIC-LOAD-BUNDLE`, code placed in the DMA pool), calls the entry through `(entry-closure address)` and binds each function in COMMON-LISP-USER; `(library-function name)` fetches one. Kernel loader failures under `load-bundle` unwind to the guard instead of halting.
- **Images** (SAVE-RESTORE.md 8, DECISIONS.md D37): `(disk-save path)` / `(disk-restore path)` (in `fasl-loader.lisp`, REPL commands too). An image is an LFB1 bundle: header frame (magic `DJOSIMG1`), generation 3's cons and vector halves after a full collection (`(image-snapshot)`, export `GENERIC-IMAGE-SNAPSHOT`), and the frames of run-time-linked members. Restore checks the boot members (address, size, CRC; boot member count at static base + 2040, member table via raw primitive `member-table`), relinks run-time members the session lacks, then raw primitive `image-install` copies the heap into generation 3's free space, relocates it (closure entries and string literals per member) and takes static root slots 0-4 from the image; slots 5-15 (guard, storage) stay. `(string-address s)` is valid only until the next allocation; `(crc32 address count)` is the kernel CRC. Image routines use scratch at static base + 3280.
- **CLC** (DECISIONS.md D38, system `djos-clc`): a compiler for full Common Lisp, separate from `compiler.lisp`. `clc.lisp` (front end: macroexpansion, conversion to nodes, closures), `clc-codegen.lisp` (LAP; primitives via `defprim`, fixnum fast paths with generic `%TWO-ARG-...` fallbacks), `clc-unit.lisp` (one COFF unit with constants, symbols and static cells). Its runtime is plain Common Lisp in `clc-runtime/`, compiled together with the program in the order of `*runtime-files*` (clc-test.lisp); toplevel forms run in that order, so a `defvar` initialiser may only call functions from earlier files. `CLC-QEMU` boots each corpus in `clc-tests/` (`(test name (check-test-file "name"))`) and compares `prin1` of each form's values with SBCL's (`*print-pretty*` nil); forms are read in package `DJOS-CL-USER`, and all corpora share it on the host, so don't reuse a name another corpus defines differently. Macros live in `macros.lisp`/`loop.lisp`, which are compiled twice (host-only, then target-only); a helper function a macro expander calls must be defined twice, in `(eval-when (:compile-toplevel) (defun ...))` for the host and as a plain `defun` for the target. Code that runs at load time must not call functions from later runtime files (guard with `fboundp`, as `%pathname-object-p` does). To find a pretty-printer layout, fit portable code against SBCL's own output on the host first (DECISIONS.md, "CLC pretty printer").
- **Self-hosting CLC** (DECISIONS.md D42): CLC's sources are portable (`#+sbcl`/`#-sbcl`; the target's `*features*` have `:djos`, not `:sbcl`), and **`clc-asm.lisp`** is CLC's own assembler and COFF writer, byte-identical to LAP for what CLC emits (host test `assembler-matches-lap`); CLC no longer uses LAP. On the target, a CL environment that is a list is CLC's: the runtime's macros reach it through `%*foreign-environment-macro*`/`-symbol-macro*` (eval.lisp), which **`clc-target.lisp`** sets; it also makes `compile-file` native (`native-compile-file`: one unit per file, `*gensym-counter*` bound to 0). Runtime file `clc-runtime/system.lisp`: boot information block, the initrd (`DJOSINRD`, staged as `\warm.bundle` by a `:warm :esp` kernel), `cold-boot`, `load-warm-modules`, the Lisp run-time linker `fasload` (LFB1 frames of CLC unit objects; code in the DMA pool, names resolved once each through the kernel's `resolve-name`) and `fasl-binary-equal`, imported into COMMON-LISP-USER; CLC primitives `%mem-ref8`/`%mem-set8`/`%mem-ref32`/`%mem-set32`, `%dma-allocate`, `%resolve-name`, `%boot-info`, `%call-unit-entry`. **`clc-selfhost.lisp`** builds `/src/compiler.lisp` (the concatenation of `*compiler-source-files*`), the host-compiled stage-0 FASL and the initrd, and boots them (`selfhost-boot script`: 2 GiB; on the genesis boot a 128 MiB DMA pool); the boot runs `/src/script.lisp` from the initrd.
- **Genesis** (DECISIONS.md D43, COLD.md 6.9): CLC-QEMU and self-host boots (`*genesis-boot*`, default t) link only the genesis unit into the kernel (`boot.lisp`, the primitives' functions, **`clc-runtime/genesis.lisp`**); every other runtime file is a warm module `/boot/NAME.fasl` in the initrd, which `%genesis-load` (non-consing, primitives and `boot.lisp` only) links and runs in order, followed by any later `.fasl` (stage-0 compiler, the test unit). Host: `split-runtime` (compiled once per session), `boot-split`. Genesis code must not call a function a warm module defines. The ANSI harness still boots the single-unit runtime (`runtime-forms`). **`clc-genesis.lisp`**: `build-genesis-disk!` (the self-contained genesis disk; `build.lisp` writes it), `listener-session` and test `genesis-disk-listener`. `listener`/`quit` live in `system.lisp`; COM1 input (`%console-enable-input`, streams.lisp) uses primitives `%io-in8`/`%io-out8` and is off unless the listener turns it on.
- **`gc-sim.lisp`, `gc-gen-sim.lisp`**: host-side reference simulators; `gc-gen-sim` models the generational design implemented on target.
- `djos.asd` / `package.lisp` is a placeholder system unrelated to the above.

## Runtime conventions the code depends on

- Tagging: fixnum = value<<1; lowtags instance 3, list 7, fun 11, other 15; characters are immediates `code<<8 | widetag`.
- Calling convention (implemented, narrower than REGISTERS.md): at most 6 arguments in RDX, RDI, RSI, R9, R10, R11 (callee spills the last three to frame slots on entry); result in RDX; compiled expressions leave their value in RAX; RCX/R8 scratch; callee may clobber everything except RBP/RSP and R12-R15. R12 = biased card-table base (card byte = R12 + addr>>9), R13/R14 = cons allocation pointer/limit, R15 = boot-heap pointer.
- Console block at static base + 4096 (`*console-fields*` in kernel.lisp). Messages before ExitBootServices must use `:uart-puts`; the console block doesn't exist yet.
- Allocation/GC: conses bump R13 (slow path `:generic-alloc-trap` → `gc-collect`, roots = stack from RSP to the stack top at state+24). Vectors, strings and closures come from `:vector-alloc` in the second half of the nursery (objects larger than half the nursery go straight to generation 3). GC state block at `+static-base+`+128 (+56 is the collection count, which includes the boot self-test collection, so tests compare `(gc-count)` deltas), then the generation table, 64 bytes per generation 0-4. Cards: 0 dirty, 1 clean, 2/3 only during a collection. Test primitives: `gc`, `gc-count`, `gc-verify`, `generation-of`, `generation-count`, `generation-bytes`.
- Function values are heap closures (lowtag 11, header `:closure`, element 0 = raw entry, then captured values; entry at `[closure+5]`). Captures are by value except variables both assigned and captured, boxed in conses by `box-captured-variables`.
- Tail calls (self, mutual, `funcall`) are real jumps; `(:frame-exit)` is a pseudo-instruction resolved in `compile-one-defun`.
- GC forwarding: header = `(widetag :forwarding-marker)`, word 1 = new descriptor.

## Editing conventions

- LF line endings (a few older files have stray CRLFs); keep each file consistent.
- Compiler special forms are matched by symbol **name** (`string=` on `symbol-name`), except `+ - * < >` and `car cdr cons`, which are compared by `eq` against CL symbols; emit CL symbols for those.
- Adding a primitive: a `compile-expression` clause (plus `compile-condition` and the value-predicate name list for predicates), `expand-derived-form` for sugar, and a kernel test appended at the end of `kernel-test.lisp`.
- LAP quirks: no `neg` or `jns`; `movzx` only in register form; hex literals can't contain `_`; `(:type ...)` is rejected by plain `assemble`; `:weak` is unimplemented. The on-target COFF loader handles one section and REL32 relocations only (no absolute data relocations).
- The `object-roundtrip` compiler test expects exactly 2 symbols for `(defun f (x) (+ x 1))`; don't emit extra labels that become symbols unless they're used.
- Lisp style (host-side Lisp, not compiled-subset names like `stringp`, and not LAP forms): predicates end in `?`; `!` only for irreversible actions; `GET-` prefix for CLOS readers; `:read-only` defstruct slots and `:reader`-only defclass slots unless mutation is intended; `%` only for low-level internals.
