# Decisions D41–D43: The Warm Load, Self-Hosting and Genesis

Part of the decision log; [DECISIONS.md](../DECISIONS.md) is the index and states the rules.

The warm load from the ESP, the target compiling CLC with itself, and the CLC runtime loaded from the
initrd by the genesis unit.

## D41. The warm load: a FASL.md loader in the cold set, fed from the ESP (COLD.md 6.1, 6.5, 6.8; FASL.md 4-8, 11; BOOT.md 2)
**Status.** Superseded by D97 (2026-12-12): the cold set and its loader are deleted. The UEFI stage
still stages `\warm.bundle` (the initrd), which CLC's genesis unit loads (D43).

**Problem.** The warm bundle reached the cold image only over COM1, as
single-section COFF objects linked by the kernel's assembly loader, which
knows REL32 only and runs no load-time actions. A warm set that defines the
rest of the OS needs top-level forms, data and a loader it can grow. The
pattern SBCL suggests, a FOP byte-code stream interpreted by `fasload`, is
ruled out by FASL.md, whose FASLs are COFF objects and whose only opcode
stream is `.linit`.
**Decision.**
- **Staging.** The UEFI stage reads `\warm.bundle` from the boot volume into
  `EfiLoaderData` pages below 4 GiB (kernel `:warm :esp`). Every kernel writes
  a 64-byte boot information block at static base + 3392 (`DJOSBOOT`, version,
  address, length, CRC-32, flags). The memory-map scan ignores loader data, so
  neither the boot heap nor the arena takes those pages.
- **Format.** Each warm source becomes one FASL member (`fasl-writer.lisp`)
  with the sections `.lfasl` (FASL.md 4 header: magic, version, flags
  HAS-INIT and BUNDLE-MEMBER, layout and ABI hashes as CRC-32s of the host's
  constants, `init_count`, the digest of the later sections), `.ltext`,
  `.ldata` and `.linit`.
  - `DEFUN` becomes DEFINE-FUNCTION, whose third operand is the closure
    signature, since there are no fdefns or code headers to carry the arity.
  - A literal `DEFPARAMETER` becomes SET-SYMBOL-VALUE.
  - `DEFINE-ADDRESS` becomes an `ADDR64` word plus the implementation opcode
    `#xF0` SET-SYMBOL-ADDRESS.
  - Every other form becomes CALL-THUNK of a generated function.
  - Name operands are undefined kind-`#x01`/`#x04` symbols, interned rather
    than linked.
- **Loader.** `cold-fasload` (`cold-fasload.lisp`) is a cold member written in
  the cross-compiled subset, and the cold entry `cold-start` calls it. It uses
  only raw memory primitives, the DMA pool and the package library.
  - It checks the frames in index order, and each header, hash and digest.
  - It copies `.ltext` and `.ldata` to the DMA pool.
  - It resolves undefined symbols against the warm functions linked so far,
    then through the new raw primitive `resolve-name`, which is the kernel's
    own resolver (exports, then cold members) with a miss returning 0
    instead of halting.
  - It applies `REL32` and `ADDR64` relocations, then runs each member's
    actions before the next member loads.
  - The new raw primitive `boot-info` returns the block's address, and
    `entry-closure` gained an optional signature argument.
- **The serial path** (`:warm t`) stays for its tests and links only the warm
  sources' `DEFUN`s.
**Rejected.**
- A FOP stream (FASL.md says FASLs are COFF objects with no bytecode
  interpreter).
- Growing the assembly loader into the action executor: the loader that
  defines the OS should be Lisp, and the kernel only stages bytes.
- Embedding the warm bundle in the EFI image: it would not be replaceable
  without relinking the kernel.
- AllocateAnyPages: it may return memory above the 4 GiB identity map on large
  machines.

## D42. Self-hosting CLC: the target compiles the compiler (COMPILER.md; D38, D41; FASL.md 11; COLD.md 6.8)
**Update (D126).** The separate CLC assembler described below has been retired.

**Problem.** CLC ran only on the host. It used SBCL's quasiquote structures and
float bits, and it assembled through LAP, which needs SERIES and other
libraries the target lacks. The target's COMPILE-FILE wrote source text. So
DJOS could not compile its own compiler.
**Decision.**
- **Portable sources.** `clc.lisp`, `clc-codegen.lisp` and `clc-unit.lisp` are
  portable Common Lisp. SBCL-only code is under `#+sbcl` (the host reader's
  quasiquote, float bits, SB-MOP imports). The target's reader expands
  backquote itself and its `*features*` have `:djos`, not `:sbcl`.
- **Assembler.** `clc-asm.lisp` is CLC's own x86-64 assembler and COFF writer,
  covering the instructions CLC emits. It reproduces LAP's choices exactly:
  - the shortest encoding;
  - LAP's layout rounds, in which branches start short, are encoded against
    the previous round's label addresses, and only grow;
  - LAP's symbol table: every label, by address then name, and undefined names
    in the order of their first relocation.
  For the whole runtime unit (7.6 MB) its output is byte-identical to LAP's,
  and it is 17 times faster. CLC no longer uses LAP.
- **The image's environment.** On the target, CLC consults the running image
  after its own tables: specials (symbol flag 2), constants (flag 4), symbol
  macros (`%symbol-macro`) and macros (`macro-function`). The runtime's macro
  expanders then receive CLC's environments, which are lists. The runtime's
  `environment-macro` and `symbol-macro-expansion` send a list environment
  to `*foreign-environment-macro*` and `*foreign-environment-symbol-macro*`,
  which `clc-target.lisp` sets when the compiler loads.
- **Native COMPILE-FILE.** `clc-target.lisp`, part of the compiler source only,
  replaces COMPILE-FILE with `native-compile-file`:
  - each form is read after the one before it is processed
    (`compile-unit-to-lap` accepts a form reader);
  - the file becomes one CLC unit named after it, written as an LFB1 bundle of
    one member;
  - `*gensym-counter*` is bound to 0, so the output depends only on the source
    and the compiler.
- **Run-time linker.** `fasload` (`clc-runtime/system.lisp`) is Lisp, unlike
  the kernel's assembly loader:
  - it checks each frame (magic, index, CRC-32);
  - it copies the code to the DMA pool;
  - it applies the REL32 relocations, resolving each undefined name once
    through the kernel's `resolve-name` (kernel exports, then the boot-linked
    runtime unit's routines);
  - it calls the unit's entry, which interns the unit's symbols into their
    packages, builds its constant vector and runs its toplevel forms.
  The kernel's loader looks a name up per relocation by scanning every
  member's whole symbol table, which is far too slow for a compiler-sized
  unit. New CLC primitives: `%mem-ref8`, `%mem-set8`, `%mem-ref32`,
  `%mem-set32`, `%dma-allocate`, `genesis-resolve-name`, `boot-info-address` and
  `%call-unit-entry`. A kernel option `:dma-pool-bytes` sizes the pool.
- **Initrd and the warm load.** A `:warm :esp` kernel stages an initrd from the
  boot volume (D41's staging), in the format `DJOSINRD`, version, count, then
  per file: name length, data length, name, data, padding to 8 bytes.
  - `cold-boot` reports the boot information block.
  - `load-warm-modules` installs the files on the volume in memory, `.fasl`
    files as bytes, and fasloads each `.fasl` file in order.
  - The runtime's last form runs `/src/script.lisp` from the initrd with the
    target's READ and EVAL.
- **Bootstrap.**
  - `/src/compiler.lisp` is the concatenation of `constants.lisp`, the four CLC
    files and `clc-target.lisp`.
  - The host compiles it with CLC, reading it as the target does, into the
    stage-0 FASL `/warm/compiler.fasl`.
  - On the target: stage 0 compiles the source into stage 1, stage 1 is loaded
    in place of stage 0, and stage 1 compiles the source into stage 2. Stage 1
    and stage 2 must be the same bytes.
**Rejected.**
- Porting LAP to the target (SERIES, FOLD and the disassembler-derived template
  tables are far more than CLC needs).
- Self-hosting the M1 subset compiler (`compiler.lisp`): it compiles only the
  subset and emits LAP for the host.
- Linking through the kernel's `load-bundle`: its per-relocation symbol-table
  scans, and its member table is unnecessary for units that reach each other
  through symbols.
- Interpreting CLC on the target instead of compiling it: a fixed point needs
  the compiler's own output to run.

## D43. Genesis: the CLC runtime comes from the initrd (COLD.md 6.5, 6.9; D41, D42)
**Problem.** The CLC runtime was one host-compiled unit linked into the
kernel. Only the compiler and later programs came through `fasload`, and
`fasload` is part of that runtime. So the cold image held the whole system,
and the warm load could only add to a world that was already complete.
**Decision.**
- **Split.** A genesis boot links only the **genesis unit** into the kernel:
  - `boot.lisp`: the raw package registry, `%intern-for-load` and the early
    error handler;
  - the primitives' functions;
  - `genesis.lisp`.
  Every later runtime file is a **warm module**: one CLC unit, compiled on the
  host in load order, written to the initrd as `/boot/NAME.fasl`. The macro
  files come last and are compiled for the target only, as in the
  single-unit runtime. Units reach each other through symbols, and each unit
  interns its own symbols at its entry through the registry of `boot.lisp`.
  So the split changes no code; it only changes which unit holds a file.
- **The cold loader.** `%genesis-load` (`clc-runtime/genesis.lisp`) is the
  genesis unit's last toplevel form. It conses nothing and uses no warm
  function: primitives and `boot.lisp` only, with its tables in the DMA pool
  (the CRC-32 table, a name cache per unit by symbol index, the table of
  loaded modules). It:
  - checks the boot information block and the initrd's magic and CRC-32;
  - links and runs every `.fasl` file in initrd order, the order the host
    builder wrote: per LFB1 frame it checks the magic, index and CRC-32;
  - copies the code to the DMA pool and applies the REL32 relocations,
    resolving undefined names through `resolve-name` (kernel exports and the
    genesis unit's routines; long names are passed in place in the string
    table);
  - calls the unit's entry.
  Any failure prints `DJOS: genesis: <message>` and halts.
- **Afterwards.** `*genesis-modules*` holds the address of the table of
  loaded modules. Each module is recorded before it runs, because a module's
  toplevel may itself call `load-warm-modules`. `load-warm-modules` neither
  installs nor loads those modules. It checks the initrd's CRC-32 in place:
  copying the whole 12 MB initrd into a heap vector exhausted the arena. Files after the
  runtime, such as the stage-0 compiler `/warm/compiler.fasl` or a test unit,
  are loaded by genesis in the same pass. `clc-fin-trampoline` became a global
  symbol, since `clos` now links against it from outside the genesis unit.
- **Host.** `split-runtime` (clc-test.lisp) compiles the genesis unit and the
  warm modules once per session. `boot-split` boots them, with extra initrd
  files and a final unit. `run-target` (CLC-QEMU) and `selfhost-boot` use it
  when `*genesis-boot*` is true, the default. The final unit starts with
  `(compile-mode :normal :dump-macros t)`, the mode it inherited in the single
  unit. Without it, a test's `defmacro` defined no macro function on the
  target, so `macroexpand-1` returned the form unchanged. The single-unit runtime remains
  for the ANSI harness and the assembler test.
- **The genesis disk and the listener.** `build-genesis-disk!` writes a
  GPT/FAT32 disk (raw and VHDX) whose ESP holds the genesis kernel and an
  initrd of the runtime modules, the compiler's source, the stage-0 compiler
  and a unit that starts `listener`. Once written, the disk needs nothing
  from the host: genesis links the system from the disk, and the listener
  reads COM1. COM1 is polled through the new CLC primitives `%io-in8` and
  `%io-out8`; `clc-asm.lisp` gained `in al, dx` and `out dx, al`, encoded as
  LAP does. The console reads end of file until the listener turns input on,
  so programs without a terminal never block.
**Rejected.**
- Loading the warm modules with `fasload`: it is part of the warm system and
  conses into hash tables before they exist.
- Linking warm modules in place in the staged initrd: that would change the
  bytes `load-warm-modules` installs as files.
- One FASL for the whole warm runtime: one module per file names the failing
  layer and keeps the order visible in the initrd.

## D48. M7 step 1: the target rebuilds the whole runtime byte for byte (STRATEGY.md M7; D42, D43)
**Problem.** D42's fixed point compared stage 1 with stage 2, both built on
the target. The FASLs the target boots from are built on the host, and those
differed from what the target built: the host's stage 0 was not stage 1,
and nothing compiled the runtime's own files on the target. M7's exit is
an image the target rebuilds exactly, so every file the target boots from
must come out of the target's compiler with the same bytes.
**Decision.**
- **One reader for target sources.** The host reads the compiler and the
  runtime (`read-target-source`, `runtime-file-forms`) with
  `*target-readtable*` (clc-test.lisp). Its backquote expands to the forms the
  target's reader makes (`backquote-expand` in reader.lisp, mirrored as
  `target-backquote-expand`), so host and target compile the same forms. SBCL's
  quasiquote structures are no longer seen in target code.
- **The same symbols.** The host's DJOS-SYSTEM imports SB-MOP's own symbols
  (clc.lisp), so the runtime names them. The target's DJOS-SYSTEM now
  shadowing-imports them when clos.lisp makes the SB-MOP package. Otherwise
  a symbol like `slot-definition-name` read in DJOS-SYSTEM on the target had
  a different home package, and its name literal differed.
- **Files install their macros.** The target's `compile-file` binds
  `*dump-macros*`, so a DEFMACRO is also compiled as code that defines the
  macro when the FASL is loaded. The host compiles stage 0 the same way. The
  runtime's warm modules already did, through `split-runtime`. Before this,
  a FASL made on the target lost its file's macros.
- **CLC's `expand-once-in-environment`** (clc.lisp) dispatches on the environment. A
  list is CLC's own; anything else is the interpreter's `eval-env` and goes to
  the runtime's `macroexpand-1`. Compiling `strings.lisp` on the target
  reached the interpreter with an `eval-env`.
- **Generation 3 is 12U** (GC.md 13). The arena was `[U][2U][4U][8U][8U]` of
  32U, which left 9U unused and gave generation 3 a 2U trigger (113 MB in a
  2 GiB guest). Compiling `clos` (2.6 MB of FASL) on the target after the
  compiler ran into it. It is now `[U][2U][4U][12U][12U]` with a 4U trigger,
  the same guarantee (trigger + a whole half of generation 2 = half of
  generation 3) in 31U. The host simulator `gc-gen-sim.lisp` has the same
  layout.
- **Test.** CLC-SELFHOST `runtime-fixed-point` boots the target from
  host-built FASLs. It compiles the compiler and each warm module
  (`warm-runtime-module-names`, 25 files) with `compile-file` and requires each
  to equal the booted `/warm/compiler.fasl` or `/boot/NAME.fasl`.
- **The build is shared code.** `clc-build.lisp` (part of the compiler's
  source, so the target has it) holds what the host's tests used to: the
  runtime's file lists, the genesis and warm-module forms, the primitives'
  functions, FASL frames, the initrd writer, and `map-runtime-units` /
  `build-runtime`. On the target, `genesis-forms` leaves out the host-only
  pass over the macro files (`#-djos`). The target's compiler has those
  macros from the runtime it runs, and evaluating the files again replaced
  the running system's macros and their helpers. Reading `strings.lisp`
  then overflowed the stack. The target's octet vectors take a word per
  byte, so units are handed over one at a time and the initrd is written
  through a function (`write-initrd`) rather than kept whole.
- **Test.** CLC-SELFHOST `runtime-build-fixed-point`: the target compiles
  the runtime's sources with this code. The genesis unit equals the one
  the host linked into the kernel (put in the initrd as `/src/genesis.obj`),
  every warm module (`macros` and `loop` included) equals its `/boot` FASL,
  and the initrd written again equals the staged one (16,527,672 bytes).
- **The kernel's assembler.** `clc-asm.lisp` now covers what kernel.lisp
  emits: control and segment registers, segment-override memory operands
  (`(@ :gs 24)`), INC DEC NOT NEG MUL DIV, byte and word shifts, ROL, IMUL
  with an immediate, MOVZX from a word, REP STOS/MOVS, LOCK, CMPXCHG, XADD,
  descriptor tables, the fixed instructions, and `:ascii`/`:asciz` data. It
  keeps LAP's `push imm8` for 128-255, which the interrupt stubs depend on.
  `asm-pe-bytes` writes LAP's PE32+ image. Host test
  `assembler-matches-lap-for-the-kernel` checks the genesis kernel, with and
  without the console, against `assemble-pe-executable`. kernel.lisp keeps its
  host-only code under `#-djos`.
- **The kernel on the target.** CLC-SELFHOST `kernel-fixed-point`: the
  target compiles sysraw.lisp, font.lisp and kernel.lisp with `compile-file`
  (constants.lisp is part of the compiler), runs `kernel-program` with the
  self-host boot's arguments, and `asm-pe-bytes` gives the EFI image of the
  kernel it booted (219,136 bytes). For that, CLC's compile-time evaluation
  gives a reference to a constant the unit defined, which the evaluating
  Lisp lacks, its value (`with-noted-constants`, a SYMBOL-MACROLET: the
  symbol can also name a function, a slot or a CASE key, or be defined
  again). The host passed only because SBCL had kernel.lisp's constants
  loaded; the target had them only in CLC's `*constants*`.
**Rejected.**
- Comparing after normalising the backquote forms: the FASLs themselves
  must match for the image to rebuild exactly.
- A bigger guest: q35 maps at most 2 GiB below 4 GiB once a guest has more
  than about 2.75 GiB, and the arena must lie below 4 GiB.
- **The disk image: the bootstrap fixpoint.** CLC-SELFHOST `disk-fixed-point`
  boots the self-host disk, a genesis disk whose script is
  `*disk-build-script*`, with no input. The target compiles the kernel's
  source and assembles the kernel. It writes the initrd again from the files
  it holds, compiles disk-image.lisp (now portable: `split-path`, not UIOP)
  and writes the 64 MiB GPT/FAT32 disk. The CRC-32 of each MiB equals that
  of the disk it booted from. A disk that size needs real octet vectors,
  since a word per byte would take 512 MiB. `(unsigned-byte 8)` arrays now
  keep their data in a SIMPLE-ARRAY-UNSIGNED-BYTE-8 object (header, length,
  a byte per element), laid out like a simple-base-string. The collector,
  the verifier and image relocation treat both alike. The CLC primitives are
  `%make-octets`, `%octet-ref` and `%octet-set`, and storing anything but
  0-255 is a TYPE-ERROR.

**Status.** M7's exit holds: the image the target builds is the image it
ran. Each piece is also checked on its own: the compiler (D42), the runtime
modules, the genesis unit, the initrd and the kernel.

## D58. Kernel exports through thunks in the boot heap (D41, D43; COLD.md 6.3)
**Problem.** Linked code calls the kernel's exports with REL32: the kernel's COFF loader, the
run-time `load-bundle`, cold-fasload and CLC's `fasload` all patch a 32-bit displacement.
- The code lives in the boot heap or the DMA pool, at the bottom of the largest region below 4 GiB,
  usually near 1 MiB.
- UEFI places the kernel image where it likes, usually high in low memory.

With 2 GiB, OVMF loads the image near `#x7E000000`, and the distance just fits. With 2.5 GiB (q35
keeps all of it below 4 GiB) the image is near `#x9DC00000`. The displacement wraps, so the first
call into the kernel jumps to the sign-extended low 32 bits of the routine's address. It faults
there (`RIP ffffffff9dcdf44d`) before the genesis loader prints anything. Any machine or VM with
more than about 2 GiB below 4 GiB fails the same way. This turned up when `disk-fixed-point`
needed more than 2 GiB.
**Decision.**
- Right after the card and first-object tables, the kernel writes one 16-byte thunk per entry of
  `*kernel-exports*` at the bottom of the boot heap: `FF 25 00000000` (`jmp [rip+0]`), then the
  routine's 64-bit address. The table's address goes in static base + 3384 (`*export-thunks*`).
- `:resolve-symbol` returns the export's thunk, not the routine. Every linker, and `resolve-name`,
  resolves kernel names through it, so all REL32 calls into the kernel land within the boot heap.
- The kernel's own code still calls its routines directly.
- A call from linked code into the kernel costs one more, well-predicted, indirect jump. Calls
  between linked members are unchanged.
**Result.** Genesis boots at 2.5 GiB and at 4 GiB.
**Limitation.**
- Linked code must stay within 2 GiB of the bottom of the boot heap. Its code and the DMA pool
  are carved from the bottom up, so this holds.
- The loaders still do not check that a REL32 fits.

## D97. The old compiler's path retires: CLC and genesis are the only Lisp on the target (D41, D37, D95)

**Status.** Accepted (2026-12-12); steps 1-4 built (2026-12-12, validation-kernel-and-compiler.md). Beyond D95's list the kernel still holds what
runs before any Lisp or must work when Lisp cannot: the boot-time linker (`:load-bundle`, which links
the genesis unit; `genesis-resolve-name` uses its symbol lookup), the console's output (UART, framebuffer
grid, the i8042 probe), the runlight, `reset-system`, and `image-snapshot` beside `image-install`.

**Context.** Two Lisp paths reach the target:
- **CLC (D38):** the genesis unit, warm modules from the initrd, the listener disk, images
  (D65-D68), self-hosting (D42, D48).
- **The old cross-compiler** (`compiler.lisp`, a Lisp subset, with `packages.lisp` for its reader,
  printer and evaluator). It drives:
  - the OS session on `djos.img`, with its storage stack in the subset (`storage.lisp`,
    `vmbus.lisp`, `pathnames.lisp`, `fasl-loader.lisp`);
  - the cold image and the warm bundle (D41: `cold.lisp`, `cold/`, `warm/`, `fasl-writer.lisp`,
    `cold-fasload.lisp`);
  - library FASLs (`lib/`);
  - D37's interim images;
  - the KERNEL suite's probes.

Nothing in CLC's build needs the old path:
- `djos-clc` depends only on `djos-constants` and `djos-let`;
- the only call into the old compiler from the kernel's build is `fasl-bytes`, which embeds a test
  function that genesis kernels do not have.

Every user-facing piece has a CLC successor:
- the listener disk replaces the session;
- genesis and the initrd replace the cold and warm load;
- `save-lisp-and-die` replaces D37's images;
- the runtime's drivers replace the subset's storage stack.

The old path costs every kernel change:
- about 5,000 lines of host code;
- two disk builds;
- the KERNEL (108 tests), OS-QEMU (15) and COMPILER (7) suites.

It also holds D95 stage 3 back. The console's line discipline, the COFF/FASL loader and the test
exports exist mostly for it, so while it lives they must stay in kernel text, or be kept twice.

**Options.**
1. **Retire the old path.**
2. **Move it to CLC.** That would rebuild the listener, which exists.
3. **Freeze it with its own copies.** The kernel keeps every routine it uses, and each change keeps
   it working.

**Decision.** Option 1, in this order, each step its own commit with the affected tests:
1. **Port the kernel's own coverage to CLC-QEMU probes** before anything is removed. Of the KERNEL
   suite's tests, those that test the kernel rather than the old compiler:
   - `exception-panics`, `stack-overflow-without-console`, `heap-exhaustion-is-reported`;
   - `on-target-collection`, `gc-count`, `gc-scans-past-strings`, `generation-promotion`,
     `old-to-young-roots`, `large-vectors-go-old`, `generational-counters`,
     `first-object-table`;
   - `crc32-and-string-address`, `boot-info-and-resolve-name`, `driver-primitives`;
   - the card mark of `mutation-has-card-mark` (COMPILER).

   A check CLC-QEMU already makes is cited, not duplicated. The console kernel's input and
   framebuffer checks (`os-keyboard-and-framebuffer`, `os-vmbus-keyboard-ring`,
   `os-vhdx-boots-without-ps2`, `os-reboot-resets-the-machine`) move to the listener disk.
2. **The listener disk becomes the default boot.**
   - `build.lisp` stops writing `djos.img`/`djos.vhdx` and `build/cold/`.
   - `run-qemu.ps1`/`run-qemu.sh` and `run-hyperv.ps1` boot the genesis disks by default and lose
     `-Cold`.
   - `test-hyperv.ps1` is replaced by `test-hyperv-genesis.ps1`.
   - `docs/GETTING-STARTED.md` and `docs/LOADING.md` describe only the genesis path.
3. **Delete the old path:**
   - the compiler, `packages.lisp` and the COMPILER suite;
   - `os.lisp`'s session;
   - the subset's storage stack, `fasl-loader.lisp`, `lib/` and `build/lib.fasl`;
   - `cold.lisp`, `cold/`, `warm/`, `fasl-writer.lisp`, `cold-fasload.lisp`;
   - the KERNEL and OS-QEMU tests that tested them.

   Host-side builders that CLC's disks use stay, with their tests moved to a host suite:
   - `disk-image.lisp`, `vhdx.lisp`, `data-disk.lisp`, `elf-image.lisp`;
   - the keymap tables, the font;
   - `sysraw.lisp`, whose templates the kernel uses.
4. **D95 stage 3 proper:**
   - The kernel routines only the old path used are deleted: the line discipline, `:load-fasl`
     and `:load-bundle`'s FASL path if genesis does not use it, D37's image routines, and exports
     no CLC primitive names.
   - What remains that Lisp can run (console input, the parts of the loader the genesis unit
     needs) moves into the runtime as stage 2 moved the page tables.
   - The kernel keeps D95's list: the UEFI stage, the entry text, `:irq-common`/`:isr-common`,
     the scheduler's switch, `:klock`, the collector and allocation traps, `image-install`,
     the frame pool, `dma-allocate` and `map-mmio`.

The old compiler is not kept frozen: the git history holds it (the last commit before step 3).

**Consequences.**
- One Lisp on the target, one boot path to document and test, and a smaller kernel.
- D37 and D41 become history. Their sections stay, and their index rows say "superseded by D97"
  once step 3 lands.
- The KERNEL suite shrinks to the kernel's own host checks (image layout, exports) or goes. Its
  target checks live in CLC-QEMU.
- The full run gets shorter.
- Lost: a second, independent compiler that cross-checked the kernel apart from CLC. Step 1's
  probes are meant to keep what that check was worth.
- The specs that describe the old path need passes, as the steps land: COLD.md, FASL.md,
  SAVE-RESTORE.md 8, DATA-DISK.md's REPL commands, and README's dependency table.

## D126. One LAP assembler for both CLC builds (D42, D48)

**Decision (2026-12-13).** The `djos-clc` system depends on `lap`. `clc-asm.lisp`
keeps the in-memory COFF and PE writers, not an instruction encoder or a layout
pass. Both writers call `lap:assemble`. The COFF writer asks for relocations
and rejects any kind other than REL32, the only kind the boot and runtime
linkers support. The PE writer uses a fully resolved position-independent
assembly.

The compiler in the initrd carries LAP's register tables, template definitions
and assembler source from the same ASDF checkout. The host derives the templates
with LAP's disassembler, sorts the groups for reproducible source and preserves
candidate order within each group. `lap-target.lisp` restores the lookup tables
on first use. (D184 later added the disassembler, for DISASSEMBLE.) No SERIES or Quicklisp installation is needed to
compile on DJOS. Stage 0 reads LAP in a CL-only mirror package (`DJOS-LAP`)
mapped to `LAP` during cross-compilation, so host SERIES macros do not change
the forms. The target reads them in `LAP` directly.

This replaces D42's subset and D48's duplicate instruction work. LAP's branch
relaxation decides instruction lengths; the fixed point is between LAP on the
host and LAP on the target, not the retired encoder. See validation-clc.md.

## D129. Restricted CLC units (D95, D115, COMPILER.md 11)

`compile-unit-to-lap :restricted-stack-bytes N` accepts a closed set of
fixed-arity DEFUNs. It emits only raw entries, not the ordinary unit loader,
constant builder or runtime. Check expanded, analyzed IR without optimizing
away dead branches. Admit immediate values, lexical state, local control
flow, selected non-signalling primitives and direct calls within the unit.
No allocation, blocking, dynamic binding, unwinding, indirect dispatch,
generic arithmetic fallback, `%raw-call` in source or `%lap`. Unknown IR
and instructions fail closed.

The compiler checks call arity and follows emitted branches, requiring
equal stack depths at joins. Direct calls include the callee's peak at the
actual call-site depth. Reject recursive call cycles and any entry over
budget. The caller supplies valid operands, sufficient stack, and exclusion
from preemption and collection. Only under this contract may these entries
omit D115's signalling checks and D45's pseudo-atomic yield paths. This is
not a proof of memory safety, termination or interrupt-stack requirements.

## D130. Compile kernel policy with restricted CLC (D45, D47, D65, D129)

`restricted-kernel-code` in `kernel.lisp` builds one closed unit inside
kernel text on both the host and DJOS. No warm module, heap constant,
runtime call or inline LAP is needed. Each entry has a 1,024-byte budget;
the calling LAP separately accounts for live registers and interrupt space.
`restricted-call` tags word arguments and takes a tagged result in RDX.

- Under the scheduler lock, `pick-thread` searches the ring and `runnable?`
  checks wait words and unsigned deadlines. LAP still saves and switches
  contexts, including the choice of the CPU's idle context on a zero result.
- With the world stopped, `finish-generation` finalizes cards, resets
  allocation regions, updates generation counts and extents, swaps old and
  spare spaces and decides whether to cascade. `verify-heap` checks object
  extents, references and remembered sets. Root scanning and evacuation
  remain in LAP. `record-object` maintains the first-object table during
  allocation, evacuation and image installation.
- After LAP checks capacity and copies the image, `relocate-image` adjusts
  descriptors, closure entries and versioned roots. The walkers inspect
  tags before converting words to fixnums; arbitrary immediates retain
  their full width. Byte payloads are never scanned as descriptors.

## D197. The listener's init file (D43, D59, D138)

After its banner, with the devices, Quicklisp, the network and the console monitor started, the
listener loads `/data/.djosrc` (`user-homedir-pathname`) in `COMMON-LISP-USER`. It is source, or a
native FASL, as for `load`. An error ends the file and is reported, because an unattended boot must
still reach the prompt. Ctrl-C enters the debugger, whose ABORT skips the rest. Quicklisp's own
`local-init/` runs too early: before the network, and before Ctrl-C works.

A checkpoint (D138) returns into the evaluation that saved it and never reaches the init file. It
also runs the runtime it was saved with, not the boot disk's. So a chat message typed when there is no
`CHATBOT` package loads the init file first; only then does the listener try `ql:quickload`. A
checkpoint saved by an older build does neither: `(discard-checkpoint!)`.

An init file that loads a large system depends on ASDF's cache on `/data/` (D59). A guest that stops
without `(quit)` leaves the volume dirty, so it is mounted read-only, the cache moves to memory and
every boot compiles again. On Windows the run scripts therefore repair a dirty volume first
(`repair-data-disk.ps1`), which needs elevation; without it they warn and boot.

Since 2026-12-25 they do this for every disk they attach that can have a FAT32 volume: the boot disk, the
data disk and the Linux disk. The boot disk is marked dirty by a listener resumed from a checkpoint, which
mounts it read-write as `/djos/`, if that ends without `(quit)`. QEMU's boot disk is a raw image, which
Windows cannot mount: `chkdsk` runs on a copy with a VHD footer, and the copy replaces the image once it is
clean. An image that another program has open is left alone, because a running DJOS's disk is dirty too.
`run-qemu.sh` repairs nothing.

## D232. The chatbot hears what the listener evaluates (D81, D197)

Prose typed at the listener went to `chatbot:chat`, but the chatbot knew nothing of the forms evaluated
between two messages. When the `CHATBOT` package exports `CALL-WITH-REPL-RECORDING`, the listener now evaluates
each form through it, with the form and a function of no arguments. The chatbot records the form as the
user's message and the values as the reply. It binds `*debugger-hook*`, so an error that enters the debugger
is the reply instead, and is recorded before the debugger's prompt. The function's values are the form's.

The listener finds the function by name at each evaluation, as it finds `chatbot:chat`. An older chatbot, or
none, leaves the evaluation as it was. The policy (what is recorded, how long, in which conversation) is the
chatbot's, which SLY's listener on the host uses too.

**Limits.** An error while reading, and what is typed in the debugger, are not recorded. `break` binds the hook
to NIL and is not recorded as an error.

## D233. An environment, and the host's configuration directory (D57, D61)

The run scripts show DJOS the host's configuration directory at `/config/`, where the API keys are, but UIOP looked in
`/data/.config/`: `getenv` was always NIL.

Lisp now has an environment of its own (`clc-runtime/sb-ext.lisp`), which `uiop:getenv`, `(setf uiop:getenv)`,
`sb-ext:posix-getenv` and `sb-ext:posix-environ` use. Each boot starts an empty one, also when an image or a checkpoint
starts. Once the disks are mounted, the listener sets `XDG_CONFIG_HOME` to `/config` if something is mounted there.
Without it UIOP uses `/data/.config/` as before, and with it `/data/.config/` comes second (`XDG-CONFIG-DIRS`).

ASDF on DJOS reads its source registry only from `/data/.config/`: the host's names the host's directories, and
`D:/...` is not an absolute pathname here, which ASDF makes an error of every `find-system`.

**Limits.** Programs in ring 3 do not inherit this environment; `run-program` takes `:environment`.
