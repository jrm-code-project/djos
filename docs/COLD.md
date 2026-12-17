# Cold Load: Building the First Image

> **Status (2026-12-12, DECISIONS.md D97).** The cold image, the warm load of
> sections 6.1-6.8 and their host code (`cold.lisp`, `fasl-writer.lisp`,
> `cold-fasload.lisp`, `cold/`, `warm/`, `lib/`) are retired; git history has
> them. Genesis (6.9) is how DJOS boots: the kernel links CLC's genesis unit and
> loads the runtime's warm modules from the initrd. Mentions of `kernel-test.lisp`
> and `djos-os` below are historical.

This document specifies the **cold load**: how a machine that has nothing but
the boot kernel becomes a running Lisp system, and how that system is then
**saved to disk as an image**. It is the one-time (per build) path. Every later
start of the machine uses the saved image and is specified in BOOT.md
(sections 14-20).

```
 host:  sources --cross-compile--> cold FASLs + warm FASLs + boot kernel
                                          |
                                          |  (a "cold source" reachable from QEMU, section 4)
                                          v
 QEMU:  boot kernel --> cold load --> Lisp running --> warm load --> SAVE --> image on disk
                                                                              |
                                                                              v
                                                         BOOT.md 14-20: every later boot
```

The cold load reuses, and does not repeat, the formats and procedures defined
elsewhere: the entry and memory phases of BOOT.md 2-7, the FASL format and
linking rules of FASL.md, the COFF symbol conventions of COFF.md, and the
core-file format of SAVE-RESTORE.md. COLD.md is the narrative that strings them
together and fixes the pieces they leave open: where the FASLs come from, in
which order things happen, what must exist before what, and when it is legal
to save.

## 1. Goals and Non-Goals

Goals:

1. Start from a **minimal, non-Lisp boot kernel** (BOOT.md 1) and nothing else
   but bytes delivered from outside the machine.
2. Accept those bytes from **whatever source QEMU can offer** (a file on the
   ESP, a second disk, `fw_cfg`, a serial or TCP stream, a network server) with
   one narrow interface, so that new sources are a driver, not a redesign
   (section 4).
3. End with a full Lisp system (compiler runtime, loader, CLOS, streams, REPL)
   and **write it to disk** so that later boots skip this entire process.
4. Make the result **reproducible**: the same inputs give the same image,
   bit for bit (section 10), so a cold load doubles as a regression test.
5. Keep every stage individually testable under QEMU with a serial transcript
   (STRATEGY.md 7).

Non-goals:

- Compiling on the target before the compiler itself is loaded: FASLs are always
  produced by a host (the cross-compiler or the previous generation of the
  system, STRATEGY.md 6).
- Incremental development after the first image. After one image exists, the
  usual loop is "boot the image, load changed FASLs, optionally save again"
  (section 11.3); a full cold load is needed only when the cold set, the ABI,
  or the object layout changes.
- Network installation, secure boot, or multi-machine provisioning.

## 2. Terms and Inputs

| Term | Meaning |
|------|---------|
| **Boot kernel** | the small non-Lisp program that owns the machine until Lisp is running: entry stub, memory setup, mini-loader, native action executor, trap handlers, GC (BOOT.md 1; REGISTERS.md; GC.md) |
| **Cold set** | the minimal ordered list of FASLs that must be linked by the mini-loader because the Lisp loader does not exist yet (BOOT.md 8.1) |
| **Warm set** | everything else needed for the full system; loaded by the *Lisp* loader once the cold set is up (BOOT.md 10 step 5) |
| **Bundle** | a concatenation of FASLs framed `LFB1 | length | index | crc32` (FASL.md 11) |
| **Cold source** | the channel that delivers the cold bundle (and, later, the warm bundle) into the machine (section 4) |
| **Image** | the saved core file (SAVE-RESTORE.md 3.3), written to a disk or partition (section 9) |
| **Image builder** | the host tool that produces the boot kernel, the bundles and, for QEMU, the disk layout (STRATEGY.md 6) |
| **Stage area** | a range of memory outside the arena where the cold source's bytes are staged before they are linked (section 8) |

Inputs of a cold load, all produced by the host:

1. `BOOTX64.EFI`: the boot kernel as a UEFI application (the first-cut OS
   already builds this, DECISIONS.md section 5).
2. `cold.bundle`: the cold FASLs in link order.
3. `warm.bundle`: the warm FASLs in link order (may be empty in early
   milestones).
4. A **build manifest** (a small text or Lisp-readable file inside
   `cold.bundle`'s first frame): ABI constants hash, layout hash, feature hash,
   list of members with their purpose (cold/warm), the name of the startup and
   toplevel functions to record in the saved image, and the intended
   `--dynamic-space-size` and friends (BOOT.md 12).

## 3. The Machine at Cold Start

When the boot kernel gets control there is no Lisp object anywhere in memory
except what the kernel builds itself. Precisely:

- No symbols, packages, layouts, fdefns, or strings except the hand-built static
  objects of BOOT.md 6 (NIL, T, markers, trampolines, a handful of strings, the
  bootstrap layouts).
- No collector activity: GC is *inhibited* until the end of phase 8 (BOOT.md
  10); the dynamic space is empty.
- No devices except what the firmware left usable: the serial console and
  whatever the UEFI boot loader stage reads **before** `ExitBootServices()`
  (BOOT.md 3.2 item 5).
- No filesystem, no block layer, no threads other than thread 0 (BOOT.md 7.2).

The cold load therefore proceeds in the order **bytes, then objects, then
code, then drivers, then everything else**: the device and filesystem code that
could fetch the warm set later is itself part of the cold set or the warm set,
and the very first bytes must arrive by a path that needs no Lisp at all
(section 4).

## 4. Getting Bytes into the Machine: Cold Sources

### 4.1 The interface

The boot kernel and, later, the Lisp loader read their input through one
interface, the **cold source**:

```
source-open   name            -> handle     ; "cold", "warm", or a member name
source-length handle          -> bytes
source-read   handle off len buf -> bytes read   ; random access, may be short at EOF
source-close  handle
```

The interface is *random access* because the mini-loader (BOOT.md 8.3)
validates frames before touching them and the Lisp loader (FASL.md 7) may
revisit members. Sources that can only stream are wrapped by a staging buffer
(4.4). Every call is synchronous; there is no scheduler yet.

### 4.2 Transports

| # | Source | What QEMU provides | Needs after `ExitBootServices` | Notes |
|---|--------|--------------------|--------------------------------|-------|
| S1 | **File on the ESP**, read by the UEFI loader stage into the stage area before exiting boot services | `-drive file=fat:rw:esp,format=raw` (a host directory presented as a FAT volume) or a built disk image | nothing; the bytes are already in RAM | simplest and the default; limited only by RAM; no driver needed (OVMF's `EFI_SIMPLE_FILE_SYSTEM_PROTOCOL`) |
| S2 | **Raw block device** | a second drive: `-drive file=cold.bundle,format=raw,readonly=on,if=none,id=cold -device virtio-blk-pci,drive=cold,serial=DJOSCOLD` | virtio-blk driver (DRIVERS.md 9.2) or UEFI `EFI_BLOCK_IO_PROTOCOL` read before exit | the same path later reads the warm set and writes the image; selected by the device serial string |
| S3 | **`fw_cfg` blob** | `-fw_cfg name=opt/org.djos/cold,file=cold.bundle` | port I/O at 0x510/0x511 (selector/data) or the DMA interface; no PCI | tiny driver, no interrupts, good for the very first bundle; the kernel looks the item up in the file directory (selector 0x19) |
| S4 | **Serial/TCP stream** | `-serial tcp:127.0.0.1:45871,server=on,wait=on` (the test harness already serves the console this way, kernel-test.lisp) | the 16550 driver the kernel already has | needs the request/response protocol of 4.3 because the UART has a 16-byte FIFO and no flow control |
| S5 | **Network** | `-nic user,tftp=dir,bootfile=...` (QEMU's built-in TFTP/HTTP forwarding) | virtio-net + UDP/TCP stack (DRIVERS.md 11) | for later milestones, once the stack is in the warm set |
| S6 | **Host directory over 9p/virtfs** | `-virtfs local,path=dir,mount_tag=djos,security_model=none` | virtio-9p driver | convenient for the development loop (11.3), not for the first cold load |

**Recommended arrangement**:

1. The **cold bundle** and the **boot kernel** arrive by S1 (preloaded by the UEFI
   loader stage). Cold loading therefore needs no driver beyond the UEFI
   services that exist before `ExitBootServices()`.
2. The **warm bundle** arrives by S1 as well in early milestones (preloaded
   into the stage area), then by S2 or S6 once the virtio drivers exist, and
   by S5 when the network stack exists. The Lisp loader reads through the
   source interface, so the switch needs no loader change.
3. The **saved image** goes to a block device (section 9) and never over S4.
4. S3 and S4 are fallbacks for machines without a usable ESP file (for
   example direct `-kernel` style experiments) and for bring-up of the very
   first serial-only milestone.

### 4.3 Serial stream protocol (S4)

A request/response protocol makes the stream random access. All integers are
little-endian; every message is `type(1) | length(4) | payload | crc32(4)`:

| Message | From | Payload |
|---------|------|---------|
| `HELLO` | guest | magic `DJOS`, protocol version, boot-kernel build id |
| `OPEN` | guest | name (UTF-8) |
| `OPENED` | host | handle (u32), total length (u64) or an error code |
| `READ` | guest | handle, offset (u64), count (u32, at most 4096) |
| `DATA` | host | handle, offset, bytes |
| `CLOSE` | guest | handle |

The guest sends nothing until the UART is initialised and the host's
`HELLO` banner has been seen (bytes sent to an uninitialised UART are lost;
the harness already waits for the guest's prompt before sending input). A
corrupted message (CRC mismatch) is answered by re-sending the request, up to
3 times, then the cold load fails (section 12). The host side is a few
dozen lines in the image builder.

### 4.4 Staging

For random-access sources the kernel reads on demand. For stream-only
sources, or when the boot loader stage preloads, the bytes are copied into a
**stage area** (section 8) first. The mini-loader then works from memory
exactly as BOOT.md 8 describes ("the boot loader loads it into memory
alongside the boot kernel, and the boot information block gives its
address and length").

### 4.5 Example: first cold load under QEMU

```
qemu-system-x86_64 -machine q35 -m 1G -smp 1 -display none \
  -drive if=pflash,format=raw,readonly=on,file=OVMF_CODE.fd \
  -drive if=pflash,format=raw,file=OVMF_VARS.fd \
  -drive file=fat:rw:build/esp,format=raw \
  -drive file=build/djos.img,format=raw,if=none,id=sys \
  -device virtio-blk-pci,drive=sys,serial=DJOSSYS \
  -serial stdio -no-reboot
```

`build/esp` holds `EFI/BOOT/BOOTX64.EFI` (the boot kernel), `cold.bundle` and
`warm.bundle`. `build/djos.img` is a blank GPT disk with an ESP and one
partition of type `DJOS-IMAGE` (BOOT.md 14.2); the saved image will be written
there. Everything else is the same as in the existing test harness
(`kernel-test.lisp`).

## 5. Stages of the Cold Load

| Stage | Name | Where specified | Result |
|-------|------|-----------------|--------|
| C0 | Firmware and stage-in | 6.1 | boot kernel running; cold and warm bundles in the stage area; UEFI boot services exited |
| C1 | Boot kernel setup | BOOT.md 2-7 | long mode, memory map, arena, page and card tables, static objects, thread 0, GC inhibited |
| C2 | Cold link | BOOT.md 8 | every cold member placed, resolved, relocated |
| C3 | Cold init | BOOT.md 9 | packages, symbols, layouts and the Lisp loader usable; first Lisp code running |
| C4 | Hand-off | BOOT.md 10 steps 1-4 | GC roots registered, heap verified (debug), GC enabled |
| C5 | Warm load | 6.5 | compiler runtime, CLOS, streams, drivers, filesystem, REPL support loaded by the Lisp loader |
| C6 | Pre-save checks | 6.6, 9.1 | one thread, no foreign state, startup/toplevel functions chosen, heap verified |
| C7 | Save | SAVE-RESTORE.md 3; 9 | image on disk, system halts |
| C8 | Verify | 9.4 | the saved image boots (a fresh QEMU run) and passes the smoke test |

C0-C4 are *the cold boot proper*; BOOT.md specifies them as phases 0-8. COLD.md
adds C0's stage-in, C5-C8, and the ordering rules between them.

## 6. Stage Details

### 6.1 C0: Firmware and stage-in

1. OVMF starts `BOOTX64.EFI` from the ESP. The UEFI stage of the boot kernel
   (before `ExitBootServices()`) opens `\cold.bundle` and `\warm.bundle` through
   `EFI_SIMPLE_FILE_SYSTEM_PROTOCOL`, allocates **`EfiLoaderData`** pages for the
   stage area, reads the files into it, and records `(base, length, crc32)` of
   each in the boot information block (BOOT.md 2).
2. It checks the first frame's manifest against the constants compiled into
   the boot kernel (`feature_hash`, `layout_hash`, `abi_hash`; FASL.md 4). A
   mismatch means the bundles and the kernel were built from different
   sources: fatal before anything is touched.
3. It records which block devices expose a partition of type `DJOS-IMAGE`
   (for C7) and the serial-console parameters.
4. It calls `GetMemoryMap()`, then `ExitBootServices()` (BOOT.md 3.2 item 5).

*Implemented (6.8):* item 1 for `\warm.bundle` only (the cold bundle is still
embedded in the kernel), without the manifest check of item 2.

If the files are not on the ESP, S2/S3/S4 are tried in that order with the
same manifest check, using the interface of 4.1. The stage area is excluded
from the usable raw blocks (BOOT.md 3.2 item 3), so the arena never overlaps
it until C4 releases it.

### 6.2 C1: Boot kernel setup

Exactly BOOT.md phases 0-5 (sections 2-7). Two cold-load specific points:

- **No image lookup.** The kernel's "is there a saved image?" test (BOOT.md 14.1)
  is bypassed by the boot parameter `--cold` or, when the test finds no valid
  image, falls through to this path by default.
- **Sizes come from the manifest.** The spaces are sized for the *warm* load
  and the save, not just the cold set: static and immobile space must hold the
  full system's code and symbols (the loader never moves them); the dynamic
  space must hold everything the warm load allocates plus enough room for the
  full pre-save collection (SAVE-RESTORE.md 3.2 copies live data again).

### 6.3 C2: Cold link

BOOT.md 8.2-8.4 (mini-loader), unchanged. The member table built here
(`.linit` streams, `.lroots`, `.lgcmap` extents) is the only record that the
later stages and the saved image have of cold members; it lives in the boot
heap until C4 moves what is needed into static space (BOOT.md 10 step 1).

### 6.4 C3 and C4: Cold init and hand-off

BOOT.md 9 and 10 (steps 1-4). After this point:

- `intern`, `find-package`, `funcall` through fdefns, `defstruct`, the layout
  system, the condition system core and the Lisp FASL loader all exist.
- The kernel's native action executor and the mini-loader are finished with
  and are never called again in this boot. (They remain in the saved image as
  runtime code because the restore entry may still need them, SAVE-RESTORE.md
  3.3, but nothing in a normal boot calls them.)
- The heap contains only cold members (immobile/static) and whatever cold init
  allocated in dynamic space.

### 6.5 C5: Warm load

The Lisp loader (FASL.md 7), now the only loader, loads `warm.bundle` through
the source interface (4.1) in member order with ordinary merge and redefinition
semantics (FASL.md 7.3). Constraints and conventions:

1. **Ordering is a topological sort** computed by the image builder from each
   member's undefined-symbol list (FASL.md 5.2). A member may call only
   functions defined by itself or an earlier member, except through fdefns
   whose definition is guaranteed by a later `.linit` of an earlier member
   (documented in the manifest).
2. **Layered bring-up**, in this order, each layer tested before the next is
   loaded (STRATEGY.md M3-M6):
   1. printer/reader/`format`, streams over the serial console (so every later
      layer can report errors);
   2. the condition system and a debugger-lite that prints a backtrace and
      returns to the REPL;
   3. CLOS and the rest of the standard object system (compiler can begin with
      host-built structures in the image, STRATEGY.md M3);
   4. the compiler runtime and the evaluator that compiles each form;
   5. the HAL and drivers needed for C7 (virtio-blk or NVMe, GPT parsing;
      DRIVERS.md 5-10; HAL.md H4-H6);
   6. the filesystem layers that C7 and ordinary operation need (block layer,
      GPT, read-only FAT32 for the ESP; OS.md 11).
3. **Code destination.** Code and symbols go to immobile/static space as
   their headers say (FASL.md 7.2); data goes to dynamic space. Because GC is
   now enabled, loading may collect; the loader keeps no raw pointers across
   an allocation (it registers its working set as roots).
4. **Load-time side effects are replayed, not recorded.** A `.linit` action
   runs once, in this boot. The saved image contains its *effects* in the heap
   (SAVE-RESTORE.md 4.9); it does not contain the actions.
5. **Host-supplied forms** (the equivalent of SBCL's `(load "build.lisp")`
   steps) are expressed as `CALL-THUNK` actions in a final warm member, so
   there is exactly one mechanism.

### 6.6 C6: Pre-save checks

Before saving, the cold-load driver (a Lisp function in the last warm member,
named `SYSTEM::COLD-FINISH`) performs, in order:

1. Run `*cold-finish-hooks*`: drop caches, close streams, reset the
   `*gensym-counter*` and the random state to fixed values (section 10).
2. Verify the **heap** with the debug verifier (GC.md 10) and the **symbol and
   package invariants** (every symbol has a home package or none; no symbol
   table references a dead symbol).
3. Verify there is exactly one Lisp thread (SAVE-RESTORE.md 3.1 item 2) and no
   dynamic bindings are in effect at the point of save (specials unwound to
   the base; their global values are what is saved).
4. Check that nothing in the heap refers to **boot-only** memory: the stage
   area, the boot heap, boot stack, or the UEFI loader's copies. A pointer
   into one is a bug in the loader or a missing relocation; the verifier walks
   every slot and reports the first offender.
5. Choose the **startup function** and the **toplevel function** and store
   their descriptors in the static roots from which the save function copies
   them into the core header (SAVE-RESTORE.md 3.4). By convention the startup
   function is `SYSTEM::RESTORE-STARTUP` (reopen devices, streams, command
   line, hooks; SAVE-RESTORE.md 4.8 step 3) and the toplevel is
   `SYSTEM::TOPLEVEL-INIT`.

Then it calls `(save-lisp-and-die ...)` with the arguments of section 9.

### 6.7 Library FASL files (implemented interim loader)

Until the Lisp loader of FASL.md 7 exists, compiled code loads FASL files at
run time through the kernel's member loader (the one that links the cold
bundle, BOOT.md 8.3). This is how the cold image and the OS session load the
**library**, `lib/*.lisp`, and any other bundle built the same way.

**Building (host).** `djos-cold:build-library` compiles `*library-sources*`
(`lib/lists.lisp`, `lib/numbers.lisp`, `lib/strings.lisp`) in order into one
`LFB1` bundle (FASL.md 11), each member linked against the earlier ones only,
never against the cold set, so any image can load it. A generated last member
holds `LIBRARY-EXPORTS`, a function of no arguments returning an alist of
`(name . function)` for every library `DEFUN`, in source order; each function
is a closure over an entry the loader resolves. `write-library` writes the
bundle as a file: `build.lisp` writes `build/lib.fasl`, and
`make-data-disk.lisp` puts `lib.fasl` on a new data disk.

**Loading (target).** `fasl-loader.lisp` (cold member 4 after the storage
stack, and part of the OS program) defines:

| Function | Effect |
|----------|--------|
| `(load-fasl path)` | reads the file from the data volume, loads it with `load-fasl-bytes`, prints `DJOS: loaded <path>, N functions`, returns N; a REPL command |
| `(load-fasl-bytes string)` | stages the bundle in the DMA pool, checks every frame (magic, length, CRC-32), links it, calls the last member's entry and binds each `(name . function)` it returns to the symbol of that name in `COMMON-LISP-USER` |
| `(library-function name)` | the function bound to NAME, for compiled code that was built without knowing it |

Linking is the raw primitive `(load-bundle address length code-area)`
(export `GENERIC-LOAD-BUNDLE`): the kernel's bundle loader with the members'
code placed in CODE-AREA, also from the DMA pool, instead of the boot heap.
It returns the raw entry address, which `(entry-closure address)` turns into
a closure of no arguments. Undefined symbols resolve against the kernel's
exports, then against every member loaded so far (the cold set's, or the OS
program's), in load order. The bundle stays where it was staged, because
later loads resolve against its symbol tables; nothing is ever unloaded.

**Errors.** A malformed file fails the frame check with a message (`not a
FASL bundle`, `truncated FASL member`, `FASL member CRC mismatch`) before the
kernel sees it. A failure inside the kernel loader (an unresolved symbol, a
COFF object it does not accept, more than 64 members) prints the kernel's
message and, because the loader was entered from compiled code, restores the
caller's boot-heap pointer and unwinds to the REPL guard like a trap; at boot
the same failures halt. Members linked before the failure stay registered.

**Conventions and limits.** A loaded function replaces the symbol's function
cell, so in the REPL it shadows an evaluator builtin of the same name; the
library avoids those names and the compiler's primitive names. The REPL
evaluator calls functions of at most 3 arguments. There are no `.linit`
actions, symbols or data sections (section 13): a member is a single code
section as the cross-compiler writes it.

**Images.** The same member records let a session save and restore its whole
heap. `(disk-save path)` and `(disk-restore path)`, also in
`fasl-loader.lisp`, write and read an image: an LFB1 bundle holding the heap
and the frames of the members linked at run time. Restoring requires the cold
set that saved the image and relinks run-time members the session lacks
(SAVE-RESTORE.md 8).

### 6.8 Warm load from the ESP (implemented interim C5)

The cold image loads its warm set with a loader written in the cross-compiled
subset, `cold-fasload` (`cold-fasload.lisp`, cold member 5), from FASL members
in the format of FASL.md (header, sections, `.linit`). The kernel's member
loader still links the cold bundle; the warm set no longer goes through it.

**Stage-in (C0).** A kernel built with `:warm :esp` (`build-cold-image`'s
default, `:warm-transport :esp`) opens `\warm.bundle` on the volume the image
was loaded from (`EFI_LOADED_IMAGE_PROTOCOL.DeviceHandle`,
`EFI_SIMPLE_FILE_SYSTEM_PROTOCOL`), takes its size with `SetPosition`/
`GetPosition`, reads it into `EfiLoaderData` pages below 4 GiB
(`AllocateMaxAddress`), and after `ExitBootServices()` writes the **boot
information block** (BOOT.md 2) at static base + 3392: magic `DJOSBOOT`,
version 1, the bundle's address, length and CRC-32, flag bit 0, and the
ACPI RSDP (D51). Every
kernel writes the block; without a file the length is 0. Loader-data pages
are not conventional memory, so the boot heap and the arena never take them.

**Boot disk.** The tests boot the image from its `esp/` directory (QEMU's
virtual FAT). `djos-os:build-cold-disk!` (which `build.lisp` ran, into
`build/cold/`, until D97 step 2) also packages it as a GPT/FAT32 disk, `djos-cold.img` and
`djos-cold.vhdx`, holding `\EFI\BOOT\BOOTX64.EFI` and `\warm.bundle`. Since
`warm.bundle` is not an 8.3 name, the image writer (`disk-image.lisp`) stores
it as a VFAT long name with the alias `WARM~1.BUN`, and the firmware's FAT
driver opens it by the long name. `.\run-hyperv.ps1 -Cold` booted that disk in
a Hyper-V generation 2 VM (until D97 step 2): the cold load (including the data volume through
VMBus/StorVSC), then the warm load, with the output on COM1. The kernel halts
when the entry returns, so the script turns the VM off once it has printed
`compiled code returned N` or an error that halts it.

**The FASL members (host).** `djos-cold:build-fasl-bundle` turns each warm
source into one member (`fasl-writer.lisp`). Its sections are `.lfasl` (the
64-byte header of FASL.md 4, with the layout and ABI hashes and the digest of
the sections after it), `.ltext` (the cross-compiler's code and its REL32
relocations), `.ldata` (data words, if any) and `.linit`. Each top-level form
becomes an action, in source order:

| Form | Member content | Action |
|------|----------------|--------|
| `(defun name ...)` | code | `DEFINE-FUNCTION` fdefn, function, signature (a third, immediate operand: the parameter count, plus `(required + 1) * 65536` for `&optional`) |
| `(defparameter var literal)`, LITERAL a fixnum, NIL or T | its descriptor in `.ldata` | `SET-SYMBOL-VALUE` |
| `(define-address var "NAME")` | an `.ldata` word with an `ADDR64` relocation against the undefined symbol NAME | `SET-SYMBOL-ADDRESS` (`#xF0`): VAR's value is the address as a fixnum |
| any other form, `defvar` included | a thunk `%TOPLEVEL-<member>-<n>` of no arguments | `CALL-THUNK` |

Name operands are undefined symbols of kind `#x04` (fdefn) or `#x01` (symbol);
`PKG::NAME` names a package, a plain name `COMMON-LISP-USER`.

**Loading (target).** The cold entry, `cold-start` (`cold/main.lisp`), first
finishes the cold load: `cold-main` runs on the cold set alone. It then prints
`DJOS: cold load finished` and switches to the warm load by calling
`(cold-fasload)`, and returns `cold-main`'s value. It reads the block, checks the CRC of the
staged bytes, and walks the bundle with an in-memory reader (bounds-checked
little-endian reads over raw memory). Each `LFB1` frame must carry the next
index and a matching CRC-32. For each member it then:

1. reads the section table and checks the header: `.lfasl` is section 1, the
   magic, `version_major`, the layout and ABI hashes, and the section digest;
2. copies `.ltext` and `.ldata` to the DMA pool (never moved or freed);
   `.lfasl` and `.linit` are read where they are staged;
3. gives every symbol an address. A defined one is its section's address plus
   its value. An undefined one is looked up among the warm functions linked so
   far, then through the raw primitive `(resolve-name address)` (export
   `GENERIC-RESOLVE-NAME`: the kernel's exports, then the cold members); kinds
   `#x01` and `#x04` are names to intern, not addresses;
4. applies the relocations of `.ldata`, then `.ltext`: `REL32` (with a range
   check) and `ADDR64`;
5. adds its external functions to the name index, then runs its `.linit`
   actions in order. `DEFINE-FUNCTION` binds the symbol's function cell to
   `(entry-closure address signature)`; `CALL-THUNK` calls
   `(entry-closure address)`.

`cold-fasload` prints `DJOS: warm bundle loaded, N members`, or `DJOS: no warm
bundle` when the block describes none. Any error stops the boot with `DJOS:
cold-fasload: <message>`, for example `bundle member CRC mismatch`,
`unresolved symbol NAME`, `unsupported relocation type N` or `unsupported .linit
opcode N`. There is no REPL guard yet (BOOT.md 14.1).

**Limits.** Only the four sections above, only `REL32` and `ADDR64`, and only
opcodes `#x01`, `#x02`, `#x07` and `#xF0`. There are no `.lsym`, `.lfdefn`
or `.llayout` sections: symbols are interned in the heap when an action names
them. Loaded code is not in the kernel's member table, so `load-bundle`, the
library and images do not resolve against warm functions. The serial
transport (`:warm-transport :serial`, `:warm t`) remains for its test: the
kernel links the warm sources' `DEFUN`s itself and calls the first one.

### 6.9 Genesis: the CLC runtime from the initrd (implemented, D43)

For the CLC runtime (DECISIONS.md D38, D42) the cold set is the **genesis
unit**, linked into the kernel. It holds the runtime's raw package registry
and early error handler (`clc-runtime/boot.lisp`), the primitives' functions
and the cold loader (`clc-runtime/genesis.lisp`). Everything else is warm.
The UEFI stage stages the initrd (`DJOSINRD`, D42) as `\warm.bundle`. The genesis
unit's last toplevel form, `%genesis-load`, links and runs every `.fasl`
file of the initrd in order:

1. the runtime's warm modules `/boot/NAME.fasl`, one CLC unit per runtime file
   in load order: `lists`, `struct`, `sequences`, `arrays`, `numbers`,
   `floats`, `strings`, `types`, `packages`, `symbols`, `conditions`,
   `hashtables`, `streams`, `reader`, `print`, `format`, `pprint`, `eval`,
   `clos`, `subtypep`, `pathnames`, `environment`, `system`, then `macros`
   and `loop` for the target;
2. any later `.fasl` files, such as the stage-0 compiler `/warm/compiler.fasl`
   and a program's own unit.

The loader conses nothing and calls no warm function. It reads the staged
bytes in place and keeps its tables in the DMA pool. It checks the boot
information block, the initrd's magic and CRC-32, and each LFB1 frame's
magic, index and CRC-32. It copies each unit's code to the DMA pool, applies
its REL32 relocations against the kernel's exports and the genesis unit's
routines (`resolve-name`, each name once per unit), and calls the unit's
entry. It prints `DJOS: genesis: initrd of N bytes, M files`, then `DJOS:
fasloaded NAME, N bytes` per module. A failure prints `DJOS: genesis:
<message>` and halts, for example `unresolved symbol NAME` or `a module
member fails its CRC-32`. Once the runtime is loaded, `load-warm-modules`
installs the initrd's other files in the volume in memory and loads the
remaining `.fasl` files. The modules genesis has loaded are neither installed
nor loaded again (`*genesis-modules*`; each module is recorded before it
runs).

**The genesis disk.** `build.lisp` writes `build/genesis/djos-genesis.img`
and `djos-genesis.vhdx` (`build-genesis-disk!`, `clc-genesis.lisp`), a
GPT/FAT32 disk. Its ESP holds the genesis kernel (640 MiB DMA pool, D139) and
`\warm.bundle`, an initrd of:

- the runtime modules;
- `/src/compiler.lisp`;
- the stage-0 compiler `/warm/compiler.fasl`;
- `/boot/zz-listener.fasl`, a unit that calls `listener`.

Once the disk is written, the boot needs nothing from the host. Genesis
links the runtime and the compiler from the disk, and `listener`
(`system.lisp`) reads typed forms and evaluates them in COMMON-LISP-USER.
The disk's kernel has the console stack (`:console`), so output also goes to
the framebuffer, and input comes from COM1, the PS/2 keyboard or the Hyper-V
synthetic keyboard: the console reads bytes through `input-poll` (streams.lisp; a kernel export
until D97; a kernel without the console has no i8042 probe, so COM1 only), and under Hyper-V the listener first opens the
synthetic keyboard (`vmbus-keyboard-start`, DRIVERS.md 7a). Lines are echoed
and edited, and the console turns input on only for the listener. The listener prints the values, reports an error
and goes on, and `(quit)` ends it. `compile-file` compiles natively and
`fasload` loads the result.

`build.lisp` also writes a **self-host disk**, `djos-genesis-selfhost.{img,vhdx}`.
Its last unit runs `/src/selfhost.lisp` from the initrd, the fixed-point
script of D42, with no input: the target compiles the compiler, loads the
result, compiles it again and compares. `.\run-qemu.ps1` boots the listener disk,
the default boot since D97, with the listener in its window and the terminal. The CLC-QEMU test `genesis-disk-listener`
boots the raw image itself, not a host directory, and types a session over
TCP. CLC-SELFHOST's `genesis-disk-fixed-point` boots the self-host disk with
only a serial log attached. `run-hyperv.ps1 [-SelfHost]` boots
either disk in a Hyper-V generation 2 VM. Hyper-V's COM1 keeps only the
first byte of a multi-byte pipe write, so input goes one byte at a time.

## 7. The Cold Set

### 7.1 Contents

The cold set contains exactly what the mini-loader and the first `CALL-THUNK`
need, nothing more; it should stay in the low hundreds of definitions:

| Group | Contents |
|-------|----------|
| Object primitives | type predicates, `cons`/list basics, `vector`, `string`, `symbol` accessors, `fixnum` arithmetic (and bignum arithmetic if the cold set uses it), equality, hash tables (the simple kind the package code needs) |
| Packages and symbols | `make-package`, `find-package`, `intern`, `find-symbol`, `export`, `import`, `shadow`, `use-package`, `in-package`, `gensym` (the library that `packages.lisp` already implements for the evaluator is the model) |
| Layout bootstrap | `layout` registration, `%instance-ref` family, `defstruct` support for the structures the later cold members use |
| Loader | the Lisp-side FASL loader and its `.linit` interpreter (FASL.md 8), the source-interface wrappers (4.1) |
| Conditions | the minimum to signal fatal errors with a message and a backtrace to the serial console |
| GC interface | `gc`, `gc-inhibit`, generation/space queries, `room` |
| Output | `write-string` to the console and fixnum printing, enough for progress and error messages |
| Pathnames | the CL pathname functions (DATA-DISK.md 7.1), one member before storage (`pathnames.lisp` `pathname-program`) |
| Storage | the block layer, virtio-blk, VMBus/StorVSC and FAT32 of DATA-DISK.md, and `directory`, `probe-file` and `truename` (DATA-DISK.md 7): the OS session's definitions, as one member (`storage.lisp` `cold-storage-program`) |

### 7.2 Rules

1. **One definition per name** (BOOT.md 8.2 "Redefinition/merge rules").
2. **No `.linit` action uses a feature of a later member** (BOOT.md 8.1; checked
   by the builder).
3. **No code that allocates in the dynamic space before C4** unless it is a
   `CALL-THUNK` in cold init (BOOT.md 8.4: no dynamic objects exist before
   hand-off, so there are no old-to-young references to track).
4. **No unresolved undefined function at the end of C3**: every fdefn a cold
   member calls must have a definition or an explicit `undefined-function`
   marker recorded in the manifest.
5. **Hash and layout constants are fixed at build time** (FASL.md 4) and the
   boot kernel refuses to cold load a bundle whose constants differ.

## 8. Memory Budget During a Cold Load

| Region | Holds | Released |
|--------|-------|----------|
| Boot image | boot kernel code and data, boot stack, `.bss` | never (becomes runtime code in the image) |
| Stage area | `cold.bundle`, `warm.bundle` (if preloaded), the boot information block copy | at C4 (BOOT.md 10 step 4) for the cold bundle; the warm bundle when the warm load finishes |
| Boot heap | raw block list, page table, card table, thread 0, member table | the member table moves to static space at C4; the rest remains (it is not saved, SAVE-RESTORE.md 3.5) |
| Static space | hand-built objects, `.lsym`, `.ldata` | never |
| Immobile space | `.lfdefn`, `.llayout`, `.ltext` | never (holes swept by the pre-save GC) |
| Dynamic space | everything allocated after C4 | collected normally; compacted at save |

Sizing rule of thumb for the first full image: `dynamic = 4 x (size of
warm.bundle)` and `dynamic >= 2 x (live data at save)`, because the pre-save
collection copies all live data once and the compacted image must still fit
(SAVE-RESTORE.md 5: images above 4 GiB are an error). The builder warns when
the manifest's sizes are below these bounds.

## 9. The Save Step

### 9.1 Preconditions

All of 6.6. In addition: the destination must be writable and large enough
(section 9.2), and the machine must not be in the middle of a driver
transaction on the destination device (the save function quiesces it).

### 9.2 Destination

The image is written **raw into a dedicated GPT partition** of type
`DJOS-IMAGE` (a GUID the image builder assigns), never into a file on the
ESP: writing a raw partition needs only the block driver, whereas writing a
FAT file needs a write-capable filesystem that the cold system does not have
(read-only FAT32 is the milestone, STRATEGY.md M6). Layout:

```
 GPT disk
   partition 1   ESP (FAT32)         BOOTX64.EFI (boot kernel), cold.bundle, warm.bundle
   partition 2   DJOS-IMAGE slot A   saved image (PE32+ core, SAVE-RESTORE.md 3.3)
   partition 3   DJOS-IMAGE slot B   previous image or scratch (A/B update, BOOT.md 16)
```

An **image header block** at the start of each slot (in addition to the core's
own header) lets the boot kernel validate a slot before reading the whole
thing:

```c
struct slot_header {          // 4096 bytes at offset 0 of the partition
    char     magic[8];        // "DJOSIMG\0"
    uint32_t version;
    uint32_t flags;           // bit0 VALID, bit1 BOOTABLE, bit2 PENDING-TRIAL
    uint64_t sequence;        // monotonically increasing; the larger valid one wins
    uint64_t image_offset;    // from start of partition (4096)
    uint64_t image_length;    // bytes of the core file
    uint32_t image_crc32;
    uint32_t build_id[4];     // == core_header.build_id
    uint8_t  reserved[4044 - 8]; 
};
```

The slot is written **image first, header last**, then flushed; the header's
`VALID` flag is the commit point. A power loss before the header write leaves
the previous slot untouched.

### 9.3 Process

SAVE-RESTORE.md 3.2-3.10 describe the dump itself (full collection, compact
dynamic space, canonical order, section layout, relocation info). The cold
load adds:

1. The output goes through the block driver, not a stream: the save function
   builds the image **in the stage area or a reserved write buffer** in 1 MiB
   chunks and writes each chunk, so no filesystem code is on the path.
2. The runtime code (boot kernel) is embedded in the image's `.ltext`
   (**executable core**, SAVE-RESTORE.md 3.9) *and* a copy of the boot kernel
   remains in the ESP as `BOOTX64.EFI`: the ESP copy is a small stub that
   finds and starts the image (BOOT.md 15), so the two can be updated
   independently.
3. After the last chunk and the header, the function writes the CRC, flushes
   the device (`FLUSH` in virtio-blk, NVMe flush), and then halts or reboots
   as configured by `--after-save` (`halt` for development, `reboot` for the
   automated verification of 9.4).
4. The function never returns (SAVE-RESTORE.md 3.1 item 5).

### 9.4 Verification (C8)

The build is not finished until the image has booted:

1. The builder starts a **fresh QEMU** with the same disk (ESP stub + slot A)
   and *without* `cold.bundle`/`warm.bundle` on the ESP, so a successful
   boot cannot be a hidden cold boot.
2. The restored system runs a **smoke test** named in the manifest (typically
   `(sys:run-smoke-tests)`: allocation and GC, package round trip, compile and
   run a function, read a block, print the result) and prints a final line
   such as `DJOS: smoke ok build <build-id>`.
3. The builder checks the serial transcript; failure fails the build.

## 10. Determinism and the Bootstrap Fixpoint

Two cold loads of the same inputs must write the same image. The properties
that make this true, each enforced by a test (section 13):

1. **Inputs are a pure function of source** (STRATEGY.md 6): no timestamps, host
   paths, or random numbers in FASLs or the manifest.
2. **Ordered everything:** bundle order, symbol interning order, hash-table
   iteration (address-independent hashes only, symbol-name hashes seeded from
   `symbol_hash_seed`, SAVE-RESTORE.md 3.4), package symbol lists.
3. **Fixed seeds:** the random state, `*gensym-counter*`, the table-growth
   policy, and the arena base are fixed for the cold load.
4. **No interference from the environment:** no reading of the clock, no
   device-dependent data, no environment variables in the heap at save. The
   command line and the boot information block are *not* part of the saved
   heap (SAVE-RESTORE.md 3.5).
5. **Canonical copying order** at save (SAVE-RESTORE.md 3.2).

The **bootstrap fixpoint** (STRATEGY.md M-bootstrap): once the system can
compile itself, the target-built FASLs (built inside image *N*) replace the
host-built ones, and a cold load from them must write an image *N+1* with
`image(N+1) == image(N)`. Until then the weaker check is "the same bundles twice
give the same bytes", i.e. save twice and compare.

## 11. Tooling and the Development Loop

### 11.1 Image builder (host)

A host function `(build-image :cold-set ... :warm-set ... :out dir)`:

1. cross-compiles each source file to a COFF FASL (FASL.md 13);
2. orders the members (section 6.5, topological) and writes `cold.bundle`,
   `warm.bundle` and the manifest;
3. builds `BOOTX64.EFI` from the boot kernel sources;
4. creates the ESP directory tree and a blank GPT disk image with the two
   `DJOS-IMAGE` partitions;
5. returns the QEMU command line of 4.5.

### 11.2 Cold-load driver (host)

`(cold-load)` runs the image builder, starts QEMU, follows the serial
transcript, enforces a timeout per stage (C0-C8 each have a wall-clock budget),
and extracts the image from the disk (`dd`-style read of the partition) so
later tests and the real-hardware writer reuse it.

### 11.3 After the first image

| Change | Action |
|--------|--------|
| warm-set source changed | boot the image, load the new FASLs through the Lisp loader (S1, S2, S5 or S6), run tests; save a new image only when stable |
| cold-set source, boot kernel, ABI constants, or object layout changed | full cold load (this document) |
| compiler change that alters generated code | rebuild all FASLs and full cold load (the fixpoint test catches drift) |

### 11.4 Debugging aids

QEMU's GDB stub (`-s -S`) with the object-layout-aware script (STRATEGY.md 6);
`dump-coff-file` on bundle members (LAP.md 10); the stage transcript on the
serial console (each stage prints `COLD Cn: <name> ok`); `--debug-boot`
(BOOT.md 12) for heap verification before GC is enabled.

## 12. Errors and Diagnostics

Errors before C3 use the boot kernel's native fatal routine (BOOT.md 11).
After C3 the condition system exists but may itself be incomplete, so the
policy is conservative:

| Stage | Failure | Action |
|-------|---------|--------|
| C0 | file missing, manifest hash mismatch, source read error after retries | print which source and member, halt |
| C1 | as BOOT.md 11 | halt |
| C2 | bad frame, header, relocation, undefined non-weak symbol | print member index, section, symbol (BOOT.md 11), halt |
| C3 | cold init action failed | print member/action index, halt |
| C4 | heap verifier failed (debug boots) | print the first inconsistency and the object address, halt |
| C5 | a warm member fails to load | print member name and the condition, **continue to the REPL** if the loader and printer work (the system is unsaved, so nothing is lost), else halt |
| C6 | pre-save check fails | print the check name and details, return to the REPL |
| C7 | write failure, destination too small, slot header write fails | the old slot is untouched (9.2); print the error, return to the REPL |
| C8 | restored system does not print the smoke line | the builder fails the build and keeps the transcript |

Every stage prints a one-line banner, e.g. `COLD C2: cold link ok (37
members, 412 symbols, 1.8 MiB)`, so a serial log always shows how far a failing
cold load got.

## 13. Implementation Status

What already exists in the repository (DECISIONS.md section 5 has the detail):

- **C0/C1 (partial):** `kernel.lisp` builds a UEFI PE32+ application that
  exits boot services, builds the page tables, GDT and IDT, carves the arena
  and the card table, and enters compiled code. It does **not** read files at
  C0: the one compiled FASL is embedded in the kernel image
  (`:fasl` data label), and no manifest exists yet.
- **C2 (partial):** an on-target **COFF loader** places and relocates that
  embedded FASL (test "loaded compiled function from COFF object"). The full
  bundle format (`LFB1` frames), `.lsym/.lfdefn/.llayout` placement and the
  per-section spaces are not implemented.
- **C3 (substitute):** the library in `packages.lisp` (packages, symbols,
  reader, printer, evaluator, REPL) is **compiled by the cross-compiler and
  linked into the kernel** (the compiler's `with-prelude`) instead of being loaded
  as cold FASLs; symbols and packages are real heap objects managed by the
  GC. `.linit` actions are not used.
- **C4:** the generational GC, first-object table and verifier run on target
  (`gc-verify`, `gc-count` and the generation counters).
- **Cold build mechanism (done):** `cold.lisp` compiles `cold/*.lisp` to COFF
  members, links them into an `LFB1` bundle (CRC-32 per member, cross-member
  symbol resolution on target) and embeds it in the kernel.
  A source can also be a program another system builds, `(:program name
  system function)`.
- **Pathnames and storage in the cold set (done):** member 2 is the pathname
  functions (`pathnames.lisp`), member 3 the storage stack of DATA-DISK.md
  (`storage.lisp` `cold-storage-program`, the OS session's definitions without
  the REPL's command table). Calls across members pad missing `&optional`
  arguments like calls within one (`*external-minimums*`). `cold-main` prints
  two `merge-pathnames` results, sets storage up, mounts the data volume if
  there is one, prints `(directory "*")` and `(probe-file "hello.txt")` and
  unmounts it, leaving the volume clean. This gives C5 a block driver and a
  file system; the ESP read of 6.1, GPT image slots and the save remain.
- **Library FASLs at run time (done, 6.7):** cold member 4 is the FASL loader
  (`fasl-loader.lisp`); `cold-main` loads `lib.fasl` from the data volume when
  there is one and calls its functions by name. The OS session has the same
  loader as the REPL command `(load-fasl path)`.
- **Warm load from the ESP (done, 6.8):** the UEFI stage stages
  `\warm.bundle` and records it in the boot information block. Cold member 5,
  `cold-fasload`, links the warm FASL members (header, `.ltext`, `.ldata`,
  `.linit`; `REL32` and `ADDR64`) and runs their `.linit` actions.
- **Genesis (done, 6.9):** for the CLC runtime, the kernel carries only the
  genesis unit. Its cold loader brings in the rest of the runtime (packages,
  reader, printer, evaluator, CLOS, the macros) and then the compiler, as
  native FASLs from the initrd.
- **C5 (partial)-C8:** the warm loader of 6.8 implements a subset of FASL.md
  7-8, with no `.lsym`/`.lfdefn`/`.llayout` and no GC registration. The cold
  bundle is not read from the ESP, and there is no save and no image boot.

Mapping to the milestones of STRATEGY.md: M2 (boot stub + FASL load) is the
C0-C2 slice above; M3's cold-load set is section 7; M4 (GC) is C4's collector;
M6 (devices, storage) provides what C5-C7 need; the save/restore milestone
(STRATEGY.md "save, reboot, restore") is C7-C8 plus BOOT.md 14-20.

Suggested order of work from the current state:

1. Stage `\cold.bundle` from the ESP as well (the warm bundle already is,
   6.8), with the manifest check of 6.1.
2. Move the library from "linked into the kernel by the compiler" to **cold
   members** with `.lsym/.lfdefn` sections and the native action executor
   (BOOT.md 9.1), so the evaluator and REPL come from FASLs.
3. Add `fw_cfg` and serial/TCP sources (4.3) for tests that cannot use an
   ESP file.
4. Add the virtio-blk driver, GPT parsing, and the **raw-partition writer**
   (9.2), then the save function with an image header and `--after-save halt`.
5. Implement the restore path of BOOT.md 14-20, then the C8 verification and
   the determinism checks of section 10.

## 14. Tests

| Test | Checks |
|------|--------|
| `cold-stage-in` | the boot kernel reads `cold.bundle` and `warm.bundle` from the ESP, verifies CRCs and manifest hashes, prints the byte counts |
| `cold-source-fw-cfg`, `cold-source-serial` | the same bundle delivered by S3 and S4 gives an identical member table |
| `cold-link` | every cold member placed; no unresolved symbol; static and immobile spaces walkable (BOOT.md 8.4) |
| `cold-init` | packages, symbols and layouts usable; first `CALL-THUNK` runs; `intern` identity holds |
| `warm-load` | the warm set loads, the REPL answers, `gc-verify` is clean |
| `save-image` | the image is written to slot A with a valid header; CRC matches |
| `restore-smoke` | a fresh QEMU boots the image (without bundles) and prints the smoke line |
| `cold-determinism` | two cold loads give identical images |
| `cold-negative` | a bundle with a wrong hash, a bad CRC, a missing symbol, an oversize image each fail at the documented stage with the documented message |

## 15. Summary Checklist

1. Host builds boot kernel, `cold.bundle`, `warm.bundle` and the manifest; all
   hashes agree.
2. UEFI stage stages both bundles into memory (or another cold source delivers
   them), checks the manifest, exits boot services.
3. Boot kernel sets up memory, tables, static objects, thread 0 (BOOT.md 2-7).
4. Mini-loader links the cold set; native executor runs cold init; Lisp is running
   (BOOT.md 8-10).
5. GC is enabled; the Lisp loader loads the warm set through the source interface.
6. Pre-save checks pass; one thread; no boot-only pointers; startup and toplevel chosen.
7. The save function writes the image into the `DJOS-IMAGE` slot (image first,
   header last, flush) and halts.
8. A fresh boot without bundles restores the image and passes the smoke test;
   two cold loads produce identical images.
