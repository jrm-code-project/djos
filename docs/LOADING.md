# Loading Code: Genesis, Warm Modules and Your Own Programs

This guide explains how code gets into a running DJOS. It covers how the listener disk
loads the CLC runtime and compiler at boot, how to compile Lisp files and load them on
DJOS, how to save the result as an image, and how to check a program against SBCL. It
assumes you can build and boot DJOS ([GETTING-STARTED.md](GETTING-STARTED.md)).

The formats and the full design are specified elsewhere: [COLD.md](COLD.md) section 6.9
for the genesis load, [FASL.md](FASL.md) and [COFF.md](COFF.md) for compiled files,
[BOOT.md](BOOT.md) for the boot sequence and [SAVE-RESTORE.md](SAVE-RESTORE.md) section 9
for images. This guide describes what is implemented today. Where the design goes
further than the code, those documents say so.

## 1. One compiler

All Lisp on DJOS is compiled by **CLC** (`clc*.lisp`), a compiler for full Common Lisp:
CLOS, conditions, `format`, the pretty printer and `loop` included. Its runtime, in
`clc-runtime/`, is ordinary Common Lisp. CLC runs on the host, in SBCL, to build the
disks, and on DJOS itself, where `compile-file` writes native code and CLC compiles
itself (section 5). An older cross-compiler for a Lisp subset, with its OS session,
cold image and library FASLs, is retired (DECISIONS.md D97).

You load your own code in the listener: `compile-file` and `fasload` for native code,
`load` for source (section 4), or with ASDF and Quicklisp
([GETTING-STARTED.md](GETTING-STARTED.md) section 4.4).

## 2. Terms

- **FASL**: a compiled file. DJOS FASLs are COFF objects, the Windows object format,
  carrying Lisp metadata ([COFF.md](COFF.md), [FASL.md](FASL.md)). CLC compiles each
  file into one **unit**, one COFF object.
- **Bundle**: several members in one file. Each member sits in an `LFB1` frame that
  holds its index, length and CRC-32. A native FASL is a bundle of one member; saved
  images are bundles too.
- **Genesis unit**: the part of the CLC runtime linked into the kernel: the runtime's
  raw package registry, the primitives and a small non-consing loader
  (`clc-runtime/genesis.lisp`).
- **Warm module**: every other runtime file, compiled to its own FASL and loaded at boot
  by the genesis unit.
- **Initrd**: a small file system of FASLs and source files (magic `DJOSINRD`), kept on
  the boot volume as `\warm.bundle`. On a listener disk it holds the runtime up to its
  storage drivers; the rest are files on the boot volume (DECISIONS.md D98).
- **Stage-in**: before it leaves UEFI boot services, the kernel reads `\warm.bundle`
  from the boot volume into memory. It records the file's address, length and CRC-32 in
  the **boot information block** (static base + 3392), where the genesis loader finds
  it. A listener disk's kernel also looks for a saved image, `\djos.core`, on every
  volume the firmware can read (section 6). If none is staged it checks
  EFI block devices for a [listener checkpoint](ORTHOGONAL-PERSISTENCE.md#cold-boot-checkpoint-and-resume).
- **Image**: the heap and the code of every loaded unit, saved by
  `save-lisp-and-die` (section 6).

## 3. How the listener disk loads

1. **Firmware and stage-in.** OVMF or Hyper-V loads `\EFI\BOOT\BOOTX64.EFI`. The kernel
   stages the initrd (`DJOS: warm bundle staged from the boot volume, N bytes`), or an
   image if it finds one (`DJOS: image staged, N bytes`), and exits boot services.
2. **Kernel setup.** Page tables, GDT and IDT, interrupts and the timer, the other CPUs,
   the arena and card table, and a GC self-test.
3. **Genesis.** The kernel calls the genesis unit. Its last top-level form,
   `%genesis-load`, prints `DJOS: genesis: initrd of N bytes, M files`, then walks the
   initrd and links and runs each `.fasl` in order:
   1. the runtime's warm modules, `/boot/lists.fasl` through `/boot/boot-disks.fasl`: the
      language, the system, threads, the network and the storage drivers (virtio-blk,
      NVMe, AHCI, StorVSC) and FAT32;
   2. `/boot/zz-volume.fasl`, which installs the initrd's zlib worker, musl and
      `libz.so.1` as binary files under `/zlib/` on the in-memory volume. It then
      finds the **boot volume**: the FAT32 volume that holds
      the next module with the length and CRC-32 the initrd expects. It mounts it
      read-only (`DJOS: mounted DEVICE ("DJOS", N MiB) at /boot-volume/, read-only: asked`,
      then `DJOS: boot volume at /boot-volume/`) and links and runs, in order, the files the
      disk keeps there: the later runtime modules, the compiler
      (`/boot-volume/warm/compiler.fasl`, the stage-0
      compiler built on the host) and, on the listener disk, ASDF, UIOP and the
      Quicklisp client (`/boot-volume/boot/ql-NN-NAME.fasl`). The compiler's source is there
      too, `/boot-volume/src/compiler.lisp`. Once the process loader and CFFI are
      in place, `/boot-volume/boot/zlib.fasl` makes [compress and decompress](CFFI.md#compress-and-decompress-with-zlib)
      callable before the NT and Win32 modules, compiler or Quicklisp load.
      Only a call starts the ring-3 worker;
   3. `/boot/zz-listener.fasl`, which starts the listener.

   Each line `DJOS: fasloaded NAME, N bytes` is one module. A failure in genesis prints
   `DJOS: genesis: <message>` and halts. If the boot volume can't be found or a file on
   it is damaged, the boot says so and the listener starts without the later modules.
4. **The listener.** It opens the keyboard, mounts the other disks (the data disk at
   `/data/`), discovers an optional [single-level store](GETTING-STARTED.md#47-persistent-segments-single-level-store)
   (`DJOS: store: DEVICE, N segments`) and checks for an
   [orthogonal arena](ORTHOGONAL-PERSISTENCE.md) (`DJOS: SLS: DEVICE, START to END (exclusive)`).
   It starts networking before returning control, continuing offline if setup fails.
   It resumes a saved listener evaluation if present, otherwise it prompts
   with `CL-USER> `. Store pages are read on first access.
5. **The end.** `(quit)` syncs the store, unmounts the disks and prints `DJOS: listener done`.
   Under QEMU it requests firmware shutdown. Otherwise the kernel prints
   `DJOS: compiled code returned N` and halts.

When an image is staged instead, genesis relinks the image's units and installs its heap
(`DJOS: genesis: image of N bytes, M units`), and no module is loaded (section 6).

The host builds all of this in `build.lisp`: CLC compiles the genesis unit into the
kernel, the warm modules up to FAT32, the boot-volume unit and the listener unit into the
initrd, and the later modules and the stage-0 compiler into files beside it on the disk's
FAT32 volume (`clc-build.lisp`, `clc-genesis.lisp` `build-genesis-disk!`). The self-host
disk keeps everything in its initrd.

## 4. Compiling and loading files

Files under `/tmp/` (any path outside a mount point) live on the **in-memory volume** and
are gone when the machine stops. The data disk is mounted at `/data/` (DECISIONS.md D50),
and the same steps there keep the source and the FASL across boots. Create a file, compile
it to native code and load the result:

```lisp
CL-USER> (with-open-file (s "/tmp/g.lisp" :direction :output)
    (write-string "(defun cube (x) (* x x x))" s))
CL-USER> (compile-file "/tmp/g.lisp" :output-file "/tmp/g.fasl")
CL-USER> (fasload "/tmp/g.fasl")
DJOS: fasloaded /tmp/g.fasl, ... bytes
T
CL-USER> (cube 3)
27
```

- **`compile-file`** reads the file one form at a time and compiles it into a single
  unit, written as a native FASL (an LFB1 bundle of one COFF member). The default
  output name is the input with type `fasl`. Compiling the same file twice gives
  the same bytes (`*gensym-counter*` starts at 0).
- **`fasload`** links each member of a native FASL (code into the DMA pool, names
  resolved through the kernel) and runs its top-level forms. Loaded code stays for the
  rest of the session.
- **`load`** of a source file evaluates its forms one by one. `load` of a file that
  begins with `LFB1` links it through `fasload`, as ASDF expects.
- **`fasl-binary-equal`** compares two files byte for byte. The self-host check uses
  it to see that the compiler reproduces itself.

Malformed code, such as `(let ((x 1 2)) x)`, gives a warning and makes `compile-file` return true as its second
and third values. The rest of the file is compiled, and the malformed form signals a `program-error` if it is
reached (DECISIONS.md D223).

`(declaim (optimize ...))` in a file holds to the end of that file. Declared types are checked at safety 3; at lower safety
with speed above 1 they are trusted, so a wrong one can crash the system.

Functions declaimed `inline` are copied into the calls in their own file, and in files
compiled after theirs is loaded; reload and recompile the callers after changing one.

Forms typed at the listener are evaluated, not compiled; use `compile-file` and
`fasload` for native code.

To get a source file onto DJOS, write it on Windows (`.\run-hyperv.ps1 -MountData`, copy
it to the drive it prints, then `-DismountData` or start DJOS) and compile it from
`/data/`. ASDF compiles and loads systems the same way, and writes
their FASLs under `/data/cache/` after `(ql:use-volume "/data/")`.

## 5. The self-host check

`.\run-hyperv.ps1 -SelfHost` (or the `CLC-SELFHOST` test suite) boots the self-host disk.
The target compiles `/src/compiler.lisp`, loads the result, compiles it again and
compares the two FASLs. If they match, CLC reproduces itself on DJOS. The disk takes no
input, and the machine halts at the end.

## 6. Saving an image

Once a program is loaded, save the whole system as an **image** on a mounted volume:

```lisp
CL-USER> (save-lisp-and-die "/data/my.core" :toplevel #'my-main)
DJOS: unmounted /data/
DJOS: saved image /data/my.core, 15240689 bytes
```

The image holds the heap and the code of every unit linked so far. Saved as `djos.core` at
the root of a FAT32 volume, it boots next time: the listener disks' kernel looks for
`\djos.core` on every volume the firmware can read, the data disk included (DECISIONS.md D67).
The next boot then loads no module:

```
DJOS: image staged, 15240689 bytes
DJOS: genesis: image of 15240689 bytes, 36 units
DJOS: image started
```

A session that has quickloaded its libraries keeps them this way:

```lisp
CL-USER> (ql:use-volume "/data/")
CL-USER> (ql:quickload "alexandria")
CL-USER> (save-lisp-and-die "/data/djos.core")
```

The next boot of the listener disk with the same data disk starts with alexandria loaded.
To boot the initrd again, `(delete-file "/data/djos.core")`. The image carries the kernel
it was saved under. A listener disk with another kernel, for example one rebuilt since,
starts that kernel from the image (`DJOS: starting the image's own kernel`), so an image
outlives the disk that made it (DECISIONS.md D68). A damaged image is reported and the
initrd loads instead. You can also put an image on a disk's boot volume as
`\warm.bundle`, in place of the initrd.

An image can also be one executable file, the kernel with the image inside (DECISIONS.md
D100):

```lisp
CL-USER> (save-lisp-and-die "/data/djos.efi" :executable t)
```

Copied to a FAT volume as `\EFI\BOOT\BOOTX64.EFI`, it boots by itself. The kernel finds the
image in its own file (`DJOS: the image is a section of this kernel's own file`), reads no
initrd and searches no volume. Such a boot cannot fall back: if the image cannot boot, genesis
stops with `no initrd was staged`.

`make-image-disk.lisp` (on the host) makes such a disk. It takes `\djos.core` from the data
disk, or the file `cl-user::*image*` names, and writes `build/image/djos-image.img` and `.vhdx`:
a FAT32 boot volume whose only file is the executable `\EFI\BOOT\BOOTX64.EFI`
(`run-qemu.ps1 -Image` boots it).

A running system can write such a disk of itself onto a block device, and halt:

```lisp
CL-USER> (disks)                              ; find the disk; whatever it holds is lost
CL-USER> (save-image-disk (find 262144 (djos-system::block-devices) :key #'djos-system::block-device/sectors))
```

`save-image-disk` (`&key toplevel label`) partitions the device with `format-boot-disk` (a GPT with
one EFI System Partition and an empty FAT32 volume, at least about 34 MiB), mounts it at
`/image-disk/`, saves the executable image there as `\EFI\BOOT\BOOTX64.EFI`, and halts. The
machine boots that disk as it is.

The boot then calls `my-main`. Without `:toplevel`, the image starts the listener.
Devices and mounts are found again at startup: mount volumes in your toplevel, as the
listener does. `*init-hooks*` run before the toplevel, and `*save-hooks*` before the save.
SAVE-RESTORE.md 9 and DECISIONS.md D65 have the details.

## 7. Testing programs against SBCL

To check that a program behaves on DJOS as on SBCL, add a corpus to `clc-tests/` and
its name to `*corpora*` (clc-test.lisp). The `CLC-QEMU` test `corpora` boots every
corpus in one run and compares `prin1` of each form's values with SBCL's;
`(check-test-file "name")` runs one corpus alone. Corpora
share the package `DJOS-CL-USER`, so don't reuse a name another corpus defines
differently.

## 8. Messages

| Message | Meaning |
|---------|---------|
| `DJOS: warm bundle staged from the boot volume, N bytes` | The UEFI stage found `\warm.bundle` (the initrd) |
| `DJOS: the image is a section of this kernel's own file` | An executable image: the kernel boots the image inside it |
| `DJOS: image staged, N bytes` | The UEFI stage found a filesystem image, an embedded image or an arena listener checkpoint |
| `DJOS: starting the image's own kernel` | The image was saved under another kernel; this one starts it, and it boots the image |
| `DJOS: the image's kernel did not start` | The firmware refused it; this kernel goes on |
| `DJOS: genesis: initrd of N bytes, M files` | The genesis loader found the initrd |
| `DJOS: fasloaded NAME, N bytes` | A native FASL was linked and run |
| `DJOS: boot volume at /boot-volume/` | The runtime found the volume it boots from and loads the later modules from it |
| `DJOS: boot volume: not found (...); N modules not loaded` | No FAT32 volume holds the files the initrd expects (no driver for the disk, or another disk's files); the listener starts without them |
| `DJOS: boot volume: FILE is missing or damaged; N modules not loaded` | A file on the boot volume differs from what the initrd expects |
| `DJOS: genesis: unresolved symbol NAME` | A module refers to a name nothing loaded before it defines; the boot halts |
| `DJOS: genesis: <message>` | The genesis loader failed and halted |
| `DJOS: genesis: not booting the image staged from a volume: REASON` | That image cannot boot under this kernel; the initrd loads instead |
| `DJOS: genesis: image of N bytes, M units` | The staged bundle is an image; genesis relinks its units and installs its heap |
| `DJOS: genesis: heap moved by C (conses) and V (vectors) bytes, code by K` | How far the installed heap's two halves and the first unit's code lie from where they were saved |
| `DJOS: image started` | The image's heap is installed; its toplevel runs next |
| `DJOS: checkpoint restored` | The saved listener stack is running again. The Hyper-V launcher reports elapsed time since `Start-VM` on the serial console. |
| `DJOS: mounted DEVICE (LABEL, N MiB) at PATH` | The listener mounted a volume; `, read-only: REASON` says why it can't write |
| `DJOS: mounting the disks: <message>` | Mounting failed; the listener starts without the volume |
| `DJOS listener: ...; (quit) leaves.` | The listener is ready |
| `DJOS: N s from boot to the first prompt` | Time since the firmware entered this kernel, `.djosrc` included; printed once a boot. `(boot-timings)` has the stages |
| `DJOS: unmounted PATH` | A volume was unmounted cleanly |
| `DJOS: listener done` | `(quit)` ended the listener |
| `DJOS: saved image PATH, N bytes` | `save-lisp-and-die` wrote the image; the machine halts |
| `DJOS: compiled code returned N` | The kernel's entry returned N; the machine halts |
