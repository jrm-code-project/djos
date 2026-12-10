# Loading Code: Cold Load, Warm Load and Your Own Programs

This guide explains how code gets into a running DJOS. It covers the cold load and the
warm load, how to run them, and how to compile Lisp programs and load them into each
kind of DJOS system. It assumes you can build and boot DJOS
([GETTING-STARTED.md](GETTING-STARTED.md)).

The formats and the full design are specified elsewhere: [COLD.md](COLD.md) for the
cold and warm loads, [FASL.md](FASL.md) for FASL files and bundles,
[BOOT.md](BOOT.md) for the boot sequence. This guide describes what is implemented
today. Where the design goes further than the code, those documents say so.

## 1. Two compilers, three systems

DJOS has two compilers, and which one you use decides what your program can contain
and how it is loaded.

- **The cross-compiler** (`compiler.lisp`) runs on the host, in SBCL. It compiles a
  **Lisp subset**: `defun`, `let`, `if`, `progn`, `while`, closures, fixnum arithmetic,
  lists, strings, vectors and a set of primitives, with `&optional` as the only
  lambda-list keyword and at most 6 arguments. It has no CLOS. The kernel's own Lisp
  code, the OS session, the storage stack and the library in `lib/` are written in it;
  read `lib/*.lisp` and `cold/*.lisp` for the style.
- **CLC** (`clc*.lisp`) compiles full Common Lisp. Its runtime, in `clc-runtime/`, is
  ordinary Common Lisp, and CLC compiles itself on the target. On the genesis disk,
  `compile-file` runs on DJOS.

These two compilers give three systems that load code in different ways:

| System | Compiler | How code arrives | You load your own code with |
|--------|----------|------------------|-----------------------------|
| **OS session** (`build/djos.img`) | Cross-compiler | Linked into the kernel at build time | `(load-fasl "x.fasl")` for compiled libraries, `(load "x.lisp")` for source (section 5) |
| **Cold image** (`build/cold/`) | Cross-compiler | Cold set linked at boot; warm set loaded from `\warm.bundle` | Your own warm set, built on the host (section 4) |
| **Genesis disk** (`build/genesis/`) | CLC | Genesis unit in the kernel; runtime and compiler loaded from the initrd | `compile-file` and `fasload` in the listener (section 6) |

## 2. Terms

- **FASL**: a compiled file. DJOS FASLs are COFF objects, the Windows object format,
  carrying Lisp metadata ([COFF.md](COFF.md), [FASL.md](FASL.md)).
- **Bundle**: several FASL members in one file. Each member sits in an `LFB1` frame
  that holds its index, length and CRC-32. `cold.bundle`, `warm.bundle`, `lib.fasl`
  and saved images are all bundles.
- **Cold load**: turning a machine that has only the boot kernel into a running Lisp.
  The **cold set** is the code linked during it, before any Lisp loader exists.
- **Warm load**: loading the rest of the system with a loader written in Lisp, once
  the cold load has finished. The **warm set** is the code it loads.
- **Stage-in**: before it leaves UEFI boot services, the kernel reads
  `\warm.bundle` from the boot volume into memory. It records the bundle's address,
  length and CRC-32 in the **boot information block** (static base + 3392), where the
  warm loader finds it.
- **Initrd**: on the genesis disk, `\warm.bundle` is an initrd (magic `DJOSINRD`): a
  small file system of FASLs and source files, staged the same way.

## 3. The cold load and the warm load

### 3.1 What happens

The cold image runs the whole pipeline once, printing each step on COM1:

1. **Firmware and stage-in (C0).** OVMF or Hyper-V loads `\EFI\BOOT\BOOTX64.EFI`.
   The kernel stages `\warm.bundle` (`DJOS: warm bundle staged from the boot volume,
   N bytes`) and exits boot services.
2. **Kernel setup (C1).** Page tables, GDT and IDT, the arena and card table, and a
   GC self-test.
3. **Cold link (C2).** The kernel's member loader links the **cold bundle**, which is
   built into the kernel image. Its members, in order (`djos-cold:*cold-sources*`):

   | # | Member | Source |
   |---|--------|--------|
   | 0 | numbers | `cold/numbers.lisp` |
   | 1 | lists | `cold/lists.lisp` |
   | 2 | pathnames | `pathnames.lisp` |
   | 3 | storage (block cache, GPT, virtio-blk, FAT32, VMBus/StorVSC) | `storage.lisp`, `vmbus.lisp` |
   | 4 | FASL loader (`load-fasl`) | `fasl-loader.lisp` |
   | 5 | warm loader (`cold-fasload`) | `cold-fasload.lisp` |
   | 6 | entry (`cold-start`) | `cold/main.lisp` |

   Each member may call the functions of earlier members. The first function of the
   last member is the entry.
4. **Cold init (C3, C4).** `cold-start` runs `cold-main` on the cold set alone. It
   prints pathname results, starts storage and, if there is a data disk, lists its
   volume, loads `lib.fasl` from it and calls some library functions. Then it
   prints `DJOS: cold load finished`.
5. **Warm load (C5).** `cold-start` calls `cold-fasload`. It checks the staged bundle
   and, for each member, verifies its header, copies its code and data into the DMA
   pool, resolves its symbols, applies relocations and runs its top-level forms in
   order. It ends with `DJOS: warm bundle loaded, N members`.
6. The entry returns, the kernel prints `DJOS: compiled code returned N` and halts.

The image is not saved yet; stages C6-C8 of [COLD.md](COLD.md) (pre-save checks, save,
verify) are still to come. The OS session can save and restore its heap
(section 5.5).

### 3.2 Running it under QEMU

No script option boots the cold image under QEMU; start QEMU directly. On Windows,
from the repository root (in Git Bash; in PowerShell, put each argument that contains a
space in quotes):

```sh
"/c/Program Files/qemu/qemu-system-x86_64.exe" -machine q35 -m 1024 -no-reboot \
  -display none -serial stdio -accel whpx \
  -drive "if=pflash,format=raw,readonly=on,file=C:/Program Files/qemu/share/edk2-x86_64-code.fd" \
  -drive file=build/cold/djos-cold.img,format=raw
```

Use `-accel tcg` without the Windows Hypervisor Platform, and on Linux use
`qemu-system-x86_64` with your OVMF path and `-accel kvm`. The output ends like this:

```
DJOS: cold load finished
DJOS: warm init
DJOS: warm defparameter 40
DJOS: warm (square 7) through its address 49
...
DJOS: warm code returned 45
DJOS: warm bundle loaded, 1 members
DJOS: compiled code returned 30
```

The kernel halts at the end, and QEMU keeps running: stop it with Ctrl+C.

To include the data disk, add the same drives `run-qemu.ps1` adds. Copy the firmware
variable store once, so that OVMF doesn't write its variables onto the data volume:

```sh
cp "/c/Program Files/qemu/share/edk2-i386-vars.fd" data/djos-data-ovmf-vars.fd   # once
# then add to the command:
  -drive if=pflash,format=raw,file=data/djos-data-ovmf-vars.fd \
  -drive file=data/djos-data.vhdx,format=vhdx,if=none,id=data \
  -device virtio-blk-pci,drive=data,disable-legacy=on
```

`run-qemu.ps1` keeps its variable store in the same file, so the two share it. With
the data disk, the cold load also lists the volume and loads `lib.fasl`. The cold
image unmounts the volume before it halts, so the volume stays clean.

### 3.3 Running it under Hyper-V

```powershell
.\run-hyperv.ps1 -Cold
```

This boots `build/cold/djos-cold.vhdx` in the `DJOS` VM, with the data disk attached
through VMBus. The output appears in the terminal; the VM window stays blank. The cold
image takes no input. When it prints `compiled code returned N`, or an error that
halts it, the script turns the VM off.

### 3.4 What the host builds

`build.lisp` calls `djos-os:build-cold-disk!`, which calls
`djos-cold:build-cold-image`:

1. Each cold source becomes a COFF member (`compile-member`). The members are linked
   into an LFB1 bundle and embedded in the kernel, `esp/EFI/BOOT/BOOTX64.EFI`.
2. Each warm source becomes a FASL member (`fasl-writer.lisp`) with sections
   `.lfasl` (header with layout and ABI hashes), `.ltext` (code), `.ldata` and
   `.linit` (top-level actions). These go into `esp/warm.bundle`.
3. `manifest.sexp` records the source names, sizes, CRCs and cold definitions.
4. `build-cold-disk!` writes `djos-cold.img` and `djos-cold.vhdx`, holding the
   kernel and `\warm.bundle`.

## 4. Writing your own warm set

The warm set is the easiest place to run your own cross-compiled code at boot,
because it is loaded by a Lisp loader and can call everything in the cold set.

### 4.1 Rules for warm sources

A warm source is a file of top-level forms in the cross-compiler's subset. Each form
becomes one action, run in order:

| Form | Becomes |
|------|---------|
| `(defun name (args) ...)` | Code plus `DEFINE-FUNCTION`: the symbol's function cell is set |
| `(defparameter var value)`, VALUE a fixnum, `nil` or `t` | `SET-SYMBOL-VALUE` |
| `(define-address var "NAME")` | VAR's value becomes the address of the external function NAME, as a fixnum |
| Anything else, including `defvar` | A thunk called once, in order |

A warm source can call any function of the cold set by name, for example `square` from
`cold/numbers.lisp`, `write-line`, `write-fixnum`, `terpri` or the storage functions.
It can also call warm functions defined earlier. Names are interned in
`COMMON-LISP-USER`; write `PKG::NAME` for another package.

Limits: only `REL32` and `ADDR64` relocations, and no symbol, fdefn or layout sections.
An error stops the boot with `DJOS: cold-fasload: <message>`, because there is no REPL
to return to.

### 4.2 Example

`hello.lisp`:

```lisp
;;; a warm source: linked against the cold set by COLD-FASLOAD
(defun hello-twice (n) (* 2 (square n)))
(defparameter *hello-count* 3)
(write-line "DJOS: hello from the warm load")
(write-fixnum (hello-twice 4))
(terpri)
```

Build a cold image with it as the warm set. In SBCL, with the ASDF registry set up as
`build.lisp` does (it pushes `../lap/` and this directory onto
`asdf:*central-registry*`):

```lisp
(ql:quickload "djos-os")
(djos-cold:build-cold-image #p"D:/work/mycold/" :warm (list #p"D:/work/hello.lisp"))
```

`build-cold-image` writes `cold.bundle`, `warm.bundle`, `manifest.sexp` and an
`esp/` directory holding the kernel and `warm.bundle`. QEMU can boot that directory
as a virtual FAT disk without making a disk image:

```sh
qemu-system-x86_64 -machine q35 -m 1024 -no-reboot -display none -serial stdio -accel whpx \
  -drive if=pflash,format=raw,readonly=on,file=<OVMF code> \
  -drive file=fat:rw:D:/work/mycold/esp,format=raw
```

The output:

```
DJOS: cold load finished
DJOS: hello from the warm load
32
DJOS: warm bundle loaded, 1 members
DJOS: compiled code returned 30
```

To package it as a boot disk (for Hyper-V, say), bind the warm set around
`build-cold-disk!`:

```lisp
(let ((djos-cold:*warm-sources* (list #p"D:/work/hello.lisp")))
  (djos-os:build-cold-disk! #p"D:/work/mycold/"))   ; writes djos-cold.img and djos-cold.vhdx
```

`run-hyperv.ps1 -Cold` always boots `build/cold/djos-cold.vhdx`. To boot your own disk
that way, build into `build/cold/` (the next `build.lisp` run overwrites it).

### 4.3 Changing the cold set

The cold set is `djos-cold:*cold-sources*`, a list of pathnames and
`(:program name system function)` entries, where FUNCTION returns a list of forms.
Pass another list as `:cold` to `build-cold-image`. Keep these rules:

- A member may call only functions of earlier members.
- The **first function of the last member** is the entry; the kernel calls it with
  one fixnum argument (`:argument`, default 5) and prints its value.
- The warm loader is cold member `cold-fasload`. Without it, nothing loads
  `\warm.bundle`.

[COLD.md](COLD.md) section 7 gives the rules the design sets for the cold set.

## 5. Loading programs into the OS session

The OS session is the REPL you get from `run-qemu.ps1` and `run-hyperv.ps1`. Its
evaluator handles a small Lisp: `defun`, `defmacro`, `defstruct`, `lambda`, `let`,
`cond`, `dolist`, `setf` and the list, string, vector and arithmetic functions
(`(help)` lists them). It can run source, and it can load code compiled on the host.

### 5.1 Source files

Put a file on the data volume, then `load` it. The session evaluates every form in it:

```lisp
DJOS> (write-file "hello.lisp" "(defun greet (name) (string-append \"Hello, \" name))")
51
DJOS> (load "hello.lisp")
T
DJOS> (greet "world")
"Hello, world"
```

You can also write the file on Windows (`.\run-hyperv.ps1 -MountData`, copy it, then
start DJOS). `(dir)`, `(read-file path)`, `(directory "src/*.lisp")` and the other
file commands work on the same volume.

### 5.2 Compiled libraries (FASL files)

For compiled code, write a **library**: one or more files of `defun`s in the
cross-compiler's subset. `lib/*.lisp` is the model to follow. For example, `my.lisp`:

```lisp
;;; a library member in the cross-compiler's subset
(defun triangle (n) (if (< n 1) 0 (+ n (triangle (- n 1)))))
(defun shout (s) (string-append (string-upcase s) "!"))
```

**Compile it on the host** with `djos-cold:build-library`. It returns the bundle and
the list of exported functions:

```lisp
(ql:quickload "djos-os")
(djos-cold:build-library (list #p"D:/work/my.lisp"))
;; => #(...) , (("TRIANGLE" . 1) ("SHOUT" . 1))
(djos-cold:write-library #p"D:/work/my.fasl" (list #p"D:/work/my.lisp"))   ; or write it to a file
```

The sources are compiled in order into one bundle, and each may call the functions of
the files before it. A generated last member, `LIBRARY-EXPORTS`, returns
`(name . function)` for every `defun`. Defining a function twice is an error.

**Put it on the data volume** in one of three ways:

- On Windows: `.\run-hyperv.ps1 -MountData`, copy `my.fasl` to the drive it prints,
  then `.\run-hyperv.ps1 -DismountData` (or just start a VM).
- Write a new data disk holding it, and boot with that disk:

  ```lisp
  (djos-disk-image:write-data-disk #p"D:/work/my-data.vhdx"
    :files (list (cons "lib.fasl" (djos-cold:build-library))
                 (cons "my.fasl" (djos-cold:build-library (list #p"D:/work/my.lisp")))))
  ```

  ```powershell
  .\run-qemu.ps1 -DataDisk D:\work\my-data.vhdx
  ```

- `make-data-disk.lisp` puts `build/lib.fasl`'s library on every new data disk. To
  ship your code in the standard library, add your file to
  `djos-cold:*library-sources*` (in `cold.lisp`) and recreate the data disk.

**Load it in the session:**

```lisp
DJOS> (load-fasl "lib.fasl")
DJOS: loaded lib.fasl, 32 functions
32
DJOS> (load-fasl "my.fasl")
DJOS: loaded my.fasl, 2 functions
2
DJOS> (triangle 10)
55
DJOS> (shout "hello")
"HELLO!"
```

`shout` calls `string-upcase`, which `lib.fasl` defines, so load `lib.fasl` first.
`load-fasl` checks every frame (magic, length, CRC-32) before linking, and links the
code into the DMA pool. It then binds each exported function to the symbol of that
name in `COMMON-LISP-USER`.

Things to know:

- **Names.** A loaded function replaces the symbol's function cell, so in the REPL it
  shadows an evaluator builtin of the same name. Avoid the evaluator's names and the
  compiler's primitive names.
- **Arguments.** The REPL evaluator calls functions of at most 3 arguments. Compiled
  code calling compiled code may use up to 6.
- **No unloading.** Loaded code stays for the rest of the session.
- **From compiled code.** Code compiled without knowing a library's functions gets
  them by name: `(funcall (library-function "IOTA") 5)`, as `cold/main.lisp` does.
- **Errors.** A malformed file fails with `not a FASL bundle`, `truncated FASL member`
  or `FASL member CRC mismatch`. A failure inside the kernel's linker (an unresolved
  symbol, more than 64 members) prints the kernel's message and returns to the
  prompt.

### 5.3 Saving and restoring the session

```lisp
DJOS> (disk-save "work.img")      ; the whole heap and the loaded FASLs, as an image file
DJOS> (disk-restore "work.img")   ; back to that state, in this or a later session
```

An image records the cold set that saved it and relinks run-time members the session
lacks. A restore therefore needs the same OS build. [SAVE-RESTORE.md](SAVE-RESTORE.md)
section 8 has the details.

## 6. Compiling and loading Common Lisp on the genesis disk

The genesis disk runs CLC: full Common Lisp, including CLOS, conditions, `format`,
the pretty printer and `loop`, with the compiler on the target.

### 6.1 How the genesis disk loads

The kernel holds only the **genesis unit**: the runtime's raw package registry, the
primitives and a small non-consing loader (`clc-runtime/genesis.lisp`). Its last
top-level form, `%genesis-load`, walks the initrd and links and runs each `.fasl` in
order:

1. the runtime's warm modules, `/boot/lists.fasl` through `/boot/system.fasl`, then
   `/boot/macros.fasl` and `/boot/loop.fasl`;
2. the compiler, `/warm/compiler.fasl`;
3. on the Quicklisp disk only, ASDF, UIOP and the Quicklisp client, `/boot/ql-NN-NAME.fasl`;
4. `/boot/zz-listener.fasl`, which starts the listener.

Each line `DJOS: fasloaded NAME, N bytes` is one module. Then `load-warm-modules`
installs the initrd's other files, including `/src/compiler.lisp`, the compiler's
source, on an in-memory volume. A failure prints `DJOS: genesis: <message>` and
halts.

### 6.2 Compile and load a file

Boot with `.\run-qemu.ps1 -Genesis` (or `.\run-hyperv.ps1 -Genesis -Name
DJOS-Genesis`). Files under `/tmp/` (any path outside a mount point) live on the
**in-memory volume** and are gone when the machine powers off. Under QEMU the data disk
is mounted at `/data/` (DECISIONS.md D50), and the same steps there keep the source and
the FASL across boots. Create a file, compile it to native code and load the result:

```lisp
* (with-open-file (s "/tmp/g.lisp" :direction :output)
    (write-string "(defun cube (x) (* x x x))" s))
* (compile-file "/tmp/g.lisp" :output-file "/tmp/g.fasl")
* (fasload "/tmp/g.fasl")
DJOS: fasloaded /tmp/g.fasl, ... bytes
T
* (cube 3)
27
```

- **`compile-file`** reads the file one form at a time and compiles it into a single
  unit, written as a native FASL (an LFB1 bundle of one COFF member). The default
  output name is the input with type `fasl`. Compiling the same file twice gives
  the same bytes (`*gensym-counter*` starts at 0).
- **`fasload`** links each member of a native FASL (code into the DMA pool, names
  resolved through the kernel) and runs its top-level forms.
- **`load`** of a source file evaluates its forms one by one.
- **`fasl-binary-equal`** compares two files byte for byte. The self-host script uses
  it to check that the compiler reproduces itself.

Forms typed at the listener are evaluated, not compiled; use `compile-file` and
`fasload` for native code.

### 6.3 The self-host check

`.\run-hyperv.ps1 -Genesis -SelfHost -Name DJOS-Genesis` (or the `CLC-SELFHOST` test
suite) boots the self-host disk. The target compiles `/src/compiler.lisp`, loads the
result, compiles it again and compares the two FASLs. If they match, CLC reproduces
itself on DJOS.

### 6.4 Saving an image

Once a program is loaded, save the whole system as an **image** on a mounted volume:

```lisp
* (save-lisp-and-die "/data/my.core" :toplevel #'my-main)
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
* (ql:use-volume "/data/")
* (ql:quickload "alexandria")
* (save-lisp-and-die "/data/djos.core")
```

The next boot of the Quicklisp disk with the same data disk starts with alexandria loaded.
To boot the initrd again, `(delete-file "/data/djos.core")`. The image carries the kernel
it was saved under. A listener disk with another kernel, for example one rebuilt since,
starts that kernel from the image (`DJOS: starting the image's own kernel`), so an image
outlives the disk that made it (DECISIONS.md D68). A damaged image is reported and the
initrd loads instead. On any genesis disk you can also put an image on the boot volume as
`\warm.bundle`.

The boot then calls `my-main`. Without `:toplevel`, the image starts the listener.
Devices and mounts are found again at startup: mount volumes in your toplevel, as the
listener does. `*init-hooks*` run before the toplevel, and `*save-hooks*` before the save.
SAVE-RESTORE.md 9 and DECISIONS.md D65 have the details.

### 6.5 Testing programs against SBCL

To check that a program behaves on DJOS as on SBCL, add a corpus to `clc-tests/` and
its name to `*corpora*` (clc-test.lisp). The `CLC-QEMU` test `corpora` boots every
corpus in one run and compares `prin1` of each form's values with SBCL's;
`(check-test-file "name")` runs one corpus alone. Corpora
share the package `DJOS-CL-USER`, so don't reuse a name another corpus defines
differently.

## 7. Which path to use

| You want to | Use |
|-------------|-----|
| Try Lisp interactively | The OS session (`run-qemu.ps1`) or the genesis listener (`-Genesis`) |
| Run code written in full Common Lisp | The genesis disk: `compile-file` and `fasload` (section 6) |
| Add compiled functions to the OS session | A library FASL and `load-fasl` (section 5.2) |
| Run your code at boot, before any REPL | A warm set (section 4) |
| Change what the cold load does | `*cold-sources*` (section 4.3) |

## 8. Messages

| Message | Meaning |
|---------|---------|
| `DJOS: warm bundle staged from the boot volume, N bytes` | The UEFI stage found `\warm.bundle` |
| `DJOS: cold load finished` | The cold set has run; the warm load starts |
| `DJOS: warm bundle loaded, N members` | The warm load finished |
| `DJOS: no warm bundle` | The boot volume has no `\warm.bundle` |
| `DJOS: cold-fasload: unresolved symbol NAME` | A warm source calls a function neither the cold set nor an earlier warm member defines |
| `DJOS: cold-fasload: bundle member CRC mismatch` | `warm.bundle` is damaged or stale; rebuild |
| `DJOS: no data volume (a basic-data partition named DJOS-DATA)` | No data disk attached; the cold load skips the volume and the library |
| `DJOS: loaded PATH, N functions` | `load-fasl` succeeded |
| `DJOS: genesis: initrd of N bytes, M files` | The genesis loader found the initrd |
| `DJOS: genesis: <message>` | The genesis loader failed and halted |
| `DJOS: fasloaded NAME, N bytes` | A native FASL was linked and run |
| `DJOS: saved image PATH, N bytes` | `save-lisp-and-die` wrote the image; the machine halts |
| `DJOS: image staged, N bytes` | The UEFI stage found `\djos.core` on a volume |
| `DJOS: starting the image's own kernel` | The image was saved under another kernel; this one starts it, and it boots the image |
| `DJOS: the image's kernel did not start` | The firmware refused it; this kernel goes on |
| `DJOS: genesis: not booting the image staged from a volume: REASON` | That image cannot boot under this kernel; the initrd loads instead |
| `DJOS: genesis: image of N bytes, M units` | The staged bundle is an image; genesis relinks its units and installs its heap |
| `DJOS: image started` | The image's heap is installed; its toplevel runs next |
| `DJOS: compiled code returned N` | The kernel's entry returned N; the machine halts |
