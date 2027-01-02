# Getting Started with DJOS

This guide takes you from a fresh checkout to a running DJOS listener. It covers
building, booting under QEMU (emulated and hardware-accelerated) and booting under
Hyper-V. [LOADING.md](LOADING.md) continues from here: how DJOS loads its runtime and
compiler, and how to compile and load your own Lisp programs.

DJOS is a 64-bit x86-64 Lisp operating system. It boots as a UEFI application and
runs Common Lisp compiled to machine code by its own compiler, CLC. The kernel
and compiler need no C or external assembler. The design is specified in the other documents of this
directory; the [README](../README.md) lists them in reading order.

## 1. What you can boot

One build produces three bootable disks. Each is a GPT disk with a FAT32 EFI System
Partition, written twice: as a raw image (`.img`, for QEMU and USB sticks) and as a
dynamic VHDX (`.vhdx`, for Hyper-V).

| Disk | Files | What it runs | Input |
|------|-------|--------------|-------|
| **DJOS** (the listener disk) | `build/genesis/djos-genesis.img`, `.vhdx` | The CLC runtime (full Common Lisp) and its compiler, loaded from the disk, then a listener | Keyboard (QEMU or Hyper-V window) or COM1 |
| **Listener disk** | `build/genesis/djos-genesis.img`, `.vhdx` | With ASDF, UIOP and the Quicklisp client loaded before the listener starts (section 4.4) | Keyboard or COM1 |
| **Self-host disk** | `build/genesis/djos-genesis-selfhost.img`, `.vhdx` | The target compiles the CLC compiler with itself twice and compares the results, then stops | None |

Most people start with the listener disk; the run scripts boot it by default.

## 2. Prerequisites

- **SBCL** with **Quicklisp** installed at `~/quicklisp/` (the build loads
  `~/quicklisp/setup.lisp`). The test suites also need **fiveam**
  (`(ql:quickload "fiveam")`).
- **LAP**, the assembler, from https://github.com/jrm-code-project/lap, checked out
  next to this repository as `../lap/`. Clone both into the same parent directory:

  ```sh
  git clone https://github.com/jrm-code-project/lap.git
  git clone https://github.com/jrm-code-project/djos.git
  ```

  `run-tests.lisp` expects them at `D:/repositories/lap/` and
  `D:/repositories/djos/`; `build.lisp` and the run scripts work from any location.
- **Clang**, **LLD** (`ld.lld`) and **curl** on PATH for the listener disk's
  ring-3 zlib worker. The build assembles `programs/cffi-linux.S` against
  Alpine's musl, without a Linux sysroot or a C build of zlib.
- **QEMU** for the QEMU boots. On Windows the scripts expect it in
  `C:\Program Files\qemu\`, with the OVMF firmware QEMU ships
  (`share\edk2-x86_64-code.fd` and `share\edk2-i386-vars.fd`). On Linux and macOS,
  install `qemu-system-x86_64` and OVMF from your package manager; `run-qemu.sh`
  looks for the firmware in the usual places.
- **Hyper-V** (Windows 10/11 Pro, Enterprise or Education) for the Hyper-V boots.
- **Windows Hypervisor Platform** for accelerated QEMU on Windows (section 4.2).

## 3. Build

From the repository root:

```powershell
sbcl --non-interactive --load build.lisp
```

This writes the three disks of section 1 under `build/genesis/`:

| Output | Contents |
|--------|----------|
| `build/genesis/djos-genesis.img`, `.vhdx` | The listener disk |
| `build/genesis/djos-genesis.img`, `.vhdx` | The listener disk, with ASDF and Quicklisp |
| `build/genesis/djos-genesis-selfhost.img`, `.vhdx` | The self-host disk |
| `build/genesis/djos-loader.elf` | The loader for `run-qemu.ps1 -FastBoot` |

The first build downloads the Quicklisp client named by `quicklisp.sexp` into
`build/quicklisp/` and the pinned Alpine minirootfs into `build/alpine/`, so
it needs the internet once. The listener disk includes musl and `libz.so.1`
for [compression and decompression](CFFI.md#compress-and-decompress-with-zlib)
from the first prompt. No extra disk is needed for zlib.

You rarely need to run the build by hand. The run scripts build when their disk is
missing, and `-Build` (`--build` in `run-qemu.sh`) rebuilds first. Rebuild after you
change any source: the scripts don't check whether a disk is stale.

### The data disk

For stock Linux SQLite and OpenSSL, [CFFI.md](CFFI.md) describes the
optional `make-linux-library-disk.lisp` build and how to attach its `/linux/`
volume in place of the normal data disk.

The listener uses a second disk, the **data disk** `data/djos-data.vhdx`: 1 GiB with
one FAT32 volume labelled `DJOSDATA`. The listener mounts it at `/data/` (section 4.3).
The run scripts create it on first use. To create it yourself:

```powershell
sbcl --non-interactive --load make-data-disk.lisp
```

An existing data disk is never overwritten. It is your data: DJOS reads and writes
it, and Windows can mount it too (section 5.3). [DATA-DISK.md](DATA-DISK.md) has the
details.

### The memory disk

A third, optional disk gives the chatbot in DJOS its memory: the vector store, the minions' states and the personas.

```powershell
sbcl --non-interactive --load make-memory-disk.lisp    # writes data/djos-memory.vhdx
```

The script copies `~/.chatbot/data/vectors/`, `~/.chatbot/data/minions/` and `~/.Personas/` (without git checkouts inside a
persona). When the disk exists, the run scripts attach it and the listener mounts it at `/memory/`. Loading `chatbot` then
sets `chatbot:*vector-store-directory*` to `/memory/vectors/` and `chatbot::*minions-data-directory*` to `/memory/minions/`, and
finds personas in `/memory/personas/` first and in `/data/.Personas/` second.

- **It is a copy.** What the chatbot learns in DJOS stays on this disk, and what it learns on the host does not reach it. An
  existing disk is never overwritten; to take a new copy, delete it first, which discards what DJOS wrote there.
- `DIRECTORY` lists files, not directories, so `(directory "/memory/*.*")` is `NIL`. Use
  `(uiop:subdirectories "/memory/vectors/")` for the collections, or `(directory "/memory/**/*.*")` for every file.
- The chatbot on the data disk must have the Lisp vector store (`src/utils/lisp-vector-store.lisp`), and the system `vector-db`
  (the repository `../vector-db`) must be on the data disk where ASDF finds it, as the chatbot is.
- With `-ReadOnlyMemory` (QEMU) DJOS cannot write to the disk. Searching works, but the chatbot saves its state after each
  turn, which then fails.

### The model disk

A fourth, optional disk holds a language model, a GGUF file:

```powershell
sbcl --non-interactive --load make-model-disk.lisp --eval '(defparameter cl-user::*gguf-source* "D:/Models/model.gguf")'
```

This writes `data/djos-model.vhdx`, or the file that a second `--eval` gives for `cl-user::*model-disk*`. When the disk exists, the
run scripts attach it, and DJOS finds the model while it starts:

```
DJOS: model: #<GEMMA4-MODEL "Gemma 4 E2B", 601 tensors at #x3000F156E0> on virtio-blk at 0:5.0
```

To change the model, quit DJOS, write the disk again with another file and boot. Nothing else is built again. DJOS knows the
architectures `gemma4`, `llama` and `qwen2`; with any other, or a damaged file, it says what is wrong and starts without a model.

```lisp
djos-system:*active-model*                                              ; NIL without a model disk
(djos-system:model-parameter djos-system:*active-model* "block_count")  ; gemma4.block_count, llama.block_count, ...
(djos-system:model-metadata djos-system:*active-model* "general.name")
(djos-system:model-tensor djos-system:*active-model* "token_embd.weight")
(djos-system:tensor-address *)                                          ; where its bytes are
```

- **Nothing is copied.** The disk's bytes have addresses from `#x3000000000` on, and `tensor/data` is an array over a tensor's. They are
  read from the disk when they are first used, and DJOS cannot write to them.
- **Shapes** are in Lisp's order, the dimension that varies fastest last. A quantized tensor's array has octets, and its last dimension
  counts the bytes of a row; `tensor/dimensions` has the shape the tensor stands for.
- **Memory.** At most three quarters of what the heap leaves hold parts of the model: 3.2 GiB with 16 GiB of RAM. A larger model works, but what
  it used longest ago is read again. Use `-MemoryMB` to give the machine more.
- **Checkpoints.** `(checkpoint!)` keeps no part of the model. After it is restored, `*active-model*` is the model that is on the disk then.
  A checkpoint saved by a DJOS without this feature stays without it.
- The disk DJOS boots from must have been built since this feature was added; `build.lisp` does that once.

### Chatting with the model on the disk

The library `llambda` runs the model inside DJOS, and the chatbot can use it instead of a service on the network. Put `llambda` in
`/data/quicklisp/local-projects/llambda/`; `(ql:quickload "chatbot")` then loads it too. The first time, Quicklisp downloads
`dual-numbers`, which needs the network. In `/data/.djosrc`, or at the listener:

```lisp
(ql:quickload "chatbot")
(setf (chatbot::current-default-conversation)
      (chatbot:new-chat :backend :llambda
                        :model (djos-system::model/name djos-system:*active-model*)
                        :system-instruction "You are DJ, the assistant built into DJOS.  Answer briefly."))
```

After that, plain text at the prompt goes to the model.

- **The first answer** after a boot takes about half a minute, while the weights are read from the disk. Later short answers of Gemma 4
  E2B take a few seconds. A checkpoint keeps the conversation, but the weights are read again after it.
- **Keep the system instruction short.** The model reads some 15 tokens a second, so a persona of 3,000 tokens takes minutes.
- **Ctrl-C** ends an answer, and the next question works as usual.
- Without the chatbot: `(llambda:generate-gguf-response "Gemma 4 E2B" :prompt "...")`. The name must be that of the model on the disk.
- Only Gemma 4 E2B has been tried on DJOS.

## 4. Booting under QEMU

### 4.1 Running DJOS

On Windows:

```powershell
.\run-qemu.ps1              # build if needed, then boot the listener disk in a QEMU window
.\run-qemu.ps1 -Headless    # no window: the console is this terminal (COM1)
```

On Linux or macOS:

```sh
./run-qemu.sh               # build if needed, then boot the listener disk in a QEMU window
./run-qemu.sh --headless    # no window: the console is this terminal
```

The machine gets 16 GiB, the data disk and a virtio-net NIC on QEMU's user network. The
window shows the framebuffer console and takes the keyboard (PS/2). The serial console
(COM1, 115200 8N1) is this terminal either way, and the listener reads both, so you can
type in either place. The kernel loads the CLC runtime module by module from the disk,
then (from the disk's boot volume, mounted read-only at `/boot-volume/`) the rest of the runtime
and the compiler, mounts the data disk and starts the listener:

```
DJOS: genesis: initrd of N bytes, M files
DJOS: fasloaded /boot/lists.fasl, ...
...
DJOS: block: virtio-blk at ..., N sectors (... MiB), MSI-X vector ...
DJOS: block: virtio-blk at 0:2.0, N sectors (... MiB), MSI-X vector ...
DJOS: mounted virtio-blk at 0:2.0 ("DJOS", ... MiB) at /boot-volume/, read-only: asked
DJOS: boot volume at /boot-volume/
DJOS: fasloaded /boot-volume/boot/lfs.fasl, ...
...
DJOS: fasloaded /boot-volume/warm/compiler.fasl, ...
DJOS: mounted virtio-blk at ... ("DJOSDATA", ... MiB) at /data/
DJOS listener: ...; (quit) leaves.
DJOS: ... s from boot to the first prompt
CL-USER> (+ 1 2)
3
CL-USER> (quit)
DJOS: unmounted /data/
DJOS: listener done
DJOS: compiled code returned ...
```

The listener evaluates full Common Lisp in `COMMON-LISP-USER`. [LOADING.md](LOADING.md)
section 4 shows how to compile files there.

The prompt shows the shortest name or nickname of `*package*`, initially
`CL-USER> `. It changes when you switch packages with `in-package`.

At the listener, typing the final `)` at the end of the line evaluates the
form immediately, even if it spans several lines. Use Enter for atoms, to
continue an unfinished form, or to submit a recalled command. The debugger
and ordinary `read-line` prompts still wait for Enter.

To chat, type plain text such as `Hey, you there?` and press Enter. The
listener passes the entire edited line to `chatbot:chat` as a string. If
the `CHATBOT` package is absent, it loads the init file (below), then tries
`(ql:quickload "chatbot")` when Quicklisp is available. The chatbot may send the message to its configured
service. A single word like `Hello` is a message unless it names a bound
variable. Numbers, keywords, package-qualified symbols, quoted input and
parenthesized forms still go to Lisp.

What you evaluate becomes part of the conversation too. Once the chatbot is loaded and has a default
conversation, each form is recorded as your message and its printed values as the reply. If the form
enters the debugger, the error message is the reply. So you can evaluate something and then ask about
it. The next message sends these turns to the chatbot's configured service, so avoid printing secrets.
Text that cannot be read, and forms typed in the debugger, are not recorded.

**Init file.** Before its first prompt the listener loads `/data/.djosrc`, when the data
disk has one, in `CL-USER` with the network and Quicklisp ready. An error in it is printed
and ends the file, not the listener. Ctrl-C enters the debugger; its ABORT restart skips the
rest. A checkpoint on an attached store disk resumes past it, with the code and systems it was
saved with, whatever build is on the boot disk: `(discard-checkpoint!)` returns to fresh boots. To
boot with the chatbot listening:

```lisp
(ql:quickload "chatbot")
(setf (chatbot::current-default-conversation) (chatbot:new-chat-persona "V"))
```

`chatbot:chat` needs that default conversation: without one, plain text is an error. The first
boot of a new DJOS build compiles the systems the file loads, minutes for the chatbot, before the
prompt appears. Later boots load their FASLs in seconds.

Edit the current line in the listener or debugger:

| Keys | Action |
|---|---|
| Left / Right or Ctrl-B / Ctrl-F | Move one character |
| Home / End or Ctrl-A / Ctrl-E | Move to the start or end |
| Backspace or Ctrl-H | Erase the preceding character |
| Delete or Ctrl-D | Delete at the cursor. Ctrl-D on an empty line signals EOF. |
| Ctrl-U / Ctrl-K | Cut from the start to the cursor / from the cursor to the end |
| Ctrl-W / Ctrl-Y | Cut the preceding word / paste the last cut on this line |
| Up / Down or Ctrl-P / Ctrl-N | Browse the last 64 listener lines. Down past the newest restores your draft. |
| Page Up / Page Down | Look back through the last 1000 lines that scrolled off the window, a page at a time. Typing or new output returns to the present. |

History is local to the listener session. Debugger commands and input read by
programs are not added to it.

`(quit)` syncs the store, unmounts `/data/` and powers off QEMU. The window
closes or, in headless mode, control returns to the terminal.
`(reboot)` restarts the machine at once, without unmounting the data disk
first; the run scripts start QEMU with `-no-reboot`, so under QEMU it ends QEMU.

**Windows programs and the keyboard.** Windows show over the listener's text, which goes on behind them. A Win32 program's first window takes the keyboard. A click on a window
takes it there, and a click beside the windows gives it back to the listener. Alt+Tab goes through the
windows and the listener; Scroll Lock does the same where Windows keeps Alt+Tab for itself. The title bar
of the program that has the keyboard is blue, the others are gray. Alt+F4 closes a window, and when a
program's last window is gone the listener has the keyboard again. COM1 always types at the listener.

**Keyboard layout.** QEMU's window and the Hyper-V VM window send key positions, not
characters, so DJOS's layout decides what each key types. The disks `build.lisp` writes
start in a modified Dvorak (`:lisp-dvorak`): Dvorak with `(` `)` unshifted where Dvorak has
`[` `]`, `[` `]` shifted there, and `{` `}` on Shift+9 and Shift+0. Build with the
environment variable `DJOS_KEYBOARD=qwerty` for US QWERTY. In the listener,
`(keyboard-layout)` names the layout and `(set-keyboard-layout :qwerty)` changes it. The
COM1 terminal is unaffected: it sends the characters your own keyboard typed.

On Windows, `.\go-qemu.ps1` starts a QEMU guest named `DJOS` with 16 GiB,
a console window and user-mode networking. It attaches `data\djos-data.vhdx`
read-write, `data\djos-linux.vhdx` read-only and `E:\djos-store.vhdx`
read-write. Shut down Hyper-V's DJOS VM before sharing these disks with QEMU.
The listener starts networking automatically.

Options of `run-qemu.ps1`:

| Option | Effect |
|--------|--------|
| `-Build` | Rebuild before booting |
| `-Headless` | No window; COM1 in this terminal only |
| `-Name NAME` | Set the QEMU guest name shown in the window |
| `-Quicklisp` | Accepted, a no-op: the listener disk has Quicklisp (section 4.4) |
| `-FastBoot` | Start the boot disk's kernel without UEFI firmware, by `build/genesis/djos-loader.elf`: the prompt is there about a second sooner (D239). A checkpoint saved without this option restores more slowly with it, and the other way round, until it is saved again. Not with `-Image` or `-FirmwareVars` |
| `-NoDataDisk` | Boot without the data disk |
| `-DataDisk PATH` | Attach another data disk (`.vhdx` or raw) |
| `-MemoryDisk PATH` | Attach another memory disk, for `/memory/` (default: `data\djos-memory.vhdx`, if it exists; section 3) |
| `-ReadOnlyMemory` | Attach the memory disk read-only |
| `-ModelDisk PATH` | Attach another model disk, which DJOS cannot write to (default: `data\djos-model.vhdx`, if it exists; section 3) |
| `-NoModelDisk` | Without the model disk |
| `-StoreDisk PATH` | Attach an existing single-level store VHDX (default: `djos-store.vhdx` beside the script, else `E:\djos-store.vhdx`, else none) |
| `-LinuxDisk PATH` | Attach a separate read-only Linux library VHDX at `/linux/` for [Dexador HTTPS](CFFI.md#dexador-https) |
| `-ConfigDirectory PATH` | Show DJOS the files of this host directory, read-only, at `/config/` (default: `%LOCALAPPDATA%\config`, if it exists; `''` for none). They are copied at each start: a later change on the host shows after the next one. The listener sets `XDG_CONFIG_HOME` to `/config`, so `uiop:xdg-config-pathname` looks there first and in `/data/.config/` second. Any program in DJOS can read them, API keys included |
| `-MemoryMB N` | Guest memory in MiB (default 16384) |
| `-Cpus N` | Virtual processors (default and minimum 6). The listener's threads use them all (section 4.3) |
| `-SerialPort N` | COM1 on the host's 127.0.0.1:N (TCP) instead of this terminal, for scripts. On Windows QEMU's terminal input drops each carriage return it reads from a pipe and whatever the guest is not ready to take, for example during a long collection; over TCP it waits. Connect early: output printed before that is lost. A form is read as soon as its last `)` arrives |
| `-HttpPort N` | Forward the host's 127.0.0.1:N to the guest's port 80, for `http-serve` (section 4.4) |
| `-Facecam` | Give DJOS this PC's Elgato Facecam MK.2 (section 4.8) |
| `-CaptureCard` | Give DJOS this PC's Elgato 4K X capture card (section 4.8) |
| `-LendUsb VVVV:PPPP,...` | Share these USB devices, so that DJOS can borrow them (section 4.8) |
| `-Accel NAME` | QEMU accelerator: `whpx` (the default) or `tcg` (section 4.2) |
| `-Qemu PATH`, `-Firmware PATH`, `-FirmwareVars PATH` | Other QEMU or OVMF files. With `-FirmwareVars`, OVMF keeps its variables in a copy of that file beside the data disk, which takes about 0.3 s longer to start, and otherwise in a file `NvVars` on the boot disk |

`-Genesis` is still accepted and changes nothing: the listener disk is the default.

`run-qemu.sh` takes `--build`, `--headless`, `--fast-boot`, `--quicklisp`, `--data-disk PATH`,
`--no-data-disk`, `--memory-disk PATH`, `--model-disk PATH`, `--no-model-disk`,
`--http-port N` and `--config-directory
PATH` (as `-ConfigDirectory`, but without a default on Linux and macOS, where
`~/.config` can be large and hold more than keys). Set `CPUS=N` for more than
six processors, `MEMORY=MiB` for more or less than 16384 MiB, `OVMF=` (and
`OVMF_VARS=`) if it can't find the firmware, and `QEMU=` for another
`qemu-system-x86_64`.

QEMU refuses to start while Windows has the data disk mounted. Run
`.\run-hyperv.ps1 -DismountData` first.

### 4.2 Emulated or accelerated

QEMU can run DJOS in two ways:

- **TCG**, QEMU's own emulator, works everywhere and needs nothing extra, but it is
  slow. Loading the CLC runtime and compiler takes minutes. The QEMU suites, much smaller
  then, once took about 25 minutes, against 77 seconds accelerated; today they take about
  30 minutes accelerated.
- **A hardware accelerator** runs the guest on the CPU directly: WHPX on Windows,
  KVM on Linux, HVF on macOS.

`run-qemu.ps1` uses WHPX by default. To use TCG, pass `-Accel tcg`, or set the
environment variable for the whole session:

```powershell
.\run-qemu.ps1 -Accel tcg
$env:DJOS_QEMU_ACCEL = 'tcg'; .\run-qemu.ps1
```

`run-qemu.sh` uses TCG by default. Set `DJOS_QEMU_ACCEL` to accelerate:

```sh
DJOS_QEMU_ACCEL=kvm ./run-qemu.sh     # Linux; needs access to /dev/kvm
DJOS_QEMU_ACCEL=hvf ./run-qemu.sh     # macOS on Intel
```

**Enabling WHPX on Windows.** WHPX needs the *Windows Hypervisor Platform* feature.
From an elevated PowerShell, then reboot:

```powershell
Enable-WindowsOptionalFeature -Online -FeatureName HypervisorPlatform
```

WHPX and Hyper-V work side by side. If QEMU stops with an error from `-accel whpx`,
the feature is off: enable it, or use `-Accel tcg`. QEMU may print
`warning: Ignoring request for interrupt vector 0` under WHPX; you can ignore it.

Both scripts give the guest all the features QEMU can (`-cpu max`), so programs can use
AVX and AVX-512 where the PC has them (DECISIONS.md D226, D228); `(djos-system::avx?)` and `(djos-system::avx-512?)` say whether they are on.

The test suites follow the same rule. `run-tests.lisp --accel NAME` or
`DJOS_QEMU_ACCEL` picks the accelerator, and the default is `whpx` on Windows and
`tcg` elsewhere.

### 4.3 Using the listener

**Memory usage.** `(room)` reports allocation by generation and object type,
linked code, current-thread stacks, DMA space and page frames. `(room nil)`
prints just the summary; `(room t)` also groups compiled units by size.
The heap census briefly pauses other threads but does not force a collection,
so unreachable objects can still be counted. Bindings occupy control-stack
space. Static space is a reservation, and saved COFF data can occupy DMA
space; don't add the lines together as a physical memory total.

**Machine code.** `(disassemble 'name)` prints a function's instructions in LAP's syntax
(docs/LAP.md), with offsets in hexadecimal; the label `:l-1f` is offset `1F`. Comments name
the constants, variables and thread fields the operands refer to. It also takes a function, a
macro's name or a lambda expression. Functions typed at the listener are interpreted: one is
compiled to be shown, but stays interpreted, and each time uses some code memory that is not
reclaimed. A closure made inside other interpreted code has no machine code to show.

**Docstrings.** `(documentation 'name 'function)` returns the docstring of a definition typed at the listener, or loaded
from source. Functions and macros from a FASL have none.

**Declared types.** They are checked at `(safety 3)`: type `(declaim (optimize (safety 3)))` for what you enter next, and
a wrong value signals a `type-error`. With safety below 3 and speed above 1, compiled code trusts them, so a
wrong declaration can crash the system. By default (both 1) they only guide the compiler (DECISIONS.md D223).

**Single-stepping.** `(step (f 1 2))` runs the call one source expression at a time, on the
compiled code, and returns its values (DECISIONS.md D196). `(step-function 'f 1 2)` does the same
for a function and its arguments. Each stop shows the value just computed, the
function and the expression about to run, the machine instruction, and the registers in hexadecimal with
the Lisp object each one holds, if any:

```
(+ a b) => 6
TT +DB: (let ((sum (+ a b))) (when (> sum 3) (print (callee sum))) ...)
; =>    DB  (mov (@ (- :rbp 56)) :rax)
  RAX 000000000000000C 6                      RCX 000000000000000A 5
  ...
step>
```

- `:s` goes to the next expression, also inside a function called; `:n` runs calls without stopping;
  `:o` runs until the function returns; `:c` runs to the end. `:i` and `:j` go one instruction, into
  or over calls. An empty line repeats the last of these.
- `:r` shows the stop again, `:v` the arguments and locals, `:b` the calls being stepped and `:dis` the
  function's code. `:a` aborts and `:help` lists the commands. Anything else is evaluated.
- Expressions are known for interpreted functions, which are compiled to be stepped, and for functions
  compiled with `(declare (optimize (debug 3)))` or after `(declaim (optimize (debug 3)))`. A function
  without them is stepped by instructions if you name it, and otherwise run without stopping, along with
  whatever it calls. `:s` does go through `apply` and generic functions to the function or method.
- An interpreted function made inside other interpreted code cannot be stepped.
- From the debugger, `:step` continues a stopped program under the stepper (below).

**Errors and the debugger.** An unhandled error enters the debugger (DECISIONS.md D81, D208). It shows what
happened, the call of yours it happened in, and the restarts, which are the ways to go on:

```
---- Debugger level 1 ---- TYPE-ERROR --------------------------------------

  The value 5 is not of type LIST.

  In (u-car 5)

Restarts (type a number):
  0: [ABORT] Return to the listener.

:b backtrace   :v variables   :up :down   :a abort   :help
debug[1]>
```

At `debug[1]> ` type a restart's number, a command, or forms to evaluate. An error in such a form opens level 2,
and so on; the number in the prompt is the level. The debugger and the stepper always use the console
(`*debug-io*`), even when the program has redirected or silenced its own output, as `(ql:quickload ... :silent t)`
does (D220). `:help` lists the commands. A name may be shortened as long
as it stays unambiguous.

The debugger uses color, in the window and in the terminal on COM1, by ANSI escape sequences. `*debugger-colors*` holds the
parameters for each kind of text, such as `(:heading . "1;91")`; `(setq *debugger-colors* nil)` turns color off, for example
in `.djosrc`. The listener's prompt is yellow, what you type bright green and what Lisp prints bright cyan: `*listener-colors*` holds
these three as `((:prompt . "33") (:input . "92") (:output . "96"))`, and NIL turns them off (D224). Programs can color their own text in the window the same way (`ESC [ 31 m` and so on, D216).

| Going on | |
|---|---|
| a number | Take that restart. Those of this level come first; the last `ABORT` returns to the listener |
| `:continue` `:c` | Take this level's `CONTINUE` restart, for example after `(break)` or Ctrl-C |
| `:abort` `:a` | Leave this level, for the one below or for the listener |
| `:quit` `:q` | Leave every level, for the listener |
| `:return form` `:r` | Return the form's values from the selected frame to its caller |
| `:restart` `:retry` | Run the selected frame again with its original arguments. What it did the first time is not undone |
| `:step` `:s` | Go on in the stepper: by `CONTINUE`, with `:step n` by restart n, or with `:step :restart` from the start of the frame's call |

| Looking around | |
|---|---|
| `:error` `:e` | Show the error and the restarts again |
| `:backtrace` `:b` `:bt` | Show the calls that led here, `>` marking the selected one. `:b n` shows n of them, `:b :all` also the system's own |
| `:up` `:u`, `:down` `:d` | Select the caller or the callee, and show its variables |
| `:frame n` `:f` | Select frame n of the backtrace |
| `:variables` `:v` | Show the selected frame's variables |
| `:eval form` | Evaluate a form in which the frame's variables are visible. Compiled code keeps most variables by value, so assigning one changes nothing there, and the debugger says so |
| `:env` | Inspect the frame's variables (see **Lexical environments** below); `:env :i` those of the nearest interpreted code |
| `:dis` | Show the frame's machine code around the call it is in, which `=>` marks: 8 instructions each way, `:dis n` for n, `:dis :all` for the whole function |

- The innermost call of your own is selected to begin with. The system's frames are hidden but keep their numbers,
  so numbers can be missing from the list. The outermost frame is the form you typed.
- After a mistyped variable or function, `USE-VALUE` asks for a value to use this time only, and
  `STORE-VALUE` asks for one to set the variable (or define the function) to. Use `STORE-VALUE` if the
  code will reach the mistake again, as a recursive function does. Or repair it yourself, for example with
  `(setq l 1)`, and take `CONTINUE` to try again. The value may be any form.
- A form may go on over several lines, which are prompted for with `...`; Ctrl-C drops it. The values are kept in
  `*`, `**` and `***`, as in the listener.
- `:return` and `:restart` unwind through the frame, running `unwind-protect` cleanups. They need a compiled frame
  inside the listener; for another frame the debugger names the nearest one that will do. Recompile code built
  before frame transfers were supported.
- `:step` steps the selected frame, or, if you have not selected one, the innermost function that records its source.
  Interpreted code cannot be stepped from the middle: there `:step :restart` steps the form you typed from the
  beginning.

`(break)` enters the debugger with a `CONTINUE` restart. **Ctrl-C** does
the same in the Lisp thread that owns the keyboard, even during a busy
computation. If interrupts are masked, the break waits until delivery is
safe. Choose `CONTINUE` to resume, or `ABORT` to return to the listener
when that restart is available. While a program owns the terminal, its
terminal settings apply instead (normally `SIGINT` to the foreground group).

**The inspector.** `(inspect object)` shows an object and its numbered parts: a list's or an
array's elements, a hash table's entries, the slots of structures, conditions and standard
objects, a symbol's cells, a package's symbols, a closure's captured variables. It works at the
debugger's prompt too. At `inspect> `:
- A number inspects that part, and `:u` goes back. `:k n` inspects the key of a hash table's
  entry n, and `:i form` any value.
- `:n` and `:p` page through an object of more than 20 parts, and `:d` shows it again.
- `:set n form` stores the form's value in part n. The declared type of a structure's slot is
  not checked here.
- `:q` leaves, and `:help` lists the commands.
- Other forms, a line at most, are evaluated; `*inspected*` is the object. After an error, the
  debugger's `RETURN-TO-INSPECTOR` restart goes back.

**Lexical environments.** `(inspect-environment function)` shows the variables a closure sees,
innermost first, with outer ones of the same name marked `(shadowed)`. In a macro,
`(inspect-environment env)` or `(print-environment env)` shows its `&environment`.
- `:tree` in the inspector, or `(print-environment function)`, also shows the variables of the
  closures found there, and of theirs. `(walk-environment f function)` calls `f` with the kind,
  name, value and depth of each.
- `:eval form` evaluates a form in that scope: `:eval (setq total 50)` changes a counter's
  variable. Compiled code shares only variables that are both assigned and captured; for others
  the inspector says that nothing was changed.
- `:env` in the debugger inspects the selected frame's variables. `:env :i` inspects the
  environment of the nearest interpreted code, such as a form typed at the listener.

Compiled code has only the variables it uses. A frame's variables can be read only until you
leave its `:env`.

**Files on the data disk.** The listener mounts the data disk's FAT32 volume at `/data/`
when it starts and unmounts it at `(quit)` (DECISIONS.md D50). The disk is the one
`run-hyperv.ps1 -MountData` shows on Windows. CL's own file functions work on it:

```lisp
(directory "/data/*.*")
(with-open-file (s "/data/notes.txt" :direction :output :if-exists :supersede)
  (write-line "written on DJOS" s))
(compile-file "/data/src/hello.lisp" :output-file "/data/hello.fasl")
(fasload "/data/hello.fasl")
```

- Paths outside a mount point are on the volume in memory, which is gone at the next boot.
- Under QEMU the boot disk is a block device too, the first virtio-blk one, so
  the boot finds its ESP there and mounts it read-only at `/boot-volume/`: the rest of the
  runtime and the compiler load from it (DECISIONS.md D98).
- `(disks)` lists the block devices, their partitions and what is mounted. `(mount 0)`
  mounts another disk's volume at `/label/`, and `(unmount "/data/")` unmounts one.
- A disk from Windows mounts the same way, and DJOS writes NTFS too (DECISIONS.md D69, D71)
  when Windows shut the volume down cleanly; otherwise, as with Windows' Fast Startup, it
  mounts read-only and says why. Unmount it (or quit) before Windows gets the disk back.
- A file open for output is held whole in memory, so it must fit there; closing it writes the blocks
  that changed (D221). `(map-file path :direction
  :io)` maps a file into memory (DECISIONS.md D72, D73): its pages are filled when first
  touched, and `unmap-file` or `sync-mapped-file` writes the changed ones back.
- Quit with `(quit)` rather than by closing QEMU or with `(reboot)`, so that the volume is
  marked clean: Windows offers to check a volume left dirty, and DJOS then mounts it
  read-only.
- With `-NoDataDisk` nothing is mounted. Under Hyper-V the listener reaches the data disk
  through StorVSC (section 5.2).

**Threads.** The listener runs preemptive threads with SBCL's names (DECISIONS.md D45):
`make-thread`, `join-thread`, `thread-yield`, `current-thread`, mutexes (`make-mutex`,
`grab-mutex`, `release-mutex`, `call-with-mutex`) and waitqueues (`condition-wait`,
`condition-notify`). The QEMU launchers start at least six virtual CPUs. With the defaults,
the boot log says `DJOS: 6 CPUs online`, and this keeps six CPUs busy:

```lisp
(mapcar #'join-thread
        (loop for i below 6
              collect (let ((i i))
                        (make-thread (lambda () (loop for k below 20000000 sum (logand k i)))))))
```

A thread that waits does not use a CPU (DECISIONS.md D47): `sleep`, the listener waiting
for input, and the network waiting for frames block until a timer, a COM1 interrupt or an
MSI-X interrupt from the NIC wakes them. A thread's error ends only that thread, and
`join-thread` then returns its `:default`.

**The network.** Before the first prompt or a saved checkpoint resumes, the listener
calls `(network-start)` unless an init hook already started the interface. On QEMU's
user network, virtio-net gets its address by DHCP (10.0.2.15, gateway 10.0.2.2,
DNS 10.0.2.3). With no adapter or a setup failure the listener continues offline.
Use `(network-status)` to inspect the interface or `(network-start)` to retry.
`(resolve-host "beta.quicklisp.org")` looks a name up through QEMU's DNS forwarder,
and `(ping "10.0.2.2")` pings the gateway. QEMU's user network answers pings only
for its own addresses, not for outside hosts. UDP (`udp-open`, `udp-send`,
`udp-receive`) and TCP work too (DECISIONS.md D44). For example, this fetches
Quicklisp's dist file:

```lisp
(let ((c (tcp-connect "beta.quicklisp.org" 80))
      (crlf (coerce '(#\Return #\Newline) 'string))
      (buffer (make-array 4096 :element-type '(unsigned-byte 8))))
  (tcp-write c (map '(vector (unsigned-byte 8)) #'char-code
                    (format nil "GET /dist/quicklisp.txt HTTP/1.0~AHost: beta.quicklisp.org~A~A" crlf crlf crlf)))
  (loop for n = (tcp-read c buffer) until (zerop n)
        do (write-string (map 'string #'code-char (subseq buffer 0 n))))
  (tcp-close c))
```

`(open-tcp-stream host port)` gives the same connection as a binary stream, for
`read-sequence`, `write-sequence`, `finish-output` and `close`.

DJOS can serve as well (D102, D103). `(tcp-listen port)` listens, and `(tcp-accept listener)`
returns the next connection. `http-serve` is a small web server over them. Boot with
`.\run-qemu.ps1 -HttpPort 8080` (`./run-qemu.sh --http-port 8080`), which forwards the host's
port 8080 to the guest's port 80, then:

```lisp
(http-serve :count 1 :log *standard-output*)
```

Opening http://localhost:8080/ on the host now shows `Hello from DJOS.`; with `:count 1` the server
stops after that one connection. `:count nil` serves until you interrupt it. Up to 16 clients
(`:connections`) are read from and answered at once, but the handler runs in your thread, for one
request at a time. A client has 10 s (`:timeout`) to send its whole request, and a body may have
16 MiB (`:body-limit`) (D218). `:handler` takes a
function of an `http-request` (`http-request-path`, `http-request-query`, `http-header`,
`http-request/body`) that returns the body: a string or octets. Its second and third values may
be the status and an alist of headers. NIL is 404 and an error is 500, for example:

```lisp
(http-serve :handler (lambda (r)
                       (if (string= (http-request-path r) "/time")
                           (format nil "~D~%" (get-universal-time))
                           nil))
            :count 3)
```

### 4.4 Quicklisp

The listener disk has ASDF 3.2.1, UIOP and the Quicklisp client
loaded before the listener starts (DECISIONS.md D57-D62). When `/data/` is mounted at boot,
`ql:*quicklisp-home*` is `#P"/data/quicklisp/"` and Quicklisp searches
`/data/quicklisp/local-projects/`. If FAT32 is mounted read-only, DJOS uses the existing
indexes without refreshing them and caches new FASLs in memory under `/tmp/`.

On writable volumes ASDF's cache is on `/data/cache/common-lisp/<build>/`, one directory
per build. Quicklisp computes the `units-` cache key from the contents of the modules linked
up to and including its own client (the runtime, the compiler, ASDF, Quicklisp), so a program
loaded after them does not change it; this works even without a mounted boot volume. Older cache directories are left alone.
The beta Quicklisp dist's index files (`distinfo.txt`, `releases.txt`, `systems.txt`) are on the
boot volume and are copied into the home at boot, so `ql-dist` knows the dist offline and the first
`quickload` fetches only the archives (that needs the network):

```powershell
.\run-qemu.ps1
```

```
DJOS: network: address 10.0.2.15 (DHCP), netmask 255.255.255.0, gateway 10.0.2.2, DNS 10.0.2.3
...
CL-USER> (ql:use-volume "/data/")
#P"/data/quicklisp/"
CL-USER> (ql:quickload "alexandria")
To load "alexandria":
  Load 1 ASDF system:
    asdf
  Install 1 Quicklisp release:
    alexandria
...
("alexandria")
CL-USER> (alexandria:flatten '((1 (2)) 3))
(1 2 3)
```

- **First use.** `(ql:use-volume "/data/")` puts Quicklisp's home and ASDF's FASL cache
  on the data disk, and installs Quicklisp's dist there if the volume has none (about
  1 MB). The first `quickload` of a system downloads and unpacks its release and
  compiles it. The compiler is native, so ASDF writes native FASLs under `/data/cache/`.
  Under QEMU with WHPX the session above, boot included, takes under a minute.
- **Later boots.** `(ql:use-volume "/data/")` again and `quickload` loads the FASLs from
  the volume, without the network and without compiling anything.
- **Without the data disk** (`-NoDataDisk`), skip `use-volume`: Quicklisp then lives on
  the volume in memory, for this boot only.
- **Local systems.** ASDF finds your own through `asdf:*central-registry*`, for example
  `(push #p"/data/hello/" asdf:*central-registry*)` then `(asdf:load-system "hello")`.

### 4.5 Keeping a session

`(save-lisp-and-die "/data/djos.core")` saves the whole session, loaded libraries
included, on the data disk and halts. The next boot with that data disk starts from it
(`DJOS: image staged`, then `DJOS: genesis: image of ...`). It does so on any listener
disk, even one rebuilt since: the image carries its kernel and starts it.
`(delete-file "/data/djos.core")` goes back to the initrd. [LOADING.md](LOADING.md)
section 6 has more.

A saved session can also be a disk of its own, with no initrd: quit QEMU, then

```powershell
.\run-qemu.ps1 -Image -Build   # make-image-disk.lisp: build\image\djos-image.{img,vhdx} from
                               # \djos.core on the data disk, then boot it
```

The image-only disk holds one file, `\EFI\BOOT\BOOTX64.EFI`: the kernel with the image inside.
`(save-lisp-and-die "/data/djos.efi" :executable t)` saves such a file, and
`(save-image-disk device)` writes a whole disk of it onto a disk the session sees (LOADING.md
section 6).

### 4.6 Linux programs

The listener runs static or dynamically linked x86-64 Linux programs in ring 3
(STRATEGY.md M11). `:terminal t` gives a program the console as its terminal, so an
interactive shell works, with its line editing and Ctrl-C. With a static busybox copied onto
the data disk (as `busybox`; section 5.3 shows how to reach the volume from Windows):

```
CL-USER> (run-program "/data/busybox" :arguments '("sh" "-i") :terminal t
               :environment '("PS1=djos$ " "TERM=vt100"))
djos$ echo hello $((6*7))
hello 42
djos$ exit
0
```

Job control works as in a Linux shell: Ctrl-Z, `jobs`, `fg`, `bg`, `kill %1`.

The Linux disk (`-LinuxDisk`, [CFFI.md](CFFI.md#try-stock-linux-libraries)) has a static busybox already, as
`/linux/bin/busybox`. FAT32 has no links, so its commands have no names of their own: with
`PATH=/linux/bin` in the environment, type `busybox ls` in its shell, not `ls`.

`:root "/data"` runs the program with the volume as its `/`, which a dynamically linked
program needs for its loader and libraries. Without `:terminal` a program's output goes to
`*standard-output*`, and its input comes from the stream `:input`, or is at end of file without one.
DECISIONS.md D85-D91 have the details.

### 4.6a Windows programs

`run-program` also runs Windows x64 console programs (PE files), in ring 3 on DJOS's own versions of the
Windows DLLs. It returns the exit code:

```
CL-USER> (run-program "/data/rg.exe" :arguments '("-n" "defun" "C:\\data\\src"))
CL-USER> (with-output-to-string (s)
           (run-program "/data/rg.exe" :arguments '("two") :output s
                        :input (make-string-input-stream (format nil "one~%two~%"))))
```

- The program sees one drive, `C:`, which is DJOS's `/`, or the directory `:root`. With `:root`, the
  program's own path is inside that directory.
- At the listener the program has the console, so an interactive `cmd.exe` (Wine's works) runs with line
  editing, and Ctrl-C ends it.
- `:arguments` may be one string, which is the rest of the command line as it is. `cmd.exe /c` needs that
  when the command has quotes: `:arguments "/c type a.txt | find \"two\""`.
- A program that calls a Windows function DJOS lacks ends with a message that names it.
- Threads, structured and C++ exceptions, and sockets work. Sockets reach other machines once `(network-start)`
  has run; programs on DJOS can always connect to each other on `127.0.0.1`.
- A C++ program that says it needs `vcruntime140.dll` or `msvcp140.dll` was linked with Microsoft's library
  as DLLs. Copy them from a Windows machine's `C:\Windows\System32` into the program's directory (with
  `vcruntime140_1.dll`).
- Overlapped I/O, completion ports, the thread pool, and named events and mutexes shared between programs
  work. HTTPS works through Windows' own TLS functions (Schannel), which Windows' `curl.exe` and Go's
  `net/http` use. DJOS trusts no certificate authority by default: give it the roots to trust first, e.g.
  `(trust-certificates #p"/data/roots.pem")`. curl needs `--ssl-no-revoke`, because DJOS does not check revocation.
- A Windows DLL can be called from Lisp through CFFI. It runs in ring 3 in a process of its own
  ([CFFI.md](CFFI.md#windows-dlls)).
- DECISIONS.md D122 and D150-D153 have the details.

### 4.7 Persistent segments (single-level store)

This section covers the `DJOSSLS1` named-segment format. For the separate
experimental arena format on SCSI 0:1, see [Orthogonal persistence](ORTHOGONAL-PERSISTENCE.md).
Only the arena format supports `(checkpoint!)` to resume a listener evaluation.

Run `(boot-timings)` at the listener to see [stage and cumulative times](ORTHOGONAL-PERSISTENCE.md)
for this boot, including warm module loading or image and checkpoint restoration.

The Windows launchers can attach a **dedicated** store VHDX alongside the data
disk. Use one VM at a time. Do not mount it on Windows or pass it as `-DataDisk`.
Rebuild once after upgrading DJOS.

```powershell
.\run-qemu.ps1 -StoreDisk E:\djos-store.vhdx
# or, from an elevated terminal:
.\run-hyperv.ps1 -StoreDisk E:\djos-store.vhdx
```

The listener recognizes `DJOSSLS1` and prints `DJOS: store: ...`. No launcher
creates or formats a disk. Only for a **new, verified all-zero** disk with
512-byte sectors, identify its index `n` with `(block-devices)`, then run
`(initialize-store! n)` and `(mount-store n)` once. Initialization checks the
directory and last sector, not the payload. Never initialize a data disk.

`(store-segments)` lists names, addresses and byte sizes. A name is a
case-sensitive string; `>` is a naming convention, not a directory operation.
Supply a positive multiple of 4096 to create a segment or check its existing
size. The address is shared across Lisp threads. For example, on a new store:

```lisp
(defparameter *root* (segment-address ">root" 4096))
(defparameter *scratch* (segment-address ">scratch" 8192))
(setf (store-pointer *root*) (+ *scratch* 4121))
(setf (store-byte (store-pointer *root*)) 93)
(sync-store! :evict t)
;; After a cold boot with the same disk, without reopening the target segment:
(store-byte (store-pointer (segment-address ">root"))) ; => 93
```

Pointer slots are eight-byte aligned; zero means null. Store bytes and store
addresses, **not Lisp heap pointers**. Segment creation is permanent. Dirty
pages can reach disk on eviction; `(sync-store!)` flushes them all. `(quit)`
also syncs. Sync before `(reboot)` or stopping a VM; a forced reset can lose
writes. Sync is not a transaction. See [D137](decisions/storage-and-images.md#d137-single-level-store).

### 4.8 The PC's USB devices

DJOS can attach a USB device of the Windows PC it runs on, over the network (USB/IP, DECISIONS.md D211).
Install [usbipd-win](https://github.com/dorssel/usbipd-win) once (`winget install dorssel.usbipd-win`), then:

```powershell
.\run-qemu.ps1 -Facecam       # the Elgato Facecam MK.2, under QEMU
.\run-hyperv.ps1 -Facecam     # the same under Hyper-V; the terminal types (usbip-attach-all ...) for you
.\run-qemu.ps1 -CaptureCard   # the Elgato 4K X capture card, also with -Facecam and on run-hyperv.ps1
```

`(usb-devices)` then lists the camera, and `(camera-snapshot)` takes a picture: the octets of a JPEG file, 1280x720
unless `:width` and `:height` say otherwise (DECISIONS.md D212). It takes about 3 seconds. The capture card's screen is
`(camera-snapshot :name "0fd9:009b" :width 1920 :height 1080)` (D213).

`-Facecam` and `-CaptureCard` are not needed for a picture. If a device is shared but not attached,
`(camera-snapshot :name "0fd9:0094")` borrows it and gives it back; the chatbot's `bossPeek` (the camera) and `narcPeek`
(the capture card) do the same. Under Hyper-V that needs `-Network`. `go-qemu.ps1` and `go-hyperv.ps1` share both at each
start; otherwise add `-LendUsb 0fd9:0094,0fd9:009b`.

While DJOS has a device attached, Windows' programs do not have it; they get it back after `(quit)`, or when the script has turned the VM off. If
you turned it off some other way, run `.\share-usb.ps1 -Release` (with `-HardwareId 0fd9:009b` for the card).

DJOS cannot have a device that a Windows program is using. For the capture card:
- Close PotPlayer, OBS and whatever else shows its picture. Until then `narcPeek` answers that the card is in use.
- "Listen to this device", with which Windows plays the card's sound, counts too. The scripts switch it off when DJOS
  starts and on again when DJOS ends. If you closed the script's window before that, run
  `.\share-usb.ps1 -HardwareId 0fd9:009b -Release` to have the sound back.

The first time, Windows asks for administrator rights to share the camera, which then stays shared: Windows uses it
as before until DJOS attaches it. `usbipd unbind --hardware-id 0fd9:0094` ends that. usbipd-win's installer lets every
machine on your local network attach what you share. `run-hyperv.ps1 -Facecam` narrows that to the VM's switch;
`run-qemu.ps1` only warns, since QEMU does not need the port open at all.

For another device, share it with `.\share-usb.ps1 -HardwareId VVVV:PPPP` (`usbipd list` shows the numbers; for
Hyper-V add `-Adapter "vEthernet (Default Switch)"`) and attach it in the listener:

```lisp
(usbip-list)                  ; what the host shares
(usbip-attach "0fd9:0094")    ; or by its bus ID, "1-6"; :host names a machine other than the gateway
(usbip-attach-all "0fd9:0094 0fd9:009b")   ; several; one that fails is reported
(usbip-detach)                ; give everything back
```

## 5. Booting under Hyper-V

### 5.1 Setup

1. Enable Hyper-V from an elevated PowerShell, then reboot:

   ```powershell
   Enable-WindowsOptionalFeature -Online -FeatureName Microsoft-Hyper-V -All
   ```

2. Hyper-V needs administrator rights or membership in the *Hyper-V Administrators*
   group. Without them, `run-hyperv.ps1` builds as you and then relaunches itself
   elevated, with one UAC prompt. To avoid the prompt for good, run this once from
   an elevated PowerShell, then sign out and in:

   ```powershell
   Add-LocalGroupMember -SID S-1-5-32-578 -Member $env:USERNAME
   ```

### 5.2 Running DJOS

```powershell
.\go-hyperv.ps1                          # DJOS with network, VM window, data, Linux and store disks
.\run-hyperv.ps1                         # the listener: this terminal or the VM window
.\run-hyperv.ps1 -Network                # the same with a network, for Quicklisp downloads
.\run-hyperv.ps1 -SelfHost               # the unattended self-host run
```

`go-hyperv.ps1` runs the launcher with 32 GiB, as much as `go-qemu.ps1` (with 8 GiB, compiling the chatbot and
its libraries runs out of heap), the Default Switch and the VM window. It attaches `data\djos-data.vhdx` read-write, plus the existing
`data\djos-linux.vhdx` and `E:\djos-store.vhdx`. The listener starts networking
automatically.

`run-hyperv.ps1` builds if needed and creates (or refreshes) a VM named `DJOS`:
generation 2, Secure Boot off (DJOS is unsigned), 4 processors, 8 GiB static memory,
no network adapter unless `-Network`, no checkpoints. Each start boots a fresh copy of
`build/genesis/djos-genesis.vhdx` (kept in `build/hyperv/`) and attaches the data disk in
place. The listener reaches the data disk through StorVSC (DECISIONS.md D53) and mounts it
at `/data/`. The script then connects the terminal to the VM's COM1.

**Type in the terminal or in the VM window.** The terminal is COM1. The VM window
(`-Window`, or *Connect* in Hyper-V Manager) shows the framebuffer console and takes the
keyboard: a generation 2 VM has no PS/2 keyboard, so the listener opens Hyper-V's synthetic
VMBus keyboard instead ([DRIVERS.md](DRIVERS.md) section 7a). The boot prints
`DJOS: VMBus keyboard ready` once it is set up. The window's *Clipboard > Type
clipboard text* works too. Section 4.1 describes the keyboard layout.

The VM window also supplies the synthetic mouse. Win32 GUI programs start
it automatically. At the listener, use `(mouse-start)` and `(mouse-position)`
to read the pointer coordinates, button mask and report count.

- **Ctrl+]** detaches the terminal; the VM keeps running. `.\run-hyperv.ps1 -Attach`
  reattaches it.
- **`(quit)`** ends the listener. When the boot ends (`(quit)`, a saved image, or an
  error that stops it) the script turns the VM off.
- **`.\run-hyperv.ps1 -Remove`** turns the VM off and deletes it and its disk copy,
  but not the data disk.

**The network.** `-Network` gives the VM a network adapter on the Default Switch, which
provides NAT, DHCP and DNS (`-Switch NAME` picks another virtual switch). The listener
starts NetVSC automatically (DECISIONS.md D66), so `quickload` downloads as it
does under QEMU (section 4.4). Without `-Network`, `(network-start)` says
`no network device`, and `quickload` loads only what an earlier session installed on the
data disk.

**Images.** An image saved as `/data/djos.core` boots under Hyper-V as under QEMU
(section 4.5): the firmware reads it from the data disk.

**The self-host disk.** `-SelfHost` boots it with 12 GiB and no data disk. It takes no
input: the target compiles the compiler twice and compares the results
([LOADING.md](LOADING.md) section 5), then the script turns the VM off.

You can also use PuTTY as the terminal: connection type Serial, serial line
`\\.\pipe\DJOS-com1`. Hyper-V's COM1 keeps only the first byte of each multi-byte
pipe write, so the script's relay sends input one byte at a time. A terminal that
sends pasted text in a single write may lose all but its first character. Output
still queued when the VM turns off is lost, so the last line or two of a session may
not appear.

Options of `run-hyperv.ps1`:

| Option | Effect |
|--------|--------|
| `-Build` | Rebuild before booting |
| `-Window` | Also open the VM window (vmconnect): screen, keyboard and mouse |
| `-NoConsole` | Don't attach the terminal |
| `-Attach` | Only attach the terminal to the running VM |
| `-Suspend` | Save the running VM on the Hyper-V host. Leave its disks untouched. |
| `-Resume` | Continue the saved VM without a fresh boot. [Saved state vs. arena checkpoints](ORTHOGONAL-PERSISTENCE.md#continuing-a-running-computation-on-hyper-v) |
| `-Remove` | Turn the VM off and delete it |
| `-Name NAME` | Use another VM name (default `DJOS`); the COM1 pipe is `\\.\pipe\NAME-com1` |
| `-MemoryMB N` | Memory (default 8192; 12288 with `-SelfHost`, which runs out of heap with 8192) |
| `-Quicklisp` | Accepted, a no-op: the disk has Quicklisp |
| `-SelfHost` | Boot the self-host disk |
| `-Network [-Switch NAME]` | Give the VM a network adapter on the Default Switch (or NAME) |
| `-Facecam` | Give DJOS this PC's Elgato Facecam MK.2; implies `-Network` (section 4.8) |
| `-CaptureCard` | Give DJOS this PC's Elgato 4K X capture card; implies `-Network` (section 4.8) |
| `-LendUsb VVVV:PPPP,...` | Share these USB devices, so that DJOS can borrow them with `-Network` (section 4.8) |
| `-NoDataDisk`, `-DataDisk PATH` | Without the data disk, or with another one |
| `-MemoryDisk PATH` | Attach another memory disk, for `/memory/` (default: `data\djos-memory.vhdx`, if it exists; section 3) |
| `-ModelDisk PATH` | Attach another model disk. The VM gets a differencing disk over it, `build\hyperv\NAME-model.vhdx`, so the file is not written (default: `data\djos-model.vhdx`, if it exists; section 3) |
| `-NoModelDisk` | Without the model disk |
| `-LinuxDisk PATH` | Attach a separate Linux library disk at `/linux/` |
| `-ConfigDirectory PATH` | Show DJOS the files of this host directory, read-only, at `/config/`, as `run-qemu.ps1` does (section 4.1; the same default) |
| `-StoreDisk PATH` | Attach an existing single-level store in SCSI slot 1 (the same default as `run-qemu.ps1`) |
| `-MountData`, `-DismountData`, `-ResetDataDisk` | Manage the data disk (section 5.3) |

`-Genesis` is still accepted and changes nothing: the listener disk is the default.

### 5.3 Sharing the data disk with Windows

The data disk is an ordinary VHDX with a FAT32 volume, so Windows can open it.

```powershell
.\run-hyperv.ps1 -MountData       # mount it on Windows; prints the drive letter
.\run-hyperv.ps1 -DismountData    # dismount it
.\run-hyperv.ps1 -ResetDataDisk   # replace it with an empty disk (asks first)
```

The disk has one owner at a time. Starting a VM dismounts it from Windows, and
`run-qemu.ps1` refuses to start while it is mounted. This lets you edit files on
Windows, run DJOS against them, and read the results back on Windows.

`(quit)` unmounts the volume cleanly. After a crash, a `(reboot)`, or a VM turned off
without `(quit)`, the volume is dirty and DJOS mounts it read-only. In an elevated PowerShell
`run-qemu.ps1` and `run-hyperv.ps1` find that and run `chkdsk` before they start DJOS, on the data disk
and equally on the boot disk and the Linux disk (`repair-data-disk.ps1`, about 3 s when nothing is
wrong; it also takes the paths of other disks). Otherwise run `chkdsk X: /f` yourself (X
being the drive letter from `-MountData`). While the volume is read-only, compiled FASLs stay in
memory and every boot compiles again.

## 6. Real hardware

DJOS has not yet been tried on a physical machine. To try it, write
`build/genesis/djos-genesis.img` to a USB stick
(`dd if=build/genesis/djos-genesis.img of=/dev/sdX bs=4M conv=fsync`, or Rufus in DD
mode), and boot the stick from the firmware's boot menu. You need:

- x86-64 with UEFI boot and **Secure Boot off**;
- RAM: the QEMU scripts give the listener 16 GiB by default; conventional
  memory covering physical 240 MiB-256 MiB and beyond;
- a 32-bit-per-pixel GOP display mode;
- a keyboard: PS/2; USB on an xHCI controller, directly or behind USB 2.0 hubs
  (`(usb-devices)` lists what was found); or COM1;
- for the network, virtio-net or an Intel 8254x/82574L (e1000/e1000e) NIC.

Where the firmware describes Intel VT-d (an ACPI DMAR table), the listener turns on
DMA remapping at start (`DJOS: IOMMU: ...`): devices can then reach only the DMA
pool. `(iommu-status)` shows it, and `(iommu-faults)` lists DMA the IOMMU blocked.

## 7. Running the tests

```powershell
sbcl --noinform --non-interactive --load run-tests.lisp --end-toplevel-options            # every suite
sbcl --noinform --non-interactive --load run-tests.lisp --end-toplevel-options --no-qemu  # host-only suites
```

The QEMU suites boot QEMU many times; run only one test run at a time. Within a run the
QEMU suites run side by side, each in its own SBCL with its own temporary directory, so
the whole run takes about as long as its longest suite. A few tests use guests of 8 or 16 GiB:
on Windows a guest starts only once the host has twice its memory free, or its memory
plus 8 GiB for a larger one; until then the test waits and says so. Use `--serial` to run one shard at a time on a host
with room for only one such guest. Each shard still gets a fresh SBCL process.
[CLAUDE.md](../CLAUDE.md) lists the suites, the options (`--accel`, `--windows`,
`--lap`, `--selfhost`) and how to run a single suite.

Two scripts test DJOS under Hyper-V, each in its own VM, from an elevated PowerShell:
- `.\test-hyperv-genesis.ps1` tests StorVSC, the synthetic keyboard and mouse, the `/data/` volume
  shared with Windows and its check by `chkdsk`;
- `.\test-hyperv-network.ps1` (needs the internet) tests NetVSC: DHCP, DNS and HTTP, then
  a quickload onto the StorVSC disk and a saved image booted from it.

## 8. Troubleshooting

| Symptom | Cause and fix |
|---------|---------------|
| QEMU stops at `-accel whpx` | Windows Hypervisor Platform is off: enable it (section 4.2) or pass `-Accel tcg` |
| `not found: C:\Program Files\qemu\...` | QEMU is elsewhere: pass `-Qemu` and `-Firmware` |
| `OVMF firmware not found; set OVMF=` (`run-qemu.sh`) | Install OVMF or point `OVMF=` at `OVMF_CODE.fd` |
| `... is mounted on Windows or attached to a VM` | Run `.\run-hyperv.ps1 -DismountData`, or stop the VM using the disk |
| `DJOS: mounted ... at /data/, read-only: ...` | The volume wasn't unmounted cleanly: run `.\repair-data-disk.ps1` elevated, or `-MountData`, then `chkdsk X: /f` on Windows |
| Typing in the Hyper-V window does nothing | Check the boot log for `DJOS: VMBus keyboard ready`; without it the keyboard didn't connect. Type in the terminal (COM1) meanwhile |
| `(network-start)` says `no network device` under Hyper-V | Start the VM with `-Network` |
| `usbipd-win is not installed` with `-Facecam` or `-CaptureCard` | `winget install dorssel.usbipd-win` (section 4.8) |
| `the host did not hand over ...: it is in use` | A Windows program has the device: for the capture card PotPlayer or OBS (section 4.8) |
| The capture card's sound is gone from Windows after DJOS | `.\share-usb.ps1 -HardwareId 0fd9:009b -Release` |
| `... is attached to ...` with `-Facecam`, or Windows cannot find the camera | Another machine has it, or a VM was turned off outside the script: `.\share-usb.ps1 -Release` |
| Booting takes minutes | QEMU is emulating (TCG): use an accelerator (section 4.2) |
| A UAC prompt on every Hyper-V run | Join *Hyper-V Administrators* (section 5.1) |
| The build fails to find LAP | Clone https://github.com/jrm-code-project/lap as `../lap/` next to this repository |
| `no conventional memory region holds static space and ARENA_BASE` | Too little memory, or a firmware memory map without 240-256 MiB free |
