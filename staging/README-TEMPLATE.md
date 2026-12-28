# DJOS {{VERSION}}

A 64-bit Lisp operating system for x86-64, written in Lisp down to the metal.

Extract the entire ZIP into a new writable directory and keep its layout: the
launchers look for the disks where they are now. The commands below need no
Lisp installation. Do not extract over a data disk or store you use.

| File | What it is |
|---|---|
| `build/genesis/djos-genesis.img`, `.vhdx` | The boot disk, for QEMU and for Hyper-V |
| `data/djos-data.vhdx` | An empty 1 GiB FAT32 data disk, `/data/` in DJOS |
| `djos-store.vhdx` | An empty store for checkpoints; it grows as needed, up to 64 GiB |
| `run-qemu.ps1`, `run-qemu.sh`, `run-hyperv.ps1` | Launchers; their options are listed at the top of each |
| `repair-data-disk.ps1`, `share-usb.ps1` | Used by the Windows launchers |

## QEMU on Windows

Install QEMU in `C:\Program Files\qemu` and enable the Windows Hypervisor
Platform feature. In PowerShell 7, in this directory:

```powershell
.\run-qemu.ps1
```

The guest gets 16 GiB of RAM; `-MemoryMB 8192` makes it smaller. Use
`-Accel tcg` if the Hypervisor Platform is unavailable (much slower), and
`-Headless` for the terminal only. If Windows blocks the downloaded scripts,
run `Get-ChildItem *.ps1 | Unblock-File` once.

## Hyper-V on Windows

In an elevated PowerShell 7:

```powershell
.\run-hyperv.ps1 -Name DJOS-{{VERSION}} -Network -Window
```

Use a name no other VM has: the launcher manages that VM's disks and settings.
Ctrl+] detaches the terminal. `.\run-hyperv.ps1 -Name DJOS-{{VERSION}} -Remove`
deletes the VM, but not the data disk or the store.

## QEMU on Linux or macOS

Install `qemu-system-x86_64` and OVMF, then run `bash run-qemu.sh`. Set
`DJOS_QEMU_ACCEL=kvm` (Linux) or `hvf` (an Intel Mac) for speed, and `OVMF` to
the firmware file if it is not found. This launcher does not attach the store,
so `(checkpoint!)` is not available with it.

## First steps

The listener reads the window and the terminal. The keyboard layout in the
window is `{{KEYBOARD}}`; `(set-keyboard-layout :lisp-dvorak)` and
`(set-keyboard-layout :qwerty)` change it. With a network:

```lisp
(ql:quickload "alexandria")
(alexandria:plist-alist '(:foo 1 :bar 2))   ; => ((:FOO . 1) (:BAR . 2))
```

A checkpoint saves the running Lisp, with everything loaded into it:

```lisp
(defparameter *answer* 42)
(if (checkpoint!) :resumed :saved)
(quit)
```

Start it again with the same command. The saved evaluation returns `:RESUMED`,
and `*answer*` is still 42. Each boot resumes there until another
`(checkpoint!)`, or until `(discard-checkpoint!)`. `(quit)` shuts down without
saving a new checkpoint. Never give two guests the same disks, and resume only
checkpoints you trust: they contain code.

## Upgrading from v0.2 or earlier

- **Old stores do not work.** The layout changed to hold checkpoints of up to
  4 GiB, and DJOS refuses a store in the old one. Use the store in this ZIP. What
  only a v0.2 checkpoint holds has to be saved to `/data/` under v0.2 first.
- **Data disks still work.** Back yours up, then pass it with `-DataDisk PATH`.
- A saved image, `djos.core`, on the data disk boots its own old runtime.
  Delete or rename it to get this one.

## Licenses

DJOS is under the MIT license (`LICENSE`). `THIRD-PARTY-NOTICES.txt` and `fonts/`
have the notices for the other work on the boot disk.
