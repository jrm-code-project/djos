#!/bin/sh
# Boots DJOS in QEMU with UEFI firmware (OVMF): the listener disk (build/genesis/djos-genesis.img).
# Genesis links CLC's runtime and compiler from the disk's initrd, then the listener reads, compiles
# and runs Common Lisp (COLD.md 6.9, DECISIONS.md D43, D97).
#
#   ./run-qemu.sh                   build the disks if missing, then boot the listener disk in a window
#   ./run-qemu.sh --build           rebuild first
#   ./run-qemu.sh --headless        no window: the console is the serial port in this terminal
#   ./run-qemu.sh --fast-boot       start the boot disk's kernel without UEFI firmware, by QEMU's qboot and
#                                   build/genesis/djos-loader.elf: the prompt is there more than a second
#                                   sooner.  A checkpoint restores fastest when it was saved with the same
#                                   choice (D239)
#   ./run-qemu.sh --quicklisp       accepted, a no-op: the listener disk has ASDF, UIOP and the
#                                   Quicklisp client loaded before the listener starts
#   ./run-qemu.sh --image           boot build/image/djos-image.img, the image-only disk (M8): the
#                                   kernel with the image inside; make-image-disk.lisp writes it
#                                   (when missing, or with --build) from the djos.core that
#                                   (save-lisp-and-die "/data/djos.core") left on the data disk
#   ./run-qemu.sh --data-disk PATH  use PATH as the data disk (default data/djos-data.vhdx)
#   ./run-qemu.sh --no-data-disk    without the data disk and the memory disk
#   ./run-qemu.sh --memory-disk PATH  use PATH as the memory disk, mounted at /memory/ (default
#                                   data/djos-memory.vhdx when it exists; make-memory-disk.lisp writes it)
#   ./run-qemu.sh --model-disk PATH  use PATH as the model disk, a GGUF file as a disk, which DJOS
#                                   cannot write to (default data/djos-model.vhdx when it exists;
#                                   make-model-disk.lisp writes it)
#   ./run-qemu.sh --no-model-disk   without it
#   ./run-qemu.sh --config-directory PATH  the host directory whose files DJOS sees, read-only, at
#                                   /config/, with XDG_CONFIG_HOME set to it; '' for none.  They are
#                                   copied at each start.  The default is %LOCALAPPDATA%\config on
#                                   Windows, if it exists, and none elsewhere: ~/.config can hold
#                                   gigabytes, and a browser's passwords
#   ./run-qemu.sh --http-port 8080  forward the host's 127.0.0.1:8080 to the guest's port 80: after
#                                   (http-serve), browse http://localhost:8080/
#
# MEMORY=4096 gives the machine 4 GiB (default 16384 MiB).
# CPUS=8 gives the machine 8 CPUs (default and minimum 6; DECISIONS.md D45).
# DJOS_QEMU_ACCEL=kvm (or hvf, whpx) runs on a hardware accelerator instead of QEMU's emulator, tcg.
#
# OVMF is looked for in the usual places; set OVMF=/path/to/OVMF_CODE.fd to choose one (and
# OVMF_VARS=/path/to/OVMF_VARS.fd for its variable store), and QEMU=... for another
# qemu-system-x86_64.  The data disk (DATA-DISK.md) is created when missing and attached as a
# virtio-blk device; the listener mounts its FAT32 volume at /data/.  A virtio-net NIC on QEMU's
# user network is attached, for (network-start).  (quit) unmounts the disks and powers off QEMU;
# (reboot) resets it, which ends QEMU (-no-reboot).
set -e
here=$(cd "$(dirname "$0")" && pwd)
image="$here/build/genesis/djos-genesis.img"
loader="$here/build/genesis/djos-loader.elf"
build=no
fast_boot=no
image_only=no
display=""
data="$here/data/djos-data.vhdx"
memory="$here/data/djos-memory.vhdx"
model="$here/data/djos-model.vhdx"
netdev="user,id=net0"
config=""
# a release has no make-config-disk.lisp, nor SBCL
if [ -n "$LOCALAPPDATA" ] && [ -d "$LOCALAPPDATA/config" ] && [ -f "$here/make-config-disk.lisp" ]; then
    config="$LOCALAPPDATA/config"
fi
while [ $# -gt 0 ]; do
    case "$1" in
        --build) build=yes ;;
        --headless) display="-display none" ;;
        --fast-boot) fast_boot=yes ;;
        --quicklisp) ;; # accepted, a no-op: the listener disk has ASDF and Quicklisp
        --image) image="$here/build/image/djos-image.img"; image_only=yes ;;
        --genesis) ;;
        --data-disk) shift; data="$1" ;;
        --no-data-disk) data="" ;;
        --memory-disk) shift; memory="$1"
                       if [ ! -f "$memory" ]; then echo "not found: $memory" >&2; exit 1; fi ;;
        --model-disk) shift; model="$1"
                      if [ ! -f "$model" ]; then echo "not found: $model" >&2; exit 1; fi ;;
        --no-model-disk) model="" ;;
        --config-directory) shift; config="$1"
                            if [ -n "$config" ] && [ ! -d "$config" ]; then echo "not found: $config" >&2; exit 1; fi ;;
        --http-port) shift; netdev="user,id=net0,hostfwd=tcp:127.0.0.1:$1-:80" ;;
        *) echo "usage: $0 [--build] [--headless] [--fast-boot] [--quicklisp | --image] [--data-disk PATH | --no-data-disk] [--memory-disk PATH] [--model-disk PATH | --no-model-disk] [--config-directory PATH] [--http-port PORT]" >&2; exit 2 ;;
    esac
    shift
done

if [ "$fast_boot" = yes ] && { [ "$image_only" = yes ] || [ -n "$OVMF_VARS" ]; }; then
    echo "--fast-boot goes with neither --image nor OVMF_VARS" >&2; exit 2
fi
if [ "$image_only" = yes ]; then
    if [ "$build" = yes ] || [ ! -f "$image" ]; then
        sbcl --dynamic-space-size 4096 --noinform --non-interactive --load "$here/make-image-disk.lisp"
    fi
elif [ "$build" = yes ] || [ ! -f "$image" ] || { [ "$fast_boot" = yes ] && [ ! -f "$loader" ]; }; then
    sbcl --noinform --non-interactive --load "$here/build.lisp"
fi

qemu=${QEMU:-qemu-system-x86_64}
if [ -z "$OVMF" ] && [ "$fast_boot" = no ]; then
    for candidate in \
        /usr/share/OVMF/OVMF_CODE.fd /usr/share/OVMF/OVMF_CODE_4M.fd \
        /usr/share/edk2/ovmf/OVMF_CODE.fd /usr/share/edk2/x64/OVMF_CODE.fd \
        /usr/share/qemu/edk2-x86_64-code.fd /opt/homebrew/share/qemu/edk2-x86_64-code.fd \
        /usr/local/share/qemu/edk2-x86_64-code.fd; do
        if [ -f "$candidate" ]; then OVMF=$candidate; break; fi
    done
fi
if [ -z "$OVMF" ] && [ "$fast_boot" = no ]; then echo "OVMF firmware not found; set OVMF=" >&2; exit 1; fi

cpus=${CPUS:-6}
if ! [ "$cpus" -ge 6 ]; then cpus=6; fi
# The boot disk is the first virtio disk, before the data disk: the firmware keeps its variables in a file NvVars on the
# first volume it finds.  With a flash chip for them (OVMF_VARS), or a SATA controller to look through, it takes longer (D238).
# It writes that file some twenty times: cache=unsafe leaves out the host's flushes, for a disk that can be built again.
# Without a window nobody types on a PS/2 keyboard, which the firmware takes 0.2 s to start.
machine=q35,sata=off
if [ -n "$display" ]; then machine=$machine,i8042=off; fi
boot_device=virtio-blk-pci,drive=boot,disable-legacy=on
# QEMU gives -kernel the boot index 0
if [ "$fast_boot" = no ]; then boot_device=$boot_device,bootindex=0; fi
set -- -machine "$machine" -m "${MEMORY:-16384}" -smp "$cpus" -no-reboot -rtc base=localtime \
    -drive "file=$image,format=raw,if=none,id=boot,cache=unsafe" -device "$boot_device" \
    -chardev stdio,id=console,signal=off -serial chardev:console -accel "${DJOS_QEMU_ACCEL:-tcg}" -cpu max \
    -netdev "$netdev" -device virtio-net-pci,netdev=net0,disable-legacy=on,romfile=
# QEMU has qboot.rom among its own files
if [ "$fast_boot" = yes ]; then set -- "$@" -bios qboot.rom -kernel "$loader"
else set -- "$@" -drive "if=pflash,format=raw,readonly=on,file=$OVMF"; fi
if [ -n "$data" ]; then
    if command -v cygpath >/dev/null; then
        data=$(cygpath -am "$data")     # Git Bash: SBCL below knows C:/dir, but not /c/dir
    else
        case "$data" in /*) ;; *) data="$(pwd)/$data" ;; esac
    fi
    if [ ! -f "$data" ]; then
        sbcl --noinform --non-interactive --eval "(defparameter cl-user::*data-disk* \"$data\")" \
             --load "$here/make-data-disk.lisp"
    fi
    if [ -n "$OVMF_VARS" ]; then
        vars="${data%.*}-ovmf-vars.fd"
        if [ ! -f "$vars" ]; then cp "$OVMF_VARS" "$vars"; fi
        set -- "$@" -drive "if=pflash,format=raw,file=$vars"
    fi
    case "$data" in *.vhdx) format=vhdx ;; *) format=raw ;; esac
    set -- "$@" -drive "file=$data,format=$format,if=none,id=data" \
        -device virtio-blk-pci,drive=data,disable-legacy=on
    if [ -f "$memory" ]; then
        set -- "$@" -drive "file=$memory,format=vhdx,if=none,id=memory" \
            -device virtio-blk-pci,drive=memory,disable-legacy=on
    fi
fi

if [ -f "$model" ]; then
    set -- "$@" -drive "file=$model,format=vhdx,if=none,id=model,readonly=on" \
        -device virtio-blk-pci,drive=model,disable-legacy=on
fi

if [ -n "$config" ]; then
    # The image may hold API keys: only this user can read its directory, which goes when QEMU ends
    temporary=$(mktemp -d "${TMPDIR:-/tmp}/djos-config-XXXXXX")
    trap 'rm -rf "$temporary"' EXIT
    trap 'exit 1' HUP INT TERM
    # without the user's init file, which can load anything
    sbcl --noinform --no-userinit --non-interactive --load "$here/make-config-disk.lisp" \
         --end-toplevel-options "$config" "$temporary/config.img"
    # the last device, so that the others keep their PCI addresses
    set -- "$@" -drive "file=$temporary/config.img,format=raw,if=none,id=config,readonly=on" \
        -device virtio-blk-pci,drive=config,disable-legacy=on
fi

# shellcheck disable=SC2086
"$qemu" "$@" $display       # no exec: the trap above has yet to run
