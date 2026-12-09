# Decisions D36–D37, D49: The Data Disk, Interim Images and Block Devices

Part of the decision log; [DECISIONS.md](../DECISIONS.md) is the index and states the rules.

The FAT32 data disk shared with Windows, images as LFB1 bundles restored into a running session,
and the block devices of the CLC runtime.

## D36. A FAT32 data disk shared with Windows (DATA-DISK.md; OS 11, DRIVERS 1/14/15, HAL 11, STRATEGY 3)
**Problem.** Nothing persists between boots: DJOS has no storage driver, and
the planned file systems (OS.md 11) are LFS, which Windows cannot read, and a
read-only FAT32 boot volume. Files could not move between Windows and DJOS.
Under Hyper-V generation 2 the problem is worse: its only disk controller is
the synthetic SCSI controller on VMBus, and DRIVERS.md planned only virtio-blk,
NVMe and AHCI, none of which exist there.
**Decision.** A second VHDX holds a GPT basic-data partition named
`DJOS-DATA` with a FAT32 volume. Windows reads and writes it after
`Mount-VHD`; DJOS mounts it read-write. The disk has one owner at a time; the
run scripts dismount it from Windows before a VM starts and mount it on
request while no VM runs. Write ordering instead of a journal (new data, FAT,
directory entry, then freeing old clusters, with a flush between each) limits
crash damage to lost clusters (one cross-link in a rename), and the volume's
dirty flag makes a crashed side's partner mount read-only or run `chkdsk`.
Built in three steps on the polled console kernel, ahead of M5: block layer
and virtio-blk under QEMU; FAT32 read-write; VMBus (hypercall page, SynIC
polled, version 5.x connection, GPADLs, ring buffers) and StorVSC (vstor
protocol 5.1 or newer, SCSI READ/WRITE (16)) under Hyper-V. The data disk is
found by its GPT, not by its controller location, so one disk serves QEMU and
Hyper-V.
**Rejected.** exFAT or NTFS (much larger; FAT32's 4 GiB file limit is
acceptable for now); LFS plus a Windows file-system driver; writing to the
boot ESP (a bug could stop the machine booting); file transfer over the serial
line (not a file system; kept as a possible aid); network sharing (no network
stack, and Hyper-V's network adapter is VMBus too); Hyper-V generation 1 IDE
(it boots only with BIOS); NVMe through Direct Device Assignment (server hosts
and spare hardware only); loading Windows' own `storvsc.sys` through WINDRV
(not implemented, and it pulls in `vmbus.sys` and StorPort); concurrent access
through shared VHDX (meant for cluster file systems).

## D37. Interim images: LFB1 bundles restored into a running session (SAVE-RESTORE 8; FASL 11, COLD 6.7, GC 5)
**Problem.** SAVE-RESTORE 1-7 needs pieces that do not exist yet: PE core
writing, a boot-time restore entry, immobile code, a page table and pointer
maps. Without them a session's work (definitions typed at the REPL, loaded
libraries, data) was lost at every reboot.
**Decision.** `(disk-save path)` writes an image to the data volume and
`(disk-restore path)` loads one into the running session. The image is an
LFB1 bundle: a header frame (magic `"DJOSIMG1"`), the cons and vector halves
of generation 3 after a full collection, and the frames of the members linked
at run time. Restore copies the heap into generation 3's free space, relocates
it, sets static root slots 0-4 (the packages) from the image and lets the
collector drop the old heap. The session's device state (slots 5-15) is kept,
and the REPL simply continues. Code stays outside the heap. The kernel and cold
set must match the image (address, length and CRC of each boot member's
text). Run-time members are shared when the session has them at the same
address, and relinked otherwise, with closure entries and string literals
moved per member.
**Rejected.** Writing the PE core of SAVE-RESTORE 3 now (it needs immobile
space and the boot-time restore path, M3/M4 work). Restoring at boot before
storage is up (the image is read through the storage stack, which must keep
its own state). Overwriting the heap in place at its saved addresses (the
running session's objects would be corrupted, and the arena layout depends on
memory size). Saving code inside the image (cold code is in the boot heap,
whose addresses another boot might give to something else; it is checked
instead).
**Limitation.** An image only restores under the same kernel and cold set.
Raw addresses held as fixnums are not translated, and whatever the saving
caller's stack holds is saved.

## D49. Block devices in the CLC runtime: virtio-blk by MSI-X, a synchronous sector interface (DRIVERS 9.2, 14; M6)
**Problem.** The genesis listener and the self-hosted system (D43, D48) reach
no disk: the OS session's drivers (storage.lisp, D36) are written in the old
compiled subset for the console kernel, polled, and not part of the CLC
runtime.
**Decision.** Runtime file `clc-runtime/block.lisp`, a warm module after
`net`, drives virtio-blk on net.lisp's virtio PCI transport (modern only,
VIRTIO_F_VERSION_1; RO and FLUSH negotiated when offered). Requests complete
by MSI-X: the requesting thread blocks on its queue's interrupt counter
(D47), polling only when the function has no MSI-X. Each device has one
queue, one request in flight under its mutex, and a 64 KiB DMA data buffer:
a request is three descriptors (16-byte header, data, status byte), a flush
two, and longer transfers are split. The interface counts 512-byte sectors
and is synchronous: `block-devices` (attached on first call), `block-read`
(an octet vector), `block-write`, `block-flush`, imported into
COMMON-LISP-USER.
**Rejected.** Porting storage.lisp (subset code with state in static root
slots, polled). The 4 KiB block interface with continuations of DRIVERS.md
14 now (it needs the deferred-half machinery; the synchronous calls are what
the listener and the file systems above need first). Several requests in
flight (later, with a tag table, when something can use the throughput).
**Limitation.** Data is copied byte by byte between the DMA buffer and the
caller's vector. No GPT or file system above it yet; no NVMe or StorVSC in
the CLC runtime.
