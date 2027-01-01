# Decisions D36–D37, D49–D50, D52–D53: The Data Disk, Interim Images, Block Devices and Volumes

Part of the decision log; [DECISIONS.md](../DECISIONS.md) is the index and states the rules.

The FAT32 data disk shared with Windows, images as LFB1 bundles restored into a running session,
and the block devices and FAT32 volumes of the CLC runtime.

## D138. Orthogonal arena pager

The [orthogonal persistence proposal](../ORTHOGONAL-PERSISTENCE.md) starts at
the live arena base. Preserve the boot identity map: enable D73 faults only
in vacant GiB slots checked under the kernel lock. Keep the disk separate
from D137. Its 32 KiB anchor takes 64 sectors; the 16-byte signature prefix
is at zero and the revision follows the SHA-256 digest. Lazily install
LBA-bearing non-present leaves and reuse D137's bounded pager. Evictions
stage into a redo log below the first possible mapping. Flush the log,
publish the alternate anchor (sector 32), replay to home locations, flush,
then write clean anchors (sector 0 first). Recovery repeats interrupted
replay. This is not a machine checkpoint. Hyper-V assigns
the optional store SCSI 0:1 and moves the data disk to 0:2 when both are present.

`checkpoint!` separately publishes a D65 image in alternating banks via
sector 8. EFI Block I/O stages it only in the absence of another image.
Keep the listener's TLS and frames in a scanned vector, frame links relative
to the listener boundary and return addresses relative to linked units.
CLC saves dynamic stack bases relative to RBP. After device initialization,
install the relocated stack and return true to the checkpoint caller.
This restores one evaluation, not other threads or an atomic page/image pair.

## D137. Single-level store

**Problem.** D72 mappings have transient addresses and read whole files.
A pointer saved in one segment needs to identify a byte in another after a
cold boot, without reloading a heap image or mapping files in a particular order.

**Decision.** One dedicated disk per mounted address space. While mounted,
reserve the top 500 GiB of D70's 512 GiB region window. The lower 12 GiB
remain available to ordinary regions. Refuse to mount if those allocations
have already crossed the boundary. Virtual address = window base + 12 GiB +
logical disk byte offset. Allocate page-aligned extents monotonically with
one inaccessible page between them; no deletion, resizing or address reuse.
The disk's identity matters: pointers are not portable between stores.

The first 1024 sectors are metadata. Each 512-byte record holds `DJOSSLS1`
at 0, its sector number (u32) at 8, address and byte count (u64) at 12 and 20,
UTF-8 length (u16) at 28, name at 30 and CRC-32 of bytes 0 through 507 at
508, little-endian. Sector zero describes the whole disk (`store`, reservation
base and capacity). Up to 1023 append-only records follow; unused sectors and
unallocated payload start zero. Flush a record before publishing its address.
Reject invalid checksums, discontinuities and duplicate names at mount.

`clc-runtime/store.lisp` answers D73 data faults under a single pager mutex.
Only resident pages have bookkeeping. Fill hidden frames from eight sectors,
track first writes by protection, and revoke write permission with a synchronous
shootdown before write-back. A FIFO bounds data frames (1024 by default).
All Lisp threads see the same mapping. `sync-store!` also flushes prior
evictions; quit, image save and graceful Hyper-V shutdown call it. Rebuild
the mapping from the disk on listener startup, not from saved page tables.
This is byte-addressed storage, not a persistent GC heap, an access-control
boundary, or crash-atomic multi-page updates.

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
**Status.** Superseded (2026-12-12): D65's bootable CLC images replaced the session's images, and D97
deleted the session. The kernel's `image-snapshot` and `image-install` remain; D65 uses them.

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
`net`, drives virtio-blk on virtio.lisp's PCI transport (modern only,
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

## D50. FAT32 volumes mounted into the CL file system (DATA-DISK 4, 6; M6)
**Problem.** Above the block devices (D49), the CLC runtime needs partitions
and the FAT32 file system of DATA-DISK.md 6, and CL's file functions must
reach them. Until now those functions knew only the volume in memory, filled
from the initrd.
**Decision.**
- **Partitions.** Runtime file `clc-runtime/fat.lisp` (now `partitions.lisp`), a warm module after
  `block`, reads a disk's GPT, checking the CRCs of the header and the entry
  array. It falls back to the backup header, which makes the volume
  read-only. Without a GPT it reads the MBR's FAT32 partitions, or a FAT32
  volume on the whole disk.
- **Mounting.** `(mount device)` mounts a FAT32 volume at a directory of the
  pathname name space, by default `/LABEL/` with the label in lower case.
  pathnames.lisp keeps a mount table: a key under a mount point goes to that
  volume's handler (operations `:entry`, `:store`, `:delete`, `:rename`,
  `:directory-p`, `:make-directory` and `:files`), and anything else to the
  volume in memory. So `open`, `load`, `probe-file`, `directory`,
  `delete-file`, `rename-file`, `ensure-directories-exist` and `compile-file`
  work on disks unchanged.
- **Files are whole.** A file is read when it is opened and written when the
  stream closes. As in the memory volume, an output file is created when it
  is opened. Strings are stored as UTF-8.
- **DATA-DISK.md 6, as specified:**
  - mount checks;
  - long names checked against the short entry's checksum, and NTRes case
    bits;
  - case-insensitive matching;
  - single-case 8.3 names written with case bits, other names with LFN
    entries and a `BASIS~N` alias;
  - allocation from the FSInfo hint, with the free count left "unknown";
  - both FATs written;
  - directories grown a zeroed cluster at a time;
  - the dirty flag in FAT entry 1 and boot-sector byte `#x41`;
  - the write ordering of 6.5, with a device flush between steps.

  A dirty volume, one with a single active FAT, and one whose GPT came from
  its backup mount read-only; a chain error makes a volume read-only.
- **Locking and the user's functions.** Each volume has a mutex. `unmount`
  marks the volume clean and writes the next-free hint. `disks`,
  `disk-partitions`, `mount-disks` and `delete-directory` are in
  COMMON-LISP-USER.
- **The listener.** It mounts every disk's first FAT32 volume when it starts
  (`mount-disks`; the partition named DJOS-DATA at `/data/`), and unmounts
  them when it ends. `run-qemu.ps1 -Genesis` attaches the data disk.
**Rejected.**
- Mounting under a pathname host or device (`djos:src;a.lisp`). Hosts are
  logical pathnames in CL, and a directory prefix needs no change to parsing
  or printing.
- The block cache of DATA-DISK.md 4. Metadata other than the FAT is read
  when needed, and FAT sectors are cached and written through. The cache
  comes when its speed is needed.
- File streams over clusters, to be added when files outgrow memory.
**Limitation.**
- Whole files only.
- 512-byte sectors only.
- Only the listener unmounts: powering off any other way leaves a mounted
  volume dirty, and it then mounts read-only.
- Times are the RTC's, taken as UTC.
- Characters beyond the Basic Multilingual Plane are refused in names.
- `rename-file` replaces an existing file.

## D52. NVMe behind the block interface of D49 (DRIVERS.md 10; M6)
**Problem.** The block layer had only virtio-blk. Real hardware and QEMU's
`nvme` device store on NVMe (DRIVERS.md 10, a P0 driver).
**Decision.**
- **Runtime file `clc-runtime/nvme.lisp`**, a warm module after `block`,
  finds controllers by class 01:08:02.
- **Start-up.** It resets the controller (CC.EN, then CSTS.RDY within CAP.TO)
  and sets up the admin queue (AQA/ASQ/ACQ) and CC: NVM command set, 4 KiB
  pages, 64- and 16-byte entries. Then IDENTIFY controller (model, MDTS,
  volatile write cache) and SET FEATURES (one queue pair). Then one I/O
  completion queue, interrupting through MSI-X entry 0, and one I/O
  submission queue. All queues have 16 entries, each queue in a DMA page.
- **Namespaces.** Every active namespace (IDENTIFY, CNS 2) whose LBA format
  has 512-byte blocks becomes a `block-device`. The `request-fn` slot that
  block.lisp gained calls `nvme-request`, so `block-read`, `block-write`,
  `block-flush`, GPT, FAT32 and `mount-disks` work unchanged. Namespaces
  share their controller's mutex: one command at a time.
- **Requests.** Data moves through one 64 KiB DMA buffer: PRP1, then PRP2
  or a PRP list made once at start-up. A request carries at most
  min(MDTS, 64 KiB), the per-device `max-bytes` slot. Flush is sent
  whether or not there is a volatile cache.
- **Completions.** The admin queue is polled. The I/O queue is waited for
  on its MSI-X vector's counter (D47). The thread checks the phase bit and
  rings the completion doorbell itself, since raw handlers do not touch the
  device.
- **Errors.** A non-zero status signals an error naming the status type and
  code.
**Rejected.**
- One I/O queue pair per CPU (DRIVERS.md 10): one command is in flight at a
  time, as with virtio-blk (D49).
- Writing the NVMe driver as a second copy of the block functions: the
  `request-fn` keeps one interface and one set of range checks.
**Limitation.**
- 4096-byte and metadata LBA formats are skipped.
- No controller reset on CSTS.CFS.
- No CC.SHN shutdown at power-off: data is durable through Flush, which
  FAT32 sends in its write ordering.
- No Dataset Management (TRIM).

## D53. StorVSC in the CLC runtime: the Hyper-V disks behind the block interface (DATA-DISK.md 8-9; M6)
**Problem.** Under Hyper-V generation 2 the only disk controller is the
synthetic SCSI controller on VMBus. The CLC listener could mount virtio-blk
and NVMe volumes (D49-D52), but not the data disk under Hyper-V. The old
compiler's StorVSC driver (`vmbus.lisp`) worked, but in the old session only.
**Decision.**
- **One VMBus connection.** `vmbus-start` (system.lisp) connects once:
  hypercall page, SynIC, INITIATE_CONTACT 5.3 down to 5.0, then
  REQUESTOFFERS. It records every offer in `*hv-offers*`. The synthetic
  keyboard and StorVSC both use it.
- **Runtime file `clc-runtime/storvsc.lisp`**, a warm module after `nvme`,
  ports the old driver. It opens each SCSI controller's primary channel
  (rings of 64 KiB each way), then initialises the vstor protocol (6.2, 6.0
  or 5.1, with QUERY_PROPERTIES for the maximum transfer).
- **LUNs.** LUNs 0-15 of target 0 are probed with INQUIRY and READ
  CAPACITY (16). Each direct-access LUN with 512-byte sectors becomes a
  `block-device` whose `request-fn` sends READ (16), WRITE (16) or
  SYNCHRONIZE CACHE (10). Data goes by a GPA direct range over the
  channel's 64 KiB DMA buffer. A command that fails with UNIT ATTENTION is
  retried once.
- **Completions.** The channel's inbound interrupt is masked. A thread
  waiting for a completion blocks with `%wait-word` on the inbound ring's
  write index, which the host changes when it adds a packet, so StorVSC
  needs no interrupt vector and does not spin.
- **One command in flight** per channel, under its mutex.
- **Callers.** `block-devices` lists the LUNs after virtio-blk and NVMe, so
  `mount-disks` and the listener reach the data disk under Hyper-V.
  `run-hyperv.ps1 -Genesis` now attaches the data disk.
**Rejected.** Waiting on the VMBus SINT, which would need the event flags page
scanned per channel (the keyboard's SINT2 is still only counted, D47). The
write index is a word the host already changes.
**Limitation.**
- Primary channel only (no sub-channels).
- Target 0 only.
- No hot-plug (offers that arrive later are ignored).
- The VMBus connection is never unloaded, so the listener cannot restart it.

## D55. LFS: a log-structured, copy-on-write file system with a two-slot superblock (OS.md 11; LFS.md; M6)
**Problem.** OS.md 11 names a log-structured, copy-on-write file system with
a single-writer superblock and checksummed extents as DJOS's own, but gave no
format. FAT32 (D50) updates in place, so a crash between its writes needs a
repair, and it checks nothing it reads.
**Decision.** The format and protocol are in LFS.md:
- **Blocks of 4 KiB.** Two superblock slots, blocks 0 and 1. Commit *s* goes
  to slot *s* mod 2, so a commit never overwrites the one before it. Each
  slot carries a CRC-32; mount takes the valid slot with the higher sequence.
- **Objects.** A file or directory is a byte string in extents. A reference is
  the byte count plus extents (first block, count, CRC-32 of the extent's
  blocks). A directory object holds entries sorted by name, each with kind,
  UTF-8 name, write date and reference.
- **Commits copy on write.** A change writes the new data, then a new copy of
  every directory on its path, deepest first. It flushes, writes the next
  superblock to the other slot, flushes, and only then frees what the commit
  replaced. A crash at any point leaves the old tree or the new one.
- **No free map on disk.** Mount walks the tree into an in-memory bitmap
  (one bit per block). An overlap, an extent outside the volume, a bad
  directory or a live count that disagrees with the superblock mounts the
  volume read-only. A file's CRCs are checked whenever it is read, so damaged
  data is an error, never data.
- **Allocation is next-fit** from a head kept in the superblock, wrapping
  around.
- **The core is portable.** `clc-runtime/lfs.lisp` is portable Common
  Lisp over three functions (read, write, flush). The host loads the same
  forms (`clc-lfs.lisp`, package DJOS-LFS) to make images, to read what the
  target wrote and to replay crashes.
- **Mounting.** `clc-runtime/lfs-mount.lisp` adapts a partition of a block
  device (D49, D52, D53) and mounts the volume through `*mounts*` (D50).
  CL's file functions work on it, and `mount`, `mount-disks` and `unmount`
  dispatch on the volume's magic. Each volume has a mutex, so changes are
  serial. `format-lfs` and `lfs-check` are user functions.
**Rejected.**
- A journal over an update-in-place layout. That is two formats to get
  right, and replay code besides.
- A persistent free map. It is another structure to keep consistent with
  the tree; walking the tree at mount also checks it.
- Segments and a cleaner, as in Sprite LFS. Next-fit over the freed blocks
  is enough until fragmentation shows.
**Limitation.**
- Files are read and written whole.
- Every change copies its directory path up to the root.
- Mount reads every directory, but not file data.
- No links, permissions or sparse files.
- No TRIM.
- The GPT partition type is defined but not checked; recognition is by
  magic.

## D62. A mounted LFS volume keeps its directory tree; file dates come without reading the file (D55, D59; LFS.md)
**Problem.** Every LFS operation read the root directory from disk, then each directory on the
path, each object CRC-checked. `probe-file` and `file-write-date` went through the mount operation
`:entry`, which returns a file's contents with its date, so they read and checked the whole file.
On a mounted volume, `load` read the file five times: `probe-file` twice, `truename`, the
native-FASL check and `fasload`. ASDF checks the date of every `.asd`, `.lisp` and `.fasl` on each
operation. Loading alexandria offline from the volume took 10 s, and the first `quickload` 43.5 s
(D61).

**Decision.**
- An LFS volume keeps the tree of its last commit (`lfs-volume` slot `root-node`,
  `lfs-root-node`). Its directories are read once each, as they are reached.
  - `lfs-file`, `lfs-directory-p` and `lfs-files` start from it.
  - A change (`lfs-change`) edits it, and after the commit it is the committed tree: copy-on-write
    gives the dirty nodes their new references, and the clean ones keep theirs.
  - A change that fails drops it, and the next operation reads the tree from disk again.
  - The cache is right only while the volume object is its disk's one writer, which the mount table
    ensures (`lfs-mounted-p`).
- A mount handler answers `:date`, the write date of a file or NIL, from the directory entry:
  `lfs-file-date` on LFS, `vol-date` on FAT32.
  - `file-date` (pathnames.lisp) uses it, and so do `probe-file` and `file-write-date`.
- `load` fetches a file's entry once. A native FASL's octets go straight to `fasload-octets`
  (system.lisp, split out of `fasload`). Text still loads through a file stream, which decodes
  UTF-8.

**Result.** CLC-QEMU `quicklisp-volume`, WHPX:

| | Before | After |
|---|---|---|
| alexandria's first `quickload` (fetch, compile, load) | 43.5 s | 25.1 s |
| loading it offline from the volume | 10.0 s | 2.2 s |
| a second `quickload` in the same session | 20 s (D59) | 0.6 s |
| the test's wall time | 92 s | 58 s |

**Limitation.**
- File contents are not cached: `open` and `load` read the file each time.
- The kept tree is never trimmed: a session that walks a large volume keeps every directory it
  reached.

## D65. Bootable images: the CLC runtime saves its heap and the objects of its units; genesis boots the image (SAVE-RESTORE.md 9; D37, D43; M8)
**Problem.** A genesis boot links and runs 25 warm modules, and whatever a program loads after them,
every time. D37's images restore only into a running session of the old compiler, and need its code
at the same addresses. CLC had no image at all.

**Decision.** An image is a file that boots in place of the initrd.
- **Format.** An LFB1 bundle in D37's layout, magic `DJOSCORE`, version 2:
  - frame 0 the header;
  - frames 1-2 the heap after a full collection (the kernel's `image-snapshot`);
  - then the COFF object of every unit linked into the DMA pool, in link order.

  The header's members are the boot members (the genesis unit, inside the kernel), then those units.
  After the members come the TLS index counter and the collection count.
- **The unit table.** Genesis and `link-unit` record every unit they link: code address and size,
  and the address and length of its object, which stays in memory. It's in the initrd or the staged
  image; a unit linked at run time gets a copy in the DMA pool. The table's address is static root
  slot 12.
- **Saving.** `(save-lisp-and-die path &key toplevel)` runs `*save-hooks*`, sets static root 13 to a
  startup closure, takes the snapshot, writes the image to a mounted volume, unmounts the volumes and
  halts.
- **Booting.** Staged as `\warm.bundle`, the image makes `%genesis-load` call `%genesis-restore`:
  - It checks every frame's CRC, the version, and that each boot member is the same object (its
    frame's CRC; its text may lie elsewhere).
  - It links each unit's object again into the DMA pool, without running its entry. Where its code
    lands is the member's load address.
  - The kernel's install copies the heap into generation 3 and relocates it: by each half's move,
    and pointers into a member's code (string literals, closure entries, the funcallable-instance
    trampoline) by that member's move. A version 2 image also installs roots 10, 11 and 13
    (and 9 since D181).
  - Genesis then sets the TLS counter, and a collection count above the saved one, so address-hashed
    tables rehash.
  - Last it calls root 13. `%image-start` sets the variables of `*boot-state*` (devices, DMA memory,
    VMBus, console interrupts, mounts) back to their boot values, runs `*init-hooks*` and calls the
    toplevel.
- **Kernel changes.** `image-snapshot` and `image-install` now hold the kernel lock (SMP). Genesis
  uses the kernel's CRC routine for the initrd too.

**Departures from SAVE-RESTORE.md 3-4.**
- Code stays outside the heap, in the DMA pool, and is relinked from its objects rather than mapped.
- The kernel is not part of the image; the image needs the same kernel build (genesis unit).
- The file is an LFB1 bundle, not a PE image.
- Saved dynamic bindings, other threads and foreign state are not saved, as in 3.5.

**Result.** CLC-QEMU `image-save-and-boot`, 34 checks:
- A genesis boot that reached its save in 22.1 s wrote a 15.2 MB image (36 units).
- The image booted, with no module loaded, to its own save in 4.9 s, the disk mounted again
  included. Every object came back, and the restored heap collects.
- The second image, saved from the restored system, boots too.

**Limitations.**
- The image is booted by putting it on the ESP as `\warm.bundle`; there is no boot menu.
- A unit linked at run time keeps a copy of its object in the DMA pool.
- Fixnums holding addresses from the saving boot are stale unless their variable is listed in
  `*boot-state*`.

## D67. The listener disks boot `\djos.core` from any FAT volume the firmware sees; an image that doesn't fit falls back to the initrd (SAVE-RESTORE.md 9.5; D65, D43; M8)
**Problem.** A D65 image booted only as `\warm.bundle` on the boot volume, so using one meant
copying it into the ESP by hand. The data disk, where `save-lisp-and-die` writes it, was not read
before genesis. A session that had quickloaded its libraries could save itself but not start from
that save.

**Decision.** The UEFI stage looks for the image on every volume, and genesis decides whether to
boot it.
- **Kernel option.** `kernel-program :image-file "\djos.core"`, only with `:warm :esp`. The listener
  disks (`*image-file*` in clc-genesis.lisp, plain and Quicklisp) set it. The self-host disk does
  not, so its fixed points are unchanged.
- **Search.** Before ExitBootServices, `image-search-routine` calls `LocateHandleBuffer(ByProtocol,
  SimpleFileSystem)`. On each handle in turn it reads the file with `uefi-read-file`, the routine
  `esp-stage-routine` now shares, into EfiLoaderData pages below 4 GiB. The first one found wins.
  Under OVMF and Hyper-V's firmware the data disk's FAT32 partition is among those handles; an LFS
  volume is not.
- **Boot information, version 2.** +56 the image's address, +64 its length, +72 its CRC-32, flags
  bit 1. The kernel prints `DJOS: image staged, N bytes`.
- **Genesis.** `genesis-image-problem` runs D65's checks (frames and their CRCs, version, frame
  count, boot members) and returns a reason instead of halting. With flag bit 1 and no problem,
  `%genesis-load` boots the image. Otherwise it prints `DJOS: genesis: not booting the image staged
  from a volume: REASON` and loads the initrd, which the kernel staged as before.
  `%genesis-restore` still halts on a `\warm.bundle` image that cannot boot, since there is nothing
  to fall back to.
- **Going back.** Deleting the file (`(delete-file "/data/djos.core")`) gives the initrd again.

**Result.** See the validation bullet of 2026-12-09:
- CLC-QEMU `genesis-disk-image`, three boots on one FAT32 data disk: the save, the image's boot,
  then the fallback on a file that is not an image.
- `test-hyperv-network.ps1`: a Quicklisp session saves after `quickload` and the next Hyper-V boot
  starts from the image on the StorVSC disk.

**Limitations.**
- The image needs the same kernel build (D65). A rebuilt disk ignores an older image, with the
  message.
- The image is read whole by the firmware before ExitBootServices: tens of MB at firmware speed.
- Only FAT volumes are searched; the first `\djos.core` found wins, with no menu.
- The kernel is still not inside the image (STRATEGY next action 1).

## D68. An image carries the kernel it was saved under; a kernel that finds an image of another kernel starts that one from memory and hands it the image (SAVE-RESTORE.md 9.6; D65, D67; M8)
**Problem.** An image runs only under the kernel it was saved with (D65: the genesis unit, the DMA
pool's size). Each rebuild of the disks made every saved image useless: D67 reported it and booted
the initrd. SAVE-RESTORE.md 3 solves this by making the image one PE file with the kernel inside.
That needs the heap and the units as the kernel's own sections, and a loader that maps them.

**Decision.** The image carries its kernel's EFI file, and the firmware starts that kernel.
- **The kernel's own file.** A listener kernel (`:image-file`) also reads `\EFI\BOOT\BOOTX64.EFI`
  from its boot volume, beside `\warm.bundle`. Boot information version 3 records it: +80 address,
  +88 length.
- **Version 3 images.** `save-lisp-and-die` (`write-image`) appends that file as the image's last
  frame and writes version 3. Without the file it writes version 2, as before. Genesis accepts both;
  a version 3 image has one frame more than its header's units.
- **The hand-over.** After the search, `image-kernel-routine` takes the last frame of a version 3
  image, checks its CRC-32 and `MZ`, and compares its length and CRC-32 with the kernel's own file.
  When they differ:
  - it publishes the staged image's address and length in a UEFI configuration table under its
    own GUID (6A0D1B5E-58C1-4D3C-9E54-4A4F53494D47);
  - it calls `LoadImage` on the frame (a memory source, no device path);
  - it calls `StartImage` on a new 1 MiB stack, keeping its own in RBX.
- **The started kernel.** Its `image-search-routine` finds the table first and takes the image from
  it. It adopts the image's last frame as its own file, so a save carries the kernel on. It stages no
  `\warm.bundle`: it has no boot volume.
- **If it doesn't start.** If `LoadImage` or `StartImage` fails, the first kernel removes the table,
  prints `DJOS: the image's kernel did not start`, and goes on. Genesis then decides as in D67.

**Departures from SAVE-RESTORE.md 3.**
- The image is not a PE file: it remains an LFB1 bundle that a disk's kernel finds.
- Two kernels run in turn before ExitBootServices. The first one's memory (code, stack, the 1 MiB
  stack) stays allocated as loader memory.

**Also (Hyper-V, D66).** During validation, one boot's `network-start` failed:
`the receive buffer's GPADL was refused`, and every later try in that boot failed too.
- **Diagnosis.** `hv-gpadl` ignored the status of the bodies it posted. A 2 MiB GPADL takes 19
  messages, and `hv-post` retried a full message buffer (status 19) only 100 times back to back.
  A lost body leaves the GPADL incomplete on the host.
- **Fix.** `hv-post` now retries status 19 a clock tick apart for up to 2 s, as Linux's
  `vmbus_post_msg` backs off. `hv-gpadl` stops at the first message not taken and waits 5 s for
  GPADL_CREATED. It says why it failed in `*hv-gpadl-problem*`, which `network-start` prints.

**Result.** See the validation bullets of 2026-12-09: CLC-QEMU `genesis-disk-image` (two disks with
different kernels, five boots) and `test-hyperv-network.ps1` part 4 (the hand-over under Hyper-V's
firmware).

**Limitations.**
- The kernel's file is found by its fixed path, `\EFI\BOOT\BOOTX64.EFI`, as on every DJOS disk.
- The started kernel has no initrd. An image that its own kernel cannot boot, which would be a
  damaged one, halts there.
- The image grows by the kernel's size, about 400 KB.
- Secure Boot would refuse the unsigned kernel, as it refuses every DJOS kernel.

## D69. NTFS volumes mount read-only: a portable reader over sector reads, tested on a volume Windows made (D50, D55; M6)
**Problem.** Disks that come from Windows are NTFS. DJOS mounted only FAT32 (D50) and LFS (D55), so
it could not read them.
**Decision.**
- **Read-only.** Writing NTFS so that Windows accepts the result means keeping its journal
  (`$LogFile`), the MFT and cluster bitmaps, the `$I30` B-trees, `$Secure` and the duplicated
  file-name data consistent. That is a larger job than this step. Every operation that would change
  a mounted NTFS volume is a `FILE-ERROR` naming the volume as read-only. A dirty volume mounts too,
  and the mount message tells you to run chkdsk on it.
- **The core is portable.** `clc-runtime/ntfs.lisp` is portable Common Lisp over one function,
  `(read sector count)` in 512-byte sectors of the volume. The host loads the same forms
  (`clc-ntfs.lisp`, package DJOS-NTFS), as it does for LFS.
- **What it reads.**
  - The boot sector: bytes per sector (512 to 4096), sectors per cluster (including the 2^-n
    encoding of large clusters), and the MFT and index record sizes.
  - MFT records: update sequences are checked and put back for every 512-byte stride. A torn record
    is an error, never data.
  - Attributes, resident and non-resident. Runlists include sparse runs. Bytes past the initialized
    size read as zeros. When an `$ATTRIBUTE_LIST` spreads an attribute over extension records, the
    pieces are merged in VCN order. The `$MFT`'s own runlist goes through the same path once
    record 0 has been read from the boot sector's LCN.
  - Directories, as `$I30` B-trees (`$INDEX_ROOT`, then the INDX records of `$INDEX_ALLOCATION`).
    A lookup descends the tree, comparing names after `$UpCase`, so it ignores case beyond ASCII
    and finds 8.3 names. A listing walks the tree in collation order. It leaves out DOS-only names
    and the root's metadata files (records below 16).
  - A file's unnamed `$DATA` stream: plain, sparse, or LZNT1-compressed (compression units of
    2^n clusters; a unit stored whole is copied as it is).
  - Write dates, from `$STANDARD_INFORMATION`.
  - `$Volume`'s label, version and dirty flag.
- **Mounting.** `clc-runtime/ntfs-mount.lisp` adapts a partition (D49, D52, D53) and mounts the
  volume through `*mounts*` (D50) at `/label/`. partitions.lisp's `volume-kind` recognises NTFS by the
  `NTFS    ` OEM ID of the boot sector, in a GPT partition, an MBR partition of type 07h or a
  whole disk. `mount`, `mount-disks` and `unmount` dispatch to it, and `*ntfs-mounts*` is boot
  state (D65).
- **The test volume is Windows' own.** `tools/make-ntfs-fixture.ps1` (elevated, Hyper-V module)
  formats a 32 MiB VHD with Windows and fills it. The volume holds:
  - 400 one-cluster files in one directory;
  - a file grown a cluster at a time in turn with another file, which is then deleted. Windows gave
    it 308 runs, more than one record holds, so it has an attribute list;
  - a compressed directory with an LZNT1 file whose middle 70,000 bytes do not compress;
  - a sparse file;
  - Unicode names, 8.3 names, an alternate data stream and a set write date.

  `pack-ntfs-fixture` stores the disk as `clc-tests/ntfs-fixture.bin` (603 KB) with its zero runs
  left out. It also zeroes the `$LogFile` past its restart pages: the reader never reads that file,
  and it was most of the size.
- **Tests.** CLC `ntfs-reads-windows-volume` and `ntfs-detects-damage` run on the host. CLC-QEMU
  `ntfs-volume` mounts the disk with virtio-blk and reads it through CL's file functions.

**Limitations.**
- No writing (D71 adds it).
- Alternate data streams, encrypted files (an error) and the targets of reparse points are not
  read.
- Files are read whole (D50).
- Records cache up to 4096 entries per volume, cleared when full.

## D71. NTFS volumes are written in place, without a journal, between a clean start and a clean close; Windows' chkdsk checks the result (D69; M6)
**Problem.** D69 mounted NTFS read-only. A disk shared with Windows is useful only if DJOS can
write it too, and Windows must accept what DJOS wrote. NTFS normally journals metadata changes
in `$LogFile`. Writing that log as Windows does would be most of the work, and a log Windows
cannot replay is worse than none.

**Decision.** Write in place, as ntfs-3g does, but only between a clean start and a clean close.
- **The session.** The first change of a mount checks that Windows left the volume clean: no
  dirty flag in `$VOLUME_INFORMATION`, and the newer `$LogFile` restart area marked clean (flag 2;
  an all-`#xFF` log, as ntfs-3g leaves it, counts too). Then it sets the dirty flag. `ntfs-close`,
  called at unmount, writes what is left and clears the flag. Should DJOS stop between the two,
  Windows runs chkdsk.
- **The `$LogFile` is left as it is.** It says clean, so Windows replays nothing over DJOS's
  changes. An emptied log is no better: Windows must rebuild it before it mounts the volume, so a
  read-only mount fails. That is how the first test run found out.
- **Records.** MFT records are rewritten whole, the update sequence number incremented, and
  records 0-3 to `$MFTMirr` too. Attributes are laid out sorted by type and then by name, the
  unnamed first (chkdsk reports "attribute records ... are unsorted" otherwise). Records come from
  the `$MFT`'s `$BITMAP`, from 24 on. When the MFT is full it grows by 64 records, from clusters
  after its last run when they are free, formatted before `$MFT` says it has them.
- **Clusters** come from `$Bitmap`, first fit from a moving hint. Their blocks are cached and
  written back at the end of each change, then the device is flushed.
- **Directories.** A change rebuilds the directory's whole `$I30` index from its sorted entries.
  - Collation is by name upcased through `$UpCase`, then as written.
  - The root holds the entries when they fit, else a balanced B-tree of INDX records with the top
    level in the root. A level's nodes are filled greedily, one entry lifted between each two.
  - The allocation keeps its clusters and grows as needed; `$BITMAP` marks the blocks in use.
  - Simpler than B-tree insertion and deletion, and always balanced. A change costs a directory
    rewrite: about ten INDX records for 550 entries.
- **Names** are written in the POSIX namespace, as ntfs-3g writes them. A Win32 name without a
  DOS name beside it is an error to chkdsk on a volume that makes 8.3 names. An index key
  duplicates its file's times, sizes and file attributes, the attributes from
  `$STANDARD_INFORMATION` (chkdsk reports "minor file name errors" when they differ).
- **New files** take their directory's security ID; their data is resident when the record holds
  it, else in clusters of their own. A replaced file keeps its names, security and other streams;
  it is no longer compressed or sparse.
- **Operations.**
  - `ntfs-store`, `ntfs-delete`, `ntfs-delete-directory` (empty only), `ntfs-make-directory`,
    `ntfs-rename` (into another directory, over a file).
  - Deleting frees every attribute's clusters and the extension records of an attribute list.
  - The mount handler maps CL's file functions onto them.
  - A change that fails drops the volume's caches. What reached the disk stays, and the dirty
    flag stands.
- **Mounting** (`ntfs-mount.lisp`) is read-write unless `mount :read-only` asks for read-only. It
  is also read-only, and says why, when the device is read-only, when the GPT came from its
  backup, or when `ntfs-write-problem` objects (dirty, an unclean log, NTFS other than 3.x).

**Result.**
- Host tests: CLC `ntfs-writes-volume` (15 checks) and `ntfs-refuses-changes` (12 checks).
  - The session creates files resident and non-resident, and replaces a compressed one and one
    with an alternate stream.
  - It deletes the 308-run file with an attribute list, and renames in place, across directories,
    over a file and a whole directory.
  - It adds 150 files to the 400-file directory and takes 50 out; the MFT grows past 512 records.
  - Reopened, the volume holds exactly the expected tree. Clusters come back; a volume full
    midway leaves everything as it was.
- CLC-QEMU `ntfs-volume` (23 checks): the target writes through `with-open-file`,
  `ensure-directories-exist`, `load`, `rename-file` and `delete-file`. The host reads back the
  expected tree, with the dirty flag clear.
- CLC-WINDOWS (opt-in: `run-tests.lisp --windows`, elevated) runs `tools/check-ntfs-image.ps1`:
  the image as a read-only VHD, every file's MD5 as Windows reads it, then `chkdsk`.
  - `ntfs-windows-accepts-host-writes` (514 checks) and `ntfs-windows-accepts-target-writes`
    (473): no problems found, every file as DJOS wrote it.
  - On the way, chkdsk caught three faults:
    - unsorted attributes (a new unnamed `$DATA` after the named stream);
    - Win32 names without DOS names;
    - index keys whose attributes still said compressed.
    - The emptied log, the fourth, showed only as a failed read-only mount.

**Limitations.**
- No journal: a crash mid-session leaves the dirty flag for chkdsk to repair.
- Files whose attributes spread over extension records (an attribute list) can be deleted but not
  changed or renamed; DJOS makes no extension records, so a file must fit its record. A runlist
  of more than about 100 runs does not.
- No DOS names are made, no compression, sparse files or encryption are written, and alternate
  data streams are kept but not written.
- A new file's security descriptor is its directory's.
- `$UsnJrnl` is not updated: programs that follow the change journal miss DJOS's changes.
- A directory is rewritten whole at each change.
- The MFT grows only when its first record holds the whole runlist, and only as far as its
  `$BITMAP` reaches.

## D72. Memory-mapped files: a file's bytes in a memory region, filled when mapped and written back whole at sync and unmap (D70, D50; M6)
**Problem.** Programs want a file as memory: read in place through addresses, written with stores,
and shared between threads. Real mmap pages a file in on demand, from the faults of first touch.
In DJOS a fault in the region window cannot be resumed (D70). The volumes also read and write
files whole (D50), through the mount handlers.

**Decision.** A mapping is a D70 memory region holding a copy of the file's bytes.
- **Runtime** (`clc-runtime/mapped-files.lisp`, the last warm module): `map-file` returns a
  `mapped-file`.
  - Arguments: `:direction` `:input` (the region read-only), `:io` (read-write, shared) or
    `:private` (read-write, never written back); `:offset`; `:length` (by default to the end of the
    file); `:if-does-not-exist` `:error`, `nil` or, for `:io`, `:create`.
  - An `:io` mapping may reach past the end of the file. Writing it back makes the file longer,
    with zeros between. Other mappings must lie within the file. A mapping of no bytes is an
    error, as with mmap.
- **Filled when mapped.** The file is read whole through its volume's handler, or from the volume
  in memory. The mapped bytes are copied into the region, which is then protected. There is no
  demand paging: without resumable faults, a first touch cannot be served (D73 adds it, and
  dirty pages).
- **Written back** by `sync-mapped-file` (whole, or `:start`/`:end`) and by `unmap-file`
  (unless `:sync nil`). The file is read again, its mapped bytes replaced, and the file stored
  through `store-file`. A sync whose bytes equal the file's changes nothing and returns NIL, so
  an unchanged mapping costs no write. Writing back checks that the volume is still the one
  mounted when the file was mapped.
- **Unmapping** destroys the region, so a later access is a `memory-fault-error`, or an error from
  the accessors. A failed write-back still unmaps; the error says what was lost.
  `with-mapped-file` unmaps however its body is left, writing back on an error too, as a shared
  mapping's stores would already be in a real file.
- **Access.** `mapped-file-ref8`/`16`/`32` and their `setf`s go through the region's accessors
  (bounds checked; a store into an `:input` mapping is a `memory-fault-error` with access
  `:write`). There are also `mapped-file-octets`, `replace-mapped-file`, and
  `mapped-file-address` for raw access (`%mem-ref8`...).
- A mutex per mapping orders sync and unmap. Stores from several threads need no lock, as with
  any memory. `mapped-files` lists the live mappings. Images boot with none (`*boot-state*`), as
  with regions.

**Result.**
- CLC-QEMU `mapped-files` (19 checks), on the volume in memory:
  - a read-only mapping read through the accessors and as raw memory, and a store into it
    faulting;
  - a private mapping not written back;
  - a shared window of a file written back where it lies, and only when changed;
  - two threads storing into halves of one mapping;
  - a text file mapped past its end growing, a file created by mapping it;
  - missing files and bad arguments;
  - `with-mapped-file` left by an error still writing back and unmapping;
  - no mapping or region left.
- CLC-QEMU `ntfs-volume` (24 checks) maps a file on the NTFS volume past its end. It is written
  back longer, and CLC-WINDOWS `ntfs-windows-accepts-target-writes` has `chkdsk` accept it.

**Limitations.**
- No demand paging (D73 adds it): the mapped bytes are read when mapped, so a mapping must fit
  in memory (in frames of the boot heap), and a whole file is read to map part of it.
- A sync stores the whole file through its volume.
- Not coherent with streams or other mappings of the same file: `open` sees the file as last
  synced, and two shared mappings of one file overwrite each other's bytes at sync.
- The file's other changes in between are kept only outside the mapped bytes.
- No executable mappings yet (`protect-memory-region` on the region can make them).

## D99. Image-only disks: a boot volume holding only the kernel an image carries and the image (SAVE-RESTORE.md 9.6; D65, D67, D68; M8)
**Problem.** Booting an image still took a genesis disk: its kernel, its initrd and the boot-volume
files the initrd loads (D98), with the image beside them or on the data disk. STRATEGY's first next
action asked for a disk holding only `\EFI\BOOT\BOOTX64.EFI` and `\djos.core`.

**Decision.** Such a disk is made on the host from a saved image, or by the running system onto a
block device (part 2). Neither the kernel nor genesis changes.
- **The kernel.** A version 3 image's last frame is the kernel it was saved under (D68). That file
  becomes the disk's `\EFI\BOOT\BOOTX64.EFI`, so the kernel the disk starts is the image's own
  and no hand-over happens. A version 2 image is refused: it names no kernel.
- **The builder.** `build-image-disk!` (clc-genesis.lisp) checks the image's frames (`image-frames`:
  magic, order, CRC-32, `DJOSCORE`) and writes a GPT disk, raw and VHDX, with one FAT32 ESP of at
  least 64 MiB holding the two files. `make-image-disk.lisp` takes `\djos.core` from the data disk's
  VHDX (or a file) and writes `build/image/djos-image.{img,vhdx}`. `run-qemu.ps1 -Image` and
  `run-qemu.sh --image` boot it.
- **On the target (part 2).** `(save-image-disk device &key toplevel label)` (boot-disks.lisp) needs a
  kernel that read its own file (boot information version 3). It runs `format-boot-disk`, mounts the
  new volume at `/image-disk/`, writes the kernel's file as `EFI/BOOT/BOOTX64.EFI`, then
  `save-lisp-and-die` onto `/image-disk/djos.core`, which unmounts it clean and halts.
  `format-boot-disk device &key label` writes a protective MBR, both GPT headers and entry arrays
  with one EFI System Partition (sector 2048 to the last usable one, random disk and partition
  GUIDs), and an empty FAT32 volume on it:
  - 32 reserved sectors, two FATs, the backup boot sector at 6 and FSInfo at 1 and 7;
  - the largest clusters Microsoft's table allows that still leave 65,600 clusters, and FATSz by its
    formula;
  - FAT entry 1 clean, and the label in the boot sector and the root directory.
  It refuses a read-only device, a mounted partition, and a device under about 34 MiB.
- **The boot.** The listener kernel's ESP stage finds no `\warm.bundle` and stages none (flags bit 0
  clear). It still reads its own file. Its image search finds `\djos.core` on its own volume, or
  the first such file on any volume, and genesis boots it (D67).

**Limitations.**
- No fallback: an image that cannot boot leaves genesis with `no initrd was staged`, after it says
  why it refused the image.
- The image is still an LFB1 bundle beside the kernel, not SAVE-RESTORE.md 3's single PE file.
- `save-image-disk` keeps the image in memory while the file is written, as `save-lisp-and-die` does
  on any volume.
- Another FAT volume's `\djos.core` (the data disk's) may be found first. The search keeps the
  firmware's handle order.

**Result.** See the validation bullets of 2026-12-13: CLC-QEMU `genesis-disk-image` boots the image
it saved on the data disk from an image-only disk, with no data disk attached; `image-disk-on-target`
boots the disk a session wrote onto a blank virtio-blk disk.

## D100. Executable images: one PE file, the kernel with the image as a section of its own (SAVE-RESTORE.md 3.9, 9.7; D65, D68, D99; M8)
**Problem.** An image-only disk (D99) still held two files, the kernel and `\djos.core`, found by a
search of every volume. SAVE-RESTORE.md 3 asks for one PE file that boots by itself.

**Decision.** `save-lisp-and-die :executable t` appends the image to the kernel's PE file as a
section, and the kernel looks in itself first.
- **The descriptor.** A listener kernel (`:image-file`) carries 16 bytes after the magic
  `djos-constants:+pe-core-magic+`: the distance from them to the image, and its length. They are
  zeros until a save fills them in. The descriptor is found by its magic in the file and by the
  section table in the loaded kernel, so no PE parsing happens in the UEFI stage.
- **The file.** The kernel's own file (boot information +80/+88) gets a `.djcore` section at its end,
  marked initialized data, readable. That section holds the version 3 image unchanged. One
  function, `executable-kernel` (pe.lisp), prepares the kernel for the target's saves and for the host's
  `executable-image` (clc-pe.lisp); until D215 each side had its own.
- **The boot.** `pe-core-routine` runs before the ESP stage. With the descriptor filled in, it stages
  the section as the image and sets `[RSP+#xD8]` to -1, so `image-kernel-routine` adopts the image's
  kernel frame as the kernel's own file. It skips `\warm.bundle` and the volume search.
  `page-table-setup` now identity-maps any staged image's 2 MiB pages, since the firmware may load
  the kernel above 4 GiB. Genesis is unchanged.
- **Disks.** `save-image-disk` and `build-image-disk!` write only `\EFI\BOOT\BOOTX64.EFI`, the
  executable image.

**Departures from SAVE-RESTORE.md 3.** The heap and the units are not sections of their own and are
not mapped in place. The image is relinked into the DMA pool and its heap copied into generation 3,
as D65 does. The kernel frame inside the image duplicates the PE's own code.

**Result.** See the validation bullet of 2026-12-13: CLC-QEMU `image-disk-on-target` (a disk with
one file, written by the target, equal to the host's composition, saved again over itself and booted
again) and `genesis-disk-image` (the host's single-file disk).

**Limitations.**
- The firmware reads the whole file, image included, before the kernel starts: tens of MB at
  firmware speed. OVMF's LoadImage also holds the file twice for a moment.
- An executable image ignores `\djos.core` files on volumes; delete or replace the executable to go
  back to a listener disk.
- Secure Boot would refuse it, as it refuses every DJOS kernel.

## D101. M8's exit: an executable image saved, booted elsewhere in memory, runs the corpora (STRATEGY.md M8; D65, D100)
**Problem.** STRATEGY's exit for M8 reads: save, reboot, restore, run the test suite, and the saved
image restores at a different ARENA_BASE. In DJOS, ARENA_BASE is a constant compiled into every
unit: NIL, T and static space lie just below it. The suites run on the host, which boots
the target for each test, so "run the test suite" in a restored image needs reading too.

**Decision.** The exit is read as follows, and checked by CLC-QEMU `m8-exit` (clc-genesis-images.lisp).
- **Elsewhere in memory.** The arena runs from ARENA_BASE to the end of its memory region, and its
  generations scale with it (U = arena/32). On another memory size, generation 3, where `image-install`
  puts the saved heap, lies elsewhere, and so does the DMA pool where the units are relinked.
  Genesis now reports the moves after the install:
  `DJOS: genesis: heap moved by C (conses) and V (vectors) bytes, code by K`. These are the kernel's
  image cells 8 and 9, and the first unit's new load address minus its saved one.
- **The test.**
  1. A listener session on 2 GiB saves an executable image (D100) on the data disk.
  2. That file alone on a disk boots on 2 GiB, then on 1.5 GiB. The moves must differ.
  3. On 1.5 GiB the restored system loads a driver from the data disk, reads every corpus of
     `*corpora*` from it (as UTF-8) and reports each form's values. It uses EVAL, as the listener
     does, so the forms go through the restored interpreter, compiler, CLOS and printer.
  4. The host compares the reports with SBCL's, computed in a fresh SBCL, since earlier tests have
     already evaluated the corpora in the test process's DJOS-CL-USER. It decodes the serial output
     as UTF-8.
- **A bug it found.** The interpreter's `block-exit-possible-p` skipped quoted data. A MACROLET
  expander's template such as `'(return-from #:block nil)` (PPRINT-LOGICAL-BLOCK's
  `pprint-exit-if-list-exhausted`) left its block unestablished, and the exit threw to no tag. For
  a named block, quoted data that mentions the name now counts. Two forms in the `eval` corpus
  check it.

**Departures.** ARENA_BASE itself does not change: moving it would need every unit compiled again.
The suite run inside the image is the corpora, not the host's suites.

**Result.** See the validation bullet of 2026-12-13.

## D142. Streaming heap snapshots

Replace D125's generation-3 snapshot vector, not D65's image format. A standalone
image needs every live byte, even on a clean page: there is no base image to
apply deltas to. DJOS's heap mappings terminate at 2 MiB directory entries.
Static roots are saved explicitly, and code is reconstructed from unit objects.

Freeze the two live extents before restarting the world. Reserve the collector's
existing spare as backing for partial leaves and for whole leaves on their first
write. A major collection takes precedence over the writer: it revokes the
snapshot before evacuation. A read after revocation fails rather than publishing
a mixture of generations. See [SAVE-RESTORE 9.2](../SAVE-RESTORE.md#92-what-is-in-an-image).

FAT32 and SLS use the controller's existing DMA buffer. Do not put arbitrary
heap addresses in PRPs or PRDs: the IOMMU domain covers DMA memory, and neither
a page's contents nor its ownership can be assumed stable until I/O completion.
No kernel lock or stopped world spans a device wait.

## D143. Canonical heap

Use the four-level PML4 slot numbers as the ABI. This supersedes the
addresses in D33, D70 and D108, not the REL32 or write-barrier protocols.

| Slot | Use |
|---|---|
| 0 | Identity mappings, including low DMA and UEFI runtime services |
| 1 | Automatic orthogonal store mounts, with slot-relative disk offsets |
| 32 | First 2 GiB: kernel, thunks, genesis, runtime code and static alias. Remaining 510 GiB: D70 regions, including the original D137 store at offset 12 GiB |
| 33 | Writable NX alias of runtime code, one slot above its RX address |
| 64 | First 128 GiB reserved for the dynamic heap |
| 65 | Physical map, sharing slot zero's PDPT |
| 96 | Cards (256 MiB maximum), followed by 64-bit first-object entries (2 GiB maximum) |

The low static mapping remains authoritative for NIL, T and absolute boot
operands. Kernel text switches to its high alias after CR3 is loaded. The
ring-3 entry area maps the underlying physical text, not its high PC.
Ring-3 page tables never inherit these slots. CFFI workers use their own
low virtual addresses; ordinary Linux processes retain their 64-bit layout.

Reserve three quarters of the largest suitable high conventional extent,
rounded down to 64 MiB and capped at 128 GiB, if larger than the low fallback.
Carve metadata immediately after it. Advance both frame-pool cursors before
any frame or thread allocation. Small guests use the low extent after DMA
and boot-heap metadata at the same virtual addresses. This is a reservation,
not overcommit: fragmented RAM is not combined across extents.

After the bootstrap collection, untouched 2 MiB leaves become non-present
reservations (software bit 11). Vector 14 checks supervisor data access,
the backed range and the generation frontiers. GC, image installation and
snapshot copies publish their destination frontiers after copying, so their
bounded copy sites are admitted separately. A CPU claims bit 10 atomically,
zeros through the physical alias, publishes the writable leaf and invalidates
its local translation. No allocator or kernel lock is needed on the fault path.

D142 walks the current CR3 at the live virtual addresses. A frozen leaf's
spare destination must be resident before write protection: a second fault
on the same IST stack would destroy the first frame. Checkpoints persist
live generation ranges, selected roots and unit objects, not a raw PML4
dump. Code is relinked, not copied from the DMA pool. Boot tables, DMA
buffers and foreign address spaces remain per-boot. Cold boot after changing
the address ABI; a saved runtime is not upgraded by rebuilding the launcher.

## D144. Packed listener checkpoints

Keep both 192 MiB banks and the disk offsets of the redo log and mapped pages.
The unused u32 at byte 20 of `DJOSRSM1` is the stored length for packed
images, zero for existing raw images. Bytes 12 and 16 still describe the
original image length and CRC. D144 initially packed only images larger
than a bank so older kernels would reject them by length. D149 removes
this size threshold.

Each eight input bytes become one mask followed by the nonzero bytes in
order, low bit first. Zero-pad the last group. Stream through the leased
device buffer, carrying a partial sector across chunks. Check the bank
boundary before each write. Publish the descriptor only after flushing
the complete inactive bank.

EFI bounds the stored length to a bank and the expanded length to 512 MiB.
It stages the packed stream above the page-rounded output, requires exact
input consumption and verifies the original image CRC before handoff.

## D145. Listener checkpoint compression

Keep D144's bank layout, size limits, CRC and publication protocol. For
packed images the u32 at descriptor offset 24 selects the decoder: zero
for D144 masks, one for new LZ streams. Reject other packed codecs.

A token below 128 precedes `token + 1` literal bytes. Otherwise copy
`token - 124` bytes forward from the following little-endian u16 distance
behind the output cursor. Overlap is allowed, but the distance must be
nonzero and within the bytes already produced. Bound both cursors and
require exact input and output lengths. The writer searches only within
each DMA chunk and keeps the input separate from its compressed output
so that backward matches always refer to original bytes. Chunk boundaries
need no framing.

## D149. Compress every listener checkpoint

`checkpoint!` streams every image through D145 LZ, even when it would
fit uncompressed. Always publish a positive stored length and codec 1.
If the stream exceeds the bank, fail without replacing the published
descriptor. The layout, size limits and flush order do not change.

EFI selects the decoder by stored length and codec, not by expanded size.
It expands and checks the image before starting Lisp, when the ring-3
zlib worker is not yet available. Use a D145 or newer boot disk to read
these checkpoints. Legacy raw and D144 byte-mask images remain readable.

## D168. 4 GiB checkpoint banks

Listener images that outgrew D144's 192 MiB banks, or its 512 MiB EFI
staging limit, could not be checkpointed. Each bank is now 4 GiB
(`+sls-bank-bytes+`, 8388608 sectors): bank A at 320 MiB, bank B at
4416 MiB, both 2 MiB aligned, ending at 8512 MiB. Mapped pages keep
SLS-PAGE-LBA's address-to-sector rule, but the lowest window address a
mount may use rises from 1 GiB to 9 GiB (`+sls-page-start+`, sector
64 + (9 GiB - 256 MiB) / 512), so no page shares a sector with a bank.
Moving pages rather than banks keeps one disk offset per address.

The anchor's revision bytes become `V2`. A `V1` disk's pages from 1 GiB
overlap bank A, so `mount-sls` refuses it with a message and EFI ignores
its checkpoint: reformat rather than migrate. The descriptor becomes
`DJOSRSM2`: u32 bank +8, u32 image CRC +16, u32 codec +24 (LZ only), u64
expanded length +32, u64 stored length +40, CRC of 508 bytes at +508. Raw
and byte-mask images are no longer read; only D145 and later writers can
produce V2 checkpoints, and they always pack with LZ (D149).

The expanded image may be up to a bank (4 GiB). EFI first asks for pages
below 4 GiB (D204: only for a small one) and otherwise below the 512 GiB
identity map; PAGE-TABLE-SETUP
already maps a staged image wherever it lies (D100). It reads the packed
stream in 64 MiB ReadBlocks requests, since firmware drivers need not take
a multi-GiB transfer. Image frame lengths stay u32 (D65): the heap frame
must stay under 4 GiB. Sector size stays 512 bytes; EFI skips other disks.
`(checkpoint-banks)` reports the geometry and the published bank.

## D169. A 2U nursery

The arena is divided `[2U][4U][4U][10U][10U]`, U = arena/32, instead of
`[U][2U][4U][12U][12U]`: a nursery twice as large, so half the minor
collections. The arena itself is D143's (up to 128 GiB of high RAM); the
4 GiB limit in KERNEL-PROGRAM bounds only the low extent, the fallback of
small guests, and stays: `:map-high` records memory above 4 GiB for the
frame pool, so a longer low extent would be handed out twice.

Evacuation does not check for room, so the triggers must guarantee it. A
half receives at most the whole half-contents of the generation below,
which are that generation's trigger plus its own largest delivery:

| Generation | Half | Trigger | Most it can hold |
|---|---:|---:|---:|
| 0 | U | | U |
| 1 | 2U | U/4 | 1.25U |
| 2 | 2U | U/4 | 1.5U |
| 3 | 5U | 2.5U | 4U |

Triggers of size/4 (U) for the two aging generations are wrong: generation
1 could deliver 2U on top of U in generation 2, whose half is 2U.

The limits after a major collection now count back from the half's end in
units of U, half a nursery: over 3U signals HEAP-EXHAUSTED, over 4U halts.
D48's fractions of the half (5/16, 3/32) would leave 0.47U above the hard
limit for a nursery half of U. The cost is old space: HEAP-EXHAUSTED comes
at 3U a half instead of 4.125U. The generation 3 trigger, which bounds
image snapshots and installation, stays 2.5U (installation since D207: 3.5U).

## D204. Large checkpoints above 4 GiB

A checkpoint of 1,083,213,678 bytes, saved by a listener with the chatbot
loaded, could not be resumed on QEMU with 16 GiB: `insufficient contiguous
RAM for DMA pool and Lisp arena`. QEMU's q35 has 2 GiB of RAM below 4 GiB.
The firmware found room there for the image and its packed stream, at the
top, and what was left ended below the 896 MiB (`+arena-base+` and the
640 MiB DMA pool, D139) that KERNEL-PROGRAM needs in one region. More
memory did not help: it all lies above 4 GiB.

So EFI now asks for pages below 4 GiB only when the image and its packed
stream take at most 512 MiB together (`+sls-low-staging-bytes+`). For more
it takes the top of the highest free region above 4 GiB from the memory
map and allocates that address; without room there it does as before. Just
asking for the highest pages is not enough: EDK2 looks in its default
memory bins, below 4 GiB, first. A guest whose RAM is all below 4 GiB still
needs room for both. The disk format is unchanged:
a checkpoint that could not be resumed can be, by a newer boot disk.

## D205. Threads and connections across an image

An image or checkpoint keeps mutexes, but no thread except the listener. A
mutex held by another thread when it was saved had a dead owner after the
restore. GRAB-MUTEX takes such a mutex over (D79), but knew a dead owner by
its thread id and block, and both start again with each boot: a new thread
in the same place made the old one look alive, and the mutex stayed locked
for good. The TCP timer thread takes the network's lock 50 times a second
while a connection is open, so a chatbot with a pooled HTTPS connection
hung after a restore.

- A THREAD keeps the `*boot-token*` of its boot. BEGIN-BOOT-THREADS makes a
  new one first thing when an image starts, so every older thread is over.
- FORGET-NETWORK then ends the old interface's connections with the error
  `:lost` and closes its listeners. Reading or writing fails at once,
  TCP-CLOSE returns, and nothing polls the old NIC, whose DMA memory belongs
  to others by now. A client that reconnects, as Dexador does when a pooled
  connection fails, goes on.

What the listener itself holds is not covered: checkpoint outside locks. A
mutex caught between its word and its owner, a few instructions apart, has
no owner to find dead and stays locked. A checkpoint runs the runtime saved
in it, so this helps only those saved by a runtime that has it.

## D206. The heap a checkpoint returns to

The heap is three quarters of the largest high extent (D143), and an image
is refused at restore when a half of generation 3 would pass its trigger,
2.5U (D169; SAVE did not check, contrary to what this said: D207). Since D204 a large checkpoint and its packed
stream lie in that extent, so the restored heap, and with it U, was smaller
than the saved one: a checkpoint near the limit was written, then refused
at boot with `generation 3 has no room for the image` (1,136,957,443 bytes,
16 GiB).

- EFI's stage frees the packed stream's pages once the image is unpacked.
- HEAP-EXTENT counts the image, and the free region right after it, as part
  of the extent it ends. The heap has the size it had, from the quarter
  kept for frames and stacks, of which at least an eighth of what is free
  remains.

A checkpoint starts its own kernel when the boot disk's differs (D68), and
that kernel sizes the heap: it finds the image through the boot information
and the memory map, not through what the first kernel knew. So this helps
only checkpoints saved by a kernel that has it. An older one that is
refused can be restored with more memory.

## D207. A checkpoint the save accepts can be restored

With the heap the same size (D206), a checkpoint of 1,082,181,395 bytes was
still refused at 16 GiB. Its vectors take 791 MiB and 2.5U is 775 MiB. The
trigger only decides when generation 3 is collected; a running system may
keep more than that live, up to 3U, and SAVE checked nothing.

- IMAGE-INSTALL takes a half up to 3.5U. The generations below deliver at
  most 1.5U before a major collection (D169), and a half is 5U.
- A checkpoint of more than 3U a half, where the heap is reported exhausted
  anyway, is refused by the save, before the disk is touched: the previous
  checkpoint stays. The half U between the two is for what the restoring
  system holds by then. Images written to files are not checked, since they
  may be meant for a larger machine.
- A refused restore prints what the halves hold, what the image adds and U.

Above 2.5U every collection is a full one, before and after a restore, so
such a system is better given more memory.

This holds where the heap lies above 4 GiB. In a small guest (4 GiB) it lies
below, the staged image takes room from it, and a restore can still be
refused. The limit is the checkpoint's own kernel's, so older checkpoints
keep the old one: they need more memory (20 GiB for the one above).

## D221. A changed file is stored by the blocks that change (DATA-DISK.md 6.5, LFS.md; D50, D55, D71, D90)

**Problem.** Closing a changed file wrote all of it again, unless bytes had only been added at its end on FAT32. Writing the
changed bytes in place would have been cheap, but a crash could then leave a file half old and half new.

**Decision.** `store-changed-file` counts the bytes that the old and the new contents share at the start and at the end, and
hands both counts to a volume that has the operation `:store-changed`. The part between goes to free blocks, never over old ones.

- **LFS** keeps the extents of the shared blocks and makes new ones for the rest; the commit is as before. An extent that is cut
  gets a new CRC. A file that would keep more than 64 extents is written whole, since its directory lists them.
- **NTFS** keeps the runs of the shared clusters. A file that is resident, compressed, sparse or not wholly initialized is
  replaced, as is one whose runs no longer fit its MFT record.
- **FAT32** chains clusters, so there is one link to change: the new clusters are written, flush; they are linked to each other
  and to the first unchanged cluster after them, flush; then the link that led to the first changed cluster is switched, flush.
  It is a FAT entry of the cluster before, or the directory entry. Last come the date and freeing the old clusters. An addition
  at the end is written as a range, as before.

**Limits.**
- On FAT32 a change in the middle that also changes the length replaces the file: only one link leads to a cluster, so the two
  versions cannot share a chain. On LFS and NTFS the blocks before such a change are kept, and those after it only when they
  move by whole blocks.
- Changes at two ends of a file count as one from the first to the last.
- The whole file is still read and held in memory while it is open for output.
- A crash on FAT32 between the second flush and the last leaves clusters that belong to no file, as replacing one does, but here
  their chain leads into the file's. A crash just after the switch may leave the old date.
- NTFS has no log of DJOS's changes (D71): a crash leaves the volume marked dirty, for Windows to check.

## D229. The chatbot's memory on a disk of its own (DATA-DISK.md 2.5; D50, D57, D197)

**Problem.** The chatbot keeps its vector store, its minions' states and its personas in the host user's home directory, which
DJOS cannot see.

**Decision.** `make-memory-disk.lisp` copies them to a second FAT32 disk, whose partition `DJOS-MEMORY` is mounted at `/memory/`.

- **One tree writer.** The data disk's writer had only a root directory of one cluster. It and the boot disk's writer now share
  `put-volume`, which writes directories of any size and depth. An empty file has no cluster on either disk.
- **The chatbot is told where to look when its files are loaded**, by the ASDF method in `ql-djos.lisp` that already adapts
  SERIES. DJOS has no environment variables, which the chatbot would read, and an init file would need the settings on every
  data disk. Nothing is set if the disk lacks the directory.
- **Personas** have no variable for their directory. The home directory function is not replaced, since API keys are found
  through it too. `default-persona-directory-path` is wrapped instead: `/memory/personas/NAME/` if it exists, else the home's.
- **The disk is writable**, unlike the Linux disk: the chatbot saves its state after each turn and adds to its diary. It is a copy
  with one owner at a time, so there is nothing to conflict with. `run-qemu.ps1 -ReadOnlyMemory` protects it.
- **Checkouts are left out.** One persona's held 455 MB in one, more than everything else together.
- **`uiop:subdirectories` lists directories.** It returned the files of the subdirectories, as DJOS's `directory` lists files
  only, so the vector store would have found each collection once for each of its files.

**Limits.** The copy and the host's originals drift apart; there is no way back but Windows' own tools.

## D230. SB-SYS for programs that read floats in octets (D229)

**Problem.** The chatbot's vector store reads single floats out of an octet vector with SBCL's `with-pinned-objects`,
`vector-sap` and `sap-ref-single`. DJOS had no `SB-SYS`, and its collector pins nothing, so an address would go stale.

**Decision.** `clc-runtime/sb-sys.lisp` defines those names and exports `without-interrupts`. A SAP is the vector's own octets, which the
collector may move; `with-pinned-objects` only evaluates its arguments. Each access is checked, where SBCL's are not.

**Limits.** A SAP is no address: there is no `int-sap`, `sap+` or foreign memory behind it, and only single floats are read.
A float takes four checked octet reads, so a program that scans many vectors uses D231 instead.

## D231. Scanning files of floats, and reading long texts (D90, D94, D230)

**Problem.** Each `chatbot:chat` in DJOS spent 12.5 s in the vector store, which compares the question with 23,764 vectors of
3,072 single floats (292 MB). Summing took about 128 ns a float, four checked octet reads and boxed arithmetic; reading the file
took 16 KiB at a time. The first turn spent another 6.8 s reading the store's logs (11 MB of s-expressions), a call or more
for each character.

**Decision.**
- `float-octets-dot-product` and `float-octets-squared-distance` (`clc-runtime/sb-sys.lisp`) sum over the floats of two octet
  vectors with SSE in `%lap` (D94). The bounds are checked once a call; a pseudo-atomic section takes at most 4,096 floats.
- `read-sequence` from a file opened by range (D90) reads up to 1 MiB at a time. A volume with the operation `:read-into`
  (FAT32) copies from the device's buffer into the caller's octet vector (`block-read-into`), so that a turn no
  longer allocates 600 MB to read 292. Smaller reads keep the 16 KiB window.
- `read-string` takes the characters up to a quote or an escape at once from a stream on a simple character string, and
  `octets-to-string` decodes ASCII in an octet vector without a call.

**Alternatives.**
- *AVX*: twice as wide, but needs a test for the processor and `vzeroupper`; reading the file already takes most of the time.
- *`sb-simd` for DJOS*: a whole package of names for two loops.
- *Keeping the vectors in memory*: 292 MB more for the collector to copy.

**Limits.** `open` for output still reads the whole file and stores it at `close`: adding one vector to the 130 MB file of
10,622 took 7.8 s, with the store locked against queries. The store therefore writes with `file-write-range` in DJOS, 0.05 s.
The sum of a section is single precision. Streams on files and on base strings still read strings by character.

## D238. A checkpoint is mapped where it was read (D65, D144, D145, D168, D206, D234)

**Problem.** Boot to the prompt of a checkpoint of 320 MB took 7.9 s from the EFI entry, more than a cold boot. Almost all of
that was memory being touched, not computing. On the Windows Hypervisor Platform a guest's first touch of a 4 KiB page costs
10 us and more, and `-mem-prealloc` does not help. The image was unpacked, checked five times, copied and relocated, so most
of its pages were touched twice. Fixed waits took the rest: PCI scans of 256 buses for each of five drivers, a second for
IPv6's duplicate address detection, and 110 ms for the timer and the other CPUs.

**Decision.** Nothing looks at all of a checkpoint before the prompt.

- *The bank holds the image as it is* (codec 2). Banks have 4 GiB anyway, and EFI reads faster than the kernel unpacked. EFI
  reads it to a 2 MiB boundary, where it stays.
- *An image of version 4* pads its frames so that both heap halves and the linked code lie at their own addresses modulo
  2 MiB, each on large pages of its own. It also has the linked code and the vectors' first-object words.
- `:image-place` gives an untouched heap page the staged page for its frame, instead of copying. `:code-map` does that for code
  and its writable alias. Then nothing is relocated or linked. The generation table swaps generation 3 with the spare when
  the heap was saved from there.
- *The bank is checked after the prompt*, by a thread that reads it from the disk again: the heap in memory changes at once.
  The kernel first writes a note to sector 9, which the thread clears, and so does a proper end of the system before that. A boot that finds the note checks the bank first,
  so a damaged checkpoint that stops the system is resumed once, not for ever. It reads the bank in pieces of 1 MiB, all to the
  same memory, before the image: checking the image where it lies would touch all its memory for the first time. A damaged one is discarded, and the machine restarts.
- *The warm bundle is staged only when it is needed*, after the checkpoint has been looked for. In a restored system
  `initrd-files` reads it from the mounted boot volume when it is first called, so that newer modules can still be loaded.
- *Text goes to COM1 in bursts.* An access to a port leaves the virtual machine and takes some 20 us, and each character took
  two or more. `:uart-send` looks at the transmitter once for 15 characters and sends them with one `rep outsb`:
  14 us a character instead of 70. A 16550A's FIFO holds 16, but Hyper-V's COM1 loses the last of 16, and now and then another if the
  FIFO is not empty (LSR bit 6). The kernel's messages, genesis and strings on the console stream use it.
- *The run scripts for QEMU* attach the boot disk as the first virtio disk and leave out the SATA controller, the network
  card's boot ROM and the flash chip for the firmware's variables, which the firmware then keeps on the boot disk. That is about half
  a second less before the kernel starts. The firmware writes them there some twenty times in a boot, so the disk has
  `cache=unsafe`: a crash of the host can damage it, and `-Build` makes a new one. The disks that hold data are attached as
  before. Without a window there is no PS/2 controller, which the firmware takes 0.2 s to start.
- *A store that the firmware has not started is started.* Firmware that knows what to boot may connect no other disk (OVMF
  with a boot order and stored variables does so). The kernel then found no checkpoint and booted without a word about it. Now it connects
  all controllers when it finds none, and looks once more.
- *A heap page's cards are cleaned at its first touch*, not all of them at boot.
- The PCI functions are found once a boot, on the buses there are. IPv6 uses its address while it is still being checked
  (optimistic DAD, RFC 4429). The timer is measured for 10 ms, and the other CPUs are waited for until all that the MADT
  lists are there.

**Alternatives.**
- *Checking in parallel on all CPUs*: touching divides evenly among them, but still took hundreds of milliseconds.
- *Checking each page at its first touch*: 5 ms and more a page of 2 MiB, for data that lies scattered.
- *Reading pages from the disk when they are touched*: the read takes 140 ms for 370 MB, which is little to save.

**Limits.**
- For under a second after the prompt the system runs on data that nobody has checked. Before that, a damaged
  checkpoint was never resumed.
- The heap is mapped only if it and the code lie where they were saved: the same memory size and kernel, and a heap above
  4 GiB. Otherwise it is copied and relocated: 2.0 s for the same checkpoint with 8 GiB instead of 16.
- Physical memory is no longer the code address minus a constant for code that was mapped; `code-physical-address` asks the
  page tables. The frames that mapped heap pages had reserved stay unused.
- A boot without a checkpoint takes 0.13 s longer, for connecting all controllers.
- A bank takes three times the disk space of a compressed one, and nothing writes compressed ones any more, so no test
  covers unpacking.

## D239. A direct loader for QEMU (D238)

**Problem.** After D238 most of the time from starting QEMU to a checkpoint's prompt is OVMF's, 1.2 to 1.3 s. It looks for
devices and boot options that DJOS does not need.

**Decision.** `run-qemu.ps1 -FastBoot` and `run-qemu.sh --fast-boot` start `build/genesis/djos-loader.elf`
(`kernel/direct-loader.lisp`, 26 KB) by QEMU's small firmware `qboot.rom` instead of OVMF. It is off unless asked for.

- *The kernel is the same*, and so is the boot disk: the loader reads `\EFI\BOOT\BOOTX64.EFI` from the first disk that has it, as
  firmware does, and gives it a system table. So the disk still decides what boots, and a checkpoint of an older kernel
  starts that kernel.
- *It has only the boot services the kernel uses*: memory, block devices (virtio-blk), FAT32 files, the graphics
  mode, the ACPI tables QEMU made, `LoadImage`, `StartImage` and `ResetSystem`. Anything else in its table is 0. A kernel that
  needs another service needs it here too.
- *It assigns the PCI BARs of bus 0*, which `qboot` leaves to the kernel it starts, and our kernel to the firmware.
- All but the entry and the calling convention is restricted CLC.

**Alternatives.**
- *`-kernel BOOTX64.EFI` under OVMF* saves 0.16 s, and the boot disk no longer decides what boots.
- *A PVH entry in the kernel itself* would save reading it, but then it needs all of this inside, on every machine.

**Limits.**
- QEMU's q35 machine only, with virtio-blk disks on bus 0, eight at most. Not with the image-only disk (`-Image`), which is untested.
- The memory map is not OVMF's, so a checkpoint saved under one is copied and relocated under the other (some 3 s). Saving it again under
  the one in use makes it fast.
- Real hardware and Hyper-V have their own firmware; nothing changes there.

## D241. A model disk, mapped at a fixed address (D70, D73, D137, D240)

**Problem.** Inference in DJOS needs gigabytes of weights. As a file on the data disk they would have to be read into memory first, and
a model built into a program or an image could only be changed by building again.

**Decision.** A model is a disk of its own, which holds a GGUF file from the first sector on, without partitions or a file system.
`make-model-disk.lisp` writes it, `data/djos-model.vhdx`, and the run scripts attach it. At the end of `mount-disks`, and so at
each boot and each restore of a checkpoint, `discover-model-disk` (`clc-runtime/model-loader.lisp`) looks for the disk that begins
with `GGUF`, maps it and makes `djos-system:*active-model*` from its header. Another model takes another disk and a boot.

- *Byte N of the disk has the address `+model-window-base+` + N*, `#x3000000000` (192 GiB). That is in PML4 slot 0, above the RAM and the
  devices that are identity-mapped there; the window goes to the slot's end, 320 GiB. Where a machine has either so high, mapping the disk is refused.
  The kernel sends a fault in the window to Lisp, as it does for regions (D73); everything else in slot 0 still stops the system.
- *Pages come in on demand*, 64 KiB a fault, into frames nobody can see until they are filled. They are read-only, and a store is a
  `memory-fault-error`. Past a limit, three quarters of the memory not yet claimed when the disk is mapped, each piece takes the
  place of the one read longest ago. If the frames run out before that, older pieces go too.
- *The header is read in place.* Every length, count and offset is checked against the end of the disk. Metadata are found at boot but
  decoded when asked for, since a vocabulary has hundreds of thousands of strings.
- *A tensor's data is an array over its bytes* (D240). Its dimensions are GGUF's in reverse. Quantized types have no Lisp element type, so their
  arrays have octets, with the bytes of a row as the last dimension; 16-bit floats are read as their bits.
- *Each architecture is a type*: `gemma4-model`, `llama-model` and `qwen2-model` include `gguf-model`, for methods that run them. The
  table `*model-architectures*` names the parameters and tensors each must have; a model without one is refused at boot, not in the first matrix product.
- *A bad disk costs only the model*: the error is printed and the listener starts.
- *Under Hyper-V the VM gets a differencing disk* over the model disk, made anew at each start, since Hyper-V cannot attach a disk read-only.

**Alternatives.**
- *`map-file` on the data disk* reads the whole file when it is mapped, and its region's address differs from boot to boot.
- *Reading pieces larger than 64 KiB* would save requests, but one request takes no more (`+block-buffer+`).
- *Evicting the piece used longest ago* needs the page tables' accessed bits. A pass over the weights reads them in order, which defeats that as well.

**Limits.**
- **The fault path does not save vector registers.** Code that holds a value in an XMM or YMM register while it reads the window can find it
  changed after a page came in. Compiled Lisp does not do that, but an AVX kernel that is given `array-raw-address` would. It must touch the pages
  first, and the model must fit under the limit so that they stay; or `:region-fault-entry` must learn to save the registers.
- A tensor kept in a checkpoint is an address. After a restore with another model disk it shows that disk's bytes.
- Code that holds a disk controller's lock must not read the window. Under Hyper-V all disks share one, so `block-write` of an array over the
  window fails with `mutex-self-deadlock`; copy the bytes first.
- One model disk at a time: with two, neither is used.
