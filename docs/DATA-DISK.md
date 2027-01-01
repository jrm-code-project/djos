# DATA-DISK: A FAT32 Data Disk Shared with Windows

> **Status (2026-12-12, DECISIONS.md D97).** The first implementation of this
> document, in the old compiler's subset (`storage.lisp`, `vmbus.lisp`,
> `pathnames.lisp`) with its suites (`OS-QEMU`, `WINDOWS`, `kernel-test.lisp`,
> `test-hyperv.ps1`), is retired; git history has it. The CLC runtime's drivers
> carry the design on (`clc-runtime/block.lisp`, `fat.lisp`, `storvsc.lisp`; D49,
> D50, D53), tested by CLC-QEMU and `test-hyperv-genesis.ps1`. The host's disk
> writer (`data-disk.lisp`) is tested by suite `DISK`.

This document specifies a second virtual disk, `djos-data.vhdx`, that holds one
FAT32 volume. Windows reads and writes it after `Mount-VHD`; DJOS reads and
writes it through its own drivers: virtio-blk under QEMU (DRIVERS.md 9.2) and
VMBus with the Hyper-V synthetic SCSI driver (StorVSC) under a Hyper-V
generation 2 VM. It fixes the order in which the pieces are built (section 11).
It refines OS.md 11 (a read-write FAT32 data volume beside the read-only FAT32
boot volume and LFS) and DRIVERS.md (two new drivers); DECISIONS.md D36 records
the choice. Citations use the form `FILE.md N.M`.

---

## 1. Goal and Scope

**Goal:** a file written on Windows can be read in DJOS, and the reverse, with
no conversion step and no tool on Windows other than its own.

In scope:

- the data disk format and how it is created (section 2);
- the sharing rule and the host scripts (3);
- a first block layer (4) and a polled virtio-blk driver for QEMU (5);
- read-write FAT32 (6) and a small Lisp interface to it (7);
- VMBus (8) and the StorVSC disk driver (9) for Hyper-V generation 2;
- the kernel primitives the current implementation lacks (10), the build
  steps (11) and the tests (12).

Not in scope: concurrent access by Windows and DJOS (3.1); exFAT and NTFS (NTFS
volumes: DECISIONS.md D69, D71);
files of 4 GiB or more (a FAT32 limit); the CL pathname and stream layer of
OS.md 11, which later replaces the interface of section 7; interrupts
(everything here polls until M5, STRATEGY.md 3); VMBus devices other than
storage (section 14).

Host requirements:

- **Hyper-V:** VMBus protocol 5.0 or newer and storage protocol 5.1 or newer
  (current Windows 10 and 11, Windows Server 2019 and later); older hosts are
  refused with a message.
- **QEMU:** any version with the `vhdx` block driver (all recent ones).

---

## 2. The Data Disk

### 2.1 Format
- **File:** a dynamic VHDX written by `vhdx.lisp`, default virtual size 1 GiB.
  All-zero blocks stay unallocated, so the new file takes a few MiB on the host.
  Logical sector size 512 bytes.
- **Partitioning:** GPT with a protective MBR and exactly one partition:
  - type **Microsoft basic data** `EBD0A0A2-B9E5-4433-87C0-68B6B72699C7`, so
    Windows gives the volume a drive letter when the disk is mounted;
  - GPT partition name `DJOS-DATA`, by which DJOS finds it (2.3);
  - from 1 MiB to 1 MiB before the end of the disk, so it starts and ends on a
    4 KiB boundary (required by 4).
- **Volume:** FAT32 with 512-byte sectors and 4 KiB clusters (8 sectors, the
  size Windows' own format chooses here), two FATs, reserved sectors starting
  at 32 and rounded up so that the data region starts on a 4 KiB boundary,
  FSInfo in sector 1, backup boot sector in sector 6, media byte `#xF8`,
  volume label `DJOSDATA` in the boot sector and in the root directory, and a
  fixed volume serial and timestamps, so that builds are reproducible like
  `djos.img`.
- **Sizes:** the writer accepts 256 MiB (the smallest FAT32 volume with 4 KiB
  clusters: 65 525 clusters) to 32 GiB (the largest FAT32 volume Windows will
  format). 1 GiB gives about 262 000 clusters.

### 2.2 Volumes not written by DJOS
A user may reformat the volume from Windows (`Format-Volume -FileSystem FAT32`),
so DJOS mounts any FAT32 volume that passes the checks of 6.1, not only the one
the build writes: 512- or 4096-byte sectors, clusters from 512 bytes to
32 KiB, any reserved-sector count, one or two FATs. It refuses FAT12 and FAT16
(the cluster-count rule) and partitions that do not start on a 4 KiB boundary.

### 2.3 Identification
At mount time DJOS reads the GPT of every block device (4) and mounts the first
partition whose type is basic data and whose name is `DJOS-DATA`; if there is
none, the first basic-data partition whose FAT32 volume label is `DJOSDATA`
(the partition name is lost if the partition is recreated on Windows). The
boot disk is never chosen: its only partition is an EFI System Partition. The
disk's position on its controller does not matter, so the same disk works as
virtio-blk in QEMU and at any SCSI location in Hyper-V.

### 2.4 Creation
- `disk-image.lisp` gains `make-data-disk` (size, label), which generalizes the
  ESP writer to more sectors per cluster and to the basic-data type.
  Only the first few MiB of the disk are not zero, so the disk is described as
  a list of non-zero extents and `vhdx.lisp` writes it from that list without
  building 1 GiB in memory.
- `build.lisp` does not create the data disk. The run scripts create
  `data/djos-data.vhdx` (relative to the repository) when it is missing, by
  running SBCL once. They never overwrite it; `-ResetDataDisk` deletes it and
  writes a new one. A new disk holds `lib.fasl`, the library compiled from
  `lib/` (COLD.md 6.7), stored like any name that is not an upper-case 8.3
  name: VFAT long-name entries before an alias `BASE~N.EXT` (6.3).

### 2.5 The memory disk
`make-memory-disk.lisp` writes a second disk of this format, `data/djos-memory.vhdx`, for the chatbot (DECISIONS.md D229).
Its partition is named `DJOS-MEMORY`, by which `mount-disks` mounts it at `/memory/`; its volume label is `MEMORY`, and its GUIDs
and serial number are its own, so Windows can mount both disks at once.

| Directory | Copied from |
|-----------|-------------|
| `VECTORS/` | `~/.chatbot/data/vectors/`, without `store.lock` |
| `MINIONS/` | `~/.chatbot/data/minions/` |
| `PERSONAS/` | `~/.Personas/`, without `.git`, `__pycache__` and git checkouts below a persona |

The volume has 1 GiB, or twice the size of the files if that is more. An existing disk is never overwritten.

### 2.6 The model disk
`make-model-disk.lisp` writes `data/djos-model.vhdx`, a language model for DJOS (DECISIONS.md D241). It has no partitions and no
volume: byte N of the disk is byte N of a GGUF file, and zeros fill the last 1 MiB block. So the disk begins with `GGUF`, by which
`discover-model-disk` finds it, and Windows sees a disk without a partition table. Do not let Windows initialize it.

An existing model disk is replaced, once the new one is complete. A file that is no model disk is not.

---

## 3. Sharing with Windows

### 3.1 One owner at a time
The disk is open in exactly one place at a time: mounted on Windows, attached to
a running VM, or closed. Neither side knows about the other's caches, so
concurrent use corrupts the volume. Hyper-V enforces this itself (a VHDX
attached to a running VM cannot be mounted, and the reverse); for QEMU the
scripts check it (3.2).

### 3.2 Script changes
`run-hyperv.ps1`:

- `-DataDisk <path>` (default `data\djos-data.vhdx`) and `-NoDataDisk`.
- Creates the disk when missing (2.4).
- Before starting the VM, dismounts the disk if it is mounted on Windows
  (`(Get-VHD $path).Attached`, then `Dismount-VHD`) and says so. Windows flushes
  the volume on dismount.
- Attaches it as the second disk of SCSI controller 0 (location 1). Unlike
  the OS disk it is attached **in place, never copied**: it is the user's data.
- `-MountData` mounts the disk on Windows and prints its drive letter; it
  refuses while the VM is running ("quit DJOS first"). `-DismountData`
  dismounts it.

`run-qemu.ps1` and `run-qemu.sh`:

- The same `-DataDisk`/`-NoDataDisk` parameters; refuse to start while the
  disk is mounted on Windows.
- Attach the disk with
  `-drive file=<path>,format=vhdx,if=none,id=data -device virtio-blk-pci,drive=data,disable-legacy=on`.
  `disable-legacy=on` makes QEMU present the modern-only device ID `#x1042`
  that DRIVERS.md 9.1 requires; otherwise the device is transitional (`#x1001`).
- Add `-rtc base=localtime` (6.7).

### 3.3 Workflow
1. `.\run-hyperv.ps1 -MountData` prints, say, `E:`. Create and edit files in
   `E:\` with any Windows program.
2. `.\run-hyperv.ps1` dismounts the disk and boots DJOS:
   `(load "src/hello.lisp")`, `(write-file "out/result.txt" ...)`.
3. `quit` unmounts the volume (6.6) and powers the VM off.
4. `.\run-hyperv.ps1 -MountData` again: the results are in `E:\out\`.

### 3.4 Interrupted sessions
If DJOS stops without unmounting (a crash, a VM turned off), the volume stays
marked dirty (6.6). Windows then reports that the volume needs checking, and
`chkdsk E: /f` repairs it; by the write ordering of 6.5 the worst damage is
lost clusters, plus one cross-link in the rename case. DJOS mounts a dirty
volume **read-only** and says so, which also covers a Windows session that
ended without a clean dismount. On Windows the run scripts run `chkdsk` on
every dirty disk before DJOS starts (DECISIONS.md D197).

---

## 4. Block Layer (first version)

The interface of DRIVERS.md 14 and OS.md 11 (`READ-BLOCKS`, `WRITE-BLOCKS`,
`FLUSH`, `BLOCK-COUNT`, `BLOCK-SIZE` = 4096), on the polled console kernel:

- **Devices:** a block device is a `defstruct` (there is no CLOS yet) holding
  closures for read, write and flush, the block count, the device's logical
  sector size and its name (`vda`, `sda`; DRIVERS.md 14). The `k-ok`/`k-error`
  continuations of DRIVERS.md 14 are kept: a first-version driver polls to
  completion and calls one of them before it returns, so callers written now
  still work when drivers become asynchronous (M5). Errors are the outcomes of
  DRIVERS.md 2.5.
- **Buffers** are DMA memory (10.1), never Lisp vectors (OS.md 10.2).
- **4 KiB blocks** over 512-byte sectors are 8 sectors each; a device with
  logical sectors larger than 4 KiB is refused.
- **Partitions:** the block layer parses GPT (header and entry-array CRCs
  checked; if the primary header is bad, the backup is used and the disk is
  read-only) and offers each partition as a view (first block, block count) on
  its device. A partition that does not start and end on a 4 KiB boundary is
  listed but not offered.
- **Cache:** 256 blocks of 4 KiB (1 MiB of DMA memory) shared by all devices,
  keyed by (device, block), least-recently-used replacement, write-back.
  `(cache-flush)` writes every dirty block in ascending order and then calls
  each written device's `FLUSH`. Evicting a dirty block first flushes the whole
  cache, so the cache only ever moves a write *earlier* within an operation
  phase of 6.5, never past one of its flush points.
- **Direct I/O:** file data bypasses the cache (6.5); only metadata (boot
  sector, FSInfo, FAT, directories) goes through it.

---

## 5. virtio-blk on QEMU (first version)

DRIVERS.md 9.1-9.2, reduced until interrupts and the HAL exist (M5):

- **PCI:** configuration space through the legacy ports `#xCF8`/`#xCFC` (the
  HAL.md 8.7 fallback); bus 0 and the secondary buses of bridges are scanned
  for vendor `#x1AF4`, device `#x1042`.
- **BARs:** the virtio capabilities give BAR, offset and length of each
  region; each BAR window is mapped uncached (10.1). OVMF puts 64-bit BARs
  above 4 GiB, so the mapping cannot rely on the identity map below 4 GiB.
- **Features:** `VIRTIO_F_VERSION_1` required; `BLK_SIZE` and `FLUSH`
  accepted; nothing else.
- **One queue** (queue 0) of 16 entries; MSI-X vectors set to `NO_VECTOR`
  (`#xFFFF`); completion found by polling `used.idx`.
- **One request in flight:** three descriptors (header, up to 64 KiB of data,
  status byte).
- **Bounded waits:** an iteration bound until the HAL timer (HAL.md 7) exists;
  exceeding it gives `:timeout`.
- Devices are named `vda`, `vdb`, ... in discovery order.

---

## 6. FAT32, Read and Write

The reference is Microsoft's FAT specification ("FAT32 File System
Specification", version 1.03), which `disk-image.lisp` already follows for the
boot volume. The FAT layer works in bytes through the block cache (4), so
clusters need not be 4 KiB aligned.

### 6.1 Mounting
- **Boot sector checks:** signature `#x55AA`; bytes per sector a power of two
  from 512 to 4096; sectors per cluster a power of two with clusters of at
  most 32 KiB; one or two FATs; `FATSz16` = 0, root entry count 0, `FATSz32`
  non-zero; version 0.0; cluster count at least 65 525 (otherwise the volume
  is FAT12 or FAT16 and is refused).
- **Read-only** when: the volume is dirty (6.6); mirroring is off (`ExtFlags`
  bit 7, only one FAT active); the GPT was read from its backup (4); or a
  chain error is found later (6.2).
- **FSInfo:** both signatures checked; free count and next-free are hints only.
- Otherwise the volume is mounted read-write, and mounting marks it dirty and
  flushes (6.6).

### 6.2 Reading
- **Chains:** 28-bit FAT entries; `#x0FFFFFF8` and above end a chain;
  `#x0FFFFFF7` (bad cluster), a free entry, or a chain longer than the cluster
  count is a chain error: the operation fails and the volume becomes
  read-only.
- **Directories:** 32-byte entries; `#x00` ends the directory, `#xE5` marks a
  deleted entry. Long-name (LFN) entries (attribute `#x0F`) are collected in
  reverse order and checked against the checksum of the short entry that
  follows; on a mismatch they are ignored and the short name is used, as
  Windows does.
- **Short-name case:** `NTRes` bit 3 (lower-case base) and bit 4 (lower-case
  extension), which Windows writes for names such as `readme.txt` instead of
  an LFN.
- **Matching** is case-insensitive (ASCII and Latin-1), as on Windows; names
  keep the case they were created with.
- **Characters DJOS strings cannot hold** (10.1) are shown as `?` in listings;
  such an entry can be opened only by its short name.
- **Listings** skip the volume label and `.`/`..`, and mark hidden and system
  entries (Windows creates `System Volume Information`).

### 6.3 Names written
- A valid 8.3 name with each part in one case gets only a short entry, with
  the case bits set, as Windows does.
- Any other name gets LFN entries plus a short name made by the
  specification's numeric-tail algorithm (`BASIS~N`, N counting from 1 until
  the name is unique in the directory) and the LFN checksum.
- Refused: control characters, `" * / : < > ? \ |`, names ending in a space or
  a dot, and names longer than 255 UTF-16 units.

### 6.4 Allocation
- Free clusters are searched from the FSInfo next-free hint, wrapping around;
  the hint is kept in memory and written at unmount.
- At a read-write mount the FSInfo free count is set to `#xFFFFFFFF`
  ("unknown") and not maintained; Windows recomputes it. This is always
  correct, and DJOS never writes a wrong count.
- Every FAT change is written to both FATs.
- A directory grows by one zeroed cluster at a time and never shrinks (as on
  Windows).

### 6.5 Write ordering
FAT32 has no journal; safety comes from the order of writes, with a flush
(`cache-flush`, or the device `FLUSH` after direct writes) at each step:

- **Create or replace a file** (`write-file`):
  1. allocate a new chain and write the data clusters directly; flush;
  2. write the chain's FAT entries; flush;
  3. write the directory entry (first cluster, size, times), and for a new
     name its LFN entries; flush;
  4. if a file was replaced, free its old chain; flush.

  A crash before step 3 completes leaves the old file intact plus lost
  clusters; after step 3 the new file is in place and the old chain is lost
  clusters. A directory entry never points at unwritten or freed clusters,
  and the chains of two files are never cross-linked. LFN entries torn by a crash fail their
  checksum, and Windows ignores them.
- **Change part of a file** without changing its length (DECISIONS.md D221):
  1. write the changed clusters to free ones; flush;
  2. link those to each other and to the first unchanged cluster after them;
     flush;
  3. switch the link that led to the first changed cluster, a FAT entry or the
     directory entry; flush;
  4. write the date; flush; free the replaced clusters; flush.

  A crash before step 3 completes leaves the old file, after it the new one.
  Until step 4 ends, the clusters of no file (the new ones, then the old ones)
  are linked to the file's own next cluster: the one case of two links to a
  cluster.
- **Delete a file:** mark its LFN and short entries `#xE5`; flush; free the
  chain; flush.
- **Make a directory:** allocate a cluster and write `.`, `..` and zeros;
  flush; FAT entry; flush; entry in the parent; flush.
- **Delete a directory:** only when empty; as for a file.
- **Rename or move:** write the new entry; flush; delete the old entry; flush.
  A crash in between leaves two names for one chain, which `chkdsk` fixes.
  This window is accepted in the first version (Windows has the same one).

### 6.6 Dirty flag and unmount
- The volume is marked dirty at a read-write mount and clean at unmount, in
  both places FAT implementations use: FAT entry 1 bit 27 (`#x08000000`,
  "clean shutdown", 1 = clean) and bit 0 of the boot sector's byte `#x41`
  (1 = dirty). Entry 1 bit 26 ("no disk errors") is cleared if DJOS sees an I/O
  error.
- **Unmount:** flush the cache, write the FSInfo next-free hint, mark the
  volume clean, flush. `quit`, `(shutdown)` and `(reboot)` unmount first; a
  failed unmount is reported and the power-off goes ahead.

### 6.7 Timestamps
- Times come from UEFI `GetTime` (HAL.md 4.4), through the runtime-services
  pointer the kernel already keeps for `ResetSystem`.
- FAT times are local time by convention. QEMU is started with
  `-rtc base=localtime` (3.2). On Hyper-V, the guest clock's time zone is
  confirmed in step 3 (section 14).
- Creation date and time are set when a file is created, write date and time
  on every content change. The access date is never written, so reading
  causes no writes.

### 6.8 Limits of the first version
Whole files only, read into memory and at most 16 MiB; no seek, append or
streams; attributes cannot be set; one thread, so no locking.

---

## 7. Lisp Interface (first version)

Functions of the compiled subset in `COMMON-LISP-USER`, like `room` and `gc`,
and listed by `(help)`. A path is a string or a pathname (7.1). Paths use `/`
or `\`, are relative to the root of the data volume, and `""` or `"/"` is the
root. Errors print
`DJOS: file error: <reason> <path>` and return NIL; the REPL's trap recovery
remains for bugs.

| Form | Effect and result |
|------|-------------------|
| `(disks)` | prints block devices, partitions, the mounted volume and whether it is read-only |
| `(dir)`, `(dir "src")` | prints size, modification time and name of each entry (directories with a trailing `/`); returns the count |
| `(directory "src/*.lisp")` | the truenames of the files and directories the pattern names (`#P"/src/a.lisp"`, directories `#P"/src/"`), with names as stored, in directory order; `*` matches any run of characters and `?` one, in any component, without regard to case; NIL when nothing matches |
| `(probe-file "src/a.lisp")`, `(truename ...)` | the truename, or NIL (`probe-file`) or an error (`truename`) when there is no such file or directory; a wild path is an error |
| `(read-file "a.txt")` | the file's content as a string |
| `(write-file "a.txt" string)` | creates or replaces the file; returns the bytes written |
| `(load "src/x.lisp")` | reads and evaluates each form in order; returns T; stops at the first error and prints its position |
| `(delete-file "a.txt")` | T |
| `(make-directory "src")`, `(delete-directory "src")` | T; the second only for an empty directory |
| `(rename-file "a.txt" "old/a.txt")` | T; also moves between directories |
| `(mount)`, `(unmount)` | mounts the data volume (done at boot), unmounts it (flushing everything) |

**Text:** files are UTF-8, as Windows editors write them; a leading byte-order
mark is skipped and CRLF reads as one newline. Writes use LF and UTF-8, so
Latin-1 characters 128-255 take two bytes. Characters beyond what DJOS strings
hold read as `?`.

When OS.md 11's streams arrive, `load`, `delete-file`, `rename-file`,
`directory`, `probe-file` and `truename` keep their CL meaning and the other
functions are retired. They and the pathname functions are also part of the
cold set (COLD.md 7.1).

### 7.1 Pathnames

`pathnames.lisp`: the CL pathname functions `pathnamep`, `pathname`,
`parse-namestring`, `namestring`, `file-namestring`, `directory-namestring`,
`pathname-host`, `-device`, `-directory`, `-name`, `-type`, `-version`,
`make-pathname` (`:directory :name :type :defaults`; `:host :device :version`
are accepted and ignored), `merge-pathnames` (the default defaults are the
root), `wild-pathname-p` and `pathname-match-p`. The reader reads
`#P"..."` and the printer prints pathnames that way; `equal` compares their
namestrings.

- **Syntax:** POSIX-like (RUNTIME.md): `/`-separated, `\` also accepted when
  parsing, a leading `/` for an absolute directory, the type after the last
  dot (a leading dot belongs to the name; `"a."` has the type `""`). Empty
  components (`//`) are dropped.
- **Wildcards:** a component `*` is `:wild`; any other component with `*` or
  `?` stays a string and matches as a pattern, without regard to case. A
  missing component of the wildcard in `pathname-match-p` matches anything.
- **Not yet:** host, device and version are always NIL (one volume, no
  logical pathnames, no versions); `.` and `..` are ordinary names (`:up` and
  `:back` are not produced, and FAT lookups do not follow them); `**`
  (`:wild-inferiors`) is an ordinary pattern matching one level;
  `parse-namestring` returns one value and takes no `start`/`end`/`junk-allowed`;
  there is no `*default-pathname-defaults*`, `enough-namestring`,
  `translate-pathname` or `user-homedir-pathname`.
- **Compiled callers:** compiled code has no `&key` and at most six
  parameters, so the compiled `make-pathname` takes up to three keyword pairs;
  the REPL's `make-pathname` is an interpreted `&rest` function over
  `make-pathname-from-list`, and takes any number.

---

## 8. VMBus

**Sources.** Hypercalls and the synthetic interrupt controller (SynIC) are
specified in Microsoft's public *Hypervisor Top Level Functional
Specification* (TLFS). VMBus itself has no public specification: its messages
and ring buffers are taken from the Linux (`drivers/hv`,
`include/linux/hyperv.h`) and FreeBSD (`sys/dev/hyperv`) drivers, which are
used as protocol references only; no code is copied. Every constant here is
checked against a real host in step 3 (section 11), and any correction is made
here and logged in DECISIONS.md.

### 8.1 Detection
- CPUID leaf 1, ECX bit 31 (hypervisor present).
- Leaf `#x40000000`: vendor `"Microsoft Hv"`; leaf `#x40000001` EAX = `"Hv#1"`.
- Leaf `#x40000003` EAX: bit 2 (SynIC MSRs) and bit 5 (hypercall MSRs)
  must be set.

Without all of these there is no VMBus (QEMU, real hardware). ACPI is not
needed: the ACPI VMBus device only describes MMIO ranges for pass-through
devices and the synthetic framebuffer, so AML stays out (HAL.md 4.3).

### 8.2 Hypercalls
- Write `HV_X64_MSR_GUEST_OS_ID` (`#x40000000`) first: non-zero, with bit 63
  (open-source OS) set and an OS type no other system uses; the value is
  fixed in `constants.lisp`.
- Allocate a page of DMA memory and write its physical address OR 1 to
  `HV_X64_MSR_HYPERCALL` (`#x40000001`). The hypervisor overlays the page with
  the calling code, so the page must be mapped executable.
- **Calling:** RCX = control (call code in bits 0-15, bit 16 = fast), RDX =
  input page address or first fast argument, R8 = output page address; the
  status is returned in the low 16 bits of RAX, 0 = success. The code follows
  the Microsoft x64 convention: it may clobber RAX, RCX, RDX and R8-R11 and
  preserves R12-R15, so the kernel registers survive.
- **Used:**
  - `HvPostMessage` (`#x005C`): input page = connection ID (u32), reserved
    (u32), message type (u32, 1), payload size (u32), payload (at most
    240 bytes). Retried with a bound on `HV_STATUS_INSUFFICIENT_BUFFERS`
    (`#x0013`).
  - `HvSignalEvent` (`#x005D`), fast: RDX = the channel's connection ID
    (flag number 0).
- One page-aligned input page, reused for every call (one CPU, polled).

### 8.3 SynIC
- `SIMP` (`#x40000083`) and `SIEFP` (`#x40000082`): one page each, physical
  address OR 1.
- `SINT2` (`#x40000092`), the VMBus message SINT: vector = a reserved IDT
  vector (OS.md 4.1) whose stub only returns; not masked; auto-EOI set.
  Interrupts stay disabled in the first version; the driver polls.
- `SCONTROL` (`#x40000080`) = 1, written last.
- **Messages** arrive in slot 2 of the SIMP page (256 bytes per slot): message
  type (u32, 0 = none), payload size (u8), flags (u8, bit 0 = more pending),
  reserved (u16), port/sender (u64), payload (240 bytes). After copying a
  message, the driver writes 0 to the message type, executes `mfence`, and if
  "more pending" was set writes 0 to `EOM` (`#x40000084`) so the hypervisor
  delivers the next message.
- **To confirm in step 3:** whether messages are delivered while the local
  APIC is software-disabled (the console kernel never enables it). If not,
  the APIC is enabled with every LVT entry masked.

### 8.4 Connecting
Channel messages start with a message type (u32) and padding (u32). Types:
1 `OFFERCHANNEL`, 2 `RESCIND_CHANNELOFFER`, 3 `REQUESTOFFERS`,
4 `ALLOFFERS_DELIVERED`, 5 `OPENCHANNEL`, 6 `OPENCHANNEL_RESULT`,
7 `CLOSECHANNEL`, 8 `GPADL_HEADER`, 9 `GPADL_BODY`, 10 `GPADL_CREATED`,
11 `GPADL_TEARDOWN`, 12 `GPADL_TORNDOWN`, 14 `INITIATE_CONTACT`,
15 `VERSION_RESPONSE`, 16 `UNLOAD`, 17 `UNLOAD_RESPONSE`.

1. **INITIATE_CONTACT**, posted to connection ID 4, for versions 5.3, 5.2, 5.1
   and 5.0 in turn (version = major << 16 | minor): target virtual processor 0,
   message SINT 2 (the version-5 form of the field that older versions use for
   an interrupt page), and the addresses of two zeroed monitor pages (unused by
   DJOS, but part of the message).
2. **VERSION_RESPONSE:** a non-zero `version_supported` means connected; the
   response carries the connection ID for all later messages. If every version
   is refused, or nothing answers within the bound, DJOS posts `UNLOAD`, waits
   for `UNLOAD_RESPONSE` and tries once more (this covers a connection left
   open by the firmware or a previous kernel); then it reports
   `DJOS: VMBus: no connection` and continues without Hyper-V disks.
3. **REQUESTOFFERS**, then `OFFERCHANNEL` messages until
   `ALLOFFERS_DELIVERED`. Each offer gives the interface type GUID, instance
   GUID, child relid, connection ID (the signal target) and sub-channel index.
   The first version keeps the offers with the SCSI GUID (9.1) and sub-channel
   index 0 and ignores the rest (keyboard, mouse, network, video, time
   synchronization, heartbeat, shutdown, data exchange).
4. **RESCIND_CHANNELOFFER** for an open channel fails its pending request with
   `:removed` (DRIVERS.md 2.5).

### 8.5 GPADL
A GPADL (guest physical address descriptor list) names guest pages for the
host.

- **GPADL_HEADER:** child relid, GPADL handle (chosen by DJOS from a counter),
  range-buffer length, range count 1, then the range: byte count, byte offset
  0, and as many page frame numbers as fit in the 240-byte payload;
  **GPADL_BODY** messages (message number, handle, page frame numbers) carry
  the rest.
- Then wait for **GPADL_CREATED** for that handle with status 0.
- Pages are physical page frame numbers of DMA memory (10.1).

### 8.6 Opening a channel
- One GPADL covers both rings: the outbound ring (guest to host) first, then
  the inbound ring. Each ring is one header page followed by data pages;
  StorVSC uses 16 data pages (64 KiB) per ring, 34 pages in all.
- **OPENCHANNEL:** child relid, open ID (= relid), ring GPADL handle, target
  virtual processor 0, page offset of the inbound ring (17), user data zeros.
- Wait for **OPENCHANNEL_RESULT** with status 0.
- Channels are never closed in the first version: power-off and reboot end
  the connection (8.9).

### 8.7 Ring buffers and packets
- **Ring header page:** write index (u32, offset 0), read index (u32, 4),
  interrupt mask (u32, 8), pending send size (u32, 12), feature bits (u32,
  offset 64; bit 0 = pending-send-size supported). Data starts at the next
  page. Indices are byte offsets into the data area; the writer always leaves
  8 bytes free, so a full ring never looks empty.
- **Packet:** type (u16), data offset (u16, in 8-byte units, = the
  descriptor's length), total length (u16, in 8-byte units, without the
  trailer), flags (u16, bit 0 = completion requested), transaction ID (u64);
  the payload, padded to 8 bytes; then a u64 trailer holding the old write
  index shifted left 32 bits (written by the sender, ignored by the reader).
- **Types:** 6 in-band data; 9 data using GPA direct (after the descriptor:
  reserved u32, range count u32, then each range as byte count u32, byte offset
  u32 and page frame numbers u64, before the payload); 11 completion.
- **Write:** check free space; copy the packet, wrapping at the end of the
  data area; compiler barrier; publish the new write index; signal (8.8).
- **Read:** while read index ≠ write index, copy the descriptor and payload
  (wrapping), handle them, and advance the read index past packet and trailer.

### 8.8 Signalling and polling
- DJOS sets the interrupt mask to 1 in the inbound ring's header, so the host
  need not interrupt it, and polls the inbound write index.
- After writing a packet, DJOS signals the host (`HvSignalEvent` with the
  channel's connection ID) if the outbound ring was empty before the write
  (the old write index equals the read index, read after an `mfence`) and the
  host's interrupt mask in the outbound header is 0.
- After reading, if the host has set a pending send size and the free space is
  now at least that size, DJOS signals the host.
- The event-flags page (`SIEFP`) is not read in the first version.

### 8.9 Shutdown and reboot
Power-off and reboot (UEFI `ResetSystem`) end the VM's VMBus connection, so no
`UNLOAD` is sent. Before either, the data volume is unmounted (6.6), which waits
for every StorVSC request to complete, including the cache flush.

---

## 9. StorVSC (Hyper-V Synthetic SCSI)

### 9.1 Device
The offer with interface type `ba6163d9-04a1-4d29-b605-72e2ffb1dc7f`, the
synthetic SCSI controller, which is the only disk controller of a generation 2
VM. One channel per controller; sub-channels (multiple queues) are not
requested. Generation 1's IDE accelerator offer is ignored (DJOS boots only
with UEFI, so generation 1 is not supported).

### 9.2 The vstor protocol
Every message is a `vstor_packet`: operation (u32), flags (u32, bit 0 =
request completion), status (u32), then a body that depends on the operation
(a SCSI request, the channel properties or a protocol version). Requests are
sent in-band (type 6) with completion requested and the request tag as
transaction ID. Replies are completion packets (type 11) whose `vstor_packet`
has operation `COMPLETE_IO` and status 0 on success.

Operations: 1 `COMPLETE_IO`, 2 `REMOVE_DEVICE`, 3 `EXECUTE_SRB`, 4 `RESET_LUN`,
5 `RESET_ADAPTER`, 6 `RESET_BUS`, 7 `BEGIN_INITIALIZATION`,
8 `END_INITIALIZATION`, 9 `QUERY_PROTOCOL_VERSION`, 10 `QUERY_PROPERTIES`,
11 `ENUMERATE_BUS`.

**Initialization:** `BEGIN_INITIALIZATION`; `QUERY_PROTOCOL_VERSION` with
`#x0602` (Windows 10), then `#x0600`, then `#x0501` (Windows 8), and the first
version accepted is used. Older versions are refused, so the Windows 8 request
layout is always used. Then `QUERY_PROPERTIES` (maximum transfer size and
channel count, recorded); then `END_INITIALIZATION`.

**Unsolicited packets from the host:** `ENUMERATE_BUS` (the LUNs are rescanned
at the next `(disks)` or `(mount)`) and `REMOVE_DEVICE` (outstanding requests
fail with `:removed`).

### 9.3 SCSI requests
- **EXECUTE_SRB** body (`vmscsi_request`, Windows 8 layout): length, SRB
  status, SCSI status, port, path ID, target ID, LUN, CDB length, sense-info
  length (20), data direction (0 write, 1 read, 2 none), data transfer length,
  a 16-byte CDB that shares space with the sense data of the reply, and the
  Windows 8 extension (SRB flags with data-in or data-out set to match the
  direction, timeout, queue tag and action).
- A request with data is a GPA-direct packet (type 9) whose single range lists
  the page frame numbers of its DMA buffer; one without data is in-band.
- At most 64 KiB (16 pages, one range) per request, less if
  `QUERY_PROPERTIES` says so; the block layer splits larger transfers.
- **Commands:** TEST UNIT READY (`#x00`), INQUIRY (`#x12`; peripheral type 0 =
  disk), REPORT LUNS (`#xA0`), READ CAPACITY (16) (`#x9E`/`#x10`; last LBA
  and logical block length, 512 or 4096), READ (16) (`#x88`), WRITE (16)
  (`#x8A`), SYNCHRONIZE CACHE (10) (`#x35`) for `FLUSH`.
- **Completion:** SRB status `#x01` is success. CHECK CONDITION with sense key
  6 (UNIT ATTENTION), normal right after attach, is retried once; anything else
  gives `:device-error` with SRB status, SCSI status, sense key, ASC and ASCQ.
- **Discovery:** REPORT LUNS on target 0, then for each LUN INQUIRY, TEST UNIT
  READY and READ CAPACITY; each disk becomes block device `sda`, `sdb`, ... in
  LUN order. The OS disk is one of them; the data disk is found by its GPT
  (2.3), not by its controller location.
- **Polling:** one request in flight; write the packet, signal, poll the
  inbound ring with the bounded wait of section 5. A completion with an
  unknown transaction ID is dropped with a message.

---

## 10. Kernel Primitives

The console kernel (DECISIONS.md 5) used port I/O only internally. Steps 1-3
add primitives to the compiled subset, each added in the places the project's
conventions list and with a kernel test. They are lower level than their
HAL.md 5.2 and 8 counterparts, which will wrap them once the HAL exists.

### 10.1 As implemented
The primitives are open-coded by the compiler (`*raw-primitives*` in
`compiler.lisp`); every argument is a fixnum, checked and untagged, and a
result is a fixnum or NIL. Addresses are physical, which the identity map below
4 GiB and `map-mmio` above it make usable as addresses.

| Primitive | Meaning |
|-----------|---------|
| `(inb port)`, `(inw port)`, `(inl port)`; `(outb! port v)`, `(outw! port v)`, `(outl! port v)` | port I/O; PCI configuration space through `#xCF8`/`#xCFC` is Lisp on top |
| `(mem-ref8 a)` ... `(mem-ref64 a)`; `(mem-set8! a v)` ... `(mem-set64! a v)` | memory and MMIO, with exactly the access width named |
| `(mem-copy! to from n)`, `(mem-fill! a byte n)`, `(mfence)` | bulk copies (`rep movsb`, `rep stosb`) and the barrier |
| `(string-to-mem! s start a n)`, `(mem-to-string! a s start n)` | Latin-1 bytes between a string and memory, bounds-checked |
| `(dma-allocate n)` | a zeroed, page-aligned block of the 4 MiB DMA pool, or 0 |
| `(map-mmio base length)` | maps the window uncached (PCD and PWT, 2 MiB pages) and returns `base` |
| `(cpuid-reg leaf subleaf k)` | register K (0 EAX, 1 EBX, 2 ECX, 3 EDX) of CPUID |
| `(rdmsr-lo msr)`, `(rdmsr-hi msr)`, `(wrmsr! msr high low)` | MSRs as 32-bit halves |
| `(hypercall page control input output)`, `(hypercall-fast page control argument)` | Hyper-V hypercalls through the hypercall page; the 16-bit status |
| `(get-time a)` | UEFI `GetTime` into a 16-byte `EFI_TIME` at `a` |
| `(abort-to-guard)` | unwinds to the REPL's guard without a message (used by file errors) |

`kernel-test.lisp` (`driver-primitives`) tests them in QEMU. Values are
fixnums (62 bits of magnitude); a 64-bit register whose bit 63 matters is
handled as two 32-bit halves. Genesis disks reserve 640 MiB of contiguous
DMA space between static space and the nursery (D139). Small test kernels
can instead reserve a smaller pool in the boot heap (D118).
A resumed guard restores the stack but not argument registers, so
code after a `guard-set` must keep its state on the stack.

## 11. Steps

The pieces are built in this order. Each step ends with an entry in
DECISIONS.md section 5 (STRATEGY.md 10).

| Step | Builds | Runs on | Exit criterion |
|------|--------|---------|----------------|
| 1 | port, memory, MMIO and DMA primitives (10.1); block layer and GPT (4); virtio-blk (5); `(disks)`; data-disk writer (2.4); QEMU script changes (3.2) | QEMU | `(disks)` shows `vda` with partition `DJOS-DATA`; 10 000 random block writes and reads with checksums on a scratch disk, verified again on the host from the disk file; a flushed write is in the file |
| 2 | FAT32 read-write (6); Lisp interface (7); string and clock primitives (10.1) | QEMU | the tests of 12.1-12.3 pass, including the Windows round trip: files written on Windows read in DJOS, files written by DJOS read on Windows, and `chkdsk` finds no errors after a DJOS session |
| 3 | VMBus (8); StorVSC (9); CPU and hypercall primitives (10.1); Hyper-V script changes (3.2) | Hyper-V | the file tests of step 2 pass under Hyper-V through `run-hyperv.ps1` (12.4); the workflow of 3.3 works; data survives VM restarts; `(reboot)` reconnects VMBus |

**Relation to the milestones.** These steps run ahead of M5 and M6
(STRATEGY.md 3) on the polled console kernel. At M5 the drivers move to
interrupts (DRIVERS.md 2.6) without changing the block interface. M6's
read-only FAT32 for the boot volume is this FAT32 driver mounted read-only.

---

## 12. Testing

### 12.1 Host (suite `OS`, no VM)
- **Data-disk writer:** the disk read back through its on-disk structures
  only (GPT CRCs, partition type and name, boot sector, FSInfo, 4 KiB
  alignment of partition and data region, cluster count), as the ESP tests
  do; two builds are byte-equal.
- **FAT32 on the host:** the FAT layer uses only the block interface (4) and
  the memory primitives (10.1), so the same source also runs in SBCL against an
  in-memory block device, with host versions of the primitives. Tests: create,
  replace, delete, rename, move, make and delete directory; LFN entries and
  short-name generation including `~N` collisions; directory growth across
  clusters; a full volume gives an error and no damage.
- **Crash simulation:** for each operation and each N, drop every write after
  the N-th, then check the volume with a host checker: no entry points at a
  free cluster, no cross-linked chains except in the rename window and
  while part of a file is changed (6.5); lost
  clusters are allowed.
- **Golden bytes** (as in LAP.md 13) for VMBus messages, ring packets and
  `vstor_packet`s, and a host model of the host side of a ring (it consumes
  requests and writes completions) to test ring arithmetic and wraparound.

### 12.2 QEMU (suite `OS-QEMU`)
- virtio-blk on a scratch disk: random writes and reads with checksums,
  verified on the host.
- FAT32 over the serial console: `write-file`, `read-file`, `dir`, `load`,
  `rename-file`, `delete-file`, directories; the host then reads the volume
  with the reader in `disk-image.lisp`; files written on the host are read in
  DJOS.
- Dirty volume: QEMU is killed after a write; the next boot mounts read-only
  and says so.

### 12.3 Windows round trip (new suite `WINDOWS`, opt-in; needs the Hyper-V module and rights to mount)
1. `Mount-VHD`; write files from PowerShell: long names, mixed case, Latin-1
   and non-Latin-1 names, nested directories, an empty file, a 10 MiB file,
   CRLF text; `Dismount-VHD`.
2. Boot DJOS (QEMU in step 2, Hyper-V in step 3): list and read the files,
   checking content and sizes against values computed on Windows; write
   DJOS's own files; `quit`.
3. `Mount-VHD`; Windows reads DJOS's files (names, sizes, content,
   modification times within FAT's 2-second resolution); `chkdsk` in
   read-only mode reports no problems; `Dismount-VHD`.

### 12.4 Hyper-V (new suite `HYPERV`, opt-in)
- `run-hyperv.ps1` with redirected input, as in the run recorded in
  DECISIONS.md 5: the VMBus connection and offers are reported at boot;
  `(disks)` shows the data disk; the file session of 12.2; `(reboot)` and a new
  connection; after the VM is turned off without `quit`, the next boot mounts
  read-only and says so.

---

## 13. Constants

| Name | Value | Section |
|------|-------|---------|
| Basic-data partition type | `EBD0A0A2-B9E5-4433-87C0-68B6B72699C7` | 2.1 |
| Data partition name / volume label | `DJOS-DATA` / `DJOSDATA` | 2.1, 2.3 |
| Default data disk | `data/djos-data.vhdx`, 1 GiB, 4 KiB clusters | 2.1, 2.4 |
| Block cache | 256 x 4 KiB | 4 |
| DMA pool (first version) | 4 MiB, below 4 GiB | 10.1 |
| virtio-blk modern device ID | `#x1042` | 5 |
| Max request (virtio-blk, StorVSC) | 64 KiB | 5, 9.3 |
| `HV_X64_MSR_GUEST_OS_ID` / `HYPERCALL` | `#x40000000` / `#x40000001` | 8.2 |
| `SCONTROL` / `SIEFP` / `SIMP` / `EOM` | `#x40000080` / `#x40000082` / `#x40000083` / `#x40000084` | 8.3 |
| `SINT2` (VMBus message SINT) | `#x40000092` | 8.3 |
| `HvPostMessage` / `HvSignalEvent` | `#x005C` / `#x005D` (fast) | 8.2 |
| VMBus versions tried | 5.3, 5.2, 5.1, 5.0 | 8.4 |
| Connection ID for `INITIATE_CONTACT` | 4 | 8.4 |
| Ring size (StorVSC) | 1 + 16 pages per direction | 8.6 |
| Packet types | 6 in-band, 9 GPA direct, 11 completion | 8.7 |
| SCSI controller interface type | `ba6163d9-04a1-4d29-b605-72e2ffb1dc7f` | 9.1 |
| vstor versions tried | `#x0602`, `#x0600`, `#x0501` | 9.2 |

---

## 14. Open Issues

1. **Interrupts** wait for M5 (DRIVERS.md 2.6). Then VMBus uses SINT2's
   vector and the event-flags page, and virtio-blk uses MSI-X.
2. **Other VMBus devices** become natural next drivers once 8 exists: the
   synthetic keyboard (typing in the Hyper-V window), network, framebuffer,
   time synchronization, and shutdown (the Hyper-V "Shut Down" action).
3. **Larger files and streams:** exFAT for files of 4 GiB and more; streams
   instead of whole files once OS.md 11's pathnames exist.
4. **Concurrent access** stays unsupported. File sharing while both sides run
   would come with networking (OS.md 12).
5. **Confirmed in steps 2-3** (section 16): the VMBus and StorVSC constants,
   with one correction; SynIC messages arrive without DJOS touching the local
   APIC; the Hyper-V guest clock runs on local time. Still open: whether
   `Mount-VHD` works with only Hyper-V Administrators membership (it was run
   elevated).
6. The rename window of 6.5.
7. **Tests not yet written** (12): the host-side FAT32 tests and the crash
   simulation of 12.1, and the golden-byte tests of VMBus messages and ring
   packets. The FAT32 layer is tested in QEMU and against Windows instead, and
   VMBus against a real host (`test-hyperv.ps1`).

---

## 15. Cross-References

- OS.md 4.1, 10.2, 11, 12: vector map, driver model, storage, networking.
- DRIVERS.md 2.5, 2.6, 9.1, 9.2, 14: outcomes, interrupt discipline, virtio,
  block-layer glue.
- HAL.md 4.3, 4.4, 5.2, 7, 8.2, 8.6, 8.7: ACPI, firmware services,
  intrinsics, time, MMIO, ports, PCI.
- STRATEGY.md 3, 10: milestones, documentation discipline.
- LAP.md 13: golden-byte tests.
- DECISIONS.md D36: the decision and its alternatives.

---

## 16. Implementation Notes

Steps 1-3 were built on 2026-12-02 (DECISIONS.md 5). The code is
`storage.lisp` (block layer, cache, GPT, virtio-blk, FAT32, the Lisp
interface), `vmbus.lisp` (VMBus and StorVSC), `data-disk.lisp` (the host-side
writer) and the primitives of 10.1; the tests are in `data-disk-test.lisp`,
`kernel-test.lisp` and `test-hyperv.ps1`. Where the build departs from the
sections above, this section is what the code does.

### 16.1 Simplifications
- **Vectors, not structures:** the compiled subset has no `defstruct`, so
  devices, partitions, volumes, offers and channels are vectors with
  documented slots, and all storage state hangs off one vector in static root
  slot 9.
- **Status codes, not continuations** (4): a device's read, write and flush
  return 0 or a non-zero status. File errors print `DJOS: <reason> <path>` and
  unwind to the REPL prompt (`abort-to-guard`), so a failed command has no
  value rather than NIL (7). An error during boot stops the storage setup,
  which has its own guard, and the session goes on.
- **Everything goes through the cache** (4, 6.5): there is no direct I/O for
  file data. The FAT layer works in bytes through 4 KiB cache blocks, so
  partitions need not be 4 KiB aligned. Evicting a dirty block flushes the
  whole cache, and every step of 6.5 ends with `cache-flush`, so the write
  ordering holds. Devices split transfers at their maximum (64 KiB).
- **PCI** (5): every bus 0-255 is scanned instead of following bridges.
  `BLK_SIZE` is not negotiated; 512-byte sectors are assumed, and StorVSC
  skips disks with other sector sizes.
- **StorVSC discovery** (9.3): INQUIRY on LUNs 0-15 of target 0 instead of
  REPORT LUNS, then READ CAPACITY (16). A signal is sent after every packet,
  which the host tolerates.
- **Errors on write** (6.6): a failed write leaves the volume dirty at
  unmount instead of clearing FAT entry 1 bit 26.
- **`rename-file`** moves files between directories but renames directories
  only within their parent (moving one would need its `..` entry rewritten).
- **`load`** stops at the first error with the REPL's message, without the
  position.
- **Limits:** files up to 16 MiB; clusters up to 32 KiB; names are Latin-1 in
  DJOS (other characters read as `?`); the serial console passes only ASCII
  input, so non-ASCII text reaches DJOS only through files.

### 16.2 QEMU details
- Without a variable store OVMF keeps its variables in a file `NvVars` on the
  FAT volumes it finds: with the boot disk on AHCI, on the data volume too.
  `run-qemu.ps1` and `run-qemu.sh` therefore attach the boot disk as the
  first virtio disk (D238); only that one gets the file. With `-FirmwareVars`
  or `OVMF_VARS` OVMF has a writable store instead, `<data disk>-ovmf-vars.fd`
  beside the data disk, which takes about 0.3 s longer at each start.
- QEMU writes VHDX files itself, so one `data/djos-data.vhdx` serves QEMU,
  Hyper-V and Windows.

### 16.3 Confirmed against Hyper-V (Windows 11, generation 2 VM)
- Detection, the hypercall page, the SynIC and the message slot work as in
  8.1-8.3. Messages arrive in SIMP slot 2 with SINT2 unmasked (vector `#x30`,
  auto-EOI) while interrupts stay disabled and DJOS leaves the local APIC as
  the firmware left it; nothing more is needed for polling.
- The firmware leaves VMBus disconnected: the first `INITIATE_CONTACT`
  succeeds, and the host accepts version 5.3. After `(reboot)` DJOS connects
  again from scratch.
- **Correction:** in `OFFERCHANNEL`, `connection_id` is at offset 192 of the
  message, after a 16-bit field at 190 (bit 0 = dedicated interrupt). Read at
  190, signals went to a wrong connection and the SCSI channel never
  answered. Channel connection IDs are `#x2000` plus the relid.
- The host offers 13 channels; the SCSI controller's GUID is as in 9.1. The
  GPADL, open-channel, ring and packet layouts of 8.5-8.7 and the vstor and
  `vmscsi_request` layouts of 9.2-9.3 work as written, with protocol
  `#x0602`.
- The OS disk is LUN 0 and the data disk LUN 1 of target 0 (`sda`, `sdb`).
- The guest clock runs on local time (6.7): files written by DJOS show the
  same times on Windows as files written there.
- `Mount-VHD` and `chkdsk` were run elevated. `chkdsk` found no problems
  after DJOS sessions. After the VM was turned off without `quit`, the next
  boot mounted the volume read-only, Windows reported it dirty, and
  `chkdsk /f` found nothing to fix.
