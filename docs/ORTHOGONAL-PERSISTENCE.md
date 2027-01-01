# Orthogonal persistence in DJOS

**Design:** Joseph Roger Marshall & V. **Target:** x86-64 UEFI, Hyper-V,
500 GiB fixed VHDX or NVMe. **Status:** experimental arena pager and listener checkpoints
([D138](decisions/storage-and-images.md#d138-orthogonal-arena-pager)).

The goal is to make RAM a cache for the running Lisp system. A checkpoint
should preserve the computation, not just its inputs. For example, a thread
inside a lexical binding should continue after the checkpoint call with that
binding intact, even after a power cycle.

**`(checkpoint!)` saves the current listener evaluation.** The next cold
boot can return from that call. `(store-checkpoint!)` saves only store
pages and metadata. Neither captures other threads or device state. For a
whole running VM use Hyper-V saved state. The [D137 segment store](SINGLE-LEVEL-STORE.md)
is a separate disk format.

## Trying the pager

Use an elevated PowerShell with Hyper-V, SBCL and QEMU's `qemu-io.exe`.
The formatter creates a **new** fixed VHDX and refuses an existing path.
The optional size is in MiB; omitting it reserves 500 GiB. `dynamic` after
the size makes a VHDX that grows as it is used. Mapped pages
start above the two 4 GiB checkpoint banks (D168), so a disk needs more than
8.75 GiB; 16 GiB is a practical minimum. Use a separate
disk, not the existing `E:\djos-store.vhdx` if it contains named segments.

```powershell
sbcl --script .\tools\format-sls.lisp E:\djos-arena.vhdx 16384
.\run-hyperv.ps1 -Build -NoDataDisk -StoreDisk E:\djos-arena.vhdx
```

`-NoDataDisk` prevents a saved `/data/djos.core` from supplying an older
runtime. The boot disk occupies SCSI 0:0 and the store 0:1. If attached
as well, the data disk occupies 0:2. Only one VM may own the store.

The listener prints hexadecimal bounds, for example with a 16 GiB store:

```text
DJOS: SLS: Hyper-V SCSI 13, LUN 1, 8240000000 to 840FFF8000 (exclusive)
```

On a disposable disk **only if the printed range includes this address**,
write the last byte, discard the resident frames and read it back:

```lisp
(djos-system::%mem-set8 #x840fff7fff 185)
(store-checkpoint!)                      ; => 1 on the first commit
(store-generation)                       ; => 1
(sync-store! :evict t)
(djos-system::%mem-ref8 #x840fff7fff) ; => 185
(quit)
```

Boot again with the same command without `-Build`. Check the bounds again
before repeating the read. These are raw memory primitives, not checked
accessors. An address outside the interval may be live kernel memory.
Automatic mounts occupy a separate slot and do not shrink as guest RAM grows.

## Cold boot, checkpoint and resume

1. **Cold boot.** Use the command above with a newly formatted arena disk.
   Keep the VM memory size and disk attachments the same on subsequent
   boots. Attach only one arena disk, and only one you trust: a checkpoint
   contains executable code. An embedded image or `\djos.core` takes
   precedence over the arena.
2. **Checkpoint.** At the listener, evaluate:

   ```lisp
   (let ((x (list 73)) (*print-base* 16))
     (if (checkpoint!)
         (format t "Resumed: ~D~%" (+ (car x) *print-base*))
         (write-line "Saved")))
   ```

   Wait for `Saved` before powering off or entering `(quit)`. The call
   returns `NIL` on the original run. Quitting syncs pages but does not
   replace the saved evaluation.
3. **Boot the latest checkpoint.** Start a new VM session normally:

   ```powershell
   .\run-hyperv.ps1 -NoDataDisk -StoreDisk E:\djos-arena.vhdx
   ```

   The firmware and kernel run again. After device startup, `checkpoint!`
   returns `T` in the saved evaluation, which prints `Resumed: 89`. Do not
   use `-Resume` for this. Each cold boot repeats the saved continuation
   until another `(checkpoint!)` replaces it or `(discard-checkpoint!)`
   clears the resume record. Discarding does not erase the image bytes or
   the arena pages. To bypass recovery without modifying the disk, detach it.

The Hyper-V serial console reports `Boot to checkpoint restore: 9.704 s`
(example). Timing starts immediately before `Start-VM` and ends when the
host receives `DJOS: checkpoint restored` from the restored Lisp stack,
before the saved expression continues. This includes firmware and device
startup, not building or copying the disk. Older checkpoints carry their
own runtime without that message. For those, `Boot to restored REPL`
measures through the first prompt, including any intervening Lisp work.

Just before the first prompt of a boot the listener prints the time since
entry to the running EFI kernel, for example `DJOS: 8.034 s from boot to the
first prompt`. This includes your `.djosrc` and, after a checkpoint restore,
the rest of the saved evaluation.

At the REPL, run **`(boot-timings)`** after a fresh boot, a saved-image
boot, or a checkpoint restore. Each row gives the time spent since the
previous row and the cumulative time since entry to the running EFI
kernel, in microseconds (raw TSC cycles if calibration was unavailable).
The kernel records timestamps in memory, outside the restored heap.
Printing the report later does not count towards boot time. Skipped
stages are omitted. VM startup and firmware before EFI entry are excluded;
if an image starts its own kernel, timing starts again at that entry.
Older checkpoints run their own code: use a fresh boot and save a new
checkpoint to get this command.

| Stages | What they measure |
| --- | --- |
| `FIND-FILE-IMAGE`, `FIND-CHECKPOINT`, `READ-CHECKPOINT`, `STAGE-INITRD` | File-image search, store discovery, the actual checkpoint read, and EFI bundle staging, which a restore skips |
| `CHECK-CHECKPOINT` | Before the read: noting that the bank is resumed unchecked, or checking it when the last boot neither got to it nor ended properly (D238) |
| `CHECK-IMAGE-FRAMES` | Whether the image can boot under this kernel; the CRC-32s of an image from a file too |
| `BUNDLE-CRC`, `CHECK-BUNDLE`, `INITRD-MODULES` | Computing the bundle checksum, verifying it and loading initial modules on the cold path |
| `FIND-BOOT-VOLUME`, `VOLUME-MODULES` | Locating the FAT volume, then reading, checking, linking and running the remaining warm modules |
| `RELINK-UNITS`, `INSTALL-HEAP`, `RESET-BOOT-STATE` | Mapping the saved code and heap, or relinking the one and copying and relocating the other, resetting machine state and running init hooks |
| `LISTENER-START` through `LISTENER-READY`, `RESTORE-STACK` | Device setup, mounts and Quicklisp, then transfer to the saved evaluation if present |

This is a [Lisp image](SAVE-RESTORE.md) plus one listener stack, not a
snapshot of RAM. Use it at a quiet point in ordinary Lisp code, outside
locks, cleanup handlers and foreign calls. Do not depend on open devices,
other threads, raw stack pointers or nonlocal exits captured by closures.
Other threads end with the boot: a mutex one of them held can be taken again,
and a TCP connection from before reports that it was lost (D205).
Side effects after the checkpoint can run again. Page commits and listener
image publication are separate: the recovered pages can be newer than the
saved computation. A power failure does not capture intervening work.

On Hyper-V, a forced VM power-off **after** `checkpoint!` returned and
during a later `sleep` recovered the checkpoint, not the sleep. This
checks cold recovery from the fixed VHDX, not a failure during publication
or a physical host power loss.

The writer runs the save hooks, snapshots the heap and code, writes the
inactive 4 GiB bank (disk offset 320 MiB or 4416 MiB, D168), then flushes
before publishing and flushing sector 8. This sector contains `DJOSRSM2`,
the u32 bank index at offset 8, the u32 CRC-32 of the original image at 16,
the u32 codec at 24 (2, the image as it is; 1, LZ, before D238), the u64 original byte length at 32, the u64
stored length at 40, and the CRC-32 of the first 508 bytes at offset
508. These banks lie above the redo log and below the first possible
mapped page (window address 9 GiB, disk offset 8960 MiB plus the 32 KiB
superblock). `(checkpoint-banks)` reports the geometry and the published
bank. A torn descriptor
or invalid image CRC skips recovery rather than selecting an older bank.
The checksums detect damage, not forgery.

`checkpoint!` writes the image as it is (D238), at most 4 GiB. On the
next boot EFI reads it to where it stays, and its heap and code are mapped
there, so the prompt does not wait for anybody to look at all of it. The
bank is checked in the background right after the prompt, from the disk. If
it is damaged, the checkpoint is discarded and the machine restarts without
it. Until that check has ended, sector 9 says that nobody has checked the
bank, and a boot that finds the note there checks the bank before it
resumes. That happens only when the boot before crashed or was cut off in its first seconds:
ending the system properly clears the note. With other memory than at the
save, the heap is copied and relocated, which also takes longer.

Checkpoints that an older system compressed with LZ (D149) are still
restored, by the kernel in them, as slowly as before. Save a new one.

EFI
stages up to 512 MiB of an image below 4 GiB when it can, and more above 4 GiB
when there is room (D204), always under the 512 GiB identity map, and reads the bank in 64 MiB requests. If either limit is
exceeded, the last published checkpoint remains active.

Disks formatted before D168 (revision `V1`, 192 MiB banks) keep mapped
pages where bank A now lies: `mount-sls` refuses them and EFI ignores
their checkpoints. Copy anything needed off such a disk and format a new
one. Use a D168 or newer boot disk to restore these checkpoints.

## Continuing a running computation on Hyper-V

From a second PowerShell, or after detaching the serial terminal with
Ctrl+], save the running VM. Resume it on the same host:

```powershell
.\run-hyperv.ps1 -Suspend
.\run-hyperv.ps1 -Resume
```

Use the same `-Name` for both if the VM has a nondefault name. Do not
pass boot options, replace the disks, or attach them elsewhere. Hyper-V
saves RAM, CPU and virtual device state in **host-managed saved state**,
not in the arena VHDX. Resume does not run the boot loader or recreate
the listener. A normal launch refuses to overwrite a saved VM. `-Remove`
discards it. A saved state is consumed on resume, not a recovery point
for later power failures. Checkpoint the arena separately for cold recovery.

## Address translation and the anchor

The disk uses 512-byte logical sectors. The first 32 KiB occupy **LBAs 0-63**,
not 0-7. Let `a` be the address within its 512 GiB PML4 slot (subtract
`#x8000000000` for automatic mounts). The first sector of its 4 KiB page is
`64 + 8 * floor((a - #x10000000) / 4096)`. Capacity includes the anchor.
For a 500 GiB disk the payload has 131,071,992 pages. The last page ends
at LBA 1,048,575,999 inclusive.

`constants.lisp` defines these little-endian fields. Sector 0 is the
primary anchor and sector 32 is the alternate. Generation zero is the
formatter's initial state, without a digest or alternate. Unused bytes
must be zero. The proposed 18-byte signature cannot fit before
the generation at offset 16, so the two revision bytes follow the hash.

| Byte offset | Field |
|---|---|
| `00` | 16 ASCII bytes `DJOS-ORTHOGONAL-` |
| `10` | u64 checkpoint generation |
| `18` | u64 payload page count |
| `20`, `28` | reserved u64 saved stack pointer and CR3 |
| `30`, `38` | reserved u64 static and immobile roots |
| `40` | reserved u64 card epoch |
| `48` | u64 redo-log LBA, zero for a clean anchor |
| `50` | 32-byte SHA-256 of this sector with the digest field zeroed |
| `70` | ASCII `V2` (D168; `V1` disks are refused) |
| `78` | u64 redo record count |

The formatter uses `New-VHD -Fixed` because a fixed-format container can
still be an NTFS sparse file, which Hyper-V refuses. It writes the anchor
through the virtual disk, not over the VHDX metadata.

## Faults and write-back

The boot kernel already maps physical memory, firmware, the framebuffer
and stacks in PML4 slot 0. Static space is **below** `+arena-base+`. Replacing
all these mappings with non-present entries would also remove memory the
pager needs to run. Automatic discovery uses slot 1 (D143). An explicit
`(mount-sls device start end limit)` selects a narrower interval when
automatic discovery cannot choose a disk. It checks the original slot-zero
interval against the PDPT under the kernel lock. Start is GiB-aligned and at
least 9 GiB (`+sls-page-start+`, above the checkpoint banks), end is
page-aligned and exclusive; limit defaults to 1024 resident pages.

1. Vector 14 in `kernel-tables.lisp` uses `region-fault-check` in
   `kernel-cpu.lisp`. Only the published interval joins the existing D73
   dispatch. Stack guards, ring-3 exceptions and kernel faults retain their
   normal handling.
2. `handle-sls-page-fault` in `clc-runtime/store.lisp` handles supervisor
   data accesses. It creates a non-present leaf lazily, with bit 9 set and
   the first LBA shifted left 12. It checks that coordinate against the
   address before reading eight sectors through the block driver.
3. The pager fills a hidden frame before making it readable. A write fault
   marks it dirty and permits writes. The interrupted instruction retries.
4. FIFO eviction revokes writes across CPUs, stages dirty data in the redo
   log, drops the frame and reinstalls the LBA. Reads in the current epoch
   use staged data when available, not the older home copy.

## Atomic page checkpoints

On an arena disk `store-checkpoint!` and `sync-store!` commit changed pages.
An unchanged epoch does not advance. A clean quit also syncs. D137's
named-segment disk uses its own protocol, not this journal. If both disks
are present, sync covers both but the commits are independent and
`store-generation` reports D137's generation.

The low disk range corresponding to occupied boot mappings holds the redo
log at sector 64. Each first write reserves one of 65,536 records (256 MiB
of changed pages); sync before exceeding this bound. Each record has a
metadata sector (home LBA, generation, index and CRC-32 of the record with
its checksum zeroed) and eight data sectors.

1. Under the pager mutex, revoke write permissions and stage remaining
   dirty frames. Further writes fault and wait. Flush the log.
2. Write and flush the alternate anchor with the new generation and count.
   Before publication a reset loses staged changes, not the old home pages.
3. Replay records to their home LBAs, flush, then write and flush the clean
   primary and finally the clean alternate. Only then reuse log space.
4. Mount validates the anchors and finishes interrupted replay before
   publishing mappings. A damaged committed record stops recovery. After
   an I/O error during publication, reboot before attempting another commit.

This assumes the device honors flushes. The journal provides recovery,
not a history of older snapshots or atomicity for arbitrary Lisp code.

## Remaining requirements for a whole-machine checkpoint

The proposed system must move the physical map away from the persistent
arena and keep the fault path, page tables, emergency stacks and block I/O
buffers resident. It must then cover static, immobile and dynamic space,
thread blocks and stacks without making the pager depend on faulting pages.

GC cards alone miss stack writes, raw byte stores and DMA. A checkpoint
needs independent dirty tracking across GC cycles. Stop mutators at safe
points, drain I/O, capture every thread's continuation and save CPU extended
state (`FXSAVE64` alone omits upper AVX lanes). Keep the previous generation's
pages intact with copy-on-write or a recoverable log, flush, then publish
and flush an alternate checksummed anchor. Two headers alone cannot undo
in-place writes. A power cut can recover only a committed epoch.

Cold recovery must validate the selected epoch, rebuild physical translations
and reinitialize devices before restoring continuations. Saved CR3 values,
DMA addresses and outstanding hardware requests cannot simply be reused on
another boot. The acceptance test is a power cycle during a multi-threaded
computation, with recovery of the last complete epoch even when interrupted
between commit steps. The current page round-trip test does not prove that.
