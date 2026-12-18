# The Single-Level Store

DJOS has a small single-level store: named, persistent byte segments that live at
**fixed virtual addresses**, are read and written with ordinary memory accesses, and
are paged to a dedicated disk on demand. An address saved in one segment still
names the same byte in another after a cold boot, with no loading order and no
heap image. The decision record is
[D137](decisions/storage-and-images.md#d137-single-level-store); the implementation is
`clc-runtime/store.lisp`. The user-level walkthrough is
[GETTING-STARTED.md 4.7](GETTING-STARTED.md#47-persistent-segments-single-level-store).

## 1. What it is, and is not

| It is | It is not |
|---|---|
| Byte-addressed persistent storage with stable addresses | A persistent Lisp heap: store memory holds bytes and store addresses, **never Lisp heap pointers**; the GC does not scan or move it |
| Demand-paged: pages are read on first access | An access-control boundary (all Lisp runs in ring 0, D24) |
| Shared by all Lisp threads through one mapping | Crash-atomic: a multi-page update is not a transaction |
| One store per mounted address space | Resizable or deletable: segments are permanent |

Pointers are only meaningful relative to the disk they were written on; they are not
portable between stores.

## 2. Address space

D70's region window (PML4 slot 32, 512 GiB at `+region-base+`) is shared with ordinary
memory regions. While a store is mounted, it owns the **top 500 GiB**; ordinary regions
keep the lower 12 GiB.

```
virtual address = +store-start+ + logical disk byte offset
+store-start+   = +region-base+ + 12 GiB
```

`mount-store` refuses if ordinary regions have already allocated past that boundary
(`*region-next*`). While mounted, `*store-base*` (regions.lisp) records the base.
The disk must be a whole number of 4 KiB pages and fit inside the window.

## 3. Disk layout

```
sector 0            store header (describes the whole disk)
sectors 1..1023     append-only segment directory (up to 1023 segments)
sector 1024 ...     payload; extents separated by one inaccessible page
```

Every 512-byte directory record (little-endian):

| Offset | Size | Field |
|---|---|---|
| 0 | 8 | magic `DJOSSLS1` |
| 8 | 4 | the record's own sector number |
| 12 | 8 | address (header: the store base) |
| 20 | 8 | byte count (header: the disk's capacity) |
| 28 | 2 | UTF-8 name length (1-478) |
| 30 | n | name (header: `store`) |
| 508 | 4 | CRC-32 of bytes 0-507 |

Sector zero also carries the **checkpoint anchor** in its otherwise-zero bytes: root
address (u64 at 400), generation (u64 at 408) and flags (u32 at 416; bit 0 = open,
set while mounted). Disks made before the anchor have zeros there, which mean no root,
generation 0, closed.

Payload starts at `+store-start+` + 512 KiB. Extents are allocated monotonically,
page-aligned, with one **guard page** after each; nothing is ever deleted, resized or
reused. A new segment's record is written and flushed **before** its address is
returned. At mount, every record is validated before any address is published:
bad magic, sector number, length or CRC, a discontinuity in extents, a duplicate
name, or a non-zero byte after the first empty record (a hole) rejects the store.

## 4. Paging

A fault in the window (D73's resumable data faults) goes to `store-fault`, under the
single `*store-lock*` (which serializes faults, eviction, directory publication and
write-back, not the memory accesses themselves). Only an address inside a segment is
served; metadata and guard pages stay inaccessible.

1. **Page-in.** A hidden frame is mapped, filled from eight sectors, then protected
   read-only and exposed. The first read leaves the page `:clean`.
2. **First write.** The page is read-only, so a write faults again; the handler marks
   it `:dirty` and makes it writable. Dirty tracking is by protection, with no
   per-write cost afterwards.
3. **Write-back.** Before copying a dirty page, write permission is revoked with a
   synchronous TLB shootdown, so no CPU writes during the copy. A failed write stays
   dirty.
4. **Eviction.** Resident pages form a FIFO ring bounded by `limit` frames (default
   1024, i.e. 4 MiB; 2 to 65536). Bringing in a page retires the oldest one,
   writing it back if dirty. Only resident pages have any bookkeeping.

Mounting rebuilds all of this from the disk; no page tables are saved.

## 5. Interface

All names are imported into `COMMON-LISP-USER`.

| Function | Purpose |
|---|---|
| `(initialize-store! device)` | Stamp a **new, verified all-zero**, 512-byte-sector disk. Checks the directory area and last sector, not the payload. Fails if a store is mounted. Never run on a data disk |
| `(mount-store &optional device (limit 1024))` | Mount the given device, or discover the one disk carrying `DJOSSLS1`. The listener does this at start (`DJOS: store: DEVICE, N segments`). Errors if several stores are attached |
| `(segment-address name &optional size)` | Address of a segment. With `size` (positive multiple of 4096) it creates the segment if absent; an existing segment with a different size is an error. Names are case-sensitive; `>` is only a naming convention |
| `(store-segments)` | List `(name address bytes)` in allocation order |
| `(store-byte address)` / `(setf ...)` | Read or write one byte |
| `(store-pointer address)` / `(setf ...)` | Read or write an 8-byte-aligned slot; 0 is null. A stored value must be 0 or an address inside a segment |
| `(sync-store! &key evict)` | Write all dirty pages and flush earlier evictions; `:evict t` also drops every resident frame |
| `(store-root)` / `(setf store-root)` | A persistent root address (0 or inside a segment); durable at the next checkpoint |
| `(store-checkpoint!)` | `sync-store!`, then commit root and a new generation with one sector write; returns the generation |
| `(store-generation)` | Checkpoints committed on this disk |
| `(store-shutdown!)` | Checkpoint and clear the open flag; the listener's end calls it. Mount prints `not closed cleanly; generation N is the last checkpoint` if the flag was left set |

`sync-store!` is on `*save-hooks*`; `(quit)`, image save and a graceful Hyper-V
shutdown call it. Sync before `(reboot)` or stopping a VM: a forced reset can lose
writes. Other memory in the window (not via `store-byte`/`store-pointer`) can be
accessed with the raw primitives (`%mem-ref8`, `%word`, ...), which fault pages in
the same way.

Example, on a new store:

```lisp
(defparameter *root* (segment-address ">root" 4096))
(defparameter *scratch* (segment-address ">scratch" 8192))
(setf (store-pointer *root*) (+ *scratch* 4121))
(setf (store-byte (store-pointer *root*)) 93)
(sync-store! :evict t)
;; after a cold boot with the same disk:
(store-byte (store-pointer (segment-address ">root")))   ; => 93
```

### Choosing a checkpoint backend

`(checkpoint-system)` runs application save hooks, then dispatches by CPUID.
Quiescence is cooperative: hooks must finish outstanding work and pause writers.
This call does not suspend other Lisp threads.

* Hyper-V and QEMU TCG: DJOS emits `[DJOS-HAL] SNAPSHOT-REQUEST` on the
  console and returns `:requested`. A host controller must receive the serial
  record and take a VM snapshot including memory and disks. The return value
  is **not** confirmation. The standard launchers do not take a snapshot just
  because the line was printed. WHPX can also identify as Hyper-V.
* Bare metal, KVM or unknown: DJOS calls `sync-store!`, returning `:flushed`
  when a store was mounted, otherwise `nil`. This persists dirty pages, not
  the current Lisp evaluation.

For cold listener resumption use `(checkpoint!)` on an SLS arena. The image
writer streams 64 KiB chunks to the inactive bank, checksums only the valid
bytes, and flushes before switching the resume descriptor. FAT32 image saves
likewise fill a new cluster chain before publishing the file. Both use the
controller's existing DMA buffer and the collector's spare for changed pages,
not a generation-3 snapshot vector. If a major collection reclaims the spare
before the last heap read, the write fails without replacing the previous
checkpoint. Retry after reducing allocation pressure. See [SAVE-RESTORE 9.2](SAVE-RESTORE.md#92-what-is-in-an-image).

## 6. Attaching a disk

The store disk is a **dedicated** device, not the FAT32 data disk and not mounted on
Windows. Launchers take `-StoreDisk PATH.vhdx` (`run-qemu.ps1`, `run-hyperv.ps1`); no
launcher creates or formats it. One VM at a time.

## 7. Guarantees and limits

- A directory record is durable before its segment's address is handed out.
- Data reaches disk on eviction, `sync-store!`, quit or save; otherwise a crash loses
  recent writes, and a crash mid-sync may leave a mix of old and new pages.
- No transactions, journaling or checksums on payload pages.
- At most 1023 segments; space is never reclaimed.
- Pointer slots must be 8-byte aligned and may refer only to store addresses.
- Eviction is FIFO, not LRU; the resident set is bounded by `limit`.

## 8. Relation to the draft spec (SINGLE-LEVEL-STORE-ONE.md)

The draft proposes a 128 TiB window at PML4 slot 32+, LBA-encoded non-present PTEs, a
superblock with a root descriptor and generation, card-table dirty tracking, a two-phase
checkpoint log, and a non-moving persistent GC arena. What is implemented follows D137
instead, with these correspondences:

| Draft | Implemented |
|---|---|
| Demand paging in the `#PF` handler | D73 resumable faults, `store-fault` |
| Superblock, root, generation, flags | Sector 0 anchor, `store-root`, `store-generation`, open flag |
| Checkpoint commit | `store-checkpoint!`: flush, then one-sector anchor write (no redo log, so pages written after a checkpoint may survive a crash) |
| Card-table dirty tracking | Write-protection faults (the store holds bytes, not GC objects) |
| Persistent GC arena, Lisp roots | Not implemented; store memory is outside the heap |
| PTE-encoded LBAs, 128 TiB window, 32 KiB pages | Not implemented; 500 GiB window, 4 KiB pages, a directory instead |

## 9. Related documents

[SAVE-RESTORE.md](SAVE-RESTORE.md) (heap images, which the store is not),
[GC.md](GC.md) (the heap the store stays outside of),
[DATA-DISK.md](DATA-DISK.md) (the FAT32 disk, a different device),
[DECISIONS.md](DECISIONS.md) D70, D72, D73, D137.
