# LFS: The DJOS Log-Structured File System

DJOS's own file system (OS.md 11): log-structured and copy-on-write, with a single-writer
superblock and checksummed extents. FAT32 stays for the boot volume and for the data disk shared
with Windows (DATA-DISK.md). This document is the on-disk format and the commit protocol; DECISIONS.md
D55 records why it is shaped this way.

The implementation is `clc-runtime/lfs.lisp`, portable Common Lisp over three block I/O functions,
which the host also loads (it formats images, checks what the target wrote and simulates crashes),
and `clc-runtime/lfs-mount.lisp`, which mounts LFS volumes into CL's file functions on the target.

---

## 1. Volume layout

A volume is a run of **blocks** of 4096 bytes: a whole disk, or a GPT partition of type
`536D5247-8B45-4E2C-B20B-184B013C5A4A` (DJOS LFS). Block numbers are relative to the volume. On a
device of 512-byte sectors block *b* is sectors 8*b* to 8*b*+7. All integers are little-endian.

| Blocks | Contents |
|--------|----------|
| 0, 1 | the two superblock slots (2) |
| 2 .. N-1 | the log: file data and directories, written copy-on-write (4) |

A volume has at least 16 blocks.

## 2. The superblock

Each slot holds one commit. Commit number *s* is written to slot *s* mod 2, so the slot of the
previous commit is never overwritten by the next one.

| Offset | Size | Field |
|--------|------|-------|
| 0 | 8 | magic `DJOSLFS1` |
| 8 | 4 | version, 1 |
| 12 | 4 | block size, 4096 |
| 16 | 8 | blocks in the volume |
| 24 | 8 | sequence: the commit number, from 1 |
| 32 | 8 | allocation head: the block where the next-fit search starts (5) |
| 40 | 8 | time of the commit (universal time) |
| 48 | 32 | label, UTF-8, zero-padded |
| 80 | 16 | volume ID, set by the format |
| 96 | 8 | live blocks: the superblocks and every block the tree references |
| 104 | 12 + 16k | the root directory's object reference (3) |
| 4092 | 4 | CRC-32 (ISO-HDLC, as FASL.md 11) of bytes 0-4091 |

A slot is **valid** if its magic, version, block size and CRC are right and its block count is
the volume's. Mount takes the valid slot with the higher sequence; with none the volume is not LFS.
A volume is recognised by the magic in either slot: the format writes commit 1 to slot 1 and
leaves slot 0 zero, and a crash can tear either slot.
The root reference may have at most 248 extents.

## 3. Objects

Every file and every directory is an **object**: a byte string stored in **extents**, runs of
blocks. An object reference is

| Offset | Size | Field |
|--------|------|-------|
| 0 | 8 | bytes in the object |
| 8 | 4 | extent count *k* |
| 12 | 16 *k* | extents: first block (8), block count (4), CRC-32 of the extent's blocks (4) |

The object's bytes are the extents' blocks in order, cut to its length; the rest of the last block
is zero. An empty object has no extents. Each extent's CRC covers all of its blocks, so a reader
checks every extent it reads; a mismatch is an error, never data.

A **directory** object is

| Offset | Size | Field |
|--------|------|-------|
| 0 | 4 | magic `LFSD` |
| 4 | 4 | entry count |
| 8 | ... | entries, sorted by name (`string<` on the names' characters) |

and each entry is

| Size | Field |
|------|-------|
| 1 | kind: 1 file, 2 directory |
| 2 | name length in bytes |
| n | name, UTF-8: not empty, no `/`, not `.` or `..` |
| 8 | time of the last change (universal time) |
| 12 + 16 *k* | the entry's object reference |

Names are case-sensitive. The root directory has no entry of its own: the superblock refers to it.

## 4. Commits

Objects are never written in place. A change (store, delete, rename, make directory):

1. writes the new file data to newly allocated blocks;
2. writes a new copy of each directory it changes, and of each of their ancestors up to the root
   (their references change), deepest first, to newly allocated blocks;
3. **flushes** the device;
4. writes the next superblock (sequence + 1, the new root, the allocation head, the live count) to
   the other slot;
5. **flushes** again;
6. frees the blocks of the objects the change replaced: the old file data and the old directory
   copies.

Blocks freed in step 6 are not reused before step 5 of the commit that frees them, so the tree of
the previous commit stays intact until the new one is durable. A crash at any point leaves either
the old tree (the new superblock is missing, torn or not yet flushed: its CRC fails or its
sequence is the older one) or the new one. No log replay and no dirty flag are needed.

One thread writes at a time (the volume's mutex): the single writer of OS.md 11.

## 5. Allocation

The free map is not stored: mount walks the tree from the root, checks every directory's extents
and marks every referenced block in an in-memory bitmap. Blocks 0 and 1 are always in use. An
extent outside the volume or overlapping another, or a directory whose CRC or encoding is wrong,
mounts the volume read-only.

New blocks come **next-fit** from the allocation head: the search runs forward from it, wrapping
once, taking free runs until the object's blocks are found (in several extents when no run is long
enough), and the head moves past the last block taken. Writes so move through the volume as a log
does, and space freed behind the head is used again on the next lap. There is no segment cleaner:
the bitmap makes one unnecessary.

## 6. Interface (on the target)

- `(format-lfs device &key partition label)`: writes an empty volume (commit 1: an empty root
  directory) on a partition, by default the whole device. The core's `lfs-format` does the same
  through three I/O functions; the host uses it.
- `(mount device &key partition at read-only)` mounts an LFS volume as it mounts FAT32 (D50): at
  `/label/`, its files reached through CL's file functions; `mount-disks` mounts LFS volumes too.
  `unmount` needs no write: every commit is complete.
- Files are read whole. A changed one is written by the blocks that differ (DECISIONS.md D221).
- `(lfs-check mount-point)`: reads every object and checks every CRC; returns the files, the
  directories and the live blocks.
- A volume is recognised by its superblock's magic, not by the GPT partition type: `mount` and
  `mount-disks` try FAT32, then LFS, on each partition, and on a whole disk that has neither GPT nor
  MBR.
- One mutex per mounted volume: changes are serial (single writer).

## 7. Limits

- No hard or symbolic links, no permissions, no sparse files.
- Files are read whole, and held whole in memory while they are written.
- A directory change copies the path to the root: deep trees make small writes costly.
- The bitmap costs one bit per block in memory (32 KiB per GiB).
- No TRIM of freed blocks.
