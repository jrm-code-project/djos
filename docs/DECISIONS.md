# Design Review and Decision Log

This log records every design decision: the critique of the first-draft documents and each later
choice (the problem, the decision, the alternatives rejected and the documents changed), and the
validation record of what has been built and verified. **It is authoritative**: where a document and
this log disagree, fix the document.

The log is split into files under [decisions/](decisions/). This page is the index. It keeps the
section numbers that documents cite: "DECISIONS.md D38" is decision D38 in the table of section 2,
and "DECISIONS.md section 5" is the validation record.

Severity in the headings: **S** = unsound/incorrect, **C** = cross-document inconsistency,
**O** = non-optimal or underspecified.

## 1. Method

1. Read every document and build the list of shared constants and mechanisms
   (cards, generations, spaces, registers, section names, aux records).
2. For each mechanism, trace it through every document that mentions it
   (e.g. the card table: GC 4 -> REGISTERS barrier -> BOOT 4/5 -> COFF aux
   -> SAVE-RESTORE 4.4) and look for disagreements and soundness holes.
3. Fix at the source document, then propagate; record here.
4. Validate with a cross-reference checker (section citations resolve) and
   greps for retired terms (see section 5).

## 2. Decisions

Decision numbers are permanent: a new decision takes the next number and goes in the file for its
subject, or in a new file listed here.

| Decision | Subject | File |
|---|---|---|
| D1 | Exact card table, biased R12 | [core-runtime.md](decisions/core-runtime.md) |
| D2 | Arena base low and fixed by default | [core-runtime.md](decisions/core-runtime.md) |
| D3 | Layout id, not layout address, in instance headers | [core-runtime.md](decisions/core-runtime.md) |
| D4 | NIL layout fully specified | [core-runtime.md](decisions/core-runtime.md) |
| D5 | Return-value signal retained | [core-runtime.md](decisions/core-runtime.md) |
| D6 | Stop-the-world without POSIX signals | [core-runtime.md](decisions/core-runtime.md) |
| D7 | All code is immobile; immobile space is mark-swept in place | [core-runtime.md](decisions/core-runtime.md) |
| D8 | Saved heap restores into generation 5 | [core-runtime.md](decisions/core-runtime.md) |
| D9 | Page table covers the whole arena | [core-runtime.md](decisions/core-runtime.md) |
| D10 | Section names at most 8 characters | [core-runtime.md](decisions/core-runtime.md) |
| D11 | PACKAGE-INFO aux record | [core-runtime.md](decisions/core-runtime.md) |
| D12 | Saved image limited to 4 GiB | [core-runtime.md](decisions/core-runtime.md) |
| D13 | Magic fields are 8 bytes, NUL padded | [core-runtime.md](decisions/core-runtime.md) |
| D14 | SCRATCH never card-scanned; card scan set defined | [core-runtime.md](decisions/core-runtime.md) |
| D15 | Closure vs simple-fun vs funcallable-instance evacuation | [core-runtime.md](decisions/core-runtime.md) |
| D16 | Forwarded objects' sizes | [core-runtime.md](decisions/core-runtime.md) |
| D17 | Weak "survived" definition | [core-runtime.md](decisions/core-runtime.md) |
| D18 | FASL PSEUDO-STATIC means static space | [core-runtime.md](decisions/core-runtime.md) |
| D19 | Binding stack format and direction | [core-runtime.md](decisions/core-runtime.md) |
| D20 | Compatibility hash inputs listed | [core-runtime.md](decisions/core-runtime.md) |
| D21 | BOOT 4.1 table rows | [core-runtime.md](decisions/core-runtime.md) |
| D22 | Immobile pages carry a distinct generation | [core-runtime.md](decisions/core-runtime.md) |
| D23 | Authoritative thread-structure layout | [core-runtime.md](decisions/core-runtime.md) |
| D24 | OS layer specified (amended by D85: foreign programs in ring 3) | [system-design.md](decisions/system-design.md) |
| D25 | The whole system is Lisp, down to the metal | [system-design.md](decisions/system-design.md) |
| D26 | Compiler/ABI specified; syscalls are continuation-passing | [system-design.md](decisions/system-design.md) |
| D27 | SYS-RAW specified | [system-design.md](decisions/system-design.md) |
| D28 | SYS-ASM is LAP | [system-design.md](decisions/system-design.md) |
| D29 | HAL specified | [system-design.md](decisions/system-design.md) |
| D30 | Initial drivers specified | [system-design.md](decisions/system-design.md) |
| D31 | Implementation strategy | [system-design.md](decisions/system-design.md) |
| D32 | Windows kernel driver support | [system-design.md](decisions/system-design.md) |
| D33 | Physmap instead of an identity map | [system-design.md](decisions/system-design.md) |
| D34 | Smaller harmonization fixes | [system-design.md](decisions/system-design.md) |
| D35 | Runtime library, debug information and conformance | [system-design.md](decisions/system-design.md) |
| D36 | A FAT32 data disk shared with Windows | [storage-and-images.md](decisions/storage-and-images.md) |
| D37 | Interim images: LFB1 bundles restored into a running session (superseded by D65 and D97; the kernel's image routines remain) | [storage-and-images.md](decisions/storage-and-images.md) |
| D38 | CLC: a Common Lisp compiler and runtime written in Common Lisp | [clc.md](decisions/clc.md) |
| D39 | Unwind-protect cleanups run with interrupts deferred | [clc.md](decisions/clc.md) |
| D40 | The full metaobject protocol | [clc.md](decisions/clc.md) |
| D41 | The warm load: a FASL.md loader in the cold set, fed from the ESP (superseded by D97: genesis loads the initrd) | [loading-and-self-hosting.md](decisions/loading-and-self-hosting.md) |
| D42 | Self-hosting CLC: the target compiles the compiler | [loading-and-self-hosting.md](decisions/loading-and-self-hosting.md) |
| D43 | Genesis: the CLC runtime comes from the initrd | [loading-and-self-hosting.md](decisions/loading-and-self-hosting.md) |
| D44 | The network stack is Common Lisp in the CLC runtime, polled, built up to fetching Quicklisp | [network.md](decisions/network.md) |
| D45 | M5 follows the specified model, built up in five steps | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D46 | Proper tail calls everywhere: both compilers, both interpreters, generic function dispatch | [clc.md](decisions/clc.md) |
| D47 | Device interrupts wake blocked threads; drivers keep their device work in thread context | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D48 | M7: the target rebuilds the runtime, the kernel and its boot disk byte for byte (the bootstrap fixpoint) | [loading-and-self-hosting.md](decisions/loading-and-self-hosting.md) |
| D49 | Block devices in the CLC runtime: virtio-blk by MSI-X behind a synchronous sector interface | [storage-and-images.md](decisions/storage-and-images.md) |
| D50 | GPT and read-write FAT32 in the CLC runtime, mounted at directories of the CL file system | [storage-and-images.md](decisions/storage-and-images.md) |
| D51 | The MADT routes device interrupts (I/O APICs, ISA overrides) and lists the CPUs | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D52 | NVMe behind the block interface: one I/O queue pair by MSI-X, 512-byte namespaces as block devices | [storage-and-images.md](decisions/storage-and-images.md) |
| D53 | StorVSC in the CLC runtime: Hyper-V SCSI LUNs behind the block interface, completions by the ring's write index | [storage-and-images.md](decisions/storage-and-images.md) |
| D54 | The Hyper-V keyboard interrupts on the console's vector: SINT2 retargeted, its event flag cleared by the reader | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D55 | LFS: log-structured, copy-on-write, a two-slot superblock, CRC-checked extents, the free map rebuilt at mount | [storage-and-images.md](decisions/storage-and-images.md) |
| D56 | The whole Quicklisp client on the target, package ASDF stood in until ASDF loads | [network.md](decisions/network.md) |
| D57 | ASDF and UIOP on the target: Quicklisp's asdf.lisp patched for `:djos`, cross-compiled in 39 sections; `quickload` works | [network.md](decisions/network.md) |
| D58 | Kernel exports through `jmp [rip+0]` thunks at the bottom of the boot heap, so REL32 calls reach a kernel loaded more than 2 GiB above it | [loading-and-self-hosting.md](decisions/loading-and-self-hosting.md) |
| D59 | Quicklisp's home and ASDF's cache on a mounted volume (`ql:use-volume`); `force-output` no longer writes files back; the runtime's CRC-32 is the kernel's | [network.md](decisions/network.md) |
| D60 | Bulk bytes and text: one-subscript `aref` without consing, `replace` by index, file streams over octet vectors and strings, line-level `read-line`/`write-string` | [clc.md](decisions/clc.md) |
| D61 | ASDF compiles with the native compiler: Quicklisp boots carry CLC, `load` links native FASLs | [network.md](decisions/network.md) |
| D62 | A mounted LFS volume keeps its directory tree; mount operation `:date` gives file dates without reading files; `load` reads a file once | [storage-and-images.md](decisions/storage-and-images.md) |
| D63 | Each thread allocates small vectors, strings and closures from its own region, without the kernel lock | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D64 | A page unmapped at run time is flushed lazily: a TLB generation each CPU catches up with before it switches to a thread | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D65 | Bootable images: the CLC runtime saves its heap and the objects of its units; genesis boots the image | [storage-and-images.md](decisions/storage-and-images.md) |
| D66 | NetVSC: the Hyper-V network adapter behind net.lisp's NIC, NVSP and RNDIS over the VMBus | [network.md](decisions/network.md) |
| D67 | The listener disks boot `\djos.core` from any FAT volume the firmware sees; an image that doesn't fit falls back to the initrd | [storage-and-images.md](decisions/storage-and-images.md) |
| D68 | An image carries the kernel it was saved under; a kernel that finds an image of another kernel starts that one from memory and hands it the image | [storage-and-images.md](decisions/storage-and-images.md) |
| D69 | NTFS volumes mount read-only: a portable reader over sector reads, tested on a volume Windows made | [storage-and-images.md](decisions/storage-and-images.md) |
| D70 | Memory regions: 4 KiB pages in a window of their own, protected and unmapped with a synchronous TLB shootdown; a fault in the window is a Lisp error | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D71 | NTFS volumes are written in place, without a journal, between a clean start and a clean close; Windows' chkdsk checks the result | [storage-and-images.md](decisions/storage-and-images.md) |
| D72 | Memory-mapped files: a file's bytes in a memory region, filled when mapped and written back whole at sync and unmap | [storage-and-images.md](decisions/storage-and-images.md) |
| D73 | Page faults in the region window are resumed: the kernel calls a Lisp handler on the faulting thread's stack, and regions are populated on demand | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D74 | CLC's intermediate representation is formal (a structure per node kind, typed fields, a verifier), and conversion, analysis and code generation are separate phases | [clc.md](decisions/clc.md) |
| D75 | An optimization phase between analysis and code generation: propagation, IF simplification, dead bindings and blocks, then analysis again | [clc.md](decisions/clc.md) |
| D76 | The optimizer inlines LAMBDAs called in place and local functions called once, rewriting the lambda list's frame primitives | [clc.md](decisions/clc.md) |
| D77 | The optimizer inlines non-recursive LABELS functions called once and drops LABELS functions never called | [clc.md](decisions/clc.md) |
| D78 | I/O completion ports: FIFO packets, LIFO waiters, a concurrency ceiling, and I/O issued to a port's own thread | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D79 | Driver failures are contained in software (an exception ends its thread only, a dead owner's mutex is taken over, a crashed I/O thread fails its request); D24's single privilege level stays | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D80 | Security descriptors (NT's binary form, a deny-first access check) and object capabilities (attenuation never escalates, revocation by ancestry, generation-checked handles) | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D81 | An interactive debugger in the listener (restarts, nested levels, an RBP-chain backtrace); the condition system stays as it is | [clc.md](decisions/clc.md) |
| D82 | Graphics: the framebuffer from QEMU's Bochs VGA (DISPI mode setting) or the GOP mode, a heap back buffer flushed by dirty rectangle, a text terminal; no write-combining, no Hyper-V mode setting | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D83 | The runlight: a pill the size of a text cell in the framebuffer's corner (λ, S, I, G, a dim λ when idle) painted by the kernel straight into the framebuffer from interrupts, the collector and the idle loop; a thread's state is a thread field | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D84 | Keyboard layouts: the kernel carries a scan-code table pair per layout (US QWERTY, and a Dvorak with the parentheses unshifted) and a console field picks one; build.lisp's disks start in the Dvorak | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D85 | Foreign programs in ring 3 (proposed): an address space per process, the kernel behind a shared slot-511 entry area (CPU blocks, IDT, entry stubs; GS base there), swapgs and CR3 at CPL 3 crossings only, user memory reached only through a kernel copy routine, file descriptors on CL streams; Lisp stays in ring 0 | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D86 | A foreign process's memory and lifetime (proposed): mappings kept in Lisp and filled on first touch, ring-3 exceptions sent to the Lisp dispatcher (demand faults, signals), kernel unmap/protect/free of address spaces, `process-kill` through a kill word checked on the way to ring 3, every frame back to the pool | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D87 | Threads and signals of a foreign process (proposed): a task per ring-3 thread, `clone` through a kernel copy of the caller's user area, waits on a per-thread wake word (futex queues, sleeps, epoll/eventfd in Lisp), signals delivered on the way out to ring 3 by a `:signal` word and Linux's `rt_sigframe`, TLB shootdowns at unmap and protect | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D88 | Position-independent and dynamically linked programs (proposed): `ET_DYN` images at fixed bases, the `PT_INTERP` loader read from the process's root (`run-program :root`) with `AT_BASE`/`AT_PHDR`/`AT_ENTRY`, `PT_GNU_STACK` honoured, file-backed private `mmap` as copies filled on first touch from the descriptor's bytes | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D89 | Processes (proposed): `fork` by copy-on-write address spaces over 32-bit frame reference counts in the kernel (`GENERIC-ADDRESS-SPACE-FORK`, `GENERIC-USER-UNSHARE`), `execve` rewriting the running thread's CR3 and frame, children and `wait4`, pipes over a 64 KiB buffer, close-on-exec, `/dev/null`, `/dev/tty`, `/proc/self` | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D90 | Performance and limits of foreign programs (proposed): PCIDs cached per CPU in 8 slots checked against the TLB generation, a global entry area, files read and written by range (handler operations `:size`, `:read-range`, `:write-range`, `:truncate`; one open file per path), frames above 4 GiB identity-mapped in slot 0 for the frame pool | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D91 | The console as a terminal for programs: `run-program :terminal t`, termios and the terminal `ioctl`s, a line discipline in Lisp run by an input thread while a program holds the console (echo, erase, Ctrl-C/Ctrl-\ to the foreground group, raw mode) | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D92 | Job control: stop signals stop a whole process, taken in place inside blocking waits so the call goes on after SIGCONT; wait4's WUNTRACED and WCONTINUED; SIGTTIN for terminal reads from background groups; stops discarded in orphaned groups | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D93 | Shared file pages: a page cache in Lisp of frames the kernel counts; a file mapping's page maps a cached frame read-only and copy-on-write (`GENERIC-USER-MAP-FRAME`, `GENERIC-FRAME-RETAIN`, `GENERIC-FRAME-RELEASE`), filled in an address space of its own before it is mapped; changes of a file forget its frames | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D94 | Inline LAP: `%lap` places Lisp values in named registers, runs LAP instructions and returns a register's contents, raw fixnums tagged inside one pseudo-atomic section; a prim node like `%raw-call`, its labels renamed per emission, reserved registers and unsafe instructions refused | [clc.md](decisions/clc.md) |
| D95 | The kernel's routines move into Lisp in stages (stage 1 built): first the lock-free exports only CLC calls (`INTERRUPT-STATE`, `ALLOCATE-VECTOR` by `%lap`, `USER-QUERY`); a rule for Lisp that holds kernel locks, and the old OS's retirement, are later decisions | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D96 | Lisp code may hold the kernel lock in `%with-kernel-lock` sections (interrupts off, never parked) that may allocate but not block: the kernel stops the system if a holder yields or waits, defers pseudo-atomic yields, and releases the lock when a holder's thread ends; serious conditions are signalled again outside | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D97 | The old compiler's path retires (built): the kernel's own KERNEL-suite checks become CLC-QEMU probes, the listener disk becomes the default boot, then the old compiler, OS session, subset storage stack, cold image, warm bundle, library FASLs and D37 images are deleted; then D95 stage 3 drops the kernel routines only they used and moves console input into the runtime | [loading-and-self-hosting.md](decisions/loading-and-self-hosting.md) |
| D98 | M6 finished (built): level-triggered lines masked by the raw handler and unmasked by the driver, PCI INTx through the Interrupt Line and the MADT's overrides; an AHCI driver; the runtime's later modules read from the boot volume | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D99 | Image-only disks (built): a FAT32 boot volume holding only the kernel a version 3 image carries, as `\EFI\BOOT\BOOTX64.EFI`, and the image as `\djos.core`; no initrd, no fallback; written by the host (`build-image-disk!`) or by the target onto a block device (`save-image-disk`, over `format-boot-disk`'s GPT and FAT32 ESP) | [storage-and-images.md](decisions/storage-and-images.md) |
| D100 | Executable images (built): `save-lisp-and-die :executable t` writes the kernel's PE file with the image as a `.djcore` section, found through a descriptor in the kernel; it boots by itself as `BOOTX64.EFI`, and image-only disks hold only that file | [storage-and-images.md](decisions/storage-and-images.md) |
| D101 | M8's exit (built): an executable image saved on 2 GiB boots on 2 GiB and on 1.5 GiB, where its heap and code land elsewhere (genesis reports the moves), and runs every corpus with EVAL against SBCL's results; ARENA_BASE stays a compiled-in constant; the interpreter's block-exit check now sees quoted MACROLET templates | [storage-and-images.md](decisions/storage-and-images.md) |
| D102 | Server-side TCP (built): `tcp-listen`, `tcp-accept` (a backlog of half-open and queued connections), `tcp-unlisten`, `tcp-connection-stream` | [network.md](decisions/network.md) |
| D103 | A small HTTP server (built): `http-serve`, one request per connection (each in a thread of its own since D218), a handler returns the body (and status, headers), 404/500/400/408/431/413/501; `run-qemu -HttpPort` | [network.md](decisions/network.md) |
| D104 | Network locking (built): shared NIC and routing state under `call-with-net`, a mutex per TCP connection, independent retransmission worker | [network.md](decisions/network.md) |
| D105 | e1000 driver (built): Intel 8254x and 82574L as a `nic` (`clc-runtime/e1000.lisp`), legacy descriptors, MSI else level INTx; `check-http-server` over NIC models | [network.md](decisions/network.md) |
| D106 | USB keyboards (built): xHCI polled, root-port enumeration, boot keyboards whose reports become PS/2 scan codes for the shared decoder (`clc-runtime/xhci.lisp`, `usb-start`, `usb-devices`) | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D107 | Static space and the arena no-execute (built): XD on their 2 MiB pages once NXE is on; code stays in the boot heap and DMA pool, still writable | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D108 | Code read-only and executable (built): `:code-allocate` takes 2 MiB pages from the top of the DMA pool, written through a no-execute alias at `+code-alias-base+`; CR0.WP; DMA buffers no-execute | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D109 | USB 2.0 hubs (built): hub descriptor and Configure Endpoint (Hub, ports, TTT, MTT), ports powered and reset by class requests, devices addressed by route string with TT fields, recursively to four hubs | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D110 | VT-d DMA remapping (built, opt-in `iommu-start`): DMAR units, one domain (ID 1) for every requester mapping only the DMA pool's buffers in 4 KiB identity pages; faults polled (`iommu-faults`) | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D111 | virtio-net and virtio-blk accept VIRTIO_F_ACCESS_PLATFORM when offered, so their DMA goes through D110's domain | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D112 | The listener calls `iommu-start` (silent without a DMAR table) before starting USB | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D113 | The VT-d tables are frames of the frame pool, which the domain does not map | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D114 | Guard-page audit (built): the kernel lock (16 KiB) and `:irq-common` (20 KiB) refuse to start within a reserve above a thread's guard, so an overflow ends the thread before kernel work starts, with any in-service vector acknowledged; an overflow is not yet a Lisp condition | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D115 | Stack overflow signals CONTROL-STACK-EXHAUSTED (built): each compiled function's entry checks RSP against thread field `:stack-limit` (256 KiB above the stack's end), lowered to 32 KiB for the handlers and re-armed by the unwind | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D116 | Every run-time unmap is a synchronous TLB shootdown: `:unmap-2m` (new thread areas' guards, lazy since D64) calls D70's `:tlb-shootdown`; nothing else unmapped lazily | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D117 | Kernel lock measured (interrupt fields 672-720: acquisitions, contended, wait/held/shootdown cycles; CLC-QEMU `kernel-lock-contention`), not split: the contention was `:tlb-shootdown` waiting a fixed 20000 pauses; it now polls, and waits outside collections are 3-6% of the CPUs' time | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D118 | The boot heap stays below its limit (DMA pool cut, halt otherwise); conventional regions below 4 GiB outside the boot heap's and the arena's are recorded for the frame pool and thread areas (Hyper-V: 61 MiB unused, thread 0's stack in static space, no room for processes) | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D119 | M10 N0, the PE loader (built): a driver image in a memory region at its RVAs, relocated (DIR64, HIGHLOW), imports bound strictly to the personality, sections protected by their characteristics; leaf stubs (DbgPrint, RtlInitUnicodeString, KeGetCurrentIrql) in machine code; `nt-start-driver` builds a DRIVER_OBJECT and calls DriverEntry (`clc-runtime/nt.lisp`) | [nt-drivers.md](decisions/nt-drivers.md) |
| D120 | M10 N1, the bridge (built): drivers on a per-thread alien stack (thread field `:foreign-sp`, the collector's scan floor), outside pseudo-atomic sections; Lisp exports reached by returning to the Lisp that entered the driver (EXPORT-COMMON/RESUME, FXSAVE, R12/R13 reloaded); golden bytes; T0's first exports (DbgPrint, pool, IoCreateDevice, IRPs, KeBugCheckEx); SEH left for later | [nt-drivers.md](decisions/nt-drivers.md) |
| D121 | M10 N2 (built): IRQL is CR8 (no preemption at 2 or above, parking still allowed); spin locks, events, DPC insertion and KeSynchronizeExecution as leaf stubs; waits on SignalState with `%wait-word`; DPCs and timers on the personality's DPC thread; IoConnectInterrupt serves a vector from a thread at the DIRQL; CLC-QEMU `nt-edu` drives QEMU's edu device | [nt-drivers.md](decisions/nt-drivers.md) |
| D122 | Win32 console programs in ring 3 (built): PE images in a process's address space (relocated, bound, TLS), KERNEL32/msvcrt/USER32 as SYSCALL stubs done in Lisp, `_initterm`/`qsort`/the start in ring-3 code, the TEB through GS (the kernel gives ring 3 GS = FS); CLC-QEMU `tcc-program` runs tcc.exe: `-v`, `-run`, `-o` and the program it wrote | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D123 | Win32 GUI programs in ring 3 (built): `:callback` functions whose window-procedure calls run through a Lisp thread of the program's own and ring-3 CALLBACK-ENTRY, USER32/GDI32 on a canvas (windows, messages, timers, BitBlt, resources, menus, accelerators), a registry in Lisp, ucrtbase; CLC-QEMU `winemine-program` plays Wine's Minesweeper | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D124 | A PS/2 mouse (built): `mouse.lisp` polls the i8042's aux port at 100 Hz through one drain shared with the keyboard (`i8042-drain`), 3-byte packets move a pointer drawn over the canvas (`set-canvas-cursor`), hooks (`add-mouse-hook`); win32-gui turns them into window messages; CLC-QEMU `ps2-mouse-winemine` plays Minesweeper with QEMU's mouse | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D125 | Less kernel LAP: the frame pool in locked Lisp, raw heap snapshots framed by the runtime, embedded COFF resolved by the Lisp builder and names looked up by genesis | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D126 | CLC uses `lap:assemble` on the host and on DJOS. The compiler source carries LAP's assembler and the encoding templates derived on the host, not a second encoder. | [loading-and-self-hosting.md](decisions/loading-and-self-hosting.md) |
| D127 | Hyper-V's synthetic mouse uses SynthHID 2.0 over VMBus and the same pointer and hooks as PS/2. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D128 | Normal text output runs in compiled Lisp; boot and panic use polled COM1. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D129 | Restricted CLC compiles closed raw units with checked effects and a verified stack budget. | [loading-and-self-hosting.md](decisions/loading-and-self-hosting.md) |
| D130 | Restricted Lisp in kernel text selects threads, finishes collections, verifies the heap and relocates images. | [loading-and-self-hosting.md](decisions/loading-and-self-hosting.md) |
| D131 | Named advice wraps ordinary function cells and generic discriminators, preserving tail calls without pending exit work. | [clc.md](decisions/clc.md) |
| D132 | Keyboards produce structured key events from a keystate tracker; byte consumers get a VT100 transcoding. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D133 | `/dev/fb0` for ring-3 programs: open, FBIOGET_VSCREENINFO/FSCREENINFO, and a shared writable mmap of the framebuffer's physical pages, kept out of the frame pool by a device bit. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D134 | Graceful shutdown under Hyper-V: the VMBus shutdown and heartbeat integration services, so Stop-VM unmounts and powers off through UEFI ResetSystem. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D135 | Asynchronous thread interrupts: timer/IPI and outermost pseudo-atomic exit, a rooted FIFO, an interrupt mask, `destroy-thread`; TLS area 3802 slots from #x130. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D136 | Immutable weak cells and cancellable zero-argument finalizers on a Lisp worker. | [core-runtime.md](decisions/core-runtime.md) |
| D137 | Single-level store: persistent named segments at stable virtual addresses, demand-paged directly from a block device. | [storage-and-images.md](decisions/storage-and-images.md#d137-single-level-store) |
| D138 | Orthogonal arena pager: vacant identity-map slots, journaled pages and cold listener checkpoints. | [storage-and-images.md](decisions/storage-and-images.md#d138-orthogonal-arena-pager) |
| D139 | Reserve 640 MiB of contiguous DMA space before the nursery on genesis disks. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md#d139-large-dma-pool) |
| D140 | Isolated CFFI: one ring-3 address space per library, a worker per call and scoped transfer pages. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md#d140-isolated-cffi) |
| D141 | Linux CFFI: one restricted process per DSO, leased pthreads with private TLS and mailboxes, optional writable data. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md#d141-linux-library-workers) |
| D142 | Freeze old-space pages on write and stream full images through the block device's DMA buffer. | [storage-and-images.md](decisions/storage-and-images.md#d142-streaming-heap-snapshots) |
| D143 | Separate immobile code, first-touch dynamic memory and GC metadata from physical addresses. | [storage-and-images.md](decisions/storage-and-images.md#d143-canonical-heap) |
| D144 | Pack large listener checkpoints without moving store pages. | [storage-and-images.md](decisions/storage-and-images.md#d144-packed-listener-checkpoints) |
| D145 | Compress repeated checkpoint data and read older byte masks. | [storage-and-images.md](decisions/storage-and-images.md#d145-listener-checkpoint-compression) |
| D146 | Multi-shot continuations copy the Lisp stack and TLS; dynamic-wind shares the unwind chain. | [clc.md](decisions/clc.md#d146-stack-copy-continuations) |
| D147 | Deferred and parallel futures share one result; touching threads can claim queued work. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md#d147-futures) |
| D148 | Check lexical integer declarations and specialize operations using proven fixnum bounds. | [clc.md](decisions/clc.md#d148-checked-integer-bounds) |
| D149 | Compress every listener checkpoint and expand it in EFI before resuming. | [storage-and-images.md](decisions/storage-and-images.md#d149-compress-every-listener-checkpoint) |
| D168 | 4 GiB listener checkpoint banks: the V2 arena layout, 64-bit descriptor lengths, staging above 4 GiB. | [storage-and-images.md](decisions/storage-and-images.md#d168-4-gib-checkpoint-banks) |
| D169 | A 2U nursery: arena regions `[2U][4U][4U][10U][10U]`, triggers that leave room for a whole cascade, exhaustion limits in units of U. | [storage-and-images.md](decisions/storage-and-images.md#d169-a-2u-nursery) |
| D170 | Open-code `atom`, `endp` and `list` of up to 64 arguments; EQUAL rejects symbols and immediates without a call. | [clc.md](decisions/clc.md#d170-open-coded-atom-endp-and-list) |
| D171 | Convert `assoc` and `member` with a constant `:test` to loops that call the test directly. | [clc.md](decisions/clc.md#d171-assoc-and-member-with-a-constant-test-are-loops) |
| D172 | Open-code `numberp` as a tag range test and convert `get` to a loop over the property list. | [clc.md](decisions/clc.md#d172-open-coded-numberp-and-get) |
| D173 | Convert `assoc` and `member` without keywords to loops that use EQ and call EQL only for a number that is no fixnum. | [clc.md](decisions/clc.md#d173-assoc-and-member-without-keywords-compare-with-eq-where-eql-would) |
| D174 | The PS/2 mouse interrupts by IRQ 12 on a vector of its own (built); its thread waits for the count instead of polling at 100 Hz. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D175 | A region fault whose access the page tables allow by now, or whose page another thread is releasing, is retried instead of signalled. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D176 | Float `+`, `-`, `*` and comparisons in shared SSE routines; `1+` and its like as primitives; `aref` with two subscripts calls a function of fixed arity. | [clc.md](decisions/clc.md#d176-float-arithmetic-aref-with-two-subscripts-and-1-without-generic-calls) |
| D177 | `aref` with one subscript open-coded for simple vectors; a structure's accessors and predicate open-coded in the unit that defines it. | [clc.md](decisions/clc.md#d177-aref-with-one-subscript-and-structure-functions-open-coded) |
| D178 | Local functions take their free variables as parameters and are called by label; closures are made at load time or before a loop where they can be. | [clc.md](decisions/clc.md#d178-lambda-lifting-and-closure-hoisting) |
| D179 | A closure bound to a variable is made only on the paths that use it: its creation drifts down into an IF's arm or past an early exit, never into a loop. | [clc.md](decisions/clc.md#d179-lambda-drifting) |
| D180 | A local function that shares an assigned variable is lifted too: the variable's value cell is passed as the argument. | [clc.md](decisions/clc.md#d180-lifting-functions-that-share-assigned-variables) |
| D181 | `/`, EQL and AREF with two subscripts are open-coded, SIN and COS reduce their argument without rationals; the layout of ARRAY-HEADER is in static root 9. | [clc.md](decisions/clc.md#d181-division-eql-and-aref-with-two-subscripts-open-coded-sin-and-cos-without-rationals) |
| D182 | Arithmetic with more than two arguments is nested primitives of two; AREF and CHAR of simple strings and STRING of symbols are open-coded. | [clc.md](decisions/clc.md#d182-arithmetic-with-more-than-two-arguments-nested-aref-char-and-string-of-strings-open-coded) |
| D183 | Declared `single-float` and `double-float` variables are checked, and expressions of floats are computed in XMM registers with one result object; declared element types are hints. | [clc.md](decisions/clc.md#d183-declared-floats-checked-variables-and-expressions-computed-in-xmm-registers) |
| D184 | LAP's disassembler is part of the target's compiler; DISASSEMBLE and the debugger's `:dis` print a function's code, whose extent the DBG1 table records. | [clc.md](decisions/clc.md#d184-disassemble-and-the-debuggers-dis) |
| D185 | INSPECT is an interactive inspector (`inspect.lisp`): numbered parts by representation, a page at a time, that can be entered and set. | [clc.md](decisions/clc.md#d185-the-inspector) |
| D186 | Lexical environments can be browsed, walked and evaluated in: interpreted code's, closures', suspended calls' and the compiler's (`lexical-environments.lisp`, the debugger's `:env`). | [clc.md](decisions/clc.md#d186-browsing-lexical-environments) |
| D187 | The framebuffer console decodes UTF-8 (COM1 still gets the bytes) and keeps 1000 rows of scrollback, shown with Page Up and Page Down. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D188 | The console draws the Basic Multilingual Plane: glyphs from `console.font` on the boot volume (which ones: D225); wide characters take two cells. The kernel keeps codes 32 to 126. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D189 | Hash tables hash, compare and allocate outside the kernel lock and search without it; a thread's exit respects a stopped world; misuse of the lock stops the system with a message. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D190 | CPUs take turns at the kernel lock, and a turn lapses; hash tables are relinked in steps with the lock free in between; a trap inside a kernel-lock section stops the system. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D191 | Ring 3's addresses are checked before the kernel lock is taken and on the way back to ring 3; unmapping, protecting, forking, freeing and copying a program's memory frees the kernel lock between page tables. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D192 | A CPU that waits for the kernel lock with interrupts off parks itself for a collection; `process-wait` frees a program's memory without `*process-lock*`. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D193 | Each top-level window has a surface the screen is composed of, so only what is new is painted; threads attached by `AttachThreadInput` share their input state. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D194 | Activating a window raises it with its owner and what that owns; a combo box's list has its own surface over all windows. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D195 | A window's owned windows are destroyed with it, before it hears WM_DESTROY; a modal dialog ends with its window. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D196 | A single stepper for compiled code: `step` and `step-function` stop at each source expression, or instruction, and show the registers; the source is recorded under `(debug 3)`; TLS area 3792 slots from #x180. | [clc.md](decisions/clc.md) |
| D197 | The listener loads the init file `/data/.djosrc` before its first prompt, and again before a chat message if no chatbot is loaded; its errors are reported, not fatal. | [loading-and-self-hosting.md](decisions/loading-and-self-hosting.md) |
| D198 | The keyboards type at Win32 windows: a new program, a click, Alt+Tab or Scroll Lock moves the keyboard between programs and the console; TranslateMessage makes characters. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D199 | The console's text is the desktop under Win32 windows: drawn on a canvas by the flusher's thread, not over the windows. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D200 | A Win32 program hears when it gets and loses the keyboard: WM_ACTIVATEAPP, WM_ACTIVATE, WM_SETFOCUS and WM_KILLFOCUS; GetFocus is 0 without it. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D201 | A Win32 program's windows hear WM_NCACTIVATE and WM_ACTIVATE when another of them becomes active, in Windows 11's order. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D202 | Functions declaimed INLINE are copied into calls in later units: across the runtime's modules, and into files compiled after theirs is loaded. | [clc.md](decisions/clc.md) |
| D203 | INLINE calls copy functions with loops and closures too. | [clc.md](decisions/clc.md) |
| D204 | Large listener checkpoints are staged above 4 GiB first, so that they leave the DMA pool and the arena their low RAM. | [storage-and-images.md](decisions/storage-and-images.md#d204-large-checkpoints-above-4-gib) |
| D205 | Threads and TCP connections end with the boot that saved an image: their mutexes can be taken over, and using such a connection fails at once. | [storage-and-images.md](decisions/storage-and-images.md#d205-threads-and-connections-across-an-image) |
| D206 | A checkpoint staged above 4 GiB counts as free memory when the heap is sized, so the heap is as large as the one that was saved. | [storage-and-images.md](decisions/storage-and-images.md#d206-the-heap-a-checkpoint-returns-to) |
| D207 | A checkpoint the save accepts can be restored: installation takes up to 3.5U a half, and a save over 3U is refused. | [storage-and-images.md](decisions/storage-and-images.md#d207-a-checkpoint-the-save-accepts-can-be-restored) |
| D208 | The debugger shows the program, not the system: runtime frames are hidden, the innermost call of the program is selected, one table defines the commands, and nothing typed there can end the listener by accident. | [clc.md](decisions/clc.md#d208-the-debugger-shows-the-program-not-the-system) |
| D209 | Four ways a thread waited for ever: a task's block is written only while its thread has it, a Win32 port's wait takes its packets itself, waiting for one's own mutex is an error and device mutexes are held with interrupts off, and a completion port keeps its lock and its packets when a worker is thrown out. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md#d209-four-ways-a-thread-waited-for-ever-d78-d79-d87-d152-d189) |
| D210 | A broken connection's error is signalled again outside the network's locks, so a handler can close the connection and open another; `close` with `:abort` sends nothing that is buffered. | [network.md](decisions/network.md#d210-a-broken-connections-error-is-heard-outside-the-locks-and-close-abort-sends-nothing-d104-d141-d209) |
| D211 | A USB device of the host reaches DJOS over the network (USB/IP), on QEMU and Hyper-V alike; the launchers' `-Facecam` shares the camera and tells the guest to attach it. | [network.md](decisions/network.md#d211-a-usb-device-of-the-host-over-the-network-driversmd-8-d66-d106) |
| D212 | `camera-snapshot` takes a JPEG from the PC's camera over USB/IP, borrowing it for the picture only; the chatbot's `bossPeek` uses it on DJOS. | [network.md](decisions/network.md#d212-a-picture-from-the-pcs-camera-driversmd-8-d211) |
| D213 | `camera-snapshot` also reads the Elgato 4K X capture card (a bulk stream), for the chatbot's `narcPeek`; the launchers lend or attach it and switch Windows' "Listen to this device" off meanwhile; the Hyper-V network driver no longer waits for one slot. | [network.md](decisions/network.md#d213-a-picture-of-the-capture-cards-screen-driversmd-8-11a-d66-d211-d212) |
| D214 | One reader of PE files, `pe.lisp`, under the loaders of NT drivers and of Win32 programs and DLLs; forwarded exports, and refusal of images that cannot be moved or have damaged relocations. | [nt-drivers.md](decisions/nt-drivers.md#d214-one-reader-of-pe-files-for-drivers-and-win32-programs-windrvmd-3-d119-d122-d153) |
| D215 | What ELF and PE files share, segments with rights and bounds and the error for a bad file, is in `object-files.lisp`; one reader of ELF files, `elf.lisp`, under the loader of Linux programs and the foreign-call cages. | [nt-drivers.md](decisions/nt-drivers.md#d215-segments-and-errors-shared-by-the-elf-and-pe-readers-and-one-reader-of-elf-files-d85-d88-d93-d214) |
| D216 | ANSI color sequences: the framebuffer console shows them and drops the others, and the debugger colors its text by `*debugger-colors*`. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md#d216-colors-by-ansi-escape-sequences-on-the-console-and-in-the-debugger-d187-d188-d199-d208) |
| D217 | CLC infers types across loops and local calls, and keeps double-floats unboxed (their bits inverted) in variables, parameters and results where that saves allocations. | [clc.md](decisions/clc.md#d217-inferred-types-and-double-floats-kept-unboxed) |
| D218 | `http-serve` reads each request in a thread of its own, within one deadline and a body limit; the handler still runs in the caller's thread, one request at a time. | [network.md](decisions/network.md#d218-http-serve-does-not-wait-for-one-client-strategymd-m9-d103-d104) |
| D219 | TCP keeps segments that arrive early, measures its timeout, retransmits after three duplicate acknowledgments (NewReno), scales windows and probes a closed one. | [network.md](decisions/network.md#d219-tcp-recovers-from-loss-as-other-systems-do-driversmd-11-d44-d102) |
| D220 | The debugger and the stepper talk on `*debug-io*`, whatever the program has done with the standard streams. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md#d220-the-debugger-and-the-stepper-talk-on-debug-io-d187-d196) |
| D221 | A changed file is stored by the blocks that change: LFS and NTFS keep the others, FAT32 switches one link of the chain; a crash leaves the old file or the new one on FAT32 and LFS. | [storage-and-images.md](decisions/storage-and-images.md#d221-a-changed-file-is-stored-by-the-blocks-that-change-data-diskmd-65-lfsmd-d50-d55-d71-d90) |
| D222 | `apply` checks its list, and other bad arguments signal the standard's conditions; files hold elements of any bounded integer type; prompts ask until answered; `dribble` records the console. | [core-runtime.md](decisions/core-runtime.md#d222-standard-errors-for-bad-arguments-and-files-of-any-integer-type-d115-d221) |
| D223 | Malformed code signals a `program-error`, evaluated or compiled; evaluated definitions keep their docstrings; declared types are checked at safety 3, trusted below it at speed above 1, and hints otherwise. | [clc.md](decisions/clc.md#d223-malformed-code-signals-an-error-definitions-keep-docstrings-and-safety-and-speed-decide-about-declared-types) |
| D224 | The listener's prompt is yellow, typed input bright green and Lisp's output bright cyan, by `*listener-colors*`; a prompt is still the last output until a key is typed. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md#d224-the-listeners-colors-d208-d216) |
| D225 | The console's font is 10x20, 128 by 40 cells at 1280x800: X.org's misc-fixed, then GNU Unifont; the runlight is one cell; Win32 windows keep the 8x16 font, now `window.font`. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md#d225-the-consoles-font-is-10x20-d83-d160-d188) |
| D226 | AVX is on where the CPU has it: save areas of 832 bytes, FXSAVE64 and then XSAVE64 of the AVX state alone; Linux signal frames and Windows exceptions keep it; QEMU gets `-cpu max`. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md#d226-avx-d85-d135) |
| D227 | The collector copies depth first, lists along their cdrs, with a stack of 256 KiB; the Cheney scan takes over when it is full. | [core-runtime.md](decisions/core-runtime.md#d227-depth-first-copying-with-cheney-as-the-fallback-gcmd-64) |
| D228 | AVX-512 is on where the CPU has it and XSAVEC: save areas of 2,432 bytes in the compact format, Linux signal frames in the standard one, `AT_MINSIGSTKSZ`. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md#d228-avx-512-d226) |
| D229 | The chatbot's vector store, minions and personas are copied to a disk of their own, partition `DJOS-MEMORY`, mounted at `/memory/`; loading the chatbot points it there. | [storage-and-images.md](decisions/storage-and-images.md#d229-the-chatbots-memory-on-a-disk-of-its-own-data-diskmd-25-d50-d57-d197) |
| D230 | `SB-SYS` has `with-pinned-objects`, `vector-sap`, `sap-ref-single` and `without-interrupts`; a SAP is the vector's octets, not an address. | [storage-and-images.md](decisions/storage-and-images.md#d230-sb-sys-for-programs-that-read-floats-in-octets-d229) |
| D231 | Sums over floats in octet vectors use SSE through `%lap`; `read-sequence` reads files up to 1 MiB at a time; string literals and ASCII are read in runs. | [storage-and-images.md](decisions/storage-and-images.md#d231-scanning-files-of-floats-and-reading-long-texts-d90-d94-d230) |
| D232 | The listener evaluates through `chatbot:call-with-repl-recording` when a chatbot exports it: forms with their values or errors become turns of the conversation. | [loading-and-self-hosting.md](decisions/loading-and-self-hosting.md#d232-the-chatbot-hears-what-the-listener-evaluates-d81-d197) |
| D233 | Lisp has an environment, which `uiop:getenv` reads; the listener sets `XDG_CONFIG_HOME` to `/config` when the host's configuration directory is mounted there. | [loading-and-self-hosting.md](decisions/loading-and-self-hosting.md#d233-an-environment-and-the-hosts-configuration-directory-d57-d61) |
| D234 | Compiled code within a factor of two of SBCL's on the Gabriel benchmarks: tests are jumps, sections a flag, slow paths shared, bignums multiplied in place, and loops on single-floats and vectors run in registers with the ordinary code as the way out. | [clc.md](decisions/clc.md#d234-code-within-a-factor-of-two-of-sbcls-tests-as-jumps-short-sections-runs) |
| D235 | Closures and value cells that are not used after their frame has gone are made in it: an escape analysis in which a tail call ends the frame, for its function as for its arguments, and an unknown callee keeps what it is given. | [clc.md](decisions/clc.md#d235-closures-and-value-cells-in-frames) |
| D236 | Assigned variables without value cells are in single-assignment form from the optimizer to type inference: each assignment defines a version with one value and one type, and loop variables are parameters. | [clc.md](decisions/clc.md#d236-assigned-variables-in-single-assignment-form) |
| D237 | In loops, the frame slots read most have copies in registers the function does not name otherwise; the slot stays the truth, and no copy outlives a call. | [clc.md](decisions/clc.md#d237-copies-of-frame-slots-in-registers) |
| D238 | A checkpoint is stored as it is, read to where it stays and mapped there: heap and code are neither copied, relocated nor linked, and the bank is checked after the prompt. | [storage-and-images.md](decisions/storage-and-images.md#d238-a-checkpoint-is-mapped-where-it-was-read-d65-d144-d145-d168-d206-d234) |
| D239 | `-FastBoot` starts a boot disk's kernel in QEMU without UEFI firmware, by a loader of our own with the few boot services the kernel uses; off unless asked for. | [storage-and-images.md](decisions/storage-and-images.md#d239-a-direct-loader-for-qemu-d238) |
| D240 | `make-array` takes an address as `:displaced-to`: an array over memory outside the heap, which keeps the element type asked for; `array-raw-address` gives the address back. | [core-runtime.md](decisions/core-runtime.md#d240-arrays-displaced-to-an-address-d70-d137-d181) |
| D241 | A language model is a disk of its own, a GGUF file from the first sector on, mapped at 192 GiB and read on demand; `*active-model*` is made from its header at each boot, so replacing the disk replaces the model. | [storage-and-images.md](decisions/storage-and-images.md#d241-a-model-disk-mapped-at-a-fixed-address-d70-d73-d137-d240) |
| D242 | A page fault that Lisp answers keeps the faulting code's vector registers and multiple values, so AVX kernels may read demand-paged memory. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md#d242-a-page-fault-keeps-the-vector-registers-d73-d226-d228-d241) |
| D243 | The firmware's page tables may fill the memory of static space and the arena: the kernel writes there with CR0.WP off, takes boot services data for the arena and clears its blocks first. DJOS starts in Hyper-V's processor compatibility mode. | [threads-and-interrupts.md](decisions/threads-and-interrupts.md#d243-the-firmwares-page-tables-may-lie-where-the-heap-goes-d108-d118) |
| D150 | Windows console programs as subprograms: `run-program` takes PE files, with stdin from a stream or the console, exit codes, child processes, pipes, the wide C runtime, and a stub that names each missing import when it is called | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D151 | Threads, structured and C++ exceptions, and sockets for Win32 programs: a ring-3 thread per Windows thread, unwinding by the image's own tables, loopback in Lisp and other addresses through net.lisp | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D152 | Asynchronous I/O for Win32 programs (overlapped operations, completion ports, APCs, the thread pool, named objects shared between programs) and Windows' own TLS (Schannel and CRYPT32 over a TLS client in Lisp) | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D153 | Foreign PE libraries: `cffi:load-foreign-library` of a Windows DLL runs it in ring 3 in a Win32 process without a program, whose threads serve Lisp's calls through a mailbox per CFFI slot | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D154 | Callbacks from foreign libraries into Lisp (`cffi:defcallback`, `cffi:callback`) for DLLs and ELF libraries: a stub per library and callback crosses to the Lisp thread whose call is in progress | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D155 | Modal windows for Win32 programs: dialogs from templates with their controls drawn in Lisp, a modal loop until EndDialog, message boxes, the dialog item functions | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D156 | Controls are windows: CreateWindowEx of BUTTON, EDIT and the other system classes in any window, subclassing through SetWindowLongPtr and CallWindowProc, IsDialogMessage for any window | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D157 | Child windows of registered classes: parents, clipping, parent-first painting, a focus window, IDs, ScreenToClient/MapWindowPoints/EnumChildWindows | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D158 | WS_CLIPCHILDREN/WS_CLIPSIBLINGS clipping, a small GDI (brushes, FillRect, TextOut, DrawText), WM_CTLCOLOR*, SetParent, the dialog manager over child windows (WS_EX_CONTROLPARENT), template items of registered classes | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D159 | Common controls (list view, tree view, tab control, tooltips), controls inside controls, double clicks, Shift+Tab and GetKeyState, GDI pens, shapes, fonts and regions, a frame clipped by its siblings | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D160 | Image lists and icons, the list view's four views, checkboxes, label editing, virtual and owner-drawn list views, NM_CUSTOMDRAW, tree lines, windows inside controls, tooltip delays, balloons and titles, dashed and geometric pens, arcs and pies, TrueType text (Inconsolata) | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D161 | Hinting, kerning, CFF and bitmap fonts, ClearType; list view groups, tiles and work areas; dragging items; cursors from resources; tooltip links and SysLink | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D162 | TrueType's own instructions; LVS_ALIGNLEFT and groups in the icon views; OLE drag and drop; a translucent drag image; animated cursors; GCLP_HCURSOR | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D163 | The clipboard and OLE's; the Shell's drag image helper; collapsible list view groups; variable fonts and CFF2 | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D164 | Requests between programs: delayed rendering, clipboard viewers, streams and drags between programs; MVAR; mono variable fonts | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D165 | Storage, files and bitmaps between programs; GDI's order for gvar and its scaler's rounding | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D166 | Compound files; a file medium's keeper | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |
| D167 | OLE property sets | [threads-and-interrupts.md](decisions/threads-and-interrupts.md) |

## 3. Retained decisions

- 16-byte objects, 4-bit lowtags, SBCL widetags (OBJECT-LAYOUT).
- Calls through fdefn `raw-addr` slots; RAX/RCX/RDX/RDI/RSI convention.
- 32 KiB pages, 512 B cards, six generations, stop-the-world, conservative
  stacks with precise heap.
- FASLs and cores are real COFF/PE files readable by standard tools.

## 4. Open issues and limitations

- Immobile space fragmentation; no compaction.
- Saved image < 4 GiB.
- Images are interim (SAVE-RESTORE.md 8, D37): restore only under the kernel
  and cold set that saved them, into a running session; no PE core yet.
- NTFS volumes (D69, D71) are written without a journal, only when Windows
  left them clean, and a file must fit its MFT record (no extension records);
  no DOS names, compression or encryption are written, alternate data streams
  and reparse-point targets are not read.
- Memory-mapped files (D72, D73) are demand paged from bytes read whole when
  mapped, and a sync stores the whole file; not coherent with streams. Region
  pages are not evicted under memory pressure (D73).
- LFS (D55, LFS.md) reads and writes files whole and copies the directory
  path on every change. The network stack (D44) so far has virtio-net,
  Ethernet, ARP, IPv4, ICMP echo, UDP, DHCP (no renewal), a DNS resolver
  (A records) and client-side TCP (no window scaling, SACK or TIME-WAIT), all
  polled; under Hyper-V, NetVSC (D66, NVSP up to 6.0, no offloads).
- The VMBus and StorVSC constants of DATA-DISK.md 8-9 come from the Linux and
  FreeBSD drivers, as VMBus has no public specification. They were confirmed
  against a Windows 11 host, with one correction (DATA-DISK.md 16.3); other
  hosts may differ.
- The data disk's host-side FAT32 tests, crash simulation and VMBus golden-byte
  tests (DATA-DISK.md 12.1) are not written yet (DATA-DISK.md 14).
- No IOMMU: DMA-capable devices (and NT drivers) are trusted.
- SYS-RAW.md 11.1 assembler examples use an informal syntax; LAP.md is
  authoritative.
- Single-pass stop-the-world only; no concurrent or incremental GC.
- Non-ASCII package/symbol names rely on the string encoding of
  OBJECT-LAYOUT 10.2.
- Physical vs. virtual memory, intrinsic names, constants, and the reading
  order were cross-checked across all documents (D33-D35).
- None of the documents has been validated against an implementation.
- The warm loader (D41, COLD.md 6.8) implements only `REL32`/`ADDR64` and
  the actions DEFINE-FUNCTION, SET-SYMBOL-VALUE, CALL-THUNK and
  SET-SYMBOL-ADDRESS. It has no `.lsym`/`.lfdefn`/`.llayout`, no GC
  registration and no load atomicity (FASL.md 7.5-7.6). Warm code is not in
  the kernel's member table, so run-time `load-bundle` and images cannot
  resolve against it. The cold bundle is still embedded in the kernel.
- Self-hosting (D42) has these limits:
  - Code loaded by `fasload` stays in the DMA pool for good, and is not in the kernel's member table, so images cannot hold it.
  - Files compiled on the target live only in the volume in memory.
  - Compiling and loading in QEMU under TCG takes minutes.
  - The target writes its disk only into memory: nothing yet writes it to a disk through the block driver (D49) or a mounted volume (D50). D48 rebuilds the compiler, the runtime, the initrd, the kernel and the disk image on the target.
  - The compiler state left by the first compilation (macros, specials) is still present during the second. This is harmless only while nothing in the compiler's source is used before it is defined.
- `unwind-protect` cleanups do not yet defer interrupts (D39). The kernel
  takes timer interrupts and preempts threads (D45), but a switch only runs
  another thread: no handler runs Lisp in the interrupted thread, so nothing
  can run inside a cleanup yet. CLC's `cg-uwp` must set `INTERRUPTS_DISABLED`
  around its cleanups before deferred handlers or `interrupt-thread` exist.
- M5 (D45) is complete through step 5, SMP. Threads run on every CPU under a
  preemptive scheduler (10 ms slices of the 1000 Hz local APIC timer), with
  pseudo-atomic sections, per-thread cons chunks and TLS, and a collector that
  scans every thread. Each thread's stack and values buffer are scanned as
  validated ambiguous roots, not pinned. The APs are started by an INIT-SIPI
  broadcast, and collections stop the world by IPI. The remaining
  simplifications are listed in D45: one kernel lock, one ring with no run
  queues and APs started by broadcast (D51 checks them against the MADT).
  The synchronous TLB shootdown (D70) serves memory regions only; D64's
  guard pages stay lazy.
- M6 (D47) has begun. Threads block on a word (`%wait-word`), and device
  vectors count interrupts that wake them. virtio-net receives by MSI-X, and
  COM1 input arrives through the I/O APIC, routed from the MADT (D51).
  `sleep` blocks. The PS/2 and Hyper-V keyboards interrupt too (D51, D54);
  NVMe (D52) and StorVSC (D53) sit behind the block interface, and LFS
  volumes (D55) mount beside FAT32 ones. Not yet done: level-triggered
  lines. The old
  compiler's storage drivers stay polled. The TLS area is (since D196, 3792)
  slots, not 4064, because CLC's values buffer takes its top 2 KiB.

## 5. Validation record

After each verified implementation step, add a bullet at the top of the file for its area (newest
first, dated):

| File | Covers |
|---|---|
| [validation-kernel-and-compiler.md](decisions/validation-kernel-and-compiler.md) | The specification checks; the kernel, cross-compiler, GC, heap objects and the OS session's evaluator (M0-M4); interrupts and threads (M5) |
| [validation-os-and-devices.md](decisions/validation-os-and-devices.md) | The bootable OS, console, Hyper-V, the data disk, library FASLs, images, the cold and warm loads, keyboards |
| [validation-clc.md](decisions/validation-clc.md) | CLC, the ANSI test suite, self-hosting, genesis |
