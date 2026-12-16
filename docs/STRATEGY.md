# STRATEGY: How to Implement This OS

This document turns the specification set into a build plan: what to build
first, in what order, how each stage is verified, and where the risks are. It
does not repeat design content; it points to it. Citations use the form
`FILE.md N.M`. Read README.md first for the document map.

---

## 1. Strategic Principles

1. **Cross-compile first, self-host second.** The first image is built by a host
   Common Lisp running the cross-compiler (OS.md 1.2). Self-hosting is a
   milestone, not a starting condition.
2. **Emulator before hardware.** Every stage runs under QEMU (UEFI/OVMF,
   `q35`, `-smp`) with a serial console before it touches real hardware.
3. **Smallest vertical slice that proves the ABI.** The first goal is not a
   feature set but one function, compiled, assembled, loaded and executed on the
   target under the real register and object conventions (REGISTERS.md,
   OBJECT-LAYOUT.md).
4. **Freeze ABI early, change it deliberately.** The compatibility hash
   (README.md) and the decision log (DECISIONS.md) make ABI changes explicit.
   Anything that changes a header, register role or layout id is a flag day.
5. **Test the model before the machine.** Collectors, allocators, rings,
   decoders and the FASL loader run first as host-side Lisp code against
   simulated memory, then on the target (section 9).
6. **Reuse what exists.** LAP is the assembler, linker and dumper (LAP.md);
   the host Lisp supplies the reader, printer and development tools until the
   target can.
7. **Every stage ends with a bootable artifact** and a regression test that
   keeps it bootable.

---

## 2. The Dependency Spine

```
 LAP (exists) --> ABI constants --> cross-compiler --> FASL/COFF writer
                                          |                 |
                                          v                 v
                   boot stub + runtime core (SYS-RAW) --> first image
                                          |
          GC + allocator --> threads --> interrupts/HAL --> scheduler
                                          |
                      drivers --> block layer --> filesystem
                                          |
                      self-hosting --> save/restore --> hardening
```

Dependencies between documents:

| Needs | From |
|-------|------|
| object headers, widetags, layouts | OBJECT-LAYOUT.md |
| register roles, calling convention | REGISTERS.md, COMPILER.md 8-9 |
| allocation, barriers, collector | GC.md, THREADS.md 6 |
| symbol table, relocations, loadable code | COFF.md 3-5, FASL.md |
| raw code language | SYS-RAW.md, LAP.md |
| boot, memory discovery | BOOT.md |
| CPU, interrupts, devices | OS.md, HAL.md, DRIVERS.md |
| images | SAVE-RESTORE.md |

---

## 3. Milestones

Each milestone has an exit criterion that can be checked by a script.

**Status (2026-12-09).** The implementation took two compilers: the cross-compiler for a subset
(`compiler.lisp`, M1-M4) and CLC, a compiler for full Common Lisp in Common Lisp (D38). Most
milestones were reached on a narrower path than the one specified; DECISIONS.md records each
deviation.

| Milestone | State |
|---|---|
| M0-M4 | Done. The collector is generational and copying, with cards, weak pointers and finalizers (D136); no immobile space, pinning or weak tables. |
| M5 | Done (D45). Interrupts and the local APIC timer, thread blocks at R13, TLS specials, a preemptive scheduler, then SMP: per-CPU blocks, AP bring-up, stop-the-world by IPI. CLC-QEMU `threads-smp` runs the threads stress test under `-smp 4`. Simplified: one kernel lock, which small vectors, strings and closures bypass through per-thread regions (D63); one ring of threads; APs started by broadcast (checked against the MADT, D51); guard pages unmapped at run time flushed lazily by a TLB generation, no shootdown IPI (D64). |
| M6 | Done (D98). The old OS session's polled drivers (virtio-blk, VMBus/StorVSC, GPT, FAT32; DATA-DISK.md) retired with D97; the kernel keeps the console's output (UART, framebuffer), and since D97 the runtime polls the UART, PS/2 and Hyper-V keyboards itself. Interrupt-driven (D47): virtio-net by MSI-X and COM1 by the I/O APIC, with threads blocking until a device interrupts; in the CLC runtime, virtio-blk by MSI-X (D49), with GPT and read-write FAT32 volumes mounted into CL's file functions (D50). Device interrupts are routed through the MADT's I/O APICs and overrides (D51). The PS/2 keyboard interrupts too (IRQ 1, D51). NVMe by MSI-X under the same block interface (D52), and StorVSC under Hyper-V (D53). The Hyper-V keyboard interrupts too (D54). LFS, the log-structured copy-on-write file system, mounts beside FAT32 (D55, LFS.md). Level-triggered lines: the raw handler masks the pin and the driver unmasks it; PCI INTx (virtio-blk without MSI-X) through the Interrupt Line and the MADT's overrides (D98). AHCI (SATA) disks by MSI (D98). Exit: a listener disk's initrd holds the runtime up to its storage drivers and FAT32; the runtime finds its boot volume (AHCI under QEMU, StorVSC under Hyper-V), mounts it read-only and loads the rest of the runtime, the compiler and Quicklisp from it (D98). |
| M7 | Step 1 done (D48): compiled on the target, the compiler and all 25 warm runtime modules are byte for byte the FASLs the target booted from (CLC-SELFHOST `runtime-build-fixed-point` for the modules, `genesis-disk-fixed-point` for the compiler). Before that, CLC reached a fixed point on the target (D42), and the genesis disk boots the runtime from an initrd (D43). Step 2: the genesis unit and the initrd are rebuilt on the target too (`runtime-build-fixed-point`), and CLC's assembler writes the kernel's EFI image as LAP does. Step 3: the target compiles kernel.lisp and builds the EFI image of the kernel it booted, byte for byte (`kernel-fixed-point`). **Done** (step 4, the bootstrap fixpoint): booted from the self-host disk, the target writes that disk again, byte for byte (`disk-fixed-point`). |
| M8 | Done (D101). The CLC runtime saves an image (`save-lisp-and-die`: its heap and the objects of its units) that a genesis kernel boots in place of the initrd, relinking the code and relocating the heap. It is an LFB1 bundle, not a PE/COFF image with the kernel inside, and needs the kernel it was saved with. The listener disks boot `\djos.core` from any FAT volume, the data disk included, and fall back to the initrd when it doesn't fit (D67). The image carries its kernel: a disk with another kernel starts that one from memory and hands it the image (D68). An image can be one PE file, the kernel with the image as a section, which boots by itself (`save-lisp-and-die :executable t`, D100); an image-only disk holds just that file, built by the host or written by the running system onto a disk (`save-image-disk`, D99). The old session's images restore into a running session (D37). |
| M9 | In part (D44, D102): polled virtio-net with ARP, IPv4, ICMP, UDP, DHCP, DNS and TCP, client and server (listeners, D102), enough to fetch over HTTP and to serve it (`http-serve`, D103); under Hyper-V, NetVSC (D66), so Quicklisp downloads there too. AHCI came with M6 (D98); e1000 and e1000e (D105); xHCI with boot keyboards (D106) and USB 2.0 hubs (D109). Hardening: static space, the arena and DMA buffers no-execute (D107), code read-only and executable, written through an alias (D108); VT-d DMA remapping to the DMA pool (D110), virtio devices included (D111), on by default in the listener (D112), its tables out of devices' reach (D113); the guard-page audit (D114): an overflow ends its thread before the kernel's work on its stack starts, never halfway, and unbounded recursion signals CONTROL-STACK-EXHAUSTED first (D115). |
| M10 | In part: N0 (D119): the PE loader puts a driver image in a memory region, relocates it, binds its imports strictly to the personality's stubs and protects its sections; `DriverEntry` runs with a DRIVER_OBJECT (CLC-QEMU `nt-driver-entry`, a driver LAP assembles). N1 (D120): the bridge: drivers run on a per-thread alien stack outside pseudo-atomic sections, exports written in Lisp (DbgPrint, the pool, IoCreateDevice, IRPs, KeBugCheckEx) collect and unwind safely, a collection runs while another thread is in a driver (CLC-QEMU `nt-bridge`); SEH is still to come. N2 (D121): IRQL is CR8, spin locks, events and semaphores, DPCs, timers, IoConnectInterrupt; a WDM driver serves QEMU's edu device through its MSI, ISR, DPC and event (CLC-QEMU `nt-edu`). |
| M11 | Done: steps 1-9 and the exit (D85-D91). Step 1: the per-CPU blocks, GDTs, TSSs, IST stacks and the IDT are in the entry area at PML4 slot 511, and GS base points there. Step 2: threads run in ring 3 in address spaces of their own, entering through the entry text's alias with SWAPGS and a CR3 switch; CLC-QEMU `ring3-thread`. Step 3: SYSCALL into a Lisp dispatcher, `run-program` loads a static `ET_EXEC` ELF and returns its exit status (`write`, `exit_group`); CLC-QEMU `elf-program`. Step 4: ring 3's XMM state and FS base kept across entries, `GENERIC-USER-COPY`, SMEP and SMAP, descriptors over the mount table, `brk`, anonymous `mmap`; a pinned static busybox runs `cat`, `ls`, `wc`, `sha256sum` and `sh -c` on FAT32 and LFS volumes (CLC-QEMU `busybox-on-volumes`, `ring3-state-preserved`). D85's four steps are built. Step 5 (D86, proposed): mappings kept in Lisp and filled on first touch, ring-3 exceptions handled in Lisp (demand faults, or the process ends with SIGSEGV, SIGILL or SIGFPE), real `munmap`/`mprotect`, `process-kill`, and every frame of an ended process back in the pool (CLC-QEMU `process-lifetime`). Step 6 (D87, proposed): `clone` threads, futexes, sleeps, signals with handlers, masks, alternate stacks and delivery on the way out to ring 3, TLB shootdowns at unmap and protect, epoll and eventfd; a static Go program (goroutines, channels, its collector, timers, asynchronous preemption) runs under `-smp 4` beside Lisp threads and their collections (CLC-QEMU `go-program`, `threads-and-signals`). Step 7 (D88, proposed): `ET_DYN` images at fixed bases, the `PT_INTERP` loader from the program's root (`run-program :root`), file-backed private `mmap` filled on first touch; Alpine's musl busybox and `apk` (libapk, libcrypto, libssl, libz) and Ubuntu's glibc coreutils and bash run from a FAT32 volume that is their root (CLC-QEMU `dynamic-programs`, `glibc-programs`). Step 8 (D89, proposed): `fork` with copy-on-write address spaces over frame reference counts in the kernel, `execve` on the running thread, `wait4`, pipes, close-on-exec, `/dev/null`, `/dev/tty`, `/proc/self`, process groups; busybox `sh` runs a script with pipelines, redirections, subshells, command substitution, background jobs and `wait` (CLC-QEMU `shell-scripts`). Step 9 (D90, proposed): PCIDs cached per CPU and checked against the TLB generation, and a global entry area (CLC-QEMU `system-call-cost`; no CPU model here offers the guest PCID); files read and written by range through new volume handler operations, one open file per path for every process (CLC-QEMU `large-files`: a 300 MiB file on a 191 MiB heap); frames above 4 GiB identity-mapped for the frame pool (CLC-QEMU `high-frames`). M11's exit (D91, proposed): the console as a terminal for programs, `run-program :terminal t`, a line discipline run by an input thread (echo, erase, Ctrl-C to the foreground group, raw mode), `poll`; the listener runs busybox `sh` interactively (CLC-QEMU `interactive-shell`). |

### M0. Tooling baseline
- Load LAP in the host Lisp; run its test suite (LAP.md 13).
- Add the LAP extensions needed first (sections, relocation kinds, `:data`
  forms: LAP.md 12.1-12.4).
- Create the **constants module**: one Lisp file generating every ABI number
  (widetags, offsets, spaces, vectors) from the specs, used by the compiler,
  the runtime core and the tests (README.md, SYS-RAW.md 8.3).
- **Exit:** a golden-bytes test for every SYS-RAW intrinsic that will be used in
  M2 (SYS-RAW.md 6).

### M1. Cross-compiler for a subset
- Host-side compiler: reader/macroexpansion by the host, IR1/IR2 for a minimal
  Lisp (integers, conses, symbols, closures, `labels`, `tagbody`, `catch`
  deferred) with VOPs for fixnum, cons and control (COMPILER.md 3-7).
- Emits FASLs as COFF (FASL.md 2-3), with the symbol table and fixups
  (COFF.md 3-5).
- **Exit:** compile `(defun f (x) (+ x 1))`, disassemble it with LAP, and match
  expected bytes; round-trip the FASL through `dump-coff-file` (LAP.md 10).

### M2. Boot stub and runtime core (no GC)
- UEFI loader and boot info (BOOT.md 2-3); long-mode entry; static space,
  immobile space and arena reserved (BOOT.md 4-6); card table initialised
  (BOOT.md 5).
- Runtime core in `SYS-RAW`: runtime vector, `panic`, UART output, bump
  allocator with no collection (OS.md 2; GC.md 3.2).
- Loader that reads a FASL, places code in immobile space and applies
  relocations (FASL.md 7).
- **Exit:** QEMU boots, loads a FASL containing `f`, calls it, prints the
  result on the serial port. This is the first proof that the full chain works.

### M3. Object system and the basic runtime
- Layouts, instances, symbols, packages, fdefns, `funcall` through fdefns
  (OBJECT-LAYOUT.md); the standard ABI for full calls, multiple values and
  `&rest` (COMPILER.md 8-9).
- Enough of the CL kernel to cold-load: lists, sequences, strings, numbers,
  printer, reader, `defstruct`, conditions, a minimal CLOS (the compiler
  can start with host-built structures in the image).
- Cold-load set and ordering (BOOT.md 8).
- **Exit:** a REPL on the serial console evaluates expressions using
  compiled code only (the evaluator compiles each form).

### M4. Garbage collector
Build in this order, each with the sim tests of section 9:
1. Stop-the-world copying of a single generation without barriers
   (GC.md 6, 9).
2. Card marking and the biased R12 table (GC.md 4; REGISTERS.md 2); verify
   every store path including compiler-emitted barriers (COMPILER.md 5.3).
3. Generations and promotion policy (GC.md 5, 6).
4. Immobile-space mark/sweep (GC.md 6.9).
5. Pinning, weak objects, finalizers (GC.md 8). GC.md 11 gives a suggested
   implementation order that this list follows.
- **Exit:** a stress program allocating and mutating 10x the arena runs for an
  hour under `-smp 1` with a heap verifier after every collection.

### M5. Threads and interrupts
- Thread block, TLS, stacks, pseudo-atomic (THREADS.md 2-6).
- GDT/IDT/TSS, entry stubs, context frame, exception delivery (OS.md 4).
- HAL phases H0-H3: APIC, timer (HAL.md 3.1, 6, 7).
- Scheduler on one CPU, then SMP; locks; IPIs and stop-the-world GC
  (OS.md 6-8; GC.md 9.1; THREADS.md 7).
- **Exit:** N threads allocate and run under preemption with the collector
  stopping them via IPI; `-smp 4` clean under the stress test.

### M6. Devices and storage
- HAL H4-H7, then DRIVERS.md priorities P0: UART, framebuffer, PS/2, virtio-blk,
  NVMe (DRIVERS.md 5-10).
- Block layer, GPT, read-only FAT32, then LFS (OS.md 11, DRIVERS.md 14).
- **Exit:** boot from a disk image, read the cold-load FASLs from the boot
  volume instead of the loader's memory, mount LFS, read and write files.
- **Ahead of M5 and M6:** the data-disk track (DATA-DISK.md 11) builds a
  polled block layer, virtio-blk, read-write FAT32, VMBus and StorVSC on the
  console kernel, so files can move between Windows and DJOS early. M6 then
  makes those drivers interrupt-driven and reuses the FAT32 driver read-only
  for the boot volume.
- **Reached (D98):** there is no cold load since D97, so the exit is read as the
  warm modules: a listener disk's initrd keeps genesis's modules up to FAT32, and
  the rest are files on the boot volume, which the runtime mounts read-only.

### M7. Self-hosting
- Run the compiler, LAP and the CL kernel on the target; build the next
  image on the target and compare with the host-built one
  (OS.md 1.2; LAP.md 12.10, 13 for the fixpoint test).
- **Exit:** the **bootstrap fixpoint**: the target-built image equals the
  image the target was running (modulo timestamps and addresses recorded in
  the manifest).

### M8. Save and restore
- Dump a running image as PE/COFF and restore it (SAVE-RESTORE.md 2-4), including
  rebuild of hardware state (HAL.md 13, DRIVERS.md 16).
- **Exit:** save, reboot, restore, run the test suite; the saved image
  restores at a different `ARENA_BASE` (SAVE-RESTORE.md 4).
- **Reached (D101):** `ARENA_BASE` is a constant compiled into every unit, so the exit is read as a
  restore on another memory size, where generation 3 and the DMA pool lie elsewhere and genesis
  reports the heap's and the code's moves. The restored executable image runs every corpus with EVAL
  and matches SBCL (CLC-QEMU `m8-exit`).

### M9. Network, USB, hardening
- virtio-net and TCP/IP, xHCI/HID, AHCI, e1000 (DRIVERS.md 8, 11-13).
- Hardening: immobile code mapped R-X (OS.md 9), IOMMU investigation
  (HAL.md 17), guard-page audit (OS.md 4.6).
- **Exit:** the system boots on at least two real machines and serves a
  network request.

### M10. Windows driver support (optional, after M6)
- PE loader, ABI bridge and the NT personality tiers T0-T5, in the order
  N0-N7 of WINDRV.md 12.1.
- **Exit:** an unmodified vendor NIC driver and a storage miniport run
  alongside the native drivers and pass the same differential tests
  (WINDRV.md 12.2).

### M11. Foreign programs: Linux ELF executables (after M5, M6)
Unmodified x86-64 Linux programs run in ring 3, each in an address space of its own, beside the
Lisp system, which stays in ring 0 (D24 as amended by D85). Each step ends in a test the suite
runs. Steps 1-4 are D85's; every later step takes its own decision first.

**Test programs.** DJOS itself stays free of C, but the test programs are foreign by definition.
- Steps 2-3: the host writes minimal ELF files itself, from code assembled by clc-asm (a portable
  ELF writer beside `disk-image.lisp`), so the early steps need no toolchain.
- From step 4: pinned, checksummed static binaries (busybox linked with musl, a small Go program)
  fetched into `build/` when missing, the way `clc-quicklisp.lisp` fetches Quicklisp.
- From step 7: dynamically linked binaries and their libraries from a pinned distribution
  root filesystem, on a data disk.

1. **Entry area** (D85 step 1). GS base, the GDT, the TSS and the IDT move to the shared PML4 slot
   511, and everything still runs in ring 0.
   - **Exit:** the full suite (`--selfhost`) passes unchanged.
2. **A ring-3 thread** (D85 step 2). Ring-3 descriptors; CPL checks and `swapgs` in `:irq-common`
   and `:isr-common`; RIP range tests limited to ring-0 frames; the runlight read from the CPU's
   current thread; exit to ring 3 through the entry stack; the collector skipping user frames.
   - **Exit:** a CLC-QEMU test runs a hand-assembled ring-3 loop under `-smp 2` while Lisp threads
     allocate. The loop is preempted, parked by collections and its registers stay unchanged; a
     #GP or #PF in it ends only that thread.
3. **System calls and a static ELF** (D85 step 3). SYSCALL entry and exit, the Lisp dispatcher, an
   ELF loader for `ET_EXEC` (`PT_LOAD` segments, a zeroed `.bss`, the initial stack with argv,
   envp and auxv), `write` and `exit_group`; `run-program` returns the exit status to Lisp.
   - **Exit:** a host-written ELF prints a line on the console and its exit status reaches the
     listener.
4. **Files and memory** (D85 step 4). `GENERIC-USER-COPY`, CR4.SMEP and CR4.SMAP; descriptors on
   CL streams (`openat`, `read`, `write`, `close`, `lseek`, `fstat`, `getdents64`); `brk`;
   anonymous `mmap` and `munmap`; `arch_prctl` for the FS base, saved and restored at every thread
   switch; `uname`, `getpid`, `clock_gettime`, `getrandom`.
   - **Exit:** static busybox runs `cat`, `ls`, `wc` and `sha256sum` on files of a mounted FAT32
     and LFS volume, and the output matches the host's.
5. **Faults and process lifetime.** Demand-filled anonymous memory; `mprotect`; a fault the
   program does not handle ends it with the matching status (SIGSEGV, SIGILL, SIGFPE); ending a
   process from Lisp; every frame and page-table page of an ended process goes back to the frame
   pool.
   - **Exit:** 1,000 short-lived processes run in a row, some faulting, and the frame pool's free
     count is back where it started.
6. **Threads and signals.** `clone` with `CLONE_VM` and `CLONE_THREAD`, `set_tid_address`,
   `futex` (wait, wake, requeue) on top of `%wait-word`, `exit`; `rt_sigaction`,
   `rt_sigprocmask`, `sigaltstack` and delivery on the way out to ring 3 (signal frame,
   `rt_sigreturn`); `tgkill`, `nanosleep`, `sched_yield`, `sched_getaffinity`; timers for the Go
   runtime's preemption signal.
   - **Exit:** a static Go program (goroutines, channels, its own collector, timers) runs to
     completion under `-smp 4`, alongside Lisp threads and their collections.
7. **Position-independent and dynamically linked programs.** `ET_DYN` executables loaded at a
   chosen base; `PT_INTERP` (the dynamic loader) loaded from a volume, with `AT_BASE`, `AT_PHDR`,
   `AT_ENTRY` in the auxiliary vector; file-backed private `mmap` with copy-on-write pages (D72's
   mapped files are whole-file and shared, so this needs a decision); `PT_GNU_STACK` and
   `PT_GNU_RELRO` honoured.
   - **Exit:** dynamically linked programs from the pinned distribution (glibc and musl) run from
     the data disk.
8. **Processes.** `fork` with copy-on-write address spaces, `execve`, `wait4`, `pipe2`, `dup3`,
   `chdir`, `getcwd`, process groups as far as a shell needs them, `/dev/null`, `/dev/tty` on the
   console, a minimal `/proc/self` (`exe`, `maps`, `fd`).
   - **Exit:** busybox `sh` runs a script with pipelines, redirection, subshells and `wait`, and its
     output matches the host's.
9. **Performance and limits.** PCID and global pages for the entry area, so a crossing no longer
   flushes the TLB; a block-level read and write in the volume handler protocol (partial reads,
   two descriptors on one file, `O_APPEND`); frames above 4 GiB through slot 64.
   - **Exit:** a system-call round trip (`getpid`) costs under a set number of cycles, measured by
     the suite; a program reads a file larger than the free heap.

- **Exit for M11:** steps 1-9 pass in one run of the suite, and the listener runs busybox `sh`
  interactively on the console.

---

## 4. Build Order Within the Runtime Core

The runtime core is small and has strict internal dependencies. Build in this
order (OS.md 2, SYS-RAW.md 6):

1. emergency UART output and `panic` (needed to debug everything else);
2. memory map and region setup from the boot info (BOOT.md 3-4);
3. card table and the write barrier test (BOOT.md 5; GC.md 4);
4. bump allocator, then `alloc_slow` with region management (GC.md 3);
5. IDT/exception stubs with a register-dump handler (OS.md 4.2, 14);
6. thread block for the initial thread (THREADS.md 2-3, 10);
7. runtime vector fully populated (OS.md 2.1);
8. interrupt controllers and timer (HAL.md 6-7).

Rule: **diagnostics before function.** A faulting boot that prints a register
dump and a backtrace over serial is worth more than any feature.

---

## 5. Choosing What to Defer

Defer, with the stated consequence:

| Deferred | Consequence | Revisit |
|----------|-------------|---------|
| Concurrent/incremental GC | stop-the-world pauses grow with heap | after M9 |
| AML interpreter | no laptop power buttons, EC devices | after M9 (HAL.md 17) |
| IOMMU | VT-d to one domain only (D110-D112): no AMD-Vi, no interrupt remapping | hardening (DRIVERS.md 18) |
| Tickless scheduler | idle wakeups | after M5 (OS.md 6.7) |
| Full CLOS/MOP dispatch optimisations | slower method calls | after M3 |
| Packed virtqueues, NVMe SGL, multiqueue net | throughput | after M6 |
| `eval` of arbitrary source at boot beyond REPL needs | none | M3 |

Do **not** defer: the heap verifier, the symbol table in COFF format, the
compatibility hash, golden-byte tests, and the serial console. These are
what make the rest debuggable.

---

## 6. The Development Loop

```
 edit Lisp source (host) --> host SBCL/other CL --> cross-compile
     --> FASLs (COFF) + runtime core --> image builder --> disk image
     --> QEMU (serial -> terminal, GDB stub, -d int) --> test report
```

- **Image builder:** a host function that links the boot stub, runtime core
  and cold-load FASLs into a disk image with an ESP (BOOT.md 2; LAP.md 7).
  Build time target: under 60 s for incremental builds.
- **Debugging:** QEMU's GDB stub with a script that understands the object
  layout (tag bits, headers, layouts); `dump-coff-file` for artifacts
  (LAP.md 10); LAP's disassembler for crash addresses (LAP.md 9).
- **Heap inspection:** a host-side tool that reads a memory dump (or a saved
  image) and walks it using OBJECT-LAYOUT.md rules; this tool doubles as the
  heap verifier's second implementation.
- **Reproducibility:** a build is a pure function of source and constants;
  images carry the compatibility hash and a manifest (README.md,
  SAVE-RESTORE.md 2).

---

## 7. Staffing by Track

If more than one person works in parallel, the specs allow these tracks with
narrow interfaces:

| Track | Documents | Interface to others |
|-------|-----------|---------------------|
| Compiler and assembler | COMPILER.md, SYS-RAW.md, LAP.md, FASL.md, COFF.md | the ABI constants module; FASL format |
| Runtime and GC | GC.md, OBJECT-LAYOUT.md, THREADS.md, REGISTERS.md | allocation and barrier contract; thread block |
| Boot, HAL, OS core | BOOT.md, OS.md, HAL.md | runtime vector; per-CPU block |
| Drivers and storage | DRIVERS.md, OS.md 10-12 | `DEVICE-DRIVER` protocol; block device protocol |
| Images and tools | SAVE-RESTORE.md, tools of section 6 | COFF section definitions |

Integration points are checked by the constants module and the compatibility
hash, not by prose agreement.

---

## 8. Risk Register

| Risk | Impact | Mitigation |
|------|--------|------------|
| GC bugs corrupt memory in rare interleavings | silent crashes | heap verifier after each GC; deterministic simulation (section 9); stress under all card/generation combinations |
| A missed write barrier | lost old-to-young pointer | compiler emits barriers from one VOP template (COMPILER.md 5.3); verifier checks every old-space pointer into young space is on a dirty card |
| Pseudo-atomic and interrupts interact incorrectly | allocation races | one implementation in THREADS.md 6 / OS.md 5.2; interrupt-injection tests at every instruction of the sequence |
| ABI drift between compiler and runtime | mysterious crashes | single constants module; compatibility hash checked at load (README.md) |
| Spec errors in this document set (written without an implementation) | wasted work | each milestone starts by reading the relevant spec critically and logging fixes in DECISIONS.md |
| Hardware differences (APIC, timers, ACPI quirks) | boot failures on real machines | QEMU matrix first, then two reference machines; HAL.md 4, 11 fallbacks |
| Debuggability of an OS written in itself | slow progress | serial console, panic dumps, GDB scripts, host-side model tests |
| Vendor driver compatibility (WINDRV.md): structure layouts, exports, hostile or buggy drivers in a single address space | crashes, corruption | off by default; trusted-only; import census; containment path (WINDRV.md 9.4) |
| Scope creep (networking, GUI, POSIX) | no usable core | milestone exit criteria; deferral table (section 5) |
| LAP gaps (instructions, relocation kinds) | blocked codegen | extensions listed in LAP.md 12 land first, with golden tests |

---

## 9. Verification Strategy

### 9.1 Layers
1. **Unit tests on the host**: LAP (existing), compiler passes, FASL
   reader/writer, layout and header encode/decode.
2. **Model tests**: the collector, allocator and card table running on a
   simulated address space in Lisp, with randomly generated object graphs and
   mutation sequences, checking that reachable graphs are preserved. The same
   code is then compiled for the target, so the model and the product share
   algorithms.
3. **Emulator tests**: QEMU boots with a test image that prints TAP lines over
   serial; CI parses them. Matrix per DRIVERS.md 17 and HAL.md 16.
4. **Hardware tests**: nightly or manual runs on reference machines.

### 9.2 Always-on checks in debug builds
- heap verifier after every GC (old-to-young pointers on dirty cards, no
  pointers into free space, headers well-formed);
- barrier checker: shadow remembered set compared with the card table at
  GC time;
- stack canaries and guard pages (THREADS.md 5; OS.md 4.6);
- lock-order checking (OS.md 7);
- register-convention checker in the compiler's emitted code (R12/R13
  preserved: REGISTERS.md 2).

### 9.3 Compliance with the specs
Each document gets an **conformance list**: the checkable statements it makes
("header size is 8 bytes", "stop IPI is vector 0xF0"). A script extracts
these into tests where possible. Disagreements are resolved by updating the
spec and DECISIONS.md, never silently.

---

## 10. Documentation Discipline

- Any design change is made in the relevant `.md` **and** logged in
  DECISIONS.md with problem, decision and rejected alternatives.
- Citations of the form `FILE.md N.M` are validated by a script in CI
  (the project's check script); a renamed section breaks the build.
- Every milestone ends with a short report appended to the validation record
  in DECISIONS.md: what was built, what deviated from the specs, what was
  learned.

---

## 11. Immediate Next Actions

1. M9: server-side TCP (D102), a small HTTP server (D103) and a lock per interface (D104) are
   built, an e1000 driver (D105) and USB keyboards through xHCI (D106); the heap is no-execute
   (D107) and code is read-only and executable (D108). USB 2.0 hubs (D109). VT-d confines DMA to the
   pool (D110-D113). The guard-page audit is done (D114), and a stack overflow is a Lisp condition
   (D115). Next, boots on real machines.
2. M8 is done (D99-D101). Later, perhaps: the heap and the units as sections of their own, mapped in
   place (SAVE-RESTORE.md 3) instead of relinked; an ARENA_BASE chosen at boot.
3. Done: every run-time unmap is a synchronous TLB shootdown (D70, D116), the guard pages of new
   thread areas included. Freeing heap or DMA pages, should anything ever do it, must call
   `:tlb-shootdown` before the pages are reused.
4. Split the rest of the kernel lock (DMA pool, page tables) only if a workload shows contention.
   Measured under `-smp 4` (D63): small objects no longer take it, and large objects are limited by
   memory bandwidth, not the lock. (Quicklisp: `quickload` compiles natively, and with
   `ql:use-volume` loads alexandria from an LFS volume in 2.2 s: D59, D61, D62.) Measured again
   (D117, CLC-QEMU `kernel-lock-contention`): regions and processes did contend, because each TLB
   shootdown waited out a fixed millisecond. With that fixed, waits outside collections are 3-6% of
   the CPUs' time, so the lock stays whole.
5. After M11: D90's PCID path on a CPU that offers it. Job control (D92) and shared file pages
   (D93, programs' own segments included) are built. `test-hyperv-pcid.ps1` runs it in a 4-CPU
   Hyper-V VM, but this repository's host (an AMD Ryzen) gets no PCID under Hyper-V either (WSL 2's
   guest sees `invpcid` but not `pcid`). It still needs an Intel host's Hyper-V, or real hardware.
   That VM found the boot heap overflowing into static space and no room for processes (D118, fixed).
6. Win32 console programs run in ring 3 (D122): the Tiny C Compiler's official `tcc.exe` compiles C
   on DJOS, runs it in memory and writes executables that DJOS runs too (CLC-QEMU `tcc-program`).
   Next for them, perhaps: SEH (shared with M10's drivers), threads, console input.
7. Win32 GUI programs run in ring 3 (D123): Wine's Minesweeper draws its window on the screen and
   plays with injected clicks and keys (CLC-QEMU `winemine-program`), and with a PS/2 mouse (D124,
   CLC-QEMU `ps2-mouse-winemine`). Next: dialogs and the system's controls, menus that open, a USB
   tablet or Hyper-V's synthetic mouse.

---

## 12. Cross-References

- README.md: document map, constants, compatibility hash.
- DECISIONS.md: decision log and validation record.
- OBJECT-LAYOUT.md, REGISTERS.md: data and register conventions.
- GC.md 3-6, 9; THREADS.md 2-7: allocation, collector, threads.
- COFF.md 3-5, FASL.md 2-3, 7: symbols, relocation, loading.
- BOOT.md 2-8, 10: boot sequence and cold load.
- SAVE-RESTORE.md 2-4: images.
- OS.md 1.2, 2, 4-9, 11: bootstrap, runtime core, interrupts, scheduling, storage.
- HAL.md 3.1, 6, 7, 13, 16, 17; DRIVERS.md 5-17: hardware layer and drivers.
- COMPILER.md 3-9, SYS-RAW.md 6, LAP.md 7, 9, 10, 12, 13: toolchain.
