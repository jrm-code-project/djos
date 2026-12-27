# Decisions D119-: NT Drivers

Part of the decision log; [DECISIONS.md](../DECISIONS.md) is the index and states the rules.

Windows kernel drivers on DJOS (STRATEGY.md M10, WINDRV.md): the PE loader, the bridge between
the Microsoft x64 convention and the system's, and the NT personality, in the order N0-N7 of
WINDRV.md 12.1.

## D119. N0: the PE loader puts a driver in a memory region, and leaf stubs written as machine code serve its first imports (WINDRV.md 3, 12.1; D70, D107, D108)
**Problem.** M10's first step (N0) is a PE loader with relocation and import resolution against a
stub table, which loads a test driver and runs its `DriverEntry`. WINDRV.md 3.2 puts images in a
"foreign region" of immobile space, mapped RWX at first. DJOS has no immobile space, and since D107
and D108 no memory is both writable and executable: code is read-only and executable, data is
no-execute.

**Decision.** Runtime file `clc-runtime/nt.lisp`, the last warm module.
- **The image lives in a memory region (D70).** `nt-load-image` makes a region of the image's
  `SizeOfImage` (4 KiB pages, a guard page after it) and copies the headers and each section's raw
  data to its RVA. It applies the base relocations (`DIR64`, `HIGHLOW`, `ABSOLUTE`; anything else
  is refused) for the region's address, which is the image base: the preferred base is ignored.
  Then it binds the imports. Last, it protects the headers read-only, and each section by its
  characteristics with `protect-memory-region`: `MEM_EXECUTE` read and execute, `MEM_WRITE` read
  and write, else read-only. So code is never writable, and data never executable.
- **Strict imports (WINDRV.md 3.4).** An import, by name or by ordinal, resolves against
  `*nt-exports*` (module names compared without case, export names with it). If any import is
  missing, the image is not loaded: `nt-load-error` names every missing `module!name`, and the
  region is destroyed.
- **N0's exports are leaf stubs (WINDRV.md 4.3) written as machine code.** They sit in one region,
  made read and execute once written:
  - `DbgPrint` records its format string's address in a log that `nt-debug-messages` reads;
  - `RtlInitUnicodeString`;
  - `KeGetCurrentIrql` answers PASSIVE_LEVEL.

  The same region holds a call-out stub and a dispatch routine that refuses every request
  (`STATUS_INVALID_DEVICE_REQUEST`). No Lisp runs on a driver's behalf yet.
- **The call-out.** `nt-call` passes up to four integer arguments in RCX, RDX, R8 and R9 through a
  stub that aligns RSP to 16 and leaves the 32 bytes of shadow space. It returns RAX's low 32 bits.
  The driver runs on the calling thread's stack, inside the `%lap`'s pseudo-atomic section, so no
  collection starts while it runs. That is right only for short calls into leaf stubs; the alien
  stack and thread states are N1.
- **The DRIVER_OBJECT.** `nt-start-driver` builds it in a region, in Windows 10 1809's layout
  (WINDRV.md 5.3): type 4, size #x150, `DriverStart` and `DriverSize`, a `DRIVER_EXTENSION`, the
  name `\Driver\NAME`, `DriverInit`, and 28 `MajorFunction` entries at the refusing routine. It
  also builds the registry path `\Registry\Machine\System\CurrentControlSet\Services\NAME` as a
  UNICODE_STRING, then calls `DriverEntry` with both.
- **The test driver is assembled by LAP.** LAP's PE writer gained the NATIVE subsystem; native
  images keep their relocations, as EFI images do. CLC-QEMU `nt-driver-entry` (clc-programs.lisp,
  `nt-test-driver`) builds the driver from LAP code, LAP's import section for ntoskrnl.exe and a
  `.reloc` section with one DIR64 entry. The sections are `.text`, `.rdata`, `.data`, `.idata` and
  `.reloc`.

**Not yet.**
- INIT sections are not discarded.
- The load configuration's security cookie is not set.
- Delay imports, `.pdata` and SEH are not handled.
- Support libraries are not loaded as dependencies.

**Alternatives.**
- *Code memory from `:code-allocate` (D108).* Its 2 MiB pages are read and execute as a whole, but
  a PE image interleaves code and data at 4 KiB granularity.
- *A writable and executable foreign region, as WINDRV.md 3.2 allowed at first.* It would undo
  D107 and D108 for exactly the code DJOS trusts least.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D120. N1: the bridge. A driver runs on its thread's alien stack, and exports written in Lisp are reached by returning to the Lisp that entered the driver (WINDRV.md 4, 5.2, 7, 12.1; D45, D73, D79, D119)
**Problem.** N0 ran a driver on the Lisp thread's own stack, inside one pseudo-atomic section, with
only machine-code exports.
- A real driver calls exports that must run Lisp: allocation, locks, devices. Lisp can collect,
  so the driver cannot stay inside a pseudo-atomic section.
- A collection must not scan the driver's frames, which hold arbitrary words (WINDRV.md 7).
- A driver keeps its own values in R12 and R13, which Lisp relies on (WINDRV.md 4.2).
- WINDRV.md 4.3's export stub calls Lisp from the driver's side, which needs the Lisp function
  in a place the stub can reach and the collector updates. Every static root slot is taken.

**Decision.**
- **The alien stack and `:foreign-sp`.**
  - Each thread's first `nt-call` gives it an alien stack: a 128 KiB memory region (D70), above
    the guard page that follows the region before it.
  - The stub ENTER stores the Lisp RSP in thread field `:foreign-sp` (#x68, until now the unused
    `:gc-inhibit`) and switches RSP. It calls the driver function with RSP aligned to 16 and 32
    bytes of shadow space.
  - When the function returns, ENTER reloads R13 (the CPU's `:current-thread`, through GS) and
    R12 (interrupt field `:card-base`), then the Lisp RSP, and clears `:foreign-sp`.
  - The driver runs outside any pseudo-atomic section: it can be preempted, moved to another CPU
    and parked like any thread.
  - A collection scans a parked thread's stack from `:foreign-sp` when that is not 0, instead of
    from its saved context. The driver's frames are never scanned.
  - Interrupt paths find the thread through GS, never through R13, so a driver's R13 does them no
    harm.
- **A Lisp export returns to the Lisp that entered the driver.** Its stub is `mov eax, index;
  jmp EXPORT-COMMON`. EXPORT-COMMON:
  - pushes the driver's callee-saved registers and FXSAVEs its x87/SSE state (MXCSR and
    XMM6-XMM15 included) on the alien stack;
  - stores the index and RCX, RDX, R8 and R9 below them: that is the export frame;
  - reloads R12, R13 and R15, switches back to the Lisp RSP, clears `:foreign-sp`, and returns
    from the ENTER (or RESUME) that started the driver. The value is the frame's address plus 1;
    a driver function's return gives its 32-bit result times 2 instead.

  Then:
  - `%nt-run` calls the export's function with the frame. It reads arguments with
    `nt-argument`: the first four from the frame, the rest from the driver's stack.
  - RESUME saves the Lisp RSP in `:foreign-sp`, switches to the frame, FXRSTORs, pops the
    driver's registers and returns the result in RAX.

  This needs no root for a dispatcher: the export's function is found in a Lisp vector, on the
  Lisp side. The export runs as ordinary Lisp on the thread's own stack, where the driver was
  entered, so it may allocate, collect, take locks and signal.
  - A driver that Lisp calls meanwhile (`nt-call` inside an export, as IoCallDriver will) runs
    on the alien stack below the frame (`*nt-frame*`, bound per thread).
  - A condition that unwinds past the driver abandons its frames. The alien stack is simply
    reused.
- **Faults in driver code.** A page fault in the region window taken while `:foreign-sp` is not
  0 does not go to the Lisp fault entry (D73). That entry would run Lisp on the alien stack with
  the driver's R13. D79 treats it like any other fault: the thread ends (thread 0 halts).
- **Golden bytes.** The stubs (ENTER, RESUME, EXPORT-COMMON and the leaf exports memcpy, memmove,
  memset, the PASSIVE_LEVEL IRQL and the refusing dispatch routine) are byte lists in nt.lisp.
  CLC test `nt-bridge-golden-bytes` checks them against their LAP source in clc-programs.lisp
  (`nt-bridge-lap`), as WINDRV.md 12.2 asks.
- **T0's first exports.**
  - `DbgPrint` and `DbgPrintEx`: a printf of their own with flags, width, precision, `*` for either, sizes `h l ll I64
    I32 w z` and conversions `d i u x X o p c s S Z %`. The messages go to `nt-debug-messages`,
    and to `*nt-debug-output*` when set.
  - `ExAllocatePoolWithTag`, `ExAllocatePool`, `ExAllocatePool2` (zeroed unless
    POOL_FLAG_UNINITIALIZED), `ExFreePoolWithTag` and `ExFreePool`. The pool is a first-fit list
    over 4 MiB read-write regions, 16-byte blocks, coalesced on free. Freeing something that is
    not a block is bug check BAD_POOL_CALLER. `nt-pool-blocks` lists the blocks.
  - `KeBugCheckEx` signals `nt-bugcheck` (WINDRV.md 6.6, 9.4).
  - `IoCreateDevice` (a DEVICE_OBJECT from the pool, linked into the driver's list, named in
    `nt-devices`), `IoDeleteDevice` and `IofCompleteRequest`.
  - `RtlCopyUnicodeString`, `RtlEqualUnicodeString`, `RtlCompareMemory`, `RtlMoveMemory`.

  On the Lisp side: `nt-device-control` sends an IRP_MJ_DEVICE_CONTROL IRP (METHOD_BUFFERED), and
  `nt-unload-driver` calls DriverUnload. `nt-define-export` adds an export written in Lisp.
- The personality's per-boot state is in `*boot-state*`.

**Not yet.**
- The SEH dispatcher, which WINDRV.md 12.1 puts in N1, is left for its own step: it needs
  `.pdata` unwinding.
- IRQL, spin locks, DPCs and dispatcher objects are N2.
- Completion routines are not called.
- WINDRV.md 4.4's 64 KiB budget below the call-out is the alien stack's size instead.
- A thread's alien stack is not freed when the thread ends.
- The layouts of DEVICE_OBJECT, IRP and IO_STACK_LOCATION are written from the public headers'
  1809 offsets, not yet checked against a driver Windows built (N3).

**Alternatives.**
- *WINDRV.md 4.3's stub calling a Lisp dispatcher.* It needs a function the collector keeps up to
  date at a fixed address (no static root slot was free), and Lisp frames below a stub frame on
  the Lisp stack.
- *Running drivers on the Lisp stack and scanning it ambiguously.* Ambiguous roots are rewritten
  when they designate an object start: a driver's integer that happened to be one would be
  changed under it.
- *Keeping the driver inside a pseudo-atomic section* (N0). No export could collect, and a
  driver that waits would stop every collection.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D121. N2: IRQL is CR8; dispatcher objects wait on their SignalState word; DPCs, timers and interrupts are served by the personality's threads (WINDRV.md 6.2-6.4, 12.1; D45, D47, D120)
**Problem.** N2 asks for IRQL, spin locks, DPCs, interrupts, timers and dispatcher objects, with a
WDM driver serving an emulated device. On x64, drivers do not import their IRQL calls.
`KeGetCurrentIrql`, `KeRaiseIrql` and `KeLowerIrql` are inline functions that read and write CR8
(the local APIC's task priority). So IRQL cannot be a variable of the personality's: a real driver
would never see it.

**Decision.**
- **IRQL is CR8.**
  - In the timer interrupt, the kernel does not preempt a thread while CR8 is 2 or more. The
    slice stays used up, so the next tick tries again.
  - A stop for a collection still parks such a thread. Parking spins in place on the same CPU and
    resumes the same thread, so no other thread runs there meanwhile. A spinning thread at
    DISPATCH_LEVEL therefore never holds up a collection.
  - Device vectors (49-239) are masked by the TPR's class, as DIRQLs are on Windows. The timer
    (#xF8) and the IPIs (#xF0-#xF2) are class 15.
  - `:thread-exit` sets CR8 back to 0, so a driver that faults at a raised IRQL does not leave its
    CPU unpreemptible.
  - ENTER takes the IRQL a function runs at (in RBX). It returns the CR8 the function returned at,
    and a mismatch is bug check #x4A.
  - EXPORT-COMMON keeps the driver's CR8 in the export frame (the slot that was padding) and runs
    the Lisp at PASSIVE_LEVEL. RESUME restores it.
  - Leaf stubs: `KeGetCurrentIrql`, `KfRaiseIrql`, `KeRaiseIrqlToDpcLevel`, `KeLowerIrql`,
    `KfLowerIrql`.
- **Spin locks** are bit 0 of the KSPIN_LOCK word (`lock bts`, then spinning on a plain read).
  Leaf stubs: `KeAcquireSpinLockRaiseToDpc` and `KeReleaseSpinLock` (raise to 2, restore),
  `KeAcquireSpinLockAtDpcLevel`, `KeReleaseSpinLockFromDpcLevel`,
  `KeTryToAcquireSpinLockAtDpcLevel`.
- **Dispatcher objects** keep their state in the DISPATCHER_HEADER's SignalState (the 32-bit word
  at +4).
  - `KeSetEvent`, `KeResetEvent`, `KeClearEvent`, `KeReadStateEvent` and `KeReadStateTimer` are
    leaf stubs (an XCHG). So they are safe at any IRQL, from an ISR too.
  - `KeWaitForSingleObject` (Lisp) satisfies a wait by type:
    - notification events and timers (0, 8): signalled while not 0;
    - synchronization events and timers (1, 9): CAS to 0;
    - semaphores (5): CAS down by one.

    Otherwise it blocks on that word with `%wait-word` (D47), in waits of at most 10 ticks.
    It honours the PLARGE_INTEGER timeout (relative or absolute 100 ns units) and gives
    STATUS_TIMEOUT.
  - Also: `KeInitializeEvent`, `KeInitializeSemaphore`, `KeReleaseSemaphore` (bug check #x40 past
    the limit), `KeDelayExecutionThread`, `KeStallExecutionProcessor` (TSC),
    `KeQueryPerformanceCounter`, `KeQuerySystemTimePrecise`.
- **DPCs.**
  - `KeInsertQueueDpc` is a leaf stub, so an ISR may call it. It CASes DpcData from 0 to 1, stores
    the arguments, pushes the KDPC onto a lock-free list in the personality's data page and counts
    up the page's wake word. The page's address is patched into the stub's MOV R10 when the stub
    is written.
  - The personality's thread "NT DPCs" takes the whole list with an XCHG and runs the DPCs oldest
    first, at DISPATCH_LEVEL. Each DPC's fields are read before DpcData lets it be queued again.
  - `KeRemoveQueueDpc` marks a queued DPC 2, and the thread skips it.
- **Timers.** `KeInitializeTimer(Ex)`, `KeSetTimer(Ex)` (periodic too) and `KeCancelTimer` keep a
  Lisp list ordered by due time. The DPC thread waits until the next due time, sets the timer's
  SignalState and runs its DPC.
- **Interrupts.** `IoConnectInterrupt` takes a vector of this system's that the device already
  delivers to (N3's resources will supply it; the test routes the device's MSI itself) and its
  IRQL. It makes a KINTERRUPT in the pool (+8 lock, +#x10 synchronize IRQL, +#x18 routine, +#x20
  context) and starts a thread that waits on the vector's counter (D47).
  - For each interrupt counted, the thread calls the leaf ISR-CALL at the DIRQL, which runs the
    service routine under the KINTERRUPT's lock. The baseline count is taken at connect time, so
    an interrupt before the thread first runs is served.
  - `KeSynchronizeExecution` is a leaf stub doing the same for a routine.
  - `IoDisconnectInterrupt` stops and joins the thread.
  - `MmMapIoSpace` maps uncached with `%map-mmio`; `MmUnmapIoSpace` does nothing.
- An export's Lisp error now returns STATUS_UNSUCCESSFUL to the driver and is logged, instead of
  unwinding through its frames (WINDRV.md 6.5). Bug checks still unwind.

**Not yet.**
- ISRs run on a thread, not on the interrupt stack (WINDRV.md 6.3). The device's interrupts are
  edge (MSI) only, since a level line would need masking until the ISR has run.
- Lisp exports run at PASSIVE_LEVEL even when called at DISPATCH_LEVEL, so a Lisp export called
  with a spin lock held can be preempted. A thread spinning for that lock at DISPATCH_LEVEL then
  waits until another CPU runs the holder.
- `KeWaitForMultipleObjects`, mutants, APCs, work items and system threads are still to come.
- KUSER_SHARED_DATA, which the inline `KeQuerySystemTime` and `KeQueryTickCount` read, is not
  mapped.
- IRQL 1 (APC_LEVEL) is not kept across a thread switch.

**Alternatives.**
- *IRQL as a variable of the personality's, with imported `KeRaiseIrql`.* Real x64 drivers write
  CR8 themselves.
- *Deferring parking at DISPATCH_LEVEL too.* A thread spinning for a lock held by a thread that is
  collecting would never park: a deadlock.
- *ISRs in the interrupt handler, on the interrupt stack.* That needs a per-vector raw thunk in
  the kernel that calls foreign code. D47's model (count, then a thread) is the one every native
  driver uses, and it serves MSI devices.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D214. One reader of PE files, for drivers and Win32 programs (WINDRV.md 3; D119, D122, D153)

**Problem.** `nt.lisp` and `win32-run.lisp` each parsed PE files, laid them out, relocated them and bound their
imports. Each had bugs that the other did not:
- A driver whose relocations had been stripped was loaded unrelocated, though a driver never runs at its preferred
  base.
- The Win32 loader stopped without a word at a relocation block shorter than its header, and ran the program half
  relocated.
- The Win32 loader took a forwarded export for a function: its "address" was that of the text `DLL.Name`.

**Decision.** `clc-runtime/pe.lisp` does what does not depend on where an image runs. The image is an octet vector, with
everything at its RVA, until it is finished.
- `parse-pe` and `lay-out-pe` make the headers' structure and the image; `relocate-pe` moves it.
- `bind-pe-imports` takes a resolver: a function from a DLL's name to a function from an import to its address.
  The driver loader's asks the personality's tables. The Win32 loader's loads the DLL first, and gives a system DLL's
  missing function a stub (D150).
- `for-each-pe-mapping` calls a receiver with each range of pages and the rights its section asks for. The driver loader
  never grants write and execute together (D107); the Win32 loader maps what is asked.
- What is wrong with a file is a `pe-error` (since D215 an `object-file-error`) without the file's name, which each loader adds in its own condition.

**Relocations.** An image without a relocation table moves as it is, unless its header has `RELOCS_STRIPPED`: then it is
refused anywhere but at its preferred base. The Win32 loader used to refuse every image without a table. But the linker
leaves the table out when there is nothing to relocate: of the files surveyed on Windows 11, about 250 have no table and
the flag clear, 173 of them DLLs in System32, and only 4 have it set. A block shorter than 8 bytes, or one that runs past
the table, is refused; no surveyed file has one.

**Forwarded exports.** An export whose RVA lies in the export directory is a forwarder. A module's tables keep its text,
and `w-export` follows it, by name or ordinal, through any number of DLLs; a circle or an absent target is no export. The
DLLs that a module's forwarders name are loaded together with it.

**Alternatives.**
- *Loading a forwarder's DLL when the export is first asked for, as Windows does.* `GetProcAddress` would then have to run
  DllMains, so it would have to become a callback function (D123). The price of loading early is a DLL that may not be
  used.
- *Refusing every driver without a table.* `sisraid2.sys`, for one, has none and does not need it.

**Not yet.** DLLs that import from each other still load each other without end: a module joins the list only once its
imports are bound. Forwarders that lead back do end.

**Result.** See validation-os-and-devices.md, 2026-12-25.

## D215. Segments and errors shared by the ELF and PE readers, and one reader of ELF files (D85, D88, D93, D214)

**Problem.** D214 left one reader of PE files. ELF files had two: `elf-load`, for Linux programs, and `cage-dynamic`, for
libraries in cages, which checked the same header and walked the same program headers with offsets written as numbers.
ELF and PE also did the same things in their own ways: turning flags into rights, rounding to pages, checking that a part
lies within the file and memory, reading zero-terminated names (also in the COFF linker), and reporting a bad file. An ELF
error did not say which file was bad. ELF parsing had no host test.

**Decision.** Two more portable runtime files, before `processes`:
- `object-files.lisp` has what both formats share. A `file-segment` is a range of the file that goes to an address, with
  zeros after it and rights: ELF's segment and PE's section. With it come `flag-rights`, `file-segment-pages`,
  `move-file-segment`, `check-file-segment` and the condition `object-file-error`, which replaces `pe-error`.
  `call-with-object-file-name` adds the file's name to the error; the loaders of programs and libraries use it.
- `elf.lisp` is to ELF what `pe.lisp` is to PE: `parse-elf` makes an `elf`, and `elf-header` finds a program header by type
  as `pe-directory` finds a directory. `elf-load` and `cage-dynamic` both start from it.
- `executable-kernel` (D100), which adds an image to a kernel's PE file as a section, is in `pe.lisp`, on `parse-pe`. The
  target's saves and the host's image disks use it; each had its own copy. Since the comparison of the two files in
  `image-disk-on-target` is then no check of the layout, the host test `executable-images` states the fields.
- `zero-terminated-string` (`bytes.lisp`) reads the names of PE, ELF and COFF files.

**What stays apart.**
- *Getting the image into memory.* A PE image is finished as an octet vector and then copied. An ELF program's pages are
  shared through the page cache and filled when touched (D93), so there is never a whole image to work on.
- *Pages that two segments share.* ELF segments may share a page, which gets the rights of both. PE sections start on pages of their own.
- *Relocations and imports.* RELA records and base relocation blocks have only the addition in common. A cage looks names up
  among its few stubs; a PE loader asks other DLLs.
- *The COFF linkers of units* (`%link-unit`, `%genesis-link-unit`). They read objects with one section and REL32
  relocations, and the genesis one may call only primitives.

**Changes in behaviour.**
- A program whose program headers are not 56 bytes long is refused, as Linux does.
- A cage no longer checks the version fields and the header's own size, which nothing reads, nor caps the number of program
  headers at 256; the table must still lie within the file.
- A segment without bytes in the file may name any offset, even past its end, as a PE section may.

**Result.** See validation-os-and-devices.md, 2026-12-26.
