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
  `%*nt-exports*` (module names compared without case, export names with it). If any import is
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
    on the alien stack below the frame (`%*nt-frame*`, bound per thread).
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
  - `DbgPrint` and `DbgPrintEx`: a printf of their own with flags, width, `*`, sizes `h l ll I64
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
- The personality's per-boot state is in `%*boot-state*`.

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
