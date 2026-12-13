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
