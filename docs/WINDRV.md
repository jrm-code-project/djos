# WINDRV: Loading Microsoft Windows Device Drivers

The OS can load and run **unmodified Windows kernel-mode driver binaries**
(`.sys`, PE32+ x86-64) so that devices without a native Lisp driver
(DRIVERS.md) can be supported by linking a vendor driver into the running
system. This document specifies the compatibility layer: the loader, the ABI
bridge, the "NT personality" library that the drivers import, the adapters to
this OS's device protocols, and the rules that keep foreign code safe for the
garbage collector. Citations use the form `FILE.md N.M`.

Nothing here changes the object layout, the register roles or the collector;
foreign drivers sit **outside** the Lisp heap and are reached only through the
FOREIGN thread state that THREADS.md already defines (THREADS.md 5, 7).

---

## 1. Goals, Non-Goals and Legal Notes

### 1.1 Goals
1. Load a vendor `.sys` file at run time, resolve its imports against a Lisp
   implementation of the NT kernel interfaces, call `DriverEntry`, and have the
   driver service a device through the OS's own block, network and input
   protocols.
2. Do it with **no Windows code in the base system**: the NT personality is
   written by this project in Lisp and `SYS-RAW` (SYS-RAW.md).
3. Make failure contained and diagnosable: an unsupported import or a faulting
   driver is reported by name, and the system stays up whenever the fault
   was not in the runtime core (OS.md 15).

### 1.2 Non-goals (first revision)
- User-mode drivers (UMDF), user-mode DLLs, Win32 subsystem, registry-hive
  compatibility beyond a minimal key store.
- Display drivers (WDDM / DXGKRNL), audio (PortCls/WaveRT), print, Bluetooth,
  Wi-Fi (NDIS native Wi-Fi) and the Windows power-management framework.
- Driver signing enforcement or Secure Boot interaction. Drivers are
  **trusted code** loaded by the administrator (section 11).
- 32-bit drivers (x86 `.sys`) and ARM64 drivers.
- Running Windows applications, services or the Windows security model.

### 1.3 Legal
Driver binaries are third-party software under their own licences. The
OS distributes none. The NT personality is an independent implementation
of the documented driver interfaces; it must be written from public
documentation and observed behaviour, not from Microsoft source. Redistribution
of vendor drivers with an image is the image builder's responsibility.

---

## 2. Architecture

```
 vendor .sys  --imports-->  NT personality (ntoskrnl/hal/wdf/ndis/storport shims)
      |                              |
  [PE loader]                 [bridge stubs: MS x64 <-> Lisp/raw ABI]
      |                              |
 foreign region            OS services: threads, locks, timers, HAL, DMA,
 (non-moving)              block layer, network, input   (OS.md, HAL.md)
```

Layers, from the bottom:

1. **PE loader** (section 3): maps the image into the *foreign region*,
   relocates it, resolves imports.
2. **Bridge** (section 4): the only code that crosses between the Microsoft x64
   ABI and the system ABI; handles stack switch, register fix-up and GC state.
3. **NT personality** (section 5): export tables for `ntoskrnl.exe`, `hal.dll`,
   `wdfldr.sys`/`WDFLDR`, `ndis.sys`, `storport.sys`, `usbd.sys`, `wmilib.sys`
   and others as needed, implemented over OS services.
4. **Adapters** (section 8): present an NT driver stack as an `OS::DEVICE`
   with the protocol of the device's class.
5. **Policy** (section 9): driver manifests, matching, load order, unload.

---

## 3. The PE Loader

### 3.1 Input
A PE32+ file (machine `0x8664`, subsystem NATIVE, `IMAGE_FILE_DLL` clear for a
driver, set for support libraries such as `wdfldr`/class-library `.sys`
files). It is read through the file system (OS.md 11) or the boot volume.
COFF.md and LAP.md 7 already describe the PE/COFF container the system writes
and reads, and the loader reuses `READ-COFF-OBJECT`'s header parsing
(LAP.md 6); the NT loader additionally understands the data directories below.

### 3.2 Placement
Drivers are loaded into the **foreign region**, a block of immobile space
reserved for NT images (`--nt-image-size`, default 64 MiB; OS.md 17 lists
space sizes). Properties:

- non-moving; excluded from GC scanning and from save images
  (SAVE-RESTORE.md 3.5); drivers are **re-loaded** on restore (section 10);
- sections mapped with their characteristics: code R-X where the page tables
  allow it, data RW-NX; at the first milestone the whole region is RWX, as is
  immobile code (OS.md 9);
- image base is the first-fit address; base relocation (`IMAGE_REL_BASED_DIR64`,
  `HIGHLOW`, `ABSOLUTE`) is applied. The preferred base is ignored, so an image
  whose relocations were stripped is refused (D214).
- INIT sections (`INIT` name, `IMAGE_SCN_MEM_DISCARDABLE`) are discarded after
  `DriverEntry` returns; PAGE sections are never paged (everything is
  resident).

### 3.3 Data directories used
| Directory | Use |
|-----------|-----|
| Export | named/ordinal exports of support libraries; the driver's own entry points for debugging |
| Import | resolved against the NT personality's export tables (3.4) |
| Delay import | resolved lazily on first call via the same tables |
| Base relocation | applied at load |
| Exception (`.pdata`) | `RUNTIME_FUNCTION` table for x64 unwinding and SEH (section 6.5) |
| Load config | security cookie address; `__security_cookie` initialised from the TSC |
| TLS | not supported (a driver with TLS fails to load) |
| Debug | ignored (CodeView path recorded for diagnostics) |
| Resource, Security | ignored |

### 3.4 Import resolution
`(nt:resolve-import module name-or-ordinal)` looks in the personality's tables
by module name (case-insensitive; `ntoskrnl.exe`, `hal.dll`, `wdfldr.sys`,
`ndis.sys`, `storport.sys`, ...). Results:

- **found**: the IAT slot gets the address of the *bridge stub* for the export
  (4.3) or, for data exports (`KeTickCount`, `IoFileObjectType`, `NlsMbCodePageTag`,
  `InitSafeBootMode`...), the address of the static data object;
- **missing**: the slot gets a *trap stub* that records the import name and
  fails the **calling driver** (section 9.4) rather than the system;
  with `--strict-imports` (default) a driver with any missing import is not
  loaded at all, and the list of missing names is reported.

### 3.5 Support libraries
Drivers that import other `.sys` modules (class drivers, `wdfldr`-style
stubs, `msrpc`, vendor libraries) are loaded as dependencies first, in
dependency order, each reference-counted.

---

## 4. The ABI Bridge

### 4.1 The two conventions

| | Microsoft x64 (drivers) | This system (REGISTERS.md) |
|--|-------------------------|----------------------------|
| Arguments | RCX, RDX, R8, R9, then stack; 32-byte shadow space | per REGISTERS.md and COMPILER.md 8 |
| Return | RAX (XMM0 for floating point) | per ABI |
| Callee-saved | RBX, RBP, RDI, RSI, R12-R15, XMM6-XMM15 | **no callee-saved registers** in Lisp code |
| Direction flag | clear on entry and return | clear |
| Stack alignment | 16 bytes at call | per ABI |

Two register roles are fixed for the whole system and a driver does not know
about them: **R12** (biased card-table base) and **R13** (thread block)
(REGISTERS.md 2). Because R12 and R13 are callee-saved in the Microsoft ABI,
a driver preserves them across its own calls, but it may use them for its
own values while it runs, and it calls back into the personality with its own
values in them.

### 4.2 Rule: the bridge owns R12 and R13
- **Lisp to driver** (`nt:call-foreign fn args...`): the stub saves nothing
  Lisp needs (Lisp code has no callee-saved registers), places arguments per
  the Microsoft ABI, switches to the alien stack (4.4), calls the driver and
  on return **reloads R12 and R13** (R12 from the constant biased card-table
  address, R13 from the per-CPU block `current_thread`, OS.md 3.2) before
  resuming Lisp. Drivers may therefore clobber both.
- **Driver to personality** (every export): the entry stub **reloads R12 and
  R13** before running any Lisp or raw code, because the driver's values are
  garbage to us, and then, on return, restores the driver's callee-saved
  registers, including its own R12 and R13, from the stub's save area.

### 4.3 The export stub
Every export is a **naked** `SYS-RAW` function (SYS-RAW.md 10) generated by
`(nt:define-export name (arg ...) body)`:

```
 entry (driver ABI):
   push callee-saved regs (rbx rbp rdi rsi r12-r15), save xmm6-xmm15 if the
        body may use SSE; keep a 16-byte aligned frame
   load R13 <- gs:[0x18]; load R12 <- biased card table constant
   transition thread state  FOREIGN -> RUNNING  (4.5)
   move rcx rdx r8 r9 [stack args] -> system argument registers
   call body                     ; Lisp or raw code
   transition RUNNING -> FOREIGN
   restore callee-saved regs; return value in rax
```
Exports that are pure raw functions (`READ_REGISTER_ULONG`, `KeGetCurrentIrql`,
`InterlockedIncrement`, `__readmsr`-class intrinsics) are expanded as
leaf stubs with no state transition and no register save beyond what they
clobber; this keeps hot paths cheap. A leaf stub is `define-leaf-export`.

**As built (DECISIONS.md D120).** The stub does not call Lisp from the driver's
side. A Lisp export's stub is `mov eax, index; jmp EXPORT-COMMON`, and EXPORT-COMMON:
- saves the callee-saved registers and the FXSAVE image on the alien stack, with
  the four register arguments below them (the export frame);
- reloads R12, R13 and R15;
- returns to the Lisp that entered the driver (the bridge call's own return),
  with the frame.

That Lisp calls the export's function, which reads its arguments with
`nt-argument`, and a RESUME stub takes the result back into the driver. No
dispatcher needs a fixed root, and the export's Lisp frames sit on the
thread's stack exactly where the driver was entered. Leaf exports are byte
lists checked against LAP source (12.2).

### 4.4 Stacks
A driver runs on the thread's **alien stack** (THREADS.md 5), (1 MiB, so no
enlargement is needed); NT calls are limited to an enforced budget of
`NT_STACK_SIZE = 64 KiB` below the call-out SP, with its own guard page (Windows
guarantees about 24 KiB; drivers assume it).
At call-out the bridge stores the Lisp RSP in `foreign_sp` (THREADS.md 3) and
switches RSP; on return it clears `foreign_sp` and switches back. Because
the control stack is scanned conservatively from `foreign_sp`
(THREADS.md 5), a foreign call that is still on the alien stack is
invisible to the collector, which is intended: **foreign stacks contain no
Lisp references** (section 7).

For interrupt-level calls (ISRs, section 6.3) the driver runs directly on
the CPU's 16 KiB interrupt stack (OS.md 4.3), so ISRs must be shallow;
deeper work belongs in the DPC, which runs on the alien stack.

### 4.5 Thread state
**As built (DECISIONS.md D120)** there is no separate state. A thread inside a
driver has thread field `:foreign-sp` set. Like any thread outside kernel text
and pseudo-atomic sections, it is preempted and parked by a stop. The collector
scans its stack from `:foreign-sp`. EXPORT-COMMON clears the field before any
Lisp runs, so the steps below come down to that, and to parking at the next
interrupt like any running Lisp. The design as first written:

A thread inside a driver is `FOREIGN` (OS.md 6.1, THREADS.md 10) and counts as
parked for the collector (OS.md 8). When the driver calls an export that
needs Lisp (anything that allocates, takes a Lisp lock, or touches a heap
object), the stub performs the **foreign-to-Lisp transition**:

1. keep `foreign_sp` as the scan floor for the nested Lisp frames, which
   run on the control stack below it (THREADS.md 5);
2. mark the thread RUNNING;
3. if a stop-the-world request is pending (`PARKED` requested, GC.md 9.1),
   park **now**, before running Lisp, so the collector never races with it.

Leaf exports skip this. The reverse transition at export return re-enters
FOREIGN. The collector needs no knowledge of drivers beyond this.

### 4.6 Floating point and SIMD
Drivers may use SSE in kernel mode only inside `KeSaveExtendedProcessorState`
or similar bracket, or implicitly through compiler-generated code (they are
allowed to assume XMM state is theirs between calls, but must preserve
XMM6-XMM15 across calls). The bridge saves XMM6-XMM15 in export entry stubs
that call Lisp (4.3) and treats MXCSR as callee-saved. XSAVE-based context
switch (HAL.md 5.3) covers preemption while a driver runs.

---

## 5. The NT Personality

### 5.1 Structure
Each emulated module is a Lisp package `NT.<MODULE>` (for example
`NT.NTOSKRNL`) holding exports defined with `nt:define-export`. A module's
export table is a static sorted table of `(name hash address)`; the table
and stubs live in immobile space and are part of the saved image (they do not
depend on hardware). Export definitions are generated or checked against a
**signature database** extracted from public headers, so argument counts and
types are verified at build time.

Implementation languages: raw (`SYS-RAW`) for anything a driver may call at
raised IRQL (spin locks, `KeInsertQueueDpc`, port and register access, `Interlocked*`,
`KeAcquire*`/`KeRelease*`, `ExInterlocked*`, queued spin locks, `KeBugCheck*`);
Lisp for everything restricted to PASSIVE_LEVEL or DISPATCH_LEVEL thread
context (pool allocators with locks, `IoCreateDevice`, `ZwCreateFile`,
registry, string routines, `IoBuildDeviceIoControlRequest`).

### 5.2 Coverage plan
Coverage is driven by the import lists of real drivers (section 12):

| Tier | Exports | Enables |
|------|---------|---------|
| T0 | `Rtl*` string/memory/bit/list functions, `Ex*` pool and interlocked, `Ke*` spin locks/events/timers/DPC/IRQL, `Io*` device/IRP basics, `Mm*` contiguous memory and IO-space mapping, `Dbg*`, `Hal*` bus-data and port/register access | WDM drivers, simple legacy drivers |
| T1 | PnP and power IRPs (`IoRegisterDeviceInterface`, `IoInvalidateDeviceRelations`, `PoSetPowerState` as no-ops), dispatcher waits, work items, system threads, `Zw*` registry and file basics, WMI stubs | Most PCI function drivers |
| T2 | `ndis.sys` miniport interface (NDIS 6.x) | Ethernet NICs (section 8.2) |
| T3 | `storport.sys` miniport interface | SATA/NVMe/RAID adapters (section 8.3) |
| T4 | KMDF (`WdfLdr`/`WdfVersionBind` and the function table) | modern vendor drivers |
| T5 | `usbd.sys`/`usbdi` over the xHCI host driver (DRIVERS.md 8), HID class (`hidclass.sys`) | USB function drivers |

Each tier is complete only when a named reference driver (section 12) loads
and works.

### 5.3 Data structures
The WDK structures that drivers read and write directly (`DRIVER_OBJECT`,
`DEVICE_OBJECT`, `IRP`, `IO_STACK_LOCATION`, `KDPC`, `KEVENT`, `KTIMER`,
`MDL`, `UNICODE_STRING`, `LIST_ENTRY`, `CM_RESOURCE_LIST`, ...) are defined
once as `define-raw-struct` forms (SYS-RAW.md 8.3), generated from a
**structure description file** derived from the public WDK documentation and
header layouts. The targeted layout set is **Windows 10 version 1809
(NTDDI_WIN10_RS5)**; the table is versioned and a driver's declared minimum
OS version (from its subsystem version and `.rdata` hints) is checked against it.

All such structures live in raw memory (the NT pool, section 6.1), never as
Lisp objects, so their addresses are stable and hardware/driver-visible.
Lisp-side **proxy** instances (`NT:DEVICE-OBJECT`, `NT:IRP`) hold the address in
a SAP slot (SYS-RAW.md 3) and are the Lisp view used by the adapters; the
proxy is the only thing the collector sees.

---

## 6. Executive Services

### 6.1 Memory
- **NT pool.** `ExAllocatePool*`, `ExAllocatePoolWithTag`, `ExFreePool*`,
  lookaside lists and `ExAllocatePool2` are served by a size-class allocator
  over a static block, `--nt-pool-size` (default 32 MiB; carved from static
  boot-heap block outside the arena, like the DMA pool, OS.md 10.2, BOOT.md 12). Non-paged
  semantic only; paged and non-paged pool are the same pool. Allocations are
  16-byte aligned, tagged for leak reports, and zeroed on request.
- **Contiguous and DMA memory**: `MmAllocateContiguousMemory*`,
  `AllocateCommonBuffer` come from the DMA pool (`hal:dma-allocate`,
  HAL.md 8.5). `MmGetPhysicalAddress` converts physmap addresses with
  `sys:sap->phys` (arena addresses are never given to drivers) and `MmMapIoSpace` calls
  `hal:map-mmio` (HAL.md 8.4) with the cache type requested.
- **MDLs** describe ranges of physmap memory; `MmProbeAndLockPages`
  is a validity check only (nothing is paged).
- **DMA adapters**: `IoGetDmaAdapter` returns an adapter object whose
  operations (`GetScatterGatherList`, `MapTransfer`, `AllocateCommonBuffer`)
  use the HAL DMA rules; no IOMMU (HAL.md 17), so logical addresses are
  physical addresses.
- Anything handed to a driver is **raw memory**, never a Lisp object
  (section 7).

### 6.2 IRQL
Windows IRQL levels are mapped onto this OS's interrupt classes
(OS.md 5.1); `KeGetCurrentIrql` reads a per-CPU field `irql` (OS.md 3.2).

| IRQL | Value | Meaning here |
|------|-------|--------------|
| PASSIVE_LEVEL | 0 | normal thread context, interrupts enabled, preemptible |
| APC_LEVEL | 1 | thread context, no special-APC delivery; modelled as PASSIVE with a flag |
| DISPATCH_LEVEL | 2 | thread context with **preemption disabled** (`slice_left` frozen), or a DPC running as an L2 deferred handler (OS.md 5.1) |
| DIRQL (3 and up) | 3-15 | inside a raw interrupt handler; the device's vector; interrupts of equal or lower priority are not masked individually (OS.md 4); `KeRaiseIrql` above DISPATCH disables interrupts (`cli`) |
| HIGH_LEVEL | 15 | `cli`; used by `KeBugCheck` and a few HAL routines |

`KeRaiseIrql/KeLowerIrql`, `KfRaiseIrql`, `KeAcquireSpinLock*` and the
`...AtDpcLevel` variants adjust `irql` and the preemption/interrupt state
accordingly.

**As built (DECISIONS.md D121).** IRQL is CR8, the APIC's task priority, as on Windows x64:
x64 drivers read and write it inline. There is no `irql` field. The kernel does not preempt at
CR8 >= 2. A stop for a collection still parks such a thread in place. Calling a PASSIVE-only export at raised IRQL is caught in debug
builds (the stub checks `irql`) and reported as the driver's bug.

### 6.3 Interrupts and DPCs
- `IoConnectInterrupt(Ex)`, `IoConnectInterruptEx` with message-signalled
  and line-based modes: allocates a vector (`hal:allocate-vector`,
  HAL.md 6.4), routes it (MSI/MSI-X preferred, HAL.md 6.6), and installs a
  **raw interrupt thunk** in the runtime vector's IDT stub table
  (OS.md 2.1, 4.2). The thunk: raises `irql` to the interrupt's DIRQL,
  loads the driver's `ServiceContext`, calls the `PKSERVICE_ROUTINE` (ISR)
  through a bridge call that does **not** change thread state (the thread
  state of an interrupted thread is irrelevant: the handler has the
  interrupt stack), restores `irql`, signals EOI. ISRs run as ordinary raw
  handlers (OS.md 5.1): they may not call Lisp, so the leaf stubs they import are
  all raw-safe by construction (`KeInsertQueueDpc`, `KeSynchronizeExecution`,
  register/port access); an ISR that calls a non-raw export is reported as a
  driver bug and kills the interrupt connection.
- **DPCs** (`KeInsertQueueDpc`, `IoRequestDpc`) are queued on a per-CPU static
  list (cf. OS.md 5.3 rings) and run as the **deferred half** of the interrupt
  (OS.md 5.1) on the CPU's DPC thread at DISPATCH_LEVEL, after interrupt
  return; they may call the full personality.
- `KeSynchronizeExecution` raises to the interrupt's DIRQL and runs the
  routine under the interrupt's spin lock.

### 6.4 Synchronization and time
- **Spin locks** (`KSPIN_LOCK`, queued and in-stack): implemented over the OS
  spin lock primitives (OS.md 7) and IRQL. The `KSPIN_LOCK` word is the
  driver's memory; the lock algorithm treats it as a ticket or test-and-set
  word at that address; lock ordering checks (OS.md 7) are applied in debug
  builds.
- **Dispatcher objects** (`KEVENT`, `KMUTEX`, `KSEMAPHORE`, `KTIMER`, `KTHREAD`
  for waits): `KeWaitForSingleObject/MultipleObjects` parks the thread on an OS
  wait object (OS.md 6.5) whose address key is the object; signalling
  (`KeSetEvent`, `KeReleaseSemaphore`, DPC completion) wakes it. Thread state
  during a wait is BLOCKED, so the collector does not wait for it.
- **Timers** `KeSetTimer(Ex)`, `ExSetTimer` use the OS timer heap
  (OS.md 6.6); the DPC runs when due. `KeStallExecutionProcessor` is
  `hal:udelay!` (HAL.md 7.3). `KeQuerySystemTime`, `KeQueryPerformanceCounter`,
  `KeTickCount` come from the monotonic clock (OS.md 13); system time is the
  wall clock in 100 ns units since 1601.
- **Work items** (`IoQueueWorkItem`, `ExQueueWorkItem`) run on a pool of system
  threads (`NT_WORKER_THREADS`, default 4) at PASSIVE_LEVEL.
- **System threads** (`PsCreateSystemThread`) are ordinary OS threads
  (THREADS.md 10) whose entry is a bridge call into the driver routine.

### 6.5 Exceptions and SEH
Drivers use structured exception handling (`__try/__except`, `__finally`) and
rely on `RtlVirtualUnwind`/`RtlLookupFunctionEntry` semantics: the loader
registers each image's `.pdata` (3.3) in a **function table** searched by
RIP. Hardware faults (OS.md 4.5) taken while the thread is FOREIGN are
delivered to the **foreign exception dispatcher** instead of being turned into
Lisp conditions:

1. look up the faulting RIP in the function tables; if not inside a registered
   image, treat as an ordinary fault (OS.md 4.5);
2. unwind with the x64 unwind info, calling language-specific handlers
   (`__C_specific_handler`, a personality export) which evaluate the filters;
3. on handled: resume at the handler's address on the alien stack;
   unhandled in a driver: the bugcheck path (6.6).

Software exceptions (`ExRaiseStatus`, `RtlRaiseException`) use the same
dispatcher. A Lisp non-local exit through a foreign frame (a condition handler
unwinding past a driver call) is **forbidden**: the bridge converts any Lisp
unwind that reaches a foreign frame into `STATUS_UNSUCCESSFUL` returned to the
driver (COMPILER.md 9.7 default continuation).

### 6.6 Bugchecks
`KeBugCheck(Ex)` by a driver, an unhandled exception in driver code, a
fault at DIRQL, or a detected rule violation is a **driver failure**: the
driver is marked `:failed`, its device marked `:detached`, outstanding IRPs
completed with `STATUS_DEVICE_REMOVED`, and an `OS::DEVICE-ERROR`
(`:device-error`, DRIVERS.md 2.5) is signalled to waiters. The system
panics (OS.md 14) only when the fault state cannot be contained: the fault
happened at HIGH_LEVEL, holding a runtime-core lock, or with corrupted
foreign stacks. The panic dump identifies the driver by image name and RVA.

---

## 7. Garbage-Collector Rules for Foreign Code

These rules are what make foreign drivers safe; the collector has no driver
logic (GC.md 6.2, 6.6 item 8).

1. **Foreign memory holds no Lisp references.** Driver data, the NT pool,
   foreign stacks and DMA buffers are raw memory excluded from GC scanning.
2. **Nothing movable is ever passed to a driver.** Buffers owned by Lisp
   (a vector the user wants written to disk) are **copied** into NT pool
   or DMA memory by the adapter, or the object is first made immobile
   (pinned for the duration of the request, GC.md 6.2 item 8) when copying
   is too costly; the adapter decides per class (section 8).
3. **Callbacks carry handles, not pointers.** Where a driver stores a
   callback context that refers to Lisp state, the context is an index into a
   static **handle table** (`nt:handle`), whose entries are GC roots updated
   on object movement. Drivers never see object addresses.
4. **A thread in a driver is parked for GC** (FOREIGN, section 4.5) and
   resumes only through the export stub that checks for a pending stop.
5. **Interrupts in a driver** are raw handlers; a stop-the-world IPI
   (`VEC_IPI_STOP`, OS.md 8) that arrives while a driver's ISR or
   DISPATCH-level code runs is taken like any other interrupt: the thread's
   saved context is scanned conservatively and the GC proceeds; drivers do not
   keep Lisp-visible state in registers.
6. **Driver code that spins with interrupts disabled** delays the stop
   request; the existing `STOP_TIMEOUT = 2 s` panic (OS.md 8) applies and the
   panic report names the driver. Windows drivers are expected to hold
   `cli` for microseconds, not seconds.
7. **Heap verifier extension** (GC.md 10): in debug builds the verifier
   confirms that no pool or foreign-region word points into the arena.

---

## 8. Adapters: NT Stacks as OS Devices

An **adapter** is the glue between an NT driver stack and the OS protocol
for a device class (DRIVERS.md 2.1-2.2). It is an `OS::DEVICE-DRIVER`
subclass `NT:ADAPTER-DRIVER` per class.

### 8.1 The synthetic bus driver and PnP manager
For each PCI function the bus layer (HAL.md 8.7) selects an NT driver by
manifest (section 9.1). The NT personality then plays **PnP manager** and **bus
driver**:

1. create a *physical device object* (PDO) with `IoCreateDevice`-equivalent
   semantics, owned by the synthetic `pci.sys`;
2. create the driver's *function device object* (FDO) by calling the driver's
   `AddDevice` (WDM/KMDF) with the PDO;
3. answer the driver's resource queries: `IRP_MN_QUERY_RESOURCES` and
   `IRP_MN_FILTER_RESOURCE_REQUIREMENTS` from the function's BARs and interrupt
   configuration (`CM_RESOURCE_LIST` with memory, port and interrupt descriptors;
   MSI/MSI-X as message-signalled interrupts), `IRP_MN_QUERY_BUS_INFORMATION`,
   `IRP_MN_READ_CONFIG`/`WRITE_CONFIG` through `hal:pci-read32/write32!`
   (HAL.md 8.7);
4. send `IRP_MN_START_DEVICE`, then wait for completion at PASSIVE;
5. on removal send `IRP_MN_QUERY_REMOVE_DEVICE`, `REMOVE_DEVICE`, and call
   the driver's `Unload`.

The IRP dispatch path (`IoCallDriver`, `IoCompleteRequest`, completion
routines, `IoSkipCurrentIrpStackLocation`, `IoForwardIrpSynchronously`)
follows documented semantics, entirely in raw/Lisp over IRPs allocated from
the NT pool (section 5.3).

Power IRPs are answered "success, D0" by default (`PoStartNextPowerIrp`,
`PoCallDriver`, `PoSetPowerState` are accepted); no power management happens
(HAL.md 10).

### 8.2 Network (NDIS 6.x miniports)
`ndis.sys` is implemented as a personality module: miniport registration
(`NdisMRegisterMiniportDriver`), characteristics, `MiniportInitializeEx`,
send/receive paths (NET_BUFFER_LIST), OIDs for link state and packet
filters, interrupts via `NdisMRegisterInterruptEx`, shared memory
(`NdisMAllocateSharedMemory` over the DMA pool). The adapter exposes the
miniport as an `OS::NETWORK-DEVICE` (OS.md 12, DRIVERS.md 11):

- transmit: copy the frame into an NBL data buffer from the NT pool
  (copy; section 7 rule 2);
- receive: `NdisMIndicateReceiveNetBufferLists` runs at DISPATCH; the frame is
  copied to the static receive ring (OS.md 12) and the NBL returned.

### 8.3 Storage (StorPort miniports)
`storport.sys` module: `StorPortInitialize`, `HW_INITIALIZATION_DATA`,
`HwStorFindAdapter`, `HwStorBuildIo`, `HwStorStartIo`, `HwStorInterrupt`,
`StorPortNotification(RequestComplete)` and DPC/timer services. The adapter
exposes each logical unit as an `OS::BLOCK-DEVICE` (OS.md 11, DRIVERS.md 14):
a `READ-BLOCKS` request is translated to an SRB (`SCSI_REQUEST_BLOCK` with
CDB READ/WRITE(16)), its data buffer a DMA-pool bounce buffer.

### 8.4 WDM function drivers and KMDF
Generic WDM drivers expose device interfaces and IOCTLs; the adapter maps a
named interface class (e.g. `GUID_DEVINTERFACE_*`) to the OS protocol, or
presents the device as a raw `OS::DEVICE` with an `IOCTL` method for
application code (`DEVICE-CONTROL device code in out`). KMDF (T4) is a
framework layered on WDM; its function table (`WDFFUNCTIONS`) is provided by
the personality, implemented over T1 services.

### 8.5 USB and HID
`usbd.sys` exports (URB submission, `USBD_*`, `IoBuildDeviceIoControlRequest`
`IOCTL_INTERNAL_USB_SUBMIT_URB`) are implemented over the xHCI driver
(DRIVERS.md 8): URBs map to transfer rings; the personality plays the USB
hub/bus driver for the PDOs of function drivers. HID minidrivers
(`hidclass.sys` interface) deliver reports to the OS input event ring
(DRIVERS.md 4).

### 8.6 What an adapter must guarantee
- every request has a continuation outcome of DRIVERS.md 2.5 (`:timeout`,
  `:device-error`, `:removed`), never a Lisp condition raised from raw or
  foreign code;
- request timeouts are enforced by the OS timer (DRIVERS.md 2.8), even if
  the driver never completes the IRP (the IRP is cancelled through its cancel
  routine, then abandoned and the device marked `:failed`);
- a driver is never called re-entrantly from a thread unless it has declared
  that (WDM allows it; KMDF serialises per queue);
- every pool allocation and every outstanding IRP of a failed driver is
  reclaimed.

---

## 9. Policy: Manifests, Loading and Unloading

### 9.1 Driver manifest
INF files are not interpreted. A **manifest** (s-expression, generated from the
INF by a host tool or written by hand) describes a driver:

```lisp
(nt:define-driver "e1000e"
  :image "drivers/e1000e.sys"
  :class :net                                  ; :net :storage :usb :wdm :hid
  :match ((:pci #x8086 #x10D3) (:pci #x8086 #x153A))
  :start :demand                               ; :boot :system :demand
  :depends ("ndis.sys")
  :parameters (("*SpeedDuplex" . "0")))        ; registry values
```
Manifests are stored with the driver in the image or on the boot volume and are
registered with `os::define-driver` (DRIVERS.md 2.3) so that `PROBE` scores
them **below native Lisp drivers**: a native driver always wins.

### 9.2 Registry subset
Drivers read parameters via `ZwOpenKey/ZwQueryValueKey`, `RtlQueryRegistryValues`
and `IoOpenDeviceRegistryKey`. A small in-memory key tree, populated from
manifests (`:parameters`) and from a persisted file, is provided; writes are
kept for the session and saved with the image. Unknown keys return
`STATUS_OBJECT_NAME_NOT_FOUND`.

### 9.3 Load sequence
1. read and validate the PE (machine, subsystem, sections, directories);
2. allocate the image in the foreign region; apply relocations;
3. load dependencies; resolve imports (3.4);
4. register `.pdata`; initialise `__security_cookie`;
5. build the `DRIVER_OBJECT` (name, `DriverSection`, extension) and call
   `DriverEntry(DriverObject, RegistryPath)` at PASSIVE_LEVEL on a system
   thread, with a watchdog (`NT_DRIVERENTRY_TIMEOUT`, 10 s);
6. a non-success `NTSTATUS` unloads the image and reports the status.

### 9.4 Failure containment
A *driver failure* (section 6.6) marks the driver `:failed`, removes its
interrupt connections, cancels its timers, DPCs and work items, completes
or abandons its IRPs, frees its pool by tag, and unmaps its image. The OS
continues. Two failures of the same driver disable its manifest until the
next boot. Memory the driver corrupted outside its own allocations cannot be
repaired; this is the price of a single address space (OS.md 15) and is why
drivers are trusted code.

### 9.5 Unload
`DriverUnload` is called at PASSIVE after all devices are removed and no IRPs
are outstanding, then the image is freed. Reference-counted dependencies are
released.

---

## 10. Save and Restore

The foreign region and NT pool are excluded from saved images
(SAVE-RESTORE.md 3.5). On restore the bus layer rediscovers devices
(HAL.md 13, DRIVERS.md 16) and the NT policy layer **re-loads** each driver
from its recorded image path and manifest, calling `DriverEntry` again; the
personality's tables and the registry subset are restored as ordinary data.
A save while any NT driver has outstanding I/O first quiesces it (adapter
`DETACH`, DRIVERS.md 16).

---

## 11. Security and Trust

- A loaded `.sys` has **full ring-0 access** in the single address space
  (OS.md 15): it can read or corrupt anything. Loading one is an
  administrative act equal to installing a kernel module.
- The loader performs integrity checks only: SHA-256 against the manifest
  (optional `:sha256`), structural PE validation, relocation bounds, import
  ordinal range. Authenticode signatures are not validated in this revision.
- Resource limits protect against *accidents*, not malice: pool quota per
  driver, `NT_STACK_SIZE`, watchdogs (9.3, 8.6).
- Because the image is trusted and static (BOOT.md), NT support is **off by
  default**: enabled by `--nt-drivers` (BOOT.md 12), at which point the NT pool,
  foreign region and the NT personality tables
  are set up.

---

## 12. Implementation Plan and Validation

### 12.1 Order of work (extends STRATEGY.md milestones)
1. **N0**: PE loader, relocation, import resolution against a stub table;
   loads a trivial self-built test driver (compiled from C with a
   cross-toolchain, or assembled with LAP: LAP.md 7) and runs `DriverEntry`.
2. **N1**: bridge stubs, thread-state transitions, R12/R13 discipline,
   alien stack; exports T0 (section 5.2); SEH dispatcher.
3. **N2**: IRQL, spin locks, DPCs, interrupts, timers, dispatcher objects,
   work items; a WDM test driver servicing an emulated device
   (QEMU `edu` PCI device is a convenient hardware target).
4. **N3**: synthetic PnP/bus manager; PDO/FDO; resources; a real WDM PCI
   function driver.
5. **N4**: NDIS 6 miniport adapter with a real NIC driver (Intel e1000e
   NDIS driver, as the reference, because the device is also emulated by QEMU
   and has a native Lisp driver for comparison, DRIVERS.md 13).
6. **N5**: StorPort adapter with a real storage driver (an NVMe or AHCI
   StorPort miniport, comparing against the native drivers, DRIVERS.md 10, 12).
7. **N6**: KMDF function table; **N7**: USB and HID.

### 12.2 Verification
- **Import census:** a host tool lists the imports of candidate drivers and
  reports coverage against the personality; the census drives tier priority.
- **Differential tests:** the same workload on a device with both a native
  driver and an NT driver (e1000e, NVMe, AHCI) must give equal results.
- **Hostile-driver tests:** a test driver that overruns its stack, spins
  forever at DISPATCH and DIRQL, raises at HIGH_LEVEL, calls missing imports,
  returns without completing IRPs, and double-frees pool; each must lead to
  the containment path of 9.4 or a named panic.
- **GC stress with drivers active:** the M4 stress program (STRATEGY.md 3)
  runs concurrently with continuous NT driver I/O.
- **Golden-byte tests** (LAP.md 13) for every bridge stub.
- **Conformance list** (STRATEGY.md 9.3): R12/R13 are reloaded on every export
  entry; `foreign_sp != 0` iff on the alien stack; no export allocates before
  the thread-state transition.

---

## 13. Constants

| Name | Value | Meaning |
|------|-------|---------|
| `--nt-drivers` | off | enable NT driver support |
| `--nt-image-size` | 64 MiB | foreign region for driver images |
| `--nt-pool-size` | 32 MiB | NT pool (static space) |
| `NT_STACK_SIZE` | 64 KiB + guard | alien stack when running a driver |
| `NT_WORKER_THREADS` | 4 | system worker threads |
| `NT_DRIVERENTRY_TIMEOUT` | 10 s | `DriverEntry` watchdog |
| IRQL values | 0, 1, 2, 3-15 | section 6.2 |
| NTDDI layout set | Windows 10 1809 (RS5) | structure layouts, section 5.3 |
| per-CPU `irql` | offset 0x68 | OS.md 3.2 |

---

## 14. Open Issues

1. **Legal review** of the personality implementation approach (1.3).
2. **Structure layouts** differ across Windows versions; the first revision
   fixes one (RS5) and will reject drivers that need later layouts.
3. **Display and audio** are out of scope; they are the commonest reason to
   want vendor drivers and need WDDM/PortCls personalities that are very large.
4. **Authenticode** verification and a driver allow list.
5. **Driver isolation** (running drivers in a separate address space or with
   an IOMMU: HAL.md 17) is not designed; a buggy driver can corrupt the system.
6. **Performance** of the bridge on hot paths (small register accesses)
   depends on the leaf-export optimisation; measure before optimising.
7. **ARM64/x86** driver binaries are not supported.

---

## 15. Cross-References

- DRIVERS.md 2.1-2.8, 4, 8, 10-14, 16: driver framework, adapters' targets.
- HAL.md 5.3, 6.4, 6.6, 7.3, 8.1, 8.4, 8.5, 8.7, 10, 13, 17: IRQL substrate, vectors, MSI, DMA, PCI, restore.
- OS.md 3.2, 4.2, 4.3, 4.5, 5.1, 6.1, 6.5, 6.6, 7, 8, 9, 10.2, 11, 12, 13, 14, 15: per-CPU block, interrupts, thread states, locks, IPIs, paging, devices, panic, security.
- THREADS.md 3, 5, 10: `foreign_sp`, alien stack, system threads, thread states.
- GC.md 6.2, 6.6, 9.1, 10: conservative roots, pinning of foreign buffers, stop-the-world, verifier.
- REGISTERS.md 2: R12/R13 roles. COMPILER.md 8, 9.7: calling convention, default continuations.
- SYS-RAW.md 3, 8.3, 10: SAP type, raw structs, naked functions. LAP.md 6, 7, 13: PE/COFF reading, linker, tests.
- BOOT.md 12; SAVE-RESTORE.md 3.5; STRATEGY.md 3, 9.3.
