# HAL: The Hardware Abstraction Layer

The HAL is the thin layer between the machine (CPU, interrupt controllers,
timers, buses, firmware) and the portable parts of the OS (scheduler, drivers,
filesystem, networking: OS.md 6, 10-12). It is written in `SYS-RAW`
(SYS-RAW.md) and assembled by LAP (LAP.md), like the rest of the runtime core
(OS.md 2). This document specifies its scope, structure, interfaces and
contracts. Citations use the form `FILE.md N.M`.

The reference platform is x86-64 PC-class hardware booted through UEFI
(BOOT.md 2-3). The HAL exists so that (a) the same OS code runs on bare metal and
on hypervisors (QEMU/KVM, Hyper-V), where devices and timers differ, and (b) every
hardware-specific fact lives in one place that can be audited.

---

## 1. Scope

**In the HAL:**
- CPU identification, feature detection, control registers, MSRs, FPU/SIMD state.
- Memory barriers, cache control, TLB maintenance, physical-memory access.
- Interrupt controllers (local APIC, IOAPIC, MSI/MSI-X), vector allocation, IPIs.
- Timers and the time source (TSC, local APIC timer, HPET, ACPI PM timer, RTC).
- Port I/O, MMIO and PCI configuration-space access.
- Platform discovery: ACPI tables, PCI/PCIe enumeration, firmware memory map.
- Early console (UART, framebuffer) and the emergency printer (OS.md 10.4).
- Firmware runtime services (reset, shutdown, RTC) and CPU idle/power.
- DMA-pool allocation and cache-coherency rules for devices.

**Not in the HAL** (OS-level, built on it): scheduling, locks, paging policy,
device drivers beyond the bus/interrupt/timer substrate, filesystem, network
protocols, the garbage collector.

The HAL does **not** own the GDT, IDT, TSS or per-CPU block layout; those
belong to the runtime core (OS.md 3.2, 4.3). The HAL owns *programming the
interrupt controllers and timers* those structures rely on, and the HAL
initialises them in the order of section 3.

---

## 2. Design Principles

1. **One image, selected at boot.** There is no loadable HAL. All
   implementations for a given service (e.g. both xAPIC and x2APIC) are
   compiled into the image; the one in use is chosen once during boot from
   discovered hardware (section 4) and stored in the **HAL operations table**
   (section 5). This keeps the HAL part of the saved core without relinking
   problems (SAVE-RESTORE.md).
2. **Raw below, Lisp above.** Everything callable from interrupt context is
   `SYS-RAW` (no allocation, binding or unwinding: SYS-RAW.md 4). The probing
   and policy code that runs in thread context may be ordinary Lisp.
3. **No hardware access outside the HAL.** Drivers never use `in`/`out`,
   MSRs or physical addresses directly. They call HAL functions, which are
   thin enough to compile to a few instructions (section 5.2).
4. **Fixed addresses, no moving objects.** Everything the hardware sees by
   address - MMIO windows, DMA buffers, descriptor rings, ACPI copies - is in
   static space or the boot heap, never in the moving arena (OS.md 10.2,
   GC.md 6).
5. **Errors are continuations.** HAL operations that can fail (probe a missing
   device, time out waiting for a bit) use the CPS convention of
   COMPILER.md 9 - the success path is the normal return and failure goes to
   a continuation - rather than signalling from raw code (section 12).
6. **Everything is volatile and ordered by contract.** HAL memory/MMIO
   accessors are the `sys:` volatile intrinsics (SYS-RAW.md 6) and obey the
   x86-TSO ordering rules of section 8.

---

## 3. Structure and Initialisation Order

```
 portable OS (scheduler, drivers, fs, net)              Lisp / SYS-RAW
 ----------------------------------------------------------------------
 HAL services   cpu | intr | timer | bus | mmio | console | power | dma
 ----------------------------------------------------------------------
 HAL back ends  lapic/x2apic  ioapic  msi  tsc  hpet  pmtimer  rtc  uart
                gop-fb  acpi  pci-ecam  pci-io  uefi-rt  kvm/hyperv-paravirt
 ----------------------------------------------------------------------
 SYS-RAW intrinsics (SYS-RAW.md 6)                      instructions
```

### 3.1 HAL initialisation phases
Run by the BSP inside boot phase 8 and after (BOOT.md 10); APs run only
the per-CPU subset (OS.md 3.1).

| Phase | Action |
|-------|--------|
| H0 | Early console: UART (COM1, polled) and GOP framebuffer from the boot info block (BOOT.md 3). The emergency printer works from here on. |
| H1 | CPU: CPUID feature probe, build `cpu_features`, set CR0/CR4/EFER/MXCSR (BOOT.md 7.4), enable SSE/AVX state with XSETBV, size the XSAVE area. |
| H2 | Platform tables: locate RSDP from the boot info, parse XSDT, MADT, MCFG, HPET, FADT, SRAT (optional). Copy needed tables into the boot heap. |
| H3 | Interrupt controller: mask the 8259s, choose x2APIC or xAPIC, enable the BSP's local APIC, program IOAPICs from the MADT; calibrate the local-APIC timer. |
| H4 | Time: calibrate the TSC against HPET (or PM timer), publish `tsc_khz`, start the monotonic clock (OS.md 13). |
| H5 | Bus: enumerate PCI/PCIe through ECAM (MCFG) or legacy ports; build the device list for `OS::DEVICE-DRIVER` `PROBE` (OS.md 10.2). |
| H6 | DMA pool carved from the boot heap as a physically contiguous block (`--dma-pool-size`, BOOT.md 12). |
| H7 | AP bring-up: INIT/SIPI via LAPIC (OS.md 3.1); each AP runs the per-CPU subset (section 6.4). |

### 3.2 What each phase may use
H0-H1 run with no heap at all (static and stack memory only). H2-H3 may use the
boot heap (BOOT.md 7.1). Lisp allocation and the full runtime become available
only after boot phase 8, and the HAL's Lisp-level policy code (device
objects, ACPI namespace walking) runs after that.

---

## 4. Platform Discovery

### 4.1 Inputs
The HAL has exactly three sources of platform knowledge:

1. **The boot info block** passed by the loader (BOOT.md 3): physical memory
   map, framebuffer, RSDP pointer, UEFI runtime-services pointer, command
   line, reserved ranges (trampoline page, DMA pool).
2. **CPUID and MSRs**: CPU features, topology, TSC frequency (CPUID 0x15/0x16
   where present), APIC base, hypervisor leaf (0x40000000).
3. **ACPI tables and PCI configuration space.**

No hardware is probed by blind port reads.

### 4.2 CPU features
`cpu_features` is a static raw struct (SYS-RAW.md 8.3) filled in phase H1.
Required for a supported boot (checked; otherwise `panic` with the missing
name):

| Feature | Why |
|---------|-----|
| long mode, NX, SSE2 | base ABI (REGISTERS.md) |
| `cx16` | `cmpxchg16b` for double-word atomics |
| `popcnt`, `lzcnt`/`bmi1` | allocation bitmaps, GC mark scanning (GC.md 6.9) |
| invariant TSC | monotonic time (OS.md 13) |
| APIC (xAPIC at least) | SMP, timers, IPIs |
| `fsgsbase` or `wrmsr` for GS | per-CPU base (OS.md 3.2) |

Optional and used when present: x2APIC, AVX/AVX2/AVX-512 (via XSAVE),
`rdtscp`, `monitor/mwait`, `pcid`, 1 GiB pages, `rdrand/rdseed`, `clflushopt`,
`xsaveopt`, and the paravirtual features of section 11.

### 4.3 ACPI
A small, read-only ACPI table parser is in the HAL (tables only). AML
interpretation is **not** in the first milestone; devices whose resources
cannot be found from static tables (MADT, MCFG, HPET, FADT, DSDT-free PCI) must
be found by PCI. ACPI shutdown uses the FADT PM1a/PM1b control blocks with the
`_S5` values taken from a minimal DSDT scan (section 10).

### 4.4 Firmware services
UEFI runtime services pointer is kept for `ResetSystem`, `GetTime`/`SetTime`,
and variable access. Boot services are gone after the loader exits them
(BOOT.md 2). Runtime-service calls use a dedicated thin wrapper that switches
to the Microsoft x64 calling convention (SYS-RAW.md 10, `define-naked`),
runs with interrupts disabled, and uses a runtime-services stack in static
space; the loader's physical-address identity map is kept (read-only use) for
runtime-services calls, so no `SetVirtualAddressMap` call is needed (OS.md 9).

---

## 5. The HAL Interface

### 5.1 The HAL operations table
`hal_ops` is a static raw struct of function addresses, one per replaceable
service, filled in at phases H3-H5 according to discovery. It has one
`runtime_vector` entry `hal_ops` (OS.md 2.1) so any code can reach it with
`call [abs32]` and the layout can change between builds without recompiling
callers. Selected fields:

| Field | Set to | Services |
|-------|--------|----------|
| `intr_eoi` | `x2apic-eoi` / `xapic-eoi` | end of interrupt |
| `intr_send_ipi` | x2APIC or xAPIC form | IPIs |
| `intr_ioapic_route` | | program a GSI route |
| `intr_msi_compose` | | compute MSI address/data |
| `timer_arm` | LAPIC TSC-deadline / one-shot | next timer interrupt |
| `time_now_ticks` | `rdtsc` / `rdtscp` / HPET read | monotonic counter |
| `console_putc` | UART / framebuffer / paravirt | emergency output |
| `idle` | `hlt` / `mwait` | CPU idle |
| `reset`, `shutdown` | UEFI / ACPI / KVM / triple fault | power |
| `pci_cfg_read/write` | ECAM / ports 0xCF8-0xCFC | PCI configuration |
| `tlb_flush_*` | `invlpg` / `invpcid` | TLB maintenance |

Functions are tail-called through the table; nothing holds on to a particular
back end. The table is **initialised once** and then never written
(it lives in static space, outside the GC; it is saved as part of the
static region, SAVE-RESTORE.md, but its contents are re-established by H3-H5
on restore, section 13).

### 5.2 Intrinsic-level services (always inline)
These are not indirected; they compile to the instructions named, as
`SYS-RAW` intrinsics (SYS-RAW.md 6), and are available to all raw code. The
`hal:` names are inline aliases of the `sys:` intrinsics named in the comments
(SYS-RAW.md 6.1, 6.5, 6.6); `sys:` is canonical:

```lisp
(hal:pause)                  ; = sys:pause
(hal:halt)                   ; = sys:hlt (interrupts must be enabled to wake)
(hal:mfence) (hal:lfence) (hal:sfence)          ; = sys:mfence ...
(hal:read-tsc) (hal:read-tscp)                  ; = sys:rdtsc, sys:rdtscp
(hal:read-msr msr) (hal:write-msr! msr value)   ; = sys:rdmsr, sys:wrmsr
(hal:inb port) (hal:outb! port value) ...   ; = sys:inb, sys:outb; also w, l
(hal:virt->phys sap)         ; page-table walk for arena addresses (section 8.1)
(hal:flush-tlb-page! va) (hal:flush-tlb-all!)
(hal:cache-flush! addr) (hal:cache-flush-range! addr len)
(hal:cpu-id)                 ; from gs:[0x08]  (OS.md 3.2)
(hal:disable-interrupts!) (hal:enable-interrupts!) (hal:save-and-disable!)
```
The names follow the Lisp conventions of the project: irreversible or
state-changing operations end in `!`, predicates end in `?`.

### 5.3 CPU control
- `cpu_features` and `cpu_topology` (package/core/thread IDs from CPUID leaf
  0xB/0x1F or ACPI) as read-only raw structs after H1.
- Control registers: CR0, CR3, CR4, CR8 (unused: TPR is not used), XCR0.
  Standard values are written once at boot and identical on every CPU
  (BOOT.md 7.4); changes later are `hal:` calls that run on all CPUs by IPI.
- **FPU/SIMD state.** x87, SSE, AVX and AVX-512, in an area of 2,432 bytes (DECISIONS.md
  D226, D228); saved below the thread's interrupt frame on a context switch; kernel-mode
  Lisp code uses SSE2 for floats and so state is **always** saved, no lazy
  FPU switching. Interrupt handlers that use SIMD registers (none of the
  raw handlers do) must save and restore them explicitly.
- **MSRs** used: `IA32_EFER`, `IA32_STAR/LSTAR/FMASK` (not used: there is no
  syscall instruction; section 14 and OS.md 15), `IA32_GS_BASE`,
  `IA32_KERNEL_GS_BASE`, `IA32_APIC_BASE`, TSC-deadline, x2APIC MSRs
  `0x800-0x8FF`, `IA32_PAT`, MTRR registers (read-only unless a driver
  needs write-combining, which is done by PAT instead).
- **PAT** is programmed once at H1: entries 0 WB, 1 WC, 2 UC-, 3 UC, so that
  page-table bits select write-back, write-combining or uncached
  (section 8.4).

---

## 6. Interrupt Controllers

### 6.1 Selection
x2APIC if CPUID.1:ECX[21] and the firmware leaves it enabled or the BIOS
permits enabling it; otherwise xAPIC at the physical base from `IA32_APIC_BASE`
(mapped uncached via `hal:map-mmio`, section 8.4). The legacy 8259 PICs are masked at H3 and
never used. IOAPIC addresses and GSI ranges come from the MADT, including
interrupt-source-override entries (ISA IRQ to GSI, polarity, trigger).

### 6.2 Local APIC
Per CPU:
- software-enable via the spurious-interrupt vector register (`VEC_SPURIOUS`,
  OS.md 4.1);
- LVT: timer -> `VEC_TIMER`; thermal, performance, CMCI: masked until a driver
  needs them; LINT0/1 per MADT NMI entries (NMI is how panic halts CPUs,
  OS.md 14);
- EOI is written by the entry stub **after** the handler's raw part returns
  (OS.md 4.2); level-triggered IOAPIC sources have their remote IRR cleared by
  the EOI;
- ICR writes are the IPI mechanism (section 6.5).
The task-priority register stays 0: interrupt priority is handled by
disabling interrupts per class (OS.md 5), not by TPR.

### 6.3 IOAPIC and GSI routing
`(hal:route-gsi! gsi vector cpu &key polarity trigger)` programs the
redirection entry (physical destination mode, fixed delivery) and masks/unmasks
it. Edge vs level and polarity default from the MADT overrides. Spreading
is round-robin across online CPUs unless the caller names a CPU.
`hal:mask-gsi!` and `hal:unmask-gsi!` are used by deferred handlers
(OS.md 5.1) to keep a level-triggered line quiet until the L2 half has run.

### 6.4 Vector allocation
`(hal:allocate-vector)` hands out free vectors in 48-239 (OS.md 4.1); it
returns the vector or invokes the failure continuation `no-free-vectors`
(section 12). The reserved vectors 0xF0-0xFF are fixed; vectors 0-31 and
32-47 are never allocated. Allocation state is a 256-bit bitmap in static
memory protected by a spin lock (OS.md 7).

Per-CPU subset run by each AP (H7): enable its local APIC, program LVT,
set up its timer, load its GS base (`IA32_GS_BASE` -> its per-CPU block),
and signal `online`.

### 6.5 IPIs
`(hal:send-ipi! cpu vector)` and `(hal:broadcast-ipi! vector &key exclude-self)`.
x2APIC uses one 64-bit `wrmsr` to the ICR; xAPIC writes ICR high then low and
polls delivery status. Used for: stop-the-world (`VEC_IPI_STOP`, GC.md 9.1),
reschedule, TLB shootdown (OS.md 8) and INIT/SIPI (OS.md 3.1). Delivery is
**not** acknowledged by the HAL; callers that need a reply use shared
counters (OS.md 8).

### 6.6 MSI / MSI-X
`(hal:msi-compose cpu vector)` returns the `(address . data)` pair (address
`0xFEE00000 | apic-id << 12`, data = vector, fixed/edge). MSI-X tables are
MMIO in a BAR and are written by the driver via the HAL's MMIO accessors
(section 8). With x2APIC and more than 255 CPUs interrupt remapping would be
needed; that is **out of scope** (the supported maximum is 255 APIC IDs).

---

## 7. Time

### 7.1 Sources
| Source | Use | Notes |
|--------|-----|-------|
| TSC | monotonic clock (`time_now_ticks`) | invariant TSC required; `rdtscp` preferred (serialising); frequency from CPUID 0x15/0x16, else calibrated |
| LAPIC timer | per-CPU scheduler tick (`VEC_TIMER`) | TSC-deadline mode when available, one-shot with calibrated divisor otherwise |
| HPET | calibration reference and fallback clock | main counter 64-bit; legacy routing not used |
| ACPI PM timer | second calibration reference | 24/32-bit, 3.579545 MHz |
| RTC (CMOS or UEFI `GetTime`) | wall-clock seed | read once at boot and on demand |

### 7.2 Calibration
At H3/H4 the HAL measures the TSC and LAPIC timer against HPET (or the PM
timer) over a 10 ms window, repeats three times, and keeps the median. If CPUID
reports the TSC and crystal frequencies the measurement is used only to
cross-check. Results are published in the runtime vector's `tsc_khz` and
`lapic_hz` raw fields (OS.md 2.1). The APs reuse the BSP's `tsc_khz` and must
see consistent TSC values: at H7 each AP's TSC is verified against the BSP
(`IA32_TSC_ADJUST` is used to realign if the firmware left it skewed;
otherwise the AP is refused and kept parked).

### 7.3 Interface
```lisp
(hal:now-ticks)            ; raw TSC counter, per CPU, monotonic
(hal:ticks->ns ticks)      ; fixed-point multiply by 1e6/tsc_khz
(hal:arm-timer! deadline-ticks)   ; next timer interrupt on this CPU
(hal:wall-clock)           ; universal-time seconds + nanoseconds from RTC
(hal:udelay! us)           ; busy-wait, TSC based (interrupts unaffected)
```
`udelay!` is the only HAL operation that busy-waits; it is for device bring-up
and is never used in a handler for more than 100 us.

### 7.4 Policy hooks
The OS (OS.md 6.6, 13) owns the timer heap and the tick rate (default 1000 Hz
per CPU, no tickless mode in v1). The HAL's only responsibilities are
`arm-timer!`, the EOI on `VEC_TIMER`, and the monotonic counter.
After a saved image is restored, the monotonic base is reset
(SAVE-RESTORE.md 4.8).

---

## 8. Memory, MMIO, Ports and PCI Configuration

### 8.1 Physical memory
All RAM from the firmware map is mapped linearly at `PHYS_MAP_BASE` (the
physmap, OS.md 9, BOOT.md 3.3), so a physical address converts to a pointer by
one add (`sys:phys->sap`, SYS-RAW.md 6.4). Arena addresses are not physmap
addresses: `(hal:virt->phys sap)` walks the page tables for them.
Memory-map types used by the HAL: conventional/loader (given to the GC arena and
boot heap per BOOT.md 4), ACPI reclaimable (kept until tables are copied, then
free), ACPI NVS and runtime services (never touched), MMIO (mapped uncached).

### 8.2 Volatile accessors
`(hal:mmio-read32 addr)`, `(hal:mmio-write32! addr v)` and 8/16/64-bit forms are
SYS-RAW volatile intrinsics (SYS-RAW.md 6): the compiler may not cache, reorder,
elide or merge them, and they use exactly the access width named (never a wider
one; many devices fault on that). Each takes an address in an MMIO window
that was registered via `hal:map-mmio` (section 8.4).

### 8.3 Ordering
x86-TSO: loads are not reordered with loads, stores with stores, and stores
are not reordered with older loads, but a store can be delayed past a later load.
HAL rules:

1. A driver that must see a device store before it reads status uses
   `hal:mfence` (or a locked instruction) between them.
2. After filling a descriptor ring **in write-back memory** and before
   ringing a doorbell, no fence is needed beyond a compiler barrier
   for WB memory (stores stay in order); with **write-combining** memory an
   `sfence` is required before the doorbell.
3. MMIO to uncached space is strongly ordered; no fence is needed between
   two MMIO stores. Reads from MMIO after writes (posting flush) are done explicitly.
4. Port I/O is serialising for its own ordering with other I/O.
5. Cache coherency with DMA: x86 DMA is cache-coherent for WB memory, so
   no cache maintenance is needed on the reference platform; **write-
   combining/uncached DMA buffers** (e.g. GPU command rings) are mapped with
   the right PAT type from the start.

### 8.4 Mapping MMIO
`(hal:map-mmio phys-base length &key (type :uc))` returns a `sys:sap` for the
window, extending the kernel mapping (a dedicated MMIO region) with 2 MiB or 4 KiB pages marked
uncached (`:uc`), write-combining (`:wc`) or write-through (`:wt`) via PAT
(OS.md 9). It is idempotent per window and **never moves**. The
returned SAP is stable for the lifetime of the system and is excluded from
save images (SAVE-RESTORE.md 3.5).

### 8.5 DMA
`(hal:dma-allocate size &key (alignment 4096) (boundary nil) below-4g?)`
allocates a zeroed unmovable buffer from the DMA pool (OS.md 10.2,
section 3.1 H6) and returns `(values sap phys)`; `sap` is a physmap address and `phys`
the bus address; drivers must always program hardware with `phys`, never
with `sap`, and an IOMMU later changes only `phys`. `hal:dma-free!` returns the
block. A buffer is **never** handed to a device unless it came from the pool
or from static space. `below-4g?` selects the low sub-pool for 32-bit-only
devices. A failure invokes the `dma-exhausted` continuation (section 12).
The IOMMU (VT-d/AMD-Vi) is not used in the first milestone, and is listed in
OS.md 15 as a non-goal. Built since (D110): `iommu-start` puts every PCI function
behind VT-d into one domain that maps only the DMA pool, at its own addresses,
so `phys` is still the physical address.

### 8.6 Port I/O
Legacy ports are accessed only through `hal:inb`/`outb!` etc. (section 5.2).
Ranges the HAL itself uses: COM1 0x3F8, CMOS 0x70/0x71, PS/2 0x60/0x64,
PCI legacy 0xCF8/0xCFC, ACPI PM blocks from the FADT, reset ports, and the
POST/debug port 0x80 (never used for delays: `udelay!` is TSC only).

### 8.7 PCI configuration
`(hal:pci-read32 bus dev fn offset)` / `(hal:pci-write32! ...)` with segment
variants. ECAM (from MCFG) is preferred; the legacy ports are a fallback for
offsets < 256. Enumeration (H5) walks buses recursively through bridges,
records for each function: IDs, class codes, BARs (sized by write-all-ones),
capabilities list (MSI, MSI-X, PCIe, PM), and interrupt pin/line. Results are
Lisp objects (`OS::PCI-DEVICE` instances)
created after boot phase 8 from a raw table built at H5.

---

## 9. Console

### 9.1 Early console
**Current DJOS (D128):** only the bounded COM1 writer is available for kernel
messages, including panic. The normal GOP grid starts in compiled Lisp after
`text-console.lisp` loads. The additional emergency sinks below are design goals.

Initialised at H0, used by boot and by the emergency printer
(OS.md 10.4, 14):
- **UART 16550**: COM1 at 0x3F8 (or the address in the ACPI SPCR table),
  115200 8N1, polled transmit with a bounded spin.
- **Framebuffer**: UEFI GOP linear framebuffer from the boot info block, mapped
  write-combining; an embedded 10x20 bitmap font; fixed text grid; scrolls
  by `memmove` of the framebuffer.
- **Paravirtual**: QEMU `isa-debugcon` port 0xE9 and Hyper-V/KVM debug
  channels, if detected, as extra sinks.

`console_putc` is `OS::EMERGENCY-PUTC`: it fans out to all enabled sinks, never
allocates, takes no lock (concurrent output may interleave), and is safe in any
context including NMI and panic.

### 9.2 Normal console
`*TERMINAL-IO*` is built after boot on top of the same sinks plus the keyboard
(PS/2, USB HID) as drivers (OS.md 10.3, 10.4). The HAL provides only the raw
sinks, not streams.

---

## 10. Power and Idle

- **Idle:** `(hal:idle!)` is `sti; hlt` as an atomic pair (the `sti`
  shadow guarantees no lost wakeup), or `monitor`/`mwait` on the CPU's
  `need_resched` word when available (OS.md 3.2, 6.7).
  C-states beyond C1 are not managed.
- **Reboot:** order of attempts: UEFI `ResetSystem(cold)`, ACPI reset register
  (FADT), keyboard-controller pulse (port 0x64, 0xFE), triple fault.
- **Shutdown:** UEFI `ResetSystem(shutdown)`, then ACPI PM1 sleep type
  `_S5`, then (on KVM/QEMU) the paravirtual exit ports, then halt with
  interrupts disabled.
- **Panic halt:** the NMI-and-halt of OS.md 14 is HAL-level: `hal:halt-all!`
  sends NMI to all other CPUs through the local APIC and waits a bounded time
  for them to park.
- Suspend and hibernation are non-goals (OS.md 15). CPU frequency/voltage
  scaling is not managed; firmware defaults apply.

---

## 11. Virtualization and Paravirtualization

At H1 the HAL reads CPUID leaf 0x40000000-0x400000FF. Recognized interfaces:

| Hypervisor | Used |
|------------|------|
| KVM/QEMU | kvmclock *not* used (TSC is); `kvm-pv-eoi` optional; debug port 0xE9; `isa-debug-exit` |
| Hyper-V | reference TSC page optional; synthetic timers *not* used in v1; the hypercall page and the SynIC are initialised by the VMBus driver, not by the HAL (DATA-DISK.md 8.2-8.3) |
| Others | treated as bare metal |

On a hypervisor the HAL still **requires** invariant TSC and a local APIC; if
the guest reports a non-invariant TSC the HAL falls back to the HPET clock for
`now-ticks` (slower: a few hundred ns per read), noted in `cpu_features`.
Virtio devices are PCI devices found by enumeration (OS.md 10.3) with no
HAL-specific logic beyond MSI-X routing.

---

## 12. Errors: CPS Conventions

HAL operations that can fail take continuations in the style of COMPILER.md 9,
rather than signalling conditions from raw code (SYS-RAW.md 4):

```lisp
(hal:allocate-vector :no-free-vectors k-none)       ; k-none is a KREC alternative
(hal:dma-allocate size :dma-exhausted k-nomem)
(hal:pci-find-capability dev +pci-cap-msix+ :not-present k-absent)
(hal:wait-for-bit! addr bit :timeout k-timeout :timeout-us 1000)
```
Outcomes are small keyword-tagged records already preallocated in static
memory (no allocation on the error path). Thread-context callers typically
forward them to the default continuation that signals an `OS::HARDWARE-ERROR`
condition (COMPILER.md 9.7). Interrupt-context callers are restricted
to the `:timeout`/`:not-present` forms that return a boolean outcome
via the register convention of SYS-RAW.md 5. The **fatal** HAL conditions are
not continuations: missing required CPU features, no APIC, no timer source, an
unusable memory map. These call `panic` (OS.md 14).

---

## 13. Save and Restore

The HAL has no state in the Lisp heap that must survive a save; everything is
rebuilt at restore (SAVE-RESTORE.md 4):

| State | On save | On restore |
|-------|---------|------------|
| `hal_ops` table | saved with static space | **re-initialised** by H3-H5 (hardware may differ) |
| `cpu_features`, `cpu_topology` | saved | re-probed; mismatches (fewer features) panic |
| APIC/IOAPIC/timers | not saved | reprogrammed |
| `tsc_khz`, `lapic_hz` | saved | recalibrated |
| MMIO maps, DMA pool contents | **not** saved | rebuilt; pool contents zeroed |
| PCI device list (`OS::PCI-DEVICE` objects) | saved as ordinary objects | **rediscovered**; devices matched by (segment, bus, dev, fn, IDs); drivers re-`ATTACH` or the device is marked removed |

Device objects whose hardware vanished are marked `:detached`; the objects
survive so references in user code stay valid.

---

## 14. Relation to Other Subsystems

- **Syscalls (COMPILER.md 9)**: there is no user/kernel boundary and no
  `syscall` instruction; "syscalls" are ordinary calls with continuation
  records. The HAL therefore programs no `STAR/LSTAR` MSRs.
- **Threads (THREADS.md)**: the HAL provides `cpu-id`, timers, IPIs and idle;
  thread blocks, TLS and stacks remain THREADS.md.
- **GC (GC.md)**: the HAL never allocates in the moving arena; its static
  structures hold no heap pointers (the GC does not scan them), except the
  device objects, which are ordinary instances.

---

## 15. Constants

| Name | Value | Meaning |
|------|-------|---------|
| `HAL_MAX_CPUS` | 255 | supported APIC IDs without interrupt remapping |
| `HAL_MAX_IOAPICS` | 8 | |
| `HAL_FIRST_VECTOR` / `HAL_LAST_VECTOR` | 48 / 239 | allocatable device vectors (OS.md 4.1) |
| `HAL_TICK_HZ` | 1000 | default scheduler tick |
| `HAL_CALIB_MS` | 10 | calibration window |
| `HAL_UART_BASE` | 0x3F8 | default COM1 |
| `HAL_PAT_VALUE` | `0x0007010600070106` (WB, WC, UC-, UC twice) | PAT MSR value |
| `HAL_DMA_POOL_DEFAULT` | 16 MiB | BOOT.md 12 |

PAT entries 0-3 are WB (06), WC (01), UC- (07), UC (00), repeated in 4-7;
the low dword is `0x00070106`.

---

## 16. Testing

- **Under QEMU** with `-machine q35 -smp 4 -cpu max` and `-cpu qemu64` (to
  exercise the "no x2APIC, no AVX" paths); `-machine pc` for legacy PCI.
- **Boot-time self tests (H0-H7)**: timer monotonicity, IPI round trip to
  each AP, IOAPIC edge/level delivery with a loopback (HPET timer as the
  source), MSI to self, PAT type via mapping check, DMA pool alignment.
- **Golden-bytes tests** (LAP.md 13) for each inline intrinsic of section 5.2.
- **Fault injection**: unplug a device between save and restore;
  missing HPET; ACPI without MCFG; no TSC-deadline.

---

## 17. Open Issues

1. **IOMMU**: VT-d remapping to one domain, the DMA pool (D110), on in the listener (D112); no
   AMD-Vi, no per-device domains, no interrupt remapping (OS.md 15). VT-d support is the first hardening step; `hal:dma-allocate`
   already returns separate `phys` for that reason.
2. **AML interpreter**: needed for ACPI power buttons, embedded-controller
   devices, laptops and for non-PCI device enumeration.
3. **Interrupt remapping / >255 CPUs.**
4. **Non-x86 ports**: the table/interface split is intended to ease an AArch64
   port, but the document and the reference implementation are x86-64 only.
5. **Hot-plug** (PCIe, CPU, memory).
6. **Deep power states and frequency scaling.**

---

## 18. Cross-References

- OS.md 2.1, 3, 4, 5, 6.6, 6.7, 8, 9, 10, 13, 14, 15: runtime vector, CPUs, interrupts, timers, IPIs, paging, devices, time, panic.
- BOOT.md 2, 3, 3.3, 7.1, 7.4, 10, 12: boot info, memory map, boot heap, CPU setup, phases, DMA parameter.
- SYS-RAW.md 3, 4, 5, 6, 8.3, 10: types, restrictions, register conventions, intrinsics, raw structs, naked functions.
- COMPILER.md 9: CPS error continuations.
- THREADS.md 9: context record. GC.md 6, 9.1: arena, stop-the-world.
- SAVE-RESTORE.md 3.5, 4, 4.8: exclusions, restore, time.
- LAP.md 13: golden-byte tests.
- REGISTERS.md: register roles.
