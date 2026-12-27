# DRIVERS: The Initial Device Drivers

This document specifies the device drivers needed for a bootable, usable first
milestone of the OS, and the framework they share. It builds on the device list
and driver model of OS.md 10 and on the substrate of HAL.md (interrupts, MMIO,
DMA, PCI, console). Drivers are Lisp; their interrupt halves are `SYS-RAW`
(SYS-RAW.md 4). Citations use the form `FILE.md N.M`.

---

## 1. Scope and Priorities

| Priority | Driver | Why | Section |
|----------|--------|-----|---------|
| P0 | Serial UART 16550 | first console, debugging, panic output | 5 |
| P0 | UEFI GOP framebuffer console | visible console on real hardware | 6 |
| P0 | PS/2 keyboard (i8042) | input on QEMU and many PCs | 7 |
| P0 | virtio-blk (PCI) | storage in VMs, the development target | 9 |
| P0 | NVMe | storage on modern hardware | 10 |
| P0 | VMBus + StorVSC (Hyper-V synthetic SCSI) | storage in Hyper-V generation 2 VMs, which have no virtio, NVMe or AHCI | DATA-DISK.md 8-9 |
| P1 | virtio-net | network in VMs | 11 |
| P1 | NetVSC (Hyper-V synthetic network adapter) | network in Hyper-V generation 2 VMs, which have no virtio-net | 11a |
| P1 | xHCI + USB HID (keyboard, mouse) | input on hardware without PS/2 | 8 |
| P2 | AHCI/SATA | older storage | 12 |
| P2 | e1000/e1000e | network on common NICs and QEMU | 13 |

Time sources, interrupt controllers, PCI enumeration and the early console sinks
are HAL (HAL.md 6-9), not drivers. Not in the first milestone: GPU
acceleration, audio, wireless, Bluetooth, USB mass storage, IOMMU (OS.md 15).

The milestone is met when the system boots from NVMe or virtio-blk on QEMU
(q35) and on one real UEFI PC, reads cold-load FASLs (BOOT.md 8), mounts the
filesystem (OS.md 11), and accepts keyboard input at the REPL on the framebuffer
or serial console.

---

## 2. The Driver Framework

### 2.1 Classes
Drivers are instances of subclasses of `OS::DEVICE-DRIVER` (OS.md 10.2). A
*device* is an instance of `OS::DEVICE` created by the bus layer. A *driver*
matches devices and, on `ATTACH`, creates a **driver instance** that owns the
device.

```lisp
(defclass os::device ()
  ((bus      :reader get-bus)            ; :pci :acpi :usb :platform
   (address  :reader get-address)        ; PCI (seg bus dev fn), ACPI path, ...
   (ids      :reader get-ids)            ; vendor/device/class or hardware IDs
   (driver   :reader get-driver)         ; bound driver instance or NIL
   (state    :accessor get-state)))      ; :found :attached :detached :failed
```
Slot names follow the project conventions (`get-` readers; accessors only on
mutable slots).

### 2.2 Methods
| Method | Context | Contract |
|--------|---------|----------|
| `PROBE driver device` | thread | returns a match score (0 = no); must not touch the device beyond config-space reads |
| `ATTACH driver device` | thread | claims BARs, allocates DMA, registers interrupts, starts the device; failure goes to a continuation (2.5) |
| `DETACH driver-instance` | thread | quiesces the device, frees vectors and DMA, deregisters |
| `INTERRUPT` | **raw**, interrupt | acknowledge, move data to the static ring, wake |
| `DEFERRED-INTERRUPT` | L2 thread | the rest of the work, may allocate and take locks (OS.md 5.1) |
| `SUSPEND`/`RESUME` | | reserved; not in v1 |

The highest `PROBE` score wins. A device is attached at most once.

### 2.3 Registration and match
`(os::define-driver name :bus :pci :match ((:class #x01 #x08 #x02) ...) ...)`
registers a driver in a static table at load time. Match keys are PCI
vendor/device pairs, class/subclass/prog-if triples, ACPI hardware IDs and
platform names. After HAL phase H5 (HAL.md 3.1) the bus layer walks the
device list and calls `PROBE`/`ATTACH` in priority order of section 1 so that
the console and root storage come up first.

### 2.4 Resources and ownership
- **BARs** are mapped with `hal:map-mmio` (HAL.md 8.4), uncached unless the
  driver asks for write-combining for a ring or framebuffer.
- **Interrupts** come from `hal:allocate-vector` and `hal:route-gsi!` or MSI-X
  (HAL.md 6.3-6.6). MSI-X is preferred, with one vector per queue, targeted at
  distinct CPUs; fall back to MSI, then to a legacy GSI.
- **DMA memory** comes only from `hal:dma-allocate` (HAL.md 8.5). Drivers
  program `phys`, never the virtual address.
- **Ownership** is recorded on the device object; a second attach fails with
  `:busy`. Nothing outside the owning driver touches the registers.

### 2.5 Errors are continuations
Driver entry points that can fail use the CPS convention of COMPILER.md 9
with a small fixed outcome vocabulary, so callers need no condition
machinery in raw code:

`:no-memory`, `:no-vector`, `:busy`, `:timeout`, `:device-error`,
`:unsupported`, `:removed`.

The default continuation signals `OS::DEVICE-ERROR` (COMPILER.md 9.7).
Outcome records are preallocated in static memory (HAL.md 12).

### 2.6 Interrupt discipline
Every driver splits work into a **raw handler** and an optional deferred half
(OS.md 5.1, 5.3):

- The raw handler is `SYS-RAW`, runs on the interrupt stack, and does only:
  read the device status, acknowledge/mask the source, copy or advance
  descriptors in a **static ring**, `wake` (OS.md 6.5). It never allocates,
  binds specials, or calls generic functions.
- Level-triggered lines are masked in the raw half (`hal:mask-gsi!`) and
  unmasked by the deferred half. MSI/MSI-X needs no masking.
- Rings and their bookkeeping live in static or DMA memory, so interrupted
  pseudo-atomic code and GC never see them (OS.md 5.2).

### 2.7 Queues and completion
Block and network drivers use the same pattern:

1. the submitter (thread context) fills a descriptor in a DMA ring under the
   ring's spin lock (OS.md 7), rings the doorbell, and either returns
   (asynchronous: COMPILER.md 9.10) or blocks on a wait object;
2. the raw handler consumes completions from the completion ring, records
   status in a per-request slot (static table indexed by tag), and wakes
   the waiter or queues the request on a static completion list;
3. the deferred half invokes the request's continuation (success or an outcome
   of 2.5) in thread context.

Request tags index a static table sized to the queue depth, so completion needs
no allocation and no pointer to a moving object ever reaches hardware
(OS.md 10.2).

### 2.8 Timeouts
Every hardware wait has a bound, expressed with `hal:wait-for-bit!` (HAL.md 12)
for polling during attach and with the timer heap (OS.md 6.6) for I/O in
flight. Default I/O timeout is 30 s with one reset-and-retry before
`:device-error`.

---

### 2.9 Windows driver binaries
Devices without a native driver can be served by vendor Windows `.sys`
drivers through the compatibility layer of WINDRV.md. Such drivers appear as
`NT:ADAPTER-DRIVER` subclasses of `OS::DEVICE-DRIVER` that implement the
protocols of this document (block, network, input), score **below** native
drivers in `PROBE`, and report errors with the outcomes of 2.5.

## 3. Source Layout and Build

Drivers live in the package `OS.DRIVERS.*`, one file per driver, with
register layouts defined by `define-raw-struct` (SYS-RAW.md 8.3) so offsets
are written once. A driver file has the fixed order: register map, raw
handlers, ring structures, probe/attach/detach, policy code. All files are
part of the cold-load set (BOOT.md 8) in the order of section 1; P2 drivers
may be loaded after the REPL is up.

---

## 4. Console Stack

Output sinks come from the HAL (HAL.md 9); the drivers below make them
streams and add input.

```
*terminal-io*  ->  console-stream  ->  output: UART, framebuffer (text grid)
                                       input : PS/2 | USB HID | UART rx
```
`CONSOLE-STREAM` is an ordinary Lisp gray-style stream with a
static line-edit buffer. Input events from every source merge into one
**input event ring** (static, 256 entries of `(source . code)` words); the
console reader consumes it. `*terminal-io*` is bound at boot (OS.md 10.4)
and rebinds the same sinks after a restore.

---

## 5. Serial UART (16550)

- **Find:** SPCR ACPI table, else COM1 at 0x3F8 IRQ 4; PCI serial cards
  (class 0x07) in the P2 list.
- **Setup:** 115200 8N1, FIFOs on (14-byte trigger), IER off during probe,
  loopback self-test via MCR.
- **Output:** polled transmit (THRE) with a bounded spin; this is the
  emergency/panic path and uses no interrupts (HAL.md 9.1). In normal operation
  the console buffers output in a static 4 KiB ring and drains on the THRE
  interrupt.
- **Input:** RX interrupt (raw): read the FIFO into the input event ring and
  wake the console reader. Break and error bits are counted, not delivered.
- **Extras:** `Ctrl-C` on the serial line raises the interrupt-thread
  request of THREADS.md 7 for the foreground thread. A kernel debug
  monitor (OS.md 14) can take over the UART.
- **Size:** about 150 lines of Lisp and 30 of raw code.

---

## 6. Framebuffer Console (UEFI GOP)

- **Find:** the boot info block (BOOT.md 3) gives base, width, height, stride
  and pixel format (BGRX/RGBX 32 bpp only; others are ignored).
- **Mapping:** write-combining via `hal:map-mmio :type :wc` (HAL.md 8.4).
- **Text mode:** 10x20 bitmap font (DECISIONS.md D225; 128 by 40 cells at 1280x800) compiled into the kernel for codes 32 to
  126, and the Basic Multilingual Plane from the boot volume, wide characters
  in two cells (DECISIONS.md D188); cell grid from resolution; per-cell attribute byte
  (16 colours). A back buffer in static memory is composed and copied to the
  framebuffer in dirty-row spans, avoiding slow reads from WC memory.
- **Operations:** put cell, scroll (memmove inside the back buffer, flush),
  cursor (inverse-video cell), clear, set colours; ANSI escape subset
  `CSI m H J K A B C D` for colours and cursor.
- **Emergency path:** writes directly to the framebuffer without the back
  buffer (HAL.md 9.1), so panic output appears even when the driver's
  state is corrupt.
- **Mode setting:** the GOP mode chosen by the loader is kept, except under
  QEMU, where the runtime's graphics (DECISIONS.md D82) changes the Bochs VGA's
  mode through its DISPI ports. Native GPU drivers are out of scope.
- **Runtime graphics (D82, implemented):** `clc-runtime/graphics.lisp` finds the
  framebuffer (the Bochs VGA, else the GOP mode a console kernel recorded) and
  draws into a heap back buffer (`canvas`) flushed by dirty rectangle, with a
  text `terminal` on it.

---

## 7. PS/2 Keyboard and Mouse (i8042)

- **Find:** ACPI/FADT boot flags (8042 present), else probe ports 0x60/0x64
  with a bounded self-test; absent on some hardware, in which case USB HID
  (section 8) is the keyboard.
- **Controller setup:** disable ports, flush, self-test (0xAA), enable
  interrupts IRQ 1 (keyboard) and IRQ 12 (mouse), scan-code set 2 with
  translation off, enable scanning.
- **Handler (raw):** read port 0x60 into a static 64-byte scan-code ring and
  wake the input thread. Level handling: both are edge ISA lines routed via
  IOAPIC overrides from the MADT (HAL.md 6.1).
- **Decoder (deferred):** a state machine for set 2 (E0/E1 prefixes, break
  codes) produces key events `(key-code . press/release)`; a keymap
  (US layout, tables are data) maps to characters with shift/ctrl/alt/
  caps/num tracking; auto-repeat by the timer heap (OS.md 6.6).
- **Mouse:** 3-byte packets (IntelliMouse 4-byte if detected) into the same
  event ring as relative motion and buttons.
  *Implemented (D124, `clc-runtime/mouse.lisp`):* a thread waits for IRQ 12
  (D174; it polls at 100 Hz where the interrupt cannot be routed). The aux port is enabled
  (0xA8, clock and interrupt on in the command byte), then
  the mouse gets 0xF6 (defaults) and 0xF4 (reporting). The keyboard and the mouse
  share one drain of port 0x60 (`i8042-drain`): aux bytes go to the mouse,
  keyboard bytes are queued for the console. Packets are 3-byte only, with no
  IntelliMouse wheel. They move an absolute pointer clamped to the screen and
  call hooks; the pointer is drawn over the canvas (`set-canvas-cursor`).
- **LEDs:** set via command 0xED.

---

## 7a. Hyper-V Synthetic Keyboard (VMBus) — implemented

A Hyper-V generation 2 VM has no i8042: its keyboard is a VMBus device, the
synthetic keyboard (interface class `F912AD6D-2B17-48EA-BD65-F927A61C7684`).
It delivers scan-code set 1, so it shares the PS/2 decoder. The protocol
reference is the Linux `hyperv-keyboard` driver (VMBus has no public
specification).

- **Find and open (`vmbus.lisp`):** `vmbus-probe` (from `storage-probe`) opens
  the keyboard's offer like StorVSC's: one GPADL for rings of 1 + 16 pages
  each way, inbound interrupts masked (polled).
- **Protocol:** every message starts with a 32-bit type. The guest sends a
  protocol request (type 1, then version 1.0 = `#x10000`) as in-band data with
  a completion requested. The host answers with a protocol response (type 2,
  then a status; bit 0 = accepted). Keystrokes are type 3: make code (16 bits),
  reserved (16), info (32: bit 0 Unicode, 1 break, 2 E0 prefix, 3 E1 prefix).
  Type 4 (LED indicators) is not sent.
- **Hand-off:** once the response accepts, `vkbd-publish` writes the inbound
  ring header's address and the ring's data size - 1 to the console block
  (`:vkbd-ring`, `:vkbd-mask`). From then on only the kernel reads the ring;
  the boot prints `DJOS: VMBus keyboard ready`.
- **Polling (`kernel.lisp`, `:vkbd-poll`):** the console's `:input-wait` polls
  the ring after COM1 and PS/2. It consumes every packet. A keystroke becomes a
  set-1 byte (`#x80` for a break, preceded by `#xE0` for an E0 key) and goes
  through `:scancode-char`, the decoder `:ps2-poll` also uses (US layout, Shift,
  Ctrl, Caps Lock, right Ctrl and keypad Enter). A Unicode key-down event, which
  the host sends for typed text (`Msvm_Keyboard.TypeText`, a clipboard paste),
  carries the character itself; characters above 255 are dropped. E1 (Pause)
  events are dropped.
- **Limits:** polled only (no interrupts), so keys typed while Lisp code runs
  wait in the 64 KiB ring until the next read; the host is never signalled that
  ring space was freed, which is harmless at keyboard rates. No LEDs.
- **The genesis listener (CLC):** `system.lisp` has the same VMBus client in
  Common Lisp (`vmbus-keyboard-start`: SynIC, contact, offers, GPADL, open,
  protocol 1.0), using CLC primitives `%cpuid`, `%rdmsr-lo`, `%wrmsr`,
  `%hypercall`, `%hypercall-fast` and `mfence`. It hands the ring to the
  console with `vkbd-attach`, and since D97 the decoder is Lisp too
  (streams.lisp `vkbd-poll` and `scancode-char`, called from `input-poll`);
  the kernel's console only probes for the UART and the i8042. The listener disk's kernel is built with the
  console for this; where nothing answers on VMBus (QEMU with WHPX reports a
  Microsoft hypervisor) the listener starts at once with
  `DJOS: VMBus: no connection`.

---

## 7b. Hyper-V synthetic mouse (VMBus) — implemented

`mouse-start` opens class `CFA8B69E-5B4A-4CC0-B98B-8BA1A1F3F95A` on demand.
Over in-band pipe data it requests SynthHID 2.0, waits for approval and
acknowledges the initial device information. The fixed seven-byte report has
a button byte, absolute little-endian X and Y (0..32767) and a wheel delta.
`mouse.lisp` scales the axes to the requested screen size and delivers left,
right and middle buttons through the same hooks as PS/2. Wheel and extra
buttons are ignored. See D127 and `test-hyperv-genesis.ps1`.

---

## 8. xHCI and USB HID

Needed on hardware without PS/2; P1.

- **Controller:** PCI class 0x0C03 prog-if 0x30. BAR0 mapped uncached.
  Handoff from firmware via USB Legacy Support capability (BIOS-owned
  semaphore) before reset.
- **Rings:** command ring, event ring (one interrupter, MSI-X vector 0),
  transfer rings per endpoint; DCBAA, scratchpad buffers and all TRB memory
  from the DMA pool; 64-byte contexts when `CSZ` is set.
- **Enumeration (deferred thread):** port status change events, reset port,
  enable slot, address device, read descriptors, configure endpoints. Hubs
  (one level) supported; hot-plug handled by port events.
- **HID class:** boot protocol keyboard and mouse (interface class 3,
  subclass 1) first; report-protocol parsing for ordinary HID descriptors later.
  Interrupt-IN endpoints are polled by the controller at the
  endpoint's interval; each completed transfer event goes through the raw
  handler to the HID decoder, which feeds the same input event ring as PS/2.
- **Not in v1:** mass storage (BOT/UASP), isochronous, USB 3 hubs beyond
  basic, power management.

Built (M9, `clc-runtime/xhci.lisp`, DECISIONS.md D106): a first step of the above.
- Controller: the first one, taken from the firmware (USB Legacy Support), reset, then given the
  DCBAA, scratchpads, a 64-TRB command ring and a 256-TRB event ring in the DMA pool, with 32- or
  64-byte contexts.
- Polled: no interrupter is enabled. The event ring is read while a command or transfer is
  awaited, and by the console's input poll.
- Enumeration at `usb-start`, root ports only: port reset, Enable Slot, Address Device, the device
  descriptor (EP0's packet size corrected by Evaluate Context), the first configuration set.
- HID: boot keyboards in the boot protocol with idle 0. The interrupt-IN endpoint is configured and
  kept full of 8-byte transfers. Each report becomes scan-code set 1 make and break codes for the
  PS/2 decoder, so layouts and modifiers are shared.
- Hubs (D109): USB 2.0 hubs, found at `usb-start` and enumerated recursively to four hubs below a
  root port; devices behind them are addressed by route string, with TT fields behind a high-speed
  hub.
- Not yet: USB 3 hubs, mice (found, not used), report protocol, hot plug, interrupts, USB 3 link-state
  handling beyond what the controller does itself.

**USB/IP** (`clc-runtime/usbip.lisp`, DECISIONS.md D211): devices of another machine, over TCP port 3240,
one connection per device. No controller is involved and nothing is shared with the xHCI driver but the list
`usb-devices` returns.
- `usbip-attach` lists what the host shares, imports one device, reads its configuration and name and sets
  the configuration; `usbip-detach` closes the connection, which gives the device back.
- Transfers: `usbip-submit` (control, bulk, interrupt, isochronous), `usbip-submit-many`, `usbip-wait`,
  `usbip-cancel` (USBIP_CMD_UNLINK, for any number at once), and `usbip-control`. Several may be under way, from several threads; answers are kept
  by number until their waiter takes them. A driver finds the endpoints in `usbip-device/configuration`.
- Not yet: a keyboard through it, and any authentication or encryption: the protocol has none.

**Cameras and capture cards** (`clc-runtime/camera.lisp`, DECISIONS.md D212, D213): USB video class, one motion JPEG picture
at a time.
- `camera-snapshot` returns a JPEG file's octets, 1280x720 by default. It attaches a camera that is not
  attached for the picture only.
- Probe (26, 34 or 48 bytes by the class version) and commit (as long as the answer to the probe). A picture is
  whole if its payloads have no error flag and it has a JPEG's start and end.
- Isochronous stream (the Facecam): the largest alternate setting that is needed and has packets of at most 8191
  bytes (usbipd-win's limit), 1.5 s for the exposure, then ten transfers of 96 packets at once.
- Bulk stream (the 4K X): one payload in a transfer, 8 MB of transfers always under way, and the first 1.5 s
  thrown away. Clearing the endpoint's halt feature stops it.
- What the camera does wrong is a `camera-error`, with a type below it for each reason. A transfer that is not
  answered is taken back when its waiter gives up (`call-with-camera-transfer`, `call-with-camera-stream`).
- Not yet: moving pictures, uncompressed formats, camera controls, cameras on the xHCI driver.

---

## 9. virtio (common) and virtio-blk

### 9.1 virtio PCI transport (modern, 1.0+)
Shared by blk, net and future devices: `OS.DRIVERS.VIRTIO`.

- Vendor 0x1AF4; modern device IDs 0x1040+type; legacy/transitional
  devices (0x1000-0x103F) are **not** supported.
- Capabilities (PCI vendor-specific) locate the common config, notify,
  ISR and device-specific regions inside BARs.
- Initialisation: reset, ACKNOWLEDGE, DRIVER, feature negotiation
  (`VIRTIO_F_VERSION_1` required; `RING_EVENT_IDX`, indirect descriptors optional),
  FEATURES_OK, queue setup, DRIVER_OK.
- **Split virtqueues** only (packed ring later): descriptor table, avail ring and
  used ring in one DMA allocation per queue, aligned per spec. Memory
  ordering on x86-TSO needs only a compiler barrier between writing a
  descriptor/avail entry and the avail index publication, plus a full
  `mfence` before reading `used.flags` if event-index is used
  (HAL.md 8.3).
- **Interrupts:** MSI-X, one vector per queue plus one for configuration
  changes; fallback to the ISR status register on a legacy GSI.
- **Notify:** doorbell write per queue to the notify BAR.

### 9.2 virtio-blk
- Device ID 0x1042 (type 2). Features used: `SIZE_MAX`, `SEG_MAX`,
  `BLK_SIZE`, `FLUSH`, `MQ` optional.
- Request: 16-byte header descriptor, data descriptor chain (up to `seg_max`
  segments), 1-byte status. Sector size 512; presented as 4 KiB logical
  blocks to the block layer (OS.md 11) by coalescing; devices with a
  smaller `blk_size` than 4 KiB are accepted if 4 KiB aligned I/O is possible.
- **Block-layer interface** (section 14): `READ-BLOCKS`, `WRITE-BLOCKS`,
  `FLUSH` map to `T_IN`, `T_OUT`, `T_FLUSH`.
- **Raw handler:** pop the used ring, store the status in the tag table,
  `wake`. **Deferred:** call completions.
- Queue depth: min(device, 128).

---

## 10. NVMe

**Implemented first in the CLC runtime (DECISIONS.md D52), as a reduced form
of this section.** `clc-runtime/nvme.lisp` has one admin queue pair and one
I/O queue pair of 16 entries each, with the I/O completion queue on MSI-X. It
makes every active namespace with 512-byte blocks a block device of D49, with
one command in flight per controller. There is no reset on `CSTS.CFS` and no
`CC.SHN` shutdown. The specification below is the target.

- **Controller:** PCI class 0x0108 prog-if 0x02. BAR0 (64-bit) mapped uncached.
  Version >= 1.3 required.
- **Reset and init:** disable (`CC.EN=0`, wait `CSTS.RDY=0`), program
  `AQA/ASQ/ACQ`, set page size 4 KiB, `IOSQES=6`, `IOCQES=4`, enable and wait
  ready with the timeout `CAP.TO`.
- **Queues:** one admin queue pair (32 entries) and one I/O queue pair per
  CPU up to the controller's limit (256 entries each, in the DMA pool),
  created with Create I/O CQ/SQ (CQ with its own MSI-X vector targeted at that
  CPU). A submitter uses its CPU's queue, so there is no cross-CPU contention.
- **Identify:** controller (model, `MDTS`, volatile write cache) and namespace
  list; v1 uses the first active namespace with LBA format of 512 or 4096
  bytes and no metadata (formats with metadata are skipped).
- **I/O:** Read/Write with PRP lists (PRP1/PRP2, list pages from DMA pool; SGL
  not used); Flush if a volatile write cache exists; Dataset Management
  (deallocate) for future `TRIM`. Maximum transfer = min(`MDTS`, 1 MiB).
- **Completion:** phase-bit scan of the CQ in the raw handler; status stored
  in the tag table; doorbell updated with the new head.
- **Errors:** non-zero status -> `:device-error` with (SCT, SC); controller
  fatal status (`CSTS.CFS`) triggers a controller reset and requeue
  once, then `:device-error` for in-flight requests.
- **Shutdown:** on `DETACH` and on system shutdown, set `CC.SHN` and wait for
  `CSTS.SHST`, so the volatile cache is flushed (HAL.md 10).

---

## 11. virtio-net

**Implemented first in the CLC runtime (DECISIONS.md D44), polled, as a reduced
form of this section:** `clc-runtime/virtio-net.lisp` drives devices 0x1041 and
0x1000 (transitional) on the modern transport, negotiating VERSION_1 and MAC
only. It has queues of at most 64 entries with 2 KiB buffers, no interrupts,
receive drained by `net-poll`, and transmit one frame at a time. Above it are
Ethernet, ARP, IPv4, ICMP echo, UDP, DHCP, DNS and client-side TCP
(`network-start`, `arp-resolve`, `ping`, `udp-open`/`udp-send`/`udp-receive`/
`udp-close`, `resolve-host`, `tcp-connect`/`tcp-write`/`tcp-read`/`tcp-close`,
`network-status`). The specification below is the target for the L2 driver.

- Device 0x1041 (type 1), uses the transport of 9.1. Features: `MAC`,
  `STATUS`, `CSUM`/`GUEST_CSUM` optional, `MRG_RXBUF` required, `MQ` optional.
- Queues: receive queue 0, transmit queue 1 (control queue unused in v1).
- **Receive:** descriptors point to fixed 2 KiB buffers in the DMA pool, 256 of
  them; the raw handler drains the used ring and enqueues frame references in
  the static receive ring; the deferred half hands frames to the stack
  (OS.md 12) and recycles buffers.
- **Transmit:** the stack copies a frame into a DMA buffer (zero-copy is
  later), posts the descriptor; completions recycle the buffer.
- **Interface:** `OS::NETWORK-DEVICE` (`SEND-FRAME`, receive ring)
  (OS.md 12); MAC address and link state from the device config space.

---

## 11a. Hyper-V NetVSC — implemented

**Implemented in the CLC runtime (DECISIONS.md D66), polled:** `clc-runtime/netvsc.lisp`
drives the synthetic network adapter (interface class
`F8615163-DF3E-46C5-913F-F2D2F965ED0E`) on the VMBus connection of `system.lisp`
and the channel code of `storvsc.lisp`. `network-start` uses it when there is no
virtio-net function. It hands net.lisp a `nic` whose `receive-fn` and `send-fn`
are its own, and whose `wait-word` is the channel's inbound write index. The
layouts follow Linux's `hv_netvsc` and FreeBSD's `hn`, as VMBus has no public
specification.

- **Channel:** rings of 1 + 16 pages each way (`hv-open`), inbound interrupt
  masked.
- **NVSP** (in-band, 32-bit message type first, 40-byte messages):
  - INIT (1) with minimum = maximum = the version tried: #x60000, #x40000,
    #x30002, 2. The host answers INIT_COMPLETE (2), status 1 = success.
  - From #x30002: SEND_NDIS_CONFIG (125), MTU 1514 at +4, capabilities at +12
    (bit 3, VLAN). No completion requested.
  - SEND_NDIS_VERSION (100): major 6 at +4, minor at +8 (1, or 30 above #x40000).
    No completion requested.
  - SEND_RECV_BUF (101): GPADL handle at +4, id #xCAFE at +8, for a 2 MiB buffer.
    The answer is SEND_RECV_BUF_COMPLETE (102): status at +4, section count at
    +8, then the sections.
- **RNDIS** messages are carried by SEND_RNDIS_PKT (107): channel type at +4 (0
  data, 1 control), send-buffer section #xFFFFFFFF (none) at +8.
  - **DJOS sends** each one from a send slot (256 of 2 KiB) as a GPA-direct packet
    (type 9, one range), completion requested; the transaction ID names the slot.
    The host's completion (type 11, SEND_RNDIS_PKT_COMPLETE 108) frees the slot. For
    a TCP segment it comes only when the program on the host has read the data, so
    the slots are taken in any order (D213).
  - **The host sends** transfer-page packets (type 7). Their ranges (byte
    count, offset from +24) hold RNDIS messages in the receive buffer. Each
    packet is completed with NVSP 108, status 1, under its own transaction ID.
  - **Control:** INITIALIZE (2; 1.0, max transfer #x4000); QUERY (4) of
    OID_802_3_PERMANENT_ADDRESS #x01010101; SET (5) of
    OID_GEN_CURRENT_PACKET_FILTER #x0001010E = #x0B. Completions are
    #x80000002/4/5, matched by request ID, with the status at +12.
  - **Data:** PACKET_MSG (1), 44-byte header, data offset at +8 (from +8),
    length at +12. The host may put per-packet information after the frame.
  - The host also sends INDICATE_STATUS (7), media connect; it is ignored.
- **Not used:** NVSP 6.1 (RNDIS INITIALIZE goes unanswered without its RSC
  capability), the send buffer, sub-channels, offloads.

---

## 12. AHCI / SATA (P2)

- Controller: PCI class 0x0106 prog-if 0x01, BAR5 (ABAR) uncached; AHCI
  mode only (no legacy IDE).
- Setup: BIOS/OS handoff if supported, global reset, `AE=1`, per-port:
  stop engines, allocate the command list (1 KiB), FIS receive area (256 B) and
  command tables from the DMA pool, enable FIS receive and start.
- Commands: `READ DMA EXT`/`WRITE DMA EXT` and `FLUSH CACHE EXT` through
  NCQ (`READ/WRITE FPDMA QUEUED`) when the device supports it, depth min(device,
  32); PRDT entries of up to 4 MiB.
- Detection: `IDENTIFY DEVICE` for capacity, logical/physical sector size,
  NCQ depth and write-cache flush. ATAPI devices are ignored.
- Interrupt: MSI preferred; per-port interrupt status cleared in the raw
  handler; completion bits (`PxCI`/`PxSACT`) scanned into the tag table.

Built (M6, `clc-runtime/ahci.lisp`): a first step of the above. Global reset, `AE=1`, one
command slot per port (one request in flight per disk, under its mutex), the 64 KiB block
buffer in one PRDT entry, `IDENTIFY DEVICE` (LBA48 capacity, model), `READ/WRITE DMA EXT`
and `FLUSH CACHE EXT`, completion by MSI (one vector per controller, edge) or polling.
Not yet: BIOS/OS handoff, NCQ, sector sizes other than 512, hot plug, port multipliers.

---

## 13. e1000 / e1000e (P2)

- **Devices:** Intel 8254x (QEMU `e1000`: 8086:100E) and 82574L (`e1000e`:
  8086:10D3); register-compatible subset.
- **Setup:** reset, read MAC from EEPROM/RAL-RAH, set receive descriptor ring
  (256 x 16 bytes + 2 KiB buffers) and transmit ring (256 x 16 bytes) in the DMA
  pool, enable `RCTL`/`TCTL`, interrupt mask for RXT0/RXDMT0/LSC/TXDW.
- **Raw handler:** read ICR (clears causes), advance RX head, wake. Transmit
  uses legacy descriptors with RS to learn completion.
- **Link:** PHY auto-negotiation; status from `STATUS.LU`; link changes are
  reported to the stack.

Built (M9, `clc-runtime/e1000.lisp`, DECISIONS.md D105): a first step of the above.
- Devices: the 8254x family and the 82574L (`*e1000-devices*`).
- Setup: reset, then the MAC from RAL/RAH (else EERD, in the 8254x's or the 82574's layout).
- Rings: 64 receive descriptors with 2 KiB buffers (CRC stripped, broadcast accepted) and 16
  transmit descriptors, legacy format.
- Interrupts: RXT0/RXO/RXDMT0/LSC by MSI where the function offers it (82574L), else on its INTx
  line, level-triggered (D98). There is no raw handler. With the receive ring empty, the driver's
  thread reads ICR and unmasks the line.
- Transmit: one frame at a time, waiting for DD.
- Not yet: link changes reported, more than one frame in flight, MSI-X, the newer PCH parts
  (I217/I218/I219, which need more PHY and power setup).

---

## 14. Block-Layer Glue

All storage drivers implement `OS::BLOCK-DEVICE` (OS.md 11):

```lisp
(READ-BLOCKS  device first-block count buffer k-ok k-error)
(WRITE-BLOCKS device first-block count buffer k-ok k-error)
(FLUSH        device k-ok k-error)
(BLOCK-COUNT device) (BLOCK-SIZE device)       ; 4096
```
- `buffer` is a pinned or static/DMA **raw buffer**; for moving-heap vectors
  callers copy through a bounce buffer from the DMA pool, never passing a
  movable object to a driver (OS.md 10.2).
- Completion continuations run in thread context (deferred half); blocking
  variants park the thread (OS.md 6.5).
- **Partitions:** GPT is parsed by the block layer; the EFI System Partition
  is exposed as read-only FAT32 for cold-load FASLs and saved cores
  (OS.md 11, BOOT.md 8), the LFS partition (LFS.md; recognised by its superblock), and the basic-data
  partition named `DJOS-DATA` as the read-write FAT32 data volume shared with
  Windows (DATA-DISK.md 2.3). DATA-DISK.md 4 specifies a first, polled
  version of this layer with its block cache.
- Device naming: `nvme0n1`, `vda`, `sda`; the **root device** is chosen by
  the `root=` command-line option or by the device the loader booted from.

---

## 15. Boot Order and Early Bring-up

| Step | Driver | Depends on |
|------|--------|------------|
| 1 | UART (polled) | HAL H0 (HAL.md 3.1) |
| 2 | framebuffer text sink | boot info |
| 3 | console stream, PS/2, USB HID | HAL H3, H5 |
| 4 | root storage: virtio-blk or NVMe; on Hyper-V, VMBus then StorVSC (DATA-DISK.md 8-9) | HAL H5-H6, DMA pool |
| 5 | FAT32 read of the boot volume; cold-load FASL read continues (BOOT.md 8) | block layer |
| 6 | LFS mount (OS.md 11) | root device |
| 7 | network, AHCI, e1000 | after REPL |

During the cold load (BOOT.md 8) drivers 1-4 are compiled into the first
image by the cross-compiler (OS.md 1.2) and brought up in this order from
the runtime core; later drivers load as ordinary FASLs.

---

## 16. Save and Restore

Driver instances, queues and rings are **hardware state** and are not valid
after a restore (HAL.md 13, SAVE-RESTORE.md 4):

- DMA memory and static rings are re-allocated; request tables are cleared.
- Devices are rediscovered by the bus layer, matched by
  (address, IDs) and **re-attached** by `ATTACH`; the device and block-device
  objects persist so open streams and file systems can be re-bound.
- Requests in flight at save time are impossible: `save-lisp-and-die`
  quiesces storage first (flush, stop queues) before the dump
  (SAVE-RESTORE.md 2).
- A device missing on restore becomes `:detached`; an `OS::DEVICE-ERROR`
  with outcome `:removed` is delivered to its pending requests.

---

## 17. Testing

- **QEMU matrix:** `q35` with `nvme`, `virtio-blk-pci`, `virtio-net-pci`,
  `e1000`, `ahci`, `usb-kbd`, `qemu-xhci`, `-serial stdio`, `-smp 4`; plus
  `pc` with PS/2.
- **Unit tests** against **software models**: a Lisp model of an NVMe
  controller, a virtqueue and a 16550 let handler logic (ring arithmetic,
  completion scan, scan-code state machine) run on the host before hardware.
- **Stress:** random-offset block read/write with checksums on every storage
  driver, 1M operations at queue depth max; network ping flood; hot-unplug in
  QEMU (`device_del`) for USB and virtio.
- **Fault injection:** drop completions, report error statuses, delay
  interrupts; the timeout path must return `:timeout` and recover.
- **Golden-byte tests** (LAP.md 13) for the raw handlers.

---

## 18. Non-Goals and Open Issues

1. IOMMU: VT-d confines every device to the DMA pool once `iommu-start` runs, as the listener does
   (D110, D112); without VT-d,
   or on AMD-Vi, a buggy device or driver can corrupt memory (HAL.md 17).
2. Single queue per NIC; no RSS or offloads beyond checksums.
3. No hot-plug of storage controllers; USB and virtio-over-PCI hot-plug only
   remove devices already attached.
4. No power management (suspend, runtime PM, ASPM, NVMe power states).
5. USB mass storage and a wireless stack are future work.
6. Drivers are trusted: there is no isolation between a driver and the
   rest of the single address space (OS.md 15).

---

## 19. Cross-References

- OS.md 5.1-5.3, 6.5, 6.6, 7, 10.1-10.4, 11, 12, 14, 15: interrupt classes, wake, timers, locks, devices, storage, networking, monitor.
- HAL.md 3.1, 6.1-6.6, 8.3-8.7, 9.1, 10, 12, 13, 17: init phases, interrupts, ordering, MMIO, DMA, PCI, console, power, errors, restore.
- SYS-RAW.md 4, 8.3: raw restrictions, raw structs for register maps.
- COMPILER.md 9, 9.7, 9.10: continuation outcomes, defaults, async operations.
- BOOT.md 3, 8: boot info, cold-load FASLs.
- THREADS.md 7: interrupt requests to threads.
- SAVE-RESTORE.md 2, 4: quiesce before save, restore.
- LAP.md 13: golden-byte tests.
- DATA-DISK.md 2-9: the FAT32 data disk shared with Windows, the first block layer, VMBus and StorVSC.
