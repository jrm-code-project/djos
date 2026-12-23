# DJOS Architectural Specification: Hardware-Interrupt Mouse Driver (IRQ 12)

> **Implemented, with changes:** this is the original proposal; [D174](decisions/threads-and-interrupts.md) records what was built. The driver keeps its thread, which waits for IRQ 12 instead of polling.

- **Target Systems:** Bare-Metal x86-64, QEMU (whpx/tcg/kvm), Hyper-V Generation 2 (VMBus fallback)
- **Ring Level:** Ring 0 Native Common Lisp & LAP Assembler
- **Files Affected:**
  - `clc-runtime/mouse.lisp` (i8042 aux config, packet decode, thread elimination)
  - `kernel-program.lisp` / `kernel-cpu.lisp` (IOAPIC Redirection Table Entry 12, IDT vector assignment)

---

## 1. Problem Statement & Architecture Goal
Currently, `clc-runtime/mouse.lisp` operates the PS/2 auxiliary mouse in a polling loop:
- `mouse-enable` explicitly masks off the mouse interrupt:
  `(i8042-write #x60 (logand config (lognot #x22)))`
- `mouse-start` spawns a background thread running `(sleep 1/100)` to drain port `#x60`.
This introduces 0–10ms of cursor latency, wastes CPU cycles, and causes dropped movement deltas during rapid bursts.

**The Goal:**
Replace the 100 Hz sleep polling thread with true zero-latency hardware interrupts over **IRQ 12** via the I/O APIC and i8042 auxiliary port.

---

## 2. Technical Invariants & Implementation Steps

### Step 1: IOAPIC Redirection & IDT Vector Setup
1. **Vector Assignment:** Assign IDT vector **`#x3C`** (decimal 60) for IRQ 12 (or adjacent to the keyboard vector `#x31` / IRQ 1).
2. **IOAPIC RTE 12 (Redirection Table Entry 12):**
   - Address in IOAPIC register space: `0x10 + (2 * 12) = 0x28` (low 32 bits), `0x29` (high 32 bits).
   - Configure Low 32 bits:
     - Vector: `#x3C`
     - Delivery Mode: `000` (Fixed)
     - Destination Mode: `0` (Physical)
     - Pin Polarity: `0` (Active High)
     - Trigger Mode: `0` (Edge-triggered for standard PS/2 mouse)
     - Mask: `0` (Unmasked)
   - Configure High 32 bits:
     - Destination APIC ID: `0` (Bootstrap Processor / BSP).
3. **ISR Stub (`:irq-mouse`):**
   - Follow `:irq-common` conventions:
     - Save volatile scratch registers.
     - Read port `#x64` (Status Register). Verify bit 0 (Output Buffer Full) and bit 5 (Auxiliary Device Output Buffer Full).
     - If set, read port `#x60` (Data Register) into an 8-bit accumulator (`AL`).
     - Invoke Lisp dispatch routine or enqueue byte into a ring buffer.
     - Send End-Of-Interrupt (EOI) to Local APIC (`mov dword [0xFEE000B0], 0`).
     - `IRETQ`.

---

### Step 2: i8042 Controller Configuration (`clc-runtime/mouse.lisp`)
In `mouse-enable`, reconfigure the i8042 Command Byte to enable the second PS/2 port and its interrupt:

```lisp
(defun mouse-enable ()
  "Enable the i8042 auxiliary clock WITH IRQ 12, reset mouse defaults and enable reporting."
  (and (/= (%io-in8 #x64) #xFF)
       ;; 1. Enable auxiliary device interface (Port 2)
       (i8042-write #x64 #xA8)
       
       ;; 2. Read Controller Configuration Byte (Command 0x20)
       (i8042-write #x64 #x20)
       (let ((config (i8042-reply nil)))
         (and config
              ;; 3. Write Controller Configuration Byte (Command 0x60)
              ;; Set Bit 1: Enable Aux Interrupt (IRQ 12)
              ;; Clear Bit 5: Enable Aux Clock line
              (i8042-write #x64 #x60)
              (i8042-write #x60 (logior (logand config (lognot #x20)) #x02))))
       
       ;; 4. Reset to defaults (0xF6) and enable streaming data reporting (0xF4)
       (mouse-command #xF6)
       (mouse-command #xF4)))
```

---

### Step 3: PS/2 Packet Assembly & Coordinate Math
Standard PS/2 mouse streams 3-byte packets:
- **Byte 0 (Flags):**
  - Bit 0: Left Button
  - Bit 1: Right Button
  - Bit 2: Middle Button
  - Bit 3: Always `1` (Crucial sync check!)
  - Bit 4: X sign bit (1 = negative)
  - Bit 5: Y sign bit (1 = negative)
  - Bit 6: X overflow
  - Bit 7: Y overflow
- **Byte 1:** X delta (8-bit signed integer combined with Bit 4)
- **Byte 2:** Y delta (8-bit signed integer combined with Bit 5)

**Stream Synchronization Invariant:**
If `(logbitp 3 byte)` is 0 on index 0, the stream is out of phase: immediately discard and wait for the true packet header.

**Coordinate Inversion:**
PS/2 hardware considers positive Y as **upward** motion, whereas framebuffer raster displays consider positive Y as **downward** motion.
```lisp
(defun mouse-packet-done (m)
  (let* ((p (mouse/packet m))
         (flags (aref p 0))
         (dx (if (logbitp 6 flags) 0 (- (aref p 1) (if (logbitp 4 flags) 256 0))))
         (dy (if (logbitp 7 flags) 0 (- (aref p 2) (if (logbitp 5 flags) 256 0)))))
    ;; Screen Y = Current Y - dy
    (mouse-update m (+ (mouse/x m) dx) (- (mouse/y m) dy) flags)))
```

---

### Step 4: Eliminate Polling Thread in `mouse-start`
With interrupts driving `mouse-byte`, remove the 100 Hz polling loop:
```lisp
(defun mouse-start (&key (width (let ((fb (framebuffer))) (if fb (framebuffer/width fb) 640)))
                         (height (let ((fb (framebuffer))) (if fb (framebuffer/height fb) 480))))
  "Starts the Hyper-V or interrupt-driven PS/2 mouse."
  (or *mouse*
      (let ((ch (ignore-errors (vmouse-open))))
        (when (or ch (ps2-mouse-start))
          (let ((m (make-mouse width height)))
            (setf (mouse/x m) (floor width 2) (mouse/y m) (floor height 2))
            (setq *mouse* m)
            (if ch
                ;; Hyper-V VMBus synthetic device
                (setf (mouse/thread m)
                      (make-thread (lambda () (vmouse-run m ch)) :name "Hyper-V mouse"))
                ;; PS/2 Hardware Interrupts: Hook handler directly; no polling thread needed!
                (setq *ps2-aux-byte* #'mouse-byte))
            t)))))
```

---

## 3. Verification Protocol
1. Boot DJOS in QEMU with a window:
   `powershell -File .\run-qemu.ps1`
2. Evaluate `(djos-system:mouse-start)`.
3. Add a test cursor hook:
   `(djos-system:add-mouse-hook (lambda (x y btn) (format t "Mouse: ~D, ~D (~B)~%" x y btn)))`
4. Move the mouse across the QEMU window—coordinates should stream smoothly with zero latency and zero dropped packets.

