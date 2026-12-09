# Decision D45: Threads and Interrupts

Part of the decision log; [DECISIONS.md](../DECISIONS.md) is the index and states the rules.

Milestone M5 (STRATEGY.md): asynchronous interrupts, threads and the scheduler, and how the
implementation gets from a single polled CPU to the model of THREADS.md and OS.md 3-8.

## D45. M5 follows the specified model, built up in five steps (STRATEGY.md M5; THREADS.md; OS.md 3-8; HAL.md 3.1, 6, 7; D6, D23, D24)
**Problem.** M5 is specified as preemption anywhere outside pseudo-atomic sections, IPI
stop-the-world, conservatively scanned contexts (D6, D24), a thread block at R13 with TLS special
bindings (D23, THREADS.md) and per-CPU blocks through GS (OS.md 3.2). The implementation differs
from that in every respect. R13/R14 are the cons allocation pointer and limit. CLC binds specials
shallowly in symbol value cells, and its unwind chain, binding chain and values buffer sit at fixed
static addresses. The collector copies and rewrites the words of a single stack in place, with no
pinning. And the kernel takes no asynchronous interrupt at all. Polled safepoints would fit the
current collector with less work, but D6 and D24 reject them.

**Decision.** M5 implements the specified model, not polled safepoints. It is built in this order,
with each step verified before the next:
1. **Interrupts and the timer** (HAL.md H3 and part of H4). See below.
2. **The thread block at R13** (THREADS.md 2-3). Allocation regions and the chain heads move into
   the block, which changes the register convention in the kernel, `compiler.lisp` and CLC.
3. **TLS special bindings** (THREADS.md 4), in CLC's code generator and runtime.
4. **Threads and a preemptive scheduler on one CPU** (THREADS.md 6, 9, 10; OS.md 5-7). This needs
   pseudo-atomic allocation sequences, so that no raw or interior heap pointer is live in a
   register where a thread can be preempted, and a collector that scans every thread's stack,
   context and TLS area.
5. **SMP**: per-CPU blocks through GS, AP bring-up, IPIs and stop-the-world (OS.md 3, 8; GC.md 9.1).

Step 1, as built:
- The kernel installs interrupt gates for all 256 vectors. Vectors 32-255 have 16-byte stubs that
  push the vector and enter `:irq-common`. That routine builds a frame laid out like the context
  record of THREADS.md 9, with the vector and the CPU's frame after it, and runs on the interrupted
  stack (OS.md 4.3). Only the timer (`VEC_TIMER` #xF8) and the spurious vector (#xFF) are handled.
  Any other vector is counted, and acknowledged only if its in-service bit is set: Hyper-V's SINT2,
  which the VMBus code unmasks with auto-EOI, must not be acknowledged a second time.
- `:interrupt-setup` masks the 8259s and enables the local APIC: xAPIC through an uncached MMIO
  window, or x2APIC through MSRs if the firmware left it on. It masks LINT0 and the error,
  performance and thermal LVTs, calibrates the timer, starts it periodic at 1000 Hz with divide 1,
  and sets RFLAGS.IF before the kernel calls into Lisp (`kernel-program :interrupts`, default true).
  A trap that recovers through the REPL guard sets IF again, because the page fault that reports a
  stack overflow arrives through an interrupt gate.
- **Calibration** deviates from HAL.md 7.2, which asks for the HPET or PM timer and a median of
  three windows. One 50 ms window of PIT channel 2 measures the local APIC timer and the TSC
  together. Without a PIT, Hyper-V's frequency MSRs (0x40000022/0x40000023) are used, and with
  neither the kernel guesses 100 MHz. The PIT comes first because QEMU on the Windows Hypervisor
  Platform reports the Hyper-V MSRs too, while its APIC timer counts at a different rate from the
  one they give. No ACPI parsing is needed yet.
- Until step 5 brings per-CPU blocks, the timer state lives in an interrupt state block at static
  base + 12288 (`*interrupt-fields*`: tick count, APIC mode and base, counts per millisecond,
  calibration source, unexpected-vector count). It is exported as `GENERIC-INTERRUPT-STATE` and read
  by the CLC primitive `%interrupt-state`. The CLC runtime takes its TSC rate from this block, not
  from one second of the RTC. Ticks are for scheduling slices, not time: QEMU under TCG drops
  periodic ticks the slow guest has not taken yet. Time comes from the TSC.

**Rejected.** Polled safepoints, which D6 and D24 already rejected. Swapping shallow bindings on
each context switch, which works on one CPU only.
