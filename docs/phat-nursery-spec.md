# DJOS Engineering Spec: The "Phat" Nursery & Young Generation Expansion

> **Implemented in part, with changes:** this is the original proposal; [D169](decisions/storage-and-images.md#d169-a-2u-nursery) records what was built. The `[2U][4U][4U][10U][10U]` layout is in, with different collection triggers; the 4 GiB arena cap has not been raised.

## 1. Architectural Motivation
Currently, DJOS divides the Lisp physical arena into 32 units (`U = Arena / 32`), distributed as:
- Gen 0 (Nursery): `1U`
- Gen 1 (Aging 1): `2U`
- Gen 2 (Aging 2): `4U`
- Gen 3 & 4 (Old & Spare): `12U` each (Total 31U).

Because the arena is artificially capped at 4 GiB, `U` is severely bottlenecked. A `1U` nursery means extreme GC thrashing (stop-the-world scavenges) under heavy consing workloads like Gabriel `DERIV` and `BOYER`.

We are going to immediately **double** the relative size of the nursery and young generation, and **quadruple** the absolute physical memory cap.

---

## 2. Kernel Patch Instructions for Claude

### A. Break the 4 GiB Arena Cap (`kernel-program.lisp`)
The Lisp arena limit (`R14`) is currently hard-capped at 4 GiB. We need to raise this to **16 GiB** to let fat QEMU guests stretch their legs.
Locate the initialization of the arena limit (around line 544):
```lisp
;; BEFORE:
(mov :rax #x100000000) ; 4 GiB
(cmp :r14 :rax)
(jbe :arena-below-4g)

;; AFTER:
(mov :rax #x400000000) ; 16 GiB
(cmp :r14 :rax)
(jbe :arena-below-4g)
```

### B. The 30U Generational Redesign (`kernel-program.lisp`)
Redistribute the generational slices from the old `(1 2 4 12 12)` to a new **`(2 4 4 10 10)`** multiplier. This consumes 30U out of 32U (leaving 2U margin) and gives us a massive nursery.
Locate the generation initialization loop (around line 603) and replace it with:

```lisp
      (mov :rcx :r13)
      ,@(mappend (lambda (generation)
                   (let ((compute-size
                          (case generation
                            (0 `((mov :rdx :rax) (shl :rdx 1)))      ; 2U (Nursery)
                            ((1 2) `((mov :rdx :rax) (shl :rdx 2)))  ; 4U (Aging)
                            ((3 4) `((lea :rdx (@ (+ :rax (* :rax 4)))) (shl :rdx 1)))))) ; 10U (Old/Spare)
                     `((@ ,@compute-size)
                       (mov (@ (+ :rbx ,(gc-entry generation +gen-base+))) :rcx)
                       (mov (@ (+ :rbx ,(gc-entry generation +gen-size+))) :rdx)
                       
                       ;; Cons free pointer = base
                       (mov (@ (+ :rbx ,(gc-entry generation +gen-cons-free+))) :rcx)
                       
                       ;; Vector free pointer = base + (size / 2)
                       (mov :r8 :rdx)
                       (shr :r8 1)
                       (add :r8 :rcx)
                       (mov (@ (+ :rbx ,(gc-entry generation +gen-vector-free+))) :r8)
                       
                       ;; Trigger = size / 4 (Collect when the active half-space is 50% full)
                       (mov :r8 :rdx)
                       (shr :r8 2)
                       (mov (@ (+ :rbx ,(gc-entry generation +gen-trigger+))) :r8)
                       
                       (mov :qword (@ (+ :rbx ,(gc-entry generation +gen-collections+))) 0)
                       (add :rcx :rdx))))
                 '(0 1 2 3 4))
```

### C. Update the Host GC Simulator (`gc-gen-sim.lisp`)
To ensure `run-tests.lisp` continues to pass, the host simulator must mirror the exact same arithmetic.
Locate the generation sizing logic in `gc-gen-sim.lisp` and update the multipliers and trigger math to match:
1. Sizing: `Nursery = 2U`, `Gen 1 = 4U`, `Gen 2 = 4U`, `Gen 3 = 10U`, `Spare = 10U`.
2. Triggers: `Trigger = Size / 4`.

---

## 3. Verification
1. Run `(djos-kernel:generation-bytes 0)` on a cold boot—it should return a vastly larger size (e.g., 200+ MiB on a fat guest).
2. The Gabriel `DERIV` and `BOYER` benchmarks will execute with **zero or near-zero GC interrupts**, bridging the gap with SBCL's throughput.
