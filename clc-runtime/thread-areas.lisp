;;; -*- mode: lisp; -*-
;;; Thread areas (D45 step 4, THREADS.md 10; D95 stage 2: once the kernel's THREAD-CREATE).  An area is
;;; a 2 MiB guard page (unmapped), the thread's control stack and its block, in that order, so the
;;; block's address is the stack's top.  Areas come from the boot heap above thread 0's stack, or
;;; from dead threads (the kernel's THREAD-EXIT puts them on :FREE-AREAS), under the kernel lock.

(in-package "DJOS-SYSTEM")

(defun %thread-area ()
  "A thread area's block, from a dead thread or carved with its guard unmapped from the boot heap,
else (D118) from the top of a region the frame pool takes chunks from; 0 when none has room.  Under
the kernel lock."
  (let ((free (%word (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :free-areas)))))
    (if (/= free 0)
        (progn (%word-set (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :free-areas)) (%word free)) free)
        (let* ((start (logand (+ (%word (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :heap-next)))
                                 #.djos-constants:+large-page-mask+)
                              (lognot #.djos-constants:+large-page-mask+)))
               (block (+ start #.djos-constants:+large-page-bytes+ #.djos-constants:+thread-stack-bytes+))
               (end (+ block #.djos-constants:+thread-block-bytes+)))
          (cond ((> end (%word (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :heap-limit))))
                 (%region-thread-area))
                (t (%word-set (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :heap-next)) end)
                   (%unmap-2m start)
                   block))))))

(defconstant +region-area-bytes+
  (logand (+ #.djos-constants:+large-page-bytes+ #.djos-constants:+thread-stack-bytes+
             #.djos-constants:+thread-block-bytes+ #.djos-constants:+large-page-mask+)
          (lognot #.djos-constants:+large-page-mask+))
  "D118: a thread area carved from a region, in whole 2 MiB pages: guard, stack, block.")

(defun %region-thread-area ()
  "A thread area's block from the top of a recorded region (D90, D118: interrupt fields :HIGH-COUNT
and :HIGH-REGIONS, entries of start, end, count table, next chunk), the region's end lowered past
it, so the frame pool, which takes chunks upwards from the next chunk, never reaches it; 0 when no
region has room.  Under the kernel lock."
  (let ((table (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :high-regions))))
    (dotimes (k (%word (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :high-count))) 0)
      (let* ((entry (+ table (* #.djos-constants:+region-entry-bytes+ k)))
             (start (- (%word (+ entry #.djos-constants:+region-end+)) +region-area-bytes+)))
        ;; a region whose counts are not made yet keeps room for them below the area
        (when (>= start (if (zerop (%word (+ entry #.djos-constants:+region-counts+)))
                            (frame-count-end (%word entry) (%word (+ entry #.djos-constants:+region-end+)) #.djos-constants:+large-page-bytes+)
                            (%word (+ entry #.djos-constants:+region-next+))))
          (%word-set (+ entry #.djos-constants:+region-end+) start)
          (%unmap-2m start)
          (return (+ start #.djos-constants:+large-page-bytes+ #.djos-constants:+thread-stack-bytes+)))))))

(defun %thread-create-any (function thread pml4 rip rsp fs-base parent-area &optional initialize-user)
  "A new thread's block, or 0 without a scheduler or without room.  Without PML4 the thread runs
(funcall FUNCTION) and exits when it returns.  With PML4 it runs in ring 3 in that address space
(D85), at RIP with RSP, every register 0, x87/SSE state FNINIT's and MXCSR's power-on value, and FS
base FS-BASE; with PARENT-AREA too it is a clone (D87): the parent's user area (registers, x87/SSE
state, IRET frame) but RAX = 0 and, unless RSP is 0, RSP.  THREAD is its Lisp object (or 0).
INITIALIZE-USER, if given, fills argument registers in the private user frame under the kernel lock.
The block is filled first; the heap pointers (FUNCTION, THREAD) are stored last, with nothing allocated
until the thread is in the ring, where collections find them."
  (if (zerop (%word (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :scheduler))))
      0
      (%with-kernel-lock
        (let ((block (%thread-area)))
          (unless (zerop block)
            ;; zeroed, every TLS cell "not bound in this thread" (THREADS.md 10.1)
            (%words-fill block #.(/ djos-constants:+thread-block-bytes+ 8) 0)
            (%words-fill (+ block #.djos-constants:+tls-start+) #.djos-constants:+tls-slots+
                         #.(djos-constants:widetag :no-tls-value-marker))
            (%word-set (+ block #.(djos-constants:thread-offset :self)) block)
            (%word-set (+ block #.(djos-constants:thread-offset :interrupt-queue))
                       #.djos-constants:+nil-descriptor+)
            (%word-set (+ block #.(djos-constants:thread-offset :control-stack-high)) block)
            (%word-set (+ block #.(djos-constants:thread-offset :stack-limit))
                       (- block #.(- djos-constants:+thread-stack-bytes+ djos-constants:+stack-soft-limit-bytes+)))
            (%word-set (+ block #.(djos-constants:thread-offset :control-stack-guard))
                       (- block #.(+ djos-constants:+thread-stack-bytes+ djos-constants:+large-page-bytes+)))
            (let ((id (%word (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :next-thread-id)))))
              (%interrupt-field-add #.(djos-constants:interrupt-offset :next-thread-id) 1)
              (%word-set (+ block #.(djos-constants:thread-offset :thread-id))
                         (logior id #.(ash djos-constants:+thread-running+ 32))))   ; the id and the state
            (let ((frame (if pml4
                             (- block #.djos-constants:+user-area-bytes+)
                             (- block #.djos-constants:+frame-bytes+))))
              (%word-set (+ block #.(djos-constants:thread-offset :saved-context)) frame)
              ;; First switch-in restores the same private save area as later switches
              ;; (kernel-interrupts.lisp SWITCH-SAVE-AREA).
              (let ((fx (logandc2 (- frame #.djos-constants:+user-xsave-bytes+) 63)))
                (%words-fill fx #.(/ djos-constants:+user-xsave-bytes+ 8) 0)
                (%mem-set32 fx #x37F)
                (%mem-set32 (+ fx 24) #x1F80))
              (cond ((null pml4)
                     ;; RUN-THREAD enables delivery after installing the destruction catch.
                     (%mem-set32 (+ block #.(djos-constants:thread-offset :interrupt-mask)) 1)
                     ;; a frame like :IRQ-COMMON's at the top of the stack, which returns to the
                     ;; kernel's THREAD-START with RAX = the function, R12/R15 as now and R13 = the block
                     (%words-fill frame #.(/ djos-constants:+frame-bytes+ 8) 0)
                     (djos-system::%lap ((:rcx frame :raw) (:rdx block :raw)) nil
                       (mov (@ (+ :rcx #.(djos-constants:frame-offset :r12))) :r12)
                       (mov (@ (+ :rcx #.(djos-constants:frame-offset :r13))) :rdx)
                       (mov (@ (+ :rcx #.(djos-constants:frame-offset :r15))) :r15))
                     (%word-set (+ frame #.(djos-constants:frame-offset :rip)) (thread-start-address))
                     (%word-set (+ frame #.(djos-constants:frame-offset :cs)) #x08)
                     (%word-set (+ frame #.(djos-constants:frame-offset :rflags)) #x202)   ; IF
                     (%word-set (+ frame #.(djos-constants:frame-offset :rsp)) block)
                     (%word-set (+ frame #.(djos-constants:frame-offset :ss)) #x10))
                    (t
                     ;; ring 3: the frame lies below the user area's save area (D85)
                     (%word-set (+ block #.(djos-constants:thread-offset :cr3)) pml4)
                     (%words-fill frame #.(/ djos-constants:+user-area-bytes+ 8) 0)
                     (%mem-set32 (- block #.djos-constants:+user-xsave-bytes+) #x37F)
                     (%mem-set32 (+ (- block #.djos-constants:+user-xsave-bytes+) 24) #x1F80)
                     (%word-set (+ frame #.(djos-constants:frame-offset :rip)) rip)
                     (%word-set (+ frame #.(djos-constants:frame-offset :cs)) #x3B)   ; user code, RPL 3
                     (%word-set (+ frame #.(djos-constants:frame-offset :rflags)) #x202)
                     (%word-set (+ frame #.(djos-constants:frame-offset :rsp)) rsp)
                     (%word-set (+ frame #.(djos-constants:frame-offset :ss)) #x33)   ; user data, RPL 3
                     (%word-set (+ block #.(djos-constants:thread-offset :fs-base)) fs-base)
                     (when initialize-user (funcall initialize-user frame))
                     (when parent-area
                       (djos-system::%lap ((:rsi parent-area :raw) (:rdi frame :raw)
                                           (:rcx #.(/ djos-constants:+user-area-bytes+ 8) :raw))
                           nil
                         (rep (movs :qword)))
                       (%word-set frame 0)                   ; RAX
                       (%word-set (+ frame #.(djos-constants:frame-offset :vector)) 0)
                       (unless (zerop rsp)
                         (%word-set (+ frame #.(djos-constants:frame-offset :rsp)) rsp)))))
              ;; the heap pointers, then into the ring at once
              (djos-system::%lap ((:rcx (+ block #.(djos-constants:thread-offset :lisp-thread)) :raw)
                                  (:rax thread))
                  nil
                (mov (@ :rcx) :rax))
              (when function
                (djos-system::%lap ((:rcx frame :raw) (:rax function)) nil
                  (mov (@ :rcx) :rax))))
            (%thread-enqueue block))
          block))))

(defun create-thread-block (function thread)
  "A new thread that calls FUNCTION with no arguments, whose Lisp object is THREAD; its block, or 0
without a scheduler or without room."
  (%thread-create-any function thread nil 0 0 0 nil))

(defun %user-thread-create (pml4 rip rsp thread)
  "A thread in ring 3 in PML4's address space (D85), starting at RIP with RSP and every other register
0, whose Lisp object is THREAD (or 0); its block, or 0."
  (%thread-create-any nil thread pml4 rip rsp 0 nil))

(defun %user-thread-clone (pml4 rsp fs-base thread)
  "From a ring-3 thread's system call (D87): a thread in ring 3 that starts where the call returns to,
with the caller's registers and x87/SSE state but RAX = 0, RSP (0: the caller's) and FS-BASE; its
block, or 0."
  (%thread-create-any nil thread pml4 0 rsp fs-base
                      (- (%word (+ (current-thread-block) #.(djos-constants:thread-offset :control-stack-high)))
                         #.djos-constants:+user-area-bytes+)))

;;; ---- ring 3's AVX and AVX-512 state (D226, D228)

(defun avx? ()
  "Whether the kernel turned AVX on: the CPU has it, and every save area keeps its state."
  (/= 0 (saved-components)))

(defun avx-512? ()
  "Whether the kernel turned AVX-512 on, as AVX?."
  (logtest (saved-components) #.djos-constants:+xstate-avx-512+))

(defun saved-components ()
  "The state components beyond SSE that a save area holds, as their bits in XCR0."
  (%mem-ref32 (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :avx))))

(defun user-avx-state (block)
  "The AVX and AVX-512 state of the ring-3 thread whose block is BLOCK, as it entered the kernel: its save
area from XSAVE's header on, as far as it is used.  A component whose bit in the first octet is clear is all
zero, whatever its octets are.  NIL when every component is, or without AVX."
  (let* ((header (+ (- block #.djos-constants:+user-xsave-bytes+) #.djos-constants:+xsave-header-offset+))
         (used (if (avx?) (logand (%mem-ref32 header) (saved-components)) 0)))
    (unless (zerop used)
      (let ((b (make-array (avx-state-size used) :element-type '(unsigned-byte 8))))
        (dotimes (i (ash (length b) -2) b)
          (put-u32 b (* 4 i) (%mem-ref32 (+ header (* 4 i)))))))))

(defun avx-state-size (components)
  "The octets of a USER-AVX-STATE that uses COMPONENTS."
  (if (logtest components #.djos-constants:+xstate-avx-512+)
      #.(- djos-constants:+user-xsave-bytes+ djos-constants:+xsave-header-offset+)
      #.(- djos-constants:+avx-512-state-offset+ djos-constants:+xsave-header-offset+)))

(defun user-avx-state-set (block octets)
  "Have the ring-3 thread whose block is BLOCK return to ring 3 with OCTETS, as USER-AVX-STATE gives
them, as its AVX and AVX-512 state; NIL zeroes it."
  (let ((header (+ (- block #.djos-constants:+user-xsave-bytes+) #.djos-constants:+xsave-header-offset+)))
    (if octets
        (dotimes (i (ash (length octets) -2))
          (%mem-set32 (+ header (* 4 i)) (little-endian-u32 octets (* 4 i))))
        (%mem-set32 header 0))))
