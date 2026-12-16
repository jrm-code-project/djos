;;; -*- mode: lisp; -*-
;;;; The kernel: the loader and image routines, collection policy, heap checks and the UEFI stage.
;;;; Part of the kernel begun in kernel.lisp.

(in-package "DJOS-KERNEL")

(defun loader-routines ()
  "Boot services shared with the runtime."
  `((:label :bundle-crc-panic)
    (serial-message :crc-failure)
    (jmp :halt)
    ;; CONSOLE-FONT (export GENERIC-CONSOLE-FONT, D82): the address of the 8x16 font, which every
    ;; kernel carries (the console draws with it, and so does the runtime's graphics)
    (:label :console-font-address)
    (lea :rax (@ :console-font))
    (ret)
    (:label :console-font) (:data :byte ,@(coerce djos-font:*glyphs* 'list))
    ;; RSI = bytes, RCX = count: the CRC-32 (reflected, polynomial #xEDB88320) in EAX
    (:label :crc32)
    (mov :eax #xFFFFFFFF)
    (:label :crc-byte)
    (test :rcx :rcx)
    (je :crc-done)
    (mov :dl (@ :rsi))
    (movzx :edx :dl)
    (xor :eax :edx)
    (mov :r8d 8)
    (:label :crc-bit)
    (shr :eax 1)
    (jae :crc-bit-next)
    (xor :eax #xEDB88320)
    (:label :crc-bit-next)
    (dec :r8d)
    (jne :crc-bit)
    (inc :rsi)
    (dec :rcx)
    (jmp :crc-byte)
    (:label :crc-done)
    (not :eax)
    (ret)))

(defun image-routines ()
  "Snapshot the live heap for WRITE-IMAGE; install a checked DJOSCORE image (SAVE-RESTORE.md 9)."
  `(;; (image-snapshot): a full collection, then a new octet vector in generation 3 holding the image of
      ;; what it kept, or NIL if generation 3 has no room for it.  Preserves RDX/RDI/RSI, which are
      ;; roots while the collection runs, like :GC-FORCED, and holds the kernel lock throughout.
      (:label :image-snapshot)
      (call :klock)
      (push :rdx)
      (push :rdi)
      (push :rsi)
      (mov :rbx ,*gc-state*)
      (mov :qword (@ (+ :rbx ,+gc-force-until+)) ,+old-generation+)
      (mov :rsi :rsp)
      ,@(running-stack-words :snapshot)
      (call :gc-cascade)
      ;; everything live is in generation 3 now: its cons half [Cb, Cb+Cu), its vector half [Vb, Vb+Vu)
      (mov :rbx ,*gc-state*)
      (mov :rax (@ (+ :rbx ,(gc-entry +old-generation+ +gen-base+))))
      (mov (@ ,(image-cell 0)) :rax)
      (mov :rcx (@ (+ :rbx ,(gc-entry +old-generation+ +gen-cons-free+))))
      (sub :rcx :rax)
      (mov (@ ,(image-cell 1)) :rcx)
      (mov :rcx (@ (+ :rbx ,(gc-entry +old-generation+ +gen-size+))))
      (shr :rcx 1)
      (add :rcx :rax)
      (mov (@ ,(image-cell 2)) :rcx)
      (mov :rdx (@ (+ :rbx ,(gc-entry +old-generation+ +gen-vector-free+))))
      (sub :rdx :rcx)
      (mov (@ ,(image-cell 3)) :rdx)
      ;; The four extent words, sixteen roots and two heap halves, without any framing.
      (mov :r10 ,+snapshot-header-bytes+)
      (add :r10 (@ ,(image-cell 1)))
      (add :r10 (@ ,(image-cell 3)))
      (mov :rcx :r10)
      (add :rcx 16)
      (and :rcx -16)
      (add :rcx 16)
      (mov :rax (@ (+ :rbx ,(gc-entry +old-generation+ +gen-vector-free+))))
      (lea :rdx (@ (+ :rax :rcx)))
      (mov :r8 (@ (+ :rbx ,(gc-entry +old-generation+ +gen-size+))))
      (shr :r8 1)
      (add :r8 (@ (+ :rbx ,(gc-entry +old-generation+ +gen-base+))))
      (add :r8 (@ (+ :rbx ,(gc-entry +old-generation+ +gen-trigger+))))
      (cmp :rdx :r8)
      (ja :image-snapshot-full)
      (call :note-object)
      (mov (@ (+ :rbx ,(gc-entry +old-generation+ +gen-vector-free+))) :rdx)
      (mov :qword (@ :rax) ,(djos-constants:widetag :simple-array-unsigned-byte-8))
      (mov :rdx :r10)
      (shl :rdx 1)
      (mov (@ (+ :rax 8)) :rdx)
      (lea :rdi (@ (+ :rax 16)))
      (cld)
      (mov :rsi ,(image-cell 0))
      (mov :ecx 4)
      (rep (movs :qword))
      (mov :rsi ,(static-address :roots))
      (mov :ecx ,djos-constants:+snapshot-root-count+)
      (rep (movs :qword))
      ,@(mappend (lambda (cell)
                   `((mov :rsi (@ ,(image-cell cell)))
                     (mov :rcx (@ ,(image-cell (1+ cell))))
                     (rep (movs :byte))))
                 '(0 2))
      (mov :qword (@ :rdi) 0)
      (mov :qword (@ (+ :rdi 8)) 0)
      (or :rax ,djos-constants:+other-lowtag+)
      (jmp :image-snapshot-return)
      (:label :image-snapshot-full)
      (mov :rax ,djos-constants:+nil-descriptor+)
      (:label :image-snapshot-return)
      (pop :rsi)
      (pop :rdi)
      (pop :rdx)
      (call :kunlock)
      (ret)
      ;; (image-install address): installs the checked image whose bytes start at ADDRESS (a raw
      ;; primitive, so no collection runs meanwhile).  The saved heap is copied to the free ends of
      ;; generation 3's halves and its pointers relocated; a closure's entry inside a member's saved
      ;; text moves with the member's load address; then static root slots 0-4 (the packages, so every
      ;; symbol) come from the image; a version 2 image (CLC's, D65) also sets slots 10, 11 and 13 (the
      ;; package registry, the error handler, the startup function).  Nothing is overwritten: the old
      ;; heap becomes garbage.  Returns 0, or 1 if generation 3 has no room under its trigger.  Holds
      ;; the kernel lock.
      (:label :image-install)
      (call :klock)
      (call :image-install-locked)
      (call :kunlock)
      (ret)
      (:label :image-install-locked)
      (lea :rsi (@ (+ :rax ,+lfb-header-bytes+)))
      (mov (@ ,(image-cell 6)) :rsi)
      ,@(mappend (lambda (offset cell)
                   `((mov :rax (@ (+ :rsi ,offset)))
                     (mov (@ ,(image-cell cell)) :rax)))
                 '(24 32 40 48 56) '(4 0 1 2 3))
      (lea :rax (@ (+ :rsi ,+image-header-bytes+)))
      (mov (@ ,(image-cell 10)) :rax)
      (mov :rbx ,*gc-state*)
      (mov :rax (@ (+ :rbx ,(gc-entry +old-generation+ +gen-cons-free+))))
      (add :rax (@ ,(image-cell 1)))
      (mov :rcx (@ (+ :rbx ,(gc-entry +old-generation+ +gen-base+))))
      (add :rcx (@ (+ :rbx ,(gc-entry +old-generation+ +gen-trigger+))))
      (cmp :rax :rcx)
      (ja :image-install-full)
      (mov :rax (@ (+ :rbx ,(gc-entry +old-generation+ +gen-vector-free+))))
      (add :rax (@ ,(image-cell 3)))
      (mov :rcx (@ (+ :rbx ,(gc-entry +old-generation+ +gen-size+))))
      (shr :rcx 1)
      (add :rcx (@ (+ :rbx ,(gc-entry +old-generation+ +gen-base+))))
      (add :rcx (@ (+ :rbx ,(gc-entry +old-generation+ +gen-trigger+))))
      (cmp :rax :rcx)
      (ja :image-install-full)
      ;; deltas
      (mov :rax (@ (+ :rbx ,(gc-entry +old-generation+ +gen-cons-free+))))
      (sub :rax (@ ,(image-cell 0)))
      (mov (@ ,(image-cell 8)) :rax)
      (mov :rax (@ (+ :rbx ,(gc-entry +old-generation+ +gen-vector-free+))))
      (sub :rax (@ ,(image-cell 2)))
      (mov (@ ,(image-cell 9)) :rax)
      ;; copy the conses (frame 1) and the vectors (frame 2)
      (mov :rsi (@ ,(image-cell 6)))
      (mov :eax (@ (+ :rsi ,(- +lfb-length+ +lfb-header-bytes+))))
      (add :rsi :rax)
      (add :rsi ,+lfb-header-bytes+)
      (mov :rdi (@ (+ :rbx ,(gc-entry +old-generation+ +gen-cons-free+))))
      (mov :rcx (@ ,(image-cell 1)))
      (cld)
      (rep (movs :byte))
      (add :rsi ,+lfb-header-bytes+)
      (mov :rdi (@ (+ :rbx ,(gc-entry +old-generation+ +gen-vector-free+))))
      (mov :rcx (@ ,(image-cell 3)))
      (rep (movs :byte))
      ,@(restricted-call 'relocate-image)
      (xor :eax :eax)
      (ret)
      (:label :image-install-full)
      (mov :eax 1)
      (ret)))

(defun scheduler-policy ()
  "With the scheduler lock held, choose an unclaimed thread, the current
thread if it can continue, or zero for idle. An idle CPU starts at thread 0."
  `((defun runnable? (thread)
      "With the scheduler lock held, test THREAD's state and wake a blocked thread if its
wait word changed or its tick deadline has arrived. Leave other states unchanged."
      (let* ((address (%fx+ thread ,(thread-offset :state)))
             (state (%mem-ref32 address)))
        (if (%fx= state ,+thread-running+) t
            (if (%fx= state ,+thread-blocked+)
                (if (if (if (%fx= (%mem-ref-word (%fx+ thread ,(thread-offset :interrupt-pending))) 0)
                            nil
                            (%fx= (%mem-ref32 (%fx+ thread ,(thread-offset :interrupt-mask))) 0))
                        (progn (%mem-set-word (%fx+ thread ,(thread-offset :interrupted-state)) 1) nil)
                        (if (%fx= (%mem-ref32 (%mem-ref-word (%fx+ thread ,(thread-offset :wait-address))))
                                  (%mem-ref32 (%fx+ thread ,(thread-offset :wait-value))))
                            (%mem-u64< ,(interrupt-address :ticks) (%fx+ thread ,(thread-offset :wait-deadline)))
                            nil))
                    nil
                    (progn (%mem-set32 address ,+thread-running+) t))
                nil))))
    (defun pick-thread (current)
      "Walk the locked thread ring once, preferring an unclaimed runnable successor over
CURRENT. Zero denotes an idle caller or a result with no runnable thread."
      (cl:let next ((thread (if (%fx= current 0)
                                (%mem-ref-word ,(interrupt-address :thread-zero))
                                (%mem-ref-word (%fx+ current ,(thread-offset :next-thread)))))
                    (left (%mem-ref-word ,(interrupt-address :thread-count))))
        (if (if (%fx= thread current) t (%fx= left 0))
            (if (%fx= current 0) 0 (if (runnable? current) current 0))
            (if (if (%fx= (%mem-ref-word (%fx+ thread ,(thread-offset :cpu))) 0) (runnable? thread) nil)
                thread
                (next (%mem-ref-word (%fx+ thread ,(thread-offset :next-thread))) (%fx- left 1))))))))

(defun collection-policy ()
  "After evacuation, finalize the cards and allocation state while the world
is stopped. Return 1 to cascade, 0 to resume, or -1 for exhausted old space."
  `((defun generation-entry (g)
      "Return the address of generation G's table entry. G is an untagged index including the spare."
      (%fx+ ,(+ *gc-state* +gc-table+) (%fx-ash g ,+gen-shift+)))
    (defun vector-base (entry)
      "Return the midpoint of the generation described by ENTRY, where its vector half begins."
      (%fx+ (%mem-ref-word entry) (%fx-ash (%mem-ref-word (%fx+ entry ,+gen-size+)) -1)))
    (defun over-bytes? (entry limit)
      "Test whether either half of ENTRY has used strictly more than LIMIT bytes."
      (if (%fx< limit (%fx- (%mem-ref-word (%fx+ entry ,+gen-cons-free+)) (%mem-ref-word entry)))
          t
          (%fx< limit (%fx- (%mem-ref-word (%fx+ entry ,+gen-vector-free+)) (vector-base entry)))))
    (defun over-trigger? (entry)
      "Test whether either half of ENTRY has used strictly more bytes than its collection trigger."
      (over-bytes? entry (%mem-ref-word (%fx+ entry ,+gen-trigger+))))
    (defun raise-heap-low (current)
      "Start a heap-low episode unless one is under way: the running thread CURRENT's stack limit
becomes -1, so its next compiled function entry signals HEAP-EXHAUSTED."
      (if (%fx= (%mem-ref-word ,(interrupt-address :heap-low)) 0)
          (progn
            (%mem-set-word ,(interrupt-address :heap-low) 1)
            (%mem-set-word (%fx+ current ,(thread-offset :stack-limit)) (%fx- 0 1)))))
    (defun heap-pressure (entry current)
      "After a major collection into ENTRY (a half is 6U, the trigger 2.5U): a half over the heap-low
limit (4.125U) raises the heap-low signal (once per episode) and one under it ends the episode.  Over
the hard limit (about 5.44U) return -1: the next full nursery might not fit. Above the
trigger every collection is full, so the aging generations start empty."
      (let ((half (%fx-ash (%mem-ref-word (%fx+ entry ,+gen-size+)) -1)))
        (if (over-bytes? entry (%fx- half (%fx+ (%fx-ash half -4) (%fx-ash half -5))))
            -1
            (if (over-bytes? entry (%fx- half (%fx+ (%fx-ash half -2) (%fx-ash half -4))))
                (progn (raise-heap-low current) 0)
                (progn (%mem-set-word ,(interrupt-address :heap-low) 0) 0)))))
    (defun clean-range (cards start end)
      "Finalize pending states in the biased CARDS table for all cards intersecting [START, END).
Leave unscanned cards alone and do nothing for an empty interval."
      (if (%fx< start end)
          (let ((last (%fx+ cards (%fx-ash (%fx- end 1) ,(- +card-shift+)))))
            (cl:let next ((p (%fx+ cards (%fx-ash start ,(- +card-shift+)))))
              (if (%fx< last p) nil
                  (let ((card (%mem-ref8 p)))
                    (if (%fx= card ,+card-pending-clean+)
                        (%mem-set8 p ,djos-constants:+card-clean+)
                        (if (%fx= card ,+card-pending-dirty+) (%mem-set8 p ,djos-constants:+card-dirty+)))
                    (next (%fx+ p 1))))))))
    (defun clean-older-cards (cards first)
      "Finalize scanned cards in the used cons and vector ranges of each live generation
from FIRST through the oldest, excluding the spare."
      (cl:let next ((g first))
        (if (%fx< g ,+spare-generation+)
            (let ((entry (generation-entry g)))
              (clean-range cards (%mem-ref-word entry) (%mem-ref-word (%fx+ entry ,+gen-cons-free+)))
              (clean-range cards (vector-base entry) (%mem-ref-word (%fx+ entry ,+gen-vector-free+)))
              (next (%fx+ g 1))))))
    (defun empty-regions (current)
      "Invalidate both nursery allocation regions on every stopped thread, starting at
CURRENT. Before the scheduler is active only the bootstrap thread needs resetting."
      (cl:let next ((thread current))
        ,@(mapcar (lambda (field) `(%mem-set-word (%fx+ thread ,(thread-offset field)) 0))
                  '(:cons-free :cons-end :boxed-free :boxed-end))
        (if (%fx= (%mem-ref-word ,(interrupt-address :scheduler)) 0) nil
            (let ((other (%mem-ref-word (%fx+ thread ,(thread-offset :next-thread)))))
              (if (%fx= current other) nil (next other))))))
    (defun swap-generation-field (a b)
      "Exchange the machine words at field addresses A and B during the old-space swap."
      (let ((saved (%mem-ref-word a)))
        (%mem-set-word a (%mem-ref-word b))
        (%mem-set-word b saved)))
    (defun finish-generation (cons-free cards current)
      "Commit the evacuation frontiers and collection counts while the world is stopped.
Reset nursery regions or swap old and spare storage as needed. Return 1 to collect the
next generation, 0 to resume execution, or -1 if the old generation is past its hard limit after a major collection (HEAP-PRESSURE)."
      (let* ((generation (%mem-ref-word ,(+ *gc-state* +gc-generation+)))
             (older (%fx+ generation 1))
             (source (%mem-ref-word ,(+ *gc-state* +gc-source+)))
             (destination (%mem-ref-word ,(+ *gc-state* +gc-destination+)))
             (count (%fx+ source ,+gen-collections+)))
        (clean-older-cards cards older)
        (%mem-set-word (%fx+ destination ,+gen-cons-free+) cons-free)
        (%mem-set-word (%fx+ destination ,+gen-vector-free+) (%mem-ref-word ,(+ *gc-state* +gc-vector-free+)))
        (%mem-set-word (%fx+ source ,+gen-cons-free+) (%mem-ref-word source))
        (%mem-set-word (%fx+ source ,+gen-vector-free+) (vector-base source))
        (%mem-set-word count (%fx+ (%mem-ref-word count) 2))
        (%mem-set-word ,(+ *gc-state* +gc-count-offset+) (%fx+ (%mem-ref-word ,(+ *gc-state* +gc-count-offset+)) 2))
        (if (%fx= generation ,+nursery+) (empty-regions current))
        (if (%fx= generation ,+old-generation+)
            (progn
              ,@(mapcar (lambda (offset)
                          `(swap-generation-field (%fx+ source ,offset) (%fx+ destination ,offset)))
                        (list +gen-base+ +gen-cons-free+ +gen-vector-free+))
              (heap-pressure source current))
            (progn
              (%mem-set-word ,(+ *gc-state* +gc-generation+) older)
              (if (%fx= generation ,+nursery+)
                  (if (over-trigger? (generation-entry ,+old-generation+))
                      (%mem-set-word ,(+ *gc-state* +gc-force-until+) ,+old-generation+)))
              (if (%fx< (%mem-ref-word ,(+ *gc-state* +gc-force-until+)) older)
                  (if (over-trigger? destination) 1 0)
                  1)))))))

(defun heap-walkers ()
  "Shared object layout for verification and image relocation. Arbitrary
descriptor words are not fixnums: inspect the tag before reading an address."
  `((defun pointer-slot? (slot)
      "Test the tag and high bits at SLOT before reading the word as a possible descriptor.
This excludes full-width immediates but does not establish heap membership."
      (if (%fx= (%fx-and (%mem-ref8 slot) 3) 3)
          (%fx< (%mem-ref32 (%fx+ slot 4)) #x40000000)))
    (defun byte-object? (object)
      "Recognize the exact base-string and octet-vector headers whose payload is unboxed bytes."
      (let ((header (%mem-ref32 object)))
        (if (if (%fx= header ,(djos-constants:widetag :simple-base-string)) t
                (%fx= header ,(djos-constants:widetag :simple-array-unsigned-byte-8)))
            (%fx= (%mem-ref32 (%fx+ object 4)) 0))))
    (defun object-end (object length bytes?)
      "Return the next aligned object address from the header address and untagged LENGTH.
Count payload words unless BYTES? selects bytes with space for a trailing zero."
      (%fx+ object (if bytes?
                       (%fx+ 16 (%fx-and (%fx+ length 16) -16))
                       (%fx-ash (%fx-and (%fx+ length 3) -2) 3))))
    (defun containing-generation (word)
      "Return the generation whose reserved extent contains WORD, including the spare,
or -1 outside the arena's generation ranges. Do not test allocation frontiers here."
      (cl:let next ((g 0))
        (if (%fx< ,+spare-generation+ g) -1
            (let* ((entry (generation-entry g))
                   (offset (%fx- word (%mem-ref-word entry))))
              (if (if (%fx< offset 0) nil (%fx< offset (%mem-ref-word (%fx+ entry ,+gen-size+))))
                  g (next (%fx+ g 1)))))))))

(defun heap-verification ()
  "Check used extents, headers and older-to-younger edges with the world stopped."
  `((defun used-pointer? (entry word)
      "Given WORD already known to lie in ENTRY, check its tag against the used cons or
vector range. This tests the allocation extent, not individual object boundaries."
      (if (%fx= (%fx-and word ,djos-constants:+lowtag-mask+) ,djos-constants:+list-lowtag+)
          (%fx< (%fx- word ,djos-constants:+list-lowtag+) (%mem-ref-word (%fx+ entry ,+gen-cons-free+)))
          (if (%fx< word (vector-base entry)) nil
              (%fx< word (%mem-ref-word (%fx+ entry ,+gen-vector-free+))))))
    (defun slot-errors (slot g cards)
      "Return one for a reference into spare or unused space, or a younger reference from
generation G without a dirty source card. Ignore immediates and non-arena addresses."
      (if (pointer-slot? slot)
          (let* ((word (%mem-ref-word slot)) (target (containing-generation word)))
            (if (%fx< target 0) 0
                (if (%fx= target ,+spare-generation+) 1
                    (if (used-pointer? (generation-entry target) word)
                        (if (%fx< target g)
                            (if (%fx= (%mem-ref8 (%fx+ cards (%fx-ash slot ,(- +card-shift+))))
                                     ,djos-constants:+card-dirty+) 0 1)
                            0)
                        1))))
          0))
    (defun verify-slots (start end g cards)
      "Count bad references in the word-aligned descriptor range [START, END) of generation G."
      (cl:let next ((slot start) (errors 0))
        (if (%fx< slot end)
            (next (%fx+ slot 8) (%fx+ errors (slot-errors slot g cards)))
            errors)))
    (defun valid-header? (tag)
      "Check the header tag pattern and upper bound, rejecting forwarding markers in a live heap."
      (if (%fx= tag ,(djos-constants:widetag :forwarding-marker)) nil
          (if (%fx= (%fx-and tag 3) 1)
              (not (%fx< ,(djos-constants:widetag :layout) tag)))))
    (defun verify-objects (start limit g cards)
      "Walk vector-area objects up to LIMIT, skipping byte payloads and raw closure entries.
Count reference errors and stop at the first header or extent that prevents a safe next step."
      (cl:let next ((p start) (errors 0))
        (if (%fx< p limit)
            (let ((tag (%mem-ref8 p)))
              (if (valid-header? tag)
                  (let* ((bytes? (byte-object? p))
                         (length (%fx-ash (%mem-ref-word (%fx+ p 8)) -1))
                         (end (object-end p length bytes?)))
                    (if (if (%fx< limit end) t (not (%fx< p end))) (%fx+ errors 1)
                        (next end (if bytes? errors
                                      (%fx+ errors
                                            (verify-slots (%fx+ p (if (%fx= tag ,(djos-constants:widetag :closure)) 24 16))
                                                          end g cards))))))
                  (%fx+ errors 1)))
            errors)))
    (defun verify-heap (cards)
      "With mutators stopped, sum cons-slot and vector-object errors over all live generations
using the biased CARDS table to check references to younger objects."
      (cl:let next ((g 0) (errors 0))
        (if (%fx< g ,+spare-generation+)
            (let* ((entry (generation-entry g))
                   (conses (verify-slots (%mem-ref-word entry) (%mem-ref-word (%fx+ entry ,+gen-cons-free+)) g cards))
                   (objects (verify-objects (vector-base entry) (%mem-ref-word (%fx+ entry ,+gen-vector-free+)) g cards)))
              (next (%fx+ g 1) (%fx+ errors (%fx+ conses objects))))
            errors)))))

(defun image-relocation ()
  "Relocate copied descriptors in place. Leave non-pointers untouched, including
full-width immediates. Restore only the root slots owned by the image version."
  `((defun record-object (start size)
      "Record START for each card whose first byte lies in this SIZE-byte object. Preserve
the preceding object's entry if START lies partway through an existing card."
      (let ((table (%mem-ref-word ,(+ *gc-state* +gc-first-object-table+)))
            (last (%fx-ash (%fx- (%fx+ start size) 1) ,(- +card-shift+))))
        (cl:let next ((card (%fx-ash (%fx+ start ,(1- +card-bytes+)) ,(- +card-shift+))))
          (if (%fx< last card) nil
              (progn (%mem-set-word (%fx+ table (%fx-ash card 3)) start)
                     (next (%fx+ card 1)))))))
    (defun relocate-text (address)
      "Translate ADDRESS by its offset in the saved code member that contains it.
Leave addresses outside all saved text ranges unchanged."
      (cl:let next ((entry (%mem-ref-word ,(image-cell 10))) (left (%mem-ref-word ,(image-cell 4))))
        (if (%fx= left 0) address
            (let ((offset (%fx- address (%mem-ref-word entry))))
              (if (if (%fx< offset 0) nil (%fx< offset (%mem-ref-word (%fx+ entry 8))))
                  (%fx+ (%mem-ref-word (%fx+ entry 24)) offset)
                  (next (%fx+ entry ,+image-member-bytes+) (%fx- left 1)))))))
    (defun in-half? (base start bytes)
      "Test whether the untagged object BASE lies in the saved half-open range [START, START + BYTES)."
      (if (%fx< base start) nil (%fx< (%fx- base start) bytes)))
    (defun relocate-descriptor (word)
      "Select the saved cons or vector range using WORD's untagged base and add its relocation
delta without losing the lowtag. Otherwise try the saved text mappings."
      (let ((base (%fx-and word -16)))
        (if (in-half? base (%mem-ref-word ,(image-cell 0)) (%mem-ref-word ,(image-cell 1)))
            (%fx+ word (%mem-ref-word ,(image-cell 8)))
            (if (in-half? base (%mem-ref-word ,(image-cell 2)) (%mem-ref-word ,(image-cell 3)))
                (%fx+ word (%mem-ref-word ,(image-cell 9)))
                (relocate-text word)))))
    (defun relocate-slots (start end)
      "Rewrite candidate descriptors in place in [START, END), leaving immediate words untouched."
      (cl:let next ((slot start))
        (if (%fx< slot end)
            (progn
              (if (pointer-slot? slot) (%mem-set-word slot (relocate-descriptor (%mem-ref-word slot))))
              (next (%fx+ slot 8))))))
    (defun relocate-objects (start limit)
      "Rebuild first-object entries for the copied vector half and relocate its pointer fields.
Translate closure entry addresses as code and skip byte payloads and alignment padding."
      (cl:let next ((p start))
        (if (%fx< p limit)
            (let* ((length (%fx-ash (%mem-ref-word (%fx+ p 8)) -1))
                   (bytes? (byte-object? p))
                   (end (object-end p length bytes?)))
              (record-object p (%fx- end p))
              (if bytes? nil
                  (let* ((data (%fx+ p 16))
                         (stop (%fx+ data (%fx-ash length 3))))
                    (if (if (%fx= length 0) nil (%fx= (%mem-ref8 p) ,(djos-constants:widetag :closure)))
                        (progn
                          (%mem-set-word data (relocate-text (%mem-ref-word data)))
                          (relocate-slots (%fx+ data 8) stop))
                        (relocate-slots data stop))))
              (next end)))))
    (defun restore-root (header index)
      "Install saved root INDEX from HEADER into static space, relocating pointers and
copying both halves of any full-width immediate without fixnum conversion."
      (let* ((offset (%fx-ash index 3))
             (source (%fx+ (%fx+ header 64) offset))
             (target (%fx+ ,(static-address :roots) offset)))
        (if (pointer-slot? source)
            (%mem-set-word target (relocate-descriptor (%mem-ref-word source)))
            (progn (%mem-set32 target (%mem-ref32 source))
                   (%mem-set32 (%fx+ target 4) (%mem-ref32 (%fx+ source 4)))))))
    (defun relocate-image ()
      "Relocate the copied old-generation ranges described by image scratch, advance both
allocation frontiers and restore only the static roots defined by the saved image version."
      (let* ((header (%mem-ref-word ,(image-cell 6)))
             (conses ,(+ *gc-state* (gc-entry +old-generation+ +gen-cons-free+)))
             (vectors ,(+ *gc-state* (gc-entry +old-generation+ +gen-vector-free+)))
             (cons-end (%fx+ (%mem-ref-word conses) (%mem-ref-word ,(image-cell 1))))
             (vector-end (%fx+ (%mem-ref-word vectors) (%mem-ref-word ,(image-cell 3)))))
        (relocate-slots (%mem-ref-word conses) cons-end)
        (relocate-objects (%mem-ref-word vectors) vector-end)
        (%mem-set-word conses cons-end)
        (%mem-set-word vectors vector-end)
        ,@(mapcar (lambda (k) `(restore-root header ,k)) '(0 1 2 3 4))
        (if (%fx< (%mem-ref-word (%fx+ header 8)) 2) nil
            (progn ,@(mapcar (lambda (k) `(restore-root header ,k)) '(10 11 13))))))))

(defun restricted-kernel-code ()
  "Part of kernel text, never parked. Each entry includes its arguments and
all nested calls in its bound, within both the lock and interrupt reserves."
  (djos-clc:compile-unit-to-lap (append (scheduler-policy) (collection-policy) (heap-walkers)
                                        (heap-verification) (image-relocation))
                               :name "KERNEL" :restricted-stack-bytes 1024))

(lap:deflapmacro efi-call-checked (service failure)
  `((call ,service)
    (test :rax :rax)
    (jne ,failure)))

(defun uefi-read-file (prefix name-label length address)
  "LAP run before ExitBootServices (R14 = boot services) with an EFI_SIMPLE_FILE_SYSTEM_PROTOCOL at
[RSP+#x68]: reads the file whose CHAR16 path is at NAME-LABEL from that volume into EfiLoaderData
pages below 4 GiB, which the kernel's identity map covers and the conventional memory it takes for
the boot heap and arena excludes.  Leaves the length at [RSP+LENGTH] and the address at
[RSP+ADDRESS], which the caller zeroes first; a missing or unreadable file leaves both 0.  Uses
[RSP+#x68], [RSP+#x70] and [RSP+#x88]; its labels begin with PREFIX."
  (flet ((l (name) (intern (format nil "~A-~A" prefix name) "KEYWORD")))
    `(;; fs->OpenVolume(fs, &root); root->Open(root, &file, NAME, READ, 0); root->Close(root)
      (mov :rcx (@ (+ :rsp #x68)))
      (lea :rdx (@ (+ :rsp #x70)))
      (efi-call-checked fs-open-volume ,(l "none"))
      (mov :rcx (@ (+ :rsp #x70)))
      (lea :rdx (@ (+ :rsp #x68)))
      (lea :r8 (@ ,name-label))
      (mov :r9 1)
      (mov :qword (@ (+ :rsp #x20)) 0)
      (call file-open)
      (mov (@ (+ :rsp #x88)) :rax)
      (mov :rcx (@ (+ :rsp #x70)))
      (call file-close)
      (cmp :qword (@ (+ :rsp #x88)) 0)
      (jne ,(l "none"))
      ;; the size: SetPosition(file, ~0) (the end), GetPosition(file, &size), SetPosition(file, 0)
      (mov :rcx (@ (+ :rsp #x68)))
      (mov :rdx -1)
      (efi-call-checked file-set-position ,(l "close"))
      (mov :rcx (@ (+ :rsp #x68)))
      (lea :rdx (@ (+ :rsp ,length)))
      (efi-call-checked file-get-position ,(l "close-empty"))
      (mov :rcx (@ (+ :rsp #x68)))
      (xor :edx :edx)
      (efi-call-checked file-set-position ,(l "close-empty"))
      (cmp :qword (@ (+ :rsp ,length)) 0)
      (je ,(l "close"))
      ;; AllocatePages(AllocateMaxAddress, EfiLoaderData, pages, &address) with address <= 4 GiB - 1
      (mov :rax (@ (+ :rsp ,length)))
      (add :rax ,+hw-page-mask+)
      (shr :rax ,+hw-page-shift+)
      (mov :r8 :rax)
      (mov :eax #xFFFFFFFF)
      (mov (@ (+ :rsp ,address)) :rax)
      (mov :ecx 1)
      (mov :edx 2)
      (lea :r9 (@ (+ :rsp ,address)))
      (efi-call-checked bs-allocate-pages ,(l "close-unallocated"))
      ;; file->Read(file, &count, address): the whole file, or nothing
      (mov :rax (@ (+ :rsp ,length)))
      (mov (@ (+ :rsp #x88)) :rax)
      (mov :rcx (@ (+ :rsp #x68)))
      (lea :rdx (@ (+ :rsp #x88)))
      (mov :r8 (@ (+ :rsp ,address)))
      (efi-call-checked file-read ,(l "close-unallocated"))
      (mov :rax (@ (+ :rsp #x88)))
      (cmp :rax (@ (+ :rsp ,length)))
      (je ,(l "close"))
      (:label ,(l "close-unallocated"))
      (mov :qword (@ (+ :rsp ,address)) 0)
      (:label ,(l "close-empty"))
      (mov :qword (@ (+ :rsp ,length)) 0)
      (:label ,(l "close"))
      (mov :rcx (@ (+ :rsp #x68)))
      (call file-close)
      (:label ,(l "none")))))

(defun esp-stage-routine (&optional kernel-file)
  "Before ExitBootServices (R13 = ImageHandle, R14 = boot services): reads \\warm.bundle from the volume
the image was loaded from (EFI_LOADED_IMAGE_PROTOCOL.DeviceHandle, EFI_SIMPLE_FILE_SYSTEM_PROTOCOL);
leaves the length at [RSP+#x78] and the address at [RSP+#x80] (UEFI-READ-FILE; COLD.md 6.1: S1,
staged in RAM).  With KERNEL-FILE it also reads the kernel's own file, \\EFI\\BOOT\\BOOTX64.EFI, to
[RSP+#xA8] (length) and [RSP+#xB0] (address): an image saved by this kernel carries it (D68)."
  `(;; HandleProtocol(ImageHandle, &LoadedImage, &image), then (image->DeviceHandle, &SimpleFs, &fs)
    (mov :rcx :r13)
    (lea :rdx (@ :loaded-image-guid))
    (lea :r8 (@ (+ :rsp #x68)))
    (efi-call-checked bs-handle-protocol :esp-none)
    (mov :rax (@ (+ :rsp #x68)))
    (mov :rcx (@ (+ :rax 24)))
    (lea :rdx (@ :simple-fs-guid))
    (lea :r8 (@ (+ :rsp #x68)))
    (efi-call-checked bs-handle-protocol :esp-none)
    ,@(if kernel-file
          `((mov :rax (@ (+ :rsp #x68)))
            (mov (@ (+ :rsp #xF0)) :rax)
            ,@(uefi-read-file "esp-file" :warm-file-name #x78 #x80)
            (mov :rax (@ (+ :rsp #xF0)))
            (mov (@ (+ :rsp #x68)) :rax)
            ,@(uefi-read-file "kernel-file" :kernel-file-name #xA8 #xB0))
          (uefi-read-file "esp-file" :warm-file-name #x78 #x80))
    (:label :esp-none)))

(defun image-search-routine ()
  "Before ExitBootServices (R14 = boot services), for a kernel with an IMAGE-FILE: looks for that file
on every volume the firmware has a file system for (LocateHandleBuffer of
EFI_SIMPLE_FILE_SYSTEM_PROTOCOL: the boot volume, the data disk, any other FAT volume) and stages the
first one found (UEFI-READ-FILE), its length at [RSP+#xB8] and its address at [RSP+#xC0] (D67).
Uses [RSP+#xC8] (the handle count), [RSP+#xD0] (the handle buffer) and [RSP+#xD8] (the index).
A kernel started by another one (IMAGE-KERNEL-ROUTINE) finds the image that one staged in the
configuration table under :IMAGE-HANDOFF-GUID instead, and sets [RSP+#xD8] to -1 (D68)."
  `((mov :qword (@ (+ :rsp #xD8)) 0)
    (mov :rcx (@ (+ :r15 #x68)))         ; NumberOfTableEntries
    (mov :rsi (@ (+ :r15 #x70)))         ; ConfigurationTable
    (:label :image-handoff-scan)
    (test :rcx :rcx)
    (je :image-handoff-none)
    (lea :rdx (@ :image-handoff-guid))
    (mov :rax (@ :rdx))
    (cmp :rax (@ :rsi))
    (jne :image-handoff-next)
    (mov :rax (@ (+ :rdx 8)))
    (cmp :rax (@ (+ :rsi 8)))
    (jne :image-handoff-next)
    (mov :rsi (@ (+ :rsi 16)))           ; the handed-over (address, length)
    (mov :rax (@ :rsi))
    (mov (@ (+ :rsp #xC0)) :rax)
    (mov :rax (@ (+ :rsi 8)))
    (mov (@ (+ :rsp #xB8)) :rax)
    (mov :qword (@ (+ :rsp #xD8)) -1)
    (jmp :image-search-done)
    (:label :image-handoff-next)
    (add :rsi 24)
    (sub :rcx 1)
    (jmp :image-handoff-scan)
    (:label :image-handoff-none)
    ;; LocateHandleBuffer(ByProtocol, &SimpleFs, NULL, &count, &handles)
    (mov :ecx 2)
    (lea :rdx (@ :simple-fs-guid))
    (xor :r8d :r8d)
    (lea :r9 (@ (+ :rsp #xC8)))
    (lea :rax (@ (+ :rsp #xD0)))
    (mov (@ (+ :rsp #x20)) :rax)
    (efi-call-checked bs-locate-handle-buffer :image-search-done)
    (mov :qword (@ (+ :rsp #xD8)) 0)
    (:label :image-search-next)
    (mov :rax (@ (+ :rsp #xD8)))
    (cmp :rax (@ (+ :rsp #xC8)))
    (jae :image-search-free)
    (add :qword (@ (+ :rsp #xD8)) 1)
    ;; HandleProtocol(handles[i], &SimpleFs, &fs)
    (mov :rcx (@ (+ :rsp #xD0)))
    (shl :rax 3)
    (mov :rcx (@ (+ :rcx :rax)))
    (lea :rdx (@ :simple-fs-guid))
    (lea :r8 (@ (+ :rsp #x68)))
    (efi-call-checked bs-handle-protocol :image-search-next)
    ,@(uefi-read-file "image-file" :image-file-name #xB8 #xC0)
    (cmp :qword (@ (+ :rsp #xB8)) 0)
    (je :image-search-next)
    (:label :image-search-free)
    (mov :rcx (@ (+ :rsp #xD0)))         ; FreePool(handles)
    (call bs-free-pool)
    (:label :image-search-done)))

(defun pe-core-routine ()
  "Before ExitBootServices, for a kernel with an IMAGE-FILE: when the kernel's own file carries an
image (its :PE-CORE descriptor is filled in, D100), stages that image, length at [RSP+#xB8] and address
at [RSP+#xC0], sets [RSP+#xD8] to -1 so IMAGE-KERNEL-ROUTINE takes the image's last frame as the
kernel's own file, and goes to :PE-CORE-FOUND: no warm bundle is staged and no volume searched."
  `((lea :rsi (@ :pe-core))
    (mov :rax (@ :rsi))
    (test :rax :rax)
    (je :pe-core-none)
    (add :rax :rsi)
    (mov (@ (+ :rsp #xC0)) :rax)
    (mov :rax (@ (+ :rsi 8)))
    (mov (@ (+ :rsp #xB8)) :rax)
    (mov :qword (@ (+ :rsp #xD8)) -1)
    (uart-message :pe-core-staged)
    (jmp :pe-core-found)
    (:label :pe-core-none)))

(defun image-kernel-routine ()
  "Before ExitBootServices, after IMAGE-SEARCH-ROUTINE: an image of version 3 or later carries the
kernel it was saved under, its last frame (D68).  When that kernel is not this one (the CRC-32 and
length of the kernel's own file at [RSP+#xA8]/[RSP+#xB0] differ), this kernel starts it from memory
(LoadImage, StartImage on a stack of its own) and hands it the staged image through the configuration
table (:IMAGE-HANDOFF-GUID, [RSP+#xE0]/[RSP+#xE8]); it does not come back.  A kernel that was handed
the image ([RSP+#xD8] = -1) takes that frame as its own file.  If the image's kernel does not start,
this kernel goes on, and genesis decides about the image.  Uses [RSP+#xE0]-[RSP+#xF8]."
  `((cmp :qword (@ (+ :rsp #xB8)) 0)
    (je :image-kernel-done)
    (mov :rsi (@ (+ :rsp #xC0)))
    (cmp :qword (@ (+ :rsi 24)) 3)       ; frame 0's payload starts at +16: version at +24
    (jb :image-kernel-done)
    ;; the last frame: walk them (magic, size at +4)
    (mov :rdi :rsi)
    (add :rdi (@ (+ :rsp #xB8)))         ; the end
    (xor :edx :edx)
    (:label :image-kernel-frame)
    (lea :rax (@ (+ :rsi ,+lfb-header-bytes+)))
    (cmp :rax :rdi)
    (ja :image-kernel-walked)
    (mov :eax (@ :rsi))
    (cmp :eax ,+lfb-magic+)
    (jne :image-kernel-walked)
    (mov :rdx :rsi)
    (mov :eax (@ (+ :rsi ,+lfb-length+)))
    (lea :rsi (@ (+ :rsi :rax)))
    (add :rsi ,+lfb-header-bytes+)
    (jmp :image-kernel-frame)
    (:label :image-kernel-walked)
    (cmp :rsi :rdi)                      ; the frames must end where the image does
    (jne :image-kernel-done)
    (test :rdx :rdx)
    (je :image-kernel-done)
    ;; its payload, [RSP+#xE0] address and [RSP+#xE8] length, must match its CRC-32 and be a PE file
    (lea :rax (@ (+ :rdx ,+lfb-header-bytes+)))
    (mov (@ (+ :rsp #xE0)) :rax)
    (mov :eax (@ (+ :rdx ,+lfb-length+)))
    (mov (@ (+ :rsp #xE8)) :rax)
    (mov :eax (@ (+ :rdx ,+lfb-crc+)))
    (mov (@ (+ :rsp #xF8)) :rax)
    (mov :rsi (@ (+ :rsp #xE0)))
    (mov :eax (@ :rsi))
    (and :eax #xFFFF)
    (cmp :eax #x5A4D)                    ; "MZ"
    (jne :image-kernel-done)
    (mov :rcx (@ (+ :rsp #xE8)))
    (call :crc32)
    (cmp :rax (@ (+ :rsp #xF8)))
    (jne :image-kernel-done)
    ;; handed over: that kernel is this one
    (cmp :qword (@ (+ :rsp #xD8)) -1)
    (jne :image-kernel-compare)
    (mov :rax (@ (+ :rsp #xE0)))
    (mov (@ (+ :rsp #xB0)) :rax)
    (mov :rax (@ (+ :rsp #xE8)))
    (mov (@ (+ :rsp #xA8)) :rax)
    (jmp :image-kernel-done)
    (:label :image-kernel-compare)
    (mov :rcx (@ (+ :rsp #xA8)))
    (test :rcx :rcx)
    (je :image-kernel-done)              ; this kernel's own file unknown: nothing to compare
    (cmp :rcx (@ (+ :rsp #xE8)))
    (jne :image-kernel-start)
    (mov :rsi (@ (+ :rsp #xB0)))
    (call :crc32)
    (cmp :rax (@ (+ :rsp #xF8)))
    (je :image-kernel-done)
    (:label :image-kernel-start)
    (uart-message :image-kernel-starting)
    ;; the image's address and length, for the configuration table
    (mov :rax (@ (+ :rsp #xC0)))
    (mov (@ (+ :rsp #xF0)) :rax)
    (mov :rax (@ (+ :rsp #xB8)))
    (mov (@ (+ :rsp #xF8)) :rax)
    ;; LoadImage(FALSE, ImageHandle, NULL, payload, length, &child), the child at [RSP+#xE8]
    (xor :ecx :ecx)
    (mov :rdx :r13)
    (xor :r8d :r8d)
    (mov :r9 (@ (+ :rsp #xE0)))
    (mov :rax (@ (+ :rsp #xE8)))
    (mov (@ (+ :rsp #x20)) :rax)
    (lea :rax (@ (+ :rsp #xE8)))
    (mov (@ (+ :rsp #x28)) :rax)
    (efi-call-checked bs-load-image :image-kernel-failed)
    ;; InstallConfigurationTable(&handoff, &(address, length))
    (lea :rcx (@ :image-handoff-guid))
    (lea :rdx (@ (+ :rsp #xF0)))
    (efi-call-checked bs-install-configuration-table :image-kernel-failed)
    ;; a 1 MiB stack for it: AllocatePages(AnyPages, EfiLoaderData, 256, &pages) into [RSP+#xE0]
    (xor :ecx :ecx)
    (mov :edx 2)
    (mov :r8d 256)
    (lea :r9 (@ (+ :rsp #xE0)))
    (efi-call-checked bs-allocate-pages :image-kernel-unhand)
    ;; StartImage(child, NULL, NULL) on that stack; RBX (preserved by the firmware) keeps ours
    (mov :rcx (@ (+ :rsp #xE8)))
    (xor :edx :edx)
    (xor :r8d :r8d)
    (mov :rax (@ (+ :rsp #xE0)))
    (add :rax #x100000)
    (mov :rbx :rsp)
    (mov :rsp :rax)
    (sub :rsp #x20)
    (call bs-start-image)
    (mov :rsp :rbx)
    (:label :image-kernel-unhand)
    (lea :rcx (@ :image-handoff-guid))   ; InstallConfigurationTable(&handoff, NULL): removed
    (xor :edx :edx)
    (call bs-install-configuration-table)
    (:label :image-kernel-failed)
    (uart-message :image-kernel-failure)
    (:label :image-kernel-done)))

(defun boot-info-setup ()
  "Right after ExitBootServices, in every build: writes the boot information block (*BOOT-INFO*) from
the warm bundle's length and address at [RSP+#x78] and [RSP+#x80] and the image's at [RSP+#xB8] and
[RSP+#xC0], with the CRC-32 of each."
  `((mov :rdi ,*boot-info*)
    (mov :rax ,*boot-info-magic*)
    (mov (@ :rdi) :rax)
    (mov :qword (@ (+ :rdi 8)) 3)
    (mov :rdx (@ (+ :rsp #xB0)))
    (mov (@ (+ :rdi 80)) :rdx)
    (mov :rdx (@ (+ :rsp #xA8)))
    (mov (@ (+ :rdi 88)) :rdx)
    (mov :rax (@ (+ :rsp #x80)))
    (mov (@ (+ :rdi 16)) :rax)
    (mov :rcx (@ (+ :rsp #x78)))
    (mov (@ (+ :rdi 24)) :rcx)
    (mov :qword (@ (+ :rdi 32)) 0)
    (mov :qword (@ (+ :rdi 40)) 0)
    (mov :rdx (@ (+ :rsp #x90)))         ; RAX still holds the bundle's address
    (mov (@ (+ :rdi 48)) :rdx)
    (mov :rdx (@ (+ :rsp #xC0)))
    (mov (@ (+ :rdi 56)) :rdx)
    (mov :rdx (@ (+ :rsp #xB8)))
    (mov (@ (+ :rdi 64)) :rdx)
    (mov :qword (@ (+ :rdi 72)) 0)
    (test :rcx :rcx)
    (je :boot-info-image)
    (mov :rsi :rax)
    (call :crc32)
    (mov :rdi ,*boot-info*)
    (mov (@ (+ :rdi 32)) :rax)
    (mov :qword (@ (+ :rdi 40)) 1)
    (serial-message :warm-staged)
    (mov :rax (@ ,(+ *boot-info* 24)))
    (serial-decimal :warm-staged-bytes)
    (:label :boot-info-image)
    (mov :rcx (@ ,(+ *boot-info* 64)))
    (test :rcx :rcx)
    (je :boot-info-done)
    (mov :rsi (@ ,(+ *boot-info* 56)))
    (call :crc32)
    (mov :rdi ,*boot-info*)
    (mov (@ (+ :rdi 72)) :rax)
    (or :qword (@ (+ :rdi 40)) 2)
    (serial-message :image-staged)
    (mov :rax (@ ,(+ *boot-info* 64)))
    (serial-decimal :warm-staged-bytes)
    (:label :boot-info-done)))

(defun export-thunks-setup ()
  "LAP that writes the export thunks (*EXPORT-THUNKS*, D58) at R15 and advances R15 past them: for
export I, at +16I, FF 25 00000000 (jmp [rip+0]) and the routine's address."
  `((mov (@ ,*export-thunks*) :r15)
    ,@(mappend (lambda (export offset)
                 `((mov :eax #x25FF)
                   (mov (@ (+ :r15 ,offset)) :rax)
                   (lea :rax (@ ,(second export)))
                   (mov (@ (+ :r15 ,(+ offset 6))) :rax)))
               *kernel-exports* (integer-range 0 (* 16 (length *kernel-exports*)) 16))
    (add :r15 ,(* 16 (length *kernel-exports*)))))

