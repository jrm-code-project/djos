;;; -*- mode: lisp; -*-
;;; Ring-3 address spaces (D85, D93; D95 stage 2: once kernel exports).  Page-table entries are
;;; 64-bit words in frames of the pool, read and written through their identity addresses, under the
;;; kernel lock.  An entry is written in one store, so that no CPU's page walk sees half of it.
;;; (Split from environment.lisp.)

(in-package "DJOS-SYSTEM")

(defun %page-entry (address)
  "The page-table entry at ADDRESS, an integer (a bignum when its bit 63, XD, is set)."
  (+ (%mem-ref32 address) (ash (%mem-ref32 (+ address 4)) 32)))

(defun %page-entry-store (address low high)
  "Writes the page-table entry whose low and high 32-bit halves are LOW and HIGH at ADDRESS in one
64-bit store.  Halves keep an entry with its bit 63 (XD) set a pair of fixnums."
  (djos-system::%lap ((:rcx address :raw) (:rax low :raw) (:rdx high :raw))
      nil
    (shl :rdx 32)
    (or :rax :rdx)
    (mov (@ :rcx) :rax)))

(defun %page-entry-set (address entry)
  "Writes the page-table entry ENTRY at ADDRESS in one 64-bit store."
  (%page-entry-store address (ldb (byte 32 0) entry) (ldb (byte 32 32) entry))
  entry)

(defconstant +frame-mask-low+ #.(ldb (byte 32 0) djos-constants:+pte-frame-mask+)
  "The frame bits of an entry's low half.")
(defconstant +frame-mask-high+ #.(ash djos-constants:+pte-frame-mask+ -32)
  "The frame bits of an entry's high half.")

(defun entry-frame (low high)
  "The frame an entry with halves LOW and HIGH holds."
  (+ (logand low +frame-mask-low+) (ash (logand high +frame-mask-high+) 32)))

(defun %user-leaf (pml4 address)
  "The address of the entry for ADDRESS's page in its last table, or NIL and the first address past
what a missing table on the way would map (D86)."
  (do ((table pml4) (shift #.djos-constants:+pml4-shift+ (- shift #.djos-constants:+pt-index-bits+)))
      ((< shift #.djos-constants:+large-page-shift+)
       (values (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ #.djos-constants:+hw-page-shift+) address))) nil))
    (let* ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ shift) address))))
           (low (%mem-ref32 entry)))
      (unless (logbitp 0 low)
        (return (values nil (1+ (logior address (1- (ash 1 shift)))))))
      (setq table (entry-frame low (%mem-ref32 (+ entry 4)))))))

(defun kernel-pml4 ()
  "The PML4 of the address space the running code is in (CR3's frame)."
  (djos-system::%lap () (:rax :raw) (mov :rax :cr3) (and :rax #.(- djos-constants:+hw-page-bytes+))))

(defun user-page? (address)
  "True when ADDRESS is a page-aligned address in ring 3's half."
  (and (< -1 address #.djos-constants:+user-limit+) (zerop (logand address #.djos-constants:+hw-page-mask+))))

(defun %user-table (pml4 address levels)
  "The table LEVELS levels below PML4 on ADDRESS's way (4 gives the page's frame), each missing table
made from a zeroed frame (present, writable, user); NIL when the pool is empty.  Under the kernel
lock."
  (do ((table pml4) (shift #.djos-constants:+pml4-shift+ (- shift #.djos-constants:+pt-index-bits+)) (level 0 (1+ level)))
      ((= level levels) table)
    (let* ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ shift) address))))
           (value (%page-entry entry)))
      (if (logbitp 0 value)
          (setq table (logand value #.djos-constants:+pte-frame-mask+))
          (let ((frame (%frame-allocate)))
            (when (zerop frame) (return nil))
            (%page-entry-set entry (logior frame 7))
            (setq table frame))))))

(defun address-space-create ()
  "A new address space: the address of its PML4, a frame of the pool whose only entry is slot 511,
the entry area, shared with the kernel's (D85); 0 when the pool is empty."
  (%with-kernel-lock
    (let ((pml4 (%frame-allocate)))
      (unless (zerop pml4)
        (%page-entry-set (+ pml4 (* 8 #.djos-constants:+entry-pml4-slot+))
                         (%page-entry (+ (kernel-pml4) (* 8 #.djos-constants:+entry-pml4-slot+)))))
      pml4)))

(defun %user-map (pml4 address)
  "Maps a zeroed frame of the pool for ring 3 at ADDRESS, a lower-half page (present, writable,
user, executable), making the tables on the way, unless a page is mapped there already.  Returns
the page's frame (its identity address), or 0 when ADDRESS is not a lower-half page or the pool is
empty."
  (if (user-page? address)
      (%with-kernel-lock (or (%user-table pml4 address 4) 0))
      0))

(defun %user-map-frame (pml4 address frame)
  "Maps FRAME, a filled frame of the pool, at ADDRESS for ring 3, read-only and copy-on-write, and
counts it up (D93); the entry is written once, so no thread sees the page before its bytes.  Returns
FRAME, or 0 when a page is mapped there already, ADDRESS is not a lower-half page or the pool is
empty."
  (if (user-page? address)
      (%with-kernel-lock
        (let ((table (%user-table pml4 address 3)))
          (if (null table)
              0
              (let ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ #.djos-constants:+hw-page-shift+) address)))))
                (cond ((logbitp 0 (%page-entry entry)) 0)
                      (t (%frame-retain frame)
                         (%page-entry-set entry (logior frame #.(logior 5 djos-constants:+pte-copy-on-write+)))
                         frame))))))
      0))

(defun %user-map-device (pml4 address physical)
  "Maps the device page at PHYSICAL, page aligned and not in the frame pool, at ADDRESS for ring 3,
writable and never executable, marked +PTE-DEVICE+ so that nothing counts or frees it (D133).
Returns PHYSICAL, or 0 when a page is mapped there already, an address is not page aligned or the
pool cannot make the tables."
  (if (and (user-page? address) (> physical 0) (zerop (logand physical #.djos-constants:+hw-page-mask+)))
      (%with-kernel-lock
        (let ((table (%user-table pml4 address 3)))
          (if (null table)
              0
              (let ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ #.djos-constants:+hw-page-shift+) address)))))
                (cond ((logbitp 0 (%page-entry entry)) 0)
                      (t (%page-entry-store entry
                                            (logior (ldb (byte 32 0) physical) 7 #.djos-constants:+pte-device+)
                                            (logior (ash physical -32)
                                                    (if (/= 0 (interrupt-field #.(djos-constants:interrupt-offset :nx))) #x80000000 0)))
                         physical))))))
      0))

(defconstant +user-chunk-pages+ #.djos-constants:+pt-entries+
  "The most ring-3 pages one section of the kernel lock handles, the slots of one page table (D191).")

;; The walks below look neither at the user bit, which %USER-UNMAP and PROT_NONE clear, nor at the large-page
;; bit: in slot 511, the entry area shared with the kernel, they would take a 2 MiB page for a page table (D191).
(defun check-user-range (start pages)
  "Signal an error unless the PAGES pages from START lie in ring 3's half (D191).  To be called before the kernel
lock is taken: a trap inside a section stops the system (D190)."
  (unless (and (integerp start) (integerp pages) (<= 0 start) (<= 0 pages)
               (zerop (logand start #.djos-constants:+hw-page-mask+))
               (<= (+ start (* pages #.djos-constants:+hw-page-bytes+)) #.djos-constants:+user-limit+))
    (error "~S pages from ~S are not in ring 3's half." pages start)))

(defun %user-table-step (pml4 address end)
  "Under the kernel lock: the first page table that maps part of [ADDRESS, END), as the address of ADDRESS's (or
the first later page's) entry, the entries in it before END, and the address past them; or NIL, 0 and the
address to go on from, after at most +USER-CHUNK-PAGES+ tables found missing."
  (let step ((address address) (left +user-chunk-pages+))
    (if (or (>= address end) (= left 0))
        (values nil 0 (min address end))
        (multiple-value-bind (entry next) (%user-leaf pml4 address)
          (if (null entry)
              (step next (1- left))
              (let ((stop (min end (1+ (logior address #.djos-constants:+large-page-mask+)))))
                (values entry (ash (- stop address) #.(- djos-constants:+hw-page-shift+)) stop)))))))

(defun user-chunks (pml4 start pages function)
  "Call FUNCTION, in a kernel-lock section of its own each time, with the entry address and the entry count of each
page table's part of the PAGES pages from START; the sum of what it returns (D191).  Between sections any thread may
run: the caller keeps other changes of the range away, for a process by holding its memory lock."
  (check-user-range start pages)
  (let ((end (+ start (* pages #.djos-constants:+hw-page-bytes+))) (sum 0))
    (do ((address start)) ((>= address end) sum)
      (multiple-value-bind (done next)
          (%with-kernel-lock
            (multiple-value-bind (entry count next) (%user-table-step pml4 address end)
              (values (if entry (funcall function entry count) 0) next)))
        (setq sum (+ sum done) address next)))))

(defun %unmap-entries (entry count)
  "Under the kernel lock: %USER-UNMAP's work on COUNT entries of one page table from ENTRY."
  (let ((mapped 0) (end (+ entry (* 8 count))))
    (do ((entry entry (+ entry 8))) ((= entry end))
      (let ((low (%mem-ref32 entry)))
        (unless (and (zerop low) (zerop (%mem-ref32 (+ entry 4))))
          (%mem-set32 entry (logand low #xFFFFFFFA))   ; neither present nor user
          (incf mapped))))
    (unless (zerop mapped)
      (%tlb-shootdown)
      (do ((entry entry (+ entry 8))) ((= entry end))
        (let ((low (%mem-ref32 entry)) (high (%mem-ref32 (+ entry 4))))
          (unless (and (zerop low) (zerop high))
            (%page-entry-store entry 0 0)
            (unless (logtest low #.djos-constants:+pte-device+)
              (%frame-drop (entry-frame low high)))))))
    mapped))

(defun %user-unmap (pml4 start pages)
  "Unmaps every ring-3 page mapped in the PAGES pages from START and gives its frame back to the
pool (D86), a page table's part at a time, the lock free in between: first each entry made neither present
nor user, its frame still in it, then every CPU's TLB flushed (another thread of the process may run in ring 3
elsewhere, D87), then the entries cleared and the frames counted down.  Tables stay until %ADDRESS-SPACE-FREE.
Returns the pages unmapped; an error outside ring 3's half.  The caller holds the process's memory lock (D191)."
  (user-chunks pml4 start pages #'%unmap-entries))

(defun %user-protect (pml4 start pages protection)
  "Rewrites the entry of every ring-3 page mapped in the PAGES pages from START (D86) for
PROTECTION (bit 0 read, 1 write, 2 execute; 0 none): present always, so its frame stays the page's;
user unless PROTECTION is none; writable for write; execute-disable without execute when EFER.NXE is
on.  A copy-on-write page stays read-only and shared (D89; %USER-UNSHARE makes it writable).
A page table's part at a time, each followed by a TLB shootdown, the lock free in between.  Returns the pages
changed; an error outside ring 3's half.  The caller holds the process's memory lock (D191)."
  (let ((low-bits (if (zerop protection) 1 (logior 5 (if (logbitp 1 protection) 2 0))))
        (high-bits (if (and (/= protection 0) (not (logbitp 2 protection))
                            (/= 0 (interrupt-field #.(djos-constants:interrupt-offset :nx))))
                       #x80000000                  ; execute-disable, bit 63
                       0)))
    (user-chunks
     pml4 start pages
     (lambda (entry count)
       (let ((changed 0) (end (+ entry (* 8 count))))
         (do ((entry entry (+ entry 8))) ((= entry end))
           (let ((low (%mem-ref32 entry)) (high (%mem-ref32 (+ entry 4))))
             (unless (and (zerop low) (zerop high))
               (let ((new-low (logior (logand low +frame-mask-low+) low-bits
                                      (logand low #.djos-constants:+pte-device+))))
                 (when (logtest low #.djos-constants:+pte-copy-on-write+)
                   (setq new-low (logior (logand new-low #xFFFFFFFD) #.djos-constants:+pte-copy-on-write+)))
                 (%page-entry-store entry new-low (logior (logand high +frame-mask-high+) high-bits))
                 (incf changed)))))
         (unless (zerop changed) (%tlb-shootdown))   ; D87: another thread of the process may run elsewhere
         changed)))))

(defun %user-unshare (pml4 address)
  "When the ring-3 page at ADDRESS is copy-on-write, makes it writable (D89): its own frame when no
other entry holds it, else a copy in a new frame, the shared one counted down.  Returns 1, or 0 when
the page is not copy-on-write, ADDRESS is not a lower-half page or the pool is empty."
  (unless (user-page? address) (return-from %user-unshare 0))
  (%with-kernel-lock
    (let ((entry (%user-leaf pml4 address)))
      (if (null entry)
          0
          (let ((low (%mem-ref32 entry)) (high (%mem-ref32 (+ entry 4))))
            (if (not (and (logbitp 0 low) (logtest low #.djos-constants:+pte-copy-on-write+)))
                0
                (let* ((frame (entry-frame low high))
                       (flags (logior (logand low #.(lognot (logior #xFFFFF000 djos-constants:+pte-copy-on-write+))
                                                  #xFFFFFFFF)
                                      2))           ; writable, no longer copy-on-write
                       (high-flags (logand high #.(logand (lognot (ash djos-constants:+pte-frame-mask+ -32)) #xFFFFFFFF))))
                  (if (= 1 (%mem-ref32 (%frame-count-address frame)))
                      (%page-entry-store entry (logior (logand low +frame-mask-low+) flags) high)
                      (let ((copy (%frame-allocate)))
                        (when (zerop copy) (return-from %user-unshare 0))
                        (djos-system::%lap ((:rsi frame :raw) (:rdi copy :raw))
                            nil
                          (xor :ecx :ecx)
                          (:label :copy)
                          (mov :rdx (@ (+ :rsi (* :rcx 8))))
                          (mov (@ (+ :rdi (* :rcx 8))) :rdx)
                          (add :ecx 1)
                          (cmp :ecx #.djos-constants:+hw-page-words+)
                          (jb :copy))
                        (%frame-release frame)
                        (%page-entry-store entry
                                           (logior (ldb (byte 32 0) copy) flags)
                                           (logior (ash copy -32) high-flags))))
                  (%tlb-shootdown)
                  1)))))))

(defun %user-query (pml4 address)
  "The frame (its identity address) of the ring-3 page mapped at ADDRESS in the address space whose
PML4 is PML4, or 0; maps nothing.  The walk takes no lock, as the kernel's did before D95: another
CPU may change the tables meanwhile, and the caller rechecks what it relies on."
  (if (not (< -1 address #.djos-constants:+user-limit+))
      0
      (do ((table pml4) (shift #.djos-constants:+pml4-shift+ (- shift #.djos-constants:+pt-index-bits+)))
          ((< shift #.djos-constants:+hw-page-shift+) table)
        (let* ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ shift) address))))
               (low (%mem-ref32 entry)))
          (when (zerop (logand low 1)) (return 0))
          (setq table (logand (+ low (ash (%mem-ref32 (+ entry 4)) 32)) #.djos-constants:+pte-frame-mask+))))))

(defun %tlb-generation-advance ()
  "Moves the TLB generation on (D90), so that no CPU finds a PCID slot current for a PML4 frame that
comes back as another address space's.  Under the kernel lock."
  (%interrupt-field-add #.(djos-constants:interrupt-offset :tlb-generation) 1))

(defun %table-entry (pml4 address shift)
  "Under the kernel lock: the address of the entry of ADDRESS in the table whose entries map 1 << SHIFT bytes each,
or NIL and the first address past what a missing table maps."
  (do ((table pml4) (at #.djos-constants:+pml4-shift+ (- at #.djos-constants:+pt-index-bits+))) (nil)
    (let* ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ at) address)))) (low (%mem-ref32 entry)))
      (cond ((= at shift) (return (values entry nil)))
            ((not (logbitp 0 low)) (return (values nil (1+ (logior address (1- (ash 1 at)))))))
            (t (setq table (entry-frame low (%mem-ref32 (+ entry 4)))))))))

(defun %drop-table (entry)
  "Under the kernel lock: clear ENTRY and give the table it holds, if any, back to the pool."
  (let ((low (%mem-ref32 entry)) (high (%mem-ref32 (+ entry 4))))
    (unless (and (zerop low) (zerop high))
      (%page-entry-store entry 0 0)
      (%frame-drop (entry-frame low high)))))

(defun %free-step (pml4 address)
  "Under the kernel lock: give back the page table of ADDRESS, 2 MiB aligned, with its pages, or skip missing
ones; the address to go on from.  A directory goes with the last of its tables."
  (let step ((address address) (left +user-chunk-pages+))
    (if (or (= left 0) (>= address #.djos-constants:+user-limit+))
        address
        (multiple-value-bind (entry next) (%table-entry pml4 address #.djos-constants:+large-page-shift+)
          (let* ((low (if entry (%mem-ref32 entry) 0)) (present? (logbitp 0 low))
                 (next (or next (+ address #.djos-constants:+large-page-bytes+))))
            (when present?
              (let ((table (entry-frame low (%mem-ref32 (+ entry 4)))))
                (dotimes (k #.djos-constants:+pt-entries+)
                  (let* ((leaf (+ table (* 8 k))) (low (%mem-ref32 leaf)) (high (%mem-ref32 (+ leaf 4))))
                    (unless (or (and (zerop low) (zerop high)) (logtest low #.djos-constants:+pte-device+))
                      (%frame-drop (entry-frame low high)))))
                (%drop-table entry)))
            ;; the last address of a directory, then of a directory pointer table, is behind NEXT
            (dolist (shift '(#.djos-constants:+pdpt-shift+ #.djos-constants:+pml4-shift+))
              (when (zerop (logand next (1- (ash 1 shift))))
                (let ((entry (%table-entry pml4 (1- next) shift))) (when entry (%drop-table entry)))))
            (if present? next (step next (1- left))))))))

(defun %address-space-free (pml4)
  "Gives back every frame of PML4's lower half, pages and tables, then PML4 itself (D86), a page table at a time,
the kernel lock free in between.  No thread may run in the address space any more, nor use it from Lisp.  PML4 goes
last, in one section with the step of the TLB generation: until then no other address space can have it."
  (do ((address 0)) ((>= address #.djos-constants:+user-limit+))
    (setq address (%with-kernel-lock (%free-step pml4 address))))
  (%with-kernel-lock
    (%frame-drop pml4)
    (%tlb-generation-advance))
  nil)

(defun %fork-step (pml4 copy address)
  "Under the kernel lock: share the pages of the page table of ADDRESS, 2 MiB aligned, with the address space COPY
(D89), each read-only and copy-on-write in both, its frame counted once more, and shoot PML4's old translations
down; or skip missing tables.  The address to go on from, or NIL when the pool is empty."
  (multiple-value-bind (entry count next) (%user-table-step pml4 address #.djos-constants:+user-limit+)
    (if (null entry)
        next
        (let ((table (%user-table copy (- next #.djos-constants:+large-page-bytes+) 3)) (narrowed nil))
          (when table
            (dotimes (k count)
              (let* ((from (+ entry (* 8 k))) (to (+ table (* 8 k))) (low (%mem-ref32 from)))
                (when (logbitp 0 low)
                  (let ((high (%mem-ref32 (+ from 4))))
                    (if (logtest low #.djos-constants:+pte-device+)
                        (%page-entry-store to low high)   ; device memory stays shared and writable
                        (let ((shared (logior (logand low #xFFFFFFFD) #.djos-constants:+pte-copy-on-write+)))
                          (when (logbitp 1 low) (setq narrowed t))
                          (%page-entry-store from shared high)
                          (%page-entry-store to shared high)
                          (%frame-count-add (entry-frame low high) 1)))))))
            (when narrowed (%tlb-shootdown))
            next)))))

(defun %address-space-fork (pml4)
  "A new address space mapping PML4's pages, every one shared copy-on-write by both (D89); 0 when the pool is
empty.  A page table at a time, the kernel lock free in between: the caller holds the process's memory lock, so
that a thread of it that writes a page already shared waits for the whole fork."
  (let ((copy (address-space-create)) (whole nil))
    (if (zerop copy)
        0
        (unwind-protect
             (do ((address 0)) ((or (null address) (>= address #.djos-constants:+user-limit+))
                                (setq whole address)
                                (if whole copy 0))
               (setq address (%with-kernel-lock (%fork-step pml4 copy address))))
          (unless whole (%address-space-free copy))))))

(defun %user-frame (pml4 address write)
  "The identity address of the frame behind ring 3's page at ADDRESS, when every level maps it present
and user and, for WRITE, the page is writable; NIL otherwise.  Under the kernel lock."
  (do ((table pml4) (shift #.djos-constants:+pml4-shift+ (- shift #.djos-constants:+pt-index-bits+)))
      ((< shift #.djos-constants:+hw-page-shift+) table)
    (let* ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ shift) address))))
           (low (%mem-ref32 entry)))
      (unless (= 5 (logand low 5)) (return nil))            ; present and user
      (when (and write (= shift #.djos-constants:+hw-page-shift+) (not (logbitp 1 low))) (return nil))
      (setq table (entry-frame low (%mem-ref32 (+ entry 4)))))))

(defun user-page-writable? (pml4 address)
  "Whether ring 3 may write its page at ADDRESS now."
  (%with-kernel-lock (and (%user-frame pml4 address t) t)))

(defun %user-copy (octets pml4 address count write)
  "Copies COUNT bytes between ring 3's memory at ADDRESS and OCTETS from index 0 (D85): into OCTETS,
or out of them when WRITE.  Page by page under the kernel lock, which is free after every +USER-CHUNK-PAGES+
pages' bytes, through each frame's identity address, so the kernel never touches a ring-3 address and SMEP and SMAP
can stay on.  Returns the bytes copied: fewer than COUNT when a page is not mapped for ring 3."
  (unless (octets? octets) (error 'type-error :datum octets :expected-type '(simple-array (unsigned-byte 8) (*))))
  (let next ((done 0))
    (if (>= done count)
        done
        (let* ((stop (min count (+ done (* +user-chunk-pages+ #.djos-constants:+hw-page-bytes+))))
               (reached (%with-kernel-lock (%user-copy-chunk octets pml4 address done stop write))))
          (if (< reached stop) reached (next reached))))))

(defun %user-copy-chunk (octets pml4 address start count write)
  "Under the kernel lock: %USER-COPY of the bytes START to COUNT; the index reached.  OCTETS' data address is taken
only inside the copy (D87: a collection may move the vector while the thread waits for the lock), and the loop
allocates nothing, so no collection runs while it is held."
  (do ((done start)) ((>= done count) done)
    (let ((at (+ address done)))
      (unless (< -1 at #.djos-constants:+user-limit+) (return done))
      (let ((frame (%user-frame pml4 at write)))
        (unless frame (return done))
        (let* ((offset (logand at #.djos-constants:+hw-page-mask+))
               (length (min (- #.djos-constants:+hw-page-bytes+ offset) (- count done))))
          (djos-system::%lap ((:rsi (+ frame offset) :raw) (:rdi octets) (:rcx length :raw)
                              (:rdx done :raw) (:rax (if write 1 0) :raw))
              nil
            (add :rdi #.(- 16 djos-constants:+other-lowtag+))   ; the data
            (add :rdi :rdx)
            (test :rax :rax)
            (je :copy)
            (mov :rax :rsi)                   ; out of the vector: the data is the source
            (mov :rsi :rdi)
            (mov :rdi :rax)
            (:label :copy)
            (rep (movs :byte)))
          (incf done length))))))

(defun %user-copy-in (octets pml4 address count)
  "COUNT bytes of ring 3's memory at ADDRESS into OCTETS from index 0 (the caller checks COUNT against
its length); the bytes copied, fewer when a page is not mapped for ring 3."
  (%user-copy octets pml4 address count nil))

(defun %user-copy-out (octets pml4 address count)
  "OCTETS' first COUNT bytes to ring 3's memory at ADDRESS, whose pages must be writable; the bytes
copied."
  (%user-copy octets pml4 address count t))
