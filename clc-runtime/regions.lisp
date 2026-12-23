;;; -*- mode: lisp; -*-
;;; Memory regions (DECISIONS.md D70; OS.md 9.1): page-granular memory outside the Lisp heap, mapped
;;; in the kernel's region window, with a protection that can change while it lives, and destroyed
;;; when no longer wanted.  A region is backed by zeroed frames of the boot heap, or maps physical
;;; memory given to it (device memory, the DMA pool).  Each is followed by an unmapped guard page.
;;;
;;; The page tables are written here, under the kernel lock (%REGION-MAP, %REGION-PROTECT,
;;; %REGION-UNMAP, %REGION-QUERY; kernel exports until D95 stage 2); the kernel keeps the frame pool
;;; and the TLB shootdowns.  This file also keeps the window's address space and the regions, and
;;; answers a page fault in the window (D73): the
;;; kernel calls %REGION-FAULT on the faulting thread's stack, and the access runs again when it
;;; returns.  A region made with :POPULATE NIL maps a page only when it is first touched, zeroed or
;;; filled by its :FILL function (a pager); a region's :FAULT-HANDLER may answer the other faults
;;; (changing a protection, say) and have the access retried.  Any fault left unanswered is a
;;; MEMORY-FAULT-ERROR.  Regions do not survive SAVE-LISP-AND-DIE: an image boots with none.

(in-package "DJOS-SYSTEM")

(defun %region-pte (address make)
  "The address of the page-table entry for ADDRESS, in the region window of the kernel's address
space; missing tables are made (present and writable: the leaf decides) from the frame pool when
MAKE, else NIL is returned for one, as it is when the pool is empty.  Under the kernel lock."
  (do ((table (kernel-pml4)) (shift #.djos-constants:+pml4-shift+ (- shift #.djos-constants:+pt-index-bits+)))
      ((< shift #.djos-constants:+large-page-shift+)
       (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ #.djos-constants:+hw-page-shift+) address))))
    (let* ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ shift) address))))
           (low (%mem-ref32 entry)))
      (cond ((logbitp 0 low) (setq table (entry-frame low (%mem-ref32 (+ entry 4)))))
            ((not make) (return nil))
            (t (let ((frame (%frame-allocate)))
                 (when (zerop frame) (return nil))
                 (%page-entry-set entry (logior frame 3))
                 (setq table frame)))))))

(defun region-bits (protection)
  "The permission bits of a region page's entry for PROTECTION (bit 0 read, 1 write, 2 execute), as
its low and high halves: present when any access is allowed (on x86 writing and executing imply
reading), writable, and execute-disable unless executing is allowed (when the CPU has NX)."
  (if (zerop (logand protection 7))
      (values 0 0)
      (values (if (logbitp 1 protection) 3 1)
              (if (and (not (logbitp 2 protection))
                       (/= 0 (interrupt-field #.(djos-constants:interrupt-offset :nx))))
                  #x80000000
                  0))))

(defun region-entry? (entry)
  "True when ENTRY, the address of a page-table entry or NIL, is one a region maps, present or not."
  (and entry (logtest (%mem-ref32 entry) #.djos-constants:+pte-region+)))

(defun %region-map (address pages protection physical)
  "Maps PAGES pages from ADDRESS, page-aligned in the window, to the physical memory at PHYSICAL, or
to zeroed frames of the pool when PHYSICAL is -1, with PROTECTION (bits 0-2 read, write, execute; bit
3 uncached).  Stops at a page mapped already or when memory runs out; returns the pages mapped.
Entries that were not present are in no TLB, so nothing is flushed."
  (%with-kernel-lock
    (multiple-value-bind (low-bits high-bits) (region-bits protection)
      (let ((cache (if (logbitp 3 protection) #x18 0)))   ; PCD and PWT: uncached
        (do ((index 0 (1+ index))) ((= index pages) index)
          (let ((entry (%region-pte (+ address (* index #.djos-constants:+hw-page-bytes+)) t)))
            (when (or (null entry) (region-entry? entry)) (return index))
            (let ((frame (if (= physical -1)
                             (%frame-allocate)
                             (logand (+ physical (* index #.djos-constants:+hw-page-bytes+)) #.djos-constants:+pte-frame-mask+)))
                  (owned 0))
              (when (= physical -1)
                (when (zerop frame) (return index))
                (%interrupt-field-add #.(djos-constants:interrupt-offset :region-frames) 1)
                (setq owned #.djos-constants:+pte-owned+))
              (%page-entry-store entry
                                 (logior (ldb (byte 32 0) frame) owned cache low-bits #.djos-constants:+pte-region+)
                                 (logior (ash frame -32) high-bits)))))))))

(defun %region-protect (address pages protection)
  "Sets the permission bits of each page a region maps among the PAGES pages from ADDRESS (pages not
populated yet are skipped, D73), then shoots the old translations down on every CPU; returns the pages
changed."
  (%with-kernel-lock
    (multiple-value-bind (low-bits high-bits) (region-bits protection)
      (let ((count 0))
        (do ((index 0 (1+ index))) ((= index pages))
          (let ((entry (%region-pte (+ address (* index #.djos-constants:+hw-page-bytes+)) nil)))
            (when (region-entry? entry)
              (%page-entry-store entry
                                 (logior (logand (%mem-ref32 entry) #xFFFFFFFC) low-bits)
                                 (logior (logand (%mem-ref32 (+ entry 4)) #x7FFFFFFF) high-bits))
              (incf count))))
        (unless (zerop count) (%tlb-shootdown))
        count))))

(defun %region-unmap (address pages)
  "Unmaps every page a region maps among the PAGES pages from ADDRESS: first each made not present,
then the TLBs shot down, and only then the entries cleared and the pool's frames given back, so no CPU
can still reach a frame that is reused.  Returns the pages unmapped."
  (%with-kernel-lock
    (let ((count 0))
      (do ((index 0 (1+ index))) ((= index pages))
        (let ((entry (%region-pte (+ address (* index #.djos-constants:+hw-page-bytes+)) nil)))
          (when (region-entry? entry)
            (%mem-set32 entry (logand (%mem-ref32 entry) #xFFFFFFFC))   ; not present, not writable
            (incf count))))
      (unless (zerop count) (%tlb-shootdown))
      (do ((index 0 (1+ index))) ((= index pages))
        (let ((entry (%region-pte (+ address (* index #.djos-constants:+hw-page-bytes+)) nil)))
          (when (region-entry? entry)
            (let ((low (%mem-ref32 entry)) (high (%mem-ref32 (+ entry 4))))
              (%page-entry-store entry 0 0)
              (when (logtest low #.djos-constants:+pte-owned+)
                (%frame-release (entry-frame low high))
                (%interrupt-field-add #.(djos-constants:interrupt-offset :region-frames) -1))))))
      count)))

(defun %region-query (address)
  "The physical address of ADDRESS's page plus bit 0 readable, 1 writable, 2 executable, 3 uncached, 4
a frame of the pool; -1 when no region maps it."
  (%with-kernel-lock
    (let ((entry (%region-pte address nil)))
      (if (not (region-entry? entry))
          -1
          (let ((low (%mem-ref32 entry)) (high (%mem-ref32 (+ entry 4))))
            (logior (entry-frame low high)
                    (if (logbitp 0 low)
                        (logior 1 (if (logbitp 1 low) 2 0) (if (logbitp 31 high) 0 4))
                        0)
                    (if (logbitp 4 low) 8 0)
                    (if (logtest low #.djos-constants:+pte-owned+) 16 0)))))))

(defconstant +region-page+ #.djos-constants:+hw-page-bytes+
  "Number of bytes in one independently mapped or protected memory-region page.")
(defconstant +region-chunk-pages+ 512
  "The most pages one kernel call maps, changes or unmaps: it holds the kernel lock meanwhile.")

(define-condition memory-fault-error (error)
  ((address :initarg :address :reader memory-fault-error-address)
   (access :initarg :access :reader memory-fault-error-access)   ; :READ, :WRITE or :EXECUTE
   (region :initarg :region :initform nil :reader memory-fault-error-region)
   (pc :initarg :pc :initform nil :reader memory-fault-error-pc))
  (:report (lambda (c s)
             (format s "Memory fault: ~(~A~) access to #x~X, ~:[which no region maps~;~:*in ~A~]"
                     (memory-fault-error-access c) (memory-fault-error-address c) (memory-fault-error-region c))))
  (:documentation "An access to the region window that the page's protection refuses, or to a page
no live region maps (a destroyed region, a guard page).  SBCL's name.")
  (:documentation "A region access could not be resumed; records its address, access kind, region and faulting PC."))

(defstruct (memory-region (:conc-name memory-region/) (:predicate memory-region?)
                          (:constructor build-memory-region (address size pages)) (:copier nil))
  "Reserved virtual address range with per-page protection and optional demand population."
  (address nil :read-only t)                               ; its first byte, in the region window
  (size nil :read-only t)                                  ; bytes, as asked
  (pages nil :read-only t)                                 ; pages mapped (its guard page not counted)
  (physical nil)                        ; the physical memory it maps, or NIL for frames of its own
  (live t)
  ;; demand population (D73): NIL when every page is mapped; else a vector, T for each page mapped
  (populated nil)
  (protections nil)                     ; then each page's protection bits, given it when mapped
  (fill nil)                            ; (lambda (region offset address)): fills a page being mapped
  (fault-handler nil)                   ; (lambda (region offset access)): true to retry the access
  (mutex (make-mutex :name "memory region") :read-only t)
  (generation 0)                        ; counts changes to its pages' protection or mapping
  (last-fault nil)                      ; the address and generation of the last fault given to
  (last-generation nil)                 ; FAULT-HANDLER, and how often it came in a row
  (fault-repeats 0))

(defmethod print-object ((r memory-region) stream)
  "Show the base address, requested byte count and whether the region has been destroyed."
  (print-unreadable-object (r stream :type t :identity nil)
    (format stream "#x~X, ~D bytes~:[, destroyed~;~]" (memory-region/address r) (memory-region/size r)
            (memory-region/live r))))

(defvar *regions* '() "The live regions.")
(defvar *store-base* nil "When mounted, the single-level store owns the window from here up.")
(defvar *region-next* :unknown "The window's first address no region has used yet.")
(defvar *region-free* '() "Released ranges of the window, (address . pages), by address.")
(defvar *regions-mutex* (make-mutex :name "memory regions")
  "Mutex serializing changes to the region list and allocation of the region window.")

;;; ---- protections

(defun region-protection-bits (protection)
  "Encode a protection keyword as read, write and execute bits, rejecting unknown protections."
  (case protection
    (:none 0) (:read 1) (:read-write 3) (:read-execute 5) (:read-write-execute 7)
    (t (error "~S is not a protection: :NONE, :READ, :READ-WRITE, :READ-EXECUTE or :READ-WRITE-EXECUTE"
              protection))))

(defun region-protection-name (bits)
  "Decode the low three permission bits as a protection keyword, or :UNKNOWN."
  (case (logand bits 7)
    (0 :none) (1 :read) (3 :read-write) (5 :read-execute) (7 :read-write-execute) (t :unknown)))

;;; ---- the window's address space: first fit among released ranges, else fresh

(defun region-take (pages)
  "The address of PAGES free pages of the window, or NIL."
  (when (eq *region-next* :unknown) (setq *region-next* (region-window-base)))
  (let ((free (find-if (lambda (range) (>= (cdr range) pages)) *region-free*)))
    (cond (free
           (let ((address (car free)))
             (if (= (cdr free) pages)
                 (setq *region-free* (remove free *region-free*))
                 (setf (car free) (+ address (* pages +region-page+))
                       (cdr free) (- (cdr free) pages)))
             address))
          ((<= (+ *region-next* (* pages +region-page+))
               (or *store-base* (+ (region-window-base) (region-window-bytes))))
           (prog1 *region-next* (setq *region-next* (+ *region-next* (* pages +region-page+)))))
          (t nil))))

(defun region-release (address pages)
  "Gives PAGES pages of the window from ADDRESS back, joined with released neighbours."
  (let ((ranges (sort (cons (cons address pages) (copy-list *region-free*)) #'< :key #'car))
        (joined '()))
    (dolist (range ranges)
      (let ((last (first joined)))
        (if (and last (= (+ (car last) (* (cdr last) +region-page+)) (car range)))
            (setf (cdr last) (+ (cdr last) (cdr range)))
            (push (cons (car range) (cdr range)) joined))))
    (setq *region-free* (nreverse joined))))

;;; ---- the kernel calls, a chunk at a time

(defconstant +region-fault-repeats+ 16
  "How often in a row a fault handler may have the same address retried, with nothing changed in its
region meanwhile, before the fault is an error.")

(defun region-chunks (address pages function)
  "Calls FUNCTION with the address and page count of each chunk of PAGES pages from ADDRESS; returns
the sum of what it returns, stopping after a chunk it did only part of."
  (let ((done 0))
    (do () ((>= done pages))
      (let* ((n (min +region-chunk-pages+ (- pages done)))
             (k (funcall function (+ address (* done +region-page+)) n done)))
        (setq done (+ done k))
        (when (< k n) (return))))
    done))

(defun region-pages (region start end)
  "The first page and the page count of the bytes START below END of REGION."
  (let ((size (memory-region/size region)))
    (unless (and (integerp start) (integerp end) (<= 0 start end size))
      (error "Bytes ~S to ~S are not in ~S" start end region))
    (let ((first (floor start +region-page+)))
      (values first (- (ceiling end +region-page+) first)))))

(defun check-live-region (region)
  "Signal a type error for a non-region or an error if REGION has been destroyed."
  (unless (memory-region? region) (error 'type-error :datum region :expected-type 'memory-region))
  (unless (memory-region/live region) (error "~S has been destroyed" region)))

;;; ---- regions

(defun make-memory-region (size &key (protection :read-write) physical uncached fill (populate (not fill))
                                     fault-handler)
  "Maps a new region of SIZE bytes (whole pages: SIZE rounded up) with PROTECTION (:NONE, :READ,
:READ-WRITE, :READ-EXECUTE or :READ-WRITE-EXECUTE) and returns it.  Its pages are zeroed frames from
the frame pool, or the physical memory from PHYSICAL (a page-aligned address) when given, which the
region maps but does not own.  UNCACHED maps it uncached, as device memory wants.  An unmapped guard
page follows it.
  With POPULATE false (D73), no page is mapped yet: each is mapped when first touched, zeroed, or
filled by FILL, called as (FILL region offset address) with the offset of the page in the region and
the address of a writable alias of its 4096 bytes, before the page gets its protection.  POPULATE
defaults to true unless FILL is given.
  FAULT-HANDLER, when given, is called as (FAULT-HANDLER region offset access) for a fault on a
mapped page of the region (ACCESS :READ, :WRITE or :EXECUTE; OFFSET the byte's): when it returns
true, the faulting access runs again, so it should have changed what refused it.  When it returns
NIL, or there is no handler, the fault is a MEMORY-FAULT-ERROR."
  (unless (and (integerp size) (plusp size)) (error "~S is not a region size" size))
  (when (and physical (not (and (integerp physical) (>= physical 0) (zerop (mod physical +region-page+)))))
    (error "~S is not a page-aligned physical address" physical))
  (when (and physical (not populate)) (error "A region over physical memory is mapped at once"))
  (when (and fill populate) (error "A region with a FILL function is populated on demand"))
  (let* ((pages (ceiling size +region-page+))
         (bits (logior (region-protection-bits protection) (if uncached 8 0))))
    (call-with-mutex *regions-mutex*
      (lambda ()
        (let ((address (or (region-take (+ pages 1))
                           (error "The region window has no room for ~D bytes" size))))
          (when populate
            (let ((mapped (region-chunks address pages
                                          (lambda (at n done)
                                            (%region-map at n bits (if physical (+ physical (* done +region-page+)) -1))))))
              (when (< mapped pages)
                (region-chunks address mapped (lambda (at n done) (declare (ignore done)) (%region-unmap at n) n))
                (region-release address (+ pages 1))
                (error "No memory for a region of ~D bytes" size))))
          (let ((region (build-memory-region address size pages)))
            (setf (memory-region/physical region) physical
                  (memory-region/fill region) fill
                  (memory-region/fault-handler region) fault-handler)
            (unless populate
              (setf (memory-region/populated region) (make-array pages :initial-element nil)
                    (memory-region/protections region) (make-array pages :initial-element bits)))
            (push region *regions*)
            region))))))

(defun protect-memory-region (region protection &key (start 0) (end (memory-region/size region)))
  "Gives the pages of REGION that hold its bytes START below END the protection PROTECTION.  Every
CPU sees the change when this returns.  Returns REGION."
  (check-live-region region)
  (let ((bits (region-protection-bits protection)))
    (multiple-value-bind (first count) (region-pages region start end)
      (call-with-mutex (memory-region/mutex region)
        (lambda ()
          ;; pages not mapped yet get it when they are (the kernel skips them, D73)
          (let ((protections (memory-region/protections region)))
            (when protections
              (do ((page first (1+ page))) ((>= page (+ first count)))
                (setf (svref protections page) (logior bits (logand (svref protections page) 8))))))
          (incf (memory-region/generation region))
          (region-chunks (+ (memory-region/address region) (* first +region-page+)) count
                          (lambda (at n done) (declare (ignore done)) (%region-protect at n bits) n))))))
  region)

(defun destroy-memory-region (region)
  "Unmaps REGION: its own frames go back to the frame pool once no CPU can reach them, and
any later access to its addresses is a MEMORY-FAULT-ERROR.  Returns T, or NIL when it was destroyed
already."
  (unless (memory-region? region) (error 'type-error :datum region :expected-type 'memory-region))
  ;; the region's mutex first: no page is being populated meanwhile
  (call-with-mutex (memory-region/mutex region)
    (lambda ()
      (call-with-mutex *regions-mutex*
        (lambda ()
          (when (memory-region/live region)
            ;; dead first, so that a fault while its pages go names no region
            (setf (memory-region/live region) nil)
            (setq *regions* (remove region *regions*))
            (region-chunks (memory-region/address region) (memory-region/pages region)
                            (lambda (at n done) (declare (ignore done)) (%region-unmap at n) n))
            (region-release (memory-region/address region) (+ (memory-region/pages region) 1))
            t))))))

(defun memory-regions () "The live regions." (copy-list *regions*))

(defun memory-region-page (region offset)
  "The page of REGION that holds byte OFFSET: its physical address and protection, and whether it is
uncached; NIL when it is not mapped."
  (check-live-region region)
  (region-pages region offset offset)
  (let ((entry (%region-query (+ (memory-region/address region) (* +region-page+ (floor offset +region-page+))))))
    (if (minusp entry)
        nil
        (values (logand entry (lognot #.djos-constants:+hw-page-mask+)) (region-protection-name entry) (logbitp 3 entry)))))

(defun memory-region-protection (region &optional (offset 0))
  "The protection of the page of REGION that holds byte OFFSET (a page not mapped yet: the one it
will have)."
  (if (memory-region-populated? region offset)
      (nth-value 1 (memory-region-page region offset))
      (region-protection-name (svref (memory-region/protections region) (floor offset +region-page+)))))

(defun memory-region-populated? (region offset)
  "Whether the page of REGION that holds byte OFFSET is mapped: always for a region populated when
made, else once touched (and until released)."
  (check-live-region region)
  (region-pages region offset offset)
  (let ((populated (memory-region/populated region)))
    (or (null populated) (svref populated (floor offset +region-page+)))))

(defun release-memory-region-pages (region &key (start 0) (end (memory-region/size region)))
  "Unmaps the pages of a region made with :POPULATE NIL that lie wholly within its bytes START below
END: their frames go back to the pool and their contents are gone, so the next touch maps each page
again (zeroed, or filled).  Returns the number of pages released."
  (check-live-region region)
  (let ((populated (or (memory-region/populated region)
                       (error "~S was populated when made: its pages cannot be released" region))))
    (region-pages region start end)
    (call-with-mutex (memory-region/mutex region)
      (lambda ()
        (let ((released 0)
              (limit (floor (min end (* (memory-region/pages region) +region-page+)) +region-page+)))
          (do ((page (ceiling start +region-page+) (1+ page))) ((>= page limit))
            (when (svref populated page)
              (%region-unmap (+ (memory-region/address region) (* page +region-page+)) 1)
              (setf (svref populated page) nil)
              (incf (memory-region/generation region))
              (incf released)))
          released)))))

(defun %region-populate (region page)
  "Maps PAGE of the demand region REGION, unless it is mapped already: a zeroed frame with the page's
protection, or one mapped with no access, filled by the region's FILL through its physical address,
then given that protection."
  (call-with-mutex (memory-region/mutex region)
    (lambda ()
      (when (and (memory-region/live region) (not (svref (memory-region/populated region) page)))
        (let ((address (+ (memory-region/address region) (* page +region-page+)))
              (bits (svref (memory-region/protections region) page))
              (fill (memory-region/fill region)))
          (unless (eql (%region-map address 1 (if fill (logand bits 8) bits) -1) 1)
            (error "No memory for a page of ~S" region))
          (when fill
            (let ((done nil))
              (unwind-protect
                   (progn
                     (funcall fill region (* page +region-page+) (logand (%region-query address) (lognot #.djos-constants:+hw-page-mask+)))
                     (%region-protect address 1 bits)
                     (setq done t))
                (unless done (%region-unmap address 1)))))
          (incf (memory-region/generation region))
          (setf (svref (memory-region/populated region) page) t))))))

;;; ---- access: bounds checked here, protection by the page tables

(defun region-at (region offset width)
  "Return the address at byte OFFSET after checking that WIDTH bytes lie inside a live REGION."
  (check-live-region region)
  (unless (and (integerp offset) (<= 0 offset) (<= (+ offset width) (memory-region/size region)))
    (error "Offset ~S is not in ~S" offset region))
  (+ (memory-region/address region) offset))

(defun memory-region-ref8 (region offset)
  "Read an unsigned 8-bit value at byte OFFSET in REGION."
  (%mem-ref8 (region-at region offset 1)))
(defun memory-region-ref16 (region offset)
  "Read an unsigned 16-bit value at byte OFFSET in REGION."
  (%mem-ref16 (region-at region offset 2)))
(defun memory-region-ref32 (region offset)
  "Read an unsigned 32-bit value at byte OFFSET in REGION."
  (%mem-ref32 (region-at region offset 4)))
(defun (setf memory-region-ref8) (value region offset)
  "Write VALUE at byte OFFSET in REGION with a 8-bit store and return VALUE."
  (%mem-set8 (region-at region offset 1) value) value)
(defun (setf memory-region-ref16) (value region offset)
  "Write VALUE at byte OFFSET in REGION with a 16-bit store and return VALUE."
  (%mem-set16 (region-at region offset 2) value) value)
(defun (setf memory-region-ref32) (value region offset)
  "Write VALUE at byte OFFSET in REGION with a 32-bit store and return VALUE."
  (%mem-set32 (region-at region offset 4) value) value)

(defun memory-region-octets (region &key (start 0) (end (memory-region/size region)))
  "A new octet vector of REGION's bytes START below END."
  (region-pages region start end)
  (let* ((address (+ (memory-region/address region) start))
         (out (make-array (- end start) :element-type '(unsigned-byte 8))))
    (dotimes (i (- end start) out)
      (setf (aref out i) (%mem-ref8 (+ address i))))))

(defun replace-memory-region (region octets &key (start 0))
  "Copies OCTETS (a vector of bytes) into REGION from byte START; returns REGION."
  (region-pages region start (+ start (length octets)))
  (let ((address (+ (memory-region/address region) start)))
    (dotimes (i (length octets) region)
      (%mem-set8 (+ address i) (aref octets i)))))

;;; ---- faults

(defun %region-fault (address code pc)
  "Called by the kernel, in the faulting thread, for a page fault in the region window (static root
slot 14; D73): returns when the fault is answered, and the access runs again; else signals the
MEMORY-FAULT-ERROR.  CODE is the page fault's error code.  Another thread may have mapped, released or
opened the page since the fault, so the page tables decide, not the fault (D175)."
  (when (and (< address (region-window-base)) (handle-sls-page-fault address code))
    (return-from %region-fault nil))
  (when (and *store-base* (>= address *store-base*) (store-fault address code))
    (return-from %region-fault nil))
  (let* ((region (find-if (lambda (r) (and (memory-region/live r)
                                           (<= (memory-region/address r) address)
                                           (< address (+ (memory-region/address r)
                                                         (* (memory-region/pages r) +region-page+)))))
                          *regions*))
         (access (cond ((logbitp 4 code) :execute) ((logbitp 1 code) :write) (t :read)))
         (offset (and region (- address (memory-region/address region))))
         (page (and region (floor offset +region-page+)))
         (entry (if region (%region-query address) -1))
         (needed (case access (:read 1) (:write 2) (t 4)))
         (retry? (not (logbitp 3 code))))         ; never a reserved-bit fault: it would repeat for ever
    (cond ((null region))
          ;; allowed by now (a fault leaves no stale translation)
          ((and retry? (plusp entry) (logtest entry needed))
           (return-from %region-fault nil))
          ;; A page of a demand region that is not mapped, or that its recorded protection opens though
          ;; its entry did not: another thread is filling, releasing or protecting it, under the mutex
          ;; %REGION-POPULATE takes.  ENTRY may be older than the vectors, so an entry that refuses is
          ;; an answer only when the recorded protection refuses too.
          ((and (memory-region/populated region)
                (or (minusp entry)
                    (not (svref (memory-region/populated region) page))
                    (and retry? (logtest (svref (memory-region/protections region) page) needed))))
           (%region-populate region page)
           (return-from %region-fault nil))
          ((memory-region/fault-handler region)
           ;; the same fault again with nothing changed: the handler did not answer it
           (if (and (eql address (memory-region/last-fault region))
                    (eql (memory-region/generation region) (memory-region/last-generation region)))
               (incf (memory-region/fault-repeats region))
               (setf (memory-region/last-fault region) address
                     (memory-region/fault-repeats region) 0))
           (setf (memory-region/last-generation region) (memory-region/generation region))
           (when (and (<= (memory-region/fault-repeats region) +region-fault-repeats+)
                      (funcall (memory-region/fault-handler region) region offset access))
             (return-from %region-fault nil))))
    (when region (setf (memory-region/last-fault region) nil))
    (error 'memory-fault-error :address address :region region :pc pc :access access)))

(defun region-install-fault-handler ()
  "Register %REGION-FAULT in the kernel's static root for faults in the region window."
  (%static-set #.(djos-constants:static-root :region-fault) #'%region-fault))

(region-install-fault-handler)
(push 'region-install-fault-handler *init-hooks*)

(import '(memory-region memory-region? make-memory-region protect-memory-region destroy-memory-region
          memory-regions memory-region/address memory-region/size memory-region/live memory-region/physical
          memory-region-page memory-region-protection memory-region-ref8 memory-region-ref16 memory-region-ref32
          memory-region-octets replace-memory-region memory-region-populated? release-memory-region-pages
          memory-fault-error memory-fault-error-address memory-fault-error-access memory-fault-error-region
          memory-fault-error-pc)
        "COMMON-LISP-USER")
