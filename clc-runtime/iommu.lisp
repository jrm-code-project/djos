;;; -*- mode: lisp; -*-
;;;; iommu.lisp: Intel VT-d DMA remapping (D110; HAL.md 17, OS.md 15).
;;;;
;;;; IOMMU-START finds the remapping units in ACPI's DMAR table and puts every PCI function behind
;;;; them into one domain whose second-level tables map only the DMA pool's buffers, identity, read
;;;; and write: a device may then reach no other memory, the tables themselves included (they are
;;;; frames of the frame pool, D113).  A DMA elsewhere is blocked and recorded in
;;;; the unit's fault recording registers (IOMMU-FAULTS).  Polled: fault events are not routed.

(in-package "DJOS-SYSTEM")

(defvar *iommu* nil "The list of IOMMU-UNIT records started by IOMMU-START, or NIL before startup.")

(defstruct (iommu-unit (:conc-name iommu-unit/)
                       (:predicate iommu-unit?) (:constructor make-iommu-unit (base segment include-all)))
  "One VT-d remapping unit from the ACPI DMAR table, with its PCI segment, register mapping
and translation root. PAGES counts the 4 KiB pages mapped for DMA, not page-table storage."
  (base nil :read-only t) (segment nil :read-only t) (include-all nil :read-only t)
  (registers 0)         ; the mapped register page
  (cap 0) (ecap 0)
  (levels 0)            ; second-level paging levels: 3 (39-bit) or 4 (48-bit)
  (root 0)              ; the root table
  (pages 0))            ; 4 KiB pages mapped in the domain

;;; ---- registers (VT-d 11.4)

(defun %iommu-ref32 (u offset)
  "Read a 32-bit register at byte OFFSET in remapping unit U's mapped register bank."
  (%mem-ref32 (+ (iommu-unit/registers u) offset)))
(defun %iommu-set32 (u offset value)
  "Write VALUE to the 32-bit VT-d register at byte OFFSET in U."
  (%mem-set32 (+ (iommu-unit/registers u) offset) value))
(defun %iommu-ref64 (u offset)
  "Assemble a 64-bit register value from two successive 32-bit reads at OFFSET in U, low half
first."
  (+ (%iommu-ref32 u offset) (ash (%iommu-ref32 u (+ offset 4)) 32)))
(defun %iommu-set64 (u offset value)
  "Write the low and then high 32 bits of VALUE to the register pair at OFFSET in U."
  ;; low half first: a command's bit is in the high half
  (setf (%iommu-ref32 u offset) (logand value #xFFFFFFFF)
        (%iommu-ref32 u (+ offset 4)) (ldb (byte 32 32) value)))

(defun iommu-wait (description test)
  "Yield until TEST succeeds, signalling an error naming DESCRIPTION after two seconds."
  (let ((deadline (+ (get-internal-real-time) (* 2 internal-time-units-per-second))))
    (do () ((funcall test))
      (when (> (get-internal-real-time) deadline) (error "IOMMU: ~A does not complete." description))
      (thread-yield))))

(defun iommu-command (u bit)
  "Sets global command BIT and waits for the same bit of the global status.  GCMD's other bits are
the status's persistent ones (VT-d 11.4.4)."
  (setf (%iommu-ref32 u #x18) (logior (logand (%iommu-ref32 u #x1C) #x96FFFFFF) (ash 1 bit)))
  (iommu-wait (format nil "command bit ~D" bit) (lambda () (logbitp bit (%iommu-ref32 u #x1C)))))

(defun iommu-invalidate (u)
  "Global invalidations of the context cache, then the IOTLB, each waited for."
  (%iommu-set64 u #x28 (logior (ash 1 63) (ash 1 61)))            ; CCMD: ICC, global
  (iommu-wait "a context-cache invalidation" (lambda () (not (logbitp 31 (%iommu-ref32 u #x2C)))))
  (let ((iotlb (+ (* 16 (ldb (byte 10 8) (iommu-unit/ecap u))) 8)))
    (%iommu-set64 u iotlb (logior (ash 1 63) (ash 1 60)))         ; IVT, global
    (iommu-wait "an IOTLB invalidation" (lambda () (not (logbitp 31 (%iommu-ref32 u (+ iotlb 4))))))))

;;; ---- the DMAR table (VT-d 8)

(defun dmar-units ()
  "A IOMMU-UNIT for each DMA remapping hardware unit definition (type 0) of the DMAR table."
  (let ((table (acpi-table "DMAR")) (units '()))
    (when table
      (let ((end (+ table (%acpi-u32 (+ table 4)))))
        (do ((p (+ table 48) (+ p (%acpi-u16 (+ p 2))))) ((>= (+ p 4) end))
          (when (< (%acpi-u16 (+ p 2)) 4) (return))
          (when (= (%acpi-u16 p) 0)
            (push (make-iommu-unit (%acpi-u64 (+ p 8)) (%acpi-u16 (+ p 6)) (logbitp 0 (%acpi-u8 (+ p 4))))
                  units)))))
    (nreverse units)))

;;; ---- the domain

(defun iommu-page ()
  "A zeroed page for the remapping tables: a frame of the frame pool, outside the DMA pool, so that no
device can reach the tables that confine it (D113)."
  (let ((a (%with-kernel-lock (%frame-allocate))))
    (when (zerop a) (error "IOMMU: the frame pool is exhausted."))
    a))

(defun iommu-leaf-table (root levels address)
  "The last-level table of the second-level tables at ROOT (LEVELS deep) for ADDRESS, made if absent."
  (let ((table root))
    (do ((level levels (- level 1))) ((= level 1) table)
      (let* ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+
                                            (+ #.djos-constants:+hw-page-shift+
                                               (* #.djos-constants:+pt-index-bits+ (- level 1))))
                                      address))))
             (value (+ (%mem-ref32 entry) (ash (%mem-ref32 (+ entry 4)) 32))))
        (when (zerop (logand value 3))
          (setq value (logior (iommu-page) 3))                     ; read, write
          (%mem-set64 entry value))
        (setq table (logand value #.djos-constants:+pte-frame-mask+))))))

(defun iommu-map (root levels start end)
  "Maps [START, END), 4 KiB-aligned, at its own addresses, read and write; the pages mapped."
  (let ((pages 0))
    (do ((a start)) ((>= a end) pages)
      (let ((leaf (iommu-leaf-table root levels a))
            (span-end (min end (* (+ (floor a #.djos-constants:+large-page-bytes+) 1) #.djos-constants:+large-page-bytes+))))
        (do () ((>= a span-end))
          (%mem-set64 (+ leaf (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ #.djos-constants:+hw-page-shift+) a))) (logior a 3))
          (incf pages)
          (incf a #.djos-constants:+hw-page-bytes+))))))

(defun iommu-console (field-offset)
  "Read a 64-bit field of the kernel console block at FIELD-OFFSET to locate the DMA pool bounds."
  (let ((a (+ (static-space-base) #.(djos-constants:static-offset :console) field-offset)))
    (+ (%mem-ref32 a) (ash (%mem-ref32 (+ a 4)) 32))))

(defun iommu-flush-caches ()
  "Writes back and invalidates this CPU's caches, for a unit that does not snoop them (ECAP.C clear)."
  (%lap () nil (wbinvd)))

(defun iommu-enable (u start end)
  "Gives unit U the one domain (ID 1) mapping [START, END) for every requester, and turns translation on."
  (setf (iommu-unit/registers u) (%map-mmio (iommu-unit/base u) #.djos-constants:+hw-page-bytes+))
  (setf (iommu-unit/cap u) (%iommu-ref64 u 8) (iommu-unit/ecap u) (%iommu-ref64 u #x10))
  (let* ((cap (iommu-unit/cap u))
         (sagaw (ldb (byte 5 8) cap))
         (levels (cond ((logbitp 1 sagaw) 3) ((logbitp 2 sagaw) 4)
                       (t (error "IOMMU at ~X: no 39- or 48-bit second-level tables (SAGAW ~B)."
                                 (iommu-unit/base u) sagaw))))
         (root (iommu-page)) (context (iommu-page)) (tables (iommu-page)))
    (when (logbitp 31 (%iommu-ref32 u #x1C))
      (error "IOMMU at ~X: translation is already on." (iommu-unit/base u)))
    (setf (iommu-unit/levels u) levels
          (iommu-unit/pages u) (iommu-map tables levels start end))
    ;; every bus's root entry names the one context table; each of its 256 entries the domain:
    ;; translation type 0 (untranslated requests), AW 1 (39-bit) or 2 (48-bit), domain 1
    (dotimes (devfn 256)
      (let ((entry (+ context (* 16 devfn))))
        (%mem-set64 entry (logior tables 1))
        (%mem-set64 (+ entry 8) (logior (if (= levels 3) 1 2) (ash 1 8)))))
    (dotimes (bus 256)
      (%mem-set64 (+ root (* 16 bus)) (logior context 1)))
    (setf (iommu-unit/root u) root)
    (unless (logbitp 0 (iommu-unit/ecap u)) (iommu-flush-caches))
    (when (logbitp 4 cap)
      (setf (%iommu-ref32 u #x18) (logior (logand (%iommu-ref32 u #x1C) #x96FFFFFF) (ash 1 27)))
      (iommu-wait "a write-buffer flush" (lambda () (not (logbitp 27 (%iommu-ref32 u #x1C))))))
    (%iommu-set64 u #x20 root)                                       ; RTADDR, legacy format
    (iommu-command u 30)                                            ; SRTP
    (iommu-invalidate u)
    (iommu-command u 31)                                            ; TE
    u))

(defun iommu-start (&key (report-absent t))
  "Turns on DMA remapping on every VT-d unit of the DMAR table: each PCI function may then reach the DMA
pool's buffers only (D110).  Returns IOMMU-STATUS's plist, or NIL without units (said unless
REPORT-ABSENT is false; the listener calls it so, D112); once started, it only returns the plist."
  (if *iommu*
      (iommu-status)
      (let ((units (dmar-units)))
        (cond ((null units)
               (when report-absent (format t "~&DJOS: IOMMU: no DMAR table or no remapping unit~%"))
               nil)
              (t (let ((start (iommu-console #.(djos-constants:console-offset :dma-base)))
                       (end (logand (iommu-console #.(djos-constants:console-offset :dma-limit)) (lognot #.djos-constants:+hw-page-mask+))))
                   (when (zerop start) (error "IOMMU: there is no DMA pool."))
                   (dolist (u units) (iommu-enable u start end))
                   (setq *iommu* units)
                   (let ((status (iommu-status)))
                     (format t "~&DJOS: IOMMU: ~D VT-d unit~:P (~{~X~^, ~}), ~D-level tables, ~D pages of DMA pool from ~X to ~X mapped; translation on~%"
                             (length units) (mapcar #'iommu-unit/base units) (getf status :levels)
                             (getf status :pages) start end)
                     status)))))))

(defun iommu-status ()
  "Return NIL before startup, otherwise a plist of unit bases, the first unit's table geometry
and page count, and whether every unit has translation enabled."
  (let ((u (first *iommu*)))
    (and u (list :units (mapcar #'iommu-unit/base *iommu*) :levels (iommu-unit/levels u)
                 :root (iommu-unit/root u)
                 :pages (iommu-unit/pages u)
                 :translating (every (lambda (u) (logbitp 31 (%iommu-ref32 u #x1C))) *iommu*)))))

(defun iommu-faults ()
  "The faults recorded since the last call, each cleared: a plist (:unit :source \"bus:device.function\"
:address :reason :write), the address being the page the request named."
  (let ((faults '()))
    (dolist (u *iommu* (nreverse faults))
      (let* ((cap (iommu-unit/cap u))
             (first (* 16 (ldb (byte 10 24) cap)))
             (count (+ (ldb (byte 8 40) cap) 1)))
        (dotimes (i count)
          (let* ((record (+ first (* 16 i)))
                 (high (%iommu-ref64 u (+ record 8))))
            (when (logbitp 63 high)
              (let ((sid (ldb (byte 16 0) high)))
                (push (list :unit (iommu-unit/base u)
                            :source (format nil "~D:~D.~D" (ldb (byte 8 8) sid) (ldb (byte 5 3) sid) (ldb (byte 3 0) sid))
                            :address (logand (%iommu-ref64 u record) (lognot #.djos-constants:+hw-page-mask+))
                            :reason (ldb (byte 8 32) high)
                            :write (not (logbitp 62 high)))
                      faults))
              (setf (%iommu-ref32 u (+ record 12)) (ash 1 31)))))          ; F: write 1 to clear
        (setf (%iommu-ref32 u #x34) (logand (%iommu-ref32 u #x34) #x7F)))))) ; FSTS: clear PFO and the rest

(import '(iommu-start iommu-status iommu-faults) "COMMON-LISP-USER")
