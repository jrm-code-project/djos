;;; -*- mode: lisp; -*-
;;; D137. One persistent address space, shared by all Lisp threads.

(in-package "DJOS-SYSTEM")

(defconstant +store-sectors+ 1024 "Header and append-only directory, in 512-byte sectors.")
(defconstant +store-start+ #.(+ djos-constants:+immobile-space-start+ (* 12 1024 1024 1024))
  "The upper 500 GiB of the region window. Disk byte N lives at this base plus N.")

(defstruct (store-segment (:conc-name store-segment/) (:predicate store-segment?) (:copier nil))
  "An immutable, page-aligned extent. Names and addresses are never recycled."
  (name nil :read-only t)
  (address nil :read-only t)
  (size nil :read-only t))

(defstruct (page-store (:conc-name page-store/) (:predicate page-store?) (:copier nil))
  "A mounted directory and its bounded FIFO of resident virtual page addresses."
  (device nil :read-only t)
  (ring nil :read-only t)
  (cursor 0)
  (pages (make-hash-table) :read-only t)
  (staged (make-hash-table) :read-only t)
  (committing nil)
  (segments nil)
  (next (+ +store-start+ (* 512 +store-sectors+)))
  (root 0)
  (generation 0)
  (flags 0))

(defconstant +store-root-offset+ 400 "Header fields (sector 0 only): root u64, generation u64, flags u32.")
(defconstant +store-flag-open+ 1 "Set while mounted; cleared by a checkpoint. Seen at mount, it means an unclean end.")

(defvar *store* nil "The mounted store, or NIL.")
(defvar *sls* nil "The experimental arena pager, distinct from the D137 segment disk.")
(defvar *store-lock* (make-mutex :name "single-level store")
  "Serializes faults, eviction, directory publication and write-back, not memory accesses.")

(defun store-magic? (bytes)
  "Recognize the versioned whole-device store signature."
  (every (lambda (byte ch) (= byte (char-code ch))) bytes "DJOSSLS1"))

(defun store-record (index address size name)
  "Encode a directory sector. Sector zero describes the disk instead of a segment."
  (let ((bytes (zero-octets 512)) (text (lfs-utf8 name)))
    (unless (<= 1 (length text) 478) (error "Invalid store name length"))
    (replace bytes (lfs-utf8 "DJOSSLS1"))
    (put-u32 bytes 8 index)
    (put-u64 bytes 12 address)
    (put-u64 bytes 20 size)
    (put-u16 bytes 28 (length text))
    (replace bytes text :start1 30)
    (put-u32 bytes 508 (crc32 bytes 0 508))
    bytes))

(defun store-header-record (size root generation flags)
  "Sector zero: the disk descriptor plus the checkpoint anchor, one atomic sector write."
  (let ((bytes (store-record 0 +store-start+ size "store")))
    (put-u64 bytes +store-root-offset+ root)
    (put-u64 bytes (+ +store-root-offset+ 8) generation)
    (put-u32 bytes (+ +store-root-offset+ 16) flags)
    (put-u32 bytes 508 (crc32 bytes 0 508))
    bytes))

(defun store-capacity (device)
  "Check that the backing device fits the store's virtual range."
  (let ((bytes (* 512 (block-device/sectors device))))
    (unless (and (<= (+ (* 512 +store-sectors+) +region-page+) bytes)
                 (<= (+ +store-start+ bytes) (+ (region-window-base) (region-window-bytes)))
                 (zerop (mod bytes +region-page+)))
      (error "Invalid store capacity: ~D bytes" bytes))
    bytes))

(defun initialize-store! (device)
  "Stamp a dedicated, verified zero-filled device. Never called by discovery.
The caller must verify the payload is blank; we also refuse nonzero directory or tail sectors."
  (call-with-masked-mutex *store-lock*
    (lambda ()
      (let* ((disk (resolve-block-device device)) (size (store-capacity disk)))
        (unless (and (null *store*) (every #'zerop (block-read disk 0 +store-sectors+))
                     (every #'zerop (block-read disk (1- (block-device/sectors disk)) 1)))
          (error "Store mounted or disk not blank"))
        (block-write disk 0 (store-header-record size 0 0 0))
        (block-flush disk)))))

(defun store-find (store name)
  "Look up a case-sensitive segment name."
  (find name (page-store/segments store) :key #'store-segment/name :test #'string=))

(defun store-check-extent (store address size)
  "Accept only the next nonempty page-aligned extent within the disk."
  (unless (and (= address (page-store/next store)) (integerp size) (plusp size)
               (zerop (mod size +region-page+))
               (<= (+ address size) (+ +store-start+ (store-capacity (page-store/device store)))))
    (error "Invalid or out-of-space store extent: ~S bytes at ~S" size address)))

(defun store-publish (store name address size)
  "Install a durable segment, leaving one inaccessible page between extents."
  (setf (page-store/segments store)
        (cons (make-store-segment :name (copy-seq name) :address address :size size) (page-store/segments store)))
  (setf (page-store/next store) (+ address size +region-page+))
  address)

(defun read-store (disk limit)
  "Validate every directory sector before publishing any address. Reject holes and torn appends."
  (when (block-device/read-only disk) (error "Store disk is read-only"))
  (store-capacity disk)
  (let ((store (make-page-store :device disk :ring (make-array limit :initial-element nil)))
        (bytes (block-read disk 0 +store-sectors+)))
    (let ((header (subseq bytes 0 512)))
      (unless (and (= (crc32 header 0 508) (little-endian-u32 header 508))
                   (equalp (store-header-record (store-capacity disk) 0 0 0)
                           (let ((plain (copy-seq header)))
                             (fill plain 0 :start +store-root-offset+ :end 508)
                             (put-u32 plain 508 (crc32 plain 0 508))
                             plain)))
        (error "Invalid store header"))
      (setf (page-store/root store) (u64 header +store-root-offset+)
            (page-store/generation store) (u64 header (+ +store-root-offset+ 8))
            (page-store/flags store) (little-endian-u32 header (+ +store-root-offset+ 16))))
    (let next ((index 1) (pos 512))
      (cond ((= index +store-sectors+) store)
            ((zerop (aref bytes pos))
             (unless (every #'zerop (subseq bytes pos)) (error "Hole in store directory"))
             store)
            (t
             (let* ((record (subseq bytes pos (+ pos 512)))
                    (address (u64 record 12)) (size (u64 record 20)) (n (u16 record 28)))
               (unless (and (store-magic? record) (= (little-endian-u32 record 8) index)
                            (<= 1 n 478) (= (crc32 record 0 508) (little-endian-u32 record 508)))
                 (error "Damaged store record ~D" index))
               (store-check-extent store address size)
               (let ((name (lfs-string record 30 (+ 30 n))))
                 (when (store-find store name) (error "Duplicate store name"))
                 (store-publish store name address size)))
             (next (1+ index) (+ pos 512)))))))

(defun mount-store (&optional device (limit 1024))
  "Mount DEVICE or discover a signed disk. LIMIT bounds resident data frames, not segment size."
  (call-with-masked-mutex *store-lock*
    (lambda ()
      (when *store* (error "A store is already mounted"))
      (unless (and (integerp limit) (<= 2 limit 65536)) (error "Invalid store frame limit"))
      (let* ((disks (if device (list (resolve-block-device device))
                        (remove-if-not (lambda (d) (store-magic? (block-read d 0 1))) (block-devices))))
             (disk (first disks)))
        (when (rest disks) (error "Multiple stores attached; specify a device with MOUNT-STORE"))
        (when disk
          (let ((store (read-store disk limit)))
            (call-with-mutex *regions-mutex*
              (lambda ()
                (when (and (integerp *region-next*) (> *region-next* +store-start+))
                  (error "Store window already used by ordinary regions"))
                (setq *store* store *store-base* +store-start+)))
            (format t "~&DJOS: store: ~A, ~D segments~%" (block-device/name disk)
                    (length (page-store/segments store)))
            (when (logtest (page-store/flags store) +store-flag-open+)
              (format t "~&DJOS: store: not closed cleanly; generation ~D is the last checkpoint~%"
                      (page-store/generation store)))
            (%store-write-header store (logior (page-store/flags store) +store-flag-open+))
            t))))))

(defun %store-write-header (store flags)
  "With the store locked or not yet published, write sector zero from STORE's anchor and FLAGS, then flush."
  (let ((disk (page-store/device store)))
    (block-write disk 0 (store-header-record (store-capacity disk) (page-store/root store)
                                             (page-store/generation store) flags))
    (block-flush disk)
    (setf (page-store/flags store) flags)))

(defun store-root ()
  "The persistent root address as of the last checkpoint or assignment; 0 when none."
  (page-store/root (or *store* (error "No store mounted"))))

(defun (setf store-root) (address)
  "Choose the root: 0 or an address inside a segment. It becomes durable at the next STORE-CHECKPOINT!."
  (call-with-masked-mutex *store-lock*
    (lambda ()
      (unless (or (eql address 0) (store-containing address)) (error "Invalid store root"))
      (setf (page-store/root (or *store* (error "No store mounted"))) address))))

(defun store-generation ()
  "The number of checkpoints committed on this disk."
  (page-store/generation (or *store* *sls* (error "No store mounted"))))

(defun store-checkpoint! ()
  "Write every changed page and flush, then commit the root and a new generation with one sector write.
The anchor never points at pages not yet on disk, but pages written after the last checkpoint may
already be there: a crash keeps the old root and generation, not the old bytes. Returns the generation."
  (sync-store!)
  (unless *store* (return-from store-checkpoint! (store-generation)))
  (call-with-masked-mutex *store-lock*
    (lambda ()
      (let ((store (or *store* (error "No store mounted"))))
        (incf (page-store/generation store))
        (%store-write-header store +store-flag-open+)
        (page-store/generation store)))))

(defun store-segments ()
  "List (name address bytes) for each persistent segment, in allocation order."
  (mapcar (lambda (s) (list (copy-seq (store-segment/name s))
                            (store-segment/address s) (store-segment/size s)))
          (reverse (page-store/segments (or *store* (error "No store mounted"))))))

(defun segment-address (name &optional size)
  "Return NAME's persistent address. Supply a byte size (multiple of 4096) to create if absent."
  (check-type name string)
  (call-with-masked-mutex *store-lock*
    (lambda ()
      (let* ((store (or *store* (error "No store mounted"))) (old (store-find store name)))
        (cond (old
               (when (and size (not (eql size (store-segment/size old)))) (error "Segment size mismatch"))
               (store-segment/address old))
              ((null size) (error "No segment ~S" name))
              (t
               (let ((index (1+ (length (page-store/segments store))))
                     (address (page-store/next store)) (disk (page-store/device store)))
                 (when (>= index +store-sectors+) (error "Store directory full"))
                 (store-check-extent store address size)
                 (block-write disk index (store-record index address size name))
                 (block-flush disk)
                 (store-publish store name address size))))))))

(defun store-containing (address)
  "Find the segment containing ADDRESS; metadata and guard pages are never accessible."
  (and *store* (integerp address)
       (find-if (lambda (s) (let ((base (store-segment/address s)))
                              (and (<= base address) (< address (+ base (store-segment/size s))))))
                (page-store/segments *store*))))

(defconstant +sls-window+ #.(ash 1 djos-constants:+pml4-shift+)
  "Slot 1 gives automatic mounts stable coordinates independent of physical RAM.")

(defun store-sector (page)
  "Translate a page base of either pager to its first logical sector."
  (if (< page +store-start+)
      (+ #.(djos-constants:sls-page-lba djos-constants:+sls-base+)
         (ash (- (mod page +sls-window+) #.djos-constants:+sls-base+) -9))
      (ash (- page +store-start+) -9)))

(defconstant +sls-log-sector+ #.(/ djos-constants:+sls-superblock-bytes+ 512))
(defconstant +sls-log-limit+ 65536
  "Nine sectors per record in the first 288 MiB, below the lowest possible pageable interval.")

(defun sls-record-sector (index)
  "Translate a zero-based redo index to the record's metadata sector."
  (+ +sls-log-sector+ (* 9 index)))

(defun sls-anchor (disk generation count)
  "Build a clean or redo anchor. Generation zero is the formatter's original first sector."
  (let ((bytes (zero-octets 512)))
    (replace bytes (lfs-utf8 "DJOS-ORTHOGONAL-"))
    (put-u16 bytes #.(+ djos-constants:+sls-sb-hash+ 32) #.djos-constants:+sls-version-tag+)
    (put-u64 bytes #.djos-constants:+sls-sb-pages+ (ash (- (block-device/sectors disk) +sls-log-sector+) -3))
    (put-u64 bytes #.djos-constants:+sls-sb-gen+ generation)
    (when (plusp count)
      (put-u64 bytes #.djos-constants:+sls-sb-log+ +sls-log-sector+)
      (put-u64 bytes 120 count))
    (when (plusp generation)
      (replace bytes (sha256-octets bytes) :start1 #.djos-constants:+sls-sb-hash+))
    bytes))

(defun sls-valid-anchor (disk sector pending)
  "Return the generation and redo length only for an intact anchor in its proper slot."
  (let* ((bytes (block-read disk sector 1))
         (generation (u64 bytes #.djos-constants:+sls-sb-gen+))
         (count (u64 bytes 120)))
    (when (and (if pending (and (plusp generation) (<= count +sls-log-limit+)) (zerop count))
               (equalp bytes (sls-anchor disk generation count)))
      (values generation count))))

(defun %sls-stage (store page bytes)
  "Under the pager lock, stage a page without changing the last committed home copy."
  (when (page-store/committing store) (error "SLS commit interrupted; reboot for recovery"))
  (let* ((index (gethash page (page-store/staged store)))
         (record (zero-octets 4608)))
    (put-u64 record 0 (store-sector page))
    (put-u64 record 8 (1+ (page-store/generation store)))
    (put-u32 record 16 index)
    (replace record bytes :start1 512)
    (put-u32 record 20 (crc32 record))
    (block-write (page-store/device store) (sls-record-sector index) record)))

(defun sls-record (disk generation index)
  "Validate a redo record before interpreting its home LBA, even during recovery."
  (let* ((record (block-read disk (sls-record-sector index) 9))
         (sector (u64 record 0)) (crc (little-endian-u32 record 20)))
    (put-u32 record 20 0)
    (unless (and (= crc (crc32 record)) (= generation (u64 record 8))
                 (= index (little-endian-u32 record 16))
                 (zerop (mod sector 8))
                 (<= (store-sector #.djos-constants:+sls-page-start+) sector (- (block-device/sectors disk) 8)))
      (error "Damaged SLS redo record ~D" index))
    (values (subseq record 512) sector)))

(defun %sls-replay (disk generation count)
  "Only after a durable redo anchor: replay idempotently, then retire the log."
  (dotimes (index count)
    (multiple-value-bind (data sector) (sls-record disk generation index)
      (block-write disk sector data)))
  (block-flush disk)
  (let ((clean (sls-anchor disk generation 0)))
    (block-write disk 0 clean)
    (block-flush disk)
    ;; Do not leave a valid backup referring to a log the next epoch can reuse.
    (block-write disk 32 clean)
    (block-flush disk))
  generation)

(defun %sls-recover (disk)
  "Before publishing any mappings, finish a committed but interrupted replay."
  (when (= (u16 (block-read disk 0 1) #.(+ djos-constants:+sls-sb-hash+ 32)) #x3156)
    (error "This SLS disk has D144's layout (V1, 192 MiB banks), where D168's checkpoint banks ~
            overlap its pages; copy its data off and format a new disk"))
  (let ((clean (sls-valid-anchor disk 0 nil)))
    (multiple-value-bind (pending count) (sls-valid-anchor disk 32 t)
      (cond ((and pending (or (not clean) (> pending clean) (and (= pending clean) (plusp count))))
             (%sls-replay disk pending count))
            (clean clean)
            (t (error "Invalid or unsupported SLS anchors"))))))

(defun %sls-publish (store)
  "Under the pager lock after freezing dirty pages, publish a durable redo transaction."
  (let ((disk (page-store/device store)) (generation (1+ (page-store/generation store)))
        (count (hash-table-count (page-store/staged store))))
    (block-flush disk)
    (setf (page-store/committing store) t)
    (block-write disk 32 (sls-anchor disk generation count))
    (block-flush disk)
    (values generation count)))

(defun %sls-commit (store)
  "Under the pager lock, do not reuse redo storage until the clean anchor is durable."
  (when (page-store/committing store) (error "SLS commit interrupted; reboot for recovery"))
  (when (plusp (hash-table-count (page-store/staged store)))
    (multiple-value-bind (generation count) (%sls-publish store)
      (%sls-replay (page-store/device store) generation count)
      (clrhash (page-store/staged store))
      (setf (page-store/generation store) generation (page-store/committing store) nil))))

(defun %sls-window-start (start end gib)
  "Under the kernel lock, check slot zero before using the 4 KiB region walker.
Without START take only the contiguous vacant suffix above the last boot mapping."
  (let* ((root (kernel-pml4))
         (pdpt (entry-frame (%mem-ref32 root) (%mem-ref32 (+ root 4)))))
    (let next ((at (logandc2 (1- end) (1- gib))))
      (cond ((< at (or start gib)) (+ at gib))
            ((zerop (%word (+ pdpt (* 8 (ash at #.(- djos-constants:+pdpt-shift+))))))
             (next (- at gib)))
            ((or start (>= (+ at gib) end)) (error "SLS overlaps a boot mapping at ~X" at))
            (t (+ at gib))))))

(defun mount-sls (device &optional start end (limit 1024))
  "Reserve [START,END) of an arena disk. START must be GiB-aligned and at least +SLS-PAGE-START+.
Automatic mounts use the dedicated slot above the identity map. Explicit
intervals retain the original slot-zero addresses and overlap checks."
  (call-with-masked-mutex *store-lock*
    (lambda ()
      (let* ((disk (resolve-block-device device))
             (bytes (* 512 (block-device/sectors disk)))
             (gib #.(ash 1 djos-constants:+pdpt-shift+))
             (lowest #.djos-constants:+sls-page-start+)
             (end (or end (+ #.djos-constants:+sls-base+ (- bytes #.djos-constants:+sls-superblock-bytes+)))))
        (unless (and (not *sls*) (not (block-device/read-only disk))
                     (integerp limit) (<= 2 limit 65536)
                     (<= bytes #.djos-constants:+sls-total-bytes+)
                     (zerop (mod bytes +region-page+))
                     (or (null start) (and (integerp start) (zerop (mod start gib))))
                     (integerp end) (zerop (mod end +region-page+))
                     (<= lowest (or start lowest)) (< (or start lowest) end)
                     (<= end (+ #.djos-constants:+sls-base+ (- bytes #.djos-constants:+sls-superblock-bytes+))))
          (error "Invalid or unavailable SLS interval"))
        (let ((pager (make-page-store :device disk :ring (make-array limit :initial-element nil))))
          (if start
              (setq start (%with-kernel-lock (%sls-window-start start end gib)))
              (setq start (+ +sls-window+ lowest) end (+ +sls-window+ end)))
          (setf (page-store/generation pager) (%sls-recover disk))
          (%with-kernel-lock
            (setq *sls* pager)
            (%word-set (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :sls-start)) start)
            (%word-set (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :sls-end)) end))
          start)))))

(defun discover-sls ()
  "Attach one orthogonal disk on listener startup, never formatting or guessing between disks."
  (let ((disks (remove-if-not
                (lambda (disk)
                  (and (> (block-device/sectors disk) 32)
                       (some (lambda (sector)
                               (every (lambda (byte ch) (= byte (char-code ch)))
                                      (block-read disk sector 1) "DJOS-ORTHOGONAL-"))
                             '(0 32))))
                (block-devices))))
    (when (rest disks) (error "Multiple SLS disks; select one with MOUNT-SLS"))
    (when disks
      (let ((start (mount-sls (first disks))))
        (format t "~&DJOS: SLS: ~A, ~X to ~X (exclusive)~%" (block-device/name (first disks))
                start (interrupt-field #.(djos-constants:interrupt-offset :sls-end)))
        start))))

(defun %sls-leaf (page)
  "With the pager locked, install or check a nonresident leaf in the reserved interval."
  (%with-kernel-lock
    (let ((entry (%region-pte page t))
          (bits (logior #.djos-constants:+sls-tracked+ (ash (store-sector page) 12))))
      (unless entry (error "No page table for SLS"))
      (when (zerop (%word entry)) (%page-entry-set entry bits))
      (unless (= bits (%word entry)) (error "Unexpected SLS mapping"))
      (ash (%word entry) -12))))

(defun %store-drop-page (store page)
  "With the pager locked, retire a clean frame and restore its backing coordinate."
  (%region-unmap page 1)
  (when (eq store *sls*) (%sls-leaf page)))

(defun %store-write-page (store page)
  "With the store locked, freeze PAGE across CPUs before copying. Failed writes stay dirty."
  (when (eq :dirty (gethash page (page-store/pages store)))
    (%region-protect page 1 1)
    (let* ((bytes (zero-octets +region-page+)) (data (%octet-data bytes)))
      (let next ((i 0))
        (when (< i +region-page+)
          (%octet-set data i (%mem-ref8 (+ page i)))
          (next (1+ i))))
      (if (eq store *sls*) (%sls-stage store page bytes)
          (block-write (page-store/device store) (store-sector page) bytes))
      (setf (gethash page (page-store/pages store)) :clean))))

(defun %store-page-in (store page)
  "Under the store lock, retire the oldest resident and fill a hidden frame before exposing it."
  (let* ((ring (page-store/ring store)) (slot (page-store/cursor store))
         (old (svref ring slot)) (pages (page-store/pages store)))
    (when old
      (%store-write-page store old)
      (%store-drop-page store old)
      (remhash old pages)
      (setf (svref ring slot) nil))
    (let* ((sector (if (eq store *sls*) (%sls-leaf page) (store-sector page)))
           (index (gethash page (page-store/staged store)))
           (bytes (if index (sls-record (page-store/device store) (1+ (page-store/generation store)) index)
                      (block-read (page-store/device store) sector 8))) (done nil))
      (unless (= 1 (%region-map page 1 0 -1)) (error "No frame for store page"))
      (unwind-protect
           (progn
             (%octets-to-memory (%octet-data bytes) 0 (logandc2 (%region-query page) 4095) 1024)
             (%region-protect page 1 1)
             (setf (gethash page pages) :clean (svref ring slot) page
                   (page-store/cursor store) (mod (1+ slot) (length ring)))
             (setq done t))
        (unless done (%region-unmap page 1))))))

(defun %store-access (store address code)
  "Answer a validated fault while holding the pager mutex."
  (let ((page (logandc2 address 4095)) (pages (page-store/pages store)))
    (unless (gethash page pages) (%store-page-in store page))
    (when (logbitp 1 code)
      (when (eq store *sls*)
        (when (page-store/committing store) (error "SLS commit interrupted; reboot for recovery"))
        (let ((staged (page-store/staged store)))
          (unless (gethash page staged)
            (when (>= (hash-table-count staged) +sls-log-limit+)
              (error "SLS log full; checkpoint before writing another page"))
            (setf (gethash page staged) (hash-table-count staged)))))
      (setf (gethash page pages) :dirty)
      (%region-protect page 1 3))
    t))

(defun handle-sls-page-fault (address code)
  "Retry supervisor data accesses only within the verified vacant arena interval."
  (when (and *sls* (zerop (logand code #x1c))
             (<= (interrupt-field #.(djos-constants:interrupt-offset :sls-start)) address)
             (< address (interrupt-field #.(djos-constants:interrupt-offset :sls-end))))
    (call-with-masked-mutex *store-lock* (lambda () (%store-access *sls* address code)))))

(defun store-fault (address code)
  "Resolve a data access in the reserved window, retrying stale faults from other CPUs too."
  (unless (logbitp 4 code)
    (call-with-masked-mutex *store-lock*
      (lambda ()
        (when (store-containing address) (%store-access *store* address code))))))

(defun sync-store! (&key evict)
  "Write changed pages and flush even earlier evictions. EVICT also drops all resident frames."
  (call-with-masked-mutex *store-lock*
    (lambda ()
      (dolist (store (remove nil (list *store* *sls*)) (not (null (or *store* *sls*))))
        (let ((ring (page-store/ring store)))
          (map nil (lambda (page) (when page (%store-write-page store page))) ring)
          (if (eq store *sls*) (%sls-commit store) (block-flush (page-store/device store)))
          (when evict
            (map nil (lambda (page) (when page (%store-drop-page store page))) ring)
            (fill ring nil)
            (clrhash (page-store/pages store))))))))

(defun store-byte (address)
  "Read one byte at a persistent address."
  (unless (store-containing address) (error "Not a store address: ~S" address))
  (%mem-ref8 address))

(defun (setf store-byte) (value address)
  "Write one byte through the shared mapping."
  (check-type value (unsigned-byte 8))
  (unless (store-containing address) (error "Not a store address: ~S" address))
  (%mem-set8 address value)
  value)

(defun store-pointer (address)
  "Read an aligned persistent pointer (zero denotes null)."
  (unless (and (store-containing address) (zerop (mod address 8))) (error "Invalid pointer slot"))
  (%word address))

(defun (setf store-pointer) (value address)
  "Store zero or an interior address of any live segment, never a Lisp heap reference."
  (unless (and (store-containing address) (zerop (mod address 8))
               (or (eql value 0) (store-containing value)))
    (error "Invalid persistent pointer or slot"))
  (%word-set address value))

(defun store-shutdown! ()
  "Checkpoint and mark the store closed cleanly. Called by the listener's end; the store stays mounted."
  (cond (*store*
         (store-checkpoint!)
         (call-with-masked-mutex *store-lock*
           (lambda () (%store-write-header *store* 0)))
         t)
        (*sls* (sync-store!))))

(defun listener-word-index (base address)
  "Index of a saved stack word after the thread's TLS cells."
  (+ #.djos-constants:+tls-slots+ (ash (- address base) -3)))

(defun capture-listener (base)
  "Capture the caller's frames up to the listener, not the boot loader or checkpoint machinery.
Keep descriptors in a scanned vector. Record code addresses by unit and offset, and explicitly
identify stack links so ordinary fixnums equal to a stack address are not rebased. Unboxed double-floats (D217), which
are no descriptors, are recorded by their halves. References to closures and value cells in frames (D235) are stack links
too, and such a closure's entry is a code address."
  (let* ((high (car *listener-frame*)) (thread (%thread-block-address))
         (bindings (%word (+ thread #.(djos-constants:thread-offset :binding-sp))))
         (exits (%word (+ thread #.(djos-constants:thread-offset :catch-block))))
         (words (make-array (listener-word-index base high) :initial-element nil))
         (units (image-units)) (links nil) (returns nil) (doubles nil))
    (dotimes (i #.djos-constants:+tls-slots+)
      (setf (svref words i) (%stack-object (+ thread #.djos-constants:+tls-start+ (* 8 i)))))
    (flet ((link (slot)
             (let ((address (%word slot)) (index (listener-word-index base slot)))
               (when (plusp address)
                 (unless (<= base address high) (error "Checkpoint crosses the listener boundary"))
                 (push (cons index (- high address)) links)
                 (setf (svref words index) t))
               address))
           (code (slot)
             (let* ((pc (%word slot)) (index (listener-word-index base slot))
                    (unit (position-if (lambda (u) (and (<= (first u) pc) (< pc (+ (first u) (second u))))) units)))
               (unless unit (error "Checkpoint outside linked Lisp code at ~X" pc))
               (push (list index unit (- pc (first (nth unit units)))) returns)
               (setf (svref words index) t))))
      (let next ((at base))
        (unless (= at high)
          (code (+ at 8))
          (let ((parent (link at)))
            (unless (> parent at) (error "Invalid listener frame chain"))
            (next parent))))
      (let next ((at bindings))
        (when (plusp at)
          (unless (<= base at (- high 24)) (error "Binding crosses the listener boundary"))
          (next (link (+ at 16)))))
      (let next ((at exits))
        (when (plusp at)
          (unless (<= base at (- high 48)) (error "Exit crosses the listener boundary"))
          (link (+ at 16))
          (link (+ at 24))
          (code (+ at 32))
          (next (link at))))
      ;; Never expose an untagged return PC as a Lisp object during snapshot GC.
      (dotimes (i (ash (- high base) -3))
        (let* ((index (+ #.djos-constants:+tls-slots+ i)) (address (+ base (* 8 i)))
               (lower (%mem-ref32 address)) (upper (%mem-ref32 (+ address 4))))
          (cond ((svref words index))
                ;; no reference has these high bits, nor any other immediate object but a single-float
                ((and (oddp lower) (>= upper #x10000) (/= lower #.(djos-constants:widetag :single-float)))
                 (push (list index upper lower) doubles)
                 (setf (svref words index) t))
                ((and (member (logand lower 15) '(#.djos-constants:+list-lowtag+ #.djos-constants:+fun-lowtag+))
                      (< base (%word address) high))
                 (push (cons index (- high (%word address))) links)
                 (setf (svref words index) t)
                 (when (= (logand lower 15) #.djos-constants:+fun-lowtag+)
                   (code (+ (%word address) #.(- 16 djos-constants:+fun-lowtag+)))))
                (t (setf (svref words index) (%stack-object address)))))))
    (list words links returns doubles (when (plusp bindings) (- high bindings))
          (when (plusp exits) (- high exits)))))

(defun resume-listener ()
  "Called only at the new listener boundary after genesis relocated the heap and linked the code."
  (destructuring-bind (words links returns doubles binding-distance exit-distance) *listener-continuation*
    (let* ((high (car *listener-frame*)) (units (image-units))
           (low (- high (* 8 (- (length words) #.djos-constants:+tls-slots+)))))
      (unless (and *sls* (< low high)
                   (> low (%word (+ (%thread-block-address) #.(djos-constants:thread-offset :stack-limit)))))
        (error "Cannot restore the saved listener stack"))
      (dolist (link links)
        (%lap ((:rax words) (:rcx (car link) :raw) (:rdx (- high (cdr link)) :raw)) nil
          (shl :rcx 3)
          (mov (@ (+ :rax :rcx 1)) :rdx)))
      (dolist (place returns)
        (destructuring-bind (index unit offset) place
          (let ((entry (nth unit units)))
            (unless (and entry (< offset (second entry))) (error "Missing checkpoint code"))
            (%lap ((:rax words) (:rcx index :raw) (:rdx (+ (first entry) offset) :raw)) nil
              (shl :rcx 3)
              (mov (@ (+ :rax :rcx 1)) :rdx)))))
      (dolist (double doubles)
        (destructuring-bind (index high low) double
          (%lap ((:rax words) (:rcx index :raw) (:rdx high :raw) (:r8 low :raw)) nil
            (shl :rcx 3)
            (mov (@ (+ :rax :rcx 1)) :r8d)
            (mov (@ (+ :rax :rcx 5)) :edx))))
      (setq *listener-continuation* nil)
      (%resume-listener words high (if binding-distance (- high binding-distance) 0)
                        (if exit-distance (- high exit-distance) 0)))))

(defun %extend-image-crc (crc chunk count)
  "Extend the finalized CRC over COUNT bytes at the leased DMA address CHUNK. The reflected
CRC mixes its initial state into the first little-endian word by XOR, so we can reuse
the fast kernel routine with its fixed seed. Handle a short final tail bytewise."
  (if (>= count 4)
      (let ((word (%mem-ref32 chunk)))
        (unwind-protect
             (progn (%mem-set32 chunk (logxor word crc)) (%kernel-crc32 chunk count))
          (%mem-set32 chunk word)))
      (let ((table (crc-table)))
        (let next ((i 0) (c (logxor crc #xFFFFFFFF)))
          (if (= i count) (logxor c #xFFFFFFFF)
              (next (1+ i) (logxor (svref table (logand (logxor c (%mem-ref8 (+ chunk i))) 255)) (ash c -8))))))))

(defun %pack-checkpoint (source destination count table)
  "Encode a DMA chunk of at most 65536 bytes. DESTINATION must have room for
COUNT + ceiling(COUNT/128) bytes disjoint from SOURCE. TABLE is 16384 scratch u32 offsets;
even stale candidates must match four bytes inside the current chunk."
  (%lap ((:rsi source :raw) (:rdi destination :raw) (:r9 count :raw) (:r10 table))
      (:rax :raw)
    (mov :r8 :rsi)
    (add :r9 :rsi)
    (add :r10 #.(- 16 djos-constants:+other-lowtag+))
    (mov :r11 :rdi)
    (xor :ecx :ecx)                  ; open literal run header, or zero
    (:label :next)
    (cmp :rsi :r9)
    (jae :done)
    (lea :rax (@ (+ :rsi 4)))
    (cmp :rax :r9)
    (ja :literal)
    (mov :eax (@ :rsi))
    (mov :ebx #x9E3779B1)
    (imul :eax :ebx)
    (shr :eax 18)
    (shl :eax 2)
    (add :rax :r10)
    (mov :edx (@ :rax))
    (mov :rbx :rsi)
    (sub :rbx :r8)
    (mov (@ :rax) :ebx)
    (cmp :edx :ebx)
    (jae :literal)
    (add :rdx :r8)
    (mov :eax (@ :rdx))
    (cmp :eax (@ :rsi))
    (jne :literal)
    (mov :rax :rsi)
    (sub :rax :rdx)
    (mov (@ (+ :rdi 1)) :al)
    (shr :eax 8)
    (mov (@ (+ :rdi 2)) :al)
    (mov :ecx 4)
    (:label :extend)
    (lea :rax (@ (+ :rsi :rcx)))
    (cmp :rax :r9)
    (jae :match)
    (mov :bl (@ (+ :rdx :rcx)))
    (cmp :bl (@ :rax))
    (jne :match)
    (inc :ecx)
    (cmp :ecx 131)
    (jb :extend)
    (:label :match)
    (add :rsi :rcx)
    (add :ecx 124)                   ; high bit plus length minus four
    (mov (@ :rdi) :cl)
    (add :rdi 3)
    (xor :ecx :ecx)
    (jmp :next)
    (:label :literal)
    (test :rcx :rcx)
    (jne :append)
    (mov :rcx :rdi)
    (inc :rdi)
    (:label :append)
    (mov :al (@ :rsi))
    (inc :rsi)
    (mov (@ :rdi) :al)
    (mov :rax :rdi)
    (sub :rax :rcx)
    (dec :eax)
    (mov (@ :rcx) :al)
    (inc :rdi)
    (cmp :eax 127)
    (jb :next)
    (xor :ecx :ecx)
    (jmp :next)
    (:label :done)
    (mov :rax :rdi)
    (sub :rax :r11)))

(defun write-listener-checkpoint! (disk length producer)
  "Stream an LZ image to the inactive bank, flush, and switch the UEFI resume descriptor."
  (let* ((sector #.djos-constants:+sls-resume-sector+)
         (old (block-read disk sector 1)) (record (zero-octets 512))
         (bank (if (and (= (u64 old 0) #.djos-constants:+sls-resume-magic+)
                        (zerop (little-endian-u32 old 8))) 1 0))
         (lba (+ #.djos-constants:+sls-image-lba+ (* bank #.djos-constants:+sls-image-sectors+)))
         (limit #.(* 512 djos-constants:+sls-image-sectors+))
         (table (%make-octets 65536))
         (written 0) (stored 0) (crc 0))
    (when (> length #.djos-constants:+sls-image-limit+)
      (error "Listener image of ~D bytes exceeds the EFI staging limit of ~D bytes"
             length #.djos-constants:+sls-image-limit+))
    (put-u64 record 0 #.djos-constants:+sls-resume-magic+)
    (put-u32 record 8 bank)
    (put-u64 record #.djos-constants:+sls-expanded-length-offset+ length)
    (call-with-block-output disk
      (lambda (buffer capacity consume)
        ;; Keep the whole match history intact. Reserve another sector each for
        ;; pending output and literal headers (a match saves at least one byte).
        (let ((size (min 65536 (* 512 (floor (- capacity 1024) 1024)))))
          (unless (plusp size) (error "Checkpoint buffer too small"))
          (funcall producer (+ buffer (- capacity size)) size consume)))
      (lambda (chunk count)
        (unless (and (plusp count) (<= (+ written count) length)
                     (or (zerop (mod count 512)) (= (+ written count) length)))
          (error "Invalid checkpoint chunk"))
        (setq crc (%extend-image-crc crc chunk count))
        (incf written count)
        (let* ((base (block-device/buffer disk))
               (pending (mod stored 512))
               (n (%pack-checkpoint chunk (+ base pending) count table))
               (used (+ pending n))
               (flush (if (= written length) (round-up used 512) (- used (mod used 512)))))
          (incf stored n)
          (when (> stored limit)
            (error "Listener image of ~D bytes still exceeds ~D bytes after packing" length limit))
          (when (> flush used) (%mem-zero (+ base used) (- flush used)))
          (when (plusp flush)
            (incf lba (%block-write-buffer! disk lba 0 flush))
            (when (< flush used)
              (%lap ((:rdi base :raw) (:rsi (+ base flush) :raw) (:rcx (- used flush) :raw))
                  nil (rep (movs :byte))))))))
    (unless (and (= written length) (plusp stored)) (error "Incomplete checkpoint"))
    (put-u32 record 16 crc)
    (put-u64 record #.djos-constants:+sls-packed-length-offset+ stored)
    (put-u32 record #.djos-constants:+sls-codec-offset+ #.djos-constants:+sls-lz-codec+)
    (put-u32 record 508 (crc32 record 0 508))
    (block-flush disk)
    (block-write disk sector record)
    (block-flush disk)))

(defun checkpoint-banks (&optional (device (page-store/device (or *sls* (error "No arena disk")))))
  "Describe DEVICE's checkpoint banks (D168) as a plist: :BANK-BYTES, the first sectors :BANK-A-LBA
and :BANK-B-LBA, :FIRST-PAGE-LBA (the lowest sector a mapped page can use), and the published
checkpoint's :ACTIVE bank (0 or 1), :EXPANDED and :STORED byte counts, or :ACTIVE NIL when none."
  (let* ((record (block-read device #.djos-constants:+sls-resume-sector+ 1))
         (valid (and (= (u64 record 0) #.djos-constants:+sls-resume-magic+)
                     (= (little-endian-u32 record 508) (crc32 record 0 508)))))
    (list :bank-bytes #.djos-constants:+sls-bank-bytes+
          :bank-a-lba #.djos-constants:+sls-image-lba+
          :bank-b-lba #.(+ djos-constants:+sls-image-lba+ djos-constants:+sls-image-sectors+)
          :first-page-lba (store-sector #.djos-constants:+sls-page-start+)
          :active (and valid (little-endian-u32 record 8))
          :expanded (and valid (u64 record #.djos-constants:+sls-expanded-length-offset+))
          :stored (and valid (u64 record #.djos-constants:+sls-packed-length-offset+)))))

(defun save-listener-checkpoint! ()
  "Capture the caller's continuation. Return NIL after publication and T on the restored stack."
  (unless (and *sls* *listener-frame* (= (cdr *listener-frame*) (%thread-block-address))
               (< (%frame-pointer) (car *listener-frame*)))
    (error "CHECKPOINT! requires a listener evaluation and an arena disk"))
  (dolist (hook *save-hooks*) (funcall hook))
  (setq *listener-continuation* (capture-listener (%frame-pointer)))
  (unwind-protect
       (progn
         (%static-set #.(djos-constants:static-root :image-start) (lambda () (%image-start #'listener)))
         (write-image (lambda (size producer)
                        (write-listener-checkpoint! (page-store/device *sls*) size producer))))
    (setq *listener-continuation* nil))
  nil)

(defun checkpoint! ()
  "Save this listener evaluation to its SLS disk. Return NIL now and T upon cold resumption."
  (when (save-listener-checkpoint!)
    (%mem-set64 #.(djos-constants:boot-stamp-address :restore-stack) (read-tsc))
    (bootstrap-write-string "DJOS: checkpoint restored")
    (bootstrap-write-char #\Newline)
    t))

(defun discard-checkpoint! ()
  "Disable cold listener resumption on this disk, without deleting committed arena pages."
  (let ((disk (page-store/device (or *sls* (error "No arena disk")))))
    (block-write disk #.djos-constants:+sls-resume-sector+ (zero-octets 512))
    (block-flush disk)))

(defvar *checkpoint-lock* (make-mutex :name "system checkpoint")
  "Held while a checkpoint of the system is written.")

(defun checkpoint-system ()
  "Run cooperative save hooks before requesting a VM snapshot or committing dirty pages.
Return :REQUESTED for a host request, :FLUSHED for durable storage, or NIL without a store."
  (call-with-masked-mutex *checkpoint-lock*
    (lambda ()
      (detect-hypervisor)
      (dolist (hook *save-hooks*)
        (unless (eq hook 'sync-store!) (funcall hook)))
      (finish-output)
      (cond ((hypervisor-request-checkpoint) :requested)
            ((sync-store!) :flushed)))))

(push 'sync-store! *save-hooks*)
(import '(mount-store mount-sls initialize-store! segment-address store-segments store-byte store-pointer sync-store!
          store-root store-generation store-checkpoint! store-shutdown! checkpoint! discard-checkpoint! checkpoint-system
          checkpoint-banks)
        "COMMON-LISP-USER")
