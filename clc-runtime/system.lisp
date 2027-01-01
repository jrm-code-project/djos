;;; -*- mode: lisp; -*-
;;; The system around the compiler on the target (D42): the boot information block and the initrd
;;; the UEFI stage reads from the boot volume, the run-time linker for compiled units (native FASLs),
;;; and the warm load of the modules the initrd carries.
;;;
;;; A native FASL is a bundle of FASL.md 11 frames ("LFB1", member length, index, CRC-32 of the
;;; member), each member the one-section COFF object of a CLC unit.  FASLOAD copies each member's
;;; code into the kernel's DMA pool, applies its REL32 relocations (its own labels, and the runtime's
;;; routines and kernel exports, looked up by name once per name) and calls the unit's entry, which
;;; builds the unit's constants and runs its toplevel forms.

(in-package "DJOS-SYSTEM")

;;; ---- raw memory

(defun %memory-string (address count)
  "Copy COUNT bytes starting at ADDRESS into a fresh string, using each byte as a character code."
  (let ((s (make-string count)))
    (dotimes (i count s) (setf (schar s i) (code-char (%mem-ref8 (+ address i)))))))

(defun %memory-bytes (address count)
  "Return an octet array containing a copy of COUNT bytes at ADDRESS."
  (let ((v (make-array count :element-type '(unsigned-byte 8))))
    (%lap ((:rsi address :raw) (:rdi (%octet-data v)) (:rcx count :raw)) nil
      (add :rdi #.(- 16 djos-constants:+other-lowtag+))
      (rep (movs :byte)))
    v))

;;; ---- CRC-32 (reflected, polynomial #xEDB88320: the frames' check, FASL.md 11)

(defvar *crc-table* nil
  "Lazily built lookup table for the byte-at-a-time CRC-32 fallback.")

(defun crc-table ()
  "Return the cached 256-entry CRC-32 table, computing it with the reflected polynomial
#xEDB88320 on first use."
  (or *crc-table*
      (let ((table (make-array 256)))
        (dotimes (n 256)
          (let ((c n))
            (dotimes (k 8) (setq c (if (logtest c 1) (logxor #xEDB88320 (ash c -1)) (ash c -1))))
            (setf (svref table n) c)))
        (setq *crc-table* table))))

(defun call-with-runlight (state function)
  "Calls FUNCTION with the running thread's runlight showing STATE (0 user, 2 I/O; D83), then
restores the thread's state.  Drivers call it around a request."
  (let ((old (%runlight state)))
    (unwind-protect (funcall function) (%runlight old))))

(defun %memory-crc32 (address count)
  "The CRC-32 of COUNT bytes of memory at ADDRESS, read in place (the kernel's routine)."
  (%kernel-crc32 address count))

(defun crc32 (bytes &optional (start 0) (end (length bytes)))
  "The CRC-32 of BYTES from START below END.  For an (UNSIGNED-BYTE 8) array that is not displaced, the
kernel's routine over its data, the octet vector, in place (natively, much faster than this loop,
which serves other vectors)."
  (unless (<= 0 start end (length bytes))
    (error "The bounds ~S and ~S are not within a vector of length ~D." start end (length bytes)))
  (let ((data (and (array-header? bytes) (null (array-header/displaced-to bytes)) (array-header/data bytes))))
    (if (and data (octets? data))
        (%octets-crc32 data start end)
        (let ((table (crc-table)) (c #xFFFFFFFF))
          (do ((i start (+ i 1))) ((>= i end))
            (setq c (logxor (svref table (logand (logxor c (aref bytes i)) 255)) (ash c -8))))
          (logxor c #xFFFFFFFF)))))

;;; ---- the boot information block: +0 magic "DJOSBOOT", +8 version, +16 base and +24 length of the
;;; bundle staged from the boot volume, +32 its CRC-32, +40 flags (bit 0: present)

(defun boot-info-valid? ()
  "Test whether the kernel's boot information block starts with the eight-byte DJOSBOOT
signature."
  (string= (%memory-string (boot-info-address) 8) "DJOSBOOT"))

(defun staged-bundle ()
  "The address and length of the bundle the UEFI stage read from the boot volume, or NIL."
  (let ((info (boot-info-address)))
    (and (boot-info-valid?)
         (logtest (%word (+ info 40)) 1)
         (plusp (%word (+ info 24)))
         (values (%word (+ info 16)) (%word (+ info 24))))))

(defun cold-boot ()
  "Reports the state the cold boot left (the boot information block and what it staged); T when the
block is valid.  The cold boot itself (UEFI stage, kernel, the runtime's cold load) has run by the
time any Lisp code does."
  (cond ((not (boot-info-valid?))
         (format t "~&DJOS: cold boot: no boot information block~%")
         nil)
        (t (multiple-value-bind (address length) (staged-bundle)
             (if address
                 (format t "~&DJOS: cold boot complete; initrd of ~D bytes staged at #x~X~%" length address)
                 (format t "~&DJOS: cold boot complete; nothing staged~%")))
           t)))

;;; ---- the initrd: "DJOSINRD", u32 version 1, u32 file count, then per file u32 name length,
;;; u32 data length, the name, the data, and zeros to a multiple of 8 bytes

(defun initrd-files ()
  "The files of the initrd: a list of (name address length).  The boot of an image stages none (D238); it is read from
the boot volume then."
  (multiple-value-bind (base length) (staged-bundle)
    (if base
        (unless (= (%memory-crc32 base length) (%mem-ref32 (+ (boot-info-address) 32)))
          (error "The initrd fails its CRC-32."))
        (multiple-value-setq (base length) (and (fboundp 'volume-bundle) (funcall 'volume-bundle))))
    (unless base (error "No initrd was staged from the boot volume, and no mounted volume holds one."))
    (unless (string= (%memory-string base 8) "DJOSINRD") (error "The staged bundle is not an initrd."))
    (let ((count (%mem-ref32 (+ base 12))) (p (+ base 16)) (files '()))
      (dotimes (i count (nreverse files))
        (let* ((name-length (%mem-ref32 p)) (data-length (%mem-ref32 (+ p 4)))
               (name (%memory-string (+ p 8) name-length))
               (data (+ p 8 name-length)))
          (when (> (+ data data-length) (+ base length)) (error "The initrd is truncated."))
          (push (list name data data-length) files)
          (setq p (+ base (round-up (- (+ data data-length) base) 8))))))))

(defun run-initrd-script (name)
  "Reads and evaluates, form by form in COMMON-LISP-USER, the initrd file NAME (the boot script)."
  (let ((file (find name (initrd-files) :key #'first :test #'string=)))
    (unless file (error "The initrd holds no ~A." name))
    (with-input-from-string (in (%memory-string (second file) (third file)))
      (let ((*package* (find-package "COMMON-LISP-USER")) (eof (list nil)))
        (do ((form (read in nil eof) (read in nil eof))) ((eq form eof) t)
          (eval form))))))

(defun binary-file-name? (name)
  "Recognize a final .fasl extension in NAME without regard to case."
  (let ((dot (position #\. name :from-end t)))
    (and dot (string-equal (subseq name (+ dot 1)) "fasl"))))

(defun file-bytes (filespec)
  "Return the stored contents of FILESPEC, signalling FILE-ERROR if the file is absent."
  (let ((entry (file-entry filespec)))
    (unless entry (error 'file-error :pathname filespec))
    (car entry)))

(defun write-file-bytes (filespec bytes)
  "Store BYTES under FILESPEC's file key and return the pathname parsed from that key."
  (store-file (file-key filespec) bytes)
  (parse-namestring (file-key filespec)))

(defun install-initrd-binaries (names)
  "Copy the named initrd files to the memory volume as octets, without loading any later FASLs."
  (let ((files (initrd-files)))
    (dolist (name names)
      (destructuring-bind (key address length)
          (or (assoc name files :test #'string=) (error "Missing initrd file ~A" name))
        (write-file-bytes key (%memory-bytes address length))))))

(defvar *genesis-modules* 0
  "In a genesis boot (genesis.lisp), the address of the DMA table of the modules genesis loaded: word
0 the count, then the data address of each; otherwise 0.")

(defun genesis-loaded? (address)
  "True when genesis loaded the initrd file whose data is at ADDRESS."
  (let ((table *genesis-modules*))
    (and (plusp table)
         (dotimes (i (%mem-ref32 table) nil)
           (when (= (%word (+ table (* 8 (+ i 1)))) address) (return t))))))

(defun load-warm-modules (&key (verbose t))
  "The warm load (COLD.md 6.8): installs the initrd's files on the volume in memory (a .fasl file as
bytes, others as text), then FASLOADs each .fasl file, in order.  The .fasl files genesis loaded
(genesis.lisp) are neither installed nor loaded again.  Returns the namestrings of the modules it
loaded."
  (let ((modules '()))
    (dolist (file (initrd-files))
      (destructuring-bind (name address length) file
        ;; a module genesis loaded is not installed again: its code is in place already
        (unless (and (binary-file-name? name) (genesis-loaded? address))
          (setf (gethash (file-key name) *files*)
                (cons (if (binary-file-name? name) (%memory-bytes address length) (%memory-string address length))
                      (setq *file-clock* (+ *file-clock* 1))))
          (when verbose (format t "~&DJOS: initrd: ~A, ~D bytes~%" name length))
          (when (binary-file-name? name) (push name modules)))))
    (dolist (module (reverse modules))
      (fasload module :verbose verbose))
    (reverse modules)))

;;; ---- the run-time linker

(defun signed32 (n)
  "Interpret the unsigned 32-bit word N as a signed two's-complement integer."
  (if (>= n #x80000000) (- n #x100000000) n))

(defun coff-symbol-name (bytes symbol strings)
  "Decode the COFF name at SYMBOL in BYTES, either inline in eight bytes or via an offset from
the string table at STRINGS."
  (if (= (little-endian-u32 bytes symbol) 0)
      (let ((start (+ strings (little-endian-u32 bytes (+ symbol 4)))))
        (multiple-value-bind (name terminated?)
            (if (< start (length bytes)) (zero-terminated-string bytes start) (values nil nil))
          (unless terminated? (error "FASL: invalid symbol name"))
          name))
      (values (zero-terminated-string bytes symbol (+ symbol 8)))))

(defun kernel-resolve (name)
  "Search the boot directory directly so even the first failed import consumes no DMA page."
  (let ((n (length name)))
    (let next ((entry (%word #.(djos-constants:static-address :boot-symbols))))
      (let ((size (%mem-ref32 entry)))
        (cond ((zerop size) 0)
              ((and (< (+ 8 n) size) (zerop (%mem-ref8 (+ entry 8 n)))
                    (%genesis-bytes= (+ entry 8) name))
               (+ (%word #.(djos-constants:static-address :export-thunks)) (%mem-ref32 (+ entry 4))))
              (t (next (+ entry size))))))))

(defvar *link-lock* nil "Installed by threads.lisp before asynchronous loads are possible.")

(defun link-unit (bytes start &optional (length (- (length bytes) start)))
  "Serialize unit publication, but not the unit's user toplevel forms."
  (if *link-lock*
      (call-with-masked-mutex *link-lock* (lambda () (%link-unit bytes start length)))
      (%link-unit bytes start length)))

(defun %copy-unit-bytes (bytes start count address)
  "Copy a validated slice to COUNT writable bytes at non-heap ADDRESS.
Displaced and general vectors retain the element-by-element path."
  (let ((data (%octet-data bytes)))
    (if data
        (%lap ((:rsi data) (:rdx start :raw) (:rdi address :raw) (:rcx count :raw))
            nil
          (add :rsi #.(- 16 djos-constants:+other-lowtag+))
          (add :rsi :rdx)
          (rep (movs :byte)))
        (dotimes (i count) (%mem-set8 (+ address i) (aref bytes (+ start i)))))))

(defun %unit-code-address (size)
  "Under the kernel lock, predict CODE-ALLOCATE's execution address including its 16-byte trailer."
  (let* ((block (console-block))
         (next (%word (+ block #.(djos-constants:console-offset :code-next))))
         (top (if (zerop next)
                  (logand (%word (+ block #.(djos-constants:console-offset :dma-limit)))
                          #.(- djos-constants:+large-page-bytes+))
                  next)))
    (+ #.djos-constants:+immobile-space-start+ (logand (- top size 16) -16))))

(defun %publish-unit (code text bytes)
  "With the linker mutex held, commit a fully relocated unit. Retry if another code
allocator moved the address. No allocator can intervene between the capacity check
and publication. TEXT and BYTES must be private, contiguous octet vectors."
  (%with-kernel-lock
    (let* ((size (length text)) (length (length bytes))
           (block (console-block))
           (next (%word (+ block #.(djos-constants:console-offset :dma-next))))
           (limit (min (%word (+ block #.(djos-constants:console-offset :dma-limit)))
                       (logand (- code #.djos-constants:+immobile-space-start+)
                               #.(- djos-constants:+large-page-bytes+))))
           (growth (unit-table-growth (%static-ref #.(djos-constants:static-root :unit-table)))))
      (when (= code (%unit-code-address size))
        (flet ((pages (n) (logand (+ n #.djos-constants:+hw-page-mask+) #.(- djos-constants:+hw-page-bytes+))))
          (unless (and (plusp next) (<= (+ next (pages length) (pages growth)) limit))
            (error "The DMA pool has no room for the linked unit.")))
        (let* ((address (%code-allocate (+ size 16)))
               (object (%dma-allocate length)))
          (%copy-unit-bytes text 0 size (+ address #.djos-constants:+code-alias-base+))
          (%copy-unit-bytes bytes 0 length object)
          (genesis-record-unit address size object length))))))

(defun %link-unit (bytes start length)
  "Links the COFF object of a CLC unit at START in BYTES, LENGTH bytes long: its code goes to the DMA
pool's code memory (written through its alias, D108); returns the address of its entry (its first
external .text symbol).  The unit is recorded in
the unit table (genesis.lisp) with a copy of the object in the DMA pool, so that an image can link
its code again (D65). Requires exclusive access to the linker."
  (unless (<= 0 start (+ start 60) (+ start length) (length bytes))
    (error "FASL: truncated header"))
  (setq bytes (octet-subseq bytes start (+ start length)))
  (unless (= (u16 bytes 0) #x8664) (error "FASL member is not an x86-64 COFF object."))
  (unless (= (u16 bytes 2) 1) (error "FASL member has more than one section."))
  (let* ((symbols (little-endian-u32 bytes 8))
         (symbol-count (little-endian-u32 bytes 12))
         (strings (+ symbols (* 18 symbol-count)))
         (section 20)
         (size (little-endian-u32 bytes (+ section 16)))
         (raw (little-endian-u32 bytes (+ section 20)))
         (relocations (little-endian-u32 bytes (+ section 24)))
         (relocation-count (u16 bytes (+ section 32)))
         (resolved nil) (entry nil))
    (unless (and (<= (+ raw size) length)
                 (<= (+ relocations (* 10 relocation-count)) length)
                 (<= strings length))
      (error "FASL: truncated code or symbol table"))
    ;; The code and DMA pools are bump allocators. Reject bad members
    ;; before reserving either range, including imports used only once.
    (dotimes (k symbol-count)
      (let ((symbol (+ symbols (* 18 k))))
        (when (and (= (u16 bytes (+ symbol 12)) 1) (= (aref bytes (+ symbol 16)) 2))
          (setq entry (little-endian-u32 bytes (+ symbol 8)))
          (return))))
    (unless entry (error "FASL member defines no external symbol."))
    (unless (< entry size) (error "FASL: entry outside code"))
    (setq resolved (make-array symbol-count :initial-element nil))
    (dotimes (k relocation-count)
      (let* ((r (+ relocations (* 10 k)))
             (index (little-endian-u32 bytes (+ r 4)))
             (symbol (+ symbols (* 18 index))))
        (unless (= (u16 bytes (+ r 8)) 4) (error "FASL: unsupported relocation type ~D" (u16 bytes (+ r 8))))
        (unless (and (< index symbol-count) (<= (+ 4 (little-endian-u32 bytes r)) size))
          (error "FASL: invalid relocation"))
        (when (and (null (svref resolved index)) (zerop (u16 bytes (+ symbol 12))))
          (let* ((name (coff-symbol-name bytes symbol strings))
                 (address (kernel-resolve name)))
            (when (zerop address) (error "FASL: unresolved symbol ~A" name))
            (setf (svref resolved index) address)))))
    (let retry ()
      (let ((code (%with-kernel-lock (%unit-code-address size)))
            (text (octet-subseq bytes raw (+ raw size))))
        (dotimes (k relocation-count)
          (let* ((r (+ relocations (* 10 k)))
                 (offset (little-endian-u32 bytes r))
                 (index (little-endian-u32 bytes (+ r 4)))
                 (target (or (svref resolved index)
                             (+ code (little-endian-u32 bytes (+ symbols (* 18 index) 8)))))
                 (value (+ (signed32 (little-endian-u32 text offset)) (- target (+ code offset 4)))))
            (unless (<= (- (ash 1 31)) value (- (ash 1 31) 1)) (error "FASL: relocation out of range"))
            (put-u32 text offset value)))
        (if (%publish-unit code text bytes) (+ code entry) (retry))))))

(defun fasl-frames (bytes)
  "The (start . length) of each member of the bundle BYTES, checked."
  (let ((i 0) (n (length bytes)) (index 0) (frames '()))
    (do () ((>= i n) (nreverse frames))
      (unless (and (<= (+ i #.djos-constants:+lfb-header-bytes+) n) (= (little-endian-u32 bytes i) #.djos-constants:+lfb-magic+))
        (error "FASL: bad frame at ~D" i))
      (let ((length (little-endian-u32 bytes (+ i #.djos-constants:+lfb-length+))))
        (unless (<= (+ i #.djos-constants:+lfb-header-bytes+ length) n) (error "FASL: truncated member ~D" index))
        (unless (= (little-endian-u32 bytes (+ i #.djos-constants:+lfb-index+)) index) (error "FASL: member ~D out of order" index))
        (unless (= (crc32 bytes (+ i #.djos-constants:+lfb-header-bytes+) (+ i #.djos-constants:+lfb-header-bytes+ length))
                   (little-endian-u32 bytes (+ i #.djos-constants:+lfb-crc+)))
          (error "FASL: member ~D fails its CRC-32" index))
        (push (cons (+ i #.djos-constants:+lfb-header-bytes+) length) frames)
        (setq i (+ i #.djos-constants:+lfb-header-bytes+ length) index (+ index 1))))))

(defun fasl-bundle-bytes (members)
  "The bundle (FASL.md 11) of the MEMBERS, byte vectors."
  (let* ((total (fold-left (lambda (size m) (+ size #.djos-constants:+lfb-header-bytes+ (length m)))
                           0 members))
         (out (make-array total :element-type '(unsigned-byte 8))))
    (let emit ((remaining members) (index 0) (offset 0))
      (if (endp remaining)
          out
          (let ((m (first remaining)) (start (+ offset #.djos-constants:+lfb-header-bytes+)))
            (put-u32 out offset #.djos-constants:+lfb-magic+)
            (put-u32 out (+ offset 4) (length m))
            (put-u32 out (+ offset 8) index)
            (put-u32 out (+ offset 12) (crc32 m))
            (replace out m :start1 start)
            (emit (rest remaining) (1+ index) (+ start (length m))))))))

(defun fasload (filespec &key (verbose t))
  "Link each member of native FASL FILESPEC and run its toplevel forms. Return T."
  (let ((bytes (file-bytes filespec)))
    (when (stringp bytes) (error "~A is not a native FASL." filespec))
    (fasload-octets bytes)
    (when verbose (format t "~&DJOS: fasloaded ~A, ~D bytes~%" filespec (length bytes)))
    t))

(defun fasload-octets (bytes)
  "Links each member of the native FASL BYTES and runs its toplevel forms."
  (dolist (frame (fasl-frames bytes))
    (%call-unit-entry (link-unit bytes (car frame) (cdr frame)))))

(defun fasl-binary-equal (a b)
  "True when the binary files A and B have equal lengths and identical bytes."
  (let ((x (file-bytes a)) (y (file-bytes b)))
    (and (= (length x) (length y))
         (dotimes (i (length x) t)
           (unless (= (aref x i) (aref y i)) (return nil))))))

;;; ---- the Hyper-V synthetic keyboard (DRIVERS.md 7a): a VMBus client that opens the keyboard's
;;; channel and hands its inbound ring to the kernel, whose console polls it with COM1 and PS/2
;;; (GENERIC-INPUT-POLL).  The steps (DATA-DISK.md 8): the SynIC with message slot 2 polled,
;;; INITIATE_CONTACT, the offers, a GPADL for the rings, OPENCHANNEL, then synth-kbd protocol 1.0.

(defvar *hv-hypercall* 0 "The hypercall page.")
(defvar *hv-input* 0 "The hypercall input page: a posted message is built at +16.")
(defvar *hv-simp* 0 "The SynIC message page.")
(defvar *hv-message* 0 "A copy of the last message received.")
(defvar *hv-monitor* 0 "The two monitor pages.")
(defvar *hv-connection* 0 "The connection ID for messages to the host.")
(defvar *hv-next-gpadl* 1
  "Next handle to assign when registering a guest physical address descriptor list with VMBus.")
(defvar *hv-gpadl-problem* nil
  "Why the last HV-GPADL failed: a string, or NIL.")
(defvar *hv-keyboard* nil "The keyboard's offer, (child relid . connection ID), once seen.")
(defvar *hv-offers* '()
  "The VMBus offers, each (class-octets child-relid connection-id sub-channel-index); class-octets is
the interface class GUID as its 16 bytes.")
(defvar *hv-siefp* 0 "The SynIC event flags page (SIEFP).")
(defvar *hv-keyboard-rings* nil "The synthetic keyboard's channel rings once it is attached.")
(defvar *vmbus-state* :unknown "T once VMBUS-START has connected, NIL if it could not.")

(defparameter +vkbd-class+ '(#x6D #xAD #x12 #xF9 #x17 #x2B #xEA #x48 #xBD #x65 #xF9 #x27 #xA6 #x1C #x76 #x84)
  "The keyboard's interface class F912AD6D-2B17-48EA-BD65-F927A61C7684, as bytes.")

(defun hv-msr (n)
  "Translate Hyper-V register offset N to its synthetic MSR number."
  (+ #x40000000 n))
(defun %mem-set64 (a v)
  "Write the low 64 bits of V to memory at A as two 32-bit stores, low half first."
  (%mem-set32 a (logand v #xFFFFFFFF)) (%mem-set32 (+ a 4) (logand (ash v -32) #xFFFFFFFF)))
(defun %mem-zero (a n)
  "Clear N consecutive bytes of memory starting at A."
  (dotimes (i n) (%mem-set8 (+ a i) 0)))
(defun %mem-move (to from n)
  "Copy N bytes from FROM to TO in increasing address order, without compensating for overlap."
  (dotimes (i n) (%mem-set8 (+ to i) (%mem-ref8 (+ from i)))))

(defun dma-allocate (bytes)
  "The address of BYTES of zeroed memory from the DMA pool; an error when it is exhausted."
  (let ((address (%dma-allocate bytes)))
    (when (zerop address) (error "The DMA pool is exhausted."))
    address))

(defun hv-code-page ()
  "A page of code memory (D108: read-only and executable), for the hypercall page the hypervisor fills
with its own code: DMA pages are no-execute."
  (let ((a (%code-allocate #.(* 2 djos-constants:+hw-page-bytes+))))
    (when (zerop a) (error "The DMA pool has no room for the hypercall page."))
    (logand (+ a #.djos-constants:+hw-page-mask+) (lognot #.djos-constants:+hw-page-mask+))))

(defun code-physical-address (address)
  "The physical address behind ADDRESS in code memory.  Its 2 MiB page need not have the frame at the same offset as
others do: a restored checkpoint's code has the frames it was read to (D238)."
  (let ((table (%lap () (:rax :raw) (mov :rax :cr3))))
    (flet ((entry (shift)
             (logand (%word (+ (logandc2 table #.djos-constants:+hw-page-mask+) (* 8 (ldb (byte 9 shift) address))))
                     #.djos-constants:+pte-frame-mask+)))
      (setq table (entry #.djos-constants:+pml4-shift+))
      (setq table (entry #.djos-constants:+pdpt-shift+))
      (+ (logandc2 (entry 21) #.djos-constants:+large-page-mask+)
         (logand address #.djos-constants:+large-page-mask+)))))

(defun hyperv? ()
  "True on a Microsoft hypervisor with the SynIC and hypercall MSRs."
  (and (logbitp 31 (%cpuid 1 0 2))
       (= (%cpuid #x40000000 0 1) #x7263694D)        ; "Micr"
       (= (%cpuid #x40000000 0 2) #x666F736F)        ; "osof"
       (= (%cpuid #x40000000 0 3) #x76482074)        ; "t Hv"
       (= (%cpuid #x40000001 0 0) #x31237648)        ; "Hv#1"
       (= (logand (%cpuid #x40000003 0 0) 36) 36)))

(defun hv-hardware ()
  "The guest OS ID, the hypercall page and the SynIC (SINT2 unmasked, polled); true if the hypercall
page is enabled."
  (setq *hv-hypercall* (hv-code-page)
        *hv-input* (dma-allocate #.djos-constants:+hw-page-bytes+)
        *hv-simp* (dma-allocate #.djos-constants:+hw-page-bytes+)
        *hv-message* (dma-allocate #.djos-constants:+hw-page-bytes+)
        *hv-monitor* (dma-allocate #.(* 2 djos-constants:+hw-page-bytes+)))
  (let ((siefp (dma-allocate #.djos-constants:+hw-page-bytes+)))
    (setq *hv-siefp* siefp)
    (%wrmsr (hv-msr 1) 0 0)
    (%wrmsr (hv-msr 0) #xC4000000 1)                 ; open source, OS type #x44 ("D")
    (let ((physical (code-physical-address *hv-hypercall*)))
      (%wrmsr (hv-msr 1) (ash physical -32) (logior (logand physical #xFFFFFFFF) 1)))
    (%wrmsr (hv-msr 128) 0 0)                        ; SCONTROL off while set up
    (%wrmsr (hv-msr 131) 0 (logior *hv-simp* 1))    ; SIMP
    (%wrmsr (hv-msr 130) 0 (logior siefp 1))         ; SIEFP
    (%wrmsr (hv-msr 146) 0 (logior 48 (ash 1 17)))   ; SINT2: vector #x30, auto-EOI
    (%wrmsr (hv-msr 128) 0 1)
    (logbitp 0 (%rdmsr-lo (hv-msr 1)))))

(defvar *hv-ready* nil "True once HV-HARDWARE has enabled the hypercall page.")

(defun hv-hardware-ready? ()
  "HV-HARDWARE, once: true when the hypercall page is enabled."
  (or *hv-ready* (setq *hv-ready* (hv-hardware))))

(defun hv-message-start (type)
  "Clear the 240-byte message area in the hypercall input page, write TYPE and return the message
address."
  (let ((p (+ *hv-input* 16))) (%mem-zero p 240) (%mem-set32 p type) p))

(defun hv-post (connection size)
  "HvPostMessage of the message built at the input page + 16: its status (0 = success).  While the
host's message buffers are full (HV_STATUS_INSUFFICIENT_BUFFERS, 19) it tries again, a clock tick
apart, for up to two seconds, as Linux's vmbus_post_msg backs off: a burst of messages, such as a
large GPADL's bodies, can fill them."
  (let ((in *hv-input*)
        (deadline (+ (get-internal-real-time) (* 2 internal-time-units-per-second))))
    (%mem-set32 in connection) (%mem-set32 (+ in 4) 0) (%mem-set32 (+ in 8) 1) (%mem-set32 (+ in 12) size)
    (do ((status (%hypercall *hv-hypercall* 92 in 0) (%hypercall *hv-hypercall* 92 in 0)))
        ((not (and (= status 19) (< (get-internal-real-time) deadline))) status)
      (let ((now (get-internal-real-time)))
        (do () ((/= (get-internal-real-time) now)))))))

(defun hv-receive (&optional (seconds 1))
  "The next VMBus message (SIMP slot 2) copied to *HV-MESSAGE*: its type, or 0 after SECONDS."
  (let ((slot (+ *hv-simp* 512))
        (deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (do () ((not (zerop (%mem-ref32 slot))))
      (when (> (get-internal-real-time) deadline) (return-from hv-receive 0)))
    (let ((pending (logand (%mem-ref8 (+ slot 5)) 1)))
      (%mem-move *hv-message* (+ slot 16) 240)
      (%mem-set32 slot 0)
      (mfence)
      (when (= pending 1) (%wrmsr (hv-msr 132) 0 0))  ; EOM: deliver the next one
      (%mem-ref32 *hv-message*))))

(defun hv-expect (type &optional (seconds 1))
  "Waits for a message of TYPE, recording channel offers that arrive meanwhile; T or NIL (no
message for SECONDS)."
  (do ((got (hv-receive seconds) (hv-receive seconds))) ((= got type) t)
    (cond ((= got 0) (return nil))
          ((= got 1)                                       ; OFFERCHANNEL
           (let ((m *hv-message*))
             (push (list (map-range 0 16 (lambda (i) (%mem-ref8 (+ m 8 i))))
                         (%mem-ref32 (+ m 184)) (%mem-ref32 (+ m 192)) (%mem-ref16 (+ m 180)))
                   *hv-offers*)
             (when (and (do ((bs +vkbd-class+ (cdr bs)) (i 8 (+ i 1))) ((endp bs) t)
                          (unless (= (%mem-ref8 (+ m i)) (car bs)) (return nil)))
                        (zerop (%mem-ref16 (+ m 180))))
               (setq *hv-keyboard* (cons (%mem-ref32 (+ m 184)) (%mem-ref32 (+ m 192))))))))))

(defun hv-contact (version)
  "INITIATE_CONTACT for VERSION: T if accepted, NIL if refused, :NONE if nothing answers."
  (let ((p (hv-message-start 14)))
    (%mem-set32 (+ p 8) version)
    (%mem-set8 (+ p 16) 2)                                 ; message SINT
    (%mem-set64 (+ p 24) *hv-monitor*)
    (%mem-set64 (+ p 32) (+ *hv-monitor* #.djos-constants:+hw-page-bytes+))
    (cond ((/= (hv-post 4 40) 0) :none)
          ((not (hv-expect 15)) :none)
          ((zerop (%mem-ref8 (+ *hv-message* 8))) nil)
          (t (setq *hv-connection* (%mem-ref32 (+ *hv-message* 12))) t))))

(defun hv-connect ()
  "Try VMBus versions 5.3 through 5.0 in descending order. Retry once after UNLOAD if all are
refused. Return true on acceptance."
  (let ((versions '(#x50003 #x50002 #x50001 #x50000)))
    (flet ((try () (dolist (v versions nil)
                     (let ((r (hv-contact v)))
                       (when (eq r :none) (return :none))
                       (when r (return t))))))
      (let ((r (try)))
        (cond ((eq r t) t)
              ((eq r :none) nil)
              (t (hv-message-start 16) (hv-post 4 8) (hv-expect 17)   ; UNLOAD, then again
                 (eq (try) t)))))))

(defun hv-gpadl (relid address pages)
  "A GPADL for PAGES pages at ADDRESS: its handle, or 0, and then *HV-GPADL-PROBLEM* says why.  It
stops at the first message the host does not take: a GPADL missing a body never completes."
  (let ((handle *hv-next-gpadl*) (p (hv-message-start 8)) (first (min pages 26)) (k 0) (number 0))
    (incf *hv-next-gpadl*)
    (setq *hv-gpadl-problem* nil)
    (%mem-set32 (+ p 8) relid)
    (%mem-set32 (+ p 12) handle)
    (%mem-set16 (+ p 16) (+ 8 (* 8 pages)))
    (%mem-set16 (+ p 18) 1)
    (%mem-set32 (+ p 20) (* pages #.djos-constants:+hw-page-bytes+))
    (do () ((>= k first)) (%mem-set64 (+ p 28 (* 8 k)) (+ (ash address -12) k)) (incf k))
    (let ((status (hv-post *hv-connection* (+ 28 (* 8 first)))))
      (do () ((not (and (zerop status) (< k pages))))
        (let ((b (hv-message-start 9)) (j 0))
          (%mem-set32 (+ b 8) number)
          (%mem-set32 (+ b 12) handle)
          (do () ((not (and (< j 28) (< k pages))))
            (%mem-set64 (+ b 16 (* 8 j)) (+ (ash address -12) k)) (incf j) (incf k))
          (setq status (hv-post *hv-connection* (+ 16 (* 8 j))))
          (incf number)))
      (cond ((/= status 0)
             (setq *hv-gpadl-problem* (format nil "the host did not take message ~D of ~D pages (status ~D)" number pages status))
             0)
            ((not (hv-expect 10 5))
             (setq *hv-gpadl-problem* (format nil "no GPADL_CREATED for ~D pages within 5 s" pages))
             0)
            ((/= (%mem-ref32 (+ *hv-message* 12)) handle)
             (setq *hv-gpadl-problem* "GPADL_CREATED for another GPADL")
             0)
            ((/= (%mem-ref32 (+ *hv-message* 16)) 0)
             (setq *hv-gpadl-problem* (format nil "GPADL refused, status ~D" (%mem-ref32 (+ *hv-message* 16))))
             0)
            (t handle)))))

(defun hv-open (relid)
  "Opens channel RELID with rings of 1 + 16 pages each way: the address of the rings, or NIL."
  (let* ((rings (dma-allocate (* #.(* 2 djos-constants:+vkbd-ring-pages+) #.djos-constants:+hw-page-bytes+)))
         (handle (hv-gpadl relid rings #.(* 2 djos-constants:+vkbd-ring-pages+))))
    (unless (zerop handle)
      (let ((p (hv-message-start 5)))
        (%mem-set32 (+ p 8) relid)
        (%mem-set32 (+ p 12) relid)
        (%mem-set32 (+ p 16) handle)
        (%mem-set32 (+ p 24) #.djos-constants:+vkbd-ring-pages+)                            ; the inbound ring's page offset
        ;; Inbound interrupt mask: polled until the keyboard is attached.
        (%mem-set32 (+ rings (* #.djos-constants:+vkbd-ring-pages+ #.djos-constants:+hw-page-bytes+) 8) 1)
        (hv-post *hv-connection* 148)
        (and (hv-expect 6) (zerop (%mem-ref32 (+ *hv-message* 16))) rings)))))

(defun vkbd-negotiate (rings connection)
  "Sends the synth-kbd protocol request for version 1.0 and waits for the response: T if accepted."
  (let* ((out rings) (data (+ out #.djos-constants:+hw-page-bytes+)) (w (%mem-ref32 out))
         (in (+ rings (* #.djos-constants:+vkbd-ring-pages+ #.djos-constants:+hw-page-bytes+))))
    (unless (zerop w) (return-from vkbd-negotiate nil))   ; a fresh ring: the packet cannot wrap
    ;; in-band data, payload at 16, 24 bytes, completion requested, transaction 1; then the trailer
    (%mem-set16 data 6) (%mem-set16 (+ data 2) 2) (%mem-set16 (+ data 4) 3) (%mem-set16 (+ data 6) 1)
    (%mem-set64 (+ data 8) 1)
    (%mem-set32 (+ data 16) 1)                              ; protocol request
    (%mem-set32 (+ data 20) #x10000)                        ; version 1.0
    (%mem-set64 (+ data 24) 0)
    (mfence)
    (%mem-set32 out 32)
    (mfence)
    (%hypercall-fast *hv-hypercall* (+ 93 (ash 1 16)) connection)   ; HvSignalEvent
    (let ((deadline (+ (get-internal-real-time) (* 2 internal-time-units-per-second))))
      (let poll ()
        (let ((read (%mem-ref32 (+ in 4))))
          (cond ((/= read (%mem-ref32 in))
                 (let* ((packet (+ in #.djos-constants:+hw-page-bytes+ read))
                        (message (+ packet (* 8 (%mem-ref16 (+ packet 2)))))
                        (next (logand (+ read (* 8 (%mem-ref16 (+ packet 4))) 8) #.(1- djos-constants:+vkbd-data-bytes+)))
                        (response (and (<= (+ read 64) #.djos-constants:+vkbd-data-bytes+)  ; early packets lie in one piece
                                       (= (%mem-ref16 packet) 6) (= (%mem-ref32 message) 2))))
                   (%mem-set32 (+ in 4) next)
                   (if response (logbitp 0 (%mem-ref32 (+ message 4))) (poll))))
                ((> (get-internal-real-time) deadline) nil)
                (t (poll))))))))

(defun vmbus-start ()
  "Under Hyper-V, connects to the VMBus once (the hypercall page, the SynIC, INITIATE_CONTACT) and
collects the offers in *HV-OFFERS*; T if connected.  Elsewhere, or when it fails, NIL."
  (when (eq *vmbus-state* :unknown)
    (setq *vmbus-state*
          (handler-case
              (and (hyperv?)
                   (cond ((not (hv-hardware-ready?)) (write-line "DJOS: VMBus: the hypercall page was not enabled") nil)
                         ((not (hv-connect)) (write-line "DJOS: VMBus: no connection") nil)
                         (t (setq *hv-keyboard* nil *hv-offers* '())
                            (hv-message-start 3)                ; REQUESTOFFERS, then ALLOFFERS_DELIVERED
                            (hv-post *hv-connection* 8)
                            (hv-expect 4)
                            (setq *hv-offers* (nreverse *hv-offers*))
                            t)))
            (error (e) (format t "~&DJOS: VMBus: ~A~%" e) nil))))
  *vmbus-state*)

(defun vmbus-keyboard-start ()
  "Under Hyper-V, opens the synthetic keyboard and hands it to the console; a no-op elsewhere.
Never signals: the listener goes on with COM1 whatever happens."
  (handler-case
      (when (vmbus-start)
        (let ((rings (and *hv-keyboard* (hv-open (car *hv-keyboard*)))))
          (cond ((null *hv-keyboard*) (write-line "DJOS: VMBus: no keyboard offered"))
                ((null rings) (write-line "DJOS: VMBus: the keyboard channel did not open"))
                ((not (vkbd-negotiate rings (cdr *hv-keyboard*)))
                 (write-line "DJOS: VMBus keyboard: protocol 1.0 was refused"))
                (t (vkbd-attach (+ rings (* #.djos-constants:+vkbd-ring-pages+ #.djos-constants:+hw-page-bytes+))
                                 #.(1- djos-constants:+vkbd-data-bytes+))
                   (setq *hv-keyboard-rings* rings)
                   (write-line "DJOS: VMBus keyboard ready")))))
    (error (e) (format t "~&DJOS: VMBus keyboard: ~A~%" e))))

(defun console-interrupts-start ()
  "Routes COM1's interrupt (ISA IRQ 4) through the I/O APIC to a vector of its own and has the UART
interrupt when a byte arrives (D47; HAL.md 6.3, DRIVERS.md 5); the vector, or 0 without a scheduler
or an I/O APIC.  The I/O APIC and IRQ 4's GSI come from the MADT (acpi.lisp, D51); without one, the
I/O APIC is taken to be at #xFEC00000 with IRQ 4 on its pin 4, as on QEMU's q35 and Hyper-V."
  (when (and (zerop *console-vector*) (plusp (interrupt-field #.(djos-constants:interrupt-offset :scheduler))))
    (let ((vector (allocate-vector)))
      (when (and (plusp vector)
                 (if (madt)
                     (route-isa-irq 4 vector)
                     (let* ((ioapic (%map-mmio #xFEC00000 #.djos-constants:+hw-page-bytes+))
                            (version (progn (%mem-set32 ioapic 1) (%mem-ref32 (+ ioapic 16)))))
                       (when (and (/= version #xFFFFFFFF) (> (logand (ash version -16) #xFF) 4))
                         (%mem-set32 ioapic #x19)
                         (%mem-set32 (+ ioapic 16) (ash (%mem-ref32 (+ (interrupt-field #.(djos-constants:interrupt-offset :cpu-base)) #.(djos-constants:cpu-offset :apic-id))) 24))
                         ;; fixed, physical, active high, edge, unmasked
                         (%mem-set32 ioapic #x18) (%mem-set32 (+ ioapic 16) vector)
                         t))))
        (%io-out8 #x3FC (logior (%io-in8 #x3FC) 8))          ; MCR.OUT2 gates the UART's IRQ line
        (%io-out8 #x3F9 1)                                   ; IER: received data available
        (setq *console-vector* vector))))
  *console-vector*)

(defvar *keyboard-routed* nil
  "True once the i8042's IRQ 1 counts on the console's vector (KEYBOARD-INTERRUPTS-START).")

(defun i8042-wait (bit set)
  "Waits (bounded) until bit BIT of the i8042's status register is SET (T) or clear (NIL); true if it was."
  (dotimes (i 100000 nil)
    (when (eq (logbitp bit (%io-in8 #x64)) set) (return t))))

(defun keyboard-interrupts-start ()
  "Has the keyboards interrupt on the console's vector, so a key wakes the thread reading the
console as COM1 does (D47; DRIVERS.md 5, 7a).  The Hyper-V synthetic keyboard: its channel's inbound
ring is unmasked, so the host signals SINT2 when it adds a packet, and SINT2 is delivered on the
console's vector; the reader clears the channel's event flag before each poll (D54).  The i8042: ISA IRQ 1 is routed through the MADT (D51) and the keyboard
interrupt bit of its command byte is set.  Without COM1's vector, or a keyboard, nothing happens.
:VMBUS or T if routed."
  (when (and (not *keyboard-routed*) (plusp *console-vector*) *hv-keyboard-rings*)
    ;; the keyboard channel's event flag in SINT2's flags (the SIEFP page, 256 bytes per SINT)
    (let ((relid (car *hv-keyboard*)))
      (setq *console-event-flag* (cons (+ *hv-siefp* 512 (* 4 (floor relid 32))) (ash 1 (mod relid 32)))))
    (%mem-set32 (+ *hv-keyboard-rings* (* #.djos-constants:+vkbd-ring-pages+ #.djos-constants:+hw-page-bytes+) 8) 0)
    (mfence)
    (%wrmsr (hv-msr 146) 0 (logior *console-vector* (ash 1 17)))   ; SINT2: the vector, auto-EOI
    (setq *keyboard-routed* :vmbus))
  (when (and (not *keyboard-routed*) (plusp *console-vector*) (madt) (/= (%io-in8 #x64) #xFF))
    (dotimes (i 16) (unless (logbitp 0 (%io-in8 #x64)) (return)) (%io-in8 #x60))   ; pending bytes
    (when (and (i8042-wait 1 nil) (progn (%io-out8 #x64 #x20) (i8042-wait 0 t)))
      (let ((config (%io-in8 #x60)))
        (when (and (route-isa-irq 1 *console-vector*) (i8042-wait 1 nil))
          (%io-out8 #x64 #x60)
          (when (i8042-wait 1 nil)
            (%io-out8 #x60 (logior config 1))        ; bit 0: IRQ 1 on keyboard data; translation kept
            (setq *keyboard-routed* t))))))
  *keyboard-routed*)

(defun quit ()
  "Leaves the listener."
  (throw 'tcp-listener-state-quit nil))

(defun reboot ()
  "Restarts the machine at once (a cold reset: UEFI ResetSystem, else the i8042's reset pulse).
Nothing is written back first: unmount volumes before."
  (%reset-system 0))

(defvar *listener-frame* nil "The current listener's frame boundary and thread block.")
(defvar *listener-continuation* nil "A saved listener stack to reinstall after device startup.")

(defvar *first-prompt-shown* nil "Whether the listener has shown a prompt in this boot (*BOOT-STATE*).")

(defun boot-elapsed (stamp)
  "The time from EFI entry, the kernel's first instructions, to STAMP, a value of READ-TSC: in microseconds, and T, or in
cycles, and NIL, when the time-stamp counter's rate is unknown.  The entry's stamp is at BOOT-STAMP-ADDRESS :ENTRY,
outside the heap, so an image or a checkpoint does not bring back an old one."
  (let ((rate (%word (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :tsc-per-ms))))
        (cycles (* 4 (- stamp (%word #.(djos-constants:boot-stamp-address :entry))))))
    (if (zerop rate) (values cycles nil) (values (truncate (* cycles 1000) rate) t))))

(defun report-first-prompt ()
  "Before the first prompt of a boot, print the time since EFI entry.  After a checkpoint is restored that is the first
prompt after the saved evaluation."
  (unless *first-prompt-shown*
    (setq *first-prompt-shown* t)
    (multiple-value-bind (elapsed microseconds?) (boot-elapsed (read-tsc))
      (if microseconds?
          (multiple-value-bind (seconds milliseconds) (floor (round elapsed 1000) 1000)
            (format t "~&DJOS: ~D.~3,'0D s from boot to the first prompt~%" seconds milliseconds))
          (format t "~&DJOS: ~D cycles from boot to the first prompt~%" elapsed)))))

(defun boot-timings ()
  "Print stage and cumulative times from EFI entry, skipping phases not reached this boot."
  (let* ((address #.(djos-constants:boot-stamp-address :entry))
         (previous 0)
         (*print-base* 10) (*print-radix* nil))
    (format t "~&DJOS: boot timings (stage / elapsed ~A from EFI entry)~%"
            (if (nth-value 1 (boot-elapsed (read-tsc))) "us" "cycles"))
    (dolist (phase '#.djos-constants:*boot-phases*)
      (let ((stamp (%word address)))
        (unless (zerop stamp)
          (let ((elapsed (boot-elapsed stamp)))
            (format t "~A ~D / ~D~%" phase (- elapsed previous) elapsed)
            (setq previous elapsed))))
      (incf address 8))
    (values)))

(defun load-init-file ()
  "Load .djosrc from the home directory (/data/) in COMMON-LISP-USER, when there is one (D197).  An
error ends the file and is reported: a bad init file must not cost the listener.  Ctrl-C enters the
debugger, whose ABORT skips the rest."
  (let ((file (probe-file (merge-pathnames ".djosrc" (user-homedir-pathname))))
        (*package* (find-package "COMMON-LISP-USER")))
    (when file
      (restart-case
          (handler-case
              (let ((*debugger-interactive* t))
                (format t "~&DJOS: loading ~A~%" (namestring file))
                (load file)
                (format t "~&DJOS: loaded ~A~%" (namestring file)))
            (error (e) (format t "~&DJOS: ~A: ~A~%" (namestring file) e)))
        (abort ()
          :report "Skip the rest of the init file."
          (setq *console-line* nil)
          (format t "~&DJOS: ~A: skipped~%" (namestring file)))))))

(defun listener-read-form (eof)
  "Read Lisp normally, or pass an edited message as literal data to the optional chatbot."
  (let ((message (catch 'listener-chat
                   (let ((*listener-reading* :start))
                     (return-from listener-read-form (read *standard-input* nil eof))))))
    ;; a checkpoint resumes past the init file, perhaps saved without the chatbot
    (unless (find-package "CHATBOT") (load-init-file))
    (unless (find-package "CHATBOT")
      (let ((load (and (find-package "QL") (find-symbol "QUICKLOAD" "QL"))))
        (when (and load (fboundp load)) (funcall load "chatbot"))))
    (multiple-value-bind (chat status)
        (when (find-package "CHATBOT") (find-symbol "CHAT" "CHATBOT"))
      (unless (and (eq status :external) (fboundp chat))
        (error "CHATBOT:CHAT is unavailable. Load the chatbot system first."))
      (list chat message))))

(defun listener-evaluate (form)
  "Evaluate FORM, read by the listener.  A loaded chatbot that exports CALL-WITH-REPL-RECORDING records the form
with its values, or with the error that enters the debugger, as a turn of its conversation (D232)."
  (multiple-value-bind (record status)
      (when (find-package "CHATBOT") (find-symbol "CALL-WITH-REPL-RECORDING" "CHATBOT"))
    (if (and (eq status :external) (fboundp record))
        (funcall record form (lambda () (evaluate-typed-form form)))
        (evaluate-typed-form form))))

(defun boot-step (label function &rest arguments)
  "Call FUNCTION, a step of starting or ending the session, with ARGUMENTS; an error is printed after LABEL and the next
step goes on."
  (handler-case (apply function arguments)
    (error (e) (format t "~&DJOS: ~A: ~A~%" label e))))

(defun listener (&optional again?)
  "The read-eval-print loop on the console (streams.lisp): reads a form, evaluates it in
COMMON-LISP-USER and prints its values, until (QUIT) or end of file.  An unhandled error enters the
interactive debugger (debug.lisp, D81), whose ABORT restart returns here.  Sets *, ** and *** and
+, ++ and +++."
  ;; A checkpoint's frames may be restored under another boot's listener. Objects in them stay aligned (D235) if every
  ;; listener's frame is: a call with one argument more, or less, puts it 8 bytes lower
  (when (logtest 8 (%frame-pointer))
    (if again? (listener) (listener t))
    (return-from listener nil))
  (%mem-set64 #.(djos-constants:boot-stamp-address :listener-start) (read-tsc))
  (when (fboundp 'hypervisor-start) (funcall 'hypervisor-start))
  (when (fboundp 'random-initialize) (funcall 'random-initialize))
  (%mem-set64 #.(djos-constants:boot-stamp-address :hypervisor) (read-tsc))
  (vmbus-keyboard-start)
  ;; Hyper-V's shutdown and heartbeat services (hv-util.lisp, D134)
  (when (fboundp 'hv-util-start) (funcall 'hv-util-start))
  (%mem-set64 #.(djos-constants:boot-stamp-address :vmbus) (read-tsc))
  ;; DMA remapping where the machine has VT-d (iommu.lisp, D110, D112): devices then reach only the
  ;; DMA pool; silent without a DMAR table
  (boot-step "IOMMU" 'iommu-start :report-absent nil)
  ;; USB keyboards (xhci.lisp, D106)
  (boot-step "USB" 'usb-start)
  (console-enable-input)
  (when (fboundp 'console-font-load) (funcall 'console-font-load))
  (console-interrupts-start)
  (keyboard-interrupts-start)
  (%mem-set64 #.(djos-constants:boot-stamp-address :console) (read-tsc))
  ;; the disks' FAT32 volumes (mounts.lisp, D50), unmounted again when the listener ends
  (boot-step "mounting the disks" 'mount-disks)
  (when (fboundp 'start-environment) (boot-step "environment" 'start-environment))
  (%mem-set64 #.(djos-constants:boot-stamp-address :mount-disks) (read-tsc))
  (boot-step "mounting the store" 'mount-store)
  (boot-step "mounting SLS" 'discover-sls)
  (%mem-set64 #.(djos-constants:boot-stamp-address :mount-stores) (read-tsc))
  ;; Quicklisp, when linked (the listener disk), gets its home and the boot volume's dist indexes
  (let ((boot-setup (and (find-package "QUICKLISP-CLIENT") (find-symbol "BOOT-SETUP" "QUICKLISP-CLIENT"))))
    (when (and boot-setup (fboundp boot-setup))
      (boot-step "Quicklisp setup" boot-setup)
      (%mem-set64 #.(djos-constants:boot-stamp-address :quicklisp) (read-tsc))))
  (boot-step "network" (lambda () (unless (network-status) (network-start :wait nil))))
  ;; the host's USB device that the launcher asked for (usbip.lisp, D211)
  (boot-step "USB" 'usbip-boot-attach)
  (setq *listener-frame* (cons (%frame-pointer) (%thread-block-address)))
  (start-console-monitor)
  (%mem-set64 #.(djos-constants:boot-stamp-address :listener-ready) (read-tsc))
  (when *listener-continuation* (funcall 'resume-listener))
  (format t "~&DJOS listener: ~A ~A; (quit) leaves.~%" (lisp-implementation-type) (lisp-implementation-version))
  (let ((*package* (find-package "COMMON-LISP-USER")) (eof (list nil)))
    (catch 'tcp-listener-state-quit
      (load-init-file)
      (block nil                        ; end of file returns
        (let next ()
          (report-first-prompt)
          (set-listener-color :prompt)
          (fresh-line)
          (write-string
           (fold-left (lambda (best nickname)
                        (if (< (length nickname) (length best)) nickname best))
                      (package-name *package*) (package-nicknames *package*)))
          (write-string "> ")
          (restart-case
              (let ((*debugger-interactive* t))
                (let ((form (listener-read-form eof)))
                  (when (eq form eof) (return))
                  (setq - form)
                  (let ((values (multiple-value-list (listener-evaluate form))))
                    (setq +++ ++ ++ + + form *** ** ** * * (car values))
                    (set-listener-color :output) ; the program may have changed it
                    (if values
                        (dolist (v values) (fresh-line) (prin1 v))
                        (progn (fresh-line) (write-string ";; No values"))))))
            (abort ()
              :report "Return to the listener."
              (setq *console-line* nil)
              (set-listener-color :output)
              (fresh-line)
              (write-string ";; back in the listener")))
          (next))))
    (stop-console-monitor)
    (setq *listener-frame* nil)
    (let ((*listener-colors* nil)) (set-listener-color :output)) ; leave the terminal as it was
    (fresh-line)
    ;; USB devices of other machines go back to them
    (boot-step "USB" 'usbip-detach)
    (when (fboundp 'store-shutdown!) (boot-step "store" 'store-shutdown!))
    (boot-step "unmounting" 'unmount)
    (write-line "DJOS: listener done")
    ;; WHPX can report the same CPUID signature as Hyper-V. Identify QEMU by its ACPI OEM fields.
    (let ((fadt (and (fboundp 'acpi-table) (acpi-table "FACP"))))
      (when (and fadt (string= (%memory-string (+ fadt 10) 14) "BOCHS BXPC    "))
        (finish-output)
        (%reset-system 2)))
    t))


;;; ---- images (D65, SAVE-RESTORE.md 9): the heap and the code of every unit linked into the DMA pool,
;;; in one file that boots when it is staged as \warm.bundle (genesis.lisp %GENESIS-RESTORE)

(defvar *save-hooks* '()
  "Functions SAVE-LISP-AND-DIE calls, in order, before it takes the image.")

(defvar *init-hooks* '()
  "Functions an image calls, in order, when it boots, before its toplevel function.")

(defparameter *boot-state*
  '((*tsc-origin*) (*tsc-per-second*) (*realtime-offset*) (*madt* . :unknown) (*genesis-modules* . 0) (*listener-frame*) (*first-prompt-shown*) (*dribble*)
    (*future-workers*) (*future-incoming*) (*future-pending*) (*park-page*)
    (*foreign-cages*) (*foreign-library*)
    (*hv-ready*) (*hypervisor-type* . :bare-metal) (*hypervisor-signature*) (*hv-hypercall* . 0) (*hv-input* . 0) (*hv-simp* . 0) (*hv-message* . 0) (*hv-monitor* . 0)
    (*hv-connection* . 0) (*hv-next-gpadl* . 1) (*hv-keyboard*) (*hv-offers*) (*hv-siefp* . 0)
    (*hv-keyboard-rings*) (*vmouse-channel*) (*hv-util-started*) (*vmbus-state* . :unknown) (*keyboard-routed*)
    (*console-line*) (*console-line-ending*) (*console-history*) (*console-vector* . 0) (*console-event-flag*)
    (*keystate*) (*scancode-prefix* . 0) (*kernel-input-event-queue*) (*input-bytes*)
    (*scrollback*) (*scrollback-next* . 0) (*scrollback-count* . 0) (*console-view* . 0)
    (*console-redirected*) (*console-changed*) (*w-desktop*)
    (*console-cursor-waits*) (*console-utf-8-code* . 0) (*console-utf-8-left* . 0) (*console-pen* . 0) (*console-escape*) (*listener-colored*)
    (*keyboard-owner*) (*console-monitor*) (*uart-buffer*) (*uart-head* . 0) (*uart-tail* . 0)
    (*vkbd-ring* . 0) (*vkbd-mask* . 0) (*usb-input-poll*) (*xhci*) (*usbip-devices*) (*iommu*) (*pci-functions* . :unknown) (*bank-check*) (*model-window*) (*active-model*) (*volume-bundle*) (*fw-cfg-buffer* . 0) (*intx-vectors*)
    (*interface*) (*netvsc-nic*) (*block-devices* . :unknown) (*volumes*) (*lfs-mounts*) (*ntfs-mounts*) (*mounts*) (*environment*)
    (*wake-words*) (*regions*) (*region-next* . :unknown) (*region-free*) (*mapped-files*) (*store-base*) (*store*) (*sls*) (*framebuffer*) (*processes*) (*open-files*) (*code-names*)
    (*console-tty*) (*page-cache*) (*page-cache-count* . 0) (*page-cache-hits* . 0) (*fill-space*)
    (*nt-exports*) (*nt-images*) (*nt-stub-addresses*) (*nt-lisp-exports*) (*nt-stub-regions*)
    (*nt-alien-stacks*) (*nt-pool-free*) (*nt-pool-blocks*) (*nt-pool-regions*) (*nt-devices*)
    (*nt-completed-irps*) (*nt-messages*) (*nt-data*) (*nt-dpc-thread*) (*nt-timers*) (*nt-interrupts*)
    (*avx-512-standard-offset*) (*random-key*) (*random-pool*) (*random-pool-position* . 0) (*random-since-reseed* . 0) (*random-entropy-source* . :none)
    (*reported-failures*) (*console-next-pen*) (*console-parameter* . 0) (*hv-gpadl-problem*) (*identity-stamp* . -1)
    (*w-dragging*) (*w-image-drag*) (*w-last-press*) (*w-drop-targets*)
    (*w-screen*) (*w-windows*) (*w-attachments*) (*w-popups*) (*w-ports*) (*w-shared-frame* . 0) (*w-shared-programs*) (*w-realtime-base*) (*w-services*) (*w-pump*) (*w-net-sockets*) (*w-names*) (*w-waiters*) (*ps2-aux-byte*) (*ps2-keys*) (*mouse*) (*mouse-vector* . 0) (*w-mouse-buttons* . 0)
    (*keyboard-hook*) (*w-keyboard*) (*w-chosen*) (*w-keys-down*))
  "The variables that describe the machine of one boot (its devices and their DMA memory, the VMBus,
the console's interrupts, the mounted volumes), each with the value a boot starts with.  An image
sets them back when it boots (%IMAGE-START).  A runtime file that keeps such state adds its
variables here, or empties what one holds by a function in *INIT-HOOKS*; the host test
IMAGE-STATE-IS-DECLARED finds a variable forgotten.")

(defun %image-start (toplevel)
  "The startup of an image (static root slot 13, called by genesis): forgets the machine of the boot
that saved it, runs *INIT-HOOKS*, then calls TOPLEVEL and returns its value."
  (when (fboundp 'begin-boot-threads) (funcall 'begin-boot-threads))
  (when (fboundp 'forget-network) (funcall 'forget-network))
  (dolist (entry *boot-state*)
    (when (boundp (car entry)) (set (car entry) (cdr entry))))
  (format t "~&DJOS: image started~%")
  (dolist (hook *init-hooks*) (funcall hook))
  (%mem-set64 #.(djos-constants:boot-stamp-address :reset-boot-state) (read-tsc))
  (funcall toplevel))

(defun frame-header (index length crc)
  "The 16 bytes before a frame's payload (FASL.md 11)."
  (let ((h (make-array #.djos-constants:+lfb-header-bytes+ :element-type '(unsigned-byte 8))))
    (put-u32 h 0 #.djos-constants:+lfb-magic+)
    (put-u32 h #.djos-constants:+lfb-length+ length)
    (put-u32 h #.djos-constants:+lfb-index+ index)
    (put-u32 h #.djos-constants:+lfb-crc+ crc)
    h))

(defun image-units ()
  "(code size object length) of each unit in the unit table, in link order."
  (let ((table (%static-ref #.(djos-constants:static-root :unit-table))))
    (when (plusp table)
      (map-range 0 (%word table)
                 (lambda (i)
                   (let ((entry (+ table #.djos-constants:+unit-record-bytes+ (* #.djos-constants:+unit-record-bytes+ i))))
                     (list (%word entry) (%word (+ entry 8))
                           (%word (+ entry 16)) (%word (+ entry 24)))))))))

(defun call-with-image-chunks (buffer capacity consume producer)
  "Pack into the device's leased DMA buffer, or the whole-file backend's raw octets.
CONSUME runs synchronously with the valid byte count, excluding final sector padding."
  (let ((used 0))
    (funcall producer
      (lambda (source &optional (start 0) (count (length source)))
        (let* ((frozen (eq source :snapshot))
               (data (and source (not frozen) (%octet-data source))))
          (unless (or frozen (null source) (and data (<= 0 start (+ start count) (length source))))
            (error "Invalid image payload range"))
          (let copy ((done 0))
            (when (< done count)
              (let* ((address (+ start done))
                     (room (min (- count done) (- capacity used)))
                     (n (if frozen
                            (min room (- #.djos-constants:+large-page-bytes+
                                         (logand address #.djos-constants:+large-page-mask+)))
                            room)))
                (if frozen
                    (unless (%image-read buffer used address n)
                      (error "Major collection reclaimed the image snapshot"))
                    (%lap ((:rdi buffer) (:rdx used :raw) (:rcx n :raw)
                           (:rsi address :raw) (:rax data))
                        nil
                      (test :edi 1)
                      (jne :octets)
                      (sar :rdi 1)
                      (jmp :ready)
                      (:label :octets)
                      (add :rdi #.(- 16 djos-constants:+other-lowtag+))
                      (:label :ready)
                      (add :rdi :rdx)
                      (cmp :rax #.djos-constants:+nil-descriptor+)
                      (je :copy)
                      (add :rsi :rax)
                      (add :rsi #.(- 16 djos-constants:+other-lowtag+))
                      (:label :copy)
                      (rep (movs :byte))))
                (incf used n)
                (when (= used capacity)
                  (funcall consume buffer used)
                  (setq used 0))
                (copy (+ done n))))))))
    (when (plusp used)
      (when (integerp buffer)
        (%mem-zero (+ buffer used) (- (round-up used 512) used)))
      (funcall consume buffer used))))

(defun store-image (destination size producer)
  "Send SIZE bytes to a checkpoint sink or a mounted file. Whole-file-only volumes and
the in-memory filesystem require a single exact-size vector."
  (if (functionp destination)
      (funcall destination size producer)
      (let* ((key (file-key destination)) (mount (mount-of key)))
        (if (native-operation? mount :store-chunks)
            (mount-call mount :store-chunks key size producer)
            (let ((bytes (make-array size :element-type '(unsigned-byte 8))))
              (funcall producer (%octet-data bytes) size
                       (lambda (chunk count)
                         (declare (ignore chunk))
                         (unless (= count size) (error "Incomplete image"))))
              (store-file key bytes)))))
  size)

(defun write-image (pathname &optional executable)
  "Lease the stopped-world snapshot through the final synchronous write, even on error."
  (call-without-interrupts
    (lambda ()
      (let ((snapshot (%image-snapshot)))
        (unless snapshot (error "Another image snapshot is in progress"))
        (unwind-protect (%write-image pathname snapshot executable)
          (%image-release))))))

(defun check-checkpoint-heap (used)
  "Signal an error unless a heap whose fuller half holds USED bytes can be restored on this machine: at
most 3U, where the heap is reported exhausted.  The kernel installs up to 3.5U, which leaves room for
what the restoring system has allocated by then (D207)."
  (let ((limit (* 3 (%word (+ (static-space-base)
                                     #.(+ (djos-constants:static-offset :gc-state) djos-constants:+gc-unit+))))))
    (when (> used limit)
      (error "The heap is too full for a checkpoint: ~D MiB live in one half, and at most ~D MiB can be restored with this much memory.  The previous checkpoint is unchanged.  Free some data, or start the machine with more memory."
             (ceiling used 1048576) (floor limit 1048576)))))

(defun in-place-frames (conses cons-bytes vectors vector-bytes header-bytes units)
  "What an image of version 4 (D238) has besides one of version 3, as a list: its header's size with the zeros that put
the conses at their address modulo 2 MiB when the image starts at a multiple of it, the sizes of the paddings that do
the same for the vectors and the code, and the (address size) of the code of all UNITS and of the vectors' first-object words.
Each of the three begins on a large page that nothing before it is on: the rest of the page a heap half ends on is free
heap once it is mapped, and the start of the code's first page is free code memory."
  (flet ((gap (position address)
           (- (+ (round-up position #.djos-constants:+large-page-bytes+) (logand address #.djos-constants:+large-page-mask+))
              position)))
    (let* ((frame #.djos-constants:+lfb-header-bytes+)
           ;; code is given out downwards from the end of a large page, where the first unit's ends
           (code (fold-left (lambda (low unit) (min low (first unit))) (first (first units)) units))
           (code-bytes (- (round-up (+ (first (first units)) (second (first units))) #.djos-constants:+large-page-bytes+) code))
           (header (+ header-bytes (gap (+ frame header-bytes frame) conses)))
           (cons-end (+ frame header frame cons-bytes))
           (vector-padding (gap (+ cons-end frame frame) vectors))
           (vector-end (+ cons-end frame vector-padding frame vector-bytes))
           (code-padding (gap (+ vector-end frame frame) code))
           (table (%word #.(+ (djos-constants:static-address :gc-state) 16)))
           (card (ceiling vectors #.(ash 1 djos-constants:+card-shift+)))
           (cards (max 0 (- (ceiling (+ vectors vector-bytes) #.(ash 1 djos-constants:+card-shift+)) card))))
      (list header vector-padding code-padding (list code code-bytes) (list (+ table (* 8 card)) (* 8 cards))))))

(defun write-padding (emit index size)
  "EMIT frame INDEX of an image: SIZE zeros."
  (let ((zeros (zero-octets size)))
    (funcall emit (frame-header index size (crc32 zeros)))
    (funcall emit zeros)))

(defun %write-image (pathname snapshot executable)
  "With SNAPSHOT leased, write to PATHNAME: a header, a frame per heap half, then the object of
each unit.  When the kernel read its own EFI
file at boot (boot information version 3, +80 and +88), the image is of version 3 and that file is
its last frame, so the image boots under the kernel it was saved with (D68); otherwise version 2.
With EXECUTABLE the file is that kernel's PE file with the image as its last section
(EXECUTABLE-KERNEL, D100), bootable by itself. PATHNAME may also be a checkpoint sink; the heap must then fit when this machine
restores it (CHECK-CHECKPOINT-HEAP), and with a kernel the image is of version 4 (+IMAGE-IN-PLACE-VERSION+, D238). Return the
length."
  (let* ((heap (%memory-bytes snapshot #.djos-constants:+snapshot-header-bytes+))
         (units (image-units))
         (static (static-space-base))
         (boot (%word (+ static #.(djos-constants:static-offset :boot-member-count))))
         (members (+ boot (length units)))
         (extra (+ #.djos-constants:+image-header-bytes+ (* #.djos-constants:+image-member-bytes+ members)))
         (info (boot-info-address))
         (kernel (if (>= (%word (+ info 8)) 3) (%word (+ info 80)) 0))
         (kernel-length (if (zerop kernel) 0 (%word (+ info 88))))
         (in-place (and (functionp pathname) units (plusp kernel-length)
                        (in-place-frames (u64 heap 0) (u64 heap 8) (u64 heap 16) (u64 heap 24) (+ extra 40) units)))
         (header (zero-octets (if in-place (first in-place) (+ extra 16)))))
    (when (functionp pathname) (check-checkpoint-heap (max (u64 heap 8) (u64 heap 24))))
    (dotimes (i 8) (setf (aref header i) (char-code (char "DJOSCORE" i))))
    (put-u64 header 8 (cond (in-place #.djos-constants:+image-in-place-version+) ((zerop kernel-length) 2) (t 3)))
    (put-u64 header 16 boot)
    (put-u64 header 24 members)
    ;; the heap's extents and the static root slots, as the snapshot recorded them
    (replace header heap :start1 32)
    (dotimes (i boot)
      (let ((object (%word (+ static #.(+ (djos-constants:static-offset :member-table) djos-constants:+word-bytes+)
                                      (* #.djos-constants:+boot-member-bytes+ i))))
            (text (%word (+ static #.(+ (djos-constants:static-offset :member-table) (* 2 djos-constants:+word-bytes+))
                                    (* #.djos-constants:+boot-member-bytes+ i))))
            (entry (+ #.djos-constants:+image-header-bytes+ (* #.djos-constants:+image-member-bytes+ i))))
        (put-u64 header entry text)
        (put-u64 header (+ entry 8) (%mem-ref32 (+ object 36)))
        (put-u64 header (+ entry 16) (%mem-ref32 (- object 4)))
        (put-u64 header (+ entry 24) text)))
    (let ((i boot))
      (dolist (unit units)
        (destructuring-bind (code size object length) unit
          (let ((entry (+ #.djos-constants:+image-header-bytes+ (* #.djos-constants:+image-member-bytes+ i))))
            (put-u64 header entry code)
            (put-u64 header (+ entry 8) size)
            (put-u64 header (+ entry 16) (%kernel-crc32 object length))
            (put-u64 header (+ entry 24) code)))
        (setq i (+ i 1))))
    (put-u64 header extra (%word (+ static #.(djos-constants:static-offset :tls-next))))
    (put-u64 header (+ extra 8)
              (%word (+ static #.(+ (djos-constants:static-offset :gc-state) djos-constants:+gc-count-offset+))))
    (when in-place
      (destructuring-bind (address size) (fourth in-place)
        (put-u64 header (+ extra 16) address)
        (put-u64 header (+ extra 24) size))
      (put-u64 header (+ extra 32) (%word #.(djos-constants:static-address :export-thunks))))
    (let* ((length (+ #.(* 3 djos-constants:+lfb-header-bytes+) (length header) (u64 heap 8) (u64 heap 24)
                       (let ((sum 0))
                         (dolist (frame (rest in-place) sum)
                           (setq sum (+ sum #.djos-constants:+lfb-header-bytes+ (if (consp frame) (second frame) frame)))))
                       (let ((sum 0)) (dolist (unit units sum) (setq sum (+ sum #.djos-constants:+lfb-header-bytes+ (fourth unit)))))
                       (if (zerop kernel-length) 0 (+ #.djos-constants:+lfb-header-bytes+ kernel-length)))))
      (multiple-value-bind (prefix padding)
          (cond ((not executable) (values nil 0))
                ((zerop kernel-length) (error "This kernel did not read its own EFI file at boot."))
                (t (executable-kernel (%memory-bytes kernel kernel-length) length)))
        (store-image pathname (+ (length prefix) length padding)
          (lambda (buffer capacity consume)
            (call-with-image-chunks buffer capacity consume
              (lambda (emit)
                (when prefix (funcall emit prefix))
                (funcall emit (frame-header 0 (length header) (crc32 header)))
                (funcall emit header)
                (flet ((write-half (index offset crc-offset)
                         (let ((size (u64 heap (+ offset 8))))
                           (funcall emit (frame-header index size (%mem-ref32 (+ snapshot crc-offset))))
                           (funcall emit :snapshot (u64 heap offset) size))))
                  (write-half 1 0 160)
                  (when in-place (write-padding emit 2 (second in-place)))
                  (write-half (if in-place 3 2) 16 168))
                (when in-place
                  (write-padding emit 4 (third in-place))
                  (let ((index #.djos-constants:+image-in-place-code-frame+))
                    (dolist (range (nthcdr 3 in-place))
                      (destructuring-bind (address size) range
                        (funcall emit (frame-header index size (%kernel-crc32 address size)))
                        (funcall emit nil address size))
                      (incf index))))
                (let* ((first (if in-place #.djos-constants:+image-in-place-unit-frame+ #.djos-constants:+image-unit-frame+))
                       (index first))
                  (dolist (unit units)
                    (destructuring-bind (code size object length) unit
                      (declare (ignore code size))
                      (let ((entry (+ #.djos-constants:+image-header-bytes+
                                      (* #.djos-constants:+image-member-bytes+ (+ boot (- index first))))))
                        (funcall emit (frame-header index length (little-endian-u32 header (+ entry 16)))))
                      (funcall emit nil object length)
                      (incf index)))
                  (unless (zerop kernel-length)
                    (funcall emit (frame-header index kernel-length (%kernel-crc32 kernel kernel-length)))
                    (funcall emit nil kernel kernel-length)))
                (when (plusp padding)
                  (funcall emit (zero-octets padding)))))))))))

(defun save-lisp-and-die (pathname &key (toplevel #'listener) executable)
  "Saves the system as an image at PATHNAME (on a mounted volume) and halts: the heap that survives a
full collection, the code of every unit linked into the DMA pool and the kernel's EFI file.  As
djos.core at the root of a FAT volume (or \\warm.bundle on a boot volume), the image boots without
loading any module, under its own kernel (D67, D68): genesis links its units' code again,
installs its heap and calls TOPLEVEL, a function of no arguments, after *INIT-HOOKS* (D65).
*SAVE-HOOKS* run first; the mounted volumes are unmounted after the write.  Other threads are not saved, nor what describes this boot's machine
(*BOOT-STATE*: devices, mounts); the dynamic bindings in effect are not saved either, only global
values.  With EXECUTABLE the file is one PE file, the kernel with the image as a section of its own
(D100): as \\EFI\\BOOT\\BOOTX64.EFI it boots by itself, with no initrd and no other file."
  (when (and executable
             (let ((info (boot-info-address))) (or (< (%word (+ info 8)) 3) (zerop (%word (+ info 88))))))
    (error "This kernel did not read its own EFI file at boot (a listener kernel does): no executable image."))
  (dolist (hook *save-hooks*) (funcall hook))
  (let ((toplevel (if (functionp toplevel) toplevel (fdefinition toplevel))))
    (%static-set #.(djos-constants:static-root :image-start) (lambda () (%image-start toplevel))))
  (let ((length (write-image pathname executable)))
    ;; the volumes left clean (a FAT32 volume left dirty mounts read-only)
    (boot-step "unmounting" 'unmount)
    (format t "~&DJOS: saved image ~A, ~D bytes~%" pathname length)
    (finish-output)
    (%halt)))

;;; The keyboard layout (D84): the console field :KEYMAP (console block +216) picks the kernel's
;;; scan-code tables for the PS/2 and Hyper-V keyboards; COM1 input is characters already.

(defparameter *console-keyboard-layouts* '(:qwerty :lisp-dvorak)
  "The kernel's keyboard layouts, in the order of its *KEYBOARD-LAYOUTS*.")

(defun keyboard-layout ()
  "The layout for PS/2, USB boot and Hyper-V keyboards: :QWERTY or :LISP-DVORAK (Dvorak with
( ) unshifted where Dvorak has [ ], [ ] shifted there, { } on shift-9 and shift-0)."
  (nth (%mem-ref32 (+ (static-space-base) #.(djos-constants:static-offset :console) #.(djos-constants:console-offset :keymap))) *console-keyboard-layouts*))

(defun set-keyboard-layout (layout)
  "Use LAYOUT for PS/2, USB boot and Hyper-V keyboards from now on (see KEYBOARD-LAYOUT).
Return the selected layout."
  (let ((index (position layout *console-keyboard-layouts*)))
    (unless index (error "No keyboard layout ~S; there are ~{~S~^, ~}." layout *console-keyboard-layouts*))
    (%mem-set32 (+ (static-space-base) #.(djos-constants:static-offset :console) #.(djos-constants:console-offset :keymap)) index)
    layout))

(import '(cold-boot boot-timings load-warm-modules fasload fasl-binary-equal listener quit reboot
          save-lisp-and-die *save-hooks* *init-hooks* keyboard-layout set-keyboard-layout
          compiler-let named-let fold-left fold-right)
        "COMMON-LISP-USER")

;;; DJOS-LET: the host's packages shadow LET with DJOS-LET:LET, which takes the named form
;;; (named-let.lisp), and import its FOLD-LEFT and FOLD-RIGHT; here LET is CL:LET itself, whose CLC
;;; takes it too, and the folds are lists.lisp's.  Forms printed on the host from such a package
;;; read back here.
(let ((package (or (find-package "DJOS-LET") (make-package "DJOS-LET" :use '()))))
  (import '(let compiler-let fold-left fold-right) package)
  (export '(let compiler-let fold-left fold-right) package))
