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
  (let ((s (make-string count)))
    (dotimes (i count s) (setf (schar s i) (code-char (%mem-ref8 (+ address i)))))))

(defun %memory-bytes (address count)
  (let ((v (make-array count :element-type '(unsigned-byte 8))))
    (dotimes (i count v) (setf (aref v i) (%mem-ref8 (+ address i))))))

(defun %memory-word (address)
  (+ (%mem-ref32 address) (ash (%mem-ref32 (+ address 4)) 32)))

;;; ---- CRC-32 (reflected, polynomial #xEDB88320: the frames' check, FASL.md 11)

(defvar %*crc-table* nil)

(defun %crc-table ()
  (or %*crc-table*
      (let ((table (make-array 256)))
        (dotimes (n 256)
          (let ((c n))
            (dotimes (k 8) (setq c (if (logtest c 1) (logxor #xEDB88320 (ash c -1)) (ash c -1))))
            (setf (svref table n) c)))
        (setq %*crc-table* table))))

(defun %memory-crc32 (address count)
  "The CRC-32 of COUNT bytes of memory at ADDRESS, read in place (the kernel's routine)."
  (%kernel-crc32 address count))

(defun %crc32 (bytes &optional (start 0) (end (length bytes)))
  "The CRC-32 of BYTES from START below END.  For an (UNSIGNED-BYTE 8) array that is not displaced, the
kernel's routine over its data, the octet vector, in place (natively, much faster than this loop,
which serves other vectors)."
  (unless (<= 0 start end (length bytes))
    (error "The bounds ~S and ~S are not within a vector of length ~D." start end (length bytes)))
  (let ((data (and (%array-p bytes) (null (%array-displaced-to bytes)) (%array-data bytes))))
    (if (and data (%octets-p data))
        (%octets-crc32 data start end)
        (let ((table (%crc-table)) (c #xFFFFFFFF))
          (do ((i start (+ i 1))) ((>= i end))
            (setq c (logxor (svref table (logand (logxor c (aref bytes i)) 255)) (ash c -8))))
          (logxor c #xFFFFFFFF)))))

;;; ---- the boot information block: +0 magic "DJOSBOOT", +8 version, +16 base and +24 length of the
;;; bundle staged from the boot volume, +32 its CRC-32, +40 flags (bit 0: present)

(defun %boot-info-valid-p ()
  (string= (%memory-string (%boot-info) 8) "DJOSBOOT"))

(defun %staged-bundle ()
  "The address and length of the bundle the UEFI stage read from the boot volume, or NIL."
  (let ((info (%boot-info)))
    (and (%boot-info-valid-p)
         (logtest (%memory-word (+ info 40)) 1)
         (plusp (%memory-word (+ info 24)))
         (values (%memory-word (+ info 16)) (%memory-word (+ info 24))))))

(defun cold-boot ()
  "Reports the state the cold boot left (the boot information block and what it staged); T when the
block is valid.  The cold boot itself (UEFI stage, kernel, the runtime's cold load) has run by the
time any Lisp code does."
  (cond ((not (%boot-info-valid-p))
         (format t "~&DJOS: cold boot: no boot information block~%")
         nil)
        (t (multiple-value-bind (address length) (%staged-bundle)
             (if address
                 (format t "~&DJOS: cold boot complete; initrd of ~D bytes staged at #x~X~%" length address)
                 (format t "~&DJOS: cold boot complete; nothing staged~%")))
           t)))

;;; ---- the initrd: "DJOSINRD", u32 version 1, u32 file count, then per file u32 name length,
;;; u32 data length, the name, the data, and zeros to a multiple of 8 bytes

(defun %initrd-files ()
  "The files of the staged initrd: a list of (name address length)."
  (multiple-value-bind (base length) (%staged-bundle)
    (unless base (error "No initrd was staged from the boot volume."))
    (unless (string= (%memory-string base 8) "DJOSINRD") (error "The staged bundle is not an initrd."))
    (let ((info (%boot-info)))
      (unless (= (%memory-crc32 base length) (%mem-ref32 (+ info 32)))
        (error "The initrd fails its CRC-32.")))
    (let ((count (%mem-ref32 (+ base 12))) (p (+ base 16)) (files '()))
      (dotimes (i count (nreverse files))
        (let* ((name-length (%mem-ref32 p)) (data-length (%mem-ref32 (+ p 4)))
               (name (%memory-string (+ p 8) name-length))
               (data (+ p 8 name-length)))
          (when (> (+ data data-length) (+ base length)) (error "The initrd is truncated."))
          (push (list name data data-length) files)
          (setq p (+ base (* 8 (ceiling (- (+ data data-length) base) 8)))))))))

(defun %run-initrd-script (name)
  "Reads and evaluates, form by form in COMMON-LISP-USER, the initrd file NAME (the boot script)."
  (let ((file (find name (%initrd-files) :key #'first :test #'string=)))
    (unless file (error "The initrd holds no ~A." name))
    (with-input-from-string (in (%memory-string (second file) (third file)))
      (let ((*package* (find-package "COMMON-LISP-USER")) (eof (list nil)))
        (loop (let ((form (read in nil eof)))
                (when (eq form eof) (return t))
                (eval form)))))))

(defun %binary-file-name-p (name)
  (let ((dot (position #\. name :from-end t)))
    (and dot (string-equal (subseq name (+ dot 1)) "fasl"))))

(defun %file-bytes (filespec)
  "The contents of the binary file FILESPEC on the volume in memory."
  (let ((entry (%file-entry filespec)))
    (unless entry (error 'file-error :pathname filespec))
    (car entry)))

(defun %write-file-bytes (filespec bytes)
  (%store-file (%file-key filespec) bytes)
  (parse-namestring (%file-key filespec)))

(defvar %*genesis-modules* 0
  "In a genesis boot (genesis.lisp), the address of the DMA table of the modules genesis loaded: word
0 the count, then the data address of each; otherwise 0.")

(defun %genesis-loaded-p (address)
  "True when genesis loaded the initrd file whose data is at ADDRESS."
  (let ((table %*genesis-modules*))
    (and (plusp table)
         (dotimes (i (%mem-ref32 table) nil)
           (when (= (%memory-word (+ table (* 8 (+ i 1)))) address) (return t))))))

(defun load-warm-modules (&key (verbose t))
  "The warm load (COLD.md 6.8): installs the initrd's files on the volume in memory (a .fasl file as
bytes, others as text), then FASLOADs each .fasl file, in order.  The .fasl files genesis loaded
(genesis.lisp) are neither installed nor loaded again.  Returns the namestrings of the modules it
loaded."
  (let ((modules '()))
    (dolist (file (%initrd-files))
      (destructuring-bind (name address length) file
        ;; a module genesis loaded is not installed again: its code is in place already
        (unless (and (%binary-file-name-p name) (%genesis-loaded-p address))
          (setf (gethash (%file-key name) %*files*)
                (cons (if (%binary-file-name-p name) (%memory-bytes address length) (%memory-string address length))
                      (setq %*file-clock* (+ %*file-clock* 1))))
          (when verbose (format t "~&DJOS: initrd: ~A, ~D bytes~%" name length))
          (when (%binary-file-name-p name) (push name modules)))))
    (dolist (module (reverse modules))
      (fasload module :verbose verbose))
    (reverse modules)))

;;; ---- the run-time linker

(defun %u16 (bytes i) (+ (aref bytes i) (ash (aref bytes (+ i 1)) 8)))
(defun %u32 (bytes i) (+ (%u16 bytes i) (ash (%u16 bytes (+ i 2)) 16)))
(defun %signed32 (n) (if (>= n #x80000000) (- n #x100000000) n))

(defun %coff-symbol-name (bytes symbol strings)
  (if (= (%u32 bytes symbol) 0)
      (let* ((start (+ strings (%u32 bytes (+ symbol 4))))
             (end (position 0 bytes :start start)))
        (map 'string #'code-char (subseq bytes start end)))
      (let ((end (or (position 0 bytes :start symbol :end (+ symbol 8)) (+ symbol 8))))
        (map 'string #'code-char (subseq bytes symbol end)))))

(defvar %*name-scratch* nil "A DMA page for passing names to the kernel's RESOLVE-NAME.")

(defun %kernel-resolve (name)
  "The address of the kernel export or boot-linked function NAME, or 0."
  (let ((scratch (or %*name-scratch* (setq %*name-scratch* (%dma-allocate 4096)))))
    (when (zerop scratch) (error "The DMA pool is exhausted."))
    (when (>= (length name) 4095) (error "Symbol name too long: ~A" name))
    (dotimes (i (length name)) (%mem-set8 (+ scratch i) (char-code (char name i))))
    (%mem-set8 (+ scratch (length name)) 0)
    (%resolve-name scratch)))

(defun %link-unit (bytes start)
  "Links the COFF object of a CLC unit at START in BYTES: its code goes to the DMA pool; returns the
address of its entry (its first external .text symbol)."
  (unless (= (%u16 bytes start) #x8664) (error "FASL member is not an x86-64 COFF object."))
  (unless (= (%u16 bytes (+ start 2)) 1) (error "FASL member has more than one section."))
  (let* ((symbols (+ start (%u32 bytes (+ start 8))))
         (symbol-count (%u32 bytes (+ start 12)))
         (strings (+ symbols (* 18 symbol-count)))
         (section (+ start 20))
         (size (%u32 bytes (+ section 16)))
         (raw (+ start (%u32 bytes (+ section 20))))
         (relocations (+ start (%u32 bytes (+ section 24))))
         (relocation-count (%u16 bytes (+ section 32)))
         (code (%dma-allocate (+ size 16)))
         (resolved (make-hash-table :test 'equal)))
    (when (zerop code) (error "The DMA pool is exhausted (~D bytes of code)." size))
    (dotimes (i size) (%mem-set8 (+ code i) (aref bytes (+ raw i))))
    (dotimes (k relocation-count)
      (let* ((r (+ relocations (* 10 k)))
             (place (+ code (%u32 bytes r)))
             (symbol (+ symbols (* 18 (%u32 bytes (+ r 4)))))
             (target (if (= (%u16 bytes (+ symbol 12)) 0)
                         (let ((name (%coff-symbol-name bytes symbol strings)))
                           (or (gethash name resolved)
                               (let ((address (%kernel-resolve name)))
                                 (when (zerop address) (error "FASL: unresolved symbol ~A" name))
                                 (setf (gethash name resolved) address))))
                         (+ code (%u32 bytes (+ symbol 8)))))
             (value (+ (%signed32 (%mem-ref32 place)) (- target (+ place 4)))))
        (unless (= (%u16 bytes (+ r 8)) 4) (error "FASL: unsupported relocation type ~D" (%u16 bytes (+ r 8))))
        (unless (<= (- (ash 1 31)) value (- (ash 1 31) 1)) (error "FASL: relocation out of range"))
        (%mem-set32 place (logand value #xFFFFFFFF))))
    (dotimes (k symbol-count (error "FASL member defines no external symbol."))
      (let ((symbol (+ symbols (* 18 k))))
        (when (and (= (%u16 bytes (+ symbol 12)) 1) (= (aref bytes (+ symbol 16)) 2))
          (return (+ code (%u32 bytes (+ symbol 8)))))))))

(defun %fasl-frames (bytes)
  "The (start . length) of each member of the bundle BYTES, checked."
  (let ((i 0) (n (length bytes)) (index 0) (frames '()))
    (loop (when (>= i n) (return (nreverse frames)))
          (unless (and (<= (+ i 16) n) (= (%u32 bytes i) #x3142464C)) (error "FASL: bad frame at ~D" i))
          (let ((length (%u32 bytes (+ i 4))))
            (unless (<= (+ i 16 length) n) (error "FASL: truncated member ~D" index))
            (unless (= (%u32 bytes (+ i 8)) index) (error "FASL: member ~D out of order" index))
            (unless (= (%crc32 bytes (+ i 16) (+ i 16 length)) (%u32 bytes (+ i 12)))
              (error "FASL: member ~D fails its CRC-32" index))
            (push (cons (+ i 16) length) frames)
            (setq i (+ i 16 length) index (+ index 1))))))

(defun fasl-bundle-bytes (members)
  "The bundle (FASL.md 11) of the MEMBERS, byte vectors."
  (let* ((total (reduce #'+ members :key (lambda (m) (+ 16 (length m)))))
         (out (make-array total :element-type '(unsigned-byte 8)))
         (i 0))
    (flet ((u32 (v) (dotimes (k 4) (setf (aref out i) (ldb (byte 8 (* 8 k)) v)) (setq i (+ i 1)))))
      (let ((index 0))
        (dolist (m members out)
          (u32 #x3142464C) (u32 (length m)) (u32 index) (u32 (%crc32 m))
          (replace out m :start1 i)
          (setq i (+ i (length m)) index (+ index 1)))))))

(defun fasload (filespec &key (verbose t))
  "Loads the native FASL FILESPEC from the volume in memory: links each member and runs its toplevel
forms.  Returns T."
  (let ((bytes (%file-bytes filespec)))
    (when (stringp bytes) (error "~A is not a native FASL." filespec))
    (%fasload-octets bytes)
    (when verbose (format t "~&DJOS: fasloaded ~A, ~D bytes~%" filespec (length bytes)))
    t))

(defun %fasload-octets (bytes)
  "Links each member of the native FASL BYTES and runs its toplevel forms."
  (dolist (frame (%fasl-frames bytes))
    (%call-unit-entry (%link-unit bytes (car frame)))))

(defun fasl-binary-equal (a b)
  "True when the files A and B on the volume in memory hold the same bytes."
  (let ((x (%file-bytes a)) (y (%file-bytes b)))
    (and (= (length x) (length y))
         (dotimes (i (length x) t)
           (unless (= (aref x i) (aref y i)) (return nil))))))

;;; ---- the Hyper-V synthetic keyboard (DRIVERS.md 7a): a VMBus client that opens the keyboard's
;;; channel and hands its inbound ring to the kernel, whose console polls it with COM1 and PS/2
;;; (GENERIC-INPUT-POLL).  The same steps as the OS session's driver (vmbus.lisp, DATA-DISK.md 8),
;;; written in Common Lisp: the SynIC with message slot 2 polled, INITIATE_CONTACT, the offers, a GPADL
;;; for the rings, OPENCHANNEL, then synth-kbd protocol 1.0.

(defvar %*hv-hypercall* 0 "The hypercall page.")
(defvar %*hv-input* 0 "The hypercall input page: a posted message is built at +16.")
(defvar %*hv-simp* 0 "The SynIC message page.")
(defvar %*hv-message* 0 "A copy of the last message received.")
(defvar %*hv-monitor* 0 "The two monitor pages.")
(defvar %*hv-connection* 0 "The connection ID for messages to the host.")
(defvar %*hv-next-gpadl* 1)
(defvar %*hv-keyboard* nil "The keyboard's offer, (child relid . connection ID), once seen.")
(defvar %*hv-offers* '()
  "The VMBus offers, each (class-octets child-relid connection-id sub-channel-index); class-octets is
the interface class GUID as its 16 bytes.")
(defvar %*hv-siefp* 0 "The SynIC event flags page (SIEFP).")
(defvar %*hv-keyboard-rings* nil "The synthetic keyboard's channel rings once it is attached.")
(defvar %*vmbus-state* :unknown "T once %VMBUS-START has connected, NIL if it could not.")

(defparameter %+vkbd-class+ '(#x6D #xAD #x12 #xF9 #x17 #x2B #xEA #x48 #xBD #x65 #xF9 #x27 #xA6 #x1C #x76 #x84)
  "The keyboard's interface class F912AD6D-2B17-48EA-BD65-F927A61C7684, as bytes.")

(defun %hv-msr (n) (+ #x40000000 n))
(defun %mem-set64 (a v) (%mem-set32 a (logand v #xFFFFFFFF)) (%mem-set32 (+ a 4) (logand (ash v -32) #xFFFFFFFF)))
(defun %mem-zero (a n) (dotimes (i n) (%mem-set8 (+ a i) 0)))
(defun %mem-move (to from n) (dotimes (i n) (%mem-set8 (+ to i) (%mem-ref8 (+ from i)))))

(defun %hv-page (bytes)
  (let ((a (%dma-allocate bytes)))
    (when (zerop a) (error "The DMA pool is exhausted."))
    a))

(defun %hyperv-p ()
  "True on a Microsoft hypervisor with the SynIC and hypercall MSRs."
  (and (logbitp 31 (%cpuid 1 0 2))
       (= (%cpuid #x40000000 0 1) #x7263694D)        ; "Micr"
       (= (%cpuid #x40000000 0 2) #x666F736F)        ; "osof"
       (= (%cpuid #x40000000 0 3) #x76482074)        ; "t Hv"
       (= (%cpuid #x40000001 0 0) #x31237648)        ; "Hv#1"
       (= (logand (%cpuid #x40000003 0 0) 36) 36)))

(defun %hv-hardware ()
  "The guest OS ID, the hypercall page and the SynIC (SINT2 unmasked, polled); true if the hypercall
page is enabled."
  (setq %*hv-hypercall* (%hv-page 4096) %*hv-input* (%hv-page 4096) %*hv-simp* (%hv-page 4096)
        %*hv-message* (%hv-page 4096) %*hv-monitor* (%hv-page 8192))
  (let ((siefp (%hv-page 4096)))
    (setq %*hv-siefp* siefp)
    (%wrmsr (%hv-msr 1) 0 0)
    (%wrmsr (%hv-msr 0) #xC4000000 1)                 ; open source, OS type #x44 ("D")
    (%wrmsr (%hv-msr 1) 0 (logior %*hv-hypercall* 1))
    (%wrmsr (%hv-msr 128) 0 0)                        ; SCONTROL off while set up
    (%wrmsr (%hv-msr 131) 0 (logior %*hv-simp* 1))    ; SIMP
    (%wrmsr (%hv-msr 130) 0 (logior siefp 1))         ; SIEFP
    (%wrmsr (%hv-msr 146) 0 (logior 48 (ash 1 17)))   ; SINT2: vector #x30, auto-EOI
    (%wrmsr (%hv-msr 128) 0 1)
    (logbitp 0 (%rdmsr-lo (%hv-msr 1)))))

(defun %hv-message-start (type)
  (let ((p (+ %*hv-input* 16))) (%mem-zero p 240) (%mem-set32 p type) p))

(defun %hv-post (connection size)
  "HvPostMessage of the message built at the input page + 16: its status (0 = success)."
  (let ((in %*hv-input*) (status 19))
    (%mem-set32 in connection) (%mem-set32 (+ in 4) 0) (%mem-set32 (+ in 8) 1) (%mem-set32 (+ in 12) size)
    (dotimes (i 100 status)
      (setq status (%hypercall %*hv-hypercall* 92 in 0))
      (unless (= status 19) (return status)))))

(defun %hv-receive ()
  "The next VMBus message (SIMP slot 2) copied to %*HV-MESSAGE*: its type, or 0 after a second."
  (let ((slot (+ %*hv-simp* 512))
        (deadline (+ (get-internal-real-time) internal-time-units-per-second)))
    (loop (unless (zerop (%mem-ref32 slot)) (return))
          (when (> (get-internal-real-time) deadline) (return-from %hv-receive 0)))
    (let ((pending (logand (%mem-ref8 (+ slot 5)) 1)))
      (%mem-move %*hv-message* (+ slot 16) 240)
      (%mem-set32 slot 0)
      (%mfence)
      (when (= pending 1) (%wrmsr (%hv-msr 132) 0 0))  ; EOM: deliver the next one
      (%mem-ref32 %*hv-message*))))

(defun %hv-expect (type)
  "Waits for a message of TYPE, noting the keyboard's offer if one arrives meanwhile; T or NIL."
  (loop (let ((got (%hv-receive)))
          (cond ((= got type) (return t))
                ((= got 0) (return nil))
                ((= got 1)                                 ; OFFERCHANNEL
                 (let ((m %*hv-message*))
                   (push (list (loop for i from 8 below 24 collect (%mem-ref8 (+ m i)))
                               (%mem-ref32 (+ m 184)) (%mem-ref32 (+ m 192)) (%mem-ref16 (+ m 180)))
                         %*hv-offers*)
                   (when (and (loop for b in %+vkbd-class+ for i from 8 always (= (%mem-ref8 (+ m i)) b))
                              (zerop (%mem-ref16 (+ m 180))))
                     (setq %*hv-keyboard* (cons (%mem-ref32 (+ m 184)) (%mem-ref32 (+ m 192)))))))))))

(defun %hv-contact (version)
  "INITIATE_CONTACT for VERSION: T if accepted, NIL if refused, :NONE if nothing answers."
  (let ((p (%hv-message-start 14)))
    (%mem-set32 (+ p 8) version)
    (%mem-set8 (+ p 16) 2)                                 ; message SINT
    (%mem-set64 (+ p 24) %*hv-monitor*)
    (%mem-set64 (+ p 32) (+ %*hv-monitor* 4096))
    (cond ((/= (%hv-post 4 40) 0) :none)
          ((not (%hv-expect 15)) :none)
          ((zerop (%mem-ref8 (+ %*hv-message* 8))) nil)
          (t (setq %*hv-connection* (%mem-ref32 (+ %*hv-message* 12))) t))))

(defun %hv-connect ()
  (let ((versions '(#x50003 #x50002 #x50001 #x50000)))
    (flet ((try () (dolist (v versions nil)
                     (let ((r (%hv-contact v)))
                       (when (eq r :none) (return :none))
                       (when r (return t))))))
      (let ((r (try)))
        (cond ((eq r t) t)
              ((eq r :none) nil)
              (t (%hv-message-start 16) (%hv-post 4 8) (%hv-expect 17)   ; UNLOAD, then again
                 (eq (try) t)))))))

(defun %hv-gpadl (relid address pages)
  "A GPADL for PAGES pages at ADDRESS: its handle, or 0."
  (let ((handle %*hv-next-gpadl*) (p (%hv-message-start 8)) (first (min pages 26)) (k 0) (number 0))
    (incf %*hv-next-gpadl*)
    (%mem-set32 (+ p 8) relid)
    (%mem-set32 (+ p 12) handle)
    (%mem-set16 (+ p 16) (+ 8 (* 8 pages)))
    (%mem-set16 (+ p 18) 1)
    (%mem-set32 (+ p 20) (* pages 4096))
    (loop while (< k first) do (%mem-set64 (+ p 28 (* 8 k)) (+ (ash address -12) k)) (incf k))
    (%hv-post %*hv-connection* (+ 28 (* 8 first)))
    (loop while (< k pages)
          do (let ((b (%hv-message-start 9)) (j 0))
               (%mem-set32 (+ b 8) number)
               (%mem-set32 (+ b 12) handle)
               (loop while (and (< j 28) (< k pages))
                     do (%mem-set64 (+ b 16 (* 8 j)) (+ (ash address -12) k)) (incf j) (incf k))
               (%hv-post %*hv-connection* (+ 16 (* 8 j)))
               (incf number)))
    (if (and (%hv-expect 10)
             (= (%mem-ref32 (+ %*hv-message* 12)) handle)
             (zerop (%mem-ref32 (+ %*hv-message* 16))))
        handle
        0)))

(defun %hv-open (relid)
  "Opens channel RELID with rings of 1 + 16 pages each way: the address of the rings, or NIL."
  (let* ((rings (%hv-page (* 34 4096))) (handle (%hv-gpadl relid rings 34)))
    (unless (zerop handle)
      (let ((p (%hv-message-start 5)))
        (%mem-set32 (+ p 8) relid)
        (%mem-set32 (+ p 12) relid)
        (%mem-set32 (+ p 16) handle)
        (%mem-set32 (+ p 24) 17)                            ; the inbound ring's page offset
        (%mem-set32 (+ rings (* 17 4096) 8) 1)              ; inbound interrupt mask: polled
        (%hv-post %*hv-connection* 148)
        (and (%hv-expect 6) (zerop (%mem-ref32 (+ %*hv-message* 16))) rings)))))

(defun %vkbd-negotiate (rings connection)
  "Sends the synth-kbd protocol request for version 1.0 and waits for the response: T if accepted."
  (let* ((out rings) (data (+ out 4096)) (w (%mem-ref32 out)) (in (+ rings (* 17 4096))))
    (unless (zerop w) (return-from %vkbd-negotiate nil))   ; a fresh ring: the packet cannot wrap
    ;; in-band data, payload at 16, 24 bytes, completion requested, transaction 1; then the trailer
    (%mem-set16 data 6) (%mem-set16 (+ data 2) 2) (%mem-set16 (+ data 4) 3) (%mem-set16 (+ data 6) 1)
    (%mem-set64 (+ data 8) 1)
    (%mem-set32 (+ data 16) 1)                              ; protocol request
    (%mem-set32 (+ data 20) #x10000)                        ; version 1.0
    (%mem-set64 (+ data 24) 0)
    (%mfence)
    (%mem-set32 out 32)
    (%mfence)
    (%hypercall-fast %*hv-hypercall* (+ 93 (ash 1 16)) connection)   ; HvSignalEvent
    (let ((deadline (+ (get-internal-real-time) (* 2 internal-time-units-per-second))))
      (loop (let ((read (%mem-ref32 (+ in 4))))
              (cond ((/= read (%mem-ref32 in))
                     (let* ((packet (+ in 4096 read))
                            (message (+ packet (* 8 (%mem-ref16 (+ packet 2)))))
                            (next (logand (+ read (* 8 (%mem-ref16 (+ packet 4))) 8) 65535)))
                       (when (and (<= (+ read 64) 65536)  ; early packets lie in one piece
                                  (= (%mem-ref16 packet) 6) (= (%mem-ref32 message) 2))
                         (%mem-set32 (+ in 4) next)
                         (return (logbitp 0 (%mem-ref32 (+ message 4)))))
                       (%mem-set32 (+ in 4) next)))
                    ((> (get-internal-real-time) deadline) (return nil))))))))

(defun %vmbus-start ()
  "Under Hyper-V, connects to the VMBus once (the hypercall page, the SynIC, INITIATE_CONTACT) and
collects the offers in %*HV-OFFERS*; T if connected.  Elsewhere, or when it fails, NIL."
  (when (eq %*vmbus-state* :unknown)
    (setq %*vmbus-state*
          (handler-case
              (and (%hyperv-p)
                   (cond ((not (%hv-hardware)) (write-line "DJOS: VMBus: the hypercall page was not enabled") nil)
                         ((not (%hv-connect)) (write-line "DJOS: VMBus: no connection") nil)
                         (t (setq %*hv-keyboard* nil %*hv-offers* '())
                            (%hv-message-start 3)                ; REQUESTOFFERS, then ALLOFFERS_DELIVERED
                            (%hv-post %*hv-connection* 8)
                            (%hv-expect 4)
                            (setq %*hv-offers* (nreverse %*hv-offers*))
                            t)))
            (error (e) (format t "~&DJOS: VMBus: ~A~%" e) nil))))
  %*vmbus-state*)

(defun %vmbus-keyboard-start ()
  "Under Hyper-V, opens the synthetic keyboard and hands it to the console; a no-op elsewhere.
Never signals: the listener goes on with COM1 whatever happens."
  (handler-case
      (when (%vmbus-start)
        (let ((rings (and %*hv-keyboard* (%hv-open (car %*hv-keyboard*)))))
          (cond ((null %*hv-keyboard*) (write-line "DJOS: VMBus: no keyboard offered"))
                ((null rings) (write-line "DJOS: VMBus: the keyboard channel did not open"))
                ((not (%vkbd-negotiate rings (cdr %*hv-keyboard*)))
                 (write-line "DJOS: VMBus keyboard: protocol 1.0 was refused"))
                (t (%vkbd-attach (+ rings (* 17 4096)) 65535)
                   (setq %*hv-keyboard-rings* rings)
                   (write-line "DJOS: VMBus keyboard ready")))))
    (error (e) (format t "~&DJOS: VMBus keyboard: ~A~%" e))))

(defun %console-interrupts-start ()
  "Routes COM1's interrupt (ISA IRQ 4) through the I/O APIC to a vector of its own and has the UART
interrupt when a byte arrives (D47; HAL.md 6.3, DRIVERS.md 5); the vector, or 0 without a scheduler
or an I/O APIC.  The I/O APIC and IRQ 4's GSI come from the MADT (acpi.lisp, D51); without one, the
I/O APIC is taken to be at #xFEC00000 with IRQ 4 on its pin 4, as on QEMU's q35 and Hyper-V."
  (when (and (zerop %*console-vector*) (plusp (%interrupt-field 72)))
    (let ((vector (%allocate-vector)))
      (when (and (plusp vector)
                 (if (madt)
                     (%route-isa-irq 4 vector)
                     (let* ((ioapic (%map-mmio #xFEC00000 4096))
                            (version (progn (%mem-set32 ioapic 1) (%mem-ref32 (+ ioapic 16)))))
                       (when (and (/= version #xFFFFFFFF) (> (logand (ash version -16) #xFF) 4))
                         (%mem-set32 ioapic #x19)
                         (%mem-set32 (+ ioapic 16) (ash (%mem-ref32 (+ (%interrupt-field 192) #x10)) 24))
                         ;; fixed, physical, active high, edge, unmasked
                         (%mem-set32 ioapic #x18) (%mem-set32 (+ ioapic 16) vector)
                         t))))
        (%io-out8 #x3FC (logior (%io-in8 #x3FC) 8))          ; MCR.OUT2 gates the UART's IRQ line
        (%io-out8 #x3F9 1)                                   ; IER: received data available
        (setq %*console-vector* vector))))
  %*console-vector*)

(defvar %*keyboard-routed* nil
  "True once the i8042's IRQ 1 counts on the console's vector (%KEYBOARD-INTERRUPTS-START).")

(defun %i8042-wait (bit set)
  "Waits (bounded) until bit BIT of the i8042's status register is SET (T) or clear (NIL); true if it was."
  (dotimes (i 100000 nil)
    (when (eq (logbitp bit (%io-in8 #x64)) set) (return t))))

(defun %keyboard-interrupts-start ()
  "Has the keyboards interrupt on the console's vector, so a key wakes the thread reading the
console as COM1 does (D47; DRIVERS.md 5, 7a).  The Hyper-V synthetic keyboard: its channel's inbound
ring is unmasked, so the host signals SINT2 when it adds a packet, and SINT2 is delivered on the
console's vector; the reader clears the channel's event flag before each poll (D54).  The i8042: ISA IRQ 1 is routed through the MADT (D51) and the keyboard
interrupt bit of its command byte is set.  Without COM1's vector, or a keyboard, nothing happens.
:VMBUS or T if routed."
  (when (and (not %*keyboard-routed*) (plusp %*console-vector*) %*hv-keyboard-rings*)
    ;; the keyboard channel's event flag in SINT2's flags (the SIEFP page, 256 bytes per SINT)
    (let ((relid (car %*hv-keyboard*)))
      (setq %*console-event-flag* (cons (+ %*hv-siefp* 512 (* 4 (floor relid 32))) (ash 1 (mod relid 32)))))
    (%mem-set32 (+ %*hv-keyboard-rings* (* 17 4096) 8) 0)  ; inbound interrupt mask: signal us
    (%mfence)
    (%wrmsr (%hv-msr 146) 0 (logior %*console-vector* (ash 1 17)))   ; SINT2: the vector, auto-EOI
    (setq %*keyboard-routed* :vmbus))
  (when (and (not %*keyboard-routed*) (plusp %*console-vector*) (madt) (/= (%io-in8 #x64) #xFF))
    (loop repeat 16 while (logbitp 0 (%io-in8 #x64)) do (%io-in8 #x60))   ; pending bytes
    (when (and (%i8042-wait 1 nil) (progn (%io-out8 #x64 #x20) (%i8042-wait 0 t)))
      (let ((config (%io-in8 #x60)))
        (when (and (%route-isa-irq 1 %*console-vector*) (%i8042-wait 1 nil))
          (%io-out8 #x64 #x60)
          (when (%i8042-wait 1 nil)
            (%io-out8 #x60 (logior config 1))        ; bit 0: IRQ 1 on keyboard data; translation kept
            (setq %*keyboard-routed* t))))))
  %*keyboard-routed*)

(defun quit ()
  "Leaves the listener."
  (throw '%listener-quit nil))

(defun listener ()
  "The read-eval-print loop on the console (COM1; streams.lisp): reads a form, evaluates it in
COMMON-LISP-USER and prints its values, until (QUIT) or end of file.  An error is reported and the
loop goes on.  Sets *, ** and *** and +, ++ and +++."
  (%vmbus-keyboard-start)
  (%console-enable-input)
  (%console-interrupts-start)
  (%keyboard-interrupts-start)
  ;; the disks' FAT32 volumes (fat.lisp, D50), unmounted again when the listener ends
  (when (fboundp 'mount-disks)
    (handler-case (funcall 'mount-disks)
      (error (e) (format t "~&DJOS: mounting the disks: ~A~%" e))))
  (format t "~&DJOS listener: ~A ~A; (quit) leaves.~%" (lisp-implementation-type) (lisp-implementation-version))
  (let ((*package* (find-package "COMMON-LISP-USER")) (eof (list nil)))
    (catch '%listener-quit
      (loop
        (fresh-line)
        (write-string "* ")
        (handler-case
            (let ((form (read *standard-input* nil eof)))
              (when (eq form eof) (return))
              (let ((values (multiple-value-list (eval form))))
                (setq +++ ++ ++ + + form *** ** ** * * (car values))
                (if values
                    (dolist (v values) (fresh-line) (prin1 v))
                    (progn (fresh-line) (write-string ";; No values")))))
          (error (e)
            (setq %*console-line* nil)
            (fresh-line)
            (format t ";; error: ~A" e)))))
    (fresh-line)
    (when (fboundp 'unmount)
      (handler-case (funcall 'unmount)
        (error (e) (format t "~&DJOS: unmounting: ~A~%" e))))
    (write-line "DJOS: listener done")
    t))

(import '(cold-boot load-warm-modules fasload fasl-binary-equal listener quit) "COMMON-LISP-USER")
