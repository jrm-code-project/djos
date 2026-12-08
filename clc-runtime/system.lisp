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
  "The CRC-32 of COUNT bytes of memory at ADDRESS, read in place."
  (let ((table (%crc-table)) (c #xFFFFFFFF))
    (dotimes (i count)
      (setq c (logxor (svref table (logand (logxor c (%mem-ref8 (+ address i))) 255)) (ash c -8))))
    (logxor c #xFFFFFFFF)))

(defun %crc32 (bytes &optional (start 0) (end (length bytes)))
  (let ((table (%crc-table)) (c #xFFFFFFFF))
    (do ((i start (+ i 1))) ((>= i end))
      (setq c (logxor (svref table (logand (logxor c (aref bytes i)) 255)) (ash c -8))))
    (logxor c #xFFFFFFFF)))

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
  (setf (gethash (%file-key filespec) %*files*) (cons bytes (setq %*file-clock* (+ %*file-clock* 1))))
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
    (dolist (frame (%fasl-frames bytes))
      (%call-unit-entry (%link-unit bytes (car frame))))
    (when verbose (format t "~&DJOS: fasloaded ~A, ~D bytes~%" filespec (length bytes)))
    t))

(defun fasl-binary-equal (a b)
  "True when the files A and B on the volume in memory hold the same bytes."
  (let ((x (%file-bytes a)) (y (%file-bytes b)))
    (and (= (length x) (length y))
         (dotimes (i (length x) t)
           (unless (= (aref x i) (aref y i)) (return nil))))))

(defun quit ()
  "Leaves the listener."
  (throw '%listener-quit nil))

(defun listener ()
  "The read-eval-print loop on the console (COM1; streams.lisp): reads a form, evaluates it in
COMMON-LISP-USER and prints its values, until (QUIT) or end of file.  An error is reported and the
loop goes on.  Sets *, ** and *** and +, ++ and +++."
  (%console-enable-input)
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
    (write-line "DJOS: listener done")
    t))

(import '(cold-boot load-warm-modules fasload fasl-binary-equal listener quit) "COMMON-LISP-USER")
