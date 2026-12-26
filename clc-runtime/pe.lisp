;;; -*- mode: lisp; -*-
;;; PE images (D214): what loading a PE32+ file for x86-64 takes, wherever it will run.  NT drivers (nt.lisp) go
;;; to a memory region, Win32 programs and DLLs (win32-run.lisp) to ring 3.  Both parse the file (PARSE-PE), lay
;;; it out as an octet vector with everything at its RVA (LAY-OUT-PE), move it to the address where it will run
;;; (RELOCATE-PE) and put its imports' addresses into it (BIND-PE-IMPORTS), all in that vector, then copy the
;;; vector there and give each part its rights (FOR-EACH-PE-MAPPING).  Whatever is wrong with the file is an
;;; OBJECT-FILE-ERROR, which says what but not of which file: that the loader adds.
;;;
;;; An RVA is an address less the image's base: here, an index into the laid-out image.
;;;
;;; ELF files have elf.lisp; what the two formats share, segments and their errors among it, is in object-files.lisp
;;; (D215).
;;;
;;; Portable Common Lisp: the host loads this file into DJOS-PE after object-files.lisp (clc-pe.lisp).

(in-package "DJOS-SYSTEM")

(defconstant +pe-relocations-stripped+ 1 "The file header's flag that the image can only run at its preferred base.")
(defconstant +pe-dll+ #x2000 "The file header's flag that the image is a DLL.")

(defconstant +pe-export-directory+ 0 "The data directory of an image's exports.")
(defconstant +pe-import-directory+ 1 "The data directory of an image's imports.")
(defconstant +pe-resource-directory+ 2 "The data directory of an image's resources.")
(defconstant +pe-exception-directory+ 3 "The data directory of an image's function table, for unwinding.")
(defconstant +pe-relocation-directory+ 5 "The data directory of an image's base relocations.")
(defconstant +pe-tls-directory+ 9 "The data directory of an image's thread-local storage.")

;;; ---- the headers

(defstruct (pe (:conc-name pe/) (:predicate pe?) (:copier nil))
  "The headers of a PE file: the address it prefers, its size in memory and its headers' size, the multiples that its
sections start at in memory and in the file, the RVA of its
entry point (0 when it has none), its flags, the stack that a program asks for, its sections, FILE-SEGMENTs whose
addresses are RVAs, and its data directories, a list of (rva . size)."
  (preferred-base nil :read-only t) (size nil :read-only t) (headers-size nil :read-only t)
  (section-alignment nil :read-only t) (file-alignment nil :read-only t)
  (entry-rva nil :read-only t) (subsystem nil :read-only t) (characteristics nil :read-only t)
  (stack-bytes nil :read-only t) (sections nil :read-only t) (directories nil :read-only t))

(defun pe-protection (characteristics)
  "The rights, as in a FILE-SEGMENT, that a section's CHARACTERISTICS ask for; code may always be read."
  (let ((rights (flag-rights characteristics #x40000000 #x80000000 #x20000000)))
    (if (logtest rights 4) (logior rights 1) rights)))

(defun parse-pe-section (octets at)
  "The section whose header is at AT of OCTETS, a FILE-SEGMENT whose address is an RVA.  A section that gives no size has
its file's; its bytes in the file may fill the last page of its size, no more."
  (let* ((virtual-size (little-endian-u32 octets (+ at 8))) (raw-size (little-endian-u32 octets (+ at 16)))
         (size (if (zerop virtual-size) raw-size virtual-size)))
    (make-file-segment (format nil "section ~A" (zero-terminated-string octets at (+ at 8)))
                       (little-endian-u32 octets (+ at 12)) size
                       (little-endian-u32 octets (+ at 20)) (min raw-size (page-up size))
                       (pe-protection (little-endian-u32 octets (+ at 36))))))

(defun parse-pe (octets)
  "The headers of OCTETS, a PE32+ file for x86-64, as a PE; an OBJECT-FILE-ERROR for anything else."
  (unless (and (> (length octets) #x40) (= (u16 octets 0) #x5A4D))
    (object-file-fail "not a PE file (no MZ header)"))
  (let* ((header (little-endian-u32 octets #x3C)) (optional (+ header 24)))
    (unless (and (< optional (length octets)) (= (little-endian-u32 octets header) #x4550))
      (object-file-fail "not a PE file (no PE signature)"))
    (let* ((machine (u16 octets (+ header 4)))
           (table (+ optional (u16 octets (+ header 20))))
           (table-end (+ table (* 40 (u16 octets (+ header 6))))))
      (unless (= machine #x8664) (object-file-fail "machine ~X, not x86-64" machine))
      (unless (<= (max table-end (+ optional 112)) (length octets)) (object-file-fail "its headers are cut short"))
      (unless (= (u16 octets optional) #x20B)
        (object-file-fail "optional header magic ~X, not PE32+" (u16 octets optional)))
      (let ((directories-end (+ optional 112 (* 8 (min 16 (little-endian-u32 octets (+ optional 108)))))))
        (unless (<= directories-end (length octets)) (object-file-fail "its headers are cut short"))
        (make-pe
         :preferred-base (u64 octets (+ optional 24))
         :size (little-endian-u32 octets (+ optional 56))
         :headers-size (little-endian-u32 octets (+ optional 60))
         :section-alignment (little-endian-u32 octets (+ optional 32))
         :file-alignment (little-endian-u32 octets (+ optional 36))
         :entry-rva (little-endian-u32 octets (+ optional 16))
         :subsystem (u16 octets (+ optional 68))
         :characteristics (u16 octets (+ header 22))
         :stack-bytes (u64 octets (+ optional 72))
         :sections (let next ((at table) (sections '()))
                     (if (< at table-end)
                         (next (+ at 40) (cons (parse-pe-section octets at) sections))
                         (nreverse sections)))
         :directories (let next ((at (+ optional 112)) (directories '()))
                        (if (< at directories-end)
                            (next (+ at 8) (cons (cons (little-endian-u32 octets at) (little-endian-u32 octets (+ at 4)))
                                                 directories))
                            (nreverse directories))))))))

(defun pe-directory (pe index)
  "The RVA and the size of data directory INDEX of PE, one of the +PE-...-DIRECTORY+ constants, or NIL when PE has
none."
  (destructuring-bind (rva . size) (or (nth index (pe/directories pe)) '(0 . 0))
    (if (zerop rva) nil (values rva size))))

(defun pe-dll? (pe)
  "Whether PE is a DLL, not a program."
  (logtest (pe/characteristics pe) +pe-dll+))

;;; ---- the image

(defun lay-out-pe (octets pe)
  "The image of the file OCTETS, whose headers are PE: an octet vector with the headers and each section at its
RVA, and zeros elsewhere."
  (let ((image (make-array (pe/size pe) :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace image octets :end2 (min (length octets) (pe/headers-size pe)))
    (dolist (section (pe/sections pe) image)
      (check-file-segment section octets (length image) "the image")
      (let ((offset (file-segment/offset section)) (bytes (file-segment/file-size section)))
        (when (plusp bytes)
          (replace image octets :start1 (file-segment/address section) :start2 offset :end2 (+ offset bytes)))))))

(defun for-each-pe-mapping (pe receiver)
  "Call RECEIVER with the start and end RVAs, of whole pages, and the rights (PE-PROTECTION) of PE's headers, which
may only be read, and of each section that takes any memory."
  (funcall receiver 0 (page-up (pe/headers-size pe)) 1)
  (dolist (section (pe/sections pe))
    (multiple-value-bind (start end) (file-segment-pages section)
      (when (< start end) (funcall receiver start end (file-segment/rights section))))))

;;; ---- base relocations

(defun relocate-pe-block (image page start end delta)
  "Add DELTA to the addresses in IMAGE that the relocations from START to END of it, for the page at RVA PAGE, name."
  (let next ((at start))
    (when (< (1+ at) end)
      (let* ((entry (u16 image at)) (type (ash entry -12)) (place (+ page (logand entry #xFFF))))
        (flet ((check-place (bytes)
                 (when (> (+ place bytes) (length image)) (object-file-fail "a base relocation at ~X, outside the image" place))))
          (case type
            (0)                         ; IMAGE_REL_BASED_ABSOLUTE: padding
            (3 (check-place 4)
             (put-u32 image place (ldb (byte 32 0) (+ (little-endian-u32 image place) delta))))
            (10 (check-place 8)
             (put-u64 image place (ldb (byte 64 0) (+ (u64 image place) delta))))
            (t (object-file-fail "base relocation type ~D" type))))
        (next (+ at 2))))))

(defun relocate-pe (image pe base)
  "Change the addresses in IMAGE, PE laid out, for running at BASE instead of where it prefers to.  An image
without a relocation table holds no address to change, as a DLL or a driver whose code does not depend on where
it is, unless its header says that the table was stripped: then it only runs where it prefers to, and this is a
OBJECT-FILE-ERROR."
  (let ((delta (- base (pe/preferred-base pe))))
    (unless (zerop delta)
      (multiple-value-bind (rva size) (pe-directory pe +pe-relocation-directory+)
        (cond ((and rva (plusp size))
               (let ((end (min (+ rva size) (length image))))
                 (let next ((block rva))
                   (when (< block end)
                     (let ((bytes (if (<= (+ block 8) end) (little-endian-u32 image (+ block 4)) (- end block))))
                       (unless (and (>= bytes 8) (<= (+ block bytes) end))
                         (object-file-fail "a base relocation block of ~D bytes" bytes))
                       (relocate-pe-block image (little-endian-u32 image block) (+ block 8) (+ block bytes) delta)
                       (next (+ block bytes)))))))
              ((logtest (pe/characteristics pe) +pe-relocations-stripped+)
               (object-file-fail "its relocations were stripped, so it runs only at ~X, not at ~X" (pe/preferred-base pe) base)))))))

;;; ---- imports

(defun for-each-pe-library (image pe receiver)
  "Call RECEIVER with the name of each DLL that PE, laid out as IMAGE, imports from, and the RVAs of the table that
names its imports and of the one that their addresses go into."
  (let ((rva (pe-directory pe +pe-import-directory+)))
    (when rva
      (let next ((descriptor rva))
        (let ((names (little-endian-u32 image descriptor)) (library (little-endian-u32 image (+ descriptor 12)))
              (addresses (little-endian-u32 image (+ descriptor 16))))
          (unless (zerop library)
            (funcall receiver (zero-terminated-string image library) (if (zerop names) addresses names) addresses)
            (next (+ descriptor 20))))))))

(defun for-each-pe-import (image names receiver)
  "Call RECEIVER with the index and the import, a name or an ordinal, of each entry of IMAGE's table at RVA NAMES."
  (let next ((index 0))
    (let ((entry (u64 image (+ names (* 8 index)))))
      (unless (zerop entry)
        (funcall receiver index (if (logbitp 63 entry) (logand entry #xFFFF) (zero-terminated-string image (+ (logand entry #x7FFFFFFF) 2))))
        (next (1+ index))))))

(defun bind-pe-imports (image pe resolver)
  "Put the address of each import of PE into IMAGE, PE laid out.  RESOLVER is called with each DLL's name, in the
file's order, and returns a function from an import, a name or an ordinal, to its address, or to NIL when the DLL
has no such export; or it returns NIL when there is no such DLL.  Returns the imports, ((dll . import) . address);
an OBJECT-FILE-ERROR names all that are missing."
  (let ((bound '()) (missing '()))
    (for-each-pe-library image pe
      (lambda (library names addresses)
        (let ((resolve (funcall resolver library)))
          (if resolve
              (for-each-pe-import image names
                (lambda (index import)
                  (let ((address (funcall resolve import)))
                    (cond (address (put-u64 image (+ addresses (* 8 index)) address)
                                   (push (cons (cons library import) address) bound))
                          (t (push (format nil "~A!~:[#~D~;~A~]" library (stringp import) import) missing))))))
              (push (format nil "~A (the DLL)" library) missing)))))
    (when missing (object-file-fail "missing import~P ~{~A~^, ~}" (length missing) (reverse missing)))
    (nreverse bound)))

;;; ---- exports

(defun for-each-pe-export (image pe receiver)
  "Call RECEIVER with each export of PE, laid out as IMAGE, and its target: first by ordinal, then by name, so that
a named one comes twice.  The target is an RVA, or for a forwarded export, whose address lies in the export
directory itself, the text there, which names the export of another DLL that it stands for (PARSE-PE-FORWARDER)."
  (multiple-value-bind (rva size) (pe-directory pe +pe-export-directory+)
    (when rva
      (let ((first-ordinal (little-endian-u32 image (+ rva 16))) (functions (little-endian-u32 image (+ rva 28)))
            (names (little-endian-u32 image (+ rva 32))) (indices (little-endian-u32 image (+ rva 36))))
        (flet ((receive (export index)
                 "Call RECEIVER with EXPORT and the target at INDEX of the table of functions, unless that is unused."
                 (let ((target (little-endian-u32 image (+ functions (* 4 index)))))
                   (unless (zerop target)
                     (funcall receiver export
                              (if (and (<= rva target) (< target (+ rva size))) (zero-terminated-string image target) target))))))
          (dotimes (index (little-endian-u32 image (+ rva 20))) (receive (+ first-ordinal index) index))
          (dotimes (k (little-endian-u32 image (+ rva 24)))
            (receive (zero-terminated-string image (little-endian-u32 image (+ names (* 4 k)))) (u16 image (+ indices (* 2 k))))))))))

(defun parse-pe-forwarder (text)
  "The DLL and the export, a name or an ordinal, that a forwarded export's TEXT names: \"DLL.NAME\" or
\"DLL.#ORDINAL\", where the DLL's name may have an extension; NIL and NIL when it is neither."
  (let* ((dot (position #\. text :from-end t))
         (library (and dot (subseq text 0 dot))) (name (and dot (subseq text (1+ dot))))
         (export (if (and name (plusp (length name)) (char= (char name 0) #\#))
                     (parse-integer name :start 1 :junk-allowed t)
                     name)))
    (if export (values library export) (values nil nil))))

;;; ---- executable images: a kernel that carries an image as a section (D100)

(defun pe-file-offset-rva (pe offset)
  "The RVA of the byte at OFFSET of the file whose headers are PE, or NIL when it is in no section."
  (let ((section (find-if (lambda (section)
                            (let ((start (file-segment/offset section)))
                              (and (<= start offset) (< offset (+ start (file-segment/file-size section))))))
                          (pe/sections pe))))
    (and section (+ (file-segment/address section) (- offset (file-segment/offset section))))))

(defun executable-kernel (kernel image-length)
  "KERNEL, the octets of a listener kernel's PE file, made the start of an executable image (D100): one more section,
.djcore, of IMAGE-LENGTH bytes at the file's end, and the kernel's :PE-CORE descriptor filled in with the distance from
it to that section and its length.  The kernel then boots that section as its image.  The caller writes the image after
these octets, and then as many zeros as the second value says, which fill the section to the file's alignment.  The
target saves itself with this and the host builds image disks with it."
  (let* ((pe (parse-pe kernel))
         (header (little-endian-u32 kernel #x3C)) (optional (+ header 24)) (section-count (length (pe/sections pe)))
         (section (+ optional (u16 kernel (+ header 20)) (* 40 section-count))) ; the new section's header
         (rva (round-up (pe/size pe) (pe/section-alignment pe)))
         (raw-size (round-up image-length (pe/file-alignment pe)))
         (magic (search (map '(vector (unsigned-byte 8)) #'char-code #.djos-constants:+pe-core-magic+) kernel))
         (descriptor (and magic (+ magic 16))) (descriptor-rva (and descriptor (pe-file-offset-rva pe descriptor)))
         (out (copy-seq kernel)))
    (unless descriptor (error "This kernel has no image section descriptor (only listener kernels do)."))
    (unless descriptor-rva (error "The image section descriptor is in no section."))
    (unless (and (zerop (u64 kernel descriptor)) (zerop (u64 kernel (+ descriptor 8))))
      (error "The kernel's own file is an executable image already."))
    (unless (<= (+ section 40) (pe/headers-size pe))
      (error "The kernel's PE headers have no room for another section."))
    (unless (zerop (mod (length kernel) (pe/file-alignment pe)))
      (error "The kernel's file does not end at its file alignment."))
    (put-u64 out descriptor (- rva descriptor-rva))
    (put-u64 out (+ descriptor 8) image-length)
    (replace out (map 'vector #'char-code ".djcore") :start1 section)
    (put-u32 out (+ section 8) image-length)
    (put-u32 out (+ section 12) rva)
    (put-u32 out (+ section 16) raw-size)
    (put-u32 out (+ section 20) (length kernel))
    (put-u32 out (+ section 36) #x40000040) ; initialized data, readable
    (put-u16 out (+ header 6) (1+ section-count))
    (put-u32 out (+ optional 8) (+ (little-endian-u32 kernel (+ optional 8)) raw-size)) ; SizeOfInitializedData
    (put-u32 out (+ optional 56) (+ rva (round-up image-length (pe/section-alignment pe)))) ; SizeOfImage
    (values out (- raw-size image-length))))
