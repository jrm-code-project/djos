;;; -*- mode: lisp; -*-
;;; PE images (D214): what loading a PE32+ file for x86-64 takes, wherever it will run.  NT drivers (nt.lisp) go
;;; to a memory region, Win32 programs and DLLs (win32-run.lisp) to ring 3.  Both parse the file (PARSE-PE), lay
;;; it out as an octet vector with everything at its RVA (LAY-OUT-PE), move it to the address where it will run
;;; (RELOCATE-PE) and put its imports' addresses into it (BIND-PE-IMPORTS), all in that vector, then copy the
;;; vector there and give each part its rights (FOR-EACH-PE-MAPPING).  Whatever is wrong with the file is a
;;; PE-ERROR, which says what but not of which file: that the loader adds.
;;;
;;; An RVA is an address less the image's base: here, an index into the laid-out image.
;;;
;;; Portable Common Lisp: the host loads this file into DJOS-PE after bytes.lisp (clc-pe.lisp).

(in-package "DJOS-SYSTEM")

(define-condition pe-error (error)
  ((problem :initarg :problem :reader pe-error-problem))
  (:documentation "A PE file cannot be loaded. PROBLEM says why, as text that can follow the file's name.")
  (:report (lambda (c s) (write-string (pe-error-problem c) s))))

(defun pe-fail (control &rest arguments)
  "Signal a PE-ERROR whose problem is formatted from CONTROL and ARGUMENTS."
  (error 'pe-error :problem (apply #'format nil control arguments)))

(defconstant +pe-page-bytes+ 4096 "The pages in which an image's parts get their rights.")
(defconstant +pe-relocations-stripped+ 1 "The file header's flag that the image can only run at its preferred base.")
(defconstant +pe-dll+ #x2000 "The file header's flag that the image is a DLL.")

(defconstant +pe-export-directory+ 0 "The data directory of an image's exports.")
(defconstant +pe-import-directory+ 1 "The data directory of an image's imports.")
(defconstant +pe-resource-directory+ 2 "The data directory of an image's resources.")
(defconstant +pe-exception-directory+ 3 "The data directory of an image's function table, for unwinding.")
(defconstant +pe-relocation-directory+ 5 "The data directory of an image's base relocations.")
(defconstant +pe-tls-directory+ 9 "The data directory of an image's thread-local storage.")

;;; ---- the headers

(defstruct (pe-section (:conc-name pe-section/) (:predicate pe-section?) (:copier nil)
                       (:constructor make-pe-section (name rva size raw-offset raw-size characteristics)))
  "A section of a PE file: SIZE bytes at RVA of the image, the first RAW-SIZE of them, or as many as fit, the
file's from RAW-OFFSET, the rest zero.  CHARACTERISTICS are its flags."
  (name nil :read-only t) (rva nil :read-only t) (size nil :read-only t)
  (raw-offset nil :read-only t) (raw-size nil :read-only t) (characteristics nil :read-only t))

(defstruct (pe (:conc-name pe/) (:predicate pe?) (:copier nil))
  "The headers of a PE file: the address it prefers, its size in memory and its headers' size, the RVA of its
entry point (0 when it has none), its flags, the stack that a program asks for, its sections and its data
directories, a list of (rva . size)."
  (preferred-base nil :read-only t) (size nil :read-only t) (headers-size nil :read-only t)
  (entry-rva nil :read-only t) (subsystem nil :read-only t) (characteristics nil :read-only t)
  (stack-bytes nil :read-only t) (sections nil :read-only t) (directories nil :read-only t))

(defun pe-string (octets start &optional (end (length octets)))
  "The string of bytes at START of OCTETS, up to a zero byte or END."
  (map 'string #'code-char (subseq octets start (or (position 0 octets :start start :end end) end))))

(defun parse-pe-section (octets at)
  "The PE-SECTION whose header is at AT of OCTETS."
  (make-pe-section (pe-string octets at (+ at 8)) (little-endian-u32 octets (+ at 12)) (little-endian-u32 octets (+ at 8))
                   (little-endian-u32 octets (+ at 20)) (little-endian-u32 octets (+ at 16))
                   (little-endian-u32 octets (+ at 36))))

(defun parse-pe (octets)
  "The headers of OCTETS, a PE32+ file for x86-64, as a PE; a PE-ERROR for anything else."
  (unless (and (> (length octets) #x40) (= (u16 octets 0) #x5A4D))
    (pe-fail "not a PE file (no MZ header)"))
  (let* ((header (little-endian-u32 octets #x3C)) (optional (+ header 24)))
    (unless (and (< optional (length octets)) (= (little-endian-u32 octets header) #x4550))
      (pe-fail "not a PE file (no PE signature)"))
    (let* ((machine (u16 octets (+ header 4)))
           (table (+ optional (u16 octets (+ header 20))))
           (table-end (+ table (* 40 (u16 octets (+ header 6))))))
      (unless (= machine #x8664) (pe-fail "machine ~X, not x86-64" machine))
      (unless (<= (max table-end (+ optional 112)) (length octets)) (pe-fail "its headers are cut short"))
      (unless (= (u16 octets optional) #x20B)
        (pe-fail "optional header magic ~X, not PE32+" (u16 octets optional)))
      (let ((directories-end (+ optional 112 (* 8 (min 16 (little-endian-u32 octets (+ optional 108)))))))
        (unless (<= directories-end (length octets)) (pe-fail "its headers are cut short"))
        (make-pe
         :preferred-base (u64 octets (+ optional 24))
         :size (little-endian-u32 octets (+ optional 56))
         :headers-size (little-endian-u32 octets (+ optional 60))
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

(defun pe-section-extent (section)
  "The bytes of the whole pages that SECTION takes in memory.  A section that gives no size has its file's."
  (let ((size (pe-section/size section)))
    (* +pe-page-bytes+ (ceiling (if (zerop size) (pe-section/raw-size section) size) +pe-page-bytes+))))

(defun lay-out-pe (octets pe)
  "The image of the file OCTETS, whose headers are PE: an octet vector with the headers and each section at its
RVA, and zeros elsewhere."
  (let ((image (make-array (pe/size pe) :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace image octets :end2 (min (length octets) (pe/headers-size pe)))
    (dolist (section (pe/sections pe) image)
      (let* ((rva (pe-section/rva section)) (raw (pe-section/raw-offset section))
             (bytes (min (pe-section/raw-size section) (pe-section-extent section))))
        (when (> (+ rva (max bytes (pe-section/size section))) (length image))
          (pe-fail "section ~A lies past the image's end" (pe-section/name section)))
        (when (plusp bytes)
          (when (> (+ raw bytes) (length octets))
            (pe-fail "section ~A lies past the file's end" (pe-section/name section)))
          (replace image octets :start1 rva :start2 raw :end2 (+ raw bytes)))))))

(defun pe-protection (characteristics)
  "The rights that a section's CHARACTERISTICS ask for: 1 to read, 2 to write and 4 to execute, added; code may
always be read."
  (logior (if (logtest characteristics #x40000000) 1 0)
          (if (logtest characteristics #x80000000) 2 0)
          (if (logtest characteristics #x20000000) 5 0)))

(defun for-each-pe-mapping (pe receiver)
  "Call RECEIVER with the start and end RVAs, of whole pages, and the rights (PE-PROTECTION) of PE's headers, which
may only be read, and of each section that takes any memory."
  (funcall receiver 0 (* +pe-page-bytes+ (ceiling (pe/headers-size pe) +pe-page-bytes+)) 1)
  (dolist (section (pe/sections pe))
    (let ((extent (pe-section-extent section)))
      (when (plusp extent)
        (funcall receiver (pe-section/rva section) (+ (pe-section/rva section) extent)
                 (pe-protection (pe-section/characteristics section)))))))

;;; ---- base relocations

(defun relocate-pe-block (image page start end delta)
  "Add DELTA to the addresses in IMAGE that the relocations from START to END of it, for the page at RVA PAGE, name."
  (let next ((at start))
    (when (< (1+ at) end)
      (let* ((entry (u16 image at)) (type (ash entry -12)) (place (+ page (logand entry #xFFF))))
        (flet ((check-place (bytes)
                 (when (> (+ place bytes) (length image)) (pe-fail "a base relocation at ~X, outside the image" place))))
          (case type
            (0)                         ; IMAGE_REL_BASED_ABSOLUTE: padding
            (3 (check-place 4)
             (put-u32 image place (ldb (byte 32 0) (+ (little-endian-u32 image place) delta))))
            (10 (check-place 8)
             (put-u64 image place (ldb (byte 64 0) (+ (u64 image place) delta))))
            (t (pe-fail "base relocation type ~D" type))))
        (next (+ at 2))))))

(defun relocate-pe (image pe base)
  "Change the addresses in IMAGE, PE laid out, for running at BASE instead of where it prefers to.  An image
without a relocation table holds no address to change, as a DLL or a driver whose code does not depend on where
it is, unless its header says that the table was stripped: then it only runs where it prefers to, and this is a
PE-ERROR."
  (let ((delta (- base (pe/preferred-base pe))))
    (unless (zerop delta)
      (multiple-value-bind (rva size) (pe-directory pe +pe-relocation-directory+)
        (cond ((and rva (plusp size))
               (let ((end (min (+ rva size) (length image))))
                 (let next ((block rva))
                   (when (< block end)
                     (let ((bytes (if (<= (+ block 8) end) (little-endian-u32 image (+ block 4)) (- end block))))
                       (unless (and (>= bytes 8) (<= (+ block bytes) end))
                         (pe-fail "a base relocation block of ~D bytes" bytes))
                       (relocate-pe-block image (little-endian-u32 image block) (+ block 8) (+ block bytes) delta)
                       (next (+ block bytes)))))))
              ((logtest (pe/characteristics pe) +pe-relocations-stripped+)
               (pe-fail "its relocations were stripped, so it runs only at ~X, not at ~X" (pe/preferred-base pe) base)))))))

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
            (funcall receiver (pe-string image library) (if (zerop names) addresses names) addresses)
            (next (+ descriptor 20))))))))

(defun for-each-pe-import (image names receiver)
  "Call RECEIVER with the index and the import, a name or an ordinal, of each entry of IMAGE's table at RVA NAMES."
  (let next ((index 0))
    (let ((entry (u64 image (+ names (* 8 index)))))
      (unless (zerop entry)
        (funcall receiver index (if (logbitp 63 entry) (logand entry #xFFFF) (pe-string image (+ (logand entry #x7FFFFFFF) 2))))
        (next (1+ index))))))

(defun bind-pe-imports (image pe resolver)
  "Put the address of each import of PE into IMAGE, PE laid out.  RESOLVER is called with each DLL's name, in the
file's order, and returns a function from an import, a name or an ordinal, to its address, or to NIL when the DLL
has no such export; or it returns NIL when there is no such DLL.  Returns the imports, ((dll . import) . address);
a PE-ERROR names all that are missing."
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
    (when missing (pe-fail "missing import~P ~{~A~^, ~}" (length missing) (reverse missing)))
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
                              (if (and (<= rva target) (< target (+ rva size))) (pe-string image target) target))))))
          (dotimes (index (little-endian-u32 image (+ rva 20))) (receive (+ first-ordinal index) index))
          (dotimes (k (little-endian-u32 image (+ rva 24)))
            (receive (pe-string image (little-endian-u32 image (+ names (* 4 k)))) (u16 image (+ indices (* 2 k))))))))))

(defun parse-pe-forwarder (text)
  "The DLL and the export, a name or an ordinal, that a forwarded export's TEXT names: \"DLL.NAME\" or
\"DLL.#ORDINAL\", where the DLL's name may have an extension; NIL and NIL when it is neither."
  (let* ((dot (position #\. text :from-end t))
         (library (and dot (subseq text 0 dot))) (name (and dot (subseq text (1+ dot))))
         (export (if (and name (plusp (length name)) (char= (char name 0) #\#))
                     (parse-integer name :start 1 :junk-allowed t)
                     name)))
    (if export (values library export) (values nil nil))))
