;;; -*- mode: lisp; -*-
;;; ELF images (D215): the headers of a 64-bit x86-64 ELF file, for the loader of Linux programs (ELF-LOAD,
;;; process-memory.lisp) and for the foreign-call cages (cffi-elf.lisp).  PARSE-ELF makes an ELF of them; what is
;;; wrong with a file is an OBJECT-FILE-ERROR.  PE files have pe.lisp; both use object-files.lisp.
;;;
;;; Portable Common Lisp: the host loads this file into DJOS-PE after object-files.lisp (clc-pe.lisp).

(in-package "DJOS-SYSTEM")

(defconstant +elf-magic+ #x464C457F "The bytes #x7F, E, L, F: the file's first word, little-endian.")
(defconstant +elfclass64+ 2 "ELF identification class for the 64-bit file format.")
(defconstant +elfdata2lsb+ 1 "ELF data encoding for little-endian fields.")
(defconstant +et-exec+ 2 "ELF file type for executables that run only at the addresses they name.")
(defconstant +et-dyn+ 3 "ELF file type for shared objects and position-independent executables.")
(defconstant +em-x86-64+ #x3E "ELF machine identifier for x86-64.")
(defconstant +elf-header-bytes+ 64 "The bytes of a 64-bit ELF file's header.")
(defconstant +elf-program-header-bytes+ 56 "The bytes of one program header of a 64-bit ELF file.")
(defconstant +pt-load+ 1 "ELF program header type for a segment to map into the process.")
(defconstant +pt-dynamic+ 2 "ELF program header type locating the dynamic linking table.")
(defconstant +pt-interp+ 3 "ELF program header type specifying the interpreter pathname.")
(defconstant +pt-phdr+ 6 "ELF program header type locating the program header table in memory.")
(defconstant +pt-tls+ 7 "ELF program header type of the template of thread-local storage.")
(defconstant +pt-gnu-stack+ #x6474E551 "ELF program header type whose flags specify whether the stack is executable.")
(defconstant +pf-x+ 1 "ELF segment permission bit for execution.")
(defconstant +pf-w+ 2 "ELF segment permission bit for writing.")
(defconstant +pf-r+ 4 "ELF segment permission bit for reading.")

(defstruct (elf (:conc-name elf/) (:predicate elf?) (:copier nil)
                (:constructor make-elf (relocatable? entry headers-offset headers)))
  "The headers of an ELF file: whether it can run at any address (ET_DYN), its entry point, where its program headers
are in the file, and those headers in its order, a list of (type . FILE-SEGMENT)."
  (relocatable? nil :read-only t) (entry nil :read-only t) (headers-offset nil :read-only t) (headers nil :read-only t))

(defun parse-elf-program-header (octets at index)
  "The type and the FILE-SEGMENT, as a cons, of the program header at AT of OCTETS, the file's header number INDEX."
  (cons (little-endian-u32 octets at)
        (make-file-segment (format nil "segment ~D" index) (u64 octets (+ at 16)) (u64 octets (+ at 40))
                           (u64 octets (+ at 8)) (u64 octets (+ at 32))
                           (flag-rights (little-endian-u32 octets (+ at 4)) +pf-r+ +pf-w+ +pf-x+))))

(defun parse-elf (octets)
  "The headers of OCTETS, an x86-64 ELF program or shared object, as an ELF; an OBJECT-FILE-ERROR for anything else."
  (unless (and (>= (length octets) +elf-header-bytes+) (= (little-endian-u32 octets 0) +elf-magic+))
    (object-file-fail "not an ELF file"))
  (unless (and (= (aref octets 4) +elfclass64+) (= (aref octets 5) +elfdata2lsb+))
    (object-file-fail "not a 64-bit little-endian ELF file"))
  (let ((type (u16 octets 16)) (machine (u16 octets 18)) (headers (u64 octets 32)) (count (u16 octets 56)))
    (unless (= machine +em-x86-64+) (object-file-fail "machine ~X, not x86-64" machine))
    (unless (or (= type +et-exec+) (= type +et-dyn+))
      (object-file-fail "ELF type ~D, neither a program nor a shared object" type))
    (unless (or (zerop count) (= (u16 octets 54) +elf-program-header-bytes+))
      (object-file-fail "program headers of ~D bytes" (u16 octets 54)))
    (unless (<= (+ headers (* count +elf-program-header-bytes+)) (length octets))
      (object-file-fail "its headers are cut short"))
    (make-elf (= type +et-dyn+) (u64 octets 24) headers
              (let next ((index 0) (parsed '()))
                (if (< index count)
                    (next (1+ index)
                          (cons (parse-elf-program-header octets (+ headers (* index +elf-program-header-bytes+)) index)
                                parsed))
                    (nreverse parsed))))))

(defun elf-header (elf type)
  "The FILE-SEGMENT of ELF's first program header of TYPE, one of the +PT-...+ constants, or NIL when ELF has none."
  (cdr (assoc type (elf/headers elf))))

(defun elf-segments (elf)
  "The FILE-SEGMENTs of ELF that go to memory (PT_LOAD), in the file's order.  One with more bytes in the file than in
memory is an OBJECT-FILE-ERROR."
  (let ((segments (mapcar #'cdr (remove +pt-load+ (elf/headers elf) :key #'car :test-not #'eql))))
    (dolist (segment segments segments)
      (when (> (file-segment/file-size segment) (file-segment/size segment))
        (object-file-fail "~A has more bytes in the file than in memory" (file-segment/label segment))))))

(defun elf-interpreter (elf octets)
  "The path of the dynamic loader that ELF, the headers of OCTETS, asks for (PT_INTERP), or NIL."
  (let ((segment (elf-header elf +pt-interp+)))
    (when segment
      (check-file-segment-bytes segment octets)
      (let ((start (file-segment/offset segment)))
        (values (zero-terminated-string octets start (+ start (file-segment/file-size segment))))))))

(defun elf-headers-address (elf)
  "The address, before any move, of ELF's program headers in memory: what PT_PHDR says, else their place in the segment
that holds them; NIL when none does."
  (let ((table (elf-header elf +pt-phdr+)) (offset (elf/headers-offset elf)))
    (if table
        (file-segment/address table)
        (let ((holder (find-if (lambda (segment)
                                 (let ((start (file-segment/offset segment)))
                                   (and (<= start offset) (< offset (+ start (file-segment/file-size segment))))))
                               (elf-segments elf))))
          (and holder (+ (file-segment/address holder) (- offset (file-segment/offset holder))))))))

(defun elf-executable-stack? (elf)
  "Whether ELF's program wants a stack that may be executed: PT_GNU_STACK says so, or is missing, as in old programs."
  (let ((stack (elf-header elf +pt-gnu-stack+)))
    (or (null stack) (logtest (file-segment/rights stack) 4))))
