;;; -*- mode: lisp; -*-
;;; Linux x86-64 executables written on the host (D85; STRATEGY.md M11 step 3): an ET_EXEC ELF file
;;; with a PT_LOAD program header per segment, for the ring-3 programs the tests run on DJOS.
;;; Portable Common Lisp, like disk-image.lisp; the output is a pure function of its arguments.

(defpackage "DJOS-ELF-IMAGE"
  (:use "COMMON-LISP")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT")
  (:export "ELF-EXECUTABLE" "ELF-SEGMENT"))

(in-package "DJOS-ELF-IMAGE")

(defstruct (elf-segment (:conc-name elf-segment/) (:predicate elf-segment?)
                        (:constructor elf-segment (address bytes &key (memory-size (length bytes))
                                                                       (flags 5))))
  "A PT_LOAD segment: BYTES at ring-3 ADDRESS, MEMORY-SIZE bytes in all (the rest zeroed, as .bss),
with p_flags FLAGS (1 execute, 2 write, 4 read)."
  (address 0 :read-only t)
  (bytes #() :read-only t)
  (memory-size 0 :read-only t)
  (flags 5 :read-only t))

(defun put-le (octets offset value count)
  "Write VALUE little-endian in COUNT octets at OFFSET of OCTETS."
  (dotimes (k count) (setf (aref octets (+ offset k)) (ldb (byte 8 (* 8 k)) value))))

(defun elf-executable (segments entry)
  "The octets of an ET_EXEC x86-64 ELF executable of SEGMENTS (ELF-SEGMENTs) starting at ENTRY.  Each
segment's bytes begin on a page of the file of their own, at the offset within the page of the
segment's address, as p_offset = p_vaddr modulo the page size requires."
  (let* ((header-bytes (+ 64 (* 56 (length segments))))
         (offsets (let ((page (ceiling header-bytes 4096)))
                    (mapcar (lambda (s)
                              (prog1 (+ (* 4096 page) (mod (elf-segment/address s) 4096))
                                (incf page (ceiling (+ (mod (elf-segment/address s) 4096)
                                                       (length (elf-segment/bytes s)))
                                                    4096))))
                            segments)))
         (size (fold-left (lambda (size s o) (max size (+ o (length (elf-segment/bytes s)))))
                          header-bytes segments offsets))
         (octets (make-array size :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace octets #(#x7F #x45 #x4C #x46 2 1 1 0))   ; ELF, 64-bit, little-endian, version 1, System V
    (put-le octets 16 2 2)                            ; ET_EXEC
    (put-le octets 18 #x3E 2)                         ; EM_X86_64
    (put-le octets 20 1 4)
    (put-le octets 24 entry 8)
    (put-le octets 32 64 8)                           ; e_phoff
    (put-le octets 52 64 2)                           ; e_ehsize
    (put-le octets 54 56 2)                           ; e_phentsize
    (put-le octets 56 (length segments) 2)
    (put-le octets 58 64 2)                           ; e_shentsize, with no sections
    (let ((h 64))                                     ; each segment's program header
      (mapc (lambda (s o)
              (put-le octets h 1 4)                   ; PT_LOAD
              (put-le octets (+ h 4) (elf-segment/flags s) 4)
              (put-le octets (+ h 8) o 8)
              (put-le octets (+ h 16) (elf-segment/address s) 8)
              (put-le octets (+ h 24) (elf-segment/address s) 8)
              (put-le octets (+ h 32) (length (elf-segment/bytes s)) 8)
              (put-le octets (+ h 40) (elf-segment/memory-size s) 8)
              (put-le octets (+ h 48) 4096 8)
              (replace octets (elf-segment/bytes s) :start1 o)
              (incf h 56))
            segments offsets))
    octets))
