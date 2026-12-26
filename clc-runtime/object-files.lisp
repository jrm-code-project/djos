;;; -*- mode: lisp; -*-
;;; What ELF files (elf.lisp) and PE files (pe.lisp) have in common (D215).  Both describe an image as segments:
;;; ranges of the file that go to an address, with zeros after them and rights of their own.  ELF calls them
;;; segments and PE sections.  Here is that structure, how flags become rights, the pages a segment takes, the
;;; check that it lies within its file and its memory, and the error for a file that cannot be loaded.
;;;
;;; How an image gets into memory is not here, since it differs: an ELF program's pages come from the file when
;;; they are first touched (D93), a PE image is finished as an octet vector and then copied (D214).
;;;
;;; Portable Common Lisp: the host loads this file into DJOS-PE after bytes.lisp (clc-pe.lisp).

(in-package "DJOS-SYSTEM")

;;; ---- errors

(define-condition object-file-error (error)
  ((problem :initarg :problem :reader object-file-error-problem))
  (:documentation "An ELF or PE file cannot be loaded. PROBLEM says why, as text that can follow the file's name.")
  (:report (lambda (c s) (write-string (object-file-error-problem c) s))))

(defun object-file-fail (control &rest arguments)
  "Signal an OBJECT-FILE-ERROR whose problem is formatted from CONTROL and ARGUMENTS."
  (error 'object-file-error :problem (apply #'format nil control arguments)))

(defun call-with-object-file-name (path thunk)
  "The values of THUNK, which loads the file PATH.  Its OBJECT-FILE-ERROR, which does not know the file, becomes an
error that names it."
  (handler-case (funcall thunk)
    (object-file-error (condition) (error "~A cannot be loaded: ~A" path condition))))

;;; ---- segments

(defstruct (file-segment (:conc-name file-segment/) (:predicate file-segment?) (:copier nil)
                         (:constructor make-file-segment (label address size offset file-size rights)))
  "A part of an image: SIZE bytes at ADDRESS, the first FILE-SIZE of them the file's from OFFSET, the rest zero.
ADDRESS is what the file says, or where the segment goes once MOVE-FILE-SEGMENT has moved it.  RIGHTS are those of a
mapping: 1 to read, 2 to write and 4 to execute, added.  LABEL is what an error calls the segment.  The file's words are
taken as they are; CHECK-FILE-SEGMENT checks them."
  (label nil :read-only t) (address nil :read-only t) (size nil :read-only t)
  (offset nil :read-only t) (file-size nil :read-only t) (rights nil :read-only t))

(defun flag-rights (flags read write execute)
  "The rights, as in a FILE-SEGMENT, that FLAGS ask for in a format whose masks for them are READ, WRITE and EXECUTE."
  (logior (if (logtest flags read) 1 0) (if (logtest flags write) 2 0) (if (logtest flags execute) 4 0)))

(defun file-segment-end (segment)
  "The address after SEGMENT's last byte in memory."
  (+ (file-segment/address segment) (file-segment/size segment)))

(defun move-file-segment (segment distance)
  "SEGMENT, DISTANCE bytes higher in memory."
  (make-file-segment (file-segment/label segment) (+ (file-segment/address segment) distance) (file-segment/size segment)
                     (file-segment/offset segment) (file-segment/file-size segment) (file-segment/rights segment)))

(defun page-up (n)
  "Round N up to a multiple of the hardware page size."
  (* #.djos-constants:+hw-page-bytes+ (ceiling n #.djos-constants:+hw-page-bytes+)))

(defun file-segment-pages (segment)
  "The start and the end of the whole pages that hold SEGMENT in memory."
  (values (logandc2 (file-segment/address segment) #.djos-constants:+hw-page-mask+) (page-up (file-segment-end segment))))

(defun check-file-segment-bytes (segment octets)
  "Signal an OBJECT-FILE-ERROR unless SEGMENT's bytes of the file lie within the file, OCTETS."
  (when (> (+ (file-segment/offset segment) (file-segment/file-size segment)) (length octets))
    (object-file-fail "~A lies past the file's end" (file-segment/label segment))))

(defun check-file-segment (segment octets limit place)
  "Signal an OBJECT-FILE-ERROR unless SEGMENT ends at or below the address LIMIT, where PLACE ends, and its bytes, if it
has any, lie within the file OCTETS."
  (when (> (+ (file-segment/address segment) (max (file-segment/size segment) (file-segment/file-size segment))) limit)
    (object-file-fail "~A lies past ~A's end" (file-segment/label segment) place))
  (when (plusp (file-segment/file-size segment)) (check-file-segment-bytes segment octets)))
