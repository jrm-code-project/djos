;;; -*- mode: lisp; -*-
;;; PE images on the host (DECISIONS.md D214).  clc-runtime/pe.lisp, which the loaders of Win32 programs and of
;;; NT drivers share, is portable Common Lisp: its forms are evaluated here in DJOS-PE and read files that LAP
;;; writes, whole and damaged.  CLC-QEMU nt-driver-entry and win32-forwarded-exports load such files on the
;;; target.

(defpackage "DJOS-PE" (:use "COMMON-LISP")
  (:documentation "Host namespace for the portable reader of PE images and its byte helpers.  Tests use the
runtime's implementation directly on files made in memory.")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))

(in-package "DJOS-CLC-TEST")

(defun load-pe-core ()
  "Evaluates the forms of clc-runtime/bytes.lisp and pe.lisp in DJOS-PE (their IN-PACKAGE skipped)."
  (let ((*package* (find-package "DJOS-PE")))
    (dolist (file '("clc-runtime/bytes.lisp" "clc-runtime/pe.lisp"))
      (with-open-file (in (asdf:system-relative-pathname "djos-clc" file))
        (do ((form (read in nil in) (read in nil in)))
            ((eq form in))
          (unless (and (consp form) (string= (symbol-name (car form)) "IN-PACKAGE"))
            (eval form)))))))

(load-pe-core)

(in-suite clc)

;;; ---- making PE files

(defconstant +test-pe-characteristics+ (+ #x40 22) "Where the file header's characteristics are in the files LAP writes.")
(defconstant +test-pe-directories+ (+ #x40 24 112) "Where the data directories are in the files LAP writes.")

(defun pe-octets (sections entry-rva image-base subsystem directories &key dll? stripped?)
  "The PE32+ file that LAP writes of SECTIONS (LAP's PE-SECTIONs) with the entry point ENTRY-RVA and DIRECTORIES,
a list of (index rva size), for SUBSYSTEM.  Its header says whether it is a DLL, and whether its relocations were
STRIPPED?, which LAP says of programs only."
  (let ((file (merge-pathnames (format nil "djos-pe-~D.bin" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (with-open-file (s file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
             (lap::write-pe-image s sections entry-rva image-base subsystem directories))
           (let ((octets (read-octets-file file)))
             (djos-pe::put-u16 octets +test-pe-characteristics+
                               (logior #x22 (if dll? #x2000 0) (if stripped? 1 0)))
             octets))
      (when (probe-file file) (delete-file file)))))

(defun pe-export-section (library rva exports)
  "The octets of the export directory of the DLL LIBRARY, at RVA with its tables and strings.  EXPORTS are
(ordinal name target): NAME is NIL for an export by ordinal only, and TARGET an RVA, or the string, \"DLL.NAME\"
or \"DLL.#ORDINAL\", that forwards the export."
  (let* ((count (fold-left #'max 0 (mapcar #'first exports)))
         (named (sort (copy-list (remove nil exports :key #'second)) #'string< :key #'second))
         (names (+ 40 (* 4 count))) (ordinals (+ names (* 4 (length named)))) (strings (+ ordinals (* 2 (length named))))
         (texts (append (list library) (mapcar #'second named) (remove-if-not #'stringp (mapcar #'third exports))))
         (octets (make-array (+ strings (fold-left (lambda (size text) (+ size 1 (length text))) 0 texts))
                             :element-type '(unsigned-byte 8) :initial-element 0))
         (at strings))
    (flet ((put-text (text)
             "Write TEXT and its zero at the next free byte, and return its RVA."
             (replace octets (map 'vector #'char-code text) :start1 at)
             (prog1 (+ rva at) (incf at (1+ (length text))))))
      (mapc (lambda (field)
              (destructuring-bind (offset value) field (djos-pe::put-u32 octets offset value)))
            (list (list 12 (put-text library)) (list 16 1) (list 20 count) (list 24 (length named))
                  (list 28 (+ rva 40)) (list 32 (+ rva names)) (list 36 (+ rva ordinals))))
      (dolist (export exports)
        (destructuring-bind (ordinal name target) export
          (declare (ignore name))
          (djos-pe::put-u32 octets (+ 40 (* 4 (1- ordinal))) (if (stringp target) (put-text target) target))))
      (let next ((rest named) (k 0))
        (unless (endp rest)
          (djos-pe::put-u32 octets (+ names (* 4 k)) (put-text (second (first rest))))
          (djos-pe::put-u16 octets (+ ordinals (* 2 k)) (1- (first (first rest))))
          (next (rest rest) (1+ k)))))
    octets))

(defun pe-relocation-section (blocks)
  "The octets of a base relocation table of BLOCKS, (page size . entries): SIZE is what the block says of itself,
or NIL for the truth, and an entry is (type offset)."
  (let* ((lengths (mapcar (lambda (block) (+ 8 (* 2 (length (cddr block))))) blocks))
         (octets (make-array (fold-left #'+ 0 lengths) :element-type '(unsigned-byte 8) :initial-element 0)))
    (let next ((rest blocks) (lengths lengths) (at 0))
      (unless (endp rest)
        (destructuring-bind (page size . entries) (first rest)
          (djos-pe::put-u32 octets at page)
          (djos-pe::put-u32 octets (+ at 4) (or size (first lengths)))
          (let put ((entries entries) (at (+ at 8)))
            (unless (endp entries)
              (destructuring-bind (type offset) (first entries)
                (djos-pe::put-u16 octets at (logior (ash type 12) offset)))
              (put (rest entries) (+ at 2)))))
        (next (rest rest) (rest lengths) (+ at (first lengths)))))
    octets))

(defun pe-library (library program exports &key stripped? relocations (image-base #x140000000))
  "The DLL named LIBRARY, without an entry point, of the LAP code PROGRAM, which must not depend on where it is.
EXPORTS are (ordinal name target), TARGET a label of PROGRAM or a forwarder.  RELOCATIONS are the blocks of its
relocation table (PE-RELOCATION-SECTION); without them it has none, and its header says so when it is STRIPPED?."
  (multiple-value-bind (code labels) (lap:assemble program :origin #x1000)
    (let ((edata (pe-export-section library #x2000
                                    (mapcar (lambda (export)
                                              (destructuring-bind (ordinal name target) export
                                                (list ordinal name (if (stringp target) target (cdr (assoc target labels))))))
                                            exports)))
          (reloc (and relocations (pe-relocation-section relocations))))
      (pe-octets (append (list (lap::make-pe-section ".text" #x1000 code #x60000020)
                               (lap::make-pe-section ".edata" #x2000 edata #x40000040))
                         (and reloc (list (lap::make-pe-section ".reloc" #x3000 reloc #x42000040))))
                 0 image-base :console
                 (append (list (list 0 #x2000 (length edata))) (and reloc (list (list 5 #x3000 (length reloc)))))
                 :dll? t :stripped? stripped?))))

(defun pe-without-relocations (octets)
  "A copy of the PE file OCTETS, one of LAP's, without its relocation table, whose header says that it was stripped."
  (let ((octets (copy-seq octets)))
    (djos-pe::put-u64 octets (+ +test-pe-directories+ (* 8 5)) 0)
    (djos-pe::put-u16 octets +test-pe-characteristics+ (logior 1 (djos-pe::u16 octets +test-pe-characteristics+)))
    octets))

;;; ---- tests

(defun pe-problem (thunk)
  "The problem of the PE-ERROR that THUNK signals, or NIL when it returns."
  (handler-case (progn (funcall thunk) nil)
    (djos-pe::pe-error (c) (djos-pe::pe-error-problem c))))

(defparameter *pe-test-program*
  '((:label :first) (mov :eax 1) (ret) (:align 16) (:label :pointer) (:data :qword #x140001000) (:label :word) (:data :qword #x40001000))
  "The code of the host tests' DLL: a function at RVA #x1000, then a quadword and a 32-bit word that hold its
address when the image is at #x140000000 (the low half, for the word).")

(defun pe-test-library (relocations &key stripped?)
  "The host tests' DLL, with RELOCATIONS as its relocation table."
  (pe-library "test.dll" *pe-test-program* '((1 "First" :first)) :relocations relocations :stripped? stripped?))

(defun relocated-test-library (relocations base &key stripped?)
  "The quadword and the word of the host tests' DLL once it is relocated to BASE."
  (let* ((octets (pe-test-library relocations :stripped? stripped?))
         (pe (djos-pe::parse-pe octets)) (image (djos-pe::lay-out-pe octets pe)))
    (djos-pe::relocate-pe image pe base)
    (list (djos-pe::u64 image #x1010) (djos-pe::little-endian-u32 image #x1018))))

(test pe-relocations
  "D214: DIR64 and HIGHLOW relocations change by how far the image moved, padding and an image at its preferred
base not at all.  An image without a table moves as it is, but not when its header says that the table was
stripped.  A block that is too short or passes the table's end, an unknown type and a place outside the image are
errors, none a table that quietly ends early."
  (flet ((table (&rest entries) (list (list* #x1000 nil entries)))
         (problem (relocations &rest options)
           (pe-problem (lambda () (apply #'relocated-test-library relocations #x150000000 options)))))
    (is (equal '(#x150001000 #x50001000) (relocated-test-library (table '(10 #x10) '(3 #x18) '(0 0) '(0 0)) #x150000000)))
    (is (equal '(#x130001000 #x30001000) (relocated-test-library (table '(10 #x10) '(3 #x18)) #x130000000)))
    (is (equal '(#x140001000 #x40001000) (relocated-test-library (table '(10 #x10) '(3 #x18)) #x140000000)))
    (is (equal '(#x140001000 #x40001000) (relocated-test-library '() #x150000000)))
    (is (equal '(#x140001000 #x40001000) (relocated-test-library '() #x140000000 :stripped? t)))
    (is (search "stripped" (problem '() :stripped? t)))
    (is (null (problem (table '(10 #x10)) :stripped? t)) "a table that is there serves, whatever the header says")
    (is (search "block of 4 bytes" (problem '((#x1000 4 (10 #x10))))))
    (is (search "block of 0 bytes" (problem '((#x1000 0 (10 #x10))))))
    (is (search "block of 64 bytes" (problem '((#x1000 64 (10 #x10))))))
    (is (search "type 5" (problem (table '(5 #x10)))))
    (is (search "outside the image" (problem '((#x3000 nil (10 #xFFC))))))
    (is (search "outside the image" (problem '((#x7FFFF000 nil (10 0))))))))

(test pe-exports
  "D214: a DLL's exports by ordinal and by name.  One whose address lies in the export directory is forwarded: its
target is the text there, not that text's address, and names a DLL, with or without its extension, and an export
or an ordinal of it."
  (let* ((octets (pe-library "test.dll" *pe-test-program*
                             '((1 "First" :first) (2 "Second" "OTHER.Thing") (4 nil "ntoskrnl.exe.#12") (5 "Broken" "nothing"))))
         (pe (djos-pe::parse-pe octets)) (image (djos-pe::lay-out-pe octets pe)) (exports '()))
    (djos-pe::for-each-pe-export image pe (lambda (export target) (push (list export target) exports)))
    (is (equal '((1 #x1000) (2 "OTHER.Thing") (4 "ntoskrnl.exe.#12") (5 "nothing")
                 ("Broken" "nothing") ("First" #x1000) ("Second" "OTHER.Thing"))
               (reverse exports)))
    (is (equal '("OTHER" "Thing") (multiple-value-list (djos-pe::parse-pe-forwarder "OTHER.Thing"))))
    (is (equal '("ntoskrnl.exe" 12) (multiple-value-list (djos-pe::parse-pe-forwarder "ntoskrnl.exe.#12"))))
    (is (equal '(nil nil) (multiple-value-list (djos-pe::parse-pe-forwarder "nothing"))))
    (is (equal '(nil nil) (multiple-value-list (djos-pe::parse-pe-forwarder "OTHER.#x"))))))

(test pe-imports
  "D214: each import's address, from the function that the resolver gives for its DLL, goes into the import address
table and the list returned; an import by ordinal comes as an integer.  Everything missing, a function or a whole
DLL, is in one error."
  (multiple-value-bind (idata symbols directories)
      (lap::build-import-section '((:dll "one.dll" :functions (("A" :a) ("B" :b))) (:dll "two.dll" :functions (("C" :c)))) #x1000)
    (let* ((import-rva (first (getf directories :import-directory)))
           (table (djos-pe::little-endian-u32 idata (- import-rva #x1000))))
      ;; B becomes an import by ordinal 7
      (djos-pe::put-u64 idata (+ (- table #x1000) 8) (logior (ash 1 63) 7))
      (let* ((octets (pe-octets (list (lap::make-pe-section ".idata" #x1000 idata #xC0000040)) 0 #x140000000 :native
                                (list (cons 1 (getf directories :import-directory)))))
             (pe (djos-pe::parse-pe octets)) (image (djos-pe::lay-out-pe octets pe)) (asked '()))
        (flet ((resolver (lacking)
                 (lambda (library)
                   (unless (member library lacking :test #'equal)
                     (lambda (import)
                       (push (cons library import) asked)
                       (unless (member import lacking :test #'equal) (+ #x7000 (length asked))))))))
          (is (equal '((("one.dll" . "A") . #x7001) (("one.dll" . 7) . #x7002) (("two.dll" . "C") . #x7003))
                     (djos-pe::bind-pe-imports image pe (resolver '()))))
          (is (equal '(#x7001 #x7002 #x7003)
                     (mapcar (lambda (label) (djos-pe::u64 image (cdr (assoc label symbols)))) '(:a :b :c))))
          (let ((image (djos-pe::lay-out-pe octets pe)))
            (is (equal "missing imports one.dll!#7, two.dll (the DLL)"
                       (pe-problem (lambda () (djos-pe::bind-pe-imports image pe (resolver '(7 "two.dll")))))))
            (is (equal "missing import one.dll!A"
                       (pe-problem (lambda ()
                                     (djos-pe::bind-pe-imports (djos-pe::lay-out-pe octets pe) pe (resolver '("A")))))))))))))

(test pe-headers-and-sections
  "D214: what is not a PE32+ file for x86-64, or is cut short, is a PE-ERROR.  The headers may only be read, and
each section has the rights its flags ask for, code always being readable, over whole pages."
  (let* ((octets (pe-test-library '((#x1000 nil (10 #x10)))))
         (pe (djos-pe::parse-pe octets)) (mappings '()))
    (flet ((patched (offset value)
             (let ((octets (copy-seq octets))) (djos-pe::put-u16 octets offset value) octets))
           (problem (octets)
             (pe-problem (lambda () (djos-pe::lay-out-pe octets (djos-pe::parse-pe octets))))))
      (is (null (problem octets)))
      (is (search "MZ" (problem (patched 0 0))))
      (is (search "MZ" (problem #(77 90))))
      (is (search "PE signature" (problem (patched #x40 0))))
      (is (search "PE signature" (problem (patched #x3E #x7FFF))))
      (is (search "machine 14C" (problem (patched #x44 #x14C))))
      (is (search "PE32+" (problem (patched #x58 #x10B))))
      (is (search "cut short" (problem (subseq octets 0 #x150))))
      (is (search ".reloc lies past the file's end" (problem (subseq octets 0 (- (length octets) 1)))))
      ;; .text's address (the first section's header is after the 240 bytes of the optional one) past SizeOfImage
      (is (search ".text lies past the image's end" (problem (patched (+ #x40 24 240 12) #x9000)))))
    (djos-pe::for-each-pe-mapping pe (lambda (start end protection) (push (list start end protection) mappings)))
    (is (equal '((0 #x1000 1) (#x1000 #x2000 5) (#x2000 #x3000 1) (#x3000 #x4000 1)) (reverse mappings)))
    (is (equal '(7 3 1 5 0) (mapcar #'djos-pe::pe-protection '(#xE0000020 #xC0000040 #x40000040 #x20000020 #x40))))))
