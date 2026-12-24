;;; -*- mode: lisp; -*-
;;;; Foreign programs: ring-3 memory, image loading, mappings (D86) and shared file pages (D93).
;;;; Part of the foreign-program runtime begun in processes.lisp.

(in-package "DJOS-SYSTEM")

;;; Ring-3 memory

(defvar *demand-process* nil
  "The process whose system call runs (bound by %SYSCALL): a copy that meets a page of its mappings
not yet filled fills it, as the program's own touch would (D86).")

(defun user-fill (address count write)
  "Fills the pages of *DEMAND-PROCESS*'s mappings in [ADDRESS, ADDRESS + COUNT) that are not there
yet, where the mapping allows the access (WRITE or read); true when every page allows it and memory
sufficed, whoever filled them: another thread may have been first (D191)."
  (let ((process *demand-process*) (whole nil))
    (when process
      (call-with-mutex (process/memory-lock process) (lambda ()
      (do ((page (logandc2 address #.djos-constants:+hw-page-mask+) (+ page #.djos-constants:+hw-page-bytes+)))
          ((>= page (+ address count)) (setq whole t))
        (let* ((v (vma-at process page)) (protection (if v (vma/protection v) 0)))
          (unless (if write (logbitp 1 protection) (/= protection 0)) (return))
          (cond ((eql 0 (%user-query (process/space process) page))
                 (unless (fill-page (process/space process) v page) (return)))
                ;; a page shared since a fork gets a frame of its own (D89)
                (write (%user-unshare (process/space process) page))))))))
    whole))

(defun user-read (space address count)
  "COUNT bytes of SPACE's ring-3 memory from ADDRESS, an octet vector, or NIL when a page of them is
not mapped."
  (let ((bytes (make-array count :element-type '(unsigned-byte 8))))
    (flet ((copy () (= (%user-copy-in (%octet-data bytes) space address count) count)))
      (and (or (= count 0) (copy) (and (user-fill address count nil) (copy)))
           bytes))))

(defun user-write (space address bytes &key (start 0) (end (length bytes)))
  "Writes BYTES from START to END into SPACE's ring-3 memory at ADDRESS; NIL when a page is not
mapped, else T."
  (let* ((count (- end start))
         (data (or (and (= start 0) (%octet-data bytes))
                   (let ((copy (make-array count :element-type '(unsigned-byte 8))))
                     (replace copy bytes :start2 start :end2 end)
                     (%octet-data copy)))))
    ;; the kernel copies from the octet vector's start: an array's data begins at its index 0
    (flet ((copy () (= (%user-copy-out data space address count) count)))
      (or (= count 0) (copy) (and (user-fill address count t) (copy))))))

(defun user-write-u64 (space address value)
  "Write the low 64 bits of VALUE at ADDRESS in SPACE, returning NIL if the copy fails."
  (let ((b (make-array 8 :element-type '(unsigned-byte 8))))
    (put-u64 b 0 (ldb (byte 64 0) value))
    (user-write space address b)))

(defun user-u64 (space address)
  "The unsigned 64-bit word at ADDRESS in ring 3, or NIL."
  (let ((b (user-read space address 8)))
    (and b (u64 b 0))))

(defun user-u32 (space address)
  "Read an unsigned 32-bit word at ADDRESS in SPACE, or return NIL if the copy fails."
  (let ((b (user-read space address 4)))
    (and b (little-endian-u32 b 0))))

(defun user-write-u32 (space address value)
  "Store a 32-bit word at ADDRESS in SPACE and return whether the copy succeeded."
  (let ((b (make-array 4 :element-type '(unsigned-byte 8))))
    (put-u32 b 0 value)
    (user-write space address b)))

(defun user-string (space address &optional (limit 4096))
  "The NUL-terminated string at ADDRESS in ring 3 (bytes as Latin-1 characters), or NIL when it is
not mapped or a chunk ends beyond LIMIT without finding a terminator."
  (let ((out (make-string-output-stream)) (a address))
    (do () (nil)
      (let* ((n (min (- #.djos-constants:+hw-page-bytes+ (logand a #.djos-constants:+hw-page-mask+)) 256))
             (b (user-read space a n)))
        (unless b (return nil))
        (let ((nul (position 0 b)))
          (dotimes (i (or nul n)) (write-char (code-char (aref b i)) out))
          (when nul (return (get-output-stream-string out))))
        (setq a (+ a n))
        (when (> (- a address) limit) (return nil))))))

;;; Loading

(defun map-user-range (space start end)
  "Maps zeroed pages for ring 3 over [START, END) where none is mapped; NIL when memory runs out."
  (do ((page (logandc2 start #.djos-constants:+hw-page-mask+) (+ page #.djos-constants:+hw-page-bytes+)))
      ((>= page end) t)
    (when (= 0 (%user-map space page)) (return nil))))

;;; Mappings (D86)

(defstruct (vma (:conc-name vma/) (:predicate vma?)
                (:constructor make-vma (start end protection &optional source (offset 0))) (:copier nil))
  "A page-aligned virtual address interval [START, END) with common access rights. Pages draw
from SOURCE starting at byte OFFSET, or start zero-filled when SOURCE is NIL."
  (start nil :read-only t) (end nil :read-only t)                             ; page-aligned: [start, end)
  (protection nil :read-only t)                            ; bit 0 read, 1 write, 2 execute; 0 none
  (source nil :read-only t)                                ; a file mapping's (D88): its OPEN-FILE-STATE (D90) or an octet
                                        ; vector of its bytes; NIL: zeros
  (offset nil :read-only t))                               ; the file offset of START in SOURCE

(defun user-span? (address length)
  "Whether [ADDRESS, ADDRESS + LENGTH), signed words a program chose, lies in ring 3's half (D191)."
  (and (<= 0 address) (<= 0 length) (<= (+ address length) +process-user-limit+)))

(defun page-up (n)
  "Round N up to a multiple of the hardware page size."
  (* #.djos-constants:+hw-page-bytes+ (ceiling n #.djos-constants:+hw-page-bytes+)))

(defun overlapping-mapping (maps start end)
  "Return the first mapping intersecting [START, END) without copying the map list."
  (let next ((tail maps))
    (when tail
      (let ((v (car tail)))
        (if (and (< (vma/start v) end) (< start (vma/end v))) v (next (cdr tail)))))))

(defun vma-at (process address)
  "Return the mapping in PROCESS containing ADDRESS, or NIL for a gap."
  (overlapping-mapping (process/maps process) address (1+ address)))

(defun vma-remove (process start end)
  "Takes [START, END) out of PROCESS's mappings, splitting those that straddle it."
  (let ((kept '()))
    (dolist (v (process/maps process))
      (let ((a (vma/start v)) (b (vma/end v)))
        (if (or (<= b start) (<= end a))
            (push v kept)
            (progn (when (< a start) (push (vma-piece v a start (vma/protection v)) kept))
                   (when (< end b) (push (vma-piece v end b (vma/protection v)) kept))))))
    (setf (process/maps process) kept)))

(defun vma-piece (v start end protection)
  "The part [START, END) of the mapping V with PROTECTION, its source kept and offset adjusted for START (D88)."
  (make-vma start end protection (vma/source v) (+ (vma/offset v) (- start (vma/start v)))))

(defun vma-add (process start end protection &optional source (offset 0))
  "Replace the mapping records over [START, END) with one using PROTECTION and the given SOURCE and
OFFSET, without touching page tables."
  (vma-remove process start end)
  (setf (process/maps process) (cons (make-vma start end protection source offset) (process/maps process))))

(defun fill-page (space v page)
  "Maps a page of ring 3 at PAGE for the mapping V: zeros, or its file's bytes there (zeros past
the file's end, D88), then V's protection.  NIL when memory runs out.  The caller holds the
process's memory lock.  A page with bytes is filled before it is mapped, so another thread never
reads it half filled; a page of an open file is shared through the page cache (D93)."
  (let ((source (vma/source v)))
    (cond ((eq source :framebuffer) (fill-framebuffer-page space v page))
          ((null source)
           (and (not (eql 0 (%user-map space page))) (protect-filled space v page)))
          ((open-file-state? source) (fill-shared-page space v page source))
          (t (let* ((from (+ (vma/offset v) (- page (vma/start v))))
                    (frame (filled-frame (octet-subseq source (min from (length source))
                                                         (min (length source) (+ from #.djos-constants:+hw-page-bytes+)))
                                          nil)))
               (install-frame space v page frame))))))

(defun fill-framebuffer-page (space v page)
  "Maps the framebuffer's physical page for PAGE of the /dev/fb0 mapping V, then V's protection (D133);
NIL when there is no framebuffer or the tables cannot be made.  The caller holds the process's memory lock."
  (let ((fb (framebuffer)))
    (and fb
         (not (eql 0 (%user-map-device space page
                                       (+ (framebuffer/address fb) (vma/offset v) (- page (vma/start v))))))
         (protect-filled space v page))))

(defun framebuffer-mapping-valid? (offset length)
  "True when there is a framebuffer, page aligned, and [OFFSET, OFFSET + LENGTH) lies within its pages."
  (let ((fb (framebuffer)))
    (and fb
         (zerop (logand (framebuffer/address fb) #.djos-constants:+hw-page-mask+))
         (<= 0 offset)
         (<= (+ offset length) (page-up (* (framebuffer/height fb) (framebuffer/pitch fb)))))))

;;; Shared file pages (D93)

(defvar *fill-space* nil
  "An address space no thread runs in, where a page is filled before a process maps its frame.")
(defvar *fill-lock* (make-mutex :name "page fill")
  "Mutex serializing use of the scratch address space while filling frames.")
(defconstant +fill-page+ #x1000 "Where *FILL-SPACE* holds the page being filled.")

(defun filled-frame (bytes keep)
  "A frame of the pool holding BYTES (an octet vector of at most 4096) then zeros, filled in
*FILL-SPACE*, with one count for a caller to map it by (INSTALL-FRAME) and, with KEEP, one more
(the page cache's); NIL when memory runs out."
  (call-with-mutex
   *fill-lock*
   (lambda ()
     (unless *fill-space*
       (let ((space (address-space-create)))
         (unless (eql space 0) (setq *fill-space* space))))
     (let ((frame (and *fill-space* (%user-map *fill-space* +fill-page+))))
       (when (and frame (not (eql frame 0)))
         (when (> (length bytes) 0)
           (%user-copy-out (%octet-data bytes) *fill-space* +fill-page+ (length bytes)))
         (%frame-retain frame)                ; the mapping's
         (when keep (%frame-retain frame))    ; the cache's
         (%user-unmap *fill-space* +fill-page+ 1)
         frame)))))

(defun install-frame (space v page frame)
  "Maps FRAME, which FILLED-FRAME counted for it, at PAGE, then V's protection; NIL when it could
not (FRAME's count goes back)."
  (cond ((null frame) nil)
        ((eql 0 (%user-map-frame space page frame)) (%frame-release frame) nil)
        (t (%frame-release frame)             ; %USER-MAP-FRAME counted the mapping
           (protect-filled space v page))))

(defun page-cache-frames ()
  "The frames the page cache keeps: its pages, and *FILL-SPACE*'s PML4 and three tables, once made
(one page at +FILL-PAGE+ needs one table at each level).  Tests that expect the frame pool to end
where it began leave these aside."
  (+ *page-cache-count* (if *fill-space* 4 0)))

(defconstant +page-cache-limit+ 16384 "The frames the page cache holds at most: 64 MiB.")
(defvar *page-cache* nil "File key -> a hash table of file page number -> frame; NIL until first used.")
(defvar *page-cache-count* 0 "The frames *PAGE-CACHE* holds.")
(defvar *page-cache-hits* 0 "The pages filled from the cache.")
(defvar *page-cache-generation* 0 "Moved by every change of a file: a fill that began before does not add.")
(defvar *page-cache-lock* (make-mutex :name "page cache")
  "Mutex protecting cached frame references, cache counters and the file change generation.")

(defun page-number (address)
  "Index a page by number, not its byte address: hash buckets use the low bits."
  (ash address #.(- djos-constants:+hw-page-shift+)))

(defun file-page-key (offset)
  "Use page numbers for aligned file offsets and keep any unaligned byte ranges distinct."
  (if (zerop (logand offset #.djos-constants:+hw-page-mask+)) (page-number offset) (lognot offset)))

(defun page-cache-lookup (key offset)
  "The cached frame of file KEY's page at OFFSET, or NIL; and the cache's generation."
  (call-with-mutex *page-cache-lock*
                   (lambda ()
                     (let ((pages (and *page-cache* (gethash key *page-cache*))))
                       (values (and pages (gethash (file-page-key offset) pages)) *page-cache-generation*)))))

(defun page-cache-add (key offset frame generation)
  "Records FRAME, of which the cache now holds a count, as file KEY's page at OFFSET, unless the
file changed since GENERATION or the page is there already: then the count goes back."
  (let ((keep nil) (release '()))
    (call-with-mutex
     *page-cache-lock*
     (lambda ()
       (unless *page-cache* (setq *page-cache* (make-hash-table :test 'equal)))
       (when (>= *page-cache-count* +page-cache-limit+)
         ;; full: let go of everything (mapped frames stay, by their own counts)
         (maphash (lambda (k pages) (declare (ignore k))
                    (maphash (lambda (o f) (declare (ignore o)) (push f release)) pages))
                  *page-cache*)
         (clrhash *page-cache*)
         (setq *page-cache-count* 0))
       (when (= generation *page-cache-generation*)
         (let ((index (file-page-key offset))
               (pages (or (gethash key *page-cache*)
                          (setf (gethash key *page-cache*) (make-hash-table)))))
           (unless (gethash index pages)
             (setf (gethash index pages) frame)
             (incf *page-cache-count*)
             (setq keep t))))))
    (unless keep (push frame release))
    (dolist (f release) (%frame-release f))))

(defun page-cache-forget (key)
  "File KEY is about to change: the cache lets go of its pages."
  (let ((release '()))
    (call-with-mutex
     *page-cache-lock*
     (lambda ()
       (setq *page-cache-generation* (+ *page-cache-generation* 1))
       (let ((pages (and *page-cache* (gethash key *page-cache*))))
         (when pages
           (maphash (lambda (o f) (declare (ignore o)) (push f release)) pages)
           (decf *page-cache-count* (hash-table-count pages))
           (remhash key *page-cache*)))))
    (dolist (f release) (%frame-release f))))

(pushnew 'page-cache-forget *file-change-hooks*)

(defun fill-shared-page (space v page source)
  "FILL-PAGE for a page of the open file SOURCE: its cached frame, else a frame filled with the
file's bytes there, which the cache then keeps too; mapped read-only and copy-on-write."
  (let* ((key (open-file-state/path source))
         (offset (+ (vma/offset v) (- page (vma/start v)))))
    (multiple-value-bind (frame generation) (page-cache-lookup key offset)
      (if (and frame (not (eql 0 (%user-map-frame space page frame))))
          (progn (incf *page-cache-hits*) (protect-filled space v page))
          (let ((filled (filled-frame (or (if (> (open-file-state/refs source) 0)
                                               (open-file-read source offset #.djos-constants:+hw-page-bytes+)
                                               (file-read-range key offset #.djos-constants:+hw-page-bytes+))
                                           (make-array 0 :element-type '(unsigned-byte 8)))
                                       t)))
            (when filled (page-cache-add key offset filled generation))
            (install-frame space v page filled))))))

(defun protect-filled (space v page)
  "Apply V's permissions to the newly filled PAGE in SPACE unless unrestricted, then return T."
  (unless (= (vma/protection v) 7)
    (protect-pages space page (+ page #.djos-constants:+hw-page-bytes+) (vma/protection v)))
  t)

(defun protect-pages (space start end protection)
  "Set PROTECTION on mapped pages in the page-aligned range [START, END) of SPACE."
  (when (< start end)
    (%user-protect space start (floor (- end start) #.djos-constants:+hw-page-bytes+) protection)))

(defconstant +program-base+ #x555555554000 "Where an ET_DYN program's lowest page goes (D88).")
(defconstant +interpreter-base+ #x7FFFF7000000 "Where a program's interpreter's lowest page goes (D88).")

(defun elf-mappings (space pages source)
  "Emit each maximal run of equal (protection . file displacement) entries once, independent
of hash iteration order. NIL displacement denotes pages already populated in SPACE."
  (let ((maps nil))
    (maphash
     (lambda (index entry)
       (unless (equal entry (gethash (1- index) pages))
         (let* ((start (ash index #.djos-constants:+hw-page-shift+))
                (end (let next ((i (1+ index)))
                       (if (equal entry (gethash i pages))
                           (next (1+ i))
                           (ash i #.djos-constants:+hw-page-shift+))))
                (protection (car entry)) (delta (cdr entry)))
           (unless (or delta (= protection 7))
             (protect-pages space start end protection))
           (push (make-vma start end protection (and delta source) (if delta (+ start delta) 0)) maps))))
     pages)
    maps))

(defun elf-load (space bytes &optional (base +program-base+) key)
  "Maps the PT_LOAD segments of the ELF executable BYTES into SPACE: an ET_EXEC file where it says,
an ET_DYN file with its lowest page at BASE (D88).  Returns its entry point, the ring-3 address of
its program headers (0 when no segment holds them), their number, the end of the highest segment,
the mappings made, the path its PT_INTERP names (or NIL), whether PT_GNU_STACK asks for an
executable stack, and the bias added to its addresses.  With KEY, the file's real path, a page that
lies wholly in one segment's file bytes is not written now: its mapping's source is the file, and
it is filled on first touch through the page cache (D93)."
  (unless (and (>= (length bytes) 64) (= (little-endian-u32 bytes 0) +elf-magic+)
               (= (aref bytes 4) +elfclass64+) (= (aref bytes 5) +elfdata2lsb+))
    (error "Not a 64-bit little-endian ELF file."))
  (unless (= (u16 bytes 18) +em-x86-64+)
    (error "Not an x86-64 ELF file."))
  (unless (member (u16 bytes 16) '(2 3))
    (error "Not an executable: neither ET_EXEC nor ET_DYN."))
  (let* ((dynamic (= (u16 bytes 16) +et-dyn+))
         (phoff (u64 bytes 32)) (phentsize (u16 bytes 54)) (phnum (u16 bytes 56))
         (headers '()) (low nil) (phdr nil) (top 0) (interp nil) (exec-stack t)
         (pages (make-hash-table)))      ; page number -> (protection . file displacement or NIL)
    (when (> (+ phoff (* phnum phentsize)) (length bytes))
      (error "The program headers lie outside the file."))
    (dotimes (i phnum)
      (let ((h (+ phoff (* i phentsize))))
        (push (list (little-endian-u32 bytes h) (little-endian-u32 bytes (+ h 4)) (u64 bytes (+ h 8)) (u64 bytes (+ h 16))
                    (u64 bytes (+ h 32)) (u64 bytes (+ h 40)))
              headers)))
    (setq headers (nreverse headers))
    (dolist (h headers)
      (destructuring-bind (type flags offset vaddr filesz memsz) h
        (constant-case type
          (+pt-load+ (setq low (min (or low vaddr) (logandc2 vaddr #.djos-constants:+hw-page-mask+))))
          (+pt-interp+
           (when (> (+ offset filesz) (length bytes))
             (error "The program's interpreter lies outside the file."))
           (setq interp (map 'string #'code-char
                             (subseq bytes offset (or (position 0 bytes :start offset :end (+ offset filesz))
                                                      (+ offset filesz))))))
          (+pt-gnu-stack+ (setq exec-stack (logtest flags +pf-x+))))
        (when (= type +pt-phdr+) (setq phdr vaddr))
        (when (and (= type +pt-load+) (null phdr) (<= offset phoff) (< phoff (+ offset filesz)))
          (setq phdr (+ vaddr (- phoff offset))))
        (when (> memsz (* 1024 1024 1024 64)) (error "A segment of the program is too large."))))
    (unless low (error "The program has no segment to load."))
    (let ((bias (if dynamic (- base low) 0))
          (source (and key (make-open-file key (length bytes)))))
      (dolist (h headers)
        (destructuring-bind (type flags offset vaddr filesz memsz) h
          (when (= type +pt-load+)
            (let ((vaddr (+ vaddr bias)))
              (when (or (> (+ offset filesz) (length bytes)) (> filesz memsz)
                        (>= (+ vaddr memsz) +process-user-limit+))
                (error "A segment of the program is malformed."))
              (setq top (max top (+ vaddr memsz)))
              ;; p_flags as a mapping's protection bits: read 1, write 2, execute 4
              (let* ((protection (logior (if (logtest flags +pf-r+) 1 0) (if (logtest flags +pf-w+) 2 0)
                                         (if (logtest flags +pf-x+) 4 0)))
                     (eager (cons protection nil))
                     (delta (- offset vaddr))
                     (lazy (and source (zerop (logand delta #.djos-constants:+hw-page-mask+))
                                (cons protection delta))))
                (do ((page (logandc2 vaddr #.djos-constants:+hw-page-mask+) (+ page #.djos-constants:+hw-page-bytes+)))
                    ((>= page (+ vaddr memsz)))
                  (let* ((index (page-number page)) (old (gethash index pages)))
                    (setf (gethash index pages)
                          (cond (old (cons (logior protection (car old)) nil))
                                ((and lazy (<= vaddr page)
                                      (<= (+ page #.djos-constants:+hw-page-bytes+) (+ vaddr filesz))) lazy)
                                (t eager))))))))))
      ;; the other pages now: zeroed, so the part beyond the file's bytes (.bss) reads 0
      (dolist (h headers)
        (destructuring-bind (type flags offset vaddr filesz memsz) h
          (declare (ignore flags))
          (when (= type +pt-load+)
            (let ((vaddr (+ vaddr bias)))
              (do ((page (logandc2 vaddr #.djos-constants:+hw-page-mask+) (+ page #.djos-constants:+hw-page-bytes+)))
                  ((>= page (+ vaddr memsz)))
                (unless (cdr (gethash (page-number page) pages))
                  (when (and (eql 0 (%user-query space page)) (eql 0 (%user-map space page)))
                    (error "No memory left for the program."))
                  (let ((from (max vaddr page)) (to (min (+ vaddr filesz) (+ page #.djos-constants:+hw-page-bytes+))))
                    (when (and (< from to)
                               (not (user-write space from bytes :start (+ offset (- from vaddr))
                                                                  :end (+ offset (- to vaddr)))))
                      (error "A segment of the program cannot be written.")))))))))
      (values (+ (u64 bytes 24) bias) (if phdr (+ phdr bias) 0) phnum top
              (elf-mappings space pages source) interp exec-stack bias))))

(defconstant +stack-top+ #x7FFFFFFFF000 "The top of a program's stack (ring 3).")
(defconstant +stack-bytes+ (* 8 1024 1024) "The size of a program's stack mapping (RLIMIT_STACK's usual).")

(defun initial-stack (space arguments environment auxiliary execfn &optional (stack-top +stack-top+))
  "Maps the stack of SPACE and writes the System V initial stack: argc, the argv and envp pointers
(each list ends in 0), the auxiliary vector (AUXILIARY, a list of type and value, then AT_RANDOM,
AT_PLATFORM and AT_EXECFN, the string EXECFN), and above them the strings and 16 random bytes.
Returns the stack pointer, 16-byte aligned."
  ;; the pages the initial stack takes are mapped now, the rest of the stack on first touch
  (flet ((add-string (size string) (+ size 9 (length string))))
    (let ((bytes (fold-left #'add-string (fold-left #'add-string 4096 arguments) environment)))
      (unless (map-user-range space (- stack-top (page-up (* 2 bytes))) stack-top)
        (error "No memory left for the program's stack."))))
  (let ((top stack-top))
    (flet ((put-string (string)
             (let ((b (make-array (1+ (length string)) :element-type '(unsigned-byte 8) :initial-element 0)))
               (dotimes (k (length string)) (setf (aref b k) (logand (char-code (char string k)) 255)))
               (setq top (- top (length b)))
               (user-write space top b)
               top)))
      (let* ((execfn (put-string execfn))
             (argv (mapcar #'put-string arguments))
             (envp (mapcar #'put-string environment))
             (platform (put-string "x86_64"))
             (random (let ((b (secure-random-octets 16)))
                       (setq top (logandc2 (- top 16) 15))
                       (user-write space top b)
                       top))
             ;; then AT_RANDOM AT_PLATFORM AT_EXECFN AT_NULL
             (items (append (list (length argv)) argv (list 0) envp (list 0)
                            auxiliary (list +at-random+ random +at-platform+ platform +at-execfn+ execfn +at-null+ 0)))
             (rsp (logandc2 (- top (* 8 (length items))) 15))
             (block (make-array (* 8 (length items)) :element-type '(unsigned-byte 8))))
        (let ((i 0))
          (dolist (item items) (put-u64 block (* 8 i) item) (incf i)))
        (user-write space rsp block)
        rsp))))
