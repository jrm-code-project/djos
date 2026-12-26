;;; -*- mode: lisp; -*-
;;; The environment (CLHS 25), package and hash-table iteration support, bit arrays (CLHS 15.2),
;;; and the remaining standard variables and constants.

(in-package "DJOS-SYSTEM")

;;; ---- limits

(defconstant call-arguments-limit 65536
  "Advertised exclusive bound on the number of arguments in a function call.")   ; APPLY verified with 300,000 arguments
(defconstant lambda-parameters-limit 4096
  "Advertised exclusive bound on the number of parameters in a lambda list.")
(defconstant multiple-values-limit 256
  "Advertised exclusive bound on the number of values a form can return.")

;;; ---- REPL variables (CLHS 25.1.1)

(defvar * nil "Primary value of the most recent REPL evaluation.")
(defvar ** nil "Primary value of the second most recent REPL evaluation.")
(defvar *** nil "Primary value of the third most recent REPL evaluation.")
(defvar + nil "Most recent form evaluated by the REPL.")
(defvar ++ nil "Second most recent form evaluated by the REPL.")
(defvar +++ nil "Third most recent form evaluated by the REPL.")
(defvar - nil "Form currently being evaluated by the REPL.")
(defvar / nil "List of all values from the most recent REPL evaluation.")
(defvar // nil "List of all values from the second most recent REPL evaluation.")
(defvar /// nil "List of all values from the third most recent REPL evaluation.")

;;; ---- packages

(defun symbols-of-packages (packages kinds)
  "Collect (symbol . status) pairs of the requested KINDS in PACKAGES order."
  (mapcan (lambda (designator) (package-symbols (find-package-or-lose designator) kinds)) packages))

(defun package-iterator-entries (package-list symbol-types)
  "Snapshot matching symbols as (symbol status package) triples for package iteration."
  (mapcan (lambda (designator)
            (let ((package (find-package-or-lose designator)))
              (mapcar (lambda (entry)
                        (destructuring-bind (symbol . status) entry (list symbol status package)))
                      (package-symbols package symbol-types))))
          (if (listp package-list) package-list (list package-list))))

(defun hash-table-iterator-entries (table)
  "Snapshot TABLE as (key value) pairs in MAPHASH order."
  (let ((result '()))
    (maphash (lambda (k v) (push (list k v) result)) table)
    (nreverse result)))

(defun iterator-next (cell)
  "Pop an entry from the list in CELL's car and return T followed by its fields, or NIL at end."
  (if (car cell)
      (let ((entry (pop (car cell))))
        (values-list (cons t entry)))
      nil))

(defun apply-package-options (name options)
  "Validate DEFPACKAGE options, create or update the named package and return it."
  (let ((nicknames '()) (use '("COMMON-LISP")) (use-given nil) (shadow '()) (shadowing-imports '())
        (imports '()) (exports '()) (interns '()))
    (dolist (option options)
      (let ((arguments (cdr option)))
        (case (car option)
          (:nicknames (setq nicknames (append nicknames (mapcar #'string arguments))))
          (:use (setq use (if use-given (append use arguments) arguments) use-given t))
          (:shadow (setq shadow (append shadow (mapcar #'string arguments))))
          (:shadowing-import-from (push (cons (string (car arguments)) (mapcar #'string (cdr arguments))) shadowing-imports))
          (:import-from (push (cons (string (car arguments)) (mapcar #'string (cdr arguments))) imports))
          (:export (setq exports (append exports (mapcar #'string arguments))))
          (:intern (setq interns (append interns (mapcar #'string arguments))))
          ((:documentation :size)
           (when (> (count (car option) options :key #'car) 1)
             (error 'simple-program-error :format-control "DEFPACKAGE option ~S appears twice." :format-arguments (list (car option)))))
          (t (error 'simple-program-error :format-control "Unknown DEFPACKAGE option ~S." :format-arguments (list option))))))
    ;; a name may appear in only one of :SHADOW, :SHADOWING-IMPORT-FROM, :IMPORT-FROM and :INTERN,
    ;; and not in both :INTERN and :EXPORT (CLHS DEFPACKAGE)
    (flet ((check-disjoint (a b)
             (let ((common (intersection a b :test #'string=)))
               (when common
                 (error 'simple-program-error :format-control "DEFPACKAGE: ~S given in conflicting options."
                                              :format-arguments (list common))))))
      (let ((groups (list shadow (mapcan (lambda (e) (copy-list (cdr e))) shadowing-imports)
                          (mapcan (lambda (e) (copy-list (cdr e))) imports) interns)))
        (mapl (lambda (tail) (dolist (b (cdr tail)) (check-disjoint (car tail) b))) groups))
      (check-disjoint interns exports))
    (let ((p (or (find-package name) (make-package name :use '()))))
      (dolist (n nicknames)
        (let ((other (find-package n)))
          ;; a name another package has is a correctable package error (CONTINUE drops it)
          (cond ((and other (not (eq other p)))
                 (cerror "Do not add the nickname." 'simple-package-error :package other
                         :format-control "~A already names the package ~A." :format-arguments (list n (package-name other))))
                ((not (member n (package-nicknames p) :test #'string=))
                 (setf (%object-ref p 2) (cons n (%object-ref p 2)))))))
      (shadow shadow p)
      (flet ((source-symbol (s from)
               ;; a missing symbol is a correctable package error (CONTINUE skips it)
               (multiple-value-bind (symbol status) (find-symbol s from)
                 (if status
                     (values symbol t)
                     (progn (cerror "Skip the symbol." 'simple-package-error :package (find-package from)
                                    :format-control "No symbol ~A in ~A." :format-arguments (list s from))
                            (values nil nil))))))
        (dolist (entry shadowing-imports)
          (dolist (s (cdr entry))
            (multiple-value-bind (symbol found) (source-symbol s (car entry))
              (when found (shadowing-import (list symbol) p)))))
        (use-package use p)
        (dolist (entry imports)
          (dolist (s (cdr entry))
            (multiple-value-bind (symbol found) (source-symbol s (car entry))
              (when found (import (list symbol) p))))))
      (dolist (s interns) (intern s p))
      (export (mapcar (lambda (s) (intern s p)) exports) p)
      p)))

;;; ---- places

(defun setf-function-fallback (symbol)
  "Return a writer for an encoded SETF function name if its expander is available at run time,
otherwise NIL."
  ;; code compiled before a DEFSETF or DEFINE-SETF-EXPANDER that was not at top level calls the
  ;; function |(SETF name)|; once the expander exists at run time, the call stores through it
  (let ((n (and (symbolp symbol) (symbol-name symbol))))
    (when (and n (> (length n) 7) (string= "(SETF " n :end2 6) (char= (char n (- (length n) 1)) #\))
               (eq (symbol-package symbol) (find-package "DJOS-SYSTEM")))
      (let* ((inner (subseq n 6 (- (length n) 1)))
             (colons (search "::" inner))
             (name (if colons
                       (and (find-package (subseq inner 0 colons))
                            (find-symbol (subseq inner (+ colons 2)) (subseq inner 0 colons)))
                       (or (find-symbol inner "COMMON-LISP") (find-symbol inner "DJOS-SYSTEM")))))
        (when (and name (or (gethash name *setf-expanders*) (gethash name *setf-expansion-functions*)))
          (lambda (new &rest arguments)
            ;; the arguments as variables: an expander may take them as places
            (let ((variables (mapcar (lambda (a) (declare (ignore a)) (gensym "ARG")) arguments)))
              (eval `(let ,(mapcar (lambda (v a) (list v (list 'quote a))) variables arguments)
                       (setf (,name ,@variables) ',new))))))))))

(defun get-setf-expansion (place &optional environment)
  "Return the temporaries, value forms, store variables, storing form and accessing form for PLACE
in ENVIRONMENT."
  (setf-expansion place environment))

;; COMPILER-MACRO-FUNCTION: symbols.lisp

;;; ---- bit arrays

(defun bit-array-op (operation array1 array2 result)
  "Apply OPERATION in row-major order, using zero for absent ARRAY2.  Return the destination array:
a fresh one for NIL, ARRAY1 for T, otherwise RESULT."
  (let ((result (cond ((null result) (make-array (array-dimensions array1) :element-type 'bit))
                      ((eq result t) array1)
                      (t result))))
    (dotimes (i (array-total-size array1) result)
      (setf (row-major-aref result i)
            (logand 1 (funcall operation (row-major-aref array1 i) (if array2 (row-major-aref array2 i) 0)))))))

(defun bit-and (a b &optional result)
  "Set a bit only where both A and B have ones.  RESULT selects a new array (NIL), A (T) or
the supplied destination array."
  (bit-array-op #'logand a b result))
(defun bit-ior (a b &optional result)
  "Set a bit wherever either A or B has a one, including where both do.  Return a fresh array
unless RESULT specifies A (T) or another destination."
  (bit-array-op #'logior a b result))
(defun bit-xor (a b &optional result)
  "Return a bit array marking positions where A and B differ.  RESULT defaults to a fresh
array; T stores the differences in A."
  (bit-array-op #'logxor a b result))
(defun bit-eqv (a b &optional result)
  "Return a bit array marking positions where A and B agree.  RESULT defaults to a fresh array;
T stores the matches in A."
  (bit-array-op #'logeqv a b result))
(defun bit-nand (a b &optional result)
  "Return zeros only where both A and B have ones.  Store the bits in a new array for NIL,
in A for T or in the given RESULT array."
  (bit-array-op #'lognand a b result))
(defun bit-nor (a b &optional result)
  "Return ones only where both A and B have zeros.  Store the bits in a new array for NIL,
in A for T or in the given RESULT array."
  (bit-array-op #'lognor a b result))
(defun bit-andc1 (a b &optional result)
  "Keep only the bits of B that are clear in A.  Return a fresh array by default, A for T
or the supplied RESULT array."
  (bit-array-op #'logandc1 a b result))
(defun bit-andc2 (a b &optional result)
  "Keep only the bits of A that are clear in B.  Return a fresh array by default, A for T
or the supplied RESULT array."
  (bit-array-op #'logandc2 a b result))
(defun bit-orc1 (a b &optional result)
  "Combine the complement of A with B by inclusive OR.  RESULT selects a fresh array (NIL),
A (T) or an explicit destination."
  (bit-array-op #'logorc1 a b result))
(defun bit-orc2 (a b &optional result)
  "Combine A with the complement of B by inclusive OR.  RESULT selects a fresh array (NIL),
A (T) or an explicit destination."
  (bit-array-op #'logorc2 a b result))
(defun bit-not (a &optional result)
  "Invert each bit of A into a fresh array or the supplied RESULT array.  T inverts A in place."
  (bit-array-op (lambda (x y) (declare (ignore y)) (lognot x)) a nil result))

;;; ---- time (CLHS 25.1.4): the CMOS real-time clock (taken as UTC) and the time-stamp counter

(defconstant internal-time-units-per-second 1000
  "Scale factor for converting internal clock counts to seconds.")

(defun leap-year? (year)
  "Return true if YEAR is a Gregorian leap year."
  (and (zerop (mod year 4)) (or (not (zerop (mod year 100))) (zerop (mod year 400)))))

(defun days-before-year (year)
  "Count days from 1 January 1900 to the start of YEAR."
  ;; days from 1900-01-01 to YEAR-01-01
  (let ((y (- year 1)))
    (- (+ (* 365 (- year 1900)) (floor y 4) (- (floor y 100)) (floor y 400))
       (+ (floor 1899 4) (- (floor 1899 100)) (floor 1899 400)))))

(defun days-before-month (month year)
  "Count days from the start of YEAR to the first day of MONTH, accounting for leap years."
  (+ (svref #(0 31 59 90 120 151 181 212 243 273 304 334) (- month 1))
     (if (and (> month 2) (leap-year? year)) 1 0)))

(defun encode-universal-time (second minute hour date month year &optional time-zone)
  "Convert a calendar time to seconds since 1900 UTC.  TIME-ZONE is hours west of UTC, default
zero; a two-digit year is taken within 50 years of the current year."
  (let* ((year (if (< year 100)
                   ;; the year within 50 years of the current one
                   (let* ((current (nth-value 5 (decode-universal-time (get-universal-time) 0)))
                          (candidate (+ year (* 100 (floor current 100)))))
                     (cond ((> (- candidate current) 50) (- candidate 100))
                           ((> (- current candidate) 50) (+ candidate 100))
                           (t candidate)))
                   year))
         (zone (or time-zone 0))
         (days (+ (days-before-year year) (days-before-month month year) (- date 1))))
    (+ (* days 86400) (* hour 3600) (* minute 60) second (rational (* zone 3600)))))

(defun decode-universal-time (universal-time &optional time-zone)
  "Return second, minute, hour, date, month, year, weekday (Monday is zero), NIL for daylight
saving and the zone in hours west of UTC (default zero)."
  (let* ((zone (or time-zone 0))
         (local (- universal-time (rational (* zone 3600)))))
    (multiple-value-bind (days seconds) (floor local 86400)
      (let ((year 1900))
        (do () (nil)
          (let ((length (if (leap-year? year) 366 365)))
            (if (< days length) (return) (setq days (- days length) year (+ year 1)))))
        (let ((month 1))
          (do () ((or (= month 12) (< days (days-before-month (+ month 1) year))))
            (setq month (+ month 1)))
          (multiple-value-bind (hour rest) (floor seconds 3600)
            (multiple-value-bind (minute second) (floor rest 60)
              (values second minute hour (+ 1 (- days (days-before-month month year))) month year
                      (mod (+ (floor local 86400) 0) 7) nil zone))))))))

(defun bcd (byte binary)
  "Decode a packed decimal RTC byte, or return BYTE unchanged in binary mode."
  (if binary byte (+ (* 10 (ash byte -4)) (logand byte 15))))

(defun read-rtc ()
  "Wait for two matching CMOS readings and return second, minute, hour, date, month and year,
assuming the century starts in 2000."
  ;; (values second minute hour date month year), read twice until two readings agree
  (flet ((read-once ()
           (do () ((zerop (logand (%cmos-read #x0A) #x80))))
           (let* ((status (%cmos-read #x0B)) (binary (logbitp 2 status)) (hour (%cmos-read 4)))
             (list (bcd (%cmos-read 0) binary) (bcd (%cmos-read 2) binary)
                   (let ((h (bcd (logand hour #x7F) binary)))
                     (if (or (logbitp 1 status) (not (logbitp 7 hour))) h (+ 12 (mod h 12))))
                   (bcd (%cmos-read 7) binary) (bcd (%cmos-read 8) binary)
                   (+ 2000 (bcd (%cmos-read 9) binary))))))
    (do () (nil)
      (let ((a (read-once)) (b (read-once)))
        (when (equal a b) (return (values-list a)))))))

(defun get-universal-time ()
  "Return seconds since 1 January 1900 UTC, taking the CMOS clock as UTC."
  (multiple-value-bind (second minute hour date month year) (read-rtc)
    (encode-universal-time second minute hour date month year 0)))

(defun get-decoded-time ()
  "Return the current UTC calendar fields as nine values like DECODE-UNIVERSAL-TIME."
  (decode-universal-time (get-universal-time)))

(defvar *tsc-origin* nil "Reading of READ-TSC at internal time zero, or NIL before calibration.")
(defvar *tsc-per-second* nil
  "Calibrated READ-TSC units per second (one quarter of the hardware counter frequency).")

(defun interrupt-field (offset)
  "Read a signed 64-bit value at byte OFFSET in the kernel interrupt state block."
  ;; a 64-bit field of the kernel's interrupt state block (DJOS-CONSTANTS:*INTERRUPT-FIELDS*), signed: a
  ;; canonical address in the upper half, such as the entry area's (D85), is a negative fixnum
  (let* ((address (+ (interrupt-state-address) offset))
         (high (%mem-ref32 (+ address 4))))
    (+ (%mem-ref32 address) (ash (if (logbitp 31 high) (- high #x100000000) high) 32))))

(defun allocate-vector ()
  "A device interrupt vector of the caller's own (49-239), or 0 when there is none left or the kernel
runs without interrupts.  Vectors are not given back (HAL.md 6.4; D95: once a kernel export)."
  (if (zerop (interrupt-field #.(djos-constants:interrupt-offset :scheduler)))
      0
      (let ((vector (djos-system::%lap ((:rcx (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :next-vector)) :raw))
                        (:rax :raw)
                      (mov :eax 1)
                      (lock (xadd (@ :rcx) :rax)))))
        (if (< vector #.djos-constants:+device-vector-end+) vector 0))))

(defun %user-query (pml4 address)
  "The frame (its identity address) of the ring-3 page mapped at ADDRESS in the address space whose
PML4 is PML4, or 0; maps nothing.  The walk takes no lock, as the kernel's did before D95: another
CPU may change the tables meanwhile, and the caller rechecks what it relies on."
  (if (not (< -1 address #.djos-constants:+user-limit+))
      0
      (do ((table pml4) (shift #.djos-constants:+pml4-shift+ (- shift #.djos-constants:+pt-index-bits+)))
          ((< shift #.djos-constants:+hw-page-shift+) table)
        (let* ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ shift) address))))
               (low (%mem-ref32 entry)))
          (when (zerop (logand low 1)) (return 0))
          (setq table (logand (+ low (ash (%mem-ref32 (+ entry 4)) 32)) #.djos-constants:+pte-frame-mask+))))))

(defun %call-with-kernel-lock (thunk)
  "Calls THUNK holding the kernel lock and returns its values (D96).  The lock is the one the
kernel's allocator, collector, page tables, DMA and frame pools and thread areas run under: it is
recursive, held by the CPU, and holds interrupts off, so no stop IPI parks the thread and no other
thread runs on its CPU meanwhile.  THUNK may allocate (a collection then runs right there) but must
not yield, wait, sleep or take a Lisp lock: the kernel stops the system with a message if it does.
However THUNK ends, the lock is released; a serious condition signalled inside is signalled again
outside the lock, so that no handler or debugger runs while it is held.  Nor does one for any other
condition (SIGNAL, WARN, BREAK): inside, only handlers THUNK itself establishes are seen, and there is
no debugger (D189)."
  (handler-case
      ;; the first cluster is this HANDLER-CASE's own
      (let ((*handler-clusters* (list (car *handler-clusters*)))
            (*break-on-signals* nil) (*debugger-hook* nil) (*debugger-interactive* nil))
        (%kernel-lock)
        (unwind-protect (funcall thunk) (%kernel-unlock)))
    (serious-condition (condition) (error condition))))

(defmacro %with-kernel-lock (&body body)
  "Runs BODY holding the kernel lock (D96; see %CALL-WITH-KERNEL-LOCK)."
  `(%call-with-kernel-lock (lambda () ,@body)))

;;; Ring-3 address spaces (D85, D93; D95 stage 2: once kernel exports).  Page-table entries are
;;; 64-bit words in frames of the pool, read and written through their identity addresses, under the
;;; kernel lock.  An entry is written in one store, so that no CPU's page walk sees half of it.

(defun %page-entry (address)
  "The page-table entry at ADDRESS, an integer (a bignum when its bit 63, XD, is set)."
  (+ (%mem-ref32 address) (ash (%mem-ref32 (+ address 4)) 32)))

(defun %page-entry-store (address low high)
  "Writes the page-table entry whose low and high 32-bit halves are LOW and HIGH at ADDRESS in one
64-bit store.  Halves keep an entry with its bit 63 (XD) set a pair of fixnums."
  (djos-system::%lap ((:rcx address :raw) (:rax low :raw) (:rdx high :raw))
      nil
    (shl :rdx 32)
    (or :rax :rdx)
    (mov (@ :rcx) :rax)))

(defun %page-entry-set (address entry)
  "Writes the page-table entry ENTRY at ADDRESS in one 64-bit store."
  (%page-entry-store address (ldb (byte 32 0) entry) (ldb (byte 32 32) entry))
  entry)

(defconstant +frame-mask-low+ #.(ldb (byte 32 0) djos-constants:+pte-frame-mask+)
  "The frame bits of an entry's low half.")
(defconstant +frame-mask-high+ #.(ash djos-constants:+pte-frame-mask+ -32)
  "The frame bits of an entry's high half.")

(defun entry-frame (low high)
  "The frame an entry with halves LOW and HIGH holds."
  (+ (logand low +frame-mask-low+) (ash (logand high +frame-mask-high+) 32)))

(defun %user-leaf (pml4 address)
  "The address of the entry for ADDRESS's page in its last table, or NIL and the first address past
what a missing table on the way would map (D86)."
  (do ((table pml4) (shift #.djos-constants:+pml4-shift+ (- shift #.djos-constants:+pt-index-bits+)))
      ((< shift #.djos-constants:+large-page-shift+)
       (values (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ #.djos-constants:+hw-page-shift+) address))) nil))
    (let* ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ shift) address))))
           (low (%mem-ref32 entry)))
      (unless (logbitp 0 low)
        (return (values nil (1+ (logior address (1- (ash 1 shift)))))))
      (setq table (entry-frame low (%mem-ref32 (+ entry 4)))))))

(defun kernel-pml4 ()
  "The PML4 of the address space the running code is in (CR3's frame)."
  (djos-system::%lap () (:rax :raw) (mov :rax :cr3) (and :rax #.(- djos-constants:+hw-page-bytes+))))

(defun user-page? (address)
  "True when ADDRESS is a page-aligned address in ring 3's half."
  (and (< -1 address #.djos-constants:+user-limit+) (zerop (logand address #.djos-constants:+hw-page-mask+))))

(defun %user-table (pml4 address levels)
  "The table LEVELS levels below PML4 on ADDRESS's way (4 gives the page's frame), each missing table
made from a zeroed frame (present, writable, user); NIL when the pool is empty.  Under the kernel
lock."
  (do ((table pml4) (shift #.djos-constants:+pml4-shift+ (- shift #.djos-constants:+pt-index-bits+)) (level 0 (1+ level)))
      ((= level levels) table)
    (let* ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ shift) address))))
           (value (%page-entry entry)))
      (if (logbitp 0 value)
          (setq table (logand value #.djos-constants:+pte-frame-mask+))
          (let ((frame (%frame-allocate)))
            (when (zerop frame) (return nil))
            (%page-entry-set entry (logior frame 7))
            (setq table frame))))))

(defun address-space-create ()
  "A new address space: the address of its PML4, a frame of the pool whose only entry is slot 511,
the entry area, shared with the kernel's (D85); 0 when the pool is empty."
  (%with-kernel-lock
    (let ((pml4 (%frame-allocate)))
      (unless (zerop pml4)
        (%page-entry-set (+ pml4 (* 8 #.djos-constants:+entry-pml4-slot+))
                         (%page-entry (+ (kernel-pml4) (* 8 #.djos-constants:+entry-pml4-slot+)))))
      pml4)))

(defun %user-map (pml4 address)
  "Maps a zeroed frame of the pool for ring 3 at ADDRESS, a lower-half page (present, writable,
user, executable), making the tables on the way, unless a page is mapped there already.  Returns
the page's frame (its identity address), or 0 when ADDRESS is not a lower-half page or the pool is
empty."
  (if (user-page? address)
      (%with-kernel-lock (or (%user-table pml4 address 4) 0))
      0))

(defun %user-map-frame (pml4 address frame)
  "Maps FRAME, a filled frame of the pool, at ADDRESS for ring 3, read-only and copy-on-write, and
counts it up (D93); the entry is written once, so no thread sees the page before its bytes.  Returns
FRAME, or 0 when a page is mapped there already, ADDRESS is not a lower-half page or the pool is
empty."
  (if (user-page? address)
      (%with-kernel-lock
        (let ((table (%user-table pml4 address 3)))
          (if (null table)
              0
              (let ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ #.djos-constants:+hw-page-shift+) address)))))
                (cond ((logbitp 0 (%page-entry entry)) 0)
                      (t (%frame-retain frame)
                         (%page-entry-set entry (logior frame #.(logior 5 djos-constants:+pte-copy-on-write+)))
                         frame))))))
      0))

(defun %user-map-device (pml4 address physical)
  "Maps the device page at PHYSICAL, page aligned and not in the frame pool, at ADDRESS for ring 3,
writable and never executable, marked +PTE-DEVICE+ so that nothing counts or frees it (D133).
Returns PHYSICAL, or 0 when a page is mapped there already, an address is not page aligned or the
pool cannot make the tables."
  (if (and (user-page? address) (> physical 0) (zerop (logand physical #.djos-constants:+hw-page-mask+)))
      (%with-kernel-lock
        (let ((table (%user-table pml4 address 3)))
          (if (null table)
              0
              (let ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ #.djos-constants:+hw-page-shift+) address)))))
                (cond ((logbitp 0 (%page-entry entry)) 0)
                      (t (%page-entry-store entry
                                            (logior (ldb (byte 32 0) physical) 7 #.djos-constants:+pte-device+)
                                            (logior (ash physical -32)
                                                    (if (/= 0 (interrupt-field #.(djos-constants:interrupt-offset :nx))) #x80000000 0)))
                         physical))))))
      0))

(defconstant +user-chunk-pages+ #.djos-constants:+pt-entries+
  "The most ring-3 pages one section of the kernel lock handles, the slots of one page table (D191).")

;; The walks below look neither at the user bit, which %USER-UNMAP and PROT_NONE clear, nor at the large-page
;; bit: in slot 511, the entry area shared with the kernel, they would take a 2 MiB page for a page table (D191).
(defun check-user-range (start pages)
  "Signal an error unless the PAGES pages from START lie in ring 3's half (D191).  To be called before the kernel
lock is taken: a trap inside a section stops the system (D190)."
  (unless (and (integerp start) (integerp pages) (<= 0 start) (<= 0 pages)
               (zerop (logand start #.djos-constants:+hw-page-mask+))
               (<= (+ start (* pages #.djos-constants:+hw-page-bytes+)) #.djos-constants:+user-limit+))
    (error "~S pages from ~S are not in ring 3's half." pages start)))

(defun %user-table-step (pml4 address end)
  "Under the kernel lock: the first page table that maps part of [ADDRESS, END), as the address of ADDRESS's (or
the first later page's) entry, the entries in it before END, and the address past them; or NIL, 0 and the
address to go on from, after at most +USER-CHUNK-PAGES+ tables found missing."
  (let step ((address address) (left +user-chunk-pages+))
    (if (or (>= address end) (= left 0))
        (values nil 0 (min address end))
        (multiple-value-bind (entry next) (%user-leaf pml4 address)
          (if (null entry)
              (step next (1- left))
              (let ((stop (min end (1+ (logior address #.djos-constants:+large-page-mask+)))))
                (values entry (ash (- stop address) #.(- djos-constants:+hw-page-shift+)) stop)))))))

(defun user-chunks (pml4 start pages function)
  "Call FUNCTION, in a kernel-lock section of its own each time, with the entry address and the entry count of each
page table's part of the PAGES pages from START; the sum of what it returns (D191).  Between sections any thread may
run: the caller keeps other changes of the range away, for a process by holding its memory lock."
  (check-user-range start pages)
  (let ((end (+ start (* pages #.djos-constants:+hw-page-bytes+))) (sum 0))
    (do ((address start)) ((>= address end) sum)
      (multiple-value-bind (done next)
          (%with-kernel-lock
            (multiple-value-bind (entry count next) (%user-table-step pml4 address end)
              (values (if entry (funcall function entry count) 0) next)))
        (setq sum (+ sum done) address next)))))

(defun %unmap-entries (entry count)
  "Under the kernel lock: %USER-UNMAP's work on COUNT entries of one page table from ENTRY."
  (let ((mapped 0) (end (+ entry (* 8 count))))
    (do ((entry entry (+ entry 8))) ((= entry end))
      (let ((low (%mem-ref32 entry)))
        (unless (and (zerop low) (zerop (%mem-ref32 (+ entry 4))))
          (%mem-set32 entry (logand low #xFFFFFFFA))   ; neither present nor user
          (incf mapped))))
    (unless (zerop mapped)
      (%tlb-shootdown)
      (do ((entry entry (+ entry 8))) ((= entry end))
        (let ((low (%mem-ref32 entry)) (high (%mem-ref32 (+ entry 4))))
          (unless (and (zerop low) (zerop high))
            (%page-entry-store entry 0 0)
            (unless (logtest low #.djos-constants:+pte-device+)
              (%frame-drop (entry-frame low high)))))))
    mapped))

(defun %user-unmap (pml4 start pages)
  "Unmaps every ring-3 page mapped in the PAGES pages from START and gives its frame back to the
pool (D86), a page table's part at a time, the lock free in between: first each entry made neither present
nor user, its frame still in it, then every CPU's TLB flushed (another thread of the process may run in ring 3
elsewhere, D87), then the entries cleared and the frames counted down.  Tables stay until %ADDRESS-SPACE-FREE.
Returns the pages unmapped; an error outside ring 3's half.  The caller holds the process's memory lock (D191)."
  (user-chunks pml4 start pages #'%unmap-entries))

(defun %user-protect (pml4 start pages protection)
  "Rewrites the entry of every ring-3 page mapped in the PAGES pages from START (D86) for
PROTECTION (bit 0 read, 1 write, 2 execute; 0 none): present always, so its frame stays the page's;
user unless PROTECTION is none; writable for write; execute-disable without execute when EFER.NXE is
on.  A copy-on-write page stays read-only and shared (D89; %USER-UNSHARE makes it writable).
A page table's part at a time, each followed by a TLB shootdown, the lock free in between.  Returns the pages
changed; an error outside ring 3's half.  The caller holds the process's memory lock (D191)."
  (let ((low-bits (if (zerop protection) 1 (logior 5 (if (logbitp 1 protection) 2 0))))
        (high-bits (if (and (/= protection 0) (not (logbitp 2 protection))
                            (/= 0 (interrupt-field #.(djos-constants:interrupt-offset :nx))))
                       #x80000000                  ; execute-disable, bit 63
                       0)))
    (user-chunks
     pml4 start pages
     (lambda (entry count)
       (let ((changed 0) (end (+ entry (* 8 count))))
         (do ((entry entry (+ entry 8))) ((= entry end))
           (let ((low (%mem-ref32 entry)) (high (%mem-ref32 (+ entry 4))))
             (unless (and (zerop low) (zerop high))
               (let ((new-low (logior (logand low +frame-mask-low+) low-bits
                                      (logand low #.djos-constants:+pte-device+))))
                 (when (logtest low #.djos-constants:+pte-copy-on-write+)
                   (setq new-low (logior (logand new-low #xFFFFFFFD) #.djos-constants:+pte-copy-on-write+)))
                 (%page-entry-store entry new-low (logior (logand high +frame-mask-high+) high-bits))
                 (incf changed)))))
         (unless (zerop changed) (%tlb-shootdown))   ; D87: another thread of the process may run elsewhere
         changed)))))

(defun %user-unshare (pml4 address)
  "When the ring-3 page at ADDRESS is copy-on-write, makes it writable (D89): its own frame when no
other entry holds it, else a copy in a new frame, the shared one counted down.  Returns 1, or 0 when
the page is not copy-on-write, ADDRESS is not a lower-half page or the pool is empty."
  (unless (user-page? address) (return-from %user-unshare 0))
  (%with-kernel-lock
    (let ((entry (%user-leaf pml4 address)))
      (if (null entry)
          0
          (let ((low (%mem-ref32 entry)) (high (%mem-ref32 (+ entry 4))))
            (if (not (and (logbitp 0 low) (logtest low #.djos-constants:+pte-copy-on-write+)))
                0
                (let* ((frame (entry-frame low high))
                       (flags (logior (logand low #.(lognot (logior #xFFFFF000 djos-constants:+pte-copy-on-write+))
                                                  #xFFFFFFFF)
                                      2))           ; writable, no longer copy-on-write
                       (high-flags (logand high #.(logand (lognot (ash djos-constants:+pte-frame-mask+ -32)) #xFFFFFFFF))))
                  (if (= 1 (%mem-ref32 (%frame-count-address frame)))
                      (%page-entry-store entry (logior (logand low +frame-mask-low+) flags) high)
                      (let ((copy (%frame-allocate)))
                        (when (zerop copy) (return-from %user-unshare 0))
                        (djos-system::%lap ((:rsi frame :raw) (:rdi copy :raw))
                            nil
                          (xor :ecx :ecx)
                          (:label :copy)
                          (mov :rdx (@ (+ :rsi (* :rcx 8))))
                          (mov (@ (+ :rdi (* :rcx 8))) :rdx)
                          (add :ecx 1)
                          (cmp :ecx #.djos-constants:+hw-page-words+)
                          (jb :copy))
                        (%frame-release frame)
                        (%page-entry-store entry
                                           (logior (ldb (byte 32 0) copy) flags)
                                           (logior (ash copy -32) high-flags))))
                  (%tlb-shootdown)
                  1)))))))

(defun %interrupt-field-add (offset delta)
  "Adds DELTA to the 64-bit field at OFFSET of the kernel's interrupt state block.  Under the kernel
lock, which every writer of such a counter holds."
  (djos-system::%lap ((:rcx (+ (interrupt-state-address) offset) :raw) (:rax delta :raw))
      nil
    (mov :rdx (@ :rcx))
    (add :rdx :rax)
    (mov (@ :rcx) :rdx)))

(defun %tlb-generation-advance ()
  "Moves the TLB generation on (D90), so that no CPU finds a PCID slot current for a PML4 frame that
comes back as another address space's.  Under the kernel lock."
  (%interrupt-field-add #.(djos-constants:interrupt-offset :tlb-generation) 1))

(defun %table-entry (pml4 address shift)
  "Under the kernel lock: the address of the entry of ADDRESS in the table whose entries map 1 << SHIFT bytes each,
or NIL and the first address past what a missing table maps."
  (do ((table pml4) (at #.djos-constants:+pml4-shift+ (- at #.djos-constants:+pt-index-bits+))) (nil)
    (let* ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ at) address)))) (low (%mem-ref32 entry)))
      (cond ((= at shift) (return (values entry nil)))
            ((not (logbitp 0 low)) (return (values nil (1+ (logior address (1- (ash 1 at)))))))
            (t (setq table (entry-frame low (%mem-ref32 (+ entry 4)))))))))

(defun %drop-table (entry)
  "Under the kernel lock: clear ENTRY and give the table it holds, if any, back to the pool."
  (let ((low (%mem-ref32 entry)) (high (%mem-ref32 (+ entry 4))))
    (unless (and (zerop low) (zerop high))
      (%page-entry-store entry 0 0)
      (%frame-drop (entry-frame low high)))))

(defun %free-step (pml4 address)
  "Under the kernel lock: give back the page table of ADDRESS, 2 MiB aligned, with its pages, or skip missing
ones; the address to go on from.  A directory goes with the last of its tables."
  (let step ((address address) (left +user-chunk-pages+))
    (if (or (= left 0) (>= address #.djos-constants:+user-limit+))
        address
        (multiple-value-bind (entry next) (%table-entry pml4 address #.djos-constants:+large-page-shift+)
          (let* ((low (if entry (%mem-ref32 entry) 0)) (present? (logbitp 0 low))
                 (next (or next (+ address #.djos-constants:+large-page-bytes+))))
            (when present?
              (let ((table (entry-frame low (%mem-ref32 (+ entry 4)))))
                (dotimes (k #.djos-constants:+pt-entries+)
                  (let* ((leaf (+ table (* 8 k))) (low (%mem-ref32 leaf)) (high (%mem-ref32 (+ leaf 4))))
                    (unless (or (and (zerop low) (zerop high)) (logtest low #.djos-constants:+pte-device+))
                      (%frame-drop (entry-frame low high)))))
                (%drop-table entry)))
            ;; the last address of a directory, then of a directory pointer table, is behind NEXT
            (dolist (shift '(#.djos-constants:+pdpt-shift+ #.djos-constants:+pml4-shift+))
              (when (zerop (logand next (1- (ash 1 shift))))
                (let ((entry (%table-entry pml4 (1- next) shift))) (when entry (%drop-table entry)))))
            (if present? next (step next (1- left))))))))

(defun %address-space-free (pml4)
  "Gives back every frame of PML4's lower half, pages and tables, then PML4 itself (D86), a page table at a time,
the kernel lock free in between.  No thread may run in the address space any more, nor use it from Lisp.  PML4 goes
last, in one section with the step of the TLB generation: until then no other address space can have it."
  (do ((address 0)) ((>= address #.djos-constants:+user-limit+))
    (setq address (%with-kernel-lock (%free-step pml4 address))))
  (%with-kernel-lock
    (%frame-drop pml4)
    (%tlb-generation-advance))
  nil)

(defun %fork-step (pml4 copy address)
  "Under the kernel lock: share the pages of the page table of ADDRESS, 2 MiB aligned, with the address space COPY
(D89), each read-only and copy-on-write in both, its frame counted once more, and shoot PML4's old translations
down; or skip missing tables.  The address to go on from, or NIL when the pool is empty."
  (multiple-value-bind (entry count next) (%user-table-step pml4 address #.djos-constants:+user-limit+)
    (if (null entry)
        next
        (let ((table (%user-table copy (- next #.djos-constants:+large-page-bytes+) 3)) (narrowed nil))
          (when table
            (dotimes (k count)
              (let* ((from (+ entry (* 8 k))) (to (+ table (* 8 k))) (low (%mem-ref32 from)))
                (when (logbitp 0 low)
                  (let ((high (%mem-ref32 (+ from 4))))
                    (if (logtest low #.djos-constants:+pte-device+)
                        (%page-entry-store to low high)   ; device memory stays shared and writable
                        (let ((shared (logior (logand low #xFFFFFFFD) #.djos-constants:+pte-copy-on-write+)))
                          (when (logbitp 1 low) (setq narrowed t))
                          (%page-entry-store from shared high)
                          (%page-entry-store to shared high)
                          (%frame-count-add (entry-frame low high) 1)))))))
            (when narrowed (%tlb-shootdown))
            next)))))

(defun %address-space-fork (pml4)
  "A new address space mapping PML4's pages, every one shared copy-on-write by both (D89); 0 when the pool is
empty.  A page table at a time, the kernel lock free in between: the caller holds the process's memory lock, so
that a thread of it that writes a page already shared waits for the whole fork."
  (let ((copy (address-space-create)) (whole nil))
    (if (zerop copy)
        0
        (unwind-protect
             (do ((address 0)) ((or (null address) (>= address #.djos-constants:+user-limit+))
                                (setq whole address)
                                (if whole copy 0))
               (setq address (%with-kernel-lock (%fork-step pml4 copy address))))
          (unless whole (%address-space-free copy))))))

(defun %user-frame (pml4 address write)
  "The identity address of the frame behind ring 3's page at ADDRESS, when every level maps it present
and user and, for WRITE, the page is writable; NIL otherwise.  Under the kernel lock."
  (do ((table pml4) (shift #.djos-constants:+pml4-shift+ (- shift #.djos-constants:+pt-index-bits+)))
      ((< shift #.djos-constants:+hw-page-shift+) table)
    (let* ((entry (+ table (* 8 (ldb (byte #.djos-constants:+pt-index-bits+ shift) address))))
           (low (%mem-ref32 entry)))
      (unless (= 5 (logand low 5)) (return nil))            ; present and user
      (when (and write (= shift #.djos-constants:+hw-page-shift+) (not (logbitp 1 low))) (return nil))
      (setq table (entry-frame low (%mem-ref32 (+ entry 4)))))))

(defun user-page-writable? (pml4 address)
  "Whether ring 3 may write its page at ADDRESS now."
  (%with-kernel-lock (and (%user-frame pml4 address t) t)))

(defun %user-copy (octets pml4 address count write)
  "Copies COUNT bytes between ring 3's memory at ADDRESS and OCTETS from index 0 (D85): into OCTETS,
or out of them when WRITE.  Page by page under the kernel lock, which is free after every +USER-CHUNK-PAGES+
pages' bytes, through each frame's identity address, so the kernel never touches a ring-3 address and SMEP and SMAP
can stay on.  Returns the bytes copied: fewer than COUNT when a page is not mapped for ring 3."
  (unless (octets? octets) (error 'type-error :datum octets :expected-type '(simple-array (unsigned-byte 8) (*))))
  (let next ((done 0))
    (if (>= done count)
        done
        (let* ((stop (min count (+ done (* +user-chunk-pages+ #.djos-constants:+hw-page-bytes+))))
               (reached (%with-kernel-lock (%user-copy-chunk octets pml4 address done stop write))))
          (if (< reached stop) reached (next reached))))))

(defun %user-copy-chunk (octets pml4 address start count write)
  "Under the kernel lock: %USER-COPY of the bytes START to COUNT; the index reached.  OCTETS' data address is taken
only inside the copy (D87: a collection may move the vector while the thread waits for the lock), and the loop
allocates nothing, so no collection runs while it is held."
  (do ((done start)) ((>= done count) done)
    (let ((at (+ address done)))
      (unless (< -1 at #.djos-constants:+user-limit+) (return done))
      (let ((frame (%user-frame pml4 at write)))
        (unless frame (return done))
        (let* ((offset (logand at #.djos-constants:+hw-page-mask+))
               (length (min (- #.djos-constants:+hw-page-bytes+ offset) (- count done))))
          (djos-system::%lap ((:rsi (+ frame offset) :raw) (:rdi octets) (:rcx length :raw)
                              (:rdx done :raw) (:rax (if write 1 0) :raw))
              nil
            (add :rdi #.(- 16 djos-constants:+other-lowtag+))   ; the data
            (add :rdi :rdx)
            (test :rax :rax)
            (je :copy)
            (mov :rax :rsi)                   ; out of the vector: the data is the source
            (mov :rsi :rdi)
            (mov :rdi :rax)
            (:label :copy)
            (rep (movs :byte)))
          (incf done length))))))

(defun %user-copy-in (octets pml4 address count)
  "COUNT bytes of ring 3's memory at ADDRESS into OCTETS from index 0 (the caller checks COUNT against
its length); the bytes copied, fewer when a page is not mapped for ring 3."
  (%user-copy octets pml4 address count nil))

(defun %user-copy-out (octets pml4 address count)
  "OCTETS' first COUNT bytes to ring 3's memory at ADDRESS, whose pages must be writable; the bytes
copied."
  (%user-copy octets pml4 address count t))

;;; Thread areas (D45 step 4, THREADS.md 10; D95 stage 2: once the kernel's THREAD-CREATE).  An area is
;;; a 2 MiB guard page (unmapped), the thread's control stack and its block, in that order, so the
;;; block's address is the stack's top.  Areas come from the boot heap above thread 0's stack, or
;;; from dead threads (the kernel's THREAD-EXIT puts them on :FREE-AREAS), under the kernel lock.

(defun %word (address)
  "The 64-bit word at ADDRESS, an address or a count (not a heap object)."
  (+ (%mem-ref32 address) (ash (%mem-ref32 (+ address 4)) 32)))

(defun %word-set (address value)
  "Stores VALUE, a fixnum, as the 64-bit word at ADDRESS, in one store."
  (djos-system::%lap ((:rcx address :raw) (:rax value :raw)) nil
    (mov (@ :rcx) :rax))
  value)

(defun %words-fill (address count value)
  "Stores VALUE, a fixnum, in COUNT 64-bit words from ADDRESS."
  (djos-system::%lap ((:rdi address :raw) (:rcx count :raw) (:rax value :raw)) nil
    (rep (stos :qword))))

;;; Text console. Only the shadow is read during scrolling, never video memory.  The rows that leave the
;;; shadow go to a ring in the heap, which Page Up shows (D187); its variables are in streams.lisp, and
;;; only code that holds the kernel lock changes them.
;;;
;;; A cell (D188) is a 32-bit word: a character's code, with +CELL-RIGHT+ in the right half of a character
;;; two cells wide, or a space with +CELL-PAD+ in a row's last cell that such a character did not fit.  Above
;;; those bits is its color (D216), a pen as in *CONSOLE-PEN*; 0, a blank cell's too, is the usual one.

(defconstant +cell-code+ #x1FFFFF "The bits of a cell that are its character's code.")
(defconstant +cell-right+ #x200000 "Set in the right half of a character two cells wide.")
(defconstant +cell-pad+ #x400000 "Set in a blank last cell that a wide character skipped.")
(defconstant +cell-color-shift+ 24 "Where a cell's color is, five bits.")

(defun console-cell-ink (cell foreground)
  "The pixel value of CELL's color, FOREGROUND if it has none of its own.  Allocates nothing."
  (let* ((pen (logand (ash cell (- +cell-color-shift+)) 31)) (color (logand pen 15)))
    (if (zerop pen)
        foreground
        (let ((rgb (svref '#(0        #x0C0C0C #xC50F1F #x13A10E #xC19C00 #x0037DA #x881798 #x3A96DD #xCCCCCC
                             #xFFFFFF #x8A8A8A #xE74856 #x16C60C #xF9F1A5 #x3B78FF #xB4009E #x61D6D6 #xF2F2F2)
                          (if (logtest pen 16) (+ color 9) color))))
          (if (zerop (%mem-ref32 (+ (console-block) #.(djos-constants:console-offset :pixel-format))))
              (logior (ash rgb -16) (logand rgb #xFF00) (ash (logand rgb 255) 16)) ; red is the low byte
              rgb)))))

(defun console-font-entry (code)
  "What *CONSOLE-FONT* (tools/mkfont.py) says of CODE: twice the offset of its glyph, plus 1 if that is
two cells wide; or 0 without a glyph or without the font."
  (let ((font *console-font*))
    (if (or (null font) (> code #xFFFF))
        0
        (let* ((at (+ 16 (* 2 (ash code -8))))
               (page (logior (%octet-ref font at) (ash (%octet-ref font (1+ at)) 8))))
          (if (zerop page)
              0
              (let ((at (+ 528 (* 1024 (1- page)) (* 4 (logand code 255)))))
                (logior (%octet-ref font at) (ash (%octet-ref font (+ at 1)) 8)
                        (ash (%octet-ref font (+ at 2)) 16) (ash (%octet-ref font (+ at 3)) 24))))))))

(defun console-columns (code)
  "How many cells the character CODE takes on the console: 2 if its glyph is 16 pixels wide, else 1."
  (if (<= 32 code 126) 1 (1+ (logand (console-font-entry code) 1))))

(defun console-glyph (code right?)
  "Where the 16 bytes of CODE's glyph are, its right half if RIGHT?: an octet vector and an index, or NIL
and an address in the kernel's font.  A character without a glyph is U+FFFD, and a question mark
until the font is loaded.  Allocates nothing."
  (let ((entry (if (<= 32 code 126) 0 (console-font-entry code))))
    (when (and (zerop entry) (not (<= 32 code 126)))
      (setq entry (console-font-entry #xFFFD)))
    (if (zerop entry)
        (values nil (+ (console-font-address) (* 16 (- (if (<= 32 code 126) code 63) 32))))
        (values *console-font* (+ (ash entry -1) (if right? 16 0))))))

(defun %console-cell (column row cell inverse)
  "Draw CELL's 8 by 16 pixels at COLUMN and ROW, swapping ink and background if INVERSE.  While windows have the screen
(D199) only note that something changed."
  (when *console-redirected*
    (setq *console-changed* t)
    (return-from %console-cell nil))
  (let* ((block (console-block))
         (pitch (%mem-ref32 (+ block #.(djos-constants:console-offset :stride))))
         (base (+ (%word (+ block #.(djos-constants:console-offset :fb-base)))
                  (* row 16 pitch) (* column 32)))
         (fg (console-cell-ink cell (%mem-ref32 (+ block #.(djos-constants:console-offset :foreground)))))
         (bg (%mem-ref32 (+ block #.(djos-constants:console-offset :background))))
         (ink (if inverse bg fg)) (paper (if inverse fg bg)))
    (multiple-value-bind (font glyph) (console-glyph (logand cell +cell-code+) (logtest cell +cell-right+))
      (let scan ((y 0) (line base))
        (when (< y 16)
          (let pixels ((x 0) (bits (if font (%octet-ref font (+ glyph y)) (%mem-ref8 (+ glyph y)))))
            (when (< x 8)
              (%mem-set32 (+ line (* x 4)) (if (= (logand bits 128) 0) paper ink))
              (pixels (+ x 1) (+ bits bits))))
          (scan (+ y 1) (+ line pitch)))))))

(defun %scrollback-save (shadow cols)
  "Copy the shadow's top row, about to be lost, over the ring's oldest.  Under the kernel lock."
  (let ((ring *scrollback*))
    (when ring
      (let ((base (* 4 cols *scrollback-next*)))
        (dotimes (x cols)
          (let ((cell (%mem-ref32 (+ shadow (* 4 x)))) (at (+ base (* 4 x))))
            (%octet-set ring at (logand cell 255))
            (%octet-set ring (+ at 1) (logand (ash cell -8) 255))
            (%octet-set ring (+ at 2) (logand (ash cell -16) 255))
            (%octet-set ring (+ at 3) (logand (ash cell -24) 255)))))
      (setq *scrollback-next* (mod (1+ *scrollback-next*) +scrollback-rows+)
            *scrollback-count* (min (1+ *scrollback-count*) +scrollback-rows+)))))

(defun %console-view-cell (view column row shadow cols)
  "The cell COLUMN and ROW of the screen show when it is VIEW rows back.  Under the kernel lock."
  (let ((live (- row view)))             ; the row of the live screen, or -1 for the newest saved one
    (if (minusp live)
        (let ((ring *scrollback*)
              (at (* 4 (+ (* cols (mod (+ *scrollback-next* live) +scrollback-rows+)) column))))
          (logior (%octet-ref ring at) (ash (%octet-ref ring (+ at 1)) 8) (ash (%octet-ref ring (+ at 2)) 16)
                  (ash (%octet-ref ring (+ at 3)) 24)))
        (%mem-ref32 (+ shadow (* 4 (+ (* live cols) column)))))))

(defun %console-show (view)
  "Show the screen VIEW rows back (0 the live one, with its cursor), repainting only changed cells.
Under the kernel lock, with a framebuffer."
  (let* ((block (console-block)) (old *console-view*)
         (shadow (%word (+ block #.(djos-constants:console-offset :shadow))))
         (cols (%mem-ref32 (+ block #.(djos-constants:console-offset :cols))))
         (rows (%mem-ref32 (+ block #.(djos-constants:console-offset :rows))))
         (x (%mem-ref32 (+ block #.(djos-constants:console-offset :col))))
         (y (%mem-ref32 (+ block #.(djos-constants:console-offset :row)))))
    (unless (= view old)
      ;; the cursor's cell first: it is in inverse video, which the comparison below cannot see
      (when (zerop old)
        (%console-cell x y (%console-view-cell 0 x y shadow cols) nil))
      (dotimes (row rows)
        (dotimes (column cols)
          (let ((cell (%console-view-cell view column row shadow cols)))
            (unless (= cell (%console-view-cell old column row shadow cols))
              (%console-cell column row cell nil)))))
      (when (zerop view)
        (%console-cell x y (%console-view-cell 0 x y shadow cols) t))
      (setq *console-view* view))))

(defun console-page (pages)
  "Move the screen PAGES pages back into the scrollback, or towards the live screen if negative.
Pages overlap by one row.  Without a framebuffer do nothing."
  (%with-kernel-lock
    (when (logtest (console-flags) 2)
      (let ((rows (%mem-ref32 (+ (console-block) #.(djos-constants:console-offset :rows)))))
        (%console-show (max 0 (min *scrollback-count* (+ *console-view* (* pages (max 1 (1- rows)))))))))))

(defun scrollback-start ()
  "Begin keeping the rows that scroll off the framebuffer console, unless they are kept already."
  (when (and (null *scrollback*) (logtest (console-flags) 2))
    (let ((ring (%octet-data             ; four bytes a cell
                 (make-array (* 4 +scrollback-rows+
                                (%mem-ref32 (+ (console-block) #.(djos-constants:console-offset :cols))))
                             :element-type '(unsigned-byte 8)))))
      (%with-kernel-lock
        (setq *scrollback-next* 0 *scrollback-count* 0 *console-view* 0 *scrollback* ring)))))

(defun %console-scroll (shadow cols rows clear)
  "Scroll the shadow grid up one row, saving the top one, or blank it if CLEAR, repainting only changed
cells."
  (unless clear (%scrollback-save shadow cols))
  (let next ((x 0) (y 0) (address shadow))
    (when (< y rows)
      (let ((cell (if (or clear (= (+ y 1) rows)) 32 (%mem-ref32 (+ address (* 4 cols))))))
        (unless (= cell (%mem-ref32 address))
          (%mem-set32 address cell)
          (%console-cell x y cell nil)))
      (if (= (+ x 1) cols)
          (next 0 (+ y 1) (+ address 4))
          (next (+ x 1) y (+ address 4))))))

(defun %console-put (shadow cols x y cell)
  "Store CELL at X, Y of the shadow and draw it.  If that cuts a wide character in two, blank the half that
is left."
  (flet ((store (x cell)
           (%mem-set32 (+ shadow (* 4 (+ (* y cols) x))) cell)
           (%console-cell x y cell nil))
         (right? (x)
           (logtest (%mem-ref32 (+ shadow (* 4 (+ (* y cols) x)))) +cell-right+)))
    (when (and (plusp x) (right? x) (not (logtest cell +cell-right+)))
      (store (1- x) 32))
    (when (and (< (1+ x) cols) (right? (1+ x)))
      (store (1+ x) 32))
    (store x cell)))

(defun %console-grid-character (code &optional wrap-back)
  "Process the character CODE on the text grid, updating the shadow, scrolling and drawing the cursor.  A
wide character takes two cells, and goes to the next row if only one is left."
  (let* ((block (console-block))
         (shadow (%word (+ block #.(djos-constants:console-offset :shadow))))
         (cols (%mem-ref32 (+ block #.(djos-constants:console-offset :cols))))
         (rows (%mem-ref32 (+ block #.(djos-constants:console-offset :rows))))
         (col (+ block #.(djos-constants:console-offset :col)))
         (row (+ block #.(djos-constants:console-offset :row)))
         (x (%mem-ref32 col)) (y (%mem-ref32 row)))
    (flet ((cell (x y) (%mem-ref32 (+ shadow (* 4 (+ (* y cols) x)))))
           (next-row ()
             (setq x 0)
             (if (= (+ y 1) rows)
                 (%console-scroll shadow cols rows nil)
                 (incf y))))
      (cond ((>= code 32)
             (let ((wide? (and (= (console-columns code) 2) (> cols 1)))
                   (color (if (= code 32) 0 (ash *console-pen* +cell-color-shift+))))
               (when (and wide? (= (1+ x) cols))
                 (%console-put shadow cols x y (logior 32 +cell-pad+))
                 (next-row))
               (%console-put shadow cols x y (logior code color))
               (incf x)
               (when wide?
                 (%console-put shadow cols x y (logior code +cell-right+ color))
                 (incf x))))
            (t
             (%console-cell x y (cell x y) nil)
             (case code
               (8 (cond ((plusp x) (decf x))
                        ((and wrap-back (plusp y))
                         (decf y)
                         (setq x (1- cols))
                         ;; line editing counts characters' cells, not the one a wide character skipped
                         (when (and (plusp x) (logtest (cell x y) +cell-pad+)) (decf x)))))
               (9 (setq x (logand (+ x 8) -8)))
               (10 (setq x cols))
               (12 (%console-scroll shadow cols rows t) (setq x 0 y 0))
               (13 (setq x 0)))))
      (when (>= x cols) (next-row))
      (%word-set col x)
      (%word-set row y)
      (%console-cell x y (cell x y) t))))

(defun utf-8-second-byte? (lead-bits left byte)
  "Whether BYTE may follow a lead byte with the payload LEAD-BITS that announced LEFT more: false for
overlong forms, surrogates and codes above #x10FFFF."
  (cond ((= left 2) (case lead-bits (0 (>= byte #xA0)) (#xD (< byte #xA0)) (t t)))
        ((= left 3) (case lead-bits (0 (>= byte #x90)) (4 (< byte #x90)) (t t)))
        (t t)))

(defun pen-with-parameter (pen parameter)
  "PEN after the parameter PARAMETER of ESC [ ... m: 0 resets it, 1 and 22 turn bright on and off, 30-37 and 90-97 choose a
color, 39 the usual one.  Others change nothing, but 38 and 48, whose arguments would look like parameters, give NIL."
  (cond ((null pen) nil)
        ((= parameter 0) 0)
        ((= parameter 1) (logior pen 16))
        ((= parameter 22) (logand pen 15))
        ((<= 30 parameter 37) (logior (logand pen 16) (- parameter 29)))
        ((= parameter 39) (logand pen 16))
        ((<= 90 parameter 97) (logior 16 (- parameter 89)))
        ((or (= parameter 38) (= parameter 48)) nil)
        (t pen)))

(defun %console-escape (byte)
  "Take BYTE if it belongs to an escape sequence, and return whether it does (D216).  Colors, ESC [ ... m, set the pen; the
grid has no use for the others and drops them.  A byte that cannot go on a sequence ends it and is not taken.  Under the
kernel lock."
  (cond ((= byte 27) (setq *console-escape* :start) t)
        ((null *console-escape*) nil)
        ((not (<= 32 byte 126)) (setq *console-escape* nil) nil)
        ((eq *console-escape* :start)
         (cond ((= byte 91) (setq *console-escape* :parameters *console-parameter* 0 *console-next-pen* *console-pen*))
               ((>= byte 48) (setq *console-escape* nil))) ; else more of it is to come
         t)
        ((<= 48 byte 57)
         (setq *console-parameter* (min 9999 (+ (* 10 *console-parameter*) (- byte 48))))
         t)
        ((= byte 59)
         (setq *console-next-pen* (pen-with-parameter *console-next-pen* *console-parameter*) *console-parameter* 0)
         t)
        ((< byte 64) (setq *console-next-pen* nil) t) ; a private sequence
        (t (when (= byte 109)
             (setq *console-pen* (or (pen-with-parameter *console-next-pen* *console-parameter*) *console-pen*)))
           (setq *console-escape* nil)
           t)))

(defun %console-grid-utf-8 (byte wrap-back)
  "Give the text grid the character BYTE completes, if any (D187).  A malformed or interrupted sequence is
one replacement character, and the byte that interrupted it counts afresh.  Under the kernel lock."
  (cond ((and (plusp *console-utf-8-left*) (= (logand byte #xC0) #x80)
              (utf-8-second-byte? *console-utf-8-code* *console-utf-8-left* byte))
         (setq *console-utf-8-code* (logior (ash *console-utf-8-code* 6) (logand byte #x3F))
               *console-utf-8-left* (1- *console-utf-8-left*))
         (when (zerop *console-utf-8-left*) (%console-grid-character *console-utf-8-code* wrap-back)))
        (t
         (when (plusp *console-utf-8-left*)
           (setq *console-utf-8-left* 0)
           (%console-grid-character #xFFFD))
         (let ((left (utf-8-bytes-after byte)))
           (cond ((%console-escape byte))
                 ((< byte #x80) (%console-grid-character byte wrap-back))
                 ((zerop left) (%console-grid-character #xFFFD))
                 (t (setq *console-utf-8-code* (logand byte (ash #x3F (- left)))
                          *console-utf-8-left* left)))))))

(defun console-byte (byte &optional wrap-back)
  "Keep the cursor, shadow and UART newline state consistent. Only line editing backs over wraps.
COM1 gets BYTE as it is; the grid gets characters, and returns to the live screen first."
  (%with-kernel-lock
    (let ((flags (console-flags)))
      (console-serial byte flags)
      (when (logtest flags 2)
        (unless (zerop *console-view*) (%console-show 0))
        (%console-grid-utf-8 byte wrap-back)))))

;;; Physical frame pool (D89, D90, D118). All changes, including the thread
;;; allocator's claims at the other end of a region, hold the kernel lock.

(defun frame-count-end (base limit alignment)
  "First aligned address after four bytes per 4 KiB page in [BASE,LIMIT)."
  (+ base (logand (+ (ash (- limit base) #.djos-constants:+frame-count-shift+) (1- alignment)) (- alignment))))

(defun %ensure-frame-counts ()
  "Reserve the boot heap's counts before taking the first frame from any source."
  (or (not (zerop (interrupt-field #.(djos-constants:interrupt-offset :frame-counts))))
      (let* ((next (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :heap-next)))
             (base (logand (+ (%word next) #.djos-constants:+hw-page-mask+) #.(- djos-constants:+hw-page-bytes+)))
             (limit (interrupt-field #.(djos-constants:interrupt-offset :heap-limit)))
             (end (frame-count-end base limit #.djos-constants:+hw-page-bytes+)))
        (when (<= base end limit)
          (%words-fill base (ash (- end base) -3) 0)
          (%word-set next end)
          (%word-set (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :frame-counts-base)) end)
          (%word-set (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :frame-counts)) base)))))

(defun %frame-chunk ()
  "Claim 2 MiB from a recorded region, then the boot heap, or return NIL."
  (let scan ((entry (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :high-regions)))
             (left (interrupt-field #.(djos-constants:interrupt-offset :high-count))))
    (if (zerop left)
        (let* ((next (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :heap-next)))
               (start (logand (+ (%word next) #.djos-constants:+large-page-mask+) (- #.djos-constants:+large-page-bytes+)))
               (end (+ start #.djos-constants:+large-page-bytes+)))
          (when (<= end (interrupt-field #.(djos-constants:interrupt-offset :heap-limit)))
            (%word-set next end)
            start))
        (let* ((base (%word entry)) (limit (%word (+ entry #.djos-constants:+region-end+)))
               (new (zerop (%word (+ entry #.djos-constants:+region-counts+))))
               (start (if new
                          (frame-count-end base limit #.djos-constants:+large-page-bytes+)
                          (%word (+ entry #.djos-constants:+region-next+))))
               (end (+ start #.djos-constants:+large-page-bytes+)))
          (if (> end limit)
              (scan (+ entry #.djos-constants:+region-entry-bytes+) (1- left))
              (progn
                (when new
                  (%words-fill base (ash (- start base) -3) 0)
                  (%word-set (+ entry #.djos-constants:+region-counts+) base))
                (%word-set (+ entry #.djos-constants:+region-next+) end)
                start))))))

(defun %frame-count-address (frame)
  "Address of FRAME's 32-bit count under the kernel lock. Frames are page aligned."
  (let scan ((entry (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :high-regions)))
             (left (interrupt-field #.(djos-constants:interrupt-offset :high-count))))
    (cond ((zerop left)
           (+ (interrupt-field #.(djos-constants:interrupt-offset :frame-counts))
              (ash (- frame (interrupt-field #.(djos-constants:interrupt-offset :frame-counts-base)))
                   #.djos-constants:+frame-count-shift+)))
          ((and (<= (%word entry) frame) (< frame (%word (+ entry #.djos-constants:+region-end+))))
           (+ (%word (+ entry #.djos-constants:+region-counts+)) (ash (- frame (%word entry)) #.djos-constants:+frame-count-shift+)))
          (t (scan (+ entry #.djos-constants:+region-entry-bytes+) (1- left))))))

(defun %frame-allocate ()
  "Under the kernel lock, return a zeroed page with one reference, or 0."
  (unless (%ensure-frame-counts) (return-from %frame-allocate 0))
  (let* ((head (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :free-frames)))
         (free (%word head))
         (next (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :frame-next)))
         (limit (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :frame-limit)))
         (frame (cond ((not (zerop free)) (%word-set head (%word free)) free)
                      (t (let ((start (if (< (%word next) (%word limit)) (%word next)
                                          (let ((chunk (%frame-chunk)))
                                            (unless chunk (return-from %frame-allocate 0))
                                            (%word-set limit (+ chunk #.djos-constants:+large-page-bytes+))
                                            chunk))))
                           (%word-set next (+ start #.djos-constants:+hw-page-bytes+))
                           start)))))
    (%words-fill frame #.djos-constants:+hw-page-words+ 0)
    (%mem-set32 (%frame-count-address frame) 1)
    (%interrupt-field-add #.(djos-constants:interrupt-offset :frames-used) 1)
    frame))

(defun %frame-count-add (frame delta)
  "Under the kernel lock: change FRAME's count of references by DELTA; the new count."
  (let* ((address (%frame-count-address frame)) (count (+ (%mem-ref32 address) delta)))
    (%mem-set32 address count)
    count))

(defun %frame-drop (frame)
  "Under the kernel lock: drop one reference, linking the page onto the free list at zero."
  (when (zerop (%frame-count-add frame -1))
    (let ((head (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :free-frames))))
      (%word-set frame (%word head))
      (%word-set head frame))
    (%interrupt-field-add #.(djos-constants:interrupt-offset :frames-used) -1)))

(defun %frame-retain (frame)
  "Take another reference to a live pool frame, including from the page cache."
  (%with-kernel-lock (%frame-count-add frame 1))
  nil)

(defun %frame-release (frame)
  "Drop one reference, linking the page onto the free list only at zero."
  (%with-kernel-lock (%frame-drop frame))
  nil)

(defun %thread-area ()
  "A thread area's block, from a dead thread or carved with its guard unmapped from the boot heap,
else (D118) from the top of a region the frame pool takes chunks from; 0 when none has room.  Under
the kernel lock."
  (let ((free (%word (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :free-areas)))))
    (if (/= free 0)
        (progn (%word-set (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :free-areas)) (%word free)) free)
        (let* ((start (logand (+ (%word (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :heap-next)))
                                 #.djos-constants:+large-page-mask+)
                              (lognot #.djos-constants:+large-page-mask+)))
               (block (+ start #.djos-constants:+large-page-bytes+ #.djos-constants:+thread-stack-bytes+))
               (end (+ block #.djos-constants:+thread-block-bytes+)))
          (cond ((> end (%word (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :heap-limit))))
                 (%region-thread-area))
                (t (%word-set (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :heap-next)) end)
                   (%unmap-2m start)
                   block))))))

(defconstant +region-area-bytes+
  (logand (+ #.djos-constants:+large-page-bytes+ #.djos-constants:+thread-stack-bytes+
             #.djos-constants:+thread-block-bytes+ #.djos-constants:+large-page-mask+)
          (lognot #.djos-constants:+large-page-mask+))
  "D118: a thread area carved from a region, in whole 2 MiB pages: guard, stack, block.")

(defun %region-thread-area ()
  "A thread area's block from the top of a recorded region (D90, D118: interrupt fields :HIGH-COUNT
and :HIGH-REGIONS, entries of start, end, count table, next chunk), the region's end lowered past
it, so the frame pool, which takes chunks upwards from the next chunk, never reaches it; 0 when no
region has room.  Under the kernel lock."
  (let ((table (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :high-regions))))
    (dotimes (k (%word (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :high-count))) 0)
      (let* ((entry (+ table (* #.djos-constants:+region-entry-bytes+ k)))
             (start (- (%word (+ entry #.djos-constants:+region-end+)) +region-area-bytes+)))
        ;; a region whose counts are not made yet keeps room for them below the area
        (when (>= start (if (zerop (%word (+ entry #.djos-constants:+region-counts+)))
                            (frame-count-end (%word entry) (%word (+ entry #.djos-constants:+region-end+)) #.djos-constants:+large-page-bytes+)
                            (%word (+ entry #.djos-constants:+region-next+))))
          (%word-set (+ entry #.djos-constants:+region-end+) start)
          (%unmap-2m start)
          (return (+ start #.djos-constants:+large-page-bytes+ #.djos-constants:+thread-stack-bytes+)))))))

(defun current-thread-block ()
  "The running thread's block (R13)."
  (djos-system::%lap () (:rax :raw) (mov :rax :r13)))

(defun %thread-create-any (function thread pml4 rip rsp fs-base parent-area &optional initialize-user)
  "A new thread's block, or 0 without a scheduler or without room.  Without PML4 the thread runs
(funcall FUNCTION) and exits when it returns.  With PML4 it runs in ring 3 in that address space
(D85), at RIP with RSP, every register 0, x87/SSE state FNINIT's and MXCSR's power-on value, and FS
base FS-BASE; with PARENT-AREA too it is a clone (D87): the parent's user area (registers, x87/SSE
state, IRET frame) but RAX = 0 and, unless RSP is 0, RSP.  THREAD is its Lisp object (or 0).
INITIALIZE-USER, if given, fills argument registers in the private user frame under the kernel lock.
The block is filled first; the heap pointers (FUNCTION, THREAD) are stored last, with nothing allocated
until the thread is in the ring, where collections find them."
  (if (zerop (%word (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :scheduler))))
      0
      (%with-kernel-lock
        (let ((block (%thread-area)))
          (unless (zerop block)
            ;; zeroed, every TLS cell "not bound in this thread" (THREADS.md 10.1)
            (%words-fill block #.(/ djos-constants:+thread-block-bytes+ 8) 0)
            (%words-fill (+ block #.djos-constants:+tls-start+) #.djos-constants:+tls-slots+
                         #.(djos-constants:widetag :no-tls-value-marker))
            (%word-set (+ block #.(djos-constants:thread-offset :self)) block)
            (%word-set (+ block #.(djos-constants:thread-offset :interrupt-queue))
                       #.djos-constants:+nil-descriptor+)
            (%word-set (+ block #.(djos-constants:thread-offset :control-stack-high)) block)
            (%word-set (+ block #.(djos-constants:thread-offset :stack-limit))
                       (- block #.(- djos-constants:+thread-stack-bytes+ djos-constants:+stack-soft-limit-bytes+)))
            (%word-set (+ block #.(djos-constants:thread-offset :control-stack-guard))
                       (- block #.(+ djos-constants:+thread-stack-bytes+ djos-constants:+large-page-bytes+)))
            (let ((id (%word (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :next-thread-id)))))
              (%interrupt-field-add #.(djos-constants:interrupt-offset :next-thread-id) 1)
              (%word-set (+ block #.(djos-constants:thread-offset :thread-id))
                         (logior id #.(ash djos-constants:+thread-running+ 32))))   ; the id and the state
            (let ((frame (if pml4
                             (- block #.djos-constants:+user-area-bytes+)
                             (- block #.djos-constants:+frame-bytes+))))
              (%word-set (+ block #.(djos-constants:thread-offset :saved-context)) frame)
              ;; First switch-in restores the same private x87/SSE state as later switches.
              (let ((fx (- frame #.djos-constants:+user-fxsave-bytes+)))
                (%words-fill fx #.(/ djos-constants:+user-fxsave-bytes+ 8) 0)
                (%mem-set32 fx #x37F)
                (%mem-set32 (+ fx 24) #x1F80))
              (cond ((null pml4)
                     ;; RUN-THREAD enables delivery after installing the destruction catch.
                     (%mem-set32 (+ block #.(djos-constants:thread-offset :interrupt-mask)) 1)
                     ;; a frame like :IRQ-COMMON's at the top of the stack, which returns to the
                     ;; kernel's THREAD-START with RAX = the function, R12/R15 as now and R13 = the block
                     (%words-fill frame #.(/ djos-constants:+frame-bytes+ 8) 0)
                     (djos-system::%lap ((:rcx frame :raw) (:rdx block :raw)) nil
                       (mov (@ (+ :rcx #.(djos-constants:frame-offset :r12))) :r12)
                       (mov (@ (+ :rcx #.(djos-constants:frame-offset :r13))) :rdx)
                       (mov (@ (+ :rcx #.(djos-constants:frame-offset :r15))) :r15))
                     (%word-set (+ frame #.(djos-constants:frame-offset :rip)) (thread-start-address))
                     (%word-set (+ frame #.(djos-constants:frame-offset :cs)) #x08)
                     (%word-set (+ frame #.(djos-constants:frame-offset :rflags)) #x202)   ; IF
                     (%word-set (+ frame #.(djos-constants:frame-offset :rsp)) block)
                     (%word-set (+ frame #.(djos-constants:frame-offset :ss)) #x10))
                    (t
                     ;; ring 3: the frame lies below the user area's FXSAVE image (D85)
                     (%word-set (+ block #.(djos-constants:thread-offset :cr3)) pml4)
                     (%words-fill frame #.(/ djos-constants:+user-area-bytes+ 8) 0)
                     (%mem-set32 (- block #.djos-constants:+user-fxsave-bytes+) #x37F)
                     (%mem-set32 (+ (- block #.djos-constants:+user-fxsave-bytes+) 24) #x1F80)
                     (%word-set (+ frame #.(djos-constants:frame-offset :rip)) rip)
                     (%word-set (+ frame #.(djos-constants:frame-offset :cs)) #x3B)   ; user code, RPL 3
                     (%word-set (+ frame #.(djos-constants:frame-offset :rflags)) #x202)
                     (%word-set (+ frame #.(djos-constants:frame-offset :rsp)) rsp)
                     (%word-set (+ frame #.(djos-constants:frame-offset :ss)) #x33)   ; user data, RPL 3
                     (%word-set (+ block #.(djos-constants:thread-offset :fs-base)) fs-base)
                     (when initialize-user (funcall initialize-user frame))
                     (when parent-area
                       (djos-system::%lap ((:rsi parent-area :raw) (:rdi frame :raw)
                                           (:rcx #.(/ djos-constants:+user-area-bytes+ 8) :raw))
                           nil
                         (rep (movs :qword)))
                       (%word-set frame 0)                   ; RAX
                       (%word-set (+ frame #.(djos-constants:frame-offset :vector)) 0)
                       (unless (zerop rsp)
                         (%word-set (+ frame #.(djos-constants:frame-offset :rsp)) rsp)))))
              ;; the heap pointers, then into the ring at once
              (djos-system::%lap ((:rcx (+ block #.(djos-constants:thread-offset :lisp-thread)) :raw)
                                  (:rax thread))
                  nil
                (mov (@ :rcx) :rax))
              (when function
                (djos-system::%lap ((:rcx frame :raw) (:rax function)) nil
                  (mov (@ :rcx) :rax))))
            (%thread-enqueue block))
          block))))

(defun create-thread-block (function thread)
  "A new thread that calls FUNCTION with no arguments, whose Lisp object is THREAD; its block, or 0
without a scheduler or without room."
  (%thread-create-any function thread nil 0 0 0 nil))

(defun %user-thread-create (pml4 rip rsp thread)
  "A thread in ring 3 in PML4's address space (D85), starting at RIP with RSP and every other register
0, whose Lisp object is THREAD (or 0); its block, or 0."
  (%thread-create-any nil thread pml4 rip rsp 0 nil))

(defun %user-thread-clone (pml4 rsp fs-base thread)
  "From a ring-3 thread's system call (D87): a thread in ring 3 that starts where the call returns to,
with the caller's registers and x87/SSE state but RAX = 0, RSP (0: the caller's) and FS-BASE; its
block, or 0."
  (%thread-create-any nil thread pml4 0 rsp fs-base
                      (- (%word (+ (current-thread-block) #.(djos-constants:thread-offset :control-stack-high)))
                         #.djos-constants:+user-area-bytes+)))

(defun interrupt-counter-address (vector)
  "Return the address of the kernel interrupt counter for device VECTOR."
  ;; the word the kernel's raw handler of device VECTOR counts its interrupts in (D47)
  (+ (interrupt-state-address) #.djos-constants:+device-counters-offset+ (* 8 vector)))

(defun interrupt-count (vector)
  "Read the low 32 bits of the interrupt count for VECTOR."
  (%mem-ref32 (interrupt-counter-address vector)))

(defun timer-ticks ()
  "Return timer interrupts since boot, or zero with interrupts disabled from boot."
  ;; timer interrupts taken since boot (1000 a second), 0 when the kernel runs without interrupts
  (interrupt-field #.(djos-constants:interrupt-offset :ticks)))

(defun calibrate-tsc ()
  "Set the internal time origin and counter rate using kernel calibration or one RTC second."
  ;; the kernel's calibration (PIT or Hyper-V) when it has one, otherwise the time-stamp counts
  ;; over one second of the real-time clock
  (let ((per-ms (interrupt-field #.(djos-constants:interrupt-offset :tsc-per-ms))))
    (when (plusp per-ms)
      (return-from calibrate-tsc
        ;; READ-TSC counts a quarter of the time-stamp counter, to stay a fixnum
        (setq *tsc-per-second* (* per-ms 250) *tsc-origin* (read-tsc)))))
  (flet ((next-second ()
           (let ((s (read-rtc)))
             (do () ((not (eql (read-rtc) s)) (read-tsc))))))
    (let* ((a (next-second)) (b (next-second)))
      (setq *tsc-per-second* (max 1 (- b a)) *tsc-origin* b))))

(defun get-internal-real-time ()
  "Return elapsed milliseconds since counter calibration, calibrating on first use."
  (unless *tsc-per-second* (calibrate-tsc))
  (values (floor (* (- (read-tsc) *tsc-origin*) internal-time-units-per-second) *tsc-per-second*)))

(defun get-internal-run-time ()
  "Return internal real time in lieu of a separate CPU time measurement."
  (get-internal-real-time))

(defun sleep (seconds)
  "Wait for SECONDS of real time, polling if there is no scheduler, then return NIL."
  (unless (and (realp seconds) (>= seconds 0)) (error 'type-error :datum seconds :expected-type '(real 0)))
  (let ((end (+ (get-internal-real-time) (ceiling (* seconds internal-time-units-per-second)))))
    ;; the thread blocks (D47): on the word of vector 0, which never counts, for at most 10 ticks at
    ;; a time, since ticks only approximate real time (under TCG QEMU drops some); without a
    ;; scheduler %WAIT-WORD returns at once and this polls
    (let ((word (interrupt-counter-address 0)))
      (do () (nil)
        (let ((left (- end (get-internal-real-time))))
          (when (<= left 0) (return nil))
          (%wait-word word (%mem-ref32 word)
                      (max 1 (min 10 (floor (* left 1000) internal-time-units-per-second)))))))))

(defun time-thunk (thunk)
  "Call THUNK, report elapsed time and collections to *TRACE-OUTPUT*, and return all its values."
  (let* ((start (get-internal-real-time))
         (gcs (gc-count-or-zero))
         (values (multiple-value-list (funcall thunk)))
         (elapsed (- (get-internal-real-time) start)))
    (format *trace-output* "~&Evaluation took:~%  ~,3F seconds of real time~%  ~D garbage collections~%"
            (/ elapsed internal-time-units-per-second) (- (gc-count-or-zero) gcs))
    (values-list values)))

(defun gc-count-or-zero ()
  "Return the collection count, or zero if GC-COUNT is not yet available."
  (if (fboundp 'gc-count) (funcall 'gc-count) 0))

;;; ---- the implementation and the machine

(defun lisp-implementation-type ()
  "Return the name of this Common Lisp implementation."
  "DJOS CLC")
(defun lisp-implementation-version ()
  "The ASDF cache key must distinguish code embedding different thread offsets."
  "0.2")
(defun machine-type ()
  "Return the target processor architecture name."
  "X86-64")
(defun machine-version ()
  "Return NIL because the processor version is not reported."
  nil)
(defun machine-instance ()
  "Return the fixed DJOS machine name rather than querying a network hostname."
  "djos")
(defun software-type ()
  "Return the name of the operating system hosting this Lisp."
  "DJOS")
(defun software-version ()
  "Return the DJOS operating system version string."
  "0.1")
(defun short-site-name ()
  "Return NIL since no short site name is configured."
  nil)
(defun long-site-name ()
  "Return NIL since no full site name is configured."
  nil)

(defvar *modules* '() "String names registered by PROVIDE and consulted by REQUIRE.")
(defun provide (module-name)
  "Register MODULE-NAME as a string in *MODULES* unless already present and return T."
  (pushnew (string module-name) *modules* :test #'string=)
  t)
(defun require (module-name &optional pathnames)
  "Unless MODULE-NAME has been provided, load the given pathname or list of pathnames in order,
signaling an error if none was supplied.  Return NIL."
  (let ((name (string module-name)))
    (unless (member name *modules* :test #'string=)
      (if pathnames
          (dolist (p (if (listp pathnames) pathnames (list pathnames))) (load p))
          (error "Don't know how to REQUIRE ~A." name)))
    nil))

;;; ---- debugging tools

(defun apropos-list (string &optional package)
  "Return distinct symbols whose names contain STRING ignoring case, sorted by name.  Search
symbols accessible in PACKAGE or all packages if omitted."
  (let ((string (string string)) (result '()))
    (flet ((consider (s) (when (search string (symbol-name s) :test #'char-equal) (pushnew s result))))
      (if package
          (do-symbols (s package) (consider s))
          (do-all-symbols (s) (consider s))))
    (sort result #'string< :key #'symbol-name)))

(defun apropos (string &optional package)
  "Print the symbols found by APROPOS-LIST with their function, macro and variable binding status."
  (dolist (s (apropos-list string package))
    (prin1 s)
    (when (fboundp s) (write-string (if (macro-function s) " (macro)" " (fbound)")))
    (when (boundp s) (write-string " (bound)"))
    (terpri))
  (values))

(defun room-bindings ()
  "Count the current thread's three-word binding records on the control stack."
  (let next ((record (%word (+ (current-thread-block) #.(djos-constants:thread-offset :binding-sp))))
             (bytes 0))
    (if (zerop record) bytes (next (%word (+ record 16)) (+ bytes 24)))))

(defun %room-code (buckets)
  "Under the kernel lock, tally linked units in four size buckets. Return text bytes,
unit count, aligned allocation including 16-byte trailers, and retained COFF bytes."
  (let* ((table (%static-ref #.(djos-constants:static-root :unit-table)))
         (count (if (zerop table) 0 (%word table))))
    (let next ((i 0) (bytes 0) (allocated 0) (coff 0))
      (if (= i count)
          (values bytes count allocated coff)
          (let* ((entry (+ table (* (1+ i) #.djos-constants:+unit-record-bytes+)))
                 (size (%word (+ entry 8)))
                 (slot (cond ((< size 4096) 0) ((< size 65536) 2) ((< size 1048576) 4) (t 6))))
            (incf (svref buckets slot) size)
            (incf (svref buckets (1+ slot)))
            (next (1+ i) (+ bytes size) (+ allocated (logand (+ size 31) -16))
                  (+ coff (%word (+ entry 24)))))))))

(defun room-dynamic (bins)
  "Return allocated bytes, object count and rows ordered by decreasing allocation."
  (let next ((slot 0) (total 0) (objects 0) (rows nil))
    (if (= slot #.djos-constants:+room-type-slots+)
        (values total objects (sort rows #'> :key #'first))
        (let ((bytes (svref bins slot)) (count (svref bins (1+ slot))))
          (if (zerop count)
              (next (+ slot 2) total objects rows)
              (let ((name (if (zerop slot) :cons (car (rassoc (ash slot -1) '#.djos-constants:widetags)))))
                (next (+ slot 2) (+ total bytes) (+ objects count)
                      (cons (list bytes count (string-downcase (or name :unknown))) rows))))))))

(defun room-breakdown (space rows bytes count)
  "Print allocated sizes, shares and average bytes per object, including padding."
  (format t "~%Breakdown for ~A space:~%         Bytes    Objects   Share   Avg bytes  Type~%" space)
  (dolist (row rows)
    (destructuring-bind (size number name) row
      (when (plusp number)
        (let ((tenths (if (zerop bytes) 0 (round (* size 1000) bytes))))
          (format t "~14:D ~10:D ~4D.~D% ~11:D  ~A~%"
                  size number (floor tenths 10) (mod tenths 10) (round size number) name)))))
  (format t "~%~16:D bytes for ~12:D ~A objects (space total)~%" bytes count space))

(defun room-generations (bins)
  "Report generation occupancy without counting the spare space used for major collections."
  (format t "~%Generation      Cons bytes     Vector bytes        Capacity   Used    GCs~%")
  (let next ((names '("0 nursery" "1 aging" "2 aging" "3 old")) (i #.djos-constants:+room-type-slots+))
    (when names
      (let ((conses (svref bins i)) (vectors (svref bins (+ i 1))) (size (svref bins (+ i 2))))
        (format t "~11A ~14:D ~15:D ~15:D ~5D% ~6:D~%"
                (first names) conses vectors size
                (if (zerop size) 0 (round (* 100 (+ conses vectors)) size)) (svref bins (+ i 3))))
      (next (rest names) (+ i 4)))))

(defun room-pools (coff)
  "Report non-heap allocations separately; these figures overlap the saved unit data."
  (let* ((block (console-block))
         (base (%word (+ block #.(djos-constants:console-offset :dma-base))))
         (next (%word (+ block #.(djos-constants:console-offset :dma-next))))
         (limit (%word (+ block #.(djos-constants:console-offset :dma-limit))))
         (frames (interrupt-field #.(djos-constants:interrupt-offset :frames-used))))
    (format t "~%Outside the dynamic heap:~%")
    (format t "  Retained COFF images: ~16:D bytes.~%" coff)
    (format t "  DMA pool allocated:   ~16:D bytes.~%" (- next base))
    (format t "  Free for DMA or code: ~16:D bytes.~%" (- limit next))
    (format t "  Page frames in use:   ~16:D bytes (~:D frames).~%"
            (* frames #.djos-constants:+hw-page-bytes+) frames)
    (format t "  Threads: ~:D   Online CPUs: ~:D~%"
            (interrupt-field #.(djos-constants:interrupt-offset :thread-count))
            (interrupt-field #.(djos-constants:interrupt-offset :cpus-online)))))

(defun room (&optional (detail :default))
  "Report allocated storage without collecting. NIL prints a summary, :DEFAULT lists
generations and heap types, and T also groups linked code by size. Return no values."
  (let ((bins (make-array #.djos-constants:+room-slots+ :initial-element 0))
        (buckets (make-array 8 :initial-element 0))
        (stack (- (control-stack-high) (%frame-pointer)))
        (bindings (room-bindings)))
    (multiple-value-bind (code units allocated coff)
        (%with-kernel-lock
          (unless (%heap-usage bins) (error "Invalid object extent during ROOM."))
          (%room-code buckets))
      (multiple-value-bind (bytes objects rows) (room-dynamic bins)
        (format t "~&Dynamic space usage is:  ~16:D bytes.~%" bytes)
        (format t "Immobile space usage is: ~16:D bytes (~:D bytes overhead).~%" allocated (- allocated code))
        (format t "Read-only space:          no separate Lisp heap.~%")
        (format t "Static space reserved:   ~16:D bytes.~%" #.djos-constants:+static-size+)
        (format t "Control stack usage is:  ~16:D bytes.~%" stack)
        (format t "Binding stack usage is:  ~16:D bytes (included above).~%" bindings)
        (format t "Control and binding stack usage is for the current thread only.~%")
        (format t "Garbage collection is currently enabled. Collections: ~:D.~%" (gc-count-or-zero))
        (when detail
          (format t "Allocated bytes include uncollected garbage. No collection was requested.~%")
          (room-generations bins)
          (room-breakdown "dynamic" rows bytes objects)
          (room-breakdown "immobile"
                          (if (eq detail t)
                              (mapcar (lambda (i name) (list (svref buckets i) (svref buckets (1+ i)) name))
                                      '(0 2 4 6) '("code < 4 KiB" "code 4 to <64 KiB"
                                                   "code 64 KiB to <1 MiB" "code >= 1 MiB"))
                              (list (list code units "code objects")))
                          code units)
          (room-pools coff)))))
  (values))

(defun ed (&optional x)
  "Report that there is no editor and return NIL."
  (declare (ignore x)) (format t "~&There is no editor.~%") nil)
(defun dribble (&optional pathname)
  "Do nothing and return no values; session transcripts are not supported."
  (declare (ignore pathname)) (values))

;;; ---- miscellany

(defun upgraded-complex-part-type (typespec &optional environment)
  "Return the complex component type for TYPESPEC: NIL, SINGLE-FLOAT, DOUBLE-FLOAT, RATIONAL or
REAL.  ENVIRONMENT is ignored."
  (declare (ignore environment))
  ;; NIL stays NIL: a subtype must upgrade to a subtype
  (cond ((subtypep typespec nil) nil)
        ((subtypep typespec 'single-float) 'single-float)
        ((subtypep typespec 'double-float) 'double-float)
        ((subtypep typespec 'rational) 'rational)
        (t 'real)))

(defun make-load-form-saving-slots (object &key slot-names environment)
  "Return allocation and initialization forms that restore the selected slots of OBJECT, including
unbound slots.  NIL for SLOT-NAMES selects all slots."
  (declare (ignore environment))
  (let* ((class (class-of object))
         ;; a structure's slots are named in its layout
         (names (or slot-names
                    (if (structure? object)
                        (copy-list (svref (%object-ref object 0) 4))
                        (mapcar #'slot-definition-name (class-slots class))))))
    (values `(allocate-instance (find-class ',(%class-name class)))
            `(progn ,@(mapcar (lambda (n)
                                (if (slot-boundp object n)
                                    `(setf (slot-value ,object ',n) ',(slot-value object n))
                                    `(slot-makunbound ,object ',n)))
                              names)))))

;;; External symbols of COMMON-LISP the runtime does not otherwise mention (declaration
;;; identifiers, optimize qualities, documentation types): a symbol of the package exists on the
;;; target once code refers to it.
(defparameter *declaration-symbols*
  '(compilation-speed compiler-macro debug declaration dynamic-extent ftype inline notinline
    optimize safety space speed structure variable)
  "References that make otherwise unused Common Lisp declaration, optimization and documentation
symbols available on the target.")
