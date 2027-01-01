;;; -*- mode: lisp; -*-
;;; The kernel itself, probed from CLC forms: the timer, the collector, stops, stack guards,
;;; heap exhaustion, the IOMMU, sections of the kernel lock, and ACPI's tables.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

;;; ---- interrupts (M5): the local APIC timer

(test timer-interrupts
  "The kernel runs Lisp with the local APIC timer interrupting 1000 times a second: half a second of
SLEEP (timed by the TSC, calibrated by the kernel) takes at most about 500 ticks.  Under TCG QEMU
drops periodic ticks the slow guest has not taken yet (about a third of them), so ticks measure
scheduling slices, never time."
  (let* ((output (boot-split '((in-package "DJOS-CL-USER")
                               (let ((ticks (djos-system::timer-ticks)) (real (get-internal-real-time)))
                                 (sleep 1/2)
                                 (format t "~&TICKS ~D~%REAL ~D~%SOURCE ~D~%"
                                         (- (djos-system::timer-ticks) ticks) (- (get-internal-real-time) real)
                                         (djos-system::interrupt-field 64))))))
         (ticks (output-number "TICKS" output))
         (real (output-number "REAL" output)))
    (is (search "DJOS: interrupts on, 1000 Hz local APIC timer" output) "no timer:~%~A" output)
    (is (and ticks (<= 150 ticks 650)) "~A ticks in half a second:~%~A" ticks output)
    (is (and real (<= 500 real 520)) "SLEEP 1/2 took ~A ms" real)
    (is (member (output-number "SOURCE" output) '(1 2)) "the timer was not calibrated:~%~A" output)
    (is (search "DJOS: compiled code returned" output))))

(test boot-in-used-memory
  "D243: static space holds anything when the kernel starts, here octets of #x5B, and the kernel does not take it for its
own state: the boot self-test's collection leaves its live list in generation 1, as it is not a full one."
  (let ((junk (temporary-path "junk" "bin")))
    (unwind-protect
         (progn
           (write-octets-file junk (make-array djos-constants::+static-size+ :element-type '(unsigned-byte 8) :initial-element #x5B))
           (has (boot-split '((in-package "DJOS-CL-USER"))
                            :qemu-arguments (list "-device" (format nil "loader,file=~A,addr=~D,force-raw=on" (namestring junk)
                                                                    djos-constants:+static-base+)))
                "160 bytes live in generation 1" "DJOS: compiled code returned"))
      (delete-file-patiently junk))))

(test kernel-probes
  "Checks of the kernel itself, as CLC probes on one boot.  The collector: a collection counts once and %GC returns the count; a list ages
through generations 1, 2 and 3 as (%gc n) collects 0..n; immediates are in no generation; an old
vector and cons keep young objects stored into them through minor collections (dirty cards); a
vector bigger than half the nursery is allocated in generation 3, and young objects stored deep
inside it survive; strings of every length among small vectors scan cleanly; retained data ages
while minor collections outnumber major ones; and GC-VERIFY finds no inconsistency after each.
The services: the kernel's CRC-32 of \"123456789\" is the standard check value, RESOLVE-NAME finds
an export and returns 0 for an unknown name, the boot information block begins \"DJOSBOOT\", and
port I/O reads the q35 host bridge's vendor ID through PCI configuration space."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (defun gen (x) (djos-system::generation-of x))
                   (defun verify () (djos-system::gc-verify))
                   (defun nursery-bytes ()
                     ;; generation 0's extent in the GC state block's generation table
                     (djos-system::%mem-ref32 (+ (djos-system::static-space-base) 128 128 8)))
                   (let ((g (djos-system::gc-count)))
                     (format t "~&KP-COUNT ~S ~S~%" (= (djos-system::%gc 0) (djos-system::gc-count))
                             (- (djos-system::gc-count) g)))
                   (let ((l (list 1 2 3)) (gens '()))
                     (push (gen l) gens)
                     (dotimes (n 4) (djos-system::%gc n) (push (gen l) gens))
                     (format t "~&KP-PROMOTE ~S ~S ~S~%" (reverse gens) l (verify)))
                   (format t "~&KP-IMMEDIATE ~S ~S ~S~%" (gen 5) (gen nil) (gen #\a))
                   (let ((v (vector 0 1)))
                     (format t "~&KP-OBJECT-SET ~S ~S~%"
                             (setf (djos-system::%object-ref v 1) 42) (svref v 1)))
                   (let ((v (make-array 4)) (c (cons 0 0)))
                     (djos-system::%gc 2)
                     (let ((old (list (gen v) (gen c))))
                       (dotimes (i 200)
                         (setf (svref v (mod i 4)) (list i (make-string 3)))
                         (rplaca c (cons i i))
                         (cons i i))
                       (djos-system::%gc 0)
                       (djos-system::%gc 0)
                       (format t "~&KP-OLD-YOUNG ~S ~S ~S ~S~%" old (first (svref v 3)) (car c) (verify))))
                   (let* ((n (floor (nursery-bytes) 8)) (big (make-array n)) (s (make-string 700)) (w (make-array 3)))
                     (format t "~&KP-LARGE ~S~%" (gen big))
                     (dotimes (i 50)
                       (setf (svref big (- n 1 (* i 997))) (list i))
                       (setf (svref w (mod i 3)) (cons i s))
                       (make-list 100))
                     (djos-system::%gc 0)
                     (format t "~&KP-DEEP ~S ~S ~S ~S~%" (svref big (- n 1)) (svref big (- n 1 (* 49 997)))
                             (car (svref w 1)) (verify)))
                   (let ((keep '()))
                     (dotimes (i 300) (push (make-string (mod i 41)) keep) (push (make-array (1+ (mod i 3))) keep))
                     (djos-system::%gc 1)
                     (format t "~&KP-STRINGS ~S ~S~%" (length keep) (verify)))
                   (let ((l '()))
                     (dotimes (i 20000) (push i l) (make-list 20))
                     (let ((counts (mapcar #'djos-system::%generation-count '(0 1 2 3))))
                       (format t "~&KP-AGES ~S ~S ~S~%" (length l) (apply #'> counts) (verify))))
                   (let ((a (djos-system::%dma-allocate 4096)))
                     (dotimes (i 9) (djos-system::%mem-set8 (+ a i) (+ 49 i)))
                     (format t "~&KP-CRC ~S~%" (djos-system::%kernel-crc32 a 9))
                     (let ((v (make-array 32)))
                       (dotimes (i 32)
                         (setf (aref v i) (mod (* 173 i) 256))
                         (djos-system::%mem-set8 (+ a 1 i) (aref v i)))
                       (format t "~&KP-CRC-TAILS ~S~%"
                               (every (lambda (n) (= (djos-system::%kernel-crc32 (1+ a) n)
                                                     (djos-system::crc32 v 0 n)))
                                      '(0 1 7 8 16 17 18 19 20 21 22 23 32))))
                     (flet ((resolve (name)
                              (dotimes (i (length name)) (djos-system::%mem-set8 (+ a i) (char-code (char name i))))
                              (djos-system::%mem-set8 (+ a (length name)) 0)
                              (djos-system::genesis-resolve-name a)))
                       (format t "~&KP-RESOLVE ~S ~S~%" (/= 0 (resolve "GENERIC-GC")) (resolve "NO-SUCH-NAME"))))
                   (let ((b (djos-system::boot-info-address)))
                     (format t "~&KP-BOOT-INFO ~A~%"
                             (map 'string (lambda (i) (code-char (djos-system::%mem-ref8 (+ b i)))) '(0 1 2 3 4 5 6 7))))
                   (djos-system::%io-out32 #xCF8 #x80000000)
                   (format t "~&KP-PCI ~X~%" (logand (djos-system::%io-in32 #xCFC) #xFFFF)))
                 :timeout 300)))
    (has output "KP-COUNT T 1")
    (is (search "KP-PROMOTE (0 1 2 3 3) (1 2 3) 0" output))
    (is (search "KP-IMMEDIATE -1 -1 -1" output))
    (is (search "KP-OBJECT-SET 42 42" output))
    (is (search "KP-OLD-YOUNG (3 3) 199 (199 . 199) 0" output))
    (is (search "KP-LARGE 3" output))
    (is (search "KP-DEEP (0) (49) 49 0" output))
    (is (search "KP-STRINGS 600 0" output))
    (is (search "KP-AGES 20000 T 0" output))
    (is (search "KP-CRC 3421780262" output))
    (is (search "KP-CRC-TAILS T" output))
    (is (search "KP-RESOLVE T 0" output))
    (is (search "KP-BOOT-INFO DJOSBOOT" output))
    (is (search "KP-PCI 8086" output))))

(defparameter *trace-forms*
  '((in-package "DJOS-CL-USER")
    (defun nest (n) (let ((x nil)) (dotimes (i n x) (setq x (if (evenp i) (cons x i) (vector x i))))))
    (defun nested (x)
      (let next ((n 0) (x x))
        (cond ((consp x) (next (1+ n) (car x)))
              ((simple-vector-p x) (next (1+ n) (svref x 0)))
              (t n))))
    (defun adjacent? (cells)
      (every (lambda (a b) (= (- (djos-system::%address b) (djos-system::%address a)) 16)) cells (rest cells)))
    (defun cells (list) (maplist #'identity list))
    ;; rows built side by side, so that their conses alternate until a collection
    (let ((rows (make-list 10 :initial-element nil)))
      (dotimes (i 20) (setq rows (mapcar (lambda (row) (cons i row)) rows)))
      (let ((before (notany (lambda (row) (adjacent? (cells row))) rows)))
        (djos-system::%gc 1)
        (format t "~&TR-ROWS ~S ~S ~S~%" before (every (lambda (row) (adjacent? (cells row))) rows)
                (adjacent? (cells rows)))))
    ;; deeper than the stack, with weak pointers on the way
    (let* ((deep (nest 100000)) (kept (list 7))
           (weak (list (djos-system::make-weak-pointer kept) (djos-system::make-weak-pointer (list 8))
                       (djos-system::make-weak-pointer (svref deep 0))))
           (ring (list 1 2 3)))
      (setf (cdddr ring) ring)
      (dotimes (n 4)
        (djos-system::%gc n)
        (format t "~&TR-DEEP ~D ~D ~D ~S ~D~%" n (nested deep) (djos-system::gc-verify)
                (list (eq kept (djos-system::weak-pointer-value (first weak)))
                      (djos-system::weak-pointer-value (second weak))
                      (eq (svref deep 0) (djos-system::weak-pointer-value (third weak))))
                (fourth ring)))))
  "Guest forms of the tests of the collector's order and of its stack (D227).")

(defun check-trace-forms ()
  "Boot *TRACE-FORMS* and check what every kernel prints, whatever the depth of its stack; the output."
  (let ((output (boot-split *trace-forms*)))
    (apply #'has output (mapcar (lambda (n) (format nil "TR-DEEP ~D 100000 0 (T NIL T) 1" n)) '(0 1 2 3)))
    output))

(test collector-order
  "D227: after a collection each list's conses are adjacent; data nested 100,000 deep, far beyond the stack's 16,384
frames, weak pointers and circular lists survive every generation's collection."
  (has (check-trace-forms) "TR-ROWS T T T"))

(test collector-short-stack
  "D227: with a stack of one frame nearly everything is left to the Cheney scan, and nothing is lost."
  (let ((djos-kernel::*trace-stack-bytes* djos-kernel::+trace-frame-bytes+))
    (check-trace-forms)))

(test kernel-stops
  "The ways the kernel stops the machine (D97 step 1, from the KERNEL suite): an exception thread 0
takes is a panic naming its vector; unbounded recursion on thread 0 signals CONTROL-STACK-EXHAUSTED
(D115; unhandled here), never the stack running into what lies below its guard page; and a vector
bigger than the arena is \"arena exhausted\"."
  (let ((panic (boot-split '((in-package "DJOS-CL-USER")
                             (format t "~&KS-BEFORE~%")
                             (djos-system::%lap () nil (:data :byte #x0F #x0B))
                             (format t "~&KS-AFTER~%"))
                           :expect "PANIC" :timeout 120))
        (overflow (boot-split '((in-package "DJOS-CL-USER")
                                (defun deep (n) (1+ (deep n)))
                                (format t "~&KS-DEEP ~S~%" (deep 0)))
                              :expect "Control stack exhausted" :timeout 120))
        (exhausted (boot-split '((in-package "DJOS-CL-USER")
                                 (format t "~&KS-HUGE ~S~%" (length (make-array 30000000))))
                               :expect "arena exhausted" :timeout 120)))
    (has panic "KS-BEFORE")
    (is (search "DJOS: PANIC: exception 6" panic))
    (is (not (search "KS-AFTER" panic)))
    (has overflow "CONTROL-STACK-EXHAUSTED: Control stack exhausted")
    (lacks overflow "DJOS: stack overflow")
    (is (not (search "KS-DEEP" overflow)))
    (has exhausted "DJOS: arena exhausted")
    (is (not (search "KS-HUGE" exhausted)))))

(test stack-guards
  "The guard-page audit (OS.md 4.6, D114), on two CPUs.  A thread whose stack runs out ends alone,
wherever it runs out: in Lisp code (recursion, with and without consing, and APPLY of a list longer
than the stack), entering a collection or the allocation trap within +LOCK-STACK-RESERVE-BYTES+ of the
stack's end (the kernel lock refuses to start there, so no collection runs into the guard halfway and
leaves the world stopped), or taking an interrupt within +INTERRUPT-STACK-RESERVE-BYTES+ of it (the
handler ends the thread and acknowledges the vector).  A collection well above the reserve runs.
Afterwards the timer still ticks, threads still run, the heap verifies and only thread 0 is left."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defun sg-low () (- (djos-system::control-stack-high) #.djos-constants:+thread-stack-bytes+))
             (defun sg-edge (margin f)
               ;; recurses until the frame lies MARGIN bytes above the stack's end, then calls F; the
               ;; thread's soft limit (D115) is off, or it would signal long before
               (djos-system::%word-set (+ (djos-system::current-thread-block)
                                          #.(djos-constants:thread-offset :stack-limit))
                                       0)
               (if (> (- (djos-system::%frame-pointer) (sg-low)) margin)
                   (let ((r (sg-edge margin f))) r)
                   (funcall f)))
             (defun sg-run (f)
               (djos-system::join-thread (djos-system::make-thread f) :default :died))
             (defun sg-deep (n) (+ 1 (sg-deep (+ n 1))))
             (defun sg-cons-deep (n) (cons (make-array 3) (sg-cons-deep (+ n 1))))
             (format t "~&SG-GC ~S~%"
                     (mapcar (lambda (margin)
                               (sg-run (lambda () (sg-edge margin (lambda () (djos-system::%gc 0) :ok)))))
                             '(65536 4096 512 128 32)))
             (format t "~&SG-CONS ~S~%"
                     (mapcar (lambda (margin)
                               (sg-run (lambda () (sg-edge margin (lambda () (length (make-list 300000)))))))
                             '(65536 4096 128)))
             ;; between the two reserves: no lock is taken, only the timer's interrupts arrive
             (format t "~&SG-INTERRUPT ~S~%"
                     (sg-run (lambda () (sg-edge 18432 (lambda () (let ((s 0)) (dotimes (i 20000000) (setq s (logxor s i))) :ok))))))
             (format t "~&SG-LISP ~S~%"
                     (list (sg-run (lambda () (sg-deep 0)))
                           (sg-run (lambda () (sg-cons-deep 0)))
                           (sg-run (lambda () (length (apply #'list (make-list 1500000)))))))
             (format t "~&SG-ROUNDS ~S~%"
                     (let ((died 0))
                       (dotimes (round 10 died)
                         (dolist (thread (list (djos-system::make-thread (lambda () (sg-deep 0)))
                                               (djos-system::make-thread (lambda () (sg-cons-deep 0)))
                                               (djos-system::make-thread (lambda () (sg-deep 0)))))
                           (when (eq (djos-system::join-thread thread :default :died) :died)
                             (incf died))))))
             (let ((t0 (djos-system::timer-ticks)))
               (sleep 1/5)
               (format t "~&SG-TICKS ~D~%" (- (djos-system::timer-ticks) t0)))
             (format t "~&SG-WORK ~S~%"
                     (mapcar #'djos-system::join-thread
                             (mapcar (lambda (i)
                                       (djos-system::make-thread
                                        (lambda () (let ((s 0)) (dotimes (j 100000 s) (incf s (length (list i j))))))))
                                     '(1 2 3 4))))
             (djos-system::%gc 0)
             (format t "~&SG-VERIFY ~S~%SG-THREADS ~D~%"
                     (djos-system::gc-verify) (djos-system::interrupt-field 88)))
           :timeout 300 :qemu-arguments '("-smp" "2"))))
    (has output "SG-GC (:OK :DIED :DIED :DIED :DIED)" "SG-CONS (300000 :DIED :DIED)" "SG-INTERRUPT :DIED"
                "SG-LISP (:DIED :DIED :DIED)" "SG-ROUNDS 30")
    (is (< 100 (or (output-number "SG-TICKS" output) 0)) "~A" output)
    (has output "SG-WORK (200000 200000 200000 200000)" "SG-VERIFY 0")
    (is (eql 1 (output-number "SG-THREADS" output)) "~A" output)
    (lacks output "DJOS: stack overflow")
    (is (search "DJOS: compiled code returned" output))))

(test stack-exhausted
  "D115 (OS.md 4.6): unbounded recursion signals CONTROL-STACK-EXHAUSTED, a STORAGE-CONDITION, on the
thread's own stack, on thread 0 and on other threads.  HANDLER-CASE catches it, UNWIND-PROTECT
cleanups run and special bindings are undone on the way out, and the unwind puts the soft limit back,
so a second overflow signals again.  Unhandled, it ends its thread like an error; a handler that
recurses again ends the thread through the kernel's reserves (D114).  The machine stays sound."
  (let ((output
          (boot-split
           `((in-package "DJOS-CL-USER")
             (defvar *se-special* :global)
             (defun se-deep (n) (+ 1 (se-deep (+ n 1))))
             (defun se-deep-bound (n) (let ((*se-special* n)) (+ 1 (se-deep-bound (+ n 1)))))
             (defun se-catch (f)
               (handler-case (funcall f)
                 (storage-condition (c)
                   (list :caught (string (type-of c)) (search "Control stack exhausted" (princ-to-string c))))))
             (defun se-low ()
               (+ (djos-system::%word (+ (djos-system::current-thread-block)
                                         ,(djos-constants:thread-offset :control-stack-guard)))
                  ,djos-constants:+large-page-bytes+))
             (defun se-limit-armed? ()
               (let ((block (djos-system::current-thread-block)))
                 (= (djos-system::%word (+ block ,(djos-constants:thread-offset :stack-limit)))
                    (+ (se-low) ,djos-constants:+stack-soft-limit-bytes+))))
             (defun se-checks ()
               (let ((cleaned (list nil)))
                 (list (se-limit-armed?)
                       (se-catch (lambda () (se-deep 0)))
                       (se-limit-armed?)
                       (se-catch (lambda () (unwind-protect (se-deep 0) (setf (car cleaned) :cleaned))))
                       (car cleaned)
                       (se-catch (lambda () (se-deep-bound 0)))
                       *se-special*
                       (se-limit-armed?)
                       ;; APPLY's pushes are checked too
                       (se-catch (lambda ()
                                   (let ((words (ash (- (djos-system::control-stack-high) (se-low)) -3)))
                                     (length (apply #'list (make-list words))))))
                       (se-limit-armed?))))
             (format t "~&SE-MAIN ~S~%" (se-checks))
             (format t "~&SE-THREAD ~S~%" (djos-system::join-thread (djos-system::make-thread #'se-checks)))
             (format t "~&SE-UNHANDLED ~S~%"
                     (djos-system::join-thread (djos-system::make-thread (lambda () (se-deep 0))) :default :died))
             (format t "~&SE-AGAIN ~S~%"
                     (djos-system::join-thread
                      (djos-system::make-thread
                       (lambda () (handler-bind ((storage-condition (lambda (c) (declare (ignore c)) (se-deep 0))))
                                    (se-deep 0))))
                      :default :died))
             (format t "~&SE-AFTER ~S ~S~%"
                     (se-catch (lambda () (se-deep 0)))
                     (djos-system::join-thread (djos-system::make-thread (lambda () (+ 1 2)))))
             (djos-system::%gc 0)
             (format t "~&SE-VERIFY ~S~%SE-THREADS ~D~%"
                     (djos-system::gc-verify) (djos-system::interrupt-field 88)))
           :timeout 300 :qemu-arguments '("-smp" "2"))))
    (let ((caught "(:CAUGHT \"CONTROL-STACK-EXHAUSTED\" 0)"))
      (is (search (format nil "SE-MAIN (T ~A T ~A :CLEANED ~A :GLOBAL T ~A T)" caught caught caught caught) output) "~A" output)
      (is (search (format nil "SE-THREAD (T ~A T ~A :CLEANED ~A :GLOBAL T ~A T)" caught caught caught caught) output) "~A" output)
      (has output "SE-UNHANDLED :DIED" "failed: Control stack exhausted" "SE-AGAIN :DIED")
      (is (search (format nil "SE-AFTER ~A 3" caught) output) "~A" output))
    (has output "SE-VERIFY 0")
    (is (eql 1 (output-number "SE-THREADS" output)) "~A" output)
    (lacks output "DJOS: stack overflow")
    (is (search "DJOS: compiled code returned" output))))

(test hash-table-literal
  "Quoted tables share identity across references and are rehashed using the target's test."
  (let ((table (make-hash-table :test 'equalp))
        (empty (make-hash-table :test 'eq)))
    (setf (gethash "Name" table) 42
          (gethash :self table) table
          (gethash :other table) empty)
    (let ((output (boot-split
                   `((in-package "DJOS-CL-USER")
                     (defun literal-table () ',table)
                     (let ((nested (first ',(list table))) (other (svref ',(vector empty) 0)))
                       (format t "~&HASH ~S~%"
                               (list (gethash "name" nested) (eq nested (literal-table))
                                     (eq nested (gethash :self nested))
                                     (eq other (gethash :other nested))
                                     (hash-table-count other) (hash-table-test other))))))))
      (has output "HASH (42 T T T 0 EQ)"))))

(test packed-integer-tree
  "Large literal tables preserve strings, symbol identity, nesting and the fixnum/bignum boundary."
  (let* ((row '(0 1 #x3fffffffffffffff #x4000000000000000 #xabcdef0123456789 #xffffffffffffffff
                ("" . :empty) ("LATIN CAPITAL LETTER A" . 65) (car . :name)))
         (table (make-list 4096 :initial-element row))
         (output (boot-split
                  `((in-package "DJOS-CL-USER")
                    (defvar *packed-table* ',table)
                    (format t "~&TABLE ~S ~S~%" (length *packed-table*)
                            (every (lambda (r) (equal r ',row)) *packed-table*))))))
    (has output "TABLE 4096 T")))

(test heap-exhausted
  "Filling the heap with live data signals HEAP-EXHAUSTED, a STORAGE-CONDITION, in the allocating
thread instead of halting the kernel; HANDLER-CASE recovers it, the data becomes garbage, a
following collection ends the episode, and the heap can be filled and recovered a second time."
  (let ((output
          (boot-split
           `((in-package "DJOS-CL-USER")
             (defun he-fill ()
               (let ((live '()) (count 0))
                 (handler-case
                     (loop (push (make-array 20000 :initial-element count) live) (incf count))
                   (storage-condition (c)
                     (list :caught (string (type-of c)) (> count 10))))))
             (defvar *he-root* (vector nil))
             (djos-system::%gc 3)
             (format t "~&HE-ONE ~S~%" (he-fill))
             (setf (svref *he-root* 0) (list :young))
             (djos-system::%gc 3)
             (format t "~&HE-YOUNG ~S~%" (djos-system::generation-of (svref *he-root* 0)))
             (format t "~&HE-TWO ~S~%" (he-fill))
             (djos-system::%gc 3)
             (format t "~&HE-AFTER ~S~%" (length (make-array 1000)))
             (format t "~&HE-VERIFY ~S~%" (djos-system::gc-verify)))
           :timeout 600)))
    (has output "HE-ONE (:CAUGHT \"HEAP-EXHAUSTED\" T)" "HE-YOUNG 3" "HE-TWO (:CAUGHT \"HEAP-EXHAUSTED\" T)"
                "HE-AFTER 1000" "HE-VERIFY 0")
    (lacks output "DJOS: arena exhausted")))

(test data-no-execute
  "D107, D108: static space, the arena and the DMA pool's buffers are no-execute, and code memory is
read-only.  A RET in code memory (%CODE-ALLOCATE), written through its alias, runs and returns; the
same byte in a DMA buffer, in an octet vector on the heap and in NIL's words in static space, called
from another thread, is a page fault that ends that thread only (D79), as is a write to code memory
at its own address."
  (let ((output (boot-split '((in-package "DJOS-CL-USER")
                              (defun call-address (address)
                                (djos-system::%lap ((:rax address :raw)) nil (call :rax)) :returned)
                              (defun call-octets (octets)
                                (djos-system::%lap ((:rax octets)) nil (add :rax 1) (call :rax)) :returned)
                              (defun on-thread (function)
                                (djos-system::join-thread (djos-system::make-thread function) :default :died))
                              (let ((code (djos-system::%code-allocate 16)))
                                (djos-system::%mem-set8 (+ code #.djos-constants:+code-alias-base+) #xC3)
                                (format t "~&NX-CODE ~S ~S ~S~%" (zerop (mod code 16)) (call-address code)
                                        (on-thread (lambda () (djos-system::%mem-set8 code #x90) :written)))
                                (format t "~&NX-CODE-BYTE ~X~%" (djos-system::%mem-ref8 code)))
                              (let ((a (djos-system::%dma-allocate 4096)))
                                (djos-system::%mem-set8 a #xC3)
                                (format t "~&NX-DMA ~S~%" (on-thread (lambda () (call-address a)))))
                              (let ((octets (djos-system::%make-octets 16)))
                                (dotimes (i 16) (djos-system::%octet-set octets i #xC3))
                                (format t "~&NX-HEAP ~S ~S~%" (on-thread (lambda () (call-octets octets)))
                                        (djos-system::%octet-ref octets 0)))
                              (format t "~&NX-STATIC ~S~%"
                                      (on-thread (lambda () (call-address #.djos-constants:+nil-address+))))
                              (format t "~&NX-AFTER ~S~%" (+ 1 2))))))
    (has output "NX-CODE T :RETURNED :DIED" "NX-CODE-BYTE C3" "NX-DMA :DIED" "NX-HEAP :DIED 195"
                "NX-STATIC :DIED")
    ;; each by a page fault (without D107, the heap's RET returns and NIL's words are an invalid opcode)
    (is (= 4 (count-matches "DJOS: a thread took exception 14" output))
        "~A" output)
    (has output "NX-AFTER 3")))

(test iommu
  "D110: under QEMU's intel-iommu, IOMMU-START finds the VT-d unit in the DMAR table and turns
translation on with a domain mapping only the DMA pool's buffers.  The AHCI disk (the ESP) still reads
through it; a read whose buffer is a frame outside the pool leaves the frame as it was and is recorded
as a write fault from the AHCI function naming that frame (QEMU's AHCI reports the command done all
the same); the disk reads again afterwards.  D111: virtio-blk and virtio-net with iommu_platform=on
(VIRTIO_F_ACCESS_PLATFORM accepted) work through the domain, a disk write and read back and DHCP and a
ping; a virtio-blk read into a frame outside the pool is a fault from the virtio function.  D113: the
remapping tables are outside the DMA pool, and a read aimed at the root table is blocked."
  (let ((file (temporary-path "djos-iommu" "img")))
    (write-octets-file file (make-array (* 4096 512) :element-type '(unsigned-byte 8) :initial-element 7))
    (unwind-protect
         (let ((output
                 (boot-split
                  '((in-package "DJOS-CL-USER")
                    (let ((status (djos-system::iommu-start)))
                      (format t "~&IOMMU ~S ~S ~S~%" (getf status :levels) (getf status :translating)
                              (plusp (getf status :pages)))
                      ;; D113: the tables lie outside the DMA pool, which is all a device can reach
                      (let ((root (getf status :root))
                            (base (djos-system::iommu-console #.(djos-constants:console-offset :dma-base)))
                            (limit (djos-system::iommu-console #.(djos-constants:console-offset :dma-limit))))
                        (format t "~&TABLES-OUTSIDE ~S~%" (not (<= base root (- limit 1))))))
                    (defun outside (d set-buffer)
                      ;; a read into a frame outside the pool: the frame afterwards, and the faults
                      (let ((frame (djos-system::%with-kernel-lock (djos-system::%frame-allocate))))
                        (djos-system::%mem-set32 frame #x12345678)
                        (funcall set-buffer frame)
                        (handler-case (djos-system::block-read d 0 1) (error () :error))
                        (list (djos-system::%mem-ref32 frame)
                              (mapcar (lambda (f) (list (getf f :source) (= (getf f :address) frame) (getf f :write)))
                                      (djos-system::iommu-faults)))))
                    (let* ((devices (djos-system::block-devices))
                           (ahci (find-if (lambda (d) (search "AHCI" (djos-system::block-device/name d))) devices))
                           (blk (find-if (lambda (d) (search "virtio" (djos-system::block-device/name d))) devices)))
                      (format t "~&READ ~X~%" (aref (djos-system::block-read ahci 0 1) 510))
                      (let* ((port (djos-system::block-device/queue ahci)) (saved (djos-system::ahci-port/buffer port)))
                        (format t "~&AHCI-OUTSIDE ~X ~S~%"
                                (first (outside ahci (lambda (f) (setf (djos-system::ahci-port/buffer port) f))))
                                (second (progn (setf (djos-system::ahci-port/buffer port) saved) nil)))
                        (setf (djos-system::ahci-port/buffer port) saved))
                      (format t "~&AGAIN ~X~%" (aref (djos-system::block-read ahci 0 1) 510))
                      (format t "~&FAULTS-CLEAR ~S~%" (djos-system::iommu-faults))
                      ;; a read aimed at the root table is blocked, and translation still works after it
                      (let* ((port (djos-system::block-device/queue ahci)) (saved (djos-system::ahci-port/buffer port))
                             (root (getf (djos-system::iommu-status) :root))
                             (before (djos-system::%mem-ref32 root)))
                        (setf (djos-system::ahci-port/buffer port) root)
                        (handler-case (djos-system::block-read ahci 0 1) (error () nil))
                        (setf (djos-system::ahci-port/buffer port) saved)
                        (format t "~&ROOT-KEPT ~S ~S~%" (= before (djos-system::%mem-ref32 root))
                                (mapcar (lambda (f) (= (getf f :address) root)) (djos-system::iommu-faults)))
                        (format t "~&ROOT-AGAIN ~X~%" (aref (djos-system::block-read ahci 0 1) 510)))
                      ;; virtio-blk
                      (let ((w (make-array 1024 :element-type '(unsigned-byte 8))))
                        (dotimes (i 1024) (setf (aref w i) (mod (* i 7) 256)))
                        (djos-system::block-write blk 10 w)
                        (format t "~&BLK ~S ~S~%" (aref (djos-system::block-read blk 0 1) 0)
                                (equalp (djos-system::block-read blk 10 2) w)))
                      (let ((saved (djos-system::block-device/buffer blk)))
                        (let ((result (outside blk (lambda (f) (setf (djos-system::block-device/buffer blk) f)))))
                          (setf (djos-system::block-device/buffer blk) saved)
                          (format t "~&BLK-OUTSIDE ~X ~S~%" (first result)
                                  (mapcar (lambda (f) (cons (search "0:" (first f)) (rest f))) (second result)))))
                      (format t "~&BLK-AGAIN ~S~%" (aref (djos-system::block-read blk 0 1) 0)))
                    ;; virtio-net
                    (format t "~&NET ~A~%" (djos-system::network-start))
                    (format t "~&PING ~D~%" (djos-system::ping "10.0.2.2" :count 2))
                    (format t "~&NET-FAULTS ~S~%" (djos-system::iommu-faults)))
                  :timeout 240
                  :qemu-arguments
                  (list "-device" "intel-iommu,intremap=off"
                        "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring file))
                        "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on,iommu_platform=on"
                        "-netdev" "user,id=net0"
                        "-device" "virtio-net-pci,netdev=net0,disable-legacy=on,iommu_platform=on"))))
           (has output "DJOS: IOMMU: 1 VT-d unit" "IOMMU 3 T T" "READ 55" "AHCI-OUTSIDE 12345678" "AGAIN 55"
                       "FAULTS-CLEAR NIL" "TABLES-OUTSIDE T" "ROOT-KEPT T (T)" "ROOT-AGAIN 55" "BLK 7 T"
                       "BLK-OUTSIDE 12345678 ((0 T T))" "BLK-AGAIN 7" "NET 10.0.2.15" "PING 2" "NET-FAULTS NIL"
                       "DJOS: compiled code returned")
           (let ((p (search "DJOS: IOMMU:" output)))
             (when p (format t "~&; ~A~%" (subseq output p (position #\Newline output :start p))))))
      (delete-file-patiently file))))

(test kernel-lock-sections
  "Lisp code holding the kernel lock (D96), on four CPUs: interrupts are off inside a section and
back on after it, nested or not; an error inside is signalled again outside, a THROW leaves the
section and values come through.  Four threads each bump a word in DMA memory 2,000 times, read and
written apart with allocation (and so collections, which stop the world) in between, while a fifth
allocates outside any section: the count is exact.  A second boot yields inside a section, and a third
traps in a thread inside one (D190): the kernel stops with its message."
  (let ((output (boot-split '((in-package "DJOS-CL-USER")
                              (defun if-flag ()
                                (djos-system::%lap () (:rax :raw) (pushfq) (pop :rax) (shr :rax 9) (and :eax 1)))
                              (defun kl-bump (cell n)
                                (dotimes (i n)
                                  (djos-system::%with-kernel-lock
                                    (let ((v (djos-system::%mem-ref32 cell)))
                                      (make-list 200)
                                      (djos-system::%mem-set32 cell (1+ v))))))
                              (format t "~&KL-FLAGS ~S~%"
                                      (list (if-flag)
                                            (djos-system::%with-kernel-lock (if-flag))
                                            (djos-system::%with-kernel-lock
                                              (djos-system::%with-kernel-lock (if-flag)))
                                            (if-flag)))
                              (format t "~&KL-ERROR ~S~%"
                                      (handler-case (djos-system::%with-kernel-lock (error "boom"))
                                        (error (e) (list (if-flag) (princ-to-string e)))))
                              ;; D189: handlers outside see an error, after the section, and nothing else
                              (let ((seen '()))
                                (handler-bind ((condition (lambda (c) (push (list (type-of c) (if-flag)) seen))))
                                  (djos-system::%with-kernel-lock
                                    (djos-system::%with-kernel-lock (signal 'simple-condition))
                                    (let ((*error-output* (make-broadcast-stream))) (warn "inside")))
                                  (handler-case (djos-system::%with-kernel-lock
                                                  (djos-system::%with-kernel-lock (error "boom")))
                                    (error () nil)))
                                (format t "~&KL-SIGNAL ~S~%" seen))
                              (let ((own (djos-system::%with-kernel-lock
                                           (handler-case (signal 'simple-condition)
                                             (condition () :own)))))
                                (format t "~&KL-OWN ~S~%" own))
                              (format t "~&KL-THROW ~S~%"
                                      (list (catch :out (djos-system::%with-kernel-lock (throw :out (if-flag))))
                                            (if-flag)))
                              (format t "~&KL-VALUES ~S~%"
                                      (multiple-value-list (djos-system::%with-kernel-lock (values 1 2 3))))
                              (let* ((cell (djos-system::%dma-allocate 4096))
                                     (stop (list nil))
                                     (garbage (djos-system::make-thread
                                               (lambda () (do () ((car stop)) (make-list 1000)))))
                                     (bumpers (mapcar (lambda (k)
                                                        (declare (ignore k))
                                                        (djos-system::make-thread (lambda () (kl-bump cell 2000))))
                                                      '(0 1 2 3))))
                                (mapc #'djos-system::join-thread bumpers)
                                (setf (car stop) t)
                                (djos-system::join-thread garbage)
                                (format t "~&KL-COUNT ~D~%" (djos-system::%mem-ref32 cell))))
                            :timeout 600 :qemu-arguments '("-smp" "4")))
        (blocked (boot-split '((in-package "DJOS-CL-USER")
                               (djos-system::%with-kernel-lock (djos-system::%thread-yield)))
                             :expect "held the kernel lock"))
        (trapped (boot-split '((in-package "DJOS-CL-USER")
                               (djos-system::join-thread
                                (djos-system::make-thread
                                 (lambda ()
                                   (djos-system::%with-kernel-lock
                                     (djos-system::%lap () (nil :pa nil) (:data :byte #x0F #x0B))))))
                               (format t "~&KL-AFTER-TRAP~%"))
                             :expect "PANIC: exception 6" :timeout 60)))
    (has output "KL-FLAGS (1 0 0 1)" "KL-ERROR (1 \"boom\")" "KL-SIGNAL NIL" "KL-OWN :OWN" "KL-THROW (0 1)"
                "KL-VALUES (1 2 3)")
    (is (eql 8000 (output-number "KL-COUNT" output)) "~A" output)
    (has trapped "DJOS: a trap in a thread that holds the kernel lock (D190)" "DJOS: PANIC: exception 6")
    (is (not (search "KL-AFTER-TRAP" trapped)))
    (is (search "DJOS: compiled code returned" output))
    (has blocked "DJOS: a thread yielded or waited while it held the kernel lock (D96)")))

;;; ---- ACPI and the MADT (HAL.md H2, 6; D51)

(test acpi-madt
  "The kernel finds the RSDP in the UEFI configuration table; the runtime walks the XSDT and reads
the MADT of QEMU's q35 with two CPUs: both local APICs (enabled, online), the I/O APIC at #xFEC00000
with its 24 pins, ISA IRQ 0's override to GSI 2 and the LINT1 NMI; COM1's IRQ 4 is routed through
it."
  (let ((output (boot-split '((in-package "DJOS-CL-USER")
                              (let ((tables (djos-system::acpi-tables)) (m (djos-system::madt)))
                                (format t "~&TABLES ~:[NO~;FACP~] ~:[NO~;APIC~]~%"
                                        (member "FACP" tables :test #'string=) (member "APIC" tables :test #'string=))
                                (format t "~&LAPIC ~X PCAT ~S~%" (djos-system::madt/local-apic-address m)
                                        (djos-system::madt/pc-at-compatible m))
                                (format t "~&CPUS ~S~%" (djos-system::machine-cpus))
                                (format t "~&IOAPICS ~S~%" (mapcar (lambda (a) (list (second a) (third a) (fourth a)))
                                                                    (djos-system::madt/io-apics m)))
                                (format t "~&IRQ0 ~S~%" (second (assoc 0 (djos-system::madt/overrides m))))
                                (format t "~&NMI-LINT ~S~%" (mapcar #'second (djos-system::madt/nmis m)))
                                (format t "~&COM1-VECTOR ~:[NONE~;SOME~]~%" (plusp (djos-system::console-interrupts-start)))))
                            :timeout 300 :qemu-arguments '("-smp" "2"))))
    (has output "DJOS: 2 CPUs online" "TABLES FACP APIC" "LAPIC FEE00000 PCAT T"
                "CPUS ((:APIC-ID 0 :ENABLED T :ONLINE T) (:APIC-ID 1 :ENABLED T :ONLINE T))"
                "IOAPICS ((4273995776 0 24))" "IRQ0 2" "NMI-LINT (1)" "COM1-VECTOR SOME"
                "DJOS: compiled code returned")))
