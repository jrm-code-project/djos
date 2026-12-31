;;;; -*- mode: lisp; -*-
;;;; Stress tests of the kernel lock and the hash tables (D189-D192).
;;;;
;;;; Random operations on more threads than CPUs, with collections, interrupts, threads that are
;;;; destroyed and preemption, for a fixed time.  What is checked holds for every interleaving, so a failure
;;;; is a bug, never bad luck; a hang is the boot's timeout.  A pass means only that nothing was hit:
;;;; DJOS_STRESS_SECONDS (default 10) lets each test run longer, and DJOS_STRESS_SEED picks other random
;;;; numbers (they do not fix the interleaving).

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

(defun stress-parameter (name default)
  "The positive integer in environment variable NAME, or DEFAULT."
  (let ((text (uiop:getenvp name)))
    (if text (max 1 (parse-integer text)) default)))

(defparameter *stress-common-forms*
  '((defvar *stop* (list nil))
    (defvar *errors* (list nil))        ; (what . details), the first few
    (defun note (&rest what)
      (when (< (length (car *errors*)) 8) (push what (car *errors*))))
    ;; a generator per thread: a cons whose car is the state
    (defun generator (k) (list (mod (+ (* 7919 *seed*) (* 104729 (+ k 1))) 2147483648)))
    (defun pick (generator n)
      (setf (car generator) (mod (+ (* (car generator) 1103515245) 12345) 2147483648))
      (mod (ash (car generator) -12) n))
    (defun pause-for (n)
      (dotimes (i n) (djos-system::%lap () nil (mov :ecx 50) (:label :spin) (pause) (sub :ecx 1) (jne :spin))))
    (defun start (function) (djos-system::make-thread function))
    ;; a thread that an error ended is an error of the test
    (defun finish (threads)
      (dolist (thread threads)
        (when (eq :failed (djos-system::join-thread thread :default :failed))
          (note :thread-failed (princ-to-string (djos-system::thread/failure thread))))))
    ;; Collections of every generation, half of them right after another. Generation 3's moves everything each
    ;; time; what the younger ones promote does not move again until then. Returns how many moved an old object.
    (defun collect-garbage (generator)
      (let ((old (list nil)) (moved 0))
        (do () ((car *stop*) moved)
          (let ((address (djos-system::%address old)))
            (djos-system::%gc (case (pick generator 8) ((0 1) 3) (2 2) (3 1) (t 0)))
            (unless (eql address (djos-system::%address old)) (incf moved)))
          (when (= 0 (pick generator 2)) (pause-for (pick generator 2000)))))))
  "What the stress programs share: the flag that stops them, the list of errors and a random number
generator.")

(defun boot-stress (forms expect)
  "Boot the common stress definitions and FORMS on four CPUs until EXPECT is printed. Return the output."
  (let ((seconds (stress-parameter "DJOS_STRESS_SECONDS" 10)) (seed (stress-parameter "DJOS_STRESS_SEED" 1)))
    (boot-split (append `((in-package "DJOS-CL-USER")
                          (defvar *seconds* ,seconds)
                          (defvar *seed* ,seed))
                        *stress-common-forms* forms)
                :timeout (+ 120 (* 4 seconds)) :expect expect :qemu-arguments '("-smp" "4"))))

(defparameter *hash-stress-forms*
  '((defun make-key (test n)
      (case (mod n 4)
        (0 (* n 4096))
        (1 (make-symbol "K"))
        (2 (case test
             (eq (list n))
             (eql (+ 1180591620717411303424 n))   ; a bignum: hashed by value, and its copies are the same key
             (t (list n (format nil "k~D" n)))))
        (t (case test
             ((eq eql) (vector n))
             (equal (format nil "key ~D" n))
             (t (vector n (format nil "Key ~D" n)))))))
    ;; another object that is the same key
    (defun twin (test key)
      (cond ((and (eq test 'eql) (integerp key)) (- (+ key 1) 1))
            ((member test '(eq eql)) key)
            ((consp key) (list (first key) (copy-seq (second key))))
            ((stringp key) (copy-seq key))
            ((vectorp key) (vector (svref key 0) (string-upcase (svref key 1))))
            (t key)))
    (defconstant +fixed+ 32)
    (defconstant +contested+ 24)
    (defun keys (test from n)
      (let ((v (make-array n))) (dotimes (i n v) (setf (svref v i) (make-key test (+ from i))))))
    ;; Whoever looks a key up again never sees an older value: SEEN holds the last ones
    (defun look (table test keys seen i always what)
      (multiple-value-bind (value found) (gethash (twin test (svref keys i)) table)
        (cond (found (when (< value (svref seen i)) (note what :older i value (svref seen i)))
                     (setf (svref seen i) value))
              (always (note what :missing i)))))
    ;; The only thread that inserts its half of the contested keys, and only when one is absent, so every
    ;; insertion makes an entry, which exactly one REMHASH removes. It alone updates its half of the
    ;; fixed keys. Returns the insertions.
    (defun owner (table test fixed contested k)
      (let ((g (generator k)) (inserted 0) (n 0) (written (make-array +fixed+ :initial-element 0)))
        (do () ((car *stop*) inserted)
          (let ((i (+ k (* 2 (pick g (/ +contested+ 2))))) (j (+ k (* 2 (pick g (/ +fixed+ 2))))))
            (incf n)
            (unless (nth-value 1 (gethash (twin test (svref contested i)) table))
              (setf (gethash (svref contested i) table) n)
              (incf inserted))
            (unless (eql (svref written j) (gethash (twin test (svref fixed j)) table))
              (note :update-lost j))
            (setf (gethash (twin test (svref fixed j)) table) n (svref written j) n)))))
    (defun remover (table test fixed contested k)
      (let ((g (generator k)) (removed 0)
            (seen-fixed (make-array +fixed+ :initial-element 0))
            (seen-contested (make-array +contested+ :initial-element 0)))
        (do () ((car *stop*) removed)
          (let ((i (pick g +contested+)))
            (look table test contested seen-contested i nil :contested)
            (when (remhash (twin test (svref contested i)) table) (incf removed))
            (look table test fixed seen-fixed (pick g +fixed+) t :fixed)))))
    ;; Nothing but lookups, so that many collections come in the middle of one
    (defun seeker (table test fixed k)
      (let ((g (generator k)) (seen (make-array +fixed+ :initial-element 0)))
        (do () ((car *stop*))
          (dotimes (n 50) (look table test fixed seen (pick g +fixed+) t :sought)))))
    ;; Keys of its own, enough for the table to grow while others use it when BATCH is large
    (defun filler (table test k batch)
      (let ((g (generator k)) (from (* 100000 (+ k 1))))
        (do () ((car *stop*))
          (let* ((n (+ 1 (pick g batch))) (own (keys test from n)))
            (dotimes (i n) (setf (gethash (svref own i) table) i))
            (dotimes (i n)
              (unless (eql i (gethash (twin test (svref own i)) table)) (note :own-missing i))
              (unless (remhash (twin test (svref own i)) table) (note :own-not-removed i))
              (when (nth-value 1 (gethash (svref own i) table)) (note :own-still-there i)))))))
    ;; Every snapshot has each fixed key exactly once
    (defun snapshots (table fixed)
      (do () ((car *stop*))
        (let ((counts (make-array +fixed+ :initial-element 0)))
          (maphash (lambda (key value)
                     (declare (ignore value))
                     (let ((i (position key fixed :test #'eq))) (when i (incf (svref counts i)))))
                   table)
          (when (find 1 counts :test-not #'eql) (note :snapshot counts)))
        (pause-for 200)))
    ;; Functions that use the table run in threads that are in the middle of an operation on it
    (defun interrupter (table test fixed threads k)
      (let ((g (generator k)) (ran (list 0)))
        (do ((n 0 (+ n 1))) ((car *stop*) (car ran))
          (let ((i (pick g +fixed+)) (key (make-key test (+ 90000000 n))))
            (djos-system::interrupt-thread
             (nth (pick g (length threads)) threads)
             (lambda ()
               (unless (nth-value 1 (gethash (svref fixed i) table)) (note :interrupt-missing i))
               (setf (gethash key table) 1)
               (unless (remhash key table) (note :interrupt-not-removed))
               (incf (car ran)))))
          (pause-for (+ 50 (pick g 500))))))
    ;; The table after all threads: its count, its list of entries and its buckets agree
    (defun check-table (table test expected)
      (let ((entries (djos-system::hash-table-alist table)) (other (make-hash-table :test test)))
        (unless (= (length entries) (hash-table-count table)) (note :count (hash-table-count table) (length entries)))
        (when (and expected (/= expected (length entries))) (note :entries (length entries) expected))
        (dolist (entry entries)
          (when (nth-value 1 (gethash (car entry) other)) (note :twice (car entry)))
          (setf (gethash (car entry) other) t)
          (unless (eql (cdr entry) (gethash (car entry) table)) (note :unreachable (car entry))))))
    (defun exact-round (test batch seconds round)
      (setf (car *stop*) nil)
      (let ((table (make-hash-table :test test)) (fixed (keys test 0 +fixed+)) (contested (keys test 1000 +contested+)))
        (dotimes (i +fixed+) (setf (gethash (svref fixed i) table) 0))
        (let* ((base (* 20 round))
               ;; K of an owner is 0 or 1; the others only seed their generators with theirs
               (owners (mapcar (lambda (k) (start (lambda () (owner table test fixed contested k)))) '(0 1)))
               (removers (mapcar (lambda (k) (start (lambda () (remover table test fixed contested (+ base k))))) '(2 3)))
               (others (list (start (lambda () (filler table test 4 batch)))
                             (start (lambda () (filler table test 5 batch)))
                             (start (lambda () (snapshots table fixed)))
                             (start (lambda () (seeker table test fixed (+ base 6))))))
               (collector (start (lambda () (collect-garbage (generator (+ base 7))))))
               (interrupter (start (lambda () (interrupter table test fixed (append owners removers (list (first others) (second others)))
                                                           (+ base 8))))))
          (sleep seconds)
          (setf (car *stop*) t)
          ;; first the thread that may still interrupt the others
          (finish (list interrupter))
          (finish (cons collector (append owners removers others)))
          (let ((inserted (fold-left #'+ 0 (mapcar (lambda (thread) (djos-system::join-thread thread :default 0)) owners)))
                (removed (fold-left #'+ 0 (mapcar (lambda (thread) (djos-system::join-thread thread :default 0)) removers)))
                (left 0))
            (dotimes (i +contested+) (when (nth-value 1 (gethash (svref contested i) table)) (incf left)))
            (unless (= inserted (+ removed left)) (note :inserted inserted :removed removed :left left))
            (check-table table test (+ +fixed+ left))
            (list inserted (djos-system::join-thread interrupter :default 0)
                  (djos-system::join-thread collector :default 0))))))
    ;; Threads that insert, remove and clear are destroyed wherever they are, also between two steps of relinking
    (defun mortal (table test g)
      (do () (nil)
        (case (pick g 40)
          (0 (clrhash table))
          ((1 2) (dotimes (i 3000) (setf (gethash (make-key test (pick g 100000)) table) i)))
          (t (let ((key (make-key test (* 4 (pick g 64)))))
               (setf (gethash key table) 1) (gethash key table) (remhash key table))))))
    (defun mortal-round (test seconds round)
      (setf (car *stop*) nil)
      (let* ((table (make-hash-table :test test)) (g (generator (+ 500 round))) (destroyed 0)
             (new (lambda () (let ((g (generator (pick g 1000000)))) (start (lambda () (mortal table test g))))))
             (threads (list (funcall new) (funcall new) (funcall new) (funcall new) (funcall new)))
             (collector (start (lambda () (collect-garbage (generator (+ 600 round))))))
             (end (+ (get-internal-real-time) (floor (* seconds internal-time-units-per-second)))))
        (do () ((> (get-internal-real-time) end))
          (sleep (/ (+ 1 (pick g 20)) 1000))
          (let ((victim (nth (pick g 5) threads)))
            (djos-system::destroy-thread victim)
            (finish (list victim))
            (incf destroyed)
            (setq threads (substitute (funcall new) victim threads))))
        (mapc #'djos-system::destroy-thread threads)
        (setf (car *stop*) t)
        (finish (cons collector threads))
        (gethash 1 table)               ; finishes a relinking a destroyed thread began
        (check-table table test nil)
        destroyed)))
  "The hash table stress program: threads that add, look up and remove keys of every kind while others collect
garbage.")

(defun hash-stress-output (tests)
  "Run the hash-table stress on tables of TESTS, the time shared equally."
  (boot-stress
   (append *hash-stress-forms*
           `((let* ((tests ',tests) (slice (/ *seconds* (* 6 (length tests)))) (round 0) (collections (djos-system::gc-count)))
               (dolist (test tests)
                 (let ((inserted 0) (interrupts 0) (moved 0) (destroyed 0))
                   ;; a table that stays small, where the threads meet, and one that grows from small each time
                   (dolist (batch '(12 3000 12 3000))
                     (let ((counts (exact-round test batch slice (incf round))))
                       (incf inserted (first counts)) (incf interrupts (second counts)) (incf moved (third counts))))
                   (dotimes (i 2) (incf destroyed (mortal-round test slice (incf round))))
                   (format t "~&HS-~A ~S~%" test (reverse (car *errors*)))
                   (format t "~&; ~A: ~D contested insertions, ~D interrupts, ~D collections that moved old keys, ~D threads destroyed~%"
                           test inserted interrupts moved destroyed)
                   (format t "~&HS-BUSY-~A ~A~%" test (and (> inserted 100) (> interrupts 10) (> moved 5) (> destroyed 5)))
                   (setf (car *errors*) nil)))
               (format t "~&HS-COLLECTIONS ~D~%" (- (djos-system::gc-count) collections))
               (format t "~&HS-VERIFY ~D~%" (djos-system::gc-verify)))))
   "HS-VERIFY"))

(defun check-hash-stress (tests)
  "Run the hash-table stress on TESTS and check what it printed, and that it did enough to mean something."
  (let ((output (hash-stress-output tests)))
    (dolist (test tests)
      (has output (format nil "HS-~A NIL" test) (format nil "HS-BUSY-~A T" test)))
    (has output "HS-VERIFY 0")
    (is (< 20 (or (output-number "HS-COLLECTIONS" output) 0)))))

(test hash-table-stress-address
  "EQ and EQL tables, whose keys collections rehash, under random use by ten threads on four CPUs and
functions that interrupt them: a key is inserted and removed the same number of times, no lookup misses a key that
stays or sees an older value than before, every snapshot has the keys that stay once, and count, entries and
buckets agree at the end, also when threads were destroyed in the middle of what they did."
  (check-hash-stress '(eq eql)))

(test hash-table-stress-structural
  "As HASH-TABLE-STRESS-ADDRESS, with EQUAL and EQUALP tables looked up by copies of their keys."
  (check-hash-stress '(equal equalp)))

(defparameter *lock-stress-forms*
  '((defconstant +slots+ 9)
    ;; only a section changes these: the thread inside (0: none), two totals that agree outside
    ;; sections, and each slot's sections
    (defvar *inside* (list 0))
    (defvar *first* (list 0))
    (defvar *second* (list 0))
    (defvar *slots* (make-array +slots+ :initial-element 0))
    (defvar *broken* (list 0))
    (defvar *flags* (list 0))
    (defun interrupts-on? () (logbitp 9 (djos-system::%lap () (:rax :raw) (pushfq) (pop :rax))))
    (defun section (k spin)
      (unless (and (eql 0 (car *inside*)) (eql (car *first*) (car *second*))) (incf (car *broken*)))
      (setf (car *inside*) (+ k 1))
      (setf (car *first*) (+ (car *first*) 1))
      (dotimes (i spin) (djos-system::%lap () nil (mov :ecx 40) (:label :spin) (sub :ecx 1) (jne :spin)))
      (unless (eql (+ k 1) (car *inside*)) (incf (car *broken*)))
      (setf (car *second*) (+ (car *second*) 1))
      (setf (svref *slots* k) (+ (svref *slots* k) 1))
      (setf (car *inside*) 0))
    (defun nested (k spin depth)
      (djos-system::%kernel-lock)
      (if (= depth 0) (section k spin) (nested k spin (- depth 1)))
      (when (interrupts-on?) (incf (car *flags*)))
      (djos-system::%kernel-unlock))
    ;; page tables: every unmapping flushes the TLB of CPUs that may be waiting for the lock
    (defun map-and-unmap ()
      (let ((space (djos-system::address-space-create)))
        (dotimes (i 3) (djos-system::%user-map space (+ #x10000000 (* i 4096))))
        (unless (eql 3 (djos-system::%user-unmap space #x10000000 8)) (note :unmapped))
        (djos-system::%address-space-free space)))
    (defun lock-user (k g mortal?)
      (do () ((car *stop*))
        (let ((spin (if (= 0 (pick g 10)) (pick g 200) (pick g 4))))
          (case (pick g 8)
            ((0 1 2) (nested k spin (pick g 4)))
            (3 (djos-system::with-table-section (section k spin)))
            ;; allocation, and so perhaps a collection, inside the section
            (4 (djos-system::%with-kernel-lock (make-list (pick g 100)) (section k spin) (make-list 3)))
            ;; as a driver after CLI (D192)
            (5 (djos-system::%lap () (nil :pa nil) (cli))
             (dotimes (i 4) (nested k spin (pick g 2)))
             (when (interrupts-on?) (incf (car *flags*)))
             (djos-system::%lap () (nil :pa nil) (sti)))
            (6 (if mortal? (make-list 200) (map-and-unmap)))
            (t (pause-for (pick g 20))))
          (unless (interrupts-on?) (incf (car *flags*))))))
    (let* ((frames (djos-system::pool-frames-used)) (g (generator 99)) (destroyed 0) (collections (djos-system::gc-count))
           (users (mapcar (lambda (k) (start (lambda () (lock-user k (generator k) nil)))) '(0 1 2 3 4)))
           (new (lambda (k) (let ((g (generator (pick g 1000000)))) (start (lambda () (lock-user k g t))))))
           (mortals (mapcar new '(5 6 7 8)))
           (collector (start (lambda () (collect-garbage (generator 98)))))
           (end (+ (get-internal-real-time) (* *seconds* internal-time-units-per-second))))
      (do () ((> (get-internal-real-time) end))
        (sleep (/ (+ 1 (pick g 10)) 1000))
        (let* ((i (pick g 4)) (victim (nth i mortals)))
          (djos-system::destroy-thread victim)
          (finish (list victim))
          (incf destroyed)
          (setf (nth i mortals) (funcall new (+ 5 i)))))
      (setf (car *stop*) t)
      (finish (append users mortals (list collector)))
      (format t "~&; ~D sections, by thread ~S; ~D threads destroyed~%" (car *first*) *slots* destroyed)
      (format t "~&LS-ERRORS ~S~%" (car *errors*))
      (format t "~&LS-BROKEN ~D ~D~%" (car *broken*) (car *flags*))
      (format t "~&LS-TOTALS ~S~%" (= (car *first*) (car *second*) (fold-left #'+ 0 (coerce *slots* 'list))))
      (format t "~&LS-BUSY ~S~%" (and (every (lambda (n) (> n 100)) *slots*) (> destroyed 20)
                                      (> (- (djos-system::gc-count) collections) 20)))
      (format t "~&LS-WAITERS ~D~%" (djos-system::%mem-ref32 (+ (djos-system::interrupt-state-address)
                                                                #.(djos-constants:interrupt-offset :klock-waiters))))
      (format t "~&LS-FRAMES ~D~%" (- (djos-system::pool-frames-used) frames))
      (format t "~&LS-VERIFY ~D~%" (djos-system::gc-verify))))
  "The kernel lock stress program: threads in sections that count themselves, while threads are made and
destroyed.")

(test kernel-lock-stress
  "Nine threads on four CPUs take the kernel lock in every way there is, nested, with interrupts off, allocating
inside, and around page-table changes that flush every TLB, while others are destroyed and a thread collects
garbage: only one is ever inside, no section is lost or half done, RFLAGS.IF comes back as it was, every thread gets
its turns, and no CPU is counted as waiting at the end."
  (has (boot-stress *lock-stress-forms* "LS-VERIFY")
       "LS-ERRORS NIL" "LS-BROKEN 0 0" "LS-TOTALS T" "LS-BUSY T" "LS-WAITERS 0" "LS-FRAMES 0" "LS-VERIFY 0"))

;;; ---- Loops in registers (D234)

(defparameter *run-stress-forms*
  '((defvar *vector* (vector 1.0 1.0))
    (defvar *interruptions* (list 0))
    (defun smooth (a b rounds n)
      ;; a loop nest that is one run: what it leaves in A and the sum it returns depend on every iteration
      (let ((sum 0.0) (x 0.0))
        (declare (single-float sum x))
        (dotimes (r rounds sum)
          (setq sum 0.0)
          (do ((i 1 (+ i 1))) ((>= i n))
            (setq x (* 0.5 (+ (aref a (- i 1)) (aref a (+ i 1)))))
            (setf (aref b i) x)
            (setq sum (+ sum x)))
          (do ((i 1 (+ i 1))) ((>= i n)) (setf (aref a i) (aref b i))))))
    (defun fresh () (let ((a (make-array 200 :initial-element 0.0))) (setf (aref a 0) 100.0 (aref a 199) -50.0) a))
    ;; reads a special variable that another thread assigns: each vector has two equal elements
    (defun pairs (n)
      (let ((bad 0) (i 0))
        (dotimes (k n bad)
          (setq i 0)
          (if (eql (svref *vector* 0) (svref *vector* 1)) (setq i 1))
          (if (eql i 0) (setq bad (+ bad 1))))))
    (defun smoother (k)
      (let ((expected-a (fresh)) (count 0))
        (let ((expected (smooth expected-a (fresh) 40 199)))
          (do () ((car *stop*) count)
            (let* ((a (fresh)) (sum (smooth a (fresh) 40 199)))
              (unless (and (eql sum expected) (every #'eql a expected-a)) (note :smooth k sum expected)))
            (setq count (+ count 1))))))
    (defun allocator (generator)
      (do ((count 0 (+ count 1))) ((car *stop*) count)
        (let ((list (make-list (+ 1 (pick generator 2000)) :initial-element count)))
          (unless (every (lambda (x) (eql x count)) list) (note :list count)))))
    (defun reader () (do ((count 0 (+ count 1))) ((car *stop*) count) (pairs 2000)))
    (defun writer () (do ((count 0 (+ count 1))) ((car *stop*) count) (setq *vector* (vector count count))))
    (let* ((smoothers (mapcar (lambda (k) (start (lambda () (smoother k)))) '(1 2 3 4)))
           (others (list (start (lambda () (allocator (generator 5)))) (start (lambda () (allocator (generator 6))))
                         (start #'reader) (start #'writer) (start (lambda () (collect-garbage (generator 7))))))
           (end (+ (get-internal-real-time) (* *seconds* internal-time-units-per-second))) (sent 0))
      (do () ((> (get-internal-real-time) end))
        (djos-system::interrupt-thread (nth (mod sent 4) smoothers) (lambda () (incf (car *interruptions*))))
        (setq sent (+ sent 1))
        (sleep 0.005))
      (setf (car *stop*) t)
      (finish (append smoothers others))
      (format t "~&RUN STRESS sent ~D interrupted ~A~%errors ~S~%STRESS DONE~%" sent (> (car *interruptions*) 0) (car *errors*))))
  "Threads that compute in runs what is known, while others allocate, collect, interrupt them and assign the special
variable that a run reads.")

(test run-stress
  "A run's registers survive collections, preemption and interrupts, and it sees assignments of special variables."
  (has (boot-stress *run-stress-forms* "STRESS DONE") "interrupted T" "errors NIL"))
