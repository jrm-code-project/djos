;;; -*- mode: lisp; -*-
;;; Threads on the target (split from clc-test.lisp): futures, interrupts, several CPUs, hash tables shared by threads,
;;; and the kernel lock under contention.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

(defparameter *threads-forms*
  '((in-package "DJOS-CL-USER")
    (defvar *thread-special* :global)
    (defun thread-stress (seed)
      (let ((total 0) (items '()))
        (dotimes (round 30)
          (setf items '())
          (dotimes (j 4000)
            (push (list j (make-array 3 :initial-element (+ seed j)) (* 1d0 j)) items))
          (dolist (item items)
            (incf total (+ (first item) (aref (second item) 2) (floor (third item))))))
        total))
    (defun thread-deep (n) (+ 1 (thread-deep (+ n 1))))
    (let ((threads (mapcar (lambda (i)
                             (djos-system::make-thread (lambda () (values (* i i) :done))
                                                       :name i))
                           '(0 1 2 3))))
      (format t "~&RESULTS ~S~%"
              (mapcar (lambda (thread) (multiple-value-list (djos-system::join-thread thread)))
                      threads)))
    (let* ((stop (list nil)) (a (list 0)) (b (list 0))
           (ta (djos-system::make-thread (lambda () (do () ((car stop)) (incf (car a))))))
           (tb (djos-system::make-thread (lambda () (do () ((car stop)) (incf (car b)))))))
      (wait-until (lambda () (and (plusp (car a)) (plusp (car b)))))
      (setf (car stop) t)
      (djos-system::join-thread ta)
      (djos-system::join-thread tb)
      (format t "~&PREEMPTED ~A~%" (if (and (plusp (car a)) (plusp (car b))) "BOTH" "NOT")))
    (let ((*thread-special* :main))
      (format t "~&SPECIALS ~S~%"
              (list *thread-special*
                    (djos-system::join-thread (djos-system::make-thread (lambda () *thread-special*)))
                    (djos-system::join-thread
                     (djos-system::make-thread (lambda ()
                                                 (let ((*thread-special* :inner))
                                                   (djos-system::thread-yield)
                                                   *thread-special*))))
                    *thread-special*)))
    (let* ((mutex (djos-system::make-mutex :name "counter")) (counter (list 0))
           (threads (map-into (make-list 4)
                              (lambda ()
                                (djos-system::make-thread
                                 (lambda ()
                                   (dotimes (i 3000)
                                     (djos-system::call-with-mutex
                                      mutex (lambda ()
                                              (let ((v (car counter)))
                                                (when (zerop (mod i 5)) (djos-system::thread-yield))
                                                (setf (car counter) (1+ v))))))))))))
      (mapc #'djos-system::join-thread threads)
      (format t "~&MUTEX ~D~%" (car counter)))
    (let* ((gcs (djos-system::gc-count))
           (threads (mapcar (lambda (seed) (djos-system::make-thread (lambda () (thread-stress seed))))
                            '(0 1 2 3)))
           (mine (thread-stress 9)))
      (format t "~&STRESS ~S ~S~%GCS ~D~%"
              (cons mine (mapcar #'djos-system::join-thread threads))
              (cons (thread-stress 9) (mapcar #'thread-stress '(0 1 2 3)))
              (- (djos-system::gc-count) gcs)))
    (format t "~&FAILED ~S~%"
            (list (djos-system::join-thread (djos-system::make-thread (lambda () (error "boom")))
                                            :default :failed)
                  (djos-system::join-thread (djos-system::make-thread (lambda () (thread-deep 0)))
                                            :default :died)))
    (format t "~&SWITCHES ~D~%THREADS ~D~%" (djos-system::interrupt-field 128)
            (djos-system::interrupt-field 88)))
  "Guest forms shared by THREADS and THREADS-SMP.  Exercise scheduling, special bindings,
mutexes, allocation under GC and worker failure, printing markers for CHECK-THREADS-OUTPUT.")

(defun check-threads-output (output)
  "Check the common single- and multi-CPU thread results in serial OUTPUT.  Compare worker
sums with the main thread's reference, require actual switches and collections, and verify
that only the main thread remains after the failure cases."
  (let ((stress (search "STRESS " output)))
    (is (search "RESULTS ((0 :DONE) (1 :DONE) (4 :DONE) (9 :DONE))" output) "~A" output)
    (is (search "PREEMPTED BOTH" output))
    (is (search "SPECIALS (:MAIN :GLOBAL :INNER :MAIN)" output))
    (is (search "MUTEX 12000" output))
    (is (and stress
             (let ((line (subseq output (+ stress 7) (position #\Newline output :start stress))))
               (with-standard-io-syntax
                 (let* ((*read-eval* nil)
                        (got (read-from-string line))
                        (want (read-from-string line t nil :start (nth-value 1 (read-from-string line)))))
                   (equal got want)))))
        "the threads' sums differ from the main thread's:~%~A" output)
    (is (< 3 (or (output-number "GCS" output) 0)) "too few collections to test anything")
    (is (search "FAILED (:FAILED :DIED)" output))
    (is (search "failed: Control stack exhausted" output) "~A" output)
    (is (< 10 (or (output-number "SWITCHES" output) 0)))
    (is (eql 1 (output-number "THREADS" output)) "threads left in the ring:~%~A" output)
    (is (search "DJOS: compiled code returned" output))))

(test threads
  "Threads on the kernel's preemptive scheduler (D45 step 4).  Threads return values to JOIN-THREAD;
two threads that never yield both make progress (only preemption lets the main thread stop them); a
thread sees the global value of a special the main thread has bound, and its own bindings stay its
own; a mutex keeps 4 x 3000 increments exact although the holder yields inside; four threads cons
lists, vectors and boxed doubles through many collections while the others are preempted at
arbitrary points, and every sum comes out right; an error or a stack overflow ends only its thread."
  (check-threads-output (boot-split *threads-forms* :timeout 600)))

(test futures
  "Deferred work runs once, retaining all values or the original condition."
  (let ((output
          (boot-split
           '((let* ((calls 0)
                    (f (djos-system::delay (incf calls) (values nil 42))))
               (format t "~&F-DEFER ~S ~S~%" calls (djos-system::future-ready? f))
               (format t "~&F-VALUES ~S ~S ~S ~S~%"
                       (multiple-value-list (djos-system::touch f))
                       (multiple-value-list (djos-system::touch f))
                       calls (djos-system::future-ready? f)))
             (let* ((problem (make-condition 'simple-error :format-control "future failure"))
                    (f (djos-system::future (error problem))))
               (flet ((failed? ()
                        (handler-case (djos-system::touch f)
                          (simple-error (c) (eq c problem)))))
                 (format t "~&F-ERROR ~S ~S~%" (failed?) (failed?))))
             (format t "~&F-EMPTY ~S ~S~%"
                     (multiple-value-list (djos-system::touch (djos-system::future (values))))
                     (djos-system::touch 17))
             (let ((f nil))
               (setq f (djos-system::delay (djos-system::touch f)))
               (format t "~&F-SELF ~S~%"
                       (handler-case (djos-system::touch f) (error () :rejected))))
             (let ((f (djos-system::delay (throw 'escape :left))))
               (format t "~&F-EXIT ~S ~S~%"
                       (catch 'escape (djos-system::touch f))
                       (handler-case (djos-system::touch f) (error () :aborted)))))
           :timeout 60)))
    (is (search "F-DEFER 0 NIL" output))
    (is (search "F-VALUES (NIL 42) (NIL 42) 1 T" output))
    (is (search "F-ERROR T T" output))
    (is (search "F-EMPTY NIL 17" output))
    (is (search "F-SELF :REJECTED" output))
    (is (search "F-EXIT :LEFT :ABORTED" output))))

(test parked-waiters
  "A parked contender must recover even when an exiting owner never signals.
Also exercise a notification between the wait-word sample and the kernel wait."
  (let ((output
          (boot-split
           '((let* ((mutex (djos-system::make-mutex))
                    (owner (djos-system::make-thread
                            (lambda ()
                              (djos-system::grab-mutex mutex)
                              (let wait ()
                                (unless (djos-system::mutex/wake-offset mutex)
                                  (djos-system::thread-yield)
                                  (wait)))))))
               (let wait ()
                 (unless (eq owner (djos-system::mutex/owner mutex))
                   (djos-system::thread-yield)
                   (wait)))
               (djos-system::grab-mutex mutex)
               (format t "~&RECOVERED ~D~%" (djos-system::mutex/abandoned mutex))
               (djos-system::release-mutex mutex)
               (djos-system::join-thread owner))
             (let ((queue (djos-system::make-waitqueue)) (ready nil))
               (format t "~&NOTIFIED ~S~%"
                       (djos-system::await-notification
                        queue nil (lambda ()
                                    (or ready (progn (setf ready t)
                                                     (djos-system::condition-notify queue) nil)))))))
           :qemu-arguments '("-smp" "2"))))
    (is (search "RECOVERED 1" output))
    (is (search "NOTIFIED T" output))))

(test futures-smp
  "Four eager jobs must enter before any touch. Saturate the pool, touch nested
work, and share a single computation between concurrent readers across GC."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (let* ((gate (djos-system::make-mutex))
                    (entered nil)
                    (release nil)
                    (jobs (mapcar
                           (lambda (n)
                             (djos-system::future
                               (djos-system::call-with-mutex
                                gate (lambda () (push (djos-system::current-thread) entered)))
                               (do () (release) (djos-system::thread-yield))
                               (djos-system::touch (djos-system::future (* n n)))))
                           '(1 2 3 4)))
                    (backlog (mapcar (lambda (n) (djos-system::future (1+ n))) '(10 20 30))))
               (do () ((= (length entered) 4)) (djos-system::thread-yield))
               (format t "~&F-QUEUED ~S~%" (notany #'djos-system::future-ready? backlog))
               (setq release t)
               (do () ((every #'djos-system::future-ready? (append jobs backlog)))
                 (djos-system::thread-yield))
               (format t "~&F-DRAINED ~S~%" (mapcar #'djos-system::touch backlog))
               (format t "~&F-WORKERS ~S ~S~%" (length (remove-duplicates entered))
                       (mapcar #'djos-system::touch jobs)))
             (let* ((calls 0)
                    (release nil)
                    (job (djos-system::future
                           (incf calls)
                           (do () (release) (djos-system::thread-yield))
                           (values (list :shared) 42)))
                    (readers (mapcar (lambda (n)
                                       (djos-system::make-thread
                                        (lambda ()
                                          (multiple-value-bind (value answer) (djos-system::touch job)
                                            (list value (+ n answer))))))
                                     '(1 2 3 4 5 6))))
               (format t "~&F-PARKED ~S~%"
                       (let wait ((remaining 100))
                         (or (some (lambda (reader)
                                     (= (djos-system::%mem-ref32
                                         (+ (djos-system::thread/block reader) #.(djos-constants:thread-offset :state)))
                                        #.djos-constants:+thread-blocked+))
                                   readers)
                             (and (plusp remaining) (progn (sleep 0.01) (wait (1- remaining)))))))
               (djos-system::%gc 3)
               (setq release t)
               (let ((results (mapcar #'djos-system::join-thread readers)))
                 (format t "~&F-SHARED ~S ~S ~S~%" calls
                         (every (lambda (pair) (eq (first pair) (djos-system::touch job))) results)
                         (mapcar #'second results))))
             (let ((bad (djos-system::future (error "worker error"))))
               (do () ((djos-system::future-ready? bad)) (djos-system::thread-yield))
               (format t "~&F-FAILED ~S~%"
                       (handler-case (djos-system::touch bad) (simple-error () :caught))))
             (format t "~&F-EVAL ~S~%"
                     (eval (read-from-string
                            "(let ((f (future (+ 17 25)))) (list (future? f) (touch f) (touch (delay 7))))"))))
           :timeout 60 :qemu-arguments '("-smp" "4"))))
    (is (search "F-WORKERS 4 (1 4 9 16)" output))
    (is (search "F-QUEUED T" output))
    (is (search "F-DRAINED (11 21 31)" output))
    (is (search "F-SHARED 1 T (43 44 45 46 47 48)" output))
    (is (search "F-PARKED T" output))
    (is (search "F-FAILED :CAUGHT" output))
    (is (search "F-EVAL (T 42 7)" output))))

(test thread-interrupts
  "INTERRUPT-THREAD is asynchronous (D135): the target runs the function wherever it is outside
WITHOUT-INTERRUPTS.  A thread sleeping in a loop is stopped by an interrupt that signals an error
(HANDLER-CASE catches it there); a thread in CONDITION-WAIT leaves by THROW and still holds its mutex;
interrupts queued to a thread run in order; a finished thread is not interrupted; WITHOUT-INTERRUPTS
holds one back; a thread in a consing loop that never waits is stopped; DESTROY-THREAD ends a thread
and runs its cleanup forms."
  (let ((output (boot-split
                 '((let ((th (djos-system::make-thread
                              (lambda () (handler-case (loop (sleep 0.02)) (error () :got))))))
                     (sleep 0.1)
                     (djos-system::interrupt-thread th (lambda () (error "stop")))
                     (format t "~&INT-SLEEP ~S~%" (djos-system::join-thread th)))
                   (let* ((mutex (djos-system::make-mutex))
                          (queue (djos-system::make-waitqueue))
                          (th (djos-system::make-thread
                               (lambda ()
                                 (djos-system::grab-mutex mutex)
                                 (catch :out (djos-system::condition-wait queue mutex))
                                 (prog1 (djos-system::holding-mutex? mutex)
                                   (djos-system::release-mutex mutex))))))
                     (sleep 0.1)
                     (djos-system::interrupt-thread th (lambda () (throw :out nil)))
                     (format t "~&INT-WAIT ~S~%" (djos-system::join-thread th)))
                   (let* ((log '())
                          (gate nil)
                          (th (djos-system::make-thread
                               (lambda ()
                                 (djos-system::without-interrupts
                                   (do () (gate) (djos-system::thread-yield)))
                                 (sleep 0.1)
                                 (reverse log)))))
                     (djos-system::interrupt-thread th (lambda () (push 1 log)))
                     (djos-system::interrupt-thread th (lambda () (push 2 log)))
                     (setf gate t)
                     (format t "~&INT-ORDER ~S~%" (djos-system::join-thread th)))
                   (let ((th (djos-system::make-thread (lambda () 1))))
                     (djos-system::join-thread th)
                     (format t "~&INT-DEAD ~S~%" (djos-system::interrupt-thread th (lambda () nil))))
                   (let* ((n 0)
                          (th (djos-system::make-thread
                               (lambda () (catch :out (loop (incf n) (cons n n)))))))
                     (wait-until (lambda () (plusp n)))
                     (djos-system::interrupt-thread th (lambda () (throw :out :stopped)))
                     (format t "~&INT-LOOP ~S ~S~%" (djos-system::join-thread th) (> n 0))
                     (format t "~&INT-MASK ~S~%"
                             (djos-system::join-thread
                              (djos-system::make-thread (lambda () (djos-system::%interrupt-mask))))))
                   (let* ((cleaned nil) (started nil)
                          (th (djos-system::make-thread
                               (lambda () (unwind-protect (loop (setf started (cons 1 2))) (setf cleaned t))))))
                     (wait-until (lambda () started))
                     (djos-system::destroy-thread th)
                     (djos-system::join-thread th)
                     (format t "~&INT-DESTROY ~S ~S~%" cleaned (djos-system::thread-alive? th))))
                 :timeout 300)))
     (is (search "INT-LOOP :STOPPED T" output) "~A" output)
     (is (search "INT-MASK 0" output) "~A" output)
     (is (search "INT-DESTROY T NIL" output) "~A" output)
    (is (search "INT-SLEEP :GOT" output) "~A" output)
    (is (search "INT-WAIT T" output) "~A" output)
    (is (search "INT-ORDER (1 2)" output) "~A" output)
    (is (search "INT-DEAD NIL" output) "~A" output)))
(test interrupt-state
  "D135: exercise the real interrupt stub, including a moving collection, an exit across
cleanup and PROGV, a second queued interrupt, and a switch to another XMM user."
  (let ((output
          (boot-split
           '((defvar *interrupt-binding* :outer)
             (let* ((gate (djos-system::%dma-allocate 4096))
                    (worker
                      (progn
                        (djos-system::%mem-set32 gate 0)
                        (djos-system::make-thread
                         (lambda ()
                           (djos-system::%lap ((:rdi gate :raw)) (:rax :raw :pa nil)
                             (mov :eax 314159)
                             (movq :xmm0 :rax)
                             (mov :dword (@ :rdi) 1)
                             (:label :waiting)
                             (cmp :dword (@ :rdi) 2)
                             (jne :waiting)
                             (movq :rax :xmm0)))))))
               (do () ((= 1 (djos-system::%mem-ref32 gate))) (djos-system::thread-yield))
               (djos-system::%lap () nil (xor :eax :eax) (movq :xmm0 :rax))
               (djos-system::interrupt-thread
                worker (lambda ()
                         (djos-system::%gc 3)
                         (djos-system::%lap () nil (xor :eax :eax) (movq :xmm0 :rax))
                         (djos-system::%mem-set32 gate 2)))
               (format t "~&INT-FX ~S~%" (djos-system::join-thread worker)))
             (let ((seen nil) (self (djos-system::current-thread)))
               (catch :first
                 (progv '(*interrupt-binding*) '(:inner)
                   (unwind-protect
                        (progn
                          (djos-system::without-interrupts
                            (djos-system::interrupt-thread self (lambda () (throw :first nil)))
                            (djos-system::interrupt-thread self (lambda () (push *interrupt-binding* seen))))
                          (sleep 0.1))
                     (push (list *interrupt-binding* (plusp (djos-system::%interrupt-mask))) seen))))
               (sleep 0.05)
               (format t "~&INT-NLX ~S ~S ~S~%" seen *interrupt-binding* (djos-system::%interrupt-mask)))
             (format t "~&INT-CLEANUP ~S ~S~%"
                     (block out (unwind-protect :ignored (return-from out :cleanup)))
                     (djos-system::%interrupt-mask))
             (let ((seen nil))
               (djos-system::call-with-masked-mutex
                djos-system::*output-lock*
                (lambda ()
                  (djos-system::interrupt-thread
                   (djos-system::current-thread)
                   (lambda () (setq seen (if (djos-system::holding-mutex? djos-system::*output-lock*)
                                              :held :free))))
                  (sleep 0.02)))
               (wait-until (lambda () seen))
               (format t "~&INT-OUTPUT ~S~%" seen)))
           :timeout 120)))
    (is (search "INT-FX 314159" output) "~A" output)
    (is (search "INT-NLX (:OUTER (:INNER T)) :OUTER 0" output) "~A" output)
    (is (search "INT-CLEANUP :CLEANUP 0" output) "~A" output)
    (is (search "INT-OUTPUT :FREE" output) "~A" output)))

(test thread-interrupts-smp
  "Interrupts on four CPUs (D135): the main thread interrupts three consing workers 300 times each
with handlers that cons too, through many collections, while a worker that masks interrupts defers
its own; every handler ran exactly once, the workers' sums stay exact and the heap verifies."
  (let ((output (boot-split
                 '((let* ((hits (list 0 0 0))
                          (sums (list 0 0 0))
                          (stop (list nil))
                          (workers
                            (let ((index -1))
                              (map-into (make-list 3)
                                        (lambda ()
                                          (let ((i (incf index)))
                                            (djos-system::make-thread
                                             (lambda ()
                                               (let ((sum 0))
                                                 (do () ((car stop))
                                                   (let ((list (make-list 50 :initial-element 1)))
                                                     (setq sum (+ sum (length list)))))
                                                 (setf (nth i sums) sum)
                                                 sum)))))))))
                     (dotimes (round 300)
                       (dolist (w workers)
                         (let ((i (position w workers)))
                           (djos-system::interrupt-thread
                            w (lambda () (make-list 30) (incf (nth i hits)))))))
                     (wait-until (lambda () (every (lambda (n) (= n 300)) hits)))
                     (setf (car stop) t)
                     (let ((totals (mapcar #'djos-system::join-thread workers)))
                       (format t "~&SMPINT ~S ~S ~S~%" hits (every (lambda (s) (zerop (mod s 50))) totals)
                               (djos-system::gc-verify))))
                   (format t "~&SMPINT-GC ~S~%" (> (djos-system::gc-count) 1)))
                 :timeout 600 :qemu-arguments '("-smp" "4"))))
    (is (search "SMPINT (300 300 300) T 0" output) "~A" output)))

(test threads-smp
  "The same threads on four CPUs (D45 step 5): the APs come up from the BSP's INIT-SIPI-SIPI, threads
run on several CPUs at once, every collection stops the world (each other CPU's thread parks at a
safe point) and the results stay exact."
  (let ((output (boot-split (append *threads-forms*
                                    '((let* ((stop (list nil))
                                             (threads
                                               (map-into (make-list 6)
                                                         (lambda ()
                                                           (djos-system::make-thread
                                                            (lambda ()
                                                              (let ((cpus '()))
                                                                (do () ((car stop))
                                                                  (pushnew (djos-system::%mem-ref32
                                                                            (+ (djos-system::thread/block
                                                                                (djos-system::current-thread))
                                                                               #xC0))
                                                                           cpus))
                                                                cpus)))))))
                                        (sleep 1/2)
                                        (setf (car stop) t)
                                        (format t "~&CPUS-USED ~D~%CPUS-ONLINE ~D~%"
                                                (length (remove-duplicates
                                                         (apply #'append (mapcar #'djos-system::join-thread threads))))
                                                (djos-system::interrupt-field 176)))))
                            :timeout 600 :qemu-arguments '("-smp" "4"))))
    (is (search "DJOS: 4 CPUs online" output) "the APs did not come up:~%~A" output)
    (is (eql 4 (output-number "CPUS-ONLINE" output)))
    (is (<= 3 (or (output-number "CPUS-USED" output) 0)) "threads ran on too few CPUs:~%~A" output)
    (check-threads-output output)))

(test equalp-vector-keys
  (let ((output
          (boot-split
           '((defun equivalent-keys (x y)
               (let ((table (make-hash-table :test 'equalp)))
                 (setf (gethash x table) :first)
                 (dotimes (i 80) (setf (gethash i table) i))
                 (djos-system::%gc 3)
                 (and (eq (gethash y table) :first)
                      (eq (setf (gethash y table) :second) :second)
                      (= 81 (hash-table-count table))
                      (eq (gethash x table) :second))))
             (let ((a (make-array 3 :fill-pointer 2 :initial-contents '(1 2 3)))
                   (b (vector 1 2)) (c (vector #\a #\b)))
               (format t "~&VECTOR-KEYS ~S~%"
                       (and (equivalent-keys "AB" c) (equivalent-keys c "AB")
                            (equivalent-keys a b) (progn (setf (aref a 2) 9)
                                                        (equivalent-keys b a)))))))))
    (is (search "VECTOR-KEYS T" output))))

(test hash-table-insertion-order
  "Object encoders need stable traversal through collisions, growth, moving GC and updates."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (let ((table (make-hash-table :test 'eq))
                   (keys (make-list 40)) (seen nil))
               (dotimes (i 40)
                 (let ((key (if (oddp i) (list i) (* i 64))))
                   (setf (nth i keys) key (gethash key table) i)))
               (djos-system::%gc 3)
               (setf (gethash (nth 2 keys) table) 42)
               (dolist (i '(0 20 39)) (remhash (nth i keys) table))
               (setf (gethash 0 table) 99)
               (maphash (lambda (k v) (push (cons k v) seen) (remhash k table)) table)
               (format t "~&ORDER ~S~%"
                       (list (equal (mapcar #'car (reverse seen))
                                    (append (subseq keys 1 20) (subseq keys 21 39) '(0)))
                             (cdr (assoc 128 seen)) (cdar seen) (hash-table-count table)))
               (setf (gethash :old table) t)
               (clrhash table)
               (setf (gethash :new table) t)
               (format t "~&CLEARED ~S~%" (loop for k being the hash-keys of table collect k)))))))
    (is (search "ORDER (T 42 99 0)" output) "~A" output)
    (is (search "CLEARED (:NEW)" output) "~A" output)))

(test hash-tables-smp
  "Hash tables are thread safe: four threads on four CPUs insert disjoint keys into one EQL table and
one EQUAL table, remove half and read them back, with garbage enough for collections and address
rehashes; the counts and every surviving value stay exact."
  (let ((output (boot-split (append *threads-forms*
                                    '((let* ((eql-table (make-hash-table))
                                             (equal-table (make-hash-table :test 'equal))
                                             (threads
                                               (let ((index -1))
                                                 (map-into (make-list 4)
                                                           (lambda ()
                                                             (let ((base (* 10000 (incf index))))
                                                               (djos-system::make-thread
                                                                (lambda ()
                                                                  (dotimes (i 1500)
                                                                    (setf (gethash (+ base i) eql-table) i)
                                                                    (setf (gethash (list base i) equal-table) i)
                                                                    (make-list 20))
                                                                  (dotimes (i 750)
                                                                    (remhash (+ base i) eql-table)
                                                                    (remhash (list base i) equal-table))
                                                                  (let ((bad 0))
                                                                    (dotimes (i 1500 bad)
                                                                      (let ((a (gethash (+ base i) eql-table))
                                                                            (b (gethash (list base i) equal-table)))
                                                                        (unless (if (< i 750)
                                                                                    (and (null a) (null b))
                                                                                    (and (eql a i) (eql b i)))
                                                                          (incf bad)))))))))))))
                                        (format t "~&BAD ~D~%COUNTS ~D ~D~%"
                                                (apply #'+ (mapcar #'djos-system::join-thread threads))
                                                (hash-table-count eql-table)
                                                (hash-table-count equal-table)))))
                            :timeout 600 :qemu-arguments '("-smp" "4"))))
    (is (eql 0 (output-number "BAD" output)) "~A" output)
    (is (search "COUNTS 3000 3000" output) "~A" output)))

(test hash-tables-outside-the-lock
  "Hashing, key comparison and allocation run outside the kernel lock (D189): a handler for the stack
running out in GETHASH, or the heap in PUTHASH, runs with interrupts on and no lock held, and may
yield; and a thread comparing two circular EQUAL keys, for ever, holds up no other thread."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (defun lock-state ()
                     (list (djos-system::%lap () (:rax :raw) (pushfq) (pop :rax) (shr :rax 9) (and :eax 1))
                           (djos-system::interrupt-field #.(djos-constants:interrupt-offset :kernel-lock-depth))))
                   (defvar *keys* (make-hash-table :test 'equal))
                   (setf (gethash (list 1 2) *keys*) 1)
                   (defun deep (n)
                     (gethash (list 1 2) *keys*)
                     (setf (gethash (mod n 8) *keys*) n)
                     (remhash (mod n 8) *keys*)
                     (+ 1 (deep (+ n 1))))
                   (let ((seen nil))
                     (dotimes (i 5)
                       (handler-case (handler-bind ((storage-condition
                                                      (lambda (c) (declare (ignore c))
                                                        (push (lock-state) seen)
                                                        (djos-system::%thread-yield))))
                                       (deep i))
                         (storage-condition () nil)))
                     (format t "~&HL-STACK ~S ~S~%" (remove-duplicates seen :test 'equal) (lock-state)))
                   (let ((seen nil) (table (make-hash-table)))
                     (handler-case (handler-bind ((storage-condition (lambda (c) (declare (ignore c))
                                                                       (setq seen (lock-state)))))
                                     (do ((i 0 (+ i 1))) (nil) (setf (gethash i table) i)))
                       (storage-condition () (setq table nil)))
                     (format t "~&HL-HEAP ~S ~S~%" seen (lock-state)))
                   (let ((a (list 1 2)) (b (list 1 2)) (table (make-hash-table :test 'equal)))
                     (setf (cddr a) a (cddr b) b (gethash a table) t)
                     (djos-system::make-thread (lambda () (gethash b table)))
                     (sleep 1/2)
                     (setf (gethash (list 3) table) :added)
                     (make-list 1000000)
                     (format t "~&HL-CIRCULAR ~S ~S~%" (gethash (list 3) table) (lock-state))))
                 :expect "HL-CIRCULAR" :timeout 120 :qemu-arguments '("-smp" "2"))))
    (is (search "HL-STACK ((1 0)) (1 0)" output) "~A" output)
    (is (search "HL-HEAP (1 0) (1 0)" output) "~A" output)
    (is (search "HL-CIRCULAR :ADDED (1 0)" output) "~A" output)))

(test hash-tables-relinked-smp
  "Searches walk buckets that other CPUs relink (D189): one thread grows and empties the tables, two
insert and remove keys of their own, some hashed by address, and one collects garbage, while
every thread looks up keys that never leave: no lookup misses, and each table's count, its list of
entries and its removals agree at the end."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (defun churn (table fixed base rounds)
                     (let ((bad 0) (n (length fixed)))
                       (dotimes (round rounds bad)
                         (let ((own (let ((keys nil))
                                      (dotimes (i 300 keys)
                                        (push (if (evenp i) (+ base i) (make-symbol "K")) keys)))))
                           (dolist (key own) (setf (gethash key table) round))
                           (dotimes (i 1000)
                             (let ((k (mod (* i 7) n)))
                               (unless (eql k (gethash (svref fixed k) table)) (incf bad))))
                           (dolist (key own) (unless (eql round (gethash key table)) (incf bad)))
                           (dolist (key own) (unless (remhash key table) (incf bad)))
                           (dolist (key own) (when (gethash key table) (incf bad)))))))
                   (dolist (test '(eq eql equal))
                     (let ((bad 0) (left 0))
                       (dotimes (i 20)
                         (let* ((table (make-hash-table :test test))
                                (fixed (let ((v (make-array 40)))
                                         (dotimes (i 40 v)
                                           (setf (svref v i) (if (evenp i) (make-symbol "F") (- -1 i)))))))
                           (dotimes (i 40) (setf (gethash (svref fixed i) table) i))
                           (let ((threads (mapcar (lambda (base)
                                                    (djos-system::make-thread
                                                     (lambda () (churn table fixed base 10))))
                                                  '(1000 2000 3000)))
                                 (collector (djos-system::make-thread
                                             (lambda ()
                                               (let ((bad 0))
                                                 (dotimes (i 10 bad)
                                                   (djos-system::%gc 0)
                                                   (dotimes (j 40)
                                                     (unless (eql j (gethash (svref fixed j) table))
                                                       (incf bad)))))))))
                             (dolist (thread (cons collector threads))
                               (incf bad (djos-system::join-thread thread :default 1000000)))
                             (unless (= 40 (hash-table-count table)
                                        (let ((n 0)) (maphash (lambda (k v) k v (incf n)) table) n))
                               (incf left)))))
                       (format t "~&HR-~A ~D ~D~%" test bad left)))
                   (format t "~&HR-VERIFY ~D~%" (djos-system::gc-verify)))
                 :timeout 300 :qemu-arguments '("-smp" "4"))))
    (dolist (line '("HR-EQ 0 0" "HR-EQL 0 0" "HR-EQUAL 0 0" "HR-VERIFY 0"))
      (is (search line output) "~A: ~A" line output))))

(defparameter *klock-turns-forms*
  '((in-package "DJOS-CL-USER")
    ;; four threads take the lock again as soon as they have released it, holding it for a while; each
    ;; counts how often the others took it more than eight times while it waited
    (defvar *taken* (list 0))
    (defun hog (go stop k results)
      (do () ((car go)))
      (do ((n 0 (+ n 1)) (overtaken 0)) ((car stop) (setf (svref results k) (cons n overtaken)))
        (let ((before (car *taken*)))
          (djos-system::%kernel-lock)
          (let ((others (- (car *taken*) before)))
            (setf (car *taken*) (+ (car *taken*) 1))
            (djos-system::%lap () nil (mov :ecx 2000) (:label :spin) (sub :ecx 1) (jne :spin))
            (djos-system::%kernel-unlock)
            (when (> others 8) (incf overtaken))))))
    (let* ((go (list nil)) (stop (list nil)) (results (make-array 4))
           (threads (mapcar (lambda (k) (djos-system::make-thread (lambda () (hog go stop k results))))
                            '(0 1 2 3))))
      (setf (car go) t)
      (let ((end (+ (djos-system::read-tsc) (floor (* 2000 (djos-system::interrupt-field 32)) 4))))
        (do () ((> (djos-system::read-tsc) end))))
      (setf (car stop) t)
      (mapc #'djos-system::join-thread threads)
      (let ((results (coerce results 'list)))
        (format t "~&KT-RESULTS ~S~%KT-OVERTAKEN ~D~%" results
                (floor (* 10000 (fold-left #'+ 0 (mapcar #'cdr results))) (fold-left #'+ 0 (mapcar #'car results)))))
      (format t "~&KT-WAITERS ~D~%" (djos-system::%mem-ref32
                                     (+ (djos-system::interrupt-state-address)
                                        #.(djos-constants:interrupt-offset :klock-waiters))))))
  "The program of the test that threads take turns at the kernel lock.")

(test kernel-lock-turns
  "CPUs take turns at the kernel lock (D190): of four threads on five CPUs that each take it again as
soon as they have released it, for two seconds, hardly any wait (at most 0.3%, for threads preempted
on the way) lets the others take it more than eight times; afterwards no CPU is counted as waiting."
  (let ((output (boot-split *klock-turns-forms* :timeout 120 :qemu-arguments '("-smp" "5"))))
    (is (<= (or (output-number "KT-OVERTAKEN" output) 10000) 30) "~A" output)
    (is (eql 0 (output-number "KT-WAITERS" output)) "~A" output)))

(test kernel-lock-interrupts-off
  "A thread that waits for the kernel lock with RFLAGS.IF clear, as an NT driver's that executes CLI and then calls
an import, parks for a collection by the lock's holder (D192), which waited for it for ever; interrupts stay off for
it, and the timer still runs on every CPU afterwards."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (defun interrupts (on)
                     (if on (djos-system::%lap () (nil :pa nil) (sti)) (djos-system::%lap () (nil :pa nil) (cli))))
                   (defun interrupts-on? ()
                     (logbitp 9 (djos-system::%lap () (:rax :raw) (pushfq) (pop :rax))))
                   (let* ((stop (list nil)) (turns (list 0)) (on (list 0))
                          (takers (mapcar (lambda (k)
                                            (declare (ignore k))
                                            (djos-system::make-thread
                                             (lambda ()
                                               (do () ((car stop) :done)
                                                 (interrupts nil)
                                                 (dotimes (i 20)
                                                   (djos-system::%kernel-lock)
                                                   (djos-system::%kernel-unlock)
                                                   (when (interrupts-on?) (setf (car on) 1)))
                                                 (interrupts t)
                                                 (setf (car turns) (+ 1 (car turns)))))))
                                          '(1 2))))
                     (wait-until (lambda () (plusp (car turns))))
                     (format t "~&IO-START~%")
                     (dotimes (i 300) (djos-system::%gc 0))
                     (setf (car stop) t)
                     (format t "~&IO-TAKERS ~S ~S ~D~%" (mapcar #'djos-system::join-thread takers) (> (car turns) 10) (car on))
                     ;; threads that never yield still share the CPUs: every CPU's timer interrupts
                     (let* ((go (list nil))
                            (spinners (mapcar (lambda (k) (djos-system::make-thread (lambda () (do () ((car go) k))))) '(1 2 3 4 5 6))))
                       (sleep 1/5)
                       (setf (car go) t)
                       (format t "~&IO-SPINNERS ~S~%" (mapcar #'djos-system::join-thread spinners)))
                     (format t "~&IO-VERIFY ~D~%" (djos-system::gc-verify))))
                 :timeout 60 :expect "IO-VERIFY" :qemu-arguments '("-smp" "3"))))
    (dolist (line '("IO-TAKERS (:DONE :DONE) T 0" "IO-SPINNERS (1 2 3 4 5 6)" "IO-VERIFY 0"))
      (is (search line output) "~A: ~A" line (subseq output (max 0 (- (length output) 1500)))))
    (is (not (search "does not stop" output)))))

(defparameter *relink-wait-forms*
  '((in-package "DJOS-CL-USER")
    ;; the first lookup after a collection relinks 300,000 address-hashed entries, while a thread on
    ;; another CPU keeps taking the lock and notes its longest wait
    (let* ((n 300000) (keys (make-array n)) (table (make-hash-table :test 'eq :size n))
           (phase (list nil)) (longest (list 0)) (turns (list 0)) (waits nil) (lookups nil) (bad 0)
           (prober (djos-system::make-thread
                    (lambda ()
                      (do () ((eq (car phase) :stop))
                        (let ((counted (eq (car phase) :lookup)) (start (djos-system::read-tsc)))
                          (djos-system::%kernel-lock)
                          (djos-system::%kernel-unlock)
                          (when counted
                            (let ((wait (- (djos-system::read-tsc) start)))
                              (when (> wait (car longest)) (setf (car longest) wait)))))
                        (incf (car turns)))))))
      (dotimes (i n) (setf (svref keys i) (list i) (gethash (svref keys i) table) i))
      (dotimes (round 8)
        (djos-system::%gc 0)
        (setf (car longest) 0 (car phase) :lookup)
        ;; the prober may still come out of a wait for the collection: only waits begun from here on count
        (let ((before (car turns))) (do () ((> (car turns) (+ before 1)))))
        (let ((start (djos-system::read-tsc)))
          (unless (eql 7 (gethash (svref keys 7) table)) (incf bad))
          (unless (null (gethash (list 7) table)) (incf bad))
          (push (- (djos-system::read-tsc) start) lookups))
        ;; the prober may only now come out of its longest wait: let it note that
        (let ((before (car turns))) (do () ((> (car turns) (+ before 1)))))
        (setf (car phase) nil)
        (push (car longest) waits))
      (setf (car phase) :stop)
      (djos-system::join-thread prober)
      (dotimes (i n) (unless (eql i (gethash (svref keys i) table)) (incf bad)))
      (format t "~&RW-BAD ~D~%RW-LOOKUPS ~S~%RW-WAITS ~S~%RW-PERCENT ~D~%" bad lookups waits
              (floor (* 100 (fold-left #'min (first waits) (rest waits))) (fold-left #'min (first lookups) (rest lookups))))))
  "The program of the test that a table's relinking after a collection leaves the kernel lock free between
steps.")

(test hash-table-relink-steps
  "Relinking a big table leaves the kernel lock free between steps (D190): while the first lookups after
a collection relink 300,000 entries, another CPU never waits for the lock for as much as a tenth of
the time they take (the best of eight rounds, as the hypervisor may stop either CPU)."
  (let ((output (boot-split *relink-wait-forms* :timeout 120 :qemu-arguments '("-smp" "3"))))
    (is (eql 0 (output-number "RW-BAD" output)) "~A" output)
    (is (< (or (output-number "RW-PERCENT" output) 100) 10) "~A" output)))

(test hash-tables-relinked-in-steps-smp
  "Threads that insert, remove, clear and look up while tables of thousands of entries are relinked step
by step, and collections interrupt that (D190), lose nothing: keys that never leave are always found,
and each table's count agrees with its entries."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (dolist (test '(eq equal))
                     (let ((bad 0) (left 0) (cleared 0))
                       (dotimes (round 6)
                         (let* ((table (make-hash-table :test test)) (other (make-hash-table :test test))
                                (fixed (make-array 100)))
                           (dotimes (i 100)
                             (setf (svref fixed i) (make-symbol "F") (gethash (svref fixed i) table) i))
                           (let ((threads
                                   (mapcar
                                    (lambda (base)
                                      (djos-system::make-thread
                                       (lambda ()
                                         (let ((bad 0) (own (make-array 3000)))
                                           (dotimes (i 3000)
                                             (let ((key (if (oddp i) (+ base i) (make-symbol "K"))))
                                               (setf (svref own i) key (gethash key table) i (gethash key other) i))
                                             (when (= 0 (mod i 1000)) (clrhash other))
                                             (let ((k (mod i 100)))
                                               (unless (eql k (gethash (svref fixed k) table)) (incf bad))))
                                           (dotimes (i 3000)
                                             (unless (eql i (gethash (svref own i) table)) (incf bad))
                                             (unless (remhash (svref own i) table) (incf bad))
                                             (when (gethash (svref own i) table) (incf bad)))
                                           bad))))
                                    '(10000 20000 30000)))
                                 (collector (djos-system::make-thread
                                             (lambda () (dotimes (i 100 0) (djos-system::%gc 0))))))
                             (dolist (thread (cons collector threads))
                               (incf bad (djos-system::join-thread thread :default 1000000)))
                             (unless (= 100 (hash-table-count table) (length (djos-system::hash-table-alist table)))
                               (incf left))
                             (unless (= (hash-table-count other) (length (djos-system::hash-table-alist other)))
                               (incf cleared)))))
                       (format t "~&RS-~A ~D ~D ~D~%" test bad left cleared)))
                   (format t "~&RS-VERIFY ~D~%" (djos-system::gc-verify)))
                 :timeout 300 :qemu-arguments '("-smp" "4"))))
    (dolist (line '("RS-EQ 0 0 0" "RS-EQUAL 0 0 0" "RS-VERIFY 0"))
      (is (search line output) "~A: ~A" line output))))

(test kernel-lock-misuse
  "What would hang or corrupt the system silently stops it, or is reported, with a message (D189): a
release by a CPU that does not hold the kernel lock; a page fault in a memory region while holding it;
and, reported only, a CPU that keeps a collection waiting, which goes on once the CPU stops."
  (let ((unowned (boot-split '((in-package "DJOS-CL-USER") (djos-system::%kernel-unlock))
                             :expect "without holding it" :timeout 60))
        (fault (boot-split '((in-package "DJOS-CL-USER")
                             (let* ((region (djos-system::make-memory-region 4096 :populate nil))
                                    (address (djos-system::memory-region/address region)))
                               (format t "~&KM-BEFORE~%")
                               (djos-system::%with-kernel-lock (djos-system::%mem-ref32 address))
                               (format t "~&KM-AFTER~%")))
                           :expect "in a memory region while" :timeout 60))
        (slow (boot-split '((in-package "DJOS-CL-USER")
                            (let* ((started (list nil))
                                   (spinner (djos-system::make-thread
                                            (lambda ()
                                              (setf (car started) t)
                                              (djos-system::%lap () (nil :pa nil)
                                                (pushfq) (cli) (mov :ecx 300000000)
                                                (:label :spin) (pause) (sub :ecx 1) (jne :spin)
                                                (popfq))
                                              :done))))
                              ;; no SLEEP: the spinner may be on CPU 0, which counts the ticks
                              (do () ((car started)))
                              (dotimes (i 1000000))
                              (djos-system::%gc 0)
                              (format t "~&KM-COLLECTED ~S~%" (djos-system::join-thread spinner))))
                          :timeout 200 :qemu-arguments '("-smp" "2"))))
    (is (search "DJOS: a CPU released the kernel lock without holding it (D189)" unowned) "~A" unowned)
    (is (search "KM-BEFORE" fault) "~A" fault)
    (is (search "DJOS: a page fault in a memory region while holding the kernel lock (D189)" fault) "~A" fault)
    (is (not (search "KM-AFTER" fault)))
    (is (search "DJOS: a collection is waiting for a CPU that does not stop" slow) "~A" slow)
    (is (search "KM-COLLECTED :DONE" slow) "~A" slow)))

(test vector-regions-smp
  "Small vectors, strings and closures come from each thread's vector region without the kernel lock
(D63): four threads on four CPUs keep objects with known contents while making enough garbage for
nursery collections, a large vector now and then on the locked path; every kept object stays exact."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (let ((gc0 (djos-system::gc-count)))
                     (let ((threads
                             (mapcar (lambda (k)
                                       (djos-system::make-thread
                                        (lambda ()
                                          (let ((bad 0) (letter (code-char (+ 64 k))))
                                            (dotimes (round 40)
                                              (let ((keep (let ((items '()))
                                                            (dotimes (i 300 (nreverse items))
                                                              (push (case (mod i 3)
                                                                      (0 (vector k i round))
                                                                      (1 (make-string 3 :initial-element letter))
                                                                      (t (let ((x (* k i))) (lambda () x))))
                                                                    items))))
                                                    (big (make-array 3000 :initial-element k)))
                                                (dotimes (j 20000)
                                                  (if (= 0 (mod j 5000)) (make-array 3000) (vector j j)))
                                                (do ((i 0 (1+ i)) (os keep (rest os)))
                                                    ((or (= i 300) (null os)))
                                                  (let ((o (first os)))
                                                    (unless (case (mod i 3)
                                                              (0 (and (eql (svref o 0) k) (eql (svref o 1) i)
                                                                      (eql (svref o 2) round)))
                                                              (1 (and (= (length o) 3) (every (lambda (c) (eql c letter)) o)))
                                                              (t (eql (funcall o) (* k i))))
                                                      (incf bad))))
                                                (unless (every (lambda (e) (eql e k)) big) (incf bad))))
                                            bad))))
                                     '(1 2 3 4))))
                       (format t "~&REGIONS-BAD ~D~%REGIONS-GCS ~D~%"
                               (fold-left #'+ 0 (mapcar #'djos-system::join-thread threads))
                               (- (djos-system::gc-count) gc0)))))
                 :timeout 600 :qemu-arguments '("-smp" "4"))))
    (is (search "DJOS: 4 CPUs online" output) "the APs did not come up:~%~A" output)
    (is (eql 0 (output-number "REGIONS-BAD" output)) "objects changed:~%~A" output)
    (is (plusp (or (output-number "REGIONS-GCS" output) 0)) "no collection ran:~%~A" output)
    (is (search "DJOS: compiled code returned" output))))

(test tlb-generation-smp
  "Unmapping a new thread area's guard page is a synchronous TLB shootdown (D116; lazy before, D64):
the TLB generation moves once per new area, and every CPU has flushed when the unmap returns.
Reused areas unmap nothing."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (let ((before (djos-system::interrupt-field 256))
                         (shootdowns (djos-system::interrupt-field 304)))
                     (let ((threads (map-into (make-list 6)
                                              (lambda ()
                                                (djos-system::make-thread
                                                 (lambda () (let ((x 0)) (dotimes (i 3000000) (setq x (+ x 1))) x)))))))
                       (format t "~&TLB-JOINED ~S~%" (mapcar #'djos-system::join-thread threads)))
                     (let ((after-new (djos-system::interrupt-field 256)))
                       (mapc #'djos-system::join-thread
                             (map-into (make-list 6) (lambda () (djos-system::make-thread (lambda () 1)))))
                       (sleep 1/10)
                       (let ((base (djos-system::interrupt-field 192))
                             (now (djos-system::interrupt-field 256)))
                         (format t "~&TLB-SHOOTDOWNS ~D~%" (- (djos-system::interrupt-field 304) shootdowns))
                         (format t "~&TLB-NEW ~D~%TLB-REUSED ~D~%TLB-CPUS ~S~%" (- after-new before) (- now after-new)
                                 (let ((behind '()))
                                   (dotimes (i (djos-system::interrupt-field 176) (nreverse behind))
                                     (push (- now (djos-system::%mem-ref32 (+ base (* i #x9000) #x78))) behind))))))))
                 :timeout 600 :qemu-arguments '("-smp" "4"))))
    (flet ((list-after (label)
             "Read the CPU lag list after LABEL, returning NIL if missing or unreadable."
             (let ((p (search label output)))
               (and p (ignore-errors (read-from-string output t nil :start (+ p (length label) 1)))))))
      (is (search "TLB-JOINED (3000000 3000000 3000000 3000000 3000000 3000000)" output) "~A" output)
      (is (eql 6 (output-number "TLB-NEW" output)) "six new areas, six unmaps:~%~A" output)
      (is (eql 0 (output-number "TLB-REUSED" output)) "reused areas unmap nothing:~%~A" output)
      (let ((behind (list-after "TLB-CPUS")))
        (is (and behind (every (lambda (b) (>= b 0)) behind)) "a CPU ahead of the generation: ~S" behind)
        (is (and (eql 4 (length behind)) (every #'zerop behind)) "a CPU has not flushed: ~S" behind))
      (is (eql 6 (output-number "TLB-SHOOTDOWNS" output)) "one shootdown per new area:~%~A" output))))

(test hidden-errors-are-reported
  "Work that goes on after an error says so once: a volume that cannot be read, and a mouse hook.  The other mounts' names
and the other hooks are not lost."
  (let ((output
          (boot-split
           '((push (cons "/broken/" (lambda (operation &rest arguments) (error "no disk for ~(~A~) of ~S" operation (first arguments))))
                   djos-system::*mounts*)
             (format t "~&DATE ~S~%" (list (djos-system::path-date "/broken/a") (djos-system::path-date "/broken/b") (djos-system::path-date "/tmp/none")))
             (format t "~&NAMES ~S~%" (list (djos-system::directory-names "/broken/") (and (find "broken" (djos-system::directory-names "/") :test #'string=) t)))
             (let ((mouse (djos-system::make-mouse 100 100)) (seen '()))
               (setf (djos-system::mouse/hooks mouse) (list (lambda (x y buttons) (error "hook at ~D" (list x y buttons))) (lambda (x y buttons) (push (list x y buttons) seen))))
               (djos-system::mouse-update mouse 5 6 1)
               (djos-system::mouse-update mouse 7 8 0)
               (format t "~&HOOKS ~S~%" seen))))))
    (flet ((times (text) (let next ((at (search text output)) (n 0)) (if at (next (search text output :start2 (1+ at)) (1+ n)) n))))
      (is (search "DATE (0 0 0)" output) "~A" output)
      (is (search "NAMES (NIL T)" output) "~A" output)
      (is (search "HOOKS ((7 8 0) (5 6 1))" output) "~A" output)
      (is (= 1 (times ";; reading a file's date failed: no disk for date of")) "~A" output)
      (is (= 1 (times ";; listing a volume failed: no disk for files of")) "~A" output)
      (is (= 1 (times ";; a mouse hook failed: hook at")) "~A" output))))
