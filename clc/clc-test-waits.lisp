;;; -*- mode: lisp; -*-
;;; Waiting on the target: device interrupts and blocking, completion ports, hangs, and drivers
;;; that fail.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

;;; ---- device interrupts and blocking (M6, D47)

(test blocking-waits
  "Threads block in the kernel (D47): a thread waiting on a word in DMA memory sleeps until the main
thread changes it; a bounded wait ends after its ticks; SLEEP blocks, so a spinning thread gets the
CPU meanwhile; device vectors are handed out from 49."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (let* ((word (djos-system::%dma-allocate 4096))
                          (woken (list nil))
                          (waiter (djos-system::make-thread
                                   (lambda ()
                                     (djos-system::%wait-word word 0 0)
                                     (setf (car woken) (djos-system::%mem-ref32 word))))))
                     (sleep 1/10)
                     (format t "~&BEFORE ~S~%" (car woken))
                     (djos-system::%mem-set32 word 7)
                     (djos-system::join-thread waiter)
                     (format t "~&WOKEN ~S~%" (car woken))
                     (let ((start (djos-system::timer-ticks)))
                       (djos-system::%wait-word word 7 50)
                       (format t "~&TIMEOUT ~D~%" (- (djos-system::timer-ticks) start))))
                   (let* ((stop (list nil)) (count (list 0))
                          (spinner (djos-system::make-thread
                                    (lambda () (do () ((car stop)) (incf (car count)))))))
                     (wait-until (lambda () (> (car count) 1000)))
                     (setf (car stop) t)
                     (djos-system::join-thread spinner)
                     (format t "~&SPUN ~A~%" (if (> (car count) 1000) "YES" "NO")))
                   (format t "~&VECTORS ~D ~D~%"
                           (djos-system::allocate-vector) (djos-system::allocate-vector)))
                 :timeout 300)))
    (is (search "BEFORE NIL" output) "the waiter did not block:~%~A" output)
    (is (search "WOKEN 7" output) "~A" output)
    (let ((ticks (output-number "TIMEOUT" output)))
      (is (and ticks (<= 50 ticks 80)) "a 50-tick wait took ~A ticks" ticks))
    (is (search "SPUN YES" output))
    (is (search "VECTORS 49 50" output))
    (is (search "DJOS: compiled code returned" output))))

(defparameter *completion-port-forms*
  '((in-package "DJOS-CL-USER")
    (defun cp-wait-until (predicate)
      ;; yields until PREDICATE is true, for at most about 5 seconds
      (let ((end (+ (get-internal-real-time) (* 5 internal-time-units-per-second))))
        (do () ((or (funcall predicate) (> (get-internal-real-time) end))) (djos-system::thread-yield))
        (funcall predicate)))
    ;; FIFO: packets come out in the order they went in
    (let ((port (djos-system::make-completion-port :name "fifo")))
      (dotimes (i 20) (djos-system::post-completion port i :bytes (* i 10)))
      (format t "~&QUEUED ~D~%" (djos-system::completion-port-queued-count port))
      (format t "~&FIFO ~S~%" (let ((in-order t))
                                (dotimes (i 20 in-order)
                                  (unless (eql (djos-system::completion/key (djos-system::get-completion port)) i)
                                    (setq in-order nil)))))
      (format t "~&RUNNING ~D~%" (djos-system::completion-port-running-count port))
      ;; nothing queued: a timeout of 0 returns at once, a short one after its time
      (let ((start (get-internal-real-time)))
        (format t "~&TIMEOUT ~S ~S ~S ~D~%"
                (djos-system::get-completion port :timeout 0)
                (djos-system::get-completion port :timeout 1/10)
                (>= (- (get-internal-real-time) start) (floor internal-time-units-per-second 20))
                (djos-system::completion-port-waiting-count port))))
    ;; LIFO: the worker that waited last gets the first packet
    (let* ((port (djos-system::make-completion-port :name "lifo" :concurrency 4))
           (worker (lambda (name) (lambda () (list name (djos-system::completion/key (djos-system::get-completion port :timeout 10))))))
           (a (djos-system::make-thread (funcall worker :a)))
           (ok-a (cp-wait-until (lambda () (= (djos-system::completion-port-waiting-count port) 1))))
           (b (djos-system::make-thread (funcall worker :b)))
           (ok-b (cp-wait-until (lambda () (= (djos-system::completion-port-waiting-count port) 2)))))
      (djos-system::post-completion port :first)
      (let ((first (djos-system::join-thread b :default :failed)))
        (djos-system::post-completion port :second)
        (format t "~&LIFO ~S ~S ~S ~S~%" ok-a ok-b first (djos-system::join-thread a :default :failed))))
    ;; the ceiling: six workers on a port that runs two at a time
    (let* ((port (djos-system::make-completion-port :name "ceiling" :concurrency 2))
           (lock (djos-system::make-mutex))
           (active 0) (most 0) (done 0)
           (work (lambda (packet)
                   (declare (ignore packet))
                   (djos-system::call-with-mutex lock (lambda () (incf active) (setf most (max most active))))
                   (sleep 1/500)
                   (djos-system::call-with-mutex lock (lambda () (decf active) (incf done)))))
           (workers (map-into (make-list 6)
                              (lambda ()
                                (djos-system::make-thread
                                 (lambda ()
                                   (djos-system::run-completion-worker
                                    port :until (lambda (packet) (eq (djos-system::completion/key packet) :stop)))
                                   t))))))
      (dotimes (i 60) (djos-system::post-completion port i :context work))
      (dotimes (i 6) (djos-system::post-completion port :stop))
      (let ((joined (mapcar #'djos-system::join-thread workers)))
        (format t "~&CEILING ~D ~D ~S ~D~%" most done joined (djos-system::completion-port-running-count port))))
    ;; a worker whose thread ends without leaving frees its slot
    (let ((port (djos-system::make-completion-port :name "dead")))
      (djos-system::post-completion port 1)
      (djos-system::join-thread (djos-system::make-thread (lambda () (djos-system::get-completion port))))
      (djos-system::post-completion port 2)
      (format t "~&DEAD-SLOT ~S~%"
              (let ((p (djos-system::get-completion port :timeout 2))) (and p (djos-system::completion/key p)))))
    ;; requests: ISSUE-IO returns at once; the packets come back in order, with their statuses
    (let* ((port (djos-system::make-completion-port :name "io"))
           (resumed '())
           (s1 (djos-system::issue-io port :read (lambda () (sleep 1/20) 512)
                                      :context (lambda (packet) (push (list :resumed (djos-system::completion/bytes packet)) resumed))))
           (state (djos-system::io-status/state s1))
           (s2 (djos-system::issue-io port :fail (lambda () (error "device gone"))))
           (s3 (djos-system::issue-io port :write (lambda () (values 4 :written)))))
      (let ((packets (map-into (make-list 3) (lambda () (djos-system::get-completion port :timeout 5)))))
        (dolist (p packets) (when (functionp (djos-system::completion/context p)) (funcall (djos-system::completion/context p) p)))
        (format t "~&IO ~S ~S ~S ~S ~S ~S ~S ~S~%" state (mapcar #'djos-system::completion/key packets)
                (djos-system::io-status/state s1) (djos-system::io-status/information s1) resumed
                (djos-system::io-status/state s2)
                (princ-to-string (first (djos-system::io-status/values s2)))
                (djos-system::io-status/values s3))
        (format t "~&SAME-STATUS ~S~%" (eq (djos-system::completion/status (first packets)) s1)))
      (djos-system::close-completion-port port)
      (format t "~&CLOSED ~S~%" (djos-system::completion-port/io-thread port)))
    ;; many short timeouts against many posts on four CPUs: no packet is lost or taken twice
    (let* ((port (djos-system::make-completion-port :name "stress" :concurrency 4))
           (lock (djos-system::make-mutex))
           (count 0) (sum 0)
           (workers (map-into (make-list 6)
                              (lambda ()
                                (djos-system::make-thread
                                 (lambda ()
                                   (do () ((>= count 2000))
                                     (let ((p (djos-system::get-completion port :timeout 1/1000)))
                                       (when p
                                         (djos-system::call-with-mutex
                                          lock (lambda () (incf count) (incf sum (djos-system::completion/key p)))))))))))))
      (dotimes (i 2000)
        (djos-system::post-completion port i)
        (when (zerop (mod i 7)) (djos-system::thread-yield)))
      (mapc #'djos-system::join-thread workers)
      (format t "~&STRESS ~D ~D ~D ~D~%" count sum (djos-system::completion-port-queued-count port)
              (djos-system::completion-port-waiting-count port))))
  "Guest forms for COMPLETION-PORTS.  Report packet order, wait timeouts and the results
of dispatching queued I/O completions to workers on multiple CPUs.")

(test completion-ports
  "I/O completion ports (D78), on four CPUs: packets come out in order; a timeout returns NIL; the
worker that waited last is woken first; six workers on a port of concurrency 2 never run more than
two packets at once; a worker's thread that ends frees its slot; ISSUE-IO returns a pending status at
once, and its packets arrive in order with the operation's values, an error, and a continuation; 2000
packets against workers with 1 ms timeouts arrive once each."
  (let ((output (boot-split *completion-port-forms* :timeout 300 :qemu-arguments '("-smp" "4"))))
    (has output "QUEUED 20")
    (has output "FIFO T")
    (has output "RUNNING 1")
    (has output "TIMEOUT NIL NIL T 0")
    (has output "LIFO T T (:B :FIRST) (:A :SECOND)")
    (has output "CEILING 2 60 (T T T T T T) 0")
    (has output "DEAD-SLOT 2")
    (has output "IO :PENDING (:READ :FAIL :WRITE) :SUCCESS 512 ((:RESUMED 512)) :ERROR \"device gone\" (4 :WRITTEN)")
    (has output "SAME-STATUS T")
    (has output "CLOSED NIL")
    (has output "STRESS 2000 1999000 0 0")
    (has output "DJOS: compiled code returned")))

(defparameter *hang-forms*
  '((in-package "DJOS-CL-USER")
    ;; 1. a task whose thread is over, and another thread that got its block
    (let* ((over (djos-system::make-thread (lambda () t)))
           (process (djos-system::make-process 0 "/over" over nil nil))
           (task (djos-system::make-task process over 77))
           (go-on t))
      (djos-system::join-thread over)
      (setf (djos-system::process-task/block task) (djos-system::thread/block over)
            (djos-system::process-task/pending task) 512)
      (let* ((others (let more ((n 0) (threads '()))
                       (if (or (= n 40)
                               (and threads (eql (djos-system::thread/block (first threads)) (djos-system::thread/block over))))
                           threads
                           (more (1+ n) (cons (djos-system::make-thread
                                               (lambda () (let wait () (when go-on (sleep 1/100) (wait)))))
                                              threads)))))
             (block (djos-system::thread/block over))
             (word (lambda (offset) (djos-system::%mem-ref32 (+ block offset)))))
        (format t "~&REUSED-BLOCK ~S~%" (eql (djos-system::thread/block (first others)) block))
        (let ((wake (funcall word #.(djos-constants:thread-offset :wake))))
          (djos-system::signal-update task)
          (djos-system::kill-task task)
          (format t "~&STALE-TASK ~D ~D ~D~%" (funcall word #.(djos-constants:thread-offset :kill))
                  (funcall word #.(djos-constants:thread-offset :signal))
                  (- (funcall word #.(djos-constants:thread-offset :wake)) wake)))
        ;; a task whose thread lives hears of both
        (let ((live (djos-system::make-task process (first others) 78)))
          (setf (djos-system::process-task/block live) block (djos-system::process-task/pending live) 512)
          (djos-system::signal-update live)
          (djos-system::kill-task live)
          (format t "~&LIVE-TASK ~D ~D~%" (funcall word #.(djos-constants:thread-offset :kill))
                  (funcall word #.(djos-constants:thread-offset :signal)))
          (djos-system::%mem-set32 (+ block #.(djos-constants:thread-offset :kill)) 0)
          (djos-system::%mem-set32 (+ block #.(djos-constants:thread-offset :signal)) 0))
        (setq go-on nil)
        (mapc #'djos-system::join-thread others)))
    ;; 2. another worker empties a Win32 port as soon as this one's wait has ended
    (let ((port (djos-system::make-w-port)) (wait #'djos-system::w-wait-until))
      (unwind-protect
           (progn
             (setf (symbol-function 'djos-system::w-wait-until)
                   (lambda (test milliseconds &rest keys)
                     (declare (ignore milliseconds keys))
                     (prog1 (if (funcall test) :done :timeout) (djos-system::w-take-packets port 10))))
             (djos-system::w-post-packet port 1 2 0 3)
             (format t "~&RIVAL ~S~%" (multiple-value-list (djos-system::w-wait-packets port 1 1000)))
             (format t "~&NONE ~S~%" (multiple-value-list (djos-system::w-wait-packets port 1 1000)))
             (setf (djos-system::w-port/closed port) t)
             (format t "~&SHUT ~S~%" (multiple-value-list (djos-system::w-wait-packets port 1 1000))))
        (setf (symbol-function 'djos-system::w-wait-until) wait)))
    ;; 4. a worker is handed a packet, then thrown out of its wait: the packet stays first in the queue
    (let* ((port (djos-system::make-completion-port :name "thrown")) (go-on t)
           (worker (djos-system::make-thread
                    (lambda ()
                      (catch :out (djos-system::get-completion port))
                      (let wait () (when go-on (sleep 1/100) (wait)))))))
      (let wait () (unless (= 1 (djos-system::completion-port-waiting-count port)) (djos-system::thread-yield) (wait)))
      (djos-system::interrupt-thread worker
                                     (lambda ()
                                       (djos-system::post-completion port :first)
                                       (djos-system::post-completion port :second)
                                       (throw :out nil)))
      (sleep 1/5)
      (flet ((next () (let ((p (djos-system::get-completion port :timeout 1))) (and p (djos-system::completion/key p)))))
        (format t "~&THROWN ~S ~S ~D ~D~%" (next) (next) (djos-system::completion-port-queued-count port)
                (djos-system::completion-port-running-count port))
        ;; the queue's tail is right after the packet went back
        (djos-system::post-completion port :third)
        (format t "~&TAIL ~S~%" (next)))
      (setq go-on nil)
      (djos-system::join-thread worker))
    ;; no memory for a wake word: the port and its I/O queue stay usable
    (let ((port (djos-system::make-completion-port :name "poor")) (take #'djos-system::take-wake-word))
      (setf (symbol-function 'djos-system::take-wake-word) (lambda () (error "no DMA memory")))
      (unwind-protect
           (format t "~&POOR ~S ~S ~D~%"
                   (handler-case (djos-system::get-completion port :timeout 1) (error () :refused))
                   (handler-case (djos-system::issue-io port :lost (lambda () 1)) (error () :refused))
                   (length (djos-system::completion-port/io-requests port)))
        (setf (symbol-function 'djos-system::take-wake-word) take))
      (format t "~&LOCKS ~S ~S~%" (djos-system::mutex/owner (djos-system::completion-port/lock port))
              (djos-system::mutex/owner (djos-system::completion-port/io-lock port)))
      (when (djos-system::mutex/owner (djos-system::completion-port/lock port))
        (djos-system::release-mutex (djos-system::completion-port/lock port)))
      (djos-system::post-completion port :after)
      (format t "~&AFTER ~S~%" (djos-system::completion/key (djos-system::get-completion port :timeout 1))))
    ;; 3. a device's mutex: an interrupt waits for its release, and handlers of an error run without it
    (let* ((mutex (djos-system::make-mutex :name "device")) (holding nil) (seen '())
           (worker (djos-system::make-thread
                    (lambda ()
                      (djos-system::call-with-io-mutex mutex
                        (lambda ()
                          (setq holding t)
                          (let wait ((end (+ (get-internal-real-time) (floor internal-time-units-per-second 5))))
                            (when (< (get-internal-real-time) end) (djos-system::thread-yield) (wait end)))
                          (push :released seen)))))))
      (let wait () (unless holding (djos-system::thread-yield) (wait)))
      (djos-system::interrupt-thread worker
                                     (lambda () (push (if (djos-system::holding-mutex? mutex) :held :free) seen)))
      (djos-system::join-thread worker)
      (format t "~&INTERRUPTED ~S~%" (reverse seen))
      (format t "~&HANDLER ~S~%"
              (block nil
                (handler-bind ((error (lambda (e) (return (list (princ-to-string e) (djos-system::mutex/owner mutex))))))
                  (djos-system::call-with-io-mutex mutex (lambda () (error "device gone")))))))
    ;; a mutex the thread holds already: refused at once, however it is taken
    (let ((mutex (djos-system::make-mutex :name "mine")))
      (flet ((outcome (thunk) (handler-case (funcall thunk) (djos-system::mutex-self-deadlock (e) (princ-to-string e)))))
        (djos-system::grab-mutex mutex)
        (format t "~&AGAIN ~S~%" (outcome (lambda () (djos-system::grab-mutex mutex))))
        (format t "~&NESTED ~S~%" (outcome (lambda () (djos-system::call-with-mutex mutex (lambda () :ran)))))
        (format t "~&TRY ~S ~S ~S~%" (djos-system::grab-mutex mutex :waitp nil)
                (djos-system::call-with-recursive-mutex mutex (lambda () :recursive))
                (djos-system::holding-mutex? mutex))
        (djos-system::release-mutex mutex)
        (format t "~&FREE ~S~%" (djos-system::call-with-mutex mutex (lambda () :ran))))))
  "Guest forms for HANGS: each brings about on purpose an interleaving that left a thread waiting for ever.")

(test hangs
  "D209: a signal or a kill for a program's thread that is over does not reach the thread that got its block; a
Win32 completion port's waiter keeps the packet its wait saw, and hears of a closed port only when it is closed; a
worker thrown out of GET-COMPLETION leaves its packet to another; a wake word that cannot be made leaves no lock
held; an interrupt or an error's handler never runs with a device's mutex held; waiting for one's own mutex is an
error."
  (let ((output (boot-split *hang-forms* :qemu-arguments '("-smp" "2"))))
    (dolist (line '("REUSED-BLOCK T" "STALE-TASK 0 0 0" "LIVE-TASK 1 1"
                    "RIVAL (:DONE ((1 2 0 3)))" "NONE (:TIMEOUT NIL)" "SHUT (:CLOSED NIL)"
                    "THROWN :FIRST :SECOND 0 1" "TAIL :THIRD"
                    "POOR :REFUSED :REFUSED 0" "LOCKS NIL NIL" "AFTER :AFTER"
                    "INTERRUPTED (:RELEASED :FREE)" "HANDLER (\"device gone\" NIL)"
                    "AGAIN \"This thread already holds the mutex \\\"mine\\\": waiting for it would never end.\""
                    "NESTED \"This thread already holds the mutex \\\"mine\\\": waiting for it would never end.\""
                    "TRY NIL :RECURSIVE T" "FREE :RAN"))
      (has output line))))

(defparameter *answer-forms*
  '((in-package "DJOS-CL-USER")
    ;; epoll: pipes and terminals say what POLL says, an edge-triggered entry hears of all that arrives
    (let* ((process (djos-system::make-process 0 "/epoll" nil nil nil))
           (pipe (djos-system::make-pipe)) (terminal (djos-system::make-tty))
           (epoll (djos-system::make-file-descriptor :kind :epoll))
           (event (djos-system::make-file-descriptor :kind :eventfd))
           (in (djos-system::fd-install process (djos-system::make-file-descriptor :kind :pipe-read :pipe pipe)))
           (out (djos-system::fd-install process (djos-system::make-file-descriptor :kind :pipe-write :pipe pipe)))
           (keys (djos-system::fd-install process (djos-system::make-file-descriptor :kind :console :direction :input
                                                                                     :terminal terminal)))
           (counter (djos-system::fd-install process event))
           (edge (ash 1 31)) (byte (make-array 1 :element-type '(unsigned-byte 8) :initial-element 97))
           (one (make-array 8 :element-type '(unsigned-byte 8) :initial-contents '(1 0 0 0 0 0 0 0))))
      (flet ((watch (&rest entries)     ; (descriptor events) each, the descriptor's place as its data
               (setf (djos-system::file-descriptor/interest epoll)
                     (mapcar (lambda (entry) (list (first entry) (second entry) (first entry) 0)) entries)))
             (look () (mapcar #'first (djos-system::epoll-ready process epoll))))
        (watch (list in 1) (list out 4))
        (format t "~&EPOLL-PIPE ~S" (look))
        (djos-system::pipe-put pipe byte 0)
        (format t " ~S~%" (look))
        (setf (djos-system::tty/lflag terminal) 0) ; raw, no echo
        (watch (list keys 1))
        (format t "~&EPOLL-KEYS ~S" (look))
        (djos-system::tty-input terminal 97)
        (format t " ~S~%" (look))
        (watch (list in (+ edge 1)))
        (format t "~&EDGE-PIPE ~S ~S" (look) (look))
        (djos-system::pipe-take pipe 1)
        (djos-system::pipe-put pipe byte 0)
        (format t " ~S~%" (look))
        (watch (list counter (+ edge 1)))
        (djos-system::eventfd-write process event one)
        (format t "~&EDGE-EVENT ~S ~S" (look) (look))
        (setf (djos-system::file-descriptor/count event) 0) ; as a read takes it
        (djos-system::eventfd-write process event one)
        (format t " ~S~%" (look))))
    ;; DbgPrint's precision, and a * for it or the width
    (let ((frame (djos-system::%dma-allocate 4096)))
      (flet ((message (&rest arguments) ; the format and its arguments: integers, strings, (:wide string)
               (let ((free (+ frame 1024)) (k -1))
                 (dolist (argument arguments)
                   (incf k)
                   (djos-system::%word-set
                    (if (< k 4) (+ frame 8 (* 8 k)) (+ frame 672 (* 8 (- k 4))))
                    (if (integerp argument)
                        argument
                        (let ((unit (if (consp argument) 2 1))
                              (string (if (consp argument) (second argument) argument))
                              (address free))
                          (dotimes (i (* unit (1+ (length string)))) (djos-system::%mem-set8 (+ address i) 0))
                          (dotimes (i (length string))
                            (djos-system::%mem-set8 (+ address (* unit i)) (char-code (char string i))))
                          (incf free (* 2 (+ 2 (length string))))
                          address))))
                 (format t "~&PRINT ~A~%" (djos-system::nt-format frame 0)))))
        (message "1 %.3s|%d" "abcdef" 7)
        (message "2 %.*s|%d" 2 "abcdef" 7)
        (message "3 %-6.2s|%.*s|" "abcdef" -1 "abc")
        (message "4 %*d|%05d|%5d|" -5 42 -42 7)
        (message "5 %08.3d|%.4x|%.0d|" -5 #xBE 0)
        (message "6 %.2S|%.9ws|" '(:wide "xyz") '(:wide "uvw"))))
    ;; a program that is killed while it waits for another's window thread
    (let* ((program (djos-system::make-process 0 "/asker" nil nil nil))
           (other (djos-system::make-process 0 "/other" nil nil nil))
           (gui (djos-system::make-w-gui (make-hash-table) nil other))
           (w (djos-system::make-win32 "/" "/" '() '()))
           (answer (list :waiting)))
      (setf (djos-system::win32/gui w) (djos-system::make-w-gui (make-hash-table) nil program))
      (let ((asker (djos-system::make-thread
                    (lambda ()
                      (let ((djos-system::*w* w) (djos-system::*w-process* program))
                        (declare (special djos-system::*w* djos-system::*w-process*))
                        (setf (car answer) (djos-system::w-ask gui (lambda () 5))))))))
        (wait-until (lambda () (djos-system::w-gui/requests gui)))
        (setf (djos-system::process/signal program) 9)
        (wait-until (lambda () (not (eq (car answer) :waiting))))
        (format t "~&KILLED-ASKER ~S~%" (car answer))
        (setf (djos-system::process/signal other) 9)
        (djos-system::join-thread asker)))
    ;; IStream::Seek backwards, the offset signed or not
    (let ((stream (djos-system::make-w-stream (djos-system::make-w-stream-store nil 20 0 nil)))
          (stream-of #'djos-system::w-stream-of))
      (setf (symbol-function 'djos-system::w-stream-of) (lambda (this) (declare (ignore this)) stream)
            (djos-system::w-stream/position stream) 10)
      (unwind-protect
           (flet ((seek (move)
                    (let ((djos-system::*w-frame* nil) (djos-system::*w-args* (list 0 move 1 0)))
                      (declare (special djos-system::*w-frame* djos-system::*w-args*))
                      (list (djos-system::w-stream-seek) (djos-system::w-stream/position stream)))))
             (format t "~&SEEK ~S ~S ~S~%" (seek -4) (seek (- (ash 1 64) 4)) (seek 3)))
        (setf (symbol-function 'djos-system::w-stream-of) stream-of)))
    ;; a CFFI library's process has no devices: stat says so, as open does
    (let* ((space (djos-system::address-space-create))
           (process (djos-system::make-process space "/library" nil nil nil)))
      (djos-system::%user-map space #x400000)
      (djos-system::user-write space #x400000 (map '(vector (unsigned-byte 8)) #'char-code (format nil "/dev/null~C" (code-char 0))))
      (flet ((found? () (and (djos-system::process-stat-at process djos-system::+at-fdcwd+ #x400000) t)))
        (let ((program (found?)))
          (setf (djos-system::process/library-rpc process) (djos-system::make-linux-rpc))
          (format t "~&STAT-NULL ~S ~S~%" program (found?)))))
    ;; the store's disk fails: the machine still unmounts and powers off
    (progn
      (setf (symbol-function 'djos-system::sync-store!) (lambda (&key evict) (declare (ignore evict)) (error "the disk is gone"))
            (symbol-function 'djos-system::unmount) (lambda (&optional point) (declare (ignore point)) (format t "~&UNMOUNTING~%")))
      (djos-system::hv-util-power-off :shutdown)))
  "Guest forms for ANSWERS: calls of system functions whose answers were wrong, the last one ending the guest.")

(test answers
  "What foreign programs and the host are told: epoll reports pipes and terminals as poll does, and edge-triggered
entries hear of data that replaced as much; DbgPrint's precision and * work; a killed program's wait for another's
window thread ends; IStream::Seek goes backwards; stat in a CFFI library's process finds no device open would refuse;
a store that cannot be written does not keep a Hyper-V shutdown from unmounting and powering off."
  (multiple-value-bind (output code) (boot-split *answer-forms*)
    (dolist (line '("EPOLL-PIPE (4) (1 4)" "EPOLL-KEYS NIL (1)" "EDGE-PIPE (1) NIL (1)" "EDGE-EVENT (1) NIL (1)"
                    "PRINT 1 abc|7" "PRINT 2 ab|7" "PRINT 3 ab    |abc|" "PRINT 4 42   |-0042|    7|"
                    "PRINT 5     -005|00be||" "PRINT 6 xy|uvw|"
                    "KILLED-ASKER 0" "SEEK (0 6) (0 2) (0 5)" "STAT-NULL T NIL"
                    "DJOS: store: the disk is gone" "UNMOUNTING"))
      (has output line))
    (is (eql code 0) "the guest did not power off:~%~A" (text-tail output))))

(defparameter *driver-failure-forms*
  '((in-package "DJOS-CL-USER")
    (defun df-general-protection () (djos-system::%mem-ref8 #x800000000000))   ; not canonical: #GP
    (defun df-page-fault () (djos-system::%mem-ref8 #x7FF000000000))           ; not mapped: #PF
    ;; an exception in a thread other than thread 0 ends that thread only
    (format t "~&EXCEPTIONS ~S~%"
            (list (djos-system::join-thread (djos-system::make-thread #'df-general-protection) :default :died)
                  (djos-system::join-thread (djos-system::make-thread #'df-page-fault) :default :died)
                  (djos-system::join-thread (djos-system::make-thread (lambda () (+ 1 2))) :default :died)))
    ;; a mutex whose owner died is taken over
    (let* ((mutex (djos-system::make-mutex :name "device"))
           (crasher (djos-system::make-thread (lambda () (djos-system::grab-mutex mutex) (df-general-protection)))))
      (djos-system::join-thread crasher :default nil)
      (format t "~&ABANDONED ~S ~D ~S~%" (djos-system::grab-mutex mutex) (djos-system::mutex/abandoned mutex)
              (djos-system::holding-mutex? mutex))
      (djos-system::release-mutex mutex)
      (format t "~&REUSED ~S ~D~%"
              (djos-system::join-thread (djos-system::make-thread
                                         (lambda () (djos-system::call-with-mutex mutex (lambda () :ok)))))
              (djos-system::mutex/abandoned mutex)))
    ;; a completion port's I/O thread crashes: its request fails, the next ones run on a new thread
    (let* ((port (djos-system::make-completion-port :name "disk"))
           (before (djos-system::issue-io port :before (lambda () 1)))
           (crash (djos-system::issue-io port :crash #'df-page-fault))
           (after (djos-system::issue-io port :after (lambda () 2)))
           (packets (map-into (make-list 3) (lambda () (djos-system::get-completion port :timeout 10)))))
      (format t "~&PORT ~S ~S ~S ~S~%"
              (mapcar (lambda (p) (and p (djos-system::completion/key p))) packets)
              (mapcar #'djos-system::io-status/state (list before crash after))
              (typep (first (djos-system::io-status/values crash)) 'djos-system::driver-failure)
              (djos-system::io-status/values after))
      (let ((s (djos-system::issue-io port :again (lambda () 3))))
        (djos-system::get-completion port :timeout 10)
        (format t "~&AGAIN ~S ~S~%" (djos-system::io-status/state s) (djos-system::io-status/values s)))
      (djos-system::close-completion-port port))
    ;; the machine goes on: threads and collections still work
    (format t "~&STILL ~S~%"
            (mapcar #'djos-system::join-thread
                    (mapcar (lambda (i)
                              (djos-system::make-thread
                               (lambda () (length (map-into (make-list (* 20000 (1+ i))) (lambda () (list i)))))))
                            '(0 1 2)))))
  "Guest forms for DRIVER-FAILURES.  Trigger processor faults in workers and report their
termination, mutex recovery and the ability of other threads to allocate afterward.")

(test driver-failures
  "Driver failures are contained in software (D79), on two CPUs: a general-protection fault and a
page fault in threads other than thread 0 end those threads only; a mutex whose owner died is taken
over; a completion port whose I/O thread crashes fails the request it was running with a
DRIVER-FAILURE, keeps the order of the packets and runs the later requests on a new thread; threads
and collections go on."
  (let ((output (boot-split *driver-failure-forms* :timeout 300 :qemu-arguments '("-smp" "2"))))
    (has output "DJOS: a thread took exception 13 at RIP ")
    (has output "DJOS: a thread took exception 14 at RIP ")
    (has output "EXCEPTIONS (:DIED :DIED 3)")
    (has output "ABANDONED T 1 T")
    (has output "REUSED :OK 1")
    (has output "PORT (:BEFORE :CRASH :AFTER) (:SUCCESS :ERROR :SUCCESS) T (2)")
    (has output "AGAIN :SUCCESS (3)")
    (has output "STILL (20000 40000 60000)")
    (has output "DJOS: compiled code returned")
    (is (not (search "PANIC" output)) "a panic:~%~A" output)))
