;;; -*- mode: lisp; -*-
;;;; Threads (D45 steps 4-5; THREADS.md 11; OS.md 6-7): Lisp threads on the kernel's preemptive
;;;; scheduler, on every CPU.  The names follow SBCL's SB-THREAD.  A thread's Lisp object is a
;;;; THREAD structure; its block (THREADS.md 2) holds the object in LISP_THREAD, so the collector
;;;; keeps it while the thread runs.  Thread 0 gets its object the first time CURRENT-THREAD asks.

(in-package "DJOS-SYSTEM")

(defvar *boot-token* (list nil)
  "An object made anew by every boot, an image's too (BEGIN-BOOT-THREADS).  Thread ids and blocks start again
with each boot, so only this tells a thread of the boot that saved an image from one of this boot (D205).")

(defstruct (thread (:conc-name thread/)
                   (:predicate thread?) (:constructor build-thread (name function)) (:copier nil))
  "Lisp execution state, including the entry function and completion information used by JOIN-THREAD."
  (name nil)
  (function nil :read-only t)
  (foreign-call nil)                    ; only a dedicated ring-3 CFFI worker
  (results nil)                         ; the function's values, once it returns
  (finished nil)                        ; true once the function returned or failed
  (failure nil)                         ; the error that ended it, if one did
  (stepper nil)                         ; the STEPPER the debugger's :STEP started in it (D196)
  (block 0)                             ; the kernel's thread block (a fixnum address)
  (id -1)                               ; its thread id there
  (boot *boot-token*))                  ; the boot it runs in: it did not survive into another

(defun thread-gone? (thread)
  "Test whether THREAD's kernel block is dead or has been reused, regardless of how THREAD ended, or
THREAD ran in the boot that saved this image."
  (let ((block (thread/block thread)))
    (or (not (eq (thread/boot thread) *boot-token*))
        (and (/= block 0)
             (or (/= (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id))) (thread/id thread))
                 (= (%mem-ref32 (+ block #.(djos-constants:thread-offset :state))) 5))))))

(defun begin-boot-threads ()
  "Called first when an image starts: every thread the image holds is over, and its mutexes can be taken over
(GRAB-MUTEX), except the running one's, if it has a THREAD already."
  (setq *boot-token* (list nil))
  (let ((running (current-thread-object)))
    (when (thread? running) (setf (thread/boot running) *boot-token*))))

(defun thread-done? (thread)
  "Test whether THREAD finished, recording a failure if the kernel ended it unexpectedly."
  ;; A thread sets FINISHED before the kernel ends it, so a block found gone is a trap only if
  ;; FINISHED is still false afterwards: on another CPU the thread may finish between the reads.
  (or (thread/finished thread)
      (when (thread-gone? thread)
        (unless (thread/finished thread)
          (setf (thread/failure thread) (if (eq (thread/boot thread) *boot-token*)
                                            "the kernel ended it (a trap)"
                                            "it ran before the image was saved")
                (thread/finished thread) t))
        t)))

(defmethod print-object ((thread thread) stream)
  "Show the thread name and whether execution has finished."
  (print-unreadable-object (thread stream :type t :identity t)
    (format stream "~S ~A" (thread/name thread) (if (thread/finished thread) "finished" "alive"))))

(defun current-thread ()
  "The running thread's THREAD object."
  (let ((object (current-thread-object)))
    (if (thread? object)
        object
        (let ((main (build-thread "main thread" nil))
              (block (current-thread-block)))
          (setf (thread/block main) block
                (thread/id main) (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id))))
          (%set-current-thread-object main)
          main))))

(defvar *current-thread* (current-thread)
  "The initial thread globally, dynamically bound by each Lisp worker.")
(defvar *main-thread* *current-thread*
  "The thread the system started with.")
(defvar *amb-failure* nil
  "The current search's next alternative, or NIL when exhausted.")

(defun initialize-main-thread ()
  "Replace the saved thread object after an image restore."
  (setq *current-thread* (current-thread) *main-thread* *current-thread*
        *amb-failure* nil))
(push 'initialize-main-thread *init-hooks*)

(defun run-thread (thread arguments)
  "The body of every thread but thread 0: calls its function and records how that ended.  The kernel
ends the thread when this returns."
  (handler-case
      (let ((*current-thread* thread) (*amb-failure* nil))
        (setf (thread/results thread)
              (catch '%thread-destroyed
                (call-with-interrupts
                 (lambda () (multiple-value-list (apply (thread/function thread) arguments)))))))
    ;; a serious condition, not only an error: CONTROL-STACK-EXHAUSTED is a STORAGE-CONDITION (D115)
    (serious-condition (condition)
      (setf (thread/failure thread) condition)
      (ignore-errors
       (format *error-output* "~&;; thread ~S failed: ~A~%" (thread/name thread) condition))))
  (setf (thread/finished thread) t)
  nil)

(defun make-thread (function &key name arguments)
  "A new thread that applies FUNCTION to ARGUMENTS (a list, or one argument); it starts at once."
  (let* ((thread (build-thread name function))
         (arguments (if (listp arguments) arguments (list arguments)))
         (block (%with-kernel-lock
                  (let ((block (create-thread-block (lambda () (run-thread thread arguments)) thread)))
                    (unless (zerop block)
                      (setf (thread/block thread) block
                            (thread/id thread) (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id)))))
                    block))))
    (when (eql block 0)
      (error "Cannot make another thread: ~:[the kernel has no scheduler~;no room left for its stack~]"
             (thread-create-possible?)))
    thread))

(defun thread-create-possible? ()
  "Return true if the kernel scheduler is active, regardless of available stack space."
  ;; whether the kernel runs a scheduler at all (its running thread is in the interrupt state block)
  (/= (interrupt-field #.(djos-constants:interrupt-offset :scheduler)) 0))

(defun thread-yield ()
  "Lets the other runnable threads run before this one goes on."
  (%thread-yield))

(defun thread-alive? (thread)
  "Return true until THREAD finishes or the kernel ends it."
  (not (thread-done? thread)))

;;; Interrupts (D135).  INTERRUPT-THREAD queues a function for the target and posts the target's
;;; block field INTERRUPT-PENDING, then kicks its CPU with an IPI.  The kernel (kernel-interrupts.lisp,
;;; INTERRUPT-DELIVERY) diverts the target, at a timer tick or the IPI, only where it would also
;;; preempt it (outside kernel text, not pseudo-atomic, CR8 < 2, ring 0, no driver code), and only
;;; while the block's INTERRUPT-MASK is 0.  The diversion raises the mask and calls %RUN-INTERRUPTS
;;; (static root :interrupt) on the target's own stack; the stub or the unwinder restores the mask.
;;; Code that must not be abandoned
;;; halfway (mutex and table internals) runs under WITHOUT-INTERRUPTS.

(defun call-without-interrupts (function)
  "Call FUNCTION with interrupts for this thread held back until it returns or leaves."
  (%interrupt-mask-up)
  (unwind-protect (funcall function)
    (%interrupt-mask-down)))

(defmacro without-interrupts (&body body)
  "Run BODY with interrupts for this thread held back."
  `(call-without-interrupts (lambda () ,@body)))

(defun call-with-interrupts (function)
  "Call FUNCTION with the interrupt mask cleared (also inside WITHOUT-INTERRUPTS), then restore it."
  (let ((mask (%interrupt-mask)))
    (unwind-protect (progn (%interrupt-mask-set 0) (funcall function))
      ;; CLC removes one level of cleanup inhibition on normal fall-through.
      (%interrupt-mask-set (1+ mask)))))

(defmacro with-interrupts (&body body)
  "Run BODY with interrupts enabled, even inside WITHOUT-INTERRUPTS."
  `(call-with-interrupts (lambda () ,@body)))

;;; A protection entry's unused catch tag identifies one dynamic extent. Give
;;; ordinary UNWIND-PROTECTs an identity lazily, only when capturing across them.
(defun %mark-wind (entry before)
  "Attach a fresh identity and entry thunk to the live protection record ENTRY."
  (let ((marker (list before)))
    (%lap ((:rax entry :raw) (:rcx marker)) nil (mov (@ (+ :rax #.(djos-constants:unwind-offset :tag))) :rcx))
    marker))

(defun %protect-with-entry (before)
  "Register BEFORE for re-entry into the innermost active UNWIND-PROTECT.
Call once, at the start of its protected form, before invoking user code."
  (%mark-wind (%word (+ (%thread-block-address) #.(djos-constants:thread-offset :catch-block)))
              before))

(defun dynamic-wind (before body after)
  "Run BEFORE on entry and AFTER on exit, including continuation transfers.
Return all values of BODY. Neither hook is inside its own protected extent."
  (funcall before)
  (unwind-protect (progn (%protect-with-entry before) (funcall body))
    (funcall after)))

(defun %protection-chain (head capture)
  "Walk this thread's live exit chain at HEAD, collecting protection entries
as (address . identity) pairs outermost first. A reused address
alone does not identify an extent, even when its cleanup code is identical."
  (let next ((at head) (out nil))
    (cond ((zerop at) out)
          ((= (%mem-ref32 (+ at #.(djos-constants:unwind-offset :kind))) #.(djos-constants:unwind-kind :protect))
           (let ((id (%stack-object (+ at #.(djos-constants:unwind-offset :tag)))))
             (next (%word at) (cons (cons at (if (and capture (eql id 0))
                                                 (%mark-wind at nil) id)) out))))
          (t (next (%word at) out)))))

(defun wind-transition (source destination)
  "Return the innermost common protection address and the new winds,
innermost first. Ordinary cleanups have an identity but no entry hook."
  (let split ((from source) (to destination) (common 0))
    (if (and from to (eq (cdar from) (cdar to)) (= (caar from) (caar to)))
        (split (cdr from) (cdr to) (caar to))
        (values common (reverse (remove-if-not #'cadr to))))))

(defun %swap-wind-binding (at)
  "Exchange a live binding record's saved value with its TLS cell. The
caller masks interrupts and crosses bindings in stack order, then in reverse."
  (%lap ((:rax at :raw) (:rdx (%thread-block-address) :raw)) nil
    (mov :rcx (@ (+ :rax 8)))
    (mov :rcx (@ (+ :rcx #.(- djos-constants:+other-lowtag+))))
    (shr :rcx 32)
    (mov :r8 (@ (+ :rdx :rcx)))
    (mov :r9 (@ :rax))
    (mov (@ :rax) :r8)
    (mov (@ (+ :rdx :rcx)) :r9)))

(defun %enter-winds (winds)
  "On the restored, masked stack, expose each BEFORE's outer dynamic
environment. A throw from BEFORE must not run the unopened extent's AFTER."
  (when winds
    (let* ((at (caar winds)) (before (cadar winds))
           (block (%thread-block-address))
           (bp (+ block #.(djos-constants:thread-offset :binding-sp)))
           (ep (+ block #.(djos-constants:thread-offset :catch-block)))
           (bindings (%word bp)) (exits (%word ep)) (outer (%word (+ at #.(djos-constants:unwind-offset :bindings)))))
      (let suspend ((p bindings) (pending nil))
        (if (= p outer)
            (progn
              (%word-set bp outer)
              (%word-set ep (%word at))
              (%enter-winds (cdr winds))
              (%interrupt-mask-set (%mem-ref32 (+ at #.(djos-constants:unwind-offset :mask))))
              (funcall before)
              (%interrupt-mask-up)
              (dolist (record pending) (%swap-wind-binding record))
              (%word-set bp bindings)
              (%word-set ep exits))
            (progn
              (%swap-wind-binding p)
              (suspend (%word (+ p 16)) (cons p pending))))))))

(defun continuation-stack-available? (block)
  "Do not copy native driver stacks, ring-3 state or a CPU's kernel-lock ownership."
  (and (zerop (%word (+ block #.(djos-constants:thread-offset :foreign-sp))))
       (zerop (%word (+ block #.(djos-constants:thread-offset :cr3))))
       (zerop
        (%lap ((:rcx block :raw) (:rdx (interrupt-state-address) :raw)) (:rax :raw)
          (xor :eax :eax)
          (mov :rdx (@ (+ :rdx #.(djos-constants:interrupt-offset :kernel-lock))))
          (test :rdx :rdx) (je :available)
          (cmp :rdx (@ (+ :rcx #.(djos-constants:thread-offset :cpu))))
          (jne :available)
          (mov :eax 1)
          (:label :available)))))

(defun continuation-site (receiver)
  "Return a thunk for CALL/CC to invoke. Reinstalling this frame returns
a different thunk to the same caller. The original snapshot is never mutated."
  (unless (continuation-stack-available? (%thread-block-address))
    (error "Cannot capture a continuation across a kernel or foreign boundary."))
  (let* ((owner (current-thread)) (block (%thread-block-address))
         (base (%frame-pointer)) (high (control-stack-high))
         (bindings (%word (+ block #.(djos-constants:thread-offset :binding-sp))))
         (exits (%word (+ block #.(djos-constants:thread-offset :catch-block))))
         (winds (%protection-chain exits t)) (mask (%interrupt-mask))
         (words (make-array (+ #.djos-constants:+tls-slots+ (ash (- high base) -3)))))
    (%copy-continuation words base high)
    (lambda ()
      (funcall receiver
               (lambda (&rest results)
                 (unless (and (eq owner (current-thread)) (= high (control-stack-high)))
                   (error "A continuation belongs to its capturing thread."))
                 (unless (continuation-stack-available? block)
                   (error "Cannot invoke a continuation across a kernel or foreign boundary."))
                 (multiple-value-bind (common enter)
                     (wind-transition
                      (%protection-chain (%word (+ block #.(djos-constants:thread-offset :catch-block))) nil)
                      winds)
                   (%invoke-continuation
                    (vector words high bindings exits
                            (lambda ()
                              (%enter-winds enter)
                              (%interrupt-mask-set mask)
                              (values-list results)))
                    common)))))))

(defun call-with-current-continuation (receiver)
  "Pass RECEIVER a multi-shot continuation. Calling it on this thread
returns its arguments as the values of this call, restoring dynamic bindings."
  (funcall (continuation-site receiver)))

(defun call/cc (receiver)
  "Short name for CALL-WITH-CURRENT-CONTINUATION."
  (call-with-current-continuation receiver))

(define-condition amb-exhausted (error) ()
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (write-string "No more AMB choices." stream)))
  (:documentation "Signaled when every choice of an AMB has failed."))

(defmacro with-amb (&body body)
  "Search BODY independently, discarding untried choices on exit."
  `(let ((*amb-failure* nil)) ,@body))

(defun amb (&rest choices)
  "Choose a value left to right. With no arguments resume the most recent
untried alternative, or signal AMB-EXHAUSTED. Use WITH-AMB to bound a search."
  (cond ((endp choices)
         (if *amb-failure* (funcall *amb-failure*) (error 'amb-exhausted)))
        ((endp (cdr choices)) (car choices))
        (t
         (let ((previous *amb-failure*))
           ;; Pass the remaining choices through the continuation, not a
           ;; stack cursor that would revert on each invocation.
           (multiple-value-bind (resume remaining)
               (call/cc (lambda (k) (values k choices)))
             (setq *amb-failure*
                   (if (cdr remaining)
                       (lambda () (funcall resume resume (cdr remaining)))
                       previous))
             (car remaining))))))

(defun %interrupt-queue (block)
  "Read the live block's tagged FIFO root with the kernel lock held."
  (%lap ((:rax block :raw)) (:rax)
        (mov :rax (@ (+ :rax #.(djos-constants:thread-offset :interrupt-queue))))))

(defun %set-interrupt-queue (block queue)
  "Publish the live block's tagged FIFO and its pending flag under the kernel lock."
  (%lap ((:rax block :raw) (:rcx queue)) nil
        (mov (@ (+ :rax #.(djos-constants:thread-offset :interrupt-queue))) :rcx))
  (%mem-set-word (+ block #.(djos-constants:thread-offset :interrupt-pending)) (if queue 1 0)))

(defun %run-interrupts ()
  "Called only by the interrupt stub with delivery masked. Re-arm before calling out so that
a non-local exit cannot strand the rest of the queue."
  (let ((block (current-thread-block)) (*interrupted-frame* (%word (%frame-pointer))))
    (let dispatch ()
      (let ((function
              (%with-kernel-lock
                (let ((queue (%interrupt-queue block)))
                  (%set-interrupt-queue block (cdr queue))
                  (car queue)))))
        (when function
          (funcall function)
          (dispatch))))))

(defun interrupt-install ()
  "Put %RUN-INTERRUPTS where the kernel's delivery code finds it."
  (%static-set #.(djos-constants:static-root :interrupt) #'%run-interrupts))
(interrupt-install)
(push 'interrupt-install *init-hooks*)

(defun interrupt-thread (thread function)
  "Run FUNCTION (no arguments) in THREAD asynchronously, as soon as the thread is outside code that
masks interrupts. Return NIL for a finished or foreign thread. Self-delivery also respects the mask."
  (declare (type thread thread) (type function function))
  (let ((entry (list function)))
    ;; The same lock serializes dequeue and block recycling. Never wait for
    ;; another lock while posting to ourselves in a nested kernel section.
    (%with-kernel-lock
      (let ((block (thread/block thread)))
        (unless (or (zerop block) (thread-done? thread)
                    (not (zerop (%mem-ref-word (+ block #.(djos-constants:thread-offset :cr3))))))
          (%set-interrupt-queue block (nconc (%interrupt-queue block) entry))
          (%interrupt-kick block)
          t)))))

(defvar *console-monitor* nil "The listener's sole hardware input poller.")
(defvar *uart-buffer* nil "Bounded COM1 typeahead for the listener and foreground terminal.")
(defvar *uart-head* 0 "Next buffered byte to read.")
(defvar *uart-tail* 0 "Next free position in the COM1 buffer.")

(defun console-uart-byte ()
  "Take one buffered byte, or -1 when no serial input is waiting."
  (%with-kernel-lock
    (if (= *uart-head* *uart-tail*) -1
        (prog1 (aref *uart-buffer* *uart-head*)
          (setq *uart-head* (mod (1+ *uart-head*) (length *uart-buffer*)))))))

(defun call-with-keyboard (thunk)
  "Give a Lisp console reader the listener's keyboard until its read unwinds."
  (let ((owner *keyboard-owner*))
    (if (or (null owner) (eq owner (current-thread)))
        (funcall thunk)
        (unwind-protect
             (progn (setq *keyboard-owner* (current-thread)) (funcall thunk))
          (setq *keyboard-owner* owner)))))

(defun keyboard-interrupt ()
  "Leave VINTR to the tty. Otherwise queue BREAK for safe delivery in the keyboard owner."
  (let ((owner *keyboard-owner*))
    (when (and owner (not (console-held?)))
      (interrupt-thread
       owner (lambda ()
               (when (and (eq owner *keyboard-owner*) (not (console-held?)))
                 (when *debugger-reading*         ; only the line typed at the debugger's prompt is dropped
                   (setq *console-line* nil)
                   (funcall *debugger-reading*))
                 ;; no handler of the interrupted computation's is meant for an error typed at the prompt
                 (let ((*handler-clusters* nil)
                       (*debugger-interactive* t) (*listener-reading* nil) (*console-line* nil)
                       (*standard-input* *console*) (*standard-output* *console*))
                   (break "Keyboard interrupt (Ctrl-C)"))))))))

(defun buffer-console-input ()
  "Drain one UART burst. Only the monitor writes TAIL; publish it after the byte.
Keep checking for Ctrl-C even when ordinary typeahead has filled the ring."
  (let drain ((remaining 256))
    (when (plusp remaining)
      (let ((byte (uart-poll)))
        (when (>= byte 0)
          (unless (and (= byte 3) (keyboard-interrupt))
            (let ((next (mod (1+ *uart-tail*) (length *uart-buffer*))))
              (unless (= next *uart-head*)
                (setf (aref *uart-buffer* *uart-tail*) byte)
                (setq *uart-tail* next))))
          (drain (1- remaining)))))))

(defun monitor-console-input ()
  "Poll even when Lisp is computing. Preserve ordinary serial bytes and raw keyboard events."
  (let ((word (interrupt-counter-address *console-vector*)))
    (let poll ()
      (when *keyboard-owner*
        (arm-console-input)
        (let ((seen (%mem-ref32 word)))
          (buffer-console-input)
          (input-pump)
          (%wait-word word seen 10))
        (poll)))))

(defun start-console-monitor ()
  "Start one input poller for this boot, before resuming any saved listener frames."
  (when (thread-create-possible?)
    (setq *uart-buffer* (make-array 4096 :element-type '(unsigned-byte 8))
          *uart-head* 0 *uart-tail* 0 *keyboard-owner* (current-thread)
          *console-monitor* (make-thread #'monitor-console-input :name "console input"))))

(defun stop-console-monitor ()
  "Stop polling before the listener tears down devices."
  (setq *keyboard-owner* nil)
  (when *console-monitor* (join-thread *console-monitor*))
  (setq *console-monitor* nil *uart-buffer* nil))

(defun destroy-thread (thread)
  "Ends THREAD asynchronously: an interrupt throws out of its function, running its cleanup forms,
once it is outside WITHOUT-INTERRUPTS.  Returns true, or NIL when THREAD has finished."
  (and (thread/function thread)
       (interrupt-thread thread (lambda () (throw '%thread-destroyed nil)))))

(defun check-interrupts ()
  "Obsolete since interrupts are asynchronous; kept so callers still link.  Returns NIL."
  nil)

(defun wait-ticks (deadline)
  "Cap sleeps so an abandoned lock or missed notification is checked again."
  (if deadline
      (max 1 (min 10 (ceiling (* 1000 (- deadline (get-internal-real-time)))
                              internal-time-units-per-second)))
      10))

(defun await-thread (thread deadline)
  "Sleep on the stable state word. Recheck identity after sampling in case the block was reused."
  (let ((word (+ (thread/block thread) #.(djos-constants:thread-offset :state))))
    (let wait ()
      (cond ((thread-done? thread) t)
            ((and deadline (>= (get-internal-real-time) deadline)) nil)
            (t (let ((seen (%mem-ref32 word)))
                 (unless (thread-done? thread) (%wait-word word seen (wait-ticks deadline))))
               (wait))))))

(defun join-thread (thread &key (default nil default-p))
  "Waits for THREAD to finish and returns its function's values.  If an error ended it, returns
DEFAULT when one is given, else signals an error."
  (await-thread thread nil)
  (cond ((null (thread/failure thread)) (values-list (thread/results thread)))
        (default-p default)
        (t (error "Thread ~S failed: ~A" (thread/name thread) (thread/failure thread)))))

;;; Mutexes and condition variables (OS.md 7, built in Lisp).  XCHG makes taking a mutex one
;;; indivisible step on any number of CPUs.

(defstruct (mutex (:conc-name mutex/) (:predicate mutex?) (:constructor make-mutex (&key name)) (:copier nil))
  "Mutual exclusion lock recording its owner and tracking abandonment when the owner exits."
  (name nil)
  (word (list 0) :read-only t)                       ; car: 0 free, 1 held
  (owner nil)
  (wake-offset nil)
  (recovery (list 0) :read-only t)                   ; car: 1 while a thread takes the mutex over from a dead owner
  (abandoned 0))                        ; how many times a dead owner's hold was taken over

(defun %take-abandoned-mutex (mutex owner)
  "Try to take MUTEX from its dead OWNER, counting the takeover and returning T on success."
  ;; D79: OWNER, which holds MUTEX, has ended without releasing it (a trap ended its thread, or its
  ;; function returned holding it).  One thread at a time looks, under the RECOVERY word; whoever
  ;; still finds OWNER there takes the hold over.  The word stays 1 throughout, so nobody else can
  ;; have taken the mutex meanwhile.  What the mutex guarded may be half changed: the new owner
  ;; sees ABANDONED go up.
  (when (eql (%swap-car-fixnum (mutex/recovery mutex) 1) 0)
    (let ((taken (when (eq (mutex/owner mutex) owner)
                   (setf (mutex/owner mutex) (current-thread))
                   (incf (mutex/abandoned mutex))
                   t)))
      (%swap-car-fixnum (mutex/recovery mutex) 0)
      taken)))

(defstruct (waitqueue (:conc-name waitqueue/)
                      (:predicate waitqueue?) (:constructor make-waitqueue (&key name)) (:copier nil))
  "Condition wait set whose generation counter changes when a notification is issued."
  (name nil :read-only t)
  (generation 0)
  (wake-offset nil)
  (waiters nil))

(defvar *park-page* nil
  "One page of shared generation counters. Collisions cause only spurious wakeups.")

(defun parking-word (source)
  "Select a stable counter once per contended object. Only offsets survive image restore."
  (let ((offset (if (mutex? source) (mutex/wake-offset source) (waitqueue/wake-offset source))))
    (unless (and offset *park-page*)
      (%with-kernel-lock
        (unless *park-page* (setq *park-page* (%dma-allocate 4096)))
        (let ((slot (logand (ash (%address source) -2) 4092)))
          (setq offset (if (mutex? source)
                           (or (mutex/wake-offset source) (setf (mutex/wake-offset source) slot))
                           (or (waitqueue/wake-offset source) (setf (waitqueue/wake-offset source) slot)))))))
    (unless (zerop *park-page*) (+ *park-page* offset))))

(defun notify-parked (offset)
  "Change a shared counter atomically after publishing the new predicate."
  (when (and offset *park-page* (plusp *park-page*))
    (%lap ((:rcx (+ *park-page* offset) :raw)) nil
      (mov :eax 1)
      (lock (xadd (@ :rcx) :eax)))))

(defun park-on-mutex (mutex deadline)
  "Recheck ownership after sampling the counter; a release before sleep cannot be lost."
  (let ((word (and (mutex? mutex) (parking-word mutex))))
    (if word
        (let ((seen (%mem-ref32 word)))
          (when (eql (car (mutex/word mutex)) 1)
            (%wait-word word seen (wait-ticks deadline))))
        (thread-yield))))

(define-condition mutex-self-deadlock (error)
  ((mutex :initarg :mutex :reader mutex-self-deadlock-mutex))
  (:report (lambda (condition stream)
             (format stream "This thread already holds the mutex ~S: waiting for it would never end."
                     (mutex/name (mutex-self-deadlock-mutex condition)))))
  (:documentation "Signaled instead of waiting for a mutex the running thread holds itself (D209)."))

(defun check-self-deadlock (lock)
  "Signal an error if LOCK, which the running thread is about to wait for, is a mutex it holds itself."
  (when (and (mutex? lock) (holding-mutex? lock))
    (error 'mutex-self-deadlock :mutex lock)))

(defun grab-mutex (mutex &key (waitp t) deadline)
  "Takes MUTEX, parking while another thread holds it; with WAITP false, returns NIL
instead of waiting.  A mutex whose owner's thread has ended is taken over (MUTEX/ABANDONED counts
those).  Waiting for a mutex the thread holds already is an error."
  (do ((attempt 0 (1+ attempt))) (nil)
    (%interrupt-mask-up)
    (let ((taken (eql (%swap-car-fixnum (mutex/word mutex) 1) 0)))
      (when taken (setf (mutex/owner mutex) (current-thread)))
      (%interrupt-mask-down)
      (when taken (return t)))
    (let ((owner (mutex/owner mutex)))
      (when (and (thread? owner) (not (eq owner (current-thread))) (thread-done? owner)
                 (without-interrupts (%take-abandoned-mutex mutex owner)))
        (return t)))
    (when (or (not waitp) (and deadline (>= (get-internal-real-time) deadline))) (return nil))
    (check-self-deadlock mutex)
    (if (< attempt 2) (thread-yield) (park-on-mutex mutex deadline))))

(defun release-mutex (mutex)
  "Clear the owner of MUTEX and make it available to other threads.  Return NIL."
  (%interrupt-mask-up)
  (setf (mutex/owner mutex) nil)
  (%swap-car-fixnum (mutex/word mutex) 0)
  (when (mutex/wake-offset mutex) (notify-parked (mutex/wake-offset mutex)))
  (%interrupt-mask-down)
  nil)

(defun holding-mutex? (mutex)
  "Return true if the calling thread owns MUTEX."
  (eq (mutex/owner mutex) (current-thread)))

(defun call-with-lock-attempts (lock try-acquire release deadline thunk)
  "Try without blocking under the mask; wait outside it. Only reopen delivery after
the release cleanup is installed. DEADLINE is absolute internal time, or NIL.
Waiting for a mutex the thread holds already is an error."
  (let retry ((attempt 0))
    (%interrupt-mask-up)
    (if (funcall try-acquire lock)
        (unwind-protect (progn
                          (%protect-with-entry
                           (lambda ()
                             (let reacquire ()
                               (unless (funcall try-acquire lock)
                                 (thread-yield)
                                 (reacquire)))))
                          (%interrupt-mask-down)
                          (funcall thunk))
          (funcall release lock))
        (progn
          (%interrupt-mask-down)
          (unless (and deadline (>= (get-internal-real-time) deadline))
            (check-self-deadlock lock)
            (if (< attempt 2) (thread-yield) (park-on-mutex lock deadline))
            (retry (1+ attempt)))))))

(defun call-with-mutex (mutex function &optional deadline)
  "Call FUNCTION holding MUTEX, releasing it even on an asynchronous non-local exit."
  (call-with-lock-attempts mutex (lambda (m) (grab-mutex m :waitp nil))
                           #'release-mutex deadline function))

(defun call-with-masked-mutex (mutex thunk &optional deadline)
  "Defer async callbacks from acquisition through release, including any non-local exit."
  (without-interrupts (call-with-mutex mutex thunk deadline)))

(defun call-and-resignal (thunk)
  "Call THUNK, and signal a serious condition it does not handle again here, once it has been left.  A handler
runs on top of what signalled, so one established outside a lock would otherwise run with the lock held (D210)."
  (handler-case (funcall thunk)
    (serious-condition (condition) (error condition))))

(defun call-with-io-mutex (mutex thunk &optional deadline)
  "Call THUNK holding MUTEX, a device's, a volume's or a connection's, such that no handler or debugger ever runs
while it is held: interrupts (Ctrl-C) wait until it is released, and a serious condition is signalled again
outside it, as %CALL-WITH-KERNEL-LOCK does.  Else I/O in a handler or at the debugger's prompt would wait for the
thread's own mutex, and every other thread's for the user (D209)."
  (call-and-resignal (lambda () (call-with-masked-mutex mutex thunk deadline))))

(defun call-with-recursive-mutex (mutex thunk)
  "Call THUNK holding MUTEX, which the running thread may hold already."
  (if (holding-mutex? mutex) (funcall thunk) (call-with-mutex mutex thunk)))

(defun call-until-true (seconds thunk)
  "Call THUNK, letting other threads run in between, until it returns true, its value, or SECONDS (a rational) have passed,
NIL.  It is called at least once.  For a device's state that nothing announces."
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (let next ()
      (or (funcall thunk)
          (if (> (get-internal-real-time) deadline)
              nil
              (progn (thread-yield) (next)))))))

(setq *link-lock* (make-mutex :name "FASL linker"))
(setq *file-commit-lock* (make-mutex :name "File commits"))

(defvar *reported-failures* '()
  "What REPORT-FAILURE has told of since the machine booted: (site . type of condition) each.")
(defvar *report-lock* (make-mutex :name "failure reports") "Guards *REPORTED-FAILURES*.")

(defun report-failure (site condition)
  "Say on *ERROR-OUTPUT* that SITE, a string, went on after CONDITION, which nobody else will hear of: once in a boot
for each site and type of condition, since what fails once often fails at every call.  Never signals; returns NIL."
  (handler-case
      (let ((key (cons site (type-of condition))))
        (when (call-with-masked-mutex *report-lock*
                (lambda ()
                  (unless (member key *reported-failures* :test #'equal) (push key *reported-failures*) t)))
          (format *error-output* "~&;; ~A failed: ~A~%" site condition)
          (force-output *error-output*)))
    (serious-condition () nil))
  nil)

(defun await-notification (queue deadline ready?)
  "Sample before checking READY? so a concurrent notification prevents sleeping."
  (let ((word (parking-word queue)))
    (let wait ()
      (let ((seen (and word (%mem-ref32 word))))
        (cond ((funcall ready?) t)
              ((and deadline (>= (get-internal-real-time) deadline)) nil)
              (t (if word (%wait-word word seen (wait-ticks deadline)) (thread-yield))
                 (wait)))))))

(defun condition-wait (queue mutex &optional deadline)
  "Release MUTEX until notification or an absolute internal-time DEADLINE. Always retake it."
  (let ((generation (waitqueue/generation queue)))
    (unwind-protect
         (progn
           (release-mutex mutex)
           (await-notification queue deadline (lambda () (/= generation (waitqueue/generation queue)))))
      (unless (holding-mutex? mutex) (grab-mutex mutex)))))

(defun condition-notify (queue)
  "Advance QUEUE's generation so that all threads waiting on the old generation can proceed."
  (incf (waitqueue/generation queue))
  (notify-parked (waitqueue/wake-offset queue))
  nil)

(defun condition-broadcast (queue)
  "Notify every waiter on QUEUE; CONDITION-NOTIFY has the same effect here."
  (condition-notify queue))

(defstruct (future (:conc-name future/) (:predicate future?)
                   (:constructor build-future (thunk)) (:copier nil))
  "A single computation shared by all callers of TOUCH."
  (mutex (make-mutex :name "Future") :read-only t)
  (thunk nil)
  (outcome nil))

(defun future-ready? (future)
  "True once FUTURE has finished, including failure."
  (not (null (future/outcome future))))

(defun %resolve-future (future)
  "Run with FUTURE's mutex held. Never retry abandoned work or replace
an already published result when a continuation re-enters the computation."
  (or (future/outcome future)
      (let ((result '(:aborted)))
        (unwind-protect
             (when (zerop (mutex/abandoned (future/mutex future)))
               (setq result
                     (handler-case
                         (with-amb
                           (cons :values (multiple-value-list (funcall (future/thunk future)))))
                       (serious-condition (condition) (cons :error condition)))))
          (setf (future/thunk future) nil)
          (unless (future/outcome future)
            (setf (future/outcome future) result)))
        (future/outcome future))))

(defun future-outcome (future &optional skip-busy)
  "Compute once. Workers skip a queued job already claimed by a touching thread."
  (let ((mutex (future/mutex future)))
    (or (future/outcome future)
        (when (and (not skip-busy) (holding-mutex? mutex))
          (error "A future cannot touch itself."))
        (call-with-mutex mutex (lambda () (%resolve-future future)) (and skip-busy 0)))))

(defvar *future-lock* (make-mutex :name "Future dispatch")
  "Held while the workers' list and the queue of jobs change.")
(defvar *future-workers* nil
  "The threads that compute futures.")
(defvar *future-incoming* nil
  "The jobs queued since a worker last took the queue over, the newest first.")
(defvar *future-pending* nil
  "The jobs the next workers take, the oldest first.")

(defun next-future ()
  "Take the oldest job or retire atomically with respect to submissions."
  (call-with-masked-mutex
   *future-lock*
   (lambda ()
     (unless *future-pending*
       (setq *future-pending* (nreverse *future-incoming*) *future-incoming* nil))
     (or (pop *future-pending*)
         (progn
           (setq *future-workers* (delete (current-thread) *future-workers*))
           nil)))))

(defun run-futures ()
  "Drain queued work without holding the dispatch mutex during evaluation."
  (let next ()
    (let ((job (next-future)))
      (when job
        (future-outcome job t)
        (next)))))

(defun make-future (thunk &key (parallel t))
  "Schedule THUNK on a worker when possible. TOUCH can claim unstarted work
itself, including nested dependencies when all workers are busy."
  (let ((job (build-future thunk)))
    (when (and parallel (thread-create-possible?))
      (call-with-masked-mutex
       *future-lock*
       (lambda ()
         (setq *future-workers* (delete-if #'thread-done? *future-workers*))
         (when (< (length *future-workers*)
                  (max 2 (interrupt-field #.(djos-constants:interrupt-offset :cpus-online))))
           (let ((worker (ignore-errors (make-thread #'run-futures :name "Future worker"))))
             (when worker (push worker *future-workers*))))
         (when *future-workers* (push job *future-incoming*)))))
    job))

(defmacro future (&body body)
  "Schedule BODY for parallel evaluation, retaining all its values."
  `(make-future (lambda () ,@body)))

(defmacro delay (&body body)
  "Defer BODY until first touched, retaining all its values."
  `(make-future (lambda () ,@body) :parallel nil))

(defun touch (object)
  "Return OBJECT unchanged unless it is a future; then return its values or re-signal its failure."
  (if (future? object)
      (destructuring-bind (status . result) (future-outcome object)
        (case status
          (:values (values-list result))
          (:error (error result))
          (:aborted (error "Future computation abandoned."))))
      object))

(import '(thread current-thread make-thread join-thread thread-yield thread-alive? thread/name
          call-with-current-continuation call/cc dynamic-wind
          amb with-amb amb-exhausted
          future delay make-future future? future-ready? touch
          interrupt-thread destroy-thread check-interrupts without-interrupts with-interrupts
          mutex make-mutex mutex-self-deadlock grab-mutex release-mutex holding-mutex? call-with-mutex mutex/abandoned
          waitqueue make-waitqueue condition-wait condition-notify condition-broadcast)
        "COMMON-LISP-USER")
