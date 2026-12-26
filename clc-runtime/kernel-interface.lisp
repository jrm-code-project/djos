;;; -*- mode: lisp; -*-
;;; What Lisp shares with the kernel, for the files after this one (split from environment.lisp): the interrupt state
;;; block's fields, interrupt vectors and counters, the kernel lock (D96), and 64-bit words of memory.

(in-package "DJOS-SYSTEM")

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

(defun %interrupt-field-add (offset delta)
  "Adds DELTA to the 64-bit field at OFFSET of the kernel's interrupt state block.  Under the kernel
lock, which every writer of such a counter holds."
  (djos-system::%lap ((:rcx (+ (interrupt-state-address) offset) :raw) (:rax delta :raw))
      nil
    (mov :rdx (@ :rcx))
    (add :rdx :rax)
    (mov (@ :rcx) :rdx)))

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

(defun current-thread-block ()
  "The running thread's block (R13)."
  (djos-system::%lap () (:rax :raw) (mov :rax :r13)))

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
