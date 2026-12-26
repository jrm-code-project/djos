;;; -*- mode: lisp; -*-
;;;; win32-exceptions.lisp -- structured exceptions of Win32 programs (D151): the x64 unwinder over
;;;; UNWIND_INFO, the search for a handler, unwinding to it, __C_specific_handler, setjmp and longjmp.
;;;; Part of the Win32 runtime begun in win32.lisp.
;;;;
;;;; Everything runs on the thread's Lisp thread, in a call that came from the program (RaiseException,
;;;; RtlUnwindEx) or from a processor exception (%WIN32-EXCEPTION).  A thread's state is a CONTEXT, 1232 octets
;;;; laid out as Windows' own.  The program's handlers are called on its stack below the records they are
;;;; given (W-CALL-PROGRAM); a C++ catch block runs in such a call.  The program goes on elsewhere by
;;;; W-RESUME-AT, which leaves the calls whose place on the stack is gone.

(in-package "DJOS-SYSTEM")

;;; ---- contexts

(defconstant +w-context-bytes+ 1232 "The size of a CONTEXT.")
(defconstant +w-context-rsp+ #x98 "RSP in a CONTEXT; the 16 general registers are 8 bytes each from #x78.")
(defconstant +w-context-rip+ #xF8 "RIP in a CONTEXT.")
(defconstant +w-context-xmm+ #x1A0 "XMM0 in a CONTEXT; 16 registers of 16 bytes.")

(defun w-frame-context (frame block)
  "The CONTEXT of the program's thread whose registers are in the kernel's FRAME and the save area of BLOCK."
  (let ((c (make-array +w-context-bytes+ :element-type '(unsigned-byte 8) :initial-element 0))
        (image (- block #.djos-constants:+user-fxsave-bytes+)))
    (flet ((word (register) (ldb (byte 64 0) (%frame-word frame register))))
      (put-u32 c #x30 #x10000F)
      (for-each-in-range 0 #.djos-constants:+user-fxsave-bytes+
        (lambda (i)
          (put-u32 c (+ #x100 i) (%mem-ref32 (+ image i))))
        4)
      (put-u32 c #x34 (little-endian-u32 c #x118))      ; MXCSR
      (for-each-from #x38 2 '(#x33 #x2B #x2B #x53 #x2B #x2B) (lambda (at selector) (put-u16 c at selector)))
      (put-u32 c #x44 (ldb (byte 32 0) (word #.(djos-constants:frame-offset :rflags))))
      (for-each-from #x78 8 +w-context-registers+ (lambda (at register) (put-u64 c at (word register))))
      (put-u64 c +w-context-rip+ (word #.(djos-constants:frame-offset :rip)))
      c)))

(defun w-return! (context)
  "Take CONTEXT out of a function whose return address is on top of its stack."
  (let ((rsp (u64 context +w-context-rsp+)))
    (put-u64 context +w-context-rip+ (w-u64 rsp))
    (put-u64 context +w-context-rsp+ (+ rsp 8))
    context))

(defun w-caller-context ()
  "The CONTEXT in which the call being done returns."
  (destructuring-bind (rsp frame block) (first *w-invokes*)
    (declare (ignore rsp))
    (w-return! (w-frame-context frame block))))

(defun w-resume-at (context)
  "The program's thread goes on in CONTEXT: every call of the program's that is done below its stack pointer is
left, with the Lisp that waits in it."
  (let* ((rsp (u64 context +w-context-rsp+))
         (tag (or (find-if (lambda (invoke) (<= (first invoke) rsp)) *w-invokes* :from-end t) (first *w-invokes*))))
    (throw tag (list :resume context))))

(defun w-stop-program (code reason)
  "End the program with the exit code CODE, saying REASON; from its Lisp thread."
  (format (process/error-output *w-process*) "~&DJOS: ~A ended: ~A~%" (process/path *w-process*) reason)
  (w-close-all)
  (w-exit-with code)
  (throw '%w-stop nil))

;;; ---- the ring-3 code's own unwind data

(defconstant +w-ring3-function-count+ 4 "How many there are.")

(defun w-ring3-unwind-octets ()
  "The RUNTIME_FUNCTIONs of the ring-3 code (START, _initterm, qsort, CALLBACK-ENTRY), each followed later by its
UNWIND_INFO: the prologue's size, then for each push and stack allocation where it ends and its opcode."
  (let ((b (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
        (info (* 16 +w-ring3-function-count+))
        (starts (mapcar (lambda (name) (cdr (assoc name +w-ring3-entries+))) '(:start :initterm :qsort :callback-entry))))
    (mapc (lambda (k start end unwind)
            (destructuring-bind (prologue . codes) unwind
              (put-u32 b (* 12 k) start) (put-u32 b (+ (* 12 k) 4) end) (put-u32 b (+ (* 12 k) 8) (+ +w-ring3-functions+ info))
              (setf (aref b info) 1 (aref b (+ info 1)) prologue (aref b (+ info 2)) (length codes))
              (for-each-from (+ info 4) 2 codes
                (lambda (i code)
                  (destructuring-bind (at operation) code
                    (setf (aref b i) at (aref b (1+ i)) operation))))
              (incf info (+ 4 (* 4 (ceiling (length codes) 2))))))
          '(0 1 2 3)
          starts
          (append (rest starts) (list (length +w-ring3-code+)))
          '((4 (4 #x32))
            (6 (6 #x42) (2 #x60) (1 #x30))
            (15 (15 #x32) (11 #xF0) (9 #xE0) (7 #xD0) (5 #xC0) (3 #x70) (2 #x60) (1 #x30))
            (0 (0 #x42))))
    b))

(defun w-ring3-place? (rip start end)
  "Whether RIP is in the system image's ring-3 code from the entry START up to END (NIL: its end)."
  (<= (+ +w-system-base+ (cdr (assoc start +w-ring3-entries+))) rip
      (+ +w-system-base+ -1 (if end (cdr (assoc end +w-ring3-entries+)) (length +w-ring3-code+)))))

;;; ---- functions and their unwind data

(defun w-function-table (rip)
  "Where the functions round RIP are described: the image base, a function (rva count) that gives octets of the
image, the table's RVA and its number of entries; NIL for code nobody described."
  (flet ((memory (base) (lambda (rva count) (w-read (+ base rva) count))))
    (let ((module (find-if (lambda (m) (and (not (w-module/system m)) (<= (w-module/base m) rip (+ (w-module/base m) (w-module/size m) -1))))
                           (win32/modules *w*))))
      (cond (module
             (let ((image (w-module/image module)))
               (multiple-value-bind (rva size) (pe-directory (w-module/pe module) +pe-exception-directory+)
                 (values (w-module/base module) (lambda (rva count) (subseq image rva (+ rva count)))
                         (or rva 0) (if rva (floor size 12) 0)))))
            ((<= +w-system-base+ rip (+ +w-system-base+ #xFFFF))
             (values +w-system-base+ (memory +w-system-base+) +w-ring3-functions+ +w-ring3-function-count+))
            (t (let ((entry (find-if (lambda (entry)
                                       (destructuring-bind (table count base) entry
                                         (and (> count 0)
                                              (<= (+ base (w-u32 table)) rip (+ base (w-u32 (+ table (* 12 (1- count)) 4)) -1)))))
                                     (win32/function-tables *w*))))
                 (if entry
                     (destructuring-bind (table count base) entry
                       (values base (memory base) (- table base) count))
                     nil)))))))

(defun w-find-function (rip)
  "The function round RIP: the image base, the reader (W-FUNCTION-TABLE), its RUNTIME_FUNCTION's RVA, and the
three words of that: begin, end and unwind data.  Only the base, or NIL, for a function without: a leaf."
  (multiple-value-bind (base reader table count) (w-function-table rip)
    (when base
      (let next ((low 0) (high count))
        (if (>= low high)
            base
            (let* ((middle (floor (+ low high) 2)) (entry (+ table (* 12 middle))) (b (funcall reader entry 12))
                   (begin (little-endian-u32 b 0)) (end (little-endian-u32 b 4)) (rva (- rip base)))
              (cond ((< rva begin) (next low middle))
                    ((>= rva end) (next (1+ middle) high))
                    (t (values base reader entry begin end (little-endian-u32 b 8))))))))))

(defun w-unwind-codes (codes count version limit context frame)
  "Undo in CONTEXT what the prologue did that the first COUNT of the UNWIND_CODEs CODES say, but for those past
the offset LIMIT (NIL: none); FRAME is the function's frame.  True when a machine frame gave RIP and RSP."
  (let ((k 0) (machine? nil))
    (flet ((slot (i) (u16 codes (* 2 i)))
           (far (i) (little-endian-u32 codes (* 2 i)))
           (register (n) (+ #x78 (* 8 n)))
           (rsp () (u64 context +w-context-rsp+))
           (move (rsp) (put-u64 context +w-context-rsp+ rsp)))
      (do () ((>= k count) machine?)
        (let* ((code (slot k)) (operation (ldb (byte 4 8) code)) (info (ldb (byte 4 12) code))
               (size (case operation (1 (if (= info 0) 2 3)) ((4 8) 2) (6 (if (= version 1) 2 1)) ((5 9) 3) (t 1))))
          (when (or (null limit) (<= (ldb (byte 8 0) code) limit))
            (case operation
              (0 (put-u64 context (register info) (w-u64 (rsp))) (move (+ (if (= info 4) (- (rsp) 8) (rsp)) 8)))
              (1 (move (+ (rsp) (if (= info 0) (* 8 (slot (1+ k))) (far (1+ k))))))
              (2 (move (+ (rsp) 8 (* 8 info))))
              (3 (move frame))
              (4 (put-u64 context (register info) (w-u64 (+ frame (* 8 (slot (1+ k)))))))
              (5 (put-u64 context (register info) (w-u64 (+ frame (far (1+ k))))))
              (8 (replace context (w-read (+ frame (* 16 (slot (1+ k)))) 16) :start1 (+ +w-context-xmm+ (* 16 info))))
              (9 (replace context (w-read (+ frame (far (1+ k))) 16) :start1 (+ +w-context-xmm+ (* 16 info))))
              (10 (let ((at (+ (rsp) (* 8 info))))      ; an interrupt's frame, with an error code or not
                    (put-u64 context +w-context-rip+ (w-u64 at))
                    (move (w-u64 (+ at 24)))
                    (setq machine? t)))))
          (incf k size))))))

(defun w-virtual-unwind (context base reader begin unwind)
  "Unwind CONTEXT, in the function that begins at the RVA BEGIN of the image at BASE with the unwind data at UNWIND
(NIL: a leaf): its caller's context, the function's establisher frame, its language handler's address and its
data's (zero without one, or in the prologue), and the handler's flags (1: exceptions, 2: unwinding)."
  (let ((context (copy-seq context)) (rsp (u64 context +w-context-rsp+)))
    (if (null unwind)
        (values (w-return! context) rsp 0 0 0)
        (let ((offset (- (u64 context +w-context-rip+) base begin)) (establisher nil) (machine? nil))
          (let next ((unwind unwind) (offset offset))
            (let* ((head (funcall reader unwind 4)) (flags (ash (aref head 0) -3)) (count (aref head 2))
                   (prologue? (and offset (< offset (aref head 1))))
                   (codes (funcall reader (+ unwind 4) (+ 12 (* 4 (ceiling count 2)))))
                   (register (logand (aref head 3) 15))
                   ;; in a prologue the frame register is good once its code is past
                   (set? (and (/= register 0)
                              (or (not prologue?)
                                  (let next ((k 0))
                                    (and (< k count)
                                         (or (and (= (logand (aref codes (1+ (* 2 k))) 15) 3) (<= (aref codes (* 2 k)) offset))
                                             (next (1+ k))))))))
                   (frame (if set? (- (u64 context (+ #x78 (* 8 register))) (* 16 (ash (aref head 3) -4))) (u64 context +w-context-rsp+)))
                   (more (* 4 (ceiling count 2))))
              (unless establisher (setq establisher frame))
              (when (w-unwind-codes codes count (logand (aref head 0) 7) (and prologue? offset) context frame) (setq machine? t))
              (cond ((logtest flags 4)          ; the rest is described by another function's data
                     (next (little-endian-u32 codes (+ more 8)) nil))
                    (t (unless machine? (w-return! context))
                       (if (and (logtest flags 3) (not prologue?))
                           (values context establisher (+ base (little-endian-u32 codes more)) (+ base unwind 4 more 4) flags)
                           (values context establisher 0 0 0))))))))))

;;; ---- walking the stack

(defstruct (w-place (:conc-name w-place/) (:copier nil))
  "A function's frame on the program's stack, as a walk finds it (W-PLACE-OF)."
  (context nil :read-only t)            ; the CONTEXT in it
  (caller nil :read-only t)             ; its caller's
  (base nil :read-only t) (entry nil :read-only t) ; the image, and the address of its RUNTIME_FUNCTION or 0
  (establisher nil :read-only t)
  (handler nil :read-only t) (data nil :read-only t) (flags nil :read-only t) ; the language handler's, or zeros
  (scope nil :read-only t))             ; where an unwinding that was interrupted here had come to

(defun w-place-of (context)
  "The frame CONTEXT is in, or NIL at the stack's end.  From a call that an exception's handling made the walk
goes on at the exception's own place, or where the unwinding had come to (W-CALL-PROGRAM)."
  (let next ((context context) (scope 0))
    (let ((rip (u64 context +w-context-rip+)) (rsp (u64 context +w-context-rsp+)))
      (unless (or (= rip 0) (w-ring3-place? rip :start :initterm))
        (let ((under (and (w-ring3-place? rip :callback-entry nil) (assoc (+ rsp 40) (w-thread/under *w-thread*)))))
          (if under
              (destructuring-bind (from dispatcher) (rest under)
                (next from (if dispatcher (w-u32 (+ dispatcher #x48)) 0)))
              (multiple-value-bind (base reader entry begin end unwind) (w-find-function rip)
                (declare (ignore end))
                (when (and unwind (logtest unwind 1)) ; the data is another entry's
                  (setq unwind (little-endian-u32 (funcall reader (1- unwind) 12) 8)))
                (multiple-value-bind (caller establisher handler data flags) (w-virtual-unwind context base reader begin unwind)
                  (make-w-place :context context :caller caller :base (or base 0) :entry (if entry (+ base entry) 0)
                                :establisher establisher :handler handler :data data :flags flags :scope scope)))))))))

;;; ---- calling handlers

(defvar *w-low* nil "The lowest address of the stack that records of the exception being handled take, or NIL.")

(defun w-area (bytes)
  "The address of BYTES more, a multiple of 16, below everything in use on the program's stack; for *W-LOW*."
  (- (logandc2 (or *w-low* (first (first *w-invokes*))) 15) bytes))

(defun w-call-program (function a b c d context &optional dispatcher)
  "The result, an int, of the program's FUNCTION of A B C D, called below *W-LOW* as if from CONTEXT: an
exception in it is looked for handlers on from there, from the scope that the DISPATCHER_CONTEXT at DISPATCHER
says if an unwinding makes the call."
  (let ((rsp (- (or *w-low* (w-area 0)) 8)))
    ;; the call may come back to this one, below which its own records then go
    (w-s32 (let ((*w-low* nil)) (%w-call-back function a b c d (list rsp context dispatcher))))))

(defun w-put-dispatcher (address place context-address target)
  "Write PLACE's DISPATCHER_CONTEXT at ADDRESS, with the CONTEXT at CONTEXT-ADDRESS and unwinding's TARGET RIP."
  (let ((b (make-array 80 :element-type '(unsigned-byte 8) :initial-element 0)))
    (for-each-from 0 8 (list (u64 (w-place/context place) +w-context-rip+) (w-place/base place) (w-place/entry place)
                             (w-place/establisher place) target context-address (w-place/handler place)
                             (w-place/data place) 0 (w-place/scope place))
      (lambda (at word) (put-u64 b at word)))
    (w-write address b)))

(defun w-exception-record (code flags address information)
  "An EXCEPTION_RECORD's 160 octets."
  (let ((b (make-array 160 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u32 b 0 code) (put-u32 b 4 flags) (put-u64 b 16 address)
    (put-u32 b 24 (min 15 (length information)))
    (mapc (lambda (at word) (put-u64 b at (ldb (byte 64 0) word)))
          (map-range 32 152 #'identity 8)       ; room for fifteen
          information)
    b))

(defun w-dispatch (record context)
  "Handle the exception RECORD (octets) that happened in CONTEXT: the vectored handlers, then the handlers of the
functions on the stack, innermost first, then the unhandled exception filter.  Does not return: the program goes
on where one of them says, or ends with the exception's code."
  (let ((code (little-endian-u32 record 0)))
    (handler-case
        (let* ((area (w-area (+ 160 +w-context-bytes+ +w-context-bytes+ 16 80 16)))
               (context-at (+ area 160)) (caller-at (+ context-at +w-context-bytes+))
               (dispatcher (+ caller-at +w-context-bytes+ 16)) (pointers (+ dispatcher 80))
               (*w-low* area))
          (flet ((resume ()
                   (when (logtest (little-endian-u32 record 4) 1)
                     (w-stop-program #xC0000025 "it went on after an exception that does not allow it"))
                   (w-resume-at (w-read context-at +w-context-bytes+))))
            (w-write area record)
            (w-write context-at context)
            (w-put-u64 pointers area) (w-put-u64 (+ pointers 8) context-at)
            (dolist (handler (win32/vectored *w*))
              (when (= (w-call-program handler pointers 0 0 0 context) -1) (resume)))
            (let next ((place (w-place-of context)) (last 0))
              (when (and place (>= (u64 (w-place/caller place) +w-context-rsp+) last))
                (when (and (/= (w-place/handler place) 0) (logtest (w-place/flags place) 1))
                  (w-write caller-at (w-place/caller place))
                  (w-put-dispatcher dispatcher place caller-at 0)
                  (when (= (w-call-program (w-place/handler place) area (w-place/establisher place) context-at dispatcher context) 0)
                    (resume)))
                (next (w-place-of (w-place/caller place)) (u64 (w-place/caller place) +w-context-rsp+))))
            ;; the filter: -1 goes on, 1 ends the program quietly, 0 as if there were none
            (let ((answer (if (= (win32/filter *w*) 0) 0 (w-call-program (win32/filter *w*) pointers 0 0 0 context))))
              (case answer
                (-1 (resume))
                (1 (w-close-all) (w-exit-with code) (throw '%w-stop nil))))))
      ;; the stack is damaged or full: nothing on it can be asked
      (w-fault () (setq code (if (= code +w-status-access-violation+) +w-status-stack-overflow+ code))))
    (w-stop-program code (format nil "exception ~8,'0X at ~X~@[~A~] was not handled" code (u64 context +w-context-rip+)
                                 (and (= (little-endian-u32 record 0) +w-status-access-violation+) (>= (little-endian-u32 record 24) 2)
                                      (format nil " (~[reading~;writing~:;running~] ~X)" (u64 record 32) (u64 record 40)))))))

(defun w-restore (context record)
  "The program goes on in CONTEXT, as RtlRestoreContext with the EXCEPTION_RECORD at RECORD (zero: none) does: the
record of a C++ catch has the function that runs the catch block and says where to go on, and that of a longjmp
the jump buffer."
  (case (if (= record 0) 0 (w-u32 record))
    (#x80000029
     (when (= (w-u32 (+ record 24)) 0) (w-resume-at context))
     (let* ((rsp (- (or *w-low* (w-area 0)) 8))
            (rip (let ((*w-low* nil)) (%w-call-back (w-u64 (+ record 32)) record 0 0 0 (list rsp context nil)))))
       (put-u64 context +w-context-rip+ (ldb (byte 64 0) rip))))
    (#x80000026 (w-read-jump-buffer (w-u64 (+ record 32)) context)))
  (w-resume-at context))

(defun w-unwind (target rip record value context)
  "RtlUnwindEx from CONTEXT: call the termination handlers of the functions up to the one whose frame is TARGET
(zero: all) with the EXCEPTION_RECORD at RECORD (zero: one is made), and go on at RIP in it with VALUE in RAX."
  (let* ((area (w-area (+ 160 +w-context-bytes+ 16 80)))
         (context-at (+ area 160)) (dispatcher (+ context-at +w-context-bytes+ 16))
         (*w-low* area))
    (when (= record 0)
      (setq record area)
      (w-write area (w-exception-record #xC0000027 0 (u64 context +w-context-rip+) '())))
    (let ((flags (logior (logandc2 (w-u32 (+ record 4)) #x60) 2 (if (= target 0) 4 0))))
      (let next ((place (w-place-of context)))
        (when (or (null place) (and (/= target 0) (> (w-place/establisher place) target)))
          (w-stop-program #xC0000029 "it unwound to a frame that is not on its stack"))
        (let ((there? (= (w-place/establisher place) target)) (context (w-place/context place)))
          (w-put-u32 (+ record 4) (logior flags (if there? #x20 0)))
          (when (and (/= (w-place/handler place) 0) (logtest (w-place/flags place) 2))
            (w-write context-at context)
            (w-put-dispatcher dispatcher place context-at rip)
            (w-call-program (w-place/handler place) record (w-place/establisher place) context-at dispatcher context dispatcher))
          (cond (there?
                 (let ((context (copy-seq context)))
                   (put-u64 context #x78 value)
                   (put-u64 context +w-context-rip+ rip)
                   (w-restore context record)))
                (t (next (w-place-of (w-place/caller place))))))))))

;;; ---- where exceptions come from

(defun w-math-status (status mask)
  "The exception code of the first unmasked flag of an x87 or SSE STATUS."
  (let ((flags (logandc2 (logand status 63) mask)))
    (or (some (lambda (bit code) (and (logbitp bit flags) code))
              '(0 1 2 3 4 5)
              '(#xC0000090 #xC000008D #xC000008E #xC0000091 #xC0000093 #xC000008F))
        #xC0000090)))

(defun w-hardware-exception ()
  "The processor's exception of *W-ARGS*, (vector code address), as Windows' (from %WIN32-EXCEPTION)."
  (destructuring-bind (vector code address) *w-args*
    (destructuring-bind (rsp frame block) (first *w-invokes*)
      (declare (ignore rsp))
      (let* ((context (w-frame-context frame block)) (rip (u64 context +w-context-rip+))
             ;; INT n from ring 3 is a protection fault that names the vector
             (called (and (= vector 13) (logtest code 2) (ash (ldb (byte 16 0) code) -3)))
             (low (w-u64 (+ (w-thread/teb *w-thread*) #x10))))
        (when (eql called #x29)
          (w-stop-program #xC0000409 (format nil "it found itself damaged (fast fail ~D)" (ldb (byte 32 0) (u64 context #x80)))))
        (multiple-value-bind (status information)
            (case vector
              (0 #xC0000094) (1 #x80000004) (3 #x80000003) (4 #xC0000095) (5 #xC000008C) (6 #xC000001D) (17 #x80000002)
              (13 (case called (3 #x80000003) (#x2C #xC0000420) (t (values +w-status-access-violation+ '(0 #xFFFFFFFFFFFFFFFF)))))
              (14 (if (<= (- low 65536) address (1- low))
                      +w-status-stack-overflow+
                      (values +w-status-access-violation+ (list (cond ((logbitp 4 code) 8) ((logbitp 1 code) 1) (t 0)) address))))
              (16 (w-math-status (u16 context #x102) (logand (u16 context #x100) 63)))
              (19 (let ((mxcsr (little-endian-u32 context #x34))) (w-math-status mxcsr (ldb (byte 6 7) mxcsr))))
              (t +w-status-access-violation+))
          (w-dispatch (w-exception-record status 0 rip information) context))))))

(defun w-raise-fault ()
  "A function of the system was given a bad address, *W-ARGS* (address write): an access violation in the call."
  (destructuring-bind (address write) *w-args*
    (let ((context (w-caller-context)))
      (w-dispatch (w-exception-record +w-status-access-violation+ 0 (u64 context +w-context-rip+) (list write address)) context))))

(define-win32 w-raise-exception ("kernel32.dll" :callback "RaiseException") ((code :uint) (flags :uint) (count :uint) arguments)
  "Raise an exception; back here when a handler says to go on."
  (let ((context (w-caller-context)))
    (w-dispatch (w-exception-record code (logand flags 1) (u64 context +w-context-rip+)
                                    (if (= arguments 0) '() (map-range 0 (min count 15) (lambda (k) (w-u64 (+ arguments (* 8 k)))))))
                context)))
(define-win32 w-rtl-raise-exception ("ntdll.dll" :callback "RtlRaiseException") (record) "Raise the exception of a record."
  (let ((context (w-caller-context)) (record (w-read record 160)))
    (put-u64 record 16 (u64 context +w-context-rip+))
    (w-dispatch record context)))

(define-win32 w-add-vectored ("kernel32.dll" "AddVectoredExceptionHandler") ((first :uint) handler)
  "Have a handler asked before those on the stack, before the others with FIRST; it is its own handle."
  (setf (win32/vectored *w*) (if (/= first 0) (cons handler (win32/vectored *w*)) (append (win32/vectored *w*) (list handler))))
  handler)
(define-win32 w-remove-vectored ("kernel32.dll" "RemoveVectoredExceptionHandler") (handler) "Forget a vectored handler."
  (let ((there? (member handler (win32/vectored *w*))))
    (setf (win32/vectored *w*) (remove handler (win32/vectored *w*) :count 1))
    (w-truth there?)))
(define-win32 w-vectored-continue ("kernel32.dll" "AddVectoredContinueHandler" "RemoveVectoredContinueHandler") (nil handler)
  "Taken and never called." handler)
(define-win32 w-unhandled-filter ("kernel32.dll" :callback "UnhandledExceptionFilter") (pointers)
  "Ask the program's filter; without one the program is to end (EXCEPTION_EXECUTE_HANDLER)."
  (if (= (win32/filter *w*) 0) 1 (%w-call-back (win32/filter *w*) pointers)))

;;; ---- the unwinder's functions

(define-win32 w-capture-context ("kernel32.dll" "RtlCaptureContext") (result) "Store the caller's CONTEXT."
  (w-write result (w-return! (w-frame-context *w-frame* *w-block*))) 0)
(define-win32 w-restore-context ("kernel32.dll" :callback "RtlRestoreContext") (context record) "Go on in a CONTEXT."
  (w-restore (w-read context +w-context-bytes+) record))
(define-win32 w-lookup-function ("kernel32.dll" "RtlLookupFunctionEntry") (pc base) "The RUNTIME_FUNCTION round an address, or zero."
  (multiple-value-bind (image reader entry) (w-find-function pc)
    (declare (ignore reader))
    (w-put-u64 base (or image 0))
    (if entry (+ image entry) 0)))
(define-win32 w-virtual-unwind-call ("kernel32.dll" "RtlVirtualUnwind") ((kinds :uint) base pc entry context data establisher)
  "Unwind a CONTEXT by one function: its language handler if it is of the KINDS asked for, or zero."
  (let* ((state (w-read context +w-context-bytes+)) (words (and (/= entry 0) (w-read entry 12)))
         (unwind (and words (little-endian-u32 words 8))))
    (put-u64 state +w-context-rip+ pc)
    (when (and unwind (logtest unwind 1)) (setq unwind (w-u32 (+ base (1- unwind) 8))))
    (multiple-value-bind (caller frame handler handler-data flags)
        (w-virtual-unwind state base (lambda (rva count) (w-read (+ base rva) count)) (and words (little-endian-u32 words 0)) unwind)
      (w-write context caller)
      (w-put-u64 establisher frame)
      (when (/= data 0) (w-put-u64 data handler-data))
      (if (logtest flags kinds) handler 0))))
(define-win32 w-unwind-ex ("kernel32.dll" :callback "RtlUnwindEx") (target rip record value) "Unwind the stack and go on in one of its functions."
  (w-unwind target rip record value (w-caller-context)))
(define-win32 w-unwind-call ("kernel32.dll" :callback "RtlUnwind") (target rip record value) "RtlUnwindEx, the older."
  (w-unwind target rip record value (w-caller-context)))
(define-win32 w-pc-to-header ("kernel32.dll" "RtlPcToFileHeader") (pc result) "The base of the image an address is in, or zero."
  (let* ((module (find-if (lambda (m) (and (not (w-module/system m)) (<= (w-module/base m) pc (+ (w-module/base m) (w-module/size m) -1)))) (win32/modules *w*)))
         (base (if module (w-module/base module) 0)))
    (w-put-u64 result base)
    base))
(define-win32 w-add-table ("kernel32.dll" "RtlAddFunctionTable") (table (count :uint) base) "Describe functions made at run time."
  (push (list table count base) (win32/function-tables *w*)) 1)
(define-win32 w-delete-table ("kernel32.dll" "RtlDeleteFunctionTable") (table) "Forget functions made at run time."
  (let ((entry (assoc table (win32/function-tables *w*))))
    (setf (win32/function-tables *w*) (remove entry (win32/function-tables *w*)))
    (w-truth entry)))
(define-win32 w-table-callback ("kernel32.dll" "RtlInstallFunctionTableCallback") () "Not here: false." 0)
(define-win32 w-back-trace ("kernel32.dll" "RtlCaptureStackBackTrace" "CaptureStackBackTrace") ((skip :uint) (count :uint) result hash)
  "Store the return addresses of the functions on the stack; how many."
  (let next ((context (w-return! (w-frame-context *w-frame* *w-block*))) (skip skip) (k 0))
    (let ((place (and (< k count) (handler-case (w-place-of context) (w-fault () nil)))))
      (cond ((null place) (when (/= hash 0) (w-put-u32 hash 0)) k)
            ((> skip 0) (next (w-place/caller place) (1- skip) k))
            (t (w-put-u64 (+ result (* 8 k)) (u64 context +w-context-rip+)) (next (w-place/caller place) 0 (1+ k)))))))

;;; ---- the C compiler's handler: __try with __except and __finally

(define-win32 w-c-handler ("ucrtbase.dll" :callback "__C_specific_handler") (record frame context dispatcher)
  "The language handler of functions with __try, over their scope table: (begin end filter target), the filter 1
for __except(1), the target 0 for a __finally."
  (let* ((base (w-u64 (+ dispatcher 8))) (pc (- (w-u64 dispatcher) base)) (table (w-u64 (+ dispatcher #x38)))
         (count (w-u32 table)) (flags (w-u32 (+ record 4))) (target (- (w-u64 (+ dispatcher #x20)) base))
         (*w-low* (w-area 16)))
    (flet ((scope (k)
             (let ((b (w-read (+ table 4 (* 16 k)) 16)))
               (map-range 0 16 (lambda (at) (little-endian-u32 b at)) 4)))
           (inside? (rva begin end) (and (<= begin rva) (< rva end))))
      (do ((k (w-u32 (+ dispatcher #x48)) (1+ k))) ((>= k count) 1)
        (destructuring-bind (begin end filter jump) (scope k)
          (when (inside? pc begin end)
            (cond ((logtest flags 6)            ; unwinding: the __finally blocks being left
                   (when (and (logtest flags #x20) (or (inside? target begin end) (and (/= jump 0) (= target jump)))) (return 1))
                   (when (= jump 0)
                     (w-put-u32 (+ dispatcher #x48) (1+ k))
                     (w-call-program (+ base filter) 1 frame 0 0 (w-caller-context))))
                  ((/= jump 0)
                   (let ((answer (cond ((= filter 1) 1)
                                       (t (w-put-u64 *w-low* record) (w-put-u64 (+ *w-low* 8) context)
                                          (w-call-program (+ base filter) *w-low* frame 0 0 (w-caller-context))))))
                     (cond ((< answer 0) (return 0))
                           ((> answer 0) (w-unwind frame (+ base jump) record (w-u32 record) (w-caller-context)))))))))))))

;;; ---- setjmp and longjmp: Microsoft's _JUMP_BUFFER

(defparameter +w-jump-registers+ '((#x08 . 3) (#x10 . 4) (#x18 . 5) (#x20 . 6) (#x28 . 7) (#x30 . 12) (#x38 . 13) (#x40 . 14) (#x48 . 15))
  "Where a jump buffer has each register, and the register's number.")
(defun w-read-jump-buffer (buffer context)
  "Set the registers in CONTEXT that the jump buffer at BUFFER keeps."
  (let ((b (w-read buffer 256)))
    (mapc (lambda (entry)
            (destructuring-bind (at . register) entry
              (put-u64 context (+ #x78 (* 8 register)) (u64 b at))))
          +w-jump-registers+)
    (put-u64 context +w-context-rip+ (u64 b #x50))
    (put-u32 context #x34 (little-endian-u32 b #x58)) (put-u32 context #x118 (little-endian-u32 b #x58))
    (put-u16 context #x100 (u16 b #x5C))
    (replace context b :start1 (+ +w-context-xmm+ 96) :start2 #x60)))
(define-win32 w-setjmp ("ucrtbase.dll" "_setjmp" "_setjmpex" "setjmp" "__intrinsic_setjmp" "__intrinsic_setjmpex") (buffer frame)
  "Keep the caller's registers and place; zero."
  (let ((context (w-return! (w-frame-context *w-frame* *w-block*))) (b (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u64 b 0 frame)
    (mapc (lambda (entry)
            (destructuring-bind (at . register) entry
              (put-u64 b at (u64 context (+ #x78 (* 8 register))))))
          +w-jump-registers+)
    (put-u64 b #x50 (u64 context +w-context-rip+))
    (put-u32 b #x58 (little-endian-u32 context #x34)) (put-u16 b #x5C (u16 context #x100))
    (replace b context :start1 #x60 :start2 (+ +w-context-xmm+ 96) :end2 (+ +w-context-xmm+ 256))
    (w-write buffer b)
    0))
(define-win32 w-longjmp ("ucrtbase.dll" :callback "longjmp") (buffer (value :int))
  "Return again from the setjmp that filled BUFFER, with VALUE.  The functions between are unwound when the buffer
names a frame the stack has; one of a compiler without unwind data is left at once."
  (let ((context (w-caller-context)) (frame (w-u64 buffer)) (value (if (= value 0) 1 (ldb (byte 32 0) value))))
    (if (and (/= frame 0)
             (handler-case
                 (let next ((place (w-place-of context)))
                   (and place (or (= (w-place/establisher place) frame)
                                  (and (< (w-place/establisher place) frame) (next (w-place-of (w-place/caller place)))))))
               (w-fault () nil)))
        (let* ((record (w-area 160)) (*w-low* record))
          (w-write record (w-exception-record #x80000026 0 (u64 context +w-context-rip+) (list buffer)))
          (w-unwind frame (w-u64 (+ buffer #x50)) record value context))
        (progn (w-read-jump-buffer buffer context) (put-u64 context #x78 value) (w-resume-at context)))))
