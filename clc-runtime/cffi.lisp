;;; -*- mode: lisp; -*-
;;; SysV scalar calls on dedicated ring-3 threads, never on the Lisp stack.
(in-package "DJOS-SYSTEM")

(defvar *foreign-cages* nil)
(defvar *foreign-library* nil)
(defvar *foreign-slot* nil)
(defvar *foreign-definitions* (make-hash-table))
(defvar *cage-registry-lock* (make-mutex :name "foreign libraries"))

(define-condition cffi-foreign-fault (error)
  ((library :initarg :library :reader fault-library)
   (cage :initarg :cage :reader fault-cage)
   (fault-address :initarg :fault-address :reader fault-address)
   (rip :initarg :rip :reader fault-rip)
   (error-code :initarg :error-code :reader fault-error-code)
   (signal-name :initarg :signal-name :reader fault-signal-name)
   (vector :initarg :vector :reader fault-vector))
  (:report (lambda (c s)
             (format s "~A in ~A at RIP ~X (vector ~D)" (fault-signal-name c)
                     (fault-library c) (fault-rip c) (fault-vector c)))))
(define-condition cffi-access-violation (cffi-foreign-fault) ())
(define-condition cffi-illegal-instruction (cffi-foreign-fault) ())

(defun foreign-library-path (designator)
  "Resolve a DEFINE-FOREIGN-LIBRARY name or a pathname in the guest."
  (cond ((cffi-cage? designator) (cffi-cage/library-name designator))
        ((symbolp designator) (or (gethash designator *foreign-definitions*)
                                  (error "Unknown foreign library ~S" designator)))
        (t (namestring designator))))

(defun find-foreign-cage (library)
  "Return the current boot's live handle for LIBRARY, or NIL if not loaded."
  (if (cffi-cage? library)
      (and (member library *foreign-cages*) library)
      (and library (find (foreign-library-path library) *foreign-cages*
                         :key #'cffi-cage/library-name :test #'string=))))

(defun foreign-cage (&optional (library *foreign-library*))
  "Resolve a live library, rejecting handles saved before a reboot."
  (or (find-foreign-cage library)
      (error "Foreign library not loaded")))

(defun load-foreign-library (library &key linux-root writable-data)
  "Load a DSO directly or through the distribution's loader under LINUX-ROOT."
  (let ((path (foreign-library-path library))
        (root (and linux-root (normalize-path (namestring linux-root) "/"))))
    (when (equal root "/") (error "Use a dedicated Linux library root"))
    (when (and writable-data (null root)) (error "Writable data requires a Linux root"))
    (call-with-masked-mutex
     *cage-registry-lock*
     (lambda ()
       (setq *foreign-library*
             (or (let ((old (find-foreign-cage path)))
                   (when old
                     (unless (and (equal root (cage-linux-root old))
                                  (eq (not writable-data) (not (cage-writable-data? old))))
                       (error "Library already loaded with different options"))
                     old))
                 (when root
                   (let ((cage (start-linux-library root path writable-data)))
                     (push cage *foreign-cages*)
                     cage))
                 ;; a Windows DLL runs in a Win32 process of its own (win32-library.lisp, D153)
                 (when (windows-library-file? path)
                   (when writable-data (error "Writable data is for Linux libraries"))
                   (let ((cage (start-windows-library path)))
                     (push cage *foreign-cages*)
                     cage))
                 (let* ((bytes (or (path-file-octets (normalize-path path "/"))
                                   (error "Cannot read ~A" path)))
                        (space (address-space-create)) (loaded nil))
                   (when (zerop space) (error "Cannot allocate a foreign address space"))
                   (unwind-protect
                        (let ((cage (make-cffi-cage :pml4-root space :library-name path)))
                          (cage-load-elf cage bytes)
                          (push cage *foreign-cages*)
                          (setq loaded cage))
                     (unless loaded (%address-space-free space))))))))))

(defun close-foreign-library (library)
  "Remove a quiescent library and reclaim its user mappings and page tables."
  (let ((cage (foreign-cage library)))
    (when (holding-mutex? (cffi-cage/lock cage)) (error "Foreign buffers still in use"))
    (call-with-masked-mutex
     (cffi-cage/lock cage)
     (lambda ()
       (when (some #'cffi-thread-slot/owner (cffi-cage/slots cage))
         (error "Foreign calls or buffers still in use"))
       (call-with-masked-mutex
        *cage-registry-lock*
        (lambda ()
          (foreign-cage cage)
          (setq *foreign-cages* (remove cage *foreign-cages*))
          (when (eq *foreign-library* cage) (setq *foreign-library* (car *foreign-cages*)))
          (cond ((cffi-cage/linux-process cage) (stop-linux-library (cffi-cage/linux-process cage)))
                ((cffi-cage/windows-process cage) (stop-windows-library (cffi-cage/windows-process cage)))
                (t (%address-space-free (cffi-cage/pml4-root cage))))
          t))))))

(defun reload-foreign-cage (cage)
  "Reopen a failed library with the same loader and filesystem grant."
  (close-foreign-library cage)
  (load-foreign-library (cffi-cage/library-name cage) :linux-root (cage-linux-root cage)
                        :writable-data (cage-writable-data? cage)))

(defun %new-foreign-slot (cage)
  "With the cage locked and interrupts deferred, map a stack leaving one page below it unmapped.  A PE library's
slot is a server thread of its process instead, which has its stack (D153)."
  (when (cffi-cage/windows-process cage)
    (let ((index (length (cffi-cage/slots cage))))
      (when (>= index +cage-slot-count+) (error "All foreign stacks are in use"))
      (let ((slot (make-cffi-thread-slot :stack-top 0 :rpc (w-library-server cage index))))
        (push slot (cffi-cage/slots cage))
        (return-from %new-foreign-slot slot))))
  (let* ((index (length (cffi-cage/slots cage)))
         (top (- +cage-stack+ (* index +cage-stack-stride+)))
         (base (- top +cage-stack-bytes+))
         (slot nil))
    (when (>= index +cage-slot-count+) (error "All foreign stacks are in use"))
    (cage-map cage base +cage-stack-bytes+)
    (unwind-protect
         (progn
           (setq slot (make-cffi-thread-slot :stack-top top
                        :rpc (when (cffi-cage/linux-process cage) (%linux-slot-worker cage))))
           (push slot (cffi-cage/slots cage))
           slot)
      (unless slot (%user-unmap (cffi-cage/pml4-root cage) base (ash +cage-stack-bytes+ -12))))))

(defun call-with-cage (cage thunk)
  "Lease a stack and mailbox without serializing execution. Nested scopes on this thread
share a lease, keeping a sequence such as SSL_read and SSL_get_error on one pthread."
  (let ((slot nil) (release nil) (reload nil) (thread (current-thread)))
    (unwind-protect
         (progn
           (call-with-masked-mutex (cffi-cage/lock cage)
             (lambda ()
               (foreign-cage cage)
               (when (cffi-cage/failed cage) (error "Faulted foreign library; recycle it before reuse"))
               (setq slot (find thread (cffi-cage/slots cage) :key #'cffi-thread-slot/owner))
               (unless slot
                 (setq slot (or (find nil (cffi-cage/slots cage) :key #'cffi-thread-slot/owner)
                                (%new-foreign-slot cage)))
                 (setf (cffi-thread-slot/owner slot) thread release t))))
           (let ((*foreign-library* cage) (*foreign-slot* slot)) (funcall thunk)))
      (when release
        (call-with-masked-mutex (cffi-cage/lock cage)
          (lambda ()
            (setf (cffi-thread-slot/owner slot) nil)
            (when (and (cffi-cage/recycle cage)
                       (not (some #'cffi-thread-slot/owner (cffi-cage/slots cage))))
              (setf reload t (cffi-cage/recycle cage) nil))))
        (when reload (reload-foreign-cage cage))))))

(defun cage-allocate (cage size)
  "Allocate a zeroed, page-granular user heap block. Return zero on exhaustion."
  (let* ((bytes (page-up (max 1 size)))
         (limit (+ +cage-window+ #x8000000)))
    (let next ((at (+ +cage-window+ +cage-window-size+)) (rest (cffi-cage/allocations cage)))
      (cond ((> (+ at bytes) limit) 0)
            ((and rest (> (+ at bytes) (caar rest))) (next (cdar rest) (cdr rest)))
            (t (cage-map cage at bytes)
               (setf (cffi-cage/allocations cage)
                     (merge 'list (list (cons at (+ at bytes))) (cffi-cage/allocations cage) #'< :key #'car))
               at)))))

(defun cage-free (cage pointer)
  "Free only blocks issued by the cage allocator, never the stack or a transfer window."
  (unless (zerop pointer)
    (let ((block (assoc pointer (cffi-cage/allocations cage))))
      (unless block (error "Invalid foreign allocation"))
      (%user-unmap (cffi-cage/pml4-root cage) pointer (ash (- (cdr block) pointer) -12))
      (setf (cffi-cage/allocations cage) (remove block (cffi-cage/allocations cage)))))
  0)

(defstruct (cage-call (:conc-name cage-call/) (:predicate cage-call?) (:copier nil))
  "Private mailbox shared by a caller and its dedicated user thread."
  (cage nil :read-only t)
  (result nil)
  (fault nil))

(defun cage-dispatch (call frame block)
  "Handle a cage thread's only permitted transitions. NIL terminates the worker.
No user register selects a Lisp object or a kernel address."
  (let* ((cage (cage-call/cage call)) (rip (%frame-word frame #.(djos-constants:frame-offset :rip)))
         (kind (%frame-word frame #.(djos-constants:frame-offset :vector)))
         (number (%frame-word frame #.(djos-constants:frame-offset :rax)))
         (arg (%frame-word frame #.(djos-constants:frame-offset :rdi))))
    (cond ((= kind +process-frame-exception+)
           (let ((vector (%mem-ref32 (+ block #.(djos-constants:thread-offset :fault)))))
             (setf (cage-call/fault call)
                   (list vector rip
                         (if (= vector 14) (ldb (byte 64 0) (%frame-word block #.(djos-constants:thread-offset :fault-address))) 0)
                         (%frame-word block #.(djos-constants:thread-offset :fault-code)))))
           nil)
          ((/= kind +process-frame-system-call+) nil)
          ((and (= number #xcf01) (= rip (+ (cffi-cage/trampoline-rip cage) 10)))
           (setf (cage-call/result call)
                 (cons arg (%frame-word (- block #.djos-constants:+user-fxsave-bytes+) 160)))
           nil)
          ((= number #xcf02)
           (if (minusp arg) 0 (call-with-mutex (cffi-cage/lock cage) (lambda () (cage-allocate cage arg)))))
          ((= number #xcf03) (call-with-mutex (cffi-cage/lock cage) (lambda () (cage-free cage arg))))
          ((= number #xcf04)
           (let ((size (%frame-word frame #.(djos-constants:frame-offset :rsi))))
             (if (or (minusp size) (minusp arg)) 0
                 (call-with-mutex (cffi-cage/lock cage) (lambda () (cage-allocate cage (* size arg)))))))
          (t (setf (cage-call/fault call) (list -1 rip 0 number)) nil))))

(defun signal-cage-fault (cage fault)
  "Report a terminal worker fault on the calling Lisp thread."
  (destructuring-bind (vector rip address code) fault
    (error (case vector ((13 14) 'cffi-access-violation) (6 'cffi-illegal-instruction)
                 (t 'cffi-foreign-fault))
           :cage cage :library (cffi-cage/library-name cage) :vector vector :rip rip
           :fault-address address :error-code code
           :signal-name (case vector (14 :page-fault) (13 :general-protection)
                              (6 :illegal-instruction) (-1 :forbidden-syscall)
                              (-2 :timeout) (t :foreign-trap)))))

(defun cage-run (cage rip rsp registers)
  "Run to RET, fault or timeout. Wait for actual thread exit before reusing its address space."
  (when (cffi-cage/linux-process cage)
    (return-from cage-run (run-linux-call cage (cffi-thread-slot/rpc *foreign-slot*) rip rsp registers)))
  (let* ((call (make-cage-call :cage cage)) (worker (build-thread "CFFI" nil))
         (deadline (+ (get-internal-real-time) (* 30 internal-time-units-per-second))))
    (setf (thread/foreign-call worker) call)
    (without-interrupts
      (%with-kernel-lock
        (let ((block (%thread-create-any
                      nil worker (cffi-cage/pml4-root cage) rip rsp 0 nil
                      (lambda (frame)
                        (dolist (entry registers) (%frame-set frame (car entry) (cdr entry)))))))
          (when (zerop block) (error "No room for foreign worker"))
          (setf (thread/block worker) block
                (thread/id worker) (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id))))))
      (let wait ()
        (unless (thread-gone? worker)
          (when (> (get-internal-real-time) deadline)
            (%with-kernel-lock
              (unless (thread-gone? worker)
                (%mem-set32 (+ (thread/block worker) #.(djos-constants:thread-offset :kill)) 1)
                (setf (cage-call/fault call) (list -2 rip 0 0)))))
          (thread-yield)
          (wait))))
    (unless (cage-call/result call)
      (setf (cffi-cage/failed cage) t)
      (signal-cage-fault cage (or (cage-call/fault call) (list -3 rip 0 0))))
    (cage-call/result call)))

(defun foreign-type-size (type)
  "Size in bytes of a supported SysV scalar."
  (case type
    ((:char :unsigned-char :int8 :uint8) 1)
    ((:short :unsigned-short :int16 :uint16) 2)
    ((:int :unsigned-int :int32 :uint32 :float) 4)
    ((:long :unsigned-long :long-long :unsigned-long-long :int64 :uint64 :size :ssize :pointer :double :string) 8)
    (t (error "Unsupported foreign type ~S" type))))

(defun pointer-address (pointer)
  "A foreign pointer is a lower-half address, never a Lisp descriptor."
  (unless (and (integerp pointer) (<= 0 pointer) (< pointer +process-user-limit+))
    (error "Invalid foreign pointer ~S" pointer))
  pointer)

(defun null-pointer () 0)
(defun null-pointer-p (p) (eql p 0))
(defun inc-pointer (p offset) (pointer-address (+ (pointer-address p) offset)))

(defun foreign-bits (type value)
  "Encode one scalar without treating a Lisp heap address as a pointer."
  (case type
    (:pointer (pointer-address value))
    (:float (%single-bits (float value 1.0)))
    (:double (let ((d (float value 1d0))) (+ (ash (%object-ref d 0) 32) (%object-ref d 1))))
    (t (ldb (byte (* 8 (foreign-type-size type)) 0) value))))

(defun foreign-value (type bits)
  "Decode the declared width, ignoring unspecified high bits of narrow returns."
  (unless (eq type :void)
    (let* ((width (* 8 (foreign-type-size type))) (value (ldb (byte width 0) bits)))
      (case type
        (:pointer (pointer-address value))
        (:string (unless (zerop value) (foreign-string-to-lisp value)))
        (:float (%make-single value))
        (:double (make-double-from-halves (ash value -32) (ldb (byte 32 0) value)))
        ((:char :short :int :long :long-long :int8 :int16 :int32 :int64 :ssize)
         (if (logbitp (1- width) value) (- value (ash 1 width)) value))
        (t value)))))

(defun mem-ref (pointer type &optional (offset 0))
  "Read a typed value through the selected cage's checked user-copy path."
  (let ((cage (foreign-cage)) (n (foreign-type-size type)))
    (call-with-cage cage
      (lambda ()
        (let ((bytes (cage-read cage (inc-pointer pointer offset) n)))
          (foreign-value type (fold-right (lambda (b sum) (+ b (ash sum 8))) (coerce bytes 'list) 0)))))))

(defun (setf mem-ref) (value pointer type &optional (offset 0))
  "Store a typed scalar without bypassing page protections."
  (let* ((cage (foreign-cage)) (n (foreign-type-size type)) (bits (foreign-bits type value))
         (bytes (zero-octets n)))
    (let next ((i 0))
      (when (< i n)
        (setf (aref bytes i) (ldb (byte 8 (* i 8)) bits))
        (next (1+ i))))
    (call-with-cage cage (lambda () (cage-write cage (inc-pointer pointer offset) bytes)))
    value))

(defun foreign-string-to-lisp (pointer)
  "Decode a NUL-terminated UTF-8 user string, bounded to one MiB."
  (let ((cage (foreign-cage)))
    (call-with-cage cage
      (lambda ()
        (let ((bytes (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
          (let read-more ((at (pointer-address pointer)))
            (when (>= (length bytes) #x100000) (error "Unterminated foreign string"))
            (let* ((chunk (cage-read cage at (min 256 (- 4096 (mod at 4096)))))
                   (end (position 0 chunk)))
              (map nil (lambda (b) (vector-push-extend b bytes)) (if end (subseq chunk 0 end) chunk))
              (unless end (read-more (+ at (length chunk))))))
          (with-output-to-string (out)
            (let decode ((i 0))
              (when (< i (length bytes))
                (multiple-value-bind (ch length) (utf-8-decode-at bytes i (length bytes))
                  (write-char ch out)
                  (decode (+ i length)))))))))))

(defun %transfer-range (cage bytes)
  "With the cage locked, find the first free page-aligned interval of BYTES in its window."
  (let ((base (cffi-cage/shared-buffer-base cage)))
    (let next ((at base) (ranges (cffi-cage/transfers cage)))
      (let ((end (+ at bytes)))
        (cond ((> end (+ base (cffi-cage/shared-buffer-size cage))) (error "Transfer window full"))
              ((and ranges (> end (caar ranges))) (next (cdar ranges) (cdr ranges)))
              (t (cons at end)))))))

(defun call-with-foreign-buffer (size vector thunk)
  "Lend an independent range until THUNK exits. Mask interrupts during ownership changes
only. A live range pins the cage even when other callers finish out of order."
  (unless (and (integerp size) (>= size 0) (or (null vector) (= (length vector) size)))
    (error "Invalid transfer window size"))
  (let ((cage (foreign-cage)) (bytes (page-up (max 1 size))) (range nil))
    (call-with-cage cage
      (lambda ()
        (unwind-protect
             (progn
               (call-with-masked-mutex (cffi-cage/lock cage)
                 (lambda ()
                   (let* ((slot (%transfer-range cage bytes))
                          (ranges (merge 'list (list slot) (copy-list (cffi-cage/transfers cage)) #'< :key #'car)))
                     (cage-map cage (car slot) bytes)
                     (setf (cffi-cage/transfers cage) ranges range slot))))
               (when vector (cage-write cage (car range) vector))
               (multiple-value-prog1 (funcall thunk (car range))
                 (when (and vector (not (cffi-cage/failed cage)))
                   (replace vector (cage-read cage (car range) size)))))
          (when range
            (call-with-masked-mutex (cffi-cage/lock cage)
              (lambda ()
                (%user-unmap (cffi-cage/pml4-root cage) (car range) (ash bytes -12))
                (setf (cffi-cage/transfers cage) (delete range (cffi-cage/transfers cage)))))))))))

(defun cage-invoke-at (cage rip args result)
  "Place scalar arguments in independent GP and SSE banks and overflow slots in source order."
  (unless (eq result :void) (foreign-type-size result))
  (let ((gp '(#.(djos-constants:frame-offset :rdi) #.(djos-constants:frame-offset :rsi)
              #.(djos-constants:frame-offset :rdx) #.(djos-constants:frame-offset :rcx)
              #.(djos-constants:frame-offset :r8) #.(djos-constants:frame-offset :r9)))
        (xmm 0) (registers nil) (overflow nil) (top (cffi-thread-slot/stack-top *foreign-slot*))
        (rpc (cffi-thread-slot/rpc *foreign-slot*)))
    (let next ((rest args))
      (when rest
        (let* ((type (first rest)) (value (second rest))
               (bits (if (eq type :string)
                         (let ((bytes (utf-8-octets (concatenate 'string value (string #\Null)))))
                           (decf top (length bytes))
                           (when (< top (- (cffi-thread-slot/stack-top *foreign-slot*) #x20000))
                             (error "Foreign strings too long"))
                           (cage-write cage top bytes)
                           top)
                         (foreign-bits type value)))
               (offset (if (member type '(:float :double))
                           (when (< xmm 8) (prog1 (+ #.djos-constants:+frame-bytes+ 160 (* xmm 16)) (incf xmm)))
                           (pop gp))))
          (if offset (push (cons offset bits) registers) (push bits overflow)))
        (next (cddr rest))))
    (push (cons #.(djos-constants:frame-offset :rax) xmm) registers)
    (let* ((size (* 8 (length overflow))) (rsp (- (logandc2 (- top size) 15) 8))
           (stack (zero-octets (+ size 8))))
      (when (< rsp (- (cffi-thread-slot/stack-top *foreign-slot*) #x20000)) (error "Too many foreign arguments"))
      (put-u64 stack 0 (if rpc (linux-rpc/trampoline rpc) (cffi-cage/trampoline-rip cage)))
      (let next ((words (reverse overflow)) (i 8))
        (when words (put-u64 stack i (car words)) (next (cdr words) (+ i 8))))
      (cage-write cage rsp stack)
      (let ((returned (cage-run cage rip rsp registers)))
        (foreign-value result (if (member result '(:float :double)) (cdr returned) (car returned)))))))

(defun cage-invoke (cage name args result)
  "Resolve a Linux symbol in its own worker before marshalling the actual call.  A PE library's call goes to its
process (D153)."
  (when (cffi-cage/windows-process cage)
    (return-from cage-invoke (windows-library-invoke cage name args result)))
  (let ((table (cffi-cage/entry-table cage)) (process (cffi-cage/linux-process cage)))
    (unless (and (stringp name) (not (find #\Null name))) (error "Invalid foreign name"))
    (when (and process (not (gethash name table)))
      (let ((address (cage-invoke-at cage (linux-rpc/lookup (cffi-thread-slot/rpc *foreign-slot*))
                                     (list :string name) :pointer)))
        (unless (zerop address) (setf (gethash (copy-seq name) table) address))))
    (cage-invoke-at cage (or (gethash name table) (error "No foreign function ~A" name)) args result)))

(defun call-foreign-function (library name args result)
  "Enter the cage and offer caller-side recovery without retrying side effects."
  (let ((cage (foreign-cage (or library *foreign-library*))))
    (restart-case (call-with-cage cage (lambda () (without-interrupts (cage-invoke cage name args result))))
      (abort-call () :report "Abort foreign call and return NIL" nil)
      (recycle-cage () :report "Purge and reload the foreign library"
        ;; An enclosing buffer scope still needs the old page tables for cleanup.
        (without-interrupts
          (when (call-with-mutex (cffi-cage/lock cage)
                  (lambda ()
                    (setf (cffi-cage/failed cage) t (cffi-cage/recycle cage)
                          (not (null (some #'cffi-thread-slot/owner (cffi-cage/slots cage)))))
                    (not (cffi-cage/recycle cage))))
            (reload-foreign-cage cage)))
        nil))))

(defmacro define-foreign-library (name &rest clauses)
  "Register the :DJOS pathname of a library."
  `(setf (gethash ',name *foreign-definitions*) ,(second (or (assoc :djos clauses) (assoc t clauses)))))

(defmacro use-foreign-library (name &rest options)
  `(load-foreign-library ',name ,@options))

(defmacro foreign-funcall (name &rest args)
  "Invoke a named scalar function with type/value pairs and an optional result type."
  (let ((typed (oddp (length args))))
    `(call-foreign-function ,(when (consp name) `',(getf (cdr name) :library))
                            ,(if (consp name) (car name) name)
                            (list ,@(if typed (butlast args) args))
                            ,(if typed (car (last args)) :void))))

(defmacro defcfun (designator result &rest arguments)
  "Define a Lisp wrapper for an exported C function."
  (let* ((spec (if (consp designator) designator (list designator)))
         (name (first spec))
         (lisp-name (or (second spec) (intern (substitute #\- #\_ (string-upcase name)))))
         (library (getf (cddr spec) :library)))
    `(defun ,lisp-name ,(mapcar #'first arguments)
       (call-foreign-function ',library ,name
                              (list ,@(mapcan (lambda (arg) (list (second arg) (first arg))) arguments))
                              ,result))))

(defmacro with-foreign-pointer ((var size &optional size-var) &body body)
  "Bind VAR to a temporary writable user buffer and optionally SIZE-VAR to its byte count."
  (let ((count (or size-var (gensym "SIZE"))))
    `(let ((,count ,size))
       (call-with-foreign-buffer ,count nil (lambda (,var) ,@body)))))

(defmacro with-shared-foreign-buffer ((var octets) &body body)
  (let ((bytes (gensym "OCTETS")))
    `(let ((,bytes ,octets))
       (unless (%octet-data ,bytes) (error "Expected a non-displaced octet array"))
       (call-with-foreign-buffer (length ,bytes) ,bytes (lambda (,var) ,@body)))))

(let ((package (or (find-package "CFFI") (make-package "CFFI" :use nil)))
      (symbols '(define-foreign-library use-foreign-library load-foreign-library close-foreign-library
                 defcfun foreign-funcall with-foreign-pointer with-shared-foreign-buffer
                 pointer-address inc-pointer null-pointer null-pointer-p mem-ref foreign-type-size
                 foreign-string-to-lisp cffi-foreign-fault cffi-access-violation cffi-illegal-instruction
                 fault-library fault-cage fault-address fault-vector fault-rip fault-error-code
                 fault-signal-name abort-call recycle-cage)))
  (import symbols package)
  (export symbols package))
