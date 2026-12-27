;;; -*- mode: lisp; -*-
;;; NT drivers on the target: the PE loader and the bridge (M10, D119, D120).
;;; Part of the program tests begun in clc-programs.lisp.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

;;; ---- NT drivers (M10, WINDRV.md): N0, the PE loader (D119)

(defparameter *nt-test-imports*
  '(("DbgPrint" :iat-dbgprint) ("RtlInitUnicodeString" :iat-rtlinit) ("KeGetCurrentIrql" :iat-irql))
  "Pairs of ntoskrnl.exe export names and import address table labels used to assemble
the N0 DriverEntry probe for printing, Unicode string initialization and IRQL queries.")

(defun nt-driver-pe (program imports &key pointer &aux (image-base #x140000000))
  "A PE32+ driver (subsystem NATIVE) assembled with LAP, and the RVAs of its labels (an alist).
PROGRAM, called with the labels' addresses of a first assembly (NIL the first time), gives the LAP
code: .text from RVA #x1000, then its label :RDATA at #x2000 and :DATA at #x3000, up to #x4000.
.idata (LAP's import tables for IMPORTS, (name iat-label), from ntoskrnl.exe) follows at #x4000
and .reloc at #x5000, with one DIR64 relocation for the quadword at label POINTER."
  (let* ((lap-imports (list (list :dll "ntoskrnl.exe" :functions imports)))
         (idata-rva #x4000)
         (reloc-rva #x5000))
    (multiple-value-bind (idata symbols directories) (lap::build-import-section lap-imports idata-rva)
      (let* ((externs (mapcar (lambda (s) (cons (car s) (+ image-base (cdr s)))) symbols))
             (origin (+ image-base #x1000))
             (labels (nth-value 1 (lap:assemble (funcall program nil) :origin origin :externs externs)))
             (rva (lambda (label) (- (cdr (assoc label labels)) image-base))))
        (multiple-value-bind (bytes labels)
            (lap:assemble (funcall program labels) :origin origin :externs externs)
          (assert (= (funcall rva :rdata) #x2000))
          (assert (= (funcall rva :data) #x3000))
          (assert (< (length bytes) (- idata-rva #x1000)))
          ;; one block: the pointer's page, a DIR64 entry, an ABSOLUTE one to pad it to 4 bytes
          (let ((reloc (let ((pointer (funcall rva pointer)))
                         (pe-relocation-section (list (list (logand pointer (lognot #xFFF)) nil
                                                            (list 10 (logand pointer #xFFF)) '(0 0)))))))
            (values (pe-octets (list (lap::make-pe-section ".text" #x1000 (subseq bytes 0 #x1000) #x60000020)
                                     (lap::make-pe-section ".rdata" #x2000 (subseq bytes #x1000 #x2000) #x40000040)
                                     (lap::make-pe-section ".data" #x3000 (subseq bytes #x2000) #xC0000040)
                                     (lap::make-pe-section ".idata" idata-rva idata #xC0000040)
                                     (lap::make-pe-section ".reloc" reloc-rva reloc #x42000040))
                               (funcall rva :driver-entry) image-base :native
                               (list (cons 1 (getf directories :import-directory))
                                     (cons 12 (getf directories :iat))
                                     (list 5 reloc-rva (length reloc))))
                    (mapcar (lambda (entry) (cons (car entry) (- (cdr entry) image-base))) labels))))))))

(defun nt-test-driver (&key (imports *nt-test-imports*))
  "N0's driver (NT-DRIVER-PE), and the RVAs of its labels.  .text has DriverEntry and Unload,
.rdata a message and a UTF-16 string, .data a pointer to the message (the DIR64 relocation), a
UNICODE_STRING, the IRQL and a flag.  DriverEntry prints the message with DbgPrint, makes the
UNICODE_STRING with RtlInitUnicodeString, stores KeGetCurrentIrql's value, sets the flag when the
relocated pointer is the message's address, sets DriverUnload in the DRIVER_OBJECT and returns
STATUS_SUCCESS."
  (nt-driver-pe (lambda (labels)
                  `((:label :driver-entry)
             (sub :rsp 40)
             (mov (@ (+ :rsp 48)) :rcx)
             (lea :rcx (@ :message))
             (call (@ :iat-dbgprint))
             (lea :rcx (@ :unicode))
             (lea :rdx (@ :wide))
             (call (@ :iat-rtlinit))
             (call (@ :iat-irql))
             (mov (@ :irql) :al)
             (mov :rax (@ :message-pointer))
             (lea :rdx (@ :message))
             (cmp :rax :rdx)
             (jne :relocation-wrong)
             (mov :qword (@ :relocated) 1)
             (:label :relocation-wrong)
             (mov :rcx (@ (+ :rsp 48)))
             (lea :rax (@ :unload))
             (mov (@ (+ :rcx #x68)) :rax)
             (xor :eax :eax)
             (add :rsp 40)
             (ret)
             (:label :unload)
             (ret)
             (:align 4096)
             (:label :rdata)
             (:data :asciz :message "DjosTest: DriverEntry")
             (:align 2)
             (:label :wide)
             (:data :word ,@(map 'list #'char-code "Hello") 0)
             (:align 4096)
             (:label :data)
             (:label :message-pointer)
             (:data :qword ,(or (cdr (assoc :message labels)) 0))
             (:label :unicode)
             (:data :qword 0 0)
             (:label :irql)
             (:data :qword #xFF)
             (:label :relocated)
             (:data :qword 0)))
                imports :pointer :message-pointer))

(test nt-driver-entry
  "N0 of M10 (D119, WINDRV.md 12.1): the PE loader lays a driver out in a memory region, applies its
DIR64 base relocation, binds its ntoskrnl.exe imports to the personality's stubs and protects each
section (.text read and execute, .rdata read, .data read and write); its DriverEntry, called with
a DRIVER_OBJECT and a registry path, prints with DbgPrint, makes a UNICODE_STRING, reads the IRQL,
sees its relocated pointer and sets DriverUnload.  .text cannot be written.  A driver importing
what the personality lacks is refused, naming it, as is one whose relocations were stripped, which
could only run at its preferred base (D214), and neither leaves a region behind."
  (multiple-value-bind (driver labels) (nt-test-driver)
    (let* ((missing (nt-test-driver :imports (append *nt-test-imports* '(("NoSuchExport" :iat-none)))))
           (rva (lambda (label) (cdr (assoc label labels))))
           (output
             (boot-split
              `((in-package "DJOS-CL-USER")
                (djos-system::load-warm-modules :verbose nil)
                (flet ((octets (name) (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes name))))
                  (let ((image (djos-system::nt-load-image (octets "/extra/test.sys") :name "DjosTest")))
                    (format t "~&NT-PROTECTION ~S~%"
                            (mapcar (lambda (rva) (djos-system::nt-image-protection image rva))
                                    '(0 #x1000 #x2000 #x3000 #x4000 #x5000)))
                    (multiple-value-bind (status object) (djos-system::nt-start-driver image)
                      (let ((base (djos-system::nt-image/base image)))
                        (format t "~&NT-STATUS ~X~%" status)
                        (format t "~&NT-MESSAGES ~S~%" (djos-system::nt-debug-messages))
                        (format t "~&NT-UNICODE ~D ~D ~S~%"
                                (djos-system::%mem-ref16 (+ base ,(funcall rva :unicode)))
                                (djos-system::%mem-ref16 (+ base ,(+ 2 (funcall rva :unicode))))
                                (= (djos-system::%word (+ base ,(+ 8 (funcall rva :unicode)))) (+ base ,(funcall rva :wide))))
                        (format t "~&NT-IRQL ~D~%" (djos-system::%mem-ref8 (+ base ,(funcall rva :irql))))
                        (format t "~&NT-RELOCATED ~D~%" (djos-system::%word (+ base ,(funcall rva :relocated))))
                        (format t "~&NT-UNLOAD ~S~%" (= (djos-system::%word (+ object #x68)) (+ base ,(funcall rva :unload))))
                        (format t "~&NT-DISPATCH ~X~%"
                                (djos-system::nt-call (djos-system::%word (+ object #x70)) 0 0))))
                    (format t "~&NT-TEXT-WRITE ~S~%"
                            (handler-case (progn (setf (djos-system::memory-region-ref8 (djos-system::nt-image/region image) #x1000) 0)
                                                 :written)
                              (djos-system::memory-fault-error () :fault))))
                  (let ((regions (length (djos-system::memory-regions))))
                    (format t "~&NT-MISSING ~A~%"
                            (handler-case (progn (djos-system::nt-load-image (octets "/extra/missing.sys") :name "Missing") :loaded)
                              (djos-system::nt-load-error (e) (princ-to-string e))))
                    (format t "~&NT-STRIPPED ~A~%"
                            (handler-case (progn (djos-system::nt-load-image (octets "/extra/stripped.sys") :name "Stripped") :loaded)
                              (djos-system::nt-load-error (e) (princ-to-string e))))
                    (format t "~&NT-REGIONS ~D ~D~%" regions (length (djos-system::memory-regions))))))
              :extra-files (list (cons "/extra/test.sys" driver) (cons "/extra/missing.sys" missing)
                                  (cons "/extra/stripped.sys" (pe-without-relocations driver)))
              :timeout 300)))
      (has output "NT-PROTECTION (:READ :READ-EXECUTE :READ :READ-WRITE :READ-WRITE :READ)" "NT-STATUS 0"
                  "NT-MESSAGES (\"DjosTest: DriverEntry\")" "NT-UNICODE 10 12 T" "NT-IRQL 0" "NT-RELOCATED 1"
                  "NT-UNLOAD T" "NT-DISPATCH C0000010" "NT-TEXT-WRITE :FAULT"
                  "NT-MISSING Cannot load the driver Missing: missing import ntoskrnl.exe!NoSuchExport"
                  "NT-STRIPPED Cannot load the driver Stripped: its relocations were stripped, so it runs only at 140000000")
      (let ((p (search "NT-REGIONS " output)))
        (is (and p (with-input-from-string (in output :start (+ p 11)) (= (read in) (read in))))
            "a refused driver left a region: ~A" (and p (subseq output p (min (length output) (+ p 30)))))))))

;;; ---- NT drivers: N1, the bridge (D120)

(defun spin-lock-lap (lock)
  "LAP that takes the KSPIN_LOCK whose word is the operand LOCK, spinning until it is free; once in a routine, for its labels."
  `((:label :try)
    (lock (bts :qword ,lock 0))
    (jae :taken)                        ; CF clear: taken
    (:label :wait)
    (pause)
    (test :byte ,lock 1)
    (jne :wait)
    (jmp :try)
    (:label :taken)))

(defun nt-bridge-lap ()
  "The LAP source of the bridge's stubs (WINDRV.md 4; clc-runtime/nt.lisp, D120), by name: what
nt.lisp's byte lists must assemble from (test NT-BRIDGE-GOLDEN-BYTES).  ENTER calls a driver
function: RAX = the function, RCX RDX R8 R9 its arguments, R10 the alien stack's top.  RESUME
returns to a driver from an export: RAX = the export's frame, RCX = the result.  EXPORT-COMMON is
where every Lisp export's stub jumps with EAX = its index.  Each returns to Lisp, from whichever
of ENTER and RESUME Lisp called last, RAX = the driver's 32-bit result times 2 when the function
returned, or the export frame's address plus 1 when the driver called a Lisp export."
  (let ((foreign-sp (djos-constants::thread-offset :foreign-sp))
        (current-thread (djos-constants::cpu-offset :current-thread))
        (card-base (djos-kernel::interrupt-address :card-base))
        (heap-next (djos-kernel::interrupt-address :heap-next)))
    `((:enter
       ;; RBX = the IRQL (CR8) the function runs at
       (push :rbp)
       (mov (@ (+ :r13 ,foreign-sp)) :rsp)
       (mov :rsp :r10)
       (and :rsp -16)
       (push :rbx)
       (sub :rsp 40)
       (mov :cr8 :rbx)
       (call :rax)
       (mov :rcx :cr8)                  ; the IRQL it returned at
       (xor :edx :edx)
       (mov :cr8 :rdx)
       (mov :r13 (@ :gs ,current-thread))
       (mov :r12 (@ ,card-base))
       (cld)
       (mov :rsp (@ (+ :r13 ,foreign-sp)))
       (mov :qword (@ (+ :r13 ,foreign-sp)) 0)
       (mov :eax :eax)
       (shl :rcx 32)
       (or :rax :rcx)
       (shl :rax 1)
       (pop :rbp)
       (ret))
      (:resume
       (push :rbp)
       (mov (@ (+ :r13 ,foreign-sp)) :rsp)
       (mov :rsp :rax)
       (mov :rax (@ (+ :rsp 40)))       ; the driver's IRQL
       (mov :cr8 :rax)
       (mov :rax :rcx)
       (add :rsp 48)
       (:data :byte #x48 #x0F #xAE #x0C #x24)   ; fxrstor64 [rsp]
       (add :rsp 520)
       (pop :r15) (pop :r14) (pop :r13) (pop :r12) (pop :rsi) (pop :rdi) (pop :rbp) (pop :rbx)
       (ret))
      (:export-common
       (push :rbx) (push :rbp) (push :rdi) (push :rsi) (push :r12) (push :r13) (push :r14) (push :r15)
       (sub :rsp 520)
       (:data :byte #x48 #x0F #xAE #x04 #x24)   ; fxsave64 [rsp]
       (sub :rsp 48)
       (mov (@ :rsp) :rax)
       (mov :rax :cr8)                  ; Lisp runs at PASSIVE_LEVEL, the driver's IRQL kept
       (mov (@ (+ :rsp 40)) :rax)
       (xor :eax :eax)
       (mov :cr8 :rax)
       (mov (@ (+ :rsp 8)) :rcx)
       (mov (@ (+ :rsp 16)) :rdx)
       (mov (@ (+ :rsp 24)) :r8)
       (mov (@ (+ :rsp 32)) :r9)
       (cld)
       (mov :r13 (@ :gs ,current-thread))
       (mov :r12 (@ ,card-base))
       (mov :r15 (@ ,heap-next))
       (lea :rax (@ (+ :rsp 1)))
       (mov :rsp (@ (+ :r13 ,foreign-sp)))
       (mov :qword (@ (+ :r13 ,foreign-sp)) 0)
       (pop :rbp)
       (ret))
      ;; leaf exports (WINDRV.md 4.3): no Lisp, nothing saved beyond what they clobber
      (:memcpy
       (push :rdi) (push :rsi)
       (mov :rax :rcx) (mov :rdi :rcx) (mov :rsi :rdx) (mov :rcx :r8)
       (rep (movs :byte))
       (pop :rsi) (pop :rdi)
       (ret))
      (:memmove
       (push :rdi) (push :rsi)
       (mov :rax :rcx) (mov :rdi :rcx) (mov :rsi :rdx) (mov :rcx :r8)
       (cmp :rdi :rsi)
       (jbe :forward)
       (mov :r9 :rsi)
       (add :r9 :rcx)
       (cmp :rdi :r9)
       (jae :forward)
       (add :rsi :rcx) (sub :rsi 1) (add :rdi :rcx) (sub :rdi 1)
       (std)
       (rep (movs :byte))
       (cld)
       (jmp :done)
       (:label :forward)
       (rep (movs :byte))
       (:label :done)
       (pop :rsi) (pop :rdi)
       (ret))
      (:memset
       (push :rdi)
       (mov :r9 :rcx) (mov :rdi :rcx) (mov :eax :edx) (mov :rcx :r8)
       (rep (stos :byte))
       (mov :rax :r9)
       (pop :rdi)
       (ret))
;; IRQL is CR8, as on Windows x64 (D121)
      (:irql-get                        ; KeGetCurrentIrql
       (mov :rax :cr8)
       (ret))
      (:irql-raise                      ; KfRaiseIrql (new): the old
       (movzx :ecx :cl)
       (mov :rax :cr8)
       (mov :cr8 :rcx)
       (ret))
      (:irql-lower                      ; KeLowerIrql, KfLowerIrql (new)
       (movzx :ecx :cl)
       (mov :cr8 :rcx)
       (ret))
      (:irql-raise-to-dpc               ; KeRaiseIrqlToDpcLevel: the old
       (mov :rax :cr8)
       (mov :ecx 2)
       (mov :cr8 :rcx)
       (ret))
      ;; spin locks: bit 0 of the KSPIN_LOCK word
      (:spin-acquire-raise              ; KeAcquireSpinLockRaiseToDpc (lock): the old IRQL
       (mov :rax :cr8)
       (mov :edx 2)
       (mov :cr8 :rdx)
       ,@(spin-lock-lap '(@ :rcx))
       (ret))
      (:spin-acquire                    ; KeAcquireSpinLockAtDpcLevel (lock)
       ,@(spin-lock-lap '(@ :rcx))
       (ret))
      (:spin-try                        ; KeTryToAcquireSpinLockAtDpcLevel (lock): TRUE if taken
       (lock (bts :qword (@ :rcx) 0))
       (mov :eax 0)
       (jb :busy)
       (mov :eax 1)
       (:label :busy)
       (ret))
      (:spin-release-lower              ; KeReleaseSpinLock (lock, irql)
       (mov :qword (@ :rcx) 0)
       (movzx :edx :dl)
       (mov :cr8 :rdx)
       (ret))
      (:spin-release                    ; KeReleaseSpinLockFromDpcLevel (lock)
       (mov :qword (@ :rcx) 0)
       (ret))
      ;; events: SignalState, the DISPATCHER_HEADER's 32-bit word at +4, which a Lisp wait blocks on
      (:event-set                       ; KeSetEvent (event, increment, wait): the previous state
       (mov :eax 1)
       (xchg (@ (+ :rcx 4)) :eax)
       (ret))
      (:event-reset                     ; KeResetEvent (event): the previous state
       (xor :eax :eax)
       (xchg (@ (+ :rcx 4)) :eax)
       (ret))
      (:event-clear                     ; KeClearEvent (event)
       (mov :dword (@ (+ :rcx 4)) 0)
       (ret))
      (:event-read                      ; KeReadStateEvent (event)
       (mov :eax (@ (+ :rcx 4)))
       (ret))
      ;; KeInsertQueueDpc (dpc, argument1, argument2): onto the personality's DPC list, its wake word
      ;; counted up; FALSE if it was queued already.  The data page's address replaces the
      ;; immediate (bytes 2-9) when the stub is written.
      (:dpc-insert
       (mov :r10 #x1122334455667788)
       (xor :eax :eax)
       (mov :r9 1)
       (lock (cmpxchg (@ (+ :rcx #x38)) :r9))   ; DpcData: 0 -> 1
       (jne :queued)
       (mov (@ (+ :rcx #x28)) :rdx)
       (mov (@ (+ :rcx #x30)) :r8)
       (mov :rax (@ :r10))
       (:label :push)
       (mov (@ (+ :rcx 8)) :rax)
       (lock (cmpxchg (@ :r10) :rcx))
       (jne :push)
       (lock (add (@ (+ :r10 8)) :r9))
       (mov :eax 1)
       (ret)
       (:label :queued)
       (xor :eax :eax)
       (ret))
      ;; KeSynchronizeExecution (interrupt, routine, context): ROUTINE (CONTEXT) at the interrupt's
      ;; synchronize IRQL under its spin lock.  The personality's KINTERRUPT: +8 the lock, +#x10 the
      ;; IRQL, +#x18 the service routine, +#x20 its context.
      (:sync-execute
       (push :rbx) (push :rsi)
       (sub :rsp 40)
       (mov :rbx :rcx)
       (mov :rsi :cr8)
       (mov :rax (@ (+ :rbx #x10)))
       (mov :cr8 :rax)
       ,@(spin-lock-lap '(@ (+ :rbx 8)))
       (mov :rcx :r8)
       (call :rdx)
       (mov :qword (@ (+ :rbx 8)) 0)
       (mov :cr8 :rsi)
       (add :rsp 40) (pop :rsi) (pop :rbx)
       (ret))
      ;; the service routine of the KINTERRUPT in RCX, (interrupt, context), under its lock; entered
      ;; at its IRQL by the interrupt's thread: the routine's BOOLEAN
      (:isr-call
       (push :rbx)
       (sub :rsp 32)
       (mov :rbx :rcx)
       ,@(spin-lock-lap '(@ (+ :rbx 8)))
       (mov :rcx :rbx)
       (mov :rdx (@ (+ :rbx #x20)))
       (call (@ (+ :rbx #x18)))
       (mov :qword (@ (+ :rbx 8)) 0)
       (movzx :eax :al)
       (add :rsp 32) (pop :rbx)
       (ret))
      (:invalid-request                 ; a dispatch routine refusing every request
       (mov :eax #xC0000010)            ; STATUS_INVALID_DEVICE_REQUEST
       (ret)))))

(defun nt-bridge-bytes ()
  "NT-BRIDGE-LAP assembled: (name . octets) for each stub."
  (mapcar (lambda (entry) (cons (car entry) (coerce (lap:assemble (cdr entry) :origin 0) 'list)))
          (nt-bridge-lap)))

(defparameter *nt-bridge-imports*
  '(("DbgPrint" :iat-dbgprint) ("RtlInitUnicodeString" :iat-rtlinit) ("IoCreateDevice" :iat-create)
    ("IoDeleteDevice" :iat-delete) ("IofCompleteRequest" :iat-complete)
    ("ExAllocatePoolWithTag" :iat-allocate) ("ExFreePoolWithTag" :iat-free) ("memset" :iat-memset)
    ("memcpy" :iat-memcpy) ("KeBugCheckEx" :iat-bugcheck) ("DjosTestCollect" :iat-collect))
  "Export names and import address table labels for the N1 bridge driver.  Alongside
the ntoskrnl.exe routines, DjosTestCollect calls a test export that forces a collection.")

(defun nt-bridge-driver ()
  "N1's driver (NT-DRIVER-PE), and the RVAs of its labels.  DriverEntry prints with DbgPrint (five
arguments, one on the stack), makes \\Device\\DjosTest with IoCreateDevice (seven), allocates
256 bytes of pool with ExAllocatePoolWithTag and fills them with memset, and sets its
IRP_MJ_DEVICE_CONTROL routine and DriverUnload.  The dispatch routine serves IOCTL #x222000 (copy
the input into the pool block with memcpy, write each byte plus 1 back, print, complete), #x222004
(KeBugCheckEx #xDEAD 1 2 3 4), #x222008 (as many rounds as input bytes of: allocate and free 64
bytes, print \"tick N\", call DjosTestCollect); anything else is completed as
STATUS_INVALID_DEVICE_REQUEST.  Unload frees the block and deletes the device.  SPIN waits until
the 32-bit word its argument points at is not 0 and returns 7; WRITE-TEXT writes its own code."
  (nt-driver-pe
   (lambda (labels)
     (declare (ignore labels))
     `((:label :driver-entry)
       (sub :rsp 88)
       (mov (@ (+ :rsp 96)) :rcx)
       (mov (@ (+ :rsp 104)) :rdx)
       ;; DbgPrint ("DjosTest: entry %s %d %x %wZ", "N1", -5, #xBEEF, RegistryPath)
       (mov (@ (+ :rsp 32)) :rdx)
       (mov :rcx (@ :format-pointer))   ; relocated
       (lea :rdx (@ :n1))
       (mov :r8 -5)
       (mov :r9 #xBEEF)
       (call (@ :iat-dbgprint))
       (lea :rcx (@ :name))
       (lea :rdx (@ :device-name))
       (call (@ :iat-rtlinit))
       ;; IoCreateDevice (DriverObject, 64, &name, FILE_DEVICE_UNKNOWN, 0, FALSE, &device)
       (mov :rcx (@ (+ :rsp 96)))
       (mov :rdx 64)
       (lea :r8 (@ :name))
       (mov :r9 #x22)
       (mov :qword (@ (+ :rsp 32)) 0)
       (mov :qword (@ (+ :rsp 40)) 0)
       (lea :rax (@ :device))
       (mov (@ (+ :rsp 48)) :rax)
       (call (@ :iat-create))
       (test :eax :eax)
       (jne :entry-done)
       ;; the pool block: 256 bytes tagged 'Djos', filled with #x5A, its address in the extension
       (xor :ecx :ecx)
       (mov :rdx 256)
       (mov :r8 #x736F6A44)
       (call (@ :iat-allocate))
       (mov (@ :pool) :rax)
       (mov :rcx (@ :device))
       (mov :rcx (@ (+ :rcx #x40)))
       (mov (@ :rcx) :rax)
       (mov :rcx :rax)
       (mov :rdx #x5A)
       (mov :r8 256)
       (call (@ :iat-memset))
       (mov :rcx (@ (+ :rsp 96)))
       (lea :rax (@ :dispatch))
       (mov (@ (+ :rcx ,(+ #x70 (* 8 #x0E)))) :rax)
       (lea :rax (@ :unload))
       (mov (@ (+ :rcx #x68)) :rax)
       (mov :rcx (@ :device))
       (and :dword (@ (+ :rcx #x30)) -129)   ; DO_DEVICE_INITIALIZING off
       (xor :eax :eax)
       (:label :entry-done)
       (add :rsp 88)
       (ret)
       ;; the IRP_MJ_DEVICE_CONTROL routine (DeviceObject, Irp)
       (:label :dispatch)
       (sub :rsp 88)
       (mov (@ (+ :rsp 96)) :rcx)
       (mov (@ (+ :rsp 104)) :rdx)
       (mov :rax (@ (+ :rdx #xB8)))        ; the current stack location
       (mov :ecx (@ (+ :rax #x18)))        ; IoControlCode
       (mov (@ (+ :rsp 64)) :rcx)
       (mov :r8 (@ (+ :rax #x10)))         ; InputBufferLength (its padding is 0)
       (mov (@ (+ :rsp 72)) :r8)
       (cmp :ecx #x222004)
       (je :bugcheck)
       (cmp :ecx #x222008)
       (je :rounds)
       (cmp :ecx #x222000)
       (jne :invalid)
       (mov :rcx (@ :pool))
       (mov :rdx (@ (+ :rdx #x18)))        ; AssociatedIrp.SystemBuffer
       (call (@ :iat-memcpy))
       (mov :rdx (@ (+ :rsp 104)))
       (mov :rdx (@ (+ :rdx #x18)))
       (mov :rcx (@ :pool))
       (mov :r8 (@ (+ :rsp 72)))
       (:label :increment)
       (test :r8 :r8)
       (je :incremented)
       (mov :al (@ :rcx))
       (add :al 1)
       (mov (@ :rdx) :al)
       (add :rcx 1)
       (add :rdx 1)
       (sub :r8 1)
       (jmp :increment)
       (:label :incremented)
       (lea :rcx (@ :ioctl-format))
       (mov :rdx (@ (+ :rsp 64)))
       (mov :r8 (@ (+ :rsp 72)))
       (call (@ :iat-dbgprint))
       (:label :success)
       (mov :rcx (@ (+ :rsp 104)))
       (mov :dword (@ (+ :rcx #x30)) 0)
       (mov :rax (@ (+ :rsp 72)))
       (mov (@ (+ :rcx #x38)) :rax)
       (xor :edx :edx)
       (call (@ :iat-complete))
       (xor :eax :eax)
       (jmp :dispatch-done)
       (:label :rounds)
       (mov :qword (@ (+ :rsp 80)) 0)
       (:label :round)
       (mov :rax (@ (+ :rsp 80)))
       (cmp :rax (@ (+ :rsp 72)))
       (jae :success)
       (xor :ecx :ecx)
       (mov :rdx 64)
       (mov :r8 #x736F6A44)
       (call (@ :iat-allocate))
       (mov :rcx :rax)
       (mov :rdx #x736F6A44)
       (call (@ :iat-free))
       (lea :rcx (@ :tick-format))
       (mov :rdx (@ (+ :rsp 80)))
       (call (@ :iat-dbgprint))
       (call (@ :iat-collect))
       (add :qword (@ (+ :rsp 80)) 1)
       (jmp :round)
       (:label :bugcheck)
       (mov :rcx #xDEAD)
       (mov :rdx 1)
       (mov :r8 2)
       (mov :r9 3)
       (mov :qword (@ (+ :rsp 32)) 4)
       (call (@ :iat-bugcheck))
       (:label :invalid)
       (mov :rcx (@ (+ :rsp 104)))
       (mov :eax #xC0000010)
       (mov (@ (+ :rcx #x30)) :eax)
       (mov :qword (@ (+ :rcx #x38)) 0)
       (xor :edx :edx)
       (call (@ :iat-complete))
       (mov :eax #xC0000010)
       (:label :dispatch-done)
       (add :rsp 88)
       (ret)
       ;; DriverUnload (DriverObject)
       (:label :unload)
       (sub :rsp 88)
       (mov :rcx (@ :pool))
       (mov :rdx #x736F6A44)
       (call (@ :iat-free))
       (mov :rcx (@ :device))
       (call (@ :iat-delete))
       (lea :rcx (@ :unload-format))
       (call (@ :iat-dbgprint))
       (add :rsp 88)
       (ret)
       ;; SPIN (word): waits for the word to be set, then returns 7
       (:label :spin)
       (pause)
       (cmp :dword (@ :rcx) 0)
       (je :spin)
       (mov :eax 7)
       (ret)
       ;; WRITE-TEXT: a write to its own code, which is read and execute
       (:label :write-text)
       (lea :rax (@ :driver-entry))
       (mov :byte (@ :rax) #xCC)
       (ret)
       (:align 4096)
       (:label :rdata)
       (:data :asciz :entry-format "DjosTest: entry %s %d %x %wZ")
       (:data :asciz :n1 "N1")
       (:data :asciz :ioctl-format "DjosTest: ioctl %x %u")
       (:data :asciz :tick-format "tick %d")
       (:data :asciz :unload-format "DjosTest: unload")
       (:align 2)
       (:label :device-name)
       (:data :word ,@(map 'list #'char-code "\\Device\\DjosTest") 0)
       (:align 4096)
       (:label :data)
       (:label :format-pointer)
       (:data :qword ,(or (cdr (assoc :entry-format labels)) 0))
       (:label :name)
       (:data :qword 0 0)
       (:label :device)
       (:data :qword 0)
       (:label :pool)
       (:data :qword 0)))
   *nt-bridge-imports* :pointer :format-pointer))

(test (nt-bridge-golden-bytes :suite clc)
  "N1 (D120, WINDRV.md 12.2): the bridge's and the leaf exports' machine code in
clc-runtime/nt.lisp (+NT-STUB-CODE+) is what NT-BRIDGE-LAP assembles to."
  (let ((table (second (third (find-if (lambda (form)
                                         (and (consp form) (eq (first form) 'defparameter)
                                              (string= (symbol-name (second form)) "+NT-STUB-CODE+")))
                                       (runtime-file-forms "nt"))))))
    (is (consp table))
    (dolist (entry (nt-bridge-bytes))
      (is (equal (cdr (assoc (car entry) table)) (cdr entry)) "stub ~S differs" (car entry)))))

(test nt-bridge
  "N1 of M10 (D120, WINDRV.md 4, 12.1): a driver calls exports written in Lisp through the bridge,
on its thread's alien stack.  DriverEntry prints with DbgPrint (a stack argument, %s %d %x %wZ),
makes a device with IoCreateDevice (seven arguments) and a pool block; IRPs sent to it come back
completed, its pool block holds the input, a driver loop calling a Lisp export that collects
leaves the pool as it was, a KeBugCheckEx unwinds the Lisp that called the driver as an NT-BUGCHECK
and the driver serves the next request.  A collection runs while another thread spins in the
driver, whose stack is scanned from where it left Lisp; a driver writing its own code ends its
thread only.  DriverUnload frees the block and deletes the device."
  (multiple-value-bind (driver labels) (nt-bridge-driver)
    (let* ((rva (lambda (label) (cdr (assoc label labels))))
           (output
             (boot-split
              `((in-package "DJOS-CL-USER")
                (djos-system::load-warm-modules :verbose nil)
                (djos-system::nt-define-export "ntoskrnl.exe" "DjosTestCollect"
                                               (lambda (frame) (declare (ignore frame)) (djos-system::%gc 1) 0))
                (let* ((octets (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/bridge.sys")))
                       (image (djos-system::nt-load-image octets :name "DjosBridge"))
                       (base (djos-system::nt-image/base image))
                       (blocks (length (djos-system::nt-pool-blocks))))
                  (multiple-value-bind (status object) (djos-system::nt-start-driver image)
                    (format t "~&NT-ENTRY ~X ~S~%" status (djos-system::nt-debug-messages))
                    (format t "~&NT-DEVICES ~S~%" (mapcar #'car (djos-system::nt-devices)))
                    (let ((device (djos-system::nt-device-named "\\Device\\DjosTest")))
                      (multiple-value-bind (status information octets completed)
                          (djos-system::nt-device-control device #x222000 (coerce '(1 2 3 250 255) '(vector (unsigned-byte 8))))
                        (format t "~&NT-IOCTL ~X ~D ~S ~S ~S~%" status information (coerce octets 'list) completed
                                (djos-system::nt-debug-messages)))
                      (let ((block (djos-system::%word (djos-system::%word (+ device #x40)))))
                        (format t "~&NT-POOL ~S~%" (mapcar (lambda (k) (djos-system::%mem-ref8 (+ block k))) '(0 1 2 3 4 5))))
                      (format t "~&NT-INVALID ~X~%" (djos-system::nt-device-control device #x222010 #()))
                      (let ((before (djos-system::gc-count))
                            (pool (length (djos-system::nt-pool-blocks))))
                        (multiple-value-bind (status information)
                            (djos-system::nt-device-control device #x222008 (make-array 40 :element-type '(unsigned-byte 8)))
                          (let ((messages (djos-system::nt-debug-messages)))
                            (format t "~&NT-ROUNDS ~X ~D ~D ~S ~S ~S ~S~%" status information (length messages)
                                    (first messages) (car (last messages))
                                    (>= (- (djos-system::gc-count) before) 40) (= pool (length (djos-system::nt-pool-blocks)))))))
                      (format t "~&NT-BUGCHECK ~A~%"
                              (handler-case (progn (djos-system::nt-device-control device #x222004 #()) :returned)
                                (djos-system::nt-bugcheck (c)
                                  (list (djos-system::nt-bugcheck-code c) (djos-system::nt-bugcheck-parameters c)))))
                      (format t "~&NT-AFTER ~S~%"
                              (coerce (nth-value 2 (djos-system::nt-device-control device #x222000 (coerce '(9) '(vector (unsigned-byte 8)))))
                                      'list))
                      (djos-system::nt-debug-messages)
                      ;; a collection while another thread runs in the driver
                      (let* ((flag (djos-system::make-memory-region 4096))
                             (word (djos-system::memory-region/address flag))
                             (thread (djos-system::make-thread (lambda () (djos-system::nt-call (+ base ,(funcall rva :spin)) word)))))
                        (sleep 0.05)
                        (dotimes (k 5) (djos-system::%gc 3))
                        (let ((problems (djos-system::gc-verify)))
                          (djos-system::%mem-set32 word 1)
                          (format t "~&NT-PARALLEL ~S ~S~%" (djos-system::join-thread thread :default :ended) problems))
                        (djos-system::destroy-memory-region flag))
                      (let ((thread (djos-system::make-thread (lambda () (djos-system::nt-call (+ base ,(funcall rva :write-text)))))))
                        (format t "~&NT-FAULT ~S ~X~%" (djos-system::join-thread thread :default :ended)
                                (djos-system::%mem-ref8 (+ base ,(funcall rva :driver-entry)))))
                      (format t "~&NT-UNLOAD ~S ~S ~S ~S~%" (djos-system::nt-unload-driver object)
                              (djos-system::nt-debug-messages) (djos-system::nt-devices)
                              (= blocks (length (djos-system::nt-pool-blocks))))))))
              :extra-files (list (cons "/extra/bridge.sys" driver))
              :qemu-arguments '("-smp" "2")
              :timeout 300)))
      (has output "NT-ENTRY 0 (\"DjosTest: entry N1 -5 beef \\\\Registry\\\\Machine\\\\System\\\\CurrentControlSet\\\\Services\\\\DjosBridge\")"
                  "NT-DEVICES (\"\\\\Device\\\\DjosTest\")"
                  "NT-IOCTL 0 5 (2 3 4 251 0) T (\"DjosTest: ioctl 222000 5\")" "NT-POOL (1 2 3 250 255 90)"
                  "NT-INVALID C0000010" "NT-ROUNDS 0 40 40 \"tick 0\" \"tick 39\" T T"
                  "NT-BUGCHECK (57005 (1 2 3 4))" "NT-AFTER (10)" "NT-PARALLEL 7 0" "NT-FAULT :ENDED 48"
                  "NT-UNLOAD T (\"DjosTest: unload\") NIL T"))))
