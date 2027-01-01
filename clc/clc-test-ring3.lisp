;;; -*- mode: lisp; -*-
;;; Ring 3 on the target (D85): the first threads there, CFFI's cages, system calls, a static
;;; ELF, the framebuffer device, saved state, and what a system call costs.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

;;; ---- ring 3 (D85, STRATEGY.md M11 step 2)

(defparameter *ring3-registers*
  (mapcar (lambda (register k) (list register (+ #x1000000 (* k #x10101))))
          '(:rax :rbx :rcx :rdx :rsi :rdi :rbp :r8 :r9 :r10 :r11 :r12 :r13 :r14 :r15)
          '(1 2 3 4 5 6 7 8 9 10 11 12 13 14 15))
  "Pairs of general-purpose registers and distinct sentinel values that RING3-PAGE loads
and checks while the guest scheduler switches between ring-3 and Lisp threads.")

(defun ring3-page ()
  "The code page of the ring-3 test, at #x400000: from #x400000 a loop that keeps known values in its
registers (after loading a ring-3 selector into GS) and counts in the data page at #x401000 until
the word at #x401008 is set, then executes HLT (a #GP in ring 3); a register found changed sets
#x401010 and does the same.  At #x400800 a load from an unmapped page (#PF), at #x400900 HLT (#GP)."
  (let ((page (make-array 4096 :element-type '(unsigned-byte 8) :initial-element #xCC)))
    (flet ((put (offset forms)
             "Assemble FORMS at the guest address of OFFSET and insert their bytes into PAGE."
             (replace page (lap:assemble forms :origin (+ #x400000 offset) :enforce-pic nil) :start1 offset)))
      (put 0 `((mov :eax #x33)
               (mov :gs :ax)
               ,@(mapcar (lambda (entry) `(mov ,(first entry) ,(second entry))) *ring3-registers*)
               (:label :ring3-loop)
               (add :qword (@ #x401000) 1)
               ,@(mapcan (lambda (entry) (list `(cmp ,(first entry) ,(second entry)) '(jne :ring3-bad)))
                         *ring3-registers*)
               (cmp :rsp #x800000)
               (jne :ring3-bad)
               (cmp :qword (@ #x401008) 0)
               (je :ring3-loop)
               (hlt)
               (:label :ring3-bad)
               (mov :qword (@ #x401010) 1)
               (hlt)))
      (put #x800 '((mov :rax (@ #x10))))
      (put #x900 '((hlt))))
    (coerce page 'list)))

(defun cffi-test-library (hash-style)
  "Build the freestanding test DSO with Clang and LLD, without a target sysroot."
  (uiop:with-temporary-file (:pathname obj :type "o" :stream stream)
    (close stream)
    (uiop:with-temporary-file (:pathname lib :type "so" :stream out)
      (close out)
      (uiop:run-program
       (list "clang" "--target=x86_64-linux-gnu" "-O1" "-ffreestanding" "-fPIC" "-c"
             (uiop:native-namestring (asdf:system-relative-pathname "djos-clc" "programs/cffi-test.c"))
             "-o" (uiop:native-namestring obj)) :error-output t)
      (uiop:run-program (list #+win32 "ld.lld.exe" #-win32 "ld.lld" "-shared" (concatenate 'string "--hash-style=" hash-style)
                              (uiop:native-namestring obj) "-o" (uiop:native-namestring lib)) :error-output t)
      (read-octets-file lib))))

(test cffi-cages
  "Run real ELF functions in a private address space and recover from hardware faults."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (djos-system::load-warm-modules :verbose nil)
             (dolist (path '("/fixture.so" "/sysv.so"))
               (djos-system::write-file-bytes
                path (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes path))))
             (handler-case (djos-system::run-initrd-script "/cffi.lisp")
               (error (e) (format t "~&CAGE-ERROR ~A~%" e))))
           :extra-files (list (cons "/fixture.so" (cffi-test-library "gnu"))
                              (cons "/sysv.so" (cffi-test-library "sysv"))
                              (cons "/cffi.lisp" (uiop:read-file-string
                                                 (asdf:system-relative-pathname "djos-clc" "programs/cffi-test.lisp"))))
           :memory 1024 :qemu-arguments '("-smp" "2"))))
    (has output "CAGE-INVALID T" "CAGE-STATE 41 42" "CAGE-SEPARATE 41 43" "CAGE-SUM 36"
                "CAGE-SSE T T" "CAGE-MEM -45 5 hello" "CAGE-IN 77" "CAGE-OUT 99 T"
                "CAGE-OVERLAP 11 10" "CAGE-RANGES T 77" "CAGE-PF 14 0 T" "CAGE-NEW 41"
                "CAGE-CALLBACK 81 201 13.0d0 7654321 (\"one\" \"two\")" "CAGE-CALLBACK-ERROR refused 5"
                "CAGE-CALLBACK-RECOVERED 16" "CAGE-UD 6" "CAGE-END 0 0")))

(test ring3-thread
  "Threads in ring 3 (D85, STRATEGY.md M11 step 2), on two CPUs beside Lisp threads that collect: a
ring-3 loop in an address space of its own runs, is preempted and parked by every collection, and
finds its registers (GS's selector changed by itself) as it left them; a #PF and a #GP in other
ring-3 threads end those threads only, and so does the loop's own HLT when told to stop."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   (let* ((space (djos-system::address-space-create))
                          (code (djos-system::%user-map space #x400000))
                          (data (djos-system::%user-map space #x401000))
                          (stack (djos-system::%user-map space #x7FF000)))
                     (format t "~&RING3-PAGES ~S~%" (every #'plusp (list space code data stack)))
                     (let ((i 0))
                       (dolist (b ',(ring3-page)) (djos-system::%mem-set8 (+ code i) b) (setq i (+ i 1))))
                     ;; the faults one after the other: the kernel's reports from two CPUs at
                     ;; once would interleave on the serial line
                     (let* ((loop-thread (djos-system::%user-thread-create space #x400000 #x800000 0))
                            (pf (djos-system::%user-thread-create space #x400800 #x800000 0))
                            (gp (progn (wait-until (lambda () (= 5 (djos-system::%mem-ref32 (+ pf #xEC)))))
                                       (djos-system::%user-thread-create space #x400900 #x800000 0))))
                       (wait-until (lambda () (and (= 5 (djos-system::%mem-ref32 (+ gp #xEC))) (plusp (djos-system::%mem-ref32 data)))))
                       (format t "~&RING3-FAULTS ~D ~D~%"
                               (djos-system::%mem-ref32 (+ pf #xEC)) (djos-system::%mem-ref32 (+ gp #xEC)))
                       (let ((start (djos-system::%mem-ref32 data))
                             (gc0 (djos-system::gc-count)))
                         (mapc #'djos-system::join-thread
                               (mapcar (lambda (k)
                                         (declare (ignore k))
                                         (djos-system::make-thread
                                          (lambda ()
                                            (dotimes (round 30)
                                              (let ((l '()))
                                                (dotimes (j 20000) (push (vector j j) l))
                                                (length l))))))
                                       '(1 2)))
                         (wait-until (lambda () (> (djos-system::%mem-ref32 data) start)))
                         (format t "~&RING3-COUNTED ~S~%RING3-GCS ~D~%"
                                 (> (djos-system::%mem-ref32 data) start)
                                 (- (djos-system::gc-count) gc0))
                         (format t "~&RING3-STARTED ~S~%" (plusp start)))
                       (djos-system::%mem-set32 (+ data 8) 1)
                       (wait-until (lambda () (= 5 (djos-system::%mem-ref32 (+ loop-thread #xEC)))))
                       (format t "~&RING3-BAD ~D~%RING3-LOOP-STATE ~D~%"
                               (djos-system::%mem-ref32 (+ data 16))
                               (djos-system::%mem-ref32 (+ loop-thread #xEC))))))
                 :timeout 600 :qemu-arguments '("-smp" "2"))))
    (is (search "DJOS: 2 CPUs online" output) "the AP did not come up:~%~A" output)
    (is (search "RING3-PAGES T" output) "no address space or pages:~%~A" output)
    (is (search "RING3-FAULTS 5 5" output) "the faulting threads did not end:~%~A" output)
    (is (search "DJOS: a thread took exception 14" output) "no #PF reported:~%~A" output)
    (is (<= 2 (let next ((p (search "DJOS: a thread took exception 13" output)) (n 0))
                (if p (next (search "DJOS: a thread took exception 13" output :start2 (1+ p)) (1+ n)) n)))
        "#GPs not reported:~%~A" output)
    (is (search "RING3-STARTED T" output) "the ring-3 loop did not run:~%~A" output)
    (is (search "RING3-COUNTED T" output) "the ring-3 loop stopped running:~%~A" output)
    (is (plusp (or (output-number "RING3-GCS" output) 0)) "no collection ran:~%~A" output)
    (is (eql 0 (output-number "RING3-BAD" output)) "ring 3's registers changed:~%~A" output)
    (is (eql 5 (output-number "RING3-LOOP-STATE" output)) "the loop did not end at its HLT:~%~A" output)
    (is (search "DJOS: compiled code returned" output) "the machine did not go on:~%~A" output)))

;;; ---- system calls and a static ELF (D85, STRATEGY.md M11 step 3)

(defun hello-elf ()
  "A static Linux x86-64 executable: writes argv[1] and a newline, then \"hello from ring 3\" on
standard output, checks its .bss page reads 0 and that write returned the count, writes to an
unopened descriptor (expecting -EBADF), makes an unknown call (expecting -ENOSYS), and seeks
past the fixnum range on its own executable without extending it, then exits
with status 42, or 1 if a check failed."
  (let* ((message (map '(vector (unsigned-byte 8)) #'char-code (format nil "hello from ring 3~%")))
         (code (lap:assemble
                `((mov :rax (@ :rsp))            ; argc
                  (cmp :rax 2)
                  (jne :bad)
                  (mov :rsi (@ (+ :rsp 16)))     ; argv[1]
                  (xor :edx :edx)
                  (:label :length)
                  (cmp :byte (@ (+ :rsi :rdx)) 0)
                  (je :length-done)
                  (add :rdx 1)
                  (jmp :length)
                  (:label :length-done)
                  (mov :edi 1)
                  (mov :eax 1)
                  (:data :byte #x0F #x05)        ; syscall
                  (mov :edi 1)
                  (mov :esi #x601000)
                  (mov :edx 1)
                  (mov :eax 1)
                  (:data :byte #x0F #x05)
                  (cmp :qword (@ #x600000) 0)    ; .bss
                  (jne :bad)
                  (cmp :qword (@ #x600FF8) 0)
                  (jne :bad)
                  (mov :edi 1)
                  (mov :esi #x500000)
                  (mov :edx ,(length message))
                  (mov :eax 1)
                  (:data :byte #x0F #x05)
                  (cmp :rax ,(length message))
                  (jne :bad)
                  (mov :edi 7)                   ; not open
                  (mov :eax 1)
                  (:data :byte #x0F #x05)
                  (cmp :rax -9)
                  (jne :bad)
                  (mov :eax 999)
                  (:data :byte #x0F #x05)
                  (cmp :rax -38)
                  (jne :bad)
                  (mov :rdi (@ (+ :rsp 8)))      ; open(argv[0], O_RDONLY)
                  (xor :esi :esi)
                  (mov :eax 2)
                  (:data :byte #x0F #x05)
                  (mov :rdi :rax)
                  (mov :rsi #x7FFFFFFFFFFFFFFF)  ; lseek(fd, INT64_MAX, SEEK_SET)
                  (xor :edx :edx)
                  (mov :eax 8)
                  (:data :byte #x0F #x05)
                  (cmp :rax :rsi)
                  (jne :bad)
                  (mov :esi 1)                  ; overflow must not move the file position
                  (mov :edx 1)                  ; SEEK_CUR
                  (mov :eax 8)
                  (:data :byte #x0F #x05)
                  (cmp :rax -75)                ; -EOVERFLOW
                  (jne :bad)
                  (mov :rsi -4611686018427387905)
                  (mov :eax 8)
                  (:data :byte #x0F #x05)
                  (mov :rsi #x3FFFFFFFFFFFFFFE)
                  (cmp :rax :rsi)
                  (jne :bad)
                  (mov :edi 42)
                  (mov :eax 231)                 ; exit_group
                  (:data :byte #x0F #x05)
                  (:label :bad)
                  (mov :edi 1)
                  (mov :eax 60)                  ; exit
                  (:data :byte #x0F #x05)
                  (hlt))
                :origin #x401000 :enforce-pic nil)))
    (djos-elf-image:elf-executable
     (list (djos-elf-image:elf-segment #x401000 code)
           (djos-elf-image:elf-segment #x500000 message :flags 4)
           ;; .bss: a page of zeros below one holding the newline the program writes
           (djos-elf-image:elf-segment #x600000 #() :memory-size 4096 :flags 6)
           (djos-elf-image:elf-segment #x601000 (vector 10) :flags 6))
     #x401000)))

(test elf-program
  "A static ELF written on the host runs in ring 3 (D85, STRATEGY.md M11 step 3): it prints its
argument and a line through write on SYSCALL, finds its .bss zeroed and errors returned for a bad
descriptor and an unknown call, and RUN-PROGRAM returns its exit status; twice at once on two CPUs."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   ;; the initrd's files onto the volume in memory, the program as a binary file
                   (djos-system::load-warm-modules :verbose nil)
                   (djos-system::write-file-bytes
                    "/bin/hello" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/hello")))
                   (format t "~&ELF-STATUS ~S~%" (djos-system::run-program "/bin/hello" :arguments '("ARG-FIRST")))
                   (let ((threads (mapcar (lambda (name)
                                            (djos-system::make-thread
                                             (lambda () (djos-system::run-program "/bin/hello" :arguments (list name)))))
                                          '("ARG-SECOND" "ARG-THIRD"))))
                     (format t "~&ELF-STATUSES ~S~%" (mapcar #'djos-system::join-thread threads)))
                   (format t "~&ELF-ARGC-STATUS ~S~%" (djos-system::run-program "/bin/hello")))
                 :extra-files (list (cons "/extra/hello" (hello-elf)))
                 :qemu-arguments '("-smp" "2") :timeout 300)))
    (has output "ARG-FIRST" "ARG-SECOND" "ARG-THIRD" "hello from ring 3" "ELF-STATUS 42"
                "ELF-STATUSES (42 42)" "ELF-ARGC-STATUS 1")
    (is (= 3 (count-matches "hello from ring 3" output)))))

(defun fb0-elf ()
  "A static executable that opens /dev/fb0, reads both screen-information structures, maps the
framebuffer shared and writable, stores a pixel and reads it back, checks that an unknown ioctl gives
-ENOTTY and that an unaligned map offset is refused, then unmaps; exits 42, or the number of the first
failed step."
  (let ((code (lap:assemble
               `((mov :edi #x500000) (mov :esi 2) (mov :eax 2)               ; open("/dev/fb0", O_RDWR)
                 (:data :byte #x0F #x05)
                 (test :rax :rax) (js :bad1)
                 (mov :r12 :rax)
                 (mov :rdi :r12) (mov :esi #x4600) (mov :edx #x600000) (mov :eax 16)
                 (:data :byte #x0F #x05)
                 (test :rax :rax) (jne :bad2)
                 (mov :ecx (@ #x600000)) (test :ecx :ecx) (je :bad3)           ; xres
                 (cmp :dword (@ #x600018) 32) (jne :bad4)                      ; bits_per_pixel
                 (mov :rdi :r12) (mov :esi #x4602) (mov :edx #x600100) (mov :eax 16)
                 (:data :byte #x0F #x05)
                 (test :rax :rax) (jne :bad5)
                 (cmp :byte (@ #x600100) 100) (jne :bad6)                      ; "d"
                 (mov :rdi :r12) (mov :esi #x1234) (mov :edx #x600200) (mov :eax 16)
                 (:data :byte #x0F #x05)
                 (cmp :rax -25) (jne :bad7)                                    ; -ENOTTY
                 (xor :edi :edi) (mov :esi (@ #x600118)) (mov :edx 3) (mov :r10d 1) (mov :r8 :r12) (xor :r9d :r9d)
                 (mov :eax 9)                                                  ; mmap the whole screen
                 (:data :byte #x0F #x05)
                 (cmp :rax -4096) (ja :bad8)
                 (mov :r13 :rax)
                 (mov :dword (@ :r13) #x00BBCCDD)
                 (cmp :dword (@ :r13) #x00BBCCDD) (jne :bad9)
                 (mov :ecx (@ #x600118)) (sub :ecx 4)
                 (mov :dword (@ :r13 :rcx) #x00112233)                         ; the last pixel
                 (cmp :dword (@ :r13 :rcx) #x00112233) (jne :bad9)
                 (mov :rdi :r13) (mov :esi (@ #x600118)) (mov :eax 11)         ; munmap
                 (:data :byte #x0F #x05)
                 (test :rax :rax) (jne :bad10)
                 (mov :edi 42)
                 (mov :eax 231)
                 (:data :byte #x0F #x05)
                 ,@(mapcan (lambda (n)
                             (list `(:label ,(intern (format nil "BAD~D" n) :keyword))
                                   `(mov :edi ,n) '(mov :eax 231) '(:data :byte #x0F #x05)))
                           (integer-range 1 11))
                 (hlt))
               :origin #x401000 :enforce-pic nil)))
    (djos-elf-image:elf-executable
     (list (djos-elf-image:elf-segment #x401000 code)
           (djos-elf-image:elf-segment #x500000 (map 'vector #'char-code (format nil "/dev/fb0~C" (code-char 0))) :flags 4)
           (djos-elf-image:elf-segment #x600000 #() :memory-size 4096 :flags 6))
     #x401000)))

(test fb0-device
  "A ring-3 program uses /dev/fb0 (D133): open, both screen-information ioctls, a shared writable mmap
of the framebuffer's physical pages, -ENOTTY for another request."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (djos-system::write-file-bytes
                    "/bin/fb0" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/fb0")))
                   (format t "~&FB0-STATUS ~S~%" (djos-system::run-program "/bin/fb0")))
                 :extra-files (list (cons "/extra/fb0" (fb0-elf)))
                 :timeout 300)))
    (has output "FB0-STATUS 42")))

;;; ring 3's x87/SSE state and FS base (STRATEGY.md M11 step 4)

(defun xmm-value (n)
  "Return the distinct five-byte repeated pattern STATE-ELF uses to detect changes to XMM register N."
  (* (+ n 1) #x0101010101))

(defun movq-xmm (direction n)
  "The bytes of MOVQ between RAX and XMMn: :to-xmm (66 REX.W 0F 6E) or :from-xmm (66 REX.W 0F 7E)."
  `(:data :byte #x66 ,(if (< n 8) #x48 #x4C) #x0F ,(if (eq direction :to-xmm) #x6E #x7E)
          ,(logior #xC0 (ash (logand n 7) 3))))

(defun state-elf ()
  "A static executable that sets its FS base (arch_prctl) to a page whose first word is #x1234, all
sixteen XMM registers and MXCSR = #x7F80 (round toward zero), then makes 20,000 getpid calls,
checking all of them after each; exits 42, or 1 at the first difference."
  (let ((code (lap:assemble
               `((mov :edi #x1002)
                 (mov :esi #x600000)
                 (mov :eax 158)
                 (:data :byte #x0F #x05)
                 (test :rax :rax)
                 (jne :bad)
                 ,@(do ((n 0 (1+ n))
                        (forms '() (revappend `((mov :rax ,(xmm-value n)) ,(movq-xmm :to-xmm n)) forms)))
                       ((= n 16) (nreverse forms)))
                 (push #x7F80)
                 (:data :byte #x0F #xAE #x14 #x24)      ; ldmxcsr [rsp]
                 (mov :r12d 20000)
                 (:label :round)
                 (mov :eax 39)
                 (:data :byte #x0F #x05)
                 ,@(do ((n 0 (1+ n))
                        (forms '() (revappend `(,(movq-xmm :from-xmm n) (mov :rcx ,(xmm-value n))
                                                (cmp :rax :rcx) (jne :bad))
                                              forms)))
                       ((= n 16) (nreverse forms)))
                 (:data :byte #x0F #xAE #x1C #x24)      ; stmxcsr [rsp]
                 (cmp :dword (@ :rsp) #x7F80)
                 (jne :bad)
                 (:data :byte #x64 #x48 #x8B #x04 #x25 0 0 0 0)   ; mov rax, fs:[0]
                 (cmp :rax #x1234)
                 (jne :bad)
                 (sub :r12 1)
                 (jne :round)
                 (mov :edi 42)
                 (mov :eax 231)
                 (:data :byte #x0F #x05)
                 (:label :bad)
                 (mov :edi 1)
                 (mov :eax 231)
                 (:data :byte #x0F #x05))
               :origin #x401000 :enforce-pic nil)))
    (djos-elf-image:elf-executable
     (list (djos-elf-image:elf-segment #x401000 code)
           (djos-elf-image:elf-segment #x600000 (vector #x34 #x12 0 0 0 0 0 0) :flags 6))
     #x401000)))

(test ring3-state-preserved
  "A ring-3 program's XMM registers, MXCSR and FS base survive 20,000 system calls and every
preemption while Lisp threads compute with floats and collect on two CPUs (STRATEGY.md M11 step 4)."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (djos-system::write-file-bytes
                    "/bin/state" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/state")))
                   (let* ((floats (mapcar (lambda (k)
                                            (declare (ignore k))
                                            (djos-system::make-thread
                                             (lambda ()
                                               (let ((x 0d0) (l '()))
                                                 (dotimes (i 300000 x)
                                                   (setq x (+ x (sqrt (float i 1d0))))
                                                   (when (zerop (mod i 10)) (push (* x 1.5d0) l)))))))
                                          '(1 2)))
                          (programs (mapcar (lambda (k)
                                              (declare (ignore k))
                                              (djos-system::make-thread
                                               (lambda () (djos-system::run-program "/bin/state"))))
                                            '(1 2))))
                     (format t "~&STATE-STATUSES ~S~%" (mapcar #'djos-system::join-thread programs))
                     ;; CR4.SMEP and CR4.SMAP are on wherever CPUID offers them
                     (let ((features (djos-system::%cpuid 7 0 1)) (cr4 (djos-system::%cr4)))
                       (format t "~&SMEP-SMAP ~S ~S~%"
                               (list (logbitp 7 features) (logbitp 20 features))
                               (list (logbitp 20 cr4) (logbitp 21 cr4))))
                     (format t "~&FLOATS ~S~%" (mapcar (lambda (th) (floatp (djos-system::join-thread th))) floats))))
                 :extra-files (list (cons "/extra/state" (state-elf)))
                 ;; a CPU model that offers SMEP and SMAP, where the accelerator has them
                 :qemu-arguments '("-smp" "2" "-cpu" "max") :timeout 300)))
    (is (search "STATE-STATUSES (42 42)" output) "~A" (text-tail output 2000))
    (is (search "FLOATS (T T)" output))
    (let* ((p (search "SMEP-SMAP " output))
           (line (and p (subseq output (+ p 10) (position #\Newline output :start p)))))
      (is (stringp line) "no SMEP-SMAP line")
      (when line
        (format t "~&; SMEP-SMAP (offered) (on): ~A~%" line)
        (with-input-from-string (in line)
          (is (equal (read in) (read in))))))))

;;; process lifetime (D86, STRATEGY.md M11 step 5)

;;; ---- the cost of a system call (D90, STRATEGY.md M11 step 9)

(defparameter *system-call-cycles* 30000
  "The most cycles a getpid round trip may cost on average (D90): entry, the Lisp dispatcher and
exit.  Under WHPX it costs about 6,700 alone and about 13,700 while the whole suite runs beside
it, with or without global pages; neither WHPX nor TCG offers the guest PCID.")

;;; the AVX and AVX-512 state (D226, D228)

(defun numbered-register (prefix n)
  "The register PREFIX N, as :ZMM31."
  (intern (format nil "~A~D" prefix n) "KEYWORD"))

(defun register-moves (load? address instruction prefix count bytes &optional (start 0))
  "INSTRUCTIONs that load the registers PREFIX 0 to COUNT - 1, BYTES each, from ADDRESS + START on, or with LOAD? false
store them there.  ADDRESS is a number or a register."
  (mapcar (lambda (n)
            (let* ((register (numbered-register prefix n)) (offset (+ start (* bytes n)))
                   (place `(@ ,(if (integerp address) (+ address offset) `(+ ,address ,offset)))))
              (if load? `(,instruction ,register ,place) `(,instruction ,place ,register))))
          (integer-range 0 count)))

(defun xmm-moves (load? address)
  "REGISTER-MOVES for XMM0-15: 256 bytes."
  (register-moves load? address 'movdqu "XMM" 16 16))

(defun ymm-moves (load? address)
  "REGISTER-MOVES for YMM0-15: 512 bytes."
  (register-moves load? address 'vmovdqu "YMM" 16 32))

(defun zmm-moves (load? address)
  "REGISTER-MOVES for ZMM0-31 and then the low 16 bits of K0-7: 2,064 bytes."
  (append (register-moves load? address 'vmovdqu64 "ZMM" 32 64)
          (register-moves load? address 'kmovw "K" 8 2 2048)))

(defun zmm-clear ()
  "Instructions that zero ZMM0-31 and K0-7."
  `((vzeroall)
    ,@(mapcar (lambda (n) (let ((r (numbered-register "ZMM" n))) `(vpxorq ,r ,r ,r))) (integer-range 16 32))
    ,@(mapcar (lambda (n) (let ((k (numbered-register "K" n))) `(kxorw ,k ,k ,k))) (integer-range 0 8))))

(defun zmm-frame-check ()
  "In a signal handler, with RCX = the frame's XSAVE area: ZMM16 and K0-3 are where CPUID says they are, and
the area ends after ZMM31, with the second magic; else to :EXIT.  (Leaf #xD's own size for XCR0 is no measure: WHPX's
guests see 576 whatever XCR0 holds.)  Clobbers RAX, RBX, RCX, RDX and RSI."
  `((mov :rsi :rcx)
    (mov :eax #xD) (mov :ecx 5) (cpuid)
    (mov :eax (@ (+ :rsi :rbx))) (and :eax #xFFFF) (movzx :edx :word (@ #x600800)) (cmp :eax :edx) (jne :exit)
    (mov :eax #xD) (mov :ecx 7) (cpuid)
    (mov :rax (@ (+ :rsi :rbx))) (cmp :rax (@ ,(+ #x600000 (* 16 64)))) (jne :exit)
    (add :ebx 1024)
    (cmp (@ (+ :rsi 480)) :ebx) (jne :exit)
    (cmp :dword (@ (+ :rsi :rbx)) #x46505845) (jne :exit)))

(defun avx-elf (&key (components 6) (words 64) (moves #'ymm-moves) (clear '((vzeroall))) frame-check)
  "A static executable that fills YMM0-15 with a pattern of its process id and checks them in a forked
child and after each of 20,000 getpid calls, every 64th followed by a signal whose handler checks the
frame's high half of YMM0 and zeroes the registers.  Exits 42; 43 when CPUID and XCR0 offer no AVX; 1
at a changed register, 2 after a bad signal frame, 3 for a bad child, 4 without a signal.  COMPONENTS are the
bits it wants in XCR0; MOVES, CLEAR and FRAME-CHECK say which registers it uses, WORDS how many words they take."
  (let* ((pattern #x600000) (seen #x600C00) (action #x601800) (count #x601900) (status #x601908)
         (code (lap:assemble
                `((mov :eax 1) (cpuid)
                  (and :ecx #x18000000) (cmp :ecx #x18000000)    ; OSXSAVE, AVX
                  (mov :edi 43) (jne :exit)
                  (xor :ecx :ecx) (xgetbv) (and :eax ,components) (cmp :eax ,components) (mov :edi 43) (jne :exit)
                  (mov :eax 39) (syscall)
                  (mov :ebp :eax)                                ; the process id
                  (shl :rax 32)
                  (mov :ebx ,pattern) (mov :ecx ,words)
                  (:label :fill)
                  (add :rax #x01010101)
                  (mov (@ :rbx) :rax) (add :rbx 8) (sub :ecx 1) (jne :fill)
                  (lea :rax (@ :handler)) (mov (@ ,action) :rax)
                  (mov :qword (@ ,(+ action 8)) #x04000004)      ; SA_SIGINFO SA_RESTORER
                  (lea :rax (@ :restorer)) (mov (@ ,(+ action 16)) :rax)
                  (mov :edi 10) (mov :esi ,action) (xor :edx :edx) (mov :r10d 8)
                  (mov :eax 13) (syscall)
                  ,@(funcall moves t pattern)
                  (mov :eax 57) (syscall)                        ; fork: the child checks its copy
                  (test :eax :eax) (je :child)
                  (mov :rdi :rax) (mov :esi ,status) (xor :edx :edx) (xor :r10d :r10d)
                  (mov :eax 61) (syscall)
                  (cmp :dword (@ ,status) 0) (mov :edi 3) (jne :exit)
                  (mov :r12d 20000)
                  (:label :round)
                  (mov :eax 39) (syscall)
                  (test :r12d 63) (jne :no-signal)
                  (mov :edi :ebp) (mov :esi 10) (mov :eax 62) (syscall)
                  (:label :no-signal)
                  (call :check)
                  (sub :r12d 1) (jne :round)
                  (cmp :dword (@ ,count) 0) (mov :edi 4) (je :exit)
                  (mov :edi 42)
                  (:label :exit)
                  (mov :eax 231) (syscall)
                  (:label :child)
                  (call :check) (xor :edi :edi) (jmp :exit)
                  (:label :check)
                  ,@(funcall moves nil seen)
                  (mov :ebx ,pattern) (mov :ecx ,words)
                  (:label :compare)
                  (mov :rax (@ :rbx)) (cmp :rax (@ (+ :rbx ,(- seen pattern))))
                  (mov :edi 1) (jne :exit)
                  (add :rbx 8) (sub :ecx 1) (jne :compare)
                  (ret)
                  ;; RDX = the ucontext: UC_FP_XSTATE, FP_XSTATE_MAGIC1 and YMM0's high half
                  (:label :handler)
                  (mov :edi 2)
                  (test :dword (@ :rdx) 1) (je :exit)
                  (mov :rcx (@ (+ :rdx 224)))
                  (cmp :dword (@ (+ :rcx 464)) #x46505853) (jne :exit)
                  (mov :rax (@ (+ :rcx 576))) (cmp :rax (@ ,(+ pattern 16))) (jne :exit)
                  ,@frame-check
                  ,@clear
                  (add :dword (@ ,count) 1)
                  (ret)
                  (:label :restorer)
                  (mov :eax 15) (syscall))
                :origin #x401000 :enforce-pic nil)))
    (djos-elf-image:elf-executable
     (list (djos-elf-image:elf-segment #x401000 code)
           (djos-elf-image:elf-segment #x600000 #() :memory-size 8192 :flags 6))
     #x401000)))

(defun avx-512-elf ()
  "AVX-ELF's program for ZMM0-31 and K0-7."
  (avx-elf :components #xE6 :words 258 :moves #'zmm-moves :clear (zmm-clear) :frame-check (zmm-frame-check)))

(defun small-altstack-elf (size)
  "A static executable that takes a signal on an alternate stack of SIZE bytes, in the middle of its memory.
Exits 42 from the handler."
  (let ((action #x600000) (stack #x600100) (base #x602000))
    (djos-elf-image:elf-executable
     (list (djos-elf-image:elf-segment
            #x401000
            (lap:assemble
             `((mov :qword (@ ,stack) ,base) (mov :qword (@ ,(+ stack 16)) ,size)
               (mov :edi ,stack) (xor :esi :esi) (mov :eax 131) (syscall)   ; sigaltstack
               (lea :rax (@ :handler)) (mov (@ ,action) :rax)
               (mov :qword (@ ,(+ action 8)) #x0C000004)                      ; SA_SIGINFO SA_RESTORER SA_ONSTACK
               (mov (@ ,(+ action 16)) :rax)
               (mov :edi 10) (mov :esi ,action) (xor :edx :edx) (mov :r10d 8) (mov :eax 13) (syscall)
               (mov :eax 39) (syscall)
               (mov :edi :eax) (mov :esi 10) (mov :eax 62) (syscall)
               (mov :edi 1) (mov :eax 231) (syscall)
               (:label :handler)
               (mov :edi 42) (mov :eax 231) (syscall))
             :origin #x401000 :enforce-pic nil))
           (djos-elf-image:elf-segment #x600000 #() :memory-size 32768 :flags 6))
     #x401000)))

(defun avx-output (cpu forms)
  "What a boot with the QEMU CPU prints that runs FORMS with AVX-ELF's program in /bin/avx, AVX-512-ELF's in
/bin/avx512, and SMALL-ALTSTACK-ELF's with 2048 and 4096 bytes in /bin/altstack and /bin/bigstack."
  (boot-split
   `((in-package "DJOS-CL-USER")
     (djos-system::load-warm-modules :verbose nil)
     (dolist (name '("avx" "avx512" "altstack" "bigstack"))
       (djos-system::write-file-bytes
        (concatenate 'string "/bin/" name)
        (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes (concatenate 'string "/extra/" name)))))
     ,@forms)
   :extra-files (list (cons "/extra/avx" (avx-elf)) (cons "/extra/avx512" (avx-512-elf))
                      (cons "/extra/altstack" (small-altstack-elf 2048)) (cons "/extra/bigstack" (small-altstack-elf 4096)))
   :qemu-arguments (list "-smp" "2" "-cpu" cpu) :timeout 300))

(test avx-state-preserved
  "D226: the kernel turns AVX on, and the whole YMM registers survive system calls, fork, signals and
preemption in three ring-3 programs at once, and in four Lisp threads that spin with a value in YMM0
while collections run and an interrupt's function zeroes the registers of each."
  (let ((output
          (avx-output
           "max"
           '((format t "~&AVX-ON ~S~%" (djos-system::avx?))
             (let* ((gate (djos-system::%dma-allocate 4096))
                    (programs (progn
                                (djos-system::%mem-set32 gate 0)
                                (mapcar (lambda (k) (declare (ignore k)) (djos-system::run-program "/bin/avx" :wait nil)) '(1 2 3))))
                    (workers
                      (mapcar (lambda (k)
                                (djos-system::make-thread
                                 (lambda ()
                                   (djos-system::%lap ((:rdi gate :raw) (:rax k :raw)) (:rax :raw :pa nil)
                                     (vmovq :xmm1 :rax)
                                     (vinsertf128 :ymm0 :ymm1 :xmm1 1)
                                     (lock (add :dword (@ (+ :rdi 4)) 1))
                                     (:label :waiting)
                                     (pause)
                                     (cmp :dword (@ :rdi) 1)
                                     (jne :waiting)
                                     (vextractf128 :xmm1 :ymm0 1)
                                     (vmovq :rax :xmm1)))))
                              '(1001 1002 1003 1004)))
                    (interrupted 0))
               (wait-until (lambda () (= 4 (djos-system::%mem-ref32 (+ gate 4)))))
               (dolist (worker workers)
                 (djos-system::interrupt-thread
                  worker (lambda ()
                           (djos-system::%lap () nil (vzeroall))
                           (djos-system::without-interrupts (incf interrupted)))))
               (dotimes (k 20) (djos-system::%gc 0) (sleep 0.02))
               (wait-until (lambda () (= interrupted 4)))
               (djos-system::%mem-set32 gate 1)
               (format t "~&AVX-LISP ~S~%" (mapcar #'djos-system::join-thread workers))
               (format t "~&AVX-PROGRAMS ~S~%"
                       (mapcar (lambda (p) (djos-system::process/exit-code (djos-system::process-wait p))) programs)))))))
    (has output "AVX-ON T" "AVX-LISP (1001 1002 1003 1004)" "AVX-PROGRAMS (42 42 42)")))

(test avx-512-state-preserved
  "D228: where the CPU has AVX-512 the kernel turns it on, and ZMM0-31 and K0-7 survive as in
AVX-STATE-PRESERVED, beside a program that uses only AVX.  A signal frame that does not fit its stack is SIGSEGV."
  (let ((output
          (avx-output
           "max"
           `((format t "~&AVX-512-ON ~S~%" (djos-system::avx-512?))
             (when (djos-system::avx-512?)
               (format t "~&ALTSTACKS ~S~%"
                       (mapcar (lambda (path)
                                 (multiple-value-list (djos-system::run-program path)))
                               '("/bin/altstack" "/bin/bigstack")))
               (let* ((gate (djos-system::%dma-allocate 4096))
                      (programs (progn
                                  (djos-system::%mem-set32 gate 0)
                                  (mapcar (lambda (path) (djos-system::run-program path :wait nil))
                                          '("/bin/avx512" "/bin/avx" "/bin/avx512"))))
                      (workers
                        (mapcar (lambda (k)
                                  (djos-system::make-thread
                                   (lambda ()
                                     (djos-system::%lap ((:rdi gate :raw) (:rax k :raw)) (:rax :raw :pa nil)
                                       (vpbroadcastq :zmm31 :rax)
                                       (kmovw :k7 :eax)
                                       (lock (add :dword (@ (+ :rdi 4)) 1))
                                       (:label :waiting)
                                       (pause)
                                       (cmp :dword (@ :rdi) 1)
                                       (jne :waiting)
                                       (vextracti64x4 :ymm1 :zmm31 1)
                                       (vextracti128 :xmm1 :ymm1 1)
                                       (vmovq :rax :xmm1)
                                       (kmovw :ecx :k7)
                                       (shl :rcx 16)
                                       (add :rax :rcx)))))
                                '(1001 1002 1003 1004)))
                      (interrupted 0))
                 (wait-until (lambda () (= 4 (djos-system::%mem-ref32 (+ gate 4)))))
                 (dolist (worker workers)
                   (djos-system::interrupt-thread
                    worker (lambda ()
                             (djos-system::%lap () nil ,@(zmm-clear))
                             (djos-system::without-interrupts (incf interrupted)))))
                 (dotimes (k 20) (djos-system::%gc 0) (sleep 0.02))
                 (wait-until (lambda () (= interrupted 4)))
                 (djos-system::%mem-set32 gate 1)
                 (format t "~&AVX-512-LISP ~S~%" (mapcar (lambda (w) (- (djos-system::join-thread w) (ash 1001 16) 1001)) workers))
                 (format t "~&AVX-512-PROGRAMS ~S~%"
                         (mapcar (lambda (p) (djos-system::process/exit-code (djos-system::process-wait p))) programs))))))))
    (if (search "AVX-512-ON NIL" output)
        (skip "this CPU, or QEMU's accelerator, has no AVX-512")
        (has output "ALTSTACKS ((NIL 11) (42 NIL))" "AVX-512-ON T" "AVX-512-LISP (0 65537 131074 196611)" "AVX-512-PROGRAMS (42 42 42)"))))

(test avx-512-absent
  "D228: on a CPU with AVX alone the kernel turns only that on, and programs see that."
  (let ((output (avx-output "max,-avx512f"
                            '((format t "~&AVX-ON ~S ~S~%" (djos-system::avx?) (djos-system::avx-512?))
                              (format t "~&AVX-PROGRAMS ~S~%"
                                      (list (djos-system::run-program "/bin/avx") (djos-system::run-program "/bin/avx512")))))))
    (has output "AVX-ON T NIL" "AVX-PROGRAMS (42 43)")))

(test avx-absent
  "D226: on a CPU without XSAVE the kernel leaves AVX off, and programs see that and run."
  (let ((output (avx-output "qemu64"
                            '((format t "~&AVX-ON ~S~%" (djos-system::avx?))
                              (format t "~&AVX-PROGRAM ~S~%" (djos-system::run-program "/bin/avx"))))))
    (has output "AVX-ON NIL" "AVX-PROGRAM 43")))

(defun fault-register-forms (name available bytes moves clear)
  "Guest forms that print NAME and, if the form AVAILABLE is true, what four threads at once found: T if the registers of
MOVES (XMM-MOVES...), BYTES in all, and a word of the values buffer were the same after each of 32 page faults,
whose handler runs CLEAR, collects and returns three values.  Every other word of the registers is a young
object's address, which the collection must not take for a reference."
  (let ((touch (intern (format nil "~A-TOUCH" name) "DJOS-CL-USER"))
        (check (intern (format nil "~A-CHECK" name) "DJOS-CL-USER"))
        (second-value `(@ (+ :r13 ,(+ djos-constants:+values-offset+ 8)))))
    `((defun ,touch (address from to)
        (djos-system::%lap ((:rdi address :raw) (:rsi from :raw) (:rcx to :raw)) (:rax :raw :pa nil)
          ,@(funcall moves t :rsi)
          (mov :qword ,second-value 2468)
          (mov :al (@ :rdi))            ; the page fault
          (mov :rax ,second-value)
          ,@(funcall moves nil :rcx)))
      (defun ,check (k)
        (let* ((from (djos-system::%dma-allocate 4096)) (to (djos-system::%dma-allocate 4096)) (good 0)
               (region (djos-system::make-memory-region
                        (* 32 4096)
                        :fill (lambda (region offset address)
                                (declare (ignore region offset address))
                                (djos-system::%lap () nil ,@clear)
                                (djos-system::%gc 0)
                                (values 1 2 3)))))
          (dotimes (page 32)
            (let ((object (list k page)))
              (dotimes (i ,(floor bytes 8))
                (let ((word (if (evenp i)
                                (djos-system::%lap ((:rax object)) (:rax :raw))
                                (* (+ 1 i (* 977 page) (* 31 k)) #x9E3779B1))))
                  (djos-system::%mem-set32 (+ from (* 8 i)) (ldb (byte 32 0) word))
                  (djos-system::%mem-set32 (+ from (* 8 i) 4) (ldb (byte 32 32) word))))
              (when (and (= 2468 (,touch (+ (djos-system::memory-region/address region) (* page 4096)) from to))
                         (dotimes (i ,(floor bytes 4) t)
                           (unless (= (djos-system::%mem-ref32 (+ from (* 4 i))) (djos-system::%mem-ref32 (+ to (* 4 i))))
                             (return nil)))
                         (equal object (list k page)))
                (incf good))))
          (djos-system::destroy-memory-region region)
          (or (= good 32) good)))
      (format t "~&~A ~S~%" ,name
              (if ,available
                  (mapcar #'djos-system::join-thread
                          (mapcar (lambda (k) (djos-system::make-thread (lambda () (,check k)))) '(1 2 3 4)))
                  :absent)))))

(test page-fault-registers
  "D242: code that a page fault interrupts keeps its XMM, YMM, ZMM and opmask registers and its multiple values, whatever the
handler does with them, on this PC's CPU and on one without AVX."
  (flet ((output (cpu)
           (boot-split `((in-package "DJOS-CL-USER")
                         (djos-system::load-warm-modules :verbose nil)
                         ,@(fault-register-forms "XMM-KEPT" t 256 #'xmm-moves
                                                 (mapcar (lambda (n) (let ((r (numbered-register "XMM" n))) `(pxor ,r ,r)))
                                                         (integer-range 0 16)))
                         ,@(fault-register-forms "YMM-KEPT" '(djos-system::avx?) 512 #'ymm-moves '((vzeroall)))
                         ,@(fault-register-forms "ZMM-KEPT" '(djos-system::avx-512?) 2064 #'zmm-moves (zmm-clear)))
                       :qemu-arguments (list "-smp" "4" "-cpu" cpu) :timeout 300)))
    (let ((output (output "max")))
      (has output "XMM-KEPT (T T T T)" "YMM-KEPT (T T T T)")
      (is (or (search "ZMM-KEPT (T T T T)" output) (search "ZMM-KEPT :ABSENT" output)) "~A" (text-tail output 1000)))
    (has (output "qemu64") "XMM-KEPT (T T T T)" "YMM-KEPT :ABSENT" "ZMM-KEPT :ABSENT")))

(defun cost-elf ()
  "A static executable that times, with RDTSC, 100,000 getpid calls, and then 20,000 rounds of a
getpid call and a write to each of 128 pages, and writes the cycles of each on standard output as
\"CALL-CYCLES n\" and \"ROUND-CYCLES n\".  When every crossing flushes the TLB, each round misses on
all 128 pages again."
  (flet ((timed (label count body)
           "Emit a counted loop over BODY that prints average TSC cycles under LABEL."
           `((mov :r12d ,count)
             (:data :byte #x0F #x31)                ; rdtsc
             (shl :rdx 32)
             (or :rax :rdx)
             (mov :r13 :rax)
             (:label ,(intern (format nil "~A-LOOP" label) "KEYWORD"))
             ,@body
             (sub :r12 1)
             (jne ,(intern (format nil "~A-LOOP" label) "KEYWORD"))
             (:data :byte #x0F #x31)
             (shl :rdx 32)
             (or :rax :rdx)
             (sub :rax :r13)
             (xor :edx :edx)
             (mov :ecx ,count)
             (div :rcx)
             (mov :r14 ,(if (string= label "CALL") #x500000 #x500010))
             (call :print))))
    (let ((code (lap:assemble
                 `(,@(timed "CALL" 100000 '((mov :eax 39) (:data :byte #x0F #x05)))
                   ,@(timed "ROUND" 20000
                            `((mov :eax 39)
                              (:data :byte #x0F #x05)
                              (mov :ecx #x600000)
                              (:label :touch)
                              (mov (@ :rcx) :eax)
                              (add :rcx 4096)
                              (cmp :rcx ,(+ #x600000 (* 128 4096)))
                              (jb :touch)))
                   (xor :edi :edi)
                   (mov :eax 231)
                   (:data :byte #x0F #x05)
                   ;; PRINT: R14 = a 16-byte label, RAX = the number: writes "label number\n"
                   (:label :print)
                   (mov :rsi #x780040)
                   (mov :byte (@ :rsi) 10)
                   (mov :ecx 10)
                   (:label :digit)
                   (xor :edx :edx)
                   (div :rcx)
                   (add :edx 48)
                   (sub :rsi 1)
                   (mov (@ :rsi) :dl)
                   (test :rax :rax)
                   (jne :digit)
                   (mov :rcx 16)
                   (:label :label-copy)
                   (sub :rsi 1)
                   (sub :rcx 1)
                   (mov :dl (@ (+ :r14 :rcx)))
                   (mov (@ :rsi) :dl)
                   (test :rcx :rcx)
                   (jne :label-copy)
                   (mov :edx #x780041)
                   (sub :rdx :rsi)
                   (mov :edi 1)
                   (mov :eax 1)
                   (:data :byte #x0F #x05)
                   (ret))
                 :origin #x401000 :enforce-pic nil))
          (labels (map '(vector (unsigned-byte 8)) #'char-code
                       (format nil "~16A~16A" (format nil "~%CALL-CYCLES ") (format nil "~%ROUND-CYCLES ")))))
      (djos-elf-image:elf-executable
       (list (djos-elf-image:elf-segment #x401000 code)
             (djos-elf-image:elf-segment #x500000 labels :flags 4)
             (djos-elf-image:elf-segment #x600000 #() :memory-size (* 128 4096) :flags 6)
             (djos-elf-image:elf-segment #x780000 #() :memory-size 4096 :flags 6))
       #x401000))))

(test system-call-cost
  "A getpid round trip costs under *SYSTEM-CALL-CYCLES* cycles (D90, STRATEGY.md M11 step 9), under
-cpu max and under QEMU's default CPU model; both are reported, with whether CPUID offers PCID and
CR4.PCIDE is on.  Where it is, the kernel's CR3 keeps the TLB on entry and a process's PCID keeps
it on exit, so the rounds of a call and 128 page writes no longer miss on every page."
  (flet ((measure (cpu)
           "Boot the cost probe on CPU or the default model and return PCID and cycle readings."
           (let ((output (boot-split
                          `((in-package "DJOS-CL-USER")
                            (djos-system::load-warm-modules :verbose nil)
                            (djos-system::write-file-bytes
                             "/bin/cost" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/cost")))
                            (format t "~&PCID ~S ~S~%" (logbitp 17 (djos-system::%cpuid 1 0 2)) (logbitp 17 (djos-system::%cr4)))
                            (format t "~&COST-STATUS ~S~%" (djos-system::run-program "/bin/cost")))
                          :extra-files (list (cons "/extra/cost" (cost-elf)))
                          :qemu-arguments (and cpu (list "-cpu" cpu)) :timeout 300)))
             (is (search "COST-STATUS 0" output) "~A" (text-tail output 2000))
             (let ((pcid (search "PCID " output)))
               (list :pcid (and pcid (subseq output (+ pcid 5) (position #\Newline output :start pcid)))
                     :call (output-number "CALL-CYCLES" output)
                     :round (output-number "ROUND-CYCLES" output))))))
    (let ((max (measure "max")) (default (measure nil)))
      (format t "~&; system calls, -cpu max: ~S~%; system calls, default model: ~S~%" max default)
      (dolist (measured (list max default))
        (is (and (numberp (getf measured :call)) (< (getf measured :call) *system-call-cycles*))
            "a getpid round trip took ~S cycles, not under ~D" (getf measured :call) *system-call-cycles*)
        ;; where CPUID offers PCID the kernel turns it on
        (is (member (getf measured :pcid) '("NIL NIL" "T T") :test #'equal)
            "PCID offered, but CR4.PCIDE ~S" (getf measured :pcid))))))
