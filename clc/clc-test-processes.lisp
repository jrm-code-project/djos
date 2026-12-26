;;; -*- mode: lisp; -*-
;;; Processes on the target (D85, D90; split from clc-test.lisp): their memory and its end, the kernel's checks of their
;;; addresses, copy on write, threads and signals.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

;;; ---- frames above 4 GiB (D90, STRATEGY.md M11 step 9)

(test canonical-heap
  "Exercise first touch and copying past the 32-bit offset boundary with a low DMA pool."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defvar *high-data* (make-array 8388608 :element-type '(unsigned-byte 8) :initial-element 93))
             (djos-system::%gc 3)
             (let ((code (djos-system::%code-allocate 16))
                   (dma (djos-system::%dma-allocate 4096))
                   (address (djos-system::%lap ((:rax *high-data*)) (:rax :raw) (and :rax -16))))
               (format t "~&HIGH-HEAP ~S ~S ~S ~S ~S ~D ~D~%"
                       (<= #.djos-constants:+immobile-space-start+ code
                           #.(1- (+ djos-constants:+immobile-space-start+ djos-constants:+immobile-space-size+)))
                       (< 0 dma #x100000000)
                       (> address #.(+ djos-constants:+dynamic-space-start+ #x100000000))
                       (>= (djos-system::%word #.(djos-constants:static-address :heap-physical)) #x100000000)
                       (plusp (djos-system::%word #.(djos-constants:static-address :heap-faults)))
                       (aref *high-data* 8388607) (djos-system::gc-verify))))
           :memory 16384 :qemu-arguments '("-smp" "2"))))
    (is (search "HIGH-HEAP T T T T T 93 0" output) "~A" (subseq output (max 0 (- (length output) 900))))))

(test high-frames
  "With 3 GiB, of which QEMU's q35 puts 1 GiB above 4 GiB, the UEFI stage records that region and
identity-maps it, and the frame pool takes its chunks from it first (D90, STRATEGY.md M11 step 9):
an address space's pages are frames above 4 GiB that Lisp reads and writes through their identity
addresses; busybox sh forks and pipes on such frames; and the pool ends where it began."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (let ((bytes (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/busybox"))))
                     (dolist (name '("sh" "cat" "wc" "tr"))
                       (djos-system::write-file-bytes (format nil "/bin/~A" name) bytes)))
                   (let ((count (djos-system::interrupt-field 336)) (regions '()))
                     (dotimes (k count)
                       (push (list (djos-system::interrupt-field (+ 344 (* 32 k)))
                                   (djos-system::interrupt-field (+ 352 (* 32 k))))
                             regions))
                     (format t "~&HIGH-REGIONS ~D ~S~%" count (reverse regions)))
                   (defparameter *frames-before* (- (djos-system::pool-frames-used) (djos-system::page-cache-frames)))
                   (let* ((space (djos-system::address-space-create))
                          (frames (let ((l '()))
                                    (dotimes (k 600 (nreverse l))
                                      (push (djos-system::%user-map space (* (+ 16 k) 4096)) l)))))
                     ;; every frame its own page: written through its identity address, read back
                     (dolist (frame frames) (djos-system::%mem-set32 (+ frame 8) (logand frame #xFFFFFFF)))
                     (format t "~&HIGH-PAGES ~D ~D ~S~%"
                             (count-if (lambda (frame) (>= frame #x100000000)) frames)
                             (length frames)
                             (every (lambda (frame) (= (djos-system::%mem-ref32 (+ frame 8)) (logand frame #xFFFFFFF)))
                                    frames))
                     (djos-system::%address-space-free space))
                   (let* ((status nil)
                          (text (with-output-to-string (s)
                                  (setq status (djos-system::run-program
                                                "/bin/sh" :arguments '("-c" "echo one two | wc -w; x=$(echo high | tr a-z A-Z); echo $x")
                                                          :output s :error-output s)))))
                     (format t "~&HIGH-SH ~S ~S~%" status text))
                   (wait-until (lambda () (= *frames-before* (- (djos-system::pool-frames-used) (djos-system::page-cache-frames)))))
                   (format t "~&HIGH-FRAMES ~D ~D~%" *frames-before* (- (djos-system::pool-frames-used) (djos-system::page-cache-frames))))
                 :extra-files (list (cons "/extra/busybox" (busybox-octets)))
                 :memory 3072 :timeout 600)))
    (let ((regions (search "HIGH-REGIONS " output)))
      (is (and regions (plusp (output-number "HIGH-REGIONS" output)))
          "no region above 4 GiB recorded: ~A" (subseq output (max 0 (- (length output) 1500))))
      (when regions (format t "~&; ~A~%" (subseq output regions (position #\Newline output :start regions)))))
    (is (search "HIGH-PAGES 600 600 T" output) "pages not above 4 GiB, or not read back: ~A"
        (let ((p (search "HIGH-PAGES" output))) (and p (subseq output p (position #\Newline output :start p)))))
    (is (search (format nil "HIGH-SH 0 ~S" (format nil "2~%HIGH~%")) output)
        "busybox sh: ~A" (let ((p (search "HIGH-SH" output))) (and p (subseq output p (min (length output) (+ p 200))))))
    (let* ((p (search "HIGH-FRAMES " output))
           (numbers (and p (with-input-from-string (in output :start (+ p 12)) (list (read in) (read in))))))
      (is (and numbers (= (first numbers) (second numbers))) "the frame pool: ~S before and after" numbers))))

(defun lifetime-elf ()
  "A static executable whose argv[1]'s first letter picks what it does.  o: maps 64 KiB anonymous,
writes each page (faults that fill them), unmaps the second half, grows its brk heap by 64 KiB and
writes both ends, makes its first mmap page read-only and reads it, exits 0.  w and u: the same,
then writes the read-only page (w) or the unmapped half (u).  s: loads from address #x10.  i:
UD2.  d: divides by zero.  f: loops forever."
  (flet ((sys (n)
           "Emit a Linux system call numbered N with arguments already in registers."
           `((mov :eax ,n) (:data :byte #x0F #x05)))
         (exit (n)
           "Emit exit_group with status N to report the selected lifetime probe's result."
           `((mov :edi ,n) (mov :eax 231) (:data :byte #x0F #x05))))
    (let ((code (lap:assemble
                 `((mov :rax (@ (+ :rsp 16)))
                   (mov :rax (@ :rax))
                   (and :eax 255)
                   (mov :r14 :rax)
                   (cmp :eax ,(char-code #\s)) (je :segv)
                   (cmp :eax ,(char-code #\i)) (je :ill)
                   (cmp :eax ,(char-code #\d)) (je :fpe)
                   (cmp :eax ,(char-code #\f)) (je :forever)
                   ;; mmap(0, 65536, PROT_READ|PROT_WRITE, MAP_PRIVATE|MAP_ANONYMOUS, -1, 0)
                   (xor :edi :edi) (mov :esi 65536) (mov :edx 3) (mov :r10d #x22) (mov :r8 -1) (xor :r9d :r9d)
                   ,@(sys 9)
                   (cmp :rax 0) (jl :bad)
                   (mov :r12 :rax)
                   (xor :ecx :ecx)
                   (:label :touch)
                   (mov :byte (@ (+ :r12 :rcx)) 1)
                   (add :rcx 4096)
                   (cmp :rcx 65536)
                   (jb :touch)
                   ;; munmap(the second half)
                   (lea :rdi (@ (+ :r12 32768))) (mov :esi 32768)
                   ,@(sys 11)
                   (test :rax :rax) (jne :bad)
                   ;; brk(0), brk(+64 KiB), and both ends of the new heap
                   (xor :edi :edi)
                   ,@(sys 12)
                   (mov :r13 :rax)
                   (lea :rdi (@ (+ :r13 65536)))
                   ,@(sys 12)
                   (lea :rcx (@ (+ :r13 65536)))
                   (cmp :rax :rcx) (jne :bad)
                   (mov :byte (@ :r13) 1)
                   (mov :byte (@ (+ :r13 65535)) 1)
                   ;; mprotect(the first page, 4096, PROT_READ), then a read of it
                   (mov :rdi :r12) (mov :esi 4096) (mov :edx 1)
                   ,@(sys 10)
                   (test :rax :rax) (jne :bad)
                   (cmp :byte (@ :r12) 1) (jne :bad)
                   (cmp :r14d ,(char-code #\w)) (jne :not-w)
                   (mov :byte (@ :r12) 2)
                   (:label :not-w)
                   (cmp :r14d ,(char-code #\u)) (jne :not-u)
                   (mov :byte (@ (+ :r12 40000)) 2)
                   (:label :not-u)
                   ,@(exit 0)
                   (:label :bad)
                   ,@(exit 3)
                   (:label :segv)
                   (mov :rax (@ #x10))
                   ,@(exit 4)
                   (:label :ill)
                   (:data :byte #x0F #x0B)       ; ud2
                   ,@(exit 4)
                   (:label :fpe)
                   (xor :edx :edx)
                   (xor :eax :eax)
                   (xor :ecx :ecx)
                   (div :rcx)
                   ,@(exit 4)
                   (:label :forever)
                   (jmp :forever))
                 :origin #x401000 :enforce-pic nil)))
      (djos-elf-image:elf-executable (list (djos-elf-image:elf-segment #x401000 code)) #x401000))))

(defparameter *lifetime-modes*
  '(("o" 0 nil) ("s" nil 11) ("i" nil 4) ("d" nil 8) ("w" nil 11) ("u" nil 11))
  "Each mode of LIFETIME-ELF with the exit status and signal it ends with.")

(test process-lifetime
  "1,000 short-lived programs one after another (D86, STRATEGY.md M11 step 5): demand-filled mmap
and brk memory, munmap and mprotect; a #PF, #UD, #DE, a write to a read-only page and one to an
unmapped page each end their program with SIGSEGV, SIGILL or SIGFPE; a program looping in ring 3 is
ended by PROCESS-KILL.  Afterwards the frame pool holds exactly as many frames in use as before."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (djos-system::write-file-bytes
                    "/bin/life" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/life")))
                   ;; one run first, so that whatever a first run sets up once is counted before
                   (djos-system::run-program "/bin/life" :arguments '("o"))
                   (let ((before (djos-system::pool-frames-used)) (wrong '()) (counts (make-hash-table :test 'equal))
                         (start (get-internal-real-time)))
                     (dotimes (i 1000)
                       (destructuring-bind (mode code signal) (nth (mod i 6) ',*lifetime-modes*)
                         (multiple-value-bind (c s) (djos-system::run-program "/bin/life" :arguments (list mode))
                           (incf (gethash mode counts 0))
                           (unless (and (eql c code) (eql s signal))
                             (push (list i mode c s) wrong)))))
                     (format t "~&LIFE-WRONG ~S~%" (subseq (reverse wrong) 0 (min 5 (length wrong))))
                     (format t "~&LIFE-SECONDS ~,1F~%" (/ (- (get-internal-real-time) start) internal-time-units-per-second))
                     (let ((p (djos-system::run-program "/bin/life" :arguments '("f") :wait nil)))
                       (wait-until (lambda () (> (djos-system::pool-frames-used) before)))
                       (format t "~&LIFE-RUNNING ~S ~S~%" (djos-system::process-status p)
                               (> (djos-system::pool-frames-used) before))
                       (djos-system::process-kill p)
                       (djos-system::process-wait p)
                       (format t "~&LIFE-KILLED ~S ~S~%" (djos-system::process-status p) (djos-system::process/signal p)))
                     (format t "~&LIFE-FRAMES ~D ~D~%" before (djos-system::pool-frames-used))))
                 :extra-files (list (cons "/extra/life" (lifetime-elf)))
                 :qemu-arguments '("-smp" "2" "-cpu" "max") :timeout 900)))
    (flet ((tail ()
             "Return up to 3000 trailing characters of the process lifetime log for diagnostics."
             (subseq output (max 0 (- (length output) 3000)))))
      (is (search "LIFE-WRONG NIL" output) "~A" (tail))
      ;; a running program holds frames, so the count of frames in use moves
      (is (search "LIFE-RUNNING :RUNNING T" output) "~A" (tail))
      (is (search "LIFE-KILLED :SIGNALED 9" output) "~A" (tail))
      (let ((frames (search "LIFE-FRAMES " output)))
        (is (integerp frames) "~A" (tail))
        (when frames
          (with-input-from-string (in output :start (+ frames 12))
            (let ((before (read in)) (after (read in)))
              (is (eql before after) "frames in use ~S before, ~S after" before after)))))
      (dolist (key '("LIFE-SECONDS " "LIFE-FRAMES "))
        (let ((p (search key output)))
          (when p (format t "~&; ~A~%" (subseq output p (position #\Newline output :start p)))))))))

;;; addresses outside ring 3's half (D191)

(defparameter *kernel-range-calls*
  '(("munmap of the entry area" 22 11 -512 4096)
    ("munmap past the half" 22 11 #x7FFFFFFFF000 8192)
    ("munmap of 2^62 bytes" 22 11 #x10000000 #x4000000000000000)
    ("madvise of the entry area" 22 28 -512 4096 4)
    ("mmap of the entry area" 22 9 -512 4096 3 #x32 -1 0)
    ("mprotect of the entry area" 12 10 -512 4096 1)
    ("mprotect of -4096 bytes" 12 10 #x401000 -4096 1)
    ("mprotect of nothing" 0 10 #x401000 0 1)
    ("arch_prctl of 2^63" 1 158 #x1002 :top)
    ("arch_prctl of the entry area" 1 158 #x1002 -512)
    ("clone with TLS at 2^63" 1 56 #x3D0F00 #x500000 0 0 :top)
    ("munmap of a hole" 0 11 #x10000000 4096)
    ("mmap" 0 9 #x10000000 4096 3 #x32 -1 0))
  "System calls: what, the errno expected (0 for success), the number and the arguments: -512 stands for
the entry area's address, -512 GiB, and :TOP for 2^63, which is not canonical.")

(defun kernel-range-elf ()
  "A static executable that does what argv[1]'s first letter says: a, b, ... one of *KERNEL-RANGE-CALLS*, its
exit status the errno; S: UD2 with a SIGILL handler at 2^63; R: a getpid with RSP there, exit 0 after it;
F: loops forever."
  (flet ((sys (n) `((mov :eax ,n) (:data :byte #x0F #x05)))
         (constant (register value)
           (case value
             (-512 `((mov ,register -1) (shl ,register 39)))
             (:top `((mov ,register 1) (shl ,register 63)))
             (t `((mov ,register ,value)))))
         (label (k) (intern (format nil "CALL-~D" k) "KEYWORD")))
    (let ((code (lap:assemble
                 `((mov :rax (@ (+ :rsp 16)))
                   (mov :rax (@ :rax))
                   (and :eax 255)
                   ,@(mapcan (lambda (k) (list `(cmp :eax ,(+ k (char-code #\a))) `(je ,(label k))))
                             (integer-range 0 (length *kernel-range-calls*)))
                   (cmp :eax ,(char-code #\S)) (je :signal)
                   (cmp :eax ,(char-code #\R)) (je :stack)
                   (:label :forever) (jmp :forever)
                   ,@(apply #'append
                            (mapcar (lambda (call k)
                                      (destructuring-bind (number . arguments) (cddr call)
                                        `((:label ,(label k))
                                          ,@(apply #'append (mapcar (lambda (value register) (constant register value))
                                                                    arguments '(:rdi :rsi :rdx :r10 :r8 :r9)))
                                          ,@(sys number)
                                          (jmp :done))))
                                    *kernel-range-calls*
                                    (integer-range 0 (length *kernel-range-calls*))))
                   (:label :done)            ; an address is success too
                   (xor :edi :edi)
                   (cmp :rax 0) (jge :exit)
                   (sub :rdi :rax)
                   (:label :exit)
                   ,@(sys 231)
                   (:label :signal)
                   (sub :rsp 64)
                   ,@(constant :rax :top)
                   (mov (@ :rsp) :rax) (mov :qword (@ (+ :rsp 8)) #x4000000)
                   (mov (@ (+ :rsp 16)) :rax) (mov :qword (@ (+ :rsp 24)) 0)
                   (mov :edi 4) (mov :rsi :rsp) (xor :edx :edx) (mov :r10d 8)
                   ,@(sys 13)
                   (:data :byte #x0F #x0B)
                   (:label :stack)
                   ,@(constant :rsp :top)
                   ,@(sys 39)
                   (xor :edi :edi)
                   (jmp :exit))
                 :origin #x401000 :enforce-pic nil)))
      (djos-elf-image:elf-executable (list (djos-elf-image:elf-segment #x401000 code)) #x401000))))

(defun bad-entry-elf ()
  "An executable whose entry point is 2^63."
  (djos-elf-image:elf-executable (list (djos-elf-image:elf-segment #x401000 (lap:assemble '((:data :byte #x0F #x0B)) :origin #x401000)))
                                 (ash 1 63)))

(test ring3-kernel-range
  "Addresses outside ring 3's half, the kernel's or not canonical, cost a program an errno or its life and
never the system (D191): in system calls, where a signal handler, the program's entry, its stack or its FS
base should be, in brk near the half's end, and in Win32's VirtualAlloc, VirtualFree and VirtualProtect.  The
kernel's own functions refuse them too."
  (let ((output
          (boot-split
           `((in-package "DJOS-CL-USER")
             (djos-system::load-warm-modules :verbose nil)
             (dolist (name '("range" "entry"))
               (djos-system::write-file-bytes
                (concatenate 'string "/bin/" name)
                (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes (concatenate 'string "/extra/" name)))))
             (defun range (mode)
               (multiple-value-list (djos-system::run-program "/bin/range" :arguments (list (string mode)))))
             (format t "~&RK-START ~S~%" (range #\m))   ; a program that asks for nothing wrong
             (let ((before (djos-system::pool-frames-used)))
               (dotimes (k ,(length *kernel-range-calls*))
                 (format t "~&RK-~D ~S~%" k (range (code-char (+ k 97)))))
               (format t "~&RK-SIGNAL ~S~%" (range #\S))
               (format t "~&RK-STACK ~S~%" (range #\R))
               (format t "~&RK-ENTRY ~S~%" (multiple-value-list (djos-system::run-program "/bin/entry")))
               ;; what no system call lets through: the FS base itself, at the next return to ring 3
               (let ((p (djos-system::run-program "/bin/range" :arguments '("F") :wait nil)))
                 (sleep 1/10)
                 (djos-system::%frame-set (djos-system::process-task/block (first (djos-system::process/tasks p)))
                                          ,(djos-constants:thread-offset :fs-base) (ash 1 63))
                 (djos-system::process-wait p)
                 (format t "~&RK-FS ~S~%" (djos-system::process/signal p)))
               (format t "~&RK-FRAMES ~D~%" (- (djos-system::pool-frames-used) before)))
             (let* ((space (djos-system::address-space-create)) (top (- (ash 1 47) 4096)) (entry (- (ash 1 39))))
               (flet ((refused (function &rest arguments)
                        (handler-case (progn (apply function arguments) nil) (error () t))))
                 (format t "~&RK-FUNCTIONS ~S~%"
                         (list (refused #'djos-system::%user-unmap space entry 1)
                               (refused #'djos-system::%user-unmap space top 2)
                               (refused #'djos-system::%user-unmap space 0 -1)
                               (refused #'djos-system::%user-protect space entry 1 0)
                               (djos-system::%user-query space entry)
                               (djos-system::%user-unshare space entry)
                               (djos-system::%user-unmap space top 1))))
               ;; brk: the heap starts two pages below the end of the half
               (let ((p (djos-system::make-process space "x" nil nil nil)))
                 (setf (djos-system::process/break-start p) (- top 4096) (djos-system::process/break p) (- top 4096))
                 (format t "~&RK-BRK ~S~%"
                         (mapcar (lambda (a) (- (djos-system::sys-brk p a) top)) (list (+ top 4096) (+ top 4097) (- top 4096)))))
               ;; Win32's calls, as their program's Lisp thread does them
               (let* ((p (djos-system::make-process space "w" nil nil nil))
                      (djos-system::*w-process* p) (djos-system::*w* (djos-system::make-win32 "/" "/" '() '()))
                      (djos-system::*w-thread* (djos-system::make-w-thread 0)))
                 (flet ((call (function &rest arguments)
                          (setf (djos-system::w-thread/last-error djos-system::*w-thread*) 0)
                          (let* ((djos-system::*w-args* arguments) (value (funcall function)))
                            (list value (djos-system::w-thread/last-error djos-system::*w-thread*)))))
                   (setf (djos-system::process/map-next p) #x20000000)
                   (format t "~&RK-WIN ~S~%"
                           (list (call 'djos-system::w-virtual-alloc entry 4096 #x3000 4)
                                 (call 'djos-system::w-virtual-alloc top 8192 #x3000 4)
                                 (call 'djos-system::w-virtual-alloc 0 -4096 #x3000 4)
                                 (call 'djos-system::w-virtual-free entry 4096 #x4000)
                                 (call 'djos-system::w-virtual-free top 8192 #x4000)
                                 (call 'djos-system::w-virtual-protect entry 4096 2 0)
                                 (call 'djos-system::w-virtual-protect top 8192 2 0)))
                   (format t "~&RK-WIN-GOOD ~S~%"
                           (list (call 'djos-system::w-virtual-alloc 0 8192 #x3000 4)
                                 (call 'djos-system::w-virtual-protect #x20000000 4096 2 0)
                                 (call 'djos-system::w-virtual-free #x20000000 4096 #x4000)
                                 (call 'djos-system::w-virtual-free #x20000000 0 #x8000)))))
               (djos-system::%address-space-free space))
             (format t "~&RK-END~%"))
           :extra-files (list (cons "/extra/range" (kernel-range-elf)) (cons "/extra/entry" (bad-entry-elf)))
           :expect "RK-END" :qemu-arguments '("-smp" "2") :timeout 120)))
    (flet ((line? (control &rest arguments)
             (let ((line (apply #'format nil control arguments)))
               (is (search line output) "~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))))
      (line? "RK-START (0 NIL)")
      (mapc (lambda (call k) (line? "RK-~D (~D NIL)" k (second call)))
            *kernel-range-calls*
            (integer-range 0 (length *kernel-range-calls*)))
      (line? "RK-SIGNAL (NIL 11)")
      (line? "RK-STACK (0 NIL)")
      (line? "RK-ENTRY (NIL 11)")
      (line? "RK-FS 11")
      (line? "RK-FRAMES 0")
      (line? "RK-FUNCTIONS (T T T T 0 0 0)")
      (line? "RK-BRK (4096 4096 -4096)")
      (line? "RK-WIN ((0 487) (0 487) (0 87) (0 487) (0 487) (0 487) (0 487))")
      (line? "RK-WIN-GOOD ((~D 0) (1 0) (1 0) (1 0))" #x20000000)
      (line? "RK-END"))))

(test process-exit-lock
  "While a finished program's memory, 128 MiB of pages, goes back to the pool, another thread's look for its process,
which every system call does, never waits for a third of that time (D192; the best of six rounds).  Two threads that
wait for the same process both return only when the memory is back."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (defvar *phase* (list nil)) (defvar *longest* (list 0)) (defvar *turns* (list 0))
                   (defun program (pages)
                     (let ((space (djos-system::address-space-create)))
                       (dotimes (i pages) (djos-system::%user-map space (+ #x10000000 (* i 4096))))
                       (djos-system::make-process space "x" nil nil nil)))
                   (let* ((before (djos-system::pool-frames-used)) (waits '()) (times '())
                          (prober (djos-system::make-thread
                                   (lambda ()
                                     (do () ((eq (car *phase*) :stop))
                                       (let ((counted (eq (car *phase*) :on)) (start (djos-system::read-tsc)))
                                         (djos-system::task-of-thread nil)
                                         (when counted
                                           (setf (car *longest*) (max (car *longest*) (- (djos-system::read-tsc) start)))))
                                       (setf (car *turns*) (+ 1 (car *turns*))))))))
                     (dotimes (round 6)
                       (let ((p (program 32768)))
                         (setf (car *longest*) 0 (car *phase*) :on)
                         (let ((turns (car *turns*))) (do () ((> (car *turns*) (+ turns 1)))))
                         (let ((start (djos-system::read-tsc)))
                           (djos-system::process-wait p)
                           (push (- (djos-system::read-tsc) start) times))
                         (let ((turns (car *turns*))) (do () ((> (car *turns*) (+ turns 1)))))
                         (setf (car *phase*) nil)
                         (push (car *longest*) waits)))
                     (setf (car *phase*) :stop)
                     (djos-system::join-thread prober)
                     (format t "~&PX-PERCENT ~D~%" (floor (* 100 (fold-left #'min (first waits) (rest waits))) (fold-left #'min (first times) (rest times))))
                     (let ((early 0))
                       (dotimes (round 10)
                         (let* ((p (program 8192))
                                (threads (mapcar (lambda (k)
                                                   (declare (ignore k))
                                                   (djos-system::make-thread
                                                    (lambda () (djos-system::process-wait p) (- (djos-system::pool-frames-used) before))))
                                                 '(1 2))))
                           (dolist (thread threads) (unless (eql 0 (djos-system::join-thread thread)) (incf early)))))
                       (format t "~&PX-EARLY ~D~%PX-FRAMES ~D~%" early (- (djos-system::pool-frames-used) before)))))
                 :timeout 100 :expect "PX-FRAMES" :memory 2048 :qemu-arguments '("-smp" "3"))))
    (format t "~&; longest wait ~A% of the time~%" (output-number "PX-PERCENT" output))
    (is (< (or (output-number "PX-PERCENT" output) 100) 33) "~A" (subseq output (max 0 (- (length output) 1500))))
    (dolist (line '("PX-EARLY 0" "PX-FRAMES 0")) (is (search line output) "~A: ~A" line (subseq output (max 0 (- (length output) 1500)))))))

;;; long operations on ring 3's memory (D191)

(test copy-on-write-second-fault
  "Of two threads that write the same copy-on-write page, the second finds it writable already: its fault is
resolved, not a SIGSEGV, and a system call that writes there does not fail (D191).  A page the program may not
write still is refused."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (let* ((space (djos-system::address-space-create)) (p (djos-system::make-process space "x" nil nil nil)))
                     (setf (djos-system::process/maps p) (list (djos-system::make-vma #x10000000 #x10002000 3)
                                                               (djos-system::make-vma #x10002000 #x10003000 1)))
                     (dotimes (k 3) (djos-system::%user-map space (+ #x10000000 (* k 4096))))
                     (djos-system::%user-protect space #x10002000 1 1)
                     (let ((copy (djos-system::%address-space-fork space)) (djos-system::*demand-process* p))
                       (flet ((fault (page) (djos-system::fill-faulted-page p 14 7 page)))
                         (format t "~&CW-FAULTS ~S~%" (list (fault #x10000000) (fault #x10000000) (fault #x10002000) (fault #x10003000))))
                       (format t "~&CW-FILLS ~S~%" (list (djos-system::user-fill #x10001000 4096 t) (djos-system::user-fill #x10001000 4096 t)
                                                         (djos-system::user-fill #x10001000 8192 t) (djos-system::user-fill #x10000000 12288 nil)))
                       (djos-system::%address-space-free copy)
                       (djos-system::%address-space-free space)))
                   (format t "~&CW-FRAMES ~D~%" (djos-system::pool-frames-used)))
                 :timeout 120 :expect "CW-FRAMES 0")))
    (dolist (line '("CW-FAULTS (T T NIL NIL)" "CW-FILLS (T T NIL T)" "CW-FRAMES 0"))
      (is (search line output) "~A: ~A" line (subseq output (max 0 (- (length output) 2000)))))))

(defparameter *user-memory-forms*
  '((in-package "DJOS-CL-USER")
    (defvar *phase* (list nil))
    (defvar *longest* (list 0))
    (defvar *turns* (list 0))
    (defun space-of (pages apart)
      (let ((space (djos-system::address-space-create)))
        (dotimes (i pages space) (djos-system::%user-map space (+ #x10000000 (* i apart))))))
    ;; the shortest of the longest waits for the lock on another CPU, in percent of the operation's shortest time
    (defun wait-percent (name make operate finish &optional (rounds 8))
      (let ((waits '()) (times '()))
        (dotimes (round rounds)
          (let ((space (funcall make)))
            (setf (car *longest*) 0 (car *phase*) :on)
            ;; only waits begun from here on count
            (let ((turns (car *turns*))) (do () ((> (car *turns*) (+ turns 1)))))
            (let ((start (djos-system::read-tsc)))
              (funcall operate space)
              (push (- (djos-system::read-tsc) start) times))
            ;; the prober may only now come out of its longest wait: let it note that
            (let ((turns (car *turns*))) (do () ((> (car *turns*) (+ turns 1)))))
            (setf (car *phase*) nil)
            (push (car *longest*) waits)
            (funcall finish space)))
        (format t "~&UM-~A ~D~%" name (floor (* 100 (fold-left #'min (first waits) (rest waits))) (fold-left #'min (first times) (rest times))))))
    (let* ((octets (djos-system::%octet-data (make-array 16777216 :element-type '(unsigned-byte 8)))) (copy 0)
           (before (djos-system::pool-frames-used))
           (dense (lambda () (space-of 4096 4096)))
           (free #'djos-system::%address-space-free)
           (prober (djos-system::make-thread
                    (lambda ()
                      (do () ((eq (car *phase*) :stop))
                        (let ((counted (eq (car *phase*) :on)) (start (djos-system::read-tsc)))
                          (djos-system::%kernel-lock)
                          (djos-system::%kernel-unlock)
                          (when counted
                            (setf (car *longest*) (max (car *longest*) (- (djos-system::read-tsc) start)))))
                        (incf (car *turns*)))))))
      (wait-percent "SPARSE" (lambda () (space-of 128 2097152))
                    (lambda (s) (djos-system::%user-unmap s #x10000000 (* 128 512))) free
                    64)             ; so short that one interruption of a CPU spoils a round: 8 rounds failed 1 run in 20
      (wait-percent "UNMAP" dense (lambda (s) (djos-system::%user-unmap s #x10000000 4096)) free)
      (wait-percent "PROTECT" dense (lambda (s) (djos-system::%user-protect s #x10000000 4096 1)) free)
      (wait-percent "FORK" dense (lambda (s) (setq copy (djos-system::%address-space-fork s)))
                    (lambda (s) (funcall free copy) (funcall free s)))
      (wait-percent "FREE" dense free #'identity)
      (wait-percent "COPY" dense (lambda (s) (djos-system::%user-copy-in octets s #x10000000 16777216)) free)
      (setf (car *phase*) :stop)
      (djos-system::join-thread prober)
      (format t "~&UM-FRAMES ~D~%" (- (djos-system::pool-frames-used) before))))
  "The program of the tests that changing a program's memory leaves the kernel lock free between steps.")

(test user-memory-steps
  "Unmapping, protecting, forking, freeing and copying a program's memory leaves the kernel lock free between
page tables (D191): meanwhile another CPU never waits for it for a third of the operation's time, 16 MiB of
pages, nor for a tenth where each of 128 tables has one page (the best of eight rounds, there of 64, as the
hypervisor may stop either CPU)."
  (let ((output (boot-split *user-memory-forms* :timeout 120 :expect "UM-FRAMES 0" :memory 2048 :qemu-arguments '("-smp" "3"))))
    (mapc (lambda (name most)
            (let ((percent (output-number (format nil "UM-~A" name) output)))
              (format t "~&; ~A: longest wait ~A% of the time~%" name percent)
              (is (< (or percent 100) most) "~A ~A%: ~A" name percent (subseq output (max 0 (- (length output) 1500))))))
          '("SPARSE" "UNMAP" "PROTECT" "FORK" "FREE" "COPY")
          '(10 33 33 33 33 33))
    (is (search "UM-FRAMES 0" output))))

(test user-memory-smp
  "Four threads on four CPUs map, fill, fork, unshare, unmap and free address spaces of 1,300 pages with holes
between, from one frame pool, while a fifth collects (D191): every page has the bytes it should in parent and
child, and every frame comes back."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defun page-at (i) (+ #x10000000 (* i 4096) (* (floor i 100) 2097152)))
             (defun put (space i n)
               (let ((b (make-array 4 :element-type '(unsigned-byte 8))))
                 (dotimes (k 4) (setf (aref b k) (ldb (byte 8 (* 8 k)) n)))
                 (djos-system::%user-copy-out (djos-system::%octet-data b) space (page-at i) 4)))
             (defun get-back (space i)
               (let ((b (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)) (n 0))
                 (and (= 4 (djos-system::%user-copy-in (djos-system::%octet-data b) space (page-at i) 4))
                      (dotimes (k 4 n) (incf n (ash (aref b k) (* 8 k)))))))
             (defun work (id)
               (let ((bad 0) (n 1300))
                 (flet ((check (true) (unless true (incf bad))))
                   (dotimes (round 10 bad)
                     (let ((space (djos-system::address-space-create)))
                       (dotimes (i n) (djos-system::%user-map space (page-at i)) (put space i (+ (* id 1000000) i)))
                       (let ((child (djos-system::%address-space-fork space)))
                         (dotimes (i n)
                           (when (= 0 (mod i 3))
                             (check (eql 0 (put space i 1)))      ; copy-on-write: refused
                             (check (eql 1 (djos-system::%user-unshare space (page-at i))))
                             (put space i (+ 50000000 i))))
                         (dotimes (i n)
                           (check (eql (get-back child i) (+ (* id 1000000) i)))
                           (check (eql (get-back space i) (+ (if (= 0 (mod i 3)) 50000000 (* id 1000000)) i))))
                         (check (eql 650 (djos-system::%user-unmap child #x10000000 (floor (- (page-at 650) #x10000000) 4096))))
                         (dotimes (i n) (check (eq (null (get-back child i)) (< i 650))))
                         ;; the last page outlives the other address space, whichever goes first
                         (let ((first (if (oddp round) space child)) (second (if (oddp round) child space)))
                           (djos-system::%address-space-free first)
                           (check (eql (get-back second 1298) (+ (* id 1000000) 1298)))
                           (djos-system::%address-space-free second))))))))
             (let* ((before (djos-system::pool-frames-used))
                    (threads (mapcar (lambda (id) (djos-system::make-thread (lambda () (work id)))) '(1 2 3 4)))
                    (collector (djos-system::make-thread (lambda () (dotimes (i 60 0) (djos-system::%gc 0) (sleep 1/100))))))
               (format t "~&US-BAD ~S~%" (mapcar (lambda (th) (djos-system::join-thread th :default :failed)) (cons collector threads)))
               (format t "~&US-FRAMES ~D VERIFY ~D~%" (- (djos-system::pool-frames-used) before) (djos-system::gc-verify))))
           :timeout 200 :expect "US-FRAMES" :memory 2048 :qemu-arguments '("-smp" "4"))))
    (dolist (line '("US-BAD (0 0 0 0 0)" "US-FRAMES 0 VERIFY 0"))
      (is (search line output) "~A: ~A" line (subseq output (max 0 (- (length output) 2000)))))))

;;; threads and signals (D87, STRATEGY.md M11 step 6)

(defun threads-elf ()
  "A static executable whose argv[1]'s first letter picks a test; it exits 0 when the test passes
(c: with the CPU mask's low byte), else with the number of the check that failed.  R15 holds a
1 MiB anonymous mapping throughout: 0 a counter, 8 the stack pointer a handler saw, 16 and 24
flags, 64-72 the clear-child-tid words of three threads, whose stacks end at #x40000, #x80000 and
#xC0000, from 256 scratch.
t: three threads clone'd with CLONE_CHILD_CLEARTID add 100,000 each to the counter with LOCK ADD;
   the first waits for each in FUTEX_WAIT on its tid word.
s: a SIGUSR1 handler on an alternate stack (SA_ONSTACK) runs for tgkill to itself and keeps R12-R14;
   a SIGSEGV handler moves the faulting RIP past a load from #x10; a thread spinning in ring 3
   without a system call is stopped by its SIGUSR1 handler; a blocked SIGUSR1 waits for the unblock.
e: a thread sleeps in epoll_wait on an eventfd until the first writes it, after a 30 ms nanosleep
   measured by CLOCK_MONOTONIC.
c: sched_getaffinity."
  (labels ((sys (n)
             "Emit Linux system call N, leaving setup of the argument registers to the caller."
             `((mov :eax ,n) (:data :byte #x0F #x05)))
           (exit (n)
             "Emit exit_group so status N ends the whole thread group."
             `((mov :edi ,n) (mov :eax 231) (:data :byte #x0F #x05)))
           (failure (n)
             "Return the one-element branch target list for numbered failure N."
             `(,(intern (format nil "FAIL-~D" n) "KEYWORD")))
           (clone (child stack tid)
             "Emit a clone that branches to CHILD with STACK and TID offsets relative to R15."
             `((mov :edi #x350F00)      ; VM FS FILES SIGHAND THREAD SYSVSEM PARENT_SETTID CHILD_CLEARTID
               (lea :rsi (@ (+ :r15 ,stack)))
               (lea :rdx (@ (+ :r15 ,tid)))
               (mov :r10 :rdx)
               (xor :r8d :r8d)
               ,@(sys 56)
               (test :rax :rax)
               (je ,child)
               (cmp :rax 0)
               (jl :fail-1)))
           (wait-tid (tid name)
             "Emit a futex wait until TID clears, using NAME to distinguish loop labels."
             (let ((again (intern (format nil "WAIT-~A" name) "KEYWORD"))
                   (done (intern (format nil "WAITED-~A" name) "KEYWORD")))
               `((:label ,again)
                 (mov :edx (@ (+ :r15 ,tid)))
                 (test :edx :edx)
                 (je ,done)
                 (lea :rdi (@ (+ :r15 ,tid)))
                 (xor :esi :esi)
                 (xor :r10d :r10d)
                 ,@(sys 202)
                 (jmp ,again)
                 (:label ,done))))
           (self-usr1 ()
             "Emit getpid, gettid and tgkill to deliver SIGUSR1 to the calling thread."
             `(,@(sys 39) (mov :rbx :rax) ,@(sys 186)
               (mov :rsi :rax) (mov :rdi :rbx) (mov :edx 10) ,@(sys 234)))
           (sleep-ms (ms)
             "Emit a nanosleep for MS milliseconds using the probe's shared timespec."
             `((mov :qword (@ (+ :r15 352)) 0)
               (mov :qword (@ (+ :r15 360)) ,(* ms 1000000))
               (lea :rdi (@ (+ :r15 352)))
               (xor :esi :esi)
               ,@(sys 35))))
    (let ((code
            (lap:assemble
             `((mov :rax (@ (+ :rsp 16)))
               (mov :rax (@ :rax))
               (and :eax 255)
               (mov :r14 :rax)
               (xor :edi :edi) (mov :esi #x100000) (mov :edx 3) (mov :r10d #x22) (mov :r8 -1) (xor :r9d :r9d)
               ,@(sys 9)
               (cmp :rax 0) (jl :fail-1)
               (mov :r15 :rax)
               (cmp :r14d ,(char-code #\t)) (je :threads)
               (cmp :r14d ,(char-code #\s)) (je :signals)
               (cmp :r14d ,(char-code #\e)) (je :events)
               (cmp :r14d ,(char-code #\c)) (je :cpus)
               (jmp :fail-1)
               ;; c
               (:label :cpus)
               (xor :edi :edi) (mov :esi 8) (lea :rdx (@ (+ :r15 416)))
               ,@(sys 204)
               (cmp :rax 8) (jne :fail-2)
               (mov :rdi (@ (+ :r15 416)))
               (and :edi 255)
               (mov :eax 231)
               (:data :byte #x0F #x05)
               ;; t
               (:label :threads)
               ,@(clone :thread-child #x40000 64)
               ,@(clone :thread-child #x80000 68)
               ,@(clone :thread-child #xC0000 72)
               ,@(wait-tid 64 "T1") ,@(wait-tid 68 "T2") ,@(wait-tid 72 "T3")
               (cmp :qword (@ :r15) 300000) (jne :fail-2)
               ,@(exit 0)
               (:label :thread-child)
               (mov :ecx 100000)
               (:label :thread-loop)
               (lock (add :qword (@ :r15) 1))
               (sub :ecx 1)
               (jne :thread-loop)
               (xor :edi :edi) ,@(sys 60)
               ;; s
               (:label :signals)
               (lea :rax (@ (+ :r15 #x10000))) (mov (@ (+ :r15 576)) :rax)
               (mov :qword (@ (+ :r15 584)) 0)
               (mov :qword (@ (+ :r15 592)) #x8000)
               (lea :rdi (@ (+ :r15 576))) (xor :esi :esi)
               ,@(sys 131)
               (test :rax :rax) (jne :fail-2)
               (lea :rax (@ :usr1)) (mov (@ (+ :r15 512)) :rax)
               (mov :qword (@ (+ :r15 520)) #x0C000004)   ; SA_SIGINFO SA_RESTORER SA_ONSTACK
               (lea :rax (@ :restorer)) (mov (@ (+ :r15 528)) :rax)
               (mov :qword (@ (+ :r15 536)) 0)
               (mov :edi 10) (lea :rsi (@ (+ :r15 512))) (xor :edx :edx) (mov :r10d 8)
               ,@(sys 13)
               (test :rax :rax) (jne :fail-2)
               (lea :rax (@ :segv)) (mov (@ (+ :r15 512)) :rax)
               (mov :qword (@ (+ :r15 520)) #x04000004)   ; SA_SIGINFO SA_RESTORER
               (mov :edi 11) (lea :rsi (@ (+ :r15 512))) (xor :edx :edx) (mov :r10d 8)
               ,@(sys 13)
               (test :rax :rax) (jne :fail-2)
               ;; 1: to itself, on the alternate stack, registers kept
               (mov :r12 #x1111) (mov :r13 #x2222) (mov :r14 #x3333)
               ,@(self-usr1)
               (cmp :qword (@ :r15) 1) (jne :fail-3)
               (cmp :r12 #x1111) (jne :fail-4)
               (cmp :r13 #x2222) (jne :fail-4)
               (cmp :r14 #x3333) (jne :fail-4)
               (mov :rax (@ (+ :r15 8)))
               (lea :rcx (@ (+ :r15 #x10000))) (cmp :rax :rcx) (jb :fail-5)
               (lea :rcx (@ (+ :r15 #x18000))) (cmp :rax :rcx) (jae :fail-5)
               ;; 2: a fault the handler steps over
               (mov :rax (@ #x10))
               (:label :after-fault)
               (cmp :qword (@ (+ :r15 16)) 1) (jne :fail-6)
               ;; 3: to a thread spinning in ring 3
               (mov :qword (@ (+ :r15 24)) 0)
               ,@(clone :spin-child #x40000 64)
               (mov :r12 :rax)
               ,@(sleep-ms 20)
               ,@(sys 39)
               (mov :rdi :rax) (mov :rsi :r12) (mov :edx 10)
               ,@(sys 234)
               (test :rax :rax) (jne :fail-7)
               ,@(wait-tid 64 "SPIN")
               (cmp :qword (@ :r15) 2) (jne :fail-7)
               ;; 4: blocked until unblocked
               (mov :qword (@ (+ :r15 608)) #x200)
               (xor :edi :edi) (lea :rsi (@ (+ :r15 608))) (xor :edx :edx) (mov :r10d 8)
               ,@(sys 14)
               ,@(self-usr1)
               (cmp :qword (@ :r15) 2) (jne :fail-8)
               (mov :edi 1) (lea :rsi (@ (+ :r15 608))) (xor :edx :edx) (mov :r10d 8)
               ,@(sys 14)
               (cmp :qword (@ :r15) 3) (jne :fail-9)
               ,@(exit 0)
               (:label :spin-child)
               (cmp :qword (@ (+ :r15 24)) 0)
               (je :spin-child)
               (xor :edi :edi) ,@(sys 60)
               (:label :usr1)
               (lock (add :qword (@ :r15) 1))
               (mov :qword (@ (+ :r15 24)) 1)
               (mov (@ (+ :r15 8)) :rsp)
               (ret)
               (:label :segv)
               (lea :rax (@ :after-fault))
               (mov (@ (+ :rdx 168)) :rax)      ; uc_mcontext's RIP
               (mov :qword (@ (+ :r15 16)) 1)
               (ret)
               (:label :restorer)
               ,@(sys 15)
               ;; e
               (:label :events)
               (xor :edi :edi) (xor :esi :esi)
               ,@(sys 290)
               (cmp :rax 0) (jl :fail-2)
               (mov :r12 :rax)
               (xor :edi :edi)
               ,@(sys 291)
               (cmp :rax 0) (jl :fail-2)
               (mov :r13 :rax)
               ;; Both poll variants: inaccessible, invalid and zero relative deadlines.
               (mov :qword (@ (+ :r15 416)) 0)
               ,@(apply #'append (mapcar
                  (lambda (spec)
                    (destructuring-bind ((op operand) nanos expected) spec
                      `((mov :qword (@ (+ :r15 424)) ,nanos)
                        (xor :edi :edi) (xor :esi :esi) (,op :rdx ,operand)
                        ,@(sys 271) (cmp :rax ,expected) (jne :fail-2)
                        (mov :rdi :r13) (lea :rsi (@ (+ :r15 320))) (mov :edx 1)
                        (,op :r10 ,operand)
                        ,@(sys 441) (cmp :rax ,expected) (jne :fail-2))))
                  '(((mov 1) 0 -14) ((lea (@ (+ :r15 416))) 1000000000 -22)
                    ((lea (@ (+ :r15 416))) 0 0))))
               (mov :dword (@ (+ :r15 32)) 1)
               (mov :qword (@ (+ :r15 36)) #x1234)
               (mov :rdi :r13) (mov :esi 1) (mov :rdx :r12) (lea :r10 (@ (+ :r15 32)))
               ,@(sys 233)
               (test :rax :rax) (jne :fail-2)
               ,@(clone :event-child #x40000 64)
               (mov :edi 1) (lea :rsi (@ (+ :r15 384)))
               ,@(sys 228)
               ,@(sleep-ms 30)
               (mov :edi 1) (lea :rsi (@ (+ :r15 400)))
               ,@(sys 228)
               (mov :qword (@ (+ :r15 368)) 5)
               (mov :rdi :r12) (lea :rsi (@ (+ :r15 368))) (mov :edx 8)
               ,@(sys 1)
               (cmp :rax 8) (jne :fail-3)
               ,@(wait-tid 64 "EVENT")
               (cmp :qword (@ (+ :r15 320)) 1) (jne :fail-4)
               (cmp :qword (@ (+ :r15 328)) #x1234) (jne :fail-5)
               (cmp :qword (@ (+ :r15 336)) 5) (jne :fail-6)
               (mov :rax (@ (+ :r15 400))) (sub :rax (@ (+ :r15 384)))
               (mov :rcx (@ (+ :r15 408))) (sub :rcx (@ (+ :r15 392)))
               (:label :event-seconds)
               (test :rax :rax)
               (je :event-elapsed)
               (add :rcx 1000000000)
               (sub :rax 1)
               (jmp :event-seconds)
               (:label :event-elapsed)
               (cmp :rcx 30000000) (jl :fail-7)
               ,@(exit 0)
               (:label :event-child)
               (mov :rdi :r13) (lea :rsi (@ (+ :r15 256))) (mov :edx 4) (mov :r10 -1)
               ,@(sys 232)
               (mov (@ (+ :r15 320)) :rax)
               (mov :rax (@ (+ :r15 260)))
               (mov (@ (+ :r15 328)) :rax)
               (mov :rdi :r12) (lea :rsi (@ (+ :r15 336))) (mov :edx 8)
               ,@(sys 0)
               (xor :edi :edi) ,@(sys 60)
               ,@(do ((n 1 (1+ n))
                      (forms '() (revappend `((:label ,@(failure n)) ,@(exit n)) forms)))
                     ((> n 9) (nreverse forms))))
             :origin #x401000 :enforce-pic nil)))
      (djos-elf-image:elf-executable (list (djos-elf-image:elf-segment #x401000 code)) #x401000))))

(test threads-and-signals
  "Ring-3 threads and signals (D87, STRATEGY.md M11 step 6) under -smp 4: clone, futex wait and wake,
CLONE_CHILD_CLEARTID; rt_sigaction, a handler on sigaltstack's stack, rt_sigreturn, a SIGSEGV
handler resuming elsewhere, tgkill to a thread running in ring 3, rt_sigprocmask; nanosleep,
CLOCK_MONOTONIC, eventfd and epoll_wait; sched_getaffinity.  The frame pool is back where it was."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (djos-system::write-file-bytes
                    "/bin/threads" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/threads")))
                   (djos-system::run-program "/bin/threads" :arguments '("c"))
                   (let ((before (djos-system::pool-frames-used)))
                     (dolist (mode '("c" "t" "s" "e"))
                       (format t "~&THREADS-~A ~S~%" mode
                               (multiple-value-list (djos-system::run-program "/bin/threads" :arguments (list mode)))))
                     (let ((wrong '()))
                       (dotimes (i 30)
                         (let ((mode (nth (mod i 3) '("t" "s" "e"))))
                           (multiple-value-bind (code signal) (djos-system::run-program "/bin/threads" :arguments (list mode))
                             (unless (and (eql code 0) (null signal)) (push (list i mode code signal) wrong)))))
                       (format t "~&THREADS-AGAIN ~S~%" (reverse wrong)))
                     (format t "~&THREADS-FRAMES ~D ~D~%" before (djos-system::pool-frames-used))))
                 :extra-files (list (cons "/extra/threads" (threads-elf)))
                 :qemu-arguments '("-smp" "4" "-cpu" "max") :timeout 600)))
    (flet ((tail ()
             "Return up to 3000 trailing characters of the thread and signal test log."
             (subseq output (max 0 (- (length output) 3000)))))
      (is (search "THREADS-c (15 NIL)" output) "~A" (tail))
      (is (search "THREADS-t (0 NIL)" output) "~A" (tail))
      (is (search "THREADS-s (0 NIL)" output) "~A" (tail))
      (is (search "THREADS-e (0 NIL)" output) "~A" (tail))
      (is (search "THREADS-AGAIN NIL" output) "~A" (tail))
      (is (not (search "DJOS lacks system call" output)) "~A" (tail))
      (let ((frames (search "THREADS-FRAMES " output)))
        (is (integerp frames) "~A" (tail))
        (when frames
          (with-input-from-string (in output :start (+ frames 15))
            (let ((before (read in)) (after (read in)))
              (is (eql before after) "frames in use ~S before, ~S after" before after))))))))
