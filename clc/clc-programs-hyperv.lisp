;;; -*- mode: lisp; -*-
;;; Kernel lock contention (D117) and the PCID path under Hyper-V (D90).
;;; Part of the program tests begun in clc-programs.lisp.

(in-package "DJOS-CLC-TEST")

;;; ---- the kernel lock's contention (D117; STRATEGY.md section 11)

(defun kernel-lock-figures (output)
  "The lines KLC NAME ACQUIRED CONTENDED WAIT-CYCLES GC-WAIT-CYCLES ELAPSED-CYCLES COLLECTIONS
HELD-CYCLES SHOOTDOWN-CYCLES SHOOTDOWNS of OUTPUT, each as a list."
  (let ((figures '()) (start 0))
    (do ((p (search "KLC " output :start2 start) (search "KLC " output :start2 start)))
        ((null p) (nreverse figures))
      (let ((end (or (position #\Newline output :start p) (length output))))
        (with-standard-io-syntax
          (let ((*read-eval* nil))
            (push (ignore-errors (read-from-string (format nil "(~A)" (subseq output (+ p 4) end)))) figures)))
        (setq start end)))))

(test kernel-lock-contention
  "How much the kernel lock is contended (D117), and that a TLB shootdown does not wait longer than
its answers take: four threads on four CPUs run each workload at once,
and the kernel's counters (interrupt fields :KLOCK-ACQUIRED, :KLOCK-CONTENDED, :KLOCK-WAIT-CYCLES)
give the acquisitions, the ones that waited and the TSC cycles spent waiting, against the elapsed
cycles of all four CPUs.  Workloads: small objects (conses, small vectors, floats: chunk refills and
collections), large vectors (each one under the lock), memory regions made and destroyed (page
tables, the frame pool, shootdowns), and busybox processes (fork and exec in sh, sha256sum of a
100 KB file: address spaces, page faults and copies to ring 3)."
  (let* ((busybox (busybox-octets))
         (fat (merge-pathnames (format nil "djos-klc-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (djos-disk-image:write-disk-image
     fat (list (cons "BIG.BIN" (fat-test-pattern 100000)) (cons "bin/busybox" busybox)) :size-mib 64)
    (unwind-protect
         (let* ((output
                  (boot-split
                   '((in-package "DJOS-CL-USER")
                     (djos-system::mount-disks)
                     (defun klc-field (offset) (djos-system::interrupt-field offset))
                     (defun klc-measure (name work)
                       ;; WORK runs on four threads at once; its results must all be T
                       (let ((acquired (klc-field 672)) (contended (klc-field 680)) (waited (klc-field 688))
                             (gc-waited (klc-field 696)) (gcs (djos-system::gc-count))
                             (held (klc-field 704)) (shot (klc-field 720)) (shootdowns (klc-field 304))
                             (start (djos-system::read-tsc)))
                         (let ((results (mapcar #'djos-system::join-thread
                                                (mapcar (lambda (k) (djos-system::make-thread (lambda () (funcall work k))))
                                                        '(0 1 2 3)))))
                           ;; READ-TSC is the TSC / 4: the cycles of four CPUs are 16 times its change
                           (format t "~&KLC ~A ~D ~D ~D ~D ~D ~D ~D ~D ~D~%~A-OK ~S~%"
                                   name (- (klc-field 672) acquired) (- (klc-field 680) contended)
                                   (- (klc-field 688) waited) (- (klc-field 696) gc-waited)
                                   (* 16 (- (djos-system::read-tsc) start)) (- (djos-system::gc-count) gcs)
                                   (- (klc-field 704) held) (- (klc-field 720) shot) (- (klc-field 304) shootdowns)
                                   name (every (lambda (r) (eq r t)) results)))))
                     (defun klc-busybox (&rest arguments)
                       (let ((text (with-output-to-string (s)
                                     (djos-system::run-program "/djos/bin/busybox" :arguments arguments
                                                               :output s :error-output s))))
                         text))
                     (klc-measure "SMALL"
                                  (lambda (k)
                                    (let ((total 0))
                                      (dotimes (round 40)
                                        (let ((items '()))
                                          (dotimes (j 4000) (push (list j (make-array 3 :initial-element k) (* 1d0 j)) items))
                                          (dolist (item items) (incf total (first item)))))
                                      (= total (* 40 (/ (* 3999 4000) 2))))))
                     (klc-measure "LARGE"
                                  (lambda (k)
                                    (let ((ok t))
                                      (dotimes (i 3000 ok)
                                        (let ((v (make-array 10000 :initial-element k)))
                                          (unless (eql (svref v 9999) k) (setq ok nil)))))))
                     (klc-measure "REGIONS"
                                  (lambda (k)
                                    (declare (ignore k))
                                    (let ((ok t))
                                      (dotimes (i 300 ok)
                                        (let ((r (djos-system::make-memory-region 65536)))
                                          (setf (djos-system::memory-region-ref8 r 65535) 7)
                                          (unless (eql (djos-system::memory-region-ref8 r 65535) 7) (setq ok nil))
                                          (djos-system::destroy-memory-region r))))))
                     (klc-measure "PROCESSES"
                                  (lambda (k)
                                    (declare (ignore k))
                                    (and (search "20" (klc-busybox "sh" "-c"
                                                                   "i=0; while [ $i -lt 20 ]; do /djos/bin/busybox true; i=$((i+1)); done; echo $i"))
                                         (let ((ok t))
                                           (dotimes (i 5 ok)
                                             (unless (search "big.bin" (klc-busybox "sha256sum" "/djos/big.bin")) (setq ok nil))))
                                         t)))
                     (djos-system::unmount))
                   :timeout 900 :memory 1024
                   :qemu-arguments (list "-smp" "4" "-cpu" "max"
                                         "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring fat))
                                         "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on")))
                (figures (kernel-lock-figures output)))
           (dolist (name '("SMALL" "LARGE" "REGIONS" "PROCESSES"))
             (is (search (format nil "~A-OK T" name) output) "~A failed:~%~A" name output))
           (is (eql 4 (length figures)) "~A" output)
           (format t "~&kernel-lock-contention (cycles of four CPUs):~%")
           (dolist (f figures)
             (when f
               (destructuring-bind (name acquired contended waited gc-waited elapsed collections
                                    held shot shootdowns)
                   f
                 (is (<= 0 contended acquired) "~S" f)
                 (is (<= 0 gc-waited waited) "~S" f)
                 ;; D117: a shootdown returns once every CPU has answered; it used to wait out 20000
                 ;; pauses (over a million cycles) every time
                 (let ((each (if (plusp shootdowns) (round shot shootdowns) 0)))
                   (is (< each 1000000) "~A: shootdowns of ~D cycles each" name each))
                 (format t "~&  ~10A ~8D acquisitions, ~7D waited (~5,1F%); time waiting ~5,2F% of ~
                            the CPUs', ~5,2F% outside collections (~D collections)~%~
                            ~13Theld ~5,2F% of one CPU's time, shootdowns ~5,2F% (~D, ~D cycles each)~%"
                         name acquired contended
                         (if (plusp acquired) (* 100 (/ contended acquired)) 0)
                         (if (plusp elapsed) (* 100 (/ waited elapsed)) 0)
                         (if (plusp elapsed) (* 100 (/ (- waited gc-waited) elapsed)) 0)
                         collections
                         (if (plusp elapsed) (* 400 (/ held elapsed)) 0)
                         (if (plusp elapsed) (* 400 (/ shot elapsed)) 0)
                         shootdowns (if (plusp shootdowns) (round shot shootdowns) 0))))))
      (ignore-errors (delete-file fat)))))

;;; ---- D90's PCID path under Hyper-V (test-hyperv-pcid.ps1; STRATEGY.md section 11 item 5)

(defparameter *hyperv-pcid-script*
  "(cold-boot)
(load-warm-modules)
(defun pcid-run (program &rest arguments)
  (let* ((status nil)
         (text (with-output-to-string (s)
                 (setq status (djos-system::run-program program :arguments arguments :output s :error-output s)))))
    (values text status)))
(handler-case
    (progn
      (format t \"~&CHECK PCID ~S ~S~%\" (logbitp 17 (djos-system::%cpuid 1 0 2)) (logbitp 17 (djos-system::%cr4)))
      (format t \"~&CHECK CPUS ~D~%\" (count-if (lambda (c) (getf c :online)) (djos-system::machine-cpus)))
      (format t \"~&CHECK ROOM ~D~%\"
              (floor (- (djos-system::interrupt-field (djos-constants:interrupt-offset :heap-limit))
                        (djos-system::interrupt-field (djos-constants:interrupt-offset :heap-next)))
                     (* 4 1024 1024)))
      ;; the memory layout: boot heap, DMA pool, thread 0's guard, frame pool, high regions, arena
      (let ((sb (djos-system::static-space-base)))
        (flet ((i (k) (djos-system::interrupt-field (djos-constants:interrupt-offset k)))
               (c (k) (djos-system::%word (+ sb 4096 (djos-constants:console-offset k))))
               (g (gen field) (djos-system::%word (+ sb 256 (* 64 gen) field))))
          (format t \"~&CHECK LAYOUT heap-next ~X heap-limit ~X dma ~X-~X guard ~X frames ~X-~X high ~D~%\"
                  (i :heap-next) (i :heap-limit) (c :dma-base) (c :dma-limit) (c :guard)
                  (i :frame-next) (i :frame-limit) (i :high-count))
          (format t \"~&CHECK ARENA ~{~X~^ ~}~%\" (list (g 0 0) (g 0 8) (g 4 0) (g 4 8) (g 4 16) (g 4 24)))
          (dotimes (k (i :high-count))
            (let ((at (+ (djos-system::interrupt-state-address) (djos-constants:interrupt-offset :high-regions) (* 32 k))))
              (format t \"~&CHECK REGION ~X ~X ~X~%\"
                      (djos-system::%word at) (djos-system::%word (+ at 8)) (djos-system::%word (+ at 24)))))))
      (let ((busybox (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes \"/extra/busybox\"))))
        (dolist (name '(\"sh\" \"cat\" \"wc\" \"sort\" \"head\" \"tr\" \"sleep\" \"true\" \"sha256sum\"))
          (djos-system::write-file-bytes (format nil \"/bin/~A\" name) busybox)))
      (djos-system::write-file-bytes \"/bin/cost\" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes \"/extra/cost\")))
      (djos-system::write-file-bytes \"/work/big.bin\" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes \"/extra/big.bin\")))
      (djos-system::write-file-bytes \"/work/keep.txt\" (map '(vector (unsigned-byte 8)) #'char-code \"kept\"))
      (format t \"~&CHECK COST-STATUS ~S~%\" (djos-system::run-program \"/bin/cost\"))
      (let ((frames (- (djos-system::pool-frames-used) (djos-system::page-cache-frames)))
            (expected (djos-system::file-bytes \"/extra/expected.txt\"))
            (sum (string-right-trim '(#\\Newline) (djos-system::file-bytes \"/extra/big.sha\"))))
        ;; fork, copy-on-write, execve and wait4, one process after another, more address spaces
        ;; than a CPU has PCID slots
        (dotimes (k 6)
          (multiple-value-bind (text status) (pcid-run \"/bin/sh\" \"/extra/test.sh\")
            (format t \"~&CHECK SCRIPT ~D ~:[BAD~;OK~] ~S~%\" k (and (eql status 0) (string= text expected))
                    (if (string= text expected) status text))))
        ;; four processes at once, started without waiting (the boot heap of this disk has room
        ;; for about ten thread areas): PCIDs on every CPU, shootdowns between them
        (flet ((together (arguments test)
                 (let* ((streams (list (make-string-output-stream) (make-string-output-stream)
                                       (make-string-output-stream) (make-string-output-stream)))
                        (processes (mapcar (lambda (s)
                                             (djos-system::run-program (first arguments) :arguments (rest arguments)
                                                                       :output s :error-output s :wait nil))
                                           streams)))
                   (mapcar (lambda (p s)
                             (let ((status (djos-system::process-exit-code (djos-system::process-wait p))) (text (get-output-stream-string s)))
                               (or (and (eql status 0) (funcall test text)) (list status text))))
                           processes streams))))
          (let ((results '()))
            (dotimes (round 4)
              (push (together '(\"/bin/sh\" \"-c\" \"i=0; while [ $i -lt 20 ]; do /bin/true; i=$((i+1)); done; echo $i\")
                              (lambda (text) (search \"20\" text)))
                    results)
              (push (together (list \"/bin/sha256sum\" \"/work/big.bin\") (lambda (text) (search sum text))) results))
            (format t \"~&CHECK PARALLEL ~S~%\"
                    (if (every (lambda (r) (every (lambda (x) (not (consp x))) r)) results)
                        '(t t t t)
                        (reverse results)))))
        (sleep 1/2)
        (format t \"~&CHECK FRAMES ~D ~D~%\" frames (- (djos-system::pool-frames-used) (djos-system::page-cache-frames))))
      (format t \"~&CHECK SHOOTDOWNS ~D ~D~%\" (djos-system::interrupt-field 304) (djos-system::interrupt-field 720))
      (format t \"~&CHECK DONE~%\"))
  (serious-condition (e) (format t \"~&CHECK ERROR ~A~%\" e)))
"
  "The script of the Hyper-V PCID disk: whether CPUID offers PCID and CR4.PCIDE is on, the
system-call cost program, busybox sh running *SHELL-SCRIPT* six times, then four threads starting
processes at once (a loop of 20 `true`, sha256sum of 100 KB), and the frame pool before and after.")

(defun build-hyperv-pcid-disk! (directory)
  "Writes DIRECTORY/djos-hyperv-pcid.{img,vhdx}, a genesis disk that runs *HYPERV-PCID-SCRIPT* and
ends the boot (test-hyperv-pcid.ps1)."
  (let ((big (fat-test-pattern 100000)))
    (build-genesis-disk! directory :name "djos-hyperv-pcid" :selfhost *hyperv-pcid-script*
                         :extra-files (list (cons "/extra/busybox" (busybox-octets))
                                            (cons "/extra/cost" (cost-elf))
                                            (cons "/extra/test.sh" (map 'vector #'char-code *shell-script*))
                                            (cons "/extra/expected.txt" (map 'vector #'char-code *shell-script-output*))
                                            (cons "/extra/big.bin" big)
                                            (cons "/extra/big.sha" (map 'vector #'char-code (sha256-hex big)))))))

;;; ---- the hypervisor abstraction (clc-runtime/hypervisor.lisp)

(defun hypervisor-probe-output (accelerator)
  "Serial output of a boot under ACCELERATOR that prints what the hypervisor interface answers."
  (let ((djos-kernel:*qemu-accelerator* accelerator))
    (boot-split
     '((in-package "DJOS-CL-USER")
       (djos-system::hypervisor-start)
       (format t "~&HVP ~S ~S ~S~%" djos-system::*hypervisor-type* (djos-system::hypervisor-features)
               (djos-system::hypervisor-report-crash 0))
       (djos-system::quit))
     :timeout 180 :expect "HVP ")))

(test hypervisor-agnostic
  "Detection and the hypervisor operations work under whatever QEMU runs on: TCG presents its own
signature (a backend with no enlightenments: every operation answers NIL), and the default
accelerator (WHPX under Hyper-V, KVM, ...) is named and answers without failing."
  (let ((tcg (hypervisor-probe-output :tcg)))
    (is (search "[DJOS-HAL] Hypervisor detected: :QEMU-TCG" tcg))
    (is (search "HVP :QEMU-TCG NIL NIL" tcg)))
  (let ((default (hypervisor-probe-output djos-kernel:*qemu-accelerator*)))
    (is (search "[DJOS-HAL] Hypervisor detected: " default))
    (is (search "HVP :" default))))


;;; ---- cryptographically strong random numbers (clc-runtime/random.lisp)

(defun random-probe-output (accelerator)
  "Serial output of a boot under ACCELERATOR that prints what the strong generator answers."
  (let ((djos-kernel:*qemu-accelerator* accelerator))
    (boot-split
     '((in-package "DJOS-CL-USER")
       (format t "~&RKAT ~X ~X~%" (svref (djos-system::chacha20-block (make-array 8 :initial-element 0) 0) 0)
               (svref (djos-system::chacha20-block (make-array 8 :initial-element 0) 0) 1))
       (let* ((a (djos-system::secure-random-octets 100))
              (b (djos-system::secure-random-octets 100))
              (limit 1000)
              (counts (make-array 10 :initial-element 0))
              (in-range t))
         (dotimes (i 2000)
           (let ((v (djos-system::secure-random-integer limit)))
             (unless (and (>= v 0) (< v limit)) (setq in-range nil))
             (setf (aref counts (floor v 100)) (+ 1 (aref counts (floor v 100))))))
         (format t "~&RLEN ~D ~D~%RDIFF ~S~%RRANGE ~S~%RSPREAD ~S~%RSOURCE ~S~%"
                 (length a) (length b) (not (equalp a b)) in-range
                 (null (find-if (lambda (c) (< c 100)) counts))
                 (djos-system::random-entropy-source)))
       (let ((state (make-random-state t)))
         (format t "~&RSTATE ~S~%" (not (eql (random 1000000000 state) (random 1000000000 (make-random-state t))))))
       (djos-system::quit))
     :timeout 180 :expect "RSTATE ")))

(test secure-random
  "ChaCha20's block matches the published all-zero test vector; the generator seeds itself under TCG
and the default accelerator, makes distinct vectors and unbiased in-range integers, and
MAKE-RANDOM-STATE T takes its seed from it."
  (dolist (accelerator (list :tcg djos-kernel:*qemu-accelerator*))
    (let ((output (random-probe-output accelerator)))
      (is (search "RKAT ADE0B876 903DF1A0" output) "~A" output)
      (is (search "RLEN 100 100" output))
      (is (search "RDIFF T" output))
      (is (search "RRANGE T" output))
      (is (search "RSPREAD T" output))
      (is (or (search "RSOURCE :JITTER" output) (search "RSOURCE :HARDWARE" output)))
      (is (search "RSTATE T" output)))))