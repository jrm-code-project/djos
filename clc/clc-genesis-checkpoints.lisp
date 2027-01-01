;;; -*- mode: lisp; -*-
;;; Checkpoints of a listener disk: saved and restored, what holds one back, and a full heap.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

(defun write-sls-disk (file size)
  "Write FILE, a VHDX of SIZE bytes with an SLS volume that holds nothing yet."
  (let ((block (make-array (ash 1 20) :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace block (djos-constants:sls-initial-header size))
    (write-octets-file file (djos-disk-image::make-vhdx-from-blocks size (lambda (b) (when (zerop b) block))))))

(defun has-lines (log &rest lines)
  "Check that LOG has each of LINES up to its end, in any order."
  (apply #'has log (mapcar (lambda (line) (format nil "~A~%" line)) lines)))

(test sls-listener-checkpoint
  "Cold-resume small and large images, refreshing a stale FORMAT between checkpoints.  The first has unboxed double-floats
in the frames it saves (D217).  The large
image outgrows D144's 512 MiB staging limit; the two checkpoints use banks A then B (D168).  The
large one is restored with 1 GiB of RAM below 4 GiB, which cannot hold it, and with 1.5 GiB, which can but
then has no room for the DMA pool and the arena's start: EFI stages it above 4 GiB (D204).  With the anchor's
revision set to V1, EFI ignores the checkpoint and MOUNT-SLS refuses the disk."
  (let* ((directory (merge-pathnames "djos-sls-listener/" (uiop:temporary-directory)))
         (disk (build-genesis-disk! directory :quicklisp t))
         (refresh (uiop:read-file-string (asdf:system-relative-pathname "djos-clc" "tools/refresh-format.lisp")))
         (size (ash 10 30))
         (arenas '())
         (file (temporary-path "arena" "vhdx" directory))
         (descriptor
           (format nil "(let ((r (block-read (djos-system::page-store/device djos-system::*sls*) ~D 1)) ~
                               (g (checkpoint-banks))) ~
                          (format t \"~~&STAGED ~~D~~%\" (djos-system::%word (+ (djos-system::boot-info-address) 56))) ~
                          (format t \"~~&EXPANDED ~~D~~%STORED ~~D~~%CODEC ~~D~~%ACTIVE ~~D~~%BANKS ~~D ~~D ~~D ~~D~~%\" ~
                                  (djos-system::u64 r ~D) ~
                                  (djos-system::u64 r ~D) ~
                                  (djos-system::little-endian-u32 r ~D) (getf g :active) ~
                                  (getf g :bank-bytes) (getf g :bank-a-lba) (getf g :bank-b-lba) ~
                                  (getf g :first-page-lba)))"
                   djos-constants:+sls-resume-sector+ djos-constants:+sls-expanded-length-offset+
                   djos-constants:+sls-packed-length-offset+ djos-constants:+sls-codec-offset+))
         (drive (virtio-disk-arguments file :format "vhdx")))
    (write-sls-disk file size)
    (unwind-protect
         (flet ((revision! (digit)
                  ;; The anchor's second revision byte, through the VHDX's virtual disk.
                  (uiop:run-program (list (uiop:native-namestring (merge-pathnames #+win32 "qemu-io.exe" #-win32 "qemu-io" *qemu*)) "-f" "vhdx" "-c"
                                          (format nil "write -P ~D ~D 1" (char-code digit)
                                                  (+ djos-constants:+sls-sb-hash+ 33))
                                          (uiop:native-namestring file))
                                    :output t :error-output t))
                (session (port lines expected &key restored network (machine "q35") v1 high)
                  (let ((log (listener-session disk
                                               (list* "(boot-timings)"
                                                      (format nil "(format t \"DMA-FREE ~~D~~%\" (- (djos-system::iommu-console ~D) (djos-system::iommu-console ~D)))"
                                                              (djos-constants:console-offset :dma-limit)
                                                              (djos-constants:console-offset :dma-next))
                                                      (format nil "(format t \"ARENA ~~D~~%\" (- (djos-system::%word (+ (djos-system::static-space-base) ~D)) ~D))"
                                                              (djos-constants:static-offset :dynamic-end) djos-constants:+dynamic-space-start+)
                                                      (if restored (cons descriptor lines) lines))
                                               :memory 16384    ; staging above 4 GiB, and equal arenas
                                               :port (djos-kernel::qemu-port port) :machine machine
                                               :timeout 600 :qemu-arguments
                                               (append drive (when network *qemu-network-arguments*)))))
                    (when v1
                      (is (search "DJOS: mounting SLS: This SLS disk has D144's layout" log)
                          "~A" (text-tail log 1600)))
                    (let ((startup (search (if network "DJOS: network: address 10.0.2.15 (DHCP)"
                                               "DJOS: network: no network device") log))
                          (ready (search (if restored "DJOS: checkpoint restored" "DJOS listener:") log)))
                      (is (and startup ready (< startup ready)) "~A" (text-tail log 1600)))
                    (is (>= (output-number (format nil "~%DMA-FREE") log) (* 500 1024 1024)))
                    ;; a large checkpoint above 4 GiB takes nothing from the heap (D206)
                    (let ((arena (output-number (format nil "~%ARENA") log)))
                      (format t "~&Arena on ~A: ~D bytes~%" machine arena)
                      (is (integerp arena))
                      (is (eql arena (cdr (or (assoc machine arenas :test #'string=)
                                              (first (push (cons machine arena) arenas)))))))
                    (when restored
                      (is (search (if (eq restored :small) ":FORMAT-UPDATED" ":FORMAT-CURRENT") log))
                      (let ((expanded (output-number (format nil "~%EXPANDED") log))
                            (stored (output-number (format nil "~%STORED") log))
                            (limit djos-constants:+sls-bank-bytes+))
                        (format t "~&Checkpoint: ~D bytes, staged at ~X~%" stored
                                (output-number (format nil "~%STAGED") log))
                        ;; Below 4 GiB unless HIGH, a large checkpoint (D204).
                        (is (eq high
                                (>= (or (output-number (format nil "~%STAGED") log) 0) (ash 1 32))))
                        (is (eql djos-constants:+sls-raw-codec+ (output-number (format nil "~%CODEC") log)))
                        (is (eql (if (eq restored :small) 0 1) (output-number (format nil "~%ACTIVE") log)))
                        (is (search (format nil "BANKS ~D ~D ~D ~D" #x100000000 (* 320 2048)
                                            (+ (* 320 2048) 8388608) (/ (+ 32768 (* 8960 1024 1024)) 512))
                                    log))
                        ;; Small fits D144's 192 MiB bank; large passes its 512 MiB EFI limit.
                        (is (and expanded (if (eq restored :small)
                                              (<= expanded (* 192 1024 1024))
                                              (> expanded (* 512 1024 1024)))))
                        (is (and stored (eql stored expanded) (<= stored limit)))))
                    (is (search "DJOS: boot timings" log))
                    (is (< 0 (or (first-prompt-seconds log) 0) 600) "once a boot, also after a restore")
                    (is (search (if restored "RESTORE-STACK " "VOLUME-MODULES ") log))
                    (is (not (search (if restored "VOLUME-MODULES " "RESTORE-STACK ") log)))
                    (is (not (search "Unhandled " log)) "~A" (text-tail log 1000))
                    (let ((marker (search "DJOS: checkpoint restored" log)))
                      (is (if restored (and marker (< marker (or (search expected log) 0))) (null marker))))
                    (is (search expected log) "~A" (text-tail log 1600)))))
           ;; Model the pre-fix ~V,V,'0R output in the saved runtime only. HOLD, compiled, has a closure and
           ;; value cells in its frame (D235).
           (session 45961 '("(defun djos-system::format-radix (s d) (declare (ignore d)) (write-string (make-string 8211 :initial-element #\\0) s) (write-char #\\4 s))"
                            "(defun hold (d) (declare (double-float d)) (let ((x 73) (*print-base* 16) (s (* d 0.5d0)) (r (* d 0.1d0))) (let ((state (let ((c (list 1)) (k nil)) (mapc (lambda (y) (push y c) (setq k (if (checkpoint!) :resumed :saved)) (push x c)) (list 2)) (if (equal c (list x 2 1)) k c)))) (setq s (+ s s) r (- r)) (format t \"~A ~D ~D ~D\" state (+ x *print-base*) s r))))"
                            "(progn (compile 'hold) (hold 1d0))"
                            "(quit)") "SAVED 89 1.0d0 -0.1d0" :network t)
           ;; Repeat real COFF data: unlike a constant fill, it exercises long
           ;; backward references interleaved with literal runs.
           (session 45963 `(,refresh
                            "(defvar *large* (make-array (* 640 1024 1024) :element-type '(unsigned-byte 8)))"
                            "(let ((p 0)) (dolist (u (djos-system::image-units)) (replace *large* (djos-system::%memory-bytes (third u) (fourth u)) :start1 p) (incf p (fourth u))) (let next ((n p)) (when (< n (length *large*)) (replace *large* *large* :start1 n :end2 n) (next (* 2 n)))))"
                            "(setf (aref *large* 17) 73 (aref *large* (1- (length *large*))) 91)"
                            "(let ((x (list 101)) (crc (djos-system::crc32 *large* 0 (length *large*)))) (when (checkpoint!) (format t \"latest ~D ~D ~D ~A\" (car x) (aref *large* 17) (aref *large* (1- (length *large*))) (= crc (djos-system::crc32 *large* 0 (length *large*))))))"
                            "(quit)") "RESUMED 89 1.0d0 -0.1d0" :restored :small :network t)
           (session 45965 `(,refresh "(quit)") "latest 101 73 91 T" :restored :large
                    :machine "q35,max-ram-below-4g=1G" :high t)
           (revision! #\1)
           (session 45969 '("(quit)") "DJOS listener:" :v1 t)
           (revision! #\2)
           (session 45971 `(,refresh "(discard-checkpoint!)" "(quit)") "latest 101 73 91 T" :restored :large
                    :machine "q35,max-ram-below-4g=1536M" :high t)
           (session 45967 '("(quit)") "DJOS listener:" :machine "q35,max-ram-below-4g=1536M"))
      (delete-file-patiently file))))

(defun damage-bank (file offset)
  "Overwrite 64 KiB of bank A on the SLS disk FILE from byte OFFSET."
  (uiop:run-program (list (uiop:native-namestring (merge-pathnames #+win32 "qemu-io.exe" #-win32 "qemu-io" *qemu*)) "-f" "vhdx" "-c"
                          (format nil "write -P 170 ~D 65536" (+ (* 512 djos-constants:+sls-image-lba+) offset))
                          (uiop:native-namestring file))
                    :output t :error-output t))

(test checkpoint-in-place
  "A checkpoint restored with the same memory has its heap and code mapped where they were, and collects (D238).  Its
bank is checked after the prompt: that clears the note the kernel made, and a damaged bank is discarded.  A bank whose
check never ended is checked before it is resumed, and not resumed if it is damaged; not when the system ended
properly.  Firmware with a boot order and stored
variables starts only the boot disk: the kernel must find the store all the same."
  (let* ((directory (merge-pathnames "djos-sls-in-place/" (uiop:temporary-directory)))
         (disk (build-genesis-disk! directory))
         (file (merge-pathnames "arena.vhdx" directory))
         (variables (merge-pathnames "vars.fd" directory))
         (more-arguments '())
         (in-place "heap moved by 0 (conses) and 0 (vectors) bytes, code by 0")
         (finish "(when djos-system::*bank-check* (join-thread djos-system::*bank-check*))")
         (note (format nil "(format t \"~~&NOTE ~~A~~%\" (/= 0 (djos-system::u64 (block-read (djos-system::page-store/device djos-system::*sls*) ~D 1) 0)))"
                       djos-constants:+sls-attempt-sector+))
         (set-note (format nil "(let ((d (djos-system::page-store/device djos-system::*sls*)) (o (djos-system::zero-octets 512))) (djos-system::put-u64 o 0 ~D) (djos-system::put-u64 o 8 (djos-system::little-endian-u32 (block-read d ~D 1) 508)) (block-write d ~D o) (block-flush d))"
                                 djos-constants:+sls-attempt-magic+ djos-constants:+sls-resume-sector+ djos-constants:+sls-attempt-sector+)))
    (write-sls-disk file (ash 10 30))
    (unwind-protect
         (flet ((session (port &rest lines)
                  (listener-session disk lines :port (djos-kernel::qemu-port port) :timeout 60 :memory 6144
                                    :qemu-arguments (append (virtio-disk-arguments file :format "vhdx") more-arguments))))
           ;; enough data for damage to it to leave the runtime alone
           (has (session 45987 "(defvar *data* (make-array (* 64 1024 1024) :element-type '(unsigned-byte 8) :initial-element 73))"
                         "(defun twice (x) (* 2 x))" "(compile 'twice)" "(checkpoint!)" "(checkpoint!)" "(checkpoint!)" "(quit)")
                "DJOS: listener done")
           (has (session 45989 finish note "(format t \"~&HEAP ~A ~A~%\" (progn (djos-system::%gc 3) (djos-system::gc-verify)) (twice (count 73 *data*)))"
                         "(quit)")
                in-place "DJOS: checkpoint restored" "NOTE NIL" "HEAP 0 134217728")
           (uiop:copy-file (merge-pathnames "share/edk2-i386-vars.fd" *qemu*) variables)
           (setq more-arguments (list "-global" "ide-hd.bootindex=0" "-drive"
                                      (format nil "if=pflash,format=raw,file=~A" (uiop:native-namestring variables))))
           (dotimes (i 2)               ; the second time the variables are there
             (has (session (+ 46001 (* 2 i)) "(boot-timings)" finish "(quit)") in-place "DJOS: checkpoint restored"))
           (setq more-arguments '())
           ;; most likely ends before the check does: no matter, the next boot need not check first
           (has (session 46005 "(quit)") in-place "DJOS: checkpoint restored" "DJOS: listener done")
           (has (session 46007 "(format t \"~&CHECK ~A~%\" (and djos-system::*bank-check* t))" "(quit)") "CHECK T")
           ;; the note without an end: the kernel checks the bank, finds it good, and resumes it
           (has (session 46009 finish set-note note "(reboot)") "NOTE T")
           (has (session 46011 "(format t \"~&CHECK ~A~%\" (and djos-system::*bank-check* t))" note "(quit)")
                in-place "DJOS: checkpoint restored" "CHECK NIL" "NOTE NIL")
           (damage-bank file (* 48 1024 1024))
           (has (session 45991 finish "(sleep 30)" "(quit)")
                in-place "DJOS: checkpoint restored" "DJOS: the checkpoint is damaged on its disk")
           (let ((log (session 45993 "(checkpoint!)" "(quit)")))
             (has log "DJOS listener:")
             (lacks log "DJOS: checkpoint restored"))
           ;; as a boot leaves it that stopped before the check ended
           (has (session 45995 finish set-note note "(reboot)")
                "NOTE T")
           (damage-bank file (* 8 1024 1024))
           (let ((log (session 45997 "(quit)")))
             (has log "DJOS listener:")
             (lacks log "DJOS: checkpoint restored")))
      (delete-file-patiently file))))

(test direct-loader
  "QEMU starts the kernel of a boot disk without UEFI firmware (D239).  A checkpoint too large to be staged below 4 GiB is
saved and mapped again there, and real firmware restores it too.  Without a boot disk the loader says so and powers off."
  (let* ((directory (merge-pathnames "djos-direct-loader/" (uiop:temporary-directory)))
         (disk (build-genesis-disk! directory))
         (loader (djos-kernel:build-direct-loader! (merge-pathnames "loader.elf" directory)))
         (file (merge-pathnames "arena.vhdx" directory))
         (check "(format t \"~&HEAP ~A ~A~%\" (progn (djos-system::%gc 3) (djos-system::gc-verify)) (count 73 *data*))"))
    (write-sls-disk file (ash 10 30))
    (unwind-protect
         (flet ((session (port *direct-loader* &rest lines)
                  (listener-session disk lines :port (djos-kernel::qemu-port port) :timeout 120 :memory 12288
                                    :format "raw,if=virtio" :expect-power-off t
                                    :qemu-arguments (virtio-disk-arguments file :format "vhdx"))))
           (has (session 46013 loader "(defvar *data* (make-array (* 448 1024 1024) :element-type '(unsigned-byte 8) :initial-element 73))"
                         "(checkpoint!)" "(quit)")
                "DJOS listener:" "DJOS: listener done")
           (has (session 46015 loader "(when djos-system::*bank-check* (join-thread djos-system::*bank-check*))" check "(quit)")
                "heap moved by 0 (conses) and 0 (vectors) bytes, code by 0" "DJOS: checkpoint restored" "HEAP 0 469762048")
           (has (session 46017 nil check "(quit)") "DJOS: checkpoint restored" "HEAP 0 469762048")
           (has (let ((*direct-loader* loader))
                  (listener-session (write-octets-file (merge-pathnames "blank.img" directory)
                                                       (make-array (ash 1 20) :element-type '(unsigned-byte 8) :initial-element 0))
                                    '() :port (djos-kernel::qemu-port 46019) :timeout 30 :expect-power-off t))
                "DJOS loader: no disk has a kernel"))
      (delete-file-patiently file))))

(defun peer-listener (port)
  "A host TCP socket listening on 127.0.0.1:PORT, whose backlog completes a guest's connections to 10.0.2.2."
  (require :sb-bsd-sockets)
  (let ((socket (make-instance (sock "INET-SOCKET") :type :stream :protocol :tcp)))
    (funcall (sock "SOCKET-BIND") socket (vector 127 0 0 1) port)
    (funcall (sock "SOCKET-LISTEN") socket 5)
    socket))

(test checkpoint-locks
  "Mutexes and TCP connections across a checkpoint (D205).  A thread holds the network's lock and another mutex when
the listener is saved; after the restore, where a new thread has its id, both can be taken, the old connection
fails at once and closes, and a new one opens."
  (require :sb-bsd-sockets)
  (let* ((directory (merge-pathnames "djos-sls-locks/" (uiop:temporary-directory)))
         (disk (build-genesis-disk! directory))
         (size (ash 10 30))
         (file (merge-pathnames "arena.vhdx" directory))
         (peer-port (djos-kernel::qemu-port 45975))
         (peer (peer-listener peer-port)))
    (write-sls-disk file size)
    (unwind-protect
         (flet ((session (port lines)
                  (listener-session disk lines :port (djos-kernel::qemu-port port) :timeout 100
                                    :qemu-arguments
                                    (append (virtio-disk-arguments file :format "vhdx")
                                            *qemu-network-arguments*))))
           (let ((log (session 45977
                               `("(in-package \"DJOS-SYSTEM\")"
                                 ,(format nil "(progn (defvar *old* (tcp-connect \"10.0.2.2\" ~D)) (defvar *held* (make-mutex)))" peer-port)
                                 "(defvar *holder* (make-thread (lambda () (call-with-net *interface* (lambda () (call-with-mutex *held* (lambda () (sleep 1000))))))))"
                                 "(sleep 1)"
                                 "(format t \"~&HELD ~A~%~A~%\" (eq (mutex/owner (network-interface/lock *interface*)) *holder*) (if (checkpoint!) :resumed :saved))"
                                 "(cl-user::quit)"))))
             (is (search (format nil "HELD T~%SAVED") log) "~A" (text-tail log 1600)))
           (let ((log (session 45979
                               `("(defvar *others* (let next ((n 12) (threads '())) (if (= n 0) threads (next (1- n) (cons (make-thread (lambda () (sleep 1000))) threads)))))"
                                 "(format t \"~&SAME ID ~A~%\" (and (find (thread/id *holder*) *others* :key #'thread/id) t))"
                                 "(format t \"~&HOLDER ~A~%\" (thread-alive? *holder*))"
                                 "(format t \"~&MUTEX ~A~%\" (grab-mutex *held* :deadline (+ (get-internal-real-time) 3000)))"
                                 "(format t \"~&READ ~A~%\" (nth-value 1 (ignore-errors (tcp-read *old* (make-array 1 :element-type '(unsigned-byte 8)) :timeout 3))))"
                                 "(format t \"~&CLOSE ~A~%\" (tcp-close *old*))"
                                 ,(format nil "(format t \"~~&NEW ~~A~~%\" (tcp-connection-state (tcp-connect \"10.0.2.2\" ~D)))" peer-port)
                                 "(cl-user::quit)"))))
             (has-lines log "RESUMED" "SAME ID T" "HOLDER NIL" "MUTEX T" "is lost." "CLOSE T" "NEW ESTABLISHED")))
      (funcall (sock "SOCKET-CLOSE") peer)
      (delete-file-patiently file))))

(test checkpoint-full-heap
  "A checkpoint of a heap between generation 3's trigger (2.5U a half) and the exhaustion limit (3U) is restored
with the same memory, and collects and allocates afterwards; one over the limit is refused by the save, and
leaves the previous one in place (D207)."
  (let* ((directory (merge-pathnames "djos-sls-full/" (uiop:temporary-directory)))
         (disk (build-genesis-disk! directory))
         (size (ash 10 30))
         (file (merge-pathnames "arena.vhdx" directory))
         (state (djos-constants:static-address :gc-state)))
    (write-sls-disk file size)
    (unwind-protect
         (flet ((session (port lines)
                  (listener-session disk lines :port (djos-kernel::qemu-port port) :timeout 60 :memory 6144
                                    :qemu-arguments
                                    (virtio-disk-arguments file :format "vhdx"))))
           (has-lines (session 45981
                           `("(in-package \"DJOS-SYSTEM\")"
                             ,(format nil "(defvar *unit* (%word ~D))" (+ state djos-constants:+gc-unit+))
                             ;; quarters of U in generation 3's vector half after a full collection
                             ,(format nil "(defun quarters () (%gc 3) (let ((e ~D)) (floor (* 4 (- (%word (+ e 24)) (%word e) (ash (%word (+ e 8)) -1))) *unit*)))"
                                      (+ state 128 (* 3 64)))
                             "(defun fill-quarters (n) (make-array (* n (floor *unit* 4)) :element-type '(unsigned-byte 8) :initial-element 73))"
                             "(defvar *fill* (fill-quarters (- 11 (quarters))))"
                             "(format t \"~&QUARTERS ~D~%~A~%\" (quarters) (if (checkpoint!) :resumed :saved))"
                             "(cl-user::quit)"))
                  "QUARTERS 11" "SAVED")
           (has-lines (session 45983
                           '("(format t \"~&INTACT ~A ~D~%\" (every (lambda (x) (= x 73)) (subseq *fill* (- (length *fill*) 100000))) (quarters))"
                             "(dotimes (i 200) (make-array (floor *unit* 8) :element-type '(unsigned-byte 8)))"
                             "(format t \"~&CHURNED ~D ~A~%\" (quarters) (gc-verify))"
                             "(defvar *more* (fill-quarters 2))"
                             "(format t \"~&~A~%\" (handler-case (progn (%gc 3) (list :quiet)) (storage-condition () :exhausted)))"
                             "(format t \"~&~A~%\" (handler-case (checkpoint!) (error (c) (subseq (princ-to-string c) 0 38))))"
                             "(cl-user::quit)"))
                  "RESUMED" "INTACT T 11" "CHURNED 11 0" "EXHAUSTED" "The heap is too full for a checkpoint:")
           (has-lines (session 45985 '("(format t \"~&STILL ~D~%\" (quarters))" "(cl-user::quit)")) "RESUMED" "STILL 11"))
      (delete-file-patiently file))))

(test model-disk-swap
  "One listener disk, started with a model disk that is overwritten between the boots (D241): each time the model that is there
becomes the active one, also in a checkpoint saved with another.  A disk DJOS cannot use costs only the model."
  (let* ((directory (merge-pathnames "djos-model-swap/" (uiop:temporary-directory)))
         (listener (build-genesis-disk! directory))
         (gguf (temporary-path "model" "gguf" directory)) (model (temporary-path "model" "vhdx" directory))
         (store (temporary-path "store" "vhdx" directory))
         (show "(format t \"ACTIVE ~S~%\" djos-system:*active-model*)")
         (port 45981))
    (write-sls-disk store (ash 10 30))
    (flet ((session (octets lines &rest drives)
             (when octets
               (write-octets-file gguf octets)
               (djos-disk-image:write-model-disk model gguf))
             (prog1 (listener-session listener (append lines '("(quit)"))
                                      :port (djos-kernel::qemu-port port) :memory 4096
                                      :qemu-arguments (append (and octets (virtio-disk-arguments model :id "model" :format "vhdx,readonly=on"))
                                                              (reduce #'append drives)))
               (incf port 2)))
           (damaged (octets) (fill octets 255 :start 24 :end 32)))      ; the length of the first key
      (unwind-protect
           (let ((store (virtio-disk-arguments store :id "store" :format "vhdx")))
             (has (session (test-model "gemma4" "First")
                           '("(defvar *first* (djos-system:model-tensor djos-system:*active-model* \"output_norm.weight\"))"
                             "(format t \"~A ~S~%\" (if (checkpoint!) \"RESUMED\" \"SAVED\") djos-system:*active-model*)")
                           store)
                  "DJOS: model: #<GEMMA4-MODEL " "SAVED #<GEMMA4-MODEL \"First\", 3 tensors at #x3000000")
             (let ((log (session (test-model "llama" "Second" :without "rope_freqs.weight") (list show "*first*") store)))
               (has log "DJOS: checkpoint restored" "DJOS: model: #<LLAMA-MODEL " "RESUMED #<LLAMA-MODEL \"Second\", 2 tensors at "
                    "ACTIVE #<LLAMA-MODEL \"Second\"" "#<TENSOR output_norm.weight F32 (64) at #x300000")
               (lacks log "GEMMA4"))
             (has (session (test-model "qwen2" "Third") (list show)) "ACTIVE #<QWEN2-MODEL \"Third\", 3 tensors at ")
             (has (session (test-model "mamba" "Fourth") (list show))
                  "DJOS: the model disk: DJOS has no architecture \"mamba\", only gemma4, llama, qwen2" "ACTIVE NIL")
             (has (session (test-model "gemma4" "Fifth" :without "rope_freqs.weight") (list show))
                  "The gemma4 model has no rope_freqs.weight" "ACTIVE NIL")
             (has (session (damaged (test-model "llama" "Sixth")) (list show))
                  "Damaged GGUF file: 18446744073709551615 bytes at byte 32 are not on the disk" "ACTIVE NIL")
             (let ((log (session nil (list show))))
               (has log "ACTIVE NIL")
               (lacks log "model disk" "DJOS: model:")))
        (mapc #'delete-file-patiently (list gguf model store))))))
