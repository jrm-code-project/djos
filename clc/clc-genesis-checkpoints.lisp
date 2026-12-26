;;; -*- mode: lisp; -*-
;;; Checkpoints of a listener disk (split from clc-genesis.lisp): saved and restored, what holds one back, and a full heap.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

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
         (file (merge-pathnames (format nil "arena-~D.vhdx" (random 1000000000 (make-random-state t))) directory))
         (block (make-array (ash 1 20) :element-type '(unsigned-byte 8) :initial-element 0))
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
         (drive (list "-drive" (format nil "file=~A,if=none,format=vhdx,id=sls" file)
                      "-device" "virtio-blk-pci,drive=sls,disable-legacy=on")))
    (replace block (djos-constants:sls-initial-header size))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :error)
      (write-sequence (djos-disk-image::make-vhdx-from-blocks size (lambda (b) (when (zerop b) block))) out))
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
                          "~A" (subseq log (max 0 (- (length log) 1600)))))
                    (let ((startup (search (if network "DJOS: network: address 10.0.2.15 (DHCP)"
                                               "DJOS: network: no network device") log))
                          (ready (search (if restored "DJOS: checkpoint restored" "DJOS listener:") log)))
                      (is (and startup ready (< startup ready)) "~A" (subseq log (max 0 (- (length log) 1600)))))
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
                        (format t "~&Checkpoint: ~D bytes compressed to ~D bytes, staged at ~X~%" expanded stored
                                (output-number (format nil "~%STAGED") log))
                        ;; Below 4 GiB unless HIGH, a large checkpoint (D204).
                        (is (eq high
                                (>= (or (output-number (format nil "~%STAGED") log) 0) (ash 1 32))))
                        (is (eql djos-constants:+sls-lz-codec+ (output-number (format nil "~%CODEC") log)))
                        (is (eql (if (eq restored :small) 0 1) (output-number (format nil "~%ACTIVE") log)))
                        (is (search (format nil "BANKS ~D ~D ~D ~D" #x100000000 (* 320 2048)
                                            (+ (* 320 2048) 8388608) (/ (+ 32768 (* 8960 1024 1024)) 512))
                                    log))
                        ;; Small fits D144's 192 MiB bank; large passes its 512 MiB EFI limit.
                        (is (and expanded (if (eq restored :small)
                                              (<= expanded (* 192 1024 1024))
                                              (> expanded (* 512 1024 1024)))))
                        (is (and stored expanded (< 0 stored expanded) (<= stored limit)))))
                    (is (search "DJOS: boot timings" log))
                    (is (< 0 (or (first-prompt-seconds log) 0) 600) "once a boot, also after a restore")
                    (is (search (if restored "RESTORE-STACK " "VOLUME-MODULES ") log))
                    (is (not (search (if restored "VOLUME-MODULES " "RESTORE-STACK ") log)))
                    (is (not (search "Unhandled " log)) "~A" (subseq log (max 0 (- (length log) 1000))))
                    (let ((marker (search "DJOS: checkpoint restored" log)))
                      (is (if restored (and marker (< marker (or (search expected log) 0))) (null marker))))
                    (is (search expected log) "~A" (subseq log (max 0 (- (length log) 1600)))))))
           ;; Model the pre-fix ~V,V,'0R output in the saved runtime only.
           (session 45961 '("(defun djos-system::format-radix (s d) (declare (ignore d)) (write-string (make-string 8211 :initial-element #\\0) s) (write-char #\\4 s))"
                            "(defun hold (d) (declare (double-float d)) (let ((x 73) (*print-base* 16) (s (* d 0.5d0)) (r (* d 0.1d0))) (let ((state (if (checkpoint!) :resumed :saved))) (setq s (+ s s) r (- r)) (format t \"~A ~D ~D ~D\" state (+ x *print-base*) s r))))"
                            "(hold 1d0)"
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
      #+win32 (sleep 0.4) ; Windows can hold the VHDX briefly after QEMU exits.
      (delete-file file))))

(defun peer-listener (port)
  "A host TCP socket listening on 127.0.0.1:PORT, whose backlog completes a guest's connections to 10.0.2.2."
  (require :sb-bsd-sockets)
  (let ((socket (make-instance (find-symbol "INET-SOCKET" "SB-BSD-SOCKETS") :type :stream :protocol :tcp)))
    (uiop:symbol-call "SB-BSD-SOCKETS" "SOCKET-BIND" socket (vector 127 0 0 1) port)
    (uiop:symbol-call "SB-BSD-SOCKETS" "SOCKET-LISTEN" socket 5)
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
         (block (make-array (ash 1 20) :element-type '(unsigned-byte 8) :initial-element 0))
         (peer-port (djos-kernel::qemu-port 45975))
         (peer (peer-listener peer-port)))
    (replace block (djos-constants:sls-initial-header size))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence (djos-disk-image::make-vhdx-from-blocks size (lambda (b) (when (zerop b) block))) out))
    (unwind-protect
         (flet ((session (port lines)
                  (listener-session disk lines :port (djos-kernel::qemu-port port) :timeout 100
                                    :qemu-arguments
                                    (append (list "-drive" (format nil "file=~A,if=none,format=vhdx,id=sls" file)
                                                  "-device" "virtio-blk-pci,drive=sls,disable-legacy=on")
                                            *qemu-network-arguments*))))
           (let ((log (session 45977
                               `("(in-package \"DJOS-SYSTEM\")"
                                 ,(format nil "(progn (defvar *old* (tcp-connect \"10.0.2.2\" ~D)) (defvar *held* (make-mutex)))" peer-port)
                                 "(defvar *holder* (make-thread (lambda () (call-with-net *interface* (lambda () (call-with-mutex *held* (lambda () (sleep 1000))))))))"
                                 "(sleep 1)"
                                 "(format t \"~&HELD ~A~%~A~%\" (eq (mutex/owner (network-interface/lock *interface*)) *holder*) (if (checkpoint!) :resumed :saved))"
                                 "(cl-user::quit)"))))
             (is (search (format nil "HELD T~%SAVED") log) "~A" (subseq log (max 0 (- (length log) 1600)))))
           (let ((log (session 45979
                               `("(defvar *others* (let next ((n 12) (threads '())) (if (= n 0) threads (next (1- n) (cons (make-thread (lambda () (sleep 1000))) threads)))))"
                                 "(format t \"~&SAME ID ~A~%\" (and (find (thread/id *holder*) *others* :key #'thread/id) t))"
                                 "(format t \"~&HOLDER ~A~%\" (thread-alive? *holder*))"
                                 "(format t \"~&MUTEX ~A~%\" (grab-mutex *held* :deadline (+ (get-internal-real-time) 3000)))"
                                 "(format t \"~&READ ~A~%\" (nth-value 1 (ignore-errors (tcp-read *old* (make-array 1 :element-type '(unsigned-byte 8)) :timeout 3))))"
                                 "(format t \"~&CLOSE ~A~%\" (tcp-close *old*))"
                                 ,(format nil "(format t \"~~&NEW ~~A~~%\" (tcp-connection-state (tcp-connect \"10.0.2.2\" ~D)))" peer-port)
                                 "(cl-user::quit)"))))
             (dolist (line '("RESUMED" "SAME ID T" "HOLDER NIL" "MUTEX T" "is lost." "CLOSE T" "NEW ESTABLISHED"))
               (is (search (format nil "~A~%" line) log) "missing ~S in:~%~A" line (subseq log (max 0 (- (length log) 1800)))))))
      (uiop:symbol-call "SB-BSD-SOCKETS" "SOCKET-CLOSE" peer)
      #+win32 (sleep 0.4)               ; Windows can hold the VHDX briefly after QEMU exits
      (ignore-errors (delete-file file)))))

(test checkpoint-full-heap
  "A checkpoint of a heap between generation 3's trigger (2.5U a half) and the exhaustion limit (3U) is restored
with the same memory, and collects and allocates afterwards; one over the limit is refused by the save, and
leaves the previous one in place (D207)."
  (let* ((directory (merge-pathnames "djos-sls-full/" (uiop:temporary-directory)))
         (disk (build-genesis-disk! directory))
         (size (ash 10 30))
         (file (merge-pathnames "arena.vhdx" directory))
         (block (make-array (ash 1 20) :element-type '(unsigned-byte 8) :initial-element 0))
         (state (djos-constants:static-address :gc-state)))
    (replace block (djos-constants:sls-initial-header size))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence (djos-disk-image::make-vhdx-from-blocks size (lambda (b) (when (zerop b) block))) out))
    (unwind-protect
         (flet ((session (port lines)
                  (listener-session disk lines :port (djos-kernel::qemu-port port) :timeout 60 :memory 6144
                                    :qemu-arguments
                                    (list "-drive" (format nil "file=~A,if=none,format=vhdx,id=sls" file)
                                          "-device" "virtio-blk-pci,drive=sls,disable-legacy=on")))
                (check (log &rest lines)
                  (dolist (line lines)
                    (is (search (format nil "~A~%" line) log)
                        "missing ~S in:~%~A" line (subseq log (max 0 (- (length log) 1800)))))))
           (check (session 45981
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
           (check (session 45983
                           '("(format t \"~&INTACT ~A ~D~%\" (every (lambda (x) (= x 73)) (subseq *fill* (- (length *fill*) 100000))) (quarters))"
                             "(dotimes (i 200) (make-array (floor *unit* 8) :element-type '(unsigned-byte 8)))"
                             "(format t \"~&CHURNED ~D ~A~%\" (quarters) (gc-verify))"
                             "(defvar *more* (fill-quarters 2))"
                             "(format t \"~&~A~%\" (handler-case (progn (%gc 3) (list :quiet)) (storage-condition () :exhausted)))"
                             "(format t \"~&~A~%\" (handler-case (checkpoint!) (error (c) (subseq (princ-to-string c) 0 38))))"
                             "(cl-user::quit)"))
                  "RESUMED" "INTACT T 11" "CHURNED 11 0" "EXHAUSTED" "The heap is too full for a checkpoint:")
           (check (session 45985 '("(format t \"~&STILL ~D~%\" (quarters))" "(cl-user::quit)")) "RESUMED" "STILL 11"))
      #+win32 (sleep 0.4)               ; Windows can hold the VHDX briefly after QEMU exits
      (ignore-errors (delete-file file)))))
