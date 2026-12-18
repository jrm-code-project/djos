;;; -*- mode: lisp; -*-
;;; NVMe (DRIVERS.md 9.3; M6; DECISIONS.md D52): an NVM Express driver in Common Lisp, below the
;;; block interface of block.lisp.  Each namespace with 512-byte blocks becomes a BLOCK-DEVICE whose
;;; requests go through NVME-REQUEST, so BLOCK-READ, BLOCK-WRITE, BLOCK-FLUSH, GPT and FAT32 work on
;;; it unchanged.
;;;
;;; One controller: the admin queue pair and one I/O queue pair, 16 entries each, in DMA pages; the
;;; I/O completion queue interrupts through MSI-X entry 0 (the thread that made a request blocks on
;;; its vector's counter, D47), the admin queue is polled.  One command is in flight per
;;; controller, under the controller's mutex (its namespaces share it).  Data moves through the
;;; device's 64 KiB DMA buffer, described by PRP1 and, past one page, PRP2 or a PRP list made once.

(in-package "DJOS-SYSTEM")

(defconstant +nvme-entries+ 16 "Entries in each queue.")

(defstruct (nvme (:conc-name nvme/)
                 (:predicate nvme?) (:constructor make-nvme (name registers stride vector)) (:copier nil))
  "An NVMe controller shared by its namespaces. One mutex serializes use of the admin and I/O
queue pairs and shared DMA buffer; MAX-BYTES limits each transfer to what both controller and buffer allow."
  name
  (registers nil :read-only t)                             ; BAR0, mapped
  (stride nil :read-only t)                                ; doorbell stride in bytes (4 << CAP.DSTRD)
  vector                                ; the MSI-X vector of the I/O completion queue, or 0 (polled)
  asq acq (asq-tail 0) (acq-head 0) (acq-phase 1)
  iosq iocq (iosq-tail 0) (iocq-head 0) (iocq-phase 1)
  (command-id 0)
  identify                              ; DMA page for IDENTIFY data
  prp-list                              ; DMA page: the PRP list of the data buffer's pages 1-15
  buffer                                ; DMA: +BLOCK-BUFFER+ bytes
  max-bytes                             ; MDTS, capped at +BLOCK-BUFFER+
  volatile-cache                        ; true when the controller has a volatile write cache
  (mutex (make-mutex :name "NVMe controller") :read-only t))

(defun nvme-functions ()
  "The NVMe functions: PCI class 01 (mass storage), subclass 08 (NVM), interface 02 (NVMe)."
  (remove-if-not (lambda (f) (destructuring-bind (bus device function id) f
                               (declare (ignore id))
                               (= (ash (pci-read32 bus device function 8) -8) #x010802)))
                 (pci-functions)))

(defun %nvme-ref64 (a)
  "Read a little-endian 64-bit register at A as two 32-bit words, low word first."
  (+ (%mem-ref32 a) (ash (%mem-ref32 (+ a 4)) 32)))

(defun %nvme-doorbell (c queue completion-p value)
  "Notify controller C of QUEUE's new submission tail or, when COMPLETION-P is true, completion
head by writing VALUE to its doorbell."
  (%mem-set32 (+ (nvme/registers c) #x1000 (* (+ (* 2 queue) (if completion-p 1 0)) (nvme/stride c))) value))

(defun nvme-wait-ready (c ready seconds)
  "Waits until CSTS.RDY is READY (1 or 0), at most SECONDS; signals an error otherwise or on CSTS.CFS."
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (do () ((let ((csts (%mem-ref32 (+ (nvme/registers c) #x1C))))
              (when (= csts #xFFFFFFFF) (error "~A: the controller does not answer" (nvme/name c)))
              (when (logbitp 1 csts) (error "~A: controller fatal status" (nvme/name c)))
              (= (logand csts 1) ready))
            t)
      (when (> (get-internal-real-time) deadline)
        (error "~A: CSTS.RDY did not become ~D" (nvme/name c) ready))
      (thread-yield))))

(defun nvme-command (c admin-p opcode &key (nsid 0) (prp1 0) (prp2 0) (cdw10 0) (cdw11 0) (cdw12 0))
  "Submits one command to the admin or the I/O queue and waits for its completion; returns its
DW0, or signals an error with the status."
  (let* ((cid (setf (nvme/command-id c) (logand (+ (nvme/command-id c) 1) #xFFFF)))
         (sq (if admin-p (nvme/asq c) (nvme/iosq c)))
         (tail (if admin-p (nvme/asq-tail c) (nvme/iosq-tail c)))
         (entry (+ sq (* 64 tail)))
         (vector (if admin-p 0 (nvme/vector c)))
         (seen (and (plusp vector) (interrupt-count vector))))
    (dotimes (i 16) (%mem-set32 (+ entry (* 4 i)) 0))
    (%mem-set32 entry (logior opcode (ash cid 16)))
    (%mem-set32 (+ entry 4) nsid)
    (%mem-set64 (+ entry 24) prp1)
    (%mem-set64 (+ entry 32) prp2)
    (%mem-set32 (+ entry 40) cdw10)
    (%mem-set32 (+ entry 44) cdw11)
    (%mem-set32 (+ entry 48) cdw12)
    (mfence)
    (setq tail (mod (+ tail 1) +nvme-entries+))
    (if admin-p (setf (nvme/asq-tail c) tail) (setf (nvme/iosq-tail c) tail))
    (%nvme-doorbell c (if admin-p 0 1) nil tail)
    (let ((deadline (+ (get-internal-real-time) (* 30 internal-time-units-per-second)))
          (cq (if admin-p (nvme/acq c) (nvme/iocq c))))
      (do () (nil)
        (let* ((head (if admin-p (nvme/acq-head c) (nvme/iocq-head c)))
               (phase (if admin-p (nvme/acq-phase c) (nvme/iocq-phase c)))
               (completion (+ cq (* 16 head)))
               (status (%mem-ref16 (+ completion 14))))
          (when (= (logand status 1) phase)
            (let ((dw0 (%mem-ref32 completion)) (id (%mem-ref16 (+ completion 12))))
              (setq head (mod (+ head 1) +nvme-entries+))
              (when (zerop head) (setq phase (- 1 phase)))
              (if admin-p
                  (setf (nvme/acq-head c) head (nvme/acq-phase c) phase)
                  (setf (nvme/iocq-head c) head (nvme/iocq-phase c) phase))
              (%nvme-doorbell c (if admin-p 0 1) t head)
              (when (= id cid)
                (unless (zerop (ash status -1))
                  (error "~A: command ~2,'0X failed: status type ~D code ~2,'0X" (nvme/name c) opcode
                         (logand (ash status -9) 7) (logand (ash status -1) #xFF)))
                (return dw0)))))
        (when (> (get-internal-real-time) deadline)
          (error "~A: command ~2,'0X timed out" (nvme/name c) opcode))
        (if seen
            (progn (%wait-word (interrupt-counter-address vector) seen 100)
                   (setq seen (interrupt-count vector)))
            (thread-yield))))))

(defun nvme-attach (bus device function)
  "Starts the NVMe controller: a list of its namespaces' BLOCK-DEVICEs, or a string saying why not."
  ;; memory decoding, bus mastering, INTx off
  (pci-write32 bus device function 4 (logior (logand (pci-read32 bus device function 4) #xFFFF) 6 #x400))
  (let* ((registers (%map-mmio (pci-bar bus device function 0) #x2000))
         (cap (%nvme-ref64 registers))
         (vector (allocate-vector))
         (c (make-nvme (format nil "NVMe at ~D:~D.~D" bus device function) registers
                        (ash 4 (logand (ash cap -32) 15)) 0))
         (timeout (max 2 (ceiling (* 500 (logand (ash cap -24) #xFF)) 1000))))
    (when (= (logand cap #xFFFFFFFF) #xFFFFFFFF) (return-from nvme-attach "registers do not answer"))
    (unless (logbitp 37 cap) (return-from nvme-attach "no NVM command set"))
    (when (> (logand (ash cap -48) 15) 0) (return-from nvme-attach "4 KiB pages unsupported (CAP.MPSMIN)"))
    (when (< (1+ (logand cap #xFFFF)) +nvme-entries+) (return-from nvme-attach "queues too small"))
    ;; reset: CC.EN clear, then wait for CSTS.RDY to clear
    (%mem-set32 (+ registers #x14) 0)
    (nvme-wait-ready c 0 timeout)
    (setf (nvme/asq c) (net-dma 4096) (nvme/acq c) (net-dma 4096)
          (nvme/iosq c) (net-dma 4096) (nvme/iocq c) (net-dma 4096)
          (nvme/identify c) (net-dma 4096) (nvme/prp-list c) (net-dma 4096)
          (nvme/buffer c) (net-dma +block-buffer+))
    (dotimes (i 15) (%mem-set64 (+ (nvme/prp-list c) (* 8 i)) (+ (nvme/buffer c) (* 4096 (1+ i)))))
    (%mem-set32 (+ registers #x24) (logior (1- +nvme-entries+) (ash (1- +nvme-entries+) 16)))  ; AQA
    (%mem-set64 (+ registers #x28) (nvme/asq c))
    (%mem-set64 (+ registers #x30) (nvme/acq c))
    ;; enable: NVM command set, 4 KiB pages, round robin, 64-byte SQ and 16-byte CQ entries
    (%mem-set32 (+ registers #x14) (logior 1 (ash 6 16) (ash 4 20)))
    (nvme-wait-ready c 1 timeout)
    ;; IDENTIFY controller: MDTS, the volatile write cache
    (nvme-command c t 6 :prp1 (nvme/identify c) :cdw10 1)
    (let* ((id (nvme/identify c))
           (mdts (%mem-ref8 (+ id 77)))
           (model (string-trim " " (let ((s (make-string 40)))           ; bytes 24-63
                                     (dotimes (i 40 s)
                                       (setf (char s i) (code-char (%mem-ref8 (+ id 24 i)))))))))
      (setf (nvme/max-bytes c) (if (or (zerop mdts) (> mdts 4)) +block-buffer+ (* 4096 (ash 1 mdts)))
            (nvme/volatile-cache c) (logbitp 0 (%mem-ref8 (+ id 525)))
            (nvme/name c) (format nil "~A (~A)" (nvme/name c) model)))
    ;; one I/O queue pair; its completion queue interrupts through MSI-X entry 0
    (nvme-command c t 9 :cdw10 7 :cdw11 0)                          ; SET FEATURES: number of queues
    (when (and (plusp vector) (pci-msix-enable bus device function vector))
      (setf (nvme/vector c) vector))
    (nvme-command c t 5 :prp1 (nvme/iocq c) :cdw10 (logior 1 (ash (1- +nvme-entries+) 16))
                         :cdw11 (if (plusp (nvme/vector c)) 3 1))   ; physically contiguous, IEN, vector 0
    (nvme-command c t 1 :prp1 (nvme/iosq c) :cdw10 (logior 1 (ash (1- +nvme-entries+) 16))
                         :cdw11 (logior 1 (ash 1 16)))               ; physically contiguous, CQ 1
    ;; the active namespaces (IDENTIFY, CNS 2), each with its own IDENTIFY
    (nvme-command c t 6 :prp1 (nvme/identify c) :cdw10 2)
    (let ((nsids (let ((nsids '()))
                   (dotimes (i 1024 (nreverse nsids))
                     (let ((nsid (%mem-ref32 (+ (nvme/identify c) (* 4 i)))))
                       (when (zerop nsid) (return (nreverse nsids)))
                       (push nsid nsids)))))
          (devices '()))
      (dolist (nsid nsids (nreverse devices))
        (let ((d (progn
                   (nvme-command c t 6 :nsid nsid :prp1 (nvme/identify c) :cdw10 0)
                   (let* ((id (nvme/identify c))
                          (blocks (%nvme-ref64 id))
                          (lba-format (logand (%mem-ref8 (+ id 26)) 15))
                          (lbads (%mem-ref8 (+ id 128 (* 4 lba-format) 2))))
                     (if (/= lbads 9)
                         (format nil "namespace ~D has ~D-byte blocks (512 only)" nsid (ash 1 lbads))
                         (let ((d (make-block-device (format nil "~A namespace ~D" (nvme/name c) nsid)
                                                      c blocks nil (nvme/vector c) nil (nvme/buffer c))))
                           (setf (block-device/mutex d) (nvme/mutex c)
                                 (block-device/max-bytes d) (nvme/max-bytes c)
                                 (block-device/request-fn d)
                                 (let ((nsid nsid)) (lambda (d type sector bytes) (nvme-request d nsid type sector bytes))))
                           d))))))
          (if (stringp d)
              (format t "~&DJOS: block: ~A: ~A~%" (nvme/name c) d)
              (push d devices)))))))

(defun nvme-request (d nsid type sector bytes)
  "Block layer request TYPE (0 read, 1 write, 4 flush) of BYTES in the buffer from SECTOR on
namespace NSID of D's controller (D's QUEUE slot)."
  (let* ((c (block-device/queue d)) (buffer (nvme/buffer c)))
    (case type
      (4 (nvme-command c nil 0 :nsid nsid))                         ; FLUSH
      (t (nvme-command c nil (if (= type 0) 2 1) :nsid nsid         ; READ, WRITE
                        :prp1 buffer
                        :prp2 (cond ((<= bytes 4096) 0)
                                    ((<= bytes 8192) (+ buffer 4096))
                                    (t (nvme/prp-list c)))
                        :cdw10 (logand sector #xFFFFFFFF) :cdw11 (ash sector -32)
                        :cdw12 (1- (floor bytes +block-sector-bytes+)))))
    nil))

(defun nvme-devices ()
  "Starts every NVMe controller; their namespaces as BLOCK-DEVICEs (BLOCK-DEVICES calls this)."
  (let ((devices '()))
    (dolist (f (nvme-functions) devices)
      (destructuring-bind (bus device function &rest more) f   ; more: the PCI ID
        (declare (ignore more))
        (let ((ds (handler-case (nvme-attach bus device function)
                    (error (e) (format nil "~A" e)))))
          (if (stringp ds)
              (format t "~&DJOS: block: NVMe at ~D:~D.~D: ~A~%" bus device function ds)
              (progn
                (dolist (d ds)
                  (format t "~&DJOS: block: ~A, ~D sectors (~D MiB), ~:[polled~;MSI-X vector ~:*~D~]~%"
                          (block-device/name d) (block-device/sectors d) (floor (block-device/sectors d) 2048)
                          (and (plusp (block-device/vector d)) (block-device/vector d))))
                (setq devices (append devices ds)))))))))
