;;; -*- mode: lisp; -*-
;;; AHCI (DRIVERS.md 9; M6): a SATA driver in Common Lisp, below the block interface of block.lisp.
;;; Every port of an AHCI controller (PCI class 01 06 01) with an ATA disk (not ATAPI) becomes a BLOCK-DEVICE
;;; whose requests go through AHCI-REQUEST, so BLOCK-READ, BLOCK-WRITE, BLOCK-FLUSH, GPT and FAT32
;;; work on it unchanged.  QEMU's q35 machine has one (ICH9, 0:31.2, ports ide.0 to ide.5).
;;;
;;; The controller is reset and put in AHCI mode; each port gets one DMA page holding its command
;;; list (only slot 0 is used: one command is in flight per port, under the device's mutex), its
;;; received-FIS area and its command table, whose one PRDT entry describes the device's 64 KiB DMA
;;; buffer.  Commands are LBA48 DMA (READ DMA EXT, WRITE DMA EXT) and FLUSH CACHE EXT.  Completions
;;; interrupt through MSI, one vector for the controller (the thread that made a request blocks on
;;; its counter, D47); without MSI the thread polls.

(in-package "DJOS-SYSTEM")

(defstruct (ahci-port (:conc-name ahci-port/) (:predicate ahci-port?)
                      (:constructor make-ahci-port (name registers hba number vector page buffer))
                       (:copier nil))
  "One SATA port's mapped registers and DMA storage for a single outstanding ATA command.
The port shares its controller's MSI vector, or polls for completion when the vector is zero."
  name
  (registers nil :read-only t)                             ; the port's registers (ABAR + #x100 + #x80 * port)
  (hba nil :read-only t)                                   ; ABAR, mapped
  (number nil :read-only t)                                ; the port number
  (vector nil :read-only t)                                ; the controller's MSI vector, or 0 (polled)
  (page nil :read-only t)                                  ; DMA: command list at 0, received FISes at 1024, table at 2048
  buffer)                               ; DMA: +BLOCK-BUFFER+ bytes

(defun ahci-functions ()
  "The AHCI functions: PCI class 01 (mass storage), subclass 06 (SATA), interface 01 (AHCI 1.0)."
  (remove-if-not (lambda (f) (destructuring-bind (bus device function id) f
                               (declare (ignore id))
                               (= (ash (pci-read32 bus device function 8) -8) #x010601)))
                 (pci-functions)))

(defun ahci-wait (seconds test)
  "Calls TEST until it returns true, at most SECONDS; its value, or NIL."
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (do ((value (funcall test) (funcall test))) (value value)
      (when (> (get-internal-real-time) deadline) (return nil))
      (thread-yield))))

(defun ahci-port-stop (registers)
  "Stops a port's command list and FIS receive engines (PxCMD.ST, then FRE); true once they stopped."
  (let ((command (+ registers #x18)))
    (%mem-set32 command (logand (%mem-ref32 command) (lognot 1)))
    (and (ahci-wait 1 (lambda () (not (logbitp 15 (%mem-ref32 command)))))      ; CR
         (progn (%mem-set32 command (logand (%mem-ref32 command) (lognot #x10)))
                (ahci-wait 1 (lambda () (not (logbitp 14 (%mem-ref32 command))))))))) ; FR

(defun ahci-port-start (registers)
  "Clear the stopped port's error and interrupt status and enable FIS reception. Wait up to one
second for PxTFD BSY and DRQ to clear, then start the command list even if the wait timed out."
  (let ((command (+ registers #x18)))
    (%mem-set32 (+ registers #x30) #xFFFFFFFF)                   ; PxSERR
    (%mem-set32 (+ registers #x10) #xFFFFFFFF)                   ; PxIS
    (%mem-set32 command (logior (%mem-ref32 command) #x10))      ; FRE
    (ahci-wait 1 (lambda () (zerop (logand (%mem-ref32 (+ registers #x20)) #x88))))
    (%mem-set32 command (logior (%mem-ref32 command) 1))))       ; ST

(defun ahci-command (p command &key (lba 0) (count 0) (bytes 0) write)
  "Runs one ATA COMMAND on port P through command slot 0, with BYTES of data in P's buffer (WRITE:
to the device), and waits for it; signals an error if the device reports one or does not answer."
  (let* ((registers (ahci-port/registers p))
         (page (ahci-port/page p))
         (table (+ page 2048))
         (vector (ahci-port/vector p)))
    ;; the command header: a 5-dword H2D register FIS, W, one PRD when there is data
    (%mem-set32 page (logior 5 (if write #x40 0) (if (plusp bytes) (ash 1 16) 0)))
    (%mem-set32 (+ page 4) 0)                                    ; PRDBC
    (%mem-set64 (+ page 8) table)
    (dotimes (i 16) (%mem-set32 (+ table (* 4 i)) 0))
    (%mem-set8 table #x27)                                       ; H2D register FIS
    (%mem-set8 (+ table 1) #x80)                                 ; C: a command
    (%mem-set8 (+ table 2) command)
    (%mem-set8 (+ table 4) (logand lba #xFF))
    (%mem-set8 (+ table 5) (logand (ash lba -8) #xFF))
    (%mem-set8 (+ table 6) (logand (ash lba -16) #xFF))
    (%mem-set8 (+ table 7) #x40)                                 ; device: LBA
    (%mem-set8 (+ table 8) (logand (ash lba -24) #xFF))
    (%mem-set8 (+ table 9) (logand (ash lba -32) #xFF))
    (%mem-set8 (+ table 10) (logand (ash lba -40) #xFF))
    (%mem-set8 (+ table 12) (logand count #xFF))
    (%mem-set8 (+ table 13) (logand (ash count -8) #xFF))
    (%mem-set64 (+ table #x80) (ahci-port/buffer p))            ; PRD 0: the buffer
    (%mem-set32 (+ table #x88) 0)
    (%mem-set32 (+ table #x8C) (logand (1- (max bytes 2)) #x3FFFFF))
    (unless (ahci-wait 5 (lambda () (zerop (logand (%mem-ref32 (+ registers #x20)) #x88))))
      (error "~A: the device stays busy (PxTFD ~8,'0X)" (ahci-port/name p) (%mem-ref32 (+ registers #x20))))
    ;; interrupt status cleared, port's then the controller's, before the command: MSI is edge
    (%mem-set32 (+ registers #x10) #xFFFFFFFF)
    (%mem-set32 (+ (ahci-port/hba p) 8) (ash 1 (ahci-port/number p)))
    (let ((seen (and (plusp vector) (interrupt-count vector)))
          (deadline (+ (get-internal-real-time) (* 30 internal-time-units-per-second))))
      (mfence)
      (%mem-set32 (+ registers #x38) 1)                          ; PxCI: slot 0
      (do () ((or (zerop (logand (%mem-ref32 (+ registers #x38)) 1))
                  (logbitp 30 (%mem-ref32 (+ registers #x10)))))  ; TFES
        (when (> (get-internal-real-time) deadline)
          (ahci-port-stop registers)
          (ahci-port-start registers)
          (error "~A: command ~2,'0X timed out" (ahci-port/name p) command))
        (if seen
            (progn (%wait-word (interrupt-counter-address vector) seen 100)
                   (setq seen (interrupt-count vector)))
            (thread-yield)))
      (let ((status (%mem-ref32 (+ registers #x10))) (tfd (%mem-ref32 (+ registers #x20))))
        (%mem-set32 (+ registers #x10) status)
        (%mem-set32 (+ (ahci-port/hba p) 8) (ash 1 (ahci-port/number p)))
        (when (or (logbitp 30 status) (logtest tfd 1)                  ; TFES, ERR
                  (logtest status #x78000000))                         ; IFS HBDS HBFS TFES
          ;; the port stops itself on an error: restarting it clears PxCI
          (ahci-port-stop registers)
          (ahci-port-start registers)
          (error "~A: command ~2,'0X at sector ~D failed: status ~2,'0X error ~2,'0X (PxIS ~8,'0X)"
                 (ahci-port/name p) command lba (logand tfd #xFF) (logand (ash tfd -8) #xFF) status))))
    nil))

(defun ahci-identify-string (address words)
  "An ATA IDENTIFY string: WORDS words at ADDRESS, each with its two characters swapped, trimmed."
  (let ((s (make-string (* 2 words))))
    (dotimes (i words)
      (setf (char s (* 2 i)) (code-char (%mem-ref8 (+ address (* 2 i) 1)))
            (char s (1+ (* 2 i))) (code-char (%mem-ref8 (+ address (* 2 i))))))
    (string-trim " " s)))

(defun ahci-port-attach (abar number vector name)
  "Sets up port NUMBER of the controller at ABAR: its BLOCK-DEVICE, NIL when nothing is attached,
or a string saying why not."
  (let* ((registers (+ abar #x100 (* #x80 number)))
         (sstatus (%mem-ref32 (+ registers #x28))))
    (unless (= (logand sstatus 15) 3) (return-from ahci-port-attach nil))    ; DET: device, PHY up
    (unless (ahci-port-stop registers) (return-from ahci-port-attach "the port does not stop"))
    (let* ((page (net-dma 4096))
           (p (make-ahci-port (format nil "~A port ~D" name number) registers abar number vector
                               page nil)))
      (when (and (>= (+ page 4096) (ash 1 32)) (not (logbitp 31 (%mem-ref32 abar))))
        (return-from ahci-port-attach "DMA memory above 4 GiB without 64-bit addressing (CAP.S64A)"))
      (dotimes (i 1024) (%mem-set32 (+ page (* 4 i)) 0))
      ;; 32-bit accesses only: QEMU's AHCI registers take no others
      (%mem-set32 registers (logand page #xFFFFFFFF))            ; PxCLB, PxCLBU
      (%mem-set32 (+ registers 4) (ash page -32))
      (%mem-set32 (+ registers 8) (logand (+ page 1024) #xFFFFFFFF))   ; PxFB, PxFBU
      (%mem-set32 (+ registers 12) (ash (+ page 1024) -32))
      (%mem-set32 (+ registers #x14) (if (plusp vector) #x7900002F 0))  ; PxIE: D2H PIO DMA SDB DP, errors
      (ahci-port-start registers)
      ;; QEMU sets the signature when FIS receive starts, hardware at the first D2H FIS
      (let ((signature (ahci-wait 2 (lambda () (let ((s (%mem-ref32 (+ registers #x24))))
                                                  (and (/= s #xFFFFFFFF) s))))))
        (unless (eql signature #x00000101)
          (ahci-port-stop registers)
          (return-from ahci-port-attach
            (cond ((eql signature #xEB140101) nil)                   ; ATAPI (q35's CD-ROM): ignored
                  (signature (format nil "port ~D: not an ATA disk (signature ~8,'0X)" number signature))
                  (t (format nil "port ~D: no signature" number))))))
      ;; an ATA disk: its data buffer, then IDENTIFY DEVICE
      (setf (ahci-port/buffer p) (net-dma +block-buffer+))
      (when (and (>= (+ (ahci-port/buffer p) +block-buffer+) (ash 1 32)) (not (logbitp 31 (%mem-ref32 abar))))
        (ahci-port-stop registers)
        (return-from ahci-port-attach "DMA memory above 4 GiB without 64-bit addressing (CAP.S64A)"))
      (ahci-command p #xEC :bytes 512)
      (let* ((id (ahci-port/buffer p))
             (word (lambda (i) (+ (%mem-ref8 (+ id (* 2 i))) (ash (%mem-ref8 (+ id (* 2 i) 1)) 8))))
             (model (ahci-identify-string (+ id 54) 20)))       ; words 27-46
        (unless (logbitp 10 (funcall word 83))
          (ahci-port-stop registers)
          (return-from ahci-port-attach (format nil "port ~D (~A): no LBA48" number model)))
        (let ((sectors (+ (funcall word 100) (ash (funcall word 101) 16)
                          (ash (funcall word 102) 32) (ash (funcall word 103) 48))))
          (setf (ahci-port/name p) (format nil "~A (~A)" (ahci-port/name p) model))
          (let ((d (make-block-device (ahci-port/name p) p sectors nil vector nil (ahci-port/buffer p))))
            (setf (block-device/request-fn d) #'ahci-request
                  (block-device/max-bytes d) +block-buffer+)
            d))))))

(defun ahci-attach (bus device function)
  "Starts the AHCI controller: a list of its disks' BLOCK-DEVICEs, or a string saying why not."
  ;; memory decoding, bus mastering, INTx off
  (pci-write32 bus device function 4 (logior (logand (pci-read32 bus device function 4) #xFFFF) 6 #x400))
  (let* ((name (format nil "AHCI at ~D:~D.~D" bus device function))
         (abar (%map-mmio (pci-bar bus device function 5) #x1100))
         (ghc (+ abar 4)))
    (when (= (%mem-ref32 abar) #xFFFFFFFF) (return-from ahci-attach "registers do not answer"))
    ;; reset (GHC.HR clears itself), then AHCI mode
    (%mem-set32 ghc (logior (%mem-ref32 ghc) (ash 1 31)))
    (%mem-set32 ghc (logior (%mem-ref32 ghc) 1))
    (unless (ahci-wait 1 (lambda () (not (logbitp 0 (%mem-ref32 ghc)))))
      (return-from ahci-attach "the controller does not reset"))
    (%mem-set32 ghc (ash 1 31))
    (let* ((vector (allocate-vector))
           (vector (if (and (plusp vector) (pci-msi-enable bus device function vector)) vector 0))
           (implemented (%mem-ref32 (+ abar #x0C)))
           (devices '()))
      (when (logbitp 27 (%mem-ref32 abar))                        ; CAP.SSS: spin up every port
        (dotimes (i 32)
          (when (logbitp i implemented)
            (let ((command (+ abar #x100 (* #x80 i) #x18)))
              (%mem-set32 command (logior (%mem-ref32 command) 6))))))   ; SUD, POD
      ;; a link comes up within 10 ms of the reset
      (ahci-wait 1 (lambda () (dotimes (i 32 t)
                                 (when (and (logbitp i implemented)
                                            (= (logand (%mem-ref32 (+ abar #x100 (* #x80 i) #x28)) 15) 1))
                                   (return nil)))))
      (%mem-set32 (+ abar 8) #xFFFFFFFF)                          ; IS
      (when (plusp vector) (%mem-set32 ghc (logior (ash 1 31) 2)))  ; IE
      (dotimes (i 32 (nreverse devices))
        (when (logbitp i implemented)
          (let ((d (handler-case (ahci-port-attach abar i vector name)
                     (error (e) (format nil "port ~D: ~A" i e)))))
            (cond ((stringp d) (format t "~&DJOS: block: ~A: ~A~%" name d))
                  (d (push d devices)))))))))

(defun ahci-request (d type sector bytes)
  "Block layer request TYPE (0 read, 1 write, 4 flush) of BYTES in the buffer from SECTOR on D's
port (D's QUEUE slot)."
  (let ((p (block-device/queue d)))
    (case type
      (4 (ahci-command p #xEA))                                 ; FLUSH CACHE EXT
      (t (ahci-command p (if (= type 0) #x25 #x35)              ; READ DMA EXT, WRITE DMA EXT
                        :lba sector :count (floor bytes +block-sector-bytes+) :bytes bytes :write (= type 1))))
    nil))

(defun ahci-devices ()
  "Starts every AHCI controller; their disks as BLOCK-DEVICEs (BLOCK-DEVICES calls this)."
  (let ((devices '()))
    (dolist (f (ahci-functions) devices)
      (destructuring-bind (bus device function &rest more) f   ; more: the PCI ID
        (declare (ignore more))
        (let ((ds (handler-case (ahci-attach bus device function)
                    (error (e) (format nil "~A" e)))))
          (if (stringp ds)
              (format t "~&DJOS: block: AHCI at ~D:~D.~D: ~A~%" bus device function ds)
              (progn
                (dolist (d ds)
                  (format t "~&DJOS: block: ~A, ~D sectors (~D MiB), ~:[polled~;MSI vector ~:*~D~]~%"
                          (block-device/name d) (block-device/sectors d) (floor (block-device/sectors d) 2048)
                          (and (plusp (block-device/vector d)) (block-device/vector d))))
                (setq devices (append devices ds)))))))))
