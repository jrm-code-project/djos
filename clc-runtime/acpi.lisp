;;; -*- mode: lisp; -*-
;;; ACPI's static tables (HAL.md H2, 6; DECISIONS.md D51): the RSDP the kernel found in the UEFI
;;; configuration table (boot information block +48), the XSDT (or RSDT), and the MADT, which lists
;;; the CPUs' local APICs, the I/O APICs with their GSI ranges, the ISA interrupt source overrides
;;; and the NMI wiring.  Device interrupts are routed with it: ROUTE-GSI programs the redirection
;;; entry of the I/O APIC that owns a GSI (HAL.md 6.3), and %ROUTE-ISA-IRQ maps an ISA IRQ through
;;; the overrides first.  The tables are read where the firmware left them, in the identity-mapped
;;; first 4 GiB.

(in-package "DJOS-SYSTEM")

(defun %acpi-u8 (a) (%mem-ref8 a))
(defun %acpi-u16 (a) (+ (%mem-ref8 a) (ash (%mem-ref8 (+ a 1)) 8)))
(defun %acpi-u32 (a) (+ (%acpi-u16 a) (ash (%acpi-u16 (+ a 2)) 16)))
(defun %acpi-u64 (a) (+ (%acpi-u32 a) (ash (%acpi-u32 (+ a 4)) 32)))

(defun %acpi-string (a n)
  (let ((s (make-string n)))
    (dotimes (i n s) (setf (char s i) (code-char (%mem-ref8 (+ a i)))))))

(defun %acpi-checksum-p (a n)
  (zerop (logand (let ((sum 0)) (dotimes (i n sum) (setq sum (+ sum (%mem-ref8 (+ a i)))))) 255)))

(defun %acpi-mapped-p (a n)
  ;; the identity map covers 0-4 GiB (kernel.lisp)
  (and (plusp a) (<= (+ a n) #x100000000)))

(defun %acpi-rsdp ()
  "The address of the RSDP, if the kernel found a valid one, else NIL."
  (let ((info (%boot-info)))
    (when (= (%acpi-u64 info) #x544F4F42534F4A44)            ; "DJOSBOOT"
      (let ((rsdp (%acpi-u64 (+ info 48))))
        (and (%acpi-mapped-p rsdp 36)
             (string= (%acpi-string rsdp 8) "RSD PTR ")
             (%acpi-checksum-p rsdp 20)
             rsdp)))))

(defun %acpi-table-addresses ()
  "The addresses of the tables the XSDT (or, before ACPI 2.0, the RSDT) lists, valid ones only."
  (let ((rsdp (%acpi-rsdp)))
    (when rsdp
      (multiple-value-bind (root width)
          (if (and (>= (%acpi-u8 (+ rsdp 15)) 2) (plusp (%acpi-u64 (+ rsdp 24))))
              (values (%acpi-u64 (+ rsdp 24)) 8)
              (values (%acpi-u32 (+ rsdp 16)) 4))
        (when (and (%acpi-mapped-p root 36) (%acpi-checksum-p root (%acpi-u32 (+ root 4))))
          (let ((end (+ root (%acpi-u32 (+ root 4)))) (tables '()))
            (do ((p (+ root 36) (+ p width))) ((>= p end) (nreverse tables))
              (let ((table (if (= width 8) (%acpi-u64 p) (%acpi-u32 p))))
                (when (and (%acpi-mapped-p table 36) (%acpi-mapped-p table (%acpi-u32 (+ table 4)))
                           (%acpi-checksum-p table (%acpi-u32 (+ table 4))))
                  (push table tables))))))))))

(defun acpi-tables ()
  "The signatures of the ACPI tables the firmware lists (\"FACP\", \"APIC\", ...)."
  (mapcar (lambda (table) (%acpi-string table 4)) (%acpi-table-addresses)))

(defun %acpi-table (signature)
  (find signature (%acpi-table-addresses) :key (lambda (table) (%acpi-string table 4)) :test #'string=))

;;; ---- the MADT (ACPI 6.5, 5.2.12)

(defstruct (madt (:constructor %make-madt) (:copier nil))
  local-apic-address
  pc-at-compatible                      ; true when 8259 PICs are present (the kernel masks them)
  cpus                                  ; (apic-id :acpi-id N :enabled T/NIL :online-capable T/NIL)
  io-apics                              ; (id address gsi-base entries)
  overrides                             ; (isa-irq gsi polarity trigger): :high/:low/NIL, :edge/:level/NIL
  nmis)                                 ; (acpi-id-or-:all lint polarity trigger)

(defun %mps-flags (flags)
  "The polarity and trigger of MPS INTI FLAGS: NIL where the bus's default applies."
  (values (case (logand flags 3) (1 :high) (3 :low) (t nil))
          (case (logand (ash flags -2) 3) (1 :edge) (3 :level) (t nil))))

(defun %io-apic-entries (address)
  "The redirection entries of the I/O APIC at ADDRESS (its version register's maximum + 1)."
  (let ((window (%map-mmio address 4096)))
    (%mem-set32 window 1)
    (+ 1 (logand (ash (%mem-ref32 (+ window 16)) -16) #xFF))))

(defun %parse-madt (table)
  (let ((cpus '()) (io-apics '()) (overrides '()) (nmis '())
        (local (%acpi-u32 (+ table 36))) (end (+ table (%acpi-u32 (+ table 4)))))
    (do ((p (+ table 44)))
        ((>= (+ p 2) end))
      (let ((type (%acpi-u8 p)) (length (%acpi-u8 (+ p 1))))
        (when (< length 2) (return))
        (case type
          (0 (let ((flags (%acpi-u32 (+ p 4))))
               (push (list (%acpi-u8 (+ p 3)) :acpi-id (%acpi-u8 (+ p 2))
                           :enabled (logbitp 0 flags) :online-capable (logbitp 1 flags))
                     cpus)))
          (9 (let ((flags (%acpi-u32 (+ p 8))))
               (push (list (%acpi-u32 (+ p 4)) :acpi-id (%acpi-u32 (+ p 12))
                           :enabled (logbitp 0 flags) :online-capable (logbitp 1 flags))
                     cpus)))
          (1 (let ((address (%acpi-u32 (+ p 4))))
               (push (list (%acpi-u8 (+ p 2)) address (%acpi-u32 (+ p 8)) (%io-apic-entries address))
                     io-apics)))
          (2 (multiple-value-bind (polarity trigger) (%mps-flags (%acpi-u16 (+ p 8)))
               (when (zerop (%acpi-u8 (+ p 2)))                ; bus 0: ISA
                 (push (list (%acpi-u8 (+ p 3)) (%acpi-u32 (+ p 4)) polarity trigger) overrides))))
          (4 (multiple-value-bind (polarity trigger) (%mps-flags (%acpi-u16 (+ p 3)))
               (push (list (if (= (%acpi-u8 (+ p 2)) #xFF) :all (%acpi-u8 (+ p 2))) (%acpi-u8 (+ p 5))
                           polarity trigger)
                     nmis)))
          (5 (setq local (%acpi-u64 (+ p 4))))
          (10 (multiple-value-bind (polarity trigger) (%mps-flags (%acpi-u16 (+ p 2)))
                (push (list (if (= (%acpi-u32 (+ p 4)) #xFFFFFFFF) :all (%acpi-u32 (+ p 4))) (%acpi-u8 (+ p 8))
                            polarity trigger)
                      nmis))))
        (setq p (+ p length))))
    (%make-madt :local-apic-address local :pc-at-compatible (logbitp 0 (%acpi-u32 (+ table 40)))
                :cpus (nreverse cpus) :io-apics (nreverse io-apics) :overrides (nreverse overrides)
                :nmis (nreverse nmis))))

(defvar %*madt* :unknown)

(defun madt ()
  "The MADT, parsed (a MADT structure), or NIL without one."
  (when (eq %*madt* :unknown)
    (setq %*madt* (let ((table (%acpi-table "APIC"))) (and table (%parse-madt table)))))
  %*madt*)

;;; ---- the CPU list

(defun %online-apic-ids ()
  "The APIC IDs of the CPUs online (the kernel's per-CPU blocks; D45 step 5)."
  (let ((base (%interrupt-field #.(djos-constants:interrupt-offset :cpu-base))) (count (max 1 (%interrupt-field #.(djos-constants:interrupt-offset :cpus-online)))))
    (if (zerop base)
        '()
        (let ((ids '()))
          (dotimes (k count (nreverse ids))
            (push (%mem-ref32 (+ base (* k #.djos-constants:+cpu-block-bytes+) #.(djos-constants:cpu-offset :apic-id))) ids))))))

(defun machine-cpus ()
  "The CPUs: those the MADT lists, each as (:apic-id N :enabled T/NIL :online T/NIL), followed by
any CPU online the MADT does not list."
  (let ((online (%online-apic-ids)) (madt (madt)))
    (append (mapcar (lambda (cpu)
                      (let ((id (car cpu)) (properties (cdr cpu)))
                        (list :apic-id id :enabled (getf properties :enabled)
                              :online (and (member id online) t))))
                    (and madt (madt-cpus madt)))
            (mapcar (lambda (id) (list :apic-id id :enabled t :online t))
                    (remove-if (lambda (id) (and madt (assoc id (madt-cpus madt)))) online)))))

;;; ---- routing interrupts (HAL.md 6.3)

(defun route-gsi (gsi vector &key apic-id (polarity :high) (trigger :edge))
  "Routes GSI to VECTOR on the CPU with APIC-ID (by default the boot CPU), fixed delivery,
physical destination, unmasked, through the I/O APIC the MADT gives for it; T, or NIL when no I/O
APIC owns GSI.  Level-triggered lines are refused: raw handlers do not quiet the device (D47)."
  (when (eq trigger :level) (error "Level-triggered GSI ~D is not supported (D47)" gsi))
  (let* ((madt (madt))
         (io-apic (find-if (lambda (a) (destructuring-bind (id address base entries) a
                                         (declare (ignore id address))
                                         (and (<= base gsi) (< gsi (+ base entries)))))
                           (and madt (madt-io-apics madt)))))
    (when io-apic
      (destructuring-bind (id address base entries) io-apic
        (declare (ignore id entries))
        (let ((window (%map-mmio address 4096))
              (pin (- gsi base))
              (apic-id (or apic-id (%mem-ref32 (+ (%interrupt-field #.(djos-constants:interrupt-offset :cpu-base)) #.(djos-constants:cpu-offset :apic-id))))))
          (%mem-set32 window (+ #x11 (* 2 pin))) (%mem-set32 (+ window 16) (ash apic-id 24))
          (%mem-set32 window (+ #x10 (* 2 pin)))
          (%mem-set32 (+ window 16) (logior vector (if (eq polarity :low) (ash 1 13) 0)))
          t)))))

(defun %route-isa-irq (irq vector)
  "Routes ISA IRQ to VECTOR through the MADT's source override for it (ISA's default: the GSI of
the same number, active high, edge); T, or NIL."
  (let ((override (and (madt) (assoc irq (madt-overrides (madt))))))
    (if override
        (destructuring-bind (gsi polarity trigger) (cdr override)
          (route-gsi gsi vector :polarity (or polarity :high) :trigger (or trigger :edge)))
        (route-gsi irq vector))))

(import '(acpi-tables madt madt-p madt-cpus madt-io-apics madt-overrides madt-nmis machine-cpus route-gsi)
        "COMMON-LISP-USER")
