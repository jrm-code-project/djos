;;; -*- mode: lisp; -*-
;;; PCI (split from net.lisp): configuration space, finding functions by class, capabilities, base addresses, bus
;;; mastering, and MSI and MSI-X.  Every PCI driver uses it.

(in-package "DJOS-SYSTEM")

;;; ---- PCI configuration space (mechanism 1: ports CF8 and CFC)

(defun pci-address (bus device function offset)
  "Encode a PCI configuration address for BUS:DEVICE.FUNCTION, rounding OFFSET down to a
doubleword boundary and setting the enable bit."
  (logior #x80000000 (ash bus 16) (ash device 11) (ash function 8) (logand offset #xFC)))

(defun pci-read32 (bus device function offset)
  "Select the configuration doubleword containing OFFSET through port #xCF8 and read it from
#xCFC."
  (%io-out32 #xCF8 (pci-address bus device function offset))
  (%io-in32 #xCFC))

(defun pci-write32 (bus device function offset value)
  "Write VALUE through port #xCFC to the PCI configuration doubleword containing OFFSET."
  (%io-out32 #xCF8 (pci-address bus device function offset))
  (%io-out32 #xCFC value))

(defun pci-read8 (bus device function offset)
  "Extract the configuration byte at OFFSET from its enclosing PCI doubleword."
  (ldb (byte 8 (* 8 (logand offset 3))) (pci-read32 bus device function offset)))

(defun pci-functions ()
  "The PCI functions present: a list of (bus device function vendor-and-device-id)."
  (let ((found '()))
    (dotimes (bus 256 (nreverse found))
      (dotimes (device 32)
        (let ((id (pci-read32 bus device 0 0)))
          (unless (= (logand id #xFFFF) #xFFFF)
            (push (list bus device 0 id) found)
            (when (logbitp 7 (pci-read8 bus device 0 14))      ; multi-function
              (do ((function 1 (+ function 1))) ((>= function 8))
                (let ((id (pci-read32 bus device function 0)))
                  (unless (= (logand id #xFFFF) #xFFFF)
                    (push (list bus device function id) found)))))))))))

(defun pci-functions-of-class (class)
  "Those of PCI-FUNCTIONS whose class, subclass and programming interface are the three octets of CLASS."
  (remove-if-not (lambda (f)
                   (destructuring-bind (bus device function id) f
                     (declare (ignore id))
                     (= (ash (pci-read32 bus device function 8) -8) class)))
                 (pci-functions)))

(defun pci-enable-bus-master (bus device function)
  "Let the function decode memory and master the bus, with INTx off."
  (pci-write32 bus device function 4 (logior (logand (pci-read32 bus device function 4) #xFFFF) 6 #x400)))

(defun some-pci-capability (bus device function receiver)
  "The first true value RECEIVER returns for the configuration-space offset of one of the function's capabilities, or NIL."
  (let next ((offset (if (logbitp 20 (pci-read32 bus device function 4))       ; capability list present
                         (logand (pci-read8 bus device function #x34) #xFC)
                         0)))
    (if (plusp offset)
        (or (funcall receiver offset)
            (next (logand (pci-read8 bus device function (+ offset 1)) #xFC)))
        nil)))

(defun pci-capability (bus device function id)
  "The offset of the function's first capability ID, or NIL."
  (some-pci-capability bus device function
                       (lambda (offset) (and (= (pci-read8 bus device function offset) id) offset))))

(defun pci-bar (bus device function bar)
  "The base address in BAR (a 64-bit memory BAR spans two registers)."
  (let ((low (pci-read32 bus device function (+ 16 (* 4 bar)))))
    (if (= (logand low 6) 4)
        (+ (ash (pci-read32 bus device function (+ 20 (* 4 bar))) 32) (logand low (lognot 15)))
        (logand low (lognot 15)))))

(defun pci-msix-enable (bus device function vector)
  "Points entry 0 of the function's MSI-X table at the boot CPU with VECTOR (fixed, edge; HAL.md 6.6)
and enables MSI-X with every other entry masked; true, or NIL without an MSI-X capability."
  (let ((cap (pci-capability bus device function #x11)))
    (when cap
      (let* ((header (pci-read32 bus device function cap))
             (entries (1+ (logand (ash header -16) #x7FF)))
             (place (pci-read32 bus device function (+ cap 4)))
             (table (%map-mmio (+ (pci-bar bus device function (logand place 7)) (logand place (lognot 7)))
                               (* 16 entries)))
             ;; the boot CPU's APIC ID, in its per-CPU block (kernel.lisp *CPU-FIELDS*)
             (apic-id (%mem-ref32 (+ (interrupt-field #.(djos-constants:interrupt-offset :cpu-base)) #.(djos-constants:cpu-offset :apic-id)))))
        (dotimes (i entries) (%mem-set32 (+ table (* 16 i) 12) 1))
        (%mem-set32 table (logior #xFEE00000 (ash apic-id 12)))
        (%mem-set32 (+ table 4) 0)
        (%mem-set32 (+ table 8) vector)
        (%mem-set32 (+ table 12) 0)
        ;; MSI-X enable (bit 15 of message control), function mask (bit 14) clear
        (pci-write32 bus device function cap (logior (logand header (lognot (ash 1 30))) (ash 1 31)))
        t))))

(defun pci-msi-enable (bus device function vector)
  "Points the function's MSI (capability 5; one message, 32- or 64-bit address, per-vector mask
cleared) at the boot CPU with VECTOR (fixed, edge; HAL.md 6.6) and enables it; true, or NIL
without an MSI capability."
  (let ((cap (pci-capability bus device function 5)))
    (when cap
      (let* ((header (pci-read32 bus device function cap))
             (control (ash header -16))
             (wide (logbitp 7 control))         ; 64-bit message address
             (data (+ cap (if wide 12 8)))
             (apic-id (%mem-ref32 (+ (interrupt-field #.(djos-constants:interrupt-offset :cpu-base)) #.(djos-constants:cpu-offset :apic-id)))))
        ;; disabled while it is changed
        (pci-write32 bus device function cap (logand header (lognot (ash 1 16))))
        (pci-write32 bus device function (+ cap 4) (logior #xFEE00000 (ash apic-id 12)))
        (when wide (pci-write32 bus device function (+ cap 8) 0))
        (pci-write32 bus device function data vector)
        (when (logbitp 8 control)               ; per-vector masking: the mask bits follow the data
          (pci-write32 bus device function (+ data 4) 0))
        ;; one message (Multiple Message Enable 0), MSI enable (bit 0 of message control)
        (pci-write32 bus device function cap
                      (logior (logand header (lognot (ash #x70 16))) (ash 1 16)))
        t))))
