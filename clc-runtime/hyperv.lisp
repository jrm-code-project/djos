;;; -*- mode: lisp; -*-
;;;; Hypervisor detection and the Hyper-V enlightenments (TLFS): which hypervisor the machine runs
;;;; under (CPUID leaves 1 and #x40000000), the Hyper-V interface and feature check, the guest OS ID
;;;; and hypercall page (set up by system.lisp's HV-HARDWARE, which VMBus shares), and the guest crash
;;;; MSRs the kernel's fatal-exception path also writes (kernel.lisp :HV-CRASH-REPORT).
;;;;
;;;; The feature bits are the ones Linux and system.lisp use: CPUID #x40000003 EAX bit 5 hypercall
;;;; MSRs, EAX bit 9 reference TSC page, EDX bit 10 guest crash MSRs.

(in-package "DJOS-SYSTEM")

(defconstant +cpuid-feature-info+ #x00000001 "CPUID leaf with the hypervisor-present bit (ECX bit 31).")
(defconstant +cpuid-hv-vendor-base+ #x40000000 "CPUID leaf of the hypervisor vendor signature.")
(defconstant +cpuid-hv-interface+ #x40000001 "CPUID leaf of the hypervisor interface signature.")
(defconstant +cpuid-hv-system-identity+ #x40000002 "CPUID leaf of the hypervisor's system identity.")
(defconstant +cpuid-hv-features+ #x40000003 "CPUID leaf of the Hyper-V partition features.")

(defconstant +hv-x64-msr-guest-os-id+ #x40000000 "HV_X64_MSR_GUEST_OS_ID.")
(defconstant +hv-x64-msr-hypercall+ #x40000001 "HV_X64_MSR_HYPERCALL.")
(defconstant +hv-x64-msr-reference-tsc+ #x40000021 "HV_X64_MSR_REFERENCE_TSC.")
(defconstant +hv-x64-msr-crash-p0+ #x40000100 "HV_X64_MSR_CRASH_P0.")
(defconstant +hv-x64-msr-crash-p1+ #x40000101 "HV_X64_MSR_CRASH_P1.")
(defconstant +hv-x64-msr-crash-p2+ #x40000102 "HV_X64_MSR_CRASH_P2.")
(defconstant +hv-x64-msr-crash-p3+ #x40000103 "HV_X64_MSR_CRASH_P3.")
(defconstant +hv-x64-msr-crash-p4+ #x40000104 "HV_X64_MSR_CRASH_P4.")
(defconstant +hv-x64-msr-crash-ctl+ #x40000105 "HV_X64_MSR_CRASH_CTL.")

(defvar *hypervisor-type* :bare-metal
  "The detected hypervisor: :BARE-METAL, :HYPER-V, :KVM or :UNKNOWN (DETECT-HYPERVISOR).")

(defvar *hypervisor-signature* nil
  "The 12-character vendor signature of CPUID leaf #x40000000, or NIL when no hypervisor is present.")

(defun cpuid-signature (leaf)
  "The 12 characters CPUID LEAF returns in EBX, ECX and EDX, low byte first."
  (let ((s (make-string 12)) (i 0))
    (dolist (register '(1 2 3))
      (let ((word (%cpuid leaf 0 register)))
        (dotimes (k 4)
          (setf (char s i) (code-char (logand (ash word (* -8 k)) 255)))
          (setq i (1+ i)))))
    s))

(defun detect-hypervisor ()
  "Sets and returns *HYPERVISOR-TYPE* from CPUID: bare metal when leaf 1's ECX bit 31 is clear, else
by the vendor signature of leaf #x40000000 (\"Microsoft Hv\" is :HYPER-V, \"KVMKVMKVM\" :KVM)."
  (cond ((not (logbitp 31 (%cpuid +cpuid-feature-info+ 0 2)))
         (setq *hypervisor-signature* nil
               *hypervisor-type* :bare-metal))
        (t (let ((signature (cpuid-signature +cpuid-hv-vendor-base+)))
             (setq *hypervisor-signature* signature
                   *hypervisor-type*
                   (cond ((string= signature "Microsoft Hv") :hyper-v)
                         ((string= signature (concatenate 'string "KVMKVMKVM" (string (code-char 0))
                                                          (string (code-char 0)) (string (code-char 0))))
                          :kvm)
                         (t :unknown))))))
  *hypervisor-type*)

(defun hyperv-interface? ()
  "True when the hypervisor's interface signature (CPUID #x40000001) is \"Hv#1\", the TLFS."
  (and (eq *hypervisor-type* :hyper-v)
       (= (%cpuid +cpuid-hv-interface+ 0 0) #x31237648)))

(defun hyperv-features ()
  "The enlightenments CPUID #x40000003 offers, as a list of :HYPERCALL, :REFERENCE-TSC and :CRASH."
  (when (hyperv-interface?)
    (let ((eax (%cpuid +cpuid-hv-features+ 0 0)) (edx (%cpuid +cpuid-hv-features+ 0 3)))
      (append (when (logbitp 5 eax) '(:hypercall))
              (when (logbitp 9 eax) '(:reference-tsc))
              (when (logbitp 10 edx) '(:crash))))))

(defun hv-wrmsr (msr value)
  "Write the 64-bit VALUE to the model-specific register MSR."
  (%wrmsr msr (logand (ash value -32) #xFFFFFFFF) (logand value #xFFFFFFFF)))

(defun hv-do-hypercall (call-code input-gpa output-gpa)
  "Issue a hypercall through the hypercall page: CALL-CODE is the control word, INPUT-GPA and
OUTPUT-GPA the input and output pages' addresses.  Returns the status (0 = HV_STATUS_SUCCESS).  The
page must be set up (INITIALIZE-HYPERV-ENLIGHTENMENTS)."
  (when (zerop *hv-hypercall*) (error "The hypercall page is not set up."))
  (%hypercall *hv-hypercall* call-code input-gpa output-gpa))

(defun initialize-hyperv-enlightenments ()
  "Under Hyper-V, registers the guest OS ID, enables the hypercall page and sets up the SynIC (all in
system.lisp's HV-HARDWARE, which VMBUS-START then finds done); true when the hypercall page is
enabled.  Elsewhere, or when the interface is not the TLFS's, NIL."
  (and (hyperv-interface?)
       (member :hypercall (hyperv-features))
       (hv-hardware-ready?)))

(defun hyperv-report-crash (error-code &key (param1 0) (param2 0) (param3 0) (param4 0))
  "Under Hyper-V with the guest crash MSRs, writes the five crash parameters and asserts the crash
notification (CRASH_CTL bit 63), for the host to log; true when it did."
  (when (and (eq *hypervisor-type* :hyper-v) (member :crash (hyperv-features)))
    (hv-wrmsr +hv-x64-msr-crash-p0+ error-code)
    (hv-wrmsr +hv-x64-msr-crash-p1+ param1)
    (hv-wrmsr +hv-x64-msr-crash-p2+ param2)
    (hv-wrmsr +hv-x64-msr-crash-p3+ param3)
    (hv-wrmsr +hv-x64-msr-crash-p4+ param4)
    (%wrmsr +hv-x64-msr-crash-ctl+ #x80000000 0)
    t))

(defun hypervisor-start ()
  "Detects the hypervisor, says what it found and, under Hyper-V, sets up the enlightenments.  The
listener calls it first.  Never signals."
  (handler-case
      (progn
        (detect-hypervisor)
        (if *hypervisor-signature*
            (format t "~&[DJOS-HAL] Hypervisor detected: ~S (Signature: ~S)~%"
                    *hypervisor-type* *hypervisor-signature*)
            (format t "~&[DJOS-HAL] Hypervisor detected: ~S~%" *hypervisor-type*))
        (when (eq *hypervisor-type* :hyper-v)
          (cond ((initialize-hyperv-enlightenments)
                 (format t "~&[DJOS-HAL] Hyper-V Guest OS ID registered.~%")
                 (format t "~&[DJOS-HAL] Hypercall page established at PA 0x~X / VA 0x~X (features ~S)~%"
                         *hv-hypercall* *hv-hypercall* (hyperv-features)))
                (t (format t "~&[DJOS-HAL] Hyper-V enlightenments unavailable~%")))))
    (error (e) (format t "~&[DJOS-HAL] hypervisor setup: ~A~%" e))))
