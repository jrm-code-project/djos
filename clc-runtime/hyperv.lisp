;;; -*- mode: lisp; -*-
;;;; The Hyper-V backend of the hypervisor abstraction (hypervisor.lisp), after the TLFS: the interface
;;;; and feature check, the guest OS ID and hypercall page (set up by system.lisp's HV-HARDWARE, which
;;;; VMBus shares), hypercalls, and the guest crash MSRs the kernel's fatal-exception path also writes
;;;; (kernel.lisp :HV-CRASH-REPORT).  It serves real Hyper-V and QEMU with Hyper-V enlightenments
;;;; (-cpu ...,hv-*) alike: both present "Microsoft Hv".
;;;;
;;;; The feature bits are the ones Linux and system.lisp use: CPUID #x40000003 EAX bit 5 hypercall
;;;; MSRs, EAX bit 9 reference TSC page, EDX bit 10 guest crash MSRs.

(in-package "DJOS-SYSTEM")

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
  "Registers the guest OS ID, enables the hypercall page and sets up the SynIC (all in system.lisp's
HV-HARDWARE, which VMBUS-START then finds done); true when the hypercall page is enabled.  When the
interface is not the TLFS's, NIL."
  (and (hyperv-interface?)
       (member :hypercall (hyperv-features))
       (hv-hardware-ready?)))

(defun hyperv-start ()
  "The Hyper-V backend's initialize: INITIALIZE-HYPERV-ENLIGHTENMENTS, saying what happened."
  (cond ((initialize-hyperv-enlightenments)
         (format t "~&[DJOS-HAL] Hyper-V Guest OS ID registered.~%")
         (format t "~&[DJOS-HAL] Hypercall page established at PA 0x~X / VA 0x~X (features ~S)~%"
                 *hv-hypercall* *hv-hypercall* (hyperv-features))
         t)
        (t (format t "~&[DJOS-HAL] Hyper-V enlightenments unavailable~%")
           nil)))

(defun hyperv-report-crash (error-code param1 param2 param3 param4)
  "With the guest crash MSRs, writes the five crash parameters and asserts the crash notification
(CRASH_CTL bit 63), for the host to log; true when it did."
  (when (member :crash (hyperv-features))
    (hv-wrmsr +hv-x64-msr-crash-p0+ error-code)
    (hv-wrmsr +hv-x64-msr-crash-p1+ param1)
    (hv-wrmsr +hv-x64-msr-crash-p2+ param2)
    (hv-wrmsr +hv-x64-msr-crash-p3+ param3)
    (hv-wrmsr +hv-x64-msr-crash-p4+ param4)
    (%wrmsr +hv-x64-msr-crash-ctl+ #x80000000 0)
    t))

(register-hypervisor-backend :hyper-v "Microsoft Hv" 'hyperv-features 'hyperv-start 'hyperv-report-crash
                             'request-serial-checkpoint)
