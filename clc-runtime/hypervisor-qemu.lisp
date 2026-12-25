;;; -*- mode: lisp; -*-
;;;; Backends for QEMU's own signatures (hypervisor.lisp): KVM ("KVMKVMKVM") and TCG ("TCGTCGTCGTCG").
;;;; Neither has enlightenments the runtime uses, so each offers no features and sets nothing up.
;;;; TCG supports the serial checkpoint request, KVM uses the storage fallback.
;;;; QEMU with Hyper-V enlightenments (-cpu ...,hv-*) presents "Microsoft Hv" and is hyperv.lisp's.

(in-package "DJOS-SYSTEM")

(defun no-hypervisor-features ()
  "The features of a machine without a hypervisor's interface: none."
  nil)

(defun no-hypervisor-initialize ()
  "Nothing to set up without a hypervisor's interface."
  nil)

(defun no-hypervisor-crash-report (code p1 p2 p3 p4)
  "Nobody to report a crash with CODE and P1 to P4 to; NIL."
  (list code p1 p2 p3 p4) nil)

(register-hypervisor-backend :kvm "KVMKVMKVM" 'no-hypervisor-features
                             'no-hypervisor-initialize 'no-hypervisor-crash-report)
(register-hypervisor-backend :qemu-tcg "TCGTCGTCGTCG" 'no-hypervisor-features
                             'no-hypervisor-initialize 'no-hypervisor-crash-report 'request-serial-checkpoint)
