;;; -*- mode: lisp; -*-
;;;; Backends for QEMU's own signatures (hypervisor.lisp): KVM ("KVMKVMKVM") and TCG ("TCGTCGTCGTCG").
;;;; Neither has enlightenments the runtime uses, so each offers no features and sets nothing up; the
;;;; point is that detection names them and every hypervisor operation answers NIL instead of failing.
;;;; QEMU with Hyper-V enlightenments (-cpu ...,hv-*) presents "Microsoft Hv" and is hyperv.lisp's.

(in-package "DJOS-SYSTEM")

(defun no-hypervisor-features () nil)
(defun no-hypervisor-initialize () nil)
(defun no-hypervisor-crash-report (code p1 p2 p3 p4) (list code p1 p2 p3 p4) nil)

(register-hypervisor-backend :kvm "KVMKVMKVM" 'no-hypervisor-features
                             'no-hypervisor-initialize 'no-hypervisor-crash-report)
(register-hypervisor-backend :qemu-tcg "TCGTCGTCGTCG" 'no-hypervisor-features
                             'no-hypervisor-initialize 'no-hypervisor-crash-report)
