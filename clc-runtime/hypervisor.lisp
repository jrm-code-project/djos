;;; -*- mode: lisp; -*-
;;;; The hypervisor abstraction: which hypervisor the machine runs under (CPUID leaf 1's
;;;; hypervisor-present bit and the vendor signature of leaf #x40000000) and one interface over what
;;;; each offers, so the rest of the runtime does not care whether it runs on bare metal, QEMU (TCG or
;;;; KVM) or Hyper-V.  A vendor file (hyperv.lisp, hypervisor-qemu.lisp) registers a HYPERVISOR-BACKEND
;;;; for its signature; the interface below dispatches to the one detected:
;;;;
;;;;   (detect-hypervisor)              sets and returns *HYPERVISOR-TYPE*
;;;;   (hypervisor-features)            the enlightenments on offer (:HYPERCALL :REFERENCE-TSC :CRASH ...)
;;;;   (hypervisor-initialize)          sets up the enlightenments; true when it did
;;;;   (hypervisor-report-crash code ...) tells the host about a crash; true when it did
;;;;   (hypervisor-start)               detect, log and initialize (the listener calls it)
;;;;   (hypervisor-request-checkpoint)  emit a request to a host snapshot controller
;;;;
;;;; A backend's functions are symbols, so a vendor file may be loaded after this one.  Everything
;;;; here is safe on bare metal and under an unknown hypervisor: the operations answer NIL.

(in-package "DJOS-SYSTEM")

(defconstant +cpuid-feature-info+ #x00000001 "CPUID leaf with the hypervisor-present bit (ECX bit 31).")
(defconstant +cpuid-hv-vendor-base+ #x40000000 "CPUID leaf of the hypervisor vendor signature.")

(defvar *hypervisor-type* :bare-metal
  "The detected hypervisor: :BARE-METAL, a registered backend's type (:HYPER-V, :KVM, :QEMU-TCG) or
:UNKNOWN (DETECT-HYPERVISOR).")

(defvar *hypervisor-signature* nil
  "The 12-character vendor signature of CPUID leaf #x40000000, or NIL when no hypervisor is present.")

(defstruct (hypervisor-backend (:conc-name hypervisor-backend/) (:predicate hypervisor-backend?)
                               (:constructor make-hypervisor-backend (type signature features initialize report-crash checkpoint)))
  (type nil :read-only t)          ; the keyword *HYPERVISOR-TYPE* takes
  (signature nil :read-only t)     ; the leading characters of the CPUID signature that select it
  (features nil :read-only t)      ; symbol of a function of no arguments: the list of offered features
  (initialize nil :read-only t)    ; symbol of a function of no arguments: set up, true on success
  (report-crash nil :read-only t)  ; symbol of a function (code p1 p2 p3 p4): true when it reported
  (checkpoint nil :read-only t))

(defvar *hypervisor-backends* nil
  "The registered HYPERVISOR-BACKENDs, newest first (REGISTER-HYPERVISOR-BACKEND).")

(defun register-hypervisor-backend (type signature features initialize report-crash &optional checkpoint)
  "Registers the backend for TYPE, selected by a vendor SIGNATURE prefix, replacing an earlier one."
  (setq *hypervisor-backends*
        (cons (make-hypervisor-backend type signature features initialize report-crash checkpoint)
              (remove type *hypervisor-backends* :key #'hypervisor-backend/type)))
  type)

(defun cpuid-signature (leaf)
  "The 12 characters CPUID LEAF returns in EBX, ECX and EDX, low byte first."
  (let ((s (make-string 12)) (i 0))
    (dolist (register '(1 2 3))
      (let ((word (%cpuid leaf 0 register)))
        (dotimes (k 4)
          (setf (char s i) (code-char (logand (ash word (* -8 k)) 255)))
          (setq i (1+ i)))))
    s))

(defun hypervisor-signature-backend (signature)
  "The registered backend whose signature prefix SIGNATURE starts with, or NIL."
  (dolist (backend *hypervisor-backends* nil)
    (let ((prefix (hypervisor-backend/signature backend)))
      (when (and (<= (length prefix) (length signature))
                 (string= signature prefix :end1 (length prefix)))
        (return backend)))))

(defun detect-hypervisor ()
  "Sets and returns *HYPERVISOR-TYPE* from CPUID: :BARE-METAL when leaf 1's ECX bit 31 is clear, else
the type of the backend registered for the vendor signature of leaf #x40000000, or :UNKNOWN."
  (cond ((not (logbitp 31 (%cpuid +cpuid-feature-info+ 0 2)))
         (setq *hypervisor-signature* nil
               *hypervisor-type* :bare-metal))
        (t (let* ((signature (cpuid-signature +cpuid-hv-vendor-base+))
                  (backend (hypervisor-signature-backend signature)))
             (setq *hypervisor-signature* signature
                   *hypervisor-type* (if backend (hypervisor-backend/type backend) :unknown)))))
  *hypervisor-type*)

(defun current-hypervisor-backend ()
  "The backend of the detected hypervisor, or NIL (bare metal, unknown, or not detected yet)."
  (dolist (backend *hypervisor-backends* nil)
    (when (eq (hypervisor-backend/type backend) *hypervisor-type*)
      (return backend))))

(defun hypervisor-features ()
  "The enlightenments the detected hypervisor offers, a list of keywords (NIL when none)."
  (let ((backend (current-hypervisor-backend)))
    (and backend (funcall (hypervisor-backend/features backend)))))

(defun hypervisor-initialize ()
  "Sets up the detected hypervisor's enlightenments; true when it did, NIL when there is nothing to
set up or it is unavailable."
  (let ((backend (current-hypervisor-backend)))
    (and backend (funcall (hypervisor-backend/initialize backend)))))

(defun hypervisor-report-crash (error-code &key (param1 0) (param2 0) (param3 0) (param4 0))
  "Tells the host about a crash through the detected hypervisor's channel; true when it did.  The
kernel's fatal-exception path does the same from LAP (kernel.lisp :HV-CRASH-REPORT)."
  (let ((backend (current-hypervisor-backend)))
    (and backend
         (funcall (hypervisor-backend/report-crash backend) error-code param1 param2 param3 param4))))

(defun request-serial-checkpoint ()
  "Emit one console record for a host controller. This is not a completion acknowledgment."
  (bootstrap-write-string "[DJOS-HAL] SNAPSHOT-REQUEST")
  (bootstrap-write-char #\Newline)
  t)

(defun hypervisor-request-checkpoint ()
  "Ask the detected backend for a snapshot, returning NIL if it has no request channel."
  (let* ((backend (current-hypervisor-backend))
         (request (and backend (hypervisor-backend/checkpoint backend))))
    (and request (funcall request))))

(defun hypervisor-start ()
  "Detects the hypervisor, says what it found and sets up its enlightenments.  The listener calls it
first.  Never signals."
  (handler-case
      (progn
        (detect-hypervisor)
        (if *hypervisor-signature*
            (format t "~&[DJOS-HAL] Hypervisor detected: ~S (Signature: ~S)~%"
                    *hypervisor-type* *hypervisor-signature*)
            (format t "~&[DJOS-HAL] Hypervisor detected: ~S~%" *hypervisor-type*))
        (hypervisor-initialize))
    (error (e) (format t "~&[DJOS-HAL] hypervisor setup: ~A~%" e))))
