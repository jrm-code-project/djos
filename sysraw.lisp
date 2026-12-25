;;; -*- mode: lisp; -*-
;;; Inline machine-code templates for the SYS-RAW intrinsics (SYS-RAW.md 6),
;;; written as LAP forms (LAP.md 4). Operands are fixed here (rax/rbx/...) so each
;;; template can be assembled and compared against known-good bytes (STRATEGY.md M0).
;;; The compiler's VOPs substitute the real registers; the opcode is what matters.

(defpackage "DJOS-SYSRAW"
  (:use "COMMON-LISP")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT")
  (:export "*INTRINSIC-TEMPLATES*" "INTRINSIC-TEMPLATE" "INTRINSIC-BYTES"
           "INTRINSIC-NAMES"))

(in-package "DJOS-SYSRAW")

(defparameter *intrinsic-templates*
  '(;; 6.1 CPU control and status
    (:cli          (cli))
    (:sti          (sti))
    (:hlt          (hlt))
    (:pause        (pause))
    (:rdtsc        (rdtsc))
    (:rdtscp       (rdtscp))
    (:cpuid        (cpuid))
    (:rdmsr        (rdmsr))
    (:wrmsr        (wrmsr))
    (:read-cr0     (mov :rax :cr0))
    (:read-cr2     (mov :rax :cr2))
    (:read-cr3     (mov :rax :cr3))
    (:read-cr4     (mov :rax :cr4))
    (:write-cr3    (mov :cr3 :rax))
    (:xgetbv       (xgetbv))
    (:xsetbv       (xsetbv))
    (:lgdt         (lgdt (@ :rax)))
    (:lidt         (lidt (@ :rax)))
    (:ltr          (ltr :ax))
    (:invlpg       (invlpg (@ :rax)))
    (:wbinvd!      (wbinvd))
    (:iretq        (iretq))
    ;; 6.2 memory access
    (:sap-ref-8    (movzx :eax :byte (@ :rax)))
    (:sap-ref-64   (mov :rax (@ :rax)))
    (:set-sap-ref-64 (mov (@ :rax) :rbx))
    (:copy-words   (rep (movs :qword)))
    (:fill-words   (rep (stos :qword)))
    ;; 6.5 I/O ports
    (:inb          (in :al :dx))
    (:inl          (in :eax :dx))
    (:outb         (out :dx :al))
    (:outl         (out :dx :eax))
    ;; 6.6 atomics and ordering
    (:cmpxchg      (lock (cmpxchg (@ :rax) :rbx)))
    (:xchg         (xchg (@ :rax) :rbx))
    (:xadd         (lock (xadd (@ :rax) :rbx)))
    (:mfence       (mfence))
    (:lfence       (lfence))
    (:sfence       (sfence))
    ;; 6.7 bits and arithmetic
    (:popcnt       (popcnt :rax :rbx))
    (:lzcnt        (lzcnt :rax :rbx))
    (:tzcnt        (tzcnt :rax :rbx))
    (:bsr          (bsr :rax :rbx))
    (:bsf          (bsf :rax :rbx))
    (:bswap        (bswap :rax))
    ;; 6.8 thread and per-CPU access (R13 = thread base, GS = per-CPU block)
    (:thread-ref   (mov :rax (@ (+ :r13 #xD8))))
    (:cpu-ref      (mov :rax (@ :gs (+ 0 8))))
    ;; GC.md 4.3: card-marking barrier on the address in RAX, R12 = biased table
    (:card-mark    (shr :rax #.djos-constants:+card-shift+)
                   (mov :byte (@ (+ :r12 :rax)) #.djos-constants:+card-dirty+)))
  "(name . LAP instructions) each: the code of the SYS-RAW intrinsics.")

(defun intrinsic-names ()
  "The names of the intrinsics that have a template."
  (mapcar #'first *intrinsic-templates*))

(defun intrinsic-template (name)
  "The LAP instructions of the intrinsic NAME; an error when it has none."
  (or (rest (assoc name *intrinsic-templates* :test #'string=))
      (error "No template for intrinsic ~S" name)))

(defun intrinsic-bytes (name)
  "Assemble the template for NAME with the LAP assembler; return a list of bytes."
  (coerce (funcall (find-symbol "ASSEMBLE" "LAP") (intrinsic-template name)) 'list))
