;;; -*- mode: lisp; -*-

(defpackage "DJOS-SYSRAW-TEST"
  (:use "COMMON-LISP" "FIVEAM" "DJOS-SYSRAW")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))

(in-package "DJOS-SYSRAW-TEST")

(def-suite sysraw :description "SYS-RAW intrinsic golden bytes (STRATEGY.md M0)")
(in-suite sysraw)

;;; Expected bytes come from the Intel SDM, not from LAP itself.
(defparameter *golden*
  '((:cli #xFA) (:sti #xFB) (:hlt #xF4) (:pause #xF3 #x90)
    (:rdtsc #x0F #x31) (:rdtscp #x0F #x01 #xF9) (:cpuid #x0F #xA2)
    (:rdmsr #x0F #x32) (:wrmsr #x0F #x30)
    (:read-cr0 #x0F #x20 #xC0) (:read-cr2 #x0F #x20 #xD0)
    (:read-cr3 #x0F #x20 #xD8) (:read-cr4 #x0F #x20 #xE0)
    (:write-cr3 #x0F #x22 #xD8)
    (:xgetbv #x0F #x01 #xD0) (:xsetbv #x0F #x01 #xD1)
    (:lgdt #x0F #x01 #x10) (:lidt #x0F #x01 #x18) (:ltr #x0F #x00 #xD8)
    (:invlpg #x0F #x01 #x38) (:wbinvd! #x0F #x09) (:iretq #x48 #xCF)
    (:sap-ref-8 #x0F #xB6 #x00) (:sap-ref-64 #x48 #x8B #x00)
    (:set-sap-ref-64 #x48 #x89 #x18)
    (:copy-words #xF3 #x48 #xA5) (:fill-words #xF3 #x48 #xAB)
    (:inb #xEC) (:inl #xED) (:outb #xEE) (:outl #xEF)
    (:cmpxchg #xF0 #x48 #x0F #xB1 #x18) (:xchg #x48 #x87 #x18)
    (:xadd #xF0 #x48 #x0F #xC1 #x18)
    (:mfence #x0F #xAE #xF0) (:lfence #x0F #xAE #xE8) (:sfence #x0F #xAE #xF8)
    (:popcnt #xF3 #x48 #x0F #xB8 #xC3) (:lzcnt #xF3 #x48 #x0F #xBD #xC3)
    (:tzcnt #xF3 #x48 #x0F #xBC #xC3)
    (:bsr #x48 #x0F #xBD #xC3) (:bsf #x48 #x0F #xBC #xC3)
    (:bswap #x48 #x0F #xC8)
    (:thread-ref #x49 #x8B #x85 #xD8 #x00 #x00 #x00)
    (:cpu-ref #x65 #x48 #x8B #x04 #x25 #x08 #x00 #x00 #x00)
    ;; shr rax,9 ; mov byte [r12+rax],0 (GC.md 4.3)
    (:card-mark #x48 #xC1 #xE8 #x09 #x41 #xC6 #x04 #x04 #x00))
  "(intrinsic . octets) each: the machine code every template must assemble to.")

(test every-template-has-golden-bytes
  (is (equal (sort (copy-list (intrinsic-names)) #'string<)
             (sort (mapcar #'first *golden*) #'string<))))

(test golden-bytes
  (dolist (entry *golden*)
    (is (equal (rest entry) (intrinsic-bytes (first entry)))
        "~S: expected ~{~2,'0X~^ ~}, got ~{~2,'0X~^ ~}" (first entry)
        (rest entry) (intrinsic-bytes (first entry)))))
