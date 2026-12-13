;;; -*- mode: lisp; -*-
;;; LAP generators shared by the host and self-host kernel builds.

(defpackage "DJOS-KERNEL-SYS"
  (:use "COMMON-LISP")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-CONSTANTS" "+WORD-BYTES+" "*FRAME-FIELDS*"
                "+PML4-SHIFT+" "+PDPT-SHIFT+" "+LARGE-PAGE-SHIFT+" "+PT-INDEX-MASK+")
  (:export "MAP-PAGE-TABLE-LEVELS" "ENSURE-PAGE-DIRECTORY-ENTRY"
           "SAVE-FRAME-REGISTERS" "RESTORE-FRAME-REGISTERS"))

(in-package "DJOS-KERNEL-SYS")

(defun map-page-table-levels (function address)
  "Emit the walk from PML4 through the large-page directory for ADDRESS.
At build time FUNCTION takes a shift and returns LAP to follow the calculation
of the entry's byte offset in RDX. ADDRESS must survive each level."
  (apply #'append
         (mapcar (lambda (shift)
                   `((mov :rdx ,address)
                     (shr :rdx ,shift)
                     (and :edx ,+pt-index-mask+)
                     (shl :rdx 3)
                     ,@(funcall function shift)))
                 (list +pml4-shift+ +pdpt-shift+ +large-page-shift+))))

(defun ensure-page-directory-entry (address)
  "Emit a walk from R8 to ADDRESS's PDE in RSI, creating missing tables
through :TABLE-ENTRY-NEXT. ADDRESS is RAX or RCX; RDX is scratch."
  (map-page-table-levels
   (lambda (shift)
     `(,(if (= shift +pml4-shift+) '(lea :rsi (@ (+ :r8 :rdx))) '(add :rsi :rdx))
       ,@(unless (= shift +large-page-shift+) '((call :table-entry-next)))))
   address))

(defun frame-push-order ()
  "The register prefix of the shared entry frame, in descending stack offset order."
  (let next ((fields *frame-fields*) (offset 0) (order nil))
    (destructuring-bind (field position . rest) fields
      (assert (= position offset))
      (if (eq field :vector)
          order
          (next rest (+ offset +word-bytes+) (cons field order))))))

(defun save-frame-registers (&optional (order (frame-push-order)))
  "Emit pushes in ORDER. :RSP-SLOT reserves a zero word, not the live RSP."
  (mapcar (lambda (field) `(push ,(if (eq field :rsp-slot) 0 field))) order))

(defun restore-frame-registers (&optional (order (frame-push-order)))
  "Undo SAVE-FRAME-REGISTERS given the same push ORDER. Leave the vector and CPU frame alone."
  (mapcar (lambda (field)
            (if (eq field :rsp-slot) `(add :rsp ,+word-bytes+) `(pop ,field)))
          (reverse order)))
