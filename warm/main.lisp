;;; Warm member 0 (COLD.md 6.5): FASL-WRITER.LISP turns its top-level forms into .linit actions, which
;;; COLD-FASLOAD runs in order once the member is linked against the cold members: DEFUN is
;;; DEFINE-FUNCTION, a DEFPARAMETER of a fixnum SET-SYMBOL-VALUE, DEFINE-ADDRESS an ADDR64 relocation
;;; and SET-SYMBOL-ADDRESS, and every other form a CALL-THUNK.  The serial transport links only the
;;; DEFUNs and calls the first one, WARM-MAIN.

(defun warm-main (n) (+ (cold-main n) (sum-to n)))

(defun warm-report (label value)
  (progn (write-string "DJOS: ") (write-string label) (write-fixnum value) (terpri) value))

(defun warm-value (name) (symbol-value (intern name (find-package "COMMON-LISP-USER"))))

(defparameter *warm-base* 40)

(define-address *cold-square* "SQUARE")

(write-line "DJOS: warm init")

(warm-report "warm defparameter " (warm-value "*WARM-BASE*"))

(warm-report "warm (square 7) through its address " (funcall (entry-closure (warm-value "*COLD-SQUARE*") 1) 7))

(warm-report "warm code returned "
             (funcall (symbol-function (intern "WARM-MAIN" (find-package "COMMON-LISP-USER"))) 5))
