;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; Self-hosting CLC (DECISIONS.md D42): the target compiles the compiler's own source.
;;;
;;; The compiler source the target sees is /src/compiler.lisp, the concatenation of CLC's portable
;;; files (*COMPILER-SOURCE-FILES*).  The host compiles it with CLC, reading it as the target does
;;; (the target's features, so #+sbcl code is left out), into the stage-0 compiler, a native FASL.
;;; Both go into an initrd on the boot volume, with a script the runtime runs when it boots:
;;; LOAD-WARM-MODULES installs the files and fasloads stage 0, which makes COMPILE-FILE native; the
;;; target compiles /src/compiler.lisp (stage 1), loads it in place of stage 0, compiles it again
;;; (stage 2) and compares the two FASLs byte for byte.

;;; Read LAP as the target does, without the host LAP package's SERIES
;;; shadows. Share the symbols referenced by CLC's LAP definitions and writer.
(defpackage "DJOS-LAP"
  (:documentation "Host namespace for reading the target LAP sources without the host
assembler's SERIES shadows. Share CLC's LAP entry points with the host package.")
  (:use "COMMON-LISP")
  (:shadow "DISASSEMBLE")
  (:import-from "LAP" "ASSEMBLE" "DEFLAPCONSTANT" "DEFLAPMACRO"
                "MAP-INSTRUCTIONS" "LABEL-FOR" "@" "MOV" "CMP" "LEA") ; clc-disassemble.lisp's
  (:export "ASSEMBLE" "ASSEMBLY-ERROR" "DEFLAPCONSTANT" "DEFLAPMACRO" "DISASSEMBLE" "MAP-INSTRUCTIONS"))

(in-package "DJOS-CLC-TEST")

(defparameter *compiler-source-files*
  '("constants.lisp" "clc.lisp" "clc-ir.lisp" "clc-convert.lisp" "clc-analyze.lisp" "clc-optimize.lisp" "clc-versions.lisp" "clc-lift.lisp" "clc-extent.lisp" "clc-types.lisp" "clc-codegen.lisp" "clc-registers.lisp" "clc-codegen-nodes.lisp" "clc-prims.lisp" "clc-floats.lisp" "clc-float-runs.lisp" "clc-prims-data.lisp" "clc-prims-system.lisp"
    "lap.lisp" "lap-assembler-core.lisp" "lap-target.lisp" "lap-assembler.lisp"
    "lap-disassembler.lisp" "lap-disassembler-system.lisp" "lap-disassembler-legacy.lisp"
    "lap-disassembler-evex.lisp" "lap-disassembler-extra.lisp"
    "clc-asm.lisp" "clc-unit.lisp" "clc-build.lisp" "clc-target.lisp" "clc-disassemble.lisp")
  "Source names in bootstrap order for /src/compiler.lisp.  The host supplies
constants, LAP's assembler and its disassembler alongside the CLC phases, build code and target adapters.")

(defparameter *target-features* '(:common-lisp :ansi-cl :djos :sb-thread :x86-64 :64-bit :ieee-floating-point :little-endian)
  "Target feature keywords used when reading compiler and library sources
on the host.  Match the runtime reader so stage 0 selects the same conditional
forms as native COMPILE-FILE, not SBCL's host-specific branches.")

(defun lap-template-data ()
  "Freeze LAP's disassembler-derived tables, preserving candidate order.
Sort the groups so hash iteration order cannot change the compiler source."
  (lap::ensure-templates!)
  (with-standard-io-syntax
    (let ((*package* (find-package "LAP")) (*print-pretty* nil) (groups nil))
      (maphash
       (lambda (key candidates)
         (push (prin1-to-string
                (cons key
                      (mapcar (lambda (x)
                                (list (lap::template-kind x) (lap::template-lead x) (lap::template-map x)
                                      (lap::template-opcode x) (lap::template-w x) (lap::template-l x)
                                      (lap::template-mode x) (lap::template-reg-field x) (lap::template-rm-field x)
                                      (lap::template-roles x) (lap::template-vvvv? x) (lap::template-vsib x)
                                      (lap::template-disp8 x)))
                              candidates)))
               groups))
       lap::*templates*)
      (with-output-to-string (out)
        (dolist (group (sort groups #'string<)) (write-line group out))))))

(defun compiler-source-text ()
  "Return the combined source used for both stage 0 and native recompilation.
Concatenate *COMPILER-SOURCE-FILES* without carriage returns, inserting the
target LAP package and frozen instruction templates before their first use."
  (with-output-to-string (out)
    (format out ";;; -*- mode: lisp; -*-~%;;; /src/compiler.lisp: CLC, the DJOS Common Lisp compiler (~{~A~^, ~}).~%"
            *compiler-source-files*)
    (dolist (file *compiler-source-files*)
      (format out "~%;;; ---- ~A~%~%" file)
      (when (string= file "lap.lisp")
        (write-line "(defpackage \"LAP\" (:use \"COMMON-LISP\") (:shadow \"DISASSEMBLE\")
  (:export \"ASSEMBLE\" \"ASSEMBLY-ERROR\" \"DEFLAPCONSTANT\" \"DEFLAPMACRO\" \"DISASSEMBLE\" \"MAP-INSTRUCTIONS\"))" out))
      (when (string= file "lap-target.lisp")
        (format out "(defparameter *template-data* ~S)~%" (lap-template-data)))
      (let ((path (cond ((and (eql 0 (search "lap" file)) (string/= file "lap-target.lisp"))
                         (asdf:system-relative-pathname "lap" file))
                        ((string= file "constants.lisp")
                         (asdf:system-relative-pathname "djos-constants" file))
                        (t (asdf:system-relative-pathname "djos-clc" (format nil "clc/~A" file))))))
        (write-string (remove #\Return (uiop:read-file-string path)) out)))))

(defun read-target-source (text)
  "The forms of TEXT read as the target reads a file it compiles: its features, starting in
COMMON-LISP-USER (DJOS-CL-USER on the host), IN-PACKAGE forms changing the package."
  (let ((*package* (find-package "DJOS-CL-USER"))
        (*readtable* *target-readtable*)
        (*features* *target-features*)
        (*read-default-float-format* 'single-float)
        (forms '()))
    (with-input-from-string (in text)
      (do ((form (read in nil in) (read in nil in)))
          ((eq form in))
        (when (and (consp form) (eq (car form) 'in-package))
          (setf *package* (find-package (djos-clc::host-package-name (second form)))))
        (push form forms)))
    (nreverse forms)))

(defun host-compiler-unit ()
  "Return the stage-0 compiler as COFF bytes compiled on the host.  Callers
must first compile the runtime to install its macros.  Start gensym numbering
at zero, alias DJOS-LAP to LAP and emit macro definitions for target loading."
  (let ((*gensym-counter* 0)
        (djos-clc:*host-to-target-packages* (acons "DJOS-LAP" "LAP" djos-clc:*host-to-target-packages*)))
    ;; as the target's COMPILE-FILE does: a DEFMACRO also installs the macro at load time
    (djos-clc::unit-object-bytes (cons '(djos-system::compile-mode :normal :dump-macros t)
                                       (read-target-source (compiler-source-text)))
                                 :name "COMPILER")))

(defvar *compiler-fasl* nil
  "COMPILER-FASL's result, made once per process; clear it to force a rebuild.")

(defun compiler-fasl ()
  "The stage-0 compiler as a FASL bundle, /warm/compiler.fasl."
  (unless *compiler-fasl*
    (split-runtime)                     ; the runtime's macros first: the compiler's unit uses them
    (setf *compiler-fasl* (fasl-bundle (list (host-compiler-unit)))))
  *compiler-fasl*)

(defun compiler-files (script)
  "The initrd files of a boot that runs SCRIPT, text, as /src/script.lisp with the compiler: its source and COMPILER-FASL."
  (list (cons "/src/script.lisp" script)
        (cons "/src/compiler.lisp" (compiler-source-text))
        (cons "/warm/compiler.fasl" (compiler-fasl))))

(defun run-initrd-script-form (name)
  "The runtime's last form: reads and evaluates the initrd file NAME, form by form, on the target."
  `(progn (in-package "DJOS-CL-USER")
          (djos-system::run-initrd-script ,name)))

(defparameter *selfhost-dma-pool-bytes* djos-kernel::+dma-pool-bytes+
  "The DMA pool of the kernel SELFHOST-BOOT boots on the genesis path.")

(defun selfhost-boot (script &key (timeout 3600) extra-files (expect "DJOS: compiled code returned"))
  "Boot a 4 GiB guest with the compiler source, stage-0 FASL, EXTRA-FILES
and SCRIPT text as /src/script.lisp.  Use warm modules when *GENESIS-BOOT*
is true and a single runtime unit otherwise.  Return serial output from the
boot harness, passing EXPECT as its marker and TIMEOUT in seconds."
  (when *genesis-boot*
    ;; genesis (D43) loads the warm runtime modules, then the stage-0 compiler, then the script's unit
    (return-from selfhost-boot
      (boot-split (list (run-initrd-script-form "/src/script.lisp"))
                  :unit-name "SCRIPT" :timeout timeout :expect expect :memory 4096
                  :dma-pool-bytes *selfhost-dma-pool-bytes*
                  :extra-files (append (compiler-files script) extra-files))))
  (let* ((runtime (djos-clc::unit-object-bytes (append (runtime-forms) (list (run-initrd-script-form "/src/script.lisp")))
                                               :name "RT" :runtime t))
         (initrd (initrd-bytes (append (compiler-files script) extra-files))))
    (format t "~&; runtime ~D bytes, initrd ~D bytes~%" (length runtime) (length initrd))
    (boot-bundle (fasl-bundle (list runtime)) :timeout timeout :expect expect :initrd initrd
                 :memory 2048 :dma-pool-bytes (* 96 1024 1024))))

(defparameter *fixed-point-script*
  "(cold-boot)
(load-warm-modules)
(compile-file \"/src/compiler.lisp\" :output-file \"/tmp/c1.fasl\")
(fasload \"/tmp/c1.fasl\")
(compile-file \"/src/compiler.lisp\" :output-file \"/tmp/c2.fasl\")
(assert (fasl-binary-equal \"/tmp/c1.fasl\" \"/tmp/c2.fasl\"))
(format t \"~%*** DJOS IS FULLY SELF-HOSTING ***~%\")
"
  "Target script that compiles CLC, loads that first native compiler and uses
it to compile CLC again.  Announce success only if the two FASLs compare equal.")

;;; ------------------------------------------------------------------------------------------
;;; Host tests

(in-suite clc)

(defun sbcl-symbols-in (x)
  "Return distinct symbols in the cons tree X whose home package starts with
SB-.  Visit each cons once so shared or circular source need not be copied."
  (let ((found '()) (seen (make-hash-table :test #'eq)))
    (labels ((walk (y)
               "Accumulate host-only names reachable through either half of Y."
               (cond ((gethash y seen))
                     ((consp y) (setf (gethash y seen) t) (walk (car y)) (walk (cdr y)))
                     ((and (symbolp y) (symbol-package y)
                           (eql 0 (search "SB-" (package-name (symbol-package y)))))
                      (pushnew y found)))))
      (walk x))
    found))

(test constants-are-not-assigned
  "SETQ of NIL, T, a keyword, a constant or no symbol, and a binding of one, is malformed (D223): the compiler warns and
leaves no store (one to NIL stopped the machine, its card mark being outside the card table)."
  (dolist (form '((setq nil y) (setq t y) (setq :key y) (setq 5 y) (setq pi y) (cl:let ((t y)) y) (cl:let ((pi y)) y)))
    (let ((djos-clc::*constants* (make-hash-table :test #'eq)))
      (setf (gethash 'pi djos-clc::*constants*) pi)
      (signals warning (djos-clc:compile-unit-to-lap `((defun assigns-a-constant (y) ,form)) :name "T"))
      (is (null (handler-bind ((warning #'muffle-warning))
                  (find :gset (alexandria:flatten (optimized-sexp form))))))))
  (is (consp (djos-clc:compile-unit-to-lap '((defvar *assigned* 0) (defun assigns (y) (setq *assigned* y y 1))) :name "T"))))

(test compiler-source-is-portable
  "Read as the target reads it, the compiler's source names nothing of SBCL's (but the host reader's
own backquote)."
  (let* ((djos-clc:*host-to-target-packages* (acons "DJOS-LAP" "LAP" djos-clc:*host-to-target-packages*))
         (forms (read-target-source (compiler-source-text))))
    (is (> (length forms) 400))
    (is (null (remove 'sb-int:quasiquote (sbcl-symbols-in forms))))))

(test compiler-source-shares-lap-symbols
  "No symbol is read both in LAP and in its mirror DJOS-LAP: the host would make two constants where
the target has one, and stage 1 would differ from the host's compiler."
  (let ((names (make-hash-table :test #'equal)) (seen (make-hash-table :test #'eq)) (twice '()))
    (labels ((walk (x)
               "Note the home package of each LAP symbol in conses and vectors."
               (cond ((and (symbolp x) (symbol-package x)
                           (member (package-name (symbol-package x)) '("LAP" "DJOS-LAP") :test #'string=))
                      (let ((other (gethash (symbol-name x) names)))
                        (cond ((null other) (setf (gethash (symbol-name x) names) x))
                              ((not (eq other x)) (pushnew (symbol-name x) twice :test #'string=)))))
                     ((or (atom x) (gethash x seen))
                      (when (simple-vector-p x) (map nil #'walk x)))
                     (t (setf (gethash x seen) t) (walk (car x)) (walk (cdr x))))))
      (walk (read-target-source (compiler-source-text))))
    (is (null twice) "read in both packages: ~S" twice)))

(test assembler-matches-lap
  "CLC's in-memory COFF writer agrees with LAP's section writer for the whole runtime unit."
  (let ((items (djos-clc:compile-unit-to-lap (append (runtime-forms) '((in-package "DJOS-CL-USER") (+ 1 2)))
                                             :name "RT" :runtime t)))
    (uiop:with-temporary-file (:pathname pathname :prefix "clc-asm-" :type "obj")
      (lap::assemble-sections-to-object items pathname)
      (is (equalp (read-octets-file pathname) (djos-clc::asm-object-bytes items))))))

(defun rsp-raised-then-lowered (items)
  "Pairs of consecutive instructions in ITEMS (any tree of instruction lists) where the first sets RSP
and the second lowers it from there: between them RSP is above words still in use."
  (flet ((op? (x name)
           "Match an instruction named NAME with RSP as its first operand."
           (and (consp x) (symbolp (first x)) (string= (symbol-name (first x)) name)
                (eq (second x) :rsp))))
    (let ((found '()))
      (labels ((walk (x)
                 "Inspect adjacent instructions in X and descend into nested instruction lists."
                 (when (consp x)
                   (do ((tail x (cdr tail)))
                       ((atom tail))
                     (let ((a (first tail)) (b (second tail)))
                       (when (and (or (op? a "MOV") (op? a "LEA")) (op? b "LEA")
                                  (equal (second (third b)) (list '+ :rsp (third (second (third b))))))
                         (push (list a b) found))))
                   (mapc #'walk x))))
        (walk items))
      found)))

(test stack-restores-move-rsp-once
  "A stack restore after a call (:SET-RSP) sets RSP in one instruction, through R11: an interrupt
taken between two writes of RSP would push its frame over the words below the base (a special
binding's record, pushed arguments).  Found when corpus specials saw a binding not undone."
  (is (equal "((LEA :RSP (@ (+ :RBP -48))) (MOV :R11 (@ (+ :RBP -24))) (LEA :RSP (@ (+ :RBP :R11 -24))) (:LABEL :DONE))"
             (let ((*package* (find-package "DJOS-CLC")) (*print-pretty* nil))
               (prin1-to-string (djos-clc::%resolve-pseudo
                                 (list '(:label :done) '(:set-rsp 2 3) '(:set-rsp nil 1)) 5)))))
  (is (rsp-raised-then-lowered '((mov :rsp (@ (+ :rbp -8))) (lea :rsp (@ (+ :rsp -16)))))
      "the check finds the old two-step restore")
  (let ((items (djos-clc:compile-unit-to-lap (append (runtime-forms) '((in-package "DJOS-CL-USER") (+ 1 2)))
                                             :name "RT" :runtime t)))
    (is (null (rsp-raised-then-lowered items)))))

(test assembler-matches-lap-for-the-kernel
  "M7: CLC's in-memory PE writer gives the bytes of LAP's
ASSEMBLE-PE-EXECUTABLE for the genesis kernel, with and without the console, and for the listener
disk's kernel, which also looks for an image (D67)."
  (dolist (options '((:console nil) (:console t) (:console t :image-file "\\djos.core")))
    (let ((bundle (fasl-bundle (list (djos-clc::asm-object-bytes
                                      '((:global :probe) (:label :probe) (call :generic-gc) (ret)))))))
      (uiop:with-temporary-file (:pathname pathname :prefix "clc-asm-kernel-" :type "efi")
        (apply #'djos-kernel::build-kernel! pathname :bundle bundle :warm :esp options)
        (is (equalp (read-octets-file pathname)
                    (djos-clc::asm-pe-bytes (apply #'djos-kernel::kernel-program :bundle bundle :warm :esp options)
                                            :entry :efi-main :subsystem :efi-application))
            "~S" options)))))

(test thread-block-offsets
  "CLC's per-thread state sits where the kernel's thread block layout puts it (THREADS.md 3, D45):
both read it from DJOS-CONSTANTS (the compiler's own first source file), and the values buffer
fits the block."
  (is (eq 'djos-constants:thread-offset 'djos-kernel::thread-offset))
  (is (= djos-clc::+chain-offset+ (djos-kernel::thread-offset :catch-block)))
  (is (= djos-clc::+pa-offset+ (djos-kernel::thread-offset :pseudo-atomic-depth)))
  (is (<= (+ djos-clc::+values-offset+ (* 8 djos-clc::+values-limit+)) djos-kernel::+thread-block-bytes+)))

(test assembler-relocations
  "Check external calls, jumps and RIP-relative operands in a small COFF
unit, including the addend for a trailing immediate and a short local branch.
A section-relative reference to an undefined label must instead signal an error."
  (signals error (djos-clc::asm-object-bytes '((:data :dword (:secrel32 :outside)))))
  (let* ((bytes (djos-clc::asm-object-bytes '((:global :e) (:label :e) (call :outside) (jmp :outside) (je :e)
                                               (lea :rax (@ :outside)) (mov :qword (@ :outside) 5) (ret))))
         (u16 (lambda (i) (+ (aref bytes i) (ash (aref bytes (1+ i)) 8))))
         (u32 (lambda (i) (+ (funcall u16 i) (ash (funcall u16 (+ i 2)) 16)))))
    ;; call rel32, jmp rel32 (a jump out of the unit is never short), je rel8, lea, mov imm32
    (is (= 4 (funcall u16 (+ 20 32))))
    (is (= 2 (funcall u32 12)))
    (let ((code (subseq bytes 60 (+ 60 (funcall u32 (+ 20 16))))))
      (is (equalp code #(#xE8 0 0 0 0  #xE9 0 0 0 0  #x74 #xF4
                         #x48 #x8D #x05 0 0 0 0
                         #x48 #xC7 #x05 #xFC #xFF #xFF #xFF 5 0 0 0
                         #xC3))))))

;;; A constant the runtime uses before its DEFCONSTANT is a special variable to the host's compiler but a
;;; constant to the target's, which reads every runtime file's definitions first, so the two builds of that
;;; module differ (CLC-SELFHOST RUNTIME-BUILD-FIXED-POINT found win32-run and win32-gui so, D166).

(defun runtime-text-constituent? (char)
  "Whether CHAR can be part of a symbol's name in the runtime's sources, for finding a name in their text."
  (or (alphanumericp char) (find char "+-*/%<>=!?&_.:$")))

(defun runtime-early-constant-uses ()
  "The constants of *RUNTIME-FILES* used in their text before the file and line that defines them:
(name defining-file using-file) each.  Names are matched as whole tokens, in the case DEFCONSTANT writes them;
COMMON-LISP's constants are left out."
  (let ((texts (mapcar (lambda (name)
                         (cons name (with-open-file (in (djos-build-file (format nil "clc-runtime/~A.lisp" name)))
                                      (let ((text (make-string (file-length in))))
                                        (subseq text 0 (read-sequence text in))))))
                       *runtime-files*))
        (problems '()))
    (flet ((uses (text name end)
             ;; whether TEXT has NAME as a token before END
             (do ((at (search name text) (search name text :start2 (1+ at))))
                 ((or (null at) (>= at end)) nil)
               (let ((after (+ at (length name))))
                 (when (and (or (zerop at) (not (runtime-text-constituent? (char text (1- at)))))
                            (or (>= after (length text)) (not (runtime-text-constituent? (char text after)))))
                   (return t))))))
      (do ((rest texts (rest rest)) (seen '() (cons (first rest) seen))) ((endp rest))
        (destructuring-bind (file . text) (first rest)
          (do ((at (search "(defconstant " text) (search "(defconstant " text :start2 (1+ at)))) ((null at))
            (let* ((start (+ at (length "(defconstant ")))
                   (name (subseq text start (position-if (lambda (c) (find c '(#\Space #\Newline #\Tab #\) #\())) text :start start))))
              ;; COMMON-LISP's own constants are constants to both compilers already
              (when (multiple-value-bind (symbol status) (find-symbol (string-upcase name) "COMMON-LISP")
                      (and status (constantp symbol)))
                (setq name nil))
              (when (and name (uses text name at)) (push (list name file file) problems))
              (dolist (earlier seen)
                (when (and name (uses (cdr earlier) name (length (cdr earlier))))
                  (push (list name file (car earlier)) problems))))))))
    (nreverse problems)))

(test runtime-constants-before-use
  "D166: no runtime file uses a constant before its DEFCONSTANT, in its own text or in an earlier file's, so the
host and the target compile its uses alike (RUNTIME-EARLY-CONSTANT-USES)."
  (is (null (runtime-early-constant-uses)) "used before defined: ~S" (runtime-early-constant-uses)))

(defun runtime-functions-defined-twice ()
  "The functions that two DEFUNs at the start of a line in *RUNTIME-FILES* name: (name file file) each.
The later one silently replaces the earlier, also for the earlier one's callers.  Left out are the boot
file's stand-ins, made to be replaced, and two older cases."
  (let ((seen (make-hash-table :test #'equal)) (problems '()))
    (dolist (file *runtime-files* (nreverse problems))
      (with-open-file (in (djos-build-file (format nil "clc-runtime/~A.lisp" file)))
        (let next ((line (read-line in nil)))
          (when line
            (when (and (> (length line) 7) (string= "(defun " line :end2 7))
              (let* ((setf? (char= #\( (char line 7)))
                     (name (subseq line 7 (if setf?
                                              (1+ (position #\) line))
                                              (position #\Space line :start 7))))
                     (earlier (gethash name seen)))
                (when (and earlier (string/= earlier "boot")
                           (string/= name "print-standard-object"))
                  (push (list name earlier file) problems))
                (setf (gethash name seen) file)))
            (next (read-line in nil))))))))

(test runtime-functions-defined-once
  "No runtime file replaces another's function by using its name again (RUNTIME-FUNCTIONS-DEFINED-TWICE)."
  (is (null (runtime-functions-defined-twice)) "defined twice: ~S" (runtime-functions-defined-twice)))

;;; What an image restores but the machine does not (D65, *BOOT-STATE*).  A variable that describes one boot and is
;;; left out has no symptom until an image is restored (the clocks' were, until 2026-12-26), so every variable the
;;; runtime changes as it runs must be in *BOOT-STATE* or declared here to outlive its boot.

(defun runtime-changed-variables ()
  "The variables of *RUNTIME-FILES* that running code changes, (name . file) each: a DEFVAR or DEFPARAMETER set by
SETQ, SETF, PUSH and their like inside a function, or whose first value is a table, an array or a structure; locks
are left out, a dead owner's being taken over (BEGIN-BOOT-THREADS)."
  (let ((defined '()) (changed (make-hash-table :test #'eq)))
    (labels ((note (place)
               (when (symbolp place) (setf (gethash place changed) t)))
             (walk (form)
               (when (consp form)
                 (let ((arguments (rest form)))
                   (when (and (symbolp (first form)) (consp arguments))
                     (case (intern (symbol-name (first form)) "KEYWORD")
                       ((:setq :setf) (do ((rest arguments (and (consp (cdr rest)) (cddr rest)))) ((not (consp rest))) (note (first rest))))
                       ((:push :pushnew) (when (consp (rest arguments)) (note (second arguments))))
                       ((:pop :incf :decf) (note (first arguments)))
                       (:multiple-value-setq (when (listp (first arguments)) (mapc #'note (first arguments)))))))
                 (do ((rest form (cdr rest))) ((atom rest)) (walk (car rest)))))
             (operator? (form names)
               (and (consp form) (symbolp (first form)) (member (symbol-name (first form)) names :test #'string=)))
             (container? (value)
               (and (consp value) (symbolp (first value))
                    (let ((name (symbol-name (first value))))
                      (and (> (length name) 5) (string= "MAKE-" name :end2 5) (string/= name "MAKE-MUTEX")
                           (string/= name "MAKE-SYMBOL")))))
             (toplevel (form file)
               (cond ((operator? form '("PROGN" "EVAL-WHEN")) (dolist (f (rest form)) (toplevel f file)))
                     ((operator? form '("DEFVAR" "DEFPARAMETER"))
                      (push (cons (second form) file) defined)
                      (when (container? (third form)) (note (second form))))
                     ;; done once as the file loads, not by running code
                     ((operator? form '("SETQ" "SETF" "PUSH" "PUSHNEW")) nil)
                     (t (walk form)))))
      (dolist (file *runtime-files*)
        (dolist (form (runtime-file-forms file)) (toplevel form file))))
    (remove-if-not (lambda (entry) (gethash (car entry) changed)) (nreverse defined))))

(defun runtime-boot-state-variables ()
  "The names *BOOT-STATE*'s definition (system.lisp) lists."
  (let ((definition (find-if (lambda (form) (and (consp form) (consp (cdr form)) (symbolp (second form))
                                                 (string= (symbol-name (second form)) "*BOOT-STATE*")))
                             (runtime-file-forms "system"))))
    (mapcar #'car (second (third definition)))))

(defparameter *variables-that-outlive-a-boot*
  '(;; what is defined: macros, types, classes, methods, constants' values, advice, foreign functions
    "*setf-expanders*" "*setf-expansion-functions*" "*structures*" "*deftypes*" "*condition-slots*" "*compiler-macros*"
    "*static-plists*" "*dispatch-epoch*" "*classes*" "*raw-objects*" "*eql-specializers*" "*method-combinations*"
    "*documentation*" "*modules*" "*advised-functions*" "*foreign-definitions*" "*foreign-callbacks*" "*p256*" "*p384*"
    "*crc-table*" "*system-calls*" "*hypervisor-backends*" "*nt-added-exports*" "*standard-readtable*"
    "*file-generic-mapping*" "*everyone-sid*" "*creator-owner-sid*" "*authenticated-users-sid*" "*local-system-sid*"
    "*administrators-sid*" "*users-sid*"
    ;; the user's: the listener's history, files in memory, trust, the registry, atoms, fonts read
    "*" "**" "***" "+" "++" "+++" "-" "*logical-hosts*" "*files*" "*directories*" "*tls-trusted-roots*" "*w-registry*"
    "*w-atoms*" "*w-font-faces*" "*w-font-files*" "*w-system-font*" "*w-dialog-class*" "*console-font*" "*window-font*"
    "*netvsc-trace*"
    ;; numbers that only have to differ from those before
    "*gensym-counter*" "*gentemp-counter*" "*random-state*" "*identity-counter*" "*file-clock*" "*file-revision*"
    "*load-ref-counter*" "*next-pid*" "*page-cache-generation*" "*w-next-handle*" "*w-fronts*" "*w-next-port*"
    "*code-names-units*"
    ;; the user's OPTIMIZE qualities
    "*safety*" "*speed*"
    ;; bound anew by whoever uses them, so the global value stays as it was
    "*loop-tokens*" "*loop-name*" "*loop-vars*" "*loop-prologue*" "*loop-initially*" "*loop-body*" "*loop-steps*"
    "*loop-epilogue*" "*loop-result*" "*loop-accumulators*" "*loop-terminating*" "*loop-user-vars*" "*labels*"
    "*circle-counter*" "*circle-scratch*" "*format-arguments*" "*format-pprint-count*" "*loaded-objects*" "*inspected*"
    "*amb-failure*" "*lfs-allocated*" "*w-args*" "*w-return-xmm0*" "*w-alertable*" "*listener-reading*"
    ;; the console's stream object, whose functions reach the devices through *BOOT-STATE*'s variables
    "*console*"
    ;; made right by %IMAGE-START itself or by a function in *INIT-HOOKS*
    "*boot-token*" "*current-thread*" "*main-thread*" "*finalizers*" "*finalizer-lock*" "*finalizer-thread*"
    "*identities*" "*listener-continuation*" "*w-clipboard*" "*w-drag-images*" "*w-dialogs*" "*w-controls*")
  "The runtime's changing variables that an image rightly restores as they were saved, by the reason why.")

(test image-state-is-declared
  "Every variable the runtime changes as it runs is reset when an image starts (*BOOT-STATE*) or is known to outlive
its boot (*VARIABLES-THAT-OUTLIVE-A-BOOT*), and neither list names one that is gone."
  (let* ((changed (mapcar (lambda (entry) (string-downcase (symbol-name (car entry)))) (runtime-changed-variables)))
         (reset (mapcar (lambda (name) (string-downcase (symbol-name name))) (runtime-boot-state-variables)))
         (undeclared (set-difference changed (append reset *variables-that-outlive-a-boot*) :test #'string=))
         (text (apply #'concatenate 'string (mapcar #'runtime-source-text *runtime-files*))))
    (is (null undeclared) "in neither *BOOT-STATE* nor *VARIABLES-THAT-OUTLIVE-A-BOOT*: ~S" undeclared)
    (is (null (intersection reset *variables-that-outlive-a-boot* :test #'string=)))
    (is (= (length reset) (length (remove-duplicates reset :test #'string=))) "*BOOT-STATE* names a variable twice")
    (dolist (name *variables-that-outlive-a-boot*)
      (is (member name changed :test #'string=) "~A is no longer a variable the runtime changes" name))
    (dolist (name reset)
      (is (search name text) "~A" name))))

(test source-records
  "D196: under (DEBUG 3) the DBG1 table has the source of the expressions the user wrote, a macro's
expansion counting as the macro call, and the code is the same as without them."
  (labels ((code (form)
             "The instructions of FORM's unit without the DBG1 table and the labels that differ by name."
             (let ((djos-clc::*frame-records* nil))
               (djos-clc:compile-unit-to-lap (list form) :name "T")))
           (texts (items)
             "The records of kinds 6 and 7 in ITEMS, whose names are a dword per character."
             (let ((dwords '()) (found '()))
               (dolist (item items)
                 (when (and (consp item) (eq (first item) :data) (eq (second item) :dword))
                   (dolist (x (cddr item)) (push x dwords))))
               (setq dwords (coerce (nreverse dwords) 'vector))
               (let ((string (map 'string (lambda (d) (if (and (integerp d) (< 31 d 127)) (code-char d) #\Newline)) dwords)))
                 (dolist (text '("(+ a b)" "(when (> a 1) (print (+ a b)))" "(print (+ a b))" "(if (> a 1)"))
                   (when (search text string) (push text found))))
               (nreverse found)))
           (instructions (items)
             (remove-if (lambda (item) (and (consp item) (member (first item) '(:label :data)))) items)))
    (flet ((form (debug)
             `(defun source-records-sample (a b)
                (declare (optimize (debug ,debug)))
                (when (> a 1) (print (+ a b))))))
      (is (equal '("(+ a b)" "(when (> a 1) (print (+ a b)))" "(print (+ a b))") (texts (code (form 3)))))
      (is (null (texts (code (form 1)))))
      (is (= (length (instructions (code (form 1)))) (length (instructions (code (form 3)))))))))

(test stepper-heap-constants
  "The stepper reads the collector's tables with offsets of its own: they are the kernel's (D196)."
  (let ((constants (mapcar (lambda (form) (cons (symbol-name (second form)) (third form)))
                           (remove-if-not (lambda (form) (and (consp form) (string= (symbol-name (first form)) "DEFCONSTANT")))
                                          (runtime-file-forms "stepper")))))
    (flet ((value (name) (cdr (assoc name constants :test #'string=))))
      (is (= (value "+HEAP-GENERATION-BYTES+")
             (- (djos-kernel::gc-entry 1 0) (djos-kernel::gc-entry 0 0))))
      (is (= (value "+HEAP-GENERATIONS-FIELD+") (djos-kernel::gc-entry 0 0)))
      (is (= (value "+HEAP-FIRST-OBJECT-FIELD+") djos-kernel::+gc-first-object-table+))
      (is (= 0 djos-kernel::+gen-base+))
      (is (= 16 djos-kernel::+gen-cons-free+))
      (is (= 8 djos-kernel::+gen-size+))
      (is (= 24 djos-kernel::+gen-vector-free+)))))

(test initrd-layout
  "Check a two-file initrd against the genesis reader's binary layout: magic,
file count, name and payload lengths, byte order, and eight-byte alignment.
Use text followed by binary data to expose padding between entries."
  (let ((initrd (initrd-bytes (list (cons "/a" "xyz") (cons "/b.fasl" (coerce #(1 2 3 4 5 6 7 8 9) '(vector (unsigned-byte 8))))))))
    (is (string= "DJOSINRD" (map 'string #'code-char (subseq initrd 0 8))))
    (is (= 2 (aref initrd 12)))
    ;; first file: name length 2, data length 3, "/a", "xyz", padded to 24 + 8 = 32
    (is (equalp (subseq initrd 16 29) #(2 0 0 0 3 0 0 0 47 97 120 121 122)))
    (is (= 32 (position 7 initrd :start 16)))
    (is (zerop (mod (length initrd) 8)))))

;;; ------------------------------------------------------------------------------------------
;;; On the target

(in-suite clc-qemu)

(test weak-pointers
  "Compile the actual trivial-garbage override. Drop the last strong roots
by exiting the producer thread, avoiding conservative roots on its stack."
  (let* ((source (asdf:system-relative-pathname "djos-clc" "ql-overrides/trivial-garbage/trivial-garbage.lisp"))
         (output
           (selfhost-boot
            "(cold-boot)
(load-warm-modules)
(compile-file \"/src/tg.lisp\" :output-file \"/tmp/tg.fasl\")
(fasload \"/tmp/tg.fasl\")
(compile-file \"/src/weak.lisp\" :output-file \"/tmp/weak.fasl\")
(fasload \"/tmp/weak.fasl\")"
            :timeout 180
            :extra-files
            (list (cons "/src/tg.lisp" (read-file-string source))
                  (cons "/src/weak.lisp"
                        "(in-package \"COMMON-LISP-USER\")
(defvar *hits* 0)
(defun finish-weak () (tg:gc) (incf *hits*))
(defun weak-nursery ()
  (tg:gc :full t)
  (let* ((n (list 17)) (closure (lambda () (car n))))
    (list (tg:make-weak-pointer (vector 9)) (tg:make-weak-pointer closure)
          (vector (vector closure)))))
(let ((roots (join-thread (make-thread #'weak-nursery))))
  (tg:gc)
  (format t \"~&WEAK-YOUNG ~S ~S ~S~%\"
          (multiple-value-list (tg:weak-pointer-value (first roots)))
          (eq (aref (aref (third roots) 0) 0) (tg:weak-pointer-value (second roots)))
          (funcall (tg:weak-pointer-value (second roots)))))
(defun produce-weak ()
  (let* ((object (list 42)) (cancelled (vector 3))
         (pointer (tg:make-weak-pointer object)))
    (setf (cdr object) object)
    (tg:finalize object #'finish-weak)
    (tg:finalize object (lambda () (error \"ignored\")))
    (tg:finalize object (lambda () (error \"ignored again\")))
    (tg:finalize object #'finish-weak)
    (tg:finalize cancelled (lambda () (incf *hits* 10)))
    (tg:cancel-finalization cancelled)
    (tg:gc)
    (tg:gc :full t)
    (format t \"~&WEAK-LIVE ~S ~S ~S ~S~%\" (tg:weak-pointer-p pointer)
            (eq object (tg:weak-pointer-value pointer)) *hits*
            (multiple-value-list (tg:weak-pointer-value (tg:make-weak-pointer nil))))
    (list pointer (tg:make-weak-pointer cancelled))))
(let ((cells (join-thread (make-thread #'produce-weak))))
  (tg:gc)
  (format t \"~&WEAK-OLD ~S~%\" (nth-value 1 (tg:weak-pointer-value (first cells))))
  (tg:gc :full t)
  (dotimes (i 1000) (when (>= *hits* 2) (return)) (thread-yield))
  (tg:gc :full t)
  (thread-yield)
  (format t \"~&WEAK-DEAD ~S ~S ~S~%\"
          (mapcar (lambda (p) (multiple-value-list (tg:weak-pointer-value p))) cells)
          *hits* (djos-system::gc-verify)))")))))
    ;; one of the two errors is reported, being of the same kind (REPORT-FAILURE)
    (let ((first (search ";; a finalizer failed: ignored" output)))
      (is (and first (null (search ";; a finalizer failed:" output :start2 (1+ first))))
          "~A" (text-tail output 1800)))
    (dolist (marker '("WEAK-YOUNG (NIL NIL) T 17" "WEAK-LIVE T T 0 (NIL T)"
                      "WEAK-OLD T" "WEAK-DEAD ((NIL NIL) (NIL NIL)) 2 0"))
      (is (search marker output) "~A" (text-tail output 1800)))))

(defparameter *inline-files*
  '(("/src/ia.lisp" . "(in-package \"COMMON-LISP-USER\")
(eval-when (:compile-toplevel) (defmacro ia-scale (x) `(* 10 ,x)))
(defvar *ia-bias* 1)
(declaim (inline ia-scaled ia-literal ia-shape))
(defun ia-scaled (x &optional (y (ia-scale x))) (when (minusp x) (return-from ia-scaled (list :below x))) (list x y *ia-bias*))
(defun ia-literal () '(shared))
(defun ia-plain (x) (list :plain x))
(defun ia-shape (x) (list :shape x))
")
    ("/src/ib.lisp" . "(in-package \"COMMON-LISP-USER\")
(defmacro ia-scale (x) (declare (ignore x)) :not-this-one)
(defun ib-calls (n)
  (let ((*ia-bias* 7)) (list (ia-scaled (incf n)) (ia-scaled -1) (ia-scaled n (incf n)) (eq (ia-literal) (ia-literal)) n)))
(defun ib-out-of-line (x) (declare (notinline ia-scaled)) (ia-scaled x))
(defun ib-asked (x) (declare (inline ia-plain)) (ia-plain x))
(defun ib-shape (x) (ia-shape x))
"))
  "Two files for INLINE-ACROSS-FILES: functions declaimed INLINE, and calls of them.")

(test inline-across-files
  "A file compiled after another was loaded copies its INLINE functions (D202), with the meaning the first file gave their
macros; a function redefined, undefined or advised since, or not declaimed, is called."
  (let ((output (selfhost-boot
                 "(cold-boot)
(load-warm-modules)
(defun build (name) (fasload (compile-file (format nil \"/src/~A.lisp\" name) :output-file (format nil \"/tmp/~A.fasl\" name))))
(build \"ia\")
(build \"ib\")
(format t \"~&FILES-CALLS ~S~%\" (ib-calls 1))
(defun ia-scaled (x &optional y) (list :new x y))
(defun ia-plain (x) (list :new x))
(format t \"~&FILES-KEPT ~S ~S ~S~%\" (first (ib-calls 1)) (ib-out-of-line 3) (ib-asked 4))
(add-advice 'ia-shape :entry :probe (lambda (arguments) (format t \"~&FILES-ADVISED ~S~%\" arguments)))
(ib-shape 5)
(build \"ib\")
(ib-shape 6)
(remove-advice 'ia-shape :entry :probe)
(setf (fdefinition 'ia-shape) (lambda (x) (list :set x)))
(build \"ib\")
(format t \"~&FILES-SET ~S ~S~%\" (ib-shape 7) (first (ib-calls 1)))
(build \"ia\")
(build \"ib\")
(defun ia-shape (x) (list :late x))
(format t \"~&FILES-AGAIN ~S~%\" (ib-shape 8))
"
                 :extra-files *inline-files*)))
    (has output "FILES-CALLS ((2 20 7) (:BELOW -1) (2 3 7) T 3)" "FILES-KEPT (2 20 7) (:NEW 3 NIL) (:NEW 4)")
    (is (not (search "FILES-ADVISED (5)" output)))
    (has output "FILES-ADVISED (6)" "FILES-SET (:SET 7) (:NEW 2 NIL)" "FILES-AGAIN (:SHAPE 8)")))

(test native-compile-file
  "Boot stage 0 and exercise native COMPILE-FILE and FASLOAD on the guest.
Check LAP encoding, restricted stack accounting, inline byte swapping and
the functions, structures and macros installed by loading the resulting FASL,
and that no label of the compiled file stays behind as a keyword."
  (let ((output (selfhost-boot "(cold-boot)
(load-warm-modules)
(format t \"~&LAP-ENCODING ~S~%\" (coerce (lap:assemble '((vaddps :zmm0 :zmm1 :zmm2))) 'list))
(multiple-value-bind (code bounds)
    (djos-clc:compile-unit-to-lap
     '((defun checked () (double-it 21)) (defun double-it (x) (djos-system::%fx* x 2)))
     :restricted-stack-bytes 88)
  (format t \"~&RESTRICTED ~D ~S~%\" (cdar bounds) (plusp (length (djos-clc::asm-object-bytes code)))))
(defstruct saved-node value link)
(defmethod make-load-form ((node saved-node) &optional env)
  (make-load-form-saving-slots node :environment env))
(defvar *wide-package* (make-package (format nil \"~C-PKG\" (code-char #x39B)) :use nil))
(defvar *wide-name* (format nil \"~CLIST\" (code-char #x39B)))
(with-open-file (s \"/tmp/small.lisp\" :direction :output)
  (format s \"(defun wide-names () '(~A::~A #:~A))~%\" (package-name *wide-package*) *wide-name* *wide-name*)
  (write-string \"(defun sq (x) (* x x)) (defmacro twice (f) `(progn ,f ,f)) (defvar *hits* 0)
(define-symbol-macro saved-super nil)
(define-symbol-macro saved-place (car *saved-cell*))
(declaim (inline add-offset))
(defun add-offset (x) (+ x 1))
(defun early-offset (x) (add-offset x))
(defun late-offset (x) (declare (notinline add-offset)) (add-offset x))
(defun add-offset (x) (+ x 10))
(defun new-offset (x) (add-offset x))
(define-condition encoding-failure (type-error)
  ((context :initarg :context :reader encoding-context))
  (:default-initargs :expected-type t))
(defmacro empty-options (() &body body) `(progn ,@body))
(defun use-empty-options () (empty-options () 41 42))
(defun hit () (twice (incf *hits*)) *hits*) (defstruct pt x y) (defun pt-sum (p) (+ (pt-x p) (pt-y p)))
(defun lp (n) (loop for i below n collect (* i i)))
(defun saved-nodes () '#.(let ((x (make-saved-node :value '(quote namespace))))
                           (setf (saved-node-link x) x)
                           (vector x x)))
(defmacro expansion-mode () (symbol-value '*expansion-mode*))
(compiler-let ((*expansion-mode* 40))
  (defun expansion-test (x) (+ x (expansion-mode))))
(defun update-pair (pair) (rplaca pair 11) (rplacd pair 22) pair)
(defun swap32 (x) (djos-system::%lap ((:rax x :raw)) (:rax :raw) (bswap :eax)))\" s))
(compile-file \"/tmp/small.lisp\" :output-file \"/tmp/small.fasl\")
(format t \"~&KEPT-LABELS ~D~%\" (let ((n 0)) (do-symbols (s \"KEYWORD\" n) (when (eql 0 (search \"SMALL-\" (symbol-name s))) (incf n)))))
(dolist (file '((\"/tmp/first.lisp\" \"(defconstant +twice+ 2)\")
                (\"/tmp/second.lisp\" \"(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +twice+ 2)
  (defun twice-key (x) (case x ((+other+ +twice+) +twice+))))
(defmacro twice-more (x) (list '* x +twice+))
(defun four () (twice-more +twice+))\")))
  (destructuring-bind (name text) file
    (with-open-file (s name :direction :output) (write-string text s))
    (compile-file name)))
(format t \"~&CONSTANT-KNOWN ~S ~S~%\" +twice+ (twice-key '+twice+))
(fasload \"/tmp/second.fasl\")
(format t \"~&CONSTANT-LOADED ~S ~S ~S~%\" +twice+ (four) (djos-clc::clc-macroexpand-1 '(twice-more 3)))
(remhash 'saved-super djos-clc::*symbol-macros*)
(remhash 'saved-place djos-clc::*symbol-macros*)
(fasload \"/tmp/small.fasl\")
(format t \"~&OFFSETS ~D ~D ~D~%\" (early-offset 1) (late-offset 1) (new-offset 1))
(let ((c (make-condition 'encoding-failure :datum '(a . 42) :context :json)))
  (format t \"~&INHERITED-SLOTS ~S ~S ~S~%\" (type-error-datum c)
          (type-error-expected-type c) (encoding-context c)))
(format t \"~&EMPTY-OPTIONS ~S ~S~%\" (use-empty-options) (eval '(empty-options () 43)))
(format t \"~&SYMBOL-MACROS ~S ~S~%\" (multiple-value-list (macroexpand-1 'saved-super))
        (eval '(let ((*saved-cell* (list 1))) (setf saved-place 42) (car *saved-cell*))))
(destructuring-bind (interned fresh) (wide-names)
  (format t \"~&WIDE-NAMES ~S ~S ~S~%\" (eq interned (find-symbol *wide-name* *wide-package*))
          (symbol-package fresh) (string= (symbol-name fresh) *wide-name*)))
(let ((node (aref (saved-nodes) 0)))
  (format t \"~&LOAD-FORM ~S ~S ~S~%\" (saved-node-value node)
          (eq node (aref (saved-nodes) 1)) (eq node (saved-node-link node))))
(format t \"~&COMPILER-LET ~S ~S~%\" (expansion-test 2) (boundp '*expansion-mode*))
(format t \"~&LAP-STORES ~S~%\" (update-pair (cons nil nil)))
(format t \"~&LAP-SWAP ~X~%\" (swap32 #x12345678))
(format t \"~&RESULTS ~S ~S ~S ~S ~S~%\" (sq 12) (hit) (pt-sum (make-pt :x 3 :y 4)) (lp 5)
        (and (macro-function 'twice) (eval '(let ((n 0)) (twice (incf n)) n))))
" :timeout 900)))
    (is (search "KEPT-LABELS 0" output) "the unit's labels stay interned")
    (is (search "DJOS: fasloaded /warm/compiler.fasl" output))
    (is (search "LAP-ENCODING (98 241 116 72 88 194)" output))
    (is (search "RESTRICTED 88 T" output) "~A" (text-tail output 1500))
    (is (search "LOAD-FORM (QUOTE NAMESPACE) T T" output) "~A" (text-tail output 1500))
    (has output "WIDE-NAMES T NIL T" "SYMBOL-MACROS (NIL T) 42" "EMPTY-OPTIONS 42 43"
                "INHERITED-SLOTS (A . 42) T :JSON" "COMPILER-LET 42 NIL" "OFFSETS 2 11 11"
                ;; +TWICE+ was a constant of a file compiled but not loaded
                "CONSTANT-KNOWN 2 2" "CONSTANT-LOADED 2 4 (* 3 2)")
    (is (search "LAP-SWAP 78563412" output))
    (is (search "LAP-STORES (11 . 22)" output))
    (is (search "RESULTS 144 2 7 (0 1 4 9 16) 2" output) "~A" (text-tail output))))

(def-suite clc-selfhost
  :description "Opt-in bootstrap checks: the target rebuilds CLC, the runtime and initrd,
and its boot disk, comparing the results with the host build and successive native builds.")
(in-suite clc-selfhost)

(defun runtime-source-files (names)
  "Return initrd entries for NAMES in order, pairing /src/runtime/NAME.lisp
with its source from clc-runtime after stripping carriage returns."
  (mapcar (lambda (name)
            (cons (format nil "/src/runtime/~A.lisp" name) (runtime-source-text name)))
          names))

(defparameter *runtime-build-script*
  "(cold-boot)
(load-warm-modules)
(defun booted-file (name)
  (let ((f (find name (djos-system::initrd-files) :key #'first :test #'string=)))
    (djos-system::%memory-bytes (second f) (third f))))
(defun compare (what booted built)
  (let ((m (mismatch booted built)))
    (format t \"~&RUNTIME-BUILD ~A ~:[EQUAL~;DIFFER~] ~D ~D ~S~%\" what m (length booted) (length built) m)))
;; each unit is compared as it is made
(djos-clc::map-runtime-units
 (lambda (name bytes)
   (if (string= name \"genesis\")
       (compare name (booted-file \"/src/genesis.obj\") bytes)
       (let ((file (format nil \"/boot/~A.fasl\" name)))
         (compare file (booted-file file) (djos-clc::fasl-bundle (list bytes))))))
 ;; each file read once: the genesis unit's forms read every file for its defined names first
 (let ((read (make-hash-table :test 'equal)))
   (lambda (name)
     (or (gethash name read)
         (progn (format t \"~&RUNTIME-BUILD reading ~A~%\" name)
                (setf (gethash name read)
                      (djos-clc:read-source-file (format nil \"/src/runtime/~A.lisp\" name))))))))
;; the initrd written again from the files it holds, compared piece by piece with the staged one
(format t \"~&RUNTIME-BUILD writing the initrd~%\")
(multiple-value-bind (base length) (djos-system::staged-bundle)
  ;; each piece written is checked whole: a 32-bit integer against the word at its position, an octet
  ;; vector by its CRC against the CRC of the staged bytes it covers (both the kernel's native routine;
  ;; byte by byte, the check of 19 MB took more than 5 minutes).  A difference is reported at the start
  ;; of the piece it is in.
  (let ((position 0) (first-difference nil))
    (flet ((check (same size)
             (unless (and same (<= (+ position size) length) (null first-difference))
               (setq first-difference (or first-difference position)))
             (incf position size)))
      (djos-clc::write-initrd
       (mapcar (lambda (file)
                 (let ((name (first file)) (address (second file)) (size (third file)))
                   (cons name (lambda () (djos-system::%memory-bytes address size)))))
               (djos-system::initrd-files))
       (lambda (x)
         (if (integerp x)
             (check (and (<= (+ position 4) length) (= x (djos-system::%mem-ref32 (+ base position)))) 4)
             (check (and (<= (+ position (length x)) length)
                         (= (djos-system::crc32 x) (djos-system::%memory-crc32 (+ base position) (length x))))
                    (length x))))))
    (when (/= position length) (setq first-difference (or first-difference (min position length))))
    (format t \"~&RUNTIME-BUILD initrd ~:[EQUAL~;DIFFER~] ~D ~D ~S~%\" first-difference length position first-difference)))
(format t \"~&RUNTIME-BUILD DONE~%\")
"
  "Rebuilds the runtime on the target with MAP-RUNTIME-UNITS (clc-build.lisp) and compares each unit
with what the target booted from; then writes the initrd again and compares it with the staged one.")

(test runtime-build-fixed-point
  "M7 (D48): the target, compiling the runtime's sources with the build's own code (clc-build.lisp),
makes the genesis unit the host linked into the kernel and every warm module of the initrd, byte for
byte, and its initrd writer reproduces the staged initrd."
  (let* ((output (selfhost-boot *runtime-build-script*
                                :timeout 5400 :expect "RUNTIME-BUILD DONE"
                                :extra-files (cons (cons "/src/genesis.obj" (split-runtime))
                                                   (runtime-source-files *runtime-files*)))))
    (dolist (name (append '("genesis" "initrd")
                          (mapcar (lambda (name) (format nil "/boot/~A.fasl" name))
                                  (remove-if (lambda (name) (member name *genesis-files* :test #'string=))
                                             *runtime-files*))))
      (is (search (format nil "RUNTIME-BUILD ~A EQUAL" name) output)
          "~A: ~A" name (let ((p (search (format nil "RUNTIME-BUILD ~A " name) output)))
                          (if p (subseq output p (or (position #\Newline output :start p) (length output)))
                              (text-tail output 2000)))))))

(defparameter *kernel-source-files* '("sysraw.lisp" "font.lisp" "kernel/kernel-sys.lisp" "kernel/kernel.lisp"
                                       "kernel/kernel-tables.lisp" "kernel/kernel-cpu.lisp" "kernel/kernel-smp.lisp"
                                       "kernel/kernel-interrupts.lisp" "kernel/kernel-exports.lisp"
                                       "kernel/kernel-image.lisp" "kernel/kernel-boot.lisp"
                                       "kernel/kernel-collector.lisp" "kernel/kernel-allocation.lisp"
                                       "kernel/kernel-program.lisp")
  "The kernel's source after constants.lisp (which the compiler holds), in load order.")
