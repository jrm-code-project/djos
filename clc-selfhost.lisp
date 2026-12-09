;;; -*- mode: lisp; -*-
;;; Self-hosting CLC (DECISIONS.md D42): the target compiles the compiler's own source.
;;;
;;; The compiler source the target sees is /src/compiler.lisp, the concatenation of CLC's portable
;;; files (*COMPILER-SOURCE-FILES*).  The host compiles it with CLC, reading it as the target does
;;; (the target's features, so #+sbcl code is left out), into the stage-0 compiler, a native FASL.
;;; Both go into an initrd on the boot volume, with a script the runtime runs when it boots:
;;; LOAD-WARM-MODULES installs the files and fasloads stage 0, which makes COMPILE-FILE native; the
;;; target compiles /src/compiler.lisp (stage 1), loads it in place of stage 0, compiles it again
;;; (stage 2) and compares the two FASLs byte for byte.

(in-package "DJOS-CLC-TEST")

(defparameter *compiler-source-files*
  '("constants.lisp" "clc.lisp" "clc-codegen.lisp" "clc-asm.lisp" "clc-unit.lisp" "clc-target.lisp")
  "The compiler's source, in load order: what /src/compiler.lisp concatenates.")

(defparameter *target-features* '(:common-lisp :ansi-cl :djos :x86-64 :64-bit :ieee-floating-point :little-endian)
  "The target's *FEATURES* (clc-runtime/reader.lisp).")

(defun compiler-source-text ()
  (with-output-to-string (out)
    (format out ";;; -*- mode: lisp; -*-~%;;; /src/compiler.lisp: CLC, the DJOS Common Lisp compiler (~{~A~^, ~}).~%"
            *compiler-source-files*)
    (dolist (file *compiler-source-files*)
      (format out "~%;;; ---- ~A~%~%" file)
      (write-string (remove #\Return (uiop:read-file-string (asdf:system-relative-pathname "djos-clc" file))) out))))

(defun read-target-source (text)
  "The forms of TEXT read as the target reads a file it compiles: its features, starting in
COMMON-LISP-USER (DJOS-CL-USER on the host), IN-PACKAGE forms changing the package."
  (let ((*package* (find-package "DJOS-CL-USER"))
        (*readtable* *target-readtable*)
        (*features* *target-features*)
        (*read-default-float-format* 'single-float)
        (forms '()))
    (with-input-from-string (in text)
      (loop for form = (read in nil in)
            until (eq form in)
            do (when (and (consp form) (eq (car form) 'in-package))
                 (setf *package* (find-package (second form))))
               (push form forms)))
    (nreverse forms)))

(defun host-compiler-unit ()
  "The stage-0 compiler: the COFF object of /src/compiler.lisp compiled by CLC on the host (the
runtime is compiled first, which gives CLC the runtime's macros)."
  (let ((*gensym-counter* 0))
    ;; as the target's COMPILE-FILE does: a DEFMACRO also installs the macro at load time
    (djos-clc::unit-object-bytes (cons '(djos-system::%compile-mode :normal :dump-macros t)
                                       (read-target-source (compiler-source-text)))
                                 :name "COMPILER")))

(defun fasl-bundle (members)
  "A FASL bundle (FASL.md 11) of the byte vectors MEMBERS."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for m in members for index from 0
          do (let ((frame (djos-cold::member-frame m index)))
               (loop for b across frame do (vector-push-extend b out))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun initrd-bytes (files)
  "An initrd (clc-runtime/system.lisp) of FILES, a list of (name . contents), contents a string or bytes."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (labels ((u8 (b) (vector-push-extend b out))
             (u32 (v) (dotimes (k 4) (u8 (ldb (byte 8 (* 8 k)) v))))
             (octets (x) (if (stringp x)
                             (map '(vector (unsigned-byte 8)) (lambda (c) (let ((code (char-code c)))
                                                                             (assert (< code 256)) code))
                                  x)
                             x)))
      (map nil (lambda (c) (u8 (char-code c))) "DJOSINRD")
      (u32 1) (u32 (length files))
      (loop for (name . contents) in files
            do (let ((data (octets contents)))
                 (u32 (length name)) (u32 (length data))
                 (map nil (lambda (c) (u8 (char-code c))) name)
                 (loop for b across data do (u8 b))
                 (loop until (zerop (mod (length out) 8)) do (u8 0)))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun run-initrd-script-form (name)
  "The runtime's last form: reads and evaluates the initrd file NAME, form by form, on the target."
  `(progn (in-package "DJOS-CL-USER")
          (djos-system::%run-initrd-script ,name)))

(defun selfhost-boot (script &key (timeout 3600) extra-files (expect "DJOS: compiled code returned"))
  "Boots the runtime with an initrd holding the compiler source, the stage-0 compiler, EXTRA-FILES
and SCRIPT (text, run as /src/script.lisp); returns the serial output."
  (when *genesis-boot*
    ;; genesis (D43) loads the warm runtime modules, then the stage-0 compiler, then the script's unit
    (split-runtime)                     ; the runtime's macros first: the compiler's unit uses them
    (let ((compiler (host-compiler-unit)))
      (return-from selfhost-boot
        (boot-split (list (run-initrd-script-form "/src/script.lisp"))
                    :unit-name "SCRIPT" :timeout timeout :expect expect :memory 2048
                    :dma-pool-bytes (* 128 1024 1024)
                    :extra-files (append (list (cons "/src/script.lisp" script)
                                               (cons "/src/compiler.lisp" (compiler-source-text))
                                               (cons "/warm/compiler.fasl" (fasl-bundle (list compiler))))
                                         extra-files)))))
  (let* ((runtime (djos-clc::unit-object-bytes (append (runtime-forms) (list (run-initrd-script-form "/src/script.lisp")))
                                               :name "RT" :runtime t))
         (compiler (host-compiler-unit))
         (initrd (initrd-bytes (append (list (cons "/src/script.lisp" script)
                                             (cons "/src/compiler.lisp" (compiler-source-text))
                                             (cons "/warm/compiler.fasl" (fasl-bundle (list compiler))))
                                       extra-files))))
    (format t "~&; runtime ~D bytes, stage-0 compiler ~D bytes, initrd ~D bytes~%"
            (length runtime) (length compiler) (length initrd))
    (boot-bundle (djos-cold::member-frame runtime 0) :timeout timeout :expect expect :initrd initrd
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
  "The definition of done of the self-hosting goal, run on the target as typed.")

;;; ------------------------------------------------------------------------------------------
;;; Host tests

(in-suite clc)

(defun sbcl-symbols-in (x)
  (let ((found '()) (seen (make-hash-table :test #'eq)))
    (labels ((walk (y)
               (cond ((gethash y seen))
                     ((consp y) (setf (gethash y seen) t) (walk (car y)) (walk (cdr y)))
                     ((and (symbolp y) (symbol-package y)
                           (eql 0 (search "SB-" (package-name (symbol-package y)))))
                      (pushnew y found)))))
      (walk x))
    found))

(test compiler-source-is-portable
  "Read as the target reads it, the compiler's source names nothing of SBCL's (but the host reader's
own backquote)."
  (let ((forms (read-target-source (compiler-source-text))))
    (is (> (length forms) 400))
    (is (null (remove 'sb-int:quasiquote (sbcl-symbols-in forms))))))

(test assembler-matches-lap
  "CLC's assembler (clc-asm.lisp) gives the bytes LAP gives, for the whole runtime unit."
  (let* ((items (djos-clc:compile-unit-to-lap (append (runtime-forms) '((in-package "DJOS-CL-USER") (+ 1 2)))
                                              :name "RT" :runtime t))
         (pathname (merge-pathnames (format nil "clc-asm-~D.obj" (random 1000000 (make-random-state t)))
                                    (uiop:temporary-directory))))
    (unwind-protect
         (progn (lap::assemble-sections-to-object items pathname)
                (let ((lap-bytes (with-open-file (s pathname :element-type '(unsigned-byte 8))
                                   (let ((b (make-array (file-length s) :element-type '(unsigned-byte 8))))
                                     (read-sequence b s) b))))
                  (is (equalp lap-bytes (djos-clc::asm-object-bytes items)))))
      (ignore-errors (delete-file pathname)))))

(test thread-block-offsets
  "CLC's per-thread state sits where the kernel's thread block layout puts it (THREADS.md 3, D45):
CLC's sources cannot name the kernel's constants, since the target compiles them too."
  (is (= djos-clc::+chain-offset+ (djos-kernel::thread-offset :catch-block)))
  (is (= djos-clc::+binding-offset+ (djos-kernel::thread-offset :binding-sp)))
  (is (= djos-clc::+pa-offset+ (djos-kernel::thread-offset :pseudo-atomic)))
  (is (= djos-clc::+lisp-thread-offset+ (djos-kernel::thread-offset :lisp-thread)))
  (is (= djos-clc::+values-offset+ djos-kernel::+values-offset+))
  (is (= djos-clc::+tls-start+ djos-kernel::+tls-start+))
  (is (<= (+ djos-clc::+values-offset+ (* 8 djos-clc::+values-limit+)) djos-kernel::+thread-block-bytes+)))

(test assembler-relocations
  "References to labels a unit does not define become REL32 relocations against undefined symbols."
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

(test initrd-layout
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

(test native-compile-file
  "Stage 0 loads from the initrd, COMPILE-FILE compiles natively on the target and FASLOAD links the
result; loading the FASL defines the file's macros."
  (let ((output (selfhost-boot "(cold-boot)
(load-warm-modules)
(with-open-file (s \"/tmp/small.lisp\" :direction :output)
  (write-string \"(defun sq (x) (* x x)) (defmacro twice (f) `(progn ,f ,f)) (defvar *hits* 0)
(defun hit () (twice (incf *hits*)) *hits*) (defstruct pt x y) (defun pt-sum (p) (+ (pt-x p) (pt-y p)))
(defun lp (n) (loop for i below n collect (* i i)))\" s))
(compile-file \"/tmp/small.lisp\" :output-file \"/tmp/small.fasl\")
(fasload \"/tmp/small.fasl\")
(format t \"~&RESULTS ~S ~S ~S ~S ~S~%\" (sq 12) (hit) (pt-sum (make-pt :x 3 :y 4)) (lp 5)
        (and (macro-function 'twice) (eval '(let ((n 0)) (twice (incf n)) n))))
" :timeout 900)))
    (is (search "DJOS: fasloaded /warm/compiler.fasl" output))
    (is (search "RESULTS 144 2 7 (0 1 4 9 16) 2" output) "~A" (subseq output (max 0 (- (length output) 3000))))))

(def-suite clc-selfhost :description "The target compiles CLC with itself to a fixed point (D42; long)")
(in-suite clc-selfhost)

(test fixed-point
  "The definition of done: stage 1 and stage 2, both compiled on the target, are the same bytes."
  (let ((output (selfhost-boot *fixed-point-script* :timeout 5400)))
    (is (search "*** DJOS IS FULLY SELF-HOSTING ***" output) "~A" (subseq output (max 0 (- (length output) 3000))))))

(defun warm-runtime-module-names ()
  "The runtime files that genesis loads as warm modules /boot/NAME.fasl (D43)."
  (loop for name in *runtime-files*
        unless (or (member name *genesis-files* :test #'string=) (member name *macro-files* :test #'string=))
          collect name))

(defun runtime-fixed-point-script (modules)
  "A script that compiles the compiler and each of MODULES on the target and compares each FASL with
the one the target was booted from, printing RUNTIME-FIXED-POINT NAME EQUAL or DIFFER per file."
  (with-standard-io-syntax
    (let ((*package* (find-package "DJOS-CLC-TEST")))
      (format nil "(cold-boot)
(load-warm-modules)
(defun booted-file (name)
  (let ((f (find name (djos-system::%initrd-files) :key #'first :test #'string=)))
    (djos-system::%memory-bytes (second f) (third f))))
(defun compare (what source booted out)
  (compile-file source :output-file out)
  (let* ((a (booted-file booted)) (b (djos-system::%file-bytes out)) (m (mismatch a b)))
    (format t \"~~&RUNTIME-FIXED-POINT ~~A ~~:[EQUAL~~;DIFFER~~] ~~D ~~D ~~S~~%\" what m (length a) (length b) m)
    (delete-file out)))
(compare \"compiler\" \"/src/compiler.lisp\" \"/warm/compiler.fasl\" \"/tmp/compiler.fasl\")
(dolist (name '~S)
  (compare name (format nil \"/src/runtime/~~A.lisp\" name) (format nil \"/boot/~~A.fasl\" name)
           (format nil \"/tmp/~~A.fasl\" name)))
(format t \"~~&RUNTIME-FIXED-POINT DONE~~%\")
" modules))))

(test runtime-fixed-point
  "M7 (D48): compiled on the target, the compiler and every warm runtime module are the bytes of the
FASLs the target was booted from."
  (let* ((modules (warm-runtime-module-names))
         (output (selfhost-boot (runtime-fixed-point-script modules)
                                :timeout 5400 :expect "RUNTIME-FIXED-POINT DONE"
                                :extra-files (loop for name in modules
                                                   collect (cons (format nil "/src/runtime/~A.lisp" name)
                                                                 (remove #\Return (uiop:read-file-string
                                                                                   (asdf:system-relative-pathname
                                                                                    "djos-clc" (format nil "clc-runtime/~A.lisp" name)))))))))
    (dolist (name (cons "compiler" modules))
      (is (search (format nil "RUNTIME-FIXED-POINT ~A EQUAL" name) output)
          "~A: ~A" name (let ((p (search (format nil "RUNTIME-FIXED-POINT ~A " name) output)))
                          (if p (subseq output p (or (position #\Newline output :start p) (length output)))
                              (subseq output (max 0 (- (length output) 2000)))))))))
