;;; -*- mode: lisp; -*-
;;; The runtime's bootstrap layer (CLC): packages and symbols as the loader needs them, before any
;;; constant exists.  %DEFUN-RAW functions use no constants (no symbols, no conses as literals) and
;;; call only primitives and each other, so a unit's constant builder can call them.
;;;
;;; Package: an instance with slots 0 (reserved for the layout), 1 name, 2 nicknames, 3 use list,
;;; 4 used-by list, 5 internal table, 6 external table, 7 shadowing symbols, 8 locked.
;;; Symbol table: a simple-vector of 512 buckets, lists of symbols, indexed by STRING-HASH.
;;; Symbol: header SYMBOL, 6 slots: value (unbound marker), function (NIL), plist, name, package,
;;; flags (fixnum: 1 keyword, 2 special, 4 constant).
;;; The package registry, a list, is in static root slot 10 (fixnum 0 before the first package).

(in-package "DJOS-SYSTEM")

(%defun-raw %raw-string= (a b)
  "Compare bootstrap strings by length and character identity without calling the warm runtime."
  (let ((n (%string-length a)))
    (if (%fx= n (%string-length b))
        (let ((i 0) (same t))
          (tagbody
           next
             (if (%fx< i n)
                 (if (eq (schar a i) (schar b i))
                     (progn (setq i (%fx+ i 1)) (go next))
                     (setq same nil))))
          same)
        nil)))

(%defun-raw %packed-word (bytes start)
  "Read four big-endian bytes at a valid offset in a packed constant."
  (do ((i start (%fx+ i 1))
       (word 0 (%fx+ (%fx* word 256) (char-code (schar bytes i)))))
      ((%fx= i (%fx+ start 4)) word)))

(%defun-raw %packed-integer (high low)
  "Reconstruct an unsigned integer from two 32-bit halves using 30-bit bignum digits."
  (if (%fx< high #x40000000)
      (%fx+ (%fx-ash high 32) low)
      (let ((n (%make-object #.(djos-constants:widetag :bignum) 4)))
        (setf (%object-ref n 0) 1)
        (setf (%object-ref n 1) (%fx-and low #x3fffffff))
        (setf (%object-ref n 2) (%fx+ (%fx-ash low -30) (%fx* (%fx-and high #xfffffff) 4)))
        (setf (%object-ref n 3) (%fx-ash high -28))
        n)))

(%defun-raw %unpack-integer-tree (bytes)
  "Decode a well-formed reverse-prefix stream from CLC's PACKED-LITERAL-TREE.
Cons and intern pop two values: car and cdr, or symbol and package names."
  (do ((i 0) (stack nil))
      ((%fx= i (%string-length bytes)) (%car stack))
    (let ((tag (char-code (schar bytes i))))
      (setq i (%fx+ i 1))
      (cond ((%fx= tag 0) (setq stack (cons nil stack)))
            ((%fx= tag 1)
             (setq stack (cons (cons (%car stack) (%car (%cdr stack))) (%cdr (%cdr stack)))))
            ((%fx= tag 2)
             (setq stack (cons (%raw-call %packed-integer
                                          (%raw-call %packed-word bytes i)
                                          (%raw-call %packed-word bytes (%fx+ i 4)))
                               stack)
                   i (%fx+ i 8)))
            ((%fx= tag 3)
             (let* ((n (%raw-call %packed-word bytes i)) (s (%make-string n)))
               (setq i (%fx+ i 4))
               (do ((j 0 (%fx+ j 1))) ((%fx= j n))
                 (%set-schar s j (schar bytes (%fx+ i j))))
               (setq stack (cons s stack) i (%fx+ i n))))
            (t (setq stack (cons (%raw-call %intern-for-load (%car stack) (%car (%cdr stack)))
                                 (%cdr (%cdr stack)))))))))

(%defun-raw %string-hash (s)
  "Compute the 24-bit rolling hash used to choose a package symbol bucket."
  (let ((n (%string-length s)) (i 0) (h 5381))
    (tagbody
     next
       (if (%fx< i n)
           (progn (setq h (logand (%fx+ (%fx* h 33) (char-code (schar s i))) 16777215))
                  (setq i (%fx+ i 1))
                  (go next))))
    h))

(%defun-raw %make-symbol-table ()
  "Allocate a vector of 512 empty symbol chains."
  (let ((v (%make-vector 512)) (i 0))
    (tagbody
     next
       (if (%fx< i 512) (progn (%svset v i nil) (setq i (%fx+ i 1)) (go next))))
    v))

(%defun-raw %table-find-cell (table name)
  "Return the bucket cell for NAME, so a cell holding CL:NIL differs from a miss."
  (let ((l (svref table (logand (%raw-call %string-hash name) 511))))
    (tagbody
     next
       (if l
           (if (%raw-call %raw-string= (%raw-call %raw-symbol-name (%car l)) name)
               nil
               (progn (setq l (%cdr l)) (go next)))))
    l))

(%defun-raw %table-add (table symbol)
  "Prepend SYMBOL to its hash bucket in TABLE and return SYMBOL."
  (let ((i (logand (%raw-call %string-hash (%raw-call %raw-symbol-name symbol)) 511)))
    (%svset table i (cons symbol (svref table i)))
    symbol))

(%defun-raw %table-remove (table symbol)
  "Remove all occurrences of SYMBOL from its bucket by identity and return SYMBOL."
  (let* ((i (logand (%raw-call %string-hash (%raw-call %raw-symbol-name symbol)) 511))
         (l (svref table i)) (result nil))
    (tagbody
     next
       (if l
           (progn (if (eq (%car l) symbol) nil (setq result (cons (%car l) result)))
                  (setq l (%cdr l))
                  (go next))))
    (%svset table i result)
    symbol))

(%defun-raw %raw-symbol-name (s)
  "Read the symbol name directly, handling NIL and T without accessing symbol slots."
  (if (eq s nil) "NIL" (if (eq s t) "T" (%symbol-ref s 3))))

(%defun-raw %registry ()
  "Return the package list from its static root, treating the initial fixnum as an empty registry."
  (let ((r (%static-ref #.(djos-constants:static-root :runtime-registry)))) (if (fixnum? r) nil r)))

(%defun-raw %package-named (name)
  "Find a package by primary name or nickname in the bootstrap registry."
  (let ((l (%raw-call %registry)) (found nil))
    (tagbody
     next
       (if l
           (let ((p (%car l)))
             (if (%raw-call %raw-string= (%object-ref p 1) name)
                 (setq found p)
                 (let ((n (%object-ref p 2)))
                   (tagbody
                    nick
                      (if n
                          (if (%raw-call %raw-string= (%car n) name)
                              (setq found p)
                              (progn (setq n (%cdr n)) (go nick)))))
                   (if found nil (progn (setq l (%cdr l)) (go next))))))))
    found))

(%defun-raw %raw-make-package (name)
  "Register a fresh package with separate internal and external tables; seed COMMON-LISP with NIL and T."
  (let ((p (%make-instance-object 9)))
    (setf (%object-ref p 0) 0)
    (setf (%object-ref p 1) name)
    (setf (%object-ref p 2) nil)
    (setf (%object-ref p 3) nil)
    (setf (%object-ref p 4) nil)
    (setf (%object-ref p 5) (%raw-call %make-symbol-table))
    (setf (%object-ref p 6) (%raw-call %make-symbol-table))
    (setf (%object-ref p 7) nil)
    (setf (%object-ref p 8) nil)
    (%static-set #.(djos-constants:static-root :runtime-registry) (cons p (%raw-call %registry)))
    (if (%raw-call %raw-string= name "COMMON-LISP")
        (progn (%raw-call %table-add (%object-ref p 6) nil)
               (%raw-call %table-add (%object-ref p 6) t)))
    p))

(%defun-raw %find-or-make-package (name)
  "Resolve NAME in the bootstrap registry, creating a package only on a miss."
  (let ((p (%raw-call %package-named name)))
    (if p p (%raw-call %raw-make-package name))))

(%defun-raw %raw-make-symbol (name)
  "Allocate an uninterned symbol with no value, function, properties or flags."
  (let ((s (%make-object #.(djos-constants:widetag :symbol) 6)))
    (%symbol-set s 0 (unbound-marker))
    (%symbol-set s 1 nil)
    (%symbol-set s 2 nil)
    (%symbol-set s 3 name)
    (%symbol-set s 4 nil)
    (%symbol-set s 5 0)
    s))

(%defun-raw %make-symbol-for-load (name)
  "Create a fresh uninterned symbol for a loader constant named NAME."
  (%raw-call %raw-make-symbol name))

;;; The symbol NAME of the package PACKAGE-NAME (made if need be), as the loader wants it: present
;;; in that package.  Keywords and symbols of COMMON-LISP are external.
(%defun-raw %intern-for-load (name package-name)
  "Ensure a symbol is present in the named package, creating the package when necessary."
  (let* ((p (%raw-call %find-or-make-package package-name))
         (found (%raw-call %table-find-cell (%object-ref p 6) name)))
    (if found
        (%car found)
        (let ((found (%raw-call %table-find-cell (%object-ref p 5) name)))
          (if found
              (%car found)
              (let ((s (%raw-call %raw-make-symbol name))
                    (keyword (%raw-call %raw-string= package-name "KEYWORD")))
                (%symbol-set s 4 p)
                (if keyword
                    (progn (%symbol-set s 0 s) (%symbol-set s 5 5)))
                (if (if keyword t (%raw-call %raw-string= package-name "COMMON-LISP"))
                    (%raw-call %table-add (%object-ref p 6) s)
                    (%raw-call %table-add (%object-ref p 5) s))
                s))))))

;;; ------------------------------------------------------------------------------------------
;;; From here on, ordinary functions (constants allowed).

;; Before the first DEFUN, install the primitive-only definition writer. Advice replaces
;; INSTALL-DEFINITION once the runtime has locks, without changing compiled call sites.
(%symbol-set 'publish-definition 1
             (function (named-lambda publish-definition (symbol function macro)
                         "Write the definition and macro flag directly, even during genesis."
                         (%symbol-set symbol 5 (if macro (logior (%symbol-ref symbol 5) 8)
                                                   (%fx-and (%symbol-ref symbol 5) -9)))
                         (%symbol-set symbol 1 function)
                         function)))
(%symbol-set 'install-definition 1 (%symbol-ref 'publish-definition 1))

(%symbol-set 'proclaim-special 1
             (function (named-lambda proclaim-special (s)
                         ;; NIL and T are static and have no slots to write
                         (if (if s (eq s t) t) (error "~S is a constant." s))
                         (%symbol-set s 5 (logior (%symbol-ref s 5) 2))
                         s)))

(%symbol-set 'proclaim-constant 1
             (function (named-lambda proclaim-constant (s)
                         (if (if s (eq s t) t) (error "~S is a constant." s))
                         (%symbol-set s 5 (logior (%symbol-ref s 5) 6))
                         s)))

;;; ---- serial output for genesis and diagnostics, independent of the warm modules

(defun uart-byte (byte)
  "Bound the wait for COM1 just as the kernel's emergency writer does."
  (let wait ((left 100000))
    (if (or (= left 0) (> (logand (%io-in8 #x3FD) #x20) 0))
        (%io-out8 #x3F8 byte)
        (wait (- left 1)))))

(defun console-block ()
  "Return the address of the console state in static space."
  (+ (static-space-base) #.(djos-constants:static-offset :console)))

(defun console-flags ()
  "Bits 0-2: UART, framebuffer, i8042. Bit 3 selects the text console rather than raw serial."
  (%mem-ref32 (+ (console-block) #.(djos-constants:console-offset :flags))))

(defun console-serial (byte flags)
  "If FLAGS indicate a UART, send BYTE to COM1, inserting CR before a bare LF."
  (when (= (logand flags 1) 1)
    (let ((last (+ (console-block) #.(djos-constants:console-offset :last-output))))
      (when (and (= byte 10) (not (= (%mem-ref8 last) 13))) (uart-byte 13))
      (%mem-set8 last byte)
      (uart-byte byte))))

(defun serial-flush (held)
  "Send COM1 the HELD bytes of the console block's :UART-LINE, and return 0, how many it holds then."
  (%uart-send (+ (console-block) #.(djos-constants:console-offset :uart-line)) held)
  0)

(defun serial-hold (byte held)
  "Put BYTE, after a CR if it is a bare LF, behind the HELD bytes of :UART-LINE, and return how many it holds then: none if
they had to be sent.  Everything held must be sent (SERIAL-FLUSH) before another thread may write."
  (let* ((block (console-block)) (line (+ block #.(djos-constants:console-offset :uart-line)))
         (last (+ block #.(djos-constants:console-offset :last-output))))
    (if (and (= byte 10) (not (= (%mem-ref8 last) 13)))
        (progn (%mem-set8 (+ line held) 13) (setq held (+ held 1))))
    (%mem-set8 (+ line held) byte)
    (%mem-set8 last byte)
    (if (< (+ held 2) #.djos-constants:+uart-line-bytes+) (+ held 1) (serial-flush (+ held 1)))))

(defun bootstrap-write-char (character)
  "Emit one diagnostic byte without allocating, even during image installation."
  (let ((byte (logand (char-code character) 255)) (flags (console-flags)))
    (if (= (logand flags 8) 0) (uart-byte byte) (console-serial byte flags)))
  character)

(defun bootstrap-write-string (s)
  "Emit simple string S as BOOTSTRAP-WRITE-CHAR does its characters, but many at once, and return S."
  (let ((n (%string-length s)) (i 0) (held 0) (flags (console-flags)))
    (tagbody
     next
       (if (%fx< i n)
           (progn (if (= (logand flags 9) 9)
                      (setq held (serial-hold (logand (char-code (schar s i)) 255) held))
                      (bootstrap-write-char (schar s i)))
                  (setq i (%fx+ i 1))
                  (go next))))
    (serial-flush held)
    s))

;;; ---- the error handler of the runtime routines (until the condition system replaces it)

(defun handle-runtime-error (code datum extra)
  "Print the error code and operands before the condition system is available."
  (bootstrap-write-string "CLC error ")
  (write-fixnum code)
  (bootstrap-write-string ": ")
  (early-print datum)
  (bootstrap-write-string " ")
  (early-print extra)
  (bootstrap-write-char #\Newline)
  (%halt))

(eval-when (:compile-toplevel) (proclaim '(inline widetag-is)))
(defun widetag-is (x widetag)
  "Test whether X is an other-pointer with the specified header tag."
  (if (other-pointer? x) (= (%widetag x) widetag) nil))

(defun early-print (x)
  "Write a diagnostic representation of X using only bootstrap primitives."
  ;; prints with primitives only: usable before the printer is loaded
  (if (fixnum? x)
      (write-fixnum x)
      (if (eq x nil)
          (bootstrap-write-string "NIL")
          (if (eq x t)
              (bootstrap-write-string "T")
              (if (widetag-is x #.(djos-constants:widetag :symbol))
                  (bootstrap-write-string (%symbol-ref x 3))
                  (if (widetag-is x #.(djos-constants:widetag :simple-base-string))
                      (progn (bootstrap-write-char #\") (bootstrap-write-string x) (bootstrap-write-char #\"))
                      (if (consp x)
                          (progn (bootstrap-write-char #\() (early-print (car x)) (bootstrap-write-string " ...)"))
                          (bootstrap-write-string "#<object>"))))))))

(%static-set #.(djos-constants:static-root :runtime-error) #'handle-runtime-error)

(defun write-fixnum (n)
  "Print N in decimal, including a minus sign for negative fixnums."
  (if (< n 0)
      (progn (bootstrap-write-char #\-) (%write-digits (- 0 n)))
      (%write-digits n)))

(defun %write-digits (n)
  "Emit the decimal digits of nonnegative fixnum N, most significant first."
  (multiple-value-bind (q r) (%fx-truncate n 10)
    (if (%fx= q 0) nil (%write-digits q))
    (bootstrap-write-char (code-char (%fx+ 48 r)))))

;;; ---- generic arithmetic (fixnums only so far)

(defun two-arg-+ (a b)
  "Report an unsupported + operation when the fixnum fast path fails during bootstrap."
  (arith-error a b))
(defun two-arg-- (a b)
  "Report an unsupported - operation when the fixnum fast path fails during bootstrap."
  (arith-error a b))
(defun two-arg-* (a b)
  "Report an unsupported * operation when the fixnum fast path fails during bootstrap."
  (arith-error a b))
(defun two-arg-< (a b)
  "Report an unsupported < operation when the fixnum fast path fails during bootstrap."
  (arith-error a b))
(defun two-arg-> (a b)
  "Report an unsupported > operation when the fixnum fast path fails during bootstrap."
  (arith-error a b))
(defun two-arg-<= (a b)
  "Report an unsupported <= operation when the fixnum fast path fails during bootstrap."
  (arith-error a b))
(defun two-arg->= (a b)
  "Report an unsupported >= operation when the fixnum fast path fails during bootstrap."
  (arith-error a b))
(defun two-arg-= (a b)
  "Report an unsupported = operation when the fixnum fast path fails during bootstrap."
  (arith-error a b))
(defun arith-error (a b)
  "Report bootstrap arithmetic error 100 with operands A and B."
  (handle-runtime-error 100 a b))

;;; ---- lambda-list support

(defun key-cell (keys key)
  "Return the tail of KEYS starting at the first occurrence of KEY, or NIL."
  (let ((found nil))
    (tagbody
     next
       (if keys
           (if (eq (car keys) key)
               (setq found keys)
               (progn (setq keys (cdr (cdr keys))) (go next)))))
    found))

(defun check-keys (keys allowed allow-other-keys)
  "Validate keyword pairs against ALLOWED, honoring the first :ALLOW-OTHER-KEYS value."
  ;; only the first :ALLOW-OTHER-KEYS argument counts (CLHS 3.4.1.4)
  (let ((l keys) (allow allow-other-keys) (seen nil))
    (tagbody
     scan
       (if l
           (progn (if (cdr l) nil (handle-runtime-error 101 keys nil))
                  (if (if (eq (car l) :allow-other-keys) (not seen) nil)
                      (progn (setq seen t) (if (car (cdr l)) (setq allow t))))
                  (setq l (cdr (cdr l)))
                  (go scan))))
    (if allow
        nil
        (let ((l keys))
          (tagbody
           next
             (if l
                 (progn (if (if (eq (car l) :allow-other-keys) t (memq (car l) allowed))
                            nil
                            (handle-runtime-error 102 (car l) allowed))
                        (setq l (cdr (cdr l)))
                        (go next))))
          nil))))

(defun memq (x l)
  "Return the first tail of L whose CAR is EQ to X, or NIL."
  (let ((found nil))
    (tagbody
     next
       (if l (if (eq (car l) x) (setq found l) (progn (setq l (cdr l)) (go next)))))
    found))

(defun destructure-pop (tail lambda-list)
  "Require a cons in TAIL for the next binding of LAMBDA-LIST and return that cons."
  (if (consp tail) tail (handle-runtime-error 103 tail lambda-list)))

(defun destructure-end (tail)
  "Report excess arguments if destructuring left a nonempty TAIL."
  (if tail (handle-runtime-error 104 tail nil) nil))

;;; Equality predicates.  EQL compares numbers of the same representation by value: bignums,
;;; ratios and complexes element by element, double-floats by their bits (stored as fixnum halves).


(defun eql-number? (x)
  "Test for numeric representations requiring a value comparison after EQ fails."
  (if (other-pointer? x)
      (let ((w (%widetag x)))
        (if (= w #.(djos-constants:widetag :bignum)) t
            (if (= w #.(djos-constants:widetag :ratio)) t
                (if (= w #.(djos-constants:widetag :double-float)) t
                    (= w #.(djos-constants:widetag :complex))))))
      nil))

(defun eql (x y)
  "Test identity or equal numeric value in the same representation."
  (if (eq x y)
      t
      (if (eql-number? x)
          (if (other-pointer? y)
              (if (= (%widetag x) (%widetag y))
                  (let ((n (%object-length x)))
                    (if (= n (%object-length y))
                        (let ((i 0) (same t))
                          (tagbody
                           next
                             (if (< i n)
                                 (if (eql (%object-ref x i) (%object-ref y i))
                                     (progn (setq i (+ i 1)) (go next))
                                     (setq same nil))))
                          same)
                        nil))
                  nil)
              nil)
          nil)))

(defun simple-string-equal (x y)
  "Compare two simple strings by length and case-sensitive character content."
  (let ((n (%string-length x)))
    (if (= n (%string-length y))
        (let ((i 0) (same t))
          (tagbody
           next
             (if (< i n)
                 (if (eq (schar x i) (schar y i))
                     (progn (setq i (+ i 1)) (go next))
                     (setq same nil))))
          same)
        nil)))

(defun equal (x y)
  "Compare cons trees recursively, using EQL, string comparison and the runtime equality hook.
Objects that are not EQ can be EQUAL only if both are conses or both are other-pointers, neither a
symbol: most mismatches end there, without a call."
  (if (eq x y)
      t
      (if (consp x)
          (if (consp y)
              (if (equal (car x) (car y)) (equal (cdr x) (cdr y)) nil)
              nil)
          (if (if (other-pointer? x) (other-pointer? y) nil)
              (let ((tag (%widetag x)) (other (%widetag y)))
                (if (if (= tag #.(djos-constants:widetag :symbol)) t (= other #.(djos-constants:widetag :symbol)))
                    nil
                    (if (if (= tag #.(djos-constants:widetag :simple-base-string))
                            (= other #.(djos-constants:widetag :simple-base-string))
                            nil)
                        (simple-string-equal x y)
                        (if (eql x y) t (equal-hook x y)))))
              nil))))

;;; Redefined once strings, bit-vectors and pathnames exist (non-simple strings and the rest).
(defun equal-hook (x y)
  "Return NIL for additional EQUAL cases until the sequence and pathname code is loaded."
  (declare (ignore x y)) nil)

;;; The test harness's report line, until the printer replaces it.
(defun report-test-values (id values)
  "Write the test identifier and an early representation of its values to the diagnostic stream."
  (bootstrap-write-string "CLC-TEST ")
  (write-fixnum id)
  (bootstrap-write-string " ")
  (early-print values)
  (bootstrap-write-char #\Newline))

(defun symbolp (x)
  "Test whether X is a symbol, including NIL and T."
  (if (eq x nil) t (if (eq x t) t (widetag-is x #.(djos-constants:widetag :symbol)))))

;;; Function objects for the operators the compiler open-codes (#'CAR, (APPLY #'CONS ...)).
(defun car (list)
  "Return the first element of LIST, or NIL for an empty list."
  (car list))
(defun cdr (list)
  "Return the tail of LIST, or NIL for an empty list."
  (cdr list))
(defun cons (a b)
  "Allocate a pair with A as its CAR and B as its CDR."
  (cons a b))
(defun rplaca (cons object)
  "Replace the CAR of CONS with OBJECT and return the modified cons."
  (rplaca cons object))
(defun rplacd (cons object)
  "Replace the CDR of CONS with OBJECT and return the modified cons."
  (rplacd cons object))
(defun eq (a b)
  "Test whether A and B are the same Lisp object."
  (eq a b))
(defun null (x)
  "Return T only when X is the empty list."
  (null x))
(defun not (x)
  "Return T for NIL and NIL for every true value."
  (not x))
(defun characterp (x)
  "Test whether X has the immediate character representation."
  (characterp x))
(defun functionp (x)
  "Test whether X is a function object rather than a name designating one."
  (functionp x))
(defun consp (x)
  "Test whether X is a cons cell, excluding NIL."
  (consp x))
(defun listp (x)
  "Test whether X is NIL or a cons without traversing its tail."
  (listp x))
(defun svref (vector index)
  "Read the zero-based element at INDEX in a simple vector."
  (svref vector index))
(defun schar (string index)
  "Read the zero-based character at INDEX in a simple string."
  (schar string index))
(defun char-code (character)
  "Return the integer code of CHARACTER."
  (char-code character))
(defun code-char (code)
  "Return the character represented by CODE, or NIL for an unsupported code."
  (code-char code))
(defun symbol-value (symbol)
  "Read the current dynamic value of SYMBOL, signaling an error if unbound."
  (symbol-value symbol))
(defun values (&rest values)
  "Return the supplied arguments as multiple values, including zero values."
  (%values-list values))
(defun values-list (list)
  "Return the elements of LIST as separate values in list order."
  (%values-list list))
