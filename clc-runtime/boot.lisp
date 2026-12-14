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

(%defun-raw %string-hash (s)
  (let ((n (%string-length s)) (i 0) (h 5381))
    (tagbody
     next
       (if (%fx< i n)
           (progn (setq h (logand (%fx+ (%fx* h 33) (char-code (schar s i))) 16777215))
                  (setq i (%fx+ i 1))
                  (go next))))
    h))

(%defun-raw %make-symbol-table ()
  (let ((v (%make-vector 512)) (i 0))
    (tagbody
     next
       (if (%fx< i 512) (progn (%svset v i nil) (setq i (%fx+ i 1)) (go next))))
    v))

(%defun-raw %table-find (table name)
  (let ((l (svref table (logand (%raw-call %string-hash name) 511))) (found nil))
    (tagbody
     next
       (if l
           (if (%raw-call %raw-string= (%raw-call %raw-symbol-name (%car l)) name)
               (setq found (%car l))
               (progn (setq l (%cdr l)) (go next)))))
    found))

(%defun-raw %table-add (table symbol)
  (let ((i (logand (%raw-call %string-hash (%raw-call %raw-symbol-name symbol)) 511)))
    (%svset table i (cons symbol (svref table i)))
    symbol))

(%defun-raw %table-remove (table symbol)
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
  (if (eq s nil) "NIL" (if (eq s t) "T" (%symbol-ref s 3))))

(%defun-raw %registry ()
  (let ((r (%static-ref #.(djos-constants:static-root :runtime-registry)))) (if (%fixnump r) nil r)))

(%defun-raw %package-named (name)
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
  (let ((p (%make-instance-object 9)))
    (%object-set p 0 0)
    (%object-set p 1 name)
    (%object-set p 2 nil)
    (%object-set p 3 nil)
    (%object-set p 4 nil)
    (%object-set p 5 (%raw-call %make-symbol-table))
    (%object-set p 6 (%raw-call %make-symbol-table))
    (%object-set p 7 nil)
    (%object-set p 8 nil)
    (%static-set #.(djos-constants:static-root :runtime-registry) (cons p (%raw-call %registry)))
    (if (%raw-call %raw-string= name "COMMON-LISP")
        (progn (%raw-call %table-add (%object-ref p 6) nil)
               (%raw-call %table-add (%object-ref p 6) t)))
    p))

(%defun-raw %find-or-make-package (name)
  (let ((p (%raw-call %package-named name)))
    (if p p (%raw-call %raw-make-package name))))

(%defun-raw %raw-make-symbol (name)
  (let ((s (%make-object #.(djos-constants:widetag :symbol) 6)))
    (%symbol-set s 0 (%unbound-marker))
    (%symbol-set s 1 nil)
    (%symbol-set s 2 nil)
    (%symbol-set s 3 name)
    (%symbol-set s 4 nil)
    (%symbol-set s 5 0)
    s))

(%defun-raw %make-symbol-for-load (name)
  (%raw-call %raw-make-symbol name))

;;; The symbol NAME of the package PACKAGE-NAME (made if need be), as the loader wants it: present
;;; in that package.  Keywords and symbols of COMMON-LISP are external.
(%defun-raw %intern-for-load (name package-name)
  (let* ((p (%raw-call %find-or-make-package package-name))
         (found (%raw-call %table-find (%object-ref p 6) name)))
    (if found
        found
        (let ((found (%raw-call %table-find (%object-ref p 5) name)))
          (if found
              found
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

(%symbol-set '%proclaim-special 1
             (function (named-lambda %proclaim-special (s)
                         (%symbol-set s 5 (logior (%symbol-ref s 5) 2))
                         s)))

(%symbol-set '%proclaim-constant 1
             (function (named-lambda %proclaim-constant (s)
                         (%symbol-set s 5 (logior (%symbol-ref s 5) 6))
                         s)))

;;; ---- serial output for genesis and diagnostics, independent of the warm modules

(defun %uart-byte (byte)
  "Bound the wait for COM1 just as the kernel's emergency writer does."
  (let wait ((left 100000))
    (if (or (= left 0) (> (logand (%io-in8 #x3FD) #x20) 0))
        (%io-out8 #x3F8 byte)
        (wait (- left 1)))))

(defun %console-block () (+ (%static-base) #.(djos-constants:static-offset :console)))

(defun %console-flags ()
  "Bits 0-2: UART, framebuffer, i8042. Bit 3 selects the text console rather than raw serial."
  (%mem-ref32 (+ (%console-block) #.(djos-constants:console-offset :flags))))

(defun %console-serial (byte flags)
  (when (= (logand flags 1) 1)
    (let ((last (+ (%console-block) #.(djos-constants:console-offset :last-output))))
      (when (and (= byte 10) (not (= (%mem-ref8 last) 13))) (%uart-byte 13))
      (%mem-set8 last byte)
      (%uart-byte byte))))

(defun %write-char (character)
  "Emit one diagnostic byte without allocating, even during image installation."
  (let ((byte (logand (char-code character) 255)) (flags (%console-flags)))
    (if (= (logand flags 8) 0) (%uart-byte byte) (%console-serial byte flags)))
  character)

(defun %write-string (s)
  (let ((n (%string-length s)) (i 0))
    (tagbody
     next
       (if (%fx< i n) (progn (%write-char (schar s i)) (setq i (%fx+ i 1)) (go next))))
    s))

;;; ---- the error handler of the runtime routines (until the condition system replaces it)

(defun %runtime-error (code datum extra)
  (%write-string "CLC error ")
  (%write-fixnum code)
  (%write-string ": ")
  (%early-print datum)
  (%write-string " ")
  (%early-print extra)
  (%write-char #\Newline)
  (%halt))

(defun %widetag-is (x widetag) (if (%other-pointer-p x) (= (%widetag x) widetag) nil))

(defun %early-print (x)
  ;; prints with primitives only: usable before the printer is loaded
  (if (%fixnump x)
      (%write-fixnum x)
      (if (eq x nil)
          (%write-string "NIL")
          (if (eq x t)
              (%write-string "T")
              (if (%widetag-is x #.(djos-constants:widetag :symbol))
                  (%write-string (%symbol-ref x 3))
                  (if (%widetag-is x #.(djos-constants:widetag :simple-base-string))
                      (progn (%write-char #\") (%write-string x) (%write-char #\"))
                      (if (consp x)
                          (progn (%write-char #\() (%early-print (car x)) (%write-string " ...)"))
                          (%write-string "#<object>"))))))))

(%static-set #.(djos-constants:static-root :runtime-error) #'%runtime-error)

(defun %write-fixnum (n)
  (if (< n 0)
      (progn (%write-char #\-) (%write-digits (- 0 n)))
      (%write-digits n)))

(defun %write-digits (n)
  (multiple-value-bind (q r) (%fx-truncate n 10)
    (if (%fx= q 0) nil (%write-digits q))
    (%write-char (code-char (%fx+ 48 r)))))

;;; ---- generic arithmetic (fixnums only so far)

(defun %two-arg-+ (a b) (%arith-error a b))
(defun %two-arg-- (a b) (%arith-error a b))
(defun %two-arg-* (a b) (%arith-error a b))
(defun %two-arg-< (a b) (%arith-error a b))
(defun %two-arg-> (a b) (%arith-error a b))
(defun %two-arg-<= (a b) (%arith-error a b))
(defun %two-arg->= (a b) (%arith-error a b))
(defun %two-arg-= (a b) (%arith-error a b))
(defun %arith-error (a b) (%runtime-error 100 a b))

;;; ---- lambda-list support

(defun %key-cell (keys key)
  (let ((found nil))
    (tagbody
     next
       (if keys
           (if (eq (car keys) key)
               (setq found keys)
               (progn (setq keys (cdr (cdr keys))) (go next)))))
    found))

(defun %check-keys (keys allowed allow-other-keys)
  ;; only the first :ALLOW-OTHER-KEYS argument counts (CLHS 3.4.1.4)
  (let ((l keys) (allow allow-other-keys) (seen nil))
    (tagbody
     scan
       (if l
           (progn (if (cdr l) nil (%runtime-error 101 keys nil))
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
                 (progn (if (if (eq (car l) :allow-other-keys) t (%memq (car l) allowed))
                            nil
                            (%runtime-error 102 (car l) allowed))
                        (setq l (cdr (cdr l)))
                        (go next))))
          nil))))

(defun %memq (x l)
  (let ((found nil))
    (tagbody
     next
       (if l (if (eq (car l) x) (setq found l) (progn (setq l (cdr l)) (go next)))))
    found))

(defun %destructure-pop (tail lambda-list)
  (if (consp tail) tail (%runtime-error 103 tail lambda-list)))

(defun %destructure-end (tail)
  (if tail (%runtime-error 104 tail nil) nil))

;;; Equality predicates.  EQL compares numbers of the same representation by value: bignums,
;;; ratios and complexes element by element, double-floats by their bits (stored as fixnum halves).


(defun %eql-number-p (x)
  (if (%other-pointer-p x)
      (let ((w (%widetag x)))
        (if (= w #.(djos-constants:widetag :bignum)) t
            (if (= w #.(djos-constants:widetag :ratio)) t
                (if (= w #.(djos-constants:widetag :double-float)) t
                    (= w #.(djos-constants:widetag :complex))))))
      nil))

(defun eql (x y)
  (if (eq x y)
      t
      (if (%eql-number-p x)
          (if (%other-pointer-p y)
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

(defun %simple-string-equal (x y)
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
  (if (eql x y)
      t
      (if (consp x)
          (if (consp y)
              (if (equal (car x) (car y)) (equal (cdr x) (cdr y)) nil)
              nil)
          (if (%widetag-is x #.(djos-constants:widetag :simple-base-string))
              (if (%widetag-is y #.(djos-constants:widetag :simple-base-string))
                  (%simple-string-equal x y)
                  (%equal-hook x y))
              (%equal-hook x y)))))

;;; Redefined once strings, bit-vectors and pathnames exist (non-simple strings and the rest).
(defun %equal-hook (x y) (declare (ignore x y)) nil)

;;; The test harness's report line, until the printer replaces it.
(defun %report (id values)
  (%write-string "CLC-TEST ")
  (%write-fixnum id)
  (%write-string " ")
  (%early-print values)
  (%write-char #\Newline))

(defun symbolp (x)
  (if (eq x nil) t (if (eq x t) t (%widetag-is x #.(djos-constants:widetag :symbol)))))

;;; Function objects for the operators the compiler open-codes (#'CAR, (APPLY #'CONS ...)).
(defun car (list) (car list))
(defun cdr (list) (cdr list))
(defun cons (a b) (cons a b))
(defun rplaca (cons object) (rplaca cons object))
(defun rplacd (cons object) (rplacd cons object))
(defun eq (a b) (eq a b))
(defun null (x) (null x))
(defun not (x) (not x))
(defun characterp (x) (characterp x))
(defun functionp (x) (functionp x))
(defun consp (x) (consp x))
(defun listp (x) (listp x))
(defun svref (vector index) (svref vector index))
(defun schar (string index) (schar string index))
(defun char-code (character) (char-code character))
(defun code-char (code) (code-char code))
(defun symbol-value (symbol) (symbol-value symbol))
(defun values (&rest values) (%values-list values))
(defun values-list (list) (%values-list list))
