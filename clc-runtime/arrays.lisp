;;; -*- mode: lisp; -*-
;;; Arrays (CLHS 15).  Simple vectors of element type T are native simple-vectors; simple strings are
;;; native SIMPLE-BASE-STRINGs (element type BASE-CHAR, codes below 256, a byte each) or
;;; SIMPLE-CHARACTER-STRINGs (element type CHARACTER, a word each).  Every other array is an
;;; ARRAY-HEADER over a native vector holding its elements in row-major order (or displaced to
;;; another array, or to memory outside the heap, D240); specialised element types are recorded and checked, and
;;; stored in simple-vectors.

(in-package "DJOS-SYSTEM")

(defconstant array-rank-limit 8
  "Exclusive upper bound on the number of dimensions in an array.")
(defconstant array-dimension-limit 4611686018427387903
  "Exclusive upper bound on the length of any one array dimension.")
(defconstant array-total-size-limit 4611686018427387903
  "Exclusive upper bound on the product of an array's dimensions.")
(defconstant char-code-limit #x110000
  "One greater than the highest character code accepted by CODE-CHAR.")

(defun plain-matrix? (data dimensions)
  "Is an array over DATA, NIL if it is displaced, of two dimensions with its elements in a simple vector?"
  (and (widetag-is data #.(djos-constants:widetag :simple-vector))
       (consp dimensions) (consp (cdr dimensions)) (null (cdr (cdr dimensions)))))

(defstruct (array-header (:conc-name array-header/) (:predicate array-header?)
                         (:constructor make-array-header
                             (data dimensions fill-pointer element-type adjustable displaced-to displaced-offset
                              &aux (rows (if (plain-matrix? data dimensions) (car dimensions) 0))
                                   (columns (if (plain-matrix? data dimensions) (car (cdr dimensions)) 0)))))
  "Array header describing backing storage, shape, element type, fill pointer and displacement. ROWS and COLUMNS are the
dimensions of a PLAIN-MATRIX?, for compiled code, and 0 for any other array."
  data dimensions fill-pointer (element-type nil :read-only t) (adjustable nil :read-only t)
  displaced-to displaced-offset rows columns)
;; open-coded AREF with two subscripts recognizes a header by it, and knows the slots' places (D181,
;; *ARRAY-HEADER-SLOTS* in clc-prims.lisp)
(%static-set #.(djos-constants:static-root :array-layout) (find-layout 'array-header))

;; At compile time only: PROCLAIM (eval.lisp) does not exist yet when this file loads.
(eval-when (:compile-toplevel) (proclaim '(inline simple-vector-p)))
(defun simple-vector-p (x)
  "Test for a native simple vector of element type T."
  (widetag-is x #.(djos-constants:widetag :simple-vector)))
(defun simple-base-string? (x)
  "Test for a native string with one byte per character."
  (widetag-is x #.(djos-constants:widetag :simple-base-string)))
(defun simple-character-string? (x)
  "Test for a native string with one word per character."
  (widetag-is x #.(djos-constants:widetag :simple-character-string)))
(defun simple-string-representation? (x)
  "Recognize either native string representation, excluding array headers."
  (or (simple-base-string? x) (simple-character-string? x)))

(defun make-character-string (n)
  "Allocate a full-width string of N characters initialized to character code zero."
  (let ((s (%make-object #.(djos-constants:widetag :simple-character-string) n)) (zero (code-char 0)) (i 0))
    (do () ((>= i n) s) (%set-schar s i zero) (setq i (+ i 1)))))

(defun new-string (n element-type)
  "A simple string of N characters for elements of the (upgraded) ELEMENT-TYPE."
  (if (eq element-type 'base-char) (%make-string n) (make-character-string n)))
(defun arrayp (x)
  "Recognize native vectors, native strings and arrays represented by headers."
  (or (simple-vector-p x) (simple-string-representation? x) (array-header? x)))
(defun rank-one? (x)
  "Test whether the dimensions in array header X specify exactly one axis."
  (let ((d (array-header/dimensions x))) (and (consp d) (null (cdr d)))))
(defun vectorp (x)
  "Test whether X is an array of rank one, including strings and bit vectors."
  (or (simple-vector-p x) (simple-string-representation? x) (and (array-header? x) (rank-one? x))))
(defun stringp (x)
  "Test for a native string or a rank-one array with a character element type."
  (or (simple-string-representation? x)
      (and (array-header? x) (rank-one? x) (character-type? (array-header/element-type x)))))
(defun simple-string-p (x)
  "Test for a string without displacement, adjustability or a fill pointer."
  (or (simple-string-representation? x) (and (stringp x) (array-simple? x))))
(defun bit-vector-p (x)
  "Test whether X is a vector with upgraded element type BIT."
  (and (vectorp x) (eq (array-element-type x) 'bit)))
(defun simple-bit-vector-p (x)
  "Test for a bit vector without displacement, adjustability or a fill pointer."
  (and (bit-vector-p x) (array-header? x) (array-simple? x)))

(defun character-type? (type)
  "Recognize the character type names used for string elements."
  (member type '(character base-char standard-char extended-char)))

(defun array-simple? (a)
  "Check header A for the absence of a fill pointer, adjustability and displacement."
  (and (null (array-header/fill-pointer a)) (null (array-header/adjustable a)) (null (array-header/displaced-to a))))

(defun upgrade-element-type (type)
  "Choose a storage element type for TYPE, even during bootstrap before SUBTYPEP is available."
  ;; monotonic: a subtype upgrades to a subtype of what its supertype upgrades to
  ;; (NIL < BIT < (UNSIGNED-BYTE 8) < FIXNUM < T, and BASE-CHAR < CHARACTER < T)
  (cond ((eq type t) t)
        ((null type) nil)
        ((member type '(base-char standard-char)) 'base-char)
        ((member type '(character extended-char)) 'character)
        ((member type '(bit fixnum)) type)
        ((equal type '(unsigned-byte 8)) type)         ; the most frequent, without SUBTYPEP
        ((fboundp 'subtypep)
         (cond ((subtypep type nil) nil)
               ((subtypep type 'bit) 'bit)
               ((subtypep type '(unsigned-byte 8)) '(unsigned-byte 8))
               ((subtypep type 'fixnum) 'fixnum)
               ((subtypep type 'base-char) 'base-char)
               ((subtypep type 'character) 'character)
               (t t)))
        ((eq type 'bit) 'bit)
        ((and (consp type) (eq (car type) 'unsigned-byte)) (if (and (cdr type) (integerp (second type)) (<= (second type) 8)) '(unsigned-byte 8) t))
        ((and (consp type) (eq (car type) 'mod)) t)
        ((eq type 'fixnum) 'fixnum)
        (t t)))

(defun upgraded-array-element-type (type &optional environment)
  "Return the element type used to store array elements declared to have TYPE."
  (declare (ignore environment))
  (upgrade-element-type type))

(defun make-native (n element-type initial-element)
  "Allocate and initialize N elements of string, octet or general vector storage."
  (if (member element-type '(character base-char))
      (let ((s (new-string n element-type)))
        (when initial-element (dotimes (i n) (%set-schar s i initial-element)))
        s)
      (if (equal element-type '(unsigned-byte 8))
          ;; an octet vector: a byte per element (only ever the data of an ARRAY-HEADER)
          (let ((v (%make-octets n)))
            (unless (eql initial-element 0) (dotimes (i n) (%octet-set v i initial-element)))
            v)
      (let ((v (%make-vector n)))
        (dotimes (i n) (%svset v i initial-element))
        v))))

(defun octets? (x)
  "Identify the packed byte storage underlying an octet array."
  (widetag-is x #.(djos-constants:widetag :simple-array-unsigned-byte-8)))

(defun %string-data (v)
  "The simple string holding V's characters index for index, if V is a simple string or a character
array that is not displaced; NIL otherwise."
  (cond ((simple-string-representation? v) v)
        ((and (array-header? v) (null (array-header/displaced-to v)) (simple-string-representation? (array-header/data v))) (array-header/data v))
        (t nil)))

(defun %octet-data (v)
  "The octet vector holding V's elements index for index, if V is an (UNSIGNED-BYTE 8) array that is not
displaced; NIL otherwise.  Loops over it with %OCTET-REF and %OCTET-SET skip AREF's general path."
  (and (array-header? v) (null (array-header/displaced-to v))
       (let ((data (array-header/data v))) (and (octets? data) data))))

(defun default-array-element (type)
  "Choose character code zero, numeric zero or NIL for uninitialized elements of TYPE."
  (cond ((member type '(character base-char)) (code-char 0)) ((member type '(bit fixnum (unsigned-byte 8)) :test #'equal) 0) (t nil)))

;;; ---- arrays over memory (D240): DISPLACED-TO is an address, and the element type says how to read there

(defparameter *raw-element-sizes*
  '(((unsigned-byte 8) . 1) ((unsigned-byte 16) . 2) ((unsigned-byte 32) . 4) ((unsigned-byte 64) . 8)
    (single-float . 4) (double-float . 8) (fixnum . 8))
  "The element types of arrays displaced to an address, and their bytes. A FIXNUM is a signed 64-bit word without a tag.")

(defun element-byte-size (type)
  "The bytes an element of TYPE takes in memory, or NIL if no array over memory has such elements."
  (cdr (assoc type *raw-element-sizes* :test #'equal)))

(defun raw-element-type (type)
  "The type in *RAW-ELEMENT-SIZES* that TYPE is another name of. Upgrading it instead would change the size."
  (or (car (find-if (lambda (known) (and (subtypep type known) (subtypep known type))) *raw-element-sizes* :key #'car))
      (error "An array displaced to an address has elements of type ~{~S~^, ~}, not ~S." (mapcar #'car *raw-element-sizes*) type)))

(defun raw-element (type address)
  "The element of TYPE at ADDRESS."
  (case type
    (single-float (%make-single (%mem-ref32 address)))
    (double-float (make-double-from-halves (%mem-ref32 (+ address 4)) (%mem-ref32 address)))
    (fixnum (%mem-ref-word address))
    (t (case (second type)
         (8 (%mem-ref8 address))
         (16 (%mem-ref16 address))
         (32 (%mem-ref32 address))
         (t (%word address))))))               ; %MEM-REF-WORD would lose the top bit

(defun set-raw-element (type address value)
  "Store VALUE, which is of TYPE, at ADDRESS. What takes two 32-bit halves is stored low half first."
  (flet ((set-halves (high low) (%mem-set32 address low) (%mem-set32 (+ address 4) high)))
    (case type
      (single-float (%mem-set32 address (%single-bits value)))
      (double-float (set-halves (%object-ref value 0) (%object-ref value 1)))
      (fixnum (%mem-set-word address value))
      (t (case (second type)
           (8 (%mem-set8 address value))
           (16 (%mem-set16 address value))
           (32 (%mem-set32 address value))
           (t (set-halves (ash value -32) (logand value #xFFFFFFFF))))))))

(defun array-raw-address-p (a)
  "Is A an array displaced to an address, rather than to an array?"
  (and (array-header? a) (integerp (array-header/displaced-to a))))

(defun raw-element-address (a index)
  "The address of the element at the row-major INDEX of A, an ARRAY-RAW-ADDRESS-P. INDEX is not checked."
  (+ (array-header/displaced-to a)
     (* (+ index (array-header/displaced-offset a)) (element-byte-size (array-header/element-type a)))))

(defun array-raw-address (a)
  "The address of the first element of A if A is displaced to an address, its index offset included; else NIL, also for an
array displaced to such an array."
  (and (array-raw-address-p a) (raw-element-address a 0)))

(defun checked-element-address (a index)
  "RAW-ELEMENT-ADDRESS for an INDEX that may be out of range: memory has no length to check it against, as a vector has."
  (let ((total (fold-left #'* 1 (array-header/dimensions a))))
    (unless (and (fixnum? index) (<= 0 index) (< index total))
      (error 'type-error :datum index :expected-type `(integer 0 (,total))))
    (raw-element-address a index)))

(defun make-array (dimensions &key (element-type t) (initial-element nil initial-element-p)
                                (initial-contents nil initial-contents-p) adjustable fill-pointer
                                displaced-to (displaced-index-offset 0))
  "Create an array with the requested shape and upgraded element type, optionally sharing storage via DISPLACED-TO: an array,
or the address, a fixnum, of memory outside the heap (D240). The caller vouches that the memory is there as long as it is
used. Such an array keeps the ELEMENT-TYPE asked for, one of *RAW-ELEMENT-SIZES*."
  (let* ((dims (if (listp dimensions) dimensions (list dimensions)))
         (type (upgrade-element-type element-type))
         (total (let ((n 1))
                  (dolist (d dims n)
                    (unless (and (integerp d) (<= 0 d))
                      (error 'type-error :datum d :expected-type 'unsigned-byte))
                    (setq n (* n d)))))
         (initial (cond (initial-element-p initial-element)
                        ;; stored as T, but code that declares the elements floats expects one (D183)
                        ((member element-type '(single-float short-float)) 0.0)
                        ((member element-type '(double-float long-float)) 0d0)
                        (t (default-array-element type)))))
    (cond ((and (= (length dims) 1) (not adjustable) (not fill-pointer) (not displaced-to) (member type '(t character)))
           (let ((v (make-native total type initial)))
             (when initial-contents-p (fill-from-contents v dims initial-contents))
             v))
          ((integerp displaced-to)
           (let ((type (raw-element-type element-type)))
             ;; the memory primitives take fixnums
             (unless (fixnum? (+ displaced-to (* (+ displaced-index-offset total) (element-byte-size type))))
               (error 'type-error :datum displaced-to :expected-type 'fixnum))
             (make-array-header nil dims (fill-pointer-value fill-pointer dims) type adjustable displaced-to displaced-index-offset)))
          (displaced-to
           (make-array-header nil dims (fill-pointer-value fill-pointer dims) type adjustable (check-array displaced-to)
                              displaced-index-offset))
          (t (let ((data (make-native total type initial)))
               (let ((a (make-array-header data dims (fill-pointer-value fill-pointer dims) type adjustable nil 0)))
                 (when initial-contents-p (fill-from-contents a dims initial-contents))
                 a))))))

(defun fill-pointer-value (fill-pointer dims)
  "Interpret a fill pointer of T as the full vector dimension and leave other values unchanged."
  (cond ((eq fill-pointer t) (first dims)) (fill-pointer fill-pointer) (t nil)))

(defun fill-from-contents (array dims contents)
  "Walk one nested sequence per dimension and write its leaves into ARRAY in row-major order."
  (let ((index 0))
    (labels ((walk (dims contents)
               (if (null dims)
                   (progn (setf (row-major-aref array index) contents) (setq index (+ index 1)))
                   (map nil (lambda (c) (walk (cdr dims) c)) contents))))
      (walk dims contents))
    array))

(defun check-array (a)
  "Return A if it is an array, otherwise signal a type error."
  (if (arrayp a) a (error 'type-error :datum a :expected-type 'array)))

(defun array-dimensions (a)
  "Return a fresh list of axis sizes, ignoring any fill pointer."
  (cond ((array-header? a) (copy-list (array-header/dimensions a)))
        ((simple-vector-p a) (list (%vector-length a)))
        ((simple-string-representation? a) (list (%string-length a)))
        (t (check-array a))))
(defun array-dimension (a axis)
  "Return the size of the zero-based AXIS of A."
  (nth axis (array-dimensions a)))
(defun array-rank (a)
  "Return the number of dimensions of A."
  (length (array-dimensions a)))
(defun array-total-size (a)
  "Return the product of the dimensions of A, counting inactive vector elements too."
  (let ((n 1)) (dolist (d (array-dimensions a) n) (setq n (* n d)))))
(defun array-element-type (a)
  "Return the upgraded element type represented by A."
  (cond ((array-header? a) (array-header/element-type a))
        ((simple-base-string? a) 'base-char)
        ((simple-character-string? a) 'character)
        ((simple-vector-p a) t)
        (t (check-array a))))
(defun array-element-kind (a)
  "The element type by which type specifiers tell A from other arrays: upgraded as theirs are, also for an array over memory."
  (upgrade-element-type (array-element-type a)))
(defun adjustable-array-p (a)
  "Test whether ADJUST-ARRAY can change A in place."
  (check-array a) (and (array-header? a) (array-header/adjustable a) t))
(defun array-has-fill-pointer-p (a)
  "Test whether A has a fill pointer, including one currently set to zero."
  (check-array a) (and (array-header? a) (array-header/fill-pointer a) t))
(defun array-displacement (a)
  "Return the immediate backing array, or the address of memory, and the index offset, or NIL and zero for independent storage."
  (check-array a)
  (if (and (array-header? a) (array-header/displaced-to a))
      (values (array-header/displaced-to a) (array-header/displaced-offset a))
      (values nil 0)))
(defun fill-pointer (v)
  "Return the active length of V, signaling a type error if V lacks a fill pointer."
  (if (array-has-fill-pointer-p v)
      (array-header/fill-pointer v)
      (error 'type-error :datum v :expected-type '(and vector (satisfies array-has-fill-pointer-p)))))
(defun (setf fill-pointer) (value v)
  "Set the existing fill pointer of V to VALUE without resizing its storage."
  (fill-pointer v)
  (setf (array-header/fill-pointer v) value))

(defun array-in-bounds-p (a &rest subscripts)
  "Test whether SUBSCRIPTS supply one in-range integer for each dimension of A."
  (let ((dims (array-dimensions a)))
    (and (= (length subscripts) (length dims))
         (every (lambda (s d) (and (integerp s) (>= s 0) (< s d))) subscripts dims))))

(defun array-row-major-index (a &rest subscripts)
  "Validate SUBSCRIPTS and flatten them to a zero-based index with the last axis varying fastest."
  (let ((dims (array-dimensions a)) (index 0))
    (unless (= (length subscripts) (length dims))
      (error "Wrong number of subscripts ~S for ~S" subscripts a))
    (do ((ss subscripts (cdr ss)) (ds dims (cdr ds))) ((or (endp ss) (endp ds)))
      (let ((s (car ss)) (d (car ds)))
        (unless (and (integerp s) (>= s 0) (< s d))
          (error 'type-error :datum s :expected-type `(integer 0 (,d))))
        (setq index (+ (* index d) s))))
    index))

(defun row-major-aref (a index)
  "Read A at the linear row-major INDEX, following any displacement offsets."
  (cond ((simple-vector-p a) (svref a index))
        ((simple-string-representation? a) (schar a index))
        ((array-header? a)
         (let ((displaced-to (array-header/displaced-to a)) (data (array-header/data a)))
           (cond ((integerp displaced-to) (raw-element (array-header/element-type a) (checked-element-address a index)))
                 (displaced-to (row-major-aref displaced-to (+ index (array-header/displaced-offset a))))
                 ((simple-vector-p data) (svref data index))
                 ((octets? data) (%octet-ref data index))
                 (t (schar data index)))))
        (t (check-array a))))

(defun check-element (a value)
  "Return VALUE if it satisfies the element type recorded in header A, or signal a type error."
  (let ((type (array-header/element-type a)))
    (unless (or (eq type t)
                (case type
                  (character (characterp value))
                  (bit (or (eql value 0) (eql value 1)))
                  (fixnum (fixnum? value))
                  (t (typep value type))))
      (error 'type-error :datum value :expected-type type))
    value))

(defun (setf row-major-aref) (value a index)
  "Store VALUE at linear INDEX through any displacement chain and return VALUE."
  (cond ((simple-vector-p a) (%svset a index value))
        ((simple-string-representation? a) (%set-schar a index value))
        ((array-header? a)
         (check-element a value)
         (let ((displaced-to (array-header/displaced-to a)) (data (array-header/data a)))
           (cond ((integerp displaced-to)
                  (set-raw-element (array-header/element-type a) (checked-element-address a index) value))
                 (displaced-to (setf (row-major-aref displaced-to (+ index (array-header/displaced-offset a))) value))
                 ((simple-vector-p data) (%svset data index value))
                 ((octets? data) (%octet-set data index value))
                 (t (%set-schar data index value)))))
        (t (check-array a)))
  value)

;;; AREF with one subscript is open-coded for a simple vector and otherwise calls AREF1 or SET-AREF1
;;; (D177); with two, for a matrix over a simple vector, and otherwise calls AREF2 or SET-AREF2 (D181); AREF itself would make a list of them.

(defun aref1 (a i)
  "(AREF A I)."
  ;; straight to the data: no subscript list, no dispatch (an (UNSIGNED-BYTE 8) array is an
  ;; ARRAY-HEADER whose data is an octet vector); anything else, the general path
  (cond ((simple-vector-p a) (svref a i))
        ((array-header? a)
         (let ((dims (array-header/dimensions a)))
           (if (and (null (array-header/displaced-to a)) (consp dims) (null (cdr dims)) (integerp i) (>= i 0) (< i (car dims)))
               (let ((data (array-header/data a)))
                 (cond ((simple-vector-p data) (svref data i))
                       ((octets? data) (%octet-ref data i))
                       (t (schar data i))))
               (row-major-aref a (array-row-major-index a i)))))
        ((simple-string-representation? a) (schar a i))
        (t (row-major-aref a (array-row-major-index a i)))))

(defun set-aref1 (value a i)
  "(SETF (AREF A I) VALUE)."
  ;; out of range, the general path's error
  (cond ((and (simple-vector-p a) (integerp i) (>= i 0) (< i (%vector-length a)))
         (%svset a i value))
        ((and (array-header? a) (null (array-header/displaced-to a)))
         (let ((dims (array-header/dimensions a)) (data (array-header/data a)))
           (cond ((not (and (consp dims) (null (cdr dims)) (integerp i) (>= i 0) (< i (car dims))))
                  (setf (row-major-aref a (array-row-major-index a i)) value))
                 ((octets? data) (%octet-set data i value)) ; which checks the value
                 ((and (eq (array-header/element-type a) t) (simple-vector-p data)) (%svset data i value))
                 ((and (characterp value) (eq (array-header/element-type a) 'character) (simple-character-string? data))
                  (%set-schar data i value))
                 (t (setf (row-major-aref a i) value)))))
        ((and (simple-string-representation? a) (integerp i) (>= i 0) (< i (%string-length a)))
         (%set-schar a i value))
        (t (setf (row-major-aref a (array-row-major-index a i)) value)))
  value)

(defmacro with-matrix-element ((data index a i j) element general)
  "ELEMENT with DATA and INDEX bound to the storage of A and the row-major index of I and J there, if A
is an undisplaced two-dimensional array and the subscripts are in range; else GENERAL. A, I and J are
variables."
  `(if (and (array-header? ,a) (null (array-header/displaced-to ,a)) (fixnum? ,i) (fixnum? ,j))
       (let ((,data (array-header/data ,a)) (,index -1) (dims (array-header/dimensions ,a)))
         (if (and (consp dims) (consp (cdr dims)) (null (cdr (cdr dims))))
             (let ((columns (car (cdr dims))))
               (if (and (>= ,i 0) (< ,i (car dims)) (>= ,j 0) (< ,j columns))
                   (setq ,index (+ (* ,i columns) ,j))
                   nil))
             nil)
         (if (>= ,index 0) ,element ,general))
       ,general))

(defun aref2 (a i j)
  "(AREF A I J)."
  (with-matrix-element (data index a i j)
      (cond ((simple-vector-p data) (svref data index))
            ((octets? data) (%octet-ref data index))
            (t (schar data index)))
    (row-major-aref a (array-row-major-index a i j))))

(defun set-aref2 (value a i j)
  "(SETF (AREF A I J) VALUE)."
  (with-matrix-element (data index a i j)
      (if (and (eq (array-header/element-type a) t) (simple-vector-p data))
          (%svset data index value)
          (setf (row-major-aref a index) value))
    (setf (row-major-aref a (array-row-major-index a i j)) value))
  value)

(defun aref (a &optional (i nil i-p) &rest more)
  "Read A at the given subscripts, using vector capacity rather than active length."
  (if (and i-p (null more))
      (aref1 a i)
      (row-major-aref a (apply #'array-row-major-index a (if i-p (cons i more) '())))))

(defun (setf aref) (value a &optional (i nil i-p) &rest more)
  "Store and return VALUE at the given subscripts, regardless of any fill pointer."
  (if (and i-p (null more))
      (set-aref1 value a i)
      (setf (row-major-aref a (apply #'array-row-major-index a (if i-p (cons i more) '()))) value)))

(defun char (s i)
  "Read the character at zero-based index I of S, including beyond its active length."
  (if (simple-string-representation? s) (schar s i) (aref s i)))
(defun (setf char) (c s i)
  "Store C at character index I of S using array indexing."
  (setf (aref s i) c))
(defun (setf schar) (c s i)
  "Write C directly to simple string S at index I."
  (%set-schar s i c))
(defun (setf svref) (v s i)
  "Write V directly to simple vector S at index I."
  (%svset s i v))
(defun (setf %object-ref) (value object index)
  "Store and return VALUE. OBJECT must be vector-shaped and INDEX a valid fixnum payload index."
  (%object-set object index value))
(defun bit (a &rest subscripts)
  "Read a bit array element using one subscript per dimension."
  (apply #'aref a subscripts))
(defun sbit (a &rest subscripts)
  "Read a simple bit array element at SUBSCRIPTS via AREF."
  (apply #'aref a subscripts))
(defun (setf bit) (v a &rest subscripts)
  "Write V to the bit array element designated by SUBSCRIPTS and return V."
  (setf (row-major-aref a (apply #'array-row-major-index a subscripts)) v))
(defun (setf sbit) (v a &rest subscripts)
  "Set the designated simple bit array element to V using its row-major index."
  (setf (row-major-aref a (apply #'array-row-major-index a subscripts)) v))

(defun vector (&rest objects)
  "Construct a simple vector holding OBJECTS in argument order."
  (let ((v (%make-vector (length objects))) (i 0))
    (dolist (x objects v) (%svset v i x) (setq i (+ i 1)))))

(defun vector-push (x v)
  "Append X at the fill pointer and return its former index, or NIL if V is full."
  (let ((fp (fill-pointer v)))
    (if (< fp (array-dimension v 0))
        (progn (setf (row-major-aref v fp) x) (setf (array-header/fill-pointer v) (+ fp 1)) fp)
        nil)))

(defun vector-push-extend (x v &optional (extension 16))
  "Append X and return its index, growing a full adjustable V by at least EXTENSION slots."
  (if (and (array-header? v) (array-header/fill-pointer v) (null (array-header/displaced-to v)))
      ;; the usual case, read from the header's slots (FILL-POINTER and ARRAY-DIMENSION check and copy)
      (let ((fp (array-header/fill-pointer v)) (dim (car (array-header/dimensions v))))
        (when (>= fp dim)
          (adjust-array v (+ dim (max extension dim 1))))
        (setf (aref v fp) x)
        (setf (array-header/fill-pointer v) (+ fp 1))
        fp)
      (vector-push-extend-general x v extension)))

(defun vector-push-extend-general (x v extension)
  "Push X via row-major access for vectors that cannot use the direct storage path."
  (let ((fp (fill-pointer v)))
    (when (>= fp (array-dimension v 0))
      (adjust-array v (+ (array-dimension v 0) (max extension (array-dimension v 0) 1))))
    (setf (row-major-aref v fp) x)
    (setf (array-header/fill-pointer v) (+ fp 1))
    fp))

(defun vector-pop (v)
  "Decrement the fill pointer and return the last active element, or signal an error if V is empty."
  (let ((fp (fill-pointer v)))
    (when (= fp 0) (error "Vector ~S has no elements to pop." v))
    (setf (array-header/fill-pointer v) (- fp 1))
    (row-major-aref v (- fp 1))))

(defun adjust-array (array dimensions &key (element-type (array-element-type array))
                                        (initial-element nil initial-element-p)
                                        (initial-contents nil initial-contents-p)
                                        fill-pointer displaced-to (displaced-index-offset 0))
  "Resize ARRAY in place if adjustable, otherwise return a new array. By default copy elements at shared subscripts."
  (let* ((dims (if (listp dimensions) dimensions (list dimensions)))
         (new (apply #'make-array dims :element-type element-type
                     :displaced-to displaced-to :displaced-index-offset displaced-index-offset
                     (if initial-element-p (list :initial-element initial-element) '()))))
    (cond (initial-contents-p (fill-from-contents new dims initial-contents))
          ((not displaced-to)
           ;; copy the elements whose subscripts are valid in both
           (let ((old-dims (array-dimensions array)))
             (if (and (= (length old-dims) 1) (= (length dims) 1))
                 ;; a vector: by index, past any fill pointer (AREF's fast path; no subscript lists)
                 (dotimes (i (min (car old-dims) (car dims)))
                   (setf (aref new i) (aref array i)))
                 (labels ((copy (prefix old new-d)
                            (if (null old)
                                (setf (apply #'aref new (reverse prefix)) (apply #'aref array (reverse prefix)))
                                (dotimes (i (min (car old) (car new-d)))
                                  (copy (cons i prefix) (cdr old) (cdr new-d))))))
                   ;; an array of rank 0 has one element, which is copied too
                   (when (= (length old-dims) (length dims)) (copy nil old-dims dims)))))))
    (let ((fp (cond ((eq fill-pointer t) (first dims))
                    (fill-pointer fill-pointer)
                    ((array-has-fill-pointer-p array) (min (fill-pointer array) (first dims)))
                    (t nil))))
      ;; only an actually adjustable array changes in place; otherwise the result is new
      (if (and (array-header? array) (array-header/adjustable array))
          (progn
            ;; the element type stays, and would read memory at the wrong size
            (unless (or (not (array-raw-address-p new)) (equal (array-element-type new) (array-element-type array)))
              (error "An array with elements of type ~S cannot be displaced to an address as ~S."
                     (array-element-type array) (array-element-type new)))
            (setf (array-header/data array) (if (array-header? new) (array-header/data new) new)
                  (array-header/dimensions array) dims
                  (array-header/fill-pointer array) fp
                  (array-header/displaced-to array) (and (array-header? new) (array-header/displaced-to new))
                  (array-header/displaced-offset array) (if (array-header? new) (array-header/displaced-offset new) 0)
                  (array-header/rows array) (if (array-header? new) (array-header/rows new) 0)
                  (array-header/columns array) (if (array-header? new) (array-header/columns new) 0))
            array)
          (if fp
              (make-array-header (if (array-header? new) (array-header/data new) new) dims fp (array-element-type new) nil
                                  (and (array-header? new) (array-header/displaced-to new))
                                  (if (array-header? new) (array-header/displaced-offset new) 0))
              new)))))
