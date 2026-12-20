;;; -*- mode: lisp; -*-
;;; Hash tables (CLHS 18), SXHASH and EQUALP.
;;;
;;; Bucket chains and insertion order are independent. EQ and EQL tables hash heap objects by address,
;;; and the collector moves objects, so such a table remembers the collection count at which it
;;; was last hashed and rehashes itself when a collection has happened since (D38).

(in-package "DJOS-SYSTEM")

(defstruct (hash-entry (:conc-name hash-entry/) (:copier nil) (:predicate hash-entry?)
                       (:constructor make-hash-entry (key value next older)))
  "NEXT links a bucket. OLDER and NEWER link the table in insertion order across rehashes."
  (key nil :read-only t) value next older newer)

(defstruct (hash-table (:conc-name hash-table/)
                       (:constructor build-hash-table) (:copier nil) (:predicate hash-table-p))
  "Mutable key-to-value mapping with a fixed equality test and storage that grows on rehash."
  (test 'eql :read-only t)
  (test-function #'eql :read-only t)
  (hash-function nil :read-only t)
  (buckets (%make-vector 16))
  (count 0)
  (rehash-size 1.5 :read-only t)
  (rehash-threshold 1.0 :read-only t)
  (stamp -1)            ; GC count when hashed, or NIL if no key is hashed by address
  (weakness nil :read-only t)
  newest)

(defun hash-table-count (object) (hash-table/count object))

(defun hash-table-rehash-size (object) (hash-table/rehash-size object))

(defun hash-table-rehash-threshold (object) (hash-table/rehash-threshold object))

(defun hash-table-test (object) (hash-table/test object))

(defun make-hash-table (&key (test 'eql) (size 16) (rehash-size 1.5) (rehash-threshold 1.0) weakness synchronized)
  "Allocate an empty EQ, EQL, EQUAL or EQUALP table with at least SIZE buckets. Every table is synchronized, so SYNCHRONIZED changes nothing."
  (declare (ignore synchronized))
  (let* ((name (cond ((or (eq test 'eq) (eq test #'eq)) 'eq)
                     ((or (eq test 'eql) (eq test #'eql)) 'eql)
                     ((or (eq test 'equal) (eq test #'equal)) 'equal)
                     ((or (eq test 'equalp) (eq test #'equalp)) 'equalp)
                     (t (error 'type-error :datum test :expected-type '(member eq eql equal equalp)))))
         (n (max 16 (next-power-of-two (ceiling size 1)))))
    (build-hash-table :test name
                      :test-function (case name (eq #'eq) (eql #'eql) (equal #'equal) (t #'equalp))
                      :hash-function (case name (eq #'eq-hash) (eql #'eql-hash) (equal #'equal-hash) (t #'equalp-hash))
                      :buckets (let ((v (%make-vector n))) (dotimes (i n v) (%svset v i nil)))
                      :rehash-size rehash-size :rehash-threshold rehash-threshold :weakness weakness)))

(defun next-power-of-two (n)
  "Return the smallest positive power of two at least N, including 1."
  (do ((p 1 (* p 2))) ((>= p n) p)))

(defun hash-table-size (table)
  "Return the current number of buckets, not the number of entries."
  (%vector-length (hash-table/buckets table)))

;;; ---- hash functions: (values hash address-based-p)

(defun eq-hash (x)
  "Hash X for EQ and return a second value indicating whether the hash depends on its address."
  (cond ((fixnum? x) (values (logand x 4611686018427387903) nil))
        ((characterp x) (values (char-code x) nil))
        ((null x) (values 17 nil))
        (t (values (%fx-ash (%address x) -4) t))))

(defun eql-hash (x)
  "Hash numbers by value and other keys as for EQ, returning the address-dependence flag too."
  (if (numberp x) (values (sxhash x) nil) (eq-hash x)))

(defun equal-hash (x)
  "Use SXHASH for structural EQUAL keys and EQL hashing otherwise, reporting address dependence."
  (cond ((or (consp x) (stringp x) (bit-vector-p x) (pathname-object? x)) (values (sxhash x) nil))
        (t (eql-hash x))))

(defun equalp-hash (x)
  "Return a depth-limited EQUALP hash and NIL to indicate independence of object addresses."
  (values (equalp-sxhash x 4) nil))

(defun mix-hash (a b)
  "Combine A and B as a base-31 polynomial step, retaining the low 30 bits."
  (logand (+ (* a 31) b) 1073741823))

(defun sxhash (x)
  "Return a nonnegative structural hash of X with cons traversal limited to four levels."
  (compute-sxhash x 4))

(defun compute-sxhash (x depth)
  "Compute a value hash, using DEPTH to bound recursion into conses."
  (cond ((fixnum? x) (logand x 1073741823))
        ((characterp x) (char-code x))
        ((symbolp x) (string-sxhash (symbol-name x)))
        ((stringp x) (string-sxhash x))
        ((consp x) (if (<= depth 0) 13 (mix-hash (compute-sxhash (car x) (- depth 1)) (compute-sxhash (cdr x) (- depth 1)))))
        ((integerp x) (logand x 1073741823))
        ((ratio? x) (mix-hash (compute-sxhash (numerator x) 1) (compute-sxhash (denominator x) 1)))
        ((floatp x) (multiple-value-bind (negative biased mantissa) (float-fields x)
                      (if (and (= biased 0) (= mantissa 0))
                          (if negative 7 5)
                          (mix-hash (mix-hash biased (logand mantissa 1073741823)) (if (double? x) 3 1)))))
        ((complexp x) (mix-hash (compute-sxhash (realpart x) 1) (compute-sxhash (imagpart x) 1)))
        ((bit-vector-p x) (let ((h (length x))) (dotimes (i (min 64 (length x)) h) (setq h (mix-hash h (aref x i))))))
        ((pathname-object? x) (string-sxhash (namestring x)))
        (t 42)))

(defun string-sxhash (s)
  "Mix the length and successive character codes of S without case folding."
  (let ((h (length s)))
    (dotimes (i (length s) h) (setq h (mix-hash h (char-code (char s i)))))))

(defun equalp-sxhash (x depth)
  "Hash X with case folding, numeric normalization and bounded traversal of conses and arrays."
  (cond ((characterp x) (char-code (char-upcase x)))
        ;; = numbers hash alike: a complex with a zero imaginary part hashes as its real part
        ((and (complexp x) (zerop (imagpart x))) (equalp-sxhash (realpart x) depth))
        ((numberp x) (if (complexp x)
                         (mix-hash (equalp-sxhash (realpart x) 1) (equalp-sxhash (imagpart x) 1))
                         (if (and (floatp x) (not (float-finite? x))) 99 (compute-sxhash (rational x) 2))))
        ((vectorp x)
         (let ((h (length x)))
           (dotimes (i (min 16 (length x)) h)
             (setq h (mix-hash h (if (<= depth 0) 1 (equalp-sxhash (aref x i) (- depth 1))))))))
        ((consp x) (if (<= depth 0) 13 (mix-hash (equalp-sxhash (car x) (- depth 1)) (equalp-sxhash (cdr x) (- depth 1)))))
        ((arrayp x) (let ((h (array-rank x))) (dotimes (i (min 16 (array-total-size x)) h)
                                                (setq h (mix-hash h (if (<= depth 0) 1 (equalp-sxhash (row-major-aref x i) (- depth 1))))))))
        ((structure? x) (mix-hash 77 (compute-sxhash (structure-name x) 1)))
        ((hash-table-p x) (mix-hash 88 (hash-table/count x)))
        (t (compute-sxhash x depth))))

;;; ---- the table operations

(defmacro with-table-lock ((table) &body body)
  "Run BODY with the kernel lock held, so that no other thread sees TABLE half updated (the
lock is recursive, holds interrupts off and parks no thread).  TABLE is checked first: nothing
inside may signal a condition or wait, and the equality tests are the built-in ones."
  `(progn
     (unless (hash-table-p ,table) (error 'type-error :datum ,table :expected-type 'hash-table))
     (%kernel-lock)
     (unwind-protect (progn ,@body) (%kernel-unlock))))

(defun check-table (table)
  "Validate TABLE and rebuild stale address-based buckets until the GC stamp is current."
  (unless (hash-table-p table) (error 'type-error :datum table :expected-type 'hash-table))
  ;; an address-hashed table rehashes after a collection, again if one happens during the
  ;; rehash (it allocates)
  (do ((stamp (hash-table/stamp table) (hash-table/stamp table)))
      ((not (and stamp (/= stamp (gc-count)))))
    (rehash table (hash-table-size table)))
  table)

(defun bucket-index (table key)
  "Mask the hash of KEY to a bucket index and flag TABLE if the hash uses an address."
  (multiple-value-bind (hash by-address) (funcall (hash-table/hash-function table) key)
    (when by-address (unless (hash-table/stamp table) (setf (hash-table/stamp table) -1)))
    (logand hash (- (hash-table-size table) 1))))

(defun rehash (table size)
  "Redistribute existing entries into SIZE buckets and record whether GC invalidated the result."
  (let ((new (%make-vector size)))
    (dotimes (i size) (%svset new i nil))
    (setf (hash-table/buckets table) new)
    (setf (hash-table/stamp table) nil)
    (let ((count (gc-count)))
      (let next ((entry (hash-table/newest table)))
        (when entry
          (let ((index (bucket-index table (hash-entry/key entry))))
            (setf (hash-entry/next entry) (svref new index))
            (%svset new index entry))
          (next (hash-entry/older entry))))
      ;; NIL: no address-hashed key; otherwise the count the hashing is valid for
      (when (hash-table/stamp table)
        (setf (hash-table/stamp table) (if (= count (gc-count)) count -1))))))

(defun find-entry (table key)
  "Return KEY's entry and its bucket predecessor and index, or NIL on a miss."
  (let ((test (hash-table/test-function table)) (index (bucket-index table key)))
    (let next ((entry (svref (hash-table/buckets table) index)) (previous nil))
      (when entry
        (if (funcall test key (hash-entry/key entry))
            (values entry previous index)
            (next (hash-entry/next entry) entry))))))

(defun lookup-hash-entry (table key)
  "Return FIND-ENTRY's values, retrying a miss if GC may have moved address-hashed keys."
  ;; the entry of KEY.  The collection count is read before the table's stamp is checked, and
  ;; the search is made again when a collection happened between the two: it may have moved KEY
  ;; or the table's keys away from their buckets
  (unless (hash-table-p table) (error 'type-error :datum table :expected-type 'hash-table))
  (do ((count (gc-count) (gc-count)) (stamp (hash-table/stamp table) (hash-table/stamp table)))
      (nil)
    (if (and stamp (/= stamp count))
        (rehash table (hash-table-size table))
        (multiple-value-bind (entry previous index) (find-entry table key)
          (when (or entry (null stamp) (= count (gc-count)))
            (return (values entry previous index)))))))

(defun gethash (key table &optional default)
  "Return the value for KEY and T if present, otherwise DEFAULT and NIL."
  ;; EQ keys are immutable in their entries. On x86 a hit at the head
  ;; needs only ordered word loads: recheck both publications after reading
  ;; the value. Never follow a changing chain or infer absence without the
  ;; lock. In particular, a moved key can miss until the GC stamp is fixed.
  (when (and (hash-table-p table)
             (or (eq (hash-table/test table) 'eq)
                 (and (fixnum? key) (eq (hash-table/test table) 'eql))))
    (let* ((buckets (hash-table/buckets table))
           (index (logand (eq-hash key) (1- (%vector-length buckets))))
           (entry (svref buckets index)))
      (when (and entry (eq key (hash-entry/key entry)))
        (let ((value (hash-entry/value entry)))
          (when (and (eq entry (svref buckets index))
                     (eq buckets (hash-table/buckets table)))
            (return-from gethash (values value t)))))))
  (with-table-lock (table)
    (let ((entry (lookup-hash-entry table key)))
      (if entry (values (hash-entry/value entry) t) (values default nil)))))

(defun puthash (key table value)
  "Insert or update KEY, growing the buckets or repairing address hashes as needed. Return VALUE."
  ;; (COUNT is read before the lookup: a collection anywhere from there on may have moved KEY)
  (with-table-lock (table)
    (let* ((count (gc-count)) (entry (lookup-hash-entry table key)))
      (if entry
          (setf (hash-entry/value entry) value)
          (progn
            (when (> (+ (hash-table/count table) 1) (* (hash-table-size table) 2))
              (rehash table (* 2 (hash-table-size table))))
            (let* ((index (bucket-index table key)) (buckets (hash-table/buckets table))
                   (older (hash-table/newest table))
                   (new (make-hash-entry key value (svref buckets index) older)))
              (when older (setf (hash-entry/newer older) new))
              (setf (hash-table/newest table) new)
              (%svset buckets index new))
            (setf (hash-table/count table) (+ (hash-table/count table) 1))
            (when (and (hash-table/stamp table) (/= count (gc-count)))
              ;; a collection during the insertion may have invalidated the new key's hash
              (setf (hash-table/stamp table) -1))
            (when (eql (hash-table/stamp table) -1)
              (rehash table (hash-table-size table)))))
      value)))

(defun (setf gethash) (value key table &optional default)
  "Associate KEY with VALUE in TABLE and return VALUE; DEFAULT does not affect assignment."
  (declare (ignore default))
  (puthash key table value))

(defun remhash (key table)
  "Remove the entry for KEY and return true if it was present."
  (with-table-lock (table)
    (multiple-value-bind (entry previous index) (lookup-hash-entry table key)
      (when entry
        (if previous
            (setf (hash-entry/next previous) (hash-entry/next entry))
            (%svset (hash-table/buckets table) index (hash-entry/next entry)))
        (let ((older (hash-entry/older entry)) (newer (hash-entry/newer entry)))
          (if newer
              (setf (hash-entry/older newer) older)
              (setf (hash-table/newest table) older))
          (when older (setf (hash-entry/newer older) newer)))
        (setf (hash-table/count table) (- (hash-table/count table) 1))
        t))))

(defun clrhash (table)
  "Remove all entries without shrinking the buckets and return TABLE."
  (with-table-lock (table)
    (check-table table)
    (let ((buckets (hash-table/buckets table)))
      (dotimes (i (%vector-length buckets)) (%svset buckets i nil)))
    (setf (hash-table/count table) 0 (hash-table/newest table) nil)
    table))

(defun hash-table-alist (table)
  "Snapshot TABLE as fresh key-value conses in insertion order, independent of bucket layout."
  (with-table-lock (table)
    (let next ((entry (hash-table/newest table)) (result nil))
      (if entry
          (next (hash-entry/older entry)
                (cons (cons (hash-entry/key entry) (hash-entry/value entry)) result))
          result))))

(defun maphash (function table)
  "Call FUNCTION with each key and value from a snapshot of TABLE, then return NIL."
  (dolist (entry (hash-table-alist table) nil)
    (funcall function (car entry) (cdr entry))))

(defun hash-table-iterator (table)
  "Return a thunk yielding T, key and value for each snapshot entry, then NIL when exhausted."
  (let ((entries (hash-table-alist table)))
    (lambda ()
      (if entries
          (let ((entry (pop entries))) (values t (car entry) (cdr entry)))
          nil))))

;;; ---- EQUALP

(defun equalp (x y)
  "Compare recursively, ignoring character case and numeric type and comparing hash tables by mappings and test."
  (cond ((eq x y) t)
        ((characterp x) (and (characterp y) (char-equal x y)))
        ((numberp x) (and (numberp y) (= x y)))
        ((consp x) (and (consp y) (equalp (car x) (car y)) (equalp (cdr x) (cdr y))))
        ((arrayp x)
         (and (arrayp y)
              (if (vectorp x)
                  (and (vectorp y) (= (length x) (length y))
                       (dotimes (i (length x) t) (unless (equalp (aref x i) (aref y i)) (return nil))))
                  (and (equal (array-dimensions x) (array-dimensions y))
                       (dotimes (i (array-total-size x) t)
                         (unless (equalp (row-major-aref x i) (row-major-aref y i)) (return nil)))))))
        ((hash-table-p x)
         (and (hash-table-p y)
              (= (hash-table/count x) (hash-table/count y))
              (eq (hash-table/test x) (hash-table/test y))
              (block compare
                (maphash (lambda (k v)
                           (multiple-value-bind (v2 found) (gethash k y)
                             (unless (and found (equalp v v2)) (return-from compare nil))))
                         x)
                t)))
        ((structure? x)
         (and (structure? y)
              (eq (%object-ref x 0) (%object-ref y 0))
              (dotimes (i (- (%object-length x) 1) t)
                (unless (equalp (%object-ref x (+ i 1)) (%object-ref y (+ i 1))) (return nil)))))
        ((pathname-object? x) (equal x y))
        (t nil)))
