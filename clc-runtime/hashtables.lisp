;;; -*- mode: lisp; -*-
;;; Hash tables (CLHS 18), SXHASH and EQUALP.
;;;
;;; Bucket chains and insertion order are independent. EQ and EQL tables hash heap objects by address,
;;; and the collector moves objects, so such a table remembers the collection count at which it
;;; was last hashed and rehashes itself when a collection has happened since (D38).
;;;
;;; Threads share tables freely (D189).  Hashing, the equality tests and allocation, which may signal
;;; or never end, happen outside the kernel lock.  A search walks a bucket without it: an entry it
;;; finds was in the table during the call, and a miss counts only if no relinking (VERSION) and, for
;;; an address, no collection happened meanwhile.  Only the links change under the lock, once the
;;; same facts have been checked again.

(in-package "DJOS-SYSTEM")

(defstruct (hash-entry (:conc-name hash-entry/) (:copier nil) (:predicate hash-entry?)
                       (:constructor make-hash-entry (key value hash next)))
  "NEXT links a bucket. OLDER and NEWER link the table in insertion order across rehashes. HASH is
KEY's hash, or NIL if that depends on its address. A removed entry keeps NEXT and OLDER, so that a
search standing on it goes on."
  (key nil :read-only t) value (hash nil :read-only t) next older newer)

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
  (stamp nil)           ; GC count when hashed, or NIL if no key is hashed by address
  (version 0)           ; moves when entries change buckets; odd meanwhile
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

(defmacro with-table-section (&body body)
  "Run BODY, which changes a table's links, holding the kernel lock. BODY must not allocate, signal,
wait or call anything of the user's. The functions it enters do not look at the thread's stack limit,
so a stack or heap that is nearly exhausted is signalled after the section, never inside it (the
kernel has checked that 16 KiB of stack are left)."
  (let ((limit (gensym "LIMIT")))
    `(progn
       (%kernel-lock)
       (let ((,limit (%lap () (:rax :raw)
                       (mov :rax (@ (+ :r13 #.(djos-constants:thread-offset :stack-limit))))
                       (mov :qword (@ (+ :r13 #.(djos-constants:thread-offset :stack-limit))) 0))))
         (unwind-protect (progn ,@body)
           (%lap ((:rax ,limit :raw)) nil
             (mov (@ (+ :r13 #.(djos-constants:thread-offset :stack-limit))) :rax))
           (%kernel-unlock))))))

(defun check-hash-table (object)
  "Signal a TYPE-ERROR unless OBJECT is a hash table."
  (unless (hash-table-p object) (error 'type-error :datum object :expected-type 'hash-table)))

(defun %relink-table (table buckets)
  "Distribute TABLE's entries over the vector BUCKETS, whose contents do not matter. Call it only in a
table section: it changes links that searches follow, and VERSION tells them so."
  (let ((mask (- (%vector-length buckets) 1)) (count (gc-count)) (by-address nil))
    (setf (hash-table/version table) (+ (hash-table/version table) 1))
    (dotimes (i (+ mask 1)) (%svset buckets i nil))
    (setf (hash-table/buckets table) buckets)
    (do ((entry (hash-table/newest table) (hash-entry/older entry)))
        ((null entry))
      (let ((hash (hash-entry/hash entry)))
        (unless hash
          (setq by-address t)
          (setq hash (eq-hash (hash-entry/key entry))))
        (let ((index (logand hash mask)))
          (setf (hash-entry/next entry) (svref buckets index))
          (%svset buckets index entry))))
    (setf (hash-table/stamp table) (if by-address count nil))
    (setf (hash-table/version table) (+ (hash-table/version table) 1))))

(defun refresh-addresses (table)
  "Relink TABLE in place if a collection may have moved its address-hashed keys."
  (with-table-section
    (let ((stamp (hash-table/stamp table)))
      (when (and stamp (/= stamp (gc-count)))
        (%relink-table table (hash-table/buckets table))))))

(defun grow-table (table size)
  "Double TABLE's buckets unless another thread has changed their number from SIZE."
  (let ((buckets (%make-vector (* 2 size))))
    (with-table-section
      (when (= size (%vector-length (hash-table/buckets table)))
        (%relink-table table buckets)))))

(defun chain-entry (table key hash entry)
  "Return the first entry for KEY, whose stored hash is HASH, in the bucket chain from ENTRY, or NIL."
  (let ((test (hash-table/test-function table)))
    (do ((entry entry (hash-entry/next entry)))
        ((null entry) nil)
      (when (and (eq hash (hash-entry/hash entry))
                 (funcall test key (hash-entry/key entry)))
        (return entry)))))

(defun find-entry (table key)
  "Search TABLE without the lock. Return KEY's entry or NIL, its bucket index, the hash to store in an
entry for KEY (NIL if by address), and the table version, bucket head and GC count the search relied
on, by which INSERT-ENTRY and REMOVE-ENTRY see whether it still holds."
  ;; the version and the collection count are read before anything they vouch for
  (do () (nil)
    (let ((version (hash-table/version table)) (count (gc-count)))
      (if (oddp version)
          (with-table-section nil)      ; another CPU is relinking: wait until it is done
          (multiple-value-bind (hash by-address) (funcall (hash-table/hash-function table) key)
            (let ((stamp (hash-table/stamp table)))
              (if (and by-address stamp (/= stamp count))
                  (refresh-addresses table)
                  (let* ((buckets (hash-table/buckets table))
                         (index (logand hash (- (%vector-length buckets) 1)))
                         (head (svref buckets index))
                         (stored (if by-address nil hash))
                         (entry (chain-entry table key stored head)))
                    (when (or entry
                              (and (= version (hash-table/version table))
                                   (or stored (= count (gc-count)))))
                      (return (values entry index stored version head count)))))))))))

(defun insert-entry (table new index version count)
  "Link NEW, whose NEXT is the bucket head FIND-ENTRY saw, into bucket INDEX and return true, or return
NIL if the table has changed since in a way that matters."
  (with-table-section
    (let ((buckets (hash-table/buckets table)) (older (hash-table/newest table)))
      (when (and (= version (hash-table/version table))
                 (eq (hash-entry/next new) (svref buckets index))
                 (or (hash-entry/hash new) (= count (gc-count))))
        (unless (hash-entry/hash new) (setf (hash-table/stamp table) count))
        (setf (hash-entry/older new) older)
        (when older (setf (hash-entry/newer older) new))
        (setf (hash-table/newest table) new)
        (%svset buckets index new)
        (setf (hash-table/count table) (+ (hash-table/count table) 1))
        t))))

(defun remove-entry (table entry index version)
  "Unlink ENTRY from bucket INDEX. Return true, NIL if another thread has already removed it, or
:RETRY if the entries have changed buckets since FIND-ENTRY."
  (with-table-section
    (if (/= version (hash-table/version table))
        :retry
        (let ((buckets (hash-table/buckets table)))
          (do ((this (svref buckets index) (hash-entry/next this)) (previous nil this))
              ((null this) nil)
            (when (eq this entry)
              (let ((next (hash-entry/next entry))
                    (older (hash-entry/older entry)) (newer (hash-entry/newer entry)))
                (if previous (setf (hash-entry/next previous) next) (%svset buckets index next))
                (if newer (setf (hash-entry/older newer) older) (setf (hash-table/newest table) older))
                (when older (setf (hash-entry/newer older) newer))
                (setf (hash-table/count table) (- (hash-table/count table) 1))
                (return t))))))))

(defun gethash (key table &optional default)
  "Return the value for KEY and T if present, otherwise DEFAULT and NIL."
  ;; EQ keys are immutable in their entries, so a hit at the head of a bucket needs only word loads.
  (when (and (hash-table-p table)
             (or (eq (hash-table/test table) 'eq)
                 (and (fixnum? key) (eq (hash-table/test table) 'eql))))
    (let* ((buckets (hash-table/buckets table))
           (index (logand (eq-hash key) (1- (%vector-length buckets))))
           (entry (svref buckets index)))
      (when (and entry (eq key (hash-entry/key entry)))
        (return-from gethash (values (hash-entry/value entry) t)))))
  (check-hash-table table)
  (let ((entry (find-entry table key)))
    (if entry (values (hash-entry/value entry) t) (values default nil))))

(defun puthash (key table value)
  "Insert or update KEY, growing the buckets or repairing address hashes as needed. Return VALUE."
  (check-hash-table table)
  (do () (nil)
    (multiple-value-bind (entry index stored version head count) (find-entry table key)
      (let ((size (hash-table-size table)))
        (cond (entry (setf (hash-entry/value entry) value) (return value))
              ((> (+ (hash-table/count table) 1) (* size 2)) (grow-table table size))
              ((insert-entry table (make-hash-entry key value stored head) index version count)
               (return value)))))))

(defun (setf gethash) (value key table &optional default)
  "Associate KEY with VALUE in TABLE and return VALUE; DEFAULT does not affect assignment."
  (declare (ignore default))
  (puthash key table value))

(defun remhash (key table)
  "Remove the entry for KEY and return true if it was present."
  (check-hash-table table)
  (do () (nil)
    (multiple-value-bind (entry index stored version) (find-entry table key)
      (declare (ignore stored))
      (let ((removed (if entry (remove-entry table entry index version) nil)))
        (unless (eq removed :retry) (return removed))))))

(defun clrhash (table)
  "Remove all entries without shrinking the buckets and return TABLE."
  (check-hash-table table)
  (when (hash-table/newest table)
    (let* ((size (hash-table-size table)) (buckets (%make-vector size)))
      (with-table-section
        (setf (hash-table/newest table) nil (hash-table/count table) 0)
        (%relink-table table buckets))))
  table)

(defun hash-table-alist (table)
  "Copy TABLE's entries as fresh key-value conses in insertion order, independent of bucket layout.
The copy is made without the lock: an entry another thread adds or removes meanwhile may or may not be
in it, and every other entry is, once."
  (check-hash-table table)
  (do ((entry (hash-table/newest table) (hash-entry/older entry))
       (result nil (cons (cons (hash-entry/key entry) (hash-entry/value entry)) result)))
      ((null entry) result)))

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
