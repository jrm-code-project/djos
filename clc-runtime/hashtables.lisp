;;; -*- mode: lisp; -*-
;;; Hash tables (CLHS 18), SXHASH and EQUALP.
;;;
;;; Buckets are lists of (key . value) conses.  EQ and EQL tables hash heap objects by address,
;;; and the collector moves objects, so such a table remembers the collection count at which it
;;; was last hashed and rehashes itself when a collection has happened since (D38).

(in-package "DJOS-SYSTEM")

(defstruct (hash-table (:constructor %make-hash-table) (:copier nil) (:predicate hash-table-p))
  (test 'eql :read-only t)
  (test-function #'eql :read-only t)
  (hash-function nil :read-only t)
  (buckets (%make-vector 16))
  (count 0)
  (rehash-size 1.5)
  (rehash-threshold 1.0)
  (stamp -1)            ; GC count when hashed, or NIL if no key is hashed by address
  (weakness nil))

(defun make-hash-table (&key (test 'eql) (size 16) (rehash-size 1.5) (rehash-threshold 1.0) weakness synchronized)
  (declare (ignore synchronized))
  (let* ((name (cond ((or (eq test 'eq) (eq test #'eq)) 'eq)
                     ((or (eq test 'eql) (eq test #'eql)) 'eql)
                     ((or (eq test 'equal) (eq test #'equal)) 'equal)
                     ((or (eq test 'equalp) (eq test #'equalp)) 'equalp)
                     (t (error 'type-error :datum test :expected-type '(member eq eql equal equalp)))))
         (n (max 16 (%next-power-of-two (ceiling size 1)))))
    (%make-hash-table :test name
                      :test-function (case name (eq #'eq) (eql #'eql) (equal #'equal) (t #'equalp))
                      :hash-function (case name (eq #'%eq-hash) (eql #'%eql-hash) (equal #'%equal-hash) (t #'%equalp-hash))
                      :buckets (let ((v (%make-vector n))) (dotimes (i n v) (%svset v i nil)))
                      :rehash-size rehash-size :rehash-threshold rehash-threshold :weakness weakness)))

(defun %next-power-of-two (n) (let ((p 1)) (loop (when (>= p n) (return p)) (setq p (* p 2)))))

(defun hash-table-size (table) (%vector-length (hash-table-buckets table)))

;;; ---- hash functions: (values hash address-based-p)

(defun %eq-hash (x)
  (cond ((%fixnump x) (values (logand x 4611686018427387903) nil))
        ((characterp x) (values (char-code x) nil))
        ((null x) (values 17 nil))
        (t (values (%fx-ash (%address x) -4) t))))

(defun %eql-hash (x)
  (if (numberp x) (values (sxhash x) nil) (%eq-hash x)))

(defun %equal-hash (x)
  (cond ((or (consp x) (stringp x) (bit-vector-p x) (%pathname-object-p x)) (values (sxhash x) nil))
        (t (%eql-hash x))))

(defun %equalp-hash (x)
  (values (%equalp-sxhash x 4) nil))

(defun %mix (a b) (logand (+ (* a 31) b) 1073741823))

(defun sxhash (x)
  (%sxhash x 4))

(defun %sxhash (x depth)
  (cond ((%fixnump x) (logand x 1073741823))
        ((characterp x) (char-code x))
        ((symbolp x) (%string-sxhash (symbol-name x)))
        ((stringp x) (%string-sxhash x))
        ((consp x) (if (<= depth 0) 13 (%mix (%sxhash (car x) (- depth 1)) (%sxhash (cdr x) (- depth 1)))))
        ((integerp x) (logand x 1073741823))
        ((%ratiop x) (%mix (%sxhash (numerator x) 1) (%sxhash (denominator x) 1)))
        ((floatp x) (multiple-value-bind (negative biased mantissa) (%float-fields x)
                      (if (and (= biased 0) (= mantissa 0))
                          (if negative 7 5)
                          (%mix (%mix biased (logand mantissa 1073741823)) (if (%double-p x) 3 1)))))
        ((complexp x) (%mix (%sxhash (realpart x) 1) (%sxhash (imagpart x) 1)))
        ((bit-vector-p x) (let ((h (length x))) (dotimes (i (min 64 (length x)) h) (setq h (%mix h (aref x i))))))
        ((%pathname-object-p x) (%string-sxhash (namestring x)))
        (t 42)))

(defun %string-sxhash (s)
  (let ((h (length s)))
    (dotimes (i (length s) h) (setq h (%mix h (char-code (char s i)))))))

(defun %equalp-sxhash (x depth)
  (cond ((characterp x) (char-code (char-upcase x)))
        ;; = numbers hash alike: a complex with a zero imaginary part hashes as its real part
        ((and (complexp x) (zerop (imagpart x))) (%equalp-sxhash (realpart x) depth))
        ((numberp x) (if (complexp x)
                         (%mix (%equalp-sxhash (realpart x) 1) (%equalp-sxhash (imagpart x) 1))
                         (if (and (floatp x) (not (%float-finite-p x))) 99 (%sxhash (rational x) 2))))
        ((stringp x) (let ((h (length x))) (dotimes (i (length x) h) (setq h (%mix h (char-code (char-upcase (char x i))))))))
        ((consp x) (if (<= depth 0) 13 (%mix (%equalp-sxhash (car x) (- depth 1)) (%equalp-sxhash (cdr x) (- depth 1)))))
        ((arrayp x) (let ((h (array-rank x))) (dotimes (i (min 16 (array-total-size x)) h)
                                                (setq h (%mix h (if (<= depth 0) 1 (%equalp-sxhash (row-major-aref x i) (- depth 1))))))))
        ((%structure-p x) (%mix 77 (%sxhash (%structure-name x) 1)))
        ((hash-table-p x) (%mix 88 (hash-table-count x)))
        (t (%sxhash x depth))))

;;; ---- the table operations

(defun %check-table (table)
  (unless (hash-table-p table) (error 'type-error :datum table :expected-type 'hash-table))
  ;; an address-hashed table rehashes after a collection, again if one happens during the
  ;; rehash (it allocates)
  (loop (let ((stamp (hash-table-stamp table)))
          (if (and stamp (/= stamp (%gc-count)))
              (%rehash table (hash-table-size table))
              (return))))
  table)

(defun %bucket-index (table key)
  (multiple-value-bind (hash by-address) (funcall (hash-table-hash-function table) key)
    (when by-address (unless (hash-table-stamp table) (setf (hash-table-stamp table) -1)))
    (logand hash (- (hash-table-size table) 1))))

(defun %rehash (table size)
  (let ((old (hash-table-buckets table))
        (new (%make-vector size)))
    (dotimes (i size) (%svset new i nil))
    (setf (hash-table-buckets table) new)
    (setf (hash-table-stamp table) nil)
    (let ((count (%gc-count)))
      (dotimes (i (%vector-length old))
        (dolist (entry (svref old i))
          (let ((index (%bucket-index table (car entry))))
            (%svset new index (cons entry (svref new index))))))
      ;; NIL: no address-hashed key; otherwise the count the hashing is valid for
      (when (hash-table-stamp table)
        (setf (hash-table-stamp table) (if (= count (%gc-count)) count -1))))))

(defun %find-entry (table key)
  (let ((test (hash-table-test-function table)))
    (dolist (entry (svref (hash-table-buckets table) (%bucket-index table key)) nil)
      (when (funcall test key (car entry)) (return entry)))))

(defun %lookup (table key)
  ;; the entry of KEY.  The collection count is read before the table's stamp is checked, and
  ;; the search is made again when a collection happened between the two: it may have moved KEY
  ;; or the table's keys away from their buckets
  (unless (hash-table-p table) (error 'type-error :datum table :expected-type 'hash-table))
  (loop (let ((count (%gc-count)) (stamp (hash-table-stamp table)))
          (if (and stamp (/= stamp count))
              (%rehash table (hash-table-size table))
              (let ((entry (%find-entry table key)))
                (when (or entry (null stamp) (= count (%gc-count)))
                  (return entry)))))))

(defun gethash (key table &optional default)
  (let ((entry (%lookup table key)))
    (if entry (values (cdr entry) t) (values default nil))))

(defun %puthash (key table value)
  ;; (COUNT is read before the lookup: a collection anywhere from there on may have moved KEY)
  (let* ((count (%gc-count)) (entry (%lookup table key)))
    (if entry
        (rplacd entry value)
        (progn
          (when (> (+ (hash-table-count table) 1) (* (hash-table-size table) 2))
            (%rehash table (* 2 (hash-table-size table))))
          (let ((index (%bucket-index table key)) (buckets (hash-table-buckets table)))
            (%svset buckets index (cons (cons key value) (svref buckets index))))
          (setf (hash-table-count table) (+ (hash-table-count table) 1))
          (when (and (hash-table-stamp table) (/= count (%gc-count)))
            ;; a collection during the insertion may have invalidated the new key's hash
            (setf (hash-table-stamp table) -1))
          (when (eql (hash-table-stamp table) -1)
            (%rehash table (hash-table-size table)))))
    value))

(defun (setf gethash) (value key table &optional default)
  (declare (ignore default))
  (%puthash key table value))

(defun remhash (key table)
  (let ((entry (%lookup table key)))
    (when entry
      ;; (the entry's bucket, found without allocating after the lookup)
      (let ((index (%bucket-index table key)) (buckets (hash-table-buckets table)))
        (%svset buckets index (delete entry (svref buckets index) :test #'eq)))
      (setf (hash-table-count table) (- (hash-table-count table) 1))
      t)))

(defun clrhash (table)
  (%check-table table)
  (let ((buckets (hash-table-buckets table)))
    (dotimes (i (%vector-length buckets)) (%svset buckets i nil)))
  (setf (hash-table-count table) 0)
  table)

(defun %hash-table-alist (table)
  (%check-table table)
  (let ((result nil) (buckets (hash-table-buckets table)))
    (dotimes (i (%vector-length buckets) result)
      (dolist (entry (svref buckets i)) (push (cons (car entry) (cdr entry)) result)))))

(defun maphash (function table)
  (dolist (entry (%hash-table-alist table) nil)
    (funcall function (car entry) (cdr entry))))

(defun %hash-table-iterator (table)
  (let ((entries (%hash-table-alist table)))
    (lambda ()
      (if entries
          (let ((entry (pop entries))) (values t (car entry) (cdr entry)))
          nil))))

;;; ---- EQUALP

(defun equalp (x y)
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
              (= (hash-table-count x) (hash-table-count y))
              (eq (hash-table-test x) (hash-table-test y))
              (block compare
                (maphash (lambda (k v)
                           (multiple-value-bind (v2 found) (gethash k y)
                             (unless (and found (equalp v v2)) (return-from compare nil))))
                         x)
                t)))
        ((%structure-p x)
         (and (%structure-p y)
              (eq (%object-ref x 0) (%object-ref y 0))
              (dotimes (i (- (%object-length x) 1) t)
                (unless (equalp (%object-ref x (+ i 1)) (%object-ref y (+ i 1))) (return nil)))))
        ((%pathname-object-p x) (equal x y))
        (t nil)))
