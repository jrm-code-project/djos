;;; -*- mode: lisp; -*-
;;; Unsigned integers packed into byte vectors: little-endian (on-disk formats, FASL frames, Linux
;;; structures) and big-endian (network order).  V is any vector of octets (AREF, so an octet vector
;;; or a general vector of integers 0-255), I the index of the field's first byte.  A reader returns
;;; the field as a non-negative integer; a writer stores the low bits of N (any integer: LDB takes
;;; them in two's complement) and returns N.  No bounds are checked beyond AREF's own.
;;;
;;; Portable Common Lisp: the host loads this file into DJOS-LFS, DJOS-NTFS and DJOS-SECURITY before
;;; lfs.lisp, ntfs.lisp and security.lisp (clc-lfs.lisp, clc-ntfs.lisp, clc-security.lisp).

(in-package "DJOS-SYSTEM")

;;; ---- sizes

(defun round-up (n alignment)
  "Return the smallest multiple of positive ALIGNMENT not less than N."
  (* alignment (ceiling n alignment)))

;;; ---- vectors and words

(defun zero-octets (n)
  "Return a fresh vector of N zero octets."
  (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun rotl32 (x n)
  "Rotates the 32-bit word X left by N bits (0 < N < 32)."
  (logand #xFFFFFFFF (logior (ash x n) (ash x (- n 32)))))

;;; ---- text

(defun ascii-octets (string)
  "The codes of STRING's characters, all below 256, as octets."
  (map '(vector (unsigned-byte 8)) #'char-code string))

(defun zero-terminated-string (v start &optional (end (length v)))
  "The string of the bytes of V from START up to a zero byte or END, as Latin-1 characters, and whether a zero byte
ended it."
  (let ((zero (position 0 v :start start :end end)))
    (values (map 'string #'code-char (subseq v start (or zero end))) (and zero t))))

;;; ---- little-endian

(defun u16 (v i)
  "The little-endian 16-bit unsigned integer at I of V."
  (+ (aref v i) (ash (aref v (+ i 1)) 8)))

(defun little-endian-u32 (v i)
  "The little-endian 32-bit unsigned integer at I of V."
  (+ (u16 v i) (ash (u16 v (+ i 2)) 16)))

(defun u48 (v i)
  "The little-endian 48-bit unsigned integer at I of V."
  (+ (little-endian-u32 v i) (ash (u16 v (+ i 4)) 32)))

(defun u64 (v i)
  "The little-endian 64-bit unsigned integer at I of V."
  (+ (little-endian-u32 v i) (ash (little-endian-u32 v (+ i 4)) 32)))

(defun put-u16 (v i n)
  "Stores the low 16 bits of N little-endian at I of V; returns N."
  (setf (aref v i) (ldb (byte 8 0) n) (aref v (+ i 1)) (ldb (byte 8 8) n))
  n)

(defun put-u32 (v i n)
  "Stores the low 32 bits of N little-endian at I of V; returns N."
  (put-u16 v i (ldb (byte 16 0) n))
  (put-u16 v (+ i 2) (ldb (byte 16 16) n))
  n)

(defun put-u64 (v i n)
  "Stores the low 64 bits of N little-endian at I of V; returns N."
  (put-u32 v i (ldb (byte 32 0) n))
  (put-u32 v (+ i 4) (ldb (byte 32 32) n))
  n)

;;; ---- big-endian (network order)

(defun be16 (v i)
  "The big-endian 16-bit unsigned integer at I of V."
  (+ (ash (aref v i) 8) (aref v (+ i 1))))

(defun be32 (v i)
  "The big-endian 32-bit unsigned integer at I of V."
  (+ (ash (be16 v i) 16) (be16 v (+ i 2))))

(defun octets-text (bytes start length)
  "The text in the LENGTH bytes of BYTES from START, up to its first zero."
  (let ((end (or (position 0 bytes :start start :end (+ start length)) (+ start length))))
    (map 'string #'code-char (subseq bytes start end))))

(defun be48 (v i)
  "The big-endian 48-bit unsigned integer at I of V."
  (+ (ash (be16 v i) 32) (be32 v (+ i 2))))

(defun put-be16 (v i n)
  "Stores the low 16 bits of N big-endian at I of V; returns N."
  (setf (aref v i) (ldb (byte 8 8) n) (aref v (+ i 1)) (ldb (byte 8 0) n))
  n)

(defun put-be32 (v i n)
  "Stores the low 32 bits of N big-endian at I of V; returns N."
  (put-be16 v i (ldb (byte 16 16) n))
  (put-be16 v (+ i 2) (ldb (byte 16 0) n))
  n)

(defun put-be48 (v i n)
  "Stores the low 48 bits of N big-endian at I of V; returns N."
  (put-be16 v i (ldb (byte 16 32) n))
  (put-be32 v (+ i 2) (ldb (byte 32 0) n))
  n)

(defun changed-blocks (old-size new-size prefix suffix block)
  "Where a file of OLD-SIZE bytes in blocks of BLOCK bytes changes when it becomes one of NEW-SIZE, the first PREFIX and
the last SUFFIX bytes staying the same (and not overlapping): the number of the first block that changes, then the end of
the changed blocks in the old file and in the new one.  The blocks after them can only be kept when their bytes move by
whole blocks."
  (let ((suffix (if (zerop (mod (- new-size old-size) block)) suffix 0)))
    (values (floor prefix block) (ceiling (- old-size suffix) block) (ceiling (- new-size suffix) block))))
