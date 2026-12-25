;;; -*- mode: lisp; -*-
;;;; crypto.lisp -- the primitives TLS needs (D152), in portable Common Lisp: SHA-1, SHA-256 (sha256.lisp),
;;;; SHA-384 and SHA-512, HMAC and HKDF, AES with GCM, ChaCha20 with Poly1305, X25519, the NIST curves P-256 and
;;;; P-384 for ECDH and ECDSA, and RSA's signatures (PKCS #1 v1.5 and PSS).  The host evaluates these forms in
;;;; DJOS-TLS and checks them against the standards' vectors and OpenSSL (clc/clc-tls.lisp).
;;;;
;;;; Words are fixnums: 32-bit ones throughout, a 64-bit one as two halves, field elements of X25519 as 16
;;;; limbs of 16 bits and Poly1305's as 5 of 26, so that nothing but the elliptic curves and RSA makes
;;;; bignums.  Their scalar multiplications are not constant-time: what they protect is a session's
;;;; ephemeral key and public signatures, but a timing channel is not ruled out.

(in-package "DJOS-SYSTEM")

;;; ---- octets

(defun concat-octets (&rest parts)
  "One octet vector of PARTS, octet vectors or lists of octets, in order."
  (let* ((total (let ((n 0)) (dolist (p parts n) (incf n (length p)))))
         (out (make-array total :element-type '(unsigned-byte 8))) (at 0))
    (dolist (p parts out)
      (replace out p :start1 at)
      (incf at (length p)))))

(defun octets-of-integer (n size)
  "The SIZE-octet big-endian form of the integer N."
  (let ((out (make-array size :element-type '(unsigned-byte 8) :initial-element 0)))
    (do ((i (1- size) (1- i)) (n n (ash n -8))) ((< i 0) out)
      (setf (aref out i) (logand n 255)))))

(defun integer-of-octets (octets &optional (start 0) (end (length octets)))
  "The big-endian unsigned integer of OCTETS from START to END."
  (let ((n 0))
    (do ((i start (1+ i))) ((>= i end) n)
      (setq n (logior (ash n 8) (aref octets i))))))

(defun octets-equal? (left right)
  "Whether the octet vectors LEFT and RIGHT are equal, looked at in a time that depends on their length only."
  (and (= (length left) (length right))
       (let ((d 0)) (dotimes (i (length left) (= d 0)) (setq d (logior d (logxor (aref left i) (aref right i))))))))

(defun xor-octets (left right)
  "A new vector of LEFT xor RIGHT, as long as LEFT."
  (let ((out (make-array (length left) :element-type '(unsigned-byte 8))))
    (dotimes (i (length left) out) (setf (aref out i) (logxor (aref left i) (aref right i))))))

(defmacro u32+ (&rest words)
  "The sum of 32-bit WORDS, modulo 2^32."
  `(logand #xFFFFFFFF (+ ,@words)))

(defun rotr32 (x n)
  "The 32-bit word X rotated right by N."
  (logand #xFFFFFFFF (logior (ash x (- n)) (ash x (- 32 n)))))

(defun rotl-32 (x n)
  "The 32-bit word X rotated left by N."
  (logand #xFFFFFFFF (logior (ash x n) (ash x (- n 32)))))

(defun md-pad (octets block-bytes length-bytes)
  "OCTETS padded for an MD hash: #x80, zeros, and the bit length big-endian in LENGTH-BYTES octets, to a
multiple of BLOCK-BYTES."
  (let* ((n (length octets))
         (padded (make-array (* block-bytes (ceiling (+ n 1 length-bytes) block-bytes)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace padded octets)
    (setf (aref padded n) #x80)
    (let ((bits (* 8 n)) (end (length padded)))
      (dotimes (k 8 padded) (setf (aref padded (- end 1 k)) (ldb (byte 8 (* 8 k)) bits))))))

;;; ---- SHA-1 (FIPS 180-4): old certificates' signatures

(defun sha1-octets (octets)
  "The 20-octet SHA-1 digest of OCTETS."
  (let ((padded (md-pad octets 64 8)) (w (make-array 80))
        (h0 #x67452301) (h1 #xEFCDAB89) (h2 #x98BADCFE) (h3 #x10325476) (h4 #xC3D2E1F0))
    (do ((chunk 0 (+ chunk 64))) ((>= chunk (length padded)))
      (dotimes (i 16) (setf (aref w i) (be32 padded (+ chunk (* 4 i)))))
      (do ((i 16 (1+ i))) ((>= i 80))
        (setf (aref w i) (rotl-32 (logxor (aref w (- i 3)) (aref w (- i 8)) (aref w (- i 14)) (aref w (- i 16))) 1)))
      (let ((a h0) (b h1) (c h2) (d h3) (e h4))
        (dotimes (i 80)
          (multiple-value-bind (f k)
              (cond ((< i 20) (values (logior (logand b c) (logand (logxor b #xFFFFFFFF) d)) #x5A827999))
                    ((< i 40) (values (logxor b c d) #x6ED9EBA1))
                    ((< i 60) (values (logior (logand b c) (logand b d) (logand c d)) #x8F1BBCDC))
                    (t (values (logxor b c d) #xCA62C1D6)))
            (let ((temp (u32+ (rotl-32 a 5) f e k (aref w i))))
              (setq e d d c c (rotl-32 b 30) b a a temp))))
        (setq h0 (u32+ h0 a) h1 (u32+ h1 b) h2 (u32+ h2 c) h3 (u32+ h3 d) h4 (u32+ h4 e))))
    (let ((out (make-array 20 :element-type '(unsigned-byte 8))))
      (mapc (lambda (h at) (put-be32 out at h)) (list h0 h1 h2 h3 h4) '(0 4 8 12 16))
      out)))

;;; ---- SHA-384 and SHA-512, their 64-bit words as two 32-bit halves

(defparameter *sha512-k*
  (coerce
   '(#x428a2f98d728ae22 #x7137449123ef65cd #xb5c0fbcfec4d3b2f #xe9b5dba58189dbbc #x3956c25bf348b538 #x59f111f1b605d019
     #x923f82a4af194f9b #xab1c5ed5da6d8118 #xd807aa98a3030242 #x12835b0145706fbe #x243185be4ee4b28c #x550c7dc3d5ffb4e2
     #x72be5d74f27b896f #x80deb1fe3b1696b1 #x9bdc06a725c71235 #xc19bf174cf692694 #xe49b69c19ef14ad2 #xefbe4786384f25e3
     #x0fc19dc68b8cd5b5 #x240ca1cc77ac9c65 #x2de92c6f592b0275 #x4a7484aa6ea6e483 #x5cb0a9dcbd41fbd4 #x76f988da831153b5
     #x983e5152ee66dfab #xa831c66d2db43210 #xb00327c898fb213f #xbf597fc7beef0ee4 #xc6e00bf33da88fc2 #xd5a79147930aa725
     #x06ca6351e003826f #x142929670a0e6e70 #x27b70a8546d22ffc #x2e1b21385c26c926 #x4d2c6dfc5ac42aed #x53380d139d95b3df
     #x650a73548baf63de #x766a0abb3c77b2a8 #x81c2c92e47edaee6 #x92722c851482353b #xa2bfe8a14cf10364 #xa81a664bbc423001
     #xc24b8b70d0f89791 #xc76c51a30654be30 #xd192e819d6ef5218 #xd69906245565a910 #xf40e35855771202a #x106aa07032bbd1b8
     #x19a4c116b8d2d0c8 #x1e376c085141ab53 #x2748774cdf8eeb99 #x34b0bcb5e19b48a8 #x391c0cb3c5c95a63 #x4ed8aa4ae3418acb
     #x5b9cca4f7763e373 #x682e6ff3d6b2b8a3 #x748f82ee5defb2fc #x78a5636f43172f60 #x84c87814a1f0ab72 #x8cc702081a6439ec
     #x90befffa23631e28 #xa4506cebde82bde9 #xbef9a3f7b2c67915 #xc67178f2e372532b #xca273eceea26619c #xd186b8c721c0c207
     #xeada7dd6cde0eb1e #xf57d4f7fee6ed178 #x06f067aa72176fba #x0a637dc5a2c898a6 #x113f9804bef90dae #x1b710b35131c471b
     #x28db77f523047d84 #x32caab7b40c72493 #x3c9ebe0a15c9bebc #x431d67c49c100d4c #x4cc5d4becb3e42b6 #x597f299cfc657e2a
     #x5fcb6fab3ad6faec #x6c44198c4a475817)
   'vector)
  "SHA-512's round constants.")

(defparameter *sha512-k-high* (map 'vector (lambda (k) (ash k -32)) *sha512-k*) "The constants' high halves.")
(defparameter *sha512-k-low* (map 'vector (lambda (k) (logand k #xFFFFFFFF)) *sha512-k*) "The constants' low halves.")

(defmacro rotr64-high (h l n)
  "The high half of the 64-bit word H:L rotated right by N (a constant)."
  (if (< n 32)
      `(logand #xFFFFFFFF (logior (ash ,h ,(- n)) (ash ,l ,(- 32 n))))
      `(logand #xFFFFFFFF (logior (ash ,l ,(- 32 n)) (ash ,h ,(- 64 n))))))
(defmacro rotr64-low (h l n)
  "The low half of the 64-bit word H:L rotated right by N (a constant)."
  (if (< n 32)
      `(logand #xFFFFFFFF (logior (ash ,l ,(- n)) (ash ,h ,(- 32 n))))
      `(logand #xFFFFFFFF (logior (ash ,h ,(- 32 n)) (ash ,l ,(- 64 n))))))

(defun sha512-blocks (padded state)
  "Run SHA-512's compression over PADDED, its 128-octet blocks, from STATE, a vector of the 8 words' halves (high,
low, ...), which is changed."
  (let ((wh (make-array 80)) (wl (make-array 80)) (kh *sha512-k-high*) (kl *sha512-k-low*))
    (do ((chunk 0 (+ chunk 128))) ((>= chunk (length padded)) state)
      (dotimes (i 16)
        (setf (aref wh i) (be32 padded (+ chunk (* 8 i))) (aref wl i) (be32 padded (+ chunk (* 8 i) 4))))
      (do ((i 16 (1+ i))) ((>= i 80))
        (let* ((h15 (aref wh (- i 15))) (l15 (aref wl (- i 15))) (h2 (aref wh (- i 2))) (l2 (aref wl (- i 2)))
               ;; sigma0 = rotr 1 ^ rotr 8 ^ shr 7; sigma1 = rotr 19 ^ rotr 61 ^ shr 6
               (s0h (logxor (rotr64-high h15 l15 1) (rotr64-high h15 l15 8) (ash h15 -7)))
               (s0l (logxor (rotr64-low h15 l15 1) (rotr64-low h15 l15 8) (logand #xFFFFFFFF (logior (ash l15 -7) (ash h15 25)))))
               (s1h (logxor (rotr64-high h2 l2 19) (rotr64-high h2 l2 61) (ash h2 -6)))
               (s1l (logxor (rotr64-low h2 l2 19) (rotr64-low h2 l2 61) (logand #xFFFFFFFF (logior (ash l2 -6) (ash h2 26)))))
               (low (+ s1l (aref wl (- i 7)) s0l (aref wl (- i 16)))))
          (setf (aref wl i) (logand low #xFFFFFFFF)
                (aref wh i) (logand #xFFFFFFFF (+ s1h (aref wh (- i 7)) s0h (aref wh (- i 16)) (ash low -32))))))
      (let ((ah (aref state 0)) (al (aref state 1)) (bh (aref state 2)) (bl (aref state 3))
            (ch (aref state 4)) (cl (aref state 5)) (dh (aref state 6)) (dl (aref state 7))
            (eh (aref state 8)) (el (aref state 9)) (fh (aref state 10)) (fl (aref state 11))
            (gh (aref state 12)) (gl (aref state 13)) (hh (aref state 14)) (hl (aref state 15)))
        (dotimes (i 80)
          (let* ((S1h (logxor (rotr64-high eh el 14) (rotr64-high eh el 18) (rotr64-high eh el 41)))
                 (S1l (logxor (rotr64-low eh el 14) (rotr64-low eh el 18) (rotr64-low eh el 41)))
                 (chh (logxor (logand eh fh) (logand (logxor eh #xFFFFFFFF) gh)))
                 (chl (logxor (logand el fl) (logand (logxor el #xFFFFFFFF) gl)))
                 (t1l (+ hl S1l chl (aref kl i) (aref wl i)))
                 (t1h (logand #xFFFFFFFF (+ hh S1h chh (aref kh i) (aref wh i) (ash t1l -32))))
                 (t1l (logand t1l #xFFFFFFFF))
                 (S0h (logxor (rotr64-high ah al 28) (rotr64-high ah al 34) (rotr64-high ah al 39)))
                 (S0l (logxor (rotr64-low ah al 28) (rotr64-low ah al 34) (rotr64-low ah al 39)))
                 (majh (logxor (logand ah bh) (logand ah ch) (logand bh ch)))
                 (majl (logxor (logand al bl) (logand al cl) (logand bl cl)))
                 (t2l (+ S0l majl))
                 (t2h (logand #xFFFFFFFF (+ S0h majh (ash t2l -32))))
                 (t2l (logand t2l #xFFFFFFFF)))
            (setq hh gh hl gl gh fh gl fl fh eh fl el)
            (let ((sum (+ dl t1l))) (setq el (logand sum #xFFFFFFFF) eh (logand #xFFFFFFFF (+ dh t1h (ash sum -32)))))
            (setq dh ch dl cl ch bh cl bl bh ah bl al)
            (let ((sum (+ t1l t2l))) (setq al (logand sum #xFFFFFFFF) ah (logand #xFFFFFFFF (+ t1h t2h (ash sum -32)))))))
        (mapc (lambda (k h l)
                (let ((sum (+ (aref state (1+ k)) l)))
                  (setf (aref state (1+ k)) (logand sum #xFFFFFFFF)
                        (aref state k) (logand #xFFFFFFFF (+ (aref state k) h (ash sum -32))))))
              '(0 2 4 6 8 10 12 14)
              (list ah bh ch dh eh fh gh hh)
              (list al bl cl dl el fl gl hl))))))

(defun sha512-family (octets initial size)
  "The SIZE-octet digest of OCTETS by SHA-512's compression from the 64-bit words INITIAL."
  (let ((state (make-array 16)))
    (mapc (lambda (word k) (setf (aref state k) (ash word -32) (aref state (1+ k)) (logand word #xFFFFFFFF)))
          initial '(0 2 4 6 8 10 12 14))
    (sha512-blocks (md-pad octets 128 16) state)
    (let ((out (make-array 64 :element-type '(unsigned-byte 8))))
      (dotimes (k 16) (put-be32 out (* 4 k) (aref state k)))
      (subseq out 0 size))))

(defun sha512-octets (octets)
  "The 64-octet SHA-512 digest of OCTETS."
  (sha512-family octets '(#x6a09e667f3bcc908 #xbb67ae8584caa73b #x3c6ef372fe94f82b #xa54ff53a5f1d36f1
                          #x510e527fade682d1 #x9b05688c2b3e6c1f #x1f83d9abfb41bd6b #x5be0cd19137e2179)
                 64))

(defun sha384-octets (octets)
  "The 48-octet SHA-384 digest of OCTETS."
  (sha512-family octets '(#xcbbb9d5dc1059ed8 #x629a292a367cd507 #x9159015a3070dd17 #x152fecd8f70e5939
                          #x67332667ffc00b31 #x8eb44a8768581511 #xdb0c2e0d64f98fa7 #x47b5481dbefa4fa4)
                 48))

;;; ---- hashes by name, HMAC and HKDF (RFC 2104, RFC 5869)

(defun hash-function (name)
  "The digest function of the hash NAME (:SHA1 :SHA256 :SHA384 :SHA512)."
  (ecase name (:sha1 #'sha1-octets) (:sha256 #'sha256-octets) (:sha384 #'sha384-octets) (:sha512 #'sha512-octets)))
(defun hash-size (name) "The digest's size of the hash NAME." (ecase name (:sha1 20) (:sha256 32) (:sha384 48) (:sha512 64)))
(defun hash-block-size (name) "The block size of the hash NAME." (ecase name ((:sha1 :sha256) 64) ((:sha384 :sha512) 128)))
(defun digest (name &rest parts) "The digest by the hash NAME of PARTS, one after another." (funcall (hash-function name) (apply #'concat-octets parts)))

(defun hmac (name key &rest parts)
  "HMAC with the hash NAME under KEY of PARTS, one after another."
  (let* ((block (hash-block-size name))
         (key (if (> (length key) block) (digest name key) key))
         (padded (concat-octets key (make-array (- block (length key)) :element-type '(unsigned-byte 8) :initial-element 0)))
         (inner (map '(vector (unsigned-byte 8)) (lambda (b) (logxor b #x36)) padded))
         (outer (map '(vector (unsigned-byte 8)) (lambda (b) (logxor b #x5C)) padded)))
    (digest name outer (apply #'digest name inner parts))))

(defun hkdf-extract (name salt key)
  "HKDF-Extract with the hash NAME: a pseudo-random key from SALT (NIL: zeros) and the input KEY."
  (hmac name (or salt (make-array (hash-size name) :element-type '(unsigned-byte 8) :initial-element 0)) key))

(defun hkdf-expand (name key info length)
  "HKDF-Expand with the hash NAME: LENGTH octets from the pseudo-random KEY and INFO."
  (let ((out '()) (previous (make-array 0 :element-type '(unsigned-byte 8))))
    (do ((counter 1 (1+ counter)) (have 0 (+ have (length previous)))) ((>= have length))
      (setq previous (hmac name key previous info (vector counter)))
      (push previous out))
    (subseq (apply #'concat-octets (nreverse out)) 0 length)))

;;; ---- AES (FIPS 197), encryption only, by T-tables

(defun aes-make-sbox ()
  "AES's S-box, computed: the inverse in GF(2^8), then the affine map."
  (let ((sbox (make-array 256)) (p 1) (q 1))
    (do () (nil)
      ;; p runs over the multiplicative group by 3, q over the inverses by 1/3
      (setq p (logand #xFF (logxor p (ash p 1) (if (logbitp 7 p) #x1B 0))))
      (setq q (logand #xFF (logxor q (ash q 1))))
      (setq q (logand #xFF (logxor q (ash q 2))))
      (setq q (logand #xFF (logxor q (ash q 4))))
      (when (logbitp 7 q) (setq q (logxor q #x09)))
      (let ((x (logxor q (logand #xFF (logior (ash q 1) (ash q -7))) (logand #xFF (logior (ash q 2) (ash q -6)))
                       (logand #xFF (logior (ash q 3) (ash q -5))) (logand #xFF (logior (ash q 4) (ash q -4))))))
        (setf (aref sbox p) (logxor x #x63)))
      (when (= p 1) (return)))
    (setf (aref sbox 0) #x63)
    sbox))

(defparameter *aes-sbox* (aes-make-sbox) "AES's S-box.")

(defun aes-xtime (b) "B times x in GF(2^8)." (logand #xFF (logxor (ash b 1) (if (logbitp 7 b) #x1B 0))))

(defparameter *aes-te*
  (let ((tables (vector (make-array 256) (make-array 256) (make-array 256) (make-array 256))))
    (dotimes (i 256 tables)
      (let* ((s (aref *aes-sbox* i)) (s2 (aes-xtime s)) (s3 (logxor s2 s))
             (word (logior (ash s2 24) (ash s 16) (ash s 8) s3)))
        (dotimes (k 4) (setf (aref (aref tables k) i) (rotr32 word (* 8 k)))))))
  "AES's four encryption tables: the S-box and MixColumns for each byte of a column.")

(defun aes-key-schedule (key)
  "The round keys of the 16- or 32-octet KEY, a vector of 32-bit words."
  (let* ((nk (floor (length key) 4)) (rounds (+ nk 6)) (total (* 4 (1+ rounds)))
         (w (make-array total)) (sbox *aes-sbox*) (rcon 1))
    (dotimes (i nk) (setf (aref w i) (be32 key (* 4 i))))
    (do ((i nk (1+ i))) ((>= i total) w)
      (let ((temp (aref w (1- i))))
        (flet ((sub (x) (logior (ash (aref sbox (ldb (byte 8 24) x)) 24) (ash (aref sbox (ldb (byte 8 16) x)) 16)
                                (ash (aref sbox (ldb (byte 8 8) x)) 8) (aref sbox (ldb (byte 8 0) x)))))
          (cond ((= (mod i nk) 0)
                 (setq temp (logxor (sub (rotl-32 temp 8)) (ash rcon 24)) rcon (aes-xtime rcon)))
                ((and (> nk 6) (= (mod i nk) 4)) (setq temp (sub temp)))))
        (setf (aref w i) (logxor (aref w (- i nk)) temp))))))

(defun aes-encrypt-block (schedule in in-start out out-start)
  "Encrypt the 16 octets of IN at IN-START under SCHEDULE into OUT at OUT-START."
  (let* ((te *aes-te*) (t0 (aref te 0)) (t1 (aref te 1)) (t2 (aref te 2)) (t3 (aref te 3)) (sbox *aes-sbox*)
         (rounds (1- (floor (length schedule) 4)))
         (s0 (logxor (be32 in in-start) (aref schedule 0))) (s1 (logxor (be32 in (+ in-start 4)) (aref schedule 1)))
         (s2 (logxor (be32 in (+ in-start 8)) (aref schedule 2))) (s3 (logxor (be32 in (+ in-start 12)) (aref schedule 3))))
    (do ((round 1 (1+ round))) ((>= round rounds))
      (let ((k (* 4 round)))
        (psetq s0 (logxor (aref t0 (ash s0 -24)) (aref t1 (ldb (byte 8 16) s1)) (aref t2 (ldb (byte 8 8) s2)) (aref t3 (logand s3 255)) (aref schedule k))
               s1 (logxor (aref t0 (ash s1 -24)) (aref t1 (ldb (byte 8 16) s2)) (aref t2 (ldb (byte 8 8) s3)) (aref t3 (logand s0 255)) (aref schedule (+ k 1)))
               s2 (logxor (aref t0 (ash s2 -24)) (aref t1 (ldb (byte 8 16) s3)) (aref t2 (ldb (byte 8 8) s0)) (aref t3 (logand s1 255)) (aref schedule (+ k 2)))
               s3 (logxor (aref t0 (ash s3 -24)) (aref t1 (ldb (byte 8 16) s0)) (aref t2 (ldb (byte 8 8) s1)) (aref t3 (logand s2 255)) (aref schedule (+ k 3))))))
    (let ((k (* 4 rounds)))
      (flet ((last-word (a b c d key)
               (logxor (logior (ash (aref sbox (ash a -24)) 24) (ash (aref sbox (ldb (byte 8 16) b)) 16)
                               (ash (aref sbox (ldb (byte 8 8) c)) 8) (aref sbox (logand d 255)))
                       key)))
        (put-be32 out out-start (last-word s0 s1 s2 s3 (aref schedule k)))
        (put-be32 out (+ out-start 4) (last-word s1 s2 s3 s0 (aref schedule (+ k 1))))
        (put-be32 out (+ out-start 8) (last-word s2 s3 s0 s1 (aref schedule (+ k 2))))
        (put-be32 out (+ out-start 12) (last-word s3 s0 s1 s2 (aref schedule (+ k 3))))))
    out))

;;; ---- GCM (NIST SP 800-38D): GHASH by 4-bit tables, the 128-bit values as four 32-bit words

(defparameter *gcm-last4* #(#x0000 #x1c20 #x3840 #x2460 #x7080 #x6ca0 #x48c0 #x54e0 #xe100 #xfd20 #xd940 #xc560 #x9180 #x8da0 #xa9c0 #xb5e0)
  "GHASH's reductions of the four bits shifted out.")

(defstruct (gcm (:conc-name gcm/) (:constructor %make-gcm (schedule table)) (:copier nil))
  "AES-GCM under one key: its round keys and GHASH's table of H's multiples, 16 entries of 4 words."
  (schedule nil :read-only t) (table nil :read-only t))

(defun make-gcm (key)
  "AES-GCM under the 16- or 32-octet KEY."
  (let* ((schedule (aes-key-schedule key))
         (h (aes-encrypt-block schedule (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0) 0
                               (make-array 16 :element-type '(unsigned-byte 8)) 0))
         (table (make-array 16)))
    (setf (aref table 0) (vector 0 0 0 0))
    (let ((v (vector (be32 h 0) (be32 h 4) (be32 h 8) (be32 h 12))))
      (setf (aref table 8) (copy-seq v))
      (dolist (i '(4 2 1))
        ;; v = v * x: shift right one bit, reduce by #xE1 in the top byte
        (let ((carry (logand (aref v 3) 1)))
          (setf (aref v 3) (logior (ash (aref v 3) -1) (ash (logand (aref v 2) 1) 31))
                (aref v 2) (logior (ash (aref v 2) -1) (ash (logand (aref v 1) 1) 31))
                (aref v 1) (logior (ash (aref v 1) -1) (ash (logand (aref v 0) 1) 31))
                (aref v 0) (logxor (ash (aref v 0) -1) (if (= carry 1) #xE1000000 0))))
        (setf (aref table i) (copy-seq v))))
    (dolist (i '(2 4 8))
      (do ((j 1 (1+ j))) ((>= j i))
        (setf (aref table (+ i j)) (map 'vector #'logxor (aref table i) (aref table j)))))
    (%make-gcm schedule table)))

(defun gcm-multiply (gcm x)
  "X, a vector of four words, times H, in place."
  (let* ((table (gcm/table gcm)) (last4 *gcm-last4*)
         (octets (make-array 16)))
    (dotimes (k 4) (let ((w (aref x k))) (dotimes (b 4) (setf (aref octets (+ (* 4 k) b)) (ldb (byte 8 (- 24 (* 8 b))) w)))))
    (let* ((first (aref table (logand (aref octets 15) 15)))
           (z0 (aref first 0)) (z1 (aref first 1)) (z2 (aref first 2)) (z3 (aref first 3)))
      (flet ((shift-in (nibble)
               (let ((rem (logand z3 15)) (entry (aref table nibble)))
                 (setq z3 (logxor (logior (ash z3 -4) (ash (logand z2 15) 28)) (aref entry 3))
                       z2 (logxor (logior (ash z2 -4) (ash (logand z1 15) 28)) (aref entry 2))
                       z1 (logxor (logior (ash z1 -4) (ash (logand z0 15) 28)) (aref entry 1))
                       z0 (logxor (ash z0 -4) (ash (aref last4 rem) 16) (aref entry 0))))))
        (do ((i 15 (1- i))) ((< i 0))
          (let ((b (aref octets i)))
            (unless (= i 15) (shift-in (logand b 15)))
            (shift-in (ash b -4)))))
      (setf (aref x 0) z0 (aref x 1) z1 (aref x 2) z2 (aref x 3) z3)
      x)))

(defun ghash-update (gcm y octets)
  "Absorb OCTETS, zero-padded to 16, into the GHASH state Y."
  (do ((at 0 (+ at 16))) ((>= at (length octets)) y)
    (let ((block (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
      (replace block octets :start2 at :end2 (min (length octets) (+ at 16)))
      (dotimes (k 4) (setf (aref y k) (logxor (aref y k) (be32 block (* 4 k)))))
      (gcm-multiply gcm y))))

(defun gcm-counter-crypt (gcm counter octets)
  "OCTETS xor the key stream of AES-CTR from the 16-octet COUNTER block, whose last word goes up by one a block."
  (let* ((out (make-array (length octets) :element-type '(unsigned-byte 8)))
         (stream (make-array 16 :element-type '(unsigned-byte 8)))
         (block (copy-seq counter)) (schedule (gcm/schedule gcm)))
    (do ((at 0 (+ at 16))) ((>= at (length octets)) out)
      (aes-encrypt-block schedule block 0 stream 0)
      (do ((i 0 (1+ i))) ((or (>= i 16) (>= (+ at i) (length octets))))
        (setf (aref out (+ at i)) (logxor (aref octets (+ at i)) (aref stream i))))
      (put-be32 block 12 (u32+ (be32 block 12) 1)))))

(defun gcm-tag (gcm j0 aad ciphertext)
  "The 16-octet tag of CIPHERTEXT and AAD under the pre-counter block J0."
  (let ((y (vector 0 0 0 0)) (lengths (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
    (ghash-update gcm y aad)
    (ghash-update gcm y ciphertext)
    (put-be32 lengths 4 (* 8 (length aad))) (put-be32 lengths 0 (ash (* 8 (length aad)) -32))
    (put-be32 lengths 12 (* 8 (length ciphertext))) (put-be32 lengths 8 (ash (* 8 (length ciphertext)) -32))
    (ghash-update gcm y lengths)
    (let ((s (make-array 16 :element-type '(unsigned-byte 8))) (e (make-array 16 :element-type '(unsigned-byte 8))))
      (dotimes (k 4) (put-be32 s (* 4 k) (aref y k)))
      (aes-encrypt-block (gcm/schedule gcm) j0 0 e 0)
      (xor-octets s e))))

(defun gcm-j0 (nonce)
  "The pre-counter block of a 12-octet NONCE."
  (let ((j0 (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace j0 nonce) (setf (aref j0 15) 1) j0))

(defun gcm-seal (gcm nonce aad plaintext)
  "PLAINTEXT encrypted under GCM with the 12-octet NONCE, its tag after it."
  (let* ((j0 (gcm-j0 nonce)) (counter (copy-seq j0)))
    (put-be32 counter 12 2)
    (let ((ciphertext (gcm-counter-crypt gcm counter plaintext)))
      (concat-octets ciphertext (gcm-tag gcm j0 aad ciphertext)))))

(defun gcm-open (gcm nonce aad sealed)
  "The plaintext of SEALED (ciphertext and tag) under GCM and NONCE, or NIL when its tag is wrong."
  (when (>= (length sealed) 16)
    (let* ((j0 (gcm-j0 nonce)) (counter (copy-seq j0))
           (ciphertext (subseq sealed 0 (- (length sealed) 16))))
      (put-be32 counter 12 2)
      (and (octets-equal? (gcm-tag gcm j0 aad ciphertext) (subseq sealed (- (length sealed) 16)))
           (gcm-counter-crypt gcm counter ciphertext)))))

;;; ---- ChaCha20 and Poly1305 (RFC 8439)

(defun chacha20-state (key counter nonce)
  "The 16-word ChaCha20 state for the 32-octet KEY, the block COUNTER and the 12-octet NONCE."
  (let ((s (make-array 16)))
    (setf (aref s 0) #x61707865 (aref s 1) #x3320646e (aref s 2) #x79622d32 (aref s 3) #x6b206574)
    (dotimes (i 8) (setf (aref s (+ 4 i)) (little-endian-u32 key (* 4 i))))
    (setf (aref s 12) counter)
    (dotimes (i 3) (setf (aref s (+ 13 i)) (little-endian-u32 nonce (* 4 i))))
    s))

(defun chacha20-key-block (state out)
  "The 64 octets of key stream of STATE, into OUT."
  (let ((x (copy-seq state)))
    (flet ((quarter (a b c d)
             (setf (aref x a) (u32+ (aref x a) (aref x b)) (aref x d) (rotl-32 (logxor (aref x d) (aref x a)) 16))
             (setf (aref x c) (u32+ (aref x c) (aref x d)) (aref x b) (rotl-32 (logxor (aref x b) (aref x c)) 12))
             (setf (aref x a) (u32+ (aref x a) (aref x b)) (aref x d) (rotl-32 (logxor (aref x d) (aref x a)) 8))
             (setf (aref x c) (u32+ (aref x c) (aref x d)) (aref x b) (rotl-32 (logxor (aref x b) (aref x c)) 7))))
      (dotimes (round 10)
        (quarter 0 4 8 12) (quarter 1 5 9 13) (quarter 2 6 10 14) (quarter 3 7 11 15)
        (quarter 0 5 10 15) (quarter 1 6 11 12) (quarter 2 7 8 13) (quarter 3 4 9 14)))
    (dotimes (i 16 out) (put-u32 out (* 4 i) (u32+ (aref x i) (aref state i))))))

(defun chacha20-crypt (key counter nonce octets)
  "OCTETS xor ChaCha20's key stream for KEY and NONCE from the block COUNTER."
  (let ((state (chacha20-state key counter nonce)) (stream (make-array 64 :element-type '(unsigned-byte 8)))
        (out (make-array (length octets) :element-type '(unsigned-byte 8))))
    (do ((at 0 (+ at 64))) ((>= at (length octets)) out)
      (chacha20-key-block state stream)
      (do ((i 0 (1+ i))) ((or (>= i 64) (>= (+ at i) (length octets))))
        (setf (aref out (+ at i)) (logxor (aref octets (+ at i)) (aref stream i))))
      (setf (aref state 12) (u32+ (aref state 12) 1)))))

(defun poly1305 (key message)
  "The 16-octet Poly1305 tag of MESSAGE under the 32-octet one-time KEY, in 26-bit limbs (poly1305-donna)."
  (let* ((r0 (logand (little-endian-u32 key 0) #x3ffffff))
         (r1 (logand (ash (little-endian-u32 key 3) -2) #x3ffff03))
         (r2 (logand (ash (little-endian-u32 key 6) -4) #x3ffc0ff))
         (r3 (logand (ash (little-endian-u32 key 9) -6) #x3f03fff))
         (r4 (logand (ash (little-endian-u32 key 12) -8) #x00fffff))
         (s1 (* r1 5)) (s2 (* r2 5)) (s3 (* r3 5)) (s4 (* r4 5))
         (h0 0) (h1 0) (h2 0) (h3 0) (h4 0)
         (block (make-array 17 :element-type '(unsigned-byte 8))))
    (do ((at 0 (+ at 16))) ((>= at (length message)))
      (let ((n (min 16 (- (length message) at))))
        (fill block 0)
        (replace block message :start2 at :end2 (+ at n))
        (setf (aref block n) 1)
        (incf h0 (logand (little-endian-u32 block 0) #x3ffffff))
        (incf h1 (logand (ash (little-endian-u32 block 3) -2) #x3ffffff))
        (incf h2 (logand (ash (little-endian-u32 block 6) -4) #x3ffffff))
        (incf h3 (logand (ash (little-endian-u32 block 9) -6) #x3ffffff))
        (incf h4 (logior (ash (little-endian-u32 block 12) -8) (ash (aref block 16) 24)))
        (let* ((d0 (+ (* h0 r0) (* h1 s4) (* h2 s3) (* h3 s2) (* h4 s1)))
               (d1 (+ (* h0 r1) (* h1 r0) (* h2 s4) (* h3 s3) (* h4 s2)))
               (d2 (+ (* h0 r2) (* h1 r1) (* h2 r0) (* h3 s4) (* h4 s3)))
               (d3 (+ (* h0 r3) (* h1 r2) (* h2 r1) (* h3 r0) (* h4 s4)))
               (d4 (+ (* h0 r4) (* h1 r3) (* h2 r2) (* h3 r1) (* h4 r0)))
               (c 0))
          (setq c (ash d0 -26) h0 (logand d0 #x3ffffff))
          (incf d1 c) (setq c (ash d1 -26) h1 (logand d1 #x3ffffff))
          (incf d2 c) (setq c (ash d2 -26) h2 (logand d2 #x3ffffff))
          (incf d3 c) (setq c (ash d3 -26) h3 (logand d3 #x3ffffff))
          (incf d4 c) (setq c (ash d4 -26) h4 (logand d4 #x3ffffff))
          (incf h0 (* c 5)) (setq c (ash h0 -26) h0 (logand h0 #x3ffffff))
          (incf h1 c))))
    ;; the full reduction, then plus s
    (let ((h (+ h0 (ash h1 26) (ash h2 52) (ash h3 78) (ash h4 104))) (p (- (ash 1 130) 5)))
      (setq h (mod h p))
      (octets-of-integer-le (logand (+ h (integer-of-octets-le key 16 32)) (1- (ash 1 128))) 16))))

(defun integer-of-octets-le (octets &optional (start 0) (end (length octets)))
  "The little-endian unsigned integer of OCTETS from START to END."
  (let ((n 0))
    (do ((i (1- end) (1- i))) ((< i start) n)
      (setq n (logior (ash n 8) (aref octets i))))))

(defun octets-of-integer-le (n size)
  "The SIZE-octet little-endian form of the integer N."
  (let ((out (make-array size :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (i size out) (setf (aref out i) (ldb (byte 8 (* 8 i)) n)))))

(defun chacha20-poly1305-mac-data (aad ciphertext)
  "What Poly1305 takes for an AEAD: AAD and CIPHERTEXT each padded to 16, then their lengths."
  (flet ((pad (n) (make-array (mod (- 16 (mod n 16)) 16) :element-type '(unsigned-byte 8) :initial-element 0)))
    (concat-octets aad (pad (length aad)) ciphertext (pad (length ciphertext))
                   (octets-of-integer-le (length aad) 8) (octets-of-integer-le (length ciphertext) 8))))

(defun chacha20-poly1305-seal (key nonce aad plaintext)
  "PLAINTEXT encrypted by ChaCha20-Poly1305 under KEY and the 12-octet NONCE, its tag after it."
  (let* ((one-time (chacha20-crypt key 0 nonce (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
         (ciphertext (chacha20-crypt key 1 nonce plaintext)))
    (concat-octets ciphertext (poly1305 one-time (chacha20-poly1305-mac-data aad ciphertext)))))

(defun chacha20-poly1305-open (key nonce aad sealed)
  "The plaintext of SEALED under KEY and NONCE, or NIL when its tag is wrong."
  (when (>= (length sealed) 16)
    (let* ((one-time (chacha20-crypt key 0 nonce (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
           (ciphertext (subseq sealed 0 (- (length sealed) 16))))
      (and (octets-equal? (poly1305 one-time (chacha20-poly1305-mac-data aad ciphertext)) (subseq sealed (- (length sealed) 16)))
           (chacha20-crypt key 1 nonce ciphertext)))))

;;; ---- X25519 (RFC 7748), in 16 limbs of 16 bits as TweetNaCl has it

(defun gf (&optional (k 0)) "A field element of X25519 whose value is K, a small integer." (let ((g (make-array 16 :initial-element 0))) (setf (aref g 0) k) g))

(defun gf-carry (o)
  "Bring the limbs of O back to 16 bits, folding the top's carry times 38 into the bottom."
  (dotimes (i 16 o)
    (incf (aref o i) 65536)
    (let ((c (ash (aref o i) -16)))
      (if (< i 15)
          (incf (aref o (1+ i)) (1- c))
          (incf (aref o 0) (* 38 (1- c))))
      (decf (aref o i) (ash c 16)))))

(defun gf-add (a b) "A + B." (let ((o (gf))) (dotimes (i 16 o) (setf (aref o i) (+ (aref a i) (aref b i))))))
(defun gf-subtract (a b) "A - B." (let ((o (gf))) (dotimes (i 16 o) (setf (aref o i) (- (aref a i) (aref b i))))))

(defun gf-multiply (a b)
  "A × B."
  (let ((tt (make-array 31 :initial-element 0)) (o (gf)))
    (dotimes (i 16)
      (let ((ai (aref a i)))
        (dotimes (j 16) (incf (aref tt (+ i j)) (* ai (aref b j))))))
    (dotimes (i 15) (incf (aref tt i) (* 38 (aref tt (+ i 16)))))
    (dotimes (i 16) (setf (aref o i) (aref tt i)))
    (gf-carry o) (gf-carry o)))

(defun gf-invert (a)
  "1/A: A to the power p - 2."
  (let ((c (copy-seq a)))
    (do ((k 253 (1- k))) ((< k 0) c)
      (setq c (gf-multiply c c))
      (unless (or (= k 2) (= k 4)) (setq c (gf-multiply c a))))))

(defun gf-swap (p q bit)
  "Swap the limbs of P and Q when BIT is 1, without a branch on it."
  (let ((mask (- bit)))
    (dotimes (i 16)
      (let ((x (logand mask (logxor (aref p i) (aref q i)))))
        (setf (aref p i) (logxor (aref p i) x) (aref q i) (logxor (aref q i) x))))))

(defun gf-octets (n)
  "The 32-octet little-endian form of the field element N, fully reduced."
  (let ((tt (copy-seq n)) (m (gf)) (out (make-array 32 :element-type '(unsigned-byte 8))))
    (gf-carry tt) (gf-carry tt) (gf-carry tt)
    (dotimes (j 2)
      (setf (aref m 0) (- (aref tt 0) #xffed))
      (do ((i 1 (1+ i))) ((>= i 15))
        (setf (aref m i) (- (aref tt i) #xffff (logand (ash (aref m (1- i)) -16) 1)))
        (setf (aref m (1- i)) (logand (aref m (1- i)) #xffff)))
      (setf (aref m 15) (- (aref tt 15) #x7fff (logand (ash (aref m 14) -16) 1)))
      (let ((b (logand (ash (aref m 15) -16) 1)))
        (setf (aref m 14) (logand (aref m 14) #xffff))
        (gf-swap tt m (- 1 b))))
    (dotimes (i 16 out)
      (setf (aref out (* 2 i)) (logand (aref tt i) #xff) (aref out (1+ (* 2 i))) (ash (aref tt i) -8)))))

(defun gf-of-octets (octets)
  "The field element of the 32 little-endian OCTETS, the top bit dropped."
  (let ((o (gf)))
    (dotimes (i 16) (setf (aref o i) (+ (aref octets (* 2 i)) (ash (aref octets (1+ (* 2 i))) 8))))
    (setf (aref o 15) (logand (aref o 15) #x7fff))
    o))

(defun x25519 (scalar point)
  "The X25519 function: the 32-octet SCALAR times the 32-octet u-coordinate POINT."
  (let ((z (copy-seq scalar)) (x (gf-of-octets point))
        (a (gf 1)) (b nil) (c (gf)) (d (gf 1)) (k121665 (gf #xdb41)))
    (setf (aref k121665 1) 1)
    (setf (aref z 31) (logior (logand (aref z 31) 127) 64) (aref z 0) (logand (aref z 0) 248))
    (setq b (copy-seq x))
    (do ((i 254 (1- i))) ((< i 0))
      (let ((r (logand (ash (aref z (ash i -3)) (- (logand i 7))) 1)))
        (gf-swap a b r) (gf-swap c d r)
        (let* ((e (gf-add a c)) (a2 (gf-subtract a c)) (c2 (gf-add b d)) (b2 (gf-subtract b d))
               (d2 (gf-multiply e e)) (f (gf-multiply a2 a2)) (a3 (gf-multiply c2 a2)) (c3 (gf-multiply b2 e))
               (e2 (gf-add a3 c3)) (a4 (gf-subtract a3 c3)) (b3 (gf-multiply a4 a4)) (c4 (gf-subtract d2 f))
               (a5 (gf-multiply c4 k121665)) (a6 (gf-add a5 d2)) (c5 (gf-multiply c4 a6)) (a7 (gf-multiply d2 f))
               (d3 (gf-multiply b3 x)) (b4 (gf-multiply e2 e2)))
          (setq a a7 b b4 c c5 d d3)
          (gf-swap a b r) (gf-swap c d r))))
    (gf-octets (gf-multiply a (gf-invert c)))))

(defun x25519-base (scalar)
  "The public key of the X25519 private key SCALAR."
  (let ((nine (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref nine 0) 9)
    (x25519 scalar nine)))

;;; ---- modular arithmetic

(defun mod-expt (base exponent modulus)
  "BASE to the EXPONENT modulo MODULUS."
  (let ((result 1) (base (mod base modulus)))
    (do ((e exponent (ash e -1))) ((= e 0) (mod result modulus))
      (when (oddp e) (setq result (mod (* result base) modulus)))
      (setq base (mod (* base base) modulus)))))

(defun mod-inverse (a modulus)
  "The inverse of A modulo MODULUS, by the extended Euclidean algorithm; NIL when there is none."
  (let ((r0 modulus) (r1 (mod a modulus)) (t0 0) (t1 1))
    (do () ((= r1 0) (and (= r0 1) (mod t0 modulus)))
      (let ((q (floor r0 r1)))
        (psetq r0 r1 r1 (- r0 (* q r1)))
        (psetq t0 t1 t1 (- t0 (* q t1)))))))

;;; ---- the NIST curves y^2 = x^3 - 3x + b over a prime field, in Jacobian coordinates

(defstruct (curve (:conc-name curve/) (:constructor make-curve (name p b n gx gy size)) (:copier nil))
  "A short Weierstrass curve with a = -3."
  (name nil :read-only t) (p 0 :read-only t) (b 0 :read-only t) (n 0 :read-only t)
  (gx 0 :read-only t) (gy 0 :read-only t) (size 0 :read-only t))

(defparameter *p256*
  (make-curve :p256 #xffffffff00000001000000000000000000000000ffffffffffffffffffffffff
              #x5ac635d8aa3a93e7b3ebbd55769886bc651d06b0cc53b0f63bce3c3e27d2604b
              #xffffffff00000000ffffffffffffffffbce6faada7179e84f3b9cac2fc632551
              #x6b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296
              #x4fe342e2fe1a7f9b8ee7eb4a7c0f9e162bce33576b315ececbb6406837bf51f5 32)
  "NIST P-256 (secp256r1).")

(defparameter *p384*
  (make-curve :p384 #xfffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffeffffffff0000000000000000ffffffff
              #xb3312fa7e23ee7e4988e056be3f82d19181d9c6efe8141120314088f5013875ac656398d8a2ed19d2a85c8edd3ec2aef
              #xffffffffffffffffffffffffffffffffffffffffffffffffc7634d81f4372ddf581a0db248b0a77aecec196accc52973
              #xaa87ca22be8b05378eb1c71ef320ad746e1d3b628ba79b9859f741e082542a385502f25dbf55296c3a545e3872760ab7
              #x3617de4a96262c6f5d9e98bf9292dc29f8f41dbd289a147ce9da3113b5f0b8c00a60b1ce1d7e819d7a431d7c90ea0e5f 48)
  "NIST P-384 (secp384r1).")

(defun curve-named (name)
  "The curve NAME (:P256 :P384), or NIL."
  (case name (:p256 *p256*) (:p384 *p384*)))

(defun ec-double (curve point)
  "2 × POINT, (x y z) in Jacobian coordinates, NIL the point at infinity."
  (when point
    (destructuring-bind (x y z) point
      (if (= y 0)
          nil
          (let* ((p (curve/p curve))
                 (zz (mod (* z z) p))
                 (m (mod (* 3 (- x zz) (+ x zz)) p))   ; a = -3
                 (yy (mod (* y y) p))
                 (s (mod (* 4 x yy) p))
                 (x3 (mod (- (* m m) (* 2 s)) p))
                 (y3 (mod (- (* m (- s x3)) (* 8 yy yy)) p))
                 (z3 (mod (* 2 y z) p)))
            (list x3 y3 z3))))))

(defun ec-add (curve left right)
  "LEFT + RIGHT, in Jacobian coordinates."
  (cond ((null left) right)
        ((null right) left)
        (t (destructuring-bind ((x1 y1 z1) (x2 y2 z2)) (list left right)
             (let* ((p (curve/p curve))
                    (z1z1 (mod (* z1 z1) p)) (z2z2 (mod (* z2 z2) p))
                    (u1 (mod (* x1 z2z2) p)) (u2 (mod (* x2 z1z1) p))
                    (s1 (mod (* y1 z2 z2z2) p)) (s2 (mod (* y2 z1 z1z1) p)))
               (cond ((/= u1 u2)
                      (let* ((h (mod (- u2 u1) p)) (r (mod (- s2 s1) p))
                             (hh (mod (* h h) p)) (hhh (mod (* h hh) p)) (v (mod (* u1 hh) p))
                             (x3 (mod (- (* r r) hhh (* 2 v)) p))
                             (y3 (mod (- (* r (- v x3)) (* s1 hhh)) p))
                             (z3 (mod (* z1 z2 h) p)))
                        (list x3 y3 z3)))
                     ((= s1 s2) (ec-double curve left))
                     (t nil)))))))

(defun ec-multiply (curve k point)
  "K × POINT, (x y z), by double-and-add."
  (let ((result nil))
    (do ((i (1- (integer-length k)) (1- i))) ((< i 0) result)
      (setq result (ec-double curve result))
      (when (logbitp i k) (setq result (ec-add curve result point))))))

(defun ec-affine (curve point)
  "POINT's affine coordinates (x y), or NIL at infinity."
  (when point
    (destructuring-bind (x y z) point
      (let* ((p (curve/p curve)) (zi (mod-inverse z p)) (zi2 (mod (* zi zi) p)))
        (list (mod (* x zi2) p) (mod (* y zi2 zi) p))))))

(defun ec-on-curve? (curve x y)
  "Whether (X, Y) is a point of CURVE."
  (let ((p (curve/p curve)))
    (and (< -1 x p) (< -1 y p) (= (mod (* y y) p) (mod (+ (* x x x) (* -3 x) (curve/b curve)) p)))))

(defun ec-point-of-octets (curve octets)
  "The point (x y 1) of an uncompressed encoding (04 x y) on CURVE, or NIL."
  (let ((size (curve/size curve)))
    (when (and (= (length octets) (1+ (* 2 size))) (= (aref octets 0) 4))
      (let ((x (integer-of-octets octets 1 (1+ size))) (y (integer-of-octets octets (1+ size))))
        (and (ec-on-curve? curve x y) (list x y 1))))))

(defun ec-octets (curve affine)
  "The uncompressed encoding of the AFFINE point (x y)."
  (concat-octets #(4) (octets-of-integer (first affine) (curve/size curve)) (octets-of-integer (second affine) (curve/size curve))))

(defun ec-key-pair (curve random)
  "A private scalar and the encoding of its public point, the scalar from RANDOM octets of the curve's size and
8 more (reduced modulo n - 1, plus 1)."
  (let* ((k (1+ (mod (integer-of-octets random) (1- (curve/n curve)))))
         (public (ec-affine curve (ec-multiply curve k (list (curve/gx curve) (curve/gy curve) 1)))))
    (values k (ec-octets curve public))))

(defun ecdh (curve k peer)
  "The shared secret, x of K × the PEER's encoded point, as octets; NIL for a point not on the curve."
  (let ((point (ec-point-of-octets curve peer)))
    (when point
      (let ((shared (ec-affine curve (ec-multiply curve k point))))
        (and shared (octets-of-integer (first shared) (curve/size curve)))))))

(defun ecdsa-verify? (curve public digest r s)
  "Whether (R, S) is CURVE's ECDSA signature of the hash DIGEST (octets) by the encoded PUBLIC point."
  (let ((n (curve/n curve)) (q (ec-point-of-octets curve public)))
    (and q (< 0 r n) (< 0 s n)
         (let* ((e (let ((e (integer-of-octets digest)) (excess (- (* 8 (length digest)) (integer-length n))))
                     (if (> excess 0) (ash e (- excess)) e)))
                (w (mod-inverse s n))
                (point (ec-affine curve (ec-add curve (ec-multiply curve (mod (* e w) n) (list (curve/gx curve) (curve/gy curve) 1))
                                                (ec-multiply curve (mod (* r w) n) q)))))
           (and point (= (mod (first point) n) r))))))

(defun ecdsa-sign (curve k digest random)
  "CURVE's ECDSA signature (r s) of DIGEST by the private scalar K, its nonce from the RANDOM octets."
  (let* ((n (curve/n curve))
         (e (let ((e (integer-of-octets digest)) (excess (- (* 8 (length digest)) (integer-length n))))
              (if (> excess 0) (ash e (- excess)) e)))
         (nonce (1+ (mod (integer-of-octets random) (1- n))))
         (r (mod (first (ec-affine curve (ec-multiply curve nonce (list (curve/gx curve) (curve/gy curve) 1)))) n))
         (s (mod (* (mod-inverse nonce n) (+ e (* r k))) n)))
    (list r s)))

;;; ---- RSA (RFC 8017)

(defun mgf1 (name seed length)
  "MGF1 with the hash NAME: LENGTH octets from SEED."
  (let ((out '()) (have 0))
    (do ((counter 0 (1+ counter))) ((>= have length))
      (let ((block (digest name seed (octets-of-integer counter 4))))
        (push block out) (incf have (length block))))
    (subseq (apply #'concat-octets (nreverse out)) 0 length)))

(defparameter *digest-info-prefixes*
  '((:sha1 . #(#x30 #x21 #x30 #x09 #x06 #x05 #x2b #x0e #x03 #x02 #x1a #x05 #x00 #x04 #x14))
    (:sha256 . #(#x30 #x31 #x30 #x0d #x06 #x09 #x60 #x86 #x48 #x01 #x65 #x03 #x04 #x02 #x01 #x05 #x00 #x04 #x20))
    (:sha384 . #(#x30 #x41 #x30 #x0d #x06 #x09 #x60 #x86 #x48 #x01 #x65 #x03 #x04 #x02 #x02 #x05 #x00 #x04 #x30))
    (:sha512 . #(#x30 #x51 #x30 #x0d #x06 #x09 #x60 #x86 #x48 #x01 #x65 #x03 #x04 #x02 #x03 #x05 #x00 #x04 #x40)))
  "The DER of DigestInfo before the digest, for PKCS #1 v1.5 signatures.")

(defun rsa-pkcs1-encoding (name digest size)
  "EMSA-PKCS1-v1_5 of DIGEST by the hash NAME, SIZE octets."
  (let ((info (concat-octets (cdr (assoc name *digest-info-prefixes*)) digest)))
    (concat-octets #(0 1) (make-array (- size (length info) 3) :element-type '(unsigned-byte 8) :initial-element #xFF) #(0) info)))

(defun rsa-pkcs1-verify? (n e name digest signature)
  "Whether SIGNATURE is the RSASSA-PKCS1-v1_5 signature of DIGEST by the hash NAME for the key (N, E)."
  (let ((size (ceiling (integer-length n) 8)) (s (integer-of-octets signature)))
    (and (= (length signature) size) (< s n)
         (octets-equal? (octets-of-integer (mod-expt s e n) size) (rsa-pkcs1-encoding name digest size)))))

(defun rsa-pss-verify? (n e name digest signature)
  "Whether SIGNATURE is the RSASSA-PSS signature of DIGEST with the hash NAME, MGF1 by it and a salt as long as
the digest, for the key (N, E)."
  (let* ((bits (1- (integer-length n))) (size (ceiling bits 8)) (h-size (hash-size name))
         (s (integer-of-octets signature)))
    (when (and (= (length signature) (ceiling (integer-length n) 8)) (< s n) (>= size (+ h-size h-size 2)))
      (let* ((em (octets-of-integer (mod-expt s e n) size))
             (masked (subseq em 0 (- size h-size 1))) (h (subseq em (- size h-size 1) (1- size))))
        (when (= (aref em (1- size)) #xBC)
          (let ((db (xor-octets masked (mgf1 name h (length masked)))))
            (setf (aref db 0) (logand (aref db 0) (ash #xFF (- bits (* 8 size)))))
            (let ((one (- (length db) h-size 1)))
              (and (every #'zerop (subseq db 0 one)) (= (aref db one) 1)
                   (octets-equal? h (digest name (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)
                                            digest (subseq db (1+ one))))))))))))

(defun rsa-sign-raw (m n d p q)
  "M to the private exponent D modulo N, by the Chinese remainder theorem over the primes P and Q when given."
  (if (and p q)
      (let* ((m1 (mod-expt m (mod d (1- p)) p)) (m2 (mod-expt m (mod d (1- q)) q))
             (h (mod (* (mod-inverse q p) (- m1 m2)) p)))
        (+ m2 (* h q)))
      (mod-expt m d n)))

(defun rsa-pss-sign (n d p q name digest salt)
  "The RSASSA-PSS signature of DIGEST with the hash NAME and the octets SALT, by the private key."
  (let* ((bits (1- (integer-length n))) (size (ceiling bits 8)) (h-size (hash-size name))
         (h (digest name (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0) digest salt))
         (db (concat-octets (make-array (- size (length salt) h-size 2) :element-type '(unsigned-byte 8) :initial-element 0) #(1) salt))
         (masked (xor-octets db (mgf1 name h (length db)))))
    (setf (aref masked 0) (logand (aref masked 0) (ash #xFF (- bits (* 8 size)))))
    (octets-of-integer (rsa-sign-raw (integer-of-octets (concat-octets masked h #(#xBC))) n d p q) (ceiling (integer-length n) 8))))

(defun rsa-pkcs1-sign (n d p q name digest)
  "The RSASSA-PKCS1-v1_5 signature of DIGEST with the hash NAME, by the private key."
  (let ((size (ceiling (integer-length n) 8)))
    (octets-of-integer (rsa-sign-raw (integer-of-octets (rsa-pkcs1-encoding name digest size)) n d p q) size)))
