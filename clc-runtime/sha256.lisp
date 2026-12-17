;;; -*- mode: lisp; -*-
;;; FIPS 180-4. The host's SHA256-HEX also uses this compression function.
(in-package "DJOS-SYSTEM")

(defparameter *sha256-k*
  (coerce '(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
            #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
            #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
            #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
            #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
            #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
            #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
            #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2)
          'vector))

(defun sha256-octets (octets)
  "Return the 32-byte SHA-256 digest of OCTETS in network byte order."
  (flet ((rotr (x n)
           (logand #xFFFFFFFF (logior (ash x (- n)) (ash x (- 32 n)))))
         (add (&rest xs)
           (logand #xFFFFFFFF (apply #'+ xs))))
    (let* ((length (length octets))
           (padded (make-array (* 64 (ceiling (+ length 9) 64)) :element-type '(unsigned-byte 8) :initial-element 0))
           (h (vector #x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19))
           (w (make-array 64))
           (result (make-array 32 :element-type '(unsigned-byte 8))))
      (replace padded octets)
      (setf (aref padded length) #x80)
      (dotimes (k 8) (setf (aref padded (- (length padded) 1 k)) (ldb (byte 8 (* 8 k)) (* 8 length))))
      (do ((chunk 0 (+ chunk 64))) ((>= chunk (length padded)))
        (dotimes (i 16)
          (setf (aref w i) (let ((word 0))
                             (dotimes (k 4 word)
                               (incf word (ash (aref padded (+ chunk (* 4 i) k)) (* 8 (- 3 k))))))))
        (do ((i 16 (1+ i))) ((>= i 64))
          (let* ((a (aref w (- i 15))) (b (aref w (- i 2)))
                 (s0 (logxor (rotr a 7) (rotr a 18) (ash a -3)))
                 (s1 (logxor (rotr b 17) (rotr b 19) (ash b -10))))
            (setf (aref w i) (add (aref w (- i 16)) s0 (aref w (- i 7)) s1))))
        (let ((a (aref h 0)) (b (aref h 1)) (c (aref h 2)) (d (aref h 3))
              (e (aref h 4)) (f (aref h 5)) (g (aref h 6)) (hh (aref h 7)))
          (dotimes (i 64)
            (let* ((t1 (add hh (logxor (rotr e 6) (rotr e 11) (rotr e 25))
                            (logxor (logand e f) (logand (logxor e #xFFFFFFFF) g))
                            (aref *sha256-k* i) (aref w i)))
                   (t2 (add (logxor (rotr a 2) (rotr a 13) (rotr a 22))
                            (logxor (logand a b) (logand a c) (logand b c)))))
              (setf hh g g f f e e (add d t1) d c c b b a a (add t1 t2))))
          (do ((xs (list a b c d e f g hh) (cdr xs))
               (i 0 (1+ i)))
              ((endp xs))
            (setf (aref h i) (add (aref h i) (car xs))))))
      (dotimes (i 32 result)
        (setf (aref result i) (ldb (byte 8 (* 8 (- 3 (mod i 4)))) (aref h (ash i -2))))))))
