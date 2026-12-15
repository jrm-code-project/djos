;;; -*- mode: lisp; -*-
;;;; Cryptographically strong random numbers and their seeding.
;;;;
;;;; CL's RANDOM (floats.lisp) is a xorshift generator for simulations; it is not for secrets.  This
;;;; file adds a CSPRNG, a ChaCha20 generator with fast key erasure: every request takes one block of
;;;; keystream as the next key and returns the rest, so a later compromise of the state does not
;;;; reveal earlier output.  It is seeded and periodically reseeded from an entropy pool, a sponge over
;;;; ChaCha's permutation, fed by
;;;;
;;;;   - the CPU: RDSEED, else RDRAND (when CPUID offers them; a hypervisor may hide both), and
;;;;   - timing jitter: low bits of the time-stamp counter around small amounts of work, with the
;;;;     timer, collection and thread counters.
;;;;
;;;; (RANDOM-ENTROPY-SOURCE) says which it was: :HARDWARE when the CPU supplied the seed.  A seed that
;;;; is jitter alone (:JITTER) has no proof of strength; callers who need one can check for it, and
;;;; ADD-ENTROPY lets a driver contribute (a network's arrival times, a device's noise).
;;;;
;;;;   (secure-random-octets n)         a fresh octet vector of N random bytes
;;;;   (secure-random-integer limit)    an integer in [0, LIMIT), uniform
;;;;   (secure-random-bits n)           a nonnegative integer of N random bits
;;;;   (add-entropy value)              mixes an integer or octet vector into the pool
;;;;   (random-reseed)                  gathers fresh entropy now
;;;;   (random-entropy-source)          :NONE (not seeded yet), :JITTER or :HARDWARE
;;;;   (random-initialize)              seeds, and gives *RANDOM-STATE* a random seed (the listener, and
;;;;                                    an image's init hooks, call it)
;;;;
;;;; The generator is thread safe (one mutex) and never seeded from an image: its state is per boot
;;;; (*BOOT-STATE*).

(in-package "DJOS-SYSTEM")

(defvar *random-lock* (make-mutex :name "random")
  "Serializes the generator and the pool.")

(defvar *random-key* nil
  "The generator's key, a vector of eight 32-bit words, or NIL before the first seeding.")

(defvar *random-pool* nil
  "The entropy pool, a vector of sixteen 32-bit words: eight of rate, eight of capacity.")

(defvar *random-pool-position* 0
  "The next rate word of the pool to absorb into.")

(defvar *random-since-reseed* 0
  "Bytes generated since the last reseeding.")

(defvar *random-entropy-source* :none
  "What the last seeding drew on: :NONE, :JITTER or :HARDWARE.")

(defconstant +random-reseed-bytes+ 1048576
  "Bytes of output after which the generator reseeds from fresh entropy.")

;;; ---- the ChaCha permutation

(defun rotl32 (x n)
  "Rotates the 32-bit word X left by N bits (0 < N < 32)."
  (logand #xFFFFFFFF (logior (ash x n) (ash x (- n 32)))))

(defun chacha-quarter-round (v a b c d)
  "One ChaCha quarter round over the words A, B, C, D of the 32-bit word vector V."
  (let ((va (svref v a)) (vb (svref v b)) (vc (svref v c)) (vd (svref v d)))
    (setq va (logand #xFFFFFFFF (+ va vb)) vd (rotl32 (logxor vd va) 16))
    (setq vc (logand #xFFFFFFFF (+ vc vd)) vb (rotl32 (logxor vb vc) 12))
    (setq va (logand #xFFFFFFFF (+ va vb)) vd (rotl32 (logxor vd va) 8))
    (setq vc (logand #xFFFFFFFF (+ vc vd)) vb (rotl32 (logxor vb vc) 7))
    (setf (svref v a) va (svref v b) vb (svref v c) vc (svref v d) vd)))

(defun chacha-permute (v)
  "Applies ChaCha's twenty rounds (ten double rounds) to the sixteen words of V, in place."
  (dotimes (i 10)
    (chacha-quarter-round v 0 4 8 12)
    (chacha-quarter-round v 1 5 9 13)
    (chacha-quarter-round v 2 6 10 14)
    (chacha-quarter-round v 3 7 11 15)
    (chacha-quarter-round v 0 5 10 15)
    (chacha-quarter-round v 1 6 11 12)
    (chacha-quarter-round v 2 7 8 13)
    (chacha-quarter-round v 3 4 9 14))
  v)

(defun chacha20-block (key counter)
  "The 64-byte ChaCha20 block of the eight-word KEY and the block number COUNTER (a zero nonce), as a
vector of sixteen 32-bit words (RFC 8439, with a 64-bit counter)."
  (let ((state (make-array 16 :initial-element 0)) (work nil))
    (setf (svref state 0) #x61707865 (svref state 1) #x3320646e
          (svref state 2) #x79622d32 (svref state 3) #x6b206574)
    (dotimes (i 8) (setf (svref state (+ 4 i)) (svref key i)))
    (setf (svref state 12) (logand counter #xFFFFFFFF)
          (svref state 13) (logand (ash counter -32) #xFFFFFFFF))
    (setq work (copy-seq state))
    (chacha-permute work)
    (dotimes (i 16 work)
      (setf (svref work i) (logand #xFFFFFFFF (+ (svref work i) (svref state i)))))))

;;; ---- entropy sources

(defun %rdtsc-low ()
  "The low 32 bits of the time-stamp counter, where the jitter is."
  (djos-system::%lap () (:rax :raw)
    (rdtsc)
    (mov :eax :eax)))

(defun %rdrand32 ()
  "A 32-bit word from RDRAND, or NIL when the instruction fails ten times.  The CPU must offer it."
  (let ((r (djos-system::%lap () (:rax :raw)
             (mov :ecx 10)
             (:label :again)
             (rdrand :eax)
             (jb :ok)
             (sub :ecx 1)
             (jne :again)
             (xor :eax :eax)
             (jmp :done)
             (:label :ok)
             (mov :edx 1)
             (shl :rdx 32)
             (or :rax :rdx)
             (:label :done))))
    (if (zerop r) nil (logand r #xFFFFFFFF))))

(defun %rdseed32 ()
  "A 32-bit word from RDSEED, or NIL when the instruction fails 64 times.  The CPU must offer it."
  (let ((r (djos-system::%lap () (:rax :raw)
             (mov :ecx 64)
             (:label :again)
             (rdseed :eax)
             (jb :ok)
             (pause)
             (sub :ecx 1)
             (jne :again)
             (xor :eax :eax)
             (jmp :done)
             (:label :ok)
             (mov :edx 1)
             (shl :rdx 32)
             (or :rax :rdx)
             (:label :done))))
    (if (zerop r) nil (logand r #xFFFFFFFF))))

(defun cpu-has-rdrand? ()
  "True when CPUID leaf 1 ECX bit 30 says the CPU has RDRAND."
  (logbitp 30 (%cpuid 1 0 2)))

(defun cpu-has-rdseed? ()
  "True when CPUID leaf 7 EBX bit 18 says the CPU has RDSEED."
  (and (>= (%cpuid 0 0 0) 7) (logbitp 18 (%cpuid 7 0 1))))

(defun hardware-random-word ()
  "A 32-bit word from the CPU's generator (RDSEED, else RDRAND), or NIL when it has none."
  (or (and (cpu-has-rdseed?) (%rdseed32))
      (and (cpu-has-rdrand?) (%rdrand32))))

;;; ---- the pool

(defun random-ensure-pool ()
  "Makes the pool when it does not exist yet.  The caller holds the lock."
  (unless *random-pool*
    (setq *random-pool* (make-array 16 :initial-element 0))
    ;; constants that keep the all-zero pool away from the permutation's fixed structure
    (dotimes (i 16) (setf (svref *random-pool* i) (logand #xFFFFFFFF (* (+ i 1) #x9E3779B9)))))
  *random-pool*)

(defun pool-absorb (value)
  "Xors the low 32 bits of VALUE into the next rate word and permutes the pool.  The caller holds the lock."
  (let ((pool (random-ensure-pool)) (i *random-pool-position*))
    (setf (svref pool i) (logxor (svref pool i) (logand value #xFFFFFFFF)))
    (setq *random-pool-position* (logand (+ i 1) 7))
    (chacha-permute pool)))

(defun pool-absorb-integer (value)
  "Absorbs VALUE, an integer of any size, 32 bits at a time.  The caller holds the lock."
  (do ((v (abs value) (ash v -32))) ((zerop v) nil)
    (pool-absorb v))
  (pool-absorb (integer-length value)))

(defun pool-squeeze ()
  "Permutes the pool and returns a fresh vector of its eight rate words.  The caller holds the lock."
  (let ((pool (random-ensure-pool)) (out (make-array 8 :initial-element 0)))
    (chacha-permute pool)
    (dotimes (i 8 out) (setf (svref out i) (svref pool i)))))

(defun absorb-jitter (samples)
  "Absorbs SAMPLES time-stamp deltas, each taken around a little allocating work, with the timer
tick, collection count and thread counters.  The caller holds the lock."
  (let ((previous (%rdtsc-low)))
    (dotimes (i samples)
      (let ((junk nil))
        (dotimes (k (+ 3 (logand (%rdtsc-low) 7))) (push k junk))
        (let ((now (%rdtsc-low)))
          (pool-absorb (logxor (- now previous) (ash now 7) (length junk)))
          (setq previous now))))
    (pool-absorb (timer-ticks))
    (pool-absorb (gc-count))
    (pool-absorb (read-tsc))))

(defun add-entropy (value)
  "Mixes VALUE, an integer or an octet vector, into the pool.  It adds no entropy credit: a source
that is not random makes the generator no weaker, and a random one makes it stronger."
  (call-with-mutex
   *random-lock*
   (lambda ()
     (if (integerp value)
         (pool-absorb-integer value)
         (progn
           (dotimes (i (length value)) (pool-absorb (aref value i)))
           (pool-absorb (length value))))))
  nil)

;;; ---- seeding and generating

(defun random-reseed-locked ()
  "Gathers entropy into the pool and folds it into the generator's key.  The caller holds the lock."
  (let ((hardware 0))
    (dotimes (i 12)
      (let ((word (hardware-random-word)))
        (when word (pool-absorb word) (setq hardware (+ hardware 1)))))
    (absorb-jitter (if (>= hardware 8) 32 512))
    (setq *random-entropy-source* (if (>= hardware 8) :hardware :jitter))
    (let ((fresh (pool-squeeze)) (key (or *random-key* (make-array 8 :initial-element 0))))
      (dotimes (i 8) (setf (svref key i) (logxor (svref key i) (svref fresh i))))
      ;; a pass of the permutation, so that the key is not the pool's words themselves
      (let ((block (chacha20-block key 0)))
        (dotimes (i 8) (setf (svref key i) (svref block i))))
      (setq *random-key* key
            *random-since-reseed* 0)))
  nil)

(defun random-reseed ()
  "Gathers fresh entropy now and folds it into the generator's key."
  (call-with-mutex *random-lock* #'random-reseed-locked)
  nil)

(defun random-entropy-source ()
  "What the generator was last seeded from: :NONE, :JITTER (timing only) or :HARDWARE (RDSEED or RDRAND)."
  *random-entropy-source*)

(defun random-fill-locked (octets start end)
  "Stores keystream in OCTETS from START to END, then replaces the key.  The caller holds the lock."
  (when (or (null *random-key*) (> *random-since-reseed* +random-reseed-bytes+))
    (random-reseed-locked))
  (let* ((head (chacha20-block *random-key* 0))
         (new-key (make-array 8 :initial-element 0))
         (blk head) (word 8) (counter 1) (i start))
    (dotimes (k 8) (setf (svref new-key k) (svref head k)))
    (do () ((>= i end))
      (when (>= word 16)
        (setq blk (chacha20-block *random-key* counter) counter (+ counter 1) word 0))
      (let ((w (svref blk word)))
        (dotimes (b 4)
          (when (< i end)
            (setf (aref octets i) (logand (ash w (* -8 b)) 255))
            (setq i (+ i 1)))))
      (setq word (+ word 1)))
    (setq *random-key* new-key
          *random-since-reseed* (+ *random-since-reseed* (- end start))))
  octets)

(defun secure-random-octets (n)
  "A new octet vector of N bytes from the cryptographically strong generator, which seeds itself
from the CPU and timing jitter on first use (RANDOM-ENTROPY-SOURCE says which)."
  (let ((octets (make-array n :element-type '(unsigned-byte 8))))
    (call-with-mutex *random-lock* (lambda () (random-fill-locked octets 0 n)))
    octets))

(defun secure-random-bits (n)
  "A uniformly random nonnegative integer of at most N bits."
  (let* ((octets (secure-random-octets (ceiling n 8))) (value 0))
    (dotimes (i (length octets)) (setq value (+ (ash value 8) (aref octets i))))
    (ldb (byte n 0) value)))

(defun secure-random-integer (limit)
  "A uniformly random integer from 0 below LIMIT, a positive integer, by rejection sampling (no
modulo bias)."
  (unless (and (integerp limit) (plusp limit))
    (error 'type-error :datum limit :expected-type '(integer 1)))
  (let ((bits (integer-length (- limit 1))))
    (if (zerop bits)
        0
        (do ((value (secure-random-bits bits) (secure-random-bits bits)))
            ((< value limit) value)))))

(defun random-initialize ()
  "Seeds the generator and gives CL's *RANDOM-STATE* a random seed, for the start of a boot."
  (random-reseed)
  (setq *random-state* (make-random-state t))
  nil)

(push 'random-initialize *init-hooks*)
