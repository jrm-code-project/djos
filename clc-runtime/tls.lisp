;;; -*- mode: lisp; -*-
;;;; tls.lisp -- TLS 1.3 (RFC 8446) and 1.2 (RFC 5246) clients (D152), without I/O of their own: what arrives is
;;;; given to them as octets, and they give back the octets to send, so that Schannel's calls, which work on the
;;;; program's buffers, can drive them.  Key exchange by X25519, P-256 or P-384; AES-GCM and ChaCha20-Poly1305;
;;;; certificates by RSA (PKCS #1 v1.5, PSS) and ECDSA, checked against trusted roots (x509.lisp).  Portable
;;;; Common Lisp, which the host also evaluates against OpenSSL (clc/clc-tls.lisp).

(in-package "DJOS-SYSTEM")

(define-condition tls-error (error)
  ((reason :initarg :reason :reader tls-error-reason)   ; a keyword
   (alert :initarg :alert :initform 40 :reader tls-error-alert)  ; the alert to send, NIL for none
   (text :initarg :text :initform nil :reader tls-error-text))
  (:report (lambda (c stream) (format stream "TLS: ~A~@[ (~A)~]." (tls-error-reason c) (tls-error-text c))))
  (:documentation "Signaled when a TLS connection must end: why, and the alert that tells the other side."))

(defun tls-fail (reason &optional (alert 40) text)
  "Signal a TLS-ERROR for REASON, with the ALERT to send."
  (error 'tls-error :reason reason :alert alert :text text))

;;; ---- the suites

(defparameter *tls-suites*
  ;; (code version aead key-size hash)
  '((#x1301 :tls13 :aes-gcm 16 :sha256) (#x1303 :tls13 :chacha20 32 :sha256) (#x1302 :tls13 :aes-gcm 32 :sha384)
    (#xC02B :tls12 :aes-gcm 16 :sha256) (#xC02F :tls12 :aes-gcm 16 :sha256)
    (#xCCA9 :tls12 :chacha20 32 :sha256) (#xCCA8 :tls12 :chacha20 32 :sha256)
    (#xC02C :tls12 :aes-gcm 32 :sha384) (#xC030 :tls12 :aes-gcm 32 :sha384))
  "The cipher suites offered, in order: (code version aead key-size hash).")

(defparameter *tls-signature-schemes*
  '((#x0403 :ecdsa :sha256) (#x0503 :ecdsa :sha384) (#x0603 :ecdsa :sha512)
    (#x0804 :rsa-pss :sha256) (#x0805 :rsa-pss :sha384) (#x0806 :rsa-pss :sha512)
    (#x0401 :rsa-pkcs1 :sha256) (#x0501 :rsa-pkcs1 :sha384) (#x0601 :rsa-pkcs1 :sha512)
    (#x0201 :rsa-pkcs1 :sha1) (#x0203 :ecdsa :sha1))
  "The signature schemes accepted: (code kind hash).")

(defparameter *tls-groups* '((#x001D . :x25519) (#x0017 . :p256) (#x0018 . :p384)) "Key-exchange groups, preferred first.")

;;; ---- a record protection

(defstruct (tls-cipher (:conc-name tls-cipher/) (:constructor make-tls-cipher (aead key iv explicit?)) (:copier nil))
  "One direction's protection: the AEAD (:aes-gcm with a GCM, :chacha20 with a key), its IV, the record count,
and for TLS 1.2's AES-GCM an explicit nonce in each record."
  (aead nil :read-only t) (key nil :read-only t) (iv nil :read-only t) (explicit? nil :read-only t)
  (sequence 0))

(defun tls-make-cipher (aead key iv &optional explicit?)
  "A TLS-CIPHER for AEAD with KEY and IV."
  (make-tls-cipher aead (if (eq aead :aes-gcm) (make-gcm key) key) iv explicit?))

(defun tls-nonce (cipher)
  "The nonce of the cipher's next record: its IV xor the sequence number, or for TLS 1.2's AES-GCM the 4-octet
implicit part and the sequence number."
  (let ((sequence (octets-of-integer (tls-cipher/sequence cipher) 8)) (iv (tls-cipher/iv cipher)))
    (if (tls-cipher/explicit? cipher)
        (concat-octets iv sequence)
        (let ((nonce (copy-seq iv)))
          (dotimes (i 8 nonce) (setf (aref nonce (+ 4 i)) (logxor (aref nonce (+ 4 i)) (aref sequence i))))))))

(defun aead-seal (cipher nonce aad plaintext)
  "PLAINTEXT sealed by CIPHER's AEAD."
  (if (eq (tls-cipher/aead cipher) :aes-gcm)
      (gcm-seal (tls-cipher/key cipher) nonce aad plaintext)
      (chacha20-poly1305-seal (tls-cipher/key cipher) nonce aad plaintext)))

(defun aead-open (cipher nonce aad sealed)
  "SEALED opened by CIPHER's AEAD, or NIL."
  (if (eq (tls-cipher/aead cipher) :aes-gcm)
      (gcm-open (tls-cipher/key cipher) nonce aad sealed)
      (chacha20-poly1305-open (tls-cipher/key cipher) nonce aad sealed)))

;;; ---- the connection

(defstruct (tls (:conc-name tls/) (:constructor %make-tls) (:copier nil))
  "A TLS client's state."
  (host nil :read-only t)               ; the server's name (SNI and the certificate's), or NIL
  (roots '() :read-only t)                           ; trusted CERTIFICATEs
  (verify? t :read-only t)                           ; whether the server's certificate must chain to ROOTS
  (alpn '() :read-only t)                            ; protocols offered, strings
  (versions '(:tls13 :tls12) :read-only t)           ; the versions offered
  (check-host? t :read-only t)                       ; whether the certificate must name HOST
  (state :start)                        ; :START :SERVER-HELLO :ENCRYPTED-EXTENSIONS :CERTIFICATE :CERTIFICATE-VERIFY
                                        ; :FINISHED (1.3); :CERTIFICATE12 :KEY-EXCHANGE :HELLO-DONE :CHANGE-CIPHER
                                        ; :FINISHED12 (1.2); :CONNECTED; :CLOSED
  (version nil)                         ; :TLS13 or :TLS12
  (suite nil)                           ; its *TLS-SUITES* entry
  (client-random nil) (server-random nil) (session-id nil)
  (key-shares '())                      ; (group private public-octets) offered
  (hello nil)                           ; the ClientHello's message, for a retry
  (transcript (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0) :read-only t)
  (handshake-secret nil) (client-secret nil) (server-secret nil) (master-secret nil)
  (read nil) (write nil)                ; TLS-CIPHERs, NIL while in the clear
  (pending-write nil)                   ; TLS 1.2: the cipher the ChangeCipherSpec starts
  (input (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0) :read-only t) ; received, not yet used
  (messages (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0) :read-only t) ; handshake octets not yet a message
  (output '())                          ; record octets to send, newest first
  (plaintext '())                       ; application data received, newest first
  (certificates '())                    ; the server's, parsed, leaf first
  (chain '())                           ; the verified chain
  (certificate-problem nil)             ; why it did not verify, when not VERIFY?
  (requested-certificate? nil)          ; whether the server asked for the client's
  (server-key-exchange nil)             ; TLS 1.2: (group point)
  (extended-master? nil)
  (protocol nil)                        ; the ALPN result
  (group nil) (signature-scheme nil)
  (close-received? nil) (close-sent? nil) (alert nil))

(defun make-tls-client (host &key (roots *tls-trusted-roots*) (verify t) (check-host t) alpn (versions '(:tls13 :tls12)))
  "A TLS client for HOST (a name, or NIL), checking its certificate against ROOTS (CERTIFICATEs) when VERIFY, and
that it names HOST when CHECK-HOST too; offering the protocols ALPN (strings) and the VERSIONS (:TLS13 :TLS12)."
  (%make-tls :host host :roots roots :verify? verify :check-host? check-host :alpn alpn :versions versions))

(defun tls-hash (tls) "The hash of the connection's suite." (fifth (tls/suite tls)))

(defun tls-transcript-hash (tls) "The hash of the handshake so far." (digest (tls-hash tls) (tls/transcript tls)))

(defun tls-add-transcript (tls message)
  "Add the handshake MESSAGE to the transcript."
  (let ((transcript (tls/transcript tls)))
    (map nil (lambda (b) (vector-push-extend b transcript)) message)))

(defun u8-vector (&rest bytes) "An octet vector of BYTES." (coerce bytes '(vector (unsigned-byte 8))))
(defun be16-octets (n) "N as two octets." (u8-vector (ldb (byte 8 8) n) (ldb (byte 8 0) n)))
(defun be24-octets (n) "N as three octets." (u8-vector (ldb (byte 8 16) n) (ldb (byte 8 8) n) (ldb (byte 8 0) n)))
(defun vector8 (octets) "OCTETS after their one-octet length." (concat-octets (u8-vector (length octets)) octets))
(defun vector16 (octets) "OCTETS after their two-octet length." (concat-octets (be16-octets (length octets)) octets))
(defun vector24 (octets) "OCTETS after their three-octet length." (concat-octets (be24-octets (length octets)) octets))
(defun handshake-message (type body) "A handshake message of TYPE." (concat-octets (u8-vector type) (vector24 body)))
(defun ascii-octets (string) "STRING's characters as octets." (map '(vector (unsigned-byte 8)) #'char-code string))

;;; ---- records out

(defun tls-record (type body)
  "A record in the clear."
  (concat-octets (u8-vector type 3 3) (vector16 body)))

(defun tls-protect (tls type body)
  "BODY as a record of TYPE, protected by the write cipher when there is one."
  (let ((cipher (tls/write tls)))
    (cond ((null cipher) (tls-record type body))
          ((eq (tls/version tls) :tls13)
           (let* ((inner (concat-octets body (u8-vector type)))
                  (aad (concat-octets (u8-vector 23 3 3) (be16-octets (+ (length inner) 16))))
                  (sealed (aead-seal cipher (tls-nonce cipher) aad inner)))
             (incf (tls-cipher/sequence cipher))
             (concat-octets aad sealed)))
          (t (let* ((aad (concat-octets (octets-of-integer (tls-cipher/sequence cipher) 8) (u8-vector type 3 3) (be16-octets (length body))))
                    (nonce (tls-nonce cipher))
                    (sealed (aead-seal cipher nonce aad body))
                    (fragment (if (tls-cipher/explicit? cipher) (concat-octets (subseq nonce 4) sealed) sealed)))
               (incf (tls-cipher/sequence cipher))
               (tls-record type fragment))))))

(defun tls-send (tls type body)
  "Queue BODY to be sent as records of TYPE, 16 KiB at most each."
  (do ((at 0 (+ at 16384))) ((>= at (max 1 (length body))))
    (push (tls-protect tls type (subseq body at (min (length body) (+ at 16384)))) (tls/output tls))))

(defun tls-take-output (tls)
  "The octets to send, which the connection forgets."
  (prog1 (apply #'concat-octets (reverse (tls/output tls))) (setf (tls/output tls) '())))

(defun tls-take-plaintext (tls)
  "The application data received, which the connection forgets."
  (prog1 (apply #'concat-octets (reverse (tls/plaintext tls))) (setf (tls/plaintext tls) '())))

(defun tls-send-alert (tls level description)
  "Queue an alert."
  (ignore-errors (tls-send tls 21 (u8-vector level description))))

;;; ---- the ClientHello

(defun tls-extension (type body) "An extension." (concat-octets (be16-octets type) (vector16 body)))

(defun tls-key-share (group)
  "A private key for GROUP and the public octets of the key share."
  (ecase group
    (:x25519 (let ((private (secure-random-octets 32))) (values private (x25519-base private))))
    ((:p256 :p384) (let ((curve (curve-named group))) (ec-key-pair curve (secure-random-octets (+ 8 (curve/size curve))))))))

(defun tls-client-hello (tls &optional retry-group cookie)
  "The ClientHello message, a key share for X25519, or for RETRY-GROUP alone after a HelloRetryRequest."
  (unless retry-group
    (setf (tls/client-random tls) (secure-random-octets 32) (tls/session-id tls) (secure-random-octets 32)))
  (let ((group (or retry-group :x25519)))
    (multiple-value-bind (private public) (tls-key-share group)
      (setf (tls/key-shares tls) (list (list group private public)))
      (let* ((group-code (car (rassoc group *tls-groups*)))
             (extensions
               (concat-octets
                (if (and (tls/host tls) (not (tls-address-literal? (tls/host tls))))
                    (tls-extension 0 (vector16 (concat-octets #(0) (vector16 (ascii-octets (tls/host tls))))))
                    #())
                (tls-extension 10 (vector16 (apply #'concat-octets (mapcar (lambda (g) (be16-octets (car g))) *tls-groups*))))
                (tls-extension 11 (vector8 #(0)))
                (tls-extension 13 (vector16 (apply #'concat-octets (mapcar (lambda (s) (be16-octets (first s))) *tls-signature-schemes*))))
                (if (tls/alpn tls) (tls-extension 16 (vector16 (apply #'concat-octets (mapcar (lambda (p) (vector8 (ascii-octets p))) (tls/alpn tls))))) #())
                (tls-extension 23 #())
                (tls-extension #xFF01 (vector8 #()))
                (tls-extension 43 (vector8 (apply #'concat-octets (mapcar (lambda (v) (be16-octets (if (eq v :tls13) #x0304 #x0303)))
                                                                          (tls/versions tls)))))
                (tls-extension 45 (vector8 #(1)))
                (if cookie (tls-extension 44 cookie) #())
                (tls-extension 51 (vector16 (concat-octets (be16-octets group-code) (vector16 public))))))
             (body (concat-octets (be16-octets #x0303) (tls/client-random tls) (vector8 (tls/session-id tls))
                                  (vector16 (apply #'concat-octets (mapcar (lambda (s) (be16-octets (first s))) *tls-suites*)))
                                  (vector8 #(0)) (vector16 extensions))))
        (handshake-message 1 body)))))

(defun tls-address-literal? (host)
  "Whether HOST is an IPv4 or IPv6 address's text, which SNI does not carry."
  (or (find #\: host) (every (lambda (c) (or (digit-char-p c) (char= c #\.))) host)))

(defun tls-start (tls)
  "Begin the handshake: the octets of the ClientHello to send."
  (let ((hello (tls-client-hello tls)))
    (setf (tls/hello tls) hello (tls/state tls) :server-hello)
    (tls-add-transcript tls hello)
    (tls-send tls 22 hello)
    (tls-take-output tls)))

;;; ---- records in

(defun tls-input-append (tls octets)
  "Keep OCTETS, received."
  (let ((input (tls/input tls))) (map nil (lambda (b) (vector-push-extend b input)) octets)))

(defun tls-input-drop (tls count)
  "Forget the first COUNT octets of the input."
  (let* ((input (tls/input tls)) (rest (subseq input count)))
    (setf (fill-pointer input) 0)
    (map nil (lambda (b) (vector-push-extend b input)) rest)))

(defun tls-record-length (octets &optional (start 0))
  "The length of the whole record at START in OCTETS, or NIL when its header is not all there."
  (when (>= (- (length octets) start) 5)
    (+ 5 (be16 octets (+ start 3)))))

(defun tls-unprotect (tls type fragment header)
  "The content type and plaintext of a record of TYPE whose FRAGMENT follows HEADER, opened by the read cipher."
  (let ((cipher (tls/read tls)))
    (cond ((or (null cipher) (and (= type 20) (eq (tls/version tls) :tls13))) (values type fragment))
          ((eq (tls/version tls) :tls13)
           (unless (= type 23) (tls-fail :unexpected-message 10))
           (let ((inner (aead-open cipher (tls-nonce cipher) header fragment)))
             (unless inner (tls-fail :bad-record-mac 20))
             (incf (tls-cipher/sequence cipher))
             (let ((end (position 0 inner :from-end t :test-not #'eql)))
               (unless end (tls-fail :unexpected-message 10))
               (values (aref inner end) (subseq inner 0 end)))))
          (t (let* ((explicit (if (tls-cipher/explicit? cipher) 8 0))
                    (nonce (if (tls-cipher/explicit? cipher)
                               (concat-octets (tls-cipher/iv cipher) (subseq fragment 0 8))
                               (tls-nonce cipher)))
                    (sealed (subseq fragment explicit)))
               (when (< (length sealed) 16) (tls-fail :decode-error 50))
               (let* ((aad (concat-octets (octets-of-integer (tls-cipher/sequence cipher) 8) (u8-vector type 3 3)
                                          (be16-octets (- (length sealed) 16))))
                      (plain (aead-open cipher nonce aad sealed)))
                 (unless plain (tls-fail :bad-record-mac 20))
                 (incf (tls-cipher/sequence cipher))
                 (values type plain)))))))

(defun tls-receive (tls octets)
  "Take OCTETS from the server and handle every whole record: :HANDSHAKING while the handshake goes on, :CONNECTED,
or :CLOSED; then the octets to send and the application data received (TLS-TAKE-OUTPUT, TLS-TAKE-PLAINTEXT).
Signals TLS-ERROR, with an alert queued, when the connection fails."
  (tls-input-append tls octets)
  (handler-bind ((tls-error (lambda (c)
                              (when (tls-error-alert c) (tls-send-alert tls 2 (tls-error-alert c)))
                              (setf (tls/state tls) :closed))))
    (do () ((not (tls-next-record tls)))))
  (tls/state tls))

(defun tls-next-record (tls)
  "Handle the first whole record of the input: true when there was one."
  (let* ((input (tls/input tls)) (length (tls-record-length input)))
    (when (and length (> length (+ 5 18432))) (tls-fail :record-overflow 22))
    (when (and length (<= length (length input)) (not (eq (tls/state tls) :closed)))
      (let ((type (aref input 0)) (header (subseq input 0 5)) (fragment (subseq input 5 length)))
        (tls-input-drop tls length)
        (multiple-value-bind (type plain) (tls-unprotect tls type fragment header)
          (tls-content tls type plain))
        t))))

(defun tls-content (tls type plain)
  "Handle a record's PLAIN content of TYPE."
  (case type
    (20 (cond ((eq (tls/version tls) :tls13) nil)        ; the compatibility ChangeCipherSpec
              ((eq (tls/state tls) :change-cipher)
               (unless (tls/pending-write tls) (tls-fail :unexpected-message 10))
               (setf (tls/read tls) (shiftf (tls/pending-write tls) nil) (tls/state tls) :finished12))
              (t (tls-fail :unexpected-message 10))))
    (21 (let ((level (aref plain 0)) (description (aref plain 1)))
          (setf (tls/alert tls) description)
          (cond ((= description 0) (setf (tls/close-received? tls) t (tls/state tls) :closed))
                ((or (= level 2) (/= description 90)) (setf (tls/state tls) :closed) (tls-fail :alert nil (format nil "the server's alert ~D" description))))))
    (22 (map nil (lambda (b) (vector-push-extend b (tls/messages tls))) plain)
        (tls-handshake-messages tls))
    (23 (unless (eq (tls/state tls) :connected) (tls-fail :unexpected-message 10))
        (push plain (tls/plaintext tls)))
    (t (tls-fail :unexpected-message 10))))

(defun tls-handshake-messages (tls)
  "Handle every whole handshake message received."
  (let ((messages (tls/messages tls)))
    (do () ((< (length messages) 4))
      (let ((length (+ 4 (logior (ash (aref messages 1) 16) (ash (aref messages 2) 8) (aref messages 3)))))
        (when (> length (length messages)) (return))
        (let ((message (subseq messages 0 length)) (rest (subseq messages length)))
          (setf (fill-pointer messages) 0)
          (map nil (lambda (b) (vector-push-extend b messages)) rest)
          (tls-handshake tls (aref message 0) message (subseq message 4)))))))

;;; ---- reading a message

(defstruct (reader (:conc-name reader/) (:constructor make-reader (octets &optional (at 0) (end (length octets)))) (:copier nil))
  "A position in OCTETS, which ends at END."
  (octets nil :read-only t) (at 0) (end 0 :read-only t))

(defun read-octets (r n)
  "The next N octets of R."
  (when (> (+ (reader/at r) n) (reader/end r)) (tls-fail :decode-error 50))
  (prog1 (subseq (reader/octets r) (reader/at r) (+ (reader/at r) n)) (incf (reader/at r) n)))
(defun read-u8 (r) "The next octet." (aref (read-octets r 1) 0))
(defun read-u16 (r) "The next two octets' number." (be16 (read-octets r 2) 0))
(defun read-u24 (r) "The next three octets' number." (integer-of-octets (read-octets r 3)))
(defun read-vector8 (r) "A vector with a one-octet length." (read-octets r (read-u8 r)))
(defun read-vector16 (r) "A vector with a two-octet length." (read-octets r (read-u16 r)))
(defun read-vector24 (r) "A vector with a three-octet length." (read-octets r (read-u24 r)))
(defun reader-done? (r) "Whether R has nothing left." (>= (reader/at r) (reader/end r)))

(defun read-extensions (octets)
  "An extensions block's (type . body) list."
  (let ((r (make-reader octets)) (out '()))
    (do () ((reader-done? r) (nreverse out))
      (let ((type (read-u16 r))) (push (cons type (read-vector16 r)) out)))))

;;; ---- the key schedules

(defun hkdf-expand-label (hash secret label context length)
  "TLS 1.3's HKDF-Expand-Label."
  (hkdf-expand hash secret (concat-octets (be16-octets length) (vector8 (ascii-octets (concatenate 'string "tls13 " label))) (vector8 context)) length))

(defun derive-secret (hash secret label transcript-hash)
  "TLS 1.3's Derive-Secret, given the transcript's hash."
  (hkdf-expand-label hash secret label transcript-hash (hash-size hash)))

(defun tls13-traffic-cipher (tls secret)
  "The cipher of a TLS 1.3 traffic SECRET."
  (destructuring-bind (code version aead key-size hash) (tls/suite tls)
    (declare (ignore code version))
    (tls-make-cipher aead (hkdf-expand-label hash secret "key" #() key-size) (hkdf-expand-label hash secret "iv" #() 12))))

(defun tls-prf (hash secret label seed length)
  "TLS 1.2's PRF, P_hash."
  (let ((seed (concat-octets (ascii-octets label) seed)) (out '()) (have 0))
    (do ((a (hmac hash secret seed) (hmac hash secret a))) ((>= have length))
      (let ((block (hmac hash secret a seed))) (push block out) (incf have (length block))))
    (subseq (apply #'concat-octets (nreverse out)) 0 length)))

(defun tls-shared-secret (tls group peer)
  "The secret of our key share for GROUP and the PEER's public octets."
  (let ((share (find group (tls/key-shares tls) :key #'first)))
    (unless share (tls-fail :illegal-parameter 47))
    (let ((secret (ecase group
                    (:x25519 (and (= (length peer) 32) (x25519 (second share) peer)))
                    ((:p256 :p384) (ecdh (curve-named group) (second share) peer)))))
      (when (or (null secret) (every #'zerop secret)) (tls-fail :illegal-parameter 47))
      secret)))

;;; ---- the handshake

(defparameter *hello-retry-random*
  (u8-vector #xCF #x21 #xAD #x74 #xE5 #x9A #x61 #x11 #xBE #x1D #x8C #x02 #x1E #x65 #xB8 #x91
             #xC2 #xA2 #x11 #x16 #x7A #xBB #x8C #x5E #x07 #x9E #x09 #xE2 #xC8 #xA8 #x33 #x9C)
  "A ServerHello's random when it is a HelloRetryRequest.")

(defun tls-expect (tls &rest states)
  "Fail unless the connection is in one of STATES."
  (unless (member (tls/state tls) states) (tls-fail :unexpected-message 10)))

(defun tls-handshake (tls type message body)
  "Handle the handshake MESSAGE of TYPE, whose BODY follows its header."
  (case type
    (2 (tls-expect tls :server-hello) (tls-server-hello tls message body))
    (8 (tls-expect tls :encrypted-extensions) (tls-add-transcript tls message) (tls-encrypted-extensions tls body))
    (13 (tls-expect tls :certificate :key-exchange :hello-done :certificate12)
        (tls-add-transcript tls message) (setf (tls/requested-certificate? tls) t))
    (11 (tls-expect tls :certificate :certificate12) (tls-add-transcript tls message) (tls-certificates tls body))
    (15 (tls-expect tls :certificate-verify) (tls-certificate-verify tls body) (tls-add-transcript tls message))
    (20 (tls-expect tls :finished :finished12) (tls-finished tls message body))
    (12 (tls-expect tls :key-exchange) (tls-add-transcript tls message) (tls-server-key-exchange tls body))
    (14 (tls-expect tls :key-exchange :hello-done) (tls-add-transcript tls message) (tls-hello-done tls))
    (4 (unless (eq (tls/state tls) :connected) (tls-fail :unexpected-message 10)))       ; NewSessionTicket: no resumption
    (24 (unless (and (eq (tls/state tls) :connected) (eq (tls/version tls) :tls13)) (tls-fail :unexpected-message 10))
        (tls-key-update tls body))
    (0 (unless (eq (tls/state tls) :connected) (tls-fail :unexpected-message 10)))       ; HelloRequest: no renegotiation
    (t (tls-fail :unexpected-message 10))))

(defun tls-server-hello (tls message body)
  "A ServerHello, or a HelloRetryRequest."
  (let* ((r (make-reader body)) (legacy (read-u16 r)) (random (read-octets r 32)) (session (read-vector8 r))
         (code (read-u16 r)) (compression (read-u8 r))
         (extensions (if (reader-done? r) '() (read-extensions (read-vector16 r))))
         (version (let ((v (cdr (assoc 43 extensions)))) (if v (be16 v 0) legacy)))
         (suite (find code *tls-suites* :key #'first)))
    (declare (ignore session))
    (unless (and suite (= compression 0)) (tls-fail :illegal-parameter 47))
    (unless (member (if (= version #x0304) :tls13 :tls12) (tls/versions tls)) (tls-fail :protocol-version 70))
    (cond ((= version #x0304)
           (unless (eq (second suite) :tls13) (tls-fail :illegal-parameter 47))
           (setf (tls/version tls) :tls13 (tls/suite tls) suite)
           (if (equalp random *hello-retry-random*)
               (tls-hello-retry tls message extensions)
               (tls13-server-hello tls message random extensions)))
          ((= version #x0303)
           (unless (eq (second suite) :tls12) (tls-fail :illegal-parameter 47))
           ;; a TLS 1.3 server that offers 1.2 says so at the end of its random
           (when (and (member :tls13 (tls/versions tls))
                      (equalp (subseq random 24) (u8-vector #x44 #x4F #x57 #x4E #x47 #x52 #x44 #x01)))
             (tls-fail :illegal-parameter 47))
           (setf (tls/version tls) :tls12 (tls/suite tls) suite (tls/server-random tls) random
                 (tls/extended-master? tls) (and (assoc 23 extensions) t))
           (tls-alpn-result tls extensions)
           (tls-add-transcript tls message)
           (setf (tls/state tls) :certificate12))
          (t (tls-fail :protocol-version 70)))))

(defun tls-hello-retry (tls message extensions)
  "The server wants another key share: the transcript begins again with the first ClientHello's hash."
  (let ((group (cdr (assoc (let ((g (cdr (assoc 51 extensions)))) (and g (be16 g 0))) *tls-groups*))))
    (when (or (null group) (tls/server-random tls)) (tls-fail :illegal-parameter 47))
    (setf (tls/server-random tls) *hello-retry-random*)
    (let ((first-hash (digest (tls-hash tls) (tls/transcript tls))))
      (setf (fill-pointer (tls/transcript tls)) 0)
      (tls-add-transcript tls (handshake-message 254 first-hash))
      (tls-add-transcript tls message)
      (let* ((cookie (cdr (assoc 44 extensions))) (hello (tls-client-hello tls group cookie)))
        (setf (tls/hello tls) hello)
        (tls-add-transcript tls hello)
        (tls-send tls 20 #(1))                           ; middlebox compatibility
        (tls-send tls 22 hello)))))

(defun tls13-server-hello (tls message random extensions)
  "A TLS 1.3 ServerHello: the handshake secrets, the handshake ciphers."
  (setf (tls/server-random tls) random)
  (let* ((share (cdr (assoc 51 extensions))) (hash (tls-hash tls)))
    (unless share (tls-fail :missing-extension 109))
    (let* ((r (make-reader share)) (group (cdr (assoc (read-u16 r) *tls-groups*))) (peer (read-vector16 r))
           (shared (tls-shared-secret tls group peer)))
      (setf (tls/group tls) group)
      (tls-add-transcript tls message)
      (let* ((zeros (make-array (hash-size hash) :element-type '(unsigned-byte 8) :initial-element 0))
             (early (hkdf-extract hash nil zeros))
             (handshake (hkdf-extract hash (derive-secret hash early "derived" (digest hash #())) shared))
             (transcript (tls-transcript-hash tls)))
        (setf (tls/handshake-secret tls) handshake
              (tls/client-secret tls) (derive-secret hash handshake "c hs traffic" transcript)
              (tls/server-secret tls) (derive-secret hash handshake "s hs traffic" transcript)
              (tls/read tls) (tls13-traffic-cipher tls (tls/server-secret tls))
              (tls/state tls) :encrypted-extensions)))))

(defun tls-alpn-result (tls extensions)
  "Note the protocol the server chose among those offered."
  (let ((alpn (cdr (assoc 16 extensions))))
    (when alpn
      (let ((name (map 'string #'code-char (read-vector8 (make-reader (read-vector16 (make-reader alpn)))))))
        (unless (member name (tls/alpn tls) :test #'string=) (tls-fail :illegal-parameter 47))
        (setf (tls/protocol tls) name)))))

(defun tls-encrypted-extensions (tls body)
  "TLS 1.3's EncryptedExtensions: the ALPN result."
  (tls-alpn-result tls (read-extensions (read-vector16 (make-reader body))))
  (setf (tls/state tls) :certificate))

(defun tls-certificates (tls body)
  "The server's Certificate message: its chain, checked against the roots."
  (let* ((r (make-reader body)) (tls13? (eq (tls/version tls) :tls13)) (certificates '()))
    (when tls13? (read-vector8 r))
    (let ((list (make-reader (read-vector24 r))))
      (do () ((reader-done? list))
        (push (handler-case (parse-certificate (read-vector24 list)) (error () (tls-fail :bad-certificate 42))) certificates)
        (when tls13? (read-vector16 list))))
    (setq certificates (nreverse certificates))
    (when (null certificates) (tls-fail :certificate-required 116))
    (setf (tls/certificates tls) certificates)
    (multiple-value-bind (verdict chain)
        (certificate-chain certificates (tls/roots tls) :host (and (tls/check-host? tls) (tls-host-identity (tls/host tls))))
      (cond ((eq verdict :ok) (setf (tls/chain tls) chain))
            ((tls/verify? tls) (tls-fail verdict (case verdict (:expired 45) (:bad-signature 51) (t 42))))
            (t (setf (tls/certificate-problem tls) verdict))))
    (setf (tls/state tls) (if tls13? :certificate-verify :key-exchange))))

(defun tls-host-identity (host)
  "What the certificate must name for HOST: the name, or an address literal's octets."
  (cond ((null host) nil)
        ((and (not (find #\: host)) (every (lambda (c) (or (digit-char-p c) (char= c #\.))) host))
         (let ((parts (ignore-errors (mapcar #'parse-integer (split-on #\. host)))))
           (if (and (= (length parts) 4) (every (lambda (p) (<= 0 p 255)) parts)) (coerce parts '(vector (unsigned-byte 8))) host)))
        (t host)))

(defun split-on (character string)
  "The parts of STRING between occurrences of CHARACTER."
  (let ((out '()) (start 0))
    (do ((at (position character string) (position character string :start start))) ((null at) (nreverse (cons (subseq string start) out)))
      (push (subseq string start at) out)
      (setq start (1+ at)))))

(defun tls-check-signature (tls scheme data signature)
  "Fail unless SIGNATURE by SCHEME is the server certificate's of DATA."
  (let ((entry (find scheme *tls-signature-schemes* :key #'first)))
    (unless entry (tls-fail :illegal-parameter 47))
    (setf (tls/signature-scheme tls) scheme)
    (unless (signature-valid? (certificate/key (first (tls/certificates tls))) (rest entry) data signature)
      (tls-fail :decrypt-error 51))))

(defun tls-certificate-verify (tls body)
  "TLS 1.3's CertificateVerify: the server's signature of the transcript."
  (let* ((r (make-reader body)) (scheme (read-u16 r)) (signature (read-vector16 r)))
    (tls-check-signature tls scheme
                         (concat-octets (make-array 64 :element-type '(unsigned-byte 8) :initial-element 32)
                                        (ascii-octets "TLS 1.3, server CertificateVerify") #(0) (tls-transcript-hash tls))
                         signature)
    (setf (tls/state tls) :finished)))

(defun tls-finished (tls message body)
  "The server's Finished: checked, and for TLS 1.3 the client's flight and the application ciphers follow."
  (let ((hash (tls-hash tls)))
    (if (eq (tls/version tls) :tls13)
        (let ((expected (hmac hash (hkdf-expand-label hash (tls/server-secret tls) "finished" #() (hash-size hash)) (tls-transcript-hash tls))))
          (unless (octets-equal? expected body) (tls-fail :decrypt-error 51))
          (tls-add-transcript tls message)
          (let* ((transcript (tls-transcript-hash tls))
                 (master (hkdf-extract hash (derive-secret hash (tls/handshake-secret tls) "derived" (digest hash #()))
                                       (make-array (hash-size hash) :element-type '(unsigned-byte 8) :initial-element 0)))
                 (client-ap (derive-secret hash master "c ap traffic" transcript))
                 (server-ap (derive-secret hash master "s ap traffic" transcript)))
            (tls-send tls 20 #(1))
            (setf (tls/write tls) (tls13-traffic-cipher tls (tls/client-secret tls)))
            (when (tls/requested-certificate? tls)
              (let ((certificate (handshake-message 11 (concat-octets #(0) (vector24 #())))))
                (tls-add-transcript tls certificate)
                (tls-send tls 22 certificate)))
            (let ((finished (handshake-message 20 (hmac hash (hkdf-expand-label hash (tls/client-secret tls) "finished" #() (hash-size hash))
                                                        (tls-transcript-hash tls)))))
              (tls-add-transcript tls finished)
              (tls-send tls 22 finished))
            (setf (tls/master-secret tls) master (tls/client-secret tls) client-ap (tls/server-secret tls) server-ap
                  (tls/write tls) (tls13-traffic-cipher tls client-ap) (tls/read tls) (tls13-traffic-cipher tls server-ap)
                  (tls/state tls) :connected)))
        (let ((expected (tls-prf hash (tls/master-secret tls) "server finished" (tls-transcript-hash tls) 12)))
          (unless (octets-equal? expected body) (tls-fail :decrypt-error 51))
          (tls-add-transcript tls message)
          (setf (tls/state tls) :connected)))))

(defun tls-key-update (tls body)
  "TLS 1.3's KeyUpdate: the server's next keys, and ours when it asks."
  (let ((hash (tls-hash tls)))
    (setf (tls/server-secret tls) (hkdf-expand-label hash (tls/server-secret tls) "traffic upd" #() (hash-size hash))
          (tls/read tls) (tls13-traffic-cipher tls (tls/server-secret tls)))
    (when (and (> (length body) 0) (= (aref body 0) 1))
      (tls-send tls 22 (handshake-message 24 #(0)))
      (setf (tls/client-secret tls) (hkdf-expand-label hash (tls/client-secret tls) "traffic upd" #() (hash-size hash))
            (tls/write tls) (tls13-traffic-cipher tls (tls/client-secret tls))))))

;;; ---- TLS 1.2's ECDHE handshake

(defun tls-server-key-exchange (tls body)
  "TLS 1.2's ServerKeyExchange: the server's ephemeral point, signed with the randoms."
  (let* ((r (make-reader body)) (curve-type (read-u8 r)) (code (read-u16 r)) (point (read-vector8 r))
         (params (subseq body 0 (reader/at r))) (scheme (read-u16 r)) (signature (read-vector16 r))
         (group (cdr (assoc code *tls-groups*))))
    (unless (and (= curve-type 3) group) (tls-fail :illegal-parameter 47))
    (tls-check-signature tls scheme (concat-octets (tls/client-random tls) (tls/server-random tls) params) signature)
    (setf (tls/server-key-exchange tls) (list group point) (tls/group tls) group (tls/state tls) :hello-done)))

(defun tls-hello-done (tls)
  "TLS 1.2's ServerHelloDone: our key share, ChangeCipherSpec and Finished."
  (unless (tls/server-key-exchange tls) (tls-fail :unexpected-message 10))
  (destructuring-bind (group point) (tls/server-key-exchange tls)
    (multiple-value-bind (private public) (tls-key-share group)
      (setf (tls/key-shares tls) (list (list group private public)))
      (let ((shared (tls-shared-secret tls group point)) (hash (tls-hash tls)))
        (when (tls/requested-certificate? tls)
          (let ((certificate (handshake-message 11 (vector24 #()))))
            (tls-add-transcript tls certificate) (tls-send tls 22 certificate)))
        (let ((exchange (handshake-message 16 (vector8 public))))
          (tls-add-transcript tls exchange)
          (tls-send tls 22 exchange))
        (setf (tls/master-secret tls)
              (if (tls/extended-master? tls)
                  (tls-prf hash shared "extended master secret" (tls-transcript-hash tls) 48)
                  (tls-prf hash shared "master secret" (concat-octets (tls/client-random tls) (tls/server-random tls)) 48)))
        (destructuring-bind (code version aead key-size suite-hash) (tls/suite tls)
          (declare (ignore code version suite-hash))
          (let* ((iv-size (if (eq aead :aes-gcm) 4 12))
                 (block (tls-prf hash (tls/master-secret tls) "key expansion" (concat-octets (tls/server-random tls) (tls/client-random tls))
                                 (* 2 (+ key-size iv-size))))
                 (client-key (subseq block 0 key-size)) (server-key (subseq block key-size (* 2 key-size)))
                 (client-iv (subseq block (* 2 key-size) (+ (* 2 key-size) iv-size)))
                 (server-iv (subseq block (+ (* 2 key-size) iv-size))))
            (tls-send tls 20 #(1))
            (setf (tls/write tls) (tls-make-cipher aead client-key client-iv (eq aead :aes-gcm))
                  (tls/pending-write tls) (tls-make-cipher aead server-key server-iv (eq aead :aes-gcm)))
            (let ((finished (handshake-message 20 (tls-prf hash (tls/master-secret tls) "client finished" (tls-transcript-hash tls) 12))))
              (tls-add-transcript tls finished)
              (tls-send tls 22 finished))
            (setf (tls/state tls) :change-cipher)))))))

;;; ---- after the handshake

(defun tls-encrypt (tls plaintext)
  "The records of PLAINTEXT, application data."
  (unless (eq (tls/state tls) :connected) (tls-fail :not-connected nil))
  (tls-send tls 23 plaintext)
  (tls-take-output tls))

(defun tls-close (tls)
  "The close_notify alert's record, the first time; the connection sends nothing more."
  (unless (tls/close-sent? tls)
    (setf (tls/close-sent? tls) t)
    (tls-send-alert tls 1 0))
  (prog1 (tls-take-output tls) (setf (tls/state tls) :closed)))

(defun tls-suite-name (tls)
  "The name of the connection's suite."
  (case (first (tls/suite tls))
    (#x1301 "TLS_AES_128_GCM_SHA256") (#x1302 "TLS_AES_256_GCM_SHA384") (#x1303 "TLS_CHACHA20_POLY1305_SHA256")
    (#xC02B "TLS_ECDHE_ECDSA_WITH_AES_128_GCM_SHA256") (#xC02F "TLS_ECDHE_RSA_WITH_AES_128_GCM_SHA256")
    (#xC02C "TLS_ECDHE_ECDSA_WITH_AES_256_GCM_SHA384") (#xC030 "TLS_ECDHE_RSA_WITH_AES_256_GCM_SHA384")
    (#xCCA9 "TLS_ECDHE_ECDSA_WITH_CHACHA20_POLY1305_SHA256") (#xCCA8 "TLS_ECDHE_RSA_WITH_CHACHA20_POLY1305_SHA256")))

(defun tls-header-size (tls)
  "How many octets come before the plaintext in a protected record: the header, and TLS 1.2's explicit nonce."
  (if (and (eq (tls/version tls) :tls12) (eq (third (tls/suite tls)) :aes-gcm)) 13 5))

(defun tls-trailer-size (tls)
  "How many octets come after the plaintext in a protected record: the tag, and TLS 1.3's content type."
  (if (eq (tls/version tls) :tls13) 17 16))
