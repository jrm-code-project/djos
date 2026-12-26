;;; -*- mode: lisp; -*-
;;; Cryptography, certificates and TLS on the host (D152).  clc-runtime/crypto.lisp, x509.lisp and tls.lisp
;;; are portable Common Lisp: their forms are evaluated here in DJOS-TLS and checked against the standards'
;;; vectors, and the TLS client against OpenSSL's s_server when the host has openssl.

(defpackage "DJOS-TLS" (:use "COMMON-LISP")
  (:documentation "Host namespace for the portable cryptography, X.509 and TLS client of the runtime (D152).")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))

(in-package "DJOS-TLS")

(defvar *test-random* (make-random-state t) "The host's stand-in for the target's ChaCha20 generator.")

(defun secure-random-octets (n)
  "N random octets (on the target, random.lisp's; here SBCL's generator: tests only)."
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (random 256 *test-random*)))))

(in-package "DJOS-CLC-TEST")

(defun load-tls-core ()
  "Evaluate the forms of clc-runtime/bytes.lisp, sha256.lisp, crypto.lisp, x509.lisp and tls.lisp in DJOS-TLS."
  (let ((*package* (find-package "DJOS-TLS")))
    (dolist (file '("bytes" "sha256" "crypto" "x509" "tls"))
      (with-open-file (in (asdf:system-relative-pathname "djos-clc" (format nil "clc-runtime/~A.lisp" file)))
        (do ((form (read in nil in) (read in nil in)))
            ((eq form in))
          (unless (and (consp form) (member (symbol-name (car form)) '("IN-PACKAGE" "IMPORT") :test #'string=))
            (eval form)))))))

(load-tls-core)

(in-suite clc)

(defun tls-hex (octets)
  "OCTETS in lower-case hexadecimal."
  (format nil "~(~{~2,'0X~}~)" (coerce octets 'list)))

(test crypto-vectors
  "The hashes, HMAC and HKDF, AES, GCM, ChaCha20-Poly1305 and X25519 against FIPS 180/197, NIST's GCM test case 4,
RFC 4231, RFC 5869, RFC 7748 and RFC 8439."
  (is (string= "a9993e364706816aba3e25717850c26c9cd0d89d" (tls-hex (djos-tls::sha1-octets (text-octets "abc")))))
  (is (string= "cb00753f45a35e8bb5a03d699ac65007272c32ab0eded1631a8b605a43ff5bed8086072ba1e7cc2358baeca134c825a7"
               (tls-hex (djos-tls::sha384-octets (text-octets "abc")))))
  (is (string= "204a8fc6dda82f0a0ced7beb8e08a41657c16ef468b228a8279be331a703c33596fd15c13b1b07f9aa1d3bea57789ca031ad85c7a71dd70354ec631238ca3445"
               (tls-hex (djos-tls::sha512-octets (text-octets "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq")))))
  (is (string= "f7bc83f430538424b13298e6aa6fb143ef4d59a14946175997479dbc2d1a3cd8"
               (tls-hex (djos-tls::hmac :sha256 (text-octets "key") (text-octets "The quick brown fox jumps over the lazy dog")))))
  (is (string= "3cb25f25faacd57a90434f64d0362f2a2d2d0a90cf1a5a4c5db02d56ecc4c5bf34007208d5b887185865"
               (tls-hex (djos-tls::hkdf-expand :sha256 (djos-tls::hkdf-extract :sha256 (hex-octets "000102030405060708090a0b0c")
                                                                               (hex-octets "0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b0b"))
                                               (hex-octets "f0f1f2f3f4f5f6f7f8f9") 42))))
  (let ((out (make-array 16 :element-type '(unsigned-byte 8))))
    (djos-tls::aes-encrypt-block (djos-tls::aes-key-schedule (hex-octets "000102030405060708090a0b0c0d0e0f")) (hex-octets "00112233445566778899aabbccddeeff") 0 out 0)
    (is (string= "69c4e0d86a7b0430d8cdb78070b4c55a" (tls-hex out)))
    (djos-tls::aes-encrypt-block (djos-tls::aes-key-schedule (hex-octets "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f"))
                                 (hex-octets "00112233445566778899aabbccddeeff") 0 out 0)
    (is (string= "8ea2b7ca516745bfeafc49904b496089" (tls-hex out))))
  (let* ((gcm (djos-tls::make-gcm (hex-octets "feffe9928665731c6d6a8f9467308308")))
         (nonce (hex-octets "cafebabefacedbaddecaf888")) (aad (hex-octets "feedfacedeadbeeffeedfacedeadbeefabaddad2"))
         (plain (hex-octets "d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a721c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b39"))
         (sealed (djos-tls::gcm-seal gcm nonce aad plain)))
    (is (string= "42831ec2217774244b7221b784d0d49ce3aa212f2c02a4e035c17e2329aca12e21d514b25466931c7d8f6a5aac84aa051ba30b396a0aac973d58e0915bc94fbc3221a5db94fae95ae7121a47"
                 (tls-hex sealed)))
    (is (equalp plain (djos-tls::gcm-open gcm nonce aad sealed)))
    (setf (aref sealed 3) (logxor (aref sealed 3) 1))
    (is (null (djos-tls::gcm-open gcm nonce aad sealed)) "a changed ciphertext is refused"))
  (let* ((key (hex-octets "808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f"))
         (nonce (hex-octets "070000004041424344454647")) (aad (hex-octets "50515253c0c1c2c3c4c5c6c7"))
         (plain (text-octets "Ladies and Gentlemen of the class of '99: If I could offer you only one tip for the future, sunscreen would be it."))
         (sealed (djos-tls::chacha20-poly1305-seal key nonce aad plain)))
    (is (string= "1ae10b594f09e26a7e902ecbd0600691" (tls-hex (subseq sealed (- (length sealed) 16)))))
    (is (string= "d31a8d34648e60db7b86afbc53ef7ec2" (tls-hex (subseq sealed 0 16))))
    (is (equalp plain (djos-tls::chacha20-poly1305-open key nonce aad sealed))))
  (is (string= "c3da55379de9c6908e94ea4df28d084f32eccf03491c71f754b4075577a28552"
               (tls-hex (djos-tls::x25519 (hex-octets "a546e36bf0527c9d3b16154b82465edd62144c0ac1fc5a18506a2244ba449ac4")
                                          (hex-octets "e6db6867583030db3594c1a424b15f7c726624ec26b3353b10a903a6d0ab1c4c"))))))

(test crypto-curves-and-rsa
  "ECDH agrees and ECDSA verifies on P-256 and P-384; X25519 agrees; RSA's PKCS #1 v1.5 and PSS signatures made here
verify, and changed ones do not."
  (dolist (curve (list djos-tls::*p256* djos-tls::*p384*))
    (multiple-value-bind (a public-a) (djos-tls::ec-key-pair curve (djos-tls::secure-random-octets 56))
      (multiple-value-bind (b public-b) (djos-tls::ec-key-pair curve (djos-tls::secure-random-octets 56))
        (is (equalp (djos-tls::ecdh curve a public-b) (djos-tls::ecdh curve b public-a)))
        (let* ((digest (djos-tls::sha256-octets (text-octets "message")))
               (signature (djos-tls::ecdsa-sign curve a digest (djos-tls::secure-random-octets 56))))
          (is (djos-tls::ecdsa-verify? curve public-a digest (first signature) (second signature)))
          (is (not (djos-tls::ecdsa-verify? curve public-b digest (first signature) (second signature))))))))
  (let* ((a (djos-tls::secure-random-octets 32)) (b (djos-tls::secure-random-octets 32)))
    (is (equalp (djos-tls::x25519 a (djos-tls::x25519-base b)) (djos-tls::x25519 b (djos-tls::x25519-base a)))))
  ;; a small RSA key (two 512-bit primes from SBCL's PRNG are enough for a round trip)
  (flet ((prime (bits)
           (do ((n (logior (ash 1 (1- bits)) 1 (random (ash 1 (1- bits)) djos-tls::*test-random*)) (+ n 2)))
               ((every (lambda (base) (= 1 (djos-tls::mod-expt base (1- n) n))) '(2 3 5 7 11 13 17 19 23 29 31 37)) n))))
    (let* ((p (prime 512)) (q (prime 512)) (n (* p q)) (e 65537) (d (djos-tls::mod-inverse e (* (1- p) (1- q))))
           (digest (djos-tls::sha256-octets (text-octets "signed"))))
      (when d
        (let ((pkcs1 (djos-tls::rsa-pkcs1-sign n d p q :sha256 digest))
              (pss (djos-tls::rsa-pss-sign n d p q :sha256 digest (djos-tls::secure-random-octets 32))))
          (is (djos-tls::rsa-pkcs1-verify? n e :sha256 digest pkcs1))
          (is (djos-tls::rsa-pss-verify? n e :sha256 digest pss))
          (setf (aref pss 10) (logxor (aref pss 10) 1))
          (is (not (djos-tls::rsa-pss-verify? n e :sha256 digest pss)))
          (is (not (djos-tls::rsa-pkcs1-verify? n e :sha256 (djos-tls::sha256-octets (text-octets "other")) pkcs1))))))))

(defun openssl-certificate (openssl directory name issuer extensions)
  "Make in DIRECTORY, with OPENSSL, a key and a certificate for NAME with the lines EXTENSIONS of its configuration,
signed by ISSUER, a name made so before, or by itself when that is NIL.  Returns the parsed certificate."
  (flet ((file (name type) (format nil "~A.~A" name type))
         (openssl-run (&rest arguments)
           (uiop:run-program (cons openssl arguments) :directory (uiop:native-namestring directory) :output nil :error-output nil)))
    (with-open-file (out (merge-pathnames (file name "cnf") directory) :direction :output :if-exists :supersede)
      (format out "~{~A~%~}" extensions))
    (openssl-run "req" "-newkey" "ec" "-pkeyopt" "ec_paramgen_curve:P-256" "-nodes" "-keyout" (file name "key") "-out" (file name "csr")
         "-subj" (format nil "/CN=~A" name))
    (apply #'openssl-run "x509" "-req" "-in" (file name "csr") "-days" "300" "-extfile" (file name "cnf") "-out" (file name "pem")
           (if issuer
               (list "-CA" (file issuer "pem") "-CAkey" (file issuer "key") "-CAcreateserial")
               (list "-signkey" (file name "key"))))
    (djos-tls::parse-certificate
     (first (djos-tls::pem-certificates (uiop:read-file-string (merge-pathnames (file name "pem") directory)))))))

(test certificate-constraints
  "CERTIFICATE-CHAIN heeds what a certificate restricts (TECHNICAL-DEBT.md 14): a CA's path length and key usage, a
certificate's purpose, and a critical extension it does not know, name constraints among them; OpenSSL's verify
refuses the same chains."
  (let ((openssl (host-openssl)))
    (if (null openssl)
        (skip "no openssl on the host")
        (let ((directory (merge-pathnames (format nil "djos-chains-~36R/" (random (expt 36 8) (make-random-state t))) (uiop:temporary-directory)))
              (made (make-hash-table :test #'equal)) (ca "basicConstraints=critical,CA:TRUE") (host "subjectAltName=DNS:a.test"))
          (ensure-directories-exist directory)
          (unwind-protect
               (progn
                 (mapc (lambda (entry)
                         (destructuring-bind (name issuer &rest extensions) entry
                           (setf (gethash name made) (openssl-certificate openssl directory name issuer extensions))))
                       `(("root" nil ,ca)
                         ("good" "root" ,host)
                         ("last" "root" "basicConstraints=critical,CA:TRUE,pathlen:0" "keyUsage=critical,keyCertSign")
                         ("by-last" "last" ,host "extendedKeyUsage=serverAuth")
                         ("too-deep" "last" ,ca)
                         ("by-too-deep" "too-deep" ,host)
                         ("no-signer" "root" ,ca "keyUsage=critical,digitalSignature")
                         ("by-no-signer" "no-signer" ,host)
                         ("client" "root" ,host "extendedKeyUsage=critical,clientAuth")
                         ("strange" "root" ,host "1.2.3.4=critical,DER:0500")
                         ("known" "root" ,host "1.2.3.4=DER:0500")
                         ("named" "root" ,ca "nameConstraints=critical,permitted;DNS:.other.test")
                         ("by-named" "named" ,host)))
                 (flet ((verdict (names &optional (purpose "1.3.6.1.5.5.7.3.1"))
                          (values (djos-tls::certificate-chain (mapcar (lambda (name) (gethash name made)) names)
                                                               (list (gethash "root" made)) :host "a.test" :purpose purpose))))
                   (is (eq :ok (verdict '("good"))))
                   (is (eq :ok (verdict '("known"))))
                   (is (eq :ok (verdict '("by-last" "last"))))
                   (is (eq :invalid-ca (verdict '("by-too-deep" "too-deep" "last"))))
                   (is (eq :invalid-ca (verdict '("by-no-signer" "no-signer"))))
                   (is (eq :wrong-usage (verdict '("client"))))
                   (is (eq :ok (verdict '("client") nil)))
                   (is (eq :critical-extension (verdict '("strange"))))
                   (is (eq :critical-extension (verdict '("by-named" "named"))))
                   ;; a certificate that may not be an issuer at all
                   (is (not (eq :ok (verdict '("by-last" "good")))))))
            (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))))

(defun tls-fetch (port host roots &rest options)
  "Connect to 127.0.0.1:PORT with the runtime's TLS client for HOST, trusting ROOTS, send a GET and return the answer,
and the client; or the TLS-ERROR's reason."
  (require :sb-bsd-sockets)
  (let* ((socket (make-instance (sock "INET-SOCKET") :type :stream :protocol :tcp))
         (tls (apply #'djos-tls::make-tls-client host :roots roots options))
         (buffer (make-array 16384 :element-type '(unsigned-byte 8)))
         (answer (make-string-output-stream)) (sent nil))
    (funcall (sock "SOCKET-CONNECT") socket #(127 0 0 1) port)
    (flet ((out (octets) (when (plusp (length octets)) (funcall (sock "SOCKET-SEND") socket octets nil))))
      (unwind-protect
           (handler-case
               (progn
                 (out (djos-tls::tls-start tls))
                 (let next ()
                   (let ((n (nth-value 1 (funcall (sock "SOCKET-RECEIVE") socket buffer nil))))
                     (unless (or (null n) (= n 0))
                       (let ((state (djos-tls::tls-receive tls (subseq buffer 0 n))))
                         (out (djos-tls::tls-take-output tls))
                         (map nil (lambda (c) (write-char (code-char c) answer)) (djos-tls::tls-take-plaintext tls))
                         (when (and (eq state :connected) (not sent))
                           (setq sent t)
                           (out (djos-tls::tls-encrypt tls (text-octets (format nil "GET / HTTP/1.0~C~C~C~C" #\Return #\Newline #\Return #\Newline)))))
                         (unless (eq state :closed) (next))))))
                 (values (get-output-stream-string answer) tls))
             (djos-tls::tls-error (c) (djos-tls::tls-error-reason c)))
        (funcall (sock "SOCKET-CLOSE") socket)))))

(test tls-against-openssl
  "The runtime's TLS client against OpenSSL's s_server: TLS 1.3 and 1.2, RSA and ECDSA certificates, AES-GCM and
ChaCha20-Poly1305, X25519, P-256 and P-384 (a HelloRetryRequest), the certificate's chain and name checked; a wrong
name, an untrusted root and a TLS 1.2-only client with a TLS 1.3 server."
  (let ((openssl (host-openssl)))
    (if (null openssl)
        (skip "no openssl on the host")
        (let* ((directory (merge-pathnames (format nil "djos-tls-~36R/" (random (expt 36 8) (make-random-state t))) (uiop:temporary-directory)))
               (servers '()))
          (ensure-directories-exist directory)
          (make-test-pki openssl directory)
          (unwind-protect
               (let* ((roots (mapcar (lambda (kind) (djos-tls::parse-certificate
                                                     (first (djos-tls::pem-certificates (uiop:read-file-string (merge-pathnames (format nil "ca-~A.pem" kind) directory))))))
                                     '("rsa" "ec")))
                      (cases '(("rsa" ("-tls1_3") :tls13 "TLS_AES_128_GCM_SHA256" :x25519)
                               ("ec" ("-tls1_3") :tls13 "TLS_AES_128_GCM_SHA256" :x25519)
                               ("rsa" ("-tls1_2") :tls12 "TLS_ECDHE_RSA_WITH_AES_128_GCM_SHA256" :x25519)
                               ("ec" ("-tls1_2") :tls12 "TLS_ECDHE_ECDSA_WITH_AES_128_GCM_SHA256" :x25519)
                               ("rsa" ("-tls1_3" "-ciphersuites" "TLS_CHACHA20_POLY1305_SHA256") :tls13 "TLS_CHACHA20_POLY1305_SHA256" :x25519)
                               ("rsa" ("-tls1_3" "-ciphersuites" "TLS_AES_256_GCM_SHA384" "-groups" "P-384") :tls13 "TLS_AES_256_GCM_SHA384" :p384)
                               ("ec" ("-tls1_2" "-cipher" "ECDHE-ECDSA-CHACHA20-POLY1305") :tls12 "TLS_ECDHE_ECDSA_WITH_CHACHA20_POLY1305_SHA256" :x25519)
                               ("rsa" ("-tls1_2" "-cipher" "ECDHE-RSA-AES256-GCM-SHA384" "-named_curve" "P-256") :tls12 "TLS_ECDHE_RSA_WITH_AES_256_GCM_SHA384" :p256)
                               ("rsa" () :tls13 "TLS_AES_128_GCM_SHA256" :x25519)))
                      (ports (mapcar (lambda (case) (declare (ignore case)) (unused-tcp-port)) cases)))
                 (mapc (lambda (case port)
                         (destructuring-bind (kind options &rest expected) case
                           (declare (ignore expected))
                           (push (uiop:launch-program (list* openssl "s_server" "-accept" (princ-to-string port) "-www"
                                                             "-cert" (format nil "leaf-~A.pem" kind) "-key" (format nil "leaf-~A.key" kind) options)
                                                      :directory (uiop:native-namestring directory) :output nil :error-output nil :input :stream)
                                 servers)))
                       cases ports)
                 (sleep 1)
                 (mapc (lambda (case port)
                         (destructuring-bind (version suite group) (cddr case)
                           (multiple-value-bind (answer tls) (tls-fetch port "localhost" roots)
                             (is (and (stringp answer) (search "HTTP/1.0 200 ok" answer)) "~A on ~D: ~S" suite port answer)
                             (when tls
                               (is (eq version (djos-tls::tls/version tls)))
                               (is (string= suite (djos-tls::tls-suite-name tls)))
                               (is (eq group (djos-tls::tls/group tls)))))))
                       cases ports)
                 (is (eq :name-mismatch (tls-fetch (first ports) "wrong.example" roots)))
                 (is (eq :untrusted-root (tls-fetch (first ports) "localhost" (rest roots))))
                 (multiple-value-bind (answer tls) (tls-fetch (car (last ports)) "localhost" roots :versions '(:tls12))
                   (is (and (stringp answer) (search "200 ok" answer)) "~S" answer)
                   (when tls (is (eq :tls12 (djos-tls::tls/version tls))))))
            (dolist (server servers) (ignore-errors (uiop:terminate-process server :urgent t)))
            (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))))
