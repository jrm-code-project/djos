;;; -*- mode: lisp; -*-
;;;; x509.lisp -- certificates (RFC 5280) for TLS (D152): DER, the fields a TLS client checks, signatures by
;;;; RSA and ECDSA keys, a chain built up to a trusted certificate, and host names.  Portable Common Lisp, which
;;;; the host also evaluates (clc/clc-tls.lisp).

(in-package "DJOS-SYSTEM")

;;; ---- DER

(defstruct (der (:conc-name der/) (:constructor make-der (octets tag start content end)) (:copier nil))
  "An element of a DER encoding: its tag octet, and where it begins, its content begins and it ends in OCTETS."
  (octets nil :read-only t) (tag 0 :read-only t) (start 0 :read-only t) (content 0 :read-only t) (end 0 :read-only t))

(define-condition der-error (error) ((what :initarg :what :reader der-error-what))
  (:report (lambda (c stream) (format stream "Bad DER: ~A." (der-error-what c))))
  (:documentation "Signaled for octets that are not the DER they should be."))

(defun der-at (octets start &optional (limit (length octets)))
  "The DER element of OCTETS at START, which ends by LIMIT."
  (when (>= (+ start 2) (1+ limit)) (error 'der-error :what "truncated"))
  (let ((tag (aref octets start)) (first (aref octets (1+ start))))
    (when (= (logand tag 31) 31) (error 'der-error :what "a tag of more than one octet"))
    (multiple-value-bind (length content)
        (if (< first 128)
            (values first (+ start 2))
            (let ((count (logand first 127)))
              (when (or (= count 0) (> count 4) (> (+ start 2 count) limit)) (error 'der-error :what "a length"))
              (values (integer-of-octets octets (+ start 2) (+ start 2 count)) (+ start 2 count))))
      (when (> (+ content length) limit) (error 'der-error :what "an element past its container"))
      (make-der octets tag start content (+ content length)))))

(defun der-parse (octets)
  "The DER element that OCTETS are."
  (der-at octets 0))

(defun der-children (der)
  "The elements DER, a constructed one, holds."
  (let ((out '()) (octets (der/octets der)) (end (der/end der)))
    (do ((at (der/content der) (der/end (first out)))) ((>= at end) (nreverse out))
      (push (der-at octets at end) out))))

(defun der-bytes (der) "The content octets of DER." (subseq (der/octets der) (der/content der) (der/end der)))
(defun der-whole (der) "The octets of DER, its tag and length too." (subseq (der/octets der) (der/start der) (der/end der)))
(defun der-integer (der) "The INTEGER DER's value." (let ((n (integer-of-octets (der/octets der) (der/content der) (der/end der))))
                                                       (if (and (> (der/end der) (der/content der)) (logbitp 7 (aref (der/octets der) (der/content der))))
                                                           (- n (ash 1 (* 8 (- (der/end der) (der/content der)))))
                                                           n)))

(defun der-oid (der)
  "The OBJECT IDENTIFIER DER in dotted text."
  (let ((octets (der/octets der)) (parts '()) (value 0))
    (do ((i (der/content der) (1+ i))) ((>= i (der/end der)))
      (setq value (logior (ash value 7) (logand (aref octets i) 127)))
      (unless (logbitp 7 (aref octets i))
        (push value parts) (setq value 0)))
    (setq parts (nreverse parts))
    (when parts
      (let ((first (first parts)))
        (setq parts (list* (min 2 (floor first 40)) (- first (* 40 (min 2 (floor first 40)))) (rest parts)))))
    (format nil "~{~D~^.~}" parts)))

(defun der-string (der)
  "The text of a string DER: UTF-8, printable, IA5 or T61 as bytes, BMP as UTF-16."
  (let ((octets (der-bytes der)))
    (if (= (der/tag der) #x1E)
        (let ((s (make-string (floor (length octets) 2))))
          (dotimes (i (length s) s) (setf (char s i) (code-char (+ (ash (aref octets (* 2 i)) 8) (aref octets (1+ (* 2 i))))))))
        (map 'string #'code-char octets))))

(defun der-time (der)
  "The universal time of a UTCTime or GeneralizedTime DER."
  (let* ((text (der-string der)) (utc? (= (der/tag der) #x17))
         (at (if utc? 2 4))
         (year (parse-integer text :start 0 :end at)))
    (when utc? (setq year (if (< year 50) (+ 2000 year) (+ 1900 year))))
    (flet ((field (k) (parse-integer text :start (+ at (* 2 k)) :end (+ at 2 (* 2 k)))))
      (encode-universal-time (if (>= (length text) (+ at 12)) (field 4) 0) (field 3) (field 2) (field 1) (field 0) year 0))))

(defun base64-decode (text)
  "The octets of the base64 TEXT, whose other characters are skipped."
  (let ((out (make-array (floor (* 3 (length text)) 4) :element-type '(unsigned-byte 8) :fill-pointer 0))
        (bits 0) (count 0))
    (map nil (lambda (c)
               (let ((v (cond ((char<= #\A c #\Z) (- (char-code c) 65)) ((char<= #\a c #\z) (- (char-code c) 71))
                              ((char<= #\0 c #\9) (+ (char-code c) 4)) ((char= c #\+) 62) ((char= c #\/) 63))))
                 (when v
                   (setq bits (logior (ash bits 6) v))
                   (incf count 6)
                   (when (>= count 8) (decf count 8) (vector-push (ldb (byte 8 count) bits) out) (setq bits (ldb (byte count 0) bits))))))
             text)
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun pem-certificates (text)
  "The DER of each certificate in the PEM TEXT."
  (let ((out '()) (begin "-----BEGIN CERTIFICATE-----") (end "-----END CERTIFICATE-----"))
    (do ((at (search begin text) (search begin text :start2 (1+ at)))) ((null at) (nreverse out))
      (let ((stop (search end text :start2 at)))
        (when stop (push (base64-decode (subseq text (+ at (length begin)) stop)) out))))))

;;; ---- certificates

(defstruct (certificate (:conc-name certificate/) (:constructor %make-certificate) (:copier nil))
  "A parsed X.509 certificate: what a TLS client checks of it."
  (octets nil :read-only t)             ; its DER
  (tbs nil :read-only t)                ; the signed part's DER
  (algorithm nil :read-only t)          ; its signature's: (kind hash), e.g. (:rsa-pkcs1 :sha256)
  (signature nil :read-only t)
  (serial 0 :read-only t)
  (issuer nil :read-only t) (subject nil :read-only t) ; the names' DER, compared whole
  (not-before 0 :read-only t) (not-after 0 :read-only t)
  (key nil :read-only t)                ; (:rsa n e) or (:ec curve-name point-octets), or (:unknown oid)
  (key-info nil :read-only t)           ; the SubjectPublicKeyInfo's DER
  (names '() :read-only t)              ; subjectAltName: (:dns text) and (:ip octets)
  (common-name nil :read-only t)
  (ca? nil :read-only t) (path-length nil :read-only t)
  (key-usage nil :read-only t)          ; its bits, or NIL when it does not say
  (purposes nil :read-only t)           ; the extended key usages' OIDs, or NIL when it does not say
  (extensions '() :read-only t)         ; every extension: (oid critical? value-octets)
  (signature-oid nil :read-only t)      ; the signature algorithm's OID
  (key-oid nil :read-only t)            ; the public key's algorithm OID, its parameters' DER and its bits
  (key-parameters nil :read-only t) (key-bits nil :read-only t))

(defparameter *signature-algorithms*
  '(("1.2.840.113549.1.1.5" :rsa-pkcs1 :sha1) ("1.2.840.113549.1.1.11" :rsa-pkcs1 :sha256)
    ("1.2.840.113549.1.1.12" :rsa-pkcs1 :sha384) ("1.2.840.113549.1.1.13" :rsa-pkcs1 :sha512)
    ("1.2.840.10045.4.1" :ecdsa :sha1) ("1.2.840.10045.4.3.2" :ecdsa :sha256)
    ("1.2.840.10045.4.3.3" :ecdsa :sha384) ("1.2.840.10045.4.3.4" :ecdsa :sha512))
  "Signature algorithms by OID: (oid kind hash).")

(defparameter *hash-oids* '(("1.3.14.3.2.26" . :sha1) ("2.16.840.1.101.3.4.2.1" . :sha256)
                            ("2.16.840.1.101.3.4.2.2" . :sha384) ("2.16.840.1.101.3.4.2.3" . :sha512))
  "Hashes by OID.")

(defun algorithm-of (der)
  "The (kind hash) of an AlgorithmIdentifier DER; RSASSA-PSS takes its hash from its parameters."
  (let* ((parts (der-children der)) (oid (der-oid (first parts))))
    (cond ((assoc oid *signature-algorithms* :test #'string=) (rest (assoc oid *signature-algorithms* :test #'string=)))
          ((string= oid "1.2.840.113549.1.1.10")
           (let* ((parameters (and (rest parts) (der-children (second parts))))
                  (hash (find #xA0 parameters :key #'der/tag)))
             (list :rsa-pss (if hash (or (cdr (assoc (der-oid (first (der-children (first (der-children hash))))) *hash-oids* :test #'string=)) :sha1) :sha1))))
          (t (list :unknown oid)))))

(defun public-key-of (der)
  "The key of a SubjectPublicKeyInfo DER: (:rsa n e), (:ec curve point) or (:unknown oid)."
  (destructuring-bind (algorithm bits) (der-children der)
    (let* ((parts (der-children algorithm)) (oid (der-oid (first parts)))
           (key (subseq (der/octets bits) (1+ (der/content bits)) (der/end bits))))   ; past the unused-bits octet
      (cond ((string= oid "1.2.840.113549.1.1.1")
             (let ((numbers (der-children (der-parse key)))) (list :rsa (der-integer (first numbers)) (der-integer (second numbers)))))
            ((string= oid "1.2.840.10045.2.1")
             (let ((curve (der-oid (second parts))))
               (list :ec (cond ((string= curve "1.2.840.10045.3.1.7") :p256) ((string= curve "1.3.132.0.34") :p384) (t curve)) key)))
            ((string= oid "1.3.101.112") (list :ed25519 key))
            (t (list :unknown oid))))))

(defun name-common-name (der)
  "The last common name (2.5.4.3) of the Name DER, or NIL."
  (let ((name nil))
    (dolist (set (der-children der) name)
      (dolist (pair (der-children set))
        (destructuring-bind (oid value) (der-children pair)
          (when (string= (der-oid oid) "2.5.4.3") (setq name (der-string value))))))))

(defun parse-certificate (octets)
  "The CERTIFICATE of the DER OCTETS."
  (destructuring-bind (tbs algorithm signature) (der-children (der-parse octets))
    (let* ((fields (der-children tbs))
           (fields (if (= (der/tag (first fields)) #xA0) (rest fields) fields))   ; version
           (names '()) (ca? nil) (path-length nil) (usage nil) (purposes nil) (extensions '()))
      (destructuring-bind (serial signed-by issuer validity subject key-info &rest more) fields
        (declare (ignore signed-by))
        (dolist (wrapper more)
          (when (= (der/tag wrapper) #xA3)
            (dolist (extension (der-children (first (der-children wrapper))))
              (let* ((parts (der-children extension)) (oid (der-oid (first parts))) (value (der-parse (der-bytes (car (last parts))))))
                (push (list oid (and (= (length parts) 3) (/= 0 (aref (der/octets (second parts)) (der/content (second parts)))))
                            (der-bytes (car (last parts))))
                      extensions)
                (cond ((string= oid "2.5.29.17")
                       (dolist (name (der-children value))
                         (case (der/tag name)
                           (#x82 (push (list :dns (der-string name)) names))
                           (#x87 (push (list :ip (der-bytes name)) names)))))
                      ((string= oid "2.5.29.19")
                       (dolist (part (der-children value))
                         (case (der/tag part)
                           (1 (setq ca? (/= 0 (aref (der/octets part) (der/content part)))))
                           (2 (setq path-length (der-integer part))))))
                      ((string= oid "2.5.29.37") (setq purposes (mapcar #'der-oid (der-children value))))
                      ((string= oid "2.5.29.15")
                       (let ((bytes (der-bytes value)))
                         (setq usage (if (> (length bytes) 2) (logior (ash (aref bytes 1) 8) (aref bytes 2)) (ash (aref bytes 1) 8))))))))))
        (destructuring-bind (from until) (der-children validity)
          (destructuring-bind (key-algorithm key-bits) (der-children key-info)
            (setq key-algorithm (der-children key-algorithm))
          (%make-certificate :octets octets :tbs (der-whole tbs) :algorithm (algorithm-of algorithm)
                             :signature (subseq (der/octets signature) (1+ (der/content signature)) (der/end signature))
                             :serial (der-integer serial) :issuer (der-whole issuer) :subject (der-whole subject)
                             :not-before (der-time from) :not-after (der-time until)
                             :key (public-key-of key-info) :key-info (der-whole key-info)
                             :names (nreverse names) :common-name (name-common-name subject)
                             :ca? ca? :path-length path-length :key-usage usage :purposes purposes
                             :extensions (nreverse extensions)
                             :signature-oid (der-oid (first (der-children algorithm)))
                             :key-oid (der-oid (first key-algorithm))
                             :key-parameters (and (rest key-algorithm) (der-whole (second key-algorithm)))
                             :key-bits (der-bytes key-bits))))))))

;;; ---- signatures

(defun ecdsa-der-values (signature)
  "The r and s of a DER ECDSA-Sig-Value."
  (let ((parts (der-children (der-parse signature)))) (values (der-integer (first parts)) (der-integer (second parts)))))

(defun signature-valid? (key algorithm data signature)
  "Whether SIGNATURE, by the (kind hash) ALGORITHM, is KEY's of DATA."
  (destructuring-bind (kind hash) algorithm
    (handler-case
        (ecase kind
          (:rsa-pkcs1 (and (eq (first key) :rsa) (rsa-pkcs1-verify? (second key) (third key) hash (digest hash data) signature)))
          (:rsa-pss (and (eq (first key) :rsa) (rsa-pss-verify? (second key) (third key) hash (digest hash data) signature)))
          (:ecdsa (let ((curve (and (eq (first key) :ec) (curve-named (second key)))))
                    (and curve (multiple-value-bind (r s) (ecdsa-der-values signature)
                                 (ecdsa-verify? curve (third key) (digest hash data) r s)))))
          (:unknown nil))
      (der-error () nil))))

(defun certificate-signed-by? (certificate issuer)
  "Whether ISSUER's key signed CERTIFICATE, whose issuer is ISSUER's subject."
  (and (equalp (certificate/issuer certificate) (certificate/subject issuer))
       (signature-valid? (certificate/key issuer) (certificate/algorithm certificate) (certificate/tbs certificate)
                         (certificate/signature certificate))))

;;; ---- host names

(defun host-name-matches? (pattern host)
  "Whether the certificate's name PATTERN covers HOST: equal ignoring case, or a leftmost * for one label."
  (let ((pattern (string-downcase (string-right-trim "." pattern))) (host (string-downcase (string-right-trim "." host))))
    (if (and (> (length pattern) 2) (string= (subseq pattern 0 2) "*."))
        (let ((dot (position #\. host)))
          (and dot (> dot 0) (string= (subseq pattern 1) (subseq host dot)) (find #\. (subseq pattern 2))))
        (string= pattern host))))

(defun certificate-names-host? (certificate host)
  "Whether CERTIFICATE is for HOST: a name or an address (octets, HOST being 4 or 16 of them) of its
subjectAltName, or without one its common name."
  (let ((names (certificate/names certificate)))
    (if (stringp host)
        (if (some (lambda (n) (eq (first n) :dns)) names)
            (some (lambda (n) (and (eq (first n) :dns) (host-name-matches? (second n) host))) names)
            (and (certificate/common-name certificate) (host-name-matches? (certificate/common-name certificate) host)))
        (some (lambda (n) (and (eq (first n) :ip) (equalp (second n) host))) names))))

;;; ---- chains

(defparameter *understood-extensions* '("2.5.29.15" "2.5.29.17" "2.5.29.19" "2.5.29.32" "2.5.29.37")
  "The extensions a certificate may mark critical: key usage, subjectAltName, basic constraints, policies (which
restrict nothing here, no policy being asked for) and extended key usage.  Any other, name constraints among them,
says something that would be overlooked, so its certificate is refused.")

(defconstant +key-usage-cert-sign+ #x0400 "The keyCertSign bit of CERTIFICATE/KEY-USAGE.")

(defun certificate-problem (certificate purpose)
  "Why CERTIFICATE may not stand in a chain for PURPOSE, an extended key usage's OID or NIL: :CRITICAL-EXTENSION,
:WRONG-USAGE, or NIL when it may."
  (cond ((some (lambda (e) (and (second e) (not (member (first e) *understood-extensions* :test #'string=))))
               (certificate/extensions certificate))
         :critical-extension)
        ((and purpose (certificate/purposes certificate)
              (not (member purpose (certificate/purposes certificate) :test #'string=))
              (not (member "2.5.29.37.0" (certificate/purposes certificate) :test #'string=))) ; any purpose
         :wrong-usage)))

(defun issuer-problem (issuer chain purpose)
  "Why ISSUER may not issue the first of CHAIN, a chain so far with its leaf last: its CERTIFICATE-PROBLEM, or
:INVALID-CA when its key may not sign certificates or more CAs follow it than its path length allows."
  (let ((usage (certificate/key-usage issuer)) (limit (certificate/path-length issuer)))
    (cond ((certificate-problem issuer purpose))
          ((and usage (not (logtest usage +key-usage-cert-sign+))) :invalid-ca)
          ;; a certificate issued to its own issuer does not count (RFC 5280, 4.2.1.9)
          ((and limit (> (count-if-not (lambda (c) (equalp (certificate/issuer c) (certificate/subject c))) (butlast chain)) limit))
           :invalid-ca))))

(defun certificate-chain (certificates roots &key host (time (get-universal-time)) purpose)
  "Check that the first of CERTIFICATES (parsed, the server's then the others it sent) chains up to one of ROOTS
by signatures of CA certificates, every one valid at TIME and used as its constraints allow, for PURPOSE (an
extended key usage's OID) unless that is NIL, and names HOST unless that is NIL.  Returns :OK and the chain, leaf
first, or the reason it fails: :UNTRUSTED-ROOT, :EXPIRED, :NAME-MISMATCH, :BAD-SIGNATURE, :INVALID-CA,
:WRONG-USAGE, :CRITICAL-EXTENSION."
  (let ((leaf (first certificates)) (others (rest certificates)))
    (cond ((null leaf) :untrusted-root)
          ((and host (not (certificate-names-host? leaf host))) :name-mismatch)
          ((certificate-problem leaf purpose))
          (t (let next ((chain (list leaf)) (depth 0))
               (let ((current (first chain)))
                 (flet ((usable? (c) (null (issuer-problem c chain purpose)))
                        (valid? (c) (<= (certificate/not-before c) time (certificate/not-after c)))
                        (issuer? (c) (and (certificate/ca? c) (not (member c chain)) (certificate-signed-by? current c))))
                   (cond ((not (valid? current)) :expired)
                         ((find (certificate/octets current) roots :key #'certificate/octets :test #'equalp)
                          (values :ok (reverse chain)))
                         ((> depth 8) :untrusted-root)
                         (t (let ((root (find-if (lambda (r) (and (valid? r) (usable? r) (certificate-signed-by? current r))) roots)))
                              (if root
                                  (values :ok (reverse (cons root chain)))
                                  (let ((issuer (find-if (lambda (c) (and (usable? c) (issuer? c))) others)))
                                    (cond (issuer (next (cons issuer chain) (1+ depth)))
                                          ;; one that signed it, but may not have
                                          ((let ((c (or (find-if #'issuer? others)
                                                        (find-if (lambda (r) (and (valid? r) (certificate-signed-by? current r))) roots))))
                                             (and c (issuer-problem c chain purpose))))
                                          ((find-if (lambda (c) (equalp (certificate/issuer current) (certificate/subject c))) (append others roots))
                                           :bad-signature)
                                          (t :untrusted-root))))))))))))))

;;; ---- trusted roots

(defvar *tls-trusted-roots* '()
  "The CERTIFICATEs TLS trusts as roots (D152): Schannel's and crypt32's chains end at one of them.  None at first:
TRUST-CERTIFICATES adds them.")

(defun trust-certificates (source)
  "Trust the certificates of SOURCE as roots: PEM text, a pathname of a PEM file, DER octets, or a CERTIFICATE.
Returns how many roots are trusted."
  (let ((new (cond ((certificate-p source) (list source))
                   ((stringp source) (mapcar #'parse-certificate (pem-certificates source)))
                   ((pathnamep source)
                    (with-open-file (in source)
                      (let ((text (make-string (file-length in))))
                        (mapcar #'parse-certificate (pem-certificates (subseq text 0 (read-sequence text in)))))))
                   (t (list (parse-certificate source))))))
    (dolist (certificate new)
      (unless (find (certificate/octets certificate) *tls-trusted-roots* :key #'certificate/octets :test #'equalp)
        (setq *tls-trusted-roots* (append *tls-trusted-roots* (list certificate)))))
    (length *tls-trusted-roots*)))

(import '(trust-certificates) "COMMON-LISP-USER")
