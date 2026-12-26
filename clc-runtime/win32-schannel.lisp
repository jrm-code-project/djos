;;; -*- mode: lisp; -*-
;;;; win32-schannel.lisp -- Windows' own TLS for Win32 programs (D152): Schannel through SSPI (SECUR32 and
;;;; SSPICLI: credentials, InitializeSecurityContext's handshake over the program's buffers, Encrypt- and
;;;; DecryptMessage, the context's attributes), over tls.lisp's client, and CRYPT32's certificate contexts,
;;;; stores and chains, which check against x509.lisp's *TLS-TRUSTED-ROOTS*.  The last Win32 module: its end
;;;; makes *W-FUNCTIONS*.

(in-package "DJOS-SYSTEM")

;;; Results of the certificate functions
(defconstant +w-crypt-e-not-found+ #x80092004 "CRYPT_E_NOT_FOUND.")
(defconstant +w-crypt-e-bad-encode+ #x80092002 "CRYPT_E_BAD_ENCODE.")

;;; ---- statuses

(defconstant +sec-e-ok+ 0 "SEC_E_OK.")
(defconstant +sec-i-continue-needed+ #x00090312 "SEC_I_CONTINUE_NEEDED.")
(defconstant +sec-i-context-expired+ #x00090317 "SEC_I_CONTEXT_EXPIRED: the peer closed.")
(defconstant +sec-e-incomplete-message+ #x80090318 "SEC_E_INCOMPLETE_MESSAGE.")
(defconstant +sec-e-invalid-handle+ #x80090301 "SEC_E_INVALID_HANDLE.")
(defconstant +sec-e-unsupported-function+ #x80090302 "SEC_E_UNSUPPORTED_FUNCTION.")
(defconstant +sec-e-internal-error+ #x80090304 "SEC_E_INTERNAL_ERROR.")
(defconstant +sec-e-secpkg-not-found+ #x80090305 "SEC_E_SECPKG_NOT_FOUND.")
(defconstant +sec-e-invalid-token+ #x80090308 "SEC_E_INVALID_TOKEN.")
(defconstant +sec-e-buffer-too-small+ #x80090321 "SEC_E_BUFFER_TOO_SMALL.")
(defconstant +sec-e-context-expired+ #x80090317 "SEC_E_CONTEXT_EXPIRED.")

(defparameter +w-tls-statuses+
  '((:name-mismatch . #x80090322) (:untrusted-root . #x80090325) (:bad-signature . #x80090325) (:expired . #x80090328)
    (:bad-certificate . #x80090327) (:critical-extension . #x80090327) (:invalid-ca . #x80090325) (:wrong-usage . #x80090349)
    (:certificate-required . #x80090327)
    (:bad-record-mac . #x80090330) (:decrypt-error . #x80090330) (:protocol-version . #x80090331)
    (:alert . #x80090326) (:unexpected-message . #x80090326) (:decode-error . #x80090326))
  "The SECURITY_STATUS of a TLS-ERROR's reason; any other is SEC_E_INTERNAL_ERROR.")

(defun w-tls-status (condition)
  "The SECURITY_STATUS of the TLS-ERROR CONDITION."
  (or (cdr (assoc (tls-error-reason condition) +w-tls-statuses+)) +sec-e-internal-error+))

;;; ---- buffers: SecBufferDesc { ulVersion, cBuffers, pBuffers } and SecBuffer { cbBuffer, BufferType, pvBuffer }

(defun w-sec-buffers (descriptor)
  "The SecBuffers of the SecBufferDesc at DESCRIPTOR: a list of (address type size pointer)."
  (unless (eql descriptor 0)
    (let ((count (w-u32 (+ descriptor 4))) (array (w-u64 (+ descriptor 8))))
      (map-range 0 count
        (lambda (k)
          (let ((at (+ array (* 16 k))))
            (list at (logand (w-u32 (+ at 4)) #x0FFFFFFF) (w-u32 at) (w-u64 (+ at 8)))))))))

(defun w-set-sec-buffer (buffer type size pointer)
  "Make the SecBuffer at BUFFER of TYPE, SIZE octets at POINTER."
  (w-put-u32 buffer size) (w-put-u32 (+ buffer 4) type) (w-put-u64 (+ buffer 8) pointer))

(defun w-sec-buffer-of (buffers type)
  "The first of BUFFERS of TYPE, or NIL."
  (find type buffers :key #'second))

(defun w-put-token (buffer octets allocate?)
  "Give OCTETS in the output SecBuffer BUFFER: in a block of the heap when ALLOCATE? (FreeContextBuffer frees it),
else in the program's buffer.  False when they do not fit."
  (destructuring-bind (at type size pointer) buffer
    (declare (ignore type))
    (cond ((= (length octets) 0) (w-set-sec-buffer at 2 0 (if allocate? 0 pointer)) t)
          (allocate? (let ((block (w-allocate (length octets))))
                       (w-write block octets) (w-set-sec-buffer at 2 (length octets) block) t))
          ((> (length octets) size) nil)
          (t (w-write pointer octets) (w-set-sec-buffer at 2 (length octets) pointer) t))))

;;; ---- credentials and contexts

(defstruct (w-credential (:conc-name w-credential/) (:constructor make-w-credential (versions verify? check-name? alpn)) (:copier nil))
  "Schannel credentials of the client: the versions enabled, whether certificates are checked automatically and
the server's name with them, and ALPN protocols given with them."
  (versions nil :read-only t) (verify? t :read-only t) (check-name? t :read-only t) (alpn nil :read-only t))

(defstruct (w-sspi-context (:conc-name w-sspi-context/) (:constructor make-w-sspi-context (tls credential)) (:copier nil))
  "A security context: its TLS client, its credentials, whether the program has asked it to shut down."
  (tls nil :read-only t) (credential nil :read-only t) (shutdown? nil))

(defun w-sec-handle-object (handle-address type)
  "The object of TYPE that the SecHandle at HANDLE-ADDRESS (dwLower, dwUpper) names, or NIL."
  (unless (eql handle-address 0)
    (let ((object (w-handle-object (w-u64 handle-address))))
      (and (typep object type) object))))

(defun w-set-sec-handle (handle-address object)
  "Make the SecHandle at HANDLE-ADDRESS name OBJECT."
  (w-put-u64 handle-address (w-add-handle object))
  (w-put-u64 (+ handle-address 8) #x534A4F44))   ; "DOJS", so that it is not zero

(defun w-close-sec-handle (handle-address)
  "Forget the handle the SecHandle at HANDLE-ADDRESS has."
  (unless (eql handle-address 0)
    (remhash (ldb (byte 32 0) (w-u64 handle-address)) (win32/handles *w*))))

(defparameter +w-schannel-names+ '("Microsoft Unified Security Protocol Provider" "Schannel" "Default TLS SSP")
  "The package names that are Schannel.")

(defun w-schannel-name? (name)
  "Whether NAME (a string, or NIL for the default) is Schannel's."
  (or (null name) (member name +w-schannel-names+ :test #'string-equal)))

(defun w-alpn-list (octets)
  "The protocols of an ALPN list in its wire form: one-octet lengths, then the names."
  (let ((out '()) (at 0))
    (do () ((>= at (length octets)) (nreverse out))
      (let ((n (aref octets at)))
        (push (map 'string #'code-char (subseq octets (1+ at) (min (length octets) (+ at 1 n)))) out)
        (incf at (1+ n))))))

(defun w-credential-of (auth-data)
  "The W-CREDENTIAL of SCHANNEL_CRED (version 4) or SCH_CREDENTIALS (version 5) at AUTH-DATA, or the defaults."
  (if (eql auth-data 0)
      (make-w-credential '(:tls13 :tls12) t t nil)
      (let* ((version (w-u32 auth-data))
             (flags (if (= version 5) (w-u32 (+ auth-data 52)) (w-u32 (+ auth-data 72))))
             (enabled (if (= version 4) (w-u32 (+ auth-data 56)) 0))
             (disabled (if (and (= version 5) (> (w-u32 (+ auth-data 56)) 0) (/= 0 (w-u64 (+ auth-data 64))))
                           (w-u32 (+ (w-u64 (+ auth-data 64)) 16))   ; TLS_PARAMETERS.grbitDisabledProtocols
                           0))
             (alpn (when (and (= version 5) (> (w-u32 (+ auth-data 56)) 0) (/= 0 (w-u64 (+ auth-data 64))))
                     (let* ((parameters (w-u64 (+ auth-data 64))) (count (w-u32 parameters)) (ids (w-u64 (+ parameters 8))))
                       (map-range 0 count
                         (lambda (k)
                           (let ((at (+ ids (* 16 k))))
                             (map 'string #'code-char (w-read (w-u64 (+ at 8)) (w-u16 at)))))))))
             (versions (remove-if (lambda (v)
                                    (let ((bit (if (eq v :tls13) #x2000 #x800)))
                                      (or (and (/= enabled 0) (not (logtest enabled bit))) (logtest disabled bit))))
                                  '(:tls13 :tls12))))
        (make-w-credential (or versions '(:tls12)) (not (logtest flags #x8)) (not (logtest flags #x4)) alpn))))

(define-win32-both w-acquire-credentials ("secur32.dll" ("AcquireCredentialsHandleA") ("AcquireCredentialsHandleW"))
    (nil (package :text) (use :uint) nil auth-data nil nil credential expiry)
  "Credentials of Schannel's client (SECPKG_CRED_OUTBOUND); a server's are not offered."
  (cond ((not (w-schannel-name? package)) +sec-e-secpkg-not-found+)
        ((not (logtest use 2)) +sec-e-unsupported-function+)
        (t (w-set-sec-handle credential (w-credential-of auth-data))
           (unless (eql expiry 0) (w-put-u64 expiry #x7FFFFFFFFFFFFFFF))
           +sec-e-ok+)))

(define-win32 w-free-credentials ("secur32.dll" "FreeCredentialsHandle") (credential)
  "Forget credentials."
  (if (w-sec-handle-object credential 'w-credential) (progn (w-close-sec-handle credential) +sec-e-ok+) +sec-e-invalid-handle+))

(defun w-complete-records (octets)
  "How many of OCTETS are whole TLS records, and how many more the next record needs (0 when none is begun)."
  (let ((at 0))
    (do () (nil)
      (let ((length (tls-record-length octets at)))
        (cond ((null length) (return (values at (if (= at (length octets)) 0 (- 5 (- (length octets) at))))))
              ((> (+ at length) (length octets)) (return (values at (- (+ at length) (length octets)))))
              (t (incf at length)))))))

(defun w-handshake-step (context input)
  "Feed the whole records of INPUT, octets received, to CONTEXT's client until it is connected: the status, the
octets to send, and how many octets of INPUT are left over."
  (let ((tls (w-sspi-context/tls context)))
    (multiple-value-bind (whole missing) (w-complete-records input)
      (if (and (= whole 0) (> (length input) 0))
          (values +sec-e-incomplete-message+ #() 0 missing)
          (let ((at 0))
            (handler-case
                (do () ((or (>= at whole) (eq (tls/state tls) :connected) (eq (tls/state tls) :closed)))
                  (let ((length (tls-record-length input at)))
                    (tls-receive tls (subseq input at (+ at length)))
                    (incf at length)))
              (tls-error (c)
                (when *w-trace* (ignore-errors (format (process/error-output *w-process*) "~&[TLS ~A]~%" c)))
                (return-from w-handshake-step (values (w-tls-status c) (tls-take-output tls) 0 0))))
            (values (cond ((eq (tls/state tls) :connected) +sec-e-ok+)
                          ((eq (tls/state tls) :closed) +sec-e-internal-error+)
                          (t +sec-i-continue-needed+))
                    (tls-take-output tls) (- (length input) at) 0))))))

(define-win32-both w-initialize-security-context ("secur32.dll" ("InitializeSecurityContextA") ("InitializeSecurityContextW"))
    (credential old-context (target :text) (requirements :uint) nil nil input nil new-context output attributes expiry)
  "Schannel's client handshake: the first call makes the context and its ClientHello, each later one takes the
server's records from the input's TOKEN buffer and answers; what is not used comes back as an EXTRA buffer, a
record not all there as SEC_E_INCOMPLETE_MESSAGE.  After ApplyControlToken's shutdown, the close_notify."
  (block initialize
  (let* ((context (w-sec-handle-object old-context 'w-sspi-context))
         (allocate? (logtest requirements #x100))
         (inputs (w-sec-buffers input)) (outputs (w-sec-buffers output))
         (token-out (or (w-sec-buffer-of outputs 2) (w-sec-buffer-of outputs 0))))   ; curl gives an EMPTY one
    (flet ((answer (status octets)
             (when token-out (unless (w-put-token token-out octets allocate?) (return-from initialize +sec-e-buffer-too-small+)))
             (let ((alert (w-sec-buffer-of outputs 17))) (when alert (w-put-u32 (first alert) 0)))
             (unless (eql attributes 0) (w-put-u32 attributes requirements))   ; ISC_RET_ bits are the ISC_REQ_ ones, and curl wants them all
             (unless (eql expiry 0) (w-put-u64 expiry #x7FFFFFFFFFFFFFFF))
             status))
      (cond ((and (null context) (not (eql old-context 0))) +sec-e-invalid-handle+)
            ((null context)
             (let ((credential (w-sec-handle-object credential 'w-credential)))
               (if (null credential)
                   +sec-e-invalid-handle+
                   (let* ((protocols (let ((b (w-sec-buffer-of inputs 18)))
                                       ;; SEC_APPLICATION_PROTOCOLS: its size, then lists (extension, size, ALPN octets)
                                       (and b (= (w-u32 (+ (fourth b) 4)) 2)
                                            (w-alpn-list (w-read (+ (fourth b) 10) (w-u16 (+ (fourth b) 8)))))))
                          (tls (make-tls-client target :verify (w-credential/verify? credential)
                                                       :check-host (w-credential/check-name? credential)
                                                       :alpn (or protocols (w-credential/alpn credential))
                                                       :versions (w-credential/versions credential)))
                          (context (make-w-sspi-context tls credential)))
                     (w-set-sec-handle new-context context)
                     (answer +sec-i-continue-needed+ (tls-start tls))))))
            ((w-sspi-context/shutdown? context)
             (answer +sec-e-ok+ (tls-close (w-sspi-context/tls context))))
            ((eq (tls/state (w-sspi-context/tls context)) :connected) (answer +sec-e-ok+ #()))
            (t
             (let ((token (w-sec-buffer-of inputs 2)))
               (multiple-value-bind (status octets left missing)
                   (w-handshake-step context (if token (w-read (fourth token) (third token)) #()))
                 (let ((second (second inputs)))
                   (when second
                     (cond ((= status +sec-e-incomplete-message+) (w-set-sec-buffer (first second) 4 missing 0))
                           ((> left 0) (w-set-sec-buffer (first second) 5 left 0))
                           (t (w-set-sec-buffer (first second) 0 0 0)))))
                 (if (= status +sec-e-incomplete-message+)
                     status
                     (answer status octets))))))))))

(define-win32 w-apply-control-token ("secur32.dll" "ApplyControlToken") (context input)
  "SCHANNEL_SHUTDOWN: the next InitializeSecurityContext gives the close_notify."
  (let ((object (w-sec-handle-object context 'w-sspi-context)) (token (w-sec-buffer-of (w-sec-buffers input) 2)))
    (cond ((null object) +sec-e-invalid-handle+)
          ((and token (>= (third token) 4) (= (w-u32 (fourth token)) 1)) (setf (w-sspi-context/shutdown? object) t) +sec-e-ok+)
          (t +sec-e-unsupported-function+))))

(define-win32 w-delete-security-context ("secur32.dll" "DeleteSecurityContext") (context)
  "Forget a security context."
  (if (w-sec-handle-object context 'w-sspi-context) (progn (w-close-sec-handle context) +sec-e-ok+) +sec-e-invalid-handle+))

(define-win32 w-free-context-buffer ("secur32.dll" "FreeContextBuffer") (buffer)
  "Free what a function gave in a block of the heap."
  (unless (eql buffer 0) (w-free buffer)) +sec-e-ok+)

;;; ---- messages

(define-win32 w-encrypt-message ("secur32.dll" "EncryptMessage" "SealMessage") (context nil message nil)
  "Protect the DATA buffer in place as one record: its header goes in the STREAM_HEADER buffer, its tag in the
STREAM_TRAILER buffer, whose size becomes the tag's."
  (let* ((object (w-sec-handle-object context 'w-sspi-context)) (buffers (w-sec-buffers message))
         (header (w-sec-buffer-of buffers 7)) (data (w-sec-buffer-of buffers 1)) (trailer (w-sec-buffer-of buffers 6)))
    (cond ((null object) +sec-e-invalid-handle+)
          ((not (eq (tls/state (w-sspi-context/tls object)) :connected)) +sec-e-context-expired+)
          ((or (null header) (null data) (> (third data) 16384)) +sec-e-invalid-token+)
          (t (let* ((tls (w-sspi-context/tls object)) (size (third data))
                    (record (tls-encrypt tls (w-read (fourth data) size)))
                    (front (tls-header-size tls)))
               (w-write (fourth header) record 0 front)
               (w-put-u32 (first header) front)
               (w-write (fourth data) record front (+ front size))
               (when trailer
                 (w-write (fourth trailer) record (+ front size))
                 (w-put-u32 (first trailer) (- (length record) front size)))
               +sec-e-ok+)))))

(define-win32 w-decrypt-message ("secur32.dll" "DecryptMessage" "UnsealMessage") (context message nil quality)
  "Open the first record of the DATA buffer in place: the buffers become its STREAM_HEADER, its DATA (the
plaintext, empty for a record of the handshake), its STREAM_TRAILER and an EXTRA buffer for what follows it.  A
record not all there is SEC_E_INCOMPLETE_MESSAGE with a MISSING buffer; the server's close_notify is
SEC_I_CONTEXT_EXPIRED."
  (let* ((object (w-sec-handle-object context 'w-sspi-context)) (buffers (w-sec-buffers message))
         (data (w-sec-buffer-of buffers 1)))
    (unless (eql quality 0) (w-put-u32 quality 0))
    (cond ((null object) +sec-e-invalid-handle+)
          ((or (null data) (< (length buffers) 2)) +sec-e-invalid-token+)
          (t
           (let* ((tls (w-sspi-context/tls object)) (start (fourth data)) (size (third data))
                  (input (w-read start size)) (length (tls-record-length input))
                  (others (remove data buffers)))
             (cond ((or (null length) (> length size))
                    (w-set-sec-buffer (first (first others)) 4 (if length (- length size) (- 5 size)) 0)
                    +sec-e-incomplete-message+)
                   ((eq (tls/state tls) :closed) +sec-i-context-expired+)
                   (t
                    (let* ((front (tls-header-size tls))
                           (state (handler-case (tls-receive tls (subseq input 0 length))
                                    (tls-error (c) (return-from w-decrypt-message (w-tls-status c)))))
                           (plain (tls-take-plaintext tls)))
                      (when (> (length plain) 0) (w-write (+ start front) plain))
                      (w-set-sec-buffer (first data) 7 front start)
                      (let ((rest others) (at (+ start front (length plain))))
                        (flet ((next (type size pointer)
                                 (when rest (w-set-sec-buffer (first (pop rest)) type size pointer))))
                          (next 1 (length plain) (+ start front))
                          (next 6 (max 0 (- length front (length plain))) at)
                          (if (> size length) (next 5 (- size length) (+ start length)) (next 0 0 0))))
                      (if (and (eq state :closed) (tls/close-received? tls)) +sec-i-context-expired+ +sec-e-ok+)))))))))

;;; ---- the context's attributes

(defun w-certificate-context (certificate &optional (store 0))
  "A CERT_CONTEXT of CERTIFICATE in the heap, with its CERT_INFO, in STORE (a store's handle)."
  (let* ((octets (certificate/octets certificate))
         (encoded (w-allocate (length octets))) (info (w-allocate 208 t)) (context (w-allocate 40 t)))
    (flet ((blob (at bytes) (let ((block (w-allocate (max 1 (length bytes)))))
                              (w-write block bytes) (w-put-u32 at (length bytes)) (w-put-u64 (+ at 8) block)))
           (oid (at text) (w-put-u64 at (w-allocate-string text))))
      (w-write encoded octets)
      (w-put-u32 info 2)
      (blob (+ info 8) (reverse (octets-of-integer (certificate/serial certificate)
                                                   (max 1 (ceiling (1+ (integer-length (certificate/serial certificate))) 8)))))
      (oid (+ info 24) (certificate/signature-oid certificate))
      (blob (+ info 48) (certificate/issuer certificate))
      (w-put-u64 (+ info 64) (w-date-filetime (certificate/not-before certificate)))
      (w-put-u64 (+ info 72) (w-date-filetime (certificate/not-after certificate)))
      (blob (+ info 80) (certificate/subject certificate))
      (oid (+ info 96) (certificate/key-oid certificate))
      (when (certificate/key-parameters certificate) (blob (+ info 104) (certificate/key-parameters certificate)))
      (let ((bits (certificate/key-bits certificate)))
        (blob (+ info 120) (subseq bits 1)) (w-put-u32 (+ info 136) (aref bits 0)))
      (let* ((extensions (certificate/extensions certificate)) (array (w-allocate (* 32 (max 1 (length extensions))) t)))
        (for-each-from array 32 extensions
          (lambda (at entry)
            (destructuring-bind (name critical? value) entry
              (oid at name)
              (w-put-u32 (+ at 8) (w-truth critical?))
              (blob (+ at 16) value))))
        (w-put-u32 (+ info 192) (length extensions)) (w-put-u64 (+ info 200) array))
      (w-put-u32 context 1)                     ; X509_ASN_ENCODING
      (w-put-u64 (+ context 8) encoded) (w-put-u32 (+ context 16) (length octets))
      (w-put-u64 (+ context 24) info) (w-put-u64 (+ context 32) store)
      (setf (gethash context (win32/handles *w*)) certificate)
      context)))

(defun w-context-certificate (context)
  "The CERTIFICATE of the CERT_CONTEXT at CONTEXT: one made here, else parsed from its encoded bytes."
  (unless (eql context 0)
    (or (let ((known (gethash context (win32/handles *w*)))) (and (certificate-p known) known))
        (ignore-errors (parse-certificate (w-read (w-u64 (+ context 8)) (w-u32 (+ context 16))))))))

(defun w-tls-algorithms (tls)
  "CryptoAPI's ALG_IDs of the connection: its cipher, cipher strength, hash and hash strength."
  (destructuring-bind (code version aead key-size hash) (tls/suite tls)
    (declare (ignore code version))
    (values (if (eq aead :aes-gcm) (if (= key-size 16) #x660E #x6610) #x6801)   ; CALG_AES_128/256; RC4's for ChaCha20
            (* 8 key-size)
            (if (eq hash :sha384) #x800D #x800C)
            (if (eq hash :sha384) 384 256))))

(define-win32-both w-query-context-attributes ("secur32.dll" ("QueryContextAttributesA") ("QueryContextAttributesW"))
    (context (attribute :uint) buffer)
  "A security context's attributes: stream sizes, sizes, connection information, the protocol ALPN chose, the
server's certificate (a CERT_CONTEXT the program frees) and the cipher's information."
  (let* ((object (w-sec-handle-object context 'w-sspi-context)) (tls (and object (w-sspi-context/tls object))))
    (cond ((null object) +sec-e-invalid-handle+)
          ((and (not (tls/suite tls)) (/= attribute 35)) +sec-e-invalid-handle+)
          (t
           (case attribute
             (4 (w-put-u32 buffer (tls-header-size tls)) (w-put-u32 (+ buffer 4) (tls-trailer-size tls))
                (w-put-u32 (+ buffer 8) 16384) (w-put-u32 (+ buffer 12) 4) (w-put-u32 (+ buffer 16) 1) +sec-e-ok+)
             (0 (w-put-u32 buffer 0) (w-put-u32 (+ buffer 4) 0) (w-put-u32 (+ buffer 8) 1)
                (w-put-u32 (+ buffer 12) (+ (tls-header-size tls) (tls-trailer-size tls))) +sec-e-ok+)
             (#x5A (multiple-value-bind (cipher strength hash hash-strength) (w-tls-algorithms tls)
                     (w-put-u32 buffer (if (eq (tls/version tls) :tls13) #x2000 #x800))
                     (w-put-u32 (+ buffer 4) cipher) (w-put-u32 (+ buffer 8) strength)
                     (w-put-u32 (+ buffer 12) hash) (w-put-u32 (+ buffer 16) hash-strength)
                     (w-put-u32 (+ buffer 20) #xAE06) (w-put-u32 (+ buffer 24) (if (eq (tls/group tls) :p384) 384 256)))
                   +sec-e-ok+)
             (35 (let ((protocol (tls/protocol tls)))
                   (w-put-u32 buffer (if protocol 1 0)) (w-put-u32 (+ buffer 4) 2)
                   (w-write (+ buffer 8) (concat-octets (vector (length (or protocol ""))) (ascii-octets (or protocol ""))))
                   +sec-e-ok+))
             ((#x53 #x55)                ; SECPKG_ATTR_REMOTE_CERT_CONTEXT, _REMOTE_CERT_CHAIN
              (let ((certificates (tls/certificates tls)))
                (if (null certificates)
                    +sec-e-invalid-handle+
                    (let* ((store (w-add-handle (make-w-cert-store :certificates (copy-list certificates)))))
                      (w-put-u64 buffer (w-certificate-context (first certificates) store))
                      +sec-e-ok+))))
             (#x64 (w-write buffer (make-array 556 :element-type '(unsigned-byte 8) :initial-element 0))   ; SecPkgContext_CipherInfo
                   (w-put-u32 buffer 1) (w-put-u32 (+ buffer 4) (if (eq (tls/version tls) :tls13) #x304 #x303))
                   (w-put-u32 (+ buffer 8) (first (tls/suite tls)))
                   (w-put-wstring (+ buffer 16) (tls-suite-name tls))
                   +sec-e-ok+)
             (t +sec-e-unsupported-function+))))))

(define-win32 w-set-context-attributes ("secur32.dll" "SetContextAttributesW" "SetContextAttributesA") ()
  "Nothing is set on a context."
  +sec-e-ok+)

(define-win32 w-query-credentials-attributes ("secur32.dll" "QueryCredentialsAttributesW" "QueryCredentialsAttributesA") ()
  "Credentials have no attributes to give."
  +sec-e-unsupported-function+)

(define-win32 w-sspi-unsupported ("secur32.dll" "DjosSspiUnsupported" "AcceptSecurityContext" "CompleteAuthToken"
                                                "ImpersonateSecurityContext" "RevertSecurityContext" "MakeSignature" "VerifySignature"
                                                "ExportSecurityContext" "ImportSecurityContextW" "AddCredentialsW" "QuerySecurityContextToken")
    ()
  "What a TLS client does not do: SEC_E_UNSUPPORTED_FUNCTION."
  +sec-e-unsupported-function+)

(defun w-package-info (wide?)
  "A SecPkgInfo of Schannel in the heap: capabilities, version, RPC ID, maximum token, name and comment."
  (let ((info (w-allocate 32 t)) (name "Microsoft Unified Security Protocol Provider"))
    (w-put-u32 info #x107B3) (w-put-u32 (+ info 4) 1) (w-put-u32 (+ info 4) (logior 1 (ash 14 16)))
    (w-put-u32 (+ info 8) 24576)
    (w-put-u64 (+ info 16) (w-new-text name wide?)) (w-put-u64 (+ info 24) (w-new-text "Schannel Security Package" wide?))
    info))

(define-win32-both w-query-package-info ("secur32.dll" ("QuerySecurityPackageInfoA") ("QuerySecurityPackageInfoW")) ((name :text) result)
  "Schannel's SecPkgInfo."
  (if (w-schannel-name? name) (progn (w-put-u64 result (w-package-info wide?)) +sec-e-ok+) +sec-e-secpkg-not-found+))

(define-win32-both w-enumerate-packages ("secur32.dll" ("EnumerateSecurityPackagesA") ("EnumerateSecurityPackagesW")) (count result)
  "The one package: Schannel."
  (w-put-u32 count 1) (w-put-u64 result (w-package-info wide?)) +sec-e-ok+)

(defparameter +w-sspi-table+
  '("EnumerateSecurityPackages" "QueryCredentialsAttributes" "AcquireCredentialsHandle" "FreeCredentialsHandle" nil
    "InitializeSecurityContext" "AcceptSecurityContext" "CompleteAuthToken" "DeleteSecurityContext" "ApplyControlToken"
    "QueryContextAttributes" "ImpersonateSecurityContext" "RevertSecurityContext" "MakeSignature" "VerifySignature"
    "FreeContextBuffer" "QuerySecurityPackageInfo" nil nil "ExportSecurityContext" "ImportSecurityContextW" "AddCredentialsW"
    nil "QuerySecurityContextToken" "EncryptMessage" "DecryptMessage" "SetContextAttributes" nil nil
    "QueryContextAttributes" "QueryCredentialsAttributes")
  "The SecurityFunctionTable's entries in order; a name that has narrow and wide variants takes the table's.")

(define-win32-both w-init-security-interface ("secur32.dll" ("InitSecurityInterfaceA") ("InitSecurityInterfaceW")) ()
  "The SecurityFunctionTable: its version and the functions' addresses."
  (let ((table (w-allocate (* 8 (1+ (length +w-sspi-table+))) t)))
    (w-put-u32 table 4)
    (for-each-from (+ table 8) 8 +w-sspi-table+
      (lambda (at name)
        (w-put-u64 at (w-function-address
                       (cond ((null name) "DjosSspiUnsupported")
                             ((member name '("FreeCredentialsHandle" "DeleteSecurityContext" "ApplyControlToken" "FreeContextBuffer"
                                             "EncryptMessage" "DecryptMessage" "AcceptSecurityContext" "CompleteAuthToken"
                                             "ImpersonateSecurityContext" "RevertSecurityContext" "MakeSignature" "VerifySignature"
                                             "ExportSecurityContext" "ImportSecurityContextW" "AddCredentialsW" "QuerySecurityContextToken")
                                      :test #'string=)
                              name)
                             (t (concatenate 'string name (if wide? "W" "A"))))))))
    table))

;;; ---- CRYPT32: stores

(defstruct (w-cert-store (:conc-name w-cert-store/) (:copier nil))
  "A certificate store: its CERTIFICATEs; the system's ROOT store is *TLS-TRUSTED-ROOTS*."
  (certificates '()) (roots? nil :read-only t))

(defun w-store-certificates (store)
  "The certificates of STORE."
  (if (w-cert-store/roots? store) *tls-trusted-roots* (w-cert-store/certificates store)))

(defun w-store-add (store certificate)
  "Add CERTIFICATE to STORE, unless it is there."
  (if (w-cert-store/roots? store)
      (trust-certificates certificate)
      (unless (find (certificate/octets certificate) (w-cert-store/certificates store) :key #'certificate/octets :test #'equalp)
        (setf (w-cert-store/certificates store) (append (w-cert-store/certificates store) (list certificate))))))

(defun w-store-handle-object (handle)
  "The W-CERT-STORE of HANDLE, or NIL."
  (let ((object (and (not (eql handle 0)) (w-handle-object handle)))) (and (w-cert-store-p object) object)))

(define-win32 w-cert-open-store ("crypt32.dll" "CertOpenStore") (provider nil nil (flags :uint) parameter)
  "A store: in memory, or a system store by name, the ROOT store being the trusted roots and any other empty."
  (declare (ignore flags))
  ;; CERT_STORE_PROV_SYSTEM_A is 9, CERT_STORE_PROV_SYSTEM_W 10
  (w-add-handle (make-w-cert-store :roots? (and (member provider '(9 10)) (not (eql parameter 0))
                                                (string-equal (if (= provider 9) (w-string parameter) (w-wstring parameter)) "ROOT")))))

(define-win32-both w-cert-open-system-store ("crypt32.dll" ("CertOpenSystemStoreA") ("CertOpenSystemStoreW")) (nil (name :text))
  "A system store by name: ROOT is the trusted roots, any other is empty."
  (w-add-handle (make-w-cert-store :roots? (and name (string-equal name "ROOT")))))

(define-win32 w-cert-close-store ("crypt32.dll" "CertCloseStore") (store nil)
  "Close a store."
  (unless (eql store 0) (remhash (ldb (byte 32 0) store) (win32/handles *w*))) 1)

(define-win32 w-cert-add-encoded ("crypt32.dll" "CertAddEncodedCertificateToStore") (store nil encoded (size :uint) nil result)
  "Add a DER certificate to a store; the context, when asked for."
  (let ((object (w-store-handle-object store))
        (certificate (ignore-errors (parse-certificate (w-read encoded size)))))
    (cond ((null certificate) (w-fail +w-crypt-e-bad-encode+ 0))   ; CRYPT_E_ASN1_BADTAG... any decoding failure
          (t (when object (w-store-add object certificate))
             (unless (eql result 0) (w-put-u64 result (w-certificate-context certificate store)))
             1))))

(define-win32 w-cert-add-context ("crypt32.dll" "CertAddCertificateContextToStore") (store context nil result)
  "Add a certificate context's certificate to a store."
  (let ((object (w-store-handle-object store)) (certificate (w-context-certificate context)))
    (cond ((null certificate) (w-fail 87 0))
          (t (when object (w-store-add object certificate))
             (unless (eql result 0) (w-put-u64 result (w-certificate-context certificate store)))
             1))))

(define-win32 w-cert-enumerate ("crypt32.dll" "CertEnumCertificatesInStore") (store previous)
  "The context of the store's certificate after PREVIOUS's (NULL: the first), or NULL at the end."
  (let* ((object (w-store-handle-object store))
         (certificates (and object (w-store-certificates object)))
         (prior (w-context-certificate previous))
         (next (if prior
                   (second (member (certificate/octets prior) certificates :key #'certificate/octets :test #'equalp))
                   (first certificates))))
    (if next (w-certificate-context next store) (w-fail +w-crypt-e-not-found+ 0))))

(define-win32 w-cert-find ("crypt32.dll" "CertFindCertificateInStore") (store nil nil (type :uint) parameter previous)
  "Find a certificate in a store: any (CERT_FIND_ANY), by subject's or issuer's name string, or by the same
certificate; after PREVIOUS."
  (let* ((object (w-store-handle-object store))
         (certificates (and object (w-store-certificates object)))
         (prior (w-context-certificate previous))
         (candidates (if prior (rest (member (certificate/octets prior) certificates :key #'certificate/octets :test #'equalp)) certificates))
         (found (find-if (lambda (c)
                           (case type
                             (0 t)
                             ((#x80007 #x70007) (let ((text (w-wstring parameter)))   ; CERT_FIND_SUBJECT_STR_W / ISSUER
                                                  (search (string-downcase text) (string-downcase (or (certificate/common-name c) "")))))
                             (#xD0000 (let ((other (w-context-certificate parameter)))   ; CERT_FIND_EXISTING
                                        (and other (equalp (certificate/octets c) (certificate/octets other)))))
                             (t nil)))
                         candidates)))
    (if found (w-certificate-context found store) (w-fail +w-crypt-e-not-found+ 0))))

(define-win32 w-cert-create-context ("crypt32.dll" "CertCreateCertificateContext") (nil encoded (size :uint))
  "A certificate context of DER bytes."
  (let ((certificate (ignore-errors (parse-certificate (w-read encoded size)))))
    (if certificate (w-certificate-context certificate) (w-fail +w-crypt-e-bad-encode+ 0))))

(define-win32 w-cert-free-context ("crypt32.dll" "CertFreeCertificateContext") (context)
  "Contexts live as long as the program."
  (declare (ignore context)) 1)

(define-win32 w-cert-duplicate-context ("crypt32.dll" "CertDuplicateCertificateContext") (context)
  "The same context."
  context)

(define-win32 w-cert-duplicate-store ("crypt32.dll" "CertDuplicateStore") (store)
  "The same store."
  store)

(define-win32 w-cert-find-extension ("crypt32.dll" "CertFindExtension") ((oid :narrow) (count :uint) extensions)
  "The CERT_EXTENSION of OID among COUNT at EXTENSIONS, or NULL."
  (or (let next ((k 0))
        (and (< k count)
             (let ((at (+ extensions (* 32 k))))
               (if (string= (w-string (w-u64 at)) oid) at (next (1+ k))))))
      (w-fail +w-crypt-e-not-found+ 0)))

(defun w-certificate-name (certificate type flags parameter)
  "CertGetNameString's text of CERTIFICATE for TYPE: the common name (or the first DNS name), a DNS name (all of
them, NUL-separated, with CERT_NAME_SEARCH_ALL_NAMES_FLAG), or the attribute whose OID PARAMETER points to."
  (let ((dns (mapcan (lambda (entry)
                       (destructuring-bind (kind name) entry
                         (if (eq kind :dns)
                             (list name)
                             '())))
                     (certificate/names certificate)))
        (issuer? (logtest flags 1)))
    (cond ((and (= type 6) (logtest flags 2) (not issuer?)) (format nil "~{~A~^~C~}" (mapcan (lambda (d) (list d (code-char 0))) dns)))
          ((and (= type 6) (not issuer?) dns) (first dns))
          ((= type 3)
           (let ((name (der-parse (if issuer? (certificate/issuer certificate) (certificate/subject certificate))))
                 (oid (if (eql parameter 0) "2.5.4.3" (w-string parameter))))
             (or (dolist (set (der-children name))
                   (dolist (pair (der-children set))
                     (destructuring-bind (key value) (der-children pair)
                       (when (string= (der-oid key) oid) (return-from w-certificate-name (der-string value))))))
                 "")))
          (t (or (name-common-name (der-parse (if issuer? (certificate/issuer certificate) (certificate/subject certificate))))
                 (and (not issuer?) (first dns)) "")))))

(define-win32-both w-cert-get-name ("crypt32.dll" ("CertGetNameStringA") ("CertGetNameStringW"))
    (context (type :uint) (flags :uint) parameter buffer (size :uint))
  "A name of a certificate, as text: the count of characters with the NUL, or the size needed when BUFFER is NULL."
  (let* ((certificate (w-context-certificate context))
         (text (if certificate (w-certificate-name certificate type flags parameter) "")))
    (cond ((or (eql buffer 0) (= size 0)) (1+ (length text)))
          (t (let ((text (subseq text 0 (min (length text) (1- size)))))
               (if wide? (w-put-wstring buffer text) (w-put-cstring buffer (w-octets text)))
               (1+ (length text)))))))

;;; ---- CRYPT32: chains

(defconstant +w-trust-not-time-valid+ #x1 "CERT_TRUST_IS_NOT_TIME_VALID.")
(defconstant +w-trust-not-signature-valid+ #x8 "CERT_TRUST_IS_NOT_SIGNATURE_VALID.")
(defconstant +w-trust-untrusted-root+ #x20 "CERT_TRUST_IS_UNTRUSTED_ROOT.")
(defconstant +w-trust-not-valid-for-usage+ #x10 "CERT_TRUST_IS_NOT_VALID_FOR_USAGE.")
(defconstant +w-trust-invalid-basic-constraints+ #x400 "CERT_TRUST_INVALID_BASIC_CONSTRAINTS.")
(defconstant +w-trust-not-supported-critical-extension+ #x8000000 "CERT_TRUST_HAS_NOT_SUPPORTED_CRITICAL_EXT.")
(defconstant +w-trust-partial-chain+ #x10000 "CERT_TRUST_IS_PARTIAL_CHAIN.")

(defun w-chain-status (leaf others time)
  "The trust status of LEAF with OTHERS as intermediates at TIME, and the chain, leaf first."
  (multiple-value-bind (verdict chain) (certificate-chain (cons leaf others) *tls-trusted-roots* :time time)
    (case verdict
      (:ok (values 0 chain))
      (:expired (multiple-value-bind (verdict chain) (certificate-chain (cons leaf others) *tls-trusted-roots*
                                                                        :time (certificate/not-before leaf))
                  (values (logior +w-trust-not-time-valid+ (if (eq verdict :ok) 0 +w-trust-untrusted-root+)) (or chain (list leaf)))))
      (:bad-signature (values +w-trust-not-signature-valid+ (list leaf)))
      (:invalid-ca (values (logior +w-trust-invalid-basic-constraints+ +w-trust-partial-chain+) (list leaf)))
      (:wrong-usage (values (logior +w-trust-not-valid-for-usage+ +w-trust-partial-chain+) (list leaf)))
      (:critical-extension (values (logior +w-trust-not-supported-critical-extension+ +w-trust-partial-chain+) (list leaf)))
      (t (values (logior +w-trust-untrusted-root+ +w-trust-partial-chain+) (list leaf))))))

(defun w-universal-of-filetime (filetime)
  "The universal time of a FILETIME."
  (- (floor filetime 10000000) 9435484800))

(define-win32 w-cert-get-chain ("crypt32.dll" "CertGetCertificateChain") (nil context time additional nil nil nil result)
  "A CERT_CHAIN_CONTEXT of one simple chain from the certificate up to a trusted root, through ADDITIONAL's
certificates, with its trust status."
  (let ((leaf (w-context-certificate context)))
    (if (null leaf)
        (w-fail 87 0)
        (multiple-value-bind (status chain)
            (w-chain-status leaf (let ((store (w-store-handle-object additional))) (and store (w-store-certificates store)))
                            (let ((filetime (if (eql time 0) 0 (w-u64 time))))
                              (if (= filetime 0) (get-universal-time) (w-universal-of-filetime filetime))))
          (let* ((n (length chain))
                 (elements (w-allocate (* 8 n) t))
                 (simple (w-allocate 40 t)) (simples (w-allocate 8 t)) (top (w-allocate 64 t)))
            (for-each-from 0 1 chain
              (lambda (k certificate)
                (let ((element (w-allocate 56 t)))
                  (w-put-u32 element 56)
                  (w-put-u64 (+ element 8) (if (= k 0) context (w-certificate-context certificate)))
                  (w-put-u32 (+ element 16) (if (= k 0) status 0))
                  (w-put-u64 (+ elements (* 8 k)) element))))
            (w-put-u32 simple 40) (w-put-u32 (+ simple 4) status) (w-put-u32 (+ simple 12) n) (w-put-u64 (+ simple 16) elements)
            (w-put-u64 simples simple)
            (w-put-u32 top 64) (w-put-u32 (+ top 4) status) (w-put-u32 (+ top 12) 1) (w-put-u64 (+ top 16) simples)
            (setf (gethash top (win32/handles *w*)) (list :chain leaf chain status))
            (w-put-u64 result top)
            1)))))

(define-win32 w-cert-free-chain ("crypt32.dll" "CertFreeCertificateChain") (chain)
  "Forget a chain context."
  (unless (eql chain 0) (remhash chain (win32/handles *w*))) 0)

(define-win32 w-cert-chain-engine ("crypt32.dll" "CertCreateCertificateChainEngine") (nil result)
  "One engine: the trusted roots."
  (w-put-u64 result 1) 1)

(define-win32 w-cert-free-chain-engine ("crypt32.dll" "CertFreeCertificateChainEngine") ()
  "Nothing to free."
  0)

(define-win32 w-cert-verify-chain-policy ("crypt32.dll" "CertVerifyCertificateChainPolicy") (policy chain parameters status)
  "CERT_CHAIN_POLICY_BASE and _SSL: the chain's trust, and for SSL the server's name in its leaf; the error goes
in the CERT_CHAIN_POLICY_STATUS."
  (let* ((entry (gethash chain (win32/handles *w*)))
         (error (cond ((not (and (consp entry) (eq (first entry) :chain))) +w-crypt-e-not-found+)
                      (t (destructuring-bind (leaf elements trust) (rest entry)
                           (declare (ignore elements))
                           (let* ((extra (if (eql parameters 0) 0 (w-u64 (+ parameters 8))))
                                  (flags (if (eql parameters 0) 0 (w-u32 (+ parameters 4))))
                                  (server (and (= policy 4) (not (eql extra 0)) (/= 0 (w-u64 (+ extra 16)))
                                               (w-wstring (w-u64 (+ extra 16)))))
                                  (checks (if (and (= policy 4) (not (eql extra 0))) (w-u32 (+ extra 8)) 0)))
                             (cond ((and (logtest trust +w-trust-untrusted-root+) (not (logtest flags #x10)) (not (logtest checks #x100)))
                                    #x800B0109)                ; CERT_E_UNTRUSTEDROOT
                                   ((logtest trust +w-trust-not-signature-valid+) #x80096004)
                                   ((and (logtest trust +w-trust-not-time-valid+) (not (logtest flags #x7)) (not (logtest checks #x2000)))
                                    #x800B0101)                ; CERT_E_EXPIRED
                                   ((and server (not (logtest checks #x1000))
                                         (not (certificate-names-host? leaf (tls-host-identity server))))
                                    #x800B010F)                ; CERT_E_CN_NO_MATCH
                                   (t 0))))))))
    (w-put-u32 (+ status 4) error) (w-put-u32 (+ status 8) (if (= error 0) 0 0)) (w-put-u32 (+ status 12) 0)
    1))

(define-win32-both w-crypt-string-to-binary ("crypt32.dll" ("CryptStringToBinaryA") ("CryptStringToBinaryW"))
    ((text :text) nil nil buffer size skipped flags)
  "Base64 or PEM text to bytes (CRYPT_STRING_BASE64HEADER, _BASE64, _ANY): the size needed when BUFFER is NULL."
  (let* ((begin (search "-----BEGIN" text))
         (body (if begin
                   (let* ((start (or (position #\Newline text :start begin) (length text))) (end (search "-----END" text :start2 start)))
                     (subseq text start end))
                   text))
         (octets (base64-decode body)))
    (cond ((eql buffer 0) (w-put-u32 size (length octets)) 1)
          ((< (w-u32 size) (length octets)) (w-put-u32 size (length octets)) (w-fail 234 0))
          (t (w-write buffer octets) (w-put-u32 size (length octets))
             (unless (eql skipped 0) (w-put-u32 skipped 0))
             (unless (eql flags 0) (w-put-u32 flags (if begin 0 1)))
             1))))
