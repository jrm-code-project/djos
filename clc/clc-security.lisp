;;; -*- mode: lisp; -*-
;;; Security descriptors and capabilities on the host (DECISIONS.md D80).  clc-runtime/security.lisp
;;; is portable Common Lisp: its forms are evaluated here in DJOS-SECURITY and tested against
;;; descriptors Windows encoded, against a set-based model of the access check, and for
;;; attenuation that never escalates.

(defpackage "DJOS-SECURITY" (:use "COMMON-LISP")
  (:documentation "Host namespace for the portable security and byte-access
routines.  Test descriptor encodings, access decisions and capabilities
without importing the target's API into the host user package.")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))

(in-package "DJOS-CLC-TEST")

(defun load-security-core ()
  "Evaluates the forms of clc-runtime/bytes.lisp and security.lisp in DJOS-SECURITY (their
IN-PACKAGE, and the IMPORT into COMMON-LISP-USER that serves the target, skipped)."
  (let ((*package* (find-package "DJOS-SECURITY")))
    (dolist (file '("clc-runtime/bytes.lisp" "clc-runtime/security.lisp"))
      (with-open-file (in (asdf:system-relative-pathname "djos-clc" file))
        (do ((form (read in nil in) (read in nil in)))
            ((eq form in))
          (unless (and (consp form) (member (symbol-name (car form)) '("IN-PACKAGE" "IMPORT") :test #'string=))
            (eval form)))))))

(load-security-core)

(in-suite clc)

(defun hex-octets (hex)
  "Decode consecutive pairs of hexadecimal digits in HEX as an octet vector
in printed order.  A final unpaired digit does not contribute a byte."
  (let ((v (make-array (floor (length hex) 2) :element-type '(unsigned-byte 8))))
    (dotimes (i (length v) v) (setf (aref v i) (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defparameter *windows-security-descriptors*
  ;; SDDL and the bytes .NET's RawSecurityDescriptor.GetBinaryForm gives for it (Windows 11)
  '(("O:SYG:BAD:(A;;GA;;;SY)(A;;0x1200a9;;;BU)"
     "0100048014000000200000000000000030000000010100000000000512000000010200000000000520000000200200000200340002000000000014000000001001010000000000051200000000001800a900120001020000000000052000000021020000")
    ("O:BAG:SYD:(D;OICI;0x10000;;;WD)(A;ID;0x1f01ff;;;S-1-5-21-1-2-3-1001)S:(AU;FA;0x10000;;;WD)"
     "010014801400000024000000300000004c0000000102000000000005200000002002000001010000000000051200000002001c000100000002801400000001000101000000000001000000000200400002000000010314000000010001010000000000010000000000102400ff011f00010500000000000515000000010000000200000003000000e9030000")
    ("O:SYD:NO_ACCESS_CONTROL" "0100048014000000000000000000000000000000010100000000000512000000"))
  "Pairs of SDDL text and hexadecimal self-relative descriptors produced by
Windows 11's RawSecurityDescriptor.GetBinaryForm.  These independent fixtures
cover allow, deny and audit entries as well as a null DACL.")

(defun sd-summary (sd)
  "Return a structural description of SD for EQUAL comparisons: owner and group
SID strings followed by DACL and SACL entries in their original order."
  (flet ((sid (s)
           "Render SID S if present, preserving NIL for an absent owner or group."
           (and s (djos-security::sid-string s)))
         (acl (a)
           "Project each ACE to type, mask, SID and flags, preserving non-ACL markers."
           (if (djos-security::acl-p a)
               (mapcar (lambda (ace) (list (djos-security::ace-type ace) (djos-security::ace-mask ace)
                                           (djos-security::sid-string (djos-security::ace-sid ace))
                                           (djos-security::ace-flags ace)))
                       (djos-security::acl-aces a))
               a)))
    (list (sid (djos-security::security-descriptor-owner sd)) (sid (djos-security::security-descriptor-group sd))
          (acl (djos-security::security-descriptor-dacl sd)) (acl (djos-security::security-descriptor-sacl sd)))))

(test security-sids-and-binary-form
  "SIDs in string form; security descriptors in NT's self-relative form: Windows' bytes parse to
the expected descriptors and are written back byte for byte, and a descriptor built with the API
encodes as Windows encodes the same SDDL."
  (is (string= "S-1-5-21-1-2-3-1001" (djos-security::sid-string (djos-security::parse-sid "S-1-5-21-1-2-3-1001"))))
  (is (djos-security::sid= djos-security::*local-system-sid* (djos-security::parse-sid "SY")))
  (is (string= "S-1-5-32-544" (djos-security::sid-string (djos-security::parse-sid "BA"))))
  (dolist (bad '("S-1" "X-1-5" "S-2-5-18" "S-1-5-x" "S-1--5"))
    (signals error (djos-security::parse-sid bad)))
  (let ((parsed (mapcar (lambda (entry)
                          (djos-security::parse-security-descriptor (hex-octets (second entry))))
                        *windows-security-descriptors*)))
    (is (equal '("S-1-5-18" "S-1-5-32-544" ((:allow #x10000000 "S-1-5-18" ()) (:allow #x1200A9 "S-1-5-32-545" ())) nil)
               (sd-summary (first parsed))))
    (is (equal '("S-1-5-32-544" "S-1-5-18"
                 ((:deny #x10000 "S-1-1-0" (:object-inherit :container-inherit))
                  (:allow #x1F01FF "S-1-5-21-1-2-3-1001" (:inherited)))
                 ((:audit #x10000 "S-1-1-0" (:failed-access))))
               (sd-summary (second parsed))))
    (is (equal '("S-1-5-18" nil :null nil) (sd-summary (third parsed))))
    (mapc (lambda (sd entry)
            (destructuring-bind (sddl hex) entry
              (is (equalp (hex-octets hex) (djos-security::security-descriptor-bytes sd))
                  "~A written back differs" sddl)))
          parsed *windows-security-descriptors*))
  (is (equalp (hex-octets (second (first *windows-security-descriptors*)))
              (djos-security::security-descriptor-bytes
               (djos-security::create-security-descriptor
                :owner "SY" :group "BA"
                :dacl (list (djos-security::make-ace :allow :generic-all "SY")
                            (djos-security::make-ace :allow #x1200A9 "BU")))))))

(defun check (sd context desired)
  "Collect both ACCESS-CHECK results for descriptor SD and security CONTEXT
as a list: the granted mask and whether the request for DESIRED succeeded."
  (multiple-value-list (djos-security::access-check sd context desired)))

(test security-access-check
  "The access check: deny ACEs count before allow ACEs wherever they stand, a deny of any requested
right refuses the request, the owner keeps READ-CONTROL and WRITE-DAC against any deny, NULL and
empty DACLs, the default DACL, generic mapping, MAXIMUM-ALLOWED, the SACL's privilege, and auditing."
  (let* ((alice (djos-security::make-security-context :user "S-1-5-21-9-9-9-1001" :groups '("BU")))
         (bob (djos-security::make-security-context :user "S-1-5-21-9-9-9-1002" :groups '("BU")))
         (admin (djos-security::make-security-context :user "S-1-5-21-9-9-9-500" :groups '("BA")
                                                      :privileges '(:security)))
         (read #x120089) (write #x120116))
    ;; the deny comes last in the list, and still wins
    (let ((sd (djos-security::create-security-descriptor
               :owner "S-1-5-21-9-9-9-1001"
               :dacl (list (djos-security::make-ace :allow :generic-all "BU")
                           (djos-security::make-ace :deny :write-data "S-1-5-21-9-9-9-1002")))))
      (is (eq :deny (djos-security::ace-type (first (djos-security::acl-aces (djos-security::security-descriptor-dacl sd))))))
      (is (equal (list read t) (check sd bob :generic-read)))
      (is (equal '(0 nil) (check sd bob :generic-write)) "a deny of one requested right refuses all")
      (is (equal (list write t) (check sd alice :generic-write)))
      ;; MAXIMUM-ALLOWED: everything but the denied right
      (is (equal (list (logand #x1F01FF (lognot 2)) t) (check sd bob :maximum-allowed))))
    ;; the owner cannot be locked out of the descriptor
    (let ((sd (djos-security::create-security-descriptor
               :owner "S-1-5-21-9-9-9-1001"
               :dacl (list (djos-security::make-ace :deny :generic-all "WD")))))
      (is (equal '(0 nil) (check sd alice :read-data)))
      (is (equal (list #x60000 t) (check sd alice '(:read-control :write-dac))))
      (is (equal '(0 nil) (check sd bob :read-control))))
    ;; NULL DACL: everything to everyone; empty DACL: nothing but the owner's rights
    (let ((null (djos-security::create-security-descriptor :owner "SY" :dacl :null))
          (empty (djos-security::create-security-descriptor :owner "S-1-5-21-9-9-9-1001" :dacl '())))
      (is (equal (list write t) (check null bob :generic-write)))
      (is (equal '(0 nil) (check empty bob :read-data)))
      (is (equal '(0 nil) (check empty alice :read-data)))
      (is (equal (list #x20000 t) (check empty alice :read-control))))
    ;; the default DACL: the owner and LOCAL SYSTEM
    (let ((sd (djos-security::create-security-descriptor :owner "S-1-5-21-9-9-9-1001")))
      (is (equal (list #x1F01FF t) (check sd alice :generic-all)))
      (is (equal '(0 nil) (check sd bob :read-data)))
      (is (second (check sd (djos-security::make-security-context :user "SY") :generic-all))))
    ;; devices: LOCAL SYSTEM and the Administrators only
    (let ((sd (djos-security::device-security-descriptor)))
      (is (second (check sd admin :generic-all)))
      (is (equal '(0 nil) (check sd alice :read-data))))
    ;; the SACL needs the :SECURITY privilege, whatever the DACL says
    (let ((sd (djos-security::create-security-descriptor :owner "SY" :dacl :null)))
      (is (equal '(0 nil) (check sd alice :access-system-security)))
      (is (equal (list #x1000000 t) (check sd admin :access-system-security))))
    ;; auditing: an audit ACE fires on the outcome its flags name
    (let* ((events '())
           (djos-security::*audit-hook* (lambda (sid desired granted outcome object)
                                          (push (list (djos-security::sid-string sid) desired granted outcome object) events)))
           (sd (djos-security::create-security-descriptor
                :owner "SY"
                :dacl (list (djos-security::make-ace :allow :read-data "BU"))
                :sacl (list (djos-security::make-ace :audit :generic-all "WD" :failed-access)))))
      (djos-security::access-check sd alice :read-data :object :file)
      (djos-security::access-check sd alice :write-data :object :file)
      (is (equal '(("S-1-1-0" 2 0 :failure :file)) events)))
    ;; ACL kinds are checked
    (signals error (djos-security::make-acl (list (djos-security::make-ace :audit 1 "WD"))))
    (signals error (djos-security::make-acl (list (djos-security::make-ace :allow 1 "WD")) :kind :sacl))))

(defun random-model-case (random)
  "Advance random state RANDOM to generate four values for MODEL-ACCESS:
zero to five allow or deny ACEs, an owner SID, a user and group context,
and a desired mask drawn from the same rights as the ACEs."
  (let* ((sids (mapcar #'djos-security::parse-sid '("S-1-5-21-7-1" "S-1-5-21-7-2" "S-1-5-21-7-3" "WD")))
         (rights '(1 2 4 8 #x10000 #x20000 #x40000 #x80000))
         (pick-mask (lambda ()
                      (fold-left (lambda (mask r) (if (zerop (random 3 random)) (+ mask r) mask)) 0 rights)))
         (aces (let ((collected '()))
                 (dotimes (k (random 6 random) (nreverse collected))
                   (push (djos-security::make-ace (if (zerop (random 3 random)) :deny :allow)
                                                  (funcall pick-mask) (nth (random 4 random) sids))
                         collected))))
         (owner (nth (random 4 random) sids))
         (user (nth (random 3 random) sids))
         (groups (remove-if (lambda (s) (declare (ignore s)) (zerop (random 2 random))) (subseq sids 0 3))))
    (values aces owner (djos-security::make-security-context :user user :groups groups) (funcall pick-mask))))

(defun model-access (aces owner context desired)
  "The access check as sets: the owner's rights O; D and A the unions of the matching deny and allow
masks; granted iff the rest of DESIRED meets no deny and lies within A."
  (let* ((has (lambda (sid) (djos-security::context-has-sid-p context sid)))
         (o (if (funcall has owner) (logand desired #x60000) 0))
         (rest (logand desired (lognot o)))
         (d (reduce #'logior (mapcar #'djos-security::ace-mask
                                     (remove-if-not (lambda (a) (and (eq (djos-security::ace-type a) :deny) (funcall has (djos-security::ace-sid a)))) aces))
                    :initial-value 0))
         (a (reduce #'logior (mapcar #'djos-security::ace-mask
                                     (remove-if-not (lambda (a) (and (eq (djos-security::ace-type a) :allow) (funcall has (djos-security::ace-sid a)))) aces))
                    :initial-value 0)))
    (and (zerop (logand rest d)) (zerop (logand rest (lognot a))))))

(test security-access-check-model
  "20,000 random DACLs, contexts and requests: the access check agrees with the set-based model,
grants exactly the rights asked for, and gives the same answer whatever the order of the ACEs."
  (let ((random (sb-ext:seed-random-state 80)) (disagreements 0) (order-dependent 0) (wrong-grants 0))
    (dotimes (n 20000)
      (multiple-value-bind (aces owner context desired) (random-model-case random)
        (let* ((sd (djos-security::create-security-descriptor :owner owner :dacl aces))
               (shuffled (djos-security::create-security-descriptor
                          :owner owner :dacl (let ((v (coerce aces 'vector)))
                                               (do ((i (1- (length v)) (1- i))) ((< i 1))
                                                 (rotatef (aref v i) (aref v (random (1+ i) random))))
                                               (coerce v 'list)))))
          (multiple-value-bind (granted ok) (djos-security::access-check sd context desired)
            (unless (eq ok (model-access aces owner context desired)) (incf disagreements))
            (when (and ok (/= granted desired)) (incf wrong-grants))
            (unless (equal (multiple-value-list (djos-security::access-check shuffled context desired))
                           (list granted ok))
              (incf order-dependent))))))
    (is (zerop disagreements))
    (is (zerop wrong-grants))
    (is (zerop order-dependent))))

(test security-capabilities
  "Capabilities: rights checked at each use; attenuation never escalates (random chains of 5,000
derivations, each asking for random rights); revocation reaches every derived capability; the
transferable flag cannot be added back; stale handles are refused; changing a descriptor needs the
capability's rights, and an owner can always restore its DACL."
  (let* ((alice (djos-security::make-security-context :user "S-1-5-21-9-9-9-1001"))
         (bob (djos-security::make-security-context :user "S-1-5-21-9-9-9-1002"))
         (sd (djos-security::create-security-descriptor :owner "S-1-5-21-9-9-9-1001"))
         (object (list :the-file))
         (root (djos-security::open-object object sd alice :generic-all)))
    (is (eq object (djos-security::capability-object root '(:read-data :write-data))))
    (signals djos-security::access-denied (djos-security::open-object object sd bob :read-data))
    ;; random derivation chains
    (let ((random (sb-ext:seed-random-state 81)) (escalations 0) (refusals-missed 0))
      (dotimes (n 5000)
        (let ((cap root))
          (dotimes (depth 4)
            (let ((ask (random #x200000 random)))
              (if (zerop (logand ask (lognot (djos-security::capability-rights cap))))
                  (let ((child (djos-security::attenuate-capability cap ask)))
                    (unless (zerop (logand (djos-security::capability-rights child)
                                           (lognot (djos-security::capability-rights cap))))
                      (incf escalations))
                    (setf cap child))
                  (unless (handler-case (progn (djos-security::attenuate-capability cap ask) nil)
                            (djos-security::access-denied () t))
                    (incf refusals-missed)))))))
      (is (zerop escalations))
      (is (zerop refusals-missed)))
    (let* ((reader (djos-security::attenuate-capability root :read-data :transferable nil))
           (inner (djos-security::attenuate-capability reader :read-data)))
      (signals djos-security::access-denied (djos-security::capability-object reader :write-data))
      (is (not (djos-security::capability-transferable inner)))
      (signals djos-security::access-denied (djos-security::attenuate-capability reader :read-data :transferable t))
      ;; revoking the middle of a chain
      (djos-security::revoke-capability reader)
      (is (not (djos-security::capability-valid-p inner)))
      (is (djos-security::capability-valid-p root))
      (signals djos-security::access-denied (djos-security::capability-object inner :read-data))
      (signals djos-security::access-denied (djos-security::attenuate-capability inner :read-data)))
    ;; handles
    (let* ((h (djos-security::context-add-capability alice root))
           (h2 (djos-security::attenuate-handle alice h :read-data)))
      (is (= 1 (djos-security::capability-rights (djos-security::context-capability alice h2))))
      (djos-security::close-handle alice h2)
      (signals djos-security::access-denied (djos-security::context-capability alice h2))
      (let ((h3 (djos-security::attenuate-handle alice h :write-data)))
        (is (/= h2 h3) "a reused slot gives a new handle")
        (signals djos-security::access-denied (djos-security::context-capability alice h2)))
      (let ((given (djos-security::transfer-handle alice h bob :read-data)))
        (is (= 1 (djos-security::capability-rights (djos-security::context-capability bob given)))))
      (let ((sealed (djos-security::context-add-capability
                     alice (djos-security::attenuate-capability root :read-data :transferable nil))))
        (signals djos-security::access-denied (djos-security::transfer-handle alice sealed bob))))
    ;; descriptors change through capabilities
    (let ((reader (djos-security::attenuate-capability root :read-data)))
      (signals djos-security::access-denied (djos-security::set-dacl reader sd '()))
      (djos-security::set-dacl root sd (list (djos-security::make-ace :deny :generic-all "WD")))
      (signals djos-security::access-denied (djos-security::open-object object sd alice :read-data))
      (let ((owner-cap (djos-security::open-object object sd alice :write-dac)))
        (djos-security::set-dacl owner-cap sd (list (djos-security::make-ace :allow :generic-all "S-1-5-21-9-9-9-1001"))))
      (is (djos-security::open-object object sd alice :read-data))
      (signals djos-security::access-denied (djos-security::set-owner root sd alice "S-1-5-21-9-9-9-1002"))
      (djos-security::set-owner root sd (djos-security::make-security-context :user "S-1-5-21-9-9-9-1001" :privileges '(:take-ownership))
                                "S-1-5-21-9-9-9-1002")
      (is (string= "S-1-5-21-9-9-9-1002" (djos-security::sid-string (djos-security::security-descriptor-owner sd)))))))

(in-suite clc-qemu)

(defparameter *security-forms*
  `((in-package "DJOS-CL-USER")
    (defun sec-octets (hex)
      (let ((v (make-array (floor (length hex) 2) :element-type '(unsigned-byte 8))))
        (dotimes (i (length v) v) (setf (aref v i) (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))
    ;; Windows' bytes parse and are written back unchanged
    (format t "~&BINARY ~S~%"
            (mapcar (lambda (hex)
                      (equalp (sec-octets hex)
                              (djos-system::security-descriptor-bytes
                               (djos-system::parse-security-descriptor (sec-octets hex)))))
                    ',(mapcar #'second *windows-security-descriptors*)))
    (let* ((alice (djos-system::make-security-context :user "S-1-5-21-9-9-9-1001" :groups '("BU")))
           (bob (djos-system::make-security-context :user "S-1-5-21-9-9-9-1002" :groups '("BU")))
           (sd (djos-system::create-security-descriptor
                :owner "S-1-5-21-9-9-9-1001"
                :dacl (list (djos-system::make-ace :allow :generic-all "BU")
                            (djos-system::make-ace :deny :write-data "S-1-5-21-9-9-9-1002")))))
      (format t "~&CHECK ~S~%"
              (list (multiple-value-list (djos-system::access-check sd bob :generic-read))
                    (multiple-value-list (djos-system::access-check sd bob :generic-write))
                    (multiple-value-list (djos-system::access-check sd bob :maximum-allowed))
                    (multiple-value-list (djos-system::access-check sd alice :generic-write))))
      (let* ((root (djos-system::open-object :disk sd alice :generic-all))
             (reader (djos-system::attenuate-capability root :read-data))
             (inner (djos-system::attenuate-capability reader :read-data)))
        (format t "~&CAPS ~S ~S ~S~%"
                (djos-system::capability-object reader :read-data)
                (handler-case (djos-system::attenuate-capability reader :write-data)
                  (djos-system::access-denied () :refused))
                (progn (djos-system::revoke-capability reader)
                       (handler-case (djos-system::capability-object inner :read-data)
                         (djos-system::access-denied () :revoked)))))))
  "Guest forms for SECURITY-ON-TARGET.  Round-trip the Windows descriptor
bytes, report access decisions and exercise capability derivation and
revocation through the target's compiled security functions.")

(test security-on-target
  "The security module compiled by CLC and run on the target (D80): Windows' descriptors written
back byte for byte, the deny-first access check, MAXIMUM-ALLOWED, attenuation refused beyond the
parent's rights, and revocation reaching a derived capability."
  (let ((output (boot-split *security-forms* :timeout 300)))
    (flet ((has (s)
             "Check the guest's security results for S, showing recent output on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "BINARY (T T T)")
      (has (format nil "CHECK ((~D T) (0 NIL) (~D T) (~D T))" #x120089 #x1F01FD #x120116))
      (has "CAPS :DISK :REFUSED :REVOKED")
      (has "DJOS: compiled code returned"))))
