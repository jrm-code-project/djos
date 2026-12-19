;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;;; Security descriptors and capabilities (D80).  Two faces of one model:
;;;; - The policy face, in the manner of Windows NT: SIDs name principals; a security descriptor
;;;;   holds an owner, a group, a DACL (who gets in) and a SACL (what is audited); ACCESS-CHECK
;;;;   turns a security context's request into granted rights.  Descriptors read and write NT's
;;;;   self-relative binary form, so NTFS's and Windows' descriptors can be read and written as they
;;;;   are.
;;;; - The capability face: a CAPABILITY is a reference to an object together with the rights it
;;;;   grants.  OPEN-OBJECT makes one from an access check.  Holding it is the authority: code
;;;;   reaches the object only through CAPABILITY-OBJECT, which checks the rights it needs.
;;;;   ATTENUATE-CAPABILITY derives a capability with a subset of the rights, and asking for a right
;;;;   the parent lacks is an error.  REVOKE-CAPABILITY ends a capability and everything derived
;;;;   from it.  A security context also keeps a handle table: small integers whose generation
;;;;   changes when a slot is reused, so a stale handle is refused.
;;;;
;;;; Rules, some stricter than the usual pseudocode:
;;;; - Deny ACEs are evaluated before allow ACEs, whatever their order in the list.  MAKE-ACL also
;;;;   stores them in that order: denies first, each group in its given order.  A requested right
;;;;   matching any deny ACE refuses the whole request.
;;;; - The owner always has READ-CONTROL and WRITE-DAC, which no deny ACE takes away, so an owner
;;;;   cannot be locked out of the descriptor.
;;;; - A NULL DACL (:NULL) allows everything, but only when asked for explicitly.  The default DACL
;;;;   gives GENERIC-ALL to the owner and to LOCAL SYSTEM.  An empty DACL allows nothing beyond the
;;;;   owner's rights.
;;;; - Generic rights are mapped through the object type's generic mapping before the check, and
;;;;   ACE masks are mapped too.  MAXIMUM-ALLOWED asks for everything the context may have.
;;;; - ACCESS-SYSTEM-SECURITY (reading or changing the SACL) needs the context's :SECURITY
;;;;   privilege; no ACE grants it.
;;;;
;;;; Masks follow NT's bit layout: the object's own rights in bits 0-15, the standard rights
;;;; (DELETE, READ-CONTROL, WRITE-DAC, WRITE-OWNER, SYNCHRONIZE) in bits 16-20,
;;;; ACCESS-SYSTEM-SECURITY in bit 24, MAXIMUM-ALLOWED in bit 25, and the generic rights in bits
;;;; 28-31.
;;;;
;;;; DJOS has one address space and one privilege level (D24), so all this is a discipline the
;;;; system's own code keeps, not a wall against hostile code: anything that may call the raw
;;;; memory primitives can reach any object.  It is portable Common Lisp; the host loads it into
;;;; DJOS-SECURITY to test it (clc-security.lisp), all but the final IMPORT.

;;; Access masks

(defconstant +delete+ #x10000
  "Standard access right to delete the object.")
(defconstant +read-control+ #x20000
  "Right to read the owner, group and discretionary ACL of a security descriptor.")
(defconstant +write-dac+ #x40000
  "Right to change the discretionary access control list.")
(defconstant +write-owner+ #x80000
  "Right to change the owner recorded in the security descriptor.")
(defconstant +synchronize+ #x100000
  "Standard right to wait for an object to signal.")
(defconstant +standard-rights-all+ #x1F0000
  "Mask combining delete, read control, write DACL, write owner and synchronize rights.")
(defconstant +access-system-security+ #x1000000
  "Access mask bit for the system audit ACL, requiring the security privilege.")
(defconstant +maximum-allowed+ #x2000000
  "Request the full set of rights granted by the access check instead of a fixed subset.")
(defconstant +generic-all+ #x10000000
  "Generic access bit expanded to the object type's complete rights mask.")
(defconstant +generic-execute+ #x20000000
  "Generic access bit expanded to the object type's execute rights.")
(defconstant +generic-write+ #x40000000
  "Generic access bit expanded to the object type's write rights.")
(defconstant +generic-read+ #x80000000
  "Generic access bit expanded to the object type's read rights.")

(defstruct (generic-mapping (:conc-name generic-mapping/) (:predicate generic-mapping?)
                            (:constructor make-generic-mapping (&key read write execute all)) (:copier nil))
  "Object-specific access masks substituted for generic read, write, execute and all rights."
  (read 0 :read-only t) (write 0 :read-only t) (execute 0 :read-only t) (all 0 :read-only t))

(defparameter *file-generic-mapping*
  ;; NT's FILE_GENERIC_READ, _WRITE, _EXECUTE and FILE_ALL_ACCESS
  (make-generic-mapping :read #x120089 :write #x120116 :execute #x1200A0 :all #x1F01FF)
  "The generic mapping of files and directories, and the default.")

(defparameter *device-generic-mapping* *file-generic-mapping*
  "The generic mapping of devices: as for files.")

(defparameter *access-rights*
  '((:delete . #x10000) (:read-control . #x20000) (:write-dac . #x40000) (:write-owner . #x80000)
    (:synchronize . #x100000) (:access-system-security . #x1000000) (:maximum-allowed . #x2000000)
    (:generic-all . #x10000000) (:generic-execute . #x20000000) (:generic-write . #x40000000)
    (:generic-read . #x80000000)
    ;; files (NT's FILE_*): the object's own rights
    (:read-data . 1) (:write-data . 2) (:append-data . 4) (:read-ea . 8) (:write-ea . #x10)
    (:execute . #x20) (:delete-child . #x40) (:read-attributes . #x80) (:write-attributes . #x100))
  "The names ACCESS-MASK accepts for rights.")

(defun access-mask (rights)
  "RIGHTS as a mask: an integer, a right's keyword (*ACCESS-RIGHTS*), or a list of either."
  (cond ((integerp rights)
         (unless (<= 0 rights #xFFFFFFFF) (error "Not a 32-bit access mask: ~S" rights))
         rights)
        ((listp rights) (let ((mask 0)) (dolist (r rights mask) (setf mask (logior mask (access-mask r))))))
        (t (let ((entry (assoc rights *access-rights*)))
             (unless entry (error "Unknown access right ~S" rights))
             (cdr entry)))))

(defun map-generic-rights (mask mapping)
  "MASK with its generic rights replaced by the rights MAPPING gives them."
  (let ((result (logand mask (lognot (logior +generic-all+ +generic-execute+ +generic-write+ +generic-read+)))))
    (when (logtest mask +generic-read+) (setf result (logior result (generic-mapping/read mapping))))
    (when (logtest mask +generic-write+) (setf result (logior result (generic-mapping/write mapping))))
    (when (logtest mask +generic-execute+) (setf result (logior result (generic-mapping/execute mapping))))
    (when (logtest mask +generic-all+) (setf result (logior result (generic-mapping/all mapping))))
    result))

;;; SIDs

(defstruct (sid (:conc-name sid/)
                (:predicate sid?) (:constructor build-sid (authority subauthorities)) (:copier nil))
  "Security identifier consisting of a 48-bit authority and up to fifteen 32-bit subauthorities."
  (authority 0 :read-only t)            ; the identifier authority, a 48-bit integer
  (subauthorities #() :read-only t))    ; a vector of at most 15 32-bit integers

(defun make-sid (authority &rest subauthorities)
  "Construct a SID from a 48-bit authority and up to fifteen unsigned 32-bit subauthorities."
  (unless (<= 0 authority #xFFFFFFFFFFFF) (error "Not a SID authority: ~S" authority))
  (unless (<= (length subauthorities) 15) (error "A SID has at most 15 subauthorities"))
  (dolist (s subauthorities)
    (unless (and (integerp s) (<= 0 s #xFFFFFFFF)) (error "Not a SID subauthority: ~S" s)))
  (build-sid authority (coerce subauthorities 'vector)))

(defun sid= (a b)
  "Compare SIDs A and B by authority and ordered subauthorities."
  (and (= (sid/authority a) (sid/authority b)) (equalp (sid/subauthorities a) (sid/subauthorities b))))

(defun sid-string (sid)
  "SID in NT's string form, such as S-1-5-18."
  (format nil "S-1-~D~{-~D~}" (sid/authority sid) (coerce (sid/subauthorities sid) 'list)))

(defun parse-sid (string)
  "The SID STRING names: NT's string form (S-1-5-32-544) or a well-known abbreviation (SY, BA, BU,
WD, CO, AU)."
  (let ((known (assoc string '(("SY" 5 18) ("BA" 5 32 544) ("BU" 5 32 545) ("WD" 1 0) ("CO" 3 0) ("AU" 5 11))
                      :test #'string-equal)))
    (if known
        (apply #'make-sid (rest known))
        (let ((parts '()) (start 0))
          (let next ()
            (let ((dash (position #\- string :start start)))
              (push (subseq string start dash) parts)
              (when dash (setf start (1+ dash)) (next))))
          (setf parts (nreverse parts))
          (unless (and (>= (length parts) 3) (string-equal (first parts) "S") (string= (second parts) "1"))
            (error "Not a SID: ~S" string))
          (apply #'make-sid (mapcar (lambda (p)
                                      (or (and (plusp (length p)) (every #'digit-char-p p) (parse-integer p))
                                          (error "Not a SID: ~S" string)))
                                    (cddr parts)))))))

(defparameter *everyone-sid* (make-sid 1 0)
  "The Everyone SID included in every security context.")
(defparameter *creator-owner-sid* (make-sid 3 0)
  "The Creator Owner SID used as a placeholder in inheritable ACEs.")
(defparameter *authenticated-users-sid* (make-sid 5 11)
  "The well-known SID for the Authenticated Users group.")
(defparameter *local-system-sid* (make-sid 5 18)
  "The Local System SID granted full access by the default DACL.")
(defparameter *administrators-sid* (make-sid 5 32 544)
  "The built-in Administrators group SID granted full access to devices by default.")
(defparameter *users-sid* (make-sid 5 32 545)
  "The SID of the built-in Users group.")

(defmethod print-object ((sid sid) stream)
  "Write the security identifier in S-notation inside an unreadable object description."
  (print-unreadable-object (sid stream :type t) (write-string (sid-string sid) stream)))

;;; ACEs, ACLs and security descriptors

(defparameter *ace-flags*
  '((:object-inherit . 1) (:container-inherit . 2) (:no-propagate-inherit . 4) (:inherit-only . 8)
    (:inherited . #x10) (:successful-access . #x40) (:failed-access . #x80))
  "Inheritance and audit flag keywords paired with their NT ACE header bits.")

(defstruct (ace (:conc-name ace/) (:predicate ace?) (:constructor build-ace (type mask sid flags)) (:copier nil))
  "One allow, deny or audit rule associating a rights mask and flags with a SID."
  (type :allow :read-only t)            ; :ALLOW, :DENY or :AUDIT
  (mask 0 :read-only t)
  (sid nil :read-only t)
  (flags '() :read-only t))             ; keywords of *ACE-FLAGS*

(defun make-ace (type rights sid &rest flags)
  "An ACE: TYPE :ALLOW, :DENY or :AUDIT, RIGHTS (as ACCESS-MASK takes them), SID (a SID or its
string), FLAGS from *ACE-FLAGS*."
  (unless (member type '(:allow :deny :audit)) (error "Not an ACE type: ~S" type))
  (dolist (f flags) (unless (assoc f *ace-flags*) (error "Not an ACE flag: ~S" f)))
  (build-ace type (access-mask rights) (if (stringp sid) (parse-sid sid) sid) flags))

(defstruct (acl (:conc-name acl/) (:predicate acl?) (:constructor build-acl (aces)) (:copier nil))
  "Ordered sequence of access control entries consulted when checking or auditing access."
  (aces '() :read-only t))

(defun make-acl (aces &key (kind :dacl))
  "An ACL of ACES.  A DACL (KIND :DACL) holds allow and deny ACEs, stored denies first, each in the
order given; a SACL (:SACL) holds audit ACEs."
  (dolist (ace aces)
    (unless (ace? ace) (error "Not an ACE: ~S" ace))
    (unless (if (eq kind :sacl) (eq (ace/type ace) :audit) (member (ace/type ace) '(:allow :deny)))
      (error "A ~A cannot hold an ~(~A~) ACE" kind (ace/type ace))))
  (build-acl (if (eq kind :sacl)
                 (copy-list aces)
                 (append (remove :allow aces :key #'ace/type) (remove :deny aces :key #'ace/type)))))

(defstruct (security-descriptor (:conc-name security-descriptor/) (:predicate security-descriptor?)
                                (:constructor make-security-descriptor (owner group dacl sacl)) (:copier nil))
  "Object ownership, group, discretionary access rules and system audit rules."
  (owner nil)                           ; a SID, or NIL
  (group nil :read-only t)                           ; a SID, or NIL
  (dacl nil)                            ; an ACL, or :NULL for a NULL DACL (everything allowed)
  (sacl nil :read-only t))                           ; an ACL, or NIL

(defun as-acl (value kind)
  "Return an existing ACL unchanged or build one of KIND from a list of ACEs."
  (cond ((acl? value) value)
        ((listp value) (make-acl value :kind kind))
        (t (error "Not an ACL: ~S" value))))

(defun create-security-descriptor (&key owner group (dacl :default) sacl)
  "A security descriptor.  OWNER and GROUP are SIDs or their strings.  DACL is an ACL, a list of
ACEs, :NULL (everything allowed, to everyone), or :DEFAULT (GENERIC-ALL for the owner and for LOCAL
SYSTEM).  SACL is NIL, an ACL or a list of audit ACEs."
  (let ((owner (if (stringp owner) (parse-sid owner) owner))
        (group (if (stringp group) (parse-sid group) group)))
    (make-security-descriptor
     owner group
     (case dacl
       (:null :null)
       (:default (make-acl (cons (make-ace :allow +generic-all+ *local-system-sid*)
                                 (when (and owner (not (sid= owner *local-system-sid*)))
                                   (list (make-ace :allow +generic-all+ owner))))))
       (t (as-acl dacl :dacl)))
     (and sacl (as-acl sacl :sacl)))))

(defun device-security-descriptor ()
  "The descriptor a device gets: owned by LOCAL SYSTEM, GENERIC-ALL for LOCAL SYSTEM and the
Administrators, nothing for anyone else."
  (create-security-descriptor :owner *local-system-sid* :group *administrators-sid*
                              :dacl (list (make-ace :allow +generic-all+ *local-system-sid*)
                                          (make-ace :allow +generic-all+ *administrators-sid*))))

;;; Security contexts (the token of a thread or a session)

(defstruct (security-context (:conc-name security-context/) (:predicate security-context?)
                             (:constructor build-security-context (user groups privileges)) (:copier nil))
  "User and group identities, privileges and handle state used for access checks."
  (user nil :read-only t)
  (groups '() :read-only t)             ; SIDs, Everyone included
  (privileges '() :read-only t)         ; keywords: :SECURITY (the SACL), :TAKE-OWNERSHIP
  (handles (make-array 8 :initial-element nil))) ; slots: NIL or (capability . generation)

(defun make-security-context (&key user groups privileges)
  "A security context for USER (a SID or its string), with GROUPS and PRIVILEGES.  Everyone is
always among its groups."
  (let ((groups (mapcar (lambda (g) (if (stringp g) (parse-sid g) g)) groups)))
    (build-security-context (if (stringp user) (parse-sid user) user)
                            (if (find *everyone-sid* groups :test #'sid=) groups (cons *everyone-sid* groups))
                            privileges)))

(defun context-has-sid? (context sid)
  "Return true if SID identifies CONTEXT's user or one of its groups."
  (or (and (security-context/user context) (sid= sid (security-context/user context)))
      (and (find sid (security-context/groups context) :test #'sid=) t)))

;;; The access check

(defvar *audit-hook* nil
  "NIL, or a function that the access check calls for each audit ACE that fires, with the SID, the
mask asked for, the mask granted, :SUCCESS or :FAILURE, and the object.")

(defun audit (sd context desired granted ok object mapping)
  "Call *AUDIT-HOOK* for each applicable SACL entry matching CONTEXT, the requested rights and the
access outcome."
  (let ((sacl (security-descriptor/sacl sd)))
    (when (and sacl *audit-hook*)
      (dolist (ace (acl/aces sacl))
        (when (and (not (member :inherit-only (ace/flags ace)))
                   (context-has-sid? context (ace/sid ace))
                   (logtest desired (map-generic-rights (ace/mask ace) mapping))
                   (member (if ok :successful-access :failed-access) (ace/flags ace)))
          (funcall *audit-hook* (ace/sid ace) desired granted (if ok :success :failure) object))))))

(defun access-check (sd context desired &key (mapping *file-generic-mapping*) object)
  "Whether CONTEXT may have the rights DESIRED (as ACCESS-MASK takes them) on an object protected
by SD.  Returns the granted mask and T, or 0 and NIL.  Deny ACEs count before allow ACEs; a deny
matching any requested right refuses the request.  MAXIMUM-ALLOWED in DESIRED asks for everything
allowed.  The owner always has READ-CONTROL and WRITE-DAC."
  (let* ((desired (map-generic-rights (access-mask desired) mapping))
         (maximum (logtest desired +maximum-allowed+))
         (desired (logand desired (lognot +maximum-allowed+)))
         (everything (logior (generic-mapping/all mapping) +standard-rights-all+))
         (owner (security-descriptor/owner sd))
         (dacl (security-descriptor/dacl sd))
         (granted 0)
         (ok
           (block check
             ;; the SACL is reached only through a privilege
             (when (logtest desired +access-system-security+)
               (unless (member :security (security-context/privileges context)) (return-from check nil))
               (setf granted +access-system-security+))
             (let ((wanted (logand desired (lognot +access-system-security+))))
               ;; the owner's rights, which no ACE takes away
               (when (and owner (context-has-sid? context owner))
                 (setf granted (logior granted (if maximum
                                                   (logior +read-control+ +write-dac+)
                                                   (logand wanted (logior +read-control+ +write-dac+))))))
               (when (eq dacl :null)
                 (setf granted (logior granted (if maximum everything wanted)))
                 (return-from check t))
               (let ((remaining (logand wanted (lognot granted)))
                     (denied 0) (allowed 0))
                 ;; two passes: every deny ACE, then every allow ACE, whatever the list's order
                 (dolist (type '(:deny :allow))
                   (dolist (ace (acl/aces dacl))
                     (when (and (eq (ace/type ace) type)
                                (not (member :inherit-only (ace/flags ace)))
                                (context-has-sid? context (ace/sid ace)))
                       (let ((mask (map-generic-rights (ace/mask ace) mapping)))
                         (if (eq type :deny)
                             (progn (when (and (not maximum) (logtest remaining mask)) (return-from check nil))
                                    (setf denied (logior denied mask)))
                             (setf allowed (logior allowed mask)))))))
                 (if maximum
                     (progn (setf granted (logior granted (logand allowed (lognot denied))))
                            (and (zerop (logand wanted (lognot granted))) (plusp granted)))
                     (progn (setf granted (logior granted (logand remaining allowed)))
                            (zerop (logand wanted (lognot granted))))))))))
    (audit sd context desired granted ok object mapping)
    (if ok (values granted t) (values 0 nil))))

(define-condition access-denied (error)
  ((object :initarg :object :initform nil :reader access-denied-object)
   (desired :initarg :desired :reader access-denied-desired)
   (reason :initarg :reason :initform nil :reader access-denied-reason))
  (:report (lambda (condition stream)
             (format stream "Access denied~@[ to ~S~]: rights #x~X~@[ (~A)~]" (access-denied-object condition)
                     (access-denied-desired condition) (access-denied-reason condition))))
  (:documentation "The requested rights were refused; records the desired mask, object and reason when known."))

;;; Capabilities

(defstruct (capability (:constructor make-capability (target rights parent transferable))
                       (:conc-name capability/) (:predicate capability?) (:copier nil))
  "Reference granting specific rights to a target, subject to revocation through its parent chain."
  (target nil :read-only t)             ; the object: reached only through CAPABILITY-OBJECT
  (rights 0 :read-only t)
  (parent nil :read-only t)             ; the capability it was derived from, or NIL
  (transferable t :read-only t)         ; whether it may go into another context's handle table
  (revoked nil))

(defun capability-rights (capability)
  "Return the granted rights mask without checking for revocation."
  (capability/rights capability))
(defun capability-transferable (capability)
  "Return CAPABILITY's transfer flag without checking whether it is still valid."
  (capability/transferable capability))

(defmethod print-object ((capability capability) stream)
  "Show the rights mask and revocation status without printing the target object."
  (print-unreadable-object (capability stream :type t :identity t)
    (format stream "#x~X~:[~; revoked~]" (capability-rights capability) (not (capability-valid? capability)))))

(defun capability-valid? (capability)
  "Whether neither CAPABILITY nor any capability it derives from has been revoked."
  (let next ((c capability))
    (or (null c)
        (and (not (capability/revoked c)) (next (capability/parent c))))))

(defun open-object (object sd context desired &key (mapping *file-generic-mapping*) (transferable t))
  "A capability for OBJECT with the rights the access check grants CONTEXT for DESIRED; an
ACCESS-DENIED error if it grants none."
  (multiple-value-bind (granted ok) (access-check sd context desired :mapping mapping :object object)
    (unless ok
      (error 'access-denied :object object :desired (map-generic-rights (access-mask desired) mapping)))
    (make-capability object granted nil transferable)))

(defun capability-object (capability rights)
  "CAPABILITY's object, if CAPABILITY is valid and holds every right in RIGHTS; otherwise an
ACCESS-DENIED error.  This is how code reaches an object it holds a capability for."
  (let ((mask (access-mask rights)))
    (unless (capability? capability)
      (error 'access-denied :desired mask :reason "not a capability"))
    (unless (capability-valid? capability)
      (error 'access-denied :object (capability/target capability) :desired mask :reason "revoked"))
    (unless (zerop (logand mask (lognot (capability-rights capability))))
      (error 'access-denied :object (capability/target capability) :desired mask
                            :reason (format nil "the capability holds #x~X" (capability-rights capability))))
    (capability/target capability)))

(defun attenuate-capability (capability rights &key (transferable (capability-transferable capability)))
  "A capability derived from CAPABILITY, with RIGHTS, which must all be CAPABILITY's: asking for one
it lacks is an ACCESS-DENIED error.  It cannot be transferable unless CAPABILITY is.  Revoking
CAPABILITY revokes it too."
  (let ((mask (access-mask rights)))
    (unless (capability-valid? capability)
      (error 'access-denied :object (capability/target capability) :desired mask :reason "revoked"))
    (unless (zerop (logand mask (lognot (capability-rights capability))))
      (error 'access-denied :object (capability/target capability) :desired mask
                            :reason "a derived capability cannot hold rights its parent lacks"))
    (when (and transferable (not (capability-transferable capability)))
      (error 'access-denied :object (capability/target capability) :desired mask
                            :reason "a derived capability cannot be transferable when its parent is not"))
    (make-capability (capability/target capability) (logand mask (capability-rights capability))
                      capability (and transferable t))))

(defun revoke-capability (capability)
  "Revokes CAPABILITY and every capability derived from it."
  (setf (capability/revoked capability) t)
  nil)

;;; Handle tables

(defconstant +handle-index-bits+ 20
  "Number of low handle bits selecting a table entry below the generation field.")

(defun handle-slot (context handle)
  "Return CONTEXT's table entry or NIL, the slot index and the generation encoded in HANDLE,
without validating the generation."
  (let* ((index (logand handle (1- (ash 1 +handle-index-bits+))))
         (generation (ash handle (- +handle-index-bits+)))
         (table (security-context/handles context))
         (entry (and (< index (length table)) (aref table index))))
    (values entry index generation)))

(defun context-add-capability (context capability)
  "Puts CAPABILITY in CONTEXT's handle table; returns its handle."
  (let* ((table (security-context/handles context))
         (index (or (position-if (lambda (e) (or (null e) (null (car e)))) table)
                    (let* ((n (length table))
                           (bigger (make-array (* 2 n) :initial-element nil)))
                      (replace bigger table)
                      (setf table bigger
                            (security-context/handles context) table)
                      n)))
         (generation (let ((old (aref table index))) (if old (1+ (cdr old)) 0))))
    (setf (aref table index) (cons capability generation))
    (logior index (ash generation +handle-index-bits+))))

(defun context-capability (context handle)
  "The capability HANDLE names in CONTEXT's table: an ACCESS-DENIED error if it names none (closed,
or a slot since reused)."
  (multiple-value-bind (entry index generation) (handle-slot context handle)
    (declare (ignore index))
    (unless (and entry (car entry) (= (cdr entry) generation))
      (error 'access-denied :desired 0 :reason (format nil "no handle ~D" handle)))
    (car entry)))

(defun close-handle (context handle)
  "Removes HANDLE from CONTEXT's table (the capability itself stays valid elsewhere)."
  (context-capability context handle)
  (multiple-value-bind (entry) (handle-slot context handle)
    (setf (car entry) nil))
  nil)

(defun attenuate-handle (context handle rights &rest options)
  "A new handle in CONTEXT for a capability derived from HANDLE's, with RIGHTS."
  (context-add-capability context (apply #'attenuate-capability (context-capability context handle) rights options)))

(defun transfer-handle (from handle to &optional rights)
  "A handle in context TO for HANDLE's capability in context FROM (attenuated to RIGHTS when
given), if that capability is transferable."
  (let ((capability (context-capability from handle)))
    (unless (capability-transferable capability)
      (error 'access-denied :object (capability/target capability) :desired 0 :reason "not transferable"))
    (context-add-capability to (if rights (attenuate-capability capability rights) capability))))

;;; Changing a descriptor, through a capability for the object

(defun set-dacl (capability sd dacl)
  "Replaces SD's DACL; CAPABILITY must hold WRITE-DAC."
  (capability-object capability +write-dac+)
  (setf (security-descriptor/dacl sd) (if (eq dacl :null) :null (as-acl dacl :dacl)))
  sd)

(defun set-owner (capability sd context owner)
  "Makes OWNER (a SID or its string) SD's owner; CAPABILITY must hold WRITE-OWNER, and OWNER must be
CONTEXT's user or one of its groups unless CONTEXT has the :TAKE-OWNERSHIP privilege."
  (let ((owner (if (stringp owner) (parse-sid owner) owner)))
    (capability-object capability +write-owner+)
    (unless (or (context-has-sid? context owner) (member :take-ownership (security-context/privileges context)))
      (error 'access-denied :desired +write-owner+ :reason (format nil "~A is not the caller" (sid-string owner))))
    (setf (security-descriptor/owner sd) owner)
    sd))

;;; NT's self-relative binary form

(defun sid-length (sid)
  "Return the byte count for SID's binary header and subauthorities."
  (+ 8 (* 4 (length (sid/subauthorities sid)))))

(defun put-sid (v i sid)
  "Write a revision-1 SID at byte I of V, with the authority big-endian and subauthorities
little-endian."
  (setf (aref v i) 1 (aref v (+ i 1)) (length (sid/subauthorities sid)))
  (dotimes (k 6) (setf (aref v (+ i 2 k)) (ldb (byte 8 (* 8 (- 5 k))) (sid/authority sid))))
  (let ((subauthorities (sid/subauthorities sid)))
    (dotimes (k (length subauthorities))
      (put-u32 v (+ i 8 (* 4 k)) (aref subauthorities k)))))

(defun get-sid (v i)
  "Decode a binary SID at byte I of V, rejecting revisions other than 1."
  (unless (= (aref v i) 1) (error "Bad SID revision ~D at ~D" (aref v i) i))
  (build-sid (let ((authority 0))
               (dotimes (k 6 authority) (incf authority (ash (aref v (+ i 2 k)) (* 8 (- 5 k))))))
             (let ((subauthorities (make-array (aref v (+ i 1)))))
               (dotimes (k (length subauthorities) subauthorities)
                 (setf (svref subauthorities k) (little-endian-u32 v (+ i 8 (* 4 k))))))))

(defun acl-length (acl)
  "Compute the encoded byte size of ACL including its header, ACEs and SIDs."
  (fold-left (lambda (length ace) (+ length 8 (sid-length (ace/sid ace)))) 8 (acl/aces acl)))

(defun put-acl (v i acl)
  "Write ACL at byte I of V as a revision-2 NT ACL followed by its encoded entries."
  (setf (aref v i) 2 (aref v (+ i 1)) 0)
  (put-u16 v (+ i 2) (acl-length acl))
  (put-u16 v (+ i 4) (length (acl/aces acl)))
  (put-u16 v (+ i 6) 0)
  (let ((j (+ i 8)))
    (dolist (ace (acl/aces acl))
      (let ((size (+ 8 (sid-length (ace/sid ace)))))
        (setf (aref v j) (ecase (ace/type ace) (:allow 0) (:deny 1) (:audit 2))
              (aref v (+ j 1)) (fold-left (lambda (bits f) (+ bits (cdr (assoc f *ace-flags*))))
                                          0 (ace/flags ace)))
        (put-u16 v (+ j 2) size)
        (put-u32 v (+ j 4) (ace/mask ace))
        (put-sid v (+ j 8) (ace/sid ace))
        (incf j size)))))

(defun get-acl (v i kind)
  "Decode a revision-2 or revision-4 ACL at byte I of V and construct an ACL of KIND with MAKE-ACL."
  (let ((count (u16 v (+ i 4))) (j (+ i 8)) (aces '()))
    (unless (member (aref v i) '(2 4)) (error "Bad ACL revision ~D at ~D" (aref v i) i))
    (dotimes (n count)
      (let ((type (case (aref v j) (0 :allow) (1 :deny) (2 :audit)
                    (t (error "Unsupported ACE type ~D at ~D" (aref v j) j))))
            (flags (mapcan (lambda (entry) (when (logtest (cdr entry) (aref v (+ j 1))) (list (car entry))))
                           *ace-flags*)))
        (push (build-ace type (little-endian-u32 v (+ j 4)) (get-sid v (+ j 8)) flags) aces)
        (incf j (u16 v (+ j 2)))))
    (make-acl (nreverse aces) :kind kind)))

(defun security-descriptor-bytes (sd)
  "SD in NT's self-relative binary form (owner, group, SACL, DACL after the header, as Windows
writes them)."
  (let* ((owner (security-descriptor/owner sd)) (group (security-descriptor/group sd))
         (dacl (security-descriptor/dacl sd)) (sacl (security-descriptor/sacl sd))
         (o 20)
         (g (+ o (if owner (sid-length owner) 0)))
         (s (+ g (if group (sid-length group) 0)))
         (d (+ s (if sacl (acl-length sacl) 0)))
         (end (+ d (if (acl? dacl) (acl-length dacl) 0)))
         (v (make-array end :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref v 0) 1)
    (put-u16 v 2 (logior #x8000 (if dacl 4 0) (if sacl #x10 0)))
    (when owner (put-u32 v 4 o) (put-sid v o owner))
    (when group (put-u32 v 8 g) (put-sid v g group))
    (when sacl (put-u32 v 12 s) (put-acl v s sacl))
    (when (acl? dacl) (put-u32 v 16 d) (put-acl v d dacl))
    v))

(defun parse-security-descriptor (octets &key (start 0))
  "The security descriptor in NT's self-relative binary form at START of OCTETS."
  (let ((v octets) (i start))
    (unless (= (aref v i) 1) (error "Bad security descriptor revision ~D" (aref v i)))
    (let ((control (u16 v (+ i 2))))
      (unless (logtest control #x8000) (error "Not a self-relative security descriptor"))
      (flet ((at (field) (let ((offset (little-endian-u32 v (+ i field)))) (and (plusp offset) (+ i offset)))))
        (let ((o (at 4)) (g (at 8)) (s (at 12)) (d (at 16)))
          (make-security-descriptor
           (and o (get-sid v o)) (and g (get-sid v g))
           (cond ((not (logtest control 4)) :null)
                 (d (get-acl v d :dacl))
                 (t :null))
           (and (logtest control #x10) s (get-acl v s :sacl))))))))

(import '(access-mask map-generic-rights generic-mapping make-generic-mapping *file-generic-mapping*
          sid make-sid sid= sid-string parse-sid *everyone-sid* *local-system-sid* *administrators-sid* *users-sid*
          *authenticated-users-sid* *creator-owner-sid*
          ace make-ace acl make-acl security-descriptor create-security-descriptor device-security-descriptor
          security-descriptor/owner security-descriptor/group security-descriptor/dacl security-descriptor/sacl
          security-context make-security-context access-check *audit-hook* access-denied
          capability capability-object capability-rights capability-valid? open-object attenuate-capability
          revoke-capability context-add-capability context-capability close-handle attenuate-handle
          transfer-handle set-dacl set-owner security-descriptor-bytes parse-security-descriptor)
        "COMMON-LISP-USER")
