;;; -*- mode: lisp; -*-
;;;; Foreign PE libraries (D153): a Windows x64 DLL called from Lisp as CFFI calls an ELF library's functions.
;;;; The DLL runs in ring 3 in a Win32 process of its own that has no program: its start table runs the
;;;; DllMains (and TLS callbacks) of the DLL and the DLLs it needs, then DjosLibraryServe, which makes Lisp's calls
;;;; one at a time.  Lisp and the server meet in a W-SERVER, a mailbox: the caller puts a request in it and wakes
;;;; the server's thread, the server's Lisp thread calls the function with %W-CALL-BACK (Microsoft's convention:
;;;; RCX RDX R8 R9, XMM0-3 by position, the rest on the stack above the shadow space) and puts the result back.
;;;; Every system call the DLL makes is the Win32 personality's, so it may use the heap, files, threads, sockets
;;;; and the rest as a program would; nothing in its address space names a Lisp object or a kernel address.  A
;;;; Lisp thread that calls holds a CFFI slot, and each slot has a server thread of its own, so calls from several
;;;; Lisp threads run at once.  Callbacks go the other way (CFFI's DEFCALLBACK): a stub in the process enters
;;;; DjosLispCallback, whose server hands the call back through the same mailbox to the Lisp thread waiting for the
;;;; DLL, which runs the Lisp function and may call the DLL again meanwhile.  This is the last Win32 module: its
;;;; end makes *W-FUNCTIONS*.

(in-package "DJOS-SYSTEM")

(defstruct (w-server (:conc-name w-server/) (:predicate w-server?) (:constructor make-w-server ()) (:copier nil))
  "A ring-3 thread of a foreign library's process that makes Lisp's calls, one at a time, and its mailbox, which
carries calls both ways: Lisp's REQUEST and its RESULT, and a Lisp CALLBACK the DLL makes meanwhile and its
CALLBACK-RESULT.  STATE is :STARTING until the thread runs, then :IDLE, or :CLOSING."
  (state :starting)
  (thread nil)                          ; its W-THREAD, once it runs
  (request nil)                         ; (address arguments): arguments are (type . bits) or (:string . text)
  (result nil)                          ; (:values rax xmm0), or (:error condition)
  (callback nil)                        ; (FOREIGN-CALLBACK arguments), the arguments Lisp values
  (callback-result nil))                ; (bits), or (:failed) when Lisp left the callback another way

(defstruct (w-library (:conc-name w-library/) (:predicate w-library?) (:constructor make-w-library ()) (:copier nil))
  "What a foreign library's Win32 process serves: its W-SERVERs, the first the process's own thread's, and the
stubs of the Lisp callbacks it was given, by callback index."
  (servers (make-array 4 :adjustable t :fill-pointer 0) :read-only t)
  (callbacks (make-hash-table) :read-only t))

(defconstant +w-library-call-seconds+ 30 "How long a foreign library's call may take before its process is ended.")

;;; ---- in the library's process

(defun w-library-perform (request)
  "On a server's Lisp thread: make the call REQUEST, (address arguments), and return its RAX and XMM0's low 64
bits.  A string argument is copied, as UTF-8 and a NUL, into the process's heap for the call's time."
  (destructuring-bind (address arguments) request
    (let ((strings '()))
      (unwind-protect
           (let* ((words (mapcar (lambda (argument)
                                   (destructuring-bind (type . value) argument
                                     (cond ((not (eq type :string)) value)
                                           ((null value) 0)
                                           (t (let* ((octets (utf-8-octets value))
                                                     (at (w-allocate (1+ (length octets)))))
                                                (when (= at 0) (error "No room in the library's heap for a string."))
                                                (push at strings)
                                                (w-put-cstring at octets)
                                                at)))))
                                 arguments))
                  ;; Microsoft's convention: the first four by position, a floating-point one in its XMM register
                  ;; and, for a variadic callee, in its integer register too
                  (xmm (let next ((rest arguments) (k 0) (out '()))
                         (if (or (endp rest) (= k 4))
                             out
                             (next (rest rest) (1+ k)
                                   (if (member (car (first rest)) '(:float :double)) (cons (cons k (cdr (first rest))) out) out)))))
                  (more (nthcdr 4 words)))
             (destructuring-bind (&optional (a 0) (b 0) (c 0) (d 0) &rest ignore) words
               (declare (ignore ignore))
               (if (endp more)
                   (%w-call-back address a b c d nil nil xmm)
                   ;; CALLBACK-ENTRY takes #x28 for the shadow space: the fifth argument is at its end
                   (let ((rsp (- (first (first *w-invokes*)) (* 16 (1+ (ceiling (length more) 2))))))
                     (let next ((rest more) (at (- rsp 8)))
                       (unless (endp rest)
                         (w-put-u64 at (ldb (byte 64 0) (first rest)))
                         (next (rest rest) (+ at 8))))
                     (%w-call-back address a b c d nil rsp xmm)))))
        (mapc #'w-free strings)))))

(defun w-library-serve-request (server)
  "On SERVER's Lisp thread: make the call its mailbox holds and put the result there."
  (let ((request (shiftf (w-server/request server) nil)))
    (setf (w-server/result server)
          (handler-case (multiple-value-call #'list :values (w-library-perform request))
            (error (c) (list :error c))))))

(define-win32 w-library-serve ("kernel32.dll" :callback "DjosLibraryServe") (index)
  "A foreign library's server thread: make the calls Lisp asks of the W-SERVER at INDEX of the process's library
until it is told to close; the result, 0, is the thread's exit code (the first server's is the process's)."
  (let ((server (aref (w-library/servers (win32/library *w*)) index)))
    (setf (w-server/thread server) *w-thread* (w-server/state server) :idle)
    (let next ()
      (if (and (eq (w-wait-until (lambda () (or (w-server/request server) (eq (w-server/state server) :closing))) nil server) :done)
               (not (eq (w-server/state server) :closing)))
          (progn (w-library-serve-request server) (next))
          0))))

(defun w-callback-values (callback words xmm)
  "The Lisp arguments of CALLBACK from the call's integer argument WORDS and XMM0-3's bits XMM: Microsoft's
convention, a floating-point one among the first four in its XMM register."
  (let next ((types (foreign-callback/arguments callback)) (k 0) (out '()))
    (if (endp types)
        (reverse out)
        (let* ((type (first types))
               (bits (if (and (< k 4) (member type '(:float :double))) (nth k xmm) (nth k words))))
          (next (rest types) (1+ k)
                (cons (if (eq type :string)
                          (unless (zerop bits) (octets-to-string (w-cbytes bits)))
                          (foreign-value type bits))
                      out))))))

(defun w-callback-result (callback bits)
  "The result word of CALLBACK whose value's BITS Lisp gave, XMM0 set too for a floating-point one."
  (when (member (foreign-callback/result callback) '(:float :double)) (setq *w-return-xmm0* bits))
  bits)

(define-win32 w-lisp-callback ("kernel32.dll" :callback "DjosLispCallback") ()
  "A Lisp callback's stub was called: *W-ARGS* is its index, XMM0-3 and the integer arguments.  On a server's
thread the Lisp thread that waits for the DLL runs it, and the server makes any call that thread makes meanwhile;
on another thread of the DLL's it runs here, and an error in it is reported and gives 0."
  (destructuring-bind (index x0 x1 x2 x3 &rest words) *w-args*
    (let* ((callback (aref *foreign-callbacks* index))
           (arguments (w-callback-values callback words (list x0 x1 x2 x3)))
           (server (find *w-thread* (w-library/servers (win32/library *w*)) :key #'w-server/thread)))
      (if (null server)
          (w-callback-result
           callback
           (handler-case (foreign-callback-bits callback (apply (foreign-callback/function callback) arguments))
             (error (c)
               (ignore-errors (format (process/error-output *w-process*) "~&DJOS: callback ~S failed: ~A~%"
                                      (foreign-callback/name callback) c))
               0)))
          (progn
            (setf (w-server/callback-result server) nil
                  (w-server/callback server) (list callback arguments))
            (let next ()
              (if (and (eq (w-wait-until (lambda () (or (w-server/callback-result server) (w-server/request server)
                                                        (eq (w-server/state server) :closing)))
                                         nil server)
                           :done)
                       (not (eq (w-server/state server) :closing)))
                  (cond ((w-server/callback-result server)
                         (let ((answer (shiftf (w-server/callback-result server) nil)))
                           (if (eq (first answer) :failed) 0 (w-callback-result callback (first answer)))))
                        (t (w-library-serve-request server) (next)))
                  0)))))))

;;; ---- on Lisp's side

(defun windows-library-file? (path)
  "Whether the file at the DJOS path PATH is a PE image: it begins with MZ."
  (let ((bytes (w-file-octets (normalize-path path "/"))))
    (and bytes (>= (length bytes) 2) (= (aref bytes 0) 77) (= (aref bytes 1) 90))))

(defun w-library-await (process server deadline)
  "Wait until SERVER of the library's PROCESS is idle (T), the process has ended (NIL), or the internal real
time DEADLINE has passed (:TIMEOUT)."
  (let wait ()
    (cond ((eq (w-server/state server) :idle) t)
          ((process-done? process) nil)
          ((> (get-internal-real-time) deadline) :timeout)
          (t (thread-yield) (wait)))))

(defun w-library-run-callback (cage process server)
  "On the Lisp thread that waits for SERVER: run the callback the DLL made, whose result goes back to the DLL.
Leaving it another way (an error unwinding, a throw) leaves the DLL's frames in a state nobody knows: the library's
process ends, and the cage needs recycling."
  (destructuring-bind (callback arguments) (shiftf (w-server/callback server) nil)
    (let ((answer nil))
      (unwind-protect
           (setq answer (list (foreign-callback-bits callback (apply (foreign-callback/function callback) arguments))))
        (unless answer
          (setf (cffi-cage/failed cage) t)
          (process-kill process))
        (setf (w-server/callback-result server) (or answer (list :failed)))
        (w-notify server)))))

(defun w-library-await-result (cage process server)
  "Wait for the result of the call SERVER makes, running the callbacks it hands back meanwhile: the result,
NIL when the process ended, or :TIMEOUT when the DLL ran for longer than the call time without calling back."
  (let wait ((deadline (w-library-deadline)))
    (cond ((w-server/result server) (shiftf (w-server/result server) nil))
          ((w-server/callback server)
           (w-library-run-callback cage process server)
           (wait (w-library-deadline)))
          ((process-done? process) nil)
          ((> (get-internal-real-time) deadline) :timeout)
          (t (thread-yield) (wait deadline)))))

(defun windows-callback-address (cage callback)
  "The address of the stub in the library CAGE's process that calls CALLBACK, a FOREIGN-CALLBACK: written the
first time: mov r10, rcx; mov rax, index << 32 | DjosLispCallback's; jmp CALLBACK-ENTRY."
  (let* ((process (cffi-cage/windows-process cage)) (w (process/win32 process))
         (stubs (w-library/callbacks (win32/library w)))
         (index (foreign-callback/index callback)))
    (or (gethash index stubs)
        (call-with-mutex (cffi-cage/lock cage)
          (lambda ()
            (or (gethash index stubs)
                (let ((k (hash-table-count stubs)))
                  (when (>= k +w-callback-limit+) (error "Too many callbacks for ~A" (cffi-cage/library-name cage)))
                  (let* ((address (+ +w-system-base+ +w-callback-stubs+ (* 32 k)))
                         (rax (logior (ash index 32) (position 'w-lisp-callback *w-functions* :key #'fourth)))
                         (rel (ldb (byte 32 0) (- (+ +w-system-base+ (cdr (assoc :callback-entry +w-ring3-entries+)))
                                                  (+ address 18))))
                         (code (make-array 32 :element-type '(unsigned-byte 8) :initial-element #xCC)))
                    (replace code '(#x4C #x8B #xD1 #x48 #xB8))           ; mov r10, rcx; mov rax, imm64
                    (put-u64 code 5 rax)
                    (setf (aref code 13) #xE9)                             ; jmp rel32
                    (put-u32 code 14 rel)
                    (let ((*w* w) (*w-process* process) (*demand-process* process))
                      (w-write-code process address code))
                    (setf (gethash index stubs) address)))))))))

(defun w-library-deadline ()
  "The internal real time by which a library's call or start must be done."
  (+ (get-internal-real-time) (* +w-library-call-seconds+ internal-time-units-per-second)))

(defun w-library-fault (process rip)
  "The fault (vector rip address code) for SIGNAL-CAGE-FAULT of a library's PROCESS that ended in a call at RIP:
an access violation is a page fault's 14, an illegal instruction 6, a privileged one 13, anything else -3."
  (let ((code (or (process/exit-code process) 0)))
    (list (case code (#xC0000005 14) (#xC000001D 6) (#xC0000096 13) (t -3)) rip 0 code)))

(defun start-windows-library (path)
  "Start a Win32 process that loads the DLL at the DJOS path PATH (C: is /) and the DLLs it needs, runs their
DllMains and serves calls; return its CFFI-CAGE, whose entry table has the DLL's exports."
  (let* ((windows-path (w-windows-path (normalize-path path "/")))
         (w (make-win32 "/" "/" (list windows-path) *w-default-environment*))
         (library (make-w-library))
         (process nil) (ready nil))
    (setf (win32/library w) library
          ;; the cage's transfer window and stacks: no image goes there
          (win32/claims w) (list (cons +cage-stubs+ #x100000000)))
    (vector-push-extend (make-w-server) (w-library/servers library))
    (unwind-protect
         (progn
           (setq process (w-start w windows-path nil *standard-output* *error-output*
                                  (lambda (process) (setf (process/terminal process) nil))))
           (unless (eq (w-library-await process (aref (w-library/servers library) 0) (w-library-deadline)) t)
             (error "Cannot load ~A: its DllMain ~:[did not return~;ended the process with ~:*~X~]."
                    path (process/exit-code process)))
           (let* ((module (or (find windows-path (win32/modules w) :key #'w-module/path :test #'string-equal)
                              (error "~A is not among the modules loaded." windows-path)))
                  (cage (make-cffi-cage :pml4-root (process/space process) :library-name path :windows-process process)))
             (maphash (lambda (name target)
                        (declare (ignore target))
                        (let ((address (let ((*w* w)) (w-export module name))))
                          (when address (setf (gethash name (cffi-cage/entry-table cage)) address))))
                      (w-module/exports module))
             (setq ready cage)))
      (when (and process (not ready)) (stop-windows-library process)))))

(defun stop-windows-library (process)
  "Have every server of the library's PROCESS close, the first ending the process (its DllMains hear of it),
then release it; a process that does not end within the call time is ended."
  (let* ((w (process/win32 process)) (library (win32/library w)))
    (unless (process-done? process)
      (let ((servers (coerce (w-library/servers library) 'list)))
        (dolist (server servers)
          (setf (w-server/state server) :closing)
          (w-notify server)))
      (let ((deadline (w-library-deadline)))
        (let wait ()
          (cond ((process-done? process))
                ((> (get-internal-real-time) deadline) (process-kill process) (wait))
                (t (thread-yield) (wait))))))
    (process-wait process)))

(defun w-library-server (cage index)
  "With CAGE locked: the W-SERVER of the slot INDEX, the first the process's own thread's, another a new thread's."
  (let* ((process (cffi-cage/windows-process cage)) (w (process/win32 process))
         (servers (w-library/servers (win32/library w))))
    (if (< index (length servers))
        (aref servers index)
        (let ((server (make-w-server)))
          (unless (= (vector-push-extend server servers) index) (error "The library's servers are out of step."))
          (let ((*w* w) (*w-process* process) (*w-thread* nil) (*demand-process* process))
            (unless (call-with-w-lock w (lambda () (w-new-thread (w-function-address "DjosLibraryServe") index)))
              (error "No room for another thread of ~A." (cffi-cage/library-name cage))))
          (unless (eq (w-library-await process server (w-library-deadline)) t)
            (setf (cffi-cage/failed cage) t)
            (error "A new thread of ~A did not start." (cffi-cage/library-name cage)))
          server))))

(defun windows-library-invoke (cage name args result)
  "Call the export NAME of the library CAGE with ARGS, type and value pairs as CFFI gives them, on the calling
slot's server, and return its value as the type RESULT."
  (unless (eq result :void) (foreign-type-size result))
  (let* ((address (or (gethash name (cffi-cage/entry-table cage)) (error "No foreign function ~A" name)))
         (process (cffi-cage/windows-process cage))
         (server (cffi-thread-slot/rpc *foreign-slot*))
         (arguments (let next ((rest args) (out '()))
                      (if (endp rest)
                          (reverse out)
                          (destructuring-bind (type value &rest more) rest
                            (next more (cons (if (eq type :string) (cons :string value) (cons type (foreign-bits type value)))
                                             out)))))))
    (unless (eq (w-server/state server) :idle) (error "The library's thread is not ready for a call."))
    (setf (w-server/result server) nil
          (w-server/request server) (list address arguments))
    (w-notify server)
    (let ((how (w-library-await-result cage process server)))
      (cond ((consp how)
             (let ((answer how))
               (when (eq (first answer) :error) (error (second answer)))
               (destructuring-bind (word xmm) (rest answer)
                 (foreign-value result (if (member result '(:float :double)) xmm word)))))
            (t (setf (cffi-cage/failed cage) t)
               (when (eq how :timeout) (process-kill process))
               (signal-cage-fault cage (if (eq how :timeout) (list -2 address 0 0) (w-library-fault process address))))))))

(setq *w-functions* (coerce (append +w-functions+ +w-gui-functions+ (reverse *w-more-functions*)) 'vector))
