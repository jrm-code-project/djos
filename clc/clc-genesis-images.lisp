;;; -*- mode: lisp; -*-
;;; Images saved to and booted from disks (split from clc-genesis.lisp), with M8's exit: save, reboot, restore elsewhere,
;;; run the corpora.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

(test genesis-disk-image
  "D67, D68: a session on listener disk A saves itself as /data/djos.core on the data disk.  Listener
disk B, whose kernel differs, finds the image there (the UEFI stage searches every volume), starts the
kernel the image carries (A's) and hands it the image, which genesis boots instead of the initrd: what
the session defined is there, the compiler works and the listener mounts /data/ again.  Saved again
there, the image still carries A's kernel, so A boots it without a hand-over; so does an image-only
disk (BUILD-IMAGE-DISK!: that kernel and that image, nothing else; M8).  A \\djos.core that is
not an image is reported and the initrd boots as usual."
  (let* ((directory (merge-pathnames "djos-genesis-image-disk/" (uiop:temporary-directory)))
         (disk-a (build-genesis-disk! directory :name "djos-genesis-image-a"))
         ;; another kernel: thread 0's stack 12 MiB instead of 8
         (disk-b (build-genesis-disk! directory :name "djos-genesis-image-b"
                                                :kernel-options (list :stack-bytes (* 12 1024 1024))))
         (data (merge-pathnames (format nil "djos-data-~D.img" (random 1000000 (make-random-state t))) directory))
         (drive (list "-drive" (format nil "file=~A,if=none,format=raw,id=data" (namestring data))
                      "-device" "virtio-blk-pci,drive=data,disable-legacy=on"))
         (handover "DJOS: starting the image's own kernel"))
    (djos-disk-image:write-data-disk data :size-mib 256 :cluster-bytes 2048)
    (unwind-protect
         ;; each boot on ports of its own: Windows may still hold the last one's for a while
         (flet ((session (disk port lines)
                  "Run LINES on DISK with the shared image-bearing data drive attached."
                  (listener-session disk lines :port (djos-kernel::qemu-port port) :timeout 900 :qemu-arguments drive))
                (has (output s)
                  "Require marker S in this boot's transcript, reporting the tail on failure."
                  (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000)))))
                (lacks (output s)
                  "Reject marker S when this boot should not take the indicated path."
                  (is (not (search s output)) "unexpected ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
           (flet ((bytes (pathname)
                    "Read PATHNAME as octets to distinguish the two kernel disks."
                    (with-open-file (in pathname :element-type '(unsigned-byte 8))
                      (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b))))
             (is (not (equalp (bytes disk-a) (bytes disk-b))) "the two disks' kernels are the same"))
           ;; 1. disk A: the session that saves itself
           (let ((output (session disk-a 45940 '("(defvar *saved-at* (list :saved (+ 40 2)))"
                                                 "(defun image-greeting (name) (format nil \"hello ~A from ~S\" name *saved-at*))"
                                                 "(defparameter *table* (let ((h (make-hash-table :test 'equal))) (setf (gethash \"key\" h) 'value) h))"
                                                 "(save-lisp-and-die \"/data/djos.core\")"))))
             (has output "DJOS: genesis: initrd of")
             (has output "DJOS: saved image /data/djos.core, "))
           ;; 2. disk B: its kernel starts the image's (A's), which boots the image; saved again there
           (let ((output (session disk-b 45944 '("(boot-timings)"
                                                 "(image-greeting \"you\")"
                                                 "(gethash \"key\" *table*)"
                                                 "(funcall (compile nil '(lambda (x) (* x 2))) 21)"
                                                 "(mapcar #'pathname-name (directory \"/data/*.*\"))"
                                                 "(defvar *second-boot* :yes)"
                                                 "(save-lisp-and-die \"/data/djos.core\")"))))
             (has output handover)
             (has output "DJOS: image staged, ")
             (has output "DJOS: genesis: image of ")
             (has output "DJOS: image started")
             (is (< 0 (or (first-prompt-seconds output) 0) 600) "an image's boot reports its own time")
             (has output "INSTALL-HEAP ")
             (has output "LISTENER-READY ")
             (lacks output "RESTORE-STACK ")
             (lacks output "DJOS: genesis: initrd of")
             (has output "\"hello you from (:SAVED 42)\"")
             (has output (format nil "VALUE~%T"))
             (has output (format nil "21)~%42"))
             (has output "at /data/")
             (has output "\"djos\")")                 ; OVMF may have written NvVars there too
             (has output "DJOS: saved image /data/djos.core, "))
           ;; 2b. an image-only disk (M8): that image and the kernel it carries, no initrd, no data disk
           (let* ((core (djos-disk-image:read-disk-file
                         (with-open-file (in data :element-type '(unsigned-byte 8))
                           (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b))
                         "djos.core"))
                  (only (build-image-disk! core directory :name "djos-genesis-image-only"))
                  (output (listener-session only '("(list (image-greeting \"only\") *second-boot* (gethash \"key\" *table*))"
                                                   "(funcall (compile nil '(lambda (x) (* x 3))) 14)"
                                                   "(list :restored-zlib (djos-zlib:version) (cffi:close-foreign-library 'djos-zlib:libz))"
                                                   "(quit)")
                                            :port (djos-kernel::qemu-port 45956) :timeout 900)))
             (is (equalp (image-kernel core) (djos-disk-image:read-disk-file
                                              (with-open-file (in disk-a :element-type '(unsigned-byte 8))
                                                (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b))
                                              "EFI/BOOT/BOOTX64.EFI"))
                 "the image saved under the started kernel carries disk A's kernel")
             (is (equalp core (executable-image-core (djos-disk-image:read-disk-file
                                                      (read-octets-file only) "EFI/BOOT/BOOTX64.EFI")))
                 "the disk's only file carries the image")
             (has output "DJOS: the image is a section of this kernel's own file")
             (has output "DJOS: image staged, ")
             (lacks output "DJOS: warm bundle staged")
             (lacks output handover)
             (has output "DJOS: genesis: image of ")
             (lacks output "DJOS: genesis: initrd of")
             (has output "(\"hello only from (:SAVED 42)\" :YES VALUE)")
             (has output (format nil "14)~%42"))
             (has output "(:RESTORED-ZLIB \"1.3.1\" T)")
             (has output "DJOS: listener done"))
           ;; 3. disk A: the image saved under the started kernel carries A's kernel, so A boots it
           ;; itself
           (let ((output (session disk-a 45948 '("(list (image-greeting \"A\") *second-boot*)"
                                                 "(with-open-file (s \"/data/djos.core\" :direction :output :if-exists :supersede) (write-string \"not an image\" s))"
                                                 "(quit)"))))
             (has output "DJOS: image staged, ")
             (lacks output handover)
             (has output "DJOS: genesis: image of ")
             (lacks output "DJOS: genesis: initrd of")
             (has output "(\"hello A from (:SAVED 42)\" :YES)")
             (has output "DJOS: listener done"))
           ;; 4. a \djos.core that is not an image: B's own initrd boots
           (let ((output (session disk-b 45952 '("(+ 1 2)" "(quit)"))))
             (has output "DJOS: image staged, 12 bytes")
             (lacks output handover)
             (has output "DJOS: genesis: not booting the image staged from a volume: it is not an image")
             (has output "DJOS: genesis: initrd of")
             (has output (format nil "(+ 1 2)~%3"))
             (has output "DJOS: listener done")))
      (ignore-errors (delete-file data)))))

(test image-disk-on-target
  "D99, D100: a listener session writes a boot disk of itself onto a blank disk (SAVE-IMAGE-DISK:
FORMAT-BOOT-DISK's GPT and FAT32 ESP, then one file, BOOTX64.EFI, the executable image: the kernel's
PE file with the image as a section).  The host finds a valid GPT and that one file, the listener
disk's kernel with the image the host would have appended (EXECUTABLE-IMAGE).  Booted alone, the
kernel finds the image in itself: no initrd, the session's definitions back, the compiler working.
That boot saves an executable image over its own file, and the next boot starts from it."
  (let* ((directory (merge-pathnames "djos-image-disk-target/" (uiop:temporary-directory)))
         (listener-disk (build-genesis-disk! directory :name "djos-genesis-image-target"))
         (blank (merge-pathnames (format nil "djos-blank-~D.img" (random 1000000 (make-random-state t))) directory))
         ;; room for the executable image twice: the last boot saves a new one over its own file
         (sectors (* 192 2048))
         (in-itself "DJOS: the image is a section of this kernel's own file"))
    (with-open-file (out blank :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      ;; SECTORS sectors of zeros, but for old bytes where the FATs will be
      (file-position out (+ (* 512 2048) (* 512 40)))
      (write-sequence (make-array 4096 :element-type '(unsigned-byte 8) :initial-element #xA5) out)
      (file-position out (1- (* 512 sectors)))
      (write-byte 0 out))
    (flet ((has (output s)
             "Require S in the image-disk transcript and show recent output on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000)))))
           (lacks (output s)
             "Reject S in the transcript to check that the wrong boot path was not taken."
             (is (not (search s output)) "unexpected ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000)))))
           (boot (port lines)
             "Boot the guest-written disk alone and run LINES through the listener."
             (listener-session blank lines :port (djos-kernel::qemu-port port) :timeout 900)))
      (unwind-protect
           (let ((kernel (djos-disk-image:read-disk-file (read-octets-file listener-disk) "EFI/BOOT/BOOTX64.EFI")))
             ;; 1. the listener disk writes the boot disk onto the blank one
             (let ((output (listener-session listener-disk
                                             (list "(defvar *made-on* (list :target (* 6 7)))"
                                                   "(defun disk-greeting (name) (format nil \"~A from ~S\" name *made-on*))"
                                                   (format nil "(save-image-disk (find ~D (djos-system::block-devices) :key #'djos-system::block-device/sectors))" sectors))
                                             :port (djos-kernel::qemu-port 45958) :timeout 900
                                             :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=blank" (namestring blank))
                                                                   "-device" "virtio-blk-pci,drive=blank,disable-legacy=on"))))
               (has output "DJOS: genesis: initrd of")
               (has output "at /image-disk/")
               (has output "DJOS: saved image /image-disk/EFI/BOOT/BOOTX64.EFI, "))
             (let* ((disk (read-octets-file blank))
                    (executable (djos-disk-image:read-disk-file disk "EFI/BOOT/BOOTX64.EFI"))
                    (core (and executable (executable-image-core executable))))
               (is (= (length disk) (* 512 sectors)))
               (is-true (djos-disk-image:gpt-valid? disk) "the target's GPT")
               (is (null (djos-disk-image:read-disk-file disk "djos.core")))
               (is-true core "BOOTX64.EFI carries an image")
               (when core
                 (is (equalp kernel (image-kernel core)) "the image's kernel is the listener disk's")
                 (is (equalp executable (executable-image kernel core)) "the target's executable is the host's")))
             ;; 2. the disk alone: the kernel boots the image in itself, which saves itself again there
             (let ((output (boot 45960 '("(disk-greeting \"hello\")"
                                         "(funcall (compile nil '(lambda (x) (+ x 1))) 41)"
                                         "(defvar *second* :again)"
                                         "(save-lisp-and-die \"/djos/EFI/BOOT/BOOTX64.EFI\" :executable t)"))))
               (has output in-itself)
               (has output "DJOS: image staged, ")
               (lacks output "DJOS: warm bundle staged")
               (lacks output "DJOS: starting the image's own kernel")
               (has output "DJOS: genesis: image of ")
               (lacks output "DJOS: genesis: initrd of")
               (has output "\"hello from (:TARGET 42)\"")
               (has output (format nil "41)~%42"))
               (has output "DJOS: saved image /djos/EFI/BOOT/BOOTX64.EFI, "))
             (let* ((executable (djos-disk-image:read-disk-file (read-octets-file blank) "EFI/BOOT/BOOTX64.EFI"))
                    (core (and executable (executable-image-core executable))))
               (is-true core)
               (when core (is (equalp executable (executable-image kernel core)) "saved again under the same kernel")))
             ;; 3. the executable that boot saved
             (let ((output (boot 45962 '("(list (disk-greeting \"third\") *second*)" "(quit)"))))
               (has output in-itself)
               (lacks output "DJOS: genesis: initrd of")
               (has output "(\"third from (:TARGET 42)\" :AGAIN)")
               (has output "DJOS: listener done")))
        (ignore-errors (delete-file blank))))))

;;; ---- M8's exit: save, reboot, restore elsewhere, run the suite

(defparameter *m8-driver*
  "(defun m8-defining-form-p (form)
  (and (consp form)
       (member (car form) '(defun defvar defparameter defconstant defmacro defstruct defclass defgeneric
                            defmethod deftype define-condition defsetf define-symbol-macro define-modify-macro
                            define-setf-expander define-compiler-macro define-method-combination defpackage))))
(defun m8-run-corpora (names)
  (let ((i 1) (eof (list :eof)))
    (dolist (name names)
      (with-open-file (s (format nil \"/data/m8-~A.lisp\" name) :external-format :utf-8)
        ;; Skip the host package declaration, as READ-TEST-FORMS does.
        (unless (equal (read s) '(in-package \"DJOS-CL-USER\"))
          (error \"Unexpected package declaration in corpus ~A\" name))
        (do ((form (read s nil eof) (read s nil eof))) ((eq form eof))
          (let ((f form) (n i))
            (if (m8-defining-form-p f)
                (djos-system::report-guarded n (lambda () (eval f) (list (let ((d (second f))) (if (consp d) (car d) d)))))
                (djos-system::report-guarded n (lambda () (multiple-value-list (eval f))))))
          (setq i (+ i 1)))))
    (format t \"DJOS: corpora done, ~D forms~%\" (- i 1))  ; REPORT-TEST-VALUES's newline ends the last line
    (- i 1)))
"
  "Loaded by the restored image in M8-EXIT: reads each corpus from the data disk and reports every
form's values as RUN-TARGET's forms do (CLC-TEST n ...), evaluated with EVAL as the listener and the
host's side (HOST-RESULT) evaluate them.")

(defun write-corpora-host-results (names file)
  "Write the ordered HOST-RESULT strings for corpora NAMES as a readable
UTF-8 list in FILE, replacing any previous contents.  Return the form count."
  (let ((results (mapcar #'host-result (apply #'append (mapcar #'read-test-forms names)))))
    (with-open-file (out file :direction :output :if-exists :supersede :external-format :utf-8)
      (with-standard-io-syntax (prin1 results out)))
    (length results)))

(defun corpora-host-results (names)
  "HOST-RESULT of every form of the corpora NAMES, computed in a fresh SBCL: in this one, earlier tests
(CORPORA) have already evaluated them in DJOS-CL-USER, so methods would be added twice and packages
made again."
  (let ((file (merge-pathnames (format nil "djos-host-results-~D.sexp" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (uiop:run-program
            (list (namestring sb-ext:*runtime-pathname*) "--dynamic-space-size" "4096" "--noinform" "--non-interactive"
                  "--eval" "(load (merge-pathnames \"quicklisp/setup.lisp\" (user-homedir-pathname)))"
                  "--eval" (with-standard-io-syntax
                             (format nil "(dolist (d '~S) (pushnew (pathname d) asdf:*central-registry* :test #'equal))"
                                     (mapcar (lambda (d) (namestring (eval d))) asdf:*central-registry*)))
                  "--eval" "(ql:quickload \"djos-clc/test\" :silent t)"
                  "--eval" (with-standard-io-syntax
                             (format nil "(djos-clc-test::write-corpora-host-results '~S ~S)" names (namestring file))))
            :output nil :error-output nil)
           (with-open-file (in file :external-format :utf-8)
             (with-standard-io-syntax (read in))))
      (ignore-errors (delete-file file)))))

(defun utf-8-output (output)
  "OUTPUT, a session's serial output read a byte per character, decoded as UTF-8."
  (sb-ext:octets-to-string (map '(vector (unsigned-byte 8)) (lambda (c) (min 255 (char-code c))) output)
                           :external-format '(:utf-8 :replacement #\?)))

(defun restore-moves (output)
  "The three integers of genesis's \"heap moved by\" line in OUTPUT (conses, vectors, code), or NIL."
  (let ((p (search "DJOS: genesis: heap moved by " output)))
    (when p
      (let ((numbers '()) (i (+ p 29)))
        (dotimes (k 3 (nreverse numbers))
          (multiple-value-bind (n end) (parse-integer output :start i :junk-allowed t)
            (push n numbers)
            (setf i (or (position-if (lambda (c) (or (digit-char-p c) (char= c #\-))) output :start (min (length output) (+ end 1)))
                        (length output)))))))))

(test m8-exit
  "M8's exit (STRATEGY.md 3): save, reboot, restore, run the test suite, the image restored elsewhere.
A listener session on 2 GiB saves an executable image (D100) on the data disk.  That one file, alone
on a disk, boots on 2 GiB, then on 1.5 GiB, where the arena (from ARENA_BASE to the end of its
memory region) is smaller, so generation 3 and with it the installed heap lie elsewhere: genesis
reports the heap's moves, which differ.  ARENA_BASE itself is a constant compiled into every unit
(NIL, T and static space lie just below it).  The second restored system loads a driver from the data
disk and runs every corpus of *CORPORA* with EVAL, as the listener evaluates; each form's printed
values must be SBCL's (HOST-RESULT, in a fresh SBCL: CORPORA-HOST-RESULTS)."
  (let* ((directory (merge-pathnames "djos-m8-exit/" (uiop:temporary-directory)))
         (listener-disk (build-genesis-disk! directory :name "djos-genesis-m8"))
         (image-disk (merge-pathnames "djos-m8-image.img" directory))
         (data (merge-pathnames (format nil "djos-m8-data-~D.img" (random 1000000 (make-random-state t))) directory))
         (drive (list "-drive" (format nil "file=~A,if=none,format=raw,id=data" (namestring data))
                      "-device" "virtio-blk-pci,drive=data,disable-legacy=on"))
         (in-itself "DJOS: the image is a section of this kernel's own file"))
    (djos-disk-image:write-data-disk
     data :size-mib 512 :cluster-bytes 4096      ; the root directory is one cluster, for all the corpora
          :files (cons (cons "m8-driver.lisp" (map '(vector (unsigned-byte 8)) #'char-code *m8-driver*))
                       (mapcar (lambda (name)
                                 (cons (format nil "m8-~A.lisp" name)
                                       (read-octets-file (asdf:system-relative-pathname "djos-clc" (format nil "clc-tests/~A.lisp" name)))))
                               *corpora*)))
    (flet ((has (output s)
             "Require marker S in the saved-image session transcript."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000)))))
           (lacks (output s)
             "Fail if S appears in the transcript, including the last output for diagnosis."
             (is (not (search s output)) "unexpected ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (unwind-protect
           (progn
             ;; 1. save
             (let ((output (listener-session listener-disk '("(defvar *m8-saved* (list :saved-at (* 2 1024)))"
                                                             "(save-lisp-and-die \"/data/djos.efi\" :executable t)")
                                             :port (djos-kernel::qemu-port 45964) :timeout 900 :memory 2048
                                             :qemu-arguments drive)))
               (has output "DJOS: genesis: initrd of")
               (has output "DJOS: saved image /data/djos.efi, "))
             ;; 2. a disk holding only that file
             (let ((executable (djos-disk-image:read-disk-file (read-octets-file data) "djos.efi")))
               (is-true (and executable (executable-image-core executable)) "djos.efi is an executable image")
               (djos-disk-image:write-disk-image image-disk (list (cons "EFI/BOOT/BOOTX64.EFI" executable))
                                                 :size-mib (max 64 (+ 16 (ceiling (* 11/10 (length executable)) (* 1024 1024))))))
             ;; 3. restored on 2 GiB, as saved, and 4. on 1.5 GiB, where it runs the corpora
             (let* ((same (listener-session image-disk '("*m8-saved*" "(quit)")
                                            :port (djos-kernel::qemu-port 45966) :timeout 900 :memory 2048))
                    (forms (apply #'append (mapcar #'read-test-forms *corpora*)))
                    (hosts (corpora-host-results *corpora*))
                    (output (listener-session image-disk
                                              (list "*m8-saved*"
                                                    "(load \"/data/m8-driver.lisp\")"
                                                    (let ((*print-length* nil) (*print-level* nil) (*print-pretty* nil))
                                                      (format nil "(m8-run-corpora '~S)" *corpora*))
                                                    "(quit)")
                                              :port (djos-kernel::qemu-port 45968) :timeout 2400 :memory 1536
                                              :qemu-arguments drive))
                    (decoded (utf-8-output output))
                    (same-moves (restore-moves same))
                    (moves (restore-moves output)))
               (format t "~&M8-EXIT heap and code moves (conses vectors code): ~S on 2 GiB, ~S on 1.5 GiB~%" same-moves moves)
               (dolist (o (list same output))
                 (has o in-itself)
                 (lacks o "DJOS: genesis: initrd of")
                 (has o "(:SAVED-AT 2048)")
                 (has o "DJOS: listener done"))
               (is (and same-moves moves (every #'integerp same-moves) (every #'integerp moves))
                   "no moves reported:~%~A~%~A" same-moves moves)
               (is (and moves (or (/= 0 (first moves)) (/= 0 (second moves)))) "the heap did not move on 1.5 GiB: ~S" moves)
               (is (not (equal (subseq same-moves 0 2) (subseq moves 0 2)))
                   "the heap landed where it did on 2 GiB: ~S ~S" same-moves moves)
               (has output (format nil "DJOS: corpora done, ~D forms" (length forms)))
               (is (= (length forms) (length hosts)) "the fresh SBCL gave ~D results for ~D forms" (length hosts) (length forms))
               (let ((results (target-results decoded)) (differences 0))
                 (let next ((fs forms) (hs hosts) (i 1))
                   (when fs
                     (let ((host (first hs)) (target (gethash i results)))
                       (unless (equal host target)
                         (incf differences)
                         (let ((*package* (find-package "DJOS-CL-USER")))
                           (fail "form ~D: ~S~%  host:   ~A~%  target: ~A" i (first fs) host target))))
                     (next (rest fs) (rest hs) (1+ i))))
                 (is (zerop differences) "~D of ~D forms differ" differences (length forms))
                 (pass "~D corpus forms in the restored image" (length forms)))))
        (ignore-errors (delete-file data))))))
