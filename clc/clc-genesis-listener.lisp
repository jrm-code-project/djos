;;; -*- mode: lisp; -*-
;;; The listener disk: what it loads, its init file, its console and keyboards; and
;;; SB-THREAD and zlib as programs find them.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

(test sb-thread
  "Compile client code against the public package, then exercise it on two CPUs."
  (let* ((source (uiop:read-file-string (asdf:system-relative-pathname "djos-clc" "clc-tests/sb-thread.lisp")))
         (image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))
                                     :extra-files (list (cons "/src/threads.lisp" source))))
         (output (listener-session
                  image '("(sb-thread:main-thread-p)"
                          "(load (compile-file \"/boot-volume/src/threads.lisp\" :output-file \"/tmp/threads.fasl\"))"
                          "(quit)")
                  :qemu-arguments '("-smp" "2") :timeout 120)))
    (is (search (format nil "(sb-thread:main-thread-p)~%T") output))
    (is (search "SB-THREAD OK" output) "~A" (text-tail output 1800))))

(test early-zlib
  "Boot only as far as zlib, without NT, the compiler, Quicklisp, a listener or a Linux disk."
  (multiple-value-bind (genesis modules) (split-runtime)
    (let* ((end (1+ (position "zlib" modules :key #'car :test #'string=)))
           (*split-runtime* (list* *trace-load* genesis (subseq modules 0 end)))
           (binaries (zlib-initrd-files))
           (output (boot-split
                    `((djos-system::install-initrd-binaries ',(mapcar #'car binaries))
                      (let* ((bytes (make-array 8192 :element-type '(unsigned-byte 8) :initial-element 65))
                             (packed (djos-system::compress bytes)))
                        (djos-system::close-foreign-library 'djos-system::libz)
                        (format t "~&EARLY-ZLIB ~S ~S ~S~%"
                                (< (length packed) (length bytes))
                                (equalp bytes (djos-system::decompress packed (length bytes)))
                                (null djos-system::*foreign-library*))
                        (djos-system::close-foreign-library 'djos-system::libz)))
                    :extra-files binaries :memory 1024)))
      (is (search "EARLY-ZLIB T T T" output) "~A" (text-tail output 900)))))

(test genesis-disk-listener
  "The genesis disk boots on its own: genesis links the runtime and the compiler from the initrd on
the disk, and the listener reads, compiles (natively) and runs what is typed on COM1, which
interrupts through the I/O APIC.  A data disk (DATA-DISK.md 2) is mounted at /data/ when the
listener starts: a file on it is read, a source written there is compiled to it and loaded, and the
volume is clean again after QUIT."
  (let* ((directory (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory))
         (data (temporary-path "djos-data" "img" directory))
         (output (progn
                   (djos-disk-image:write-data-disk data :size-mib 64 :cluster-bytes 512
                                                         :files (list (cons "hello.txt" (text-octets (format nil "from the host~%")))))
                   (listener-session
                  image
                  `((:raw "(+ 1 2)")
                    "(let ((v (make-array 16 :element-type '(unsigned-byte 8) :initial-element 255))) (list :zlib (djos-zlib:version) (equalp v (decompress (compress v) 16)) (cffi:close-foreign-library 'djos-zlib:libz)))"
                    (:raw ,(format nil "(list :auto ; )~%#| ) #| ) |# |# \"x)\" #\\) (+ 20 22))"))
                    "(defpackage \"CHATBOT\" (:use \"CL\") (:export \"CHAT\"))"
                    "(defun chatbot:chat (text) (list :message text))"
                    "Hey,  you there? #.(error \"oops\") Still here!"
                    "Hello"
                    "*"
                    "12345"
                    (:raw ,(format nil "(let ((x 41))~%x~%(1+ x))"))
                    "(defpackage \"PROMPT-TEST\" (:use \"CL\") (:nicknames \"LONGER\" \"PT\" \"ALIAS\"))"
                    "(in-package \"PROMPT-TEST\")"
                    "(in-package \"CHATBOT\")"
                    "(in-package \"CL-USER\")"
                    "(list :amb (+ 40 (amb 1 2)))"
                    "(amb)"
                    "(handler-case (amb) (amb-exhausted () :no-more-choices))"
                    "(let ((s (sb-ext:octets-to-string #(0 65 195 169 240 159 152 128 0) :start 1 :end 8 :external-format :utf-8))) (list :sb-ext (map 'list #'char-code s) (coerce (sb-ext:string-to-octets s :start 1 :null-terminate t) 'list) (sb-ext:posix-environ)))"
                    "(handler-case (sb-ext:octets-to-string #(195 169) :end 1) (error () :incomplete-utf8))"
                    "(defun sq (x) (* x x))"
                    "(sq 12)"
                    ,(edited-line :up 2 8 "3")
                    ,(edited-line "(sq 15" 2 16 14 :delete "4)")
                    ,(edited-line :delete "x(sq 16x" :home :delete :end :left :left :right 4 ")")
                    ,(edited-line "junk" 21 "(sq 99" 23 "17" 1 6 11 25 5 ")")
                    ,(edited-line "(sq 18" :up :down 1 5 ")")
                    ;; the debugger (D81): an error two calls deep in compiled code, its backtrace, a form evaluated
                    ;; there, a nested error, :A twice back to the listener, a USE-VALUE restart
                    ;; that asks for its value, and BREAK continued
                    "(with-open-file (s \"/tmp/d.lisp\" :direction :output) (write-string \"(defun f1 (x) (car x)) (defun f2 (x) (let ((delta (+ x 2))) (+ delta (f1 x)))) (defun f3 (counter) (lambda (step) (incf counter step) (+ (f1 step) counter)))\" s))"
                    "(compile-file \"/tmp/d.lisp\" :output-file \"/tmp/d.fasl\")"
                    "(fasload \"/tmp/d.fasl\")"
                    (:raw "(f2 5)")
                    ":help"
                    ":b"
                    ":frame 0"
                    ":v"
                    ":up"
                    "(+ 40 2)"
                    "(car 6)"
                    ":a"
                    ":a"
                    (:raw "(funcall (f3 30) 12)")
                    ":up"
                    ":a"
                    (:raw "(f1 \"test\")")
                    ":b 3"
                    ":a"
                    (:raw "(f2 5)")
                    ":frame 1"
                    ":down"
                    ":return (+ 30 5)"
                    "(with-open-file (s \"/tmp/retry.lisp\" :direction :output) (write-string \"(defvar *scope* :outer) (defvar *cleanups* nil) (defun retry-me (seed) (lambda (x) (let ((*scope* :inner)) (unwind-protect (if *cleanups* (+ seed x) (f1 x)) (push *scope* *cleanups*)))))\" s))"
                    "(fasload (compile-file \"/tmp/retry.lisp\" :output-file \"/tmp/retry.fasl\"))"
                    (:raw "(funcall (retry-me 70) 9)")
                    ":frame 0"
                    ":up"
                    ":restart"
                    "(list :retried * *scope* *cleanups*)"
                    "(setq *cleanups* nil)"
                    (:raw "(without-interrupts (list :resumed (multiple-value-list (funcall (retry-me 30) 4)) (djos-system::%interrupt-mask)))")
                    ":frame 99"
                    ":frame 1"
                    ":return (values :sent 17)"
                    "(list :returned *scope* *cleanups* (djos-system::%interrupt-mask))"
                    (:raw "(open \"/data/missing-file.txt\")")
                    ":a"
                    "(handler-case (delete-file \"/data/missing-file.txt\") (file-error (c) (princ-to-string c)))"
                    (:raw "(error \"~:<~S ~S~:@_~S ~S~:>\" '(:name 'foo :accessor 'bar))")
                    ":a"
                    (:raw "(restart-case (error \"oops\") (use-value (v) :report \"Use a value.\" :interactive (lambda () (list 99)) v))")
                    "0"
                    (:raw "(break \"pause ~D\" 7)")
                    "1"
                    ;; D115: unbounded recursion signals CONTROL-STACK-EXHAUSTED; the debugger runs above
                    ;; the soft limit, and after :A the limit is back for a second overflow.  DEEP is
                    ;; compiled from a file, so that its frames are its own, not the interpreter's
                    "(with-open-file (s \"/tmp/deep.lisp\" :direction :output) (write-string \"(defun deep (n) (1+ (deep n)))\" s))"
                    "(fasload (compile-file \"/tmp/deep.lisp\" :output-file \"/tmp/deep.fasl\"))"
                    (:raw "(deep 0)")
                    ":b 6"                    ; the error's own frames, then DEEP's
                    ":a"
                    "(handler-case (deep 0) (storage-condition (c) (list :caught (type-of c))))"
                    "(* 6 7)"
                    "(with-open-file (s \"/tmp/g.lisp\" :direction :output) (write-string \"(defun cube (x) (* x x x))\" s))"
                    "(compile-file \"/tmp/g.lisp\" :output-file \"/tmp/g.fasl\")"
                    "(fasload \"/tmp/g.fasl\")"
                    "(list (cube 3) (compiled-function-p #'cube) (package-name *package*))"
                    "(add-advice 'cube :around 'extra (lambda (next args) (declare (ignore args)) (1+ (funcall next))))"
                    "(defun cube (x) x)"
                    "(fasload \"/tmp/g.fasl\")"
                    "(list :advised (cube 3) (length (list-advice 'cube)) (remove-advice 'cube :around 'extra) (cube 3))"
                    "(list :console-interrupts (plusp (djos-system::interrupt-count djos-system::*console-vector*)))"
                    "(mapcar #'namestring (directory \"/data/*.*\"))"
                    "(with-open-file (s (merge-pathnames \"HELLO.TXT\" (user-homedir-pathname))) (read-line s))"
                    "(with-open-file (s \"/data/sq.lisp\" :direction :output) (write-string \"(defun sq3 (x) (* x x x))\" s))"
                    "(compile-file \"/data/sq.lisp\" :output-file \"/data/sq.fasl\")"
                    "(fasload \"/data/sq.fasl\")"
                    "(sq3 4)"
                    ;; the GOP mode the console kernel recorded (D82), as graphics would use it under Hyper-V
                    "(let ((fb (gop-framebuffer))) (list (framebuffer/source fb) (framebuffer/width fb) (framebuffer/height fb) (framebuffer/format fb)))"
                    ;; and the text grid it laid out there (D225)
                    ,(format nil "(list :grid (djos-system::%mem-ref32 (+ (djos-system::console-block) ~D)) (djos-system::%mem-ref32 (+ (djos-system::console-block) ~D)))"
                             (djos-constants:console-offset :cols) (djos-constants:console-offset :rows))
                    ;; a console kernel's runlight (D83) is on from boot, and the listener has idled
                    "(list :runlight (runlight-on?) (plusp (getf (runlight-counts) :idle)) (plusp (getf (runlight-counts) :system)))"
                    ;; typed on the PS/2 keyboard: its IRQ 1 counts on the console's vector (D51)
                    "(defun kc () (djos-system::interrupt-count djos-system::*console-vector*))"
                    "(defparameter *c0* (kc))"
                    (:keys "(- (kc) *c0*)")
                    "(list :ps2-interrupts (plusp *) djos-system::*keyboard-routed*)"
                    ;; the modified Dvorak layout (D84): the keys typed are those that give this
                    ;; form in it, so on QWERTY they would spell something else
                    "(set-keyboard-layout :lisp-dvorak)"
                    (:keys ,(layout-keys "(list :dvorak (+ 1 2))" :lisp-dvorak))
                    "(list :layout (keyboard-layout))"
                    "(quit)")
                  :expect-power-off t
                  :qemu-arguments (virtio-disk-arguments data)))))
    (has output "DJOS: genesis: initrd of" "DJOS: fasloaded /boot/packages.fasl"
                "DJOS: fasloaded /boot/reader.fasl")
    ;; D98: the later modules and the compiler come from the boot volume (AHCI port 0)
    (has output "DJOS: mounted AHCI at 0:31.2 port 0 (QEMU HARDDISK) (\"DJOS\""
                "DJOS: boot volume at /boot-volume/" "DJOS: fasloaded /boot-volume/boot/processes.fasl"
                "DJOS: fasloaded /boot-volume/boot/zlib.fasl" "(:ZLIB \"1.3.1\" T T)"
                "DJOS: fasloaded /boot-volume/warm/compiler.fasl" "DJOS listener:")
    (let ((seconds (first-prompt-seconds output)))
      (is (and seconds (< 0 seconds 600)) "~S s to the first prompt" seconds)
      (is (< (search "DJOS listener:" output) (or (search "from boot to the first prompt" output) 0))))
    (has output "(:AMB 41)" "(:AMB 42)" ":NO-MORE-CHOICES")
    (has output (format nil "(+ 1 2)~%3"))
    (has output "(:GOP 1280 800 :BGRX)" "(:GRID 128 40)" "(:RUNLIGHT T T T)")
    (has output (format nil "~%(:DVORAK 3)"))
    (has output "(:LAYOUT :LISP-DVORAK)")
    (has output (format nil "(+ 1 2)~%3~%CL-USER> "))
    (has output "(:AUTO \"x)\" #\\) 42)" "PT> (in-package \"CHATBOT\")" "CHATBOT> (in-package \"CL-USER\")")
    (has output (format nil "~%(:MESSAGE \"Hey,  you there? #.(error \\\"oops\\\") Still here!\")~%CL-USER> "))
    (has output (format nil "Hello~%(:MESSAGE \"Hello\")~%CL-USER> *~%(:MESSAGE \"Hello\")"))
    (has output (format nil "12345~%12345~%CL-USER> "))
    (has output (format nil "(1+ x))~%42~%CL-USER> "))
    (has output (format nil "(sq 12)~%144"))
    (dolist (answer '(169 196 256 289 324))
      (has output (format nil "~%~D~%CL-USER> " answer)))
    (has output "---- Debugger level 1 ---- TYPE-ERROR ---" "---- Debugger level 2 ---- TYPE-ERROR ---"
                ":b backtrace   :v variables   :up :down   :a abort   :help")
    (has output (format nil "debug[1]> :help~%~%Go on"))
    (has output (format nil "(> is the selected frame):~%>  0: (f1 5)~%   1: (f2 5)~%"))
    (has output (format nil ">  1: (f2 5)~%      DELTA = 7~%      X     = 5"))
    (has output "      COUNTER = 42")
    (has output (format nil ": (f1 \"test\")~%"))
    (has output (format nil "debug[1]> :v~%      X = 5~%debug[1]> "))
    (has output (format nil ":return (+ 30 5)~%42~%CL-USER> "))
    (has output "(:RETRIED 79 :OUTER (:INNER :INNER))" "There is no frame 99; :b shows them.")
    (has output (format nil ":return (values :sent 17)~%(:RESUMED (:SENT 17) 1)~%CL-USER> "))
    (has output "(:RETURNED :OUTER (:INNER) 0)" "File error for #P\"/data/missing-file.txt\"."
                "File error for \\\"/data/missing-file.txt\\\"."
                "(:SB-EXT (65 233 128512) (195 169 240 159 152 128 0) NIL)" ":INCOMPLETE-UTF8")
    (has output (format nil "(:NAME 'FOO~%   :ACCESSOR 'BAR)"))
    (has output "0: [ABORT] Return to the listener.")
    (has output (format nil "0: [ABORT] Return to debugger level 1.~%  1: [ABORT] Return to the listener."))
    (let* ((b (search (format nil "~%debug[1]> :b") output))
           (f1 (and b (search "(f1 5)" output :start2 b)))
           (f2 (and f1 (search "(f2 5)" output :start2 f1)))
           (typed (and f2 (search "(f2 5)   [the form you typed]" output :start2 (1+ f2)))))
      (is (and b f1 f2 typed) "the backtrace lacks F1, F2 and the form typed in order:~%~A"
          (and b (subseq output b (min (length output) (+ b 1500))))))
    (has output (format nil "(+ 40 2)~%42"))
    (has output (format nil "~%debug[2]> "))
    (has output ";; back in the listener")
    (has output (format nil "[USE-VALUE] Use a value.~%  1: [ABORT]     Return to the listener."))
    (has output (format nil "~%debug[1]> 0~%99"))
    (has output "pause 7" "[CONTINUE] Return from BREAK." "CONTROL-STACK-EXHAUSTED" "Control stack exhausted")
    (let ((b (search (format nil "~%debug[1]> :b 6") output)))
      (is (and b (search "(deep 0)" output :start2 b)) "no DEEP in the overflow's backtrace:~%~A"
          (and b (subseq output b (min (length output) (+ b 600))))))
    (has output "CONTROL-STACK-EXHAUSTED)")      ; (:CAUGHT ...CONTROL-STACK-EXHAUSTED)
    (has output (format nil "(* 6 7)~%42"))
    (has output (format nil "~%(27 T \"COMMON-LISP-USER\")"))
    (has output "(:ADVISED 28 1 T 27)" "(:CONSOLE-INTERRUPTS T)")      ; typed bytes arrive by the I/O APIC (D47)
    (has output "DJOS: mounted virtio-blk at " "at /data/" "\"/data/hello.txt\"" "\"from the host\"")
    (has output (format nil "(sq3 4)~%64"))
    (has output "(:PS2-INTERRUPTS T T)" "DJOS: unmounted /data/" "DJOS: listener done" "DJOS: reset requested")
    ;; the host finds the source and its FASL on the data disk, and the volume clean
    (let ((disk (read-octets-file data)))
      (is (equal (map 'string #'code-char (or (djos-disk-image:read-disk-file disk "sq.lisp") #()))
                 "(defun sq3 (x) (* x x x))"))
      (is (plusp (length (djos-disk-image:read-disk-file disk "sq.fasl"))))
      (let* ((base (* 2048 512)) (fat (+ base (* 512 (djos-disk-image::get-integer disk (+ base 14) 2)))))
        (is (logbitp 27 (djos-disk-image::get-integer disk (+ fat 4) 4)))))
    (ignore-errors (delete-file data))))

(test listener-init-file
  "D197: the listener loads /data/.djosrc before its first prompt, in COMMON-LISP-USER with the network
up.  An error in the file ends it and leaves the listener and what the file did so far."
  (let* ((directory (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory))
         (data (temporary-path "djos-data" "img" directory)))
    (unwind-protect
         (flet ((session (text)
                  "The transcript of a boot with TEXT as the init file."
                  (djos-disk-image:write-data-disk data :size-mib 64 :cluster-bytes 512
                                                        :files (list (cons ".djosrc" (text-octets text))))
                  (listener-session image '("(list :found *from-init*)" "(quit)")
                                    :timeout 300
                                    :qemu-arguments (virtio-disk-arguments data))))
           (let ((good (session (format nil "(defvar *from-init* (list 6 (package-name *package*)))~%"))))
             (has good "DJOS: loaded /data/.djosrc" "(:FOUND (6 \"COMMON-LISP-USER\"))"))
           (let ((bad (session (format nil "(defvar *from-init* 7)~%(error \"no such luck\")~%(setq *from-init* 8)~%"))))
             (has bad "DJOS: /data/.djosrc: no such luck" "(:FOUND 7)" "DJOS: listener done")))
      (when (probe-file data) (delete-file data)))))

(defparameter *vkbd-ring-form*
  (concatenate
   'string
   "(let ((ring (djos-system::%dma-allocate (* 17 4096)))) "
   "(flet ((put (w k v) (djos-system::%mem-set32 (+ ring 4096 (logand (+ w k) 65535)) v))) "
   "(flet ((key (type code info) (let ((w (djos-system::%mem-ref32 ring))) "
   "(put w 0 (+ type (ash 2 16))) (put w 4 4) (dolist (k '(8 12 28 32 36)) (put w k 0)) "
   "(put w 16 3) (put w 20 code) (put w 24 info) (djos-system::%mem-set32 ring (logand (+ w 40) 65535))))) "
   "(djos-system::%mem-set32 ring 65520) (djos-system::%mem-set32 (+ ring 4) 65520) "
   "(key 6 #x2A 0) (key 6 #x23 0) (key 6 #x23 2) (key 6 #x2A 2) (key 11 0 0) (key 6 #x17 0) "
   "(key 6 33 1) (key 6 33 3) (key 6 #x1D 4) (key 6 #x1D 6) (key 6 #x1C 4) "
   "(djos-system::vkbd-attach ring 65535) "
   "(let ((line (read-line))) (when (string= line \"\") (setq line (read-line))) "
   "(list :vkbd line (djos-system::%mem-ref32 (+ ring 4)))))))")
  "A listener form that fabricates a Hyper-V synthetic keyboard's inbound ring (DRIVERS.md 7a: a
header page, then 64 KiB of data, the indices 16 bytes before its end so the first packet wraps),
attaches it to the console and reads a line from it.  The packets: left Shift down, h, h up, Shift
up (H), a completion packet (skipped), i, a Unicode ! and its key-up (nothing), right Ctrl down and
up (E0 1D), keypad Enter (E0 1C): 11 packets of 40 bytes from 65520, modulo 65536.")

(test listener-records-evaluations
  "D232: the listener evaluates through CHATBOT:CALL-WITH-REPL-RECORDING once a chatbot exports it.  Its
debugger hook sees an error before the debugger does, whose backtrace still ends at the form typed, and an
evaluation that aborts leaves the listener as it was."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))))
         (output (listener-session
                  image
                  '("(defpackage \"CHATBOT\" (:use \"CL\") (:export \"CHAT\" \"CALL-WITH-REPL-RECORDING\"))"
                    "(list :unrecorded 1)"
                    "(defun chatbot:chat (text) (list :message text))"
                    "(defun chatbot:call-with-repl-recording (form thunk) (let* ((*debugger-hook* (lambda (c h) (declare (ignore h)) (format t \"~&<~S failed: ~A>~%\" form (type-of c)))) (values (multiple-value-list (funcall thunk)))) (format t \"~&<~S gave ~S>~%\" form values) (values-list values)))"
                    "(floor 10 3)"
                    "Hello there"
                    (:raw "(car 5)")
                    ":b"
                    ":a"
                    "(list :after *)"
                    "(quit)")
                  :timeout 300)))
    (has output "(:UNRECORDED 1)")
    (is (not (search "<(LIST :UNRECORDED 1)" output)))
    (has output (format nil "~%<(FLOOR 10 3) gave (3 1)>~%3~%1~%"))
    (has output (format nil "~%<(CHATBOT:CHAT \"Hello there\") gave ((:MESSAGE \"Hello there\"))>~%"))
    (let ((failed (search (format nil "~%<(CAR 5) failed: TYPE-ERROR>~%") output)))
      (is (and failed (search "---- Debugger level 1 ---- TYPE-ERROR ---" output :start2 failed))
          "the hook ran before the debugger:~%~A" (text-tail output 1800)))
    (has output "[the form you typed]" ";; back in the listener"
         (format nil "(:AFTER (:MESSAGE \"Hello there\"))~%CL-USER> "))
    (is (not (search "<(CAR 5) gave" output)))))

(test genesis-disk-console
  "The console kernel of the listener disk.
Keys typed on the PS/2 keyboard are echoed and answered on the framebuffer console, read back off a
screendump; the runtime's VKBD-POLL reads a line from a synthetic-keyboard ring VKBD-ATTACH
publishes (Shift, break codes, a skipped packet, a Unicode event, the E0 keys, packets that wrap
around the ring's end); (REBOOT) resets the machine, which with -no-reboot ends QEMU.  The VHDX of
the same disk, which qemu-img reads back as the raw disk, boots on a machine without an i8042 (as
Hyper-V's generation 2) and answers on COM1."
  (let ((directory (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))))
    (multiple-value-bind (image vhdx) (build-genesis-disk! directory)
      ;; before either boots: a boot writes to its disk
      (let ((qemu-img (merge-pathnames "qemu-img.exe" *qemu*)))
        (when (probe-file qemu-img)
          (let ((back (merge-pathnames "djos-genesis-back.img" directory)))
            (unwind-protect
                 (progn
                   (sb-ext:run-program qemu-img (list "convert" "-f" "vhdx" "-O" "raw" (namestring vhdx) (namestring back))
                                       :output nil :error nil)
                   (is (equalp (read-octets-file image) (read-octets-file back)) "qemu-img reads the VHDX as the raw disk"))
              (ignore-errors (delete-file back))))))
      (let* ((ppm (temporary-path "djos-screen" "ppm" directory))
             (output (listener-session image
                                       `((:keys ,(append (coerce "(list (+ 1 9)" 'list)
                                                         '(:left :left :delete #\2 :end)
                                                         (coerce " \"Hi\" 'sym)" 'list)))
                                         (:screen ,ppm)
                                         (:raw ,*vkbd-ring-form*)
                                         "(reboot)")
                                       :timeout 300)))
        (unwind-protect
             (let* ((lines (and (probe-file ppm) (screen-lines ppm)))
                    (typed (position "CL-USER> (list (+ 1 2) \"Hi\" 'sym)" lines :test #'string=)))
               (is (find-if (lambda (line) (search "DJOS listener:" line)) lines) "~{~A~%~}" lines)
               (is-true typed "~{~A~%~}" lines)
               (when typed
                 (is (string= "(3 \"Hi\" SYM)" (nth (1+ typed) lines)) "~{~A~%~}" lines)))
          (ignore-errors (delete-file ppm)))
        (has output "(:VKBD \"Hi!\" 424)" "DJOS: reset requested")
        (is (not (search "DJOS: listener done" output))))
      (let ((ppm (merge-pathnames "console-scroll.ppm" directory)))
        (unwind-protect
             (let* ((output (listener-session
                             vhdx `("(list 1 \"two\" 'three)"
                                    "(progn (write-char (code-char 12)) (dotimes (i 100) (terpri)) (format t \"A~CB~CC~%\" (code-char 9) (code-char 8)) (values))"
                                    (:screen ,ppm) "(quit)")
                             :format "vhdx" :machine "q35,i8042=off" :timeout 300))
                    (lines (and (probe-file ppm) (screen-lines ppm))))
               (has output "(1 \"two\" THREE)")
               (is (search "DJOS: listener done" output))
               (is (member "A       C" lines :test #'string=) "~{~A~%~}" lines))
          (ignore-errors (delete-file ppm)))))))

(test console-scrollback
  "D187: the framebuffer console shows each UTF-8 character, however its bytes arrive, and a replacement
character for each malformed sequence, while COM1 gets the bytes; the line editor takes a typed sequence as
one character.  Page Up and Page Down, from COM1 and from the keyboard, page through the last 1000 rows
that scrolled off, stop at both ends, and typing returns to the live screen."
  (let* ((directory (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory))
         (names '(:text :live :back :top :down :bottom :middle :typed))
         (screens (mapcar (lambda (name) (merge-pathnames (format nil "scrollback-~(~A~).ppm" name) directory)) names))
         (up (format nil "~C[5~~" #\Escape)) (down (format nil "~C[6~~" #\Escape)))
    (flet ((screen (name) (list :screen (nth (position name names) screens)))
           (times (n string) (apply #'concatenate 'string (make-list n :initial-element string)))
           (octets (&rest codes) (map 'string #'code-char codes)))
      (unwind-protect
           (let ((output
                   (listener-session
                    image
                    (list "(progn (write-char (code-char 12)) (format t \"~%[~A]~%\" (map 'string #'code-char '(233 8364 128512))) (values))"
                          ;; cut short by [, a stray, cut short by ], overlong, a surrogate, a lone lead before a newline
                          "(dolist (b '(91 #xC3 91 #x80 #xE2 #x82 93 #xE0 #x80 #x8A 93 #xED #xA0 #x80 93 #xF0 #x9F 10)) (djos-system::console-output-byte b))"
                          (format nil "(list :typed (map 'list #'char-code \"a~A~Cb~A\"))"
                                  (octets #xC3 #xA9) (code-char 127) (octets #xE2 #x82 #xAC))
                          (format nil "(list :lone (map 'list #'char-code \"~A\"))" (octets #xE9))
                          (screen :text)
                          "(dotimes (i 1300) (format t \"row ~D~%\" i))"
                          (screen :live)
                          (list :press up) (screen :back)
                          (list :press (times 30 up)) (screen :top)
                          (list :press down) (screen :down)
                          (list :press (times 30 down)) (screen :bottom)
                          (list :press '("pgup" "pgup" "pgdn")) (screen :middle)
                          "(list 'here 'again)"
                          (screen :typed)
                          "(quit)")
                    :timeout 300)))
             (is (search (format nil "[~A]" (octets #xC3 #xA9 #xE2 #x82 #xAC #xF0 #x9F #x98 #x80)) output)
                 "COM1 did not get the bytes as they were:~%~A" output)
             (has output "(:TYPED (97 98 8364))" "(:LONE (233))")
             (is (every #'probe-file screens) "no screendump")
             (when (every #'probe-file screens)
               (flet ((lines (name) (screen-lines (nth (position name names) screens)))
                      (number (line)
                        (and (eql 0 (search "row " line)) (parse-integer line :start 4 :junk-allowed t))))
                 (is (member (substitute (code-char #xFFFD) #\? (map 'string #'code-char '(91 233 8364 63 93)))
                             (lines :text) :test #'string=)
                     "~{~A~%~}" (lines :text))
                 (is (member (substitute (code-char #xFFFD) #\? "[?[??]???]???]?") (lines :text) :test #'string=)
                     "~{~A~%~}" (lines :text))
                 (is (find (format nil "(list :typed (map 'list #'char-code \"ab~A\"))" (code-char 8364)) (lines :text) :test #'search)
                     "~{~A~%~}" (lines :text))
                 (let* ((live (lines :live)) (rows (length live)) (first (number (first live))))
                   (is-true first "~{~A~%~}" live)
                   (when first
                     (flet ((shows (name from)
                              (is (equal (integer-range from (+ from rows)) (mapcar #'number (lines name)))
                                  "~A should start at row ~D:~%~{~A~%~}" name from (lines name))))
                       (shows :back (- first (1- rows)))
                       (shows :top (- first 1000))
                       (shows :down (+ (- first 1000) (1- rows)))
                       (is (equal live (lines :bottom)) "~{~A~%~}" (lines :bottom))
                       (shows :middle (- first (1- rows)))
                       (is (member "(HERE AGAIN)" (lines :typed) :test #'string=) "~{~A~%~}" (lines :typed))
                       (is (find "row 1299" (lines :typed) :test #'string=) "~{~A~%~}" (lines :typed))))))))
        (dolist (screen screens) (ignore-errors (delete-file screen)))))))

(test console-unicode
  "D188: the console draws the glyphs of console.font, from the boot volume: misc-fixed's, Unifont's wide
ones, and U+FFFD for a character neither has.  A wide character takes two cells, moves to the
next row when one is left, and leaves no half behind when it is overwritten, edited or paged back to.
A canvas draws the same glyphs.  A damaged font is refused."
  (let* ((directory (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory))
         (font (console-font-file))
         (screens (mapcar (lambda (name) (merge-pathnames name directory)) '("unicode-1.ppm" "unicode-2.ppm" "unicode-3.ppm")))
         (codes '(233 955 1046 9472 28450 23383 12354 44032 128512 #xE000 65)))
    (labels ((octets (code)              ; UTF-8, a character a byte, as COM1 carries it
               (map 'string #'code-char (sb-ext:string-to-octets (string (code-char code)) :external-format :utf-8)))
             (glyphs (codes)
               (mapcan (lambda (code) (copy-list (or (font-glyph font code) (font-glyph font #xFFFD)))) codes)))
      (unwind-protect
           (let ((output
                   (listener-session
                    image
                    (list (format nil "(progn (defun w (&rest codes) (dolist (c codes) (write-char (code-char c)))) (defun columns () (djos-system::%mem-ref32 (+ (djos-system::console-block) ~D))) (list :columns (columns)))"
                                  (djos-constants:console-offset :cols))
                          (format nil "(progn (w 12 10) (w ~{~D~^ ~}) (w 10) (dotimes (i (1- (columns))) (w 45)) (w 28450 66 10) (w 28450 13 88 10) (w 28450 8 89 10) (w 45 28450 13 23383 10) (values))" codes)
                          (list :screen (first screens))
                          ;; 28450 23383 b, back over b and 23383, c; then Ctrl-A x Ctrl-E
                          (format nil "(map 'list #'char-code \"~A~Ab~C~Cc\")" (octets 28450) (octets 23383) (code-char 127) (code-char 127))
                          (list :screen (second screens))
                          "(dotimes (i 60) (terpri))"
                          (list :press (format nil "~C[5~~~C[5~~" #\Escape #\Escape))
                          (list :screen (third screens))
                          "(let* ((c (make-canvas :width 40 :height 40 :framebuffer nil)) (terminal (make-terminal c))) (terminal-write-string terminal (map 'string #'code-char '(65 28450 28450 66))) (list :canvas (map 'list #'char-code (terminal-line terminal 0)) (map 'list #'char-code (terminal-line terminal 1)) (let ((bits 0)) (dotimes (y 20 bits) (dotimes (x 20) (setq bits (+ (* 2 bits) (if (zerop (logand (canvas-pixel c (+ 10 x) y) 255)) 0 1))))))))"
                          "(let ((bad (djos-system::file-read-range \"/boot-volume/boot/console.font\" 0 (djos-system::file-size \"/boot-volume/boot/console.font\")))) (setf (aref bad 5000) (logxor 1 (aref bad 5000))) (handler-case (djos-system::console-font-octets bad) (error (e) (list :refused (princ-to-string e)))))"
                          "(quit)")
                    :timeout 300)))
             (has output "(:REFUSED ")
             (is (search "(28450 99)" output) "the edited line:~%~A" output)
             (destructuring-bind (left right) (font-glyph font 28450)
               (let ((rows 0))
                 (dotimes (y 20)
                   (setf rows (logior (ash rows 20) (ash (ldb (byte 10 (* 10 (- 19 y))) left) 10)
                                      (ldb (byte 10 (* 10 (- 19 y))) right))))
                 (is (search (format nil "(:CANVAS (65 28450) (28450 66) ~D)" rows) output) "~D in:~%~A" rows output)))
             (is (every #'probe-file screens) "no screendump")
             (when (every #'probe-file screens)
               (let ((cells (screen-cells (first screens))) (han (font-glyph font 28450))
                     (space (font-glyph font 32)) (dash (font-glyph font 45)))
                 (flet ((row (row count) (mapcar (lambda (col) (aref cells row col)) (integer-range 0 count))))
                   (is (equal (glyphs codes) (row 1 (length (glyphs codes)))) "~{~A~%~}" (screen-lines (first screens)))
                   (let ((columns (array-dimension cells 1)))
                     (is (equal (append (mapcan (lambda (col) (declare (ignore col)) (copy-list dash)) (integer-range 1 columns)) space) (row 2 columns))))
                   (is (equal (append han (font-glyph font 66)) (row 3 3)) "the wide character that did not fit")
                   (is (equal (append (font-glyph font 88) space space) (row 4 3)) "its left half overwritten")
                   (is (equal (append space (font-glyph font 89) space) (row 5 3)) "its right half overwritten")
                   (is (equal (append (font-glyph font 23383) space) (row 6 3)) "overwritten one cell off")))
               (let ((typed (format nil "(map 'list #'char-code \"~Ac\")" (code-char 28450))))
                 (is (find typed (screen-lines (second screens)) :test #'search) "~{~A~%~}" (screen-lines (second screens)))
                 (is (find typed (screen-lines (third screens)) :test #'search) "~{~A~%~}" (screen-lines (third screens))))))
        (dolist (screen screens) (ignore-errors (delete-file screen)))))))

(test usb-keyboard
  "D106, D109: the listener disk with an xHCI controller (qemu-xhci) holding a USB keyboard and a
mouse.  The listener starts USB and finds both; forms typed through QEMU's monitor (sendkey) reach the
listener through the USB keyboard's boot reports, Shift included, and the keyboard counts its reports.
Then the same with both behind a hub on root port 1 (keyboard on its port 2, mouse on port 1): the hub
is powered and its ports reset through hub class requests, the devices are addressed with their
route strings, and typing still arrives.  That machine has intel-iommu, which the listener turns on
(D112): the controller's DMA is translated, and no fault is recorded."
  (let* ((directory (merge-pathnames "djos-usb-keyboard/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory :name "djos-genesis-usb")))
    (flet ((session (port devices)
             "Boot with DEVICES and exercise keyboard input before querying the USB topology."
             (listener-session image
                               '((:keys "(* 6 7)")
                                 (:keys "(length \"Hello, USB\")")
                                 "(mapcar (lambda (d) (list (getf d :kind) (getf d :speed) (getf d :route) (plusp (or (getf d :reports) 0)))) (usb-devices))"
                                 "(list :faults (iommu-faults) (getf (iommu-status) :translating))"
                                 "(quit)")
                               :port (djos-kernel::qemu-port port) :timeout 300
                               :qemu-arguments (list* "-device" "qemu-xhci,id=xhci" devices)))
           (report (output)
             "Print the first USB discovery line from OUTPUT when one was reported."
             (let ((p (search "DJOS: USB: " output)))
               (when p (format t "~&; ~A~%" (subseq output p (position #\Newline output :start p)))))))
      (let ((output (session 45970 '("-device" "usb-kbd,bus=xhci.0" "-device" "usb-mouse,bus=xhci.0"))))
        (has output "DJOS: USB: xHCI at " "2 devices; KEYBOARD; MOUSE")
        (has output (format nil "~%42"))
        (has output (format nil "~%10"))
        (has output "((:KEYBOARD :HIGH 0 T) (:MOUSE :HIGH 0 NIL))")         ; QEMU attaches both at high speed
        (has output "(:FAULTS NIL NIL)")                                     ; no VT-d: no IOMMU, silently
        (is (not (search "DJOS: IOMMU" output)))
        (has output "listener done")
        (report output))
      ;; D112: behind VT-d too, which the listener turns on, so the controller's DMA is translated
      (let ((output (session 45972 '("-device" "intel-iommu,intremap=off" "-device" "usb-hub,bus=xhci.0,port=1"
                               "-device" "usb-mouse,bus=xhci.0,port=1.1" "-device" "usb-kbd,bus=xhci.0,port=1.2"))))
        (has output "3 devices; HUB; MOUSE; KEYBOARD")
        (has output (format nil "~%42"))
        (has output (format nil "~%10"))
        (has output "((:HUB :FULL 0 NIL) (:MOUSE :FULL 1 NIL) (:KEYBOARD :FULL 2 T))" "DJOS: IOMMU: 1 VT-d unit"
                    "(:FAULTS NIL T)" "listener done")
        (report output)))))
