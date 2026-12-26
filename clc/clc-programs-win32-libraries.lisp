;;; -*- mode: lisp; -*-
;;; Windows DLLs on the target (D153; split from clc-programs-win32.lisp): called through CFFI, with forwarded exports,
;;; and with windows.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

(test win32-library
  "D153: a Windows DLL called through CFFI runs in ring 3 in a Win32 process of its own.  Integer, floating-point
and stack arguments, strings, the DLL's heap, transfer buffers, C++ and structured exceptions caught in it, a thread
of its own, files, static TLS, two Lisp threads calling at once on two threads of the DLL's, Lisp callbacks (one
calling the DLL again, one with a stack argument, one from a thread of the DLL's, one that fails), a crash that is
an access violation, recycling the library, and closing it, which gives back every frame."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/library.lisp")
                     (error (e) (format t "~&DLL-ERROR ~A~%" e))))
                 :extra-files (append (list (cons "/library.lisp" (uiop:read-file-string
                                                                    (asdf:system-relative-pathname "djos-clc" "programs/win32-library-test.lisp"))))
                                      (list (cons "/w/library.dll"
                                                  (read-octets-file (djos-build-file "clc-tests/win32/library.dll")))))
                 :memory 1024 :qemu-arguments '("-smp" "2") :timeout 300)))
    (dolist (line '("DLL ADD 5 -5" "DLL SUM8 87654321" "DLL FLOAT 10.0d0 15.5d0 1.5" "DLL STRING 6 hello from a DLL"
                    "DLL HEAP ababab" "DLL BUFFER 360 15" "DLL SHARED (0 3 6 9)" "DLL EXCEPTIONS 18 7" "DLL THREAD 81"
                    "DLL FILE T" "DLL TLS 1 2" "DLL CONCURRENT 1 T T" "DLL ATTACHED 3"
                    "DLL CALLBACK 81 201 13.0d0" "DLL CALLBACK-WORDS (\"one\" \"two\")" "DLL CALLBACK-THREAD 49"
                    "DLL CALLBACK-ERROR refused 5" "DLL CALLBACK-RECOVERED 3" "DLL FAULT 14" "DLL RECYCLED NIL 42"
                    "DLL MISSING T" "DLL END 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 1500)))))
    (is (not (search "DLL-ERROR" output)) "~A" output)))

(defun forwarding-library ()
  "FORWARD.DLL of WIN32-FORWARDED-EXPORTS: Own is its only function, the others are forwarded: to TARGET.DLL by
name and by ordinal, through itself once more, round in a circle, to what is not there, and to a system DLL."
  (pe-library "FORWARD.dll" '((:label :own) (mov :eax #x40) (ret))
              '((1 "Own" :own) (2 "Answer" "TARGET.Answer") (3 "Seventh" "target.dll.#7") (4 "Chain" "FORWARD.Seventh")
                (5 "Circle" "FORWARD.Round") (6 "Round" "FORWARD.Circle") (7 "Absent" "TARGET.NoSuch")
                (8 "Lost" "NOWHERE.Thing") (9 "Process" "KERNEL32.GetCurrentProcessId")
                (10 "Unwritten" "KERNEL32.DjosHasNoSuchFunction") (11 nil "TARGET.Twice"))))

(defun forwarding-target-library ()
  "TARGET.DLL of WIN32-FORWARDED-EXPORTS: Answer returns #x100, Twice doubles its argument, and ordinal 7, which
has no name, returns #x700."
  (pe-library "TARGET.dll" '((:label :answer) (mov :eax #x100) (ret)
                             (:align 16) (:label :twice) (lea :eax (@ (+ :rcx :rcx))) (ret)
                             (:align 16) (:label :seventh) (mov :eax #x700) (ret))
              '((1 "Answer" :answer) (2 "Twice" :twice) (7 nil :seventh))))

(defun forwarding-program (imports body &optional (library "forward.dll"))
  "The octets of a console program that imports IMPORTS, (name label) of the DLL LIBRARY, runs the LAP code BODY,
which sets bits of EBX, and exits with them.  RSI is FORWARD.DLL's handle."
  (let ((file (merge-pathnames (format nil "djos-forward-~D.exe" (random 1000000 (make-random-state t))) (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (lap::assemble-pe-executable
            `((:label :main)
              (push :rbx) (push :rsi) (sub :rsp 40)
              (xor :ebx :ebx)
              (lea :rcx (@ :library-name)) (call (@ :iat-handle)) (mov :rsi :rax)
              ,@body
              (mov :ecx :ebx) (call (@ :iat-exit))
              (:data :asciz :library-name "forward.dll"))
            `((:dll ,library :functions ,imports)
              (:dll "kernel32.dll" :functions (("ExitProcess" :iat-exit) ("GetModuleHandleA" :iat-handle) ("GetProcAddress" :iat-address))))
            file :subsystem :console)
           (read-octets-file file))
      (when (probe-file file) (delete-file file)))))

(defun forwarding-check (bit condition &rest code)
  "LAP code that runs CODE and sets BIT of EBX unless the jump CONDITION is then taken."
  (let ((skip (djos-clc::new-label "SKIP")))
    `(,@code (,condition ,skip) (or :ebx ,(ash 1 bit)) (:label ,skip))))

(defun forwarding-programs ()
  "The programs of WIN32-FORWARDED-EXPORTS, for BOOT-SPLIT's :EXTRA-FILES: forward.exe calls FORWARD.DLL's exports,
imported and by GetProcAddress; absent.exe imports one that is not there; unwritten.exe one that KERNEL32 lacks,
which it calls; stripped.exe a DLL that cannot move from where the program is, and blocks.exe one whose relocation
table is damaged."
  (flet ((address (name) `((mov :rcx :rsi) ,(if (integerp name) `(mov :edx ,name) `(lea :rdx (@ ,name))) (call (@ :iat-address))))
         (user (library) (forwarding-program '(("Own" :iat-own)) '((call (@ :iat-own)) (mov :ebx :eax)) library)))
    (list (cons "/w/forward.exe"
                (forwarding-program
                 '(("Own" :iat-own) ("Answer" :iat-answer) ("Seventh" :iat-seventh) ("Chain" :iat-chain) ("Process" :iat-process))
                 `(,@(forwarding-check 0 'jne '(call (@ :iat-own)) '(cmp :eax #x40))
                   ,@(forwarding-check 1 'jne '(call (@ :iat-answer)) '(cmp :eax #x100))
                   ,@(forwarding-check 2 'jne '(call (@ :iat-seventh)) '(cmp :eax #x700))
                   ,@(forwarding-check 3 'jne '(call (@ :iat-chain)) '(cmp :eax #x700))
                   ,@(forwarding-check 4 'je '(call (@ :iat-process)) '(test :eax :eax))
                   ,@(apply #'forwarding-check 5 'jne (append (address :answer-name) '((cmp :rax (@ :iat-answer)))))
                   ,@(apply #'forwarding-check 6 'jne (append (address :circle-name) '((test :rax :rax))))
                   ,@(apply #'forwarding-check 7 'jne (append (address :absent-name) '((test :rax :rax))))
                   ,@(apply #'forwarding-check 8 'jne (append (address :lost-name) '((test :rax :rax))))
                   ,@(apply #'forwarding-check 9 'jne (append (address 11) '((mov :ecx 21) (call :rax) (cmp :eax 42))))
                   ,@(apply #'forwarding-check 10 'jne (append (address :unwritten-name) '((test :rax :rax))))
                   (jmp :after-names)
                   (:data :asciz :answer-name "Answer") (:data :asciz :circle-name "Circle") (:data :asciz :absent-name "Absent")
                   (:data :asciz :lost-name "Lost") (:data :asciz :unwritten-name "Unwritten")
                   (:label :after-names))))
          (cons "/w/absent.exe" (forwarding-program '(("Own" :iat-own) ("Absent" :iat-absent) ("Lost" :iat-lost)) '()))
          (cons "/w/unwritten.exe" (forwarding-program '(("Unwritten" :iat-unwritten)) '((call (@ :iat-unwritten)))))
          (cons "/w/stripped.exe" (user "stripped.dll")) (cons "/w/blocks.exe" (user "blocked.dll")))))

(defparameter *forwarding-calls* "(in-package \"COMMON-LISP-USER\")
(cffi:load-foreign-library \"/w/forward.dll\")
(format t \"~&CALLS ~S~%\" (list (cffi:foreign-funcall \"Own\" :int) (cffi:foreign-funcall \"Answer\" :int)
                                (cffi:foreign-funcall \"Chain\" :int)
                                (handler-case (cffi:foreign-funcall \"Circle\" :int) (error () :error))))
(cffi:close-foreign-library \"/w/forward.dll\")
(format t \"~&FRAMES-AFTER ~D~%\" (djos-system::pool-frames-used))
"
  "What WIN32-FORWARDED-EXPORTS runs on the target last: it calls FORWARD.DLL's exports from Lisp.")

(test win32-forwarded-exports
  "D214: a DLL's export that is forwarded is the function of another DLL that its text names, by name or by ordinal,
through a chain of DLLs or to a system DLL, for the import table, GetProcAddress and a CFFI call alike, and the DLL
it names is loaded.  A circle of forwarders and one to what is not there are no exports: a program that imports one
is refused, naming it, except that a system DLL's missing function only ends the program that calls it.  The DLLs
have no relocation table and move from where the program is; one whose table was stripped is refused, and so is one
whose table is damaged."
  (let ((output
          (boot-split
           (append (guest-run-forms '(("FORWARD" "/forward.exe") ("ABSENT" "/absent.exe") ("UNWRITTEN" "/unwritten.exe")
                                      ("STRIPPED" "/stripped.exe") ("BLOCKS" "/blocks.exe")))
                   '((djos-system::run-initrd-script "/calls.lisp")))
           :extra-files (list* (cons "/calls.lisp" *forwarding-calls*)
                               (cons "/w/forward.dll" (forwarding-library)) (cons "/w/target.dll" (forwarding-target-library))
                               (cons "/w/stripped.dll" (pe-library "stripped.dll" '((:label :own) (ret)) '((1 "Own" :own)) :stripped? t))
                               (cons "/w/blocked.dll" (pe-library "blocked.dll" '((:label :own) (ret)) '((1 "Own" :own))
                                                                  :relocations '((#x1000 4 (0 0)))))
                               (forwarding-programs))
           :timeout 300)))
    (check-guest-lines output "FORWARD (2047 NIL)"
                       "ABSENT (\"C:\\\\absent.exe cannot be loaded: missing imports forward.dll!Absent, forward.dll!Lost\")"
                       "called kernel32.dll!DjosHasNoSuchFunction, which DJOS lacks" "UNWRITTEN (3221225785 NIL)"
                       "STRIPPED (\"C:\\\\stripped.dll cannot be loaded: its relocations were stripped"
                       "BLOCKS (\"C:\\\\blocked.dll cannot be loaded: a base relocation block of 4 bytes"
                       "FRAMES 0" "CALLS (64 256 1792 :ERROR)" "FRAMES-AFTER 0")))

(defparameter *win32-gui-library-lines*
  '("GUI SUBSYSTEM 21" "GUI WINDOW 1 1" "GUI SEND 42" "GUI PUMP 1123 1" "GUI TICK 3" "GUI DRAW 1e140a 3264c8"
    "GUI ENUM 1 1 Gui library" "GUI FIND 1 1" "GUI CLOSE 7 9 1 0 1411")
  "What a driver calling guilib.dll's functions in the same order printed on Windows (but for the ASK line, whose
answer a thread of the driver's gave by posting IDYES).")

(test win32-gui-library
  "A Windows DLL linked for the GUI subsystem (clc-tests/win32/guilib.cpp, its header's subsystem 2) called through
CFFI (D153): it registers a window class and opens a window on DJOS's screen, SendMessage reaches its procedure,
PeekMessage takes posted messages without waiting (PM_NOREMOVE leaving one, a filter by window and range) and
dispatches the paint, a timer's messages come through GetMessage, GDI draws in a memory DC, EnumWindows calls a Lisp
callback, FindWindow finds the window by class and title without case, MessageBox is a dialog on the screen that
another Lisp thread answers, and DestroyWindow's WM_QUIT comes once before UnregisterClass, which then refuses a
second time with 1411.  Closing the library gives back every frame."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/guilib.lisp")
                     (error (e) (format t "~&GUI-ERROR ~A~%" e))))
                 :extra-files (list (cons "/guilib.lisp" (uiop:read-file-string
                                                          (asdf:system-relative-pathname "djos-clc" "programs/win32-gui-library-test.lisp")))
                                    (cons "/w/guilib.dll" (read-octets-file (djos-build-file "clc-tests/win32/guilib.dll"))))
                 :memory 1024 :timeout 300)))
    (dolist (line (append *win32-gui-library-lines*
                          '("GUI SCREEN (\"Gui library\")" "GUI ASK 6 T" "GUI GONE NIL" "GUI END 0")))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 1500)))))
    (is (not (search "GUI-ERROR" output)) "~A" output)))
