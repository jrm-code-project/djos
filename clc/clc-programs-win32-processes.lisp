;;; -*- mode: lisp; -*-
;;; Win32 console programs on the target (D150-D152; split from clc-programs-win32.lisp): subprograms, threads,
;;; exceptions, sockets, asynchronous I/O, Go programs and TLS; and the helpers that run them.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

;;; ---- console programs as subprograms (D150)

(defparameter *win32-subprogram*
  "#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <setjmp.h>
#include <process.h>
#include <io.h>
#include <windows.h>

static jmp_buf place;
static void last(void) { printf(\"atexit last\\n\"); }
static void first(void) { printf(\"atexit first\\n\"); }

int main(int argc, char **argv) {
    char line[100], word[20];
    int n, sum = 0;
    if (argc > 1 && !strcmp(argv[1], \"child\")) {
        printf(\"child of %d:\", argc);
        for (n = 2; n < argc; n++) printf(\" [%s]\", argv[n]);
        printf(\"\\n\");
        while (fgets(line, sizeof line, stdin)) printf(\"child read %s\", line);
        return 5;
    }
    if (argc > 1) {
        SetConsoleCtrlHandler(NULL, TRUE);
        Sleep(1500);
        SetConsoleCtrlHandler(NULL, FALSE);
        Sleep(60000);
        return 0;
    }
    atexit(last); atexit(first);
    if (!isatty(0)) printf(\"not a terminal\\n\");
    if (fgets(line, sizeof line, stdin)) printf(\"line: %s\", line);
    if (scanf(\"%d %19s\", &n, word) == 2) printf(\"scanned %d and %s\\n\", n, word);
    while (scanf(\"%d\", &n) == 1) sum += n;
    printf(\"sum %d, eof %d\\n\", sum, feof(stdin) != 0);
    if ((n = setjmp(place)) == 0) longjmp(place, 7);
    printf(\"longjmp gave %d\\n\", n);
    {
        const char *args[] = { argv[0], \"child\", \"spawned\", NULL };
        fflush(stdout);
        printf(\"spawn exit %d\\n\", (int)_spawnv(_P_WAIT, argv[0], args));
    }
    {
        SECURITY_ATTRIBUTES sa = { sizeof sa, NULL, TRUE };
        STARTUPINFO si; PROCESS_INFORMATION pi; HANDLE in, w, r, out; DWORD got, code; char command[300];
        memset(&si, 0, sizeof si); si.cb = sizeof si;
        CreatePipe(&in, &w, &sa, 0); CreatePipe(&r, &out, &sa, 0);
        si.dwFlags = STARTF_USESTDHANDLES; si.hStdInput = in; si.hStdOutput = out; si.hStdError = out;
        sprintf(command, \"\\\"%s\\\" child \\\"two words\\\" q\\\\\\\"q \\\"\\\"\", argv[0]);
        if (!CreateProcess(NULL, command, NULL, NULL, TRUE, 0, NULL, NULL, &si, &pi)) { printf(\"CreateProcess error %d\\n\", (int)GetLastError()); return 1; }
        CloseHandle(in); CloseHandle(out);
        WriteFile(w, \"through\\na pipe\\n\", 15, &got, NULL); CloseHandle(w);
        while (ReadFile(r, line, sizeof line - 1, &got, NULL) && got) { line[got] = 0; printf(\"%s\", line); }
        printf(\"pipe ended with error %d\\n\", (int)GetLastError());
        WaitForSingleObject(pi.hProcess, INFINITE);
        GetExitCodeProcess(pi.hProcess, &code);
        printf(\"child exit %d\\n\", (int)code);
        CloseHandle(pi.hProcess); CloseHandle(pi.hThread); CloseHandle(r);
    }
    exit(9);
}
"
  "C source compiled by the guest's tcc.exe in WIN32-SUBPROGRAMS: it reads stdin with fgets, scanf and
to its end, uses setjmp and atexit, and runs itself as a child, by _spawnv and by CreateProcess with
pipes for its standard handles; with another argument it ignores Ctrl-C for 1.5 s, then waits.")

(defun wine-console-files (directory)
  "Wine's cmd, find and hostname as (path . octets) in DIRECTORY."
  (mapcar (lambda (name) (cons (concatenate 'string directory name) (read-octets-file (wine-file name))))
          '("cmd.exe" "find.exe" "hostname.exe")))

(defun check-guest-lines (output &rest expected)
  "Check that OUTPUT, its CR LFs as line ends, has each of EXPECTED, showing its end when not."
  (let ((output (remove #\Return output)))
    (dolist (s expected)
      (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 4000)))))))

(defun guest-run-forms (runs)
  "Forms that call RUN-PROGRAM with each of RUNS, (label program . options), under :ROOT /w, and print
what it returned as \"LABEL values\"; then the frames in use."
  `((in-package "DJOS-CL-USER")
    (djos-system::load-warm-modules :verbose nil)
    ,@(mapcar (lambda (run)
                (destructuring-bind (label program . options) run
                  `(format t "~&~A ~S~%" ,label
                           (multiple-value-list
                            (handler-case (djos-system::run-program ,program :root "/w" ,@options)
                              (error (c) (format nil "~A" c)))))))
              runs)
    (format t "~&FRAMES ~D~%" (djos-system::pool-frames-used))))

(test win32-subprograms
  "D150: RUN-PROGRAM runs PE console programs as subprograms.  A program tcc.exe made on the target reads
its stdin from a stream, returns its exit code, and runs children of its own; its output is captured in a
string and its arguments keep their spaces and quotes; a PE file's octets run too; Wine's cmd.exe takes
commands from /c and from stdin, starts find and hostname, and redirects their output."
  (let ((output
          (boot-split
           (append
            (guest-run-forms
             `(("TCC" "/tcc/tcc.exe" :arguments '("-o" "C:\\t.exe" "C:\\t.c"))
               ("PARENT" "/t.exe" :input (make-string-input-stream (format nil "first line~%12 abc~%1 2~%3~%")))
               ("CMD-EXIT" "/windows/system32/cmd.exe" :arguments '("/c" "exit 7"))
               ("CMD-PIPE" "/windows/system32/cmd.exe" :arguments "/c type a.txt | find \"two\"")
               ("CMD-FOR" "/windows/system32/cmd.exe" :arguments "/c for %i in (1 2 3) do @echo item %i")
               ("CMD-REDIRECT" "/windows/system32/cmd.exe" :arguments "/c hostname > h.txt & echo from %OS% >> h.txt & type h.txt")
               ("CMD-STDIN" "/windows/system32/cmd.exe"
                            :input (make-string-input-stream (format nil "set X=5~%echo value %X%~%md sub~%cd sub~%cd~%exit 3~%")))
               ("ABSENT" "/windows/system32/nothing.exe")))
            '((let ((p (djos-system::run-program "/t.exe" :root "/w" :arguments '("wait") :wait nil)))
                (sleep 1/2)
                (djos-system::process-kill p 2)
                (sleep 1/2)
                (format t "~&IGNORED ~S~%" (djos-system::process-status p))
                (sleep 1)
                (djos-system::process-kill p 2)
                (djos-system::process-wait p)
                (format t "~&INTERRUPTED ~S ~S~%" (djos-system::process-status p) (djos-system::process/signal p)))
              (let ((s (make-string-output-stream)))
                (djos-system::run-program "/t.exe" :root "/w" :arguments '("child" "a b" "c\"d" "e\\") :output s)
                (format t "~&CAPTURED ~S~%" (get-output-stream-string s)))
              (format t "~&OCTETS ~S~%" (multiple-value-list (djos-system::run-program (djos-system::w-file-octets "/w/t.exe") :root "/w" :arguments '("child"))))))
           :extra-files (list* (cons "/w/t.c" (text-octets *win32-subprogram*))
                               (cons "/w/a.txt" (text-octets (format nil "one~C~%two apples~C~%" #\Return #\Return)))
                               (append (wine-console-files "/w/windows/system32/") (tcc-files)))
           :timeout 300)))
    (check-guest-lines
     output "TCC (0 NIL)" "not a terminal" "line: first line" "scanned 12 and abc" "sum 6, eof 1" "longjmp gave 7"
     "child of 3: [spawned]" "spawn exit 5" "child of 5: [two words] [q\"q] []" "child read through" "child read a pipe"
     "pipe ended with error 109" "child exit 5" (format nil "atexit first~%atexit last~%PARENT (9 NIL)")
     "CMD-EXIT (7 NIL)" (format nil "two apples~%CMD-PIPE (0 NIL)") (format nil "item 1~%item 2~%item 3~%CMD-FOR (0 NIL)")
     (format nil "DJOS~%from Windows_NT") "CMD-REDIRECT (0 NIL)" "value 5" "C:\\sub" "CMD-STDIN (3 NIL)" "ABSENT (\"File error"
     "FRAMES 0" "IGNORED :RUNNING" "INTERRUPTED :SIGNALED 2" "CAPTURED \"child of 5: [a b] [c\\\"d] [e\\\\]" "OCTETS (5 NIL)")
    (is (not (search "which DJOS lacks" output)) "~A" output)))

(defparameter *ripgrep*
  '(:url "https://github.com/BurntSushi/ripgrep/releases/download/15.1.0/ripgrep-15.1.0-x86_64-pc-windows-msvc.zip"
    :sha256 "124510b94b6baa3380d051fdf4650eaa80a302c876d611e9dba0b2e18d87493a" :member "ripgrep-15.1.0-x86_64-pc-windows-msvc/rg.exe")
  "ripgrep's official Windows build, a Rust program linked by Microsoft's linker with Microsoft's C runtime
inside: WIN32-RIPGREP runs it.")

(defun ripgrep-octets ()
  "rg.exe out of *RIPGREP*'s archive, fetched into build/ripgrep/."
  (let* ((dir (djos-build-file "build/ripgrep/15.1.0/")) (exe (merge-pathnames (getf *ripgrep* :member) dir)))
    (unless (probe-file exe)
      (uiop:run-program (list "tar" "-xf" (uiop:native-namestring (fetch-pinned-file (getf *ripgrep* :url) (getf *ripgrep* :sha256)
                                                                                     (merge-pathnames "ripgrep.zip" dir)))
                              "-C" (uiop:native-namestring dir) (getf *ripgrep* :member))
                        :error-output t))
    (read-octets-file exe)))

(test win32-ripgrep
  "D150: ripgrep's official x86_64-pc-windows-msvc build searches a directory tree and its stdin, with
exit codes 0 for a match and 1 for none.  1 GiB, since LOAD-WARM-MODULES keeps the initrd's rg.exe as a string, 34 MB."
  (let ((output
          (boot-split
           (guest-run-forms
            '(("VERSION" "/rg.exe" :arguments '("--version"))
              ("TREE" "/rg.exe" :arguments '("-n" "--sort" "path" "appl." "C:\\d"))
              ("STDIN" "/rg.exe" :arguments '("apple" "-") :input (make-string-input-stream (format nil "pear~%an apple~%")))
              ("NONE" "/rg.exe" :arguments '("nomatch" "C:\\d"))))
           :extra-files (list (cons "/w/rg.exe" (ripgrep-octets))
                              (cons "/w/d/a.txt" (text-octets (format nil "one~%two apples~%")))
                              (cons "/w/d/e/b.txt" (text-octets (format nil "apply~%x~%"))))
           :memory 1024 :timeout 300)))
    (check-guest-lines output "ripgrep 15.1.0" "VERSION (0 NIL)"
                       (format nil "C:\\d\\a.txt:2:two apples~%C:\\d\\e\\b.txt:1:apply~%TREE (0 NIL)")
                       (format nil "an apple~%STDIN (0 NIL)") "NONE (1 NIL)" "FRAMES 0")
    (is (not (search "ended: exception" output)) "~A" output)))

;;; ---- threads, exceptions and sockets (D151): the programs of clc-tests/win32/, whose build.bat makes them

(defun win32-script (path name)
  "The initrd file PATH that is the script programs/NAME.lisp after what the scripts share, win32-prelude.lisp."
  (flet ((text (name) (uiop:read-file-string
                       (asdf:system-relative-pathname "djos-clc" (format nil "programs/~A.lisp" name)))))
    (cons path (concatenate 'string (text "win32-prelude") (string #\Newline) (text name)))))

(defun win32-fixture-files (names &optional library?)
  "The programs NAMES of clc-tests/win32/ in /w/, for BOOT-SPLIT's :EXTRA-FILES; with LIBRARY? Microsoft's C++ library's
DLLs beside them, which this Windows has."
  (append (mapcar (lambda (name) (cons (format nil "/w/~A.exe" name) (read-octets-file (djos-build-file (format nil "clc-tests/win32/~A.exe" name))))) names)
          (and library? (mapcar (lambda (path) (cons (format nil "/w/~A" (file-namestring path)) (read-octets-file path))) (win32-library-files)))))

(defun win32-library-files ()
  "Microsoft's C++ library's DLLs on this machine, or NIL where it has not all of them."
  (let ((paths (mapcar (lambda (name) (probe-file (format nil "C:/Windows/System32/~A.dll" name))) '("vcruntime140" "vcruntime140_1" "msvcp140"))))
    (and (notany #'null paths) paths)))

(defparameter *win32-thread-lines*
  '("suspended waits 258" "critical section 2000, atomics 2000, codes 10" "_beginthreadex 11 12" "events 50" "semaphore 0 258 0 full 1"
    "mutex 258 then abandoned 128" "ordered 1234567, thread locals gone 8, mine 5" "readers together 1, left 0" "future 5050"
    "caught across threads" "timed out 1, in time 1" "address woke")
  "What threads.exe prints on Windows, but for its last line, whether the number of processors is known.")

(defparameter *win32-exception-text*
  (format nil "~{~A~%~}"
          '("  filter c0000005 1 10" "  finally, abnormal 1" "access violation handled" "  filter c0000094" "divide c0000094" "raised"
            "breakpoint 80000003" "illegal c000001d" "continued 9" "  vectored" "went on" "  ~thrower" "int 42" "  ~kept" "kept 43.5"
            "  ~thrower" "struct Error: error 7" "  ~kept" "kept 6" "  ~thrower" "something" "  ~kept" "rethrown 3" "  ~handler"
            "nested in 8" "from qsort" "  ~leaper" "longjmp 4" "many 19900" "out of range" "pointer 9"))
  "What exceptions.exe prints on Windows.")

(test win32-threads
  "D151: on four processors, a C++ program's threads: created suspended, critical sections, events, semaphores,
mutexes and their abandoning, thread-local objects and their destructors, shared mutexes, condition variables, a
packaged task, an exception carried from thread to thread, WaitOnAddress; three times, then ripgrep with four threads.
Then a program that ends, and is interrupted, while its other threads run, wait, fault and map memory."
  (let ((output (boot-split (append (guest-run-forms '(("ONE" "/threads.exe") ("TWO" "/threads.exe") ("THREE" "/threads.exe")
                                                       ("SEARCH" "/rg.exe" :arguments '("-j4" "-c" "--sort" "path" "needle" "C:\\d"))
                                                       ("ENDING" "/ending.exe")))
                                    '((let ((p (djos-system::run-program "/ending.exe" :root "/w" :arguments '("wait") :wait nil)))
                                        (sleep 1)
                                        (djos-system::process-kill p 2)
                                        (djos-system::process-wait p)
                                        (format t "~&KILLED ~S ~S~%" (djos-system::process-status p) (djos-system::process/signal p)))
                                      (sleep 1/2)
                                      (format t "~&LEFT ~D ~S ~D~%" (djos-system::pool-frames-used) djos-system::*w-ports*
                                              (length (djos-system::list-all-threads)))))
                            :extra-files (list* (cons "/w/rg.exe" (ripgrep-octets))
                                                (cons "/w/d/a.txt" (text-octets (format nil "needle~%hay~%needle~%")))
                                                (cons "/w/d/b.txt" (text-octets (format nil "hay~%needle~%")))
                                                (win32-fixture-files '("threads" "ending")))
                            :memory 1024 :qemu-arguments '("-smp" "4") :timeout 300)))
    (apply #'check-guest-lines output "ONE (21 NIL)" "TWO (21 NIL)" "THREE (21 NIL)" "processors 1"
           (format nil "C:\\d\\a.txt:2~%C:\\d\\b.txt:1~%SEARCH (0 NIL)") "FRAMES 0"
           (format nil "spun 1~%ENDING (4 NIL)") "KILLED :SIGNALED 2" "LEFT 0 NIL 1" *win32-thread-lines*)))

(test win32-exceptions
  "D151: structured exceptions (filters, __finally, going on after a fault, a vectored handler, nested ones), C++
exceptions, setjmp and longjmp; and what ends a program: a fault nobody handles, an unhandled-exception filter,
terminate and its handler."
  (let ((output (boot-split (guest-run-forms '(("ALL" "/exceptions.exe") ("FAULT" "/exceptions.exe" :arguments '("a")) ("CODE" "/exceptions.exe" :arguments '("c"))
                                               ("FILTER" "/exceptions.exe" :arguments '("f")) ("TERMINATE" "/exceptions.exe" :arguments '("t"))))
                            :extra-files (win32-fixture-files '("exceptions")) :timeout 300)))
    (check-guest-lines output (format nil "~AALL (22 NIL)" *win32-exception-text*) "(writing 20) was not handled" "FAULT (3221225477 NIL)"
                       "CODE (3 NIL)" (format nil "unhandled c0000005~%FILTER (3221225477 NIL)") (format nil "terminate: error 2~%TERMINATE (5 NIL)")
                       "FRAMES 0")))

(test win32-c++-library
  "D151: the same programs linked with Microsoft's C++ library in DLLs, taken from this Windows; C++ streams."
  (if (null (win32-library-files))
      (skip "Microsoft's C++ library is not on this machine")
      (let ((output (boot-split (guest-run-forms '(("THREADS" "/threads-md.exe") ("EXCEPTIONS" "/exceptions-md.exe") ("STREAMS" "/network-md.exe")))
                                :extra-files (win32-fixture-files '("threads-md" "exceptions-md" "network-md") t) :timeout 300)))
        (apply #'check-guest-lines output "THREADS (21 NIL)" (format nil "~AEXCEPTIONS (22 NIL)" *win32-exception-text*)
               (format nil "streams 3.142 ff     w 12.5 word~%STREAMS (9 NIL)") "FRAMES 0" *win32-thread-lines*))))

(test win32-sockets
  "D151: without a network, a program's sockets to itself: streams and datagrams, blocking and not, select, WSAPoll,
event objects, peeking, time limits, names and addresses.  Each check prints ok."
  (let ((output (boot-split (guest-run-forms '(("SOCKETS" "/sockets.exe"))) :extra-files (win32-fixture-files '("sockets")) :timeout 300)))
    (check-guest-lines output "0 olleh, 1 olleh, 200000" "udp back ok" "localhost ok" (format nil "cleanup 0~%SOCKETS (23 NIL)") "FRAMES 0")))

(defun serve-reversed (listener connections)
  "Take CONNECTIONS connections on LISTENER, one after another, and answer each line reversed until the peer ends."
  (dotimes (k connections)
    (let* ((socket (funcall (sock "SOCKET-ACCEPT") listener))
           (stream (funcall (sock "SOCKET-MAKE-STREAM") socket :input t :output t :buffering :full :external-format :latin-1)))
      (unwind-protect (do ((line (read-line stream nil) (read-line stream nil))) ((null line))
                        (write-line (reverse line) stream)
                        (finish-output stream))
        (ignore-errors (funcall (sock "SOCKET-CLOSE") socket))))))

(defun ask-capitals (port)
  "Connect to PORT of 127.0.0.1 until the guest's program answers there: its answers to two lines."
  (let next ((tries 600))
    (when (plusp tries)
      (let ((socket (make-instance (sock "INET-SOCKET") :type :stream :protocol :tcp)))
        (or (unwind-protect
                 (ignore-errors
                  (funcall (sock "SOCKET-CONNECT") socket #(127 0 0 1) port)
                  (let ((stream (funcall (sock "SOCKET-MAKE-STREAM") socket :input t :output t :external-format :latin-1)))
                    (mapcar (lambda (line) (write-line line stream) (finish-output stream) (read-line stream))
                            '("one" "Two words"))))
              (ignore-errors (funcall (sock "SOCKET-CLOSE") socket)))
            (progn (sleep 1/2) (next (1- tries))))))))

(test win32-network
  "D151: a program's sockets over the network: a client of a server on the host (blocking and not, 100,000 octets both
ways at once, the end, a port nobody listens on), and a server that the host connects to through QEMU."
  (require :sb-bsd-sockets)
  (let ((listener (make-instance (sock "INET-SOCKET") :type :stream :protocol :tcp)) (forwarded (unused-tcp-port)))
    (funcall (sock "SOCKET-BIND") listener #(127 0 0 1) 0)
    (funcall (sock "SOCKET-LISTEN") listener 4)
    (let* ((port (nth-value 1 (funcall (sock "SOCKET-NAME") listener)))
           (server (sb-thread:make-thread (lambda () (ignore-errors (serve-reversed listener 2))) :name "win32-network server"))
           (client (sb-thread:make-thread (lambda () (ask-capitals forwarded)) :name "win32-network client"))
           (output (boot-split (cons '(djos-system::network-start)
                                     (guest-run-forms `(("CLIENT" "/network.exe" :arguments '("client" "10.0.2.2" ,(princ-to-string port)))
                                                        ("SERVER" "/network.exe" :arguments '("server" "7000")))))
                               :extra-files (win32-fixture-files '("network"))
                               :qemu-arguments (list "-netdev" (format nil "user,id=net0,hostfwd=tcp:127.0.0.1:~D-:7000" forwarded)
                                                     "-device" "virtio-net-pci,netdev=net0,disable-legacy=on")
                               :timeout 300)))
      (check-guest-lines output (format nil "address 0~%connect 0~%answer olleh~%big 100001 yxx~%end 0~%nonblocking -1 10035 select 1~%poll 1 niaga~%refused -1 1~%CLIENT (0 NIL)")
                         (format nil "bind 0 listen 0~%accepted 1~%served 2~%SERVER (2 NIL)"))
      (is (equal (sb-thread:join-thread client :default nil :timeout 60) '("ONE" "TWO WORDS")))
      (funcall (sock "SOCKET-CLOSE") listener)
      (sb-thread:join-thread server :default nil :timeout 5))))

;;; ---- asynchronous I/O, the thread pool, named objects and Windows' own TLS (D152)

(test win32-async
  "D152: completion ports, AcceptEx/ConnectEx/WSARecv/WSASend over a port, skipping the port on success, cancelling,
an overlapped named pipe, ReadFileEx and alertable sleeps, user APCs, a waitable timer's routine, overlapped files,
the thread pool's work, timers, waits and I/O, timer queues, registered waits, and named events, mutexes and
semaphores shared with a child process.  Each check prints ok, as on Windows."
  (let ((output (boot-split (guest-run-forms '(("ASYNC" "/async.exe")))
                            :extra-files (win32-fixture-files '("async")) :qemu-arguments '("-smp" "2") :timeout 300)))
    (check-guest-lines output "port ok" "child 7" "ASYNC (31 NIL)" "FRAMES 0")
    (is (not (search "FAILED" output)) "~A" output)
    (is (= 54 (count-matches " ok" output)) "~A" output)))

(defun count-matches (pattern text)
  "How many times PATTERN occurs in TEXT."
  (do ((at (search pattern text) (search pattern text :start2 (1+ at))) (n 0 (1+ n))) ((null at) n)))

(defun go-windows-octets (name)
  "The Go program programs/NAME/ built for Windows (amd64) into build/go/NAME.exe, again when its source is newer."
  (let ((source (djos-build-file (format nil "programs/~A/main.go" name)))
        (binary (djos-build-file (format nil "build/go/~A.exe" name))))
    (unless (and (probe-file binary) (>= (file-write-date binary) (file-write-date source)))
      (let ((go (go-toolchain)) (cache (djos-build-file "build/go/cache/")))
        (ensure-directories-exist cache)
        (let ((process (sb-ext:run-program
                        (uiop:native-namestring go)
                        (list "build" "-trimpath" "-buildvcs=false" "-ldflags=-s" "-o" (uiop:native-namestring binary) ".")
                        :directory (uiop:native-namestring (djos-build-file (format nil "programs/~A/" name)))
                        :environment (append (list "GOOS=windows" "GOARCH=amd64" "CGO_ENABLED=0" "GOTOOLCHAIN=local"
                                                   "GOFLAGS=" "GOWORK=off"
                                                   (format nil "GOCACHE=~A" (uiop:native-namestring cache)))
                                             (remove-if (lambda (v) (and (> (length v) 2) (string-equal "GO" v :end2 2)))
                                                        (sb-ext:posix-environ)))
                        :output *standard-output* :error *standard-output* :search nil)))
          (unless (eql 0 (sb-ext:process-exit-code process))
            (error "go build failed (~S)." (sb-ext:process-exit-code process))))))
    (read-octets-file binary)))

(defun host-openssl ()
  "The host's openssl.exe (Git's, or one on the PATH), or NIL."
  (or (find-if #'probe-file '("C:/Program Files/Git/mingw64/bin/openssl.exe" "C:/Program Files/Git/usr/bin/openssl.exe"))
      (ignore-errors (string-trim '(#\Return #\Newline) (uiop:run-program '("where" "openssl") :output :string)))))

(defun w-after-warm-load (forms run-forms)
  "RUN-FORMS, GUEST-RUN-FORMS' result, with FORMS after its warm load, where the initrd's files are installed."
  (destructuring-bind (in-package warm-load &rest rest) run-forms
    (append (list in-package warm-load) forms rest)))

(defun make-test-pki (openssl directory)
  "Make in DIRECTORY, with OPENSSL, a test CA and a server certificate for localhost and 127.0.0.1 it signed, for an RSA
key and a P-256 key: ca-rsa.pem leaf-rsa.pem leaf-rsa.key, ca-ec.pem leaf-ec.pem leaf-ec.key."
  (flet ((openssl-run (&rest arguments)
           (uiop:run-program (cons openssl arguments) :directory (uiop:native-namestring directory) :output nil :error-output nil)))
    (with-open-file (out (merge-pathnames "ext.cnf" directory) :direction :output :if-exists :supersede)
      (format out "subjectAltName=DNS:localhost,IP:127.0.0.1~%basicConstraints=CA:false~%"))
    (dolist (kind '("rsa" "ec"))
      (let ((key (if (string= kind "rsa") '("-newkey" "rsa:2048") '("-newkey" "ec" "-pkeyopt" "ec_paramgen_curve:P-256"))))
        (apply #'openssl-run "req" "-x509" (append key (list "-nodes" "-keyout" (format nil "ca-~A.key" kind) "-out" (format nil "ca-~A.pem" kind)
                                                    "-days" "3650" "-subj" (format nil "/CN=Test CA ~A" kind)
                                                    "-addext" "basicConstraints=critical,CA:true" "-addext" "keyUsage=keyCertSign")))
        (apply #'openssl-run "req" (append key (list "-nodes" "-keyout" (format nil "leaf-~A.key" kind) "-out" (format nil "leaf-~A.csr" kind)
                                             "-subj" "/CN=localhost")))
        (openssl-run "x509" "-req" "-in" (format nil "leaf-~A.csr" kind) "-CA" (format nil "ca-~A.pem" kind) "-CAkey" (format nil "ca-~A.key" kind)
             "-CAcreateserial" "-out" (format nil "leaf-~A.pem" kind) "-days" "365" "-extfile" "ext.cnf")))))

(test win32-tls
  "D152: Windows' own TLS against OpenSSL's s_server on the host: tls.exe through Schannel (TLS 1.3 with an RSA
certificate, TLS 1.2 with an ECDSA one: the handshake, the server's certificate and CRYPT32's chain and policy, a
wrong name refused, Encrypt- and DecryptMessage, close_notify); a Go program's HTTPS, whose certificate Go checks with
CRYPT32's chains; and this Windows' curl.exe, which uses Schannel."
  (let ((openssl (host-openssl)))
    (if (null openssl)
        (skip "no openssl on the host")
        (let* ((directory (merge-pathnames (format nil "djos-pki-~36R/" (random (expt 36 8) (make-random-state t))) (uiop:temporary-directory)))
               (ports (list (unused-tcp-port) (unused-tcp-port)))
               (servers '()))
          (ensure-directories-exist directory)
          (make-test-pki openssl directory)
          (unwind-protect
               (progn
                 (mapc (lambda (port server)
                         (destructuring-bind (kind . options) server
                           (push (uiop:launch-program (list* openssl "s_server" "-accept" (princ-to-string port) "-www"
                                                             "-cert" (format nil "leaf-~A.pem" kind) "-key" (format nil "leaf-~A.key" kind) options)
                                                      :directory (uiop:native-namestring directory) :output nil :error-output nil :input :stream)
                                 servers)))
                       ports '(("rsa") ("ec" "-tls1_2")))
                 (sleep 1)
                 (let* ((curl (probe-file "C:/Windows/System32/curl.exe"))
                        (output (boot-split
                                 ;; after GUEST-RUN-FORMS' first two, which install the initrd's files
                                 (w-after-warm-load
                                  `((djos-system::network-start)
                                    (djos-system::trust-certificates (map (quote string) (function code-char) (djos-system::w-file-octets "/w/ca-rsa.pem")))
                                    (format t "~&ROOTS ~D~%" (djos-system::trust-certificates (map (quote string) (function code-char) (djos-system::w-file-octets "/w/ca-ec.pem")))))
                                         (guest-run-forms
                                          `(("TLS13" "/tls.exe" :arguments '("10.0.2.2" ,(princ-to-string (first ports)) "localhost"))
                                            ("TLS12" "/tls.exe" :arguments '("10.0.2.2" ,(princ-to-string (second ports)) "localhost" "tls12"))
                                            ("GO" "/go-net.exe" :arguments '(,(format nil "10.0.2.2:~D" (first ports))))
                                            ,@(when curl
                                                `(("CURL" "/curl.exe" :arguments '("-sS" "--ssl-no-revoke" "--resolve" ,(format nil "localhost:~D:10.0.2.2" (first ports))
                                                                                    ,(format nil "https://localhost:~D/" (first ports))))
                                                  ("CURL-NAME" "/curl.exe" :arguments '("-sS" "--resolve" ,(format nil "wrong:~D:10.0.2.2" (first ports))
                                                                                         ,(format nil "https://wrong:~D/" (first ports)))))))))
                                 :extra-files (append (win32-fixture-files '("tls"))
                                                      (list (cons "/w/go-net.exe" (go-windows-octets "go-net"))
                                                            (cons "/w/ca-rsa.pem" (read-octets-file (merge-pathnames "ca-rsa.pem" directory)))
                                                            (cons "/w/ca-ec.pem" (read-octets-file (merge-pathnames "ca-ec.pem" directory))))
                                                      (when curl (list (cons "/w/curl.exe" (read-octets-file curl)))))
                                 :memory 2048 :qemu-arguments *qemu-network-arguments* :timeout 400)))
                   (check-guest-lines output "ROOTS 2"
                                      (format nil "protocol TLS 1.3~%protocol ok") "issuer Test CA rsa" "policy other.example: 800B010F"
                                      (format nil "passed 17~%TLS13 (17 NIL)")
                                      (format nil "protocol TLS 1.2~%protocol ok") "issuer Test CA ec" (format nil "passed 17~%TLS12 (17 NIL)")
                                      (format nil "udp: datagram~%https localhost: 200 ok true localhost true~%https wrong.example: true~%GO (29 NIL)"))
                   (when curl
                     (check-guest-lines output "Ciphers supported in s_server binary" "CURL (0 NIL)" "SEC_E_WRONG_PRINCIPAL")
                     (is (search "CURL-NAME (60 NIL)" output) "~A" output))
                   (is (not (search "FAILED" output)) "~A" output)))
            (dolist (server servers) (ignore-errors (uiop:terminate-process server :urgent t)))
            (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))))
