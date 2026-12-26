;;; -*- mode: lisp; -*-
;;; Win32 programs on the target: ring 3, tcc, winemine and the mouse (D122-D124).
;;; Part of the program tests begun in clc-programs.lisp.  The Win32 tests go on in clc-programs-win32-NAME.lisp:
;;;   processes  console programs, threads, exceptions, sockets, asynchronous I/O and TLS
;;;   libraries  DLLs called through CFFI, forwarded exports
;;;   messages   window procedures called back, message waits
;;;   windows    painting, stacking, activation, the keyboard, owned windows
;;;   fonts      drawing and fonts, and the font files other tests use
;;;   controls   dialogs, controls and the programs made of them
;;;   ole        storage, property sets and the clipboard

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

;;; ---- Win32 programs in ring 3 (D122)

(defun win32-ring3-lap ()
  "The ring-3 code of the Win32 personality (clc-runtime/win32.lisp), which runs in the program's
address space at the system image's base, Microsoft x64 convention.  START is the first thread's
first instruction (RSP 16-byte aligned): it calls each entry of the start table (function, RCX,
RDX, R8; the TLS callbacks and DllMain of each module with DLL_PROCESS_ATTACH), and at the entry
whose function is 0 calls the program's entry point (the entry's second word) with the PEB (third)
and passes its result to ExitProcess (fourth).  INITTERM is msvcrt's _initterm: it calls every
function pointer that is not 0 in [RCX, RDX).  QSORT is qsort(base, count, size, compare), an
insertion sort swapping elements byte by byte: both call the program back, which a system call
cannot."
  `((:label :start)
    (sub :rsp 32)
    (mov :rbx ,(+ #x7FF000000000 #x10000))   ; the start table: the system image's data page
    (:label :start-next)
    (mov :rax (@ :rbx))
    (test :rax :rax)
    (je :start-main)
    (mov :rcx (@ (+ :rbx 8)))
    (mov :rdx (@ (+ :rbx 16)))
    (mov :r8 (@ (+ :rbx 24)))
    (add :rbx 32)
    (call :rax)
    (jmp :start-next)
    (:label :start-main)
    (mov :rax (@ (+ :rbx 8)))
    (mov :rcx (@ (+ :rbx 16)))
    (call :rax)
    (mov :ecx :eax)
    (mov :rax (@ (+ :rbx 24)))
    (call :rax)
    (:label :start-stop)
    (jmp :start-stop)
    (:label :initterm)
    (push :rbx)
    (push :rsi)
    (sub :rsp 40)
    (mov :rbx :rcx)
    (mov :rsi :rdx)
    (:label :initterm-next)
    (cmp :rbx :rsi)
    (jae :initterm-done)
    (mov :rax (@ :rbx))
    (test :rax :rax)
    (je :initterm-skip)
    (call :rax)
    (:label :initterm-skip)
    (add :rbx 8)
    (jmp :initterm-next)
    (:label :initterm-done)
    (add :rsp 40)
    (pop :rsi)
    (pop :rbx)
    (ret)
    (:label :qsort)
    (push :rbx)
    (push :rsi)
    (push :rdi)
    (push :r12)
    (push :r13)
    (push :r14)
    (push :r15)
    (sub :rsp 32)
    (mov :r12 :rcx)                          ; base
    (mov :r13 :rdx)                          ; count
    (mov :r14 :r8)                           ; size
    (mov :r15 :r9)                           ; compare
    (mov :ebx 1)                             ; i
    (:label :qsort-outer)
    (cmp :rbx :r13)
    (jae :qsort-done)
    (mov :rsi :rbx)                          ; j
    (:label :qsort-inner)
    (test :rsi :rsi)
    (je :qsort-next)
    (mov :rax :rsi)
    (sub :rax 1)
    (imul :rax :r14)
    (lea :rdi (@ (+ :r12 :rax)))             ; element j-1
    (mov :rcx :rdi)
    (lea :rdx (@ (+ :rdi :r14)))             ; element j
    (call :r15)
    (test :eax :eax)
    (jle :qsort-next)
    (lea :r10 (@ (+ :rdi :r14)))
    (mov :r11 :r14)
    (:label :qsort-swap)
    (mov :al (@ :rdi))
    (mov :cl (@ :r10))
    (mov (@ :rdi) :cl)
    (mov (@ :r10) :al)
    (add :rdi 1)
    (add :r10 1)
    (sub :r11 1)
    (jne :qsort-swap)
    (sub :rsi 1)
    (jmp :qsort-inner)
    (:label :qsort-next)
    (add :rbx 1)
    (jmp :qsort-outer)
    (:label :qsort-done)
    (add :rsp 32)
    (pop :r15)
    (pop :r14)
    (pop :r13)
    (pop :r12)
    (pop :rdi)
    (pop :rsi)
    (pop :rbx)
    (ret)
    ;; CALLBACK-ENTRY (D123): the stubs of the functions that may call the program back jump here
    ;; with the call as it came (RAX the index, R10 RDX R8 R9 and the stack its arguments).  While
    ;; the system call's answer has R10 = 1, it calls RAX with RCX RDX R8 R9 (a window procedure,
    ;; say) and passes its result in R10 to system call #xFFFF, whose answer is the next step; R10 =
    ;; 0 returns RAX to the caller.
    (:label :callback-entry)
    (syscall)
    (:label :callback-check)
    (test :r10 :r10)
    (je :callback-done)
    (sub :rsp 40)
    (call :rax)
    (add :rsp 40)
    (mov :r10 :rax)
    (mov :eax #xFFFF)
    (syscall)
    (jmp :callback-check)
    (:label :callback-done)
    (ret)))

(defun win32-ring3-bytes ()
  "WIN32-RING3-LAP assembled: its octets as a list, and (label . offset) of START, INITTERM, QSORT
and CALLBACK-ENTRY."
  (multiple-value-bind (octets labels) (lap:assemble (win32-ring3-lap) :origin 0)
    (values (coerce octets 'list)
            (mapcar (lambda (l) (cons l (let ((v (if (hash-table-p labels) (gethash l labels) (cdr (assoc l labels))))) v)))
                    '(:start :start-next :initterm :qsort :callback-entry)))))

(test (win32-ring3-golden-bytes :suite clc)
  "D122: the Win32 personality's ring-3 code in clc-runtime/win32.lisp (+W-RING3-CODE+, and its
entries) is what WIN32-RING3-LAP assembles to."
  (flet ((table (name)
           "The value of the runtime's DEFPARAMETER NAME."
           (second (third (find-if (lambda (form)
                                     (and (consp form) (eq (first form) 'defparameter) (string= (symbol-name (second form)) name)))
                                   (runtime-file-forms "win32"))))))
    (multiple-value-bind (octets entries) (win32-ring3-bytes)
      (is (equal (table "+W-RING3-CODE+") octets))
      (is (equal (table "+W-RING3-ENTRIES+") entries)))))

(defparameter *tcc*
  '(:url "https://download.savannah.gnu.org/releases/tinycc/tcc-0.9.27-win64-bin.zip"
    :sha256 "34a721949a2583fdff725312da092fa0f5f1f284b702e6f811c6954714faabb2")
  "Tiny C Compiler 0.9.27, the official win64 binary release (tcc.exe, libtcc.dll, its headers and
libraries), which D122's test runs as a Win32 program.")

(defun tcc-directory ()
  "The tcc tree of *TCC*'s archive, fetched into build/tcc/ with the host's curl (checked against
its SHA-256 every time) and unpacked once with the host's tar."
  (let* ((dir (djos-build-file "build/tcc/"))
         (zip (merge-pathnames "tcc-0.9.27-win64-bin.zip" dir))
         (tree (merge-pathnames "extract/tcc/" dir)))
    (unless (probe-file zip)
      (ensure-directories-exist zip)
      (uiop:run-program (list "curl" "-sSfL" "--max-time" "120" "-o" (uiop:native-namestring zip) (getf *tcc* :url))
                        :error-output t))
    (let ((sha (sha256-hex (read-octets-file zip))))
      (unless (string= sha (getf *tcc* :sha256))
        (delete-file zip)
        (error "~A has SHA-256 ~A; the pin says ~A." zip sha (getf *tcc* :sha256))))
    (unless (probe-file (merge-pathnames "tcc.exe" tree))
      (ensure-directories-exist (merge-pathnames "extract/" dir))
      (uiop:run-program (list "tar" "-xf" (uiop:native-namestring zip)
                              "-C" (uiop:native-namestring (merge-pathnames "extract/" dir)))
                        :error-output t))
    tree))

(defun tcc-files ()
  "The tcc tree's files as extra files under /w/tcc/, their names in lower case (libtcc lowers the
path it finds itself at): tcc.exe, libtcc.dll, include/ and lib/."
  (let* ((tree (tcc-directory)) (root (namestring tree)))
    (mapcan (lambda (file)
              (let ((name (substitute #\/ #\\ (subseq (namestring file) (length root)))))
                (when (and (pathname-name file)
                           (or (member name '("tcc.exe" "libtcc.dll") :test #'string=)
                               (eql 0 (search "include/" name)) (eql 0 (search "lib/" name))))
                  (list (cons (concatenate 'string "/w/tcc/" (string-downcase name))
                              (read-octets-file file))))))
            (directory (merge-pathnames "**/*.*" tree)))))

(defparameter *tcc-hello*
  "#include <stdio.h>
#include <string.h>
#include <stdlib.h>

static int compare(const void *a, const void *b) { return *(const int *)a - *(const int *)b; }

int main(int argc, char **argv) {
    int v[] = {5, 3, 9, 1, 7};
    char buffer[64];
    int i;
    qsort(v, 5, sizeof v[0], compare);
    sprintf(buffer, \"%d %d %d %d %d\", v[0], v[1], v[2], v[3], v[4]);
    printf(\"hello from tcc: argc %d, sorted %s, %.3f, %s\\n\", argc, buffer, 2.0 / 3, argv[argc - 1]);
    return 42;
}
"
  "C source supplied to the guest's Win32 tcc.exe by TCC-PROGRAM.  The test runs the
resulting executable on DJOS as a separate check of the compiler's output.")

(test tcc-program
  "D122: tcc.exe, the Tiny C Compiler's official Win32 x64 build (MinGW's CRT, TLS, libtcc.dll),
runs in ring 3 on DJOS's Win32 personality: tcc -v prints its version; tcc -run compiles a C
program in memory (headers and libtcc1-64.a from C:\\tcc, msvcrt resolved with LoadLibraryA and
GetProcAddress, the code made executable with VirtualProtect) and runs it, qsort calling back into
it; tcc -o writes a PE executable to the volume, which DJOS then runs as a Win32 program too."
  (let ((output
          (boot-split
           `((in-package "DJOS-CL-USER")
             (djos-system::load-warm-modules :verbose nil)
             (djos-system::write-file-bytes "/w/hello.c" (map '(vector (unsigned-byte 8)) #'char-code ,*tcc-hello*))
             (flet ((tcc (&rest arguments)
                      (let ((code (handler-case (djos-system::run-windows-program "C:\\tcc\\tcc.exe" :arguments arguments :root "/w")
                                    (error (c) (format t "~&TCC-ERROR ~A~%" c) :error))))
                        (format t "~&TCC-EXIT ~S~%" code))))
               (tcc "-v")
               (tcc "-run" "C:\\hello.c" "world")
               (tcc "-o" "C:\\hello.exe" "C:\\hello.c")
               (format t "~&TCC-HELLO-EXE ~S~%" (probe-file "/w/hello.exe"))
               (format t "~&TCC-EXIT ~S~%"
                       (handler-case (djos-system::run-windows-program "C:\\hello.exe" :arguments '("again") :root "/w")
                         (error (c) (format t "~&TCC-ERROR ~A~%" c) :error)))
               (format t "~&TCC-FRAMES ~D~%" (djos-system::pool-frames-used))))
           :extra-files (tcc-files)
           :timeout 600)))
    ;; the programs' own lines, for the log
    (dolist (line (text-lines output))
      (when (or (search "tcc" line) (search "TCC-" line)) (format t "~&  ~A~%" line)))
    (flet ((has (line)
             "Require LINE in the log of compilation and guest executable runs."
             (is (search line output) "missing ~S in:~%~A" line output)))
      (has "tcc version 0.9.27 (x86_64 Windows)")
      (has "hello from tcc: argc 2, sorted 1 3 5 7 9, 0.667, world")
      (has "TCC-EXIT 42")
      (has "TCC-HELLO-EXE #P\"/w/hello.exe\"")
      (has "hello from tcc: argc 2, sorted 1 3 5 7 9, 0.667, again")
      (is (not (search "TCC-ERROR" output)) "~A" output))))

(defparameter *wine*
  '(:url "https://deb.debian.org/debian/pool/main/w/wine/libwine_8.0~repack-4_amd64.deb"
    :sha256 "512b715f32fccf2ebec2b63f23d9d83394d30e27cc5570a8ef92c5d3627ef305"
    :directory "./usr/lib/x86_64-linux-gnu/wine/x86_64-windows/"
    :programs (("winemine.exe" . "21e69100b4be9df99b877a75609f0222954349a98d3f43368117ecabdb434a13")
               ("cmd.exe" . "13234866089d6b12b956577a4d1a63b5407b193d3be8b98bebcd288cffcbe6cd")
               ("find.exe" . "d9ae71194428db86b5c4f1e34dfcf751cd717c2882c18645b2403e9a1b22a857")
               ("hostname.exe" . "2ae747136c343b3e8f677ff6ddaf94e955390448c6460a88759be7f3dd35efdb")))
  "Debian's libwine 8.0~repack-4 for amd64, whose Windows half holds Wine's PE builds; D123's test
runs its winemine.exe (Wine's Minesweeper, a GUI program) as a Win32 program, and D150's its console
programs.")

(defun check-pinned-file (file sha)
  "Delete FILE and signal an error if its SHA-256 differs from the pinned SHA; else return FILE."
  (let ((actual (sha256-hex (read-octets-file file))))
    (unless (string= actual sha)
      (delete-file file)
      (error "~A has SHA-256 ~A; the pin says ~A." file actual sha))
    file))

(defun fetch-pinned-file (url sha file)
  "FILE, fetched from URL with the host's curl when it is not there, checked against its SHA-256."
  (unless (probe-file file)
    (ensure-directories-exist file)
    (uiop:run-program (list "curl" "-sSfL" "--max-time" "900" "-o" (uiop:native-namestring file) url) :error-output t))
  (check-pinned-file file sha))

(defun wine-file (name)
  "The program NAME (\"cmd.exe\") out of *WINE*'s package: the package fetched into
build/wine/8.0-repack-4/, checked against its SHA-256, and the program taken out once with the
host's tar (which reads the ar archive and the xz tarball inside); the program is checked against its
SHA-256 too."
  (let* ((dir (djos-build-file "build/wine/8.0-repack-4/"))
         (exe (merge-pathnames name dir))
         (member (concatenate 'string (getf *wine* :directory) name))
         ;; its own: two test processes may take programs out at once
         (work (merge-pathnames (format nil "extract-~36R/" (random (expt 36 8) (make-random-state t))) dir)))
    (flet ((tar (archive wanted)
             "Extract WANTED from ARCHIVE into WORK."
             (uiop:run-program (list "tar" "-xf" (uiop:native-namestring archive) "-C" (uiop:native-namestring work) wanted)
                               :error-output t)))
      (unless (probe-file exe)
        (let ((deb (fetch-pinned-file (getf *wine* :url) (getf *wine* :sha256) (merge-pathnames "libwine.deb" dir))))
          (ensure-directories-exist work)
          (tar deb "data.tar.xz")
          (tar (merge-pathnames "data.tar.xz" work) member)
          (rename-file (merge-pathnames (subseq member 2) work) exe)
          (uiop:delete-directory-tree work :validate t)))
      (check-pinned-file exe (cdr (assoc name (getf *wine* :programs) :test #'string=))))))

(defun winemine-file ()
  "winemine.exe out of *WINE*'s package."
  (wine-file "winemine.exe"))

(defparameter *winemine-forms*
  '((in-package "DJOS-CL-USER")
    (djos-system::load-warm-modules :verbose nil)
    (djos-system::set-framebuffer-mode 640 480 (djos-system::framebuffer))
    ;; where the window's client area goes: its title on the screen's 8x16 text grid
    (djos-system::win32-registry-set "HKCU\\Software\\Microsoft\\WinMine" "Xpos" 248)
    (djos-system::win32-registry-set "HKCU\\Software\\Microsoft\\WinMine" "Ypos" 148)
    (defun winemine-client ()
      (fourth (first (djos-system::win32-windows))))
    (defun winemine-bitmap (process width height)
      (let ((found nil))
        (maphash (lambda (h object)
                   (declare (ignore h))
                   (when (and (djos-system::w-bitmap? object)
                              (= (djos-system::w-bitmap/width object) width)
                              (= (djos-system::w-bitmap/height object) height))
                     (setq found object)))
                 (djos-system::w-gui/handles (djos-system::win32/gui (djos-system::process/win32 process))))
        found))
    (defun winemine-tile (bitmap size x y)
      ;; which SIZE x SIZE tile of BITMAP the screen shows at X, Y, or NIL
      (let ((pixels (djos-system::canvas/pixels djos-system::*w-screen*))
            (width (djos-system::canvas/width djos-system::*w-screen*))
            (tiles (djos-system::w-bitmap/pixels bitmap))
            (bw (djos-system::w-bitmap/width bitmap)))
        (dotimes (tile (floor (djos-system::w-bitmap/height bitmap) size) nil)
          (when (dotimes (row size t)
                  (unless (dotimes (i (* 4 bw) t)
                            (unless (= (aref pixels (+ (* 4 (+ (* (+ y row) width) x)) i))
                                       (aref tiles (+ (* 4 bw (+ (* tile size) row)) i)))
                              (return nil)))
                    (return nil)))
            (return tile)))))
    (defun winemine-board (process)
      (let ((mines (winemine-bitmap process 16 256)) (client (winemine-client)))
        (mapcar (lambda (row)
                  (map 'string
                       (lambda (column)
                         (let ((tile (winemine-tile mines 16 (+ (first client) 5 (* 16 column))
                                                    (+ (second client) 33 (* 16 row)))))
                           (if tile (char ".12345678#F?*XMq" tile) #\~)))
                       '(0 1 2 3 4 5 6 7 8)))
                '(0 1 2 3 4 5 6 7 8))))
    (defun winemine-face (process)
      (winemine-tile (winemine-bitmap process 24 120) 24 (+ (first (winemine-client)) 65) (+ (second (winemine-client)) 5)))
    (defun winemine-cell (column row)
      (list (+ (first (winemine-client)) 5 (* 16 column) 8) (+ (second (winemine-client)) 33 (* 16 row) 8)))
    (defun winemine-sum ()
      ;; the mine field's pixels as the host's screendump has them
      (let ((client (winemine-client)) (sum 0))
        (dotimes (y 144 sum)
          (dotimes (x 144)
            (let ((p (djos-system::canvas-pixel djos-system::*w-screen* (+ (first client) 5 x) (+ (second client) 33 y))))
              (setq sum (mod (+ (* sum 31) (logand p #xFFFFFF)) 4294967296)))))))
    (defun winemine-show (label process)
      (format t "~&~A FACE ~S~%" label (winemine-face process))
      (dolist (line (winemine-board process)) (format t "~&~A |~A|~%" label line)))
    (let ((p (handler-case (djos-system::run-windows-program "C:\\winemine.exe" :root "/w" :wait nil)
               (error (c) (format t "~&WINEMINE-ERROR ~A~%" c) nil))))
      (when p
        (format t "~&IDLE ~S~%" (djos-system::win32-wait-idle p :timeout 60))
        (format t "~&WINDOWS ~S~%" (djos-system::win32-windows))
        (winemine-show "START" p)
        ;; the first click never finds a mine
        (apply #'djos-system::win32-click (winemine-cell 4 4))
        (djos-system::win32-wait-idle p)
        (winemine-show "CLICKED" p)
        ;; the mouse's pointer out of the mine field (D124)
        (djos-system::set-canvas-cursor djos-system::*w-screen* 0 0)
        (sleep 0.3)
        (format t "~&SUM ~D~%" (winemine-sum))
        (format t "~&SHOT 1~%")
        (sleep 3)
        ;; a flag on the first covered cell
        (let* ((board (winemine-board p))
               (row (position-if (lambda (line) (find #\# line)) board))
               (column (and row (position #\# (nth row board)))))
          (when row
            (apply #'djos-system::win32-click (append (winemine-cell column row) '(:button :right)))
            (djos-system::win32-wait-idle p)
            (format t "~&FLAGGED ~S~%" (char (nth row (winemine-board p)) column))))
        ;; F2: the accelerator for a new game
        (djos-system::win32-key #x71)
        (djos-system::win32-wait-idle p)
        (winemine-show "NEW" p)
        ;; the close box
        (let ((window (first (djos-system::win32-windows))))
          (djos-system::win32-click (- (third (fourth window)) 10) (+ (second (third window)) 3 8)))
        (djos-system::process-wait p)
        (format t "~&EXIT ~S~%" (djos-system::process/exit-code p))
        (format t "~&WINDOWS-AFTER ~S~%" (djos-system::win32-windows))
        (format t "~&SAVED ~S ~S ~S~%"
                (djos-system::win32-registry-value "HKCU\\Software\\Microsoft\\WinMine" "Xpos")
                (djos-system::win32-registry-value "HKCU\\Software\\Microsoft\\WinMine" "Difficulty")
                (djos-system::win32-registry-value "HKCU\\Software\\Microsoft\\WinMine" "Name1")))))
  "Guest forms for WINEMINE-PROGRAM.  Read the rendered board and face from the Win32
client bitmap and report game state, window lifetime and registry values for host checks.")

(test winemine-program
  "D123: Wine's Minesweeper (winemine.exe 8.0, a GUI program built with MinGW against ucrtbase) runs in
ring 3 on DJOS's Win32 personality: its window procedure is called back from CreateWindowExW,
DispatchMessageW and the rest; it loads its bitmaps, strings, menu and accelerators from its own
resources and draws the board with BitBlt on the screen.  A click opens cells, a right click
flags one, F2 starts a new game through the accelerator, and the close box ends the program, which
saves its settings in the registry.  The screendump shows the title and the same mine field."
  (require :sb-bsd-sockets)
  (let* ((port (djos-kernel::qemu-port 45971))
         (ppm (merge-pathnames (format nil "djos-winemine-~D.ppm" port) (uiop:temporary-directory)))
         (monitor nil) (shot nil))
    (ignore-errors (delete-file ppm))
    (let ((output (unwind-protect
                       (boot-split *winemine-forms*
                                   :extra-files (list (cons "/w/winemine.exe" (read-octets-file (winemine-file))))
                                   :timeout 300
                                   :qemu-arguments (list "-monitor" (format nil "tcp:127.0.0.1:~D,server=on,wait=off" port))
                                   :poll (lambda ()
                                           (unless monitor (ignore-errors (setq monitor (monitor-stream port))))
                                           (when (and monitor (not shot)
                                                      (search "SHOT 1" (or (ignore-errors (read-file-string *boot-serial*)) "")))
                                             (setq shot t)
                                             (format monitor "screendump ~A~%" (substitute #\/ #\\ (namestring ppm)))
                                             (finish-output monitor))))
                    (when monitor (ignore-errors (close monitor))))))
      (dolist (line (text-lines output))
        (when (or (search "WINEMINE" line) (search "DJOS:" line) (search "|" line)
                  (some (lambda (p) (eql 0 (search p line)))
                        '("IDLE" "WINDOWS" "START" "CLICKED" "SUM" "FLAGGED" "NEW" "EXIT" "SAVED")))
          (format t "~&  ~A~%" line)))
      (flet ((has (s)
               "Check for S in the guest's Win32 log, showing the tail on failure."
               (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 4000)))))
             (board (label)
               "Collect board rows in display order, stripping the guest's LABEL prefix."
               (mapcar (lambda (line) (subseq line (1+ (length label))))
                       (remove-if-not (lambda (line) (eql 0 (search (format nil "~A |" label) line)))
                                      (text-lines output)))))
        (has "IDLE T")
        (has "WINDOWS ((")
        (has "\"WineMine\" (245 109 160 224) (248 148 402 330)")
        (has "START FACE 4")
        (is (equal (board "START") (make-list 9 :initial-element "|#########|")) "~S" (board "START"))
        (has "CLICKED FACE 4")
        (let ((clicked (board "CLICKED")))
          (is (= 9 (length clicked)))
          (when (= 9 (length clicked))
            (is (char/= #\# (char (nth 4 clicked) 5)) "~S" clicked)
            (is (every (lambda (line) (every (lambda (c) (find c "|#.12345678")) line)) clicked) "~S" clicked)))
        (has "FLAGGED #\\F")
        (is (equal (board "NEW") (make-list 9 :initial-element "|#########|")) "~S" (board "NEW"))
        (has "EXIT 0")
        (has "WINDOWS-AFTER NIL")
        (has "SAVED 248 0 \"Nobody\"")
        (is (not (search "WINEMINE-ERROR" output)))
        (is (not (search "DJOS lacks" output)))
        ;; the screen
        (sleep 0.5)
        (is (probe-file ppm) "no screendump")
        (when (probe-file ppm)
          (multiple-value-bind (width height rgb) (ppm-pixels ppm)
            (is (= 640 width))
            (is (= 480 height))
            (when (and (= width 640) (= height 480))
              (is (search "WineMine" (nth 7 (ppm-text-lines width height rgb))) "~S" (ppm-text-lines width height rgb))
              (let ((sum 0))
                (dotimes (y 144)
                  (dotimes (x 144)
                    (let ((i (* 3 (+ (* (+ 148 33 y) width) 248 5 x))))
                      (setq sum (mod (+ (* sum 31) (* 65536 (aref rgb i)) (* 256 (aref rgb (+ i 1))) (aref rgb (+ i 2)))
                                     4294967296)))))
                (has (format nil "SUM ~D" sum))))))))))

(defparameter *guest-mouse-forms*
  '((defvar *mouse-request* 0)
    (defun wait-mouse (test)
      ;; until TEST of the pointer's x, y and buttons holds, 3 s at most
      (let ((end (+ (get-internal-real-time) (* 3 internal-time-units-per-second))))
        (let next ()
          (cond ((multiple-value-call test (djos-system::mouse-position)) t)
                ((> (get-internal-real-time) end) nil)
                (t (sleep 1/50) (next))))))
    (defun mouse-to (x y)
      ;; asks the host to move QEMU's mouse until the pointer is at X, Y
      (dotimes (try 20 nil)
        (multiple-value-bind (mx my) (djos-system::mouse-position)
          (when (and (= mx x) (= my y)) (return t))
          (format t "~&MOVE ~D ~D ~D~%" (incf *mouse-request*) (- x mx) (- y my))
          (wait-mouse (lambda (ax ay &rest r) (declare (ignore r)) (not (and (= ax mx) (= ay my))))))))
    (defun mouse-buttons (qemu-mask bits process)
      ;; asks the host for QEMU's buttons QEMU-MASK (1 left, 2 right, 4 middle), seen as BITS (the same)
      (format t "~&BUTTON ~D ~D~%" (incf *mouse-request*) qemu-mask)
      (wait-mouse (lambda (x y b &rest r) (declare (ignore x y r)) (= b bits)))
      (djos-system::win32-wait-idle process)))
  "Guest forms that ask the host, through BOOT-WITH-MOUSE, to move QEMU's PS/2 mouse and press its buttons.")

(defparameter *winemine-mouse-forms*
  (append
   (butlast *winemine-forms*)
   *guest-mouse-forms*
   '((let ((p (handler-case (djos-system::run-windows-program "C:\\winemine.exe" :root "/w" :wait nil)
                (error (c) (format t "~&WINEMINE-ERROR ~A~%" c) nil))))
       (when p
         (format t "~&IDLE ~S~%" (djos-system::win32-wait-idle p :timeout 60))
         (format t "~&MOUSE-START ~S~%" (multiple-value-list (djos-system::mouse-position)))
         (winemine-show "START" p)
         ;; a left click on cell (4,4)
         (format t "~&AT ~S~%" (apply #'mouse-to (winemine-cell 4 4)))
         (mouse-buttons 1 1 p)
         (mouse-buttons 0 0 p)
         (winemine-show "CLICKED" p)
         ;; a right click on the first covered cell
         (let* ((board (winemine-board p))
                (row (position-if (lambda (line) (find #\# line)) board))
                (column (and row (position #\# (nth row board)))))
           (when row
             (apply #'mouse-to (winemine-cell column row))
             (mouse-buttons 2 2 p)
             (mouse-buttons 0 0 p)
             (format t "~&FLAGGED ~S~%" (char (nth row (winemine-board p)) column))))
         (multiple-value-bind (x y b packets) (djos-system::mouse-position)
           (declare (ignore b))
           (format t "~&POINTER ~D ~D~%" x y)
           (format t "~&PACKETS ~S~%" (> packets 0)))
         (sleep 0.3)
         (format t "~&SHOT 1~%")
         (sleep 2)
         ;; the close box, clicked
         (let ((window (first (djos-system::win32-windows))))
           (mouse-to (- (third (fourth window)) 10) (+ (second (third window)) 3 8)))
         (mouse-buttons 1 1 p)
         (mouse-buttons 0 0 p)
         (djos-system::process-wait p)
         (format t "~&EXIT ~S~%" (djos-system::process/exit-code p))
         (format t "~&WINDOWS-AFTER ~S~%" (djos-system::win32-windows))))))
  "Guest forms for PS2-MOUSE-WINEMINE.  Coordinate numbered movement and button requests
with the host's QEMU monitor and report cursor state, board changes and window cleanup.")

(defun mouse-requests (serial done)
  "The MOVE and BUTTON requests in the guest's SERIAL output numbered above DONE, in order:
(n kind a [b])."
  (mapcan (lambda (line)
            (let ((words (and (or (eql 0 (search "MOVE " line)) (eql 0 (search "BUTTON " line)))
                              (ignore-errors (read-from-string (format nil "(~A)" line))))))
              (when (and words (integerp (second words)) (> (second words) done))
                (list (cons (second words) (cons (first words) (cddr words)))))))
          (text-lines serial)))

(defun boot-with-mouse (forms fixed-port poll &rest arguments)
  "BOOT-SPLIT FORMS, which include *GUEST-MOUSE-FORMS*, with ARGUMENTS, doing the guest's MOVE and BUTTON requests with
QEMU's mouse through its monitor at QEMU-PORT of FIXED-PORT.  POLL, a function of the monitor's stream and the serial
output so far, or NIL, is called after them each time.  The serial output."
  (require :sb-bsd-sockets)
  (let ((port (djos-kernel::qemu-port fixed-port)) (monitor nil) (done 0))
    (unwind-protect
         (apply #'boot-split forms
                :qemu-arguments (list "-monitor" (format nil "tcp:127.0.0.1:~D,server=on,wait=off" port))
                :poll (lambda ()
                        (unless monitor (ignore-errors (setq monitor (monitor-stream port))))
                        (when monitor
                          (let ((serial (or (ignore-errors (read-file-string *boot-serial*)) "")))
                            (dolist (r (mouse-requests serial done))
                              (destructuring-bind (n kind a &optional b) r
                                (if (string= (symbol-name kind) "MOVE")
                                    (format monitor "mouse_move ~D ~D~%" a b)
                                    (format monitor "mouse_button ~D~%" a))
                                (finish-output monitor)
                                (setq done n)))
                            (when poll (funcall poll monitor serial)))))
                arguments)
      (when monitor (ignore-errors (close monitor))))))

(test ps2-mouse-winemine
  "D124: the PS/2 mouse plays Wine's Minesweeper.  QEMU's PS/2 mouse, moved and clicked through the
monitor (mouse_move, mouse_button) as the guest asks, sends packets the driver (mouse.lisp) reads
from the i8042's aux port; the pointer, drawn over the screen, goes where they say, and its button
changes become winemine's messages: a left click opens a cell, a right click flags one, and a
click on the close box ends the program.  The screendump shows the pointer."
  (let* ((ppm (merge-pathnames (format nil "djos-mouse-~D.ppm" (djos-kernel::qemu-port 45973)) (uiop:temporary-directory)))
         (shot nil))
    (ignore-errors (delete-file ppm))
    (let ((output (boot-with-mouse *winemine-mouse-forms* 45973
                                   (lambda (monitor serial)
                                     (when (and (not shot) (search "SHOT 1" serial))
                                       (setq shot t)
                                       (format monitor "screendump ~A~%" (substitute #\/ #\\ (namestring ppm)))
                                       (finish-output monitor)))
                                   :extra-files (list (cons "/w/winemine.exe" (read-octets-file (winemine-file))))
                                   :timeout 300)))
      (dolist (line (text-lines output))
        (when (or (search "WINEMINE" line) (search "DJOS:" line) (search "|" line)
                  (some (lambda (p) (eql 0 (search p line)))
                        '("IDLE" "MOUSE" "AT" "MOVE" "BUTTON" "FLAGGED" "POINTER" "PACKETS" "EXIT" "WINDOWS")))
          (format t "~&  ~A~%" line)))
      (flet ((has (s)
               "Require S in the guest's mouse test log, showing the tail on failure."
               (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 4000)))))
             (board (label)
               "Collect the board rows marked LABEL after the corresponding mouse action."
               (mapcar (lambda (line) (subseq line (1+ (length label))))
                       (remove-if-not (lambda (line) (eql 0 (search (format nil "~A |" label) line)))
                                      (text-lines output)))))
        (has "IDLE T")
        (has "MOUSE-START (320 240 0 0)")
        (has "AT T")
        (let ((clicked (board "CLICKED")))
          (is (= 9 (length clicked)) "~S" clicked)
          (when (= 9 (length clicked))
            (is (char/= #\# (char (nth 4 clicked) 5)) "~S" clicked)))
        (has "FLAGGED #\\F")
        (has "PACKETS T")
        (has "EXIT 0")
        (has "WINDOWS-AFTER NIL")
        (is (not (search "WINEMINE-ERROR" output)))
        ;; the pointer on the screen: its black tip and the white inside of its third row
        (sleep 0.5)
        (is (probe-file ppm) "no screendump")
        (let ((at (search "POINTER " output)))
          (when (and at (probe-file ppm))
            (destructuring-bind (x y) (read-from-string (format nil "(~A)" (subseq output (+ at 8) (position #\Newline output :start at))))
              (multiple-value-bind (width height rgb) (ppm-pixels ppm)
                (declare (ignore height))
                (flet ((pixel (px py)
                         "Return the red, green and blue sample values at screen coordinate PX,PY."
                         (let ((i (* 3 (+ (* py width) px)))) (list (aref rgb i) (aref rgb (+ i 1)) (aref rgb (+ i 2))))))
                  (is (equal '(0 0 0) (pixel x y)) "tip ~S" (pixel x y))
                  (is (equal '(255 255 255) (pixel (1+ x) (+ y 2))) "inside ~S" (pixel (1+ x) (+ y 2))))))))))))

;;; ---- the PS/2 mouse by IRQ 12 (D174)

(defparameter *mouse-interrupt-forms*
  '((defvar *mouse-calls* 0)
    (defun mouse-irqs () (djos-system::interrupt-count djos-system::*mouse-vector*))
    (defun mouse-until (test)
      ;; polls without sleeping, 10 s at most: the mouse's thread has the other CPU
      (let ((end (+ (get-internal-real-time) (* 10 internal-time-units-per-second))))
        (let next ()
          (cond ((funcall test) t)
                ((> (get-internal-real-time) end) nil)
                (t (next))))))
    (defun mouse-at? (x y buttons)
      (multiple-value-bind (mx my b) (djos-system::mouse-position) (and (= mx x) (= my y) (= b buttons))))
    (defun mouse-position-x () (values (djos-system::mouse-position)))
    (defun mouse-packets () (nth-value 3 (djos-system::mouse-position)))
    (format t "~&START ~S ~S~%" (djos-system::mouse-start :width 640 :height 480) (plusp djos-system::*mouse-vector*))
    (djos-system::add-mouse-hook (lambda (x y b) (declare (ignore x y b)) (incf *mouse-calls*)))
    (let ((worst 0) (irqs (mouse-irqs)) (calls *mouse-calls*) (packets (mouse-packets)))
      ;; single moves: the time from a packet's first interrupt to its hooks
      (dotimes (k 5)
        (let ((i (mouse-irqs)) (p (mouse-packets)))
          (format t "~&ASK mouse_move 4 -2~%")
          (mouse-until (lambda () (/= i (mouse-irqs))))
          (let ((t0 (get-internal-real-time)))
            (mouse-until (lambda () (/= p (mouse-packets))))
            (setq worst (max worst (- (get-internal-real-time) t0))))))
      (format t "~&SINGLE ~S~%" (mouse-until (lambda () (mouse-at? 340 230 0))))
      (format t "~&LATENCY ~D us at most~%" (round (* worst 1000000) internal-time-units-per-second))
      ;; a burst, sent in one piece. QEMU merges moves when its queue of 16 bytes is full and sends
      ;; the rest of their sum with the next event, so the button's packet completes it
      (format t "~&ASK BURST~%")
      (mouse-until (lambda () (> (mouse-position-x) 340)))
      (format t "~&ASK mouse_button 1~%")
      (format t "~&PRESSED ~S~%" (mouse-until (lambda () (mouse-at? 460 310 1))))
      (format t "~&ASK mouse_button 0~%")
      (format t "~&RELEASED ~S~%" (mouse-until (lambda () (mouse-at? 460 310 0))))
      (let ((irqs (- (mouse-irqs) irqs)) (packets (- (mouse-packets) packets)))
        (format t "~&COUNTS ~D interrupts, ~D packets~%" irqs packets)
        (format t "~&DRIVEN ~S HOOKS ~S~%" (>= irqs packets 8) (= packets (- *mouse-calls* calls)))))
    (let ((i (mouse-irqs)))
      (sleep 1/2)
      (format t "~&QUIET ~S~%" (= i (mouse-irqs))))
    (let ((vector djos-system::*mouse-vector*))
      (format t "~&STOP ~S ~S~%" (djos-system::mouse-stop) (djos-system::mouse-position))
      (format t "~&AGAIN ~S ~S~%" (djos-system::mouse-start :width 640 :height 480) (= vector djos-system::*mouse-vector*)))
    (format t "~&ASK mouse_move 10 10~%")
    (format t "~&MOVED ~S~%" (mouse-until (lambda () (mouse-at? 330 250 0))))
    ;; no vector: the driver polls instead
    (djos-system::mouse-stop)
    (let ((madt djos-system::*madt*))
      (setq djos-system::*mouse-vector* 0 djos-system::*madt* nil)
      (format t "~&POLLED ~S ~S~%" (djos-system::mouse-start :width 640 :height 480) djos-system::*mouse-vector*)
      (format t "~&ASK mouse_move 10 10~%")
      (format t "~&POLL-MOVED ~S~%" (mouse-until (lambda () (mouse-at? 330 250 0))))
      (djos-system::mouse-stop)
      (setq djos-system::*madt* madt)))
  "Guest forms for PS2-MOUSE-INTERRUPTS: each line ASK gives the host a command for QEMU's monitor.")

(test ps2-mouse-interrupts
  "D174: the PS/2 mouse interrupts by IRQ 12 on a vector of its own.  Single moves, a burst of 40 and
a button add up to the motion sent, each packet with its interrupts and one call of the hook; an idle mouse
causes no interrupt; a restarted one keeps its vector; without a vector the driver polls."
  (require :sb-bsd-sockets)
  (let* ((port (djos-kernel::qemu-port 45976)) (monitor nil) (done 0)
         (output (unwind-protect
                      (boot-split *mouse-interrupt-forms* :timeout 90
                                  :qemu-arguments (list "-smp" "2" "-monitor" (format nil "tcp:127.0.0.1:~D,server=on,wait=off" port))
                                  :poll (lambda ()
                                          (unless monitor (ignore-errors (setq monitor (monitor-stream port))))
                                          (when monitor
                                            (let ((serial (or (ignore-errors (read-file-string *boot-serial*)) "")))
                                              (let next ()
                                                (let* ((at (search (format nil "~%ASK ") serial :start2 done))
                                                       (end (and at (position #\Newline serial :start (1+ at)))))
                                                  (when end
                                                    (let ((command (string-right-trim '(#\Return) (subseq serial (+ at 5) end))))
                                                      (if (string= command "BURST")
                                                          (dotimes (k 40) (format monitor "mouse_move 3 2~%"))
                                                          (format monitor "~A~%" command))
                                                      (finish-output monitor)
                                                      (setq done end))
                                                    (next))))))))
                   (when monitor (ignore-errors (close monitor))))))
    (dolist (label '("LATENCY" "COUNTS"))
      (let ((at (search (format nil "~%~A " label) output)))
        (when at (format t "~&; mouse ~A~%" (subseq output (1+ at) (position #\Newline output :start (1+ at)))))))
    (dolist (s '("START T T" "SINGLE T" "PRESSED T" "RELEASED T" "DRIVEN T HOOKS T" "QUIET T" "STOP T NIL"
                 "AGAIN T T" "MOVED T" "POLLED T 0" "POLL-MOVED T"))
      (is (search (format nil "~%~A" s) output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000)))))))
