;;; -*- mode: lisp; -*-
;;; Win32 programs on the target: ring 3, tcc, winemine and the mouse (D122-D124).
;;; Part of the program tests begun in clc-programs.lisp.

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

(defun text-octets (string)
  "STRING's character codes, all below 256, as octets."
  (map '(vector (unsigned-byte 8)) #'char-code string))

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

(defparameter *win32-callback-forms*
  (append
  '((in-package "DJOS-CL-USER")
    (djos-system::load-warm-modules :verbose nil))
  *guest-mouse-forms*
  '((defun click-at (x y p)
      ;; a click of the mouse itself, which then goes away from the place
      (mouse-to x y) (mouse-buttons 1 1 p) (mouse-buttons 0 0 p)
      (mouse-to (+ x 200) y))
    (defun client () (djos-system::w-client-rect (djos-system::lookup-w-window (first (first (djos-system::win32-windows))))))
    (defun color-at (x y)
      (destructuring-bind (x1 y1 x2 y2) (client)
        (declare (ignore x2 y2))
        (djos-system::w-pixel-colorref (djos-system::canvas-pixel djos-system::*w-screen* (+ x1 x) (+ y1 y)))))
    ;; the rectangle's middle and two corners, then the pixels just outside its four sides, as COLORREFs
    (defun look (name step)
      (format t "~&CB-~A ~A~{ ~6,'0X~} /~{ ~6,'0X~}~%" name step
              (list (color-at 100 60) (color-at 20 20) (color-at 219 119))
              (list (color-at 19 60) (color-at 100 19) (color-at 220 60) (color-at 100 120)))
      (let ((places '()))
        (dotimes (y 18) (dotimes (x 230) (unless (= #xFFFFFF (color-at (+ 20 x) (+ 140 y))) (push (cons x y) places))))
        places))
    (dolist (name '("CL" "TCC"))
      (let* ((frames (djos-system::pool-frames-used))
             (p (djos-system::run-windows-program (if (string= name "CL") "C:\\win_callback_test.exe" "C:\\win_callback_test-tcc.exe")
                                                  :root "/w" :wait nil))
             (texts '()))
        (djos-system::win32-wait-idle p :timeout 60)
        (if (null (djos-system::win32-windows))
            (format t "~&CB-~A NO-WINDOW ~S~%" name (djos-system::process/exit-code p))
            (progn
              (push (look name 0) texts)
              (dolist (step '(1 2 3))
                (destructuring-bind (x1 y1 x2 y2) (client)
                  (declare (ignore x2 y2))
                  (click-at (+ x1 100) (+ y1 60) p))
                (djos-system::win32-wait-idle p)
                (push (look name step) texts))
              ;; the text is there, another for the other state, and the same when the state comes back
              (destructuring-bind (d c b a) texts
                (format t "~&CB-~A TEXT ~S~%" name (list (and a t) (and b t) (equal a c) (equal b d) (equal a b))))
              ;; the close box
              (let ((window (first (djos-system::win32-windows))))
                (mouse-to (- (third (fourth window)) 10) (+ (second (third window)) 3 8))
                (mouse-buttons 1 1 p) (mouse-buttons 0 0 p))
              (format t "~&CB-~A PACKETS ~S~%" name (> (nth-value 3 (djos-system::mouse-position)) 0))
              (djos-system::process-wait p)
              (format t "~&CB-~A EXIT ~S ~S ~D~%" name (djos-system::process/exit-code p) (djos-system::win32-windows)
                      (- (djos-system::pool-frames-used) frames))))))
    (format t "~&NARROW-START~%")
    (format t "~&NARROW-EXIT ~S~%" (multiple-value-list (djos-system::run-program "/narrow.exe" :root "/w")))
    (format t "~&SUBCLASS-START~%")
    (format t "~&SUBCLASS-EXIT ~S~%" (multiple-value-list (djos-system::run-program "/subclass.exe" :root "/w")))
    (format t "~&CODEPAGE-START~%")
    (format t "~&CODEPAGE-EXIT ~S~%" (multiple-value-list (djos-system::run-program "/codepage.exe" :root "/w")))
    (format t "~&TITLE-START~%")
    (format t "~&TITLE-EXIT ~S~%" (multiple-value-list (djos-system::run-program "/title.exe" :root "/w")))
    (format t "~&CLIPTEXT-START~%")
    (format t "~&CLIPTEXT-EXIT ~S~%" (multiple-value-list (djos-system::run-program "/cliptext.exe" :root "/w")))
    ;; text of another code page is a character a byte; a character's advances are its bytes' together
    (format t "~&ANSI ~S ~S~%" (map 'list #'char-code (djos-system::w-narrow-text (coerce '(233 116 233) '(vector (unsigned-byte 8)))))
            (djos-system::w-unit-advances '(1 2 3 4 5 6 7 8 9 10)
                                          (map 'string #'code-char '(#xE9 #x4E2D #xD83D #xDE00 33))))
    (format t "~&CB-END~%")))
  "Guest forms for WIN32-CALLBACKS: click in the program's window three times with the mouse and close it, for each
build, then run narrow.exe, subclass.exe, codepage.exe, title.exe and cliptext.exe.")

(defparameter *win32-narrow-output*
  '("REGISTER 1 1"
    "A of narrow"
    "  narrow 0081 name 1 class 1"
    "  narrow 0001 name 1 class 1"
    "W of narrow"
    "  narrow 0081 name 1 class 0"
    "  narrow 0001 name 1 class 0"
    "A of wide"
    "  wide 0081 name 1 class 1"
    "  wide 0001 name 1 class 1"
    "W of wide"
    "  wide 0081 name 1 class 1"
    "  wide 0001 name 1 class 1"
    "MISSING 0 1407"
    "TITLE 5 1 5 1"
    "TITLE 5 1 5 1"
    "TITLE 5 1 5 1"
    "TITLE 5 1 5 1"
    "narrow window, narrow loop"
    "  got 41"
    "  narrow char 41"
    "narrow window, narrow loop, U+4E2D"
    "  got 3f"
    "  narrow char 3f"
    "narrow window, wide loop, U+4E2D"
    "  got 4e2d"
    "  narrow char 3f"
    "wide window, wide loop, U+4E2D"
    "  got 4e2d"
    "  wide char 4e2d"
    "wide window, narrow loop"
    "  got 41"
    "  wide char 41"
    "NARROW-END")
  "What clc-tests/win32/narrow.c printed on Windows 11.")

(defparameter *win32-subclass-output*
  '("UNICODE 0 1"
    "PEEK none 0"
    "PEEK A keep 1 3f"
    "PEEK W keep 1 4e2d"
    "PEEK A take 1 3f"
    "PEEK gone 0"
    "wide"
    "  first 4e2d unicode 1"
    "SET A on wide, unicode 0"
    "wide, procedure set by A"
    "  second A 3f unicode 0"
    "  first 3f unicode 0"
    "RESTORED by W, unicode 1"
    "wide again"
    "  first 4e2d unicode 1"
    "SET W on narrow, unicode 1"
    "narrow, procedure set by W"
    "  second W 4e2d unicode 1"
    "  first 3f unicode 1"
    "USERDATA by A, unicode 1"
    "UNREGISTER with a window 0 1412"
    "UNREGISTER 1"
    "UNREGISTER again 0 1411"
    "UNREGISTER wide by A 1"
    "SUBCLASS-END")
  "What clc-tests/win32/subclass.c printed on Windows 11.")

(defparameter *win32-codepage-output*
  '("ACP 65001"
    "OwnA class A own W handle"
    "OwnA window A address W handle"
    "OwnW class A handle W own"
    "OwnW window A handle W address"
    "edit W class A address W address"
    "edit W window A handle W address"
    "edit A class A address W address"
    "edit A window A address W handle"
    "own A, unicode 0"
    "WM_SETTEXT A 1"
    "GetWindowTextW 5: 00e9 4e2d d83d de00 0021"
    "GetWindowTextA 10: c3 a9 e4 b8 ad f0 9f 98 80 21"
    "WM_SETTEXT W 1"
    "WM_GETTEXT A 5: 70 6c 61 69 6e"
    "WM_GETTEXT W 5: 0070 006c 0061 0069 006e"
    "LENGTH A 10 W 5"
    "WM_GETTEXTLENGTH A 10 W 5"
    "own W, unicode 1"
    "WM_SETTEXT A 1"
    "GetWindowTextW 5: 00e9 4e2d d83d de00 0021"
    "GetWindowTextA 10: c3 a9 e4 b8 ad f0 9f 98 80 21"
    "WM_SETTEXT W 1"
    "WM_GETTEXT A 10: c3 a9 e4 b8 ad f0 9f 98 80 21"
    "WM_GETTEXT W 5: 00e9 4e2d d83d de00 0021"
    "LENGTH A 10 W 5"
    "WM_GETTEXTLENGTH A 10 W 5"
    "edit W, unicode 1"
    "WM_SETTEXT A 1"
    "GetWindowTextW 5: 00e9 4e2d d83d de00 0021"
    "GetWindowTextA 10: c3 a9 e4 b8 ad f0 9f 98 80 21"
    "WM_SETTEXT W 1"
    "WM_GETTEXT A 10: c3 a9 e4 b8 ad f0 9f 98 80 21"
    "WM_GETTEXT W 5: 00e9 4e2d d83d de00 0021"
    "LENGTH A 10 W 5"
    "WM_GETTEXTLENGTH A 10 W 5"
    "edit A, unicode 0"
    "WM_SETTEXT A 1"
    "GetWindowTextW 5: 00e9 4e2d d83d de00 0021"
    "GetWindowTextA 10: c3 a9 e4 b8 ad f0 9f 98 80 21"
    "WM_SETTEXT W 1"
    "WM_GETTEXT A 5: 70 6c 61 69 6e"
    "WM_GETTEXT W 5: 0070 006c 0061 0069 006e"
    "LENGTH A 10 W 5"
    "WM_GETTEXTLENGTH A 10 W 5"
    "size 3 0: c3 a9"
    "size 4 0: c3 a9"
    "size 6 0: c3 a9 e4 b8 ad"
    "size 7 0: c3 a9 e4 b8 ad"
    "size 8 0: c3 a9 e4 b8 ad"
    "size 11 0: c3 a9 e4 b8 ad f0 9f 98 80 21"
    "LB_ADDSTRING 0"
    "LB_GETTEXTLEN A 10 W 5"
    "LB_GETTEXT 10: c3 a9 e4 b8 ad f0 9f 98 80 21"
    "LB_FINDSTRINGEXACT 0"
    "type own A"
    "  own A char e9"
    "  own A char 3f"
    " by A"
    "  own A char 78"
    "  own A char c3"
    "  own A char a9"
    "type own W"
    "  own W char e9"
    "  own W char 4e2d"
    " by A"
    "  own W char 78"
    "  own W char c3"
    "  own W char a9"
    "type edit W"
    " by A"
    "typed 5: 00e9 4e2d 0078 00c3 00a9"
    "post own A"
    " got 3f"
    "  own A char 3f"
    " got e9"
    "  own A char e9"
    "post own W"
    " got 3f"
    "  own W char 3f"
    " got e9"
    "  own W char e9"
    "SUBCLASS edit by A, unicode 0"
    "edit sub A class A address W address"
    "edit sub A window A address W handle"
    "edit sub A, unicode 0"
    "  sub A settext 0: c3 a9 e4 b8 ad f0 9f 98 80 21"
    "WM_SETTEXT A 1"
    "GetWindowTextW 5: 00e9 4e2d d83d de00 0021"
    "GetWindowTextA 10: c3 a9 e4 b8 ad f0 9f 98 80 21"
    "  sub A settext 0: 70 6c 61 69 6e"
    "WM_SETTEXT W 1"
    "WM_GETTEXT A 5: 70 6c 61 69 6e"
    "WM_GETTEXT W 5: 0070 006c 0061 0069 006e"
    "LENGTH A 10 W 5"
    "WM_GETTEXTLENGTH A 10 W 5"
    "type edit sub A"
    "  sub A char e9"
    "  sub A char 3f"
    " by A"
    "  sub A char 78"
    "  sub A char c3"
    "  sub A char a9"
    "typed 5: 00e9 003f 0078 00c3 00a9"
    "post edit sub A"
    " got 3f"
    "  sub A char 3f"
    " got e9"
    "  sub A char e9"
    "RESTORED by A, unicode 1"
    "RESTORED by W, unicode 1"
    "CALLED narrow 5: 00e9 4e2d d83d de00 0021"
    "CALLED wide 5: 00e9 4e2d d83d de00 0021"
    "SUBCLASS edit by W, unicode 1"
    "  sub W settext 0: 00e9 4e2d d83d de00 0021"
    "type edit sub W"
    "  sub W char e9"
    "  sub W char 4e2d"
    " by A"
    "  sub W char 78"
    "  sub W char c3"
    "  sub W char a9"
    "post edit sub W"
    " got 3f"
    "  sub W char 3f"
    " got e9"
    "  sub W char e9"
    "CODEPAGE-END")
  "What clc-tests/win32/codepage.c printed on Windows 11.")

(defparameter *win32-title-output*
  '("wide"
    "  wide gettext"
    "got 5: 0066 0069 0072 0073 0074"
    "  wide settext"
    "set 1"
    "  wide gettext"
    "got 2: 00e9 4e2d"
    "  wide settext"
    "set A 1"
    "  wide gettext"
    "got 1: 00e9"
    "  wide gettextlength"
    "length 1"
    "  wide gettext"
    "got A 2 c3 a9"
    "  wide settext"
    "set NULL 1"
    "  wide gettext"
    "got 0:"
    "  wide gettextlength"
    "length 0"
    "  wide settext"
    "  wide gettext"
    "short 7 7"
    "none 0 78"
    "sent"
    "  wide settext"
    "set 1"
    "  wide gettextlength"
    "length 4"
    "  wide gettext"
    "got 4 0"
    "default"
    "set 1"
    "  wide gettext"
    "got 6: 0064 0069 0072 0065 0063 0074"
    "length 6"
    "swallow"
    "  wide settext"
    "set 1"
    "  wide gettext"
    "got 6: 0064 0069 0072 0065 0063 0074"
    "refuse"
    "  wide settext"
    "set 1"
    "invent"
    "  wide gettext"
    "got 8: 0069 006e 0076 0065 006e 0074 0065 0064"
    "  wide gettextlength"
    "length 8"
    "  wide gettext"
    "got 6: 0064 0069 0072 0065 0063 0074"
    "narrow"
    "  narrow gettext"
    "got 5: 0066 0069 0072 0073 0074"
    "  narrow settext"
    "set 1"
    "  narrow gettext"
    "got 3: 0061 0062 0063"
    "edit"
    "  sub settext"
    "set 1"
    "  sub gettext"
    "got 5: 0066 0069 0065 006c 0064"
    "  sub gettextlength"
    "length 5"
    "dialog item"
    "  sub settext"
    "set 1"
    "  sub gettext"
    "got 4 0"
    "dialogs"
    "unicode 0"
    "  dialog A settext"
    "  bytes c3 a9"
    "set 1"
    "  dialog A gettext"
    "got 1: 00e9"
    "  dialog A gettext"
    "sent 2 c3"
    "unicode 1"
    "  dialog W settext"
    "  unit 00e9"
    "set 1"
    "  dialog W gettext"
    "got 1: 00e9"
    "  sub settext"
    "  dialog W settext"
    "  unit 00e9"
    "set 1"
    "thread"
    "  wide settext"
    "other set 1"
    "  wide gettext"
    "got 10: 0066 0072 006f 006d 0020 0074 0068 0065 0072 0065"
    "nobody 1 1400"
    "TITLE-END")
  "What clc-tests/win32/title.c printed on Windows 11.")

(defparameter *win32-cliptext-output*
  '("TEXT c3 a9 e4 b8 ad f0 9f 98 80 21"
    "OEM c3 a9 e4 b8 ad f0 9f 98 80 21"
    "UNICODE 00e9 4e2d 0021"
    "OEM c3 a9 e4 b8 ad 21"
    "CLIPTEXT-END")
  "What clc-tests/win32/cliptext.c prints where the system's code page is UTF-8, as DJOS's is.")

(test win32-callbacks
  "Window procedures of programs that use USER32's A functions: win_callback_test.c, built by Microsoft's compiler and by
tcc, registers a class with RegisterClassExA, checks CreateWindowExA's parameter in WM_CREATE, draws a red rectangle
and a line of text in WM_PAINT and turns it blue and back at each click of QEMU's PS/2 mouse; its pixels and exit code are the ones
Windows 11 gave.  narrow.c: a procedure takes narrow or wide text by how its class was registered, whichever
function made the window or the message; subclass.c: PeekMessageA, UnregisterClassA, and SetWindowLongPtrA or W
changing which text a window's procedure takes; codepage.c: narrow text in UTF-8, controls whose procedure
SetWindowLongPtrA or W replaced, and GetClassLongPtrA; title.c: SetWindowText, GetWindowText and the dialog item
functions go through window procedures, subclasses and DLGPROCs; every line of the four is the one Windows 11 printed.
cliptext.c: CF_TEXT and CF_OEMTEXT are UTF-8."
  (let ((output (remove #\Return (boot-with-mouse *win32-callback-forms* 45979 nil
                                                  :extra-files (win32-fixture-files '("win_callback_test" "win_callback_test-tcc"
                                                                                      "narrow" "subclass" "codepage" "title" "cliptext"))
                                                  :memory 1024 :timeout 180 :expect "CB-END"))))
    (dolist (name '("CL" "TCC"))
      (dolist (line '("0 0000FF 0000FF 0000FF / FFFFFF FFFFFF FFFFFF FFFFFF" "1 FF0000 FF0000 FF0000 / FFFFFF FFFFFF FFFFFF FFFFFF"
                      "2 0000FF 0000FF 0000FF / FFFFFF FFFFFF FFFFFF FFFFFF" "3 FF0000 FF0000 FF0000 / FFFFFF FFFFFF FFFFFF FFFFFF"
                      "TEXT (T T T T NIL)" "PACKETS T" "EXIT 0 NIL 0"))
        (is (search (format nil "CB-~A ~A" name line) output) "Missing CB-~A ~A: ~A" name line
            (subseq output (max 0 (- (length output) 3000))))))
    (is (search (format nil "~{~A~%~}" *win32-narrow-output*) output) "narrow.exe: ~A"
        (subseq output (or (search "NARROW-START" output) (max 0 (- (length output) 3000)))))
    (is (search (format nil "~{~A~%~}" *win32-subclass-output*) output) "subclass.exe: ~A"
        (subseq output (or (search "SUBCLASS-START" output) (max 0 (- (length output) 3000)))))
    (is (search (format nil "~{~A~%~}" *win32-codepage-output*) output) "codepage.exe: ~A"
        (subseq output (or (search "CODEPAGE-START" output) (max 0 (- (length output) 3000)))))
    (is (search (format nil "~{~A~%~}" *win32-title-output*) output) "title.exe: ~A"
        (subseq output (or (search "TITLE-START" output) (max 0 (- (length output) 3000)))))
    (is (search (format nil "~{~A~%~}" *win32-cliptext-output*) output) "cliptext.exe: ~A"
        (subseq output (or (search "CLIPTEXT-START" output) (max 0 (- (length output) 3000)))))
    (is (search "ANSI (233 116 233) (3 12 30 0 10)" output) "~A" (subseq output (or (search "ANSI (" output) (max 0 (- (length output) 300)))))
    (is (not (search "DJOS lacks" output)) "~A" output)))

(defparameter *win32-msgwait-output*
  '("objects"
    "nothing 258"
    "no handles 258"
    "second 1"
    "first 0"
    "taken 258"
    "posted"
    "other mask 258"
    "posted 2"
    "still there 2"
    "looked at 258"
    "available 2"
    "new one 2"
    "both 2"
    "drained 0"
    "looking"
    "one of two 258"
    "filtered 0"
    "after filtered 258"
    "  paint"
    "invalid 0"
    "paint message 1 1"
    "  paint"
    "painted 258"
    "invalid again 0"
    "  paint"
    "status"
    "empty queue now 0 new 0"
    "posted queue now 8 new 8"
    "again queue now 8 new 0"
    "after status 258"
    "masked queue now 0 new 0"
    "drained queue now 0 new 0"
    "timer 0"
    "quit 0"
    "quit message 1 1"
    "all"
    "no message 258"
    "all 0"
    "first taken 258"
    "threads"
    "message 2 1 7"
    "event 0"
    "  sent 9"
    "sender 0 0"
    "extended"
    "not alertable 258 0"
    "alertable 192 1"
    "wait all 258"
    "bad handle ffffffff 6"
    "too many ffffffff 87"
    "wait message"
    "waited 1 1 8"
    "time 258 1"
    "MSGWAIT-END")
  "What clc-tests/win32/msgwait.c printed on Windows 11.")

(defparameter *win32-othertext-output*
  '("found 1 1"
    "window"
    "get 5: 0066 0069 0072 0073 0074"
    "length 5"
    "  window gettext"
    "sent get 5: 0066 0069 0072 0073 0074"
    "  window gettext"
    "sent get A 5 66 69 72 73 74"
    "  window gettext"
    "short 2: 0066 0069"
    "  window gettextlength"
    "sent length 5"
    "set 1"
    "get 2: 00e9 4e2d"
    "length 2"
    "  window gettext"
    "sent get 2: 00e9 4e2d"
    "  window gettext"
    "sent get A 5 c3 a9 e4 b8 ad"
    "  window gettext"
    "short 2: 00e9 4e2d"
    "  window gettextlength"
    "sent length 2"
    "  window settext"
    "sent set 1"
    "get 6: 0073 0065 0063 006f 006e 0064"
    "length 6"
    "  window gettext"
    "sent get 6: 0073 0065 0063 006f 006e 0064"
    "  window gettext"
    "sent get A 6 73 65 63 6f 6e 64"
    "  window gettext"
    "short 2: 0073 0065"
    "  window gettextlength"
    "sent length 6"
    "  window settext"
    "sent set A 1"
    "get 5: 0074 0068 0069 0072 0064"
    "length 5"
    "  window gettext"
    "sent get 5: 0074 0068 0069 0072 0064"
    "  window gettext"
    "sent get A 5 74 68 69 72 64"
    "  window gettext"
    "short 2: 0074 0068"
    "  window gettextlength"
    "sent length 5"
    "invented"
    "get 5: 0074 0068 0069 0072 0064"
    "length 5"
    "  window gettext"
    "sent get 8: 0069 006e 0076 0065 006e 0074 0065 0064"
    "  window gettext"
    "sent get A 8 69 6e 76 65 6e 74 65 64"
    "  window gettext"
    "short 2: 0074 0068"
    "  window gettextlength"
    "sent length 5"
    "edit"
    "get 5: 0074 0079 0070 0065 0064"
    "length 5"
    "  edit gettext"
    "sent get 5: 0074 0079 0070 0065 0064"
    "  edit gettext"
    "sent get A 5 74 79 70 65 64"
    "  edit gettext"
    "short 2: 0074 0079"
    "  edit gettextlength"
    "sent length 5"
    "set 1"
    "get 7: 0063 0068 0061 006e 0067 0065 0064"
    "length 7"
    "  edit gettext"
    "sent get 5: 0074 0079 0070 0065 0064"
    "  edit gettext"
    "sent get A 5 74 79 70 65 64"
    "  edit gettext"
    "short 2: 0074 0079"
    "  edit gettextlength"
    "sent length 5"
    "  edit settext"
    "  command 5 1024"
    "  command 5 768"
    "sent set 1"
    "get 7: 0063 0068 0061 006e 0067 0065 0064"
    "length 7"
    "  edit gettext"
    "sent get 5: 0061 0067 0061 0069 006e"
    "  edit gettext"
    "sent get A 5 61 67 61 69 6e"
    "  edit gettext"
    "short 2: 0061 0067"
    "  edit gettextlength"
    "sent length 5"
    "item"
    "item 7: 0063 0068 0061 006e 0067 0065 0064"
    "set item 1"
    "get 4: 0069 0074 0065 006d"
    "length 4"
    "  edit gettext"
    "sent get 5: 0061 0067 0061 0069 006e"
    "  edit gettext"
    "sent get A 5 61 67 61 69 6e"
    "  edit gettext"
    "short 2: 0061 0067"
    "  edit gettextlength"
    "sent length 5"
    "addresses"
    "  window getsel"
    "sel 6 3 70000"
    "  window getrect"
    "rect 0 5 8"
    "  window getline"
    "  room 20"
    "line 4: 006c 0069 006e 0065"
    "  window getitemrect"
    "item rect 4 1 11"
    "  window getselitems"
    "items 3 10 20"
    "  window settabstops"
    "  stops 0 10"
    "tab stops 1"
    "  copydata 1 17 5 bytes"
    "copied 9"
    "  copydata 1 17 0 "
    "copied 9"
    "  edit getsel"
    "edit sel 1"
    "ended 0"
    "id"
    "  command 5 1024"
    "  command 5 768"
    "dialog"
    "  dialog command 21 1024"
    "  dialog command 21 768"
    "  init"
    "id 5 5"
    "changed 5 0"
    "id 77 77"
    "item 1 1"
    "notify"
    "  command 77 1024"
    "  command 77 768"
    "changed 77 id -3"
    "item 1"
    "changed -3 id 8"
    "lines"
    "replace"
    "  command 6 1024"
    "  command 6 768"
    "nothing"
    "OTHERTEXT-END")
  "What clc-tests/win32/othertext.c printed on Windows 11.")

(defparameter *win32-queues-output*
  '("owners"
    "own 1 1"
    "theirs 1 edit 1"
    "none 0 1400"
    "sent"
    "  main's sent 1 on 0, across 0"
    "to own 2"
    "  worker's sent 2 on 1, across 1"
    "to theirs 4"
    "  worker's asks"
    "  main's sent 4 on 0, across 1"
    "and back 8"
    "  worker's settext on 1"
    "set 1"
    "  worker's gettext on 1"
    "get 3 006e"
    "  worker's command 5 1024 on 1"
    "  worker's command 5 768 on 1"
    "edit 1"
    "  worker's show 1 on 1"
    "  worker's paint on 1"
    "shown 0"
    "  worker's enable 0 on 1"
    "enable 0"
    "  worker's enable 1 on 1"
    "enable 1"
    "posted"
    "  worker's posted 4 on 1, across 0"
    "theirs: 0 in main's queue"
    "  main's posted 5 on 0, across 0"
    "own: 1 in main's queue"
    "null 1 6"
    "  thread message 7 on 1"
    "thread 1"
    "thread: 0 in main's queue"
    "self 1 8"
    "no thread 0 1444"
    "  worker's posted 9 on 1, across 0"
    "wait 258"
    "peek theirs 0"
    "others"
    "  worker's timer 11 on 1"
    "timer: 0 in main's queue"
    "  worker's paint on 1"
    "paint: 0 in main's queue"
    "  worker captures 1"
    "main's capture 0"
    "destroy 0 5 1"
    "quit"
    "  worker quits 12"
    "ended 12"
    "quit: 0 in main's queue"
    "left 0 0 destroyed 0"
    "send 0 1400"
    "post 0 1444"
    "again 0 0 destroyed 0"
    "own gone 1 0 destroyed 1"
    "QUEUES-END")
  "What clc-tests/win32/queues.c printed on Windows 11.")

(test win32-message-wait
  "MsgWaitForMultipleObjects and its Ex form, GetQueueStatus and WaitMessage (msgwait.c): objects, posted messages,
timers, WM_QUIT, WM_PAINT, messages already looked at, waits for all, queued functions, errors; every line is the one
Windows 11 printed.  Then a key, a click and another program's SendMessage each end a wait for their kind.  othertext.c: WM_SETTEXT and WM_GETTEXT sent to
another program's window and edit control reach their procedures, while SetWindowText and GetWindowText do not; a
control's ID changes with SetWindowLongPtr; queues.c: a queue for each thread, whose windows' procedures only it runs,
and which takes them with it when it ends: again Windows 11's lines."
  (let ((output (remove #\Return
                        (boot-split
                         '((in-package "DJOS-CL-USER")
                           (djos-system::load-warm-modules :verbose nil)
                           (format t "~&MSGWAIT-START~%")
                           (format t "~&MSGWAIT-EXIT ~S~%" (multiple-value-list (djos-system::run-program "/msgwait.exe" :root "/w")))
                           (let ((p (djos-system::run-program "/msgwait.exe" :root "/w" :arguments '("input") :wait nil)))
                             ;; an idle program may still be about to empty its queue: its title says when it has
                             (flet ((ready (title)
                                      (let next ((tries 1000))
                                        (let ((shown (second (first (djos-system::win32-windows)))))
                                          (cond ((or (equal title shown) (zerop tries)) (format t "~&READY ~A ~S~%" title shown))
                                                (t (sleep 1/50) (next (1- tries))))))))
                             (ready "key")
                             (djos-system::win32-key 65)
                             (ready "button")
                             (let ((client (fourth (first (djos-system::win32-windows)))))
                               (djos-system::win32-click (+ (first client) 10) (+ (second client) 10)))
                             (ready "send"))
                             (djos-system::run-program "/msgwait.exe" :root "/w" :arguments '("send"))
                             (djos-system::process-wait p)
                             (format t "~&INPUT-EXIT ~S ~S~%" (djos-system::process/exit-code p) (djos-system::win32-windows)))
                           (format t "~&OTHERTEXT-START~%")
                           (format t "~&OTHERTEXT-EXIT ~S~%" (multiple-value-list (djos-system::run-program "/othertext.exe" :root "/w")))
                           (format t "~&QUEUES-START~%")
                           (format t "~&QUEUES-EXIT ~S~%" (multiple-value-list (djos-system::run-program "/queues.exe" :root "/w")))
                           ;; a program that ends with a window open: it is gone once PROCESS-WAIT returns
                           (format t "~&LEFT-OPEN ~S~%" (let next ((tries 20) (left 0))
                                                          (cond ((zerop tries) left)
                                                                (t (djos-system::run-program "/msgwait.exe" :root "/w" :arguments '("leave"))
                                                                   (next (1- tries) (if (djos-system::win32-windows) (1+ left) left)))))))
                         :extra-files (win32-fixture-files '("msgwait" "othertext" "queues"))
                         :memory 1024 :timeout 120))))
    (is (search (format nil "~{~A~%~}" *win32-msgwait-output*) output) "msgwait.exe: ~A"
        (subseq output (or (search "MSGWAIT-START" output) (max 0 (- (length output) 3000)))))
    (is (search (format nil "~{~A~%~}" *win32-othertext-output*) output) "othertext.exe: ~A"
        (subseq output (or (search "OTHERTEXT-START" output) (max 0 (- (length output) 3000)))))
    (is (search (format nil "~{~A~%~}" *win32-queues-output*) output) "queues.exe: ~A"
        (subseq output (or (search "QUEUES-START" output) (max 0 (- (length output) 3000)))))
    (dolist (line '("LEFT-OPEN 0" "MSGWAIT-EXIT (0" "key 1 1 100 65" "button 1 1 201" "other program 1" "  sent 5" "send 0"
                    "INPUT-END" "INPUT-EXIT 0 NIL"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (or (search "MSGWAIT-EXIT" output) (max 0 (- (length output) 3000))))))
    (is (not (search "DJOS lacks" output)) "~A" output)))

(defparameter *win32-paints-output*
  '("hidden:"
    "shown: a 0,0-200,160"
    "covered: b 0,0-100,80"
    "disabled:"
    "enabled:"
    "title:"
    "shown again:"
    "cover moved:"
    "uncovered:"
    "back: b 0,0-100,80"
    "moved:"
    "wider: a 200,0-220,160"
    "taller: a 0,160-220,180"
    "smaller:"
    "same:"
    "no change:"
    "whole shown: whole 0,0-100,100"
    "whole moved:"
    "whole wider: whole 0,0-110,100"
    "invalid"
    "part: a 10,20-30,40"
    "two parts: a 10,20-70,80"
    "all: a 0,0-200,160"
    "redraw: a 10,20-30,40"
    "cut: a 190,150-200,160"
    "nothing:"
    "children"
    "child hidden:"
    "child shown: a 20,20-80,70 c 0,0-60,50"
    "second: a 120,20-160,60 d 0,0-40,40"
    "child moved: a 20,20-80,70"
    "child wider: a 80,90-100,140 c 60,0-80,50"
    "child narrower: a 80,90-100,140"
    "child disabled:"
    "parent away: a 0,0-10,10"
    "parent under: a 30,100-40,110 c 10,10-20,20"
    "child alone: c 0,0-60,50"
    "parent moved:"
    "child gone: a 20,90-80,140"
    "child destroyed: a 120,20-160,60"
    "edit made: a 10,10-60,30"
    "edit text:"
    "edit moved: a 10,10-60,30"
    "edit hidden: a 10,60-60,80"
    "edit shown: a 10,60-60,80"
    "edit destroyed: a 10,60-60,80"
    "cover destroyed:"
    "pixels"
    "covered: b 0,0-100,80"
    "uncovered:"
    "kept 0000ff 000000"
    "moved:"
    "kept 0000ff 000000"
    "clipping"
    "shown: a 0,0-200,160"
    "child made: a 0,0-0,0 c 0,0-60,50"
    "child hidden: a 20,20-80,70"
    "child shown: a 0,0-0,0 c 0,0-60,50"
    "child moved: a 20,20-80,70 c 60,0-70,50"
    "parent alone: a 0,0-200,160"
    "child cut: a 0,0-0,0 d 0,0-20,20"
    "edit made: a 0,0-0,0"
    "edit moved: a 10,100-60,120"
    "edit hidden: a 70,100-120,120"
    "edit shown: a 0,0-0,0"
    "clip 5,6-15,26"
    "validated:"
    "PAINTS-END")
  "What clc-tests/win32/paints.c printed on Windows 11.")

(defparameter *win32-attach-output*
  '("apart"
    "start: main own none, worker theirs none"
    "focus theirs none 5"
    "after: main own none, worker theirs none"
    "capture theirs none 0"
    "after: main own none, worker theirs none"
    "errors"
    "self 0 87"
    "nobody 0 87"
    "not attached 0 87"
    "attached"
    "attach 1"
    "  own killfocus to none"
    "shared: main theirs none, worker theirs none"
    "  theirs killfocus to own"
    "  own setfocus from theirs"
    "  own killfocus to own"
    "  own setfocus from own"
    "focus own own"
    "after: main own none, worker own none"
    "  own killfocus to theirs"
    "  theirs setfocus from own"
    "  theirs killfocus to theirs"
    "  theirs setfocus from theirs"
    "focus theirs theirs"
    "after: main theirs none, worker theirs none"
    "  theirs killfocus to edit"
    "focus edit theirs"
    "after: main edit none, worker edit none"
    "capture own none"
    "after: main edit own, worker edit own"
    "capture theirs own"
    "after: main edit theirs, worker edit theirs"
    "released: main edit none, worker edit none"
    "key 1 1"
    "again"
    "twice 1"
    "detach 1"
    "once: main edit none, worker edit none"
    "detach 1 0"
    "apart: main none none, worker edit none"
    "detach 0 87"
    "key 0 1"
    "the other way"
    "  own setfocus from none"
    "  own killfocus to own"
    "  own setfocus from own"
    "apart: main own none, worker edit none"
    "attach 1"
    "  own killfocus to none"
    "shared: main edit none, worker edit none"
    "focus edit edit"
    "after: main edit none, worker edit none"
    "detach 1"
    "apart: main none none, worker edit none"
    "attach 1"
    "shared: main edit none, worker edit none"
    "ended 0 87"
    "focus own own"
    "main own"
    "ATTACH-END")
  "What clc-tests/win32/attach.c printed on Windows 11.")

(test win32-paints-and-attached-input
  "paints.c: a window's pixels stay while another covers it, moves or goes, and it is moved itself; only what is new gets
WM_PAINT, and for which part.  attach.c: AttachThreadInput, by which threads share the focus, the capture and the key
state, its errors, and what each keeps when they part.  Every line is the one Windows 11 printed."
  (let ((output (remove #\Return
                        (boot-split
                         '((in-package "DJOS-CL-USER")
                           (djos-system::load-warm-modules :verbose nil)
                           (format t "~&PAINTS-START~%")
                           (format t "~&PAINTS-EXIT ~S~%" (multiple-value-list (djos-system::run-program "/paints.exe" :root "/w")))
                           (format t "~&ATTACH-START~%")
                           (format t "~&ATTACH-EXIT ~S~%" (multiple-value-list (djos-system::run-program "/attach.exe" :root "/w")))
                           (format t "~&LEFT ~S ~S~%" (djos-system::win32-windows) djos-system::*w-attachments*))
                         :extra-files (win32-fixture-files '("paints" "attach"))
                         :memory 1024 :timeout 120))))
    (flet ((after (mark) (subseq output (or (search mark output) (max 0 (- (length output) 3000))))))
      (is (search (format nil "~{~A~%~}" *win32-paints-output*) output) "paints.exe: ~A" (after "PAINTS-START"))
      (is (search (format nil "~{~A~%~}" *win32-attach-output*) output) "attach.exe: ~A" (after "ATTACH-START"))
      (is (search "LEFT NIL NIL" output) "~A" (after "ATTACH-EXIT"))
      (is (not (search "DJOS lacks" output)) "~A" output))))

(defparameter *win32-raise-output*
  '("made: c b a, focus c, paints 1 1 1 0"
    "was a"
    "focus a: a c b, focus a, paints 0 0 0 0"
    "was b"
    "focus edit: b a c, focus edit, paints 0 0 0 0"
    "was edit"
    "focus b: b a c, focus b, paints 0 0 0 0"
    "c hidden: b a, focus b, paints 0 0 0 0"
    "c shown inactive: c b a, focus b, paints 0 0 1 0"
    "a hidden: c b, focus b, paints 0 0 0 0"
    "a shown: a c b, focus a, paints 1 0 0 0"
    "c shown again: a c b, focus a, paints 0 0 0 0"
    "b to the top: b a c, focus b, paints 0 0 0 0"
    "was b, active a"
    "a active: a b c, focus a, paints 0 0 0 0"
    "c foreground: c a b, focus c, paints 0 0 0 0"
    "owned made: owned a c b, focus owned, paints 0 0 0 1"
    "focus b: b owned a c, focus b, paints 0 0 0 0"
    "focus owner: owned a b c, focus a, paints 0 0 0 0"
    "focus c: c owned a b, focus c, paints 0 0 0 0"
    "focus owned: owned a c b, focus owned, paints 0 0 0 0"
    "focus owner again: owned a c b, focus a, paints 0 0 0 0"
    "disabled none"
    "focus disabled: owned a c b, focus a, paints 0 0 0 0"
    "owned gone: a c b, focus a, paints 0 0 0 0"
    "b on top: b a c, focus a, paints 0 0 0 0"
    "b at the bottom: a c b, focus a, paints 0 0 0 0"
    "b under a: a b c, focus a, paints 0 0 0 0"
    "c on top and active: c a b, focus c, paints 0 0 0 0"
    "b moved: b c a, focus b, paints 0 0 0 0"
    "a under b: a b c, focus a, paints 0 0 0 0"
    "a at the bottom: b c a, focus a, paints 0 0 0 0"
    "active hidden: b a, focus a, paints 0 0 0 0"
    "c shown inactive: b c a, focus a, paints 0 0 1 0"
    "c hidden: b a, focus a, paints 0 0 0 0"
    "c shown: b c a, focus a, paints 0 0 1 0"
    "combo"
    "made: a b c, focus a, paints 1 0 0 0"
    "made: down 0, dropdown 0 closeup 0 change 0, pixel 000000, size field"
    "down: a b c, focus a, paints 0 0 0 0"
    "down: down 1, dropdown 1 closeup 0 change 0, pixel 000000, size field"
    "selected: a b c, focus a, paints 0 0 0 0"
    "selected: down 1, dropdown 0 closeup 0 change 0, pixel 000000, size field"
    "up: a b c, focus a, paints 0 0 0 0"
    "up: down 0, dropdown 0 closeup 1 change 0, pixel 000000, size field"
    "down: a b c, focus a, paints 0 0 0 0"
    "down: down 1, dropdown 1 closeup 0 change 0, pixel 000000, size field"
    "moved: a b c, focus a, paints 0 0 0 0"
    "moved: down 1, dropdown 0 closeup 0 change 0, pixel 000000, size field"
    "down with focus: a b c, focus combo, paints 0 0 0 0"
    "down: down 1, dropdown 0 closeup 0 change 0, pixel 000000, size field"
    "focus b: b a c, focus b, paints 0 0 0 0"
    "focus lost: down 0, dropdown 0 closeup 1 change 0, pixel 000000, size field"
    "down: b a c, focus b, paints 0 0 0 0"
    "down: down 1, dropdown 1 closeup 0 change 0, pixel 000000, size field"
    "combo hidden: b a c, focus b, paints 1 0 0 0"
    "combo hidden: down 1, dropdown 0 closeup 0 change 0, pixel 000000, size field"
    "down: b a c, focus b, paints 1 0 0 0"
    "combo gone: b a c, focus b, paints 1 0 0 0"
    "RAISE-END")
  "What clc-tests/win32/raise.c printed on Windows 11.")

(test win32-raised-windows-and-lists
  "raise.c: SetFocus, SetActiveWindow, BringWindowToTop, SetWindowPos and ShowWindow bring a window to the top with its
owner and what that owns, and nothing is painted for it; a combo box's list comes down over the windows, stays when they
move, and nothing is painted when it goes: Windows 11's lines.  Then a list longer than its window is clicked on where it
hangs over the desktop, which shows again; and before that a click on a window below another raises it."
  (let ((output (remove #\Return
                        (boot-split
                         '((in-package "DJOS-CL-USER")
                           (djos-system::load-warm-modules :verbose nil)
                           (format t "~&RAISE-START~%")
                           (format t "~&RAISE-EXIT ~S~%" (multiple-value-list (djos-system::run-program "/raise.exe" :root "/w")))
                           (let ((p (djos-system::run-program "/raise.exe" :root "/w" :arguments '("list") :wait nil)))
                             (flet ((pixel (y) (ldb (byte 24 0) (djos-system::canvas-pixel djos-system::*w-screen* 180 y)))
                                    (await-title (title)
                                      (let next ((tries 1000))
                                        (unless (or (zerop tries) (equal title (second (first (djos-system::win32-windows)))))
                                          (sleep 1/50)
                                          (next (1- tries))))))
                               (await-title "click")
                               (djos-system::win32-click 70 90)
                               (await-title "down")
                               ;; the window ends at y 160; the list is at 144 to 244, its row 4 at 210
                               (let ((over (pixel 210)))
                                 (djos-system::win32-click 180 218)
                                 (djos-system::process-wait p)
                                 (format t "~&LIST-PIXELS ~X ~X~%" over (pixel 210)))
                               (format t "~&LIST-LEFT ~S ~S~%" (djos-system::win32-windows) djos-system::*w-popups*))))
                         :extra-files (win32-fixture-files '("raise"))
                         :memory 1024 :timeout 120))))
    (flet ((after (mark) (subseq output (or (search mark output) (max 0 (- (length output) 3000))))))
      (is (search (format nil "~{~A~%~}" *win32-raise-output*) output) "raise.exe: ~A" (after "RAISE-START"))
      (dolist (line '("clicked: b a, focus b, paints 0 0 0 0" "chosen 4" "up: down 0, dropdown 1 closeup 1 change 1" "LIST-PIXELS FFFFFF 8080" "LIST-LEFT NIL NIL"))
        (is (search line output) "Missing ~A: ~A" line (after "RAISE-EXIT")))
      (is (not (search "DJOS lacks" output)) "~A" output))))

(defparameter *win32-activate-output*
  '("ACTIVATE"
    "b shown: active b focus b"
    "  a frame0: a a"
    "  a active0(b): a a"
    "  b frame1: b a"
    "  b active1(a): b a"
    "  a unfocus(b): b b"
    "  b focus(a): b b"
    "c shown: active c focus c"
    "  b frame0: b b"
    "  b active0(c): b b"
    "  c frame1: c b"
    "  c active1(b): c b"
    "  b unfocus(c): c c"
    "  c focus(b): c c"
    "was c"
    "a active: active a focus a"
    "  c frame0: c c"
    "  c active0(a): c c"
    "  a frame1: a c"
    "  a active1(c): a c"
    "  c unfocus(a): a a"
    "  a focus(c): a a"
    "a again: active a focus a"
    "focus b: active b focus b"
    "  a frame0: a a"
    "  a active0(b): a a"
    "  b frame1: b a"
    "  b active1(a): b a"
    "  a unfocus(b): b b"
    "  b focus(a): b b"
    "  b unfocus(b): b b"
    "  b focus(b): b b"
    "focus edit: active b focus edit"
    "  b unfocus(edit): b edit"
    "  edit focus(b): b edit"
    "focus c: active c focus c"
    "  b frame0: b edit"
    "  b active0(c): b edit"
    "  c frame1: c edit"
    "  c active1(b): c edit"
    "  edit unfocus(c): c c"
    "  c focus(edit): c c"
    "  c unfocus(c): c c"
    "  c focus(c): c c"
    "focus edit from c: active b focus edit"
    "  c frame0: c c"
    "  c active0(b): c c"
    "  b frame1: b c"
    "  b active1(c): b c"
    "  c unfocus(b): b b"
    "  b focus(c): b b"
    "  b unfocus(edit): b edit"
    "  edit focus(b): b edit"
    "a to the top: active a focus a"
    "  b frame0: b edit"
    "  b active0(a): b edit"
    "  a frame1: a edit"
    "  a active1(b): a edit"
    "  edit unfocus(a): a a"
    "  a focus(edit): a a"
    "b foreground: active b focus b"
    "  a frame0: a a"
    "  a active0(b): a a"
    "  b frame1: b a"
    "  b active1(a): b a"
    "  a unfocus(b): b b"
    "  b focus(a): b b"
    "c by SetWindowPos: active c focus c"
    "  b frame0: b b"
    "  b active0(c): b b"
    "  c frame1: c b"
    "  c active1(b): c b"
    "  b unfocus(c): c c"
    "  c focus(b): c c"
    "a on top only: active c focus c"
    "b, which moves the focus: active b focus edit"
    "  c frame0: c c"
    "  c active0(b): c c"
    "  b frame1: b c"
    "  b active1(c): b c"
    "  c unfocus(edit): b edit"
    "  edit focus(c): b edit"
    "was b"
    "b refuses: active b focus edit"
    "  b frame0: b edit"
    "b and a: active a focus a"
    "  b frame0: b edit"
    "  b active0(a): b edit"
    "  a frame1: a edit"
    "  a active1(b): a edit"
    "  edit unfocus(a): a a"
    "  a focus(edit): a a"
    "a hidden: active b focus b"
    "  a frame0: a a"
    "  a active0(b): a a"
    "  b frame1: b a"
    "  b active1(a): b a"
    "  a unfocus(b): b b"
    "  b focus(a): b b"
    "a shown inactive: active b focus b"
    "a shown again: active b focus b"
    "owned made: active owned focus owned"
    "  b frame0: b b"
    "  b active0(other): b b"
    "  other frame1: other b"
    "  other active1(b): other b"
    "  b unfocus(other): other other"
    "  other focus(b): other other"
    "owner active: active a focus a"
    "  owned frame0: owned owned"
    "  owned active0(a): owned owned"
    "  a frame1: a owned"
    "  a active1(owned): a owned"
    "  owned unfocus(a): a a"
    "  a focus(owned): a a"
    "owned active: active owned focus owned"
    "  a frame0: a a"
    "  a active0(owned): a a"
    "  owned frame1: owned a"
    "  owned active1(a): owned a"
    "  a unfocus(owned): owned owned"
    "  owned focus(a): owned owned"
    "owner disabled: active owned focus owned"
    "owned gone: active a focus a"
    "  owned frame0: owned owned"
    "  owned active0(a): owned owned"
    "  a frame1: a owned"
    "  a active1(owned): a owned"
    "  owned unfocus(a): a a"
    "  a focus(owned): a a"
    "focus edit again: active b focus edit"
    "  a frame0: a a"
    "  a active0(b): a a"
    "  b frame1: b a"
    "  b active1(a): b a"
    "  a unfocus(b): b b"
    "  b focus(a): b b"
    "  b unfocus(edit): b edit"
    "  edit focus(b): b edit"
    "result 7"
    "dialog over b: active b focus b"
    "  b frame0: b edit"
    "  b active0(dialog): b edit"
    "  dialog frame1: dialog edit"
    "  dialog active1(b): dialog edit"
    "  edit unfocus(button): dialog button"
    "  dialog focus(button): dialog dialog"
    "  dialog frame0: dialog dialog"
    "  dialog active0(b): dialog dialog"
    "  b frame1: b dialog"
    "  b active1(dialog): b dialog"
    "  dialog unfocus(b): b b"
    "  b focus(dialog): b b"
    "c active: active c focus c"
    "  b frame0: b b"
    "  b active0(c): b b"
    "  c frame1: c b"
    "  c active1(b): c b"
    "  b unfocus(c): c c"
    "  c focus(b): c c"
    "c gone: active b focus b"
    "  c frame0: c c"
    "  c active0(b): c c"
    "  b frame1: b c"
    "  b active1(c): b c"
    "  c unfocus(b): b b"
    "  b focus(c): b b"
    "b active: active b focus b"
    "a gone: active b focus b"
    "b gone: active none focus none"
    "  b frame0: b b"
    "  b active0(none): b b"
    "  b unfocus(none): none none"
    "ACTIVATE-END 4")
  "What clc-tests/win32/activate.c printed on Windows 11.")

(test win32-activation
  "activate.c (D201): when another of a program's windows becomes active, by SetActiveWindow, SetFocus, showing, hiding,
destroying or a modal dialog, both hear WM_NCACTIVATE and WM_ACTIVATE with the other's handle before the focus moves, and one
may refuse: Windows 11's lines.  Then clicks inside a window and on a caption, WA_CLICKACTIVE."
  (let ((output (remove #\Return
                        (boot-split
                         '((in-package "DJOS-CL-USER")
                           (djos-system::load-warm-modules :verbose nil)
                           (format t "~&ACTIVATE-EXIT ~S~%" (multiple-value-list (djos-system::run-program "/activate.exe" :root "/w")))
                           (dolist (y '(150 90))                         ; the client area, the caption
                             (let ((p (djos-system::run-program "/activate.exe" :root "/w" :arguments '("click") :wait nil)))
                               (let next ((tries 1000))
                                 (unless (or (zerop tries) (find "click" (djos-system::win32-windows) :key #'second :test #'equal))
                                   (sleep 1/50)
                                   (next (1- tries))))
                               (format t "~&CLICK ~D~%" y)
                               (djos-system::win32-click 100 y)
                               (djos-system::process-wait p)))
                           (format t "~&ACTIVATE-LEFT ~S~%" (djos-system::win32-windows)))
                         :extra-files (win32-fixture-files '("activate"))
                         :memory 1024 :timeout 120)))
        (clicked (format nil "clicked: active a focus a~%~{  ~A~%~}"
                         '("b frame0: b b" "b active0(a): b b" "a frame1: a b" "a active2(b): a b" "b unfocus(a): a a" "a focus(b): a a"))))
    (flet ((after (mark) (subseq output (or (search mark output) (max 0 (- (length output) 3000))))))
      (is (search (format nil "~{~A~%~}" *win32-activate-output*) output) "activate.exe: ~A" (after "ACTIVATE"))
      (is (search clicked (after "CLICK 150")) "Inside: ~A" (after "CLICK 150"))
      (is (search clicked (after "CLICK 90")) "On the caption: ~A" (after "CLICK 90"))
      (is (search "ACTIVATE-LEFT NIL" output) "~A" (after "CLICK 90"))
      (is (not (search "DJOS lacks" output)) "~A" output))))

(defparameter *keyboard-forms*
  (append *guest-mouse-forms*
          '((defvar *keys-asked* 0)
            (defun press (&rest names)
              "Have the host press and let go each of QEMU's keys NAMES, one after another."
              (dolist (name names)
                (format t "~&KEY ~D ~A~%" (incf *keys-asked*) name)
                ;; the key is let go 100 ms after the host saw the line; its lines come before the next request's
                (sleep 0.7)))
            (defun console-keys (what)
              "Print the keys that went down since the last call and came to the console."
              (format t "~&CONSOLE ~A ~S~%" what
                      (let next ((codes '()))
                        (let ((event (djos-system::key-event-dequeue)))
                          (cond ((null event) (reverse codes))
                                ((eq (djos-system::key-event-state event) :down) (next (cons (djos-system::key-event-code event) codes)))
                                (t (next codes)))))))
            (defun captions (what)
              "Print the color of each window's caption, by title: blue with the keyboard, gray without."
              (sleep 0.3)
              (format t "~&CAPTIONS ~A~{ ~A~}~%" what
                      (mapcar (lambda (window)
                                (destructuring-bind (title (x y &rest size) &rest more) (rest window)
                                  (declare (ignore size more))
                                  (format nil "~A ~(~6,'0X~)" title
                                          (ldb (byte 24 0) (djos-system::canvas-pixel djos-system::*w-screen* (+ x 200) (+ y 8))))))
                              (sort (djos-system::win32-windows) #'< :key #'first))))
            (djos-system::load-warm-modules :verbose nil)
            (djos-system::set-keyboard-layout :qwerty)
            ;; this kernel has no console, and the firmware leaves the i8042 sending scan-code set 2: translate to set 1
            (djos-system::i8042-hold-keyboard)
            (djos-system::i8042-write #x64 #x20)
            (let ((config (djos-system::i8042-reply nil)))
              (djos-system::i8042-write #x64 #x60)
              (djos-system::i8042-write #x60 (logior (logand config (lognot #x10)) #x40)))
            (let ((flags (+ (djos-system::static-space-base) #.(djos-constants:static-offset :console)
                            #.(djos-constants:console-offset :flags))))
              (djos-system::%mem-set32 flags (logior (djos-system::%mem-ref32 flags) 4)))
            (djos-system::start-console-monitor)
            (press "x")
            (console-keys "before")
            (let ((p (djos-system::run-program "/keys.exe" :root "/w" :wait nil)) (q nil))
              (djos-system::win32-wait-idle p)
              (press "a" "shift-b" "ctrl-s" "ctrl-shift-s" "s" "ctrl-c" "ret" "alt-h" "f2" "h" "i" "shift-1" "backspace" "left")
              (console-keys "first")
              (setq q (djos-system::run-program "/keys.exe" :root "/w" :arguments '("other") :wait nil))
              (djos-system::win32-wait-idle q)
              (press "z")
              (captions "second")
              (press "scroll_lock" "q")
              (console-keys "switched")
              (captions "switched")
              (press "scroll_lock" "w")
              (mouse-to 500 150) (mouse-buttons 1 1 q) (mouse-buttons 0 0 q)
              (press "e")
              (mouse-to 500 400) (mouse-buttons 1 1 q) (mouse-buttons 0 0 q)
              (press "r")
              (console-keys "clicked")
              (djos-system::set-keyboard-layout :lisp-dvorak)
              (press "alt-tab" "k" "alt-f4")
              (format t "~&FIRST-EXIT ~S~%" (progn (djos-system::process-wait p) (djos-system::process/exit-code p)))
              (press "m")
              (console-keys "closed")
              (press "alt-tab" "alt-f4")
              (format t "~&SECOND-EXIT ~S~%" (progn (djos-system::process-wait q) (djos-system::process/exit-code q))))
            (press "y")
            (console-keys "after")
            (djos-system::stop-console-monitor)
            (format t "~&KEYS-DONE~%")))
  "Guest forms for WIN32-KEYBOARD: a keys.exe, then a second one, typed at on QEMU's keyboard.")

(defparameter *keyboard-first-heard*
  (concatenate 'string "keys: heard app1/none frame1/none active1/none main-focus/main main-unfocus/edit edit-focus/edit"
               " frame0/edit active0/edit app0/edit edit-unfocus/none"          ; the second program shows its window
               " app1/edit frame1/edit active1/edit edit-focus/edit"            ; Scroll Lock
               " frame0/edit active0/edit app0/edit edit-unfocus/none"          ; a click on the second program
               " app1/edit frame1/edit active1/edit edit-focus/edit")           ; Alt+Tab
  "What the first program of WIN32-KEYBOARD heard of the keyboard (D200).")

(defparameter *keyboard-second-heard*
  (concatenate 'string "other: heard app1/none frame1/none active1/none main-focus/main"
               " frame0/main active0/main app0/main main-unfocus/none"          ; Scroll Lock, to the console
               " app1/main frame1/main active1/main main-focus/main"            ; a click on it
               " frame0/main active0/main app0/main main-unfocus/none"          ; a click beside the windows
               " app1/main frame1/main active1/main main-focus/main")           ; Alt+Tab
  "What the second program of WIN32-KEYBOARD heard of the keyboard (D200).")

(defparameter *keyboard-lines*
  `("CONSOLE before (#\\x)"
    ;; the first program
    "keys: main down 65 scan 30" "keys: main char 97 scan 0" "keys: main up 65 scan 30"
    "keys: main down 16 scan 42 shift" "keys: main down 66 scan 48 shift" "keys: main char 66 scan 0 shift"
    "keys: main down 83 scan 31 ctrl" "keys: command 7" "keys: main down 83 scan 31 shift ctrl" "keys: command 8"
    "keys: main down 83 scan 31" "keys: main char 115 scan 0"
    "keys: main down 67 scan 46 ctrl" "keys: main char 3 scan 0 ctrl" "keys: main down 13 scan 28" "keys: main char 13 scan 0"
    "keys: main sysdown 18 scan 56" "keys: main sysdown 72 scan 35" "keys: main syschar 104 scan 0"
    "keys: main down 113 scan 60" "keys: edit up 113 scan 60" "keys: edit down 72 scan 35" "keys: edit char 104 scan 0"
    "keys: edit char 105 scan 0" "keys: edit char 33 scan 0 shift" "keys: edit down 8 scan 14" "keys: edit char 8 scan 0"
    "keys: edit down 37 scan 331"
    "CONSOLE first NIL"
    ;; the second one takes the keyboard, the switching key gives it to the console and then to the first
    "other: main down 90 scan 44" "other: main char 122 scan 0" "CAPTIONS second keys 808080 other 000080"
    "CONSOLE switched (#\\q)" "CAPTIONS switched keys 808080 other 808080"
    "keys: edit down 87 scan 17" "keys: edit char 119 scan 0"
    ;; a click on the second one, and one beside them
    "other: main down 69 scan 18" "CONSOLE clicked (#\\r)"
    ;; Dvorak: the key of QWERTY's K types T
    "keys: edit down 84 scan 37" "keys: edit char 116 scan 0" "keys: edit sysdown 115 scan 62" "keys: edit \"hiwt\"" ,*keyboard-first-heard*
    "FIRST-EXIT 3" "CONSOLE closed (#\\m)" "other: edit \"\"" ,*keyboard-second-heard* "SECOND-EXIT 3" "CONSOLE after (#\\f)" "KEYS-DONE")
  "What WIN32-KEYBOARD's guest prints, in this order, other lines between them.")

(test win32-keyboard
  "D198: the keyboard types at Win32 programs.  Keys pressed on QEMU's PS/2 keyboard through its monitor reach the program
that has the keyboard, with their scan codes, by the layout, and TranslateMessage makes their characters; accelerators ask
for their modifiers; an edit control takes text; Alt+F4 closes.  A new program takes the keyboard, Scroll Lock and Alt+Tab
move it on, a click takes it to a window or the console, and it is the console's when the program's windows are gone.
D200: each program hears when it gets and loses the keyboard, by WM_ACTIVATEAPP, WM_ACTIVATE, WM_SETFOCUS and WM_KILLFOCUS."
  (let* ((asked 0)
         (output (remove #\Return
                         (boot-with-mouse *keyboard-forms* 45983
                                          (lambda (monitor serial)
                                            (dolist (line (text-lines (subseq serial 0 (or (position #\Newline serial :from-end t) 0))))   ; the whole ones
                                              (when (eql 0 (search "KEY " line))
                                                (let* ((space (position #\Space line :start 4))
                                                       (n (and space (parse-integer line :start 4 :end space :junk-allowed t))))
                                                  (when (and n (> n asked))
                                                    (setq asked n)
                                                    (format monitor "sendkey ~A~%" (string-trim '(#\Return #\Space) (subseq line space)))
                                                    (finish-output monitor))))))
                                          :extra-files (win32-fixture-files '("keys"))
                                          :memory 1024 :timeout 120)))
         (at 0))
    (dolist (line *keyboard-lines*)
      (let ((found (search line output :start2 at)))
        (is (not (null found)) "Missing ~A after: ~A" line (subseq output at (min (length output) (+ at 1500))))
        (when found (setq at (+ found (length line))))))
    (is (not (search "DJOS lacks" output)))
    (is (not (search "keys: main char 19" output)) "An accelerator's key typed its character")))

(test console-under-windows
  "D199: on the listener disk the console's text is the desktop.  Sixty long lines scroll by under a window whose pixels stay as
they were, and show on both sides of it; what it covered shows once it is closed, and the scrollback and the cursor
still work after that."
  (let* ((directory (merge-pathnames "djos-console-windows/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory :name "djos-genesis-windows"))
         (data (merge-pathnames "data.img" directory))
         (shots (mapcar (lambda (k) (merge-pathnames (format nil "shot-~D.ppm" k) directory)) '(0 1 2 3)))
         (lines "(progn (dotimes (i 60) (format t \"~&LINE ~D ~A~%\" (+ 100 i) (make-string 65 :initial-element #\\m))) (sleep 1/2) (values))"))
    (djos-disk-image:write-data-disk data :size-mib 64 :cluster-bytes 512
                                          :files (list (cons "keys.exe" (read-octets-file (djos-build-file "clc-tests/win32/keys.exe")))))
    (unwind-protect
         (let ((output (listener-session
                        image
                        `("(progn (defvar *p* (run-program \"/data/keys.exe\" :wait nil :terminal nil :output (make-string-output-stream))) (win32-wait-idle *p*) (sleep 1/2) (values))"
                          (:screen ,(first shots)) ,lines
                          (:screen ,(second shots)) "(progn (win32-key 115 :process *p* :alt t) (djos-system::process-wait *p*) (sleep 1/2) (list :windows (win32-windows)))"
                          (:screen ,(third shots)) (:press ("pgup")) (:screen ,(fourth shots)) "(quit)")
                        :port (djos-kernel::qemu-port 45985) :timeout 200 :memory 2048
                        :qemu-arguments (list "-drive" (format nil "file=~A,format=raw,if=none,id=data" (namestring data))
                                              "-device" "virtio-blk-pci,drive=data,disable-legacy=on" "-nic" "none"))))
           (is (search "(:WINDOWS NIL)" output) "~A" (subseq output (max 0 (- (length output) 3000))))
           (flet ((window-pixels (path)      ; keys.exe's window: 300 by 160 at 20, 40
                    (multiple-value-bind (width height rgb) (read-ppm path)
                      (declare (ignore height))
                      (mapcan (lambda (y) (coerce (subseq rgb (* 3 (+ (* y width) 20)) (* 3 (+ (* y width) 320))) 'list))
                              (integer-range 40 200))))
                  (numbered (path)           ; the numbers of the whole lines that show
                    (mapcar (lambda (line) (parse-integer line :start 5 :junk-allowed t))
                            (remove-if-not (lambda (line)
                                             (and (eql 0 (search "LINE " line)) (search (make-string 65 :initial-element #\m) line)))
                                           (screen-lines path)))))
             (let ((before (window-pixels (first shots))) (lines (screen-lines (second shots))) (after (numbered (third shots))))
               (is (> (length (remove-duplicates before)) 2) "The window does not show")
               (is (equal before (window-pixels (second shots))) "The console drew over the window")
               ;; rows 3 to 11 are partly covered, columns 3 to 39; the lines end before the mouse pointer, in the middle
               (is (every (lambda (line) (and (= (length line) 74) (string= (make-string 29 :initial-element #\m) (subseq line 45))))
                          (subseq lines 3 12))
                   "Beside the window: ~{~A~%~}" (subseq lines 0 14))
               (is (> (length after) 40) "~S" after)
               (is (equal after (integer-range (first after) 160)) "Lines missing where the window was: ~S" after)
               (let ((back (numbered (fourth shots))))
                 (is (and back (< (first back) (first after))) "Page Up: ~S after ~S" back after)))))
      (mapc (lambda (path) (ignore-errors (delete-file path))) (cons data shots)))))

(defparameter *win32-owned-output*
  '("one owned: b:destroy(2,hidden,first hidden) b:ncdestroy a:destroy(1,hidden,first hidden) a:ncdestroy | left, focus none"
    "chain: d:destroy(5,hidden,first hidden) d:ncdestroy c:destroy(4,hidden,first hidden) c:ncdestroy b:destroy(3,hidden,first hidden) b:ncdestroy a:destroy(2,hidden,first hidden) a:ncdestroy | left other, focus other"
    "  cleanup: other:destroy(1,hidden,first hidden) other:ncdestroy"
    "middle: c:destroy(4,hidden,first shown) c:ncdestroy b:destroy(3,hidden,first shown) b:ncdestroy | left a x, focus x"
    "  cleanup: a:destroy(2,hidden,first hidden) a:ncdestroy"
    "  cleanup: x:destroy(1,hidden,first hidden) x:ncdestroy"
    "children: b:destroy(4,hidden,first hidden) bkid:destroy(4,hidden,first hidden) bkid:ncdestroy b:ncdestroy a:destroy(2,hidden,first hidden) kid:destroy(2,hidden,first hidden) kid:ncdestroy a:ncdestroy | left, focus none"
    "owner is a child's top: kid:destroy(3,hidden,first shown) kid:ncdestroy | left a b, focus b"
    "  cleanup: b:destroy(2,hidden,first hidden) b:ncdestroy a:destroy(1,hidden,first hidden) a:ncdestroy"
    "hidden owned: b:destroy(2,hidden,first hidden) b:ncdestroy a:destroy(1,hidden,first hidden) a:ncdestroy | left, focus none"
    "WM_CLOSE: a:close b:destroy(2,hidden,first hidden) b:ncdestroy a:destroy(1,hidden,first hidden) a:ncdestroy | left, focus none"
    "owned refuses to close: b:destroy(2,hidden,first hidden) b:ncdestroy a:destroy(1,hidden,first hidden) a:ncdestroy | left, focus none"
    "destroyed while destroying: c:destroy(3,hidden,first hidden) b:destroy(3,hidden,first hidden) b:ncdestroy c:ncdestroy a:destroy(1,hidden,first hidden) a:ncdestroy | left, focus none"
    "not owned: a:destroy(2,hidden,first hidden) a:ncdestroy | left b, focus b"
    "  cleanup: b:destroy(1,hidden,first hidden) b:ncdestroy"
    "dialog: dialog:destroy a:destroy(1,hidden,first hidden) a:ncdestroy | left, focus none"
    "only what is owned: b:destroy(3,hidden,first shown) b:ncdestroy | left a other, focus a"
    "  cleanup: a:destroy(2,hidden,first hidden) a:ncdestroy"
    "  cleanup: other:destroy(1,hidden,first hidden) other:ncdestroy"
    "modal: modal:destroy a:destroy(1,hidden,first hidden) a:ncdestroy result 0 | left, focus none"
    "another thread's: a:destroy(1,hidden,first hidden) a:ncdestroy | left, focus none"
    "  its window: there, shown"
    "OWNED-END")
  "What clc-tests/win32/owned.c printed on Windows 11.")

(test win32-owned-windows
  "owned.c: with a window go the windows it owns, theirs and its children, each hearing its messages in Windows 11's
order, whether by DestroyWindow or WM_CLOSE; a modal dialog's loop ends when its owner is destroyed; another
thread's window stays; and the focus is where Windows leaves it (D195).  Nothing is left after."
  (let ((output (remove #\Return
                        (boot-split
                         '((in-package "DJOS-CL-USER")
                           (djos-system::load-warm-modules :verbose nil)
                           (format t "~&OWNED-START~%")
                           (djos-system::run-program "/owned.exe" :root "/w")
                           (format t "~&OWNED-END~%~&OWNED-LEFT ~S~%" (djos-system::win32-windows)))
                         :extra-files (win32-fixture-files '("owned"))
                         :memory 1024 :timeout 60))))
    (is (search (format nil "~{~A~%~}" *win32-owned-output*) output)
        "owned.exe: ~A" (subseq output (or (search "OWNED-START" output) (max 0 (- (length output) 3000)))))
    (is (search "OWNED-LEFT NIL" output))
    (is (not (search "DJOS lacks" output)) "~A" output)))

(test win32-dialogs
  "D154: a Windows program whose user interface is modal (clc-tests/win32/dialog.cpp): a dialog from its resources
with edit fields, a check box, radio buttons and push buttons, set up by its WM_INITDIALOG and read back by the
dialog item functions once OK is clicked; a Yes/No/Cancel message box answered with Enter (its default button is
the second), an OK one with Escape; a dialog from a template in memory; a template that is missing.  The script
clicks controls by their text and types into the name field.  Then a dialog of list and combo boxes, a multi-line
field, a progress bar, a trackbar and an up-down control with its buddy, driven by clicks, keys and mnemonics, and
a message box it owns, during which it is disabled and a click on it is lost.  Then nothing is left: windows,
dialogs, controls, frames."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/dialog.lisp")
                     (error (e) (format t "~&DIALOG-ERROR ~A~%" e))))
                 :extra-files (cons (cons "/dialog.lisp" (uiop:read-file-string
                                                          (asdf:system-relative-pathname "djos-clc" "programs/win32-dialog-test.lisp")))
                                    (win32-fixture-files '("dialog")))
                 :memory 1024 :timeout 300)))
    (dolist (line '("DIALOG START" "INIT 102 1"
                    "FORM-SHOWN (\"Lisp form\" ((:STATIC \"&Name:\") (:EDIT \"Lisp\") (:STATIC \"Count:\") (:EDIT \"42\") (:CHECKBOX \"&Remember\") (:GROUP \"Colour\") (:RADIO \"Red\") (:RADIO \"Blue\") (:DEFAULT-BUTTON \"OK\") (:BUTTON \"Cancel\")))"
                    "CHECK 1"
                    "FORM-STATE ((\"&Name:\" 0) (\"Lisp DJOS\" 0) (\"Count:\" 0) (\"42\" 0) (\"&Remember\" 1) (\"Colour\" 0) (\"Red\" 1) (\"Blue\" 0) (\"OK\" 0) (\"Cancel\" 0))"
                    "FORM Lisp DJOS Lisp 42 1 1 1 0" "DIALOG RESULT 42"
                    "BOX-SHOWN (\"Dialog test\" ((:STATIC \"Save the changes to the form?\") (:BUTTON \"&Yes\") (:DEFAULT-BUTTON \"&No\") (:BUTTON \"Cancel\")))"
                    "MESSAGEBOX 7"
                    "BOX-A-SHOWN (\"Dialog test\" ((:STATIC \"Nothing to save.\") (:DEFAULT-BUTTON \"OK\")))"
                    "MESSAGEBOX-A 1" "SMALL Small one 3"
                    "SMALL-SHOWN (\"Small one\" ((:STATIC \"Press Enter\") (:DEFAULT-BUTTON \"Go\")))"
                    "INDIRECT 5" "MISSING -1 1813" "MORE INIT 4 Apricot 3 1 5"
                    "MORE-SHOWN (\"More controls\" ((:STATIC \"&Fruit:\" 0) (:LIST \"\" 0) (:STATIC \"&Size:\" 0) (:COMBO \"Medium\" 1) (:STATIC \"&Notes:\" 0) (:EDIT \"first line\" 0) (:PROGRESS \"\" 30) (:TRACKBAR \"\" 4) (:STATIC \"&Quantity:\" 0) (:EDIT \"5\" 0) (:UPDOWN \"\" 5) (:BUTTON \"&Ask\" 0) (:DEFAULT-BUTTON \"&Done\" 0)))"
                    "LIST 2" "COMBO 2" "COMBO DOWN" "COMBO 0" "TRACK 5" "TRACK 6"
                    "SPIN 6" "SPIN 7"
                    "MORE-STATE (\"More controls\" ((:STATIC \"&Fruit:\" 0) (:LIST \"\" 2) (:STATIC \"&Size:\" 0) (:COMBO \"Small\" 0) (:STATIC \"&Notes:\" 0) (:EDIT \"first line|/second\" 0) (:PROGRESS \"\" 30) (:TRACKBAR \"\" 6) (:STATIC \"&Quantity:\" 0) (:EDIT \"7\" 0) (:UPDOWN \"\" 7) (:BUTTON \"&Ask\" 0) (:DEFAULT-BUTTON \"&Done\" 0)))"
                    "ASKING NIL \"More\"" "More: Really?" "ASK 1 1" "ASKED T"
                    "MORE Apple 77 Small first line|/second lines 2 progress 40 track 6 qty 7 spin 7" "MORE RESULT 7"
                    "DIALOG-EXIT 0" "DIALOG-END 0 0 0 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))
    (let ((loop-at (search "#S(PROCESS" output)))
      (is (null loop-at) "A process was printed: ~A" (and loop-at (subseq output (max 0 (- loop-at 2500)) loop-at))))
    (dolist (bad '("DIALOG-ERROR" "DIALOG-TIMEOUT" "DJOS lacks"))
      (is (not (search bad output)) "~A" output))))

(test win32-controls
  "D156: controls are windows (clc-tests/win32/controls.cpp): an ordinary window makes a label, an edit field, a
check box, a list box and push buttons with CreateWindowExW in its WM_CREATE; the edit field is subclassed with
SetWindowLongPtrW, its old procedure called with CallWindowProcW; IsDialogMessageW in the message loop gives Tab,
Space, Enter and an Alt mnemonic their dialog meanings.  Clicks and typing reach the controls; ShowWindow hides the
list; the children are gone with their parent.  Then nothing is left: windows, hosts, controls, frames."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/controls.lisp")
                     (error (e) (format t "~&CONTROLS-ERROR ~A~%" e))))
                 :extra-files (cons (cons "/controls.lisp" (uiop:read-file-string
                                                            (asdf:system-relative-pathname "djos-clc" "programs/win32-controls-test.lisp")))
                                    (win32-fixture-files '("controls")))
                 :memory 1024 :timeout 300)))
    (dolist (line '("CREATED 10 12 1 1 1"
                    "CONTROLS-SHOWN (\"Controls\" ((15 :STATIC \"&Name:\" 0) (10 :EDIT \"\" 0) (11 :CHECKBOX \"&Loud\" 0) (13 :LIST \"\" -1) (14 :BUTTON \"&Hide list\" 0) (12 :DEFAULT-BUTTON \"&Go\" 0)))"
                    "PICKED 1" "HIDDEN 0"
                    "CONTROLS-STATE (\"Controls\" ((15 :STATIC \"&Name:\" 0) (10 :EDIT \"abcDE\" 0) (11 :CHECKBOX \"&Loud\" 1) (14 :BUTTON \"&Hide list\" 0) (12 :DEFAULT-BUTTON \"&Go\" 0)))"
                    "GO abcDE typed 6 loud 1 go 90x28" "DESTROYED 1" "CHILD GONE 0"
                    "CONTROLS-EXIT 0" "CONTROLS-END 0 0 0 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))
    (let ((loop-at (search "#S(PROCESS" output)))
      (is (null loop-at) "A process was printed: ~A" (and loop-at (subseq output (max 0 (- loop-at 2500)) loop-at))))
    (dolist (bad '("CONTROLS-ERROR" "CONTROLS-TIMEOUT" "DJOS lacks"))
      (is (not (search bad output)) "~A" output))))

(test win32-child-windows
  "D157: child windows of a registered class (clc-tests/win32/children.cpp): two panels inside a window, a third
inside the first and a BUTTON inside the second.  IDs, parents, GetDlgItem, IsChild, GetAncestor, ScreenToClient and
EnumChildWindows answer as on Windows, and they paint parent first.  A click reaches the innermost panel under the
pointer in its client coordinates, SetFocus sends WM_KILLFOCUS and WM_SETFOCUS, and characters go to the focus.  The
button moves the first panel, and the panel inside it moves along.  Escape destroys the window, its children after
it.  Then nothing is left: windows, hosts, controls, frames."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/children.lisp")
                     (error (e) (format t "~&CHILDREN-ERROR ~A~%" e))))
                 :extra-files (cons (cons "/children.lisp" (uiop:read-file-string
                                                            (asdf:system-relative-pathname "djos-clc" "programs/win32-children-test.lisp")))
                                    (win32-fixture-files '("children")))
                 :memory 1024 :timeout 300)))
    (dolist (line '("CREATED 23 1 1 1 1 20 20 4" "PAINTED 0" "PAINTED 21" "PAINTED 23" "PAINTED 22"
                    "CHILDREN-SHOWN 1 (22 21)" "CLICK 23 27 17" "FOCUS 23" "CHAR 23 q focus 1"
                    "CLICK 21 100 80" "UNFOCUS 23" "FOCUS 21" "UNFOCUS 21" "PRESSED 22" "MOVED 10 120 INNER 20 20"
                    "CHILDREN-MOVED (10 120)" "CLICK 23 1 1"
                    "DESTROY 0 1" "DESTROY 21 1" "DESTROY 22 1" "DESTROY 23 1" "GONE 0 0"
                    "CHILDREN-EXIT 0" "CHILDREN-END 0 0 0 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))
    (is (< (search "PAINTED 0" output) (search "PAINTED 21" output) (search "PAINTED 23" output)) "Paint order: ~A" output)
    (is (< (search "DESTROY 0 1" output) (search "DESTROY 21 1" output)) "Destroy order: ~A" output)
    (let ((loop-at (search "#S(PROCESS" output)))
      (is (null loop-at) "A process was printed: ~A" (and loop-at (subseq output (max 0 (- loop-at 2500)) loop-at))))
    (dolist (bad '("CHILDREN-ERROR" "CHILDREN-TIMEOUT" "DJOS lacks"))
      (is (not (search bad output)) "~A" output))))

(test win32-family
  "D158: clipping, colors, adoption and the dialog manager across child windows (clc-tests/win32/family.cpp).  The
screen shows the main window's red only outside its children (WS_CLIPCHILDREN), panel A's green only where panel B
does not overlap it (WS_CLIPSIBLINGS), A's \"Hi\" in blue by TextOut, and A's label and check box on the yellow
its WM_CTLCOLORSTATIC answered.  IsDialogMessageW tabs from A's field to its check box (A is a
WS_EX_CONTROLPARENT) and on to the main window's Adopt button, which Enter presses: SetParent moves B into A, where
it is clipped.  An Alt mnemonic reaches the check box inside A.  A modal dialog from a memory template makes its
first item, a panel of the program's class, a child window that is painted and clicked; its WM_CTLCOLORDLG
colors it.  Escape sends IDCANCEL to the main window.  Then nothing is left."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/family.lisp")
                     (error (e) (format t "~&FAMILY-ERROR ~A~%" e))))
                 :extra-files (cons (cons "/family.lisp" (uiop:read-file-string
                                                          (asdf:system-relative-pathname "djos-clc" "programs/win32-family-test.lisp")))
                                    (win32-fixture-files '("family")))
                 :memory 1024 :timeout 300)))
    (dolist (line '("CREATED 41 42 00ffffff" "PAINTED 0" "PAINTED 41" "PAINTED 42"
                    "FAMILY-SHOWN (42 41)"
                    "FAMILY-COLORS (:RED :GREEN :BLUE :BLUE :YELLOW :YELLOW)" "FAMILY-HI T T"
                    "OK 1" "ADOPTED 1 1 150 60" "FAMILY-ADOPTED (41) (:BLUE :RED :RED)" "OK 0"
                    "DIALOG INIT 51" "PAINTED 51" "FAMILY-DIALOG \"Family\" :CYAN :MAGENTA" "CLICK 51 60 30" "DIALOG 1"
                    "CANCEL" "GONE 0 0" "FAMILY-EXIT 0" "FAMILY-END 0 0 0 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))
    (let ((loop-at (search "#S(PROCESS" output)))
      (is (null loop-at) "A process was printed: ~A" (and loop-at (subseq output (max 0 (- loop-at 2500)) loop-at))))
    (dolist (bad '("FAMILY-ERROR" "FAMILY-TIMEOUT" "DJOS lacks"))
      (is (not (search bad output)) "~A" output))))

(test win32-common-controls
  "D159: comctl32's tab control, list view, tree view and tooltips, controls inside controls, Shift+Tab, and GDI's
shapes, pens, fonts and regions (clc-tests/win32/common.cpp).  The start-up, region and pixel lines are those
Windows 11 printed.  The screen shows the ellipse, the triangle, the thick line and the large text, and the fill
only inside its clip rectangle; a panel's frame leaves out the sibling above it.  Tooltips show for the Inner
button (inside the tab control, its TTN_SHOW to the tab control) and the tree view (its text asked for by
TTN_GETDISPINFO), and go away elsewhere.  The tree view expands by its button, selects by clicks and Left, collapses
and expands by a double click.  Shift+Tab goes back through the tab stops; Right turns the tab control's page.  The
list view inside the tab control tells the tab control (which the program subclasses) of selections, activation
and a header click, full-row selected.  Then nothing is left."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/common.lisp")
                     (error (e) (format t "~&COMMON-ERROR ~A~%" e))))
                 :extra-files (cons (cons "/common.lisp" (uiop:read-file-string
                                                          (asdf:system-relative-pathname "djos-clc" "programs/win32-common-test.lisp")))
                                    (win32-fixture-files '("common")))
                 :memory 1024 :timeout 300)))
    (dolist (line '("CREATED 2 3 5 2" "RGN 3 1 2 5 5 10 10 3 0" "PIXELS 0000ff 00ff00 ff0000 00ffff ffffff" "TM 1"
                    "COMMON-SHOWN ((60 :TAB) (61 :BUTTON) (63 :TREEVIEW) (0 :TOOLTIP))"
                    "COMMON-GDI (:RED :GREEN :BLUE :YELLOW :WHITE :WHITE) T" "COMMON-FRAME T T"
                    "TIP SHOW 61" "COMMON-TIP \"Press me\"" "INNER 1" "TIP ASKED 63" "TIP SHOW 63" "COMMON-TIP \"Tree tip\""
                    "COMMON-TIP NIL"
                    "TREE EXPANDED Fruits 1" "TREE SEL Pear" "TREE SEL Fruits" "TREE EXPANDED Fruits 0" "TREE SEL Veg"
                    "TREE EXPANDED Veg 1" "COMMON-TREE ((0 \"Fruits\" NIL NIL) (0 \"Veg\" T T) (1 \"Kale\" NIL NIL))"
                    "COMMON-FOCUS 61" "COMMON-FOCUS 60" "TAB 1" "COMMON-TABS (1 (\"One\" \"Two\")) NIL"
                    "LV SEL 1 101" "LV SEL 2 102" "LV ACTIVATE 2" "LV COLUMN 1"
                    "COMMON-LIST (((\"alpha\" \"1\") NIL NIL) ((\"beta\" \"22\") T T) ((\"gamma\" \"333\") NIL NIL)) :NAVY"
                    "CANCEL" "GONE 0 0" "COMMON-EXIT 0" "COMMON-END 0 0 0 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))
    (is (= 2 (count-matches "LV SEL 1 101" output)) "~A" output)
    (dolist (bad '("COMMON-ERROR" "COMMON-TIMEOUT" "DJOS lacks"))
      (is (not (search bad output)) "~A" output))))

(defparameter *inconsolata*
  '(:version "2.012"
    :files (("Inconsolata-Regular.ttf" 110488 "97eca229383a03d8e3746f37ec93d70262a505e81bde10375feae87a331058b1")
            ("Inconsolata-Bold.ttf" 120140 "66efef1fdaa1b2728d997abf817121be5331dca9e8ba1bf1fef18057dd23bdce")))
  "Raph Levien's Inconsolata, the TrueType files of Google Fonts' release 2.012 (SIL Open Font License), the
fonts D160's Win32 programs draw text with: name, size and SHA-256 of each.")

(defun inconsolata-files ()
  "The pathnames of *INCONSOLATA*'s files, fetched into build/inconsolata/VERSION/ with the host's curl when
missing, and checked against their sizes and SHA-256 every time."
  (let ((version (getf *inconsolata* :version)))
    (mapcar (lambda (pin)
              (destructuring-bind (name size sha) pin
                (let ((path (djos-build-file (format nil "build/inconsolata/~A/~A" version name))))
                  (unless (probe-file path)
                    (ensure-directories-exist path)
                    (uiop:run-program (list "curl" "-sSfL" "--max-time" "120" "-o" (uiop:native-namestring path)
                                            (format nil "https://github.com/googlefonts/Inconsolata/releases/download/v~A/~A"
                                                    version name))
                                      :error-output t))
                  (let* ((bytes (read-octets-file path)) (found (sha256-hex bytes)))
                    (unless (and (= (length bytes) size) (string= found sha))
                      (delete-file path)
                      (error "~A has ~D bytes and SHA-256 ~A; the pin says ~D and ~A." path (length bytes) found size sha)))
                  path)))
            (getf *inconsolata* :files))))

(defun inconsolata-extra-files (directory)
  "*INCONSOLATA*'s files as extra files in DIRECTORY (\"/w/\": beside the programs; \"/w/Windows/Fonts/\": the
system's fonts)."
  (mapcar (lambda (path) (cons (concatenate 'string directory (file-namestring path)) (read-octets-file path)))
          (inconsolata-files)))

(defparameter *inconsolata-cff*
  '("https://levien.com/type/myfonts/Inconsolata.otf" "build/inconsolata/levien/Inconsolata.otf" 58464
    "1561e616c414a1b82d6e6dfbd18e5726fd65028913ade191e5fa38b6ec375a1a")
  "Raph Levien's own Inconsolata (2006, SIL Open Font License): an OpenType font of PostScript (CFF) outlines, the
URL, the file under the repository, its size and SHA-256 (D161).")

(defun inconsolata-cff-file ()
  "The pathname of *INCONSOLATA-CFF*'s file, fetched with the host's curl when missing and checked every time."
  (pinned-file *inconsolata-cff*))

(defparameter *variable-fonts*
  '(("https://github.com/google/fonts/raw/0f203e3740b5eb77e0b179dff1e5869482676782/ofl/inconsolata/Inconsolata%5Bwdth,wght%5D.ttf"
     "build/fonts-d163/Inconsolata-wdth-wght.ttf" 347180
     "23ded25b447074d00659392bf9b1123d89df55cb07b0ad9bfef3366d199b5fcb")
    ("https://github.com/adobe-fonts/source-code-pro/raw/2.042R-u/1.062R-i/1.026R-vf/VF/SourceCodeVF-Upright.otf"
     "build/fonts-d163/SourceCodeVF-Upright.otf" 150744
     "05a8c47f02c197ce909ede7a86566925b98a7a983e6d8790af14b3a030e8412c"))
  "Two variable fonts (SIL Open Font License) for D163, as *INCONSOLATA-CFF* pins a file: Inconsolata's TrueType one
from Google Fonts (axes wght and wdth, 74 named instances; gvar, avar, HVAR) and Adobe's Source Code CFF2 one (wght,
7 named instances).")

(defun variable-font-files ()
  "The pathnames of *VARIABLE-FONTS*' files (PINNED-FILE)."
  (mapcar #'pinned-file *variable-fonts*))

(defun pinned-file (pin)
  "The pathname of the file PIN names, (url path size sha256), PATH under the repository: fetched with the host's
curl when missing, checked against its size and SHA-256 every time."
  (destructuring-bind (url name size sha) pin
    (let ((path (djos-build-file name)))
      (unless (probe-file path)
        (ensure-directories-exist path)
        (uiop:run-program (list "curl" "-sSfL" "--max-time" "120" "-o" (uiop:native-namestring path) url) :error-output t))
      (let* ((bytes (read-octets-file path)) (found (sha256-hex bytes)))
        (unless (and (= (length bytes) size) (string= found sha))
          (delete-file path)
          (error "~A has ~D bytes and SHA-256 ~A; the pin says ~D and ~A." path (length bytes) found size sha)))
      path)))

(defun octets-builder ()
  "A function of (KIND VALUE) that appends to a byte buffer: KIND :u8 :u16 :u32 (little-endian), :b16 :b32
(big-endian), :bytes (a sequence) or :zeros (a count); with no arguments the bytes so far, as an octet vector;
with :length their count."
  (let ((buffer (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (lambda (&optional kind value)
      (flet ((put (v) (vector-push-extend (ldb (byte 8 0) v) buffer)))
        (case kind
          ((nil) (coerce buffer '(simple-array (unsigned-byte 8) (*))))
          (:length (length buffer))
          (:u8 (put value))
          (:u16 (put value) (put (ash value -8)))
          (:u32 (dotimes (k 4) (put (ash value (* -8 k)))))
          (:b16 (put (ash value -8)) (put value))
          (:b32 (dotimes (k 4) (put (ash value (* -8 (- 3 k))))))
          (:bytes (map nil #'put value))
          (:zeros (dotimes (k value) (put 0))))))))

(defun console-fon-octets ()
  "A Windows bitmap font file (.fon: an NE module holding a FONTDIR and one version 2 FONT resource, laid out as
System32's coure.fon is) of the face \"DJOS Console\", the kernel's 8 by 16 font (DJOS-FONT), characters 32-126."
  (let* ((face "DJOS Console") (first 32) (last 126) (count (+ (- last first) 2))
         (bits-offset (+ 118 (* 4 count))) (face-offset (+ bits-offset (* 16 count)))
         (size (+ face-offset (length face) 1))
         (font (octets-builder)))
    ;; the FONT resource: its header, the character table, the bitmaps (a byte column of 16 rows each) and the name
    (flet ((header (out entry?)
             (funcall out :u16 #x200) (funcall out :u32 size)
             (let ((notice "DJOS console font, from Inconsolata"))
               (funcall out :bytes (map 'vector #'char-code notice)) (funcall out :zeros (- 60 (length notice))))
             (funcall out :u16 0) (funcall out :u16 12) (funcall out :u16 96) (funcall out :u16 96)   ; type, points, resolutions
             (funcall out :u16 12) (funcall out :u16 0) (funcall out :u16 0)                       ; ascent, leadings
             (funcall out :u8 0) (funcall out :u8 0) (funcall out :u8 0) (funcall out :u16 400) (funcall out :u8 0)
             (funcall out :u16 8) (funcall out :u16 16) (funcall out :u8 #x30)                     ; fixed, FF_MODERN
             (funcall out :u16 8) (funcall out :u16 8)
             (funcall out :u8 first) (funcall out :u8 last) (funcall out :u8 (- 63 first)) (funcall out :u8 0)
             (funcall out :u16 count) (funcall out :u32 0) (funcall out :u32 face-offset)
             (if entry?
                 (funcall out :u32 0)
                 (progn (funcall out :u32 0) (funcall out :u32 bits-offset) (funcall out :u8 0)))))
      (header font nil)
      (dotimes (k count) (funcall font :u16 8) (funcall font :u16 (+ bits-offset (* 16 k))))
      (dotimes (k count)
        (let ((code (+ first k)))
          (dotimes (row 16)
            (funcall font :u8 (if (<= code last) (aref djos-font:*glyphs* (+ (* 16 (- code first)) row)) 0)))))
      (funcall font :bytes (map 'vector #'char-code face)) (funcall font :u8 0)
      (let* ((font (funcall font))
             (directory (let ((out (octets-builder)))
                          (funcall out :u16 1) (funcall out :u16 1) (header out t)
                          (funcall out :u8 0) (funcall out :bytes (map 'vector #'char-code face)) (funcall out :u8 0)
                          (funcall out)))
             (description (format nil "FONTRES 100,96,96 : ~A 12" face))
             (module "DJOSCON")
             (out (octets-builder)))
        (labels ((units (n) (ceiling n 16)))
          (let* ((ne #x80) (resources #x40)
                 ;; resource table: shift, FONTDIR (1, named), FONT (1, ID 1), end, names
                 (names-at (+ resources 2 8 12 8 12 2))
                 (resident (+ names-at 1 7 1))
                 (modules (+ resident 1 (length module) 2 1))
                 (entry modules) (imports modules)
                 (nonresident-at (+ ne entry 2))
                 (directory-at (* 16 (units (+ nonresident-at 1 (length description) 2 1))))
                 (font-at (* 16 (units (+ directory-at (length directory))))))
            ;; MZ header pointing at the NE header
            (funcall out :bytes #(#x4D #x5A)) (funcall out :zeros 22) (funcall out :u16 #x40) (funcall out :zeros 34)
            (funcall out :u32 ne) (funcall out :zeros (- ne 64))
            ;; NE header
            (funcall out :bytes #(#x4E #x45)) (funcall out :u8 5) (funcall out :u8 1)
            (funcall out :u16 entry) (funcall out :u16 2) (funcall out :u32 0) (funcall out :u16 #x8300)
            (funcall out :zeros 14)                                               ; data segment, heap, stack, CS:IP, SS:SP
            (funcall out :u16 0) (funcall out :u16 0) (funcall out :u16 (+ 1 (length description) 2 1))
            (funcall out :u16 resources) (funcall out :u16 resources) (funcall out :u16 resident)
            (funcall out :u16 modules) (funcall out :u16 imports) (funcall out :u32 nonresident-at)
            (funcall out :u16 0) (funcall out :u16 4) (funcall out :u16 0) (funcall out :u8 2) (funcall out :u8 0)
            (funcall out :zeros 6) (funcall out :u16 #x30a)
            ;; resource table
            (funcall out :u16 4)
            (funcall out :u16 #x8007) (funcall out :u16 1) (funcall out :u32 0)
            (funcall out :u16 (units directory-at)) (funcall out :u16 (units (length directory))) (funcall out :u16 #xC50)
            (funcall out :u16 (- names-at resources)) (funcall out :u32 0)
            (funcall out :u16 #x8008) (funcall out :u16 1) (funcall out :u32 0)
            (funcall out :u16 (units font-at)) (funcall out :u16 (units (length font))) (funcall out :u16 #x1C30)
            (funcall out :u16 #x8001) (funcall out :u32 0)
            (funcall out :u16 0)
            (funcall out :u8 7) (funcall out :bytes (map 'vector #'char-code "FONTDIR")) (funcall out :u8 0)
            ;; resident names, module references and imported names (none), entry table (empty)
            (funcall out :u8 (length module)) (funcall out :bytes (map 'vector #'char-code module)) (funcall out :u16 0)
            (funcall out :u8 0)
            (funcall out :zeros 2)
            ;; the description, which Windows reads as FONTRES
            (funcall out :u8 (length description)) (funcall out :bytes (map 'vector #'char-code description))
            (funcall out :u16 0) (funcall out :u8 0)
            (funcall out :zeros (- directory-at (funcall out :length))) (funcall out :bytes directory)
            (funcall out :zeros (- font-at (funcall out :length))) (funcall out :bytes font)
            (funcall out :zeros (- (* 16 (units (funcall out :length))) (funcall out :length)))
            (funcall out)))))))

(defun kerned-font-octets ()
  "Inconsolata 2.012's regular face renamed \"Inconsolata Kern\" (as its license asks of a changed font), its
signature dropped (its name table must have IDs 1 to 6, or GDI refuses it) and a kern table (format 0) added with the pairs A V -100, T o -80 and V A -100 in font units: a
TrueType file whose kerning pairs GDI reports (D161)."
  (let* ((data (read-octets-file (first (inconsolata-files))))
         (count (tt-u16* data 4))
         (tables (mapcar (lambda (k)
                           (let ((at (+ 12 (* 16 k))))
                             (list (map 'string #'code-char (subseq data at (+ at 4)))
                                   (tt-u32* data (+ at 8)) (tt-u32* data (+ at 12)))))
                         (integer-range 0 count))))
    (flet ((table (tag) (let ((e (assoc tag tables :test #'string=))) (subseq data (second e) (+ (second e) (third e)))))
           (glyph (code)
             ;; format 4 of the Windows Unicode subtable
             (let* ((cmap (second (assoc "cmap" tables :test #'string=)))
                    (sub (let ((at (find-if (lambda (at) (and (= (tt-u16* data at) 3) (= (tt-u16* data (+ at 2)) 1)))
                                            (integer-range (+ cmap 4) (+ cmap 4 (* 8 (tt-u16* data (+ cmap 2)))) 8))))
                           (+ cmap (tt-u32* data (+ at 4)))))
                    (pairs (floor (tt-u16* data (+ sub 6)) 2)) (ends (+ sub 14)) (starts (+ ends (* 2 pairs) 2))
                    (deltas (+ starts (* 2 pairs))) (offsets (+ deltas (* 2 pairs))))
               (let ((k (find-if (lambda (k) (>= (tt-u16* data (+ ends (* 2 k))) code)) (integer-range 0 pairs))))
                 (let ((range (tt-u16* data (+ offsets (* 2 k)))) (delta (tt-u16* data (+ deltas (* 2 k)))))
                   (if (zerop range)
                       (ldb (byte 16 0) (+ code delta))
                       (ldb (byte 16 0) (+ delta (tt-u16* data (+ offsets (* 2 k) range
                                                                 (* 2 (- code (tt-u16* data (+ starts (* 2 k)))))))))))))))
      (let* ((names '((1 "Inconsolata Kern") (2 "Regular") (3 "InconsolataKern-Regular;1") (4 "Inconsolata Kern Regular")
                      (5 "Version 1.000") (6 "InconsolataKern-Regular")))
             (name (let ((strings (octets-builder)) (records (octets-builder)) (n 0))
                     (dolist (platform '(1 3))
                       (dolist (entry names)
                         (destructuring-bind (id text) entry
                           (let ((bytes (if (= platform 3)
                                            (mapcan (lambda (c) (list 0 (char-code c))) (coerce text 'list))
                                            (map 'list #'char-code text))))
                             (funcall records :b16 platform) (funcall records :b16 (if (= platform 3) 1 0))
                             (funcall records :b16 (if (= platform 3) #x409 0)) (funcall records :b16 id)
                             (funcall records :b16 (length bytes)) (funcall records :b16 (funcall strings :length))
                             (funcall strings :bytes bytes) (incf n)))))
                     (let ((out (octets-builder)))
                       (funcall out :b16 0) (funcall out :b16 n) (funcall out :b16 (+ 6 (* 12 n)))
                       (funcall out :bytes (funcall records)) (funcall out :bytes (funcall strings))
                       (funcall out))))
             (pairs (sort (list (list (glyph 65) (glyph 86) -100) (list (glyph 84) (glyph 111) -80) (list (glyph 86) (glyph 65) -100))
                          #'< :key (lambda (p) (+ (* 65536 (first p)) (second p)))))
             (kern (let ((out (octets-builder)))
                     (funcall out :b16 0) (funcall out :b16 1)
                     (funcall out :b16 0) (funcall out :b16 (+ 14 (* 6 (length pairs)))) (funcall out :b16 1)
                     (funcall out :b16 (length pairs)) (funcall out :b16 12) (funcall out :b16 1) (funcall out :b16 6)
                     (dolist (p pairs)
                       (funcall out :b16 (first p)) (funcall out :b16 (second p)) (funcall out :b16 (ldb (byte 16 0) (third p))))
                     (funcall out)))
             (contents (sort (append (list (cons "kern" kern) (cons "name" name))
                                     (mapcar (lambda (tag)
                                               (let ((bytes (copy-seq (table tag))))
                                                 (when (string= tag "head") (fill bytes 0 :start 8 :end 12))
                                                 (cons tag bytes)))
                                             (remove-if (lambda (tag) (member tag '("name" "DSIG") :test #'string=)) (mapcar #'first tables))))
                             #'string< :key #'car))
             (n (length contents)) (out (octets-builder)))
        (flet ((checksum (bytes)
                 (flet ((octet (i) (if (< i (length bytes)) (aref bytes i) 0)))
                   (fold-left (lambda (sum at)
                                (ldb (byte 32 0) (+ sum (ash (octet at) 24) (ash (octet (+ at 1)) 16) (ash (octet (+ at 2)) 8) (octet (+ at 3)))))
                              0 (integer-range 0 (length bytes) 4))))
               (padded (length) (* 4 (ceiling length 4))))
          (let ((shift (floor (log n 2))))
            (funcall out :b32 #x00010000) (funcall out :b16 n) (funcall out :b16 (* 16 (expt 2 shift)))
            (funcall out :b16 shift) (funcall out :b16 (- (* 16 n) (* 16 (expt 2 shift)))))
          (let ((at (+ 12 (* 16 n))))
            (dolist (entry contents)
              (funcall out :bytes (map 'vector #'char-code (car entry))) (funcall out :b32 (checksum (cdr entry)))
              (funcall out :b32 at) (funcall out :b32 (length (cdr entry)))
              (incf at (padded (length (cdr entry))))))
          (dolist (entry contents)
            (funcall out :bytes (cdr entry)) (funcall out :zeros (- (padded (length (cdr entry))) (length (cdr entry)))))
          (let* ((file (funcall out))
                 (head (tt-u32* file (+ 8 (find-if (lambda (at) (string= (map 'string #'code-char (subseq file at (+ at 4))) "head"))
                                                   (integer-range 12 (+ 12 (* 16 n)) 16)))))
                 (adjust (ldb (byte 32 0) (- #xB1B0AFBA (checksum file)))))
            (dotimes (b 4) (setf (aref file (+ head 8 b)) (ldb (byte 8 (* 8 (- 3 b))) adjust)))
            file))))))

(defun tt-u16* (data at)
  "The big-endian 16-bit word at AT of the octets DATA."
  (logior (ash (aref data at) 8) (aref data (1+ at))))

(defun tt-u32* (data at)
  "The big-endian 32-bit word at AT of the octets DATA."
  (logior (ash (tt-u16* data at) 16) (tt-u16* data (+ at 2))))

(defun windows-variable-font-files ()
  "This Windows' Segoe UI Variable and Bahnschrift, when it has both (D164): fonts with STAT, cvar and MVAR tables
that no pinned font has, and which only Windows may give out, so they are taken from the host and the test skips
them elsewhere."
  (let ((files (mapcar #'probe-file '("C:/Windows/Fonts/SegUIVar.ttf" "C:/Windows/Fonts/bahnschrift.ttf"))))
    (and (every #'identity files) files)))

(defun font-test-files (directory)
  "The fonts of CLC-QEMU win32-fonts as extra files in DIRECTORY: Inconsolata 2.012, Levien's CFF Inconsolata, the
console font as a .fon file and the kerned Inconsolata (D161), *VARIABLE-FONTS* (D163) and, when the host has them,
Windows' own variable fonts (D164)."
  (append (inconsolata-extra-files directory)
          (mapcar (lambda (path) (cons (concatenate 'string directory (file-namestring path)) (read-octets-file path)))
                  (windows-variable-font-files))
          (mapcar (lambda (path) (cons (concatenate 'string directory (file-namestring path)) (read-octets-file path)))
                  (variable-font-files))
          (list (cons (concatenate 'string directory "Inconsolata.otf") (read-octets-file (inconsolata-cff-file)))
                (cons (concatenate 'string directory "djos-console.fon") (console-fon-octets))
                (cons (concatenate 'string directory "inconsolata-kern.ttf") (kerned-font-octets)))))

(test win32-drawing
  "D160: GDI's dashed pens, geometric pens' caps and joins, pies, arcs and chords, and TrueType text in Inconsolata
(regular, bold, italic) that the program adds for itself (clc-tests/win32/drawing.cpp).  The program reads its own
pixels back; every line it prints is the one Windows 11 printed."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/drawing.lisp")
                     (error (e) (format t "~&DRAWING-ERROR ~A~%" e))))
                 :extra-files (append (list (cons "/drawing.lisp" (uiop:read-file-string
                                                                   (asdf:system-relative-pathname "djos-clc" "programs/win32-drawing-test.lisp"))))
                                      (win32-fixture-files '("drawing"))
                                      (inconsolata-extra-files "/w/"))
                 :memory 1024 :timeout 300)))
    (dolist (line '("ADDED 2" "DASH 1" "CAPS 1 1 1 1" "JOINS 1 1 1" "PIE 1 1 1" "ARC 1 0" "CHORD 1 1"
                    "FONT Inconsolata 60 13 35 60" "TEXT 1 1 1" "DRAWING-EXIT" "DRAWING-END 0 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))
    (dolist (bad '("DRAWING-ERROR" "DRAWING-TIMEOUT" "DJOS lacks" " failed: "))
      (is (not (search bad output)) "~A" output))))

(test win32-fonts
  "D161: fonts besides TrueType outlines and how GDI draws them (clc-tests/win32/fonts.cpp): Raph Levien's own
Inconsolata (PostScript outlines in a CFF table), Inconsolata 2.012 hinted (the H's crossbar on whole rows) and
drawn antialiased, with ClearType and not antialiased, the kerning pairs of a renamed Inconsolata with a kern table,
and a bitmap font (.fon) made from the console font, at its size and twice it; D163: two variable fonts' named
instances (TrueType with gvar, CFF2), and dropout control in non-antialiased text.  The program adds the fonts itself,
reads its pixels back and prints what it found; every line is the one Windows 11 printed."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/fonts.lisp")
                     (error (e) (format t "~&FONTS-ERROR ~A~%" e))))
                 :extra-files (append (list (cons "/fonts.lisp" (uiop:read-file-string
                                                                 (asdf:system-relative-pathname "djos-clc" "programs/win32-fonts-test.lisp"))))
                                      (win32-fixture-files '("fonts"))
                                      (font-test-files "/w/"))
                 :memory 1024 :timeout 300)))
    (dolist (line (append '("CFF 1 Inconsolata 100 40 33 20" "CFF-INK 1 1 1" "REMOVED 1" "TT 1 22 15 8" "HINT 0 1" "GRAY 1 0"
                    "CLEARTYPE 1" "MONO 1 0"
                    ;; D162: the font's own instructions hint x and y in non-antialiased text, as Windows does
                    "MONO-H15 #...##/#...##/#...##/#...##/######/#...##/#...##/#...##/#...##"
                    "MONO-n15 #.###/##..#/#...#/#...#/#...#/#...#/#...#"
                    "MONO-H24 ##......##/##......##/##......##/##......##/##......##/##......##/##......##/##########/##......##/##......##/##......##/##......##/##......##/##......##/##......##"
                    "MONO-n24 #..####./#.##.###/##....##/##.....#/#......#/#......#/#......#/#......#/#......#/#......#/#......#"
                    "KERN 1 Inconsolata Kern 3 3 AV-5 To-4 VA-5"
                    "FON 1 DJOS Console 16 12 8 0 40 26 0" "FON32 32 80 104 0"
                    ;; D163: each named instance a face; its outlines, advances and hinting at its coordinates
                    "VAR-ADD 74 7" "VAR Inconsolata 400 80 2" "VAR Inconsolata 700 80 4" "VAR Inconsolata Condensed 700 64 4"
                    "VAR Inconsolata ExtraLight 200 80 1" "VAR Inconsolata UltraExpanded Black 900 160 6"
                    "VAR SourceCodeVF 400 96 3" "VAR SourceCodeVF Black 900 96 6" "VAR SourceCodeVF ExtraLight 200 96 1"
                    "VAR-MONO 700 n15 #.##/##.#/#..#/#..#/#..#/#..#/#..#"
                    "VAR-MONO 200 n20 .####./#....#/#....#/#....#/#....#/#....#/#....#/#....#"
                    "VAR-MONO 200 o20 ..####../.#....#./#......#/#......#/#......#/#......#/#......#/.#....#./..####.."
                    "VAR-MONO 900 a15 ...########../.###########./....########./.############/###.......###/#############/..#######.###"
                    "FONTS-EXIT" "FONTS-END 0 0"
                    ;; D164: MVAR's x-heights at SourceCodeVF's instances, as DirectWrite gives them
                    "MVAR SourceCodeVF-Upright.otf 478 480 486 489 491 496 500")
                  ;; D164: Windows' own variable fonts, when the host has them (lines Windows 11 printed; the x-heights
                  ;; DirectWrite's)
                  (if (windows-variable-font-files)
                      '("WIN-MONO 300 n20 #.####../##....#./#.....##/#......#/#......#/#......#/#......#/#......#/#......#/#......#/#......#"
                        "WIN-MONO 700 o24 ....######.../..#########../.###########./.####...#####/####.....####/####.....####/####.....####/####.....####/####.....####/.####...#####/.###########./..#########../....#####...."
                        "WIN-MONO 700 e15 .####../######./##..###/#######/##...../##...#./#######/.####.."
                        "WIN-MONO 600 R16 ######./#######/##...##/##...##/#######/######./##.##../##..##./##..##./##...##/##...##"
                        "MVAR SegUIVar.ttf 1049 1049 1049 1049 1049 1024 1024 1024 1024 1024 1024 1024 1024 1024 1024")
                      '("WIN-FONTS-ABSENT"))))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))
    (dolist (bad '("FONTS-ERROR" "FONTS-TIMEOUT" "DJOS lacks" " failed: "))
      (is (not (search bad output)) "~A" output))))

(test win32-explorer
  "D161: a little explorer (clc-tests/win32/explorer.cpp): a cursor from the program's resources (LoadCursor,
LoadImage, GetIconInfo; the pointer drawn from it by its hotspot after WM_SETCURSOR), a list view's groups in report
view, tiles and work areas, a thing dragged from the list view onto a place in the tree view (LVN_BEGINDRAG,
LVM_CREATEDRAGIMAGE, ImageList_BeginDrag and the rest, the capture, TVGN_DROPHILITE), a tree item dragged
(TVN_BEGINDRAG), a tooltip with a link (TTF_PARSELINKS, TTN_LINKCLICK) and a SysLink control (LM_GETITEM, NM_CLICK).
The start-up lines up to SHOWN are those Windows 11 printed."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/explorer.lisp")
                     (error (e) (format t "~&EXPLORER-ERROR ~A~%" e))))
                 :extra-files (append (list (cons "/explorer.lisp" (uiop:read-file-string
                                                                    (asdf:system-relative-pathname "djos-clc" "programs/win32-explorer-test.lisp"))))
                                      (win32-fixture-files '("explorer"))
                                      (inconsolata-extra-files "/w/Windows/Fonts/"))
                 :memory 1024 :timeout 300)))
    (dolist (line '("CURSOR 1 1 0 16 16 1" "GROUPVIEW 1 0 1 1" "GROUPS 2 1 1 1" "GROUP Tools" "TILE 1 1 1 4 196 48"
                    "WORKAREAS 2 220 420" "TIP 1" "LINK 1 two 1" "SHOWN"
                    "OVER 1" "EXPLORER-POINTER (255 0 255) (0 0 0)"
                    "BEGINDRAG 0 1" "EXPLORER-DRAG T T" "DROP Apple Tool shed" "EXPLORER-DROPPED T"
                    "TV BEGINDRAG Fruit bin" "EXPLORER-TIP \"Read the manual first\"" "TIP LINK" "EXPLORER-TIP-GONE T"
                    "SYSLINK 1 - two" "EXPLORER-EXIT" "EXPLORER-END 0 0 0 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))
    (dolist (bad '("EXPLORER-ERROR" "EXPLORER-TIMEOUT" "DJOS lacks" " failed: "))
      (is (not (search bad output)) "~A" output))))

(test win32-shell
  "D162: a shell's pieces (clc-tests/win32/shell.cpp): an animated cursor (an ANICURSOR resource and a .ani file,
DrawIconEx's steps, its frames shown in turn as the class's cursor, which SetClassLongPtr's GCLP_HCURSOR chose),
GlobalAlloc's memory locked, list views in icon view down the columns (LVS_ALIGNLEFT) and in groups, and OLE drag
and drop (RegisterDragDrop, DoDragDrop through the program's IDropSource, IDropTarget and IDataObject,
ReleaseStgMedium): a drop on the target, which shows the ImageList drag image translucent, a drag cancelled with
Escape, and one let go where nothing takes it (IDC_NO meanwhile).  D163: the clipboard (text formats made from each
other, a registered format, an EDIT control's WM_CUT, WM_COPY, WM_PASTE and WM_CLEAR, Ctrl+A, Ctrl+C and Ctrl+V),
OLE's clipboard (OleSetClipboard, OleGetClipboard, OleFlushClipboard), the Shell's drag image helper (CoCreateInstance
of CLSID_DragDropHelper: its image shown, keyed and translucent, then taken away) and collapsible groups (states,
metrics, a header's click).  The start-up lines up to SHOWN are those Windows 11 printed."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/shell.lisp")
                     (error (e) (format t "~&SHELL-ERROR ~A~%" e))))
                 :extra-files (append (list (cons "/shell.lisp" (uiop:read-file-string
                                                                 (asdf:system-relative-pathname "djos-clc" "programs/win32-shell-test.lisp")))
                                            (cons "/w/shell.ani" (read-octets-file (djos-build-file "clc-tests/win32/shell.ani"))))
                                      (win32-fixture-files '("shell"))
                                      (inconsolata-extra-files "/w/Windows/Fonts/"))
                 :memory 1024 :timeout 300)))
    (dolist (line '("ANI 1 1 1 0 5 6" "ANI-STEPS ff0000 ffff00" "GLOBAL 1 1 100 0" "CLASS 1 1 1 1 1" "OLE 0 0 80040101"
                    "ALIGNLEFT 1 1 1" "ICONGROUPS 1 1 1 1"
                    ;; D163: Windows 11's lines too
                    "CLIP-SET 1 1 1 1 1" "CLIP-CLOSED 1 0 1 1" "CLIP-TEXT Pear Pear 1 1 0" "CLIP-FORMATS 4 13 16 1 7"
                    "CLIP-REGISTERED 1 1 15 DjosShellFormat xyz 0 1" "EDIT-CUT [] Plum" "EDIT-PASTE [PlumPlum]"
                    "EDIT-PASTE-LINE [Fig]" "EDIT-CLEAR []" "OLE-CLIP 0 0 Apple 1" "OLE-GET 0 0 Apple 0" "OLE-ENUM 1"
                    "OLE-FLUSH 0 1 Apple 1" "HELPER 80040154 0 0 1" "HELPER-DRAG 0 0 0 0 0" "GROUP-COLLAPSE 8 9 1 9"
                    "GROUP-EXPAND 8 1" "GROUP-METRICS 3 4" "SHOWN"
                    "SHELL-ANI T T"
                    "SHELL-HELPER (220 200 24 24 12 12 176 255 0)" "HELPER-LEAVE 0" "SHELL-HELPER-GONE T"
                    "SHELL-COPIED \"Kiwi\""
                    "SHELL-NO T" "ENTER 1 1 3" "OVER 3" "SHELL-DRAG T 176 (39 39 215)" "DROP Apple 0 1"
                    "DODRAGDROP 40100 1 1 1" "SHELL-DROPPED T"
                    "LEAVE" "DODRAGDROP 40101 0 1 1"
                    "SHELL-NOTHING T" "DODRAGDROP 40100 0 1 1"
                    "EDIT-END [KiwiKiwi]" "GROUP-END 8 9" "REVOKE 0" "SHELL-EXIT" "SHELL-END 0 0 0 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))
    (dolist (bad '("SHELL-ERROR" "SHELL-TIMEOUT" "DJOS lacks" " failed: "))
      (is (not (search bad output)) "~A" output))))

(defparameter *win32-storage-output*
  "CREATE 00000000
IS-STORAGE 00000000 00000001 80030002
NO-CREATE 80030050 1
OPEN-PLAIN 80030050 1
OPEN-MISSING 80030002
WRITTEN 00000000
  [class 78 bits 5]
  S00 0 811c9dc5
  S01 37 9ed2fe80
  S02 74 8d15bb9c
  S03 111 912c1e8b
  S04 148 b7931835
  S05 185 dad8f848
  S06 222 b21979f0
  S07 259 ba293d57
  S08 296 cf515e55
  S09 333 5b609c70
  S10 370 98b6ad54
  S11 407 5ff041db
  S12 444 814d5285
  S13 481 a397abb8
  S14 518 34a9de98
  S15 555 e33f5af7
  S16 592 60126785
  S17 629 b818b500
  S18 666 d159714c
  S19 703 84709c0b
  Sub/
    [class 00 bits 9]
    Inner 100 f38ba09d
    Deeper/
      [class 00 bits 0]
      Leaf 4096 3bb83dc5
  Empty 0 811c9dc5
  Large 5000 4c69be15
  Small 21 2c1116c2
CLASS 1
DESTROY 00000000
RENAME 00000000
CHANGED 00000000
  [class 78 bits 5]
  S00 0 811c9dc5
  S01 37 9ed2fe80
  S02 74 8d15bb9c
  S03 111 912c1e8b
  S04 148 b7931835
  S05 185 dad8f848
  S06 222 b21979f0
  S09 333 5b609c70
  S10 370 98b6ad54
  S11 407 5ff041db
  S12 444 814d5285
  S13 481 a397abb8
  S14 518 34a9de98
  S15 555 e33f5af7
  S16 592 60126785
  S17 629 b818b500
  S18 666 d159714c
  S19 703 84709c0b
  Sub/
    [class 00 bits 9]
    Inner 100 f38ba09d
    Deeper/
      [class 00 bits 0]
      Leaf 4096 3bb83dc5
  Empty 0 811c9dc5
  Large 5000 4c69be15
  Later/
    [class 00 bits 0]
    Grown 4500 3d50ff41
  Small 27 26de3b1e
  Renamed 296 cf515e55
REVERT 00000000
COMMIT 00000000
TRANSACTED 00000000
  [class 78 bits 5]
  S00 0 811c9dc5
  S01 37 9ed2fe80
  S02 74 8d15bb9c
  S03 111 912c1e8b
  S04 148 b7931835
  S05 185 dad8f848
  S06 222 b21979f0
  S09 333 5b609c70
  S10 370 98b6ad54
  S11 407 5ff041db
  S12 444 814d5285
  S13 481 a397abb8
  S14 518 34a9de98
  S15 555 e33f5af7
  S16 592 60126785
  S17 629 b818b500
  S18 666 d159714c
  S19 703 84709c0b
  Sub/
    [class 00 bits 9]
    Inner 100 f38ba09d
    Deeper/
      [class 00 bits 0]
      Leaf 4096 3bb83dc5
  Kept 10 53d8e758
  Empty 0 811c9dc5
  Large 5000 4c69be15
  Later/
    [class 00 bits 0]
    Grown 4500 3d50ff41
  Small 27 26de3b1e
  Renamed 296 cf515e55
ON-HGLOBAL 00000000
COMMIT 00000000
HGLOBAL signature 1 1
OPEN-HGLOBAL 00000000
  [class 78 bits 5]
  Sub/
    [class 00 bits 9]
    Inner 100 f38ba09d
    Deeper/
      [class 00 bits 0]
      Leaf 4095 8601babd
  Empty 0 811c9dc5
  Small 21 2c1116c2
ON-OWN 00000000
OWN signature 1 refs 1
OPEN-EMPTY 80030050
OPEN-OWN 00000000
  [class 78 bits 5]
  Sub/
    [class 00 bits 9]
    Inner 100 f38ba09d
    Deeper/
      [class 00 bits 0]
      Leaf 4095 8601babd
  Empty 0 811c9dc5
  Small 21 2c1116c2
OWN refs 1
READ-ONLY create 80030005 destroy 80030005 rename 80030005 write 80030005
UNCHANGED 00000000
  [class 78 bits 5]
  S00 0 811c9dc5
  S01 37 9ed2fe80
  S02 74 8d15bb9c
  S03 111 912c1e8b
  S04 148 b7931835
  S05 185 dad8f848
  S06 222 b21979f0
  S09 333 5b609c70
  S10 370 98b6ad54
  S11 407 5ff041db
  S12 444 814d5285
  S13 481 a397abb8
  S14 518 34a9de98
  S15 555 e33f5af7
  S16 592 60126785
  S17 629 b818b500
  S18 666 d159714c
  S19 703 84709c0b
  Sub/
    [class 00 bits 9]
    Inner 100 f38ba09d
    Deeper/
      [class 00 bits 0]
      Leaf 4096 3bb83dc5
  Kept 10 53d8e758
  Empty 0 811c9dc5
  Large 5000 4c69be15
  Later/
    [class 00 bits 0]
    Grown 4500 3d50ff41
  Small 27 26de3b1e
  Renamed 296 cf515e55
CREATE-EX 00000000
OPEN-EX 00000000
  [class 78 bits 5]
  Sub/
    [class 00 bits 9]
    Inner 100 f38ba09d
    Deeper/
      [class 00 bits 0]
      Leaf 4095 8601babd
  Empty 0 811c9dc5
  Small 21 2c1116c2
DELETE-ON-RELEASE 00000000 there 1 after 0
TEMP 00000000 named 1 mode 12 there 1 kept 1 deleted 1
TIMES sub 00000000 stream 80030002 missing 80030002 root 00000000
EXCLUDED Str 0 0000000000000000 0000000000000000 0000000000000000 Sub 0 01d0000011111111 01d0000122222222 01d0000122222222 Fresh made 1
REOPENED Str 0 0000000000000000 0000000000000000 0000000000000000 Sub 0 01d0000011111111 01d0000122222222 01d0000122222222 Fresh made 1
COPY-ALL 00000000 A/2/3 B/2/2 Sub/1/0 { A/2/5 X/2/1 Y/2/4 }
COPY-NO-STREAMS 00000000 B/2/3 Sub/1/0 { X/2/1 }
COPY-NO-STORAGES 00000000 A/2/3 B/2/2 Sub/1/0 { X/2/1 }
COPY-SNB 00000000 B/2/2 Sub/1/0 { A/2/5 X/2/1 Y/2/4 }
COPY-OTHER-IID 00000000 A/2/3 B/2/2 Sub/1/0 { A/2/5 X/2/1 Y/2/4 }
PRIORITY 00000000 mode 40040 stream 00000000 storage 00000000 again 00000000 mode 12 A/2/3 Sub/1/0 { }
PRIORITY-WRITE 800300ff
FORMAT-NATIVE 80030057 80030057 80030057
FORMAT-FILE-STORAGE 80030003 80030003 80030003
FORMAT-FILE-SETS 80030003 80030003 80030003
FORMAT-ANY-STORAGE 80030057 80030002 80030050
FORMAT-ANY-SETS 80030057 80030002 80030050
FORMAT-DOCFILE-SETS 00000000 00000000 80030050
FORMAT-STORAGE-SETS 00000000 00000000 80030050
ROOT-TIMES 1 1 1 1
ROOT-SETTIMES 00000000 stat 1 file 0 reopened 0 again 00000000 1 read-only 80030005 1
FILE-TIME 1 1
WINDOWS 00000000
  [class 78 bits 5]
  S00 0 811c9dc5
  S01 37 9ed2fe80
  S02 74 8d15bb9c
  S03 111 912c1e8b
  S04 148 b7931835
  S05 185 dad8f848
  S06 222 b21979f0
  S07 259 ba293d57
  S08 296 cf515e55
  S09 333 5b609c70
  S10 370 98b6ad54
  S11 407 5ff041db
  S12 444 814d5285
  S13 481 a397abb8
  S14 518 34a9de98
  S15 555 e33f5af7
  S16 592 60126785
  S17 629 b818b500
  S18 666 d159714c
  S19 703 84709c0b
  Sub/
    [class 00 bits 9]
    Inner 100 f38ba09d
    Deeper/
      [class 00 bits 0]
      Leaf 4096 3bb83dc5
  Empty 0 811c9dc5
  Large 5000 4c69be15
  Small 21 2c1116c2
  From Windows 300 60bf698d
END"
  "What storage.cpp printed on Windows 11 (clc-tests/win32/storage.cpp; windows.stg is what \"storage make\" wrote).")

(defparameter *win32-properties-output*
  "NAME 00000000 \\5Ytvidjqx0e233ameF0zsyvwzPh 00000000 1
NAME 00000000 \\5SummaryInformation 00000000 1
NAME 00000000 \\5DocumentSummaryInformation 00000000 1
NAME 00000000 \\5DocumentSummaryInformation 00000000 0
NAME 00000000 \\5RiecriieCzmgdcqaEabiacqaEa 00000000 1
NAME-BAD 00000000
UNICODE 00000000
UNICODE-WRITE 00000000
UNICODE-NAMES 00000000
UNICODE-READ 00000000 30:'Title' 3:-42 31:'Blue' 64:01d0000011223344 11:-1 5:2.5 21:4886718345 72:12345678
  2 - 30:'Title'
  7 Seven 3:-42
  100 Colour 31:'Blue'
  12 - 64:01d0000011223344
  5 - 11:-1
  6 - 5:2.5
  101 Size 21:4886718345
  9 - 72:12345678
UNICODE-STAT 12345678 000c1a55 flags 0 os 0002000a
UNICODE-COMMIT 00000000
UNICODE-BYTES 00000000 340
 feff00000a000200551a0c0001000200030405060708090a0100000078563412
 bc9af0de0123456789abcdef30000000240100000b0000000100000060000000
 0000008068000000000000007000000002000000b400000007000000c8000000
 64000000d00000000c000000e400000005000000f000000006000000f8000000
 6500000004010000090000001001000002000000b00400001300000009040000
 03000000640000000700000043006f006c006f00750072000000000065000000
 05000000530069007a0065000000000007000000060000005300650076006500
 6e0000001e0000000c0000005400690074006c006500000003000000d6ffffff
 1f0000000500000042006c00750065000000000040000000443322110000d001
 0b000000ffff0000050000000000000000000440150000008967452301000000
 4800000078563412bc9af0de0123456789abcdef
  2 - 8:'bs'/2
  3 - 65:blob 5
 0102030405
  4 - 2:-2
  5 - 17:200
  6 - 4:1.5
  7 - 20:-5
  8 - 6:12345
  9 - 7:3.25
  10 - 10:80004005
  11 - 19:77
  12 - 22:-9
  13 - 23:9
  14 - 4126:['ab' 'c']
  15 - 4108:[3:1 31:'w']
  16 - 71:cf 7 -1
 090807
  17 - 4127:['x' 'yz']
  18 - 4098:[1 -1 300]
TYPES-BYTES 00000000 464
 feff01000a000200000000000000000000000000000000000100000011111111
 22223333040404040404040430000000a00100001300000001000000a0000000
 00000080a800000002000000b000000003000000c000000004000000d0000000
 05000000d800000006000000e000000007000000e800000008000000f4000000
 09000000000100000a0000000c0100000b000000140100000c0000001c010000
 0d000000240100000e0000002c0100000f000000480100001000000064010000
 1100000074010000120000009001000002000000b00400001300000009040000
 0800000006000000620073000000000041000000050000000102030405000000
 02000000feff000011000000c8000000040000000000c03f14000000fbffffff
 ffffffff060000003930000000000000070000000000000000000a400a000000
 05400080130000004d00000016000000f7ffffff17000000090000001e100000
 0200000006000000610062000000000004000000630000000c10000002000000
 03000000010000001f00000002000000770000004700000007000000ffffffff
 090807001f1000000200000002000000780000000300000079007a0000000000
 02100000030000000100ffff2c010000
ANSI 00000000 flags 2
  100 Colour 30:'Title'
  3 - 31:'Blue'
ANSI-AGAIN
  100 Colour 30:'Title'
  3 - 31:'Blue'
RULE write-0 80030057
RULE write-1 80030057
RULE write-locale 80030057
RULE first-1 80030057
RULE first-high 80070032
RULE by-name 00000000
RULE same-name 00000000
RULE next-id 00000000
RULE read-missing 00000001 0 0
RULE read-some 00000000 3 9 0
RULE read-codepage 00000000 2 1200
RULE names 00000000 Hue 1
RULE names-missing 00000001
RULE move-name 00000000
RULE empty-name 80030057
RULE name-0 00000000
RULE write-empty 00000000 read 00000001
RULE delete-name 00000000 missing 00000000
RULE delete 00000000 missing 00000000
RULE all-names 00000000 Zero - Two HUE
RULE reuse 00000000
  51 Two 3:4
CASE 00000000 00000000 flags 8
CASE-BYTES 00000000 208
 feff01000a000200000000000000000000000000000000000100000021436587
 00000000010203040506070830000000a0000000070000000300008040000000
 0100000048000000000000805000000000000000580000000a0000007c000000
 0b00000084000000030000008c000000130000000100000002000000b0040000
 1300000009040000020000000a0000000400000041006200630000000b000000
 04000000610062006300000010000000fd000000120000000900000003100000
 03000000010000000200000003000000
UNNAMED-BYTES 00000000 132
 feff00000a000200000000000000000000000000000000000100000011111111
 2222333304040404040404043000000054000000040000000100000030000000
 0000008038000000040000004000000005000000480000000000000000000000
 02000000b0040000130000000904000003000000010000001e00000004000000
 78000000
SETS again 80030050 missing 80030002
SETS f29f85e0/0 87654321/0 12345678/0
SETS delete 00000000 again 80030002
READ-ONLY open 00000000 write 80030005 delete 80030005 names 80030005 commit 80030005 class 80030005
READ-ONLY stat flags 0 zero-times 1 os 0002000a
  4 - 3:5
NONSIMPLE 00000000 00000000 flags 1
  2 - 3:2
USER 00000000
USER-BYTES 00000000 244
 feff00000a000200000000000000000000000000000000000200000002d5cdd5
 9c2e1b10939708002b2cf9ae4400000005d5cdd59c2e1b10939708002b2cf9ae
 900000004c00000003000000010000002800000000000080300000000f000000
 38000000000000000000000002000000b004000013000000090400001e000000
 0a00000044004a004f0053000000000064000000040000000000000028000000
 0100000040000000000000804800000002000000500000000100000002000000
 050000004d0069006e0065000000000002000000b00400001300000009040000
 1f00000005000000750073006500720000000000
 SET d5cdd502 class 00000000 flags 0
  15 - 30:'DJOS'
 SET 99999999 class 00000000 flags 1
  2 - 3:2
CLASS 00000000 000c1a55
FILE 00000000
FILE-AGAIN 00000000
 SET f29f85e0 class 00000000 flags 0
  2 - 30:'In a file'
FILE-EX 00000000
FILE-EX-AGAIN 00000000
 SET f29f85e0 class 00000000 flags 0
  2 - 30:'In a file'
  14 - 3:12
STREAM 00000000 112
 feff00000a000200551a0c0001000200030405060708090a0100000011111111
 2222333304040404040404043000000040000000030000000100000028000000
 00000080300000000200000038000000000000000000000002000000b0040000
 13000000090400000300000021000000
STREAM-OPEN 00000000
  2 - 3:33
COPY 00000000 4127:['one' 'two'] apart 1 clear 00000000 0
BSTR 5 10 hel 3
DELETE-ROOM 00000000
DELETE-ROOM-BYTES 00000000 160
 feff00000a000200000000000000000000000000000000000100000011111111
 2222333304040404040404043000000070000000060000000100000040000000
 0000008048000000020000005000000005000000580000000600000060000000
 0700000068000000000000000000000002000000b00400001300000009040000
 0300000000000000030000000300000003000000040000000300000005000000
DELETE-EMPTY-BYTES 00000000 160
 feff00000a000200000000000000000000000000000000000100000011111111
 2222333304040404040404043000000070000000060000000100000040000000
 0000008048000000020000005000000005000000580000000600000060000000
 0700000068000000000000000000000002000000b00400001300000009040000
 0300000000000000030000000300000003000000040000000300000005000000
DELETE-ADD-BYTES 00000000 168
 feff00000a000200000000000000000000000000000000000100000011111111
 2222333304040404040404043000000078000000070000000100000040000000
 0000008048000000020000005000000005000000580000000600000060000000
 0700000068000000280000007000000002000000b00400001300000009040000
 0300000000000000030000000300000003000000040000000300000005000000
 0300000009000000
SHRINK-OPEN 00000000 192
 feff00000a000200000000000000000000000000000000000100000011111111
 222233330404040404040404300000004c000000030000000100000028000000
 00000080300000000200000038000000000000000000000002000000b0040000
 13000000090400001e0000000c000000730068006f0072007400000000000000
 0000000000000000000000000000000000000000000000000000000000000000
 0000000000000000000000000000000000000000000000000000000000000000
SHRINK-REOPEN 00000000 116
 feff00000a000200000000000000000000000000000000000100000011111111
 2222333304040404040404043000000044000000030000000100000028000000
 00000080300000000200000038000000000000000000000002000000b0040000
 13000000090400001e0000000400000078000000
SHRINK-COMMIT 00000000 192
 feff00000a000200000000000000000000000000000000000100000011111111
 2222333304040404040404043000000090000000030000000100000028000000
 00000080300000000200000038000000000000000000000002000000b0040000
 13000000090400001e00000050000000610020006c006f006e00670020007300
 7400720069006e00670020006f006600200066006f0072007400790020006300
 6800610072006100630074006500720073002e002e002e002e002e002e000000
DECIMAL-BYTES 00000000 124
 feff01000a000200000000000000000000000000000000000100000078563412
 bc9af0de0123456789abcdef300000004c000000030000000100000028000000
 00000080300000000200000038000000000000000000000002000000b0040000
 13000000090400000e00000000000280010000003930000000000000
SAFEARRAY put 00000000 outside 8002000b get 00000000 21 offset 8 locked 8002000d unlock 8000ffff dimension 8002000b
SAFEARRAY copy 'cde' 3
ARRAYS 00000000
ARRAYS copy 00000000 8200:array 1 of 8 size 8 [5..6] {'ab'/2 'cde'/3} apart 1
ARRAYS variant-copy 00000000 8204 apart 1 clear 00000000 0
  2 - 8195:array 2 of 3 size 4 [0..2] [1..2] {1 11 21 2 12 22}
  3 - 8200:array 1 of 8 size 8 [5..6] {'ab'/2 'cde'/3}
  4 - 8204:array 1 of 12 size 24 [5..6] {2:7 8:'ab'/2}
  5 - 8194:array 1 of 2 size 2 [-1..1] {1 -1 300}
  6 - 14:decimal 1 0 0 5
ARRAYS-BYTES 00000000 316
 feff01000a000200000000000000000000000000000000000100000011111111
 222233330404040404040404300000000c010000070000000100000040000000
 00000080480000000200000050000000030000008400000004000000b0000000
 05000000dc00000006000000f800000002000000b00400001300000009040000
 0320000003000000020000000300000000000000020000000100000001000000
 0b00000015000000020000000c00000016000000082000000800000001000000
 0200000005000000060000006100620000000000080000006300640065000000
 0c2000000c000000010000000200000005000000020000000700000008000000
 06000000610062000000000002200000020000000100000003000000ffffffff
 0100ffff2c0100000e00000000000100000000000500000000000000
INDIRECT 00000000 refs 1 positions 5 6
INDIRECT-READ 00000000 66 67 stream 'ello' prop2 mode 12 write 00000000 storage 00000000 'xyz' prop3
  2 - 66:stream 'elloZ'
  3 - 67:storage
  4 - 3:5
  5 - 66:stream 'mine'
INDIRECT-BYTES 00000000 188
 feff00000a000200000000000000000000000000000000000100000099999999
 000000000101010101010101300000008c000000060000000100000038000000
 00000080400000000200000048000000030000005c0000000400000070000000
 050000007800000002000000b00400001300000009040000420000000c000000
 700072006f00700032000000430000000c000000700072006f00700033000000
 0300000005000000420000000c000000700072006f00700035000000
INDIRECT-ELEMENTS prop2/2/5 prop3/1/0 prop5/2/4 CONTENTS/2/188
INDIRECT-DELETE 00000000 00000000
INDIRECT-LEFT prop3/1/0 CONTENTS/2/140
VERSIONED 00000000 unknown 80070032 dispatch 8007000d unknowns 80070032 records 80070032 read 00000000 73 {12345678-9ABC-DEF0-0123-456789ABCDEF} 'mine' copy 1
VERSIONED-BYTES 00000000 168
 feff01000a000200000000000000000000000000000000000100000099999999
 0000000001010101010101013000000078000000040000000100000030000000
 0000008038000000030000004000000004000000540000000000000000000000
 02000000b00400001300000009040000430000000c000000700072006f007000
 330000004900000078563412bc9af0de0123456789abcdef0c00000070007200
 6f00700034000000
INDIRECT-SIMPLE 800300f0 800300f0 refs 1
OWN 00000000 commit 00000000 112
 feff00000a000200551a0c0001000200030405060708090a0100000011111111
 2222333304040404040404043000000040000000030000000100000028000000
 00000080300000000200000038000000000000000000000002000000b0040000
 13000000090400000300000021000000
OWN released refs 1 size 132
OWN-OPEN 00000000
  2 - 3:33
  3 - 31:'more'
OWN-OPEN refs 1
OWN-STORAGE 00000000 write 00000000 commit 00000000 refs 1
OWN-STORAGE-ELEMENTS prop3/2/3 prop4/1/0 CONTENTS/2/160
OWN-STORAGE-OPEN 00000000 read 00000000 3 66 67 'abc' 00000000 'q' delete 00000000 prop3 80030002 refs 1
OWN-STORAGE-MISSING 80030002
WINDOWS 00000000
 SET f29f85e0 class 00000000 flags 0
  2 - 30:'Written by Windows'
  4 - 30:'properties.cpp'
  14 - 3:3
  12 - 64:01db000012345678
 SET d5cdd502 class 00000000 flags 0
  15 - 30:'DJOS'
 SET 12345678 class 00000000 flags 0
  100 Caf\\u00e9 30:'plain words'
  101 Number 3:-7
  9 - 4126:['one' 'three']
  10 - 31:'wide'
 SET 99999999 class 00000000 flags 1
  2 - 5:0.25
END"
  "What properties.cpp printed on Windows 11, run twice alike from a FAT32 volume (D167).")

(test win32-storage
  "D166: compound files.  A console program makes a docfile and closes it without a Commit (direct mode writes
through), tells it from a plain file, opens it, changes it, transacts on it (Revert, Commit, a change dropped),
makes storages on an ILockBytes on an HGLOBAL and on an ILockBytes of its own, is refused changes where it opened
to read, uses StgCreateStorageEx, StgOpenStorageEx and STGM_DELETEONRELEASE, makes a temporary docfile, sets
element times, opens with an SNB exclusion, copies with CopyTo's exclusions, opens with STGM_PRIORITY and again
through it, tries the formats other than docfiles, compares a file root's times with the file's, and reads a
compound file Windows wrote.  D167: a second program writes and reads OLE property sets (properties.cpp) and reads
a fixture of them Windows wrote.  Their lines are those Windows printed, run from a FAT32 volume as DJOS's are."
  (let ((output (boot-split (guest-run-forms '(("STORAGE" "/storage.exe") ("PROPERTIES" "/properties.exe")))
                            :extra-files (list* (cons "/w/windows.stg" (read-octets-file (djos-build-file "clc-tests/win32/windows.stg")))
                                                (cons "/w/windows-props.stg" (read-octets-file (djos-build-file "clc-tests/win32/windows-props.stg")))
                                                (win32-fixture-files '("storage" "properties")))
                            :timeout 300)))
    (check-guest-lines output (format nil "~A~%" *win32-storage-output*) "STORAGE (0 NIL)")
    (check-guest-lines output (format nil "~A~%" *win32-properties-output*) "PROPERTIES (0 NIL)" "FRAMES 0")))

(test win32-clipboard
  "D164: two programs and the clipboard and OLE between them (clc-tests/win32/clip.cpp, run as \"clip target\" and
\"clip source\"): delayed rendering (SetClipboardData with NULL, WM_RENDERFORMAT sent to the source while the target
waits in GetClipboardData, WM_RENDERALLFORMATS at the source's DestroyWindow), WM_DESTROYCLIPBOARD, the clipboard viewer
chain across programs (SetClipboardViewer, WM_DRAWCLIPBOARD passed on with SendMessage, ChangeClipboardChain and
WM_CHANGECBCHAIN), and an OLE drag from one program onto the other: its IDataObject a proxy in the target whose calls
the source's Lisp thread makes, a format in a stream (CreateStreamOnHGlobal, TYMED_ISTREAM), and the source's drag
image (IDragSourceHelper) shown over the target.  D165: OLE's clipboard between the programs, and media in storages
(StgCreateDocfileOnILockBytes, CreateILockBytesOnHGlobal, IStorage, IEnumSTATSTG), bitmaps (TYMED_GDI) and files
(TYMED_FILE, asked of the source's object while it is on the clipboard), each read by the other program.  The
program's lines are those Windows 11 printed (clipdrive.cpp, five runs alike: the file's medium has a pUnkForRelease
that deletes it, D165, which DJOS keeps in the source until the target releases the medium)."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/clip.lisp")
                     (error (e) (format t "~&CLIP-ERROR ~A~%" e))))
                 :extra-files (append (list (cons "/clip.lisp" (uiop:read-file-string
                                                               (asdf:system-relative-pathname "djos-clc" "programs/win32-clipboard-test.lisp"))))
                                      (win32-fixture-files '("clip"))
                                      (inconsolata-extra-files "/w/Windows/Fonts/"))
                 :memory 1024 :timeout 300)))
    (dolist (line '("T-OLESET 00000000" "T-VIEWER first 1" "T-REGISTER 1"
                    ;; D165: OLE's clipboard read by the other program, and the drag's media
                    "S-STORAGE type 1 class 1 bits 5 Ab:2:2 Kiwi:2:6 Inner:1:0 kiwi Seeds pulp Juice again 80030050"
                    "S-BITMAP 8 4 0000ff 00ff00" "S-FILE clipfile.txt Banana" "S-FILE-GONE 1"
                    "S-VIEWER next 1 first 1"
                    "S-DELAYED owner 1 text 1 fruit 1" "S-RENDER text" "T-PASTE Mango fruit 1"
                    "T-DRAGENTER formats 5 bitmap 1 file 1" "CLIP-DRAG (24 16 12 8)" "T-DROP Papaya tymed 1"
                    "T-STREAM Kiwi stream tymed 4 size 12"
                    "T-STORAGE type 1 class 1 bits 5 Ab:2:2 Kiwi:2:6 Inner:1:0 kiwi Seeds pulp Juice again 80030050"
                    "T-BITMAP 8 4 0000ff 00ff00" "T-FILE clipfile.txt Banana" "T-FILE-GONE 1"
                    "S-DRAGDROP drop effect 1" "CLIP-DROPPED T"
                    "S-CHANGECBCHAIN removes-next 1" "T-CHANGED 0" "S-RENDERALL" "S-RENDER fruit" "S-END"
                    "CLIP-FRUIT Guava \"Mango\"" "T-END" "CLIP-END 0 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))
    (dolist (bad '("CLIP-ERROR" "CLIP-TIMEOUT" "DJOS lacks" " failed: "))
      (is (not (search bad output)) "~A" output))))

(test win32-views
  "D160: comctl32's image lists; a list view's images, checkboxes, a subitem asked for (LVN_GETDISPINFO), its text
colored by NM_CUSTOMDRAW, label editing (F2, Enter, Escape) and its four views; a virtual (LVS_OWNERDATA),
owner-drawn list view of 1000 rows (LVN_ODCACHEHINT, WM_DRAWITEM, End); a tree view's dotted lines, images,
checkbox, an item's text asked for (TVN_GETDISPINFO) and label editing; an owner-drawn tab control; a balloon
tooltip with a title and several lines after its initial delay (clc-tests/win32/views.cpp).  The start-up lines up
to SHOWN are those Windows 11 printed.  Text is Inconsolata, standing in for the system's fonts."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/views.lisp")
                     (error (e) (format t "~&VIEWS-ERROR ~A~%" e))))
                 :extra-files (append (list (cons "/views.lisp" (uiop:read-file-string
                                                                 (asdf:system-relative-pathname "djos-clc" "programs/win32-views-test.lisp"))))
                                      (win32-fixture-files '("views"))
                                      (inconsolata-extra-files "/w/Windows/Fonts/"))
                 :memory 1024 :timeout 300)))
    (dolist (line '("IMAGES 3 3" "VIEW-START 1" "ITEMCOUNT 1000" "TV ASKED" "DELAYS 300 160" "CD PREPAINT" "LV ASKED"
                    "CD ITEM" "HINT 0 1" "OD 0 1" "TAB DRAW 0 1" "SHOWN"
                    "VIEWS-PAINT (:RED :GREEN :BLUE) T :YELLOW T"
                    "CHECK 0 2" "BEGIN 1" "END 1 zed" "BEGIN 1" "END 1 (null)"
                    "VIEWS-LIST ((\"red\" \"\") NIL NIL T) ((\"zed\" \"\") T T NIL) ((\"blue\" \"\") NIL NIL NIL)"
                    "VIEW 0" "VIEWS-ICON (:RED :GREEN :BLUE)" "VIEW 2" "VIEWS-SMALL 112 0" "VIEW 3" "VIEWS-LIST-VIEW 0 16" "VIEW 1"
                    "VSEL 2" "VIEWS-OWNER :CYAN" "VSEL 999" "OD 999"
                    "TV END Dog" "VIEWS-TREE ((0 \"Animals\" T NIL NIL) (1 \"Dog\" NIL T T) (1 \"Called\" NIL NIL NIL) (0 \"Plants\" NIL NIL NIL))"
                    "VIEWS-TIP T \"View\" T" "VIEWS-EXIT" "VIEWS-END 0 0 0 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))
    (dolist (bad '("VIEWS-ERROR" "VIEWS-TIMEOUT" "DJOS lacks" " failed: "))
      (is (not (search bad output)) "~A" output))))
