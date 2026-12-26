;;; -*- mode: lisp; -*-
;;;; KERNEL32's and the C runtime's (ucrtbase's) functions that GUI programs want (D123; split from win32-gui.lisp),
;;;; and +W-GUI-FUNCTIONS+, the table of the win32-gui files' functions, with which *W-FUNCTIONS* is set.

(in-package "DJOS-SYSTEM")

;;; ---- KERNEL32 and the C runtime (ucrtbase)

(defun w-get-command-line-w ()
  "Return the program address of the wide command line prepared at startup."
  (w-u64 (+ +w-data+ +w-wcmdln+)))

(defun w-get-module-handle-w ()
  "Resolve a wide module name to its base, returning the executable base for NULL or zero if not
found."
  (if (= (%w-arg 0) 0)
      (w-module/base (w-exe))
      (let ((m (w-module-named (w-wstring (%w-arg 0))))) (if m (w-module/base m) 0))))

(defun w-reallocate (old n zero)
  "Ensure at least N bytes at OLD or a replacement, preserving contents and optionally zeroing new
storage. Return zero on failure."
  (let ((size (and (/= old 0) (gethash old (win32/blocks *w*)))))
    (cond ((eql old 0) (w-allocate n zero))
          ((null size) 0)
          ((<= n size) old)
          (t (let ((new (w-allocate n zero)))
               (unless (eql new 0)
                 (w-write new (w-read old size))
                 (w-free old))
               new)))))

(defun w-heap-alloc ()
  "Allocate from the program heap, honoring HEAP_ZERO_MEMORY, and return the block address or zero."
  (w-allocate (%w-arg 2) (logtest (w-uint 1) 8)))
(defun w-heap-realloc ()
  "Grow a process heap allocation, clearing new storage if HEAP_ZERO_MEMORY is set."
  (w-reallocate (%w-arg 2) (%w-arg 3) (logtest (w-uint 1) 8)))
(defun w-heap-free ()
  "Return a non-null block to the process heap and report success even for NULL."
  (unless (= (%w-arg 2) 0) (w-free (%w-arg 2))) 1)

(defun w-acrt-iob-func ()
  "Return the address of the indexed 48-byte standard FILE in the system data page."
  (+ +w-data+ +w-iob+ (* 48 (w-uint 0))))
(defun w-p-argc ()
  "Return the address of the CRT variable holding the program's argument count."
  (+ +w-data+ +w-argc+))
(defun w-p-wargv ()
  "Return the address of the CRT pointer to the wide argument vector."
  (+ +w-data+ +w-wargv+))
(defun w-wenviron ()
  "Return the program pointer to the wide environment vector."
  (w-u64 (+ +w-data+ +w-wenviron+)))

(defun w-srand ()
  "Set the program's 32-bit seed for subsequent calls to rand."
  (setf (w-gui/seed (current-w-gui)) (w-uint 0)) 0)
(defun w-rand ()
  "Advance the CRT linear congruential generator and return bits 16 through 30 of the new seed."
  (let ((gui (current-w-gui)))
    (setf (w-gui/seed gui) (ldb (byte 32 0) (+ (* (w-gui/seed gui) 214013) 2531011)))
    (ldb (byte 15 16) (w-gui/seed gui))))

(defun w-strcspn ()
  "Count leading bytes of the first C string not present in the second."
  (let ((s (w-cbytes (%w-arg 0))) (reject (w-cbytes (%w-arg 1))))
    (or (position-if (lambda (c) (find c reject)) s) (length s))))

(defun w-stdio-common-vsprintf ()
  "Format a va_list into a bounded C buffer. For truncation return the required length if option bit
1 is set, else -1."
  ;; __stdio_common_vsprintf (options, buffer, count, format, locale, va_list)
  (let* ((b (w-format (w-cbytes (%w-arg 3)) (w-va-list (%w-arg 5))))
         (buffer (%w-arg 1)) (count (%w-arg 2)) (n (length b)))
    (cond ((= buffer 0) n)
          ((< n count) (w-put-cstring buffer b) n)
          (t (when (> count 0)
               (w-write buffer b 0 (1- count))
               (w-put-u8 (+ buffer count -1) 0))
             (if (logtest (%w-arg 0) 2) n -1)))))

(defun w-unresolved ()
  "Warn on the program's error stream that a delay-loaded function was called and return zero."
  (format (process/error-output *w-process*) "~&DJOS: a delay-loaded function was called~%")
  0)

;;; ---- the table

(defparameter +w-gui-functions+
  '(("kernel32.dll" "GetCommandLineW" :int w-get-command-line-w)
    ("kernel32.dll" "GetModuleHandleW" :int w-get-module-handle-w)
    ("kernel32.dll" "GetStartupInfoW" :int w-get-startup-info)
    ("kernel32.dll" "GetProcessHeap" :int w-process-heap)
    ("kernel32.dll" "HeapAlloc" :int w-heap-alloc)
    ("kernel32.dll" "HeapReAlloc" :int w-heap-realloc)
    ("kernel32.dll" "HeapFree" :int w-heap-free)
    ("kernel32.dll" "DelayLoadFailureHook" :int w-unresolved)
    ("kernel32.dll" "ResolveDelayLoadedAPI" :int w-unresolved)
    ("ntdll.dll" "_vsnprintf" :int w-vsnprintf)
    ("comctl32.dll" "InitCommonControls" :int w-zero)
    ("advapi32.dll" "RegOpenKeyExW" :int w-reg-open-key)
    ("advapi32.dll" "RegCreateKeyExW" :int w-reg-create-key)
    ("advapi32.dll" "RegCloseKey" :int w-reg-close-key)
    ("advapi32.dll" "RegQueryValueExW" :int w-reg-query-value)
    ("advapi32.dll" "RegSetValueExW" :int w-reg-set-value)
    ("gdi32.dll" "BitBlt" :int w-bit-blt)
    ("gdi32.dll" "CreateCompatibleDC" :int w-create-compatible-dc)
    ("gdi32.dll" "DeleteDC" :int w-delete-dc)
    ("gdi32.dll" "DeleteObject" :int w-delete-object)
    ("gdi32.dll" "GetStockObject" :int w-get-stock-object)
    ("gdi32.dll" "SelectObject" :int w-select-object)
    ("user32.dll" "AdjustWindowRect" :int w-adjust-window-rect)
    ("user32.dll" "BeginPaint" :int w-begin-paint)
    ("user32.dll" "CheckMenuItem" :int w-check-menu-item)
    ("user32.dll" "CreateWindowExW" :callback w-create-window)
    ("user32.dll" "DefWindowProcW" :callback w-def-window-proc)
    ("user32.dll" "DispatchMessageW" :callback w-dispatch-message)
    ("user32.dll" "EndPaint" :int w-end-paint)
    ("user32.dll" "GetDC" :int w-get-dc)
    ("user32.dll" "GetMenu" :int w-get-menu)
    ("user32.dll" "GetMessageW" :callback w-get-message)
    ("user32.dll" "GetMonitorInfoW" :int w-get-monitor-info)
    ("user32.dll" "GetSystemMetrics" :int w-get-system-metrics)
    ("user32.dll" "IntersectRect" :int w-intersect-rect)
    ("user32.dll" "LoadAcceleratorsW" :int w-load-accelerators)
    ("user32.dll" "LoadBitmapW" :int w-load-bitmap)
    ("user32.dll" "LoadIconW" :int w-load-icon)
    ("user32.dll" "LoadImageW" :int w-load-icon)
    ("user32.dll" "LoadStringW" :int w-load-string)
    ("user32.dll" "MonitorFromRect" :int w-monitor-from-rect)
    ("user32.dll" "MoveWindow" :callback w-move-window)
    ("user32.dll" "PostQuitMessage" :int w-post-quit-message)
    ("user32.dll" "RedrawWindow" :callback w-redraw-window)
    ("user32.dll" "RegisterClassExW" :int w-register-class-ex)
    ("user32.dll" "RegisterClassW" :int w-register-class)
    ("user32.dll" "ReleaseCapture" :int w-release-capture)
    ("user32.dll" "ReleaseDC" :int w-release-dc)
    ("user32.dll" "SetCapture" :int w-set-capture)
    ("user32.dll" "SetTimer" :int w-set-timer)
    ("user32.dll" "ShowWindow" :callback w-show-window)
    ("user32.dll" "TranslateAcceleratorW" :callback w-translate-accelerator)
    ("user32.dll" "TranslateMessage" :int w-translate-message)
    ("user32.dll" "UpdateWindow" :callback w-update-window)
    ("user32.dll" "wsprintfW" :int w-wsprintf)
    ("ucrtbase.dll" "__acrt_iob_func" :int w-acrt-iob-func)
    ("ucrtbase.dll" "__p___argc" :int w-p-argc)
    ("ucrtbase.dll" "__p___wargv" :int w-p-wargv)
    ("ucrtbase.dll" "__stdio_common_vsprintf" :int w-stdio-common-vsprintf)
    ("ucrtbase.dll" "_configure_wide_argv" :int w-zero)
    ("ucrtbase.dll" "_configure_narrow_argv" :int w-zero)
    ("ucrtbase.dll" "_initialize_wide_environment" :int w-zero)
    ("ucrtbase.dll" "_get_initial_wide_environment" :int w-wenviron)
    ("ucrtbase.dll" "_set_app_type" :int w-zero)
    ("ucrtbase.dll" "_strdup" :int w-strdup)
    ("ucrtbase.dll" "_time64" :int w-time)
    ("ucrtbase.dll" "free" :int w-free-call)
    ("ucrtbase.dll" "malloc" :int w-malloc)
    ("ucrtbase.dll" "calloc" :int w-calloc)
    ("ucrtbase.dll" "realloc" :int w-realloc)
    ("ucrtbase.dll" "fwrite" :int w-fwrite)
    ("ucrtbase.dll" "getenv" :int w-getenv)
    ("ucrtbase.dll" "memcmp" :int w-memcmp)
    ("ucrtbase.dll" "memmove" :int w-memmove)
    ("ucrtbase.dll" "memcpy" :int w-memmove)
    ("ucrtbase.dll" "memset" :int w-memset)
    ("ucrtbase.dll" "rand" :int w-rand)
    ("ucrtbase.dll" "srand" :int w-srand)
    ("ucrtbase.dll" "strchr" :int w-strchr)
    ("ucrtbase.dll" "strcmp" :int w-strcmp)
    ("ucrtbase.dll" "strcpy" :int w-strcpy)
    ("ucrtbase.dll" "strcspn" :int w-strcspn)
    ("ucrtbase.dll" "strlen" :int w-strlen))
  "The GUI's functions and the C runtime's ucrtbase names, after win32.lisp's +W-FUNCTIONS+ (D123).
:CALLBACK functions may call the program's window procedures.")

(defun w-process-heap ()
  "Return the program heap base as the process heap handle."
  +w-heap-base+)

(setq *w-functions* (coerce (append +w-functions+ +w-gui-functions+) 'vector))
