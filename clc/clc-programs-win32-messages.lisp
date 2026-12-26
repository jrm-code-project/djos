;;; -*- mode: lisp; -*-
;;; Win32 window procedures and messages on the target (split from clc-programs-win32.lisp): callbacks, narrow and wide
;;; text, and waiting for messages.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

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
