;;; -*- mode: lisp; -*-
;;; Win32 programs' windows on the target (split from clc-programs-win32.lisp): painting, attached input, stacking,
;;; activation, the keyboard, the console under windows, and owned windows.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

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
