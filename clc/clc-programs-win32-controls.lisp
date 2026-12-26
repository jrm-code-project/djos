;;; -*- mode: lisp; -*-
;;; Win32 dialogs and controls on the target (split from clc-programs-win32.lisp): dialogs, child windows, the common
;;; controls, and the programs made of them.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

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
